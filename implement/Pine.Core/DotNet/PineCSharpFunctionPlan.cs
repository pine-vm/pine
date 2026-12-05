using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Linq;

using Function = Pine.Core.DotNet.PineCSharpCompiler.Function;

namespace Pine.Core.DotNet;

/// <summary>Final native reachability and scalar-view bindings, after native tail-call selection.</summary>
internal sealed class PineCSharpFunctionPlan
{
    public IReadOnlyList<PineBasicBlock> Blocks { get; }

    public IReadOnlyDictionary<PineBlockId, Function> Calls { get; }

    public bool IsNoOp { get; }

    public bool HasCycles { get; }

    public bool HasSelfTailCall { get; }

    public bool HasReachableSelfTailCall { get; }

    public bool UsesBlobTrimLoop { get; }

    public bool NeedsSliceOffset { get; }

    public int LocalCount { get; }

    private readonly HashSet<PineControlFlowEdge>? _backedges;

    private readonly int[]? _irreducibleRegionByBlock;

    public IReadOnlyList<PineBasicBlock> LayoutBlocks { get; }

    // Nonshared, linear exit regions rendered at their owning guard.
    public IReadOnlyDictionary<PineBlockId, PineBasicBlock[]> InlineExits { get; }

    public IReadOnlyDictionary<PineBlockId, BranchRegion> Branches { get; }

    public IReadOnlyDictionary<PineBlockId, int> DirectReturns { get; }

    public sealed record BranchRegion(
        PineBasicBlock[] Taken,
        PineBasicBlock[] FallThrough,
        PineBlockId Join);

    public PineCSharpFunctionPlan(
        Function function,
        IReadOnlySet<PineBlockId> tailCalls,
        PineControlFlowLoopAnalysis loopAnalysis,
        bool enableCancellation)
    {
        foreach (var id in tailCalls)
        {
            if (function.Calls[id] == function)
            {
                HasSelfTailCall = true;
                break;
            }
        }

        if (enableCancellation)
        {
            foreach (var loop in loopAnalysis.Loops)
            {
                foreach (var edge in loop.Backedges)
                    (_backedges ??= []).Add(edge);
            }

            if (!loopAnalysis.IrreducibleCycles.IsEmpty)
            {
                _irreducibleRegionByBlock = new int[function.Graph.Blocks.Length];

                for (var index = 0; index < loopAnalysis.IrreducibleCycles.Length; index++)
                {
                    foreach (var block in loopAnalysis.IrreducibleCycles[index].Blocks)
                        _irreducibleRegionByBlock[block.Value] = index + 1;
                }
            }
        }

        var pending = new Stack<PineBlockId>();
        pending.Push(function.Graph.Entry);
        var calls = new Dictionary<PineBlockId, Function>();
        var blocks = new Dictionary<PineBlockId, PineBasicBlock>();
        var edges = new Dictionary<PineBlockId, PineBlockId[]>();
        var localCount = function.Prepared.Parameters.ParamsPaths.Count;
        var instructionIndex = 0;

        while (pending.TryPop(out var id))
        {
            if (blocks.ContainsKey(id))
                continue;

            var block = function.Graph.Blocks[id.Value];
            var error = -1;

            for (var index = 0; index < block.Operations.Length; index++)
            {
                var instruction = block.Operations[index].Instruction;

                if (instruction.Kind == StackInstructionKind.Parse_Error_Const)
                {
                    error = index;
                    break;
                }

                localCount = StackFrameInstructions.IncludeLocals(localCount, instruction, instructionIndex++);
                UsesBlobTrimLoop |= instruction.Kind == StackInstructionKind.Blob_Trim_Leading_Zeros;
                NeedsSliceOffset |= instruction.Kind == StackInstructionKind.Slice_Skip_Var_Equal_Const;
            }

            NeedsSliceOffset |=
                block.Terminator is
                PineControlFlowTerminator.Switch { Kind: PineSwitchKind.SliceSkipVarEqual };

            if (error >= 0)
            {
                blocks.Add(id, block with { Operations = block.Operations[..(error + 1)] });
                edges.Add(id, []);
                continue;
            }

            blocks.Add(id, block);

            var isTail = tailCalls.Contains(id);

            if (function.Calls.TryGetValue(id, out var callee))
            {
                calls.Add(id, callee);
                HasReachableSelfTailCall |= isTail && callee == function;
            }

            var targets = isTail ? [] : Successors(block.Terminator);

            edges.Add(id, targets);

            foreach (var target in targets)
                pending.Push(target);
        }

        Blocks = [.. blocks.Values.OrderBy(block => block.Id.Value)];
        Calls = calls;
        LocalCount = localCount;

        var directReturns = new Dictionary<PineBlockId, int>();

        foreach (var block in Blocks)
        {
            if (block.Id != function.Graph.Entry && block.Operations.IsEmpty &&
                block.Terminator is PineControlFlowTerminator.Return returned)
            {
                directReturns.Add(block.Id, returned.ValueCount);
            }
        }

        DirectReturns = directReturns;

        var incoming = new int[function.Graph.Blocks.Length];

        foreach (var targets in edges.Values)
        {
            foreach (var target in targets)
                ++incoming[target.Value];
        }

        (LayoutBlocks, InlineExits, Branches) = PlanRegions();

        var ready = new Queue<PineBlockId>();

        foreach (var block in Blocks)
        {
            if (incoming[block.Id.Value] == 0)
                ready.Enqueue(block.Id);
        }

        var processed = 0;

        while (ready.TryDequeue(out var id))
        {
            ++processed;

            foreach (var target in edges[id])
            {
                if (--incoming[target.Value] is 0)
                    ready.Enqueue(target);
            }
        }

        HasCycles = processed != Blocks.Count;

        IsNoOp =
            Blocks.Count == 1 && Blocks[0].Operations.IsEmpty &&
            Blocks[0].Terminator is PineControlFlowTerminator.Return { ValueCount: 0 };

        (
            IReadOnlyList<PineBasicBlock>,
            IReadOnlyDictionary<PineBlockId, PineBasicBlock[]>,
            IReadOnlyDictionary<PineBlockId, BranchRegion>)
        PlanRegions()
        {
            var inline = new Dictionary<PineBlockId, PineBasicBlock[]>();
            var branches = new Dictionary<PineBlockId, BranchRegion>();
            var members = new HashSet<PineBlockId>(directReturns.Keys);
            var path = new List<PineBasicBlock>();
            var alternative = new List<PineBasicBlock>();

            foreach (var source in Blocks)
            {
                if (edges[source.Id].Length < 2)
                    continue;

                switch (source.Terminator)
                {
                    case PineControlFlowTerminator.ConditionalJump branch:
                        if (!TryAddExit(branch.Branch))
                            TryAddBranch(branch);

                        break;

                    case PineControlFlowTerminator.Switch choice:

                        // A slice switch can also emit its empty-list case on an invalid offset.
                        if (choice.Kind == PineSwitchKind.Equal)
                        {
                            foreach (var item in choice.Cases)
                                TryAddExit(item.Target);
                        }

                        break;

                    case PineControlFlowTerminator.ValueMap map:
                        TryAddExit(map.FallThrough);
                        break;

                    case PineControlFlowTerminator.Return:
                    case PineControlFlowTerminator.Jump:
                    case PineControlFlowTerminator.Invoke:
                    case PineControlFlowTerminator.TailInvoke:
                        break;

                    default:
                        throw new NotImplementedException(
                            nameof(PlanRegions) + " does not handle terminator variant: " +
                            source.Terminator.GetType().Name);
                }

                bool TryAddExit(PineBlockId target)
                {
                    path.Clear();
                    var end = Follow(target, path);

                    if (path.Count == 0 || end is not null)
                        return false;

                    inline.Add(target, [.. path]);
                    AddMembers(path);
                    return true;
                }

                void TryAddBranch(PineControlFlowTerminator.ConditionalJump branch)
                {
                    if (branch.Branch == branch.FallThrough)
                        return;

                    path.Clear();
                    alternative.Clear();
                    var join = Follow(branch.Branch, path);

                    if (join is null || join != Follow(branch.FallThrough, alternative) ||
                        join.Value.Value <= source.Id.Value ||
                        path.Count + alternative.Count is 0)
                    {
                        return;
                    }

                    branches.Add(source.Id, new([.. path], [.. alternative], join.Value));
                    AddMembers(path);
                    AddMembers(alternative);
                }

                PineBlockId? Follow(PineBlockId target, List<PineBasicBlock> region)
                {
                    var previous = source.Id;

                    while (target.Value > previous.Value && target != function.Graph.Entry &&
                        incoming[target.Value] == 1 && !members.Contains(target))
                    {
                        var block = blocks[target];

                        if (edges[target].Length == 0)
                        {
                            region.Add(block);
                            return null;
                        }

                        if (edges[target] is not [var next] ||
                            block.Terminator is not (PineControlFlowTerminator.Jump or PineControlFlowTerminator.Invoke))
                        {
                            break;
                        }

                        if (next.Value <= target.Value)
                            break;

                        region.Add(block);
                        previous = target;
                        target = next;
                    }

                    return directReturns.ContainsKey(target) ? null : target;
                }
            }

            void AddMembers(List<PineBasicBlock> region)
            {
                foreach (var block in region)
                    members.Add(block.Id);
            }

            return
                (members.Count is 0 ? Blocks : [.. Blocks.Where(block => !members.Contains(block.Id))],
                inline,
                branches);
        }
    }

    public bool RequiresCancellation(PineBlockId source, PineBlockId target)
    {
        if (_backedges?.Contains(new(source, target)) == true)
            return true;

        return
            target.Value <= source.Value &&
            _irreducibleRegionByBlock is { } regions &&
            regions[source.Value] != 0 &&
            regions[source.Value] == regions[target.Value];
    }

    private static PineBlockId[] Successors(PineControlFlowTerminator terminator)
    {
        var successors = PineControlFlowGraph.Successors(terminator);
        var count = successors.Count;

        if (count == 0)
            return [];

        var targets = new PineBlockId[count];
        var index = 0;

        foreach (var successor in successors)
            targets[index++] = successor.Target;

        return targets;
    }

    public static PineControlFlowOperation? FindExactSliceSwitch(PineBasicBlock block)
    {
        if (block.Terminator is not PineControlFlowTerminator.Switch { Kind: PineSwitchKind.Equal } choice ||
            block.Operations.IsEmpty ||
            block.Operations[^1] is not
            {
                Instruction:
                {
                    Kind: StackInstructionKind.Slice_Skip_Var_Take_Const,
                    TakeCount: >= 0 and <= sizeof(uint)
                },
                Results.Length: 1
            } slice ||
            choice.Arguments.Contains(slice.Results[0]))
        {
            return null;
        }

        var hasBlob = false;

        foreach (var item in choice.Cases)
        {
            if (item.Literal is PineValue.BlobValue { Bytes.Length: <= sizeof(uint) })
                hasBlob = true;

            else if (!item.Literal.Equals(PineValue.EmptyList))
                return null;
        }

        // The last result is on top of the stack, and no successor receives it.
        return hasBlob ? slice : null;
    }
}

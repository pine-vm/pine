using Pine.Core.CodeAnalysis;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Expression = Pine.Core.Runtime.InternalExpression.Expression;

namespace Pine.Core.Runtime.IntermediateVM;

public sealed partial record PineControlFlowGraph
{
    internal readonly record struct CallRegionKey(Expression Expression, PineValueClass? Constraint);

    internal sealed record CallRegionFunction(PineControlFlowGraph Graph, int ParameterCount, ReturnValueLayout Returns);

    // Keep the hard instruction cap, but also charge for peak operand pressure.
    // One compact instruction costs four reference slots on a 64-bit runtime.
    // Repeated calls and the argument/result envelopes they replace earn credit.
    internal int InlineCost(int instructions, int arguments, int returns, bool repeated)
    {
        var peak = 0;

        foreach (var block in Blocks)
        {
            var depth = block.Parameters.Length;
            peak = Math.Max(peak, depth);

            foreach (var operation in block.Operations)
            {
                depth += operation.Results.Length - operation.Inputs.Length;
                peak = Math.Max(peak, depth);
            }
        }

        var avoided = (1L + arguments + returns) * (repeated ? 2 : 1);
        var extra = Math.Max(0, peak - avoided);
        var bytesPerInstruction = System.Runtime.CompilerServices.Unsafe.SizeOf<IndexedInstruction>();
        return checked(instructions + (int)((extra * IntPtr.Size + bytesPerInstruction - 1) / bytesPerInstruction));
    }

    internal bool ForwardsInvocationResult(PineControlFlowTerminator.Invoke invoke, int returnSlots)
    {
        if (invoke.Arguments.Length != returnSlots)
            return false;

        var values = invoke.Arguments.ToList();
        var locals = new Dictionary<int, PineVirtualValueId>();
        var visited = new HashSet<PineBlockId>();
        var next = invoke.Continuation;

        while (visited.Add(next))
        {
            var block = Blocks[next.Value];
            var aliases = block.Parameters.Zip(values).ToDictionary(pair => pair.First, pair => pair.Second);

            foreach (var operation in block.Operations)
            {
                switch (operation.Instruction.Kind)
                {
                    case StackInstructionKind.Local_Set:
                        for (var index = 0; index < operation.Instruction.LocalIndices.Length; index++)
                            locals[operation.Instruction.LocalIndices[index]] = values[values.Count - index - 1];

                        values.RemoveRange(values.Count - operation.Inputs.Length, operation.Inputs.Length);
                        break;

                    case StackInstructionKind.Local_Get:
                        for (var index = 0; index < operation.Results.Length; index++)
                        {
                            if (!locals.TryGetValue(operation.Instruction.LocalIndices[index], out var value))
                                return false;

                            aliases[operation.Results[index]] = value;
                            values.Add(value);
                        }

                        break;

                    case StackInstructionKind.Pop:
                        values.RemoveRange(values.Count - operation.Inputs.Length, operation.Inputs.Length);
                        break;

                    default:
                        return false;
                }
            }

            switch (block.Terminator)
            {
                case PineControlFlowTerminator.Return returned:
                    return
                        returned.ValueCount == returnSlots &&
                        values.TakeLast(returnSlots).SequenceEqual(invoke.Arguments);

                case PineControlFlowTerminator.Jump jump:
                    values = [.. jump.Arguments.Select(value => aliases[value])];
                    next = jump.Target;
                    break;

                default:
                    return false;
            }
        }

        return false;
    }

    private readonly record struct ReturnSite(PineBlockId? Continuation, int StackDepth);

    private sealed record CallRegion(
        CallRegionKey Key,
        CallRegionFunction Function,
        ReturnSite Return,
        int BlockOffset,
        int LocalOffset,
        CallRegion? Parent)
    {
        internal PineBlockId Entry => MapBlock(Function.Graph.Entry);

        internal PineBlockId MapBlock(PineBlockId block) => new(block.Value + BlockOffset);
    }

    /// <summary>
    /// Closes a statically resolved call region in one frame. A callee with a different continuation
    /// needs its own locals; tail callers share the callee instance for the same continuation.
    /// If closing the region would require a dynamic continuation or exceed the budget, keep the calls.
    /// </summary>
    internal static PineControlFlowGraph? TryInlineCallRegion(
        CallRegionKey rootKey,
        CallRegionFunction root,
        Func<DirectInvocation, CallRegionFunction?> resolve,
        int instructionBudget,
        bool requireRecursiveTransfer = false)
    {
        var instances = new Dictionary<(CallRegionKey, ReturnSite), CallRegion>();
        var pending = new Queue<CallRegion>();
        var blocks = new List<PineBasicBlock>();
        var nextLocal = 0;
        var nextValue = 0;
        var nextBlock = 0;
        var recursiveTransfer = false;

        CallRegion? Add(CallRegionKey key, CallRegionFunction function, ReturnSite returns, CallRegion? parent)
        {
            if (instances.TryGetValue((key, returns), out var existing))
            {
                for (var ancestor = parent; ancestor is not null; ancestor = ancestor.Parent)
                {
                    if (ReferenceEquals(ancestor, existing))
                    {
                        recursiveTransfer = true;
                        break;
                    }
                }

                return existing;
            }

            for (var ancestor = parent; ancestor is not null; ancestor = ancestor.Parent)
            {
                if (ancestor.Key == key && ancestor.Return != returns)
                    return null;
            }

            if (function.Graph.CountStackInstructionsUpTo(instructionBudget) is not { } size)
                return null;

            var cost =
                parent is null
                ?
                size
                :
                function.Graph.InlineCost(
                    size,
                    function.ParameterCount,
                    function.Returns.SlotCount,
                    requireRecursiveTransfer);

            if (cost > instructionBudget)
                return null;

            instructionBudget -= cost;

            var region = new CallRegion(key, function, returns, nextBlock, nextLocal, parent);
            nextBlock += function.Graph.Blocks.Length;

            nextLocal +=
                Math.Max(
                    function.ParameterCount,
                    1 +
                    function.Graph.Blocks
                    .SelectMany(block => block.Operations)
                    .Where(operation => IsLocalInstruction(operation.Instruction.Kind))
                    .SelectMany(operation => operation.Instruction.LocalIndices)
                    .DefaultIfEmpty(-1).Max());

            instances.Add((key, returns), region);
            pending.Enqueue(region);
            return region;
        }

        if (Add(rootKey, root, new(null, 0), null) is not { } entry)
            return null;

        while (pending.TryDequeue(out var region))
        {
            var graph = region.Function.Graph;
            var valueOffset = nextValue;
            nextValue += graph.MaximumVirtualValueId() + 1;

            PineVirtualValueId MapValue(PineVirtualValueId value) => new(valueOffset + value.Value);

            ImmutableArray<PineVirtualValueId> MapValues(ImmutableArray<PineVirtualValueId> values) =>
                [.. values.Select(MapValue)];

            foreach (var block in graph.Blocks)
            {
                var prefix = ImmutableArray.CreateBuilder<PineVirtualValueId>(region.Return.StackDepth);

                for (var index = 0; index < region.Return.StackDepth; index++)
                    prefix.Add(new(nextValue++));

                ImmutableArray<PineVirtualValueId> Edge(ImmutableArray<PineVirtualValueId> values) =>
                    [.. prefix, .. MapValues(values)];

                var operations = RelocateOperations(block.Operations, region.LocalOffset, MapValues);

                PineControlFlowTerminator terminator;

                switch (block.Terminator)
                {
                    case PineControlFlowTerminator.Return returned:
                        if (region.Return.Continuation is { } continuation)
                        {
                            var values = block.Parameters.ToList();

                            foreach (var operation in block.Operations)
                            {
                                var count = StackInstruction.GetStackEffect(operation.Instruction).PopCount;
                                values.RemoveRange(values.Count - count, count);
                                values.AddRange(operation.Results);
                            }

                            if (values.Count != returned.ValueCount)
                                return null;

                            terminator =
                                new PineControlFlowTerminator.Jump(
                                    continuation,
                                    Edge([.. values]),
                                    IsFallThrough: false);
                        }
                        else
                            terminator = returned;

                        break;

                    case PineControlFlowTerminator.Invoke invoke:
                        if (invoke.Instruction.OptimizedInvocation is not { } direct ||
                            resolve(direct) is not { } target ||
                            target.ParameterCount != invoke.Inputs.Length ||
                            !target.Returns.Equals(direct.ReturnLayout))
                        {
                            return null;
                        }

                        var baseStack = invoke.Arguments[..^direct.ReturnLayout.SlotCount];

                        var returnSite =
                            region.Function.Returns.Equals(direct.ReturnLayout) &&
                            graph.ForwardsInvocationResult(invoke, direct.ReturnLayout.SlotCount)
                            ?
                            region.Return
                            :
                            new ReturnSite(region.MapBlock(invoke.Continuation), prefix.Count + baseStack.Length);

                        if (Add(
                            new(direct.InternalExpression, direct.EnvironmentConstraint),
                            target,
                            returnSite,
                            region)
                            is not { } callee)
                        {
                            return null;
                        }

                        if (invoke.Inputs.Length > 0)
                        {
                            instructionBudget -= 2;

                            operations =
                                operations.Add(
                                    new(
                                        StackInstruction.Local_Set(
                                            [.. Enumerable.Range(callee.LocalOffset, invoke.Inputs.Length).Reverse()]),
                                        [],
                                        []));

                            operations =
                                operations.Add(
                                    new(
                                        StackInstruction.PopMultiple(invoke.Inputs.Length),
                                        MapValues(invoke.Inputs),
                                        []));
                        }

                        if (instructionBudget < 0)
                            return null;

                        terminator =
                            new PineControlFlowTerminator.Jump(
                                callee.Entry,
                                Edge(baseStack),
                                IsFallThrough: false);

                        break;

                    case PineControlFlowTerminator.TailInvoke:
                        return null;

                    default:
                        terminator = RelocateBranch(block.Terminator, region.MapBlock, Edge, MapValue);
                        break;
                }

                blocks.Add(new(region.MapBlock(block.Id), Edge(block.Parameters), operations, terminator));
            }
        }

        if (requireRecursiveTransfer && !recursiveTransfer)
            return null;

        var result = new PineControlFlowGraph(entry.Entry, [.. blocks]);
        result.Validate();
        return result.RemoveUnreachableBlocks();
    }
}

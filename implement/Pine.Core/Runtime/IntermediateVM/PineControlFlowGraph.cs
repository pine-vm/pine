using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Numerics;

namespace Pine.Core.Runtime.IntermediateVM;

/// <summary>
/// Identifies a basic block independently of its eventual instruction offset.
/// </summary>
public readonly record struct PineBlockId(int Value);

/// <summary>
/// Identifies a value while validating and lowering control flow.
/// </summary>
public readonly record struct PineVirtualValueId(int Value);

/// <summary>
/// An ordinary operation and the virtual values it consumes and produces.
/// </summary>
public sealed record PineControlFlowOperation(
    StackInstruction Instruction,
    ImmutableArray<PineVirtualValueId> Inputs,
    ImmutableArray<PineVirtualValueId> Results);

/// <summary>
/// One case of a <see cref="PineControlFlowTerminator.Switch"/>: the literal to compare with and the successor block.
/// </summary>
public readonly record struct PineSwitchCase(
    PineValue Literal,
    PineBlockId Target);

/// <summary>
/// Ends a basic block and names all possible successor blocks explicitly.
/// <para>
/// Terminators do not contain instruction offsets. Offsets are only assigned when lowering the graph
/// to sequential stack instructions in <see cref="PineControlFlowGraph.LowerToStackInstructions()"/>.
/// </para>
/// </summary>
public abstract record PineControlFlowTerminator
{
    private PineControlFlowTerminator()
    {
    }

    /// <summary>
    /// Returns the value at the top of the evaluation stack.
    /// </summary>
    public sealed record Return(int ValueCount = 1) : PineControlFlowTerminator
    {
        /// <summary>A shared, stateless return terminator.</summary>
        public static readonly Return Instance = new();
    }

    /// <summary>
    /// Transfers control and the block arguments to one successor.
    /// </summary>
    /// <param name="Target">The successor block.</param>
    /// <param name="Arguments">The values passed to the parameters of <paramref name="Target"/>.</param>
    /// <param name="IsFallThrough">
    /// Whether the edge is implicit: The target must be laid out directly after this block,
    /// and lowering emits no jump instruction.
    /// </param>
    public sealed record Jump(
        PineBlockId Target,
        ImmutableArray<PineVirtualValueId> Arguments,
        bool IsFallThrough) : PineControlFlowTerminator;

    /// <summary>
    /// Consumes a condition and transfers control to <paramref name="Branch"/> if it equals
    /// <paramref name="Literal"/>, otherwise to <paramref name="FallThrough"/>.
    /// </summary>
    public sealed record ConditionalJump(
        PineBlockId FallThrough,
        PineBlockId Branch,
        ImmutableArray<PineVirtualValueId> FallThroughArguments,
        ImmutableArray<PineVirtualValueId> BranchArguments,
        PineValue Literal) : PineControlFlowTerminator;

    /// <summary>
    /// Consumes the scrutinee and transfers control based on an ordered equality jump table.
    /// </summary>
    public sealed record Switch(
        PineSwitchKind Kind,
        PineBlockId FallThrough,
        ImmutableArray<PineSwitchCase> Cases,
        ImmutableArray<PineVirtualValueId> Arguments,
        BigInteger SkipCountMultiplier) : PineControlFlowTerminator
    {
        /// <summary>
        /// Number of values the switch consumes from the evaluation stack.
        /// </summary>
        public int PopCount =>
            Kind is PineSwitchKind.SliceSkipVarEqual ? 2 : 1;
    }

    /// <summary>
    /// Invokes another frame and continues in a return block.
    /// </summary>
    public sealed record Invoke(
        PineBlockId Continuation,
        ImmutableArray<PineVirtualValueId> Arguments,
        ImmutableArray<PineVirtualValueId> Inputs,
        StackInstruction Instruction) : PineControlFlowTerminator;

    /// <summary>
    /// Consumes a key and produces a mapped value only on the fall-through edge.
    /// A missing key continues in <paramref name="Fallback"/> without producing a value.
    /// </summary>
    public sealed record ValueMap(
        ImmutableDictionary<PineValue, PineValue> Map,
        PineBlockId FallThrough,
        PineBlockId Fallback,
        ImmutableArray<PineVirtualValueId> Arguments,
        PineVirtualValueId Input,
        PineVirtualValueId Result) : PineControlFlowTerminator;

    /// <summary>
    /// Invokes another frame and returns its result without a continuation in the current frame.
    /// </summary>
    public sealed record TailInvoke(
        StackInstruction InvokeInstruction) : PineControlFlowTerminator;
}

/// <summary>
/// A sequential basic block with virtual block parameters and one terminator.
/// </summary>
public sealed record PineBasicBlock(
    PineBlockId Id,
    ImmutableArray<PineVirtualValueId> Parameters,
    ImmutableArray<PineControlFlowOperation> Operations,
    PineControlFlowTerminator Terminator);

/// <summary>
/// Validated control-flow representation used between recursive expression compilation and
/// physical stack-instruction layout.
/// <para>
/// Block IDs equal the index of the block in <see cref="Blocks"/>, which is also the layout order used
/// when lowering to stack instructions.
/// </para>
/// </summary>
public sealed partial record PineControlFlowGraph(
    PineBlockId Entry,
    ImmutableArray<PineBasicBlock> Blocks)
{
    /// <summary>
    /// Builds a control-flow graph from structured control flow emitted by expression compilation.
    /// The graph returns the value remaining on the evaluation stack at the end of <paramref name="fragment"/>.
    /// </summary>
    public static PineControlFlowGraph FromFragment(PineControlFlowFragment fragment, int returnValueCount = 1)
    {
        var builder = new GraphBuilder();

        var entry = builder.StartBlock(parameterCount: 0);

        if (builder.Emit(fragment, entry) is { } end)
        {
            GraphBuilder.Pop(end, returnValueCount);

            end.Terminator =
                returnValueCount == 1
                ?
                PineControlFlowTerminator.Return.Instance
                :
                new PineControlFlowTerminator.Return(returnValueCount);
        }

        var graph = new PineControlFlowGraph(entry.Id, builder.Build());
        var simplified = graph.RemoveEmptyForwardingBlocks();

        // A changed graph was already validated by the rewrite.
        if (ReferenceEquals(simplified, graph))
        {
            graph.Validate();
        }

        return simplified;
    }

    private sealed class BlockUnderConstruction(
        PineBlockId id,
        ImmutableArray<PineVirtualValueId> parameters)
    {
        public PineBlockId Id { get; } = id;

        public ImmutableArray<PineVirtualValueId> Parameters { get; } = parameters;

        public List<PineVirtualValueId> Stack { get; } = [.. parameters];

        public ImmutableArray<PineControlFlowOperation>.Builder Operations { get; } =
            ImmutableArray.CreateBuilder<PineControlFlowOperation>();

        public PineControlFlowTerminator? Terminator { get; set; }
    }

    private sealed class GraphBuilder
    {
        private readonly List<BlockUnderConstruction> _blocks = [];

        private int _nextVirtualValue;

        public BlockUnderConstruction StartBlock(int parameterCount)
        {
            var parameters =
                parameterCount == 0
                ?
                null
                :
                ImmutableArray.CreateBuilder<PineVirtualValueId>(parameterCount);

            for (var i = 0; i < parameterCount; i++)
            {
                parameters!.Add(NewValue());
            }

            var block =
                new BlockUnderConstruction(
                    new PineBlockId(_blocks.Count),
                    parameters?.MoveToImmutable() ?? []);

            _blocks.Add(block);

            return block;
        }

        private PineVirtualValueId NewValue() =>
            new(_nextVirtualValue++);

        /// <summary>
        /// Emits the fragment starting in <paramref name="current"/>.
        /// Returns the block in which control continues after the fragment,
        /// or null if the fragment ends in a transfer.
        /// </summary>
        public BlockUnderConstruction? Emit(
            PineControlFlowFragment fragment,
            BlockUnderConstruction current)
        {
            var open = current;

            foreach (var node in fragment.Nodes)
            {
                if (open is null)
                {
                    throw new InvalidOperationException(
                        "Fragment contains a node after a control transfer: " + node.GetType().Name);
                }

                open = EmitNode(node, open);
            }

            return open;
        }

        private BlockUnderConstruction? EmitNode(
            PineControlFlowNode node,
            BlockUnderConstruction current)
        {
            switch (node)
            {
                case PineControlFlowNode.Operation operation:
                    return EmitOperation(operation.Instruction, current);

                case PineControlFlowNode.Conditional conditional:
                    {
                        Pop(current, 1);

                        var arguments = current.Stack.ToImmutableArray();

                        var fallThroughStart = StartBlock(arguments.Length);
                        var fallThroughEnd = Emit(conditional.FallThrough, fallThroughStart);

                        var branchStart = StartBlock(arguments.Length);
                        var branchEnd = Emit(conditional.Branch, branchStart);

                        current.Terminator =
                            new PineControlFlowTerminator.ConditionalJump(
                                FallThrough: fallThroughStart.Id,
                                Branch: branchStart.Id,
                                FallThroughArguments: arguments,
                                BranchArguments: arguments,
                                Literal: conditional.Literal);

                        return Join(arguments.Length + conditional.ResultCount, [fallThroughEnd, branchEnd]);
                    }

                case PineControlFlowNode.Switch switchNode:
                    {
                        var terminatorPopCount =
                            switchNode.Kind is PineSwitchKind.SliceSkipVarEqual ? 2 : 1;

                        Pop(current, terminatorPopCount);

                        var arguments = current.Stack.ToImmutableArray();

                        var defaultStart = StartBlock(arguments.Length);

                        var ends =
                            new List<BlockUnderConstruction?>
                            {
                                Emit(switchNode.Default, defaultStart)
                            };

                        var branchStarts = new PineBlockId[switchNode.Branches.Length];

                        for (var branchIndex = 0; branchIndex < switchNode.Branches.Length; branchIndex++)
                        {
                            var branchStart = StartBlock(arguments.Length);
                            branchStarts[branchIndex] = branchStart.Id;
                            ends.Add(Emit(switchNode.Branches[branchIndex], branchStart));
                        }

                        current.Terminator =
                            new PineControlFlowTerminator.Switch(
                                Kind: switchNode.Kind,
                                FallThrough: defaultStart.Id,
                                Cases:
                                [
                                .. switchNode.Cases.Select(
                                    switchCase =>
                                    new PineSwitchCase(switchCase.Literal, branchStarts[switchCase.BranchIndex]))
                                ],
                                Arguments: arguments,
                                SkipCountMultiplier: switchNode.SkipCountMultiplier);

                        return Join(arguments.Length + switchNode.ResultCount, ends);
                    }

                case PineControlFlowNode.ValueMap valueMap:
                    {
                        var input = Pop(current, 1)[0];
                        var arguments = current.Stack.ToImmutableArray();
                        var result = NewValue();
                        var success = StartBlock(arguments.Length + 1);
                        var fallbackStart = StartBlock(arguments.Length);
                        var fallbackEnd = Emit(valueMap.Fallback, fallbackStart);

                        current.Terminator =
                            new PineControlFlowTerminator.ValueMap(
                                valueMap.Map,
                                success.Id,
                                fallbackStart.Id,
                                arguments,
                                input,
                                result);

                        return Join(arguments.Length + 1, [success, fallbackEnd]);
                    }

                case PineControlFlowNode.JumpToEntry:
                    current.Terminator =
                        new PineControlFlowTerminator.Jump(
                            Target: _blocks[0].Id,
                            Arguments: [.. current.Stack],
                            IsFallThrough: false);

                    return null;

                default:
                    throw new NotImplementedException(
                        "Unexpected control-flow node: " + node.GetType().Name);
            }
        }

        private BlockUnderConstruction EmitOperation(
            StackInstruction instruction,
            BlockUnderConstruction current)
        {
            var effect = StackInstruction.GetStackEffect(instruction);
            var inputs = Pop(current, effect.PopCount);
            var results = ImmutableArray.CreateBuilder<PineVirtualValueId>(effect.PushCount);

            for (var resultIndex = 0; resultIndex < effect.PushCount; resultIndex++)
            {
                var result = NewValue();
                current.Stack.Add(result);
                results.Add(result);
            }

            if (!IsInvocation(instruction.Kind))
            {
                current.Operations.Add(
                    new PineControlFlowOperation(
                        instruction,
                        inputs,
                        results.MoveToImmutable()));

                return current;
            }

            var arguments = current.Stack.ToImmutableArray();
            var continuation = StartBlock(arguments.Length);

            current.Terminator =
                new PineControlFlowTerminator.Invoke(
                    Continuation: continuation.Id,
                    Arguments: arguments,
                    Inputs: inputs,
                    Instruction: instruction);

            return continuation;
        }

        /// <summary>
        /// Creates the block where control continues after branches. The last branch falls through,
        /// since its end is the block laid out directly before the join.
        /// </summary>
        private BlockUnderConstruction Join(
            int depthIfUnreachable,
            IReadOnlyList<BlockUnderConstruction?> branchEnds)
        {
            int? depth = null;

            foreach (var branchEnd in branchEnds)
            {
                if (branchEnd is null)
                {
                    continue;
                }

                if (depth is { } previousDepth && previousDepth != branchEnd.Stack.Count)
                {
                    throw new InvalidOperationException(
                        $"Inconsistent stack depth at join ({previousDepth} vs {branchEnd.Stack.Count}).");
                }

                depth = branchEnd.Stack.Count;
            }

            var join = StartBlock(depth ?? depthIfUnreachable);

            for (var branchIndex = 0; branchIndex < branchEnds.Count; branchIndex++)
            {
                if (branchEnds[branchIndex] is not { } branchEnd)
                {
                    continue;
                }

                branchEnd.Terminator =
                    new PineControlFlowTerminator.Jump(
                        Target: join.Id,
                        Arguments: [.. branchEnd.Stack],
                        IsFallThrough: branchIndex == branchEnds.Count - 1);
            }

            return join;
        }

        public static ImmutableArray<PineVirtualValueId> Pop(
            BlockUnderConstruction block,
            int count) =>
            PopVirtualValues(block.Stack, count, block.Id);

        public ImmutableArray<PineBasicBlock> Build() =>
            [
            .. _blocks.Select(
                block =>
                new PineBasicBlock(
                    block.Id,
                    block.Parameters,
                    block.Operations.ToImmutable(),
                    block.Terminator ??
                    throw new InvalidOperationException(
                        $"Block {block.Id.Value} has no terminator.")))
            ];
    }

    /// <summary>
    /// Whether the instruction invokes another frame, which ends a basic block with
    /// <see cref="PineControlFlowTerminator.Invoke"/>.
    /// </summary>
    public static bool IsInvocation(StackInstructionKind kind) =>
        kind is
        StackInstructionKind.Eval_Binary or
        StackInstructionKind.Eval_Multi or
        StackInstructionKind.Eval_Const or
        StackInstructionKind.Invoke_StackFrame_Const;

    /// <summary>
    /// Makes jumps to the immediately next block implicit and removes any empty forwarding
    /// blocks exposed by the new fall-through edges.
    /// </summary>
    public PineControlFlowGraph RemoveRedundantForwardJumps()
        => RemoveRedundantForwardJumps(null);

    private PineControlFlowGraph RemoveRedundantForwardJumps(OptimizationContext? context)
    {
        var graph = this;

        while (true)
        {
            var blocks =
                graph.RewriteBlocks(
                    static block =>
                    {
                        if (block.Terminator is PineControlFlowTerminator.Jump
                            {
                                IsFallThrough: false,
                                Target: var target
                            } jump &&
                            target.Value == block.Id.Value + 1)
                        {
                            return block with { Terminator = jump with { IsFallThrough = true } };
                        }

                        return block;
                    });

            var next =
                (blocks == graph.Blocks ? graph : graph with { Blocks = blocks }).RemoveEmptyForwardingBlocks(context);

            if (ReferenceEquals(next, graph))
            {
                return graph;
            }

            graph = next;
        }
    }

    /// <summary>
    /// Removes blocks without operations that only forward their parameters to the block laid out next,
    /// redirecting their predecessors to the forwarding target.
    /// </summary>
    public PineControlFlowGraph RemoveEmptyForwardingBlocks()
        => RemoveEmptyForwardingBlocks(null);

    private PineControlFlowGraph RemoveEmptyForwardingBlocks(OptimizationContext? context)
    {
        Dictionary<PineBlockId, PineBlockId>? forwardTargets = null;

        for (var blockIndex = Blocks.Length - 1; blockIndex >= 0; blockIndex--)
        {
            var block = Blocks[blockIndex];

            if (block.Id != Entry &&
                block.Operations.IsEmpty &&
                block.Terminator is PineControlFlowTerminator.Jump
                {
                    IsFallThrough: true,
                    Target: var target,
                    Arguments: var arguments
                } &&
                arguments.SequenceEqual(block.Parameters))
            {
                (forwardTargets ??= []).Add(
                    block.Id,
                    forwardTargets.TryGetValue(target, out var transitiveTarget) ? transitiveTarget : target);
            }
        }

        if (forwardTargets is null)
        {
            return this;
        }

        var rewrittenBlocks =
            Blocks
            .Where(block => !forwardTargets.ContainsKey(block.Id))
            .Select(
                block =>
                block with
                {
                    Terminator =
                    RedirectTargets(
                        block.Terminator,
                        target => forwardTargets.TryGetValue(target, out var forwarded) ? forwarded : target)
                })
            .ToImmutableArray();

        var result =
            TryRemapBlockIds(rewrittenBlocks) ??
            throw new InvalidOperationException("Entry block was removed.");

        result.Validate(context);
        return result;
    }

    /// <summary>
    /// Removes blocks with no path from the entry, preserving the layout of the remaining blocks.
    /// </summary>
    public PineControlFlowGraph RemoveUnreachableBlocks()
        => RemoveUnreachableBlocks(null);

    private PineControlFlowGraph RemoveUnreachableBlocks(OptimizationContext? context)
    {
        var reachable = new HashSet<PineBlockId> { Entry };
        var pending = new Stack<PineBlockId>();
        pending.Push(Entry);

        while (pending.TryPop(out var blockId))
        {
            foreach (var (target, _) in Successors(Blocks[blockId.Value].Terminator))
            {
                if (reachable.Add(target))
                {
                    pending.Push(target);
                }
            }
        }

        if (reachable.Count == Blocks.Length)
        {
            return this;
        }

        var result =
            TryRemapBlockIds([.. Blocks.Where(block => reachable.Contains(block.Id))]) ??
            throw new InvalidOperationException("Entry block was removed.");

        result.Validate(context);
        return result;
    }

    /// <summary>
    /// Replaces explicit jumps to blocks that consist only of a return with a return.
    /// </summary>
    public PineControlFlowGraph ForwardJumpsToReturn()
        => ForwardJumpsToReturn(null);

    private PineControlFlowGraph ForwardJumpsToReturn(OptimizationContext? context)
    {
        ImmutableArray<PineBasicBlock>.Builder? blocks = null;

        for (var blockIndex = Blocks.Length - 1; blockIndex >= 0; blockIndex--)
        {
            var block = blocks?[blockIndex] ?? Blocks[blockIndex];

            if (block.Terminator is PineControlFlowTerminator.Jump
                {
                    IsFallThrough: false,
                    Target: var target
                } &&
                (blocks?[target.Value] ?? Blocks[target.Value]) is
                {
                    Operations.IsEmpty: true,
                    Terminator: PineControlFlowTerminator.Return targetReturn
                })
            {
                blocks ??= Blocks.ToBuilder();

                blocks[blockIndex] =
                    block with
                    {
                        Terminator = targetReturn
                    };
            }
        }

        if (blocks is null)
        {
            return this;
        }

        var graph = this with { Blocks = blocks.ToImmutable() };

        graph.Validate(context);

        return graph;
    }

    /// <summary>
    /// Validates block termination, edge arity, virtual-value scope, and loop stack invariants.
    /// </summary>
    public void Validate()
    {
        if (Blocks.IsDefaultOrEmpty || Entry.Value < 0 || Entry.Value >= Blocks.Length)
        {
            throw new InvalidOperationException("Control-flow graph has no valid entry block.");
        }

        for (var blockIndex = 0; blockIndex < Blocks.Length; blockIndex++)
        {
            if (Blocks[blockIndex].Id.Value != blockIndex)
            {
                throw new InvalidOperationException(
                    $"Block at index {blockIndex} has ID {Blocks[blockIndex].Id.Value}.");
            }
        }

        var valuesInScope = new HashSet<PineVirtualValueId>();
        HashSet<PineValue>? caseLiterals = null;

        foreach (var block in Blocks)
        {
            valuesInScope.Clear();

            foreach (var parameter in block.Parameters)
                valuesInScope.Add(parameter);

            foreach (var operation in block.Operations)
            {
                if (operation.Instruction.Kind is StackInstructionKind.Local_Set_Sparse)
                {
                    throw new InvalidOperationException(
                        "Sparse local transfers are only used in lowered VM instructions.");
                }

                foreach (var input in operation.Inputs)
                {
                    if (!valuesInScope.Contains(input))
                    {
                        throw new InvalidOperationException(
                            $"Block {block.Id.Value} uses a virtual value before its definition.");
                    }
                }

                foreach (var result in operation.Results)
                {
                    if (!valuesInScope.Add(result))
                    {
                        throw new InvalidOperationException(
                            $"Virtual value {result.Value} is defined more than once.");
                    }
                }
            }

            if (block.Terminator is PineControlFlowTerminator.Switch switchTerminator)
            {
                if (switchTerminator.Cases.IsDefault)
                {
                    throw new InvalidOperationException(
                        $"Switch in block {block.Id.Value} has no cases.");
                }

                caseLiterals ??= [];
                caseLiterals.Clear();

                foreach (var switchCase in switchTerminator.Cases)
                {
                    if (!caseLiterals.Add(switchCase.Literal))
                    {
                        throw new InvalidOperationException(
                            $"Switch in block {block.Id.Value} contains duplicate case literals.");
                    }
                }
            }

            foreach (var (target, arguments) in Successors(block.Terminator))
            {
                if ((uint)target.Value >= (uint)Blocks.Length)
                {
                    throw new InvalidOperationException(
                        $"Block {block.Id.Value} targets missing block {target.Value}.");
                }

                var targetBlock = Blocks[target.Value];

                if (arguments.Length != targetBlock.Parameters.Length)
                {
                    throw new InvalidOperationException(
                        $"Edge {block.Id.Value} -> {target.Value} supplies {arguments.Length} arguments " +
                        $"for {targetBlock.Parameters.Length} parameters.");
                }

                if (target == Entry && target.Value <= block.Id.Value && arguments.Length is not 0)
                {
                    throw new InvalidOperationException(
                        $"Loop edge {block.Id.Value} -> {target.Value} carries a non-empty evaluation stack.");
                }
            }
        }
    }

    /// <summary>
    /// Forwards edges through blocks that materialize a constant Boolean solely for an
    /// immediately following Boolean conditional.
    /// </summary>
    public PineControlFlowGraph ForwardConstantBooleanBranches()
        => ForwardConstantBooleanBranches(null);

    private PineControlFlowGraph ForwardConstantBooleanBranches(OptimizationContext? context)
    {
        var graph = this;

        while (graph.TryForwardConstantBooleanBranch(context) is { } optimized)
        {
            graph = optimized;
        }

        return graph;
    }

    private PineControlFlowGraph? TryForwardConstantBooleanBranch(OptimizationContext? context)
    {
        var predecessors = context?.GetPredecessors(this) ?? BuildPredecessors();

        foreach (var conditionalBlock in Blocks)
        {
            if (conditionalBlock.Operations.Length is not 0 ||
                conditionalBlock.Terminator is not PineControlFlowTerminator.ConditionalJump conditional ||
                conditional.Literal is not { } comparedLiteral ||
                !comparedLiteral.Equals(PineKernelValues.TrueValue) &&
                !comparedLiteral.Equals(PineKernelValues.FalseValue) ||
                conditionalBlock.Parameters.Length is 0)
            {
                continue;
            }

            var forwardedArguments = conditionalBlock.Parameters[..^1];

            if (!conditional.FallThroughArguments.SequenceEqual(forwardedArguments) ||
                !conditional.BranchArguments.SequenceEqual(forwardedArguments) ||
                !predecessors.TryGetValue(conditionalBlock.Id, out var conditionalPredecessors) ||
                conditionalPredecessors.Count < 2)
            {
                continue;
            }

            var providerTargets = new Dictionary<PineBlockId, PineBlockId>();
            var valid = true;

            foreach (var providerId in conditionalPredecessors.Distinct())
            {
                var provider = Blocks[providerId.Value];

                if (provider.Id == Entry ||
                    provider.Operations is not
                    [
                    {
                        Instruction.Kind: StackInstructionKind.Push_Literal,
                        Instruction.Literal: { } booleanLiteral,
                        Inputs.Length: 0,
                        Results.Length: 1
                    } pushBoolean
                    ] ||
                    !PineValueInProcess.AreEqual(booleanLiteral, PineKernelValues.TrueValue) &&
                    !PineValueInProcess.AreEqual(booleanLiteral, PineKernelValues.FalseValue) ||
                    provider.Terminator is not PineControlFlowTerminator.Jump
                    {
                        Target: var jumpTarget,
                        Arguments: var jumpArguments
                    } ||
                    jumpTarget != conditionalBlock.Id ||
                    jumpArguments.Length != provider.Parameters.Length + 1 ||
                    !jumpArguments[..^1].SequenceEqual(provider.Parameters) ||
                    jumpArguments[^1] != pushBoolean.Results[0] ||
                    !predecessors.TryGetValue(provider.Id, out var providerPredecessors) ||
                    providerPredecessors.Count is 0)
                {
                    valid = false;
                    break;
                }

                var comparisonMatches =
                    PineValueInProcess.AreEqual(booleanLiteral, comparedLiteral);

                providerTargets.Add(
                    provider.Id,
                    comparisonMatches ? conditional.Branch : conditional.FallThrough);
            }

            if (!valid ||
                providerTargets.Count != conditionalPredecessors.Distinct().Count() ||
                providerTargets.Keys.Any(
                    providerId =>
                    predecessors[providerId].Any(
                        predecessorId =>
                        providerTargets.ContainsKey(predecessorId) ||
                        predecessorId == conditionalBlock.Id)) ||
                providerTargets.Values.Any(
                    target => target == conditionalBlock.Id || providerTargets.ContainsKey(target)))
            {
                continue;
            }

            var removedBlocks =
                providerTargets.Keys
                .Append(conditionalBlock.Id)
                .ToHashSet();

            var rewrittenBlocks =
                Blocks
                .Where(block => !removedBlocks.Contains(block.Id))
                .Select(
                    block =>
                    block with
                    {
                        Terminator =
                        RedirectTargets(
                            block.Terminator,
                            target =>
                            providerTargets.TryGetValue(target, out var forwardedTarget)
                            ?
                            forwardedTarget
                            :
                            target)
                    })
                .ToImmutableArray();

            if (TryOrderForFallthrough(rewrittenBlocks) is not { } orderedBlocks ||
                TryRemapBlockIds(orderedBlocks) is not { } candidate)
            {
                continue;
            }

            try
            {
                candidate.Validate(context);
            }
            catch (InvalidOperationException)
            {
                continue;
            }

            return candidate;
        }

        return null;
    }

    private ImmutableArray<PineBasicBlock>? TryOrderForFallthrough(
        ImmutableArray<PineBasicBlock> blocks)
    {
        var blockById = blocks.ToDictionary(block => block.Id);
        var requiredNextByBlock = new Dictionary<PineBlockId, PineBlockId>();
        var requiredPreviousByBlock = new Dictionary<PineBlockId, PineBlockId>();

        foreach (var block in blocks)
        {
            if (RequiredFallthroughTarget(block.Terminator) is not { } requiredNext)
            {
                continue;
            }

            if (!blockById.ContainsKey(requiredNext) ||
                requiredPreviousByBlock.TryGetValue(requiredNext, out var existingPrevious) &&
                existingPrevious != block.Id)
            {
                return null;
            }

            requiredNextByBlock.Add(block.Id, requiredNext);
            requiredPreviousByBlock[requiredNext] = block.Id;
        }

        if (requiredPreviousByBlock.ContainsKey(Entry))
        {
            return null;
        }

        var heads =
            blocks
            .Where(block => !requiredPreviousByBlock.ContainsKey(block.Id))
            .OrderBy(block => block.Id == Entry ? 0 : 1)
            .ThenBy(block => block.Id.Value)
            .ToArray();

        var ordered = ImmutableArray.CreateBuilder<PineBasicBlock>(blocks.Length);
        var visited = new HashSet<PineBlockId>();

        foreach (var head in heads)
        {
            var current = head;

            while (visited.Add(current.Id))
            {
                ordered.Add(current);

                if (!requiredNextByBlock.TryGetValue(current.Id, out var next))
                {
                    break;
                }

                current = blockById[next];
            }
        }

        return ordered.Count == blocks.Length ? ordered.MoveToImmutable() : null;
    }

    private Dictionary<PineBlockId, List<PineBlockId>> BuildPredecessors()
    {
        var predecessors = new Dictionary<PineBlockId, List<PineBlockId>>();

        foreach (var block in Blocks)
        {
            foreach (var (target, _) in Successors(block.Terminator))
            {
                if (!predecessors.TryGetValue(target, out var sources))
                {
                    sources = [];
                    predecessors.Add(target, sources);
                }

                sources.Add(block.Id);
            }
        }

        return predecessors;
    }

    private PineControlFlowGraph? TryRemapBlockIds(ImmutableArray<PineBasicBlock> blocks)
    {
        var newIdByOldId =
            blocks
            .Select((block, index) => (block.Id, NewId: new PineBlockId(index)))
            .ToDictionary(item => item.Id, item => item.NewId);

        if (!newIdByOldId.TryGetValue(Entry, out var newEntry))
        {
            return null;
        }

        PineBlockId Remap(PineBlockId oldId) =>
            newIdByOldId.TryGetValue(oldId, out var newId)
            ?
            newId
            :
            throw new InvalidOperationException($"Removed block {oldId.Value} is still referenced.");

        return
            new PineControlFlowGraph(
                newEntry,
                [
                .. blocks
                .Select(
                    block =>
                    block with
                    {
                        Id = Remap(block.Id),
                        Terminator = RedirectTargets(block.Terminator, Remap)
                    })
                ]);
    }

    private static PineBlockId? RequiredFallthroughTarget(
        PineControlFlowTerminator terminator) =>
        terminator switch
        {
            PineControlFlowTerminator.Jump { IsFallThrough: true } jump =>
            jump.Target,

            PineControlFlowTerminator.ConditionalJump conditional =>
            conditional.FallThrough,

            PineControlFlowTerminator.Switch switchTerminator =>
            switchTerminator.FallThrough,

            PineControlFlowTerminator.Invoke invoke =>
            invoke.Continuation,

            PineControlFlowTerminator.ValueMap valueMap =>
            valueMap.FallThrough,

            PineControlFlowTerminator.Return or
            PineControlFlowTerminator.Jump or
            PineControlFlowTerminator.TailInvoke =>
            null,

            _ =>
            throw new NotImplementedException(
                "RequiredFallthroughTarget does not handle terminator variant: " + terminator.GetType().Name)
        };

    private static PineControlFlowTerminator RedirectTargets(
        PineControlFlowTerminator terminator,
        Func<PineBlockId, PineBlockId> redirect) =>
        terminator switch
        {
            PineControlFlowTerminator.Return returnTerminator =>
            returnTerminator,

            PineControlFlowTerminator.Jump jump =>
            jump with { Target = redirect(jump.Target) },

            PineControlFlowTerminator.ConditionalJump conditional =>
            conditional with
            {
                FallThrough = redirect(conditional.FallThrough),
                Branch = redirect(conditional.Branch)
            },

            PineControlFlowTerminator.Switch switchTerminator =>
            switchTerminator with
            {
                FallThrough = redirect(switchTerminator.FallThrough),
                Cases =
                [
                .. switchTerminator.Cases.Select(
                    switchCase => switchCase with { Target = redirect(switchCase.Target) })
                ]
            },

            PineControlFlowTerminator.Invoke invoke =>
            invoke with { Continuation = redirect(invoke.Continuation) },

            PineControlFlowTerminator.ValueMap valueMap =>
            valueMap with
            {
                FallThrough = redirect(valueMap.FallThrough),
                Fallback = redirect(valueMap.Fallback)
            },

            PineControlFlowTerminator.TailInvoke tailInvoke =>
            tailInvoke,

            _ =>
            throw new NotImplementedException(
                "RedirectTargets does not handle terminator variant: " +
                terminator.GetType().Name)
        };

    // Count the instructions lowering would emit for an already validated graph.
    // A null result means the count exceeded the budget; the remaining blocks need not be scanned.
    internal int? CountStackInstructionsUpTo(int budget)
    {
        var count = 0;

        foreach (var block in Blocks)
        {
            var terminatorCount = TerminatorInstructionCount(block.Terminator);

            if (terminatorCount > budget - count)
            {
                return null;
            }

            count += terminatorCount;

            var operations = block.Operations.AsSpan();

            if (FusedLengthComparison(block) is not null)
            {
                operations = operations[..^1];
            }

            for (var index = 0; index < operations.Length;)
            {
                if (count == budget)
                {
                    return null;
                }

                index = FusedOperationEnd(operations, index, out _, out _);
                count++;
            }
        }

        return count;
    }

    private static BigInteger? FusedLengthComparison(PineBasicBlock block)
    {
        if (block.Terminator is not PineControlFlowTerminator.ConditionalJump conditional ||
            block.Operations is not { Length: > 0 } operations ||
            operations[^1] is not
            {
                Inputs.Length: 1,
                Results.Length: 1
            } lengthOperation ||
            conditional.FallThroughArguments.Contains(lengthOperation.Results[0]) ||
            conditional.BranchArguments.Contains(lengthOperation.Results[0]))
        {
            return null;
        }

        return lengthOperation.Instruction.Kind switch
        {
            StackInstructionKind.Length_Equal_Const when conditional.Literal.Equals(PineKernelValues.TrueValue) =>
            lengthOperation.Instruction.IntegerLiteral,

            StackInstructionKind.Length =>
            IntegerEncoding.ParseSignedIntegerStrict(conditional.Literal).IsOkOrNullable(),

            _ =>
            null
        };
    }

    // Find one fused instruction's input range without constructing its operands.
    private static int FusedOperationEnd(
        ReadOnlySpan<PineControlFlowOperation> operations,
        int start,
        out int? popCount,
        out bool sparseTransfer)
    {
        var first = operations[start].Instruction;
        var next = start + 1;
        popCount = first.PopCount;
        sparseTransfer = false;

        switch (first.Kind)
        {
            case StackInstructionKind.Local_Get:
                while (next < operations.Length &&
                    operations[next].Instruction.Kind is StackInstructionKind.Local_Get)
                {
                    next++;
                }

                break;

            case StackInstructionKind.Local_Get_Skip_Head_Const:
                while (next < operations.Length &&
                    operations[next].Instruction is { Kind: StackInstructionKind.Local_Get_Skip_Head_Const } load &&
                    first.SkipCount == load.SkipCount)
                {
                    next++;
                }

                break;

            case StackInstructionKind.Local_Int_Add_Const:
                while (next < operations.Length &&
                    operations[next].Instruction is { Kind: StackInstructionKind.Local_Int_Add_Const } add &&
                    first.IntegerLiteral == add.IntegerLiteral)
                {
                    next++;
                }

                break;

            case StackInstructionKind.Pop or StackInstructionKind.Local_Set:
                var localCount = first.Kind is StackInstructionKind.Local_Set ? first.LocalIndices.Length : 0;
                var consumed = popCount ?? 0;

                while (next < operations.Length)
                {
                    var instruction = operations[next].Instruction;

                    if (instruction.Kind is StackInstructionKind.Local_Set)
                    {
                        // The next store sees the stack after the preceding pops. It can
                        // extend a dense transfer only when it starts at the next depth.
                        sparseTransfer |= first.Kind is StackInstructionKind.Pop || consumed != localCount;
                        localCount += instruction.LocalIndices.Length;
                    }
                    else if (instruction.Kind is not StackInstructionKind.Pop)
                    {
                        break;
                    }

                    consumed = checked(consumed + (instruction.PopCount ?? 0));
                    next++;
                }

                if (next != start + 1)
                    popCount = consumed;

                break;
        }

        return next;
    }

    private static StackInstruction EmitFusedOperation(
        ReadOnlySpan<PineControlFlowOperation> operations,
        int? popCount,
        bool sparseTransfer)
    {
        var first = operations[0].Instruction;

        if (sparseTransfer)
        {
            var writes = ImmutableArray.CreateBuilder<StackInstruction.LocalStackWrite>();
            var consumed = 0;

            foreach (var operation in operations)
            {
                var instruction = operation.Instruction;

                if (instruction.Kind is StackInstructionKind.Local_Set)
                {
                    for (var depth = 0; depth < instruction.LocalIndices.Length; depth++)
                        writes.Add(new(instruction.LocalIndices[depth], checked(consumed + depth)));
                }

                consumed += instruction.PopCount ?? 0;
            }

            return StackInstruction.Local_Set_Sparse(writes.ToImmutable(), popCount!.Value);
        }

        if (first.Kind is StackInstructionKind.Local_Get && first.LocalIndices.IsDefaultOrEmpty)
        {
            throw new InvalidOperationException("Local get without indices.");
        }

        ImmutableArray<int>.Builder? indices = null;

        foreach (var operation in operations[1..])
        {
            var instruction = operation.Instruction;

            if (instruction.Kind is StackInstructionKind.Pop)
            {
                continue;
            }

            if (instruction.Kind is StackInstructionKind.Local_Get && instruction.LocalIndices.IsDefaultOrEmpty)
            {
                throw new InvalidOperationException("Local get without indices.");
            }

            indices ??= first.LocalIndices.ToBuilder();
            indices.AddRange(instruction.LocalIndices);
        }

        return first.Kind switch
        {
            StackInstructionKind.Local_Get =>
            StackInstruction.Local_Get(indices?.ToImmutable() ?? first.LocalIndices),

            StackInstructionKind.Local_Set when indices is not null =>
            StackInstruction.Local_Set(indices.ToImmutable(), popCount ?? 0),

            StackInstructionKind.Local_Set when popCount != first.PopCount =>
            first with { PopCount = popCount },

            StackInstructionKind.Pop when popCount != first.PopCount =>
            StackInstruction.PopMultiple(popCount!.Value),

            _ when indices is not null =>
            first with { LocalIndices = indices.ToImmutable() },

            _ =>
            first
        };
    }

    /// <summary>
    /// Assigns physical instruction offsets after the graph has been validated.
    /// This is the only place where sequential stack instructions are created from the graph.
    /// </summary>
    public ImmutableArray<StackInstruction> LowerToStackInstructions() =>
        LowerToStackInstructions(new int[Blocks.Length + 1]);

    private ImmutableArray<StackInstruction> LowerToStackInstructions(int[] offsets)
    {
        Validate();

        var loweredOperationsByBlock =
            new Dictionary<PineBlockId, (ImmutableArray<StackInstruction> Operations, BigInteger? FusedLength)>();

        var loweredOperations = ImmutableArray.CreateBuilder<StackInstruction>();
        var instructionCount = 0;

        foreach (var block in Blocks)
        {
            var fusedLength = FusedLengthComparison(block);
            var operations = block.Operations.AsSpan();

            if (fusedLength is not null)
            {
                operations = operations[..^1];
            }

            for (var index = 0; index < operations.Length;)
            {
                var next = FusedOperationEnd(operations, index, out var popCount, out var sparseTransfer);
                loweredOperations.Add(EmitFusedOperation(operations[index..next], popCount, sparseTransfer));
                index = next;
            }

            loweredOperationsByBlock.Add(block.Id, (loweredOperations.ToImmutable(), fusedLength));
            offsets[block.Id.Value] = instructionCount;

            instructionCount += loweredOperations.Count + TerminatorInstructionCount(block.Terminator);
            loweredOperations.Clear();
        }

        offsets[^1] = instructionCount;
        var result = ImmutableArray.CreateBuilder<StackInstruction>(instructionCount);

        foreach (var block in Blocks)
        {
            var (operations, fusedLength) = loweredOperationsByBlock[block.Id];

            foreach (var operation in operations)
            {
                result.Add(operation);
            }

            switch (block.Terminator)
            {
                case PineControlFlowTerminator.Return returned:
                    result.Add(
                        returned.ValueCount == 1
                        ?
                        StackInstruction.Return
                        :
                        StackInstruction.Return with { TakeCount = returned.ValueCount });

                    break;

                case PineControlFlowTerminator.Jump jump:
                    if (!jump.IsFallThrough)
                    {
                        result.Add(
                            StackInstruction.Jump_Unconditional(
                                offsets[jump.Target.Value] - result.Count));
                    }
                    else if (jump.Target.Value != block.Id.Value + 1)
                    {
                        throw new InvalidOperationException(
                            $"Implicit edge from block {block.Id.Value} is not a fall-through edge.");
                    }

                    break;

                case PineControlFlowTerminator.ConditionalJump conditional:
                    result.Add(
                        fusedLength is { } length
                        ?
                        StackInstruction.Jump_If_Length_Equal(
                            offset: offsets[conditional.Branch.Value] - result.Count,
                            length: length)
                        :
                        StackInstruction.Jump_If_Equal(
                            offset: offsets[conditional.Branch.Value] - result.Count,
                            literal: conditional.Literal));

                    if (conditional.FallThrough.Value != block.Id.Value + 1)
                    {
                        throw new InvalidOperationException(
                            $"Conditional fall-through from block {block.Id.Value} is not laid out next.");
                    }

                    break;

                case PineControlFlowTerminator.Switch switchTerminator:
                    if (switchTerminator.Kind is PineSwitchKind.SliceSkipVarEqual)
                    {
                        result.Add(
                            StackInstruction.Switch_Jump_If_Slice_Skip_Var_Equal_Const(
                                [
                                .. switchTerminator.Cases.Select(
                                    switchCase =>
                                    new SliceSwitchCase(
                                        switchCase.Literal,
                                        offsets[switchCase.Target.Value] - result.Count))
                                ],
                                skipCountMultiplier: switchTerminator.SkipCountMultiplier));
                    }
                    else
                    {
                        result.Add(
                            new StackInstruction(
                                StackInstructionKind.Switch_Jump_If_Equal_Const,
                                SwitchJumpTable:
                                switchTerminator.Cases
                                .ToImmutableDictionary(
                                    switchCase => switchCase.Literal,
                                    switchCase => offsets[switchCase.Target.Value] - result.Count)));
                    }

                    if (switchTerminator.FallThrough.Value != block.Id.Value + 1)
                    {
                        throw new InvalidOperationException(
                            $"Switch fall-through from block {block.Id.Value} is not laid out next.");
                    }

                    break;

                case PineControlFlowTerminator.ValueMap valueMap:
                    result.Add(
                        StackInstruction.Select_Value_Const(
                            valueMap.Map,
                            jumpOffset: offsets[valueMap.Fallback.Value] - result.Count));

                    if (valueMap.FallThrough.Value != block.Id.Value + 1)
                    {
                        throw new InvalidOperationException(
                            $"Value map fall-through from block {block.Id.Value} is not laid out next.");
                    }

                    break;

                case PineControlFlowTerminator.Invoke invoke:
                    result.Add(invoke.Instruction);

                    if (invoke.Continuation.Value != block.Id.Value + 1)
                    {
                        throw new InvalidOperationException(
                            $"Invoke continuation from block {block.Id.Value} is not laid out next.");
                    }

                    break;

                case PineControlFlowTerminator.TailInvoke tailInvoke:
                    result.Add(tailInvoke.InvokeInstruction);
                    result.Add(StackInstruction.Return);
                    break;

                default:
                    throw new NotImplementedException(
                        "LowerToStackInstructions does not handle terminator variant: " +
                        block.Terminator.GetType().Name);
            }
        }

        return result.MoveToImmutable();
    }

    internal static SuccessorEnumerable Successors(PineControlFlowTerminator terminator) => new(terminator);

    internal readonly record struct Successor(
        PineBlockId Target,
        ImmutableArray<PineVirtualValueId> Arguments,
        PineValue? MatchingLiteral = null)
    {
        public void Deconstruct(out PineBlockId target, out ImmutableArray<PineVirtualValueId> arguments)
        {
            target = Target;
            arguments = Arguments;
        }
    }

    internal readonly struct SuccessorEnumerable(PineControlFlowTerminator terminator)
    {
        public int Count =>
            terminator switch
            {
                PineControlFlowTerminator.Return or PineControlFlowTerminator.TailInvoke => 0,
                PineControlFlowTerminator.Jump or PineControlFlowTerminator.Invoke => 1,
                PineControlFlowTerminator.ConditionalJump or PineControlFlowTerminator.ValueMap => 2,
                PineControlFlowTerminator.Switch choice => choice.Cases.Length + 1,

                _ =>
                throw new NotImplementedException("Successors does not handle: " + terminator.GetType().Name)
            };

        public Enumerator GetEnumerator() => new(terminator);

        public struct Enumerator(PineControlFlowTerminator terminator)
        {
            private int _index;

            public Successor Current { get; private set; }

            public bool MoveNext()
            {
                switch (terminator)
                {
                    case PineControlFlowTerminator.Return:
                    case PineControlFlowTerminator.TailInvoke:
                        return false;

                    case PineControlFlowTerminator.Jump jump:
                        if (_index > 0)
                            return false;

                        Current = new(jump.Target, jump.Arguments);
                        break;

                    case PineControlFlowTerminator.ConditionalJump conditional:
                        if (_index > 1)
                            return false;

                        Current =
                            _index == 0
                            ?
                            new(conditional.FallThrough, conditional.FallThroughArguments)
                            :
                            new(conditional.Branch, conditional.BranchArguments, conditional.Literal);

                        break;

                    case PineControlFlowTerminator.Switch switchTerminator:
                        if (_index > switchTerminator.Cases.Length)
                            return false;

                        if (_index == 0)
                        {
                            Current = new(switchTerminator.FallThrough, switchTerminator.Arguments);
                        }
                        else
                        {
                            var @case = switchTerminator.Cases[_index - 1];

                            Current =
                                new(
                                    @case.Target,
                                    switchTerminator.Arguments,
                                    switchTerminator.Kind is PineSwitchKind.Equal ? @case.Literal : null);
                        }

                        break;

                    case PineControlFlowTerminator.ValueMap valueMap:
                        if (_index > 1)
                            return false;

                        Current =
                            _index == 0
                            ?
                            new(valueMap.FallThrough, [.. valueMap.Arguments, valueMap.Result])
                            :
                            new(valueMap.Fallback, valueMap.Arguments);

                        break;

                    case PineControlFlowTerminator.Invoke invoke:
                        if (_index > 0)
                            return false;

                        Current = new(invoke.Continuation, invoke.Arguments);
                        break;

                    default:
                        throw new NotImplementedException(
                            "Successors does not handle terminator variant: " +
                            terminator.GetType().Name);
                }

                _index++;
                return true;
            }
        }
    }

    private static ImmutableArray<PineVirtualValueId> PopVirtualValues(
        List<PineVirtualValueId> stack,
        int count,
        PineBlockId blockId)
    {
        if (stack.Count < count)
        {
            throw new InvalidOperationException(
                $"Virtual-value stack underflow in block {blockId.Value}.");
        }

        var first = stack.Count - count;
        var result = stack.Skip(first).ToImmutableArray();
        stack.RemoveRange(first, count);
        return result;
    }

    private static int TerminatorInstructionCount(PineControlFlowTerminator terminator) =>
        terminator switch
        {
            PineControlFlowTerminator.Return => 1,
            PineControlFlowTerminator.Jump jump => jump.IsFallThrough ? 0 : 1,
            PineControlFlowTerminator.ConditionalJump => 1,
            PineControlFlowTerminator.Switch => 1,
            PineControlFlowTerminator.ValueMap => 1,
            PineControlFlowTerminator.Invoke => 1,
            PineControlFlowTerminator.TailInvoke => 2,

            _ =>
            throw new NotImplementedException(
                "TerminatorInstructionCount does not handle terminator variant: " +
                terminator.GetType().Name)
        };
}

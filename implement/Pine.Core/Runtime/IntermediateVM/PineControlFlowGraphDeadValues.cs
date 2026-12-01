using System;
using System.Collections.Generic;
using System.Collections.Immutable;

namespace Pine.Core.Runtime.IntermediateVM;

public sealed partial record PineControlFlowGraph
{
    /// <summary>
    /// Projects the evaluation stack onto values needed by computations, local writes and control
    /// transfers, retaining any producers that could fail or otherwise have observable effects.
    /// </summary>
    public PineControlFlowGraph EliminateDiscardedStackValues(int parameterCount)
        => EliminateDiscardedStackValues(parameterCount, null);

    private PineControlFlowGraph EliminateDiscardedStackValues(int parameterCount, OptimizationContext? context)
    {
        Validate(context);

        var initializedAtEntry = DefinitelyInitializedLocals(parameterCount, context);
        var demand = new StackValueDemand();

        foreach (var parameter in Blocks[Entry.Value].Parameters)
            demand.Require(new(Entry, parameter));

        var stack = new List<PineVirtualValueId>();

        foreach (var block in Blocks)
        {
            stack.Clear();
            stack.AddRange(block.Parameters);
            var initialized = initializedAtEntry[block.Id.Value]?.Clone() ?? default;

            void Require(ImmutableArray<PineVirtualValueId> values)
            {
                foreach (var value in values)
                    demand.Require(new(block.Id, value));
            }

            void RequireTop(int count)
            {
                for (var depth = 1; depth <= count; depth++)
                    demand.Require(new(block.Id, stack[^depth]));
            }

            foreach (var operation in block.Operations)
            {
                var instruction = operation.Instruction;

                if (instruction.Kind is StackInstructionKind.Local_Set)
                {
                    // A store may peek without popping, or pop more entries than it stores.
                    RequireTop(instruction.LocalIndices.Length);
                }
                else if (IsIndependentLocalLoad(instruction))
                {
                    for (var index = 0; index < operation.Results.Length; index++)
                    {
                        if (!initialized.Contains(instruction.LocalIndices[index]))
                            demand.Require(new(block.Id, operation.Results[index]));
                    }
                }
                else if (operation.Results is [var output] && IsDiscardable(instruction))
                {
                    demand.DependsOn(new(block.Id, output), operation.Inputs);
                }
                else if (instruction.Kind is not StackInstructionKind.Pop)
                {
                    Require(operation.Inputs);
                    Require(operation.Results);
                }

                stack.RemoveRange(stack.Count - operation.Inputs.Length, operation.Inputs.Length);
                stack.AddRange(operation.Results);
                AddWrittenLocals(instruction, ref initialized);
            }

            switch (block.Terminator)
            {
                case PineControlFlowTerminator.Return returned:
                    RequireTop(returned.ValueCount);
                    break;

                case PineControlFlowTerminator.ConditionalJump:
                    RequireTop(1);
                    break;

                case PineControlFlowTerminator.Switch choice:
                    RequireTop(choice.PopCount);
                    break;

                case PineControlFlowTerminator.Invoke invoke:
                    Require(invoke.Inputs);
                    // Calls still execute and their result arity is fixed by the calling convention.
                    Require(invoke.Arguments[^StackInstruction.GetStackEffect(invoke.Instruction).PushCount..]);
                    break;

                case PineControlFlowTerminator.TailInvoke tail:
                    RequireTop(StackInstruction.GetStackEffect(tail.InvokeInstruction).PopCount);
                    break;

                case PineControlFlowTerminator.ValueMap map:
                    demand.Require(new(block.Id, map.Input));
                    demand.Require(new(block.Id, map.Result));
                    break;

                case PineControlFlowTerminator.Jump:
                    break;

                default:
                    throw new NotImplementedException(
                        "EliminateDiscardedStackValues does not handle terminator variant: " +
                        block.Terminator.GetType().Name);
            }

            foreach (var (target, arguments) in Successors(block.Terminator))
            {
                var parameters = Blocks[target.Value].Parameters;

                // Every predecessor must supply the same projected stack layout. Likewise,
                // all outgoing edges carrying a value share its physical stack position.
                for (var index = 0; index < arguments.Length; index++)
                    demand.Link(new(block.Id, arguments[index]), new(target, parameters[index]));
            }
        }

        demand.Propagate();

        var blocks = RewriteBlocks(block => ProjectStack(block, demand));

        var result = blocks == Blocks ? this : this with { Blocks = blocks };
        result.Validate(context);
        return result;
    }

    private static PineBasicBlock ProjectStack(PineBasicBlock block, StackValueDemand demand)
    {
        ImmutableArray<PineVirtualValueId> Keep(ImmutableArray<PineVirtualValueId> values)
        {
            var firstDiscard = 0;

            while (firstDiscard < values.Length && demand.Contains(new(block.Id, values[firstDiscard])))
                firstDiscard++;

            if (firstDiscard == values.Length)
                return values;

            var kept = values[..firstDiscard].ToBuilder();

            for (var index = firstDiscard + 1; index < values.Length; index++)
            {
                if (demand.Contains(new(block.Id, values[index])))
                    kept.Add(values[index]);
            }

            return kept.ToImmutable();
        }

        var operations = new OperationBuilder(block.Operations);

        foreach (var operation in block.Operations)
        {
            var instruction = operation.Instruction;
            var inputs = Keep(operation.Inputs);
            var results = Keep(operation.Results);

            if (instruction.Kind is StackInstructionKind.Pop ||
                !operation.Results.IsEmpty && results.IsEmpty)
            {
                // A removed producer can still have inputs from a producer that must execute.
                if (!inputs.IsEmpty)
                {
                    operations.Add(
                        inputs == operation.Inputs && instruction.Kind is StackInstructionKind.Pop
                        ?
                        operation
                        :
                        new(StackInstruction.PopMultiple(inputs.Length), inputs, []));
                }

                continue;
            }

            if (results != operation.Results)
            {
                var locals = ImmutableArray.CreateBuilder<int>(results.Length);

                for (var index = 0; index < operation.Results.Length; index++)
                {
                    if (demand.Contains(new(block.Id, operation.Results[index])))
                        locals.Add(instruction.LocalIndices[index]);
                }

                instruction = instruction with { LocalIndices = locals.MoveToImmutable() };
            }

            if (inputs != operation.Inputs && instruction.Kind is StackInstructionKind.Local_Set)
                instruction = instruction with { PopCount = inputs.Length };

            operations.Add(
                instruction == operation.Instruction && inputs == operation.Inputs && results == operation.Results
                ?
                operation
                :
                new(instruction, inputs, results));
        }

        var rewritten = operations.Build(block);
        var parameters = Keep(block.Parameters);

        var terminator =
            block.Terminator switch
            {
                PineControlFlowTerminator.Jump jump when Keep(jump.Arguments) is var arguments &&
                    arguments != jump.Arguments =>
                jump with { Arguments = arguments },

                PineControlFlowTerminator.ConditionalJump conditional when Keep(conditional.FallThroughArguments) is var fallThrough &&
                    Keep(conditional.BranchArguments) is var branch &&
                    (fallThrough != conditional.FallThroughArguments || branch != conditional.BranchArguments) =>
                conditional with { FallThroughArguments = fallThrough, BranchArguments = branch },

                PineControlFlowTerminator.Switch choice when Keep(choice.Arguments) is var arguments &&
                    arguments != choice.Arguments =>
                choice with { Arguments = arguments },

                PineControlFlowTerminator.Invoke invoke when Keep(invoke.Arguments) is var arguments &&
                    arguments != invoke.Arguments =>
                invoke with { Arguments = arguments },

                PineControlFlowTerminator.ValueMap map when Keep(map.Arguments) is var arguments &&
                    arguments != map.Arguments =>
                map with { Arguments = arguments },

                PineControlFlowTerminator.Jump or PineControlFlowTerminator.ConditionalJump or
                PineControlFlowTerminator.Switch or PineControlFlowTerminator.Invoke or
                PineControlFlowTerminator.ValueMap or PineControlFlowTerminator.Return or
                PineControlFlowTerminator.TailInvoke =>
                block.Terminator,

                _ =>
                throw new NotImplementedException(
                    "ProjectStack does not handle terminator variant: " + block.Terminator.GetType().Name)
            };

        return
            parameters == block.Parameters && ReferenceEquals(terminator, block.Terminator)
            ?
            rewritten
            :
            rewritten with { Parameters = parameters, Terminator = terminator };
    }

    private readonly record struct BlockValue(PineBlockId Block, PineVirtualValueId Value);

    private sealed class StackValueDemand
    {
        private readonly HashSet<BlockValue> _required = [];

        private readonly Queue<BlockValue> _pending = [];

        private readonly Dictionary<BlockValue, List<BlockValue>> _linked = [];

        private readonly Dictionary<BlockValue, ImmutableArray<PineVirtualValueId>> _operands = [];

        public bool Contains(BlockValue value) => _required.Contains(value);

        public void Require(BlockValue value)
        {
            if (_required.Add(value))
                _pending.Enqueue(value);
        }

        public void Link(BlockValue argument, BlockValue parameter)
        {
            AddLink(argument, parameter);
            AddLink(parameter, argument);
        }

        private void AddLink(BlockValue source, BlockValue target)
        {
            if (!_linked.TryGetValue(source, out var links))
                _linked.Add(source, links = []);

            links.Add(target);
        }

        public void DependsOn(BlockValue result, ImmutableArray<PineVirtualValueId> operands)
        {
            if (!operands.IsEmpty)
                _operands.Add(result, operands);
        }

        public void Propagate()
        {
            while (_pending.TryDequeue(out var value))
            {
                if (_linked.TryGetValue(value, out var links))
                {
                    foreach (var link in links)
                        Require(link);
                }

                if (_operands.TryGetValue(value, out var inputs))
                {
                    foreach (var input in inputs)
                        Require(new(value.Block, input));
                }
            }
        }
    }

    private static bool IsIndependentLocalLoad(StackInstruction instruction) =>
        instruction.Kind is StackInstructionKind.Local_Get ||
        instruction.Kind is StackInstructionKind.Local_Get_Skip_Head_Const && instruction.SkipCount is not null;

    private static bool IsDiscardable(StackInstruction instruction) =>
        instruction.Kind switch
        {
            StackInstructionKind.Head_Generic or
            StackInstructionKind.Length =>
            true,

            StackInstructionKind.Push_Literal =>
            instruction.Literal is not null,

            StackInstructionKind.Skip_Head_Const =>
            instruction.SkipCount is not null,

            StackInstructionKind.Length_Equal_Const =>
            instruction.IntegerLiteral is not null,

            StackInstructionKind.Build_List =>
            instruction.TakeCount is >= 0,

            StackInstructionKind.Build_List_With_Prefix =>
            instruction.TakeCount is >= 0 && instruction.Literal?.ListItemsOrNull() is not null,

            _ =>
            false
        };

    private LocalSet?[] DefinitelyInitializedLocals(int parameterCount, OptimizationContext? context = null) =>
        context?.GetInitializedLocals(this, parameterCount) ?? ComputeDefinitelyInitializedLocals(parameterCount);

    private LocalSet?[] ComputeDefinitelyInitializedLocals(int parameterCount, GraphSummary? summary = null)
    {
        System.ArgumentOutOfRangeException.ThrowIfNegative(parameterCount);
        var atEntry = new LocalSet?[Blocks.Length];
        var parameters = new LocalSet();

        for (var local = 0; local < parameterCount; local++)
            parameters.Add(local);

        atEntry[Entry.Value] = parameters;

        var pending = new Queue<PineBlockId>();
        var queued = new bool[Blocks.Length];
        queued[Entry.Value] = true;
        pending.Enqueue(Entry);
        var initialized = new LocalSet();

        while (pending.TryDequeue(out var id))
        {
            queued[id.Value] = false;
            initialized.CopyFrom(atEntry[id.Value]!.Value);

            if (summary is not null)
                initialized.UnionWith(summary.Blocks[id.Value].Written);

            else
            {
                foreach (var operation in Blocks[id.Value].Operations)
                    AddWrittenLocals(operation.Instruction, ref initialized);
            }

            foreach (var (target, _) in Successors(Blocks[id.Value].Terminator))
            {
                if (target == Entry)
                {
                    continue;
                }

                var previous = atEntry[target.Value];

                if (previous is { } incoming)
                {
                    if (!incoming.IntersectWith(initialized))
                        continue;

                    atEntry[target.Value] = incoming;
                }
                else
                    atEntry[target.Value] = initialized.Clone();

                if (!queued[target.Value])
                {
                    queued[target.Value] = true;
                    pending.Enqueue(target);
                }
            }
        }

        return atEntry;
    }
}

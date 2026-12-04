using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

namespace Pine.Core.Runtime.IntermediateVM;

public sealed partial record PineControlFlowGraph
{
    /// <summary>
    /// Splices a compiled callee into one invocation, giving its locals and virtual values
    /// independent namespaces. The caller's stack below the arguments stays live throughout
    /// the callee, including across its local loop back-edges.
    /// </summary>
    public PineControlFlowGraph InlineInvocation(
        PineBlockId invocationBlock,
        PineControlFlowGraph callee,
        int callerParameterCount,
        int calleeParameterCount)
    {
        Validate();
        callee.Validate();

        var callBlock = Blocks[invocationBlock.Value];

        if (callBlock.Terminator is not PineControlFlowTerminator.Invoke call)
        {
            throw new ArgumentException("Block does not end in an invocation.", nameof(invocationBlock));
        }

        if (callee.Entry != callee.Blocks[0].Id ||
            callee.Blocks[0].Parameters.Length is not 0 ||
            call.Inputs.Length != calleeParameterCount ||
            callee.Blocks.Any(block => block.Terminator is PineControlFlowTerminator.TailInvoke))
        {
            throw new ArgumentException("Callee cannot be spliced into this invocation.", nameof(callee));
        }

        var baseStack = call.Arguments[..^StackInstruction.GetStackEffect(call.Instruction).PushCount];
        var baseDepth = baseStack.Length;

        var nextValue = MaximumVirtualValueId() + 1;

        var localOffset =
            Blocks
            .SelectMany(block => block.Operations.Select(operation => operation.Instruction))
            .Where(instruction => IsLocalInstruction(instruction.Kind))
            .SelectMany(instruction => instruction.LocalIndices)
            .DefaultIfEmpty(callerParameterCount - 1)
            .Max() + 1;

        var valueOffset = nextValue;

        nextValue += callee.MaximumVirtualValueId() + 1;

        var localBase = Math.Max(localOffset, callerParameterCount);
        var oldToNew = new Dictionary<PineBlockId, PineBlockId>();
        var inserted = ImmutableArray.CreateBuilder<PineBasicBlock>();

        for (var index = 0; index < callee.Blocks.Length; index++)
        {
            oldToNew.Add(callee.Blocks[index].Id, new PineBlockId(Blocks.Length + index));
        }

        PineVirtualValueId RemapValue(PineVirtualValueId value) => new(value.Value + valueOffset);

        ImmutableArray<PineVirtualValueId> RemapValues(ImmutableArray<PineVirtualValueId> values) =>
            [.. values.Select(RemapValue)];

        foreach (var block in callee.Blocks)
        {
            var prefix =
                Enumerable.Range(0, baseDepth)
                .Select(_ => new PineVirtualValueId(nextValue++))
                .ToImmutableArray();

            ImmutableArray<PineVirtualValueId> EdgeArguments(ImmutableArray<PineVirtualValueId> arguments) =>
                [.. prefix, .. RemapValues(arguments)];

            var operations = RelocateOperations(block.Operations, localBase, RemapValues);

            PineControlFlowTerminator terminator;

            switch (block.Terminator)
            {
                case PineControlFlowTerminator.Return returned:
                    var stack = block.Parameters.ToList();

                    foreach (var operation in block.Operations)
                    {
                        var popCount = StackInstruction.GetStackEffect(operation.Instruction).PopCount;
                        stack.RemoveRange(stack.Count - popCount, popCount);
                        stack.AddRange(operation.Results);
                    }

                    if (stack.Count != returned.ValueCount)
                    {
                        throw new InvalidOperationException(
                            "Inlined callee return stack does not match its return count.");
                    }

                    terminator =
                        new PineControlFlowTerminator.Jump(
                            call.Continuation,
                            EdgeArguments([.. stack]),
                            IsFallThrough: false);

                    break;

                case PineControlFlowTerminator.Invoke invoke:
                    terminator =
                        invoke with
                        {
                            Continuation = oldToNew[invoke.Continuation],
                            Arguments = EdgeArguments(invoke.Arguments),
                            Inputs = RemapValues(invoke.Inputs)
                        };

                    break;

                case PineControlFlowTerminator.TailInvoke:
                    throw new InvalidOperationException("A tail invocation cannot be inlined.");

                default:
                    terminator = RelocateBranch(block.Terminator, id => oldToNew[id], EdgeArguments, RemapValue);
                    break;
            }

            inserted.Add(
                new PineBasicBlock(
                    oldToNew[block.Id],
                    [.. prefix, .. RemapValues(block.Parameters)],
                    operations,
                    terminator));
        }

        var setup = callBlock.Operations.ToBuilder();

        if (calleeParameterCount > 0)
        {
            setup.Add(
                new PineControlFlowOperation(
                    StackInstruction.Local_Set(
                        [.. Enumerable.Range(localBase, calleeParameterCount).Reverse()]),
                    [],
                    []));

            setup.Add(
                new PineControlFlowOperation(
                    StackInstruction.PopMultiple(calleeParameterCount),
                    call.Inputs,
                    []));
        }

        var rewrittenCall =
            callBlock with
            {
                Operations = setup.ToImmutable(),
                Terminator =
                new PineControlFlowTerminator.Jump(
                    oldToNew[callee.Entry],
                    baseStack,
                    IsFallThrough: true)
            };

        var ordered = ImmutableArray.CreateBuilder<PineBasicBlock>(Blocks.Length + inserted.Count);

        foreach (var block in Blocks)
        {
            ordered.Add(block.Id == invocationBlock ? rewrittenCall : block);

            if (block.Id == invocationBlock)
            {
                ordered.AddRange(inserted);
            }
        }

        var result =
            TryRemapBlockIds(ordered.ToImmutable()) ??
            throw new InvalidOperationException("Inlining removed the entry block.");

        result.Validate();
        return result;
    }

    private static bool IsLocalInstruction(StackInstructionKind kind) =>
        kind is
        StackInstructionKind.Local_Get or
        StackInstructionKind.Local_Get_Skip_Head_Const or
        StackInstructionKind.Local_Set or
        StackInstructionKind.Local_Set_Literal or
        StackInstructionKind.Local_Int_Add_Const;

    private static ImmutableArray<PineControlFlowOperation> RelocateOperations(
        ImmutableArray<PineControlFlowOperation> operations,
        int localOffset,
        Func<ImmutableArray<PineVirtualValueId>, ImmutableArray<PineVirtualValueId>> mapValues) =>
        [
        .. operations.Select(
            operation => operation with
            {
                Instruction = ShiftLocal(operation.Instruction, localOffset),
                Inputs = mapValues(operation.Inputs),
                Results = mapValues(operation.Results)
            })
        ];

    private static PineControlFlowTerminator RelocateBranch(
        PineControlFlowTerminator terminator,
        Func<PineBlockId, PineBlockId> mapBlock,
        Func<ImmutableArray<PineVirtualValueId>, ImmutableArray<PineVirtualValueId>> mapEdge,
        Func<PineVirtualValueId, PineVirtualValueId> mapValue) =>
        terminator switch
        {
            PineControlFlowTerminator.Jump jump =>
            jump with { Target = mapBlock(jump.Target), Arguments = mapEdge(jump.Arguments) },

            PineControlFlowTerminator.ConditionalJump branch =>
            branch with
            {
                FallThrough = mapBlock(branch.FallThrough),
                Branch = mapBlock(branch.Branch),
                FallThroughArguments = mapEdge(branch.FallThroughArguments),
                BranchArguments = mapEdge(branch.BranchArguments)
            },

            PineControlFlowTerminator.Switch branches =>
            branches with
            {
                FallThrough = mapBlock(branches.FallThrough),
                Cases = [.. branches.Cases.Select(item => item with { Target = mapBlock(item.Target) })],
                Arguments = mapEdge(branches.Arguments)
            },

            PineControlFlowTerminator.ValueMap map =>
            map with
            {
                FallThrough = mapBlock(map.FallThrough),
                Fallback = mapBlock(map.Fallback),
                Arguments = mapEdge(map.Arguments),
                Input = mapValue(map.Input),
                Result = mapValue(map.Result)
            },

            _ =>
            throw new ArgumentException("Expected a branch, not " + terminator.GetType().Name, nameof(terminator)),
        };

    private static StackInstruction ShiftLocal(StackInstruction instruction, int offset) =>
        IsLocalInstruction(instruction.Kind)
        ?
        instruction with { LocalIndices = [.. instruction.LocalIndices.Select(index => index + offset)] }
        :
        instruction;
}

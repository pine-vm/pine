using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Immutable;
using System.Numerics;

namespace Pine.Core.Runtime.IntermediateVM;

public sealed partial record PineControlFlowGraph
{
    internal PineControlFlowGraph FoldLengthPredicates()
    {
        ImmutableArray<PineBasicBlock>.Builder? updated = null;

        for (var index = 0; index < Blocks.Length; index++)
        {
            var block = Blocks[index];
            var folded = FoldLengthPredicates(block);

            if (!ReferenceEquals(folded, block))
                (updated ??= Blocks.ToBuilder())[index] = folded;
        }

        return updated is null ? this : this with { Blocks = updated.MoveToImmutable() };
    }

    private static PineBasicBlock FoldLengthPredicates(PineBasicBlock block)
    {
        ImmutableArray<PineControlFlowOperation>.Builder? operations = null;
        var start = 0;

        for (var index = 0; index + 1 < block.Operations.Length; index++)
        {
            var operation = block.Operations[index];

            if (operation is not { Instruction.Kind: StackInstructionKind.Length, Results.Length: 1 } ||
                block.Operations[index + 1] is not { Inputs.Length: 1 } comparison ||
                comparison.Inputs[0] != operation.Results[0] ||
                comparison.Instruction.Kind is
                not (StackInstructionKind.Equal_Binary_Const or StackInstructionKind.Not_Equal_Binary_Const) ||
                comparison.Instruction.Literal is not { } literal ||
                IntegerEncoding.ParseSignedIntegerStrict(literal.Evaluate()).IsOkOrNullable() is not { } length)
            {
                continue;
            }

            operations ??= ImmutableArray.CreateBuilder<PineControlFlowOperation>(block.Operations.Length);
            operations.AddRange(block.Operations.AsSpan()[start..index]);

            var negate = comparison.Instruction.Kind == StackInstructionKind.Not_Equal_Binary_Const;

            operations.Add(
                operation with
                {
                    Instruction = StackInstruction.Length_Equal_Const(length),
                    Results = negate ? operation.Results : comparison.Results
                });

            if (negate)
            {
                operations.Add(
                    comparison with { Instruction = StackInstruction.Equal_Binary_Const(PineKernelValues.FalseValue) });
            }

            index++;
            start = index + 1;
        }

        operations?.AddRange(block.Operations.AsSpan()[start..]);

        if (block.Operations is { Length: > 0 } &&
            block.Operations[^1] is { Instruction.Kind: StackInstructionKind.Length, Results.Length: 1 } last &&
            TryGetLengthBranch(block.Terminator, last.Results[0]) is { } predicate)
        {
            operations ??= block.Operations.ToBuilder();
            operations[^1] = last with { Instruction = StackInstruction.Length_Equal_Const(predicate.Length) };
            return block with { Operations = operations.ToImmutable(), Terminator = predicate.Branch };
        }

        return operations is null ? block : block with { Operations = operations.ToImmutable() };
    }

    private static (BigInteger Length, PineControlFlowTerminator.ConditionalJump Branch)? TryGetLengthBranch(
        PineControlFlowTerminator terminator, PineVirtualValueId lengthValue)
    {
        switch (terminator)
        {
            case PineControlFlowTerminator.ConditionalJump branch
            when !branch.FallThroughArguments.Contains(lengthValue) && !branch.BranchArguments.Contains(lengthValue):
                return
                    IntegerEncoding.ParseSignedIntegerStrict(branch.Literal).IsOkOrNullable() is { } length
                    ?
                    (length, branch with { Literal = PineKernelValues.TrueValue })
                    :
                    null;

            case PineControlFlowTerminator.Switch { Kind: PineSwitchKind.Equal, Cases.Length: 1 } choice
            when !choice.Arguments.Contains(lengthValue):
                return
                    IntegerEncoding.ParseSignedIntegerStrict(choice.Cases[0].Literal).IsOkOrNullable() is
                    { } switchLength
                    ?
                    (switchLength,
                    new(
                        choice.FallThrough,
                        choice.Cases[0].Target,
                        choice.Arguments,
                        choice.Arguments,
                        PineKernelValues.TrueValue))
                    :
                    null;

            case PineControlFlowTerminator.ConditionalJump:
            case PineControlFlowTerminator.Switch:
            case PineControlFlowTerminator.Return:
            case PineControlFlowTerminator.Jump:
            case PineControlFlowTerminator.Invoke:
            case PineControlFlowTerminator.ValueMap:
            case PineControlFlowTerminator.TailInvoke:
                return null;

            default:
                throw new NotImplementedException(
                    nameof(TryGetLengthBranch) + " does not handle terminator variant: " + terminator.GetType().Name);
        }
    }
}

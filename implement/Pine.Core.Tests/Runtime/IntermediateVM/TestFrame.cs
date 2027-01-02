using Pine.Core.CodeAnalysis;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Numerics;

using Kind = Pine.Core.Runtime.IntermediateVM.StackInstructionKind;

namespace Pine.Core.Tests;

// Independent reference assembler for tests written as compiler fragments.
internal static class TestFrame
{
    internal static StackFrameInstructions Create(
        StaticFunctionInterface parameters,
        IReadOnlyList<StackInstruction> instructions,
        PineValueClass? trackEnvConstraint = null,
        ReturnValueLayout? returnLayout = null)
    {
        var locals = StackFrameInstructions.ComputeLocalsCount(instructions, parameters);

        if (instructions.Any(
            op => op.Kind is Kind.Local_Int_Add_Const or Kind.Local_Get_Skip_Head_Const &&
                op.LocalIndices.Length > 1))
        {
            instructions = ExpandLocalBatches(instructions);
        }

        var addressed = new StackInstruction[instructions.Count];
        var size = checked(locals + Layout(instructions, locals, addressed));

        for (var i = 0; i < addressed.Length; ++i)
            addressed[i] ??= new StackInstruction(Kind.Clear_Slots, TakeCount: 0) { Slots = new([], []) };

        return new(parameters, addressed, size, locals, size, trackEnvConstraint, returnLayout);
    }

    private static List<StackInstruction> ExpandLocalBatches(IReadOnlyList<StackInstruction> instructions)
    {
        var positions = new int[instructions.Count + 1];
        var expanded = new List<StackInstruction>();

        for (var i = 0; i < instructions.Count; ++i)
        {
            positions[i] = expanded.Count;
            var op = instructions[i];

            if (op.Kind is Kind.Local_Int_Add_Const or Kind.Local_Get_Skip_Head_Const)
            {
                foreach (var local in op.LocalIndices)
                    expanded.Add(op with { LocalIndices = [local] });
            }
            else
                expanded.Add(op);
        }

        positions[^1] = expanded.Count;

        for (var i = 0; i < instructions.Count; ++i)
        {
            var op = instructions[i];
            int Map(int offset) => positions[i + offset] - positions[i];

            if (op.JumpOffset is { } jump)
                expanded[positions[i]] = op with { JumpOffset = Map(jump) };

            if (op.SwitchJumpTable is { } table)
            {
                expanded[positions[i]] =
                    op with { SwitchJumpTable = table.ToImmutableDictionary(p => p.Key, p => Map(p.Value)) };
            }

            if (!op.SliceSwitchCases.IsDefault)
            {
                expanded[positions[i]] =
                    op with
                    {
                        SliceSwitchCases =
                        [
                        .. op.SliceSwitchCases.Select(c => c with { JumpOffset = Map(c.JumpOffset) })
                        ]
                    };
            }
        }

        return expanded;
    }

    private static StackInstruction Bind(
        StackInstruction operation, int first, int top, StackInstruction.OperandArity effect)
    {
        static ImmutableArray<int> Range(int first, int count) => [.. Enumerable.Range(first, count)];

        static StackInstruction Copy(ImmutableArray<int> inputs, ImmutableArray<int> outputs) =>
            new(Kind.Copy_Slots, TakeCount: inputs.Length) { Slots = new(inputs, outputs) };

        return operation.Kind switch
        {
            Kind.Local_Get => Copy(operation.LocalIndices, Range(top, operation.LocalIndices.Length)),
            Kind.Local_Set => Copy([.. operation.LocalIndices.Select((_, i) => top - 1 - i)], operation.LocalIndices),

            Kind.Local_Set_Literal =>
            new StackInstruction(Kind.Load_Literal, Literal: operation.Literal)
            {
                Slots = new([], operation.LocalIndices)
            },

            Kind.Local_Get_Skip_Head_Const =>
            StackInstruction.Skip_Head_Const(operation.SkipCount!.Value) with
            { Slots = new([operation.SingleLocalIndex], [top]) },

            Kind.Local_Int_Add_Const =>
            StackInstruction.Int_Add_Const(operation.IntegerLiteral!.Value) with
            { Slots = new([operation.SingleLocalIndex], operation.LocalIndices) },

            Kind.Push_Literal => operation with { Kind = Kind.Load_Literal, Slots = new([], [first]) },

            Kind.Pop =>
            new StackInstruction(Kind.Clear_Slots, TakeCount: effect.InputCount)
            {
                Slots = new(Range(first, effect.InputCount), [])
            },

            _ =>
            operation with { Slots = new(Range(first, effect.InputCount), Range(first, effect.OutputCount)) }
        };
    }

    /// <summary>
    /// Computes the maximum stack depth required by a sequence of instructions.
    /// </summary>
    /// <param name="instructions">The instructions to analyze.</param>
    public static int ComputeMaxStackUsage(
        IReadOnlyList<StackInstruction> instructions) =>
        Layout(instructions, 0, null);

    private static int Layout(
        IReadOnlyList<StackInstruction> instructions,
        int locals,
        StackInstruction[]? addressed)
    {
        if (instructions.Count == 0)
            return 0;

        IEnumerable<(int Index, int? PushCount)> GetSuccessors(
            int instructionIndex)
        {
            var inst = instructions[instructionIndex];

            switch (inst.Kind)
            {
                case StackInstructionKind.Return:
                    yield break;

                case StackInstructionKind.Jump_Const:

                    yield return (
                        instructionIndex +
                        (inst.JumpOffset ?? throw new InvalidOperationException(
                            $"Jump without offset at {instructionIndex}.")), null);

                    break;

                case StackInstructionKind.Jump_If_Equal_Const:
                case StackInstructionKind.Jump_If_Length_Equal_Const:

                    // fall-through
                    yield return (instructionIndex + 1, null);

                    yield return (
                        instructionIndex +
                        (inst.JumpOffset ?? throw new InvalidOperationException(
                            $"Jump without offset at {instructionIndex}.")), null);

                    break;

                case StackInstructionKind.List_Find:
                case StackInstructionKind.List_Map_Find:
                    yield return (instructionIndex + 1, 0);
                    yield return (instructionIndex + inst.JumpOffset!.Value, StackInstruction.GetArity(inst).OutputCount);
                    break;

                case StackInstructionKind.Select_Value_Const:
                    if (inst.Literal is not null || inst.ValueMap is not { Count: 0 })
                        yield return (instructionIndex + 1, 1);

                    if (inst.JumpOffset is { } fallbackOffset)
                        yield return (instructionIndex + fallbackOffset, 0);

                    break;

                case StackInstructionKind.Switch_Jump_If_Equal_Const:
                case StackInstructionKind.Switch_Jump_If_Slice_Skip_Var_Equal_Const:

                    yield return (instructionIndex + 1, null);

                    foreach (var switchCase in StackInstruction.EnumerateSwitchCases(inst))
                    {
                        yield return (instructionIndex + switchCase.Value, null);
                    }

                    break;

                default:

                    // ordinary instruction
                    yield return (instructionIndex + 1, null);
                    break;
            }
        }

        var stackEffects =
            instructions.Select(StackInstruction.GetArity).ToArray();

        var stackDepthIn = new int?[instructions.Count]; // stack height *before* executing i

        var worklist = new Stack<int>();

        stackDepthIn[0] = 0;
        worklist.Push(0);

        var maxDepth = 0;

        while (worklist.Count > 0)
        {
            var instructionIndex = worklist.Pop();

            var stackEffect =
                stackEffects[instructionIndex];

            var inDepth =
                stackDepthIn[instructionIndex]!.Value;

            if (stackEffect.InputCount < 0 || stackEffect.OutputCount < 0)
                throw new InvalidOperationException($"Negative operand count at instruction {instructionIndex}.");

            var delta =
                -stackEffect.InputCount + stackEffect.OutputCount;

            var outDepth = checked(inDepth + delta);

            if (inDepth < stackEffect.InputCount ||
                instructions[instructionIndex] is { Kind: StackInstructionKind.Local_Set } set &&
                set.LocalIndices.Length > inDepth)
            {
                throw new InvalidOperationException($"Stack under-flow at instruction {instructionIndex}.");
            }

            if (addressed is not null)
            {
                var top = checked(locals + inDepth);
                var instruction = instructions[instructionIndex];
                var first = top - stackEffect.InputCount;
                addressed[instructionIndex] = Bind(instruction, first, top, stackEffect);
            }

            maxDepth = Math.Max(maxDepth, outDepth);

            foreach (var (successorIndex, pushCount) in GetSuccessors(instructionIndex))
            {
                if (successorIndex >= instructions.Count)
                    continue;

                var successorDepth =
                    pushCount is { } pushes ? inDepth - stackEffect.InputCount + pushes : outDepth;

                if (stackDepthIn[successorIndex] is null)
                {
                    stackDepthIn[successorIndex] = successorDepth;
                    worklist.Push(successorIndex);
                }
                else if (stackDepthIn[successorIndex] != successorDepth)
                {
                    // Byte-code would be ill-formed; surface a clear error.
                    throw new InvalidOperationException(
                        $"Inconsistent stack depth at {successorIndex} " +
                        $"({stackDepthIn[successorIndex]} vs {successorDepth}).");
                }
            }
        }

        return maxDepth;
    }


    private static StackInstruction? TryFuse(ReadOnlySpan<PineControlFlowOperation> operations)
    {
        var first = operations[0].Instruction;

        if (operations.Length > 1 && first.Kind is Kind.Pop or Kind.Local_Set)
        {
            var writes = ImmutableArray.CreateBuilder<int>();
            var consumed = 0;

            foreach (var operation in operations)
            {
                var instruction = operation.Instruction;

                if (instruction.Kind is StackInstructionKind.Local_Set)
                {
                    if (writes.Count != consumed)
                        return null;

                    writes.AddRange(instruction.LocalIndices);
                }

                consumed += instruction.PopCount ?? 0;
            }

            if (writes.Count == 0)
                return StackInstruction.PopMultiple(consumed);

            return StackInstruction.Local_Set(writes.ToImmutable(), consumed);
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

            _ when indices is not null =>
            first with { LocalIndices = indices.ToImmutable() },

            _ =>
            first
        };
    }

    internal static ImmutableArray<StackInstruction> LowerToStackInstructions(this PineControlFlowGraph graph)
    {
        graph.Validate();
        var offsets = new int[graph.Blocks.Length + 1];

        var loweredOperationsByBlock =
            new Dictionary<PineBlockId, (ImmutableArray<StackInstruction> Operations, BigInteger? FusedLength)>();

        var loweredOperations = ImmutableArray.CreateBuilder<StackInstruction>();
        var instructionCount = 0;

        foreach (var block in graph.Blocks)
        {
            var fusedLength = PineControlFlowGraph.FusedLengthComparison(block);
            var operations = block.Operations.AsSpan();

            if (fusedLength is not null)
            {
                operations = operations[..^1];
            }

            for (var index = 0; index < operations.Length;)
            {
                var next = PineControlFlowGraph.LogicalOperationEnd(operations, index);

                if (TryFuse(operations[index..next]) is { } fused)
                    loweredOperations.Add(fused);

                else
                {
                    foreach (var operation in operations[index..next])
                        loweredOperations.Add(operation.Instruction);
                }

                index = next;
            }

            loweredOperationsByBlock.Add(block.Id, (loweredOperations.ToImmutable(), fusedLength));
            offsets[block.Id.Value] = instructionCount;

            instructionCount +=
                loweredOperations.Count + PineControlFlowGraph.TerminatorInstructionCount(block.Terminator);

            loweredOperations.Clear();
        }

        offsets[^1] = instructionCount;
        var result = ImmutableArray.CreateBuilder<StackInstruction>(instructionCount);

        void EmitInvocation(StackInstruction instruction)
        {
            if (instruction.Kind == Kind.List_Map_Find)
            {
                result.Add(instruction with { JumpOffset = 2 });
                result.Add(StackInstruction.Push_Literal(Pine.Core.PineLanguage.PineValue.EmptyList));
            }
            else
                result.Add(instruction);
        }

        foreach (var block in graph.Blocks)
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
                    EmitInvocation(invoke.Instruction);

                    if (invoke.Continuation.Value != block.Id.Value + 1)
                    {
                        throw new InvalidOperationException(
                            $"Invoke continuation from block {block.Id.Value} is not laid out next.");
                    }

                    break;

                case PineControlFlowTerminator.TailInvoke tailInvoke:
                    EmitInvocation(tailInvoke.InvokeInstruction);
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
}

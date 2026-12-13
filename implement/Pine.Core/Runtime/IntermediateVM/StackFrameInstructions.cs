using Pine.Core.CodeAnalysis;
using System;
using System.Collections.Generic;
using System.Linq;

namespace Pine.Core.Runtime.IntermediateVM;

/// <summary>
/// Describes the compiled instructions and metadata for executing one stack frame in the intermediate VM.
/// </summary>
public record StackFrameInstructions
{
    /// <summary>The parameter layout exposed as locals when the frame starts.</summary>
    public StaticFunctionInterface Parameters { get; init; }

    /// <summary>The logical instructions used for persistence, diagnostics and work counts.</summary>
    public IReadOnlyList<StackInstruction> Instructions
    {
        get;
        init
        {
            field = value;
            LocalsCount = ComputeLocalsCount(value, Parameters);
        }
    }

    internal IndexedInstruction[] Code { get; private init; } = [];

    internal InstructionOperands Operands { get; private init; } = null!;

    /// <summary>Optional environment constraint associated with this instruction variant.</summary>
    public PineValueClass? TrackEnvConstraint { get; init; }

    /// <summary>The canonical reconstruction recipe for the frame's return slots.</summary>
    public ReturnValueLayout ReturnLayout { get; init; } = ReturnValueLayout.Canonical;

    // Adjacent returns can interpret identical slot counts through different canonical recipes.
    internal bool CanForwardReturn(int instructionPointer, ReturnValueLayout invocationLayout) =>
        instructionPointer + 1 < Code.Length &&
        Code[instructionPointer + 1].Kind is StackInstructionKind.Return &&
        ReturnLayout.Equals(invocationLayout);

    /// <summary>Constructs a frame and computes its resource requirements.</summary>
    public StackFrameInstructions(
        StaticFunctionInterface Parameters,
        IReadOnlyList<StackInstruction> Instructions,
        PineValueClass? TrackEnvConstraint = null,
        ReturnValueLayout? returnLayout = null)
    {
        this.Parameters = Parameters;
        this.Instructions = Instructions;
        this.TrackEnvConstraint = TrackEnvConstraint;
        ReturnLayout = returnLayout ?? ReturnValueLayout.Canonical;
    }

    internal StackFrameInstructions(
        StaticFunctionInterface parameters,
        IReadOnlyList<StackInstruction> instructions,
        PineValueClass? trackEnvConstraint,
        int localsCount,
        int maxStackUsage)
        : this(parameters, instructions, trackEnvConstraint)
    {
        if (localsCount < LocalsCount || maxStackUsage < MaxStackUsage)
            throw new InvalidOperationException("Serialized frame is smaller than its instruction layout.");

        if (localsCount != LocalsCount)
            LocalsCount = localsCount;

        MaxStackUsage = maxStackUsage;
    }

    /// <summary>Deconstructs a frame into its parameter layout, instructions, and constraint.</summary>
    public void Deconstruct(
        out StaticFunctionInterface Parameters,
        out IReadOnlyList<StackInstruction> Instructions,
        out PineValueClass? TrackEnvConstraint)
    {
        Parameters = this.Parameters;
        Instructions = this.Instructions;
        TrackEnvConstraint = this.TrackEnvConstraint;
    }

    /// <summary>
    /// Total number of locals required to execute this frame, including parameter locals.
    /// </summary>
    public int LocalsCount
    {
        get;
        init
        {
            field = value;
            Code = new IndexedInstruction[Instructions.Count];
            Operands = new();
            MaxStackUsage = Layout(Instructions, value, this);
        }
    }

    /// <summary>
    /// Maximum evaluation-stack depth required by these instructions.
    /// </summary>
    public int MaxStackUsage { init; get; }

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
        StackFrameInstructions? frame)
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
            instructions.Select(StackInstruction.GetStackEffect).ToArray();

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

            if (stackEffect.PopCount < 0 || stackEffect.PushCount < 0)
                throw new InvalidOperationException($"Negative operand count at instruction {instructionIndex}.");

            var delta =
                -stackEffect.PopCount + stackEffect.PushCount;

            var outDepth = checked(inDepth + delta);

            if (inDepth < stackEffect.PopCount ||
                instructions[instructionIndex] is { Kind: StackInstructionKind.Local_Set } set &&
                set.LocalIndices.Length > inDepth)
            {
                throw new InvalidOperationException($"Stack under-flow at instruction {instructionIndex}.");
            }

            if (frame is not null)
            {
                var top = checked(locals + inDepth);
                var instruction = instructions[instructionIndex];
                var last = top - 1;
                var previous = top - 2;

                // Entering the consumer from a different edge must still use its ordinary slots.
                var forwardLoad =
                    instruction.Kind is StackInstructionKind.Local_Get &&
                    instructionIndex + 1 < instructions.Count &&
                    CanForwardLoad(instructions[instructionIndex + 1].Kind) &&
                    stackEffects[instructionIndex + 1].PopCount is 1 or 2 &&
                    instruction.LocalIndices.Length <= stackEffects[instructionIndex + 1].PopCount;

                if (forwardLoad)
                {
                    last = instruction.LocalIndices[^1];
                    previous = instruction.LocalIndices.Length == 2 ? instruction.LocalIndices[0] : top - 1;
                }

                // Only straight-line producers can bypass an immediately consuming store.
                var store =
                    stackEffect.PushCount == 1 &&
                    instruction.Kind is not (StackInstructionKind.Local_Get or StackInstructionKind.Local_Get_Skip_Head_Const
                        or StackInstructionKind.Select_Value_Const) &&
                    !PineControlFlowGraph.IsInvocation(instruction.Kind) &&
                    instructionIndex + 1 < instructions.Count &&
                    instructions[instructionIndex + 1] is
                    { Kind: StackInstructionKind.Local_Set, PopCount: 1, LocalIndices: [var local] }
                    ?
                    local
                    :
                    -1;

                var (immediate, data) = frame.Operands.Encode(instruction);

                frame.Code[instructionIndex] =
                    new(
                        instruction.Kind,
                        top - stackEffect.PopCount,
                        last,
                        previous,
                        forwardLoad ? IndexedInstruction.ForwardLoad : store,
                        immediate,
                        data);
            }

            if (instructions[instructionIndex] is { Kind: StackInstructionKind.Local_Set_Sparse } transfer)
            {
                foreach (var write in transfer.SparseLocalWrites)
                {
                    if (write.Depth >= inDepth)
                    {
                        throw new InvalidOperationException(
                            $"Sparse local write beyond stack depth at {instructionIndex}.");
                    }
                }
            }

            maxDepth = Math.Max(maxDepth, outDepth);

            foreach (var (successorIndex, pushCount) in GetSuccessors(instructionIndex))
            {
                if (successorIndex >= instructions.Count)
                    continue;

                var successorDepth =
                    pushCount is { } pushes ? inDepth - stackEffect.PopCount + pushes : outDepth;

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

    private static bool CanForwardLoad(StackInstructionKind kind) =>
        kind is not (StackInstructionKind.Local_Set or StackInstructionKind.Local_Set_Sparse or
            StackInstructionKind.Pop or StackInstructionKind.Return or StackInstructionKind.Build_List or
            StackInstructionKind.Build_List_With_Prefix or StackInstructionKind.Prepend_List_Items or
            StackInstructionKind.Append_List_Items or StackInstructionKind.Invoke_StackFrame_Const or
            StackInstructionKind.Eval_Multi);

    /// <summary>
    /// Computes the number of locals required for a frame based on its parameter layout and local instructions.
    /// </summary>
    /// <param name="instructions">The instructions to analyze.</param>
    /// <param name="parameters">The parameter layout that occupies the initial locals.</param>
    public static int ComputeLocalsCount(
        IReadOnlyList<StackInstruction> instructions,
        StaticFunctionInterface parameters)
    {
        var aggregateMax = parameters.ParamsPaths.Count;

        for (var i = 0; i < instructions.Count; i++)
            aggregateMax = IncludeLocals(aggregateMax, instructions[i], i);

        return aggregateMax;
    }

    internal static int IncludeLocals(int count, StackInstruction instruction, int index)
    {
        if (instruction.Kind is StackInstructionKind.Local_Set_Sparse)
        {
            if (instruction.SparseLocalWrites.IsDefaultOrEmpty || instruction.PopCount is not >= 0)
                throw new InvalidOperationException($"Invalid sparse local transfer at {index}.");

            foreach (var write in instruction.SparseLocalWrites)
            {
                if (write.LocalIndex < 0 || write.Depth < 0)
                    throw new InvalidOperationException($"Invalid sparse local write at {index}.");

                count = Math.Max(count, checked(write.LocalIndex + 1));
            }
        }
        else if (instruction.Kind is StackInstructionKind.Local_Get or
            StackInstructionKind.Local_Get_Skip_Head_Const or
            StackInstructionKind.Local_Set or
            StackInstructionKind.Local_Set_Literal or
            StackInstructionKind.Local_Int_Add_Const)
        {
            if (instruction.LocalIndices.IsDefaultOrEmpty)
                throw new InvalidOperationException($"Local instruction without indices at {index}.");

            foreach (var local in instruction.LocalIndices)
            {
                if (local < 0)
                    throw new InvalidOperationException($"Invalid local index at {index}.");

                count = Math.Max(count, checked(local + 1));
            }
        }

        return count;
    }

    /// <inheritdoc/>
    public virtual bool Equals(StackFrameInstructions? other)
    {
        if (ReferenceEquals(this, other))
            return true;

        if (other is not { } notNull)
            return false;

        if (!other.Parameters.Equals(Parameters))
            return false;

        return
            Instructions.Count == notNull.Instructions.Count &&
            Instructions.SequenceEqual(notNull.Instructions);
    }

    /// <inheritdoc/>
    public override int GetHashCode()
    {
        var hashCode = new HashCode();

        hashCode.Add(Parameters);

        foreach (var item in Instructions)
        {
            hashCode.Add(item.GetHashCode());
        }

        return hashCode.ToHashCode();
    }
}

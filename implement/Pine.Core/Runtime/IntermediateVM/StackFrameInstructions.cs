using Pine.Core.CodeAnalysis;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Threading;

namespace Pine.Core.Runtime.IntermediateVM;

/// <summary>
/// Describes the compiled instructions and metadata for executing one stack frame in the intermediate VM.
/// </summary>
public record StackFrameInstructions
{
    /// <summary>Arguments occupy the first slots at entry.</summary>
    public StaticFunctionInterface Parameters { get; }

    private IReadOnlyList<StackInstruction>? _listing;

    /// <summary>On-demand disassembly, one entry per executable opcode, with identical offsets.</summary>
    public IReadOnlyList<StackInstruction> Instructions =>
        Volatile.Read(ref _listing) ?? LazyInitializer.EnsureInitialized(ref _listing, Disassemble);

    private IReadOnlyList<StackInstruction> Disassemble() =>
        Array.AsReadOnly(Array.ConvertAll(Code, Operands.Decode));

    internal IndexedInstruction[] Code { get; }

    internal InstructionOperands Operands { get; }

    /// <summary>Number of reference slots allocated by this program.</summary>
    public int SlotCount { get; }

    /// <summary>Number of unboxed bit-pattern slots allocated by this program.</summary>
    public int WordSlotCount { get; }

    /// <summary>Number of slots for block-spanning bindings and arguments.</summary>
    public int LocalSlotCount { get; }

    /// <summary>Uncoalesced storage cost used only by work counters.</summary>
    public int LogicalSlotCount { get; }

    /// <summary>Optional environment constraint associated with this instruction variant.</summary>
    public PineValueClass? TrackEnvConstraint { get; init; }

    /// <summary>The canonical reconstruction recipe for the frame's return slots.</summary>
    public ReturnValueLayout ReturnLayout { get; init; } = ReturnValueLayout.Canonical;

    // Adjacent returns can interpret identical slot counts through different canonical recipes.
    internal bool CanForwardReturn(int instructionPointer, ReturnValueLayout invocationLayout) =>
        instructionPointer + 1 < Code.Length &&
        Code[instructionPointer + 1].Opcode is VmOpcode.Return &&
        Code[instructionPointer + 1].LogicalCount == 1 &&
        (invocationLayout.SlotCount == 0 || Code[instructionPointer + 1].Input0 == Code[instructionPointer].Destination) &&
        ReturnLayout.Equals(invocationLayout);

    internal StackFrameInstructions(
        StaticFunctionInterface parameters,
        PineValueClass? constraint,
        ReturnValueLayout returns,
        int logicalSlotCount,
        int localSlotCount,
        int slotCount,
        IndexedInstruction[] code,
        InstructionOperands operands,
        int wordSlotCount = 0)
    {
        Parameters = parameters;
        TrackEnvConstraint = constraint;
        ReturnLayout = returns;
        LogicalSlotCount = logicalSlotCount;
        LocalSlotCount = localSlotCount;
        SlotCount = slotCount;
        WordSlotCount = wordSlotCount;
        Code = code;
        Operands = operands;
    }

    /// <summary>Assembles a program with explicit operands. No stack heights are inferred.</summary>
    public StackFrameInstructions(
        StaticFunctionInterface parameters,
        IReadOnlyList<StackInstruction> instructions,
        int slotCount,
        int localSlotCount,
        int logicalSlotCount,
        PineValueClass? trackEnvConstraint = null,
        ReturnValueLayout? returnLayout = null,
        int wordSlotCount = 0)
        : this(parameters, trackEnvConstraint, returnLayout ?? ReturnValueLayout.Canonical, logicalSlotCount,
            localSlotCount, slotCount, new IndexedInstruction[instructions.Count], new(), wordSlotCount)
    {
        if (localSlotCount < parameters.ParamsPaths.Count || slotCount < localSlotCount ||
            logicalSlotCount < 0 || wordSlotCount < 0)
        {
            throw new FormatException("Invalid frame slot counts.");
        }

        for (var pc = 0; pc < instructions.Count; ++pc)
        {
            var instruction = instructions[pc];
            Code[pc] = Operands.Assemble(instruction, slotCount, ReturnLayout.SlotCount, wordSlotCount);

            if (instruction.JumpOffset is { } offset)
                CheckTarget(pc, offset);

            if (instruction.SwitchJumpTable is { } table)
            {
                foreach (var jump in table.Values)
                    CheckTarget(pc, jump);
            }

            foreach (var item in instruction.SliceSwitchCases.AsSpan())
                CheckTarget(pc, item.JumpOffset);
        }

        void CheckTarget(int pc, int offset)
        {
            if ((uint)unchecked(pc + offset) >= (uint)Code.Length)
                throw new FormatException($"Jump from {pc} by {offset} outside frame.");
        }
    }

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
        if (instruction.Kind is
            StackInstructionKind.Local_Get or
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

        if (!other.Parameters.Equals(Parameters) || other.SlotCount != SlotCount ||
            other.WordSlotCount != WordSlotCount ||
            other.LocalSlotCount != LocalSlotCount || other.LogicalSlotCount != LogicalSlotCount ||
            !other.ReturnLayout.Equals(ReturnLayout) || !Equals(other.TrackEnvConstraint, TrackEnvConstraint))
        {
            return false;
        }

        return
            Instructions.Count == notNull.Instructions.Count &&
            Instructions.SequenceEqual(notNull.Instructions);
    }

    /// <inheritdoc/>
    public override int GetHashCode()
    {
        var hashCode = new HashCode();

        hashCode.Add(Parameters);
        hashCode.Add(SlotCount);

        if (WordSlotCount != 0)
            hashCode.Add(WordSlotCount);

        hashCode.Add(LocalSlotCount);
        hashCode.Add(LogicalSlotCount);
        hashCode.Add(ReturnLayout);
        hashCode.Add(TrackEnvConstraint);

        foreach (var item in Instructions)
        {
            hashCode.Add(item.GetHashCode());
        }

        return hashCode.ToHashCode();
    }
}

using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Numerics;

namespace Pine.Core.Runtime.IntermediateVM;

/// <summary>
/// Eight 32-bit words with no managed references. Last and Previous name inputs in
/// pop order. A negative Last on a wide gather encodes an operand-table offset.
/// </summary>
internal readonly record struct IndexedInstruction(
    StackInstructionKind Kind,
    int Destination,
    int Last,
    int Previous,
    int LogicalCount,
    int? Immediate,
    int Data)
{
    internal int Top => Last + 1;
}

/// <summary>
/// Opcode-specific data indexed by IndexedInstruction.Data. Only populated
/// tables allocate backing storage. Existing immutable operand lists are shared.
/// </summary>
internal sealed class InstructionOperands
{
    private List<PineValueInProcess?>? _literals;

    private List<BigInteger?>? _integers;

    private List<ImmutableArray<int>>? _locals;

    internal readonly record struct Move(int Source, int Destination);

    private List<ImmutableArray<Move>>? _moves;

    private List<int>? _gather;

    internal int Gather(System.ReadOnlySpan<int> inputs)
    {
        _gather ??= [];
        var start = _gather.Count;

        for (var i = inputs.Length - 1; i >= 0; --i)
            _gather.Add(inputs[i]);

        return ~start;
    }

    internal int Input(int last, int depth) => last < 0 ? _gather![~last + depth] : last - depth;

    private List<DirectInvocation?>? _calls;

    private List<(PineValueInProcess? Literal, ExpressionTemplatePlan? Plan, bool Producer)>? _templates;

    private List<ImmutableDictionary<PineValue, int>?>? _switches;

    private List<(ImmutableArray<SliceSwitchCase> Cases, BigInteger? Multiplier)>? _slices;

    private List<(ImmutableDictionary<PineValue, PineValue>? Map, PineValueInProcess? Fallback)>? _maps;

    internal PineValueInProcess? Literal(int index) => _literals![index];

    internal BigInteger? Integer(int index) => _integers![index];

    internal ImmutableArray<int> Locals(int index) => _locals![index];

    internal ImmutableArray<Move> Moves(int index) => _moves![index];

    internal int AddMoves(ImmutableArray<Move> moves)
    {
        _moves ??= [];
        _moves.Add(moves);
        return _moves.Count - 1;
    }

    internal DirectInvocation? Call(int index) => _calls![index];

    internal (PineValueInProcess? Literal, ExpressionTemplatePlan? Plan, bool Producer) Template(int index) =>
        _templates![index];

    internal ImmutableDictionary<PineValue, int>? Switch(int index) => _switches![index];

    internal (ImmutableArray<SliceSwitchCase> Cases, BigInteger? Multiplier) Slice(int index) => _slices![index];

    internal (ImmutableDictionary<PineValue, PineValue>? Map, PineValueInProcess? Fallback) Map(int index) =>
        _maps![index];

    internal void RelocateSwitch(IndexedInstruction operation, System.Func<int, int> offset)
    {
        var index = operation.Data;

        if (operation.Kind == StackInstructionKind.Switch_Jump_If_Equal_Const)
            _switches![index] = Switch(index)!.ToImmutableDictionary(pair => pair.Key, pair => offset(pair.Value));

        else
        {
            var (cases, multiplier) = Slice(index);

            _slices![index] =
                ([.. cases.Select(item => item with { JumpOffset = offset(item.JumpOffset) })], multiplier);
        }
    }

    internal (int? Immediate, int Data) Encode(StackInstruction instruction, int last)
    {
        static int Add<T>(ref List<T>? table, T item)
        {
            table ??= [];
            table.Add(item);
            return table.Count - 1;
        }

        return instruction.Kind switch
        {
            StackInstructionKind.Local_Get or StackInstructionKind.Local_Set or StackInstructionKind.Local_Get_Skip_Head_Const =>
            (instruction.SkipCount, Add(ref _locals, instruction.LocalIndices)),

            StackInstructionKind.Local_Set_Literal =>
            (instruction.SingleLocalIndex, Add(ref _literals, instruction.Literal)),

            StackInstructionKind.Local_Int_Add_Const =>
            (Add(ref _integers, instruction.IntegerLiteral), Add(ref _locals, instruction.LocalIndices)),

            StackInstructionKind.Local_Set_Sparse =>
            (null,
            AddMoves(
                [
                .. instruction.SparseLocalWrites.Select(write => new Move(last - write.Depth, write.LocalIndex))
                ])),

            StackInstructionKind.Slice_Skip_Var_Take_Var =>
            (last - 2, 0),

            StackInstructionKind.Invoke_StackFrame_Const =>
            (instruction.TakeCount, Add(ref _calls, instruction.OptimizedInvocation)),

            StackInstructionKind.Eval_Const =>
            (null, Add(ref _templates, (instruction.Literal, instruction.TemplatePlan, instruction.TemplateProducer))),

            StackInstructionKind.Switch_Jump_If_Equal_Const =>
            (null, Add(ref _switches, instruction.SwitchJumpTable)),

            StackInstructionKind.Switch_Jump_If_Slice_Skip_Var_Equal_Const =>
            (null, Add(ref _slices, (instruction.SliceSwitchCases, instruction.IntegerLiteral))),

            StackInstructionKind.Select_Value_Const =>
            (instruction.JumpOffset, Add(ref _maps, (instruction.ValueMap, instruction.Literal))),

            StackInstructionKind.Report_Malformed_Branch =>
            (instruction.PopCount, Add(ref _literals, instruction.Literal)),

            StackInstructionKind.Jump_If_Equal_Const =>
            (instruction.JumpOffset, Add(ref _literals, instruction.Literal)),

            StackInstructionKind.Build_List_With_Prefix =>
            (instruction.TakeCount, Add(ref _literals, instruction.Literal)),

            StackInstructionKind.Jump_Const => (instruction.JumpOffset, 0),

            StackInstructionKind.Jump_If_Length_Equal_Const =>
            (instruction.JumpOffset, Add(ref _integers, instruction.IntegerLiteral)),

            StackInstructionKind.Push_Literal or StackInstructionKind.Equal_Binary_Const or
            StackInstructionKind.Not_Equal_Binary_Const or StackInstructionKind.Bit_And_Const or
            StackInstructionKind.Bit_Or_Const or StackInstructionKind.Slice_Skip_Var_Equal_Const =>
            (null, Add(ref _literals, instruction.Literal)),

            StackInstructionKind.Length_Equal_Const or StackInstructionKind.Int_Add_Const or
            StackInstructionKind.Int_Unsigned_Add_Const or StackInstructionKind.Int_Mul_Const_Add_Binary or
            StackInstructionKind.Int_Mul_Const or StackInstructionKind.Int_Less_Than_Const or
            StackInstructionKind.Int_Less_Than_Or_Equal_Const or StackInstructionKind.Int_Greater_Than_Or_Equal_Const or
            StackInstructionKind.Int_Unsigned_Less_Than_Or_Equal_Const or
            StackInstructionKind.Int_Unsigned_Greater_Than_Or_Equal_Const =>
            (null, Add(ref _integers, instruction.IntegerLiteral)),

            StackInstructionKind.Skip_Const or StackInstructionKind.Skip_Head_Const =>
            (instruction.SkipCount, 0),

            StackInstructionKind.Bit_Shift_Left_Const or StackInstructionKind.Bit_Shift_Right_Const =>
            (instruction.ShiftCount, 0),

            _ =>
            (instruction.TakeCount, 0)
        };
    }
}

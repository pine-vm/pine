using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Numerics;

namespace Pine.Core.Runtime.IntermediateVM;

/// <summary>
/// Eight 32-bit words with no managed references. Inputs use source order.
/// A negative Input1 on a wide operation selects a non-contiguous operand list.
/// Cursor instructions use Data for the cursor slot and spare Input1 for direction or projection.
/// </summary>
internal readonly record struct IndexedInstruction(
    VmOpcode Opcode,
    int Destination,
    int Input0,
    int Input1,
    int LogicalCount,
    int? Immediate,
    int Data);

/// <summary>
/// Opcode-specific data indexed by IndexedInstruction.Data. Only populated
/// tables allocate backing storage. Existing immutable operand lists are shared.
/// </summary>
internal sealed class InstructionOperands
{
    private List<PineValueInProcess?>? _literals;

    internal readonly record struct LiteralWrite(int Destination, PineValueInProcess Value);

    private List<LiteralWrite>? _writes;

    internal System.ReadOnlySpan<LiteralWrite> LiteralRun(in IndexedInstruction operation) =>
        System.Runtime.InteropServices.CollectionsMarshal.AsSpan(_writes).Slice(
            operation.Data,
            operation.Immediate!.Value);

    internal IndexedInstruction EncodeLiteralWrites(ReadOnlySpan<LiteralWrite> writes, int work)
    {
        if (writes is [var write])
        {
            return new(VmOpcode.Load_Literal, write.Destination, -1, -1, work, null, Add(ref _literals, write.Value));
        }

        _writes ??= [];
        var start = _writes.Count;

        foreach (var item in writes)
            _writes.Add(item);

        return new(VmOpcode.Load_Literals, -1, -1, -1, work, writes.Length, start);
    }

    internal readonly record struct ListItemOperand
    {
        private readonly int _encoded;

        private ListItemOperand(int encoded) => _encoded = encoded;

        public static ListItemOperand Slot(int index) => new(index);

        public static ListItemOperand Literal(int index) => new(~index);

        public bool IsLiteral => _encoded < 0;

        public int Index => IsLiteral ? ~_encoded : _encoded;
    }

    private List<ListItemOperand>? _listItems;

    internal ReadOnlySpan<ListItemOperand> ListItems(in IndexedInstruction operation) =>
        System.Runtime.InteropServices.CollectionsMarshal.AsSpan(_listItems).Slice(
            operation.Data,
            operation.Immediate!.Value);

    internal IndexedInstruction EncodeMixedList(
        StackInstruction instruction,
        ReadOnlySpan<int> inputs,
        int destination,
        int work,
        int builds)
    {
        var literals = instruction.Literal?.ListItemsOrNull();
        var indices = instruction.LiteralItemIndices.AsSpan();

        if (literals is null || indices.IsEmpty || literals.Count != indices.Length)
            throw new FormatException("Expected one literal per literal item index.");

        var count = checked(inputs.Length + indices.Length);
        var previous = -1;

        foreach (var index in indices)
        {
            if (index <= previous || index >= count)
                throw new FormatException("Literal item indices must be distinct, increasing and within the list.");

            previous = index;
        }

        _listItems ??= [];
        var start = _listItems.Count;
        var literalIndex = 0;
        var inputIndex = 0;

        for (var index = 0; index < count; ++index)
        {
            _listItems.Add(
                literalIndex < indices.Length && indices[literalIndex] == index
                ?
                ListItemOperand.Literal(Add(ref _literals, literals[literalIndex++]))
                :
                ListItemOperand.Slot(inputs[inputIndex++]));
        }

        // The side table holds all inputs, leaving Input0 free for the logical build count.
        return new(VmOpcode.Build_List_With_Literals, destination, builds, -1, work, count, start);
    }

    private List<BigInteger?>? _integers;

    private List<ulong>? _wordConstants;

    internal ulong WordConstant(int index) => _wordConstants![index];

    internal int AddWordConstant(ulong bits) => Add(ref _wordConstants, bits);

    private List<StackInstruction.InclusiveIntegerBounds>? _integerRanges;

    internal readonly record struct Move(int Source, int Destination);

    private List<ImmutableArray<Move>>? _moves;

    private List<int>? _gather;

    internal int Gather(System.ReadOnlySpan<int> inputs)
    {
        _gather ??= [];
        var start = _gather.Count;

        for (var i = 1; i < inputs.Length; ++i)
            _gather.Add(inputs[i]);

        return ~start;
    }

    internal int Input(in IndexedInstruction operation, int index) =>
        index == 0
        ?
        operation.Input0
        :
        operation.Input1 < 0 ? _gather![~operation.Input1 + index - 1] : operation.Input1 + index - 1;

    private List<DirectInvocation?>? _calls;

    private List<(PineValueInProcess? Literal, ExpressionTemplatePlan? Plan, bool Producer)>? _templates;

    private List<ImmutableDictionary<PineValue, int>?>? _switches;

    private List<(ImmutableArray<SliceSwitchCase> Cases, BigInteger? Multiplier)>? _slices;

    private List<(ImmutableDictionary<PineValue, PineValue>? Map, PineValueInProcess? Fallback)>? _maps;

    internal PineValueInProcess? Literal(int index) => _literals![index];

    internal PineValue.ListValue MembershipKeys(int index) =>
        Literal(index)?.EvaluatedOrNull as PineValue.ListValue ??
        throw new InvalidOperationException("Missing constant membership list.");

    private List<PineValueInProcess.SliceScanPlan>? _scanPlans;

    internal PineValueInProcess.SliceScanPlan ScanPlan(int index) => _scanPlans![index];

    private List<PineValueInProcess.ListFindPlan>? _findPlans;

    internal PineValueInProcess.ListFindPlan FindPlan(int index) => _findPlans![index];

    private Dictionary<int, int>? _cursorSlots;

    private List<int>? _cursorIds;

    internal int CursorSlotCount => _cursorIds?.Count ?? 0;

    private int EncodeCursor(int id)
    {
        _cursorSlots ??= [];

        if (!_cursorSlots.TryGetValue(id, out var slot))
        {
            slot = Add(ref _cursorIds, id);
            _cursorSlots.Add(id, slot);
        }

        return slot;
    }

    internal BigInteger? Integer(int index) => _integers![index];

    internal StackInstruction.InclusiveIntegerBounds IntegerRange(int index) => _integerRanges![index];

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

    internal void RelocateSwitch(IndexedInstruction operation, int[] targets, int pc)
    {
        var index = operation.Data;

        if (operation.Opcode == VmOpcode.Switch_Jump_If_Equal_Const)
        {
            _switches![index] =
                Switch(index)!.ToImmutableDictionary(pair => pair.Key, pair => targets[pair.Value] - pc);
        }
        else
        {
            var (cases, multiplier) = Slice(index);

            _slices![index] =
                ([.. cases.Select(item => item with { JumpOffset = targets[item.JumpOffset] - pc })], multiplier);
        }
    }

    private static int Add<T>(ref List<T>? table, T item)
    {
        table ??= [];
        table.Add(item);
        return table.Count - 1;
    }

    internal (int? Immediate, int Data) Encode(VmOpcode opcode, StackInstruction instruction) =>
        opcode switch
        {
            VmOpcode.Invoke_StackFrame_Const =>
            (instruction.TakeCount, Add(ref _calls, instruction.OptimizedInvocation)),

            VmOpcode.Eval_Const =>
            (null, Add(ref _templates, (instruction.Literal, instruction.TemplatePlan, instruction.TemplateProducer))),

            VmOpcode.Switch_Jump_If_Equal_Const =>
            (null, Add(ref _switches, instruction.SwitchJumpTable)),

            VmOpcode.Switch_Jump_If_Slice_Skip_Var_Equal_Const =>
            (null, Add(ref _slices, (instruction.SliceSwitchCases, instruction.IntegerLiteral))),

            VmOpcode.Select_Value_Const =>
            (instruction.JumpOffset, Add(ref _maps, (instruction.ValueMap, instruction.Literal))),

            VmOpcode.List_Find when instruction.Find is { } find && instruction.Slots is { } addressing =>
            (instruction.JumpOffset, Add(ref _findPlans, new PineValueInProcess.ListFindPlan(find, addressing.Inputs))),

            VmOpcode.List_Cursor_Init or VmOpcode.List_Cursor_Next or VmOpcode.List_Cursor_Index when instruction.Cursor is { } cursor =>
            (instruction.JumpOffset, EncodeCursor(cursor.Id)),

            VmOpcode.Jump_If_Equal_Const =>
            (instruction.JumpOffset, Add(ref _literals, instruction.Literal)),

            VmOpcode.Build_List_With_Prefix or VmOpcode.Report_Malformed_Branch =>
            (instruction.TakeCount, Add(ref _literals, instruction.Literal)),

            VmOpcode.Build_List_Or_Reuse =>
            (instruction.TakeCount, instruction.Literal is null ? -1 : Add(ref _literals, instruction.Literal)),

            VmOpcode.Jump_Const => (instruction.JumpOffset, 0),
            VmOpcode.List_Map_Find => (instruction.JumpOffset, instruction.MapFindReverse ? 1 : 0),

            VmOpcode.Jump_If_Length_Equal_Const =>
            (instruction.JumpOffset, Add(ref _integers, instruction.IntegerLiteral)),

            VmOpcode.Int_In_Range_Const or VmOpcode.Int_Unsigned_In_Range_Const =>
            (null,
            Add(
                ref _integerRanges,
                instruction.IntegerRange ??
                throw new FormatException($"Missing bounds for {opcode}."))),

            VmOpcode.Equal_Any_Const when instruction.Literal is { } literal && literal.EvaluateIfList() is not null =>
            (null, Add(ref _literals, literal)),

            VmOpcode.Equal_Any_Const =>
            throw new FormatException($"Expected a constant membership list for {opcode}."),

            VmOpcode.Slice_Skip_Var_Equal_Any_Const when instruction.Literal is { } literal && literal.EvaluateIfList() is { } members &&
                instruction.IntegerLiteral is { } multiplier &&
                HasNonEmptyKeys(members) =>
            (Add(ref _integers, multiplier), Add(ref _literals, literal)),

            VmOpcode.Slice_Skip_Var_Equal_Any_Const =>
            throw new FormatException($"Expected a multiplier and non-empty membership keys for {opcode}."),

            VmOpcode.Scan_Slice_While_Const or VmOpcode.Scan_Slice_Until_Const when instruction.SkipCount is > 0 &&
                instruction.Literal?.EvaluateIfList() is { } keys && HasNonEmptyKeys(keys) =>
            (instruction.SkipCount, Add(ref _scanPlans, new PineValueInProcess.SliceScanPlan(keys))),

            VmOpcode.Scan_Slice_While_Const or VmOpcode.Scan_Slice_Until_Const =>
            throw new FormatException($"Expected a positive scan step and non-empty membership keys for {opcode}."),

            VmOpcode.Load_Literal or VmOpcode.Equal_Binary_Const or
            VmOpcode.Not_Equal_Binary_Const or VmOpcode.Bit_And_Const or
            VmOpcode.Bit_Or_Const or VmOpcode.Slice_Skip_Var_Equal_Const =>
            (null, Add(ref _literals, instruction.Literal)),

            VmOpcode.Length_Equal_Const or VmOpcode.Int_Add_Const or
            VmOpcode.Int_Unsigned_Add_Const or VmOpcode.Int_Mul_Const_Add_Binary or
            VmOpcode.Int_Mul_Const or VmOpcode.Int_Less_Than_Const or
            VmOpcode.Int_Less_Than_Or_Equal_Const or VmOpcode.Int_Greater_Than_Or_Equal_Const or
            VmOpcode.Int_Unsigned_Less_Than_Or_Equal_Const or
            VmOpcode.Int_Unsigned_Greater_Than_Or_Equal_Const =>
            (null,
            Add(
                ref _integers,
                instruction.IntegerLiteral ??
                throw new FormatException(
                    $"Missing integer for {opcode}."))),

            VmOpcode.Skip_Const or VmOpcode.Skip_Head_Const =>
            (instruction.SkipCount, 0),

            VmOpcode.Bit_Shift_Left_Const or VmOpcode.Bit_Shift_Right_Const =>
            (instruction.ShiftCount, 0),

            _ =>
            (instruction.TakeCount, 0)
        };

    private static bool HasNonEmptyKeys(PineValue.ListValue members)
    {
        var items = members.Items.Span;

        if (items.IsEmpty)
            return false;

        foreach (var item in items)
        {
            if (BuiltinFunctionSpecialized.length_as_int(item) == 0)
                return false;
        }

        return true;
    }

    internal IndexedInstruction Assemble(
        StackInstruction instruction,
        int slotCount,
        int returns,
        int wordSlotCount = 0)
    {
        var slots = instruction.Slots ?? throw new FormatException("Missing slot operands.");
        var inputs = slots.Inputs;
        var outputs = slots.Outputs;

        if (instruction.Kind.ToVmOpcodeOrNull() is not { } opcode || !instruction.LocalIndices.IsDefault ||
            instruction.PopCount is not null)
        {
            throw new FormatException($"Instruction {instruction.Kind} is not an executable VM instruction.");
        }

        if (instruction.Kind.IsWordInstruction())
        {
            if (instruction.WordWidth is not (16 or 32 or 64) ||
                instruction.JumpOffset is not null &&
                (opcode != VmOpcode.Word_From_Blob || instruction.JumpOffset is 0) ||
                (opcode == VmOpcode.Word_Load_Const
                ?
                instruction.IntegerLiteral is not { } bits || bits < 0 ||
                FixedWidthWord.Mask(instruction.WordWidth.Value) < bits
                :
                instruction.IntegerLiteral is not null))
            {
                throw new FormatException($"Invalid width or constant for {opcode}.");
            }
        }
        else if (instruction.WordWidth is not null)
        {
            throw new FormatException($"Unexpected word width for {opcode}.");
        }

        if (opcode is
            VmOpcode.Load_Literals or VmOpcode.Build_List_With_Prefix or VmOpcode.Build_List_With_Literals or
            VmOpcode.Build_List_Or_Reuse &&
            instruction.Literal is { } list && list.ListItemsOrNull() is null)
        {
            instruction = instruction with { Literal = PineValueInProcess.CreateFullyRepresented(list.Evaluate()) };
        }

        if (inputs.IsDefault || outputs.IsDefault || slots.Work < 0 || slots.Builds < 0 ||
            slots.Builds != 0 && opcode is not (VmOpcode.Build_List or VmOpcode.Build_List_With_Literals) ||
            !instruction.LiteralItemIndices.IsDefaultOrEmpty && opcode != VmOpcode.Build_List_With_Literals ||
            instruction.Find is not null && opcode != VmOpcode.List_Find ||
            instruction.MapFindReverse && opcode != VmOpcode.List_Map_Find ||
            instruction.Cursor is not null &&
            opcode is not (VmOpcode.List_Cursor_Init or VmOpcode.List_Cursor_Next or VmOpcode.List_Cursor_Index))
        {
            throw new FormatException($"Invalid operands for {opcode}.");
        }

        if (opcode switch
        {
            VmOpcode.Load_Literal or VmOpcode.Equal_Binary_Const or
            VmOpcode.Not_Equal_Binary_Const or VmOpcode.Bit_And_Const or
            VmOpcode.Bit_Or_Const or VmOpcode.Slice_Skip_Var_Equal_Const or
            VmOpcode.Eval_Const =>
            instruction.Literal is null,

            VmOpcode.Report_Malformed_Branch =>
            instruction.Literal is null || instruction.TakeCount is not (null or 0 or 1),

            VmOpcode.Invoke_StackFrame_Const =>
            instruction.OptimizedInvocation is not { } call ||
            call.InvocationInterface.ParamsPaths.Count != instruction.TakeCount,

            VmOpcode.Jump_Const => instruction.JumpOffset is null,
            VmOpcode.List_Map_Find => instruction.JumpOffset is null || instruction.TakeCount is not null,
            VmOpcode.Jump_If_Equal_Const => instruction.Literal is null || instruction.JumpOffset is null,

            VmOpcode.Jump_If_Length_Equal_Const =>
            instruction.IntegerLiteral is null || instruction.JumpOffset is null,

            VmOpcode.Switch_Jump_If_Equal_Const => instruction.SwitchJumpTable is null,

            VmOpcode.Switch_Jump_If_Slice_Skip_Var_Equal_Const =>
            instruction.SliceSwitchCases.IsDefault || instruction.IntegerLiteral is null,

            VmOpcode.Select_Value_Const =>
            instruction.ValueMap is null || (instruction.Literal is null) == (instruction.JumpOffset is null),

            VmOpcode.List_Find =>
            instruction.Find is not { CaptureCount: >= 0 and < int.MaxValue } || instruction.JumpOffset is null,

            VmOpcode.List_Cursor_Init =>
            instruction.Cursor is not { Id: >= 0, Projection: null } ||
            instruction.JumpOffset is not null,

            VmOpcode.List_Cursor_Next =>
            instruction.Cursor is not { Id: >= 0, Reverse: false, Projection: null or >= 0 } ||
            instruction.JumpOffset is null,

            VmOpcode.List_Cursor_Index =>
            instruction.Cursor is not { Id: >= 0, Reverse: false, Projection: null } ||
            instruction.JumpOffset is not null,

            VmOpcode.Build_List_With_Prefix =>
            instruction.TakeCount is not >= 0 || instruction.Literal?.ListItemsOrNull() is null,

            VmOpcode.Build_List_Or_Reuse =>
            instruction.TakeCount is not (>= 0 and < int.MaxValue) ||
            instruction.Literal is { } prefix && prefix.ListItemsOrNull() is null,

            VmOpcode.Build_List or VmOpcode.Eval_Multi or VmOpcode.Append_List_Items or
            VmOpcode.Prepend_List_Items or VmOpcode.Load_Literals or VmOpcode.Build_List_With_Literals =>
            instruction.TakeCount is not >= 0,

            VmOpcode.Skip_Const or VmOpcode.Skip_Head_Const => instruction.SkipCount is null,

            VmOpcode.Take_Const or VmOpcode.Take_Last_Const or VmOpcode.Blob_Trim_Leading_Zeros or
            VmOpcode.Slice_Skip_Var_Take_Const =>
            instruction.TakeCount is null,

            VmOpcode.Bit_Shift_Left_Const or VmOpcode.Bit_Shift_Right_Const =>
            instruction.ShiftCount is null,

            _ =>
            false
        })
        {
            throw new FormatException($"Missing or invalid metadata for {opcode}.");
        }

        var arity = StackInstruction.GetArity(instruction);

        if (inputs.Length != arity.InputCount || outputs.Length != arity.OutputCount ||
            opcode == VmOpcode.Return && inputs.Length != returns)
        {
            throw new FormatException($"Operand arity does not match {opcode}.");
        }

        var inputSlotCount = instruction.Kind.ReadsWords() ? wordSlotCount : slotCount;
        var outputSlotCount = instruction.Kind.WritesWord() ? wordSlotCount : slotCount;

        foreach (var index in inputs)
        {
            if ((uint)index >= (uint)inputSlotCount)
                throw new FormatException($"Input slot {index} outside frame.");
        }

        foreach (var index in outputs)
        {
            if ((uint)index >= (uint)outputSlotCount)
                throw new FormatException($"Output slot {index} outside frame.");
        }

        if (instruction.Kind.IsWordInstruction())
        {
            return
                new(
                    opcode,
                    outputs[0],
                    inputs.Length > 0 ? inputs[0] : -1,
                    inputs.Length > 1 ? inputs[1] : -1,
                    slots.Work,
                    instruction.WordWidth,
                    opcode == VmOpcode.Word_Load_Const
                    ?
                    AddWordConstant((ulong)instruction.IntegerLiteral!.Value)
                    :
                    instruction.JumpOffset ?? 0);
        }

        if (opcode == VmOpcode.Build_List_With_Literals)
            return EncodeMixedList(instruction, inputs.AsSpan(), outputs[0], slots.Work, slots.Builds);

        if (opcode == VmOpcode.Copy_Slots)
        {
            var moves = ImmutableArray.CreateBuilder<Move>(inputs.Length);

            for (var i = 0; i < inputs.Length; i++)
                moves.Add(new(inputs[i], outputs[i]));

            return new(opcode, -1, -1, -1, slots.Work, inputs.Length, AddMoves(moves.MoveToImmutable()));
        }

        if (opcode == VmOpcode.Load_Literals)
        {
            if (instruction.Literal?.ListItemsOrNull() is not { } items ||
                items.Count != outputs.Length || items.Count < 2)
            {
                throw new FormatException("Expected one literal per output.");
            }

            _writes ??= [];
            var start = _writes.Count;

            for (var i = 0; i < items.Count; ++i)
                _writes.Add(new(outputs[i], items[i]));

            return new(opcode, -1, -1, -1, slots.Work, items.Count, start);
        }

        var (immediate, data) = Encode(opcode, instruction);

        if (opcode == VmOpcode.Build_List)
            data = slots.Builds;

        if (opcode == VmOpcode.Slice_Skip_Var_Take_Var)
            immediate = inputs[2];

        var input0 = inputs.Length > 0 ? inputs[0] : 0;

        var input1 =
            opcode switch
            {
                VmOpcode.List_Cursor_Init => instruction.Cursor!.Reverse ? 1 : 0,
                VmOpcode.List_Cursor_Next => instruction.Cursor!.Projection ?? -1,

                _ =>
                inputs.Length > 1 ? inputs[1] : -1
            };

        var destination = outputs.Length > 0 ? outputs[0] : 0;

        for (var i = 1; i < outputs.Length; ++i)
        {
            if (outputs[i] != destination + i)
                throw new FormatException("Call results must be contiguous.");
        }

        if (opcode is VmOpcode.Return or VmOpcode.Clear_Slots)
        {
            for (var i = 1; i < inputs.Length; ++i)
            {
                if (inputs[i] != input0 + i)
                    throw new FormatException($"Expected contiguous inputs for {opcode}.");
            }
        }
        else if (opcode != VmOpcode.Slice_Skip_Var_Take_Var)
        {
            for (var i = 2; i < inputs.Length; ++i)
            {
                if (inputs[i] == input1 + i - 1)
                    continue;

                input1 = Gather(inputs.AsSpan());
                break;
            }
        }

        return new(opcode, destination, input0, input1, slots.Work, immediate, data);
    }

    internal StackInstruction Decode(IndexedInstruction operation)
    {
        var opcode = operation.Opcode;
        var kind = opcode.ToInstructionKind();
        var data = operation.Data;
        var immediate = operation.Immediate;
        var builds = 0;
        StackInstruction descriptor;

        switch (opcode)
        {
            case var word when kind.IsWordInstruction():
                descriptor =
                    new(
                        kind,
                        IntegerLiteral: word == VmOpcode.Word_Load_Const ? WordConstant(data) : null,
                        JumpOffset: word == VmOpcode.Word_From_Blob && data != 0 ? data : null)
                    {
                        WordWidth = immediate
                    };

                break;

            case VmOpcode.Build_List_With_Literals:
                var listItems = ListItems(operation);
                var literalIndices = ImmutableArray.CreateBuilder<int>();
                var literalValues = new List<PineValueInProcess>();
                var inputSlots = ImmutableArray.CreateBuilder<int>();

                for (var index = 0; index < listItems.Length; ++index)
                {
                    var item = listItems[index];

                    if (item.IsLiteral)
                    {
                        literalIndices.Add(index);
                        literalValues.Add(Literal(item.Index)!);
                    }
                    else
                        inputSlots.Add(item.Index);
                }

                return
                    new(kind, Literal: PineValueInProcess.CreateList(literalValues), TakeCount: inputSlots.Count)
                    {
                        LiteralItemIndices = literalIndices.ToImmutable(),
                        Slots =
                        new(
                            inputSlots.ToImmutable(),
                            [
                            operation.Destination
                            ],
                            operation.LogicalCount,
                            operation.Input0)
                    };

            case VmOpcode.Load_Literals:
                var run = LiteralRun(operation);
                var literals = new PineValueInProcess[run.Length];
                var targets = ImmutableArray.CreateBuilder<int>(run.Length);

                for (var i = 0; i < run.Length; ++i)
                {
                    targets.Add(run[i].Destination);
                    literals[i] = run[i].Value;
                }

                return
                    new(kind, Literal: PineValueInProcess.CreateList(literals), TakeCount: run.Length)
                    {
                        Slots = new([], targets.MoveToImmutable(), operation.LogicalCount)
                    };

            case VmOpcode.Copy_Slots:
                var moves = Moves(data);

                return
                    new(kind, TakeCount: moves.Length)
                    {
                        Slots =
                        new(
                            [.. moves.Select(move => move.Source)],
                            [.. moves.Select(move => move.Destination)],
                            operation.LogicalCount)
                    };

            case VmOpcode.Load_Literal:
            case VmOpcode.Equal_Binary_Const:
            case VmOpcode.Not_Equal_Binary_Const:
            case VmOpcode.Bit_And_Const:
            case VmOpcode.Bit_Or_Const:
            case VmOpcode.Slice_Skip_Var_Equal_Const:
            case VmOpcode.Equal_Any_Const:
                descriptor = new(kind, Literal: Literal(data));
                break;

            case VmOpcode.Slice_Skip_Var_Equal_Any_Const:
                descriptor = new(kind, Literal: Literal(data), IntegerLiteral: Integer(immediate!.Value));
                break;

            case VmOpcode.Scan_Slice_While_Const:
            case VmOpcode.Scan_Slice_Until_Const:
                descriptor = new(kind, Literal: PineValueInProcess.Create(ScanPlan(data).Keys), SkipCount: immediate);
                break;

            case VmOpcode.Report_Malformed_Branch:
            case VmOpcode.Build_List_With_Prefix:
                descriptor = new(kind, Literal: Literal(data), TakeCount: immediate);
                break;

            case VmOpcode.Build_List:
                descriptor = new(kind, TakeCount: immediate);
                builds = data;
                break;

            case VmOpcode.Build_List_Or_Reuse:
                descriptor = new(kind, TakeCount: immediate, Literal: data < 0 ? null : Literal(data));
                break;

            case VmOpcode.Invoke_StackFrame_Const:
                descriptor = new(kind, TakeCount: immediate, OptimizedInvocation: Call(data));
                break;

            case VmOpcode.Eval_Const:
                var template = Template(data);

                descriptor =
                    new(kind, Literal: template.Literal)
                    {
                        TemplatePlan = template.Plan,
                        TemplateProducer = template.Producer
                    };

                break;

            case VmOpcode.List_Map_Find:
                descriptor = StackInstruction.List_Map_Find(immediate!.Value, reverse: data != 0);
                break;

            case VmOpcode.Jump_Const:
                descriptor = new(kind, JumpOffset: immediate);
                break;

            case VmOpcode.Jump_If_Equal_Const:
                descriptor = new(kind, Literal: Literal(data), JumpOffset: immediate);
                break;

            case VmOpcode.Jump_If_Length_Equal_Const:
                descriptor = new(kind, IntegerLiteral: Integer(data), JumpOffset: immediate);
                break;

            case VmOpcode.Switch_Jump_If_Equal_Const:
                descriptor = new(kind, SwitchJumpTable: Switch(data));
                break;

            case VmOpcode.Switch_Jump_If_Slice_Skip_Var_Equal_Const:
                var slice = Slice(data);
                descriptor = new(kind, IntegerLiteral: slice.Multiplier, SliceSwitchCases: slice.Cases);
                break;

            case VmOpcode.Select_Value_Const:
                var map = Map(data);
                descriptor = new(kind, Literal: map.Fallback, ValueMap: map.Map, JumpOffset: immediate);
                break;

            case VmOpcode.List_Find:
                descriptor = new(kind, JumpOffset: immediate) { Find = FindPlan(data).Options };
                break;

            case VmOpcode.List_Cursor_Init:
            case VmOpcode.List_Cursor_Next:
            case VmOpcode.List_Cursor_Index:
                descriptor =
                    new(kind, JumpOffset: immediate)
                    {
                        Cursor =
                        new(
                            _cursorIds![data],
                            Reverse: opcode == VmOpcode.List_Cursor_Init && operation.Input1 is 1,
                            Projection:
                            opcode == VmOpcode.List_Cursor_Next && operation.Input1 >= 0
                            ?
                            operation.Input1
                            :
                            null)
                    };

                break;

            case VmOpcode.Length_Equal_Const:
            case VmOpcode.Int_Add_Const:
            case VmOpcode.Int_Unsigned_Add_Const:
            case VmOpcode.Int_Mul_Const_Add_Binary:
            case VmOpcode.Int_Mul_Const:
            case VmOpcode.Int_Less_Than_Const:
            case VmOpcode.Int_Less_Than_Or_Equal_Const:
            case VmOpcode.Int_Greater_Than_Or_Equal_Const:
            case VmOpcode.Int_Unsigned_Less_Than_Or_Equal_Const:
            case VmOpcode.Int_Unsigned_Greater_Than_Or_Equal_Const:
                descriptor = new(kind, IntegerLiteral: Integer(data));
                break;

            case VmOpcode.Int_In_Range_Const:
            case VmOpcode.Int_Unsigned_In_Range_Const:
                descriptor = new(kind) { IntegerRange = IntegerRange(data) };
                break;

            case VmOpcode.Skip_Const:
            case VmOpcode.Skip_Head_Const:
                descriptor = new(kind, SkipCount: immediate);
                break;

            case VmOpcode.Bit_Shift_Left_Const:
            case VmOpcode.Bit_Shift_Right_Const:
                descriptor = new(kind, ShiftCount: immediate);
                break;

            case VmOpcode.Slice_Skip_Var_Take_Var:
                descriptor = new(kind);
                break;

            default:
                descriptor = new(kind, TakeCount: immediate);
                break;
        }

        var arity = StackInstruction.GetArity(descriptor);
        var inputs = ImmutableArray.CreateBuilder<int>(arity.InputCount);

        for (var i = 0; i < arity.InputCount; i++)
        {
            inputs.Add(
                opcode == VmOpcode.Slice_Skip_Var_Take_Var && i == 2
                ?
                immediate!.Value
                :
                Input(operation, i));
        }

        return
            descriptor with
            {
                Slots =
                new(
                    inputs.MoveToImmutable(),
                    [.. Enumerable.Range(operation.Destination, arity.OutputCount)],
                    operation.LogicalCount,
                    builds)
            };
    }
}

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
/// </summary>
internal readonly record struct IndexedInstruction(
    StackInstructionKind Kind,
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

    internal IndexedInstruction ExtendRun(
        IndexedInstruction first,
        int destination,
        PineValueInProcess value,
        int count)
    {
        _writes ??= [];
        var start = first.Data;

        if (first.Kind == StackInstructionKind.Load_Literal)
        {
            start = _writes.Count;
            _writes.Add(new(first.Destination, Literal(first.Data)!));
            _literals!.RemoveAt(first.Data);
        }

        _writes.Add(new(destination, value));
        // One opcode, but preserve the admission cost of all source loads.
        return
            new(
                StackInstructionKind.Load_Literals,
                -1,
                -1,
                -1,
                first.LogicalCount + count,
                _writes.Count - start,
                start);
    }

    private List<BigInteger?>? _integers;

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

    internal BigInteger? Integer(int index) => _integers![index];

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

        if (operation.Kind == StackInstructionKind.Switch_Jump_If_Equal_Const)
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

    internal (int? Immediate, int Data) Encode(StackInstruction instruction)
    {
        static int Add<T>(ref List<T>? table, T item)
        {
            table ??= [];
            table.Add(item);
            return table.Count - 1;
        }

        return instruction.Kind switch
        {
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

            StackInstructionKind.Jump_If_Equal_Const =>
            (instruction.JumpOffset, Add(ref _literals, instruction.Literal)),

            StackInstructionKind.Build_List_With_Prefix or StackInstructionKind.Report_Malformed_Branch =>
            (instruction.TakeCount, Add(ref _literals, instruction.Literal)),

            StackInstructionKind.Build_List_Or_Reuse =>
            (instruction.TakeCount, instruction.Literal is null ? -1 : Add(ref _literals, instruction.Literal)),

            StackInstructionKind.Jump_Const => (instruction.JumpOffset, 0),

            StackInstructionKind.Jump_If_Length_Equal_Const =>
            (instruction.JumpOffset, Add(ref _integers, instruction.IntegerLiteral)),

            StackInstructionKind.Push_Literal or StackInstructionKind.Load_Literal or StackInstructionKind.Equal_Binary_Const or
            StackInstructionKind.Not_Equal_Binary_Const or StackInstructionKind.Bit_And_Const or
            StackInstructionKind.Bit_Or_Const or StackInstructionKind.Slice_Skip_Var_Equal_Const =>
            (null, Add(ref _literals, instruction.Literal)),

            StackInstructionKind.Length_Equal_Const or StackInstructionKind.Int_Add_Const or
            StackInstructionKind.Int_Unsigned_Add_Const or StackInstructionKind.Int_Mul_Const_Add_Binary or
            StackInstructionKind.Int_Mul_Const or StackInstructionKind.Int_Less_Than_Const or
            StackInstructionKind.Int_Less_Than_Or_Equal_Const or StackInstructionKind.Int_Greater_Than_Or_Equal_Const or
            StackInstructionKind.Int_Unsigned_Less_Than_Or_Equal_Const or
            StackInstructionKind.Int_Unsigned_Greater_Than_Or_Equal_Const =>
            (null,
            Add(
                ref _integers,
                instruction.IntegerLiteral ??
                throw new FormatException(
                    $"Missing integer for {instruction.Kind}."))),

            StackInstructionKind.Skip_Const or StackInstructionKind.Skip_Head_Const =>
            (instruction.SkipCount, 0),

            StackInstructionKind.Bit_Shift_Left_Const or StackInstructionKind.Bit_Shift_Right_Const =>
            (instruction.ShiftCount, 0),

            _ =>
            (instruction.TakeCount, 0)
        };
    }

    internal IndexedInstruction Assemble(StackInstruction instruction, int slotCount, int returns)
    {
        var slots = instruction.Slots ?? throw new FormatException("Missing slot operands.");
        var inputs = slots.Inputs;
        var outputs = slots.Outputs;
        var kind = instruction.Kind;

        if (StackInstruction.IsCompilerOperation(kind) || !instruction.LocalIndices.IsDefault ||
            instruction.PopCount is not null)
        {
            throw new FormatException($"Compiler operation {kind} is not an executable opcode.");
        }

        if (kind is StackInstructionKind.Load_Literals or StackInstructionKind.Build_List_With_Prefix or
            StackInstructionKind.Build_List_Or_Reuse &&
            instruction.Literal is { } list && list.ListItemsOrNull() is null)
        {
            instruction = instruction with { Literal = PineValueInProcess.CreateFullyRepresented(list.Evaluate()) };
        }

        if (inputs.IsDefault || outputs.IsDefault || slots.Work < 0 || slots.Builds < 0 ||
            slots.Builds != 0 && kind != StackInstructionKind.Build_List)
        {
            throw new FormatException($"Invalid operands for {kind}.");
        }

        if (kind switch
        {
            StackInstructionKind.Load_Literal or StackInstructionKind.Equal_Binary_Const or
            StackInstructionKind.Not_Equal_Binary_Const or StackInstructionKind.Bit_And_Const or
            StackInstructionKind.Bit_Or_Const or StackInstructionKind.Slice_Skip_Var_Equal_Const or
            StackInstructionKind.Eval_Const =>
            instruction.Literal is null,

            StackInstructionKind.Report_Malformed_Branch =>
            instruction.Literal is null || instruction.TakeCount is not (null or 0 or 1),

            StackInstructionKind.Invoke_StackFrame_Const =>
            instruction.OptimizedInvocation is not { } call ||
            call.InvocationInterface.ParamsPaths.Count != instruction.TakeCount,

            StackInstructionKind.Jump_Const => instruction.JumpOffset is null,
            StackInstructionKind.Jump_If_Equal_Const => instruction.Literal is null || instruction.JumpOffset is null,

            StackInstructionKind.Jump_If_Length_Equal_Const =>
            instruction.IntegerLiteral is null || instruction.JumpOffset is null,

            StackInstructionKind.Switch_Jump_If_Equal_Const => instruction.SwitchJumpTable is null,

            StackInstructionKind.Switch_Jump_If_Slice_Skip_Var_Equal_Const =>
            instruction.SliceSwitchCases.IsDefault || instruction.IntegerLiteral is null,

            StackInstructionKind.Select_Value_Const =>
            instruction.ValueMap is null || (instruction.Literal is null) == (instruction.JumpOffset is null),

            StackInstructionKind.Build_List_With_Prefix =>
            instruction.TakeCount is not >= 0 || instruction.Literal?.ListItemsOrNull() is null,

            StackInstructionKind.Build_List_Or_Reuse =>
            instruction.TakeCount is not (>= 0 and < int.MaxValue) ||
            instruction.Literal is { } prefix && prefix.ListItemsOrNull() is null,

            StackInstructionKind.Build_List or StackInstructionKind.Eval_Multi or StackInstructionKind.Append_List_Items or
            StackInstructionKind.Prepend_List_Items or StackInstructionKind.Load_Literals =>
            instruction.TakeCount is not >= 0,

            StackInstructionKind.Skip_Const or StackInstructionKind.Skip_Head_Const => instruction.SkipCount is null,

            StackInstructionKind.Take_Const or StackInstructionKind.Take_Last_Const or StackInstructionKind.Blob_Trim_Leading_Zeros or
            StackInstructionKind.Slice_Skip_Var_Take_Const =>
            instruction.TakeCount is null,

            StackInstructionKind.Bit_Shift_Left_Const or StackInstructionKind.Bit_Shift_Right_Const =>
            instruction.ShiftCount is null,

            _ =>
            false
        })
        {
            throw new FormatException($"Missing or invalid metadata for {kind}.");
        }

        var arity = StackInstruction.GetArity(instruction);

        if (inputs.Length != arity.InputCount || outputs.Length != arity.OutputCount ||
            kind == StackInstructionKind.Return && inputs.Length != returns)
        {
            throw new FormatException($"Operand arity does not match {kind}.");
        }

        foreach (var index in inputs)
        {
            if ((uint)index >= (uint)slotCount)
                throw new FormatException($"Input slot {index} outside frame.");
        }

        foreach (var index in outputs)
        {
            if ((uint)index >= (uint)slotCount)
                throw new FormatException($"Output slot {index} outside frame.");
        }

        if (kind == StackInstructionKind.Copy_Slots)
        {
            var moves = ImmutableArray.CreateBuilder<Move>(inputs.Length);

            for (var i = 0; i < inputs.Length; i++)
                moves.Add(new(inputs[i], outputs[i]));

            return new(kind, -1, -1, -1, slots.Work, inputs.Length, AddMoves(moves.MoveToImmutable()));
        }

        if (kind == StackInstructionKind.Load_Literals)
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

            return new(kind, -1, -1, -1, slots.Work, items.Count, start);
        }

        var (immediate, data) = Encode(instruction);

        if (kind == StackInstructionKind.Build_List)
            data = slots.Builds;

        if (kind == StackInstructionKind.Slice_Skip_Var_Take_Var)
            immediate = inputs[2];

        var input0 = inputs.Length > 0 ? inputs[0] : 0;
        var input1 = inputs.Length > 1 ? inputs[1] : -1;
        var destination = outputs.Length > 0 ? outputs[0] : 0;

        for (var i = 1; i < outputs.Length; ++i)
        {
            if (outputs[i] != destination + i)
                throw new FormatException("Call results must be contiguous.");
        }

        if (kind is StackInstructionKind.Return or StackInstructionKind.Clear_Slots)
        {
            for (var i = 1; i < inputs.Length; ++i)
            {
                if (inputs[i] != input0 + i)
                    throw new FormatException($"Expected contiguous inputs for {kind}.");
            }
        }
        else if (kind != StackInstructionKind.Slice_Skip_Var_Take_Var)
        {
            for (var i = 2; i < inputs.Length; ++i)
            {
                if (inputs[i] == input1 + i - 1)
                    continue;

                input1 = Gather(inputs.AsSpan());
                break;
            }
        }

        return new(kind, destination, input0, input1, slots.Work, immediate, data);
    }

    internal StackInstruction Decode(IndexedInstruction operation)
    {
        var kind = operation.Kind;
        var data = operation.Data;
        var immediate = operation.Immediate;
        var builds = 0;
        StackInstruction descriptor;

        switch (kind)
        {
            case StackInstructionKind.Load_Literals:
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

            case StackInstructionKind.Copy_Slots:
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

            case StackInstructionKind.Load_Literal:
            case StackInstructionKind.Equal_Binary_Const:
            case StackInstructionKind.Not_Equal_Binary_Const:
            case StackInstructionKind.Bit_And_Const:
            case StackInstructionKind.Bit_Or_Const:
            case StackInstructionKind.Slice_Skip_Var_Equal_Const:
                descriptor = new(kind, Literal: Literal(data));
                break;

            case StackInstructionKind.Report_Malformed_Branch:
            case StackInstructionKind.Build_List_With_Prefix:
                descriptor = new(kind, Literal: Literal(data), TakeCount: immediate);
                break;

            case StackInstructionKind.Build_List:
                descriptor = new(kind, TakeCount: immediate);
                builds = data;
                break;

            case StackInstructionKind.Build_List_Or_Reuse:
                descriptor = new(kind, TakeCount: immediate, Literal: data < 0 ? null : Literal(data));
                break;

            case StackInstructionKind.Invoke_StackFrame_Const:
                descriptor = new(kind, TakeCount: immediate, OptimizedInvocation: Call(data));
                break;

            case StackInstructionKind.Eval_Const:
                var template = Template(data);

                descriptor =
                    new(kind, Literal: template.Literal)
                    {
                        TemplatePlan = template.Plan,
                        TemplateProducer = template.Producer
                    };

                break;

            case StackInstructionKind.Jump_Const:
                descriptor = new(kind, JumpOffset: immediate);
                break;

            case StackInstructionKind.Jump_If_Equal_Const:
                descriptor = new(kind, Literal: Literal(data), JumpOffset: immediate);
                break;

            case StackInstructionKind.Jump_If_Length_Equal_Const:
                descriptor = new(kind, IntegerLiteral: Integer(data), JumpOffset: immediate);
                break;

            case StackInstructionKind.Switch_Jump_If_Equal_Const:
                descriptor = new(kind, SwitchJumpTable: Switch(data));
                break;

            case StackInstructionKind.Switch_Jump_If_Slice_Skip_Var_Equal_Const:
                var slice = Slice(data);
                descriptor = new(kind, IntegerLiteral: slice.Multiplier, SliceSwitchCases: slice.Cases);
                break;

            case StackInstructionKind.Select_Value_Const:
                var map = Map(data);
                descriptor = new(kind, Literal: map.Fallback, ValueMap: map.Map, JumpOffset: immediate);
                break;

            case StackInstructionKind.Length_Equal_Const:
            case StackInstructionKind.Int_Add_Const:
            case StackInstructionKind.Int_Unsigned_Add_Const:
            case StackInstructionKind.Int_Mul_Const_Add_Binary:
            case StackInstructionKind.Int_Mul_Const:
            case StackInstructionKind.Int_Less_Than_Const:
            case StackInstructionKind.Int_Less_Than_Or_Equal_Const:
            case StackInstructionKind.Int_Greater_Than_Or_Equal_Const:
            case StackInstructionKind.Int_Unsigned_Less_Than_Or_Equal_Const:
            case StackInstructionKind.Int_Unsigned_Greater_Than_Or_Equal_Const:
                descriptor = new(kind, IntegerLiteral: Integer(data));
                break;

            case StackInstructionKind.Skip_Const:
            case StackInstructionKind.Skip_Head_Const:
                descriptor = new(kind, SkipCount: immediate);
                break;

            case StackInstructionKind.Bit_Shift_Left_Const:
            case StackInstructionKind.Bit_Shift_Right_Const:
                descriptor = new(kind, ShiftCount: immediate);
                break;

            case StackInstructionKind.Slice_Skip_Var_Take_Var:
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
                kind == StackInstructionKind.Slice_Skip_Var_Take_Var && i == 2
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

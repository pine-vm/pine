using Pine.Core.PineLanguage;
using System;
using System.Numerics;

using Stage = Pine.Core.PineLanguage.ProgramStages.Stage;
using Value = Pine.Core.Internal.PineValueInProcess;

namespace Pine.Core.Runtime;

internal partial struct ConstructorInterpreter
{
    // A view denotes either an argument, a constant or a list whose children
    // still need the applications in Mask. A literal drops an application,
    // so the remaining bits need not be contiguous. No argument is forced.
    internal readonly record struct View(PineValue? Source, int Mask = 0, int SlotPlusOne = 0)
    {
        internal bool Valid => Source is not null || SlotPlusOne > 0;

        internal int Offset => BitOperations.PopCount((uint)Mask);

        internal ReadOnlySpan<PineValue> Fields => ((PineValue.ListValue)Source!).Items.Span[Offset..];

        internal Stage Header => ProgramStages.Of(Fields[0])[Offset];
    }

    // A terminal Eval is a boundary. Only prepare its operands here. Execution
    // of the target, including malformed inputs and native leaves, belongs to the VM.
    internal bool TryApply(
        PineValue.ListValue program,
        ReadOnlySpan<Value> arguments,
        out Value? target,
        out Value? resultOrEnvironment)
    {
        target = resultOrEnvironment = null;
        var order = arguments.Length;

        if (order is < 1 or > ProgramStages.Capacity)
            return false;

        var stages = program.Stages;

        for (var j = 0; j < order - 1; ++j)
        {
            if (stages[j] is not Stage.Constructor)
                return false;
        }

        if (stages[order - 1] is not (Stage.Constructor or Stage.TerminalEval))
            return false;

        var code = order == 1 ? new View(program) : ApplyPrefix(new View(program), order);

        if (!code.Valid)
            return false;

        if (stages[order - 1] is Stage.TerminalEval)
        {
            var input = Apply(Item(code, 2, DepthLimit), order - 1, DepthLimit);
            var encoded = Apply(Item(code, 1, DepthLimit), order - 1, DepthLimit);

            if (!input.Valid || !encoded.Valid)
                return false;

            resultOrEnvironment = Resolve(input, arguments, DepthLimit);
            target = Resolve(encoded, arguments, DepthLimit);
            return target is not null && resultOrEnvironment is not null;
        }

        var result = Apply(code, order - 1, DepthLimit);

        if (result.Mask != 0 && stages[order] is Stage.Constructor or Stage.TerminalEval)
        {
            // Check the work of every field now, including repeated edges.
            // This bounds both later materialization and selective reads.
            if (Resolve(result, arguments, DepthLimit, checkOnly: true) is null)
                return false;

            resultOrEnvironment = Value.CreateList(new DeferredList(program, arguments, result, _usedSlots));
            return true;
        }

        resultOrEnvironment = Resolve(result, arguments, DepthLimit);
        return resultOrEnvironment is not null;
    }

    private View Apply(View code, int slot, int depth)
    {
        if (depth <= 0 || !code.Valid || ++Nodes > NodeLimit)
            return default;

        return code.Header switch
        {
            Stage.LiteralTag => Item(code, 1, depth - 1),
            Stage.EnvironmentTag => new View(null, SlotPlusOne: slot + 1),
            Stage.ListTag => new View(code.Source, code.Mask | (1 << slot)),
            Stage.LabelTag => Apply(Item(code, 2, depth - 1), slot, depth - 1),

            _ =>
            throw new InvalidOperationException("Inconsistent constructor stage.")
        };
    }

    private Value? Resolve(View view, ReadOnlySpan<Value> arguments, int depth, bool checkOnly = false)
    {
        if (!view.Valid || depth <= 0)
            return null;

        if (view.Mask is 0)
        {
            if (view.SlotPlusOne == 0)
                return checkOnly ? Value.EmptyList : Value.Create(view.Source!);

            var slot = view.SlotPlusOne - 1;
            _usedSlots |= 1 << slot;
            return arguments[slot];
        }

        var length = view.Fields.Length;

        if (length is 0)
            return Value.EmptyList;

        if (length > NodeLimit - Nodes)
            return null;

        ++Lists;
        Items += length;
        var items = !checkOnly && length > 2 ? new Value[length] : null;
        Value? first = null;

        for (var i = 0; i < length; ++i)
        {
            var child = Resolve(Item(view, i, depth - 1), arguments, depth - 1, checkOnly);

            if (child is null)
                return null;

            if (checkOnly)
                continue;

            if (items is not null)
                items[i] = child;

            else if (i is 0)
                first = child;

            else
                return Value.CreateList2(first!, child);
        }

        if (checkOnly)
            return Value.EmptyList;

        return items is null ? Value.CreateList1(first!) : Value.CreateList(items);
    }
}

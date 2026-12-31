using Pine.Core.PineLanguage;
using System;

using Value = Pine.Core.Internal.PineValueInProcess;
using Stage = Pine.Core.PineLanguage.ProgramStages.Stage;

namespace Pine.Core.Runtime;

/// <summary>
/// Executes a proved constructor without decoding it. The stage proof establishes
/// purity, not cost. Charge each occurrence, even when two children share code.
/// On exhaustion abandon this bounded, effect-free attempt and use normal dispatch.
/// </summary>
internal struct ConstructorInterpreter
{
    private const int NodeLimit = 512;
    private const int DepthLimit = 32;

    internal int Nodes { get; private set; }
    internal int Lists { get; private set; }
    internal int Items { get; private set; }

    internal Value? TryEvaluate(PineValue.ListValue code, Value environment) =>
        code.Stages[0] is Stage.Constructor ? Construct(code, environment, DepthLimit) : null;

    private Value? Construct(PineValue.ListValue code, Value environment, int depth)
    {
        if (depth <= 0 || ++Nodes > NodeLimit)
            return null;

        var fields = code.Items.Span;

        switch (ProgramStages.Tag(((PineValue.BlobValue)fields[0]).Bytes.Span))
        {
            case Stage.LiteralTag:
                return Value.Create(fields[1]);

            case Stage.EnvironmentTag:
                return environment;

            case Stage.LabelTag:
                return Construct((PineValue.ListValue)fields[2], environment, depth - 1);

            case Stage.ListTag:
                break;

            default:
                throw new InvalidOperationException("Unexpected constructor header.");
        }

        var count = fields.Length - 1;

        if (count is 0)
            return Value.EmptyList;

        if (count > NodeLimit - Nodes)
            return null;

        ++Lists;
        Items += count;
        var items = count > 2 ? new Value[count] : null;
        Value? first = null;

        for (var i = 0; i < count; ++i)
        {
            var item = Construct((PineValue.ListValue)fields[i + 1], environment, depth - 1);

            if (item is null)
                return null;

            if (items is not null)
                items[i] = item;
            else if (i is 0)
                first = item;
            else
                return Value.CreateList2(first!, item);
        }

        return items is null ? Value.CreateList1(first!) : Value.CreateList(items);
    }
}

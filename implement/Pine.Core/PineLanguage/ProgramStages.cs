using System;

namespace Pine.Core.PineLanguage;

/// <summary>
/// Conservative facts about successive applications of a value as code. A later
/// byte describes the preceding result, for every choice of supplied environments.
/// This is derived metadata only, independent of encoding, hashing and equality.
/// </summary>
internal readonly struct ProgramStages
{
    internal enum Stage : byte
    {
        Unknown,
        Constructor,
        TerminalEval,
        General,
        Invalid,
        LiteralTag,
        EnvironmentTag,
        ListTag,
        EvalTag,
        LabelTag,
        ConditionalTag,
        BuiltinTag
    }

    internal const int Capacity = 4;

    private readonly uint _packed;

    private ProgramStages(uint packed) => _packed = packed;

    internal Stage this[int index] =>
        (uint)index < Capacity ? (Stage)(byte)(_packed >> (index * 8)) : Stage.Unknown;

    // During bootstrapping the expression encoder itself builds Pine lists.
    // Match the canonical UTF-32BE bytes without initializing its value tables.
    private static readonly byte[] s_list = Text.UnicodeUtility.EncodeUtf32BigEndian("List");

    private static readonly byte[] s_eval = Text.UnicodeUtility.EncodeUtf32BigEndian("Eval");

    private static readonly byte[] s_label = Text.UnicodeUtility.EncodeUtf32BigEndian("Label");

    private static readonly byte[] s_litral = Text.UnicodeUtility.EncodeUtf32BigEndian("Litral");

    private static readonly byte[] s_builtin = Text.UnicodeUtility.EncodeUtf32BigEndian("Builtin");

    private static readonly byte[] s_environment = Text.UnicodeUtility.EncodeUtf32BigEndian("Environment");

    private static readonly byte[] s_conditional = Text.UnicodeUtility.EncodeUtf32BigEndian("Conditional");

    internal static Stage Tag(ReadOnlySpan<byte> bytes) =>
        bytes.Length switch
        {
            16 when bytes.SequenceEqual(s_list) => Stage.ListTag,
            16 when bytes.SequenceEqual(s_eval) => Stage.EvalTag,
            20 when bytes.SequenceEqual(s_label) => Stage.LabelTag,
            24 when bytes.SequenceEqual(s_litral) => Stage.LiteralTag,
            28 when bytes.SequenceEqual(s_builtin) => Stage.BuiltinTag,
            44 when bytes.SequenceEqual(s_environment) => Stage.EnvironmentTag,
            44 when bytes.SequenceEqual(s_conditional) => Stage.ConditionalTag,

            _ =>
            Stage.Invalid
        };

    internal static ProgramStages Of(PineValue value) =>
        value is PineValue.ListValue list
        ?
        list.Stages
        :
        new((uint)Tag(((PineValue.BlobValue)value).Bytes.Span));

    internal static ProgramStages Classify(ReadOnlySpan<PineValue> fields)
    {
        if (fields.IsEmpty || fields[0] is not PineValue.BlobValue first)
            return new((uint)Stage.Invalid);

        var tag = Tag(first.Bytes.Span);
        uint prefix = 0;

        // Each List application removes a leading tag. At stage j the header
        // therefore comes from field j after j applications, not from the
        // union of operations in the operands. Never walk into literal data.
        for (var j = 0; j < Capacity; ++j)
        {
            var shift = j * 8;
            var count = fields.Length - j - 1;
            var safe = prefix | ((uint)Stage.Constructor << shift);

            if (j > 0)
                tag = count < 0 ? Stage.Invalid : Of(fields[j])[j];

            switch (tag)
            {
                case Stage.LiteralTag when count is 1:
                    var payload = Of(fields[j + 1])._packed;
                    return new(safe | ((payload & (uint.MaxValue << shift)) << 8));

                case Stage.EnvironmentTag when count is 0:
                    return new(safe);

                case Stage.LabelTag when count is 2:
                    var body = Of(fields[j + 2]);

                    return
                        body[j] is Stage.Constructor
                        ?
                        new(prefix | (body._packed & (uint.MaxValue << shift)))
                        :
                        new(prefix);

                case Stage.ListTag:
                    for (var i = j + 1; i < fields.Length; ++i)
                    {
                        if (fields[i] is not PineValue.ListValue item || item.Stages[j] is not Stage.Constructor)
                            return new(prefix);
                    }

                    prefix = safe;
                    break;

                case Stage.EvalTag when count is 2:
                    if (Of(fields[j + 1])[j] is Stage.Constructor && Of(fields[j + 2])[j] is Stage.Constructor)
                        return new(prefix | ((uint)Stage.TerminalEval << shift));

                    goto case Stage.General;

                case Stage.General:
                case Stage.BuiltinTag when count is 2:
                case Stage.ConditionalTag when count is 3:
                    return new(prefix | ((uint)Stage.General << shift));

                case Stage.Unknown:
                    return new(prefix);

                default:
                    return new(prefix | ((uint)Stage.Invalid << shift));
            }
        }

        return new(prefix);
    }
}

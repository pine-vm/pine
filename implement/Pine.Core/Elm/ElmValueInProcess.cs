using Pine.Core.Internal;
using System.Collections.Generic;

namespace Pine.Core.Elm;

/// <summary>
/// Helpers for constructing Elm values in the in-process representation.
/// </summary>
public static class ElmValueInProcess
{
    private static readonly PineValueInProcess s_choiceTypeTag =
        PineValueInProcess.Create(ElmValue.ElmChoiceTypeTagNameAsValue);

    /// <summary>
    /// Creates a lazily materialized Elm choice value in the flat
    /// <c>[&lt;Choice&gt;, tag, arg0, ...]</c> layout.
    /// </summary>
    public static PineValueInProcess CreateChoice(
        PineValueInProcess tag,
        IReadOnlyList<PineValueInProcess> tagArgs)
    {
        var count = tagArgs.Count;
        var items = new PineValueInProcess[2 + count];
        items[0] = s_choiceTypeTag;
        items[1] = tag;

        for (var index = 0; index < count; index++)
            items[2 + index] = tagArgs[index];

        return PineValueInProcess.CreateList(items);
    }
}

using Pine.Core.Encodings;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.InternalExpression;
using System;

using ScanSliceBody = Pine.Core.Runtime.InternalExpression.Expression.ScanSliceBody;
using Expression = Pine.Core.PineLanguage.Expression;

namespace Pine.Core.CodeGen.Pine;

/// <summary>
/// Portable Pine loops for scanning windows of a sequence without passing a callback.
/// The VM compiler recognizes saturated calls with constant keys and stride.
/// </summary>
public static class SequenceScanExpressionTemplate
{
    /// <summary>Builds a fixed-key scan with independent step, using Pine skip semantics at each offset.</summary>
    public static Expression Build(
        Expression sequence,
        Expression offset,
        PineValue.ListValue keys,
        int step,
        bool whileMatching)
    {
        ArgumentOutOfRangeException.ThrowIfNegativeOrZero(step);

        if (!ValidKeys(keys))
            throw new ArgumentException("Scan keys must be nonempty list or blob windows.", nameof(keys));

        var body = whileMatching ? ScanSliceBody.While : ScanSliceBody.Until;
        return body.CallWith(sequence, offset, Integer(step), Expression.LitralInst(keys));
    }

    internal static bool ValidKeys(PineValue.ListValue keys)
    {
        foreach (var key in keys.Items.Span)
        {
            if (key is not (PineValue.ListValue { Items.Length: > 0 } or PineValue.BlobValue { Bytes.Length: > 0 }))
                return false;
        }

        return keys.Items.Length > 0;
    }

    private static Expression Integer(int value) => Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(value));
}

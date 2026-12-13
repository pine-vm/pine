using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;

namespace Pine.Core.Elm.ElmInElm;

/// <summary>Converts between native Pine values and the Pine encoding of the Elm <c>PineLanguage.Value</c> type.</summary>
public static class PineLanguageValueEncoding
{
    private static readonly PineValue s_blobTag = StringEncoding.ValueFromString("BlobValue");

    private static readonly PineValue s_listTag = StringEncoding.ValueFromString("ListValue");

    /// <summary>Encodes a value for an Elm function accepting <c>PineLanguage.Value</c>.</summary>
    public static PineValue Encode(PineValue value) =>
        value switch
        {
            PineValue.BlobValue =>
            PineValue.List(
                [
                    ElmValue.ElmChoiceTypeTagNameAsValue, s_blobTag,
                    PineValue.List([ElmValue.ElmChoiceTypeTagNameAsValue, ElmValue.ElmBytesTypeTagNameAsValue, value])
                ]),

            PineValue.ListValue list =>
            PineValue.List(
                [
                ElmValue.ElmChoiceTypeTagNameAsValue,
                s_listTag,
                PineValue.List(EncodeItems(list.Items.Span))
                ]),

            _ =>
            throw new NotImplementedException(nameof(Encode) + " does not handle value variant: " + value.GetType().Name)
        };

    private static PineValue[] EncodeItems(ReadOnlySpan<PineValue> items)
    {
        var encoded = new PineValue[items.Length];

        for (var index = 0; index < items.Length; ++index)
            encoded[index] = Encode(items[index]);

        return encoded;
    }

    /// <summary>Unwraps the Elm constructors directly, retaining each underlying blob and shared subtree.</summary>
    public static Result<string, PineValue> Decode(PineValue value) =>
        Decode(value, new Dictionary<PineValue, PineValue>(ReferenceEqualityComparer.Instance));

    private static Result<string, PineValue> Decode(PineValue value, Dictionary<PineValue, PineValue> decoded)
    {
        if (decoded.TryGetValue(value, out var reused))
            return reused;

        if (!TryReadUnaryChoice(value, out var tag, out var argument))
            return "Expected a unary Elm constructor for PineLanguage.Value.";

        PineValue result;

        if (tag == s_blobTag)
        {
            if (!TryReadUnaryChoice(argument, out var bytesTag, out var blob) ||
                bytesTag != ElmValue.ElmBytesTypeTagNameAsValue || blob is not PineValue.BlobValue)
            {
                return "Expected Elm Bytes in PineLanguage.BlobValue.";
            }

            result = blob;
        }
        else if (tag == s_listTag && argument is PineValue.ListValue list)
        {
            var items = new PineValue[list.Items.Length];

            for (var index = 0; index < items.Length; ++index)
            {
                var child = Decode(list.Items.Span[index], decoded);

                if (child.IsErrOrNull() is { } error)
                    return $"PineLanguage.ListValue item {index}: {error}";

                items[index] = child.Extract(error => throw new InvalidOperationException(error));
            }

            result = PineValue.List(items);
        }
        else
        {
            return "Expected PineLanguage.BlobValue Bytes or PineLanguage.ListValue (List Value).";
        }

        decoded.Add(value, result);
        return result;
    }

    internal static bool TryReadUnaryChoice(PineValue value, out PineValue tag, out PineValue argument)
    {
        if (value is PineValue.ListValue list && list.Items.Span is [var marker, var name, var item] &&
            ElmValue.IsFlatChoiceTypeTag(marker))
        {
            tag = name;
            argument = item;
            return true;
        }

        tag = argument = PineValue.EmptyList;
        return false;
    }
}

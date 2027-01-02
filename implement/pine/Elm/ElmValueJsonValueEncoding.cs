using Pine.Core.Elm;
using Pine.Core.Encodings;
using Pine.Core.PineLanguage;
using System;
using System.Globalization;
using System.Linq;
using System.Numerics;
using System.Text.Json;

namespace Pine.Elm;

/// <summary>
/// Mirroring how the Elm kernel libraries encode JSON values:
/// https://github.com/pine-vm/pine/blob/4f08d38c56b59a27ee9f92c56fd25cb3be0dc1e5/implement/pine/Elm/elm-compiler/elm-kernel-modules/Json/Encode.elm#L6-L13
/// </summary>
public class ElmValueJsonValueEncoding
{
    /// <summary>
    /// Build the same Json.Encode.Value as Json.Decode.decodeString Json.Decode.value,
    /// without serializing and parsing an already validated JSON document again.
    /// </summary>
    public static PineValue EncodeJsonElement(JsonElement element)
    {
        switch (element.ValueKind)
        {
            case JsonValueKind.Object:

                // Keep order and duplicate keys. Json.Decode.field selects the last occurrence.
                var fields = new PineValue[element.GetPropertyCount()];
                var fieldIndex = 0;

                foreach (var field in element.EnumerateObject())
                {
                    fields[fieldIndex++] =
                        PineValue.List(
                            [ElmValueEncoding.StringAsPineValue(field.Name), EncodeJsonElement(field.Value)]);
                }

                return ElmValueEncoding.TagAsPineValue("ObjectValue", [PineValue.List(fields)]);

            case JsonValueKind.Array:
                var items = new PineValue[element.GetArrayLength()];
                var itemIndex = 0;

                foreach (var item in element.EnumerateArray())
                {
                    items[itemIndex++] = EncodeJsonElement(item);
                }

                return ElmValueEncoding.TagAsPineValue("ArrayValue", [PineValue.List(items)]);

            case JsonValueKind.String:
                return
                    ElmValueEncoding.TagAsPineValue(
                        "StringValue",
                        [
                        ElmValueEncoding.StringAsPineValue(element.GetString()!)
                        ]);

            case JsonValueKind.Number:
                if (element.TryGetInt64(out var integer))
                    return ElmValueEncoding.TagAsPineValue("IntValue", [IntegerEncoding.EncodeSignedInteger(integer)]);

                // Pine keeps the exact source text for decimals and exponents, and supports arbitrary integers.
                var raw = element.GetRawText();

                if (raw.AsSpan().ContainsAny('.', 'e', 'E'))
                    return ElmValueEncoding.TagAsPineValue("FloatValue", [ElmValueEncoding.StringAsPineValue(raw)]);

                var bigInteger = BigInteger.Parse(raw, CultureInfo.InvariantCulture);

                return ElmValueEncoding.TagAsPineValue("IntValue", [IntegerEncoding.EncodeSignedInteger(bigInteger)]);

            case JsonValueKind.True:
            case JsonValueKind.False:
                return
                    ElmValueEncoding.TagAsPineValue(
                        "BoolValue",
                        [element.GetBoolean() ? PineKernelValues.TrueValue : PineKernelValues.FalseValue]);

            case JsonValueKind.Null:
                return ElmValueEncoding.TagAsPineValue("NullValue", []);

            default:
                throw new ArgumentException("Expected a JSON value.", nameof(element));
        }
    }

    public static PineValue EncodeAsJsonValuePineValue(ElmValue elmValue)
    {
        var (tagName, tagArg) = EncodeAsJsonValueTaggedPineValue(elmValue);

        return ElmValueEncoding.TagAsPineValue(tagName, [tagArg]);
    }

    public static (string tagName, PineValue tagArg) EncodeAsJsonValueTaggedPineValue(ElmValue elmValue)
    {
        /*
        type Value
            = NullValue
            | BoolValue Bool
            | IntValue Int
            | StringValue String
            | ArrayValue (List Value)
            | ObjectValue (List ( String, Value ))
            | FloatValue String
         * */

        if (elmValue is ElmValue.ElmString elmString)
        {
            return ("StringValue", ElmValueEncoding.StringAsPineValue(elmString.Value));
        }

        if (elmValue is ElmValue.ElmInteger elmInt)
        {
            return ("IntValue", IntegerEncoding.EncodeSignedInteger(elmInt.Value));
        }

        if (elmValue is ElmValue.ElmList elmList)
        {
            var listItems =
                elmList.Items
                .Select(EncodeAsJsonValuePineValue).ToArray();

            return ("ArrayValue", PineValue.List(listItems));
        }

        if (elmValue is ElmValue.ElmTag elmTag)
        {
            if (elmTag.TagName is "True")
            {
                return ("BoolValue", PineKernelValues.TrueValue);
            }

            if (elmTag.TagName is "False")
            {
                return ("BoolValue", PineKernelValues.FalseValue);
            }

            /*
             * The automatic generation of JSON encoders for Elm types maps Elm tags to JSON objects,
             * creating a JSON object with a single key-value pair where the key is the tag name and
             * the value is an array of the tag's arguments.
             * */

            return
                ("ObjectValue",
                PineValue.List(
                    [
                        PineValue.List(
                            [
                            ElmValueEncoding.StringAsPineValue(elmTag.TagName),
                            EncodeAsJsonValuePineValue(ElmValue.ListInstance(elmTag.Arguments))
                            ])
                    ]));
        }

        if (elmValue is ElmValue.ElmRecord elmRecord)
        {
            var recordFields = new PineValue[elmRecord.Fields.Count];

            for (var i = 0; i < elmRecord.Fields.Count; i++)
            {
                var (fieldName, fieldValue) = elmRecord.Fields[i];

                recordFields[i] =
                    PineValue.List(
                        [
                        ElmValueEncoding.StringAsPineValue(fieldName),
                        EncodeAsJsonValuePineValue(fieldValue)
                        ]);
            }

            return
                ("ObjectValue",
                PineValue.List(recordFields));
        }

        if (elmValue is ElmValue.ElmBytes elmBytes)
        {
            var asBase64String = Convert.ToBase64String(elmBytes.Value.Span);

            return
                ("ObjectValue",
                PineValue.List(
                    [
                        PineValue.List(
                            [
                            ElmValueEncoding.StringAsPineValue("AsBase64"),
                            EncodeAsJsonValuePineValue(ElmValue.StringInstance(asBase64String))
                            ])
                    ]));
        }

        if (elmValue is ElmValue.ElmChar elmChar)
        {
            return
                ("StringValue",
                ElmValueEncoding.StringAsPineValue(new string((char)elmChar.Value, 1)));
        }

        if (elmValue is ElmValue.ElmFloat elmFloat)
        {
            var asDouble =
                (double)elmFloat.Numerator / (double)elmFloat.Denominator;

            return
                ("FloatValue",
                ElmValueEncoding.StringAsPineValue(System.Text.Json.JsonSerializer.Serialize(asDouble)));
        }

        throw new NotImplementedException(
            "JSON encoding not implemented for Elm value of type " + elmValue.GetType());
    }
}

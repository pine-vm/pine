using Microsoft.CodeAnalysis.CSharp;
using Pine.Core.Addressing;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;
using System.Globalization;
using System.Linq;
using System.Numerics;

namespace Pine.Core.DotNet;

internal sealed class PineCSharpLiteralNaming(ConcurrentPineValueHashCache hashCache)
{
    private readonly Dictionary<string, PineValue> _declarations = new(StringComparer.Ordinal);

    public (string Name, BigInteger? Integer, string? Text) DescribeValue(PineValue value)
    {
        var integer = IntegerEncoding.ParseSignedIntegerStrict(value).IsOkOrNullable();

        if (integer is { } number)
        {
            var magnitude = BigInteger.Abs(number);
            var hexadecimal = magnitude.ToString("x", CultureInfo.InvariantCulture).TrimStart('0');

            return
                (Register(
                    "Value_int_" + (number.Sign < 0 ? "neg" : "pos") + "_" +
                    magnitude.ToString(CultureInfo.InvariantCulture) +
                    (magnitude < 16 ? "" : "_0x" + hexadecimal),
                    value),
                number,
                null);
        }

        var hash = ShortHash(value);

        var text =
            value is PineValue.BlobValue blob && blob.Bytes.Length % 4 == 0
            ?
            StringEncoding.StringFromBlobValue(blob.Bytes).IsOkOrNull()
            :
            null;

        if (text is not null && text.All(character => char.IsLetterOrDigit(character) || character == '_'))
        {
            var preview = text.AsSpan(0, Math.Min(text.Length, 16));
            var name = string.Concat("Value_string_", preview, "_", hash);

            if (SyntaxFacts.IsValidIdentifier(name))
                return (Register(name, value), null, text);
        }

        return (Register("Value_" + hash, value), null, text);
    }

    public string TableName(string prefix, PineValue contents) =>
        Register(prefix + "_" + ShortHash(contents), contents);

    private string ShortHash(PineValue value) =>
        Convert.ToHexStringLower(hashCache.GetHash(value).Span[..5]);

    private string Register(string name, PineValue value)
    {
        if (_declarations.TryGetValue(name, out var previous) && !previous.Equals(value))
            throw new InvalidOperationException("Distinct literals have the same generated C# name: " + name);

        _declarations[name] = value;
        return name;
    }
}

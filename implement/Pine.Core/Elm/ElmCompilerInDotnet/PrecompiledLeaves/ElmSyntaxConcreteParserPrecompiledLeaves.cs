using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.ElmInElm;
using Pine.Core.Encodings;
using Pine.Core.Files;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using System;
using System.Buffers.Binary;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Numerics;

namespace Pine.Core.Elm.ElmCompilerInDotnet.PrecompiledLeaves;

/// <summary>
/// Precompiled leaves for the recursive string scanners in
/// <c>ElmSyntax.Concrete.Parser.StringParsing</c>, the module shared by the direct-source parser
/// (<c>ElmSyntax.Concrete.Parser.FromString</c>) and the tokenizer
/// (<c>ElmSyntax.Concrete.Parser.TokensFromString</c>). Because both parsers call the same
/// declarations, a single set of leaves accelerates both.
/// </summary>
public static class ElmSyntaxConcreteParserPrecompiledLeaves
{
    private const string StringParsingModuleName = "ElmSyntax.Concrete.Parser.StringParsing";

    private static readonly string[] s_stringParsingFunctionNames =
        [
            "skipInlineWhitespace",
            "skipWhitespaceAt",
            "skipToIdentifierEnd",
            "skipToAsciiDecimalDigitEnd",
            "skipToAsciiHexDigitEnd",
            "numberEndDecimal",
            "isFloatLiteralAt",
            "scanUnicodeEscapeDigits",
            "convert0OrMoreHexadecimalValue",
            "findLiteralRunEnd",
            "skipOperatorChars",
        ];

    internal static IEnumerable<DeclQualifiedName> SourceDeclarations =>
        s_stringParsingFunctionNames.Select(name => DeclQualifiedName.Create(StringParsingModuleName.Split('.'), name));

    /// <summary>Gets the leaf key for skipping inline whitespace.</summary>
    public static PineValue SkipInlineWhitespaceLeafKey => LeafKey(StringParsingModuleName, "skipInlineWhitespace");

    /// <summary>Gets the leaf key for skipping whitespace with location tracking.</summary>
    public static PineValue SkipWhitespaceAtLeafKey => LeafKey(StringParsingModuleName, "skipWhitespaceAt");

    /// <summary>Gets the leaf key for scanning to an identifier's end.</summary>
    public static PineValue SkipToIdentifierEndLeafKey => LeafKey(StringParsingModuleName, "skipToIdentifierEnd");

    /// <summary>Gets the leaf key for scanning to an ASCII decimal number's end.</summary>
    public static PineValue SkipToAsciiDecimalDigitEndLeafKey =>
        LeafKey(StringParsingModuleName, "skipToAsciiDecimalDigitEnd");

    /// <summary>Gets the leaf key for scanning to an ASCII hexadecimal number's end.</summary>
    public static PineValue SkipToAsciiHexDigitEndLeafKey =>
        LeafKey(StringParsingModuleName, "skipToAsciiHexDigitEnd");

    /// <summary>Gets the leaf key for scanning the decimal portion of an Elm number.</summary>
    public static PineValue NumberEndDecimalLeafKey =>
        LeafKey(StringParsingModuleName, "numberEndDecimal");

    /// <summary>Gets the leaf key for testing whether a numeric literal is a float.</summary>
    public static PineValue IsFloatLiteralAtLeafKey =>
        LeafKey(StringParsingModuleName, "isFloatLiteralAt");

    /// <summary>Gets the leaf key for accumulating hexadecimal digits.</summary>
    public static PineValue Convert0OrMoreHexadecimalValueLeafKey =>
        LeafKey(StringParsingModuleName, "convert0OrMoreHexadecimalValue");

    /// <summary>Gets the leaf key for scanning Unicode escape digits.</summary>
    public static PineValue ScanUnicodeEscapeDigitsLeafKey =>
        LeafKey(StringParsingModuleName, "scanUnicodeEscapeDigits");

    /// <summary>Gets the leaf key for finding a literal run's end.</summary>
    public static PineValue FindLiteralRunEndLeafKey => LeafKey(StringParsingModuleName, "findLiteralRunEnd");

    /// <summary>Gets the leaf key for skipping operator characters.</summary>
    public static PineValue SkipOperatorCharsLeafKey => LeafKey(StringParsingModuleName, "skipOperatorChars");

    private static readonly Lazy<IReadOnlyDictionary<(string moduleName, string functionName), LeafInfo>> s_leafInfos =
        new(BuildLeafInfos);

    private sealed record LeafInfo(PineValue LeafKey, PineValue EnvFunctionsValue);

    private readonly record struct TriviaScan(
        BigInteger Offset,
        BigInteger Row,
        BigInteger Column);

    private static IReadOnlyDictionary<(string moduleName, string functionName), LeafInfo> BuildLeafInfos()
    {
        var mergedTree = BundledFiles.ElmKernelModulesDefault.Value;
        var compilerSourceTree = BundledFiles.CompilerSourceContainerFilesDefault.Value;

        var parserSourceTree =
            compilerSourceTree.GetNodeAtPath(["pine-elm-syntax", "src"])
            ?? throw new Exception("Did not find pine-elm-syntax/src");

        foreach (var (path, file) in parserSourceTree.EnumerateFilesTransitive())
        {
            mergedTree = mergedTree.SetNodeAtPathSorted(path, FileTree.File(file));
        }

        var compiledEnv =
            ElmCompiler.CompileInteractiveEnvironment(
                mergedTree,
                rootDeclarations: [.. SourceDeclarations])
            .Map(result => result.compiledEnvValue)
            .Extract(
                error => throw new Exception(
                    "Failed compiling ElmSyntax.Concrete.Parser modules to derive leaf info: " + error));

        var parsedEnv =
            ElmInteractiveEnvironment.ParseInteractiveEnvironment(compiledEnv)
            .Extract(
                error => throw new Exception(
                    "Failed parsing ElmSyntax.Concrete.Parser modules to derive leaf info: " + error));

        var parseCache = new PineVMParseCache();
        var infos = new Dictionary<(string moduleName, string functionName), LeafInfo>();

        AddModuleFunctions(StringParsingModuleName, s_stringParsingFunctionNames);

        return infos;

        void AddModuleFunctions(string moduleName, IEnumerable<string> functionNames)
        {
            var module =
                parsedEnv.Modules
                .First(parsedModule => parsedModule.moduleName == moduleName)
                .moduleContent;

            foreach (var functionName in functionNames)
            {
                var record =
                    FunctionRecord.ParseFunctionRecordTagged(
                        module.FunctionDeclarations[functionName],
                        parseCache)
                    .Extract(
                        error => throw new Exception(
                            $"Failed parsing {moduleName}.{functionName} function record: {error}"));

                infos.Add(
                    (moduleName, functionName),
                    new(
                        ExpressionEncoding.EncodeExpressionAsValue(record.InnerFunction),
                        PineValue.List([.. record.EnvFunctions.ToArray()])));
            }
        }
    }

    /// <summary>Skips inline whitespace from the current string offset.</summary>
    public static PineValueInProcess? SkipInlineWhitespaceLeafDelegate(PineValueInProcess environment) =>
        ScanStringOffset(environment, "skipInlineWhitespace", ScanKeys.InlineWhitespace);

    /// <summary>
    /// Advances the parser state over whitespace while keeping the source location.
    /// </summary>
    public static PineValueInProcess? SkipWhitespaceAtLeafDelegate(PineValueInProcess environment)
    {
        if (!EnvironmentMatches(environment, StringParsingModuleName, "skipWhitespaceAt") ||
            !TryGetStringBytes(environment.ValueFromPathOrEmptyList([1]), out var source) ||
            !TryParseNonnegativeInteger(environment, [2], out var offset) ||
            !TryParseNonnegativeInteger(environment, [3], out var row) ||
            !TryParseNonnegativeInteger(environment, [4], out var column))
        {
            return null;
        }

        var scanned = ScanWhitespace(source, offset, row, column);

        return
            PineValueInProcess.CreateList(
                [
                PineValueInProcess.CreateInteger(scanned.Offset),
                PineValueInProcess.CreateInteger(scanned.Row),
                PineValueInProcess.CreateInteger(scanned.Column),
                ]);
    }

    /// <summary>Scans from the current offset to an identifier's end.</summary>
    public static PineValueInProcess? SkipToIdentifierEndLeafDelegate(PineValueInProcess environment) =>
        ScanStringOffset(
            environment,
            "skipToIdentifierEnd",
            ScanKeys.Identifier);

    /// <summary>Scans from the current offset to an ASCII decimal number's end.</summary>
    public static PineValueInProcess? SkipToAsciiDecimalDigitEndLeafDelegate(PineValueInProcess environment) =>
        ScanStringOffset(environment, "skipToAsciiDecimalDigitEnd", ScanKeys.Decimal);

    /// <summary>Scans from the current offset to an ASCII hexadecimal number's end.</summary>
    public static PineValueInProcess? SkipToAsciiHexDigitEndLeafDelegate(PineValueInProcess environment) =>
        ScanStringOffset(environment, "skipToAsciiHexDigitEnd", ScanKeys.Hexadecimal);

    /// <summary>Scans a decimal number's fractional and exponent suffixes in one operation.</summary>
    public static PineValueInProcess? NumberEndDecimalLeafDelegate(PineValueInProcess environment)
    {
        if (!EnvironmentMatches(environment, StringParsingModuleName, "numberEndDecimal") ||
            !TryGetStringBytes(environment.ValueFromPathOrEmptyList([1]), out var source) ||
            !TryParseNonnegativeInteger(environment, [2], out var offset))
        {
            return null;
        }

        var sourceCodePointCount = source.Length / 4;

        while (offset < sourceCodePointCount &&
            ReadStringCodePoint(source, (int)offset) is >= '0' and <= '9')
        {
            offset++;
        }

        if (offset + 1 < sourceCodePointCount &&
            ReadStringCodePoint(source, (int)offset) is '.' &&
            ReadStringCodePoint(source, (int)(offset + 1)) is >= '0' and <= '9')
        {
            offset += 2;

            while (offset < sourceCodePointCount &&
                ReadStringCodePoint(source, (int)offset) is >= '0' and <= '9')
            {
                offset++;
            }
        }

        if (offset < sourceCodePointCount &&
            ReadStringCodePoint(source, (int)offset) is 'e' or 'E')
        {
            offset++;

            if (offset < sourceCodePointCount &&
                ReadStringCodePoint(source, (int)offset) is '+' or '-')
            {
                offset++;
            }

            while (offset < sourceCodePointCount &&
                ReadStringCodePoint(source, (int)offset) is >= '0' and <= '9')
            {
                offset++;
            }
        }

        return PineValueInProcess.CreateInteger(offset);
    }

    /// <summary>Tests a numeric literal for a decimal or exponent marker without allocating slices.</summary>
    public static PineValueInProcess? IsFloatLiteralAtLeafDelegate(PineValueInProcess environment)
    {
        if (!EnvironmentMatches(environment, StringParsingModuleName, "isFloatLiteralAt") ||
            !TryGetStringBytes(environment.ValueFromPathOrEmptyList([1]), out var source) ||
            !TryParseNonnegativeInteger(environment, [2], out var offset))
        {
            return null;
        }

        var sourceCodePointCount = source.Length / 4;

        while (offset < sourceCodePointCount)
        {
            switch (ReadStringCodePoint(source, (int)offset))
            {
                case '.':
                case 'e':
                case 'E':
                    return s_true;

                default:
                    offset++;
                    break;
            }
        }

        return s_false;
    }

    /// <summary>Accumulates hexadecimal digits without creating a slice for every digit.</summary>
    public static PineValueInProcess? Convert0OrMoreHexadecimalValueLeafDelegate(PineValueInProcess environment)
    {
        if (!EnvironmentMatches(
            environment,
            StringParsingModuleName,
            "convert0OrMoreHexadecimalValue") ||
            !TryParseNonnegativeInteger(environment, [1], out var value) ||
            !TryParseNonnegativeInteger(environment, [2], out var offset) ||
            !TryGetStringBytes(environment.ValueFromPathOrEmptyList([3]), out var source))
        {
            return null;
        }

        var sourceCodePointCount = source.Length / 4;

        while (offset < sourceCodePointCount)
        {
            if (!TryHexDigitValue(ReadStringCodePoint(source, (int)offset), out var digit))
            {
                return s_nothing;
            }

            value = value * 16 + digit;
            offset++;
        }

        return Just(PineValueInProcess.CreateInteger(value));
    }

    /// <summary>Skips operator characters from the current string offset.</summary>
    public static PineValueInProcess? SkipOperatorCharsLeafDelegate(PineValueInProcess environment)
    {
        if (!EnvironmentMatches(environment, StringParsingModuleName, "skipOperatorChars") ||
            !TryGetStringBytes(environment.ValueFromPathOrEmptyList([1]), out var source) ||
            !TryParseNonnegativeInteger(environment, [2], out var offset) ||
            !TryParseNonnegativeInteger(environment, [3], out var offsetMax))
        {
            return null;
        }

        var bound = (int)BigInteger.Min(offsetMax, source.Length / 4);
        return ScanStringOffset(source[..(bound * 4)], offset, ScanKeys.Operator);
    }

    /// <summary>Scans and decodes Unicode escape digits.</summary>
    public static PineValueInProcess? ScanUnicodeEscapeDigitsLeafDelegate(PineValueInProcess environment)
    {
        if (!EnvironmentMatches(environment, StringParsingModuleName, "scanUnicodeEscapeDigits") ||
            !TryGetStringBytes(environment.ValueFromPathOrEmptyList([1]), out var source) ||
            !TryParseNonnegativeInteger(environment, [2], out var offset))
        {
            return null;
        }

        var sourceCodePointCount = source.Length / 4;

        if (offset >= sourceCodePointCount ||
            !TryHexDigitValue(ReadStringCodePoint(source, (int)offset), out var firstDigit))
        {
            return s_nothing;
        }

        BigInteger value = firstDigit;
        offset++;

        while (offset < sourceCodePointCount &&
            TryHexDigitValue(ReadStringCodePoint(source, (int)offset), out var digit))
        {
            value = value * 16 + digit;
            offset++;
        }

        return
            Just(
                PineValueInProcess.CreateList(
                    [PineValueInProcess.CreateInteger(offset), PineValueInProcess.CreateInteger(value)]));
    }

    /// <summary>Finds the boundary ending a literal run.</summary>
    public static PineValueInProcess? FindLiteralRunEndLeafDelegate(PineValueInProcess environment)
    {
        if (!EnvironmentMatches(environment, StringParsingModuleName, "findLiteralRunEnd") ||
            !TryParseLiteralTermination(
                environment.ValueFromPathOrEmptyList([1]),
                out var termination) ||
            !TryGetStringBytes(environment.ValueFromPathOrEmptyList([2]), out var source) ||
            !TryParseNonnegativeInteger(environment, [3], out var offset))
        {
            return null;
        }

        var sourceCodePointCount = source.Length / 4;
        var boundaries = termination is LiteralTermination.SingleQuote ? ScanKeys.SingleQuoted : ScanKeys.DoubleQuoted;

        while (offset < sourceCodePointCount)
        {
            offset =
                boundaries.ScanBlob(source.Span, (int)offset * 4, 4, whileMatching: false, int.MaxValue, out _) / 4;

            if (sourceCodePointCount <= offset)
                break;

            var index = (int)offset;
            var codePoint = ReadStringCodePoint(source, index);

            if ((termination is LiteralTermination.SingleQuote && codePoint is '\'') ||
                (termination is LiteralTermination.DoubleQuote && codePoint is '"') ||
                (termination is LiteralTermination.TripleQuote &&
                codePoint is '"' &&
                index + 2 < sourceCodePointCount &&
                ReadStringCodePoint(source, index + 1) is '"' &&
                ReadStringCodePoint(source, index + 2) is '"'))
            {
                return LiteralRunResult(offset, "LiteralRunTermination");
            }

            if (codePoint is '\\')
            {
                return LiteralRunResult(offset, "LiteralRunBackslash");
            }

            if (codePoint is '\n')
            {
                return LiteralRunResult(offset, "LiteralRunNewlineLF");
            }

            if (codePoint is '\r')
            {
                return
                    LiteralRunResult(
                        offset,
                        index + 1 < sourceCodePointCount &&
                        ReadStringCodePoint(source, index + 1) is '\n'
                        ?
                        "LiteralRunNewlineCRLF"
                        :
                        "LiteralRunNewlineCR");
            }

            offset++;
        }

        return LiteralRunResult(offset, "LiteralRunUnterminated");
    }

    private static PineValueInProcess? ScanStringOffset(
        PineValueInProcess environment,
        string functionName,
        PineValueInProcess.SliceScanPlan keys)
    {
        if (!EnvironmentMatches(environment, StringParsingModuleName, functionName) ||
            !TryGetStringBytes(environment.ValueFromPathOrEmptyList([1]), out var source) ||
            !TryParseNonnegativeInteger(environment, [2], out var offset))
        {
            return null;
        }

        return ScanStringOffset(source, offset, keys);
    }

    private static PineValueInProcess ScanStringOffset(
        ReadOnlyMemory<byte> source,
        BigInteger offset,
        PineValueInProcess.SliceScanPlan keys)
    {
        if (offset >= source.Length / 4)
            return PineValueInProcess.CreateInteger(offset);

        var end = keys.ScanBlob(source.Span, (int)offset * 4, 4, whileMatching: true, int.MaxValue, out _);
        return PineValueInProcess.CreateInteger(end / 4);
    }

    private static class ScanKeys
    {
        internal static readonly PineValueInProcess.SliceScanPlan InlineWhitespace = Create(" \t");

        internal static readonly PineValueInProcess.SliceScanPlan Identifier =
            Create("_0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ");

        internal static readonly PineValueInProcess.SliceScanPlan Decimal = Create("0123456789");

        internal static readonly PineValueInProcess.SliceScanPlan Hexadecimal = Create("0123456789abcdefABCDEF");

        internal static readonly PineValueInProcess.SliceScanPlan Operator = Create("+-/*=.$<>:&|^?%#!");

        internal static readonly PineValueInProcess.SliceScanPlan SingleQuoted = Create("'\\\n\r");

        internal static readonly PineValueInProcess.SliceScanPlan DoubleQuoted = Create("\"\\\n\r");

        private static PineValueInProcess.SliceScanPlan Create(string characters) =>
            new(
                PineValue.List(
                    [
                    .. characters.Select(character => StringEncoding.BlobValueFromString(character.ToString()))
                    ]));
    }

    private static TriviaScan ScanWhitespace(
        ReadOnlyMemory<byte> source,
        BigInteger offset,
        BigInteger row,
        BigInteger column)
    {
        var sourceCodePointCount = source.Length / 4;

        while (offset < sourceCodePointCount)
        {
            var index = (int)offset;

            switch (ReadStringCodePoint(source, index))
            {
                case ' ':
                case '\t':
                    offset++;
                    column++;
                    continue;

                case '\n':
                    offset++;
                    row++;
                    column = 1;
                    continue;

                case '\r':
                    offset +=
                        index + 1 < sourceCodePointCount &&
                        ReadStringCodePoint(source, index + 1) is '\n'
                        ?
                        2
                        :
                        1;

                    row++;
                    column = 1;
                    continue;

                default:
                    return new(offset, row, column);
            }
        }

        return new(offset, row, column);
    }

    private static bool TryGetStringBytes(PineValue value, out ReadOnlyMemory<byte> bytes)
    {
        if (value is PineValue.ListValue stringValue &&
            stringValue.Items.Length is 3 &&
            ElmValue.IsFlatChoiceTypeTag(stringValue.Items.Span[0]) &&
            stringValue.Items.Span[1] == ElmValue.ElmStringTypeTagNameAsValue &&
            stringValue.Items.Span[2] is PineValue.BlobValue chars &&
            chars.Bytes.Length % 4 is 0)
        {
            bytes = chars.Bytes;
            return true;
        }

        bytes = ReadOnlyMemory<byte>.Empty;
        return false;
    }

    private static uint ReadStringCodePoint(ReadOnlyMemory<byte> bytes, int index) =>
        BinaryPrimitives.ReadUInt32BigEndian(bytes.Span.Slice(index * 4, 4));

    private static bool TryParseNonnegativeInteger(
        PineValueInProcess environment,
        ReadOnlySpan<int> path,
        out BigInteger integer)
    {
        var parsed = environment.IntegerFromPathOrNull(path);

        if (parsed is null || parsed < 0)
        {
            integer = 0;
            return false;
        }

        integer = parsed.Value;
        return true;
    }

    private static bool TryParseLiteralTermination(PineValue value, out LiteralTermination termination)
    {
        if (value == s_singleQuoteTermination)
        {
            termination = LiteralTermination.SingleQuote;
            return true;
        }

        if (value == s_doubleQuoteTermination)
        {
            termination = LiteralTermination.DoubleQuote;
            return true;
        }

        if (value == s_tripleQuoteTermination)
        {
            termination = LiteralTermination.TripleQuote;
            return true;
        }

        termination = default;
        return false;
    }

    private enum LiteralTermination
    {
        SingleQuote,
        DoubleQuote,
        TripleQuote,
    }

    private static bool TryHexDigitValue(uint codePoint, out int value)
    {
        if (codePoint is >= '0' and <= '9')
        {
            value = (int)(codePoint - '0');
            return true;
        }

        if (codePoint is >= 'a' and <= 'f')
        {
            value = (int)(codePoint - 'a' + 10);
            return true;
        }

        if (codePoint is >= 'A' and <= 'F')
        {
            value = (int)(codePoint - 'A' + 10);
            return true;
        }

        value = 0;
        return false;
    }

    private static PineValueInProcess LiteralRunResult(BigInteger offset, string boundaryTag) =>
        PineValueInProcess.CreateList(
            [PineValueInProcess.CreateInteger(offset), TagInProcess(boundaryTag)]);

    private static PineValue Tag(string name) =>
        ElmValueEncoding.ElmValueAsPineValue(ElmValue.TagInstance(name, []));

    private static PineValueInProcess TagInProcess(string name) =>
        ElmValueInProcess.CreateChoice(
            PineValueInProcess.Create(StringEncoding.ValueFromString(name)),
            []);

    private static PineValueInProcess Just(PineValueInProcess value) =>
        ElmValueInProcess.CreateChoice(
            PineValueInProcess.Create(StringEncoding.ValueFromString("Just")),
            [value]);

    private static PineValue LeafKey(string moduleName, string functionName) =>
        s_leafInfos.Value[(moduleName, functionName)].LeafKey;

    private static bool EnvironmentMatches(PineValueInProcess environment, string moduleName, string functionName) =>
        PineValueInProcess.AreEqual(
            environment.GetElementAt(0),
            s_leafInfos.Value[(moduleName, functionName)].EnvFunctionsValue);

    private static readonly PineValueInProcess s_false = TagInProcess("False");

    private static readonly PineValueInProcess s_nothing = TagInProcess("Nothing");

    private static readonly PineValue s_singleQuoteTermination = Tag("SingleQuoteTermination");

    private static readonly PineValueInProcess s_true = TagInProcess("True");

    private static readonly PineValue s_doubleQuoteTermination = Tag("DoubleQuoteTermination");

    private static readonly PineValue s_tripleQuoteTermination = Tag("TripleQuoteTermination");

    /// <summary>Gets the default precompiled parser leaves by leaf key.</summary>
    public static IReadOnlyDictionary<PineValue, PrecompiledLeaf> DefaultLeaves =>
        s_defaultLeaves.Value;

    private static readonly Lazy<IReadOnlyDictionary<PineValue, PrecompiledLeaf>> s_defaultLeaves =
        new(
            () =>
            ImmutableDictionary<PineValue, PrecompiledLeaf>.Empty
            .Add(SkipInlineWhitespaceLeafKey, SkipInlineWhitespaceLeafDelegate)
            .Add(SkipWhitespaceAtLeafKey, SkipWhitespaceAtLeafDelegate)
            .Add(SkipToIdentifierEndLeafKey, SkipToIdentifierEndLeafDelegate)
            .Add(SkipToAsciiDecimalDigitEndLeafKey, SkipToAsciiDecimalDigitEndLeafDelegate)
            .Add(SkipToAsciiHexDigitEndLeafKey, SkipToAsciiHexDigitEndLeafDelegate)
            .Add(NumberEndDecimalLeafKey, NumberEndDecimalLeafDelegate)
            .Add(IsFloatLiteralAtLeafKey, IsFloatLiteralAtLeafDelegate)
            .Add(ScanUnicodeEscapeDigitsLeafKey, ScanUnicodeEscapeDigitsLeafDelegate)
            .Add(Convert0OrMoreHexadecimalValueLeafKey, Convert0OrMoreHexadecimalValueLeafDelegate)
            .Add(FindLiteralRunEndLeafKey, FindLiteralRunEndLeafDelegate)
            .Add(SkipOperatorCharsLeafKey, SkipOperatorCharsLeafDelegate));
}

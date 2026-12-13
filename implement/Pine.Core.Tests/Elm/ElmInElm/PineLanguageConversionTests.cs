using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.Elm.ElmInElm;
using Pine.Core.Encodings;
using Pine.Core.Files;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using Pine.Core.Tests.Elm.ElmCompilerInDotnet;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Numerics;
using System.Text;
using Xunit;

using PineCodeAnalysis = Pine.Core.CodeAnalysis.CodeAnalysis;
using VM = Pine.Core.Runtime.IntermediateVM.PineVM;

namespace Pine.Core.Tests.Elm.ElmInElm;

public class PineLanguageConversionTests
{
    private static readonly string[] s_functions =
        ["valueFromString", "valueFromInt", "stringFromValue", "intFromValue"];

    private static readonly Lazy<Dictionary<string, FunctionRecord>> s_compiled =
        new(() => CompileConversions(renamed: false));

    private static readonly Lazy<Dictionary<string, FunctionRecord>> s_renamed =
        new(() => CompileConversions(renamed: true));

    private static readonly VM s_vm =
        ElmCompilerTestHelper.PineVMForProfiling(_ => { }, enableTailRecursionOptimization: true);

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void PineLanguage_conversion_encodes_utf32_with_constant_work_and_no_blob_copy(bool renamed)
    {
        AssertRewrapShape("valueFromString", [1, 2], renamed);
        var counts = new List<EvalWorkCounters>();

        foreach (var size in new[] { 0, 8, 1024, 16384 })
        {
            var text = string.Concat(Enumerable.Repeat("\0A\u00E9\U0001F34D", size));
            var blob = StringEncoding.ValueFromString(text);
            var input = ElmValueEncoding.TagAsPineValue("String", [blob]);

            var report = Evaluate("valueFromString", input, renamed);

            PineLanguageValueEncoding.Decode(report.ReturnValue.Evaluate())
                .Extract(error => throw new InvalidOperationException(error))
                .Should().BeSameAs(blob);

            counts.Add(report.Counters);
        }

        AssertConstantWork(counts, instructionLimit: 20);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void PineLanguage_conversion_encodes_and_decodes_signed_integers_with_constant_work_and_no_blob_copy(
        bool renamed)
    {
        AssertRewrapShape("valueFromInt", [1], renamed);
        var encodeCounts = new List<EvalWorkCounters>();
        var positiveDecodeCounts = new List<EvalWorkCounters>();
        var negativeDecodeCounts = new List<EvalWorkCounters>();

        var largeMagnitudes = new[] { 128, 2048, 32768 }.Select(bits => BigInteger.One << bits);
        var inputs = new BigInteger[] { 0, -1, 255, -256 }.Concat(largeMagnitudes.SelectMany(n => new[] { n, -n }));

        foreach (var integer in inputs)
        {
            var blob = IntegerEncoding.EncodeSignedInteger(integer);
            var encode = Evaluate("valueFromInt", blob, renamed);
            var encoded = encode.ReturnValue.Evaluate();

            PineLanguageValueEncoding.Decode(encoded).Extract(error => throw new InvalidOperationException(error))
                .Should().BeSameAs(blob);

            encodeCounts.Add(encode.Counters);

            var decode = Evaluate("intFromValue", encoded, renamed);
            OkPayload(decode.ReturnValue.Evaluate()).Should().BeSameAs(blob);
            decode.InstructionCount.Should().BeLessThanOrEqualTo(65);

            // Compare like-for-like VM paths, separate from the small-blob fast paths.
            if (BigInteger.Abs(integer).GetByteCount(isUnsigned: true) > 8)
                (integer.Sign > 0 ? positiveDecodeCounts : negativeDecodeCounts).Add(decode.Counters);
        }

        AssertConstantWork(encodeCounts, instructionLimit: 20);
        AssertConstantWork(positiveDecodeCounts, instructionLimit: 65, invocationLimit: 1);
        AssertConstantWork(negativeDecodeCounts, instructionLimit: 65, invocationLimit: 1);
    }

    [Fact]
    public void PineLanguage_conversion_validates_utf32_in_linear_work_and_reuses_the_blob()
    {
        long Count(int repetitions)
        {
            var blob =
                StringEncoding.ValueFromString(string.Concat(Enumerable.Repeat("\0A\u00E9\U0001F34D", repetitions)));

            var report = Evaluate("stringFromValue", PineLanguageValueEncoding.Encode(blob));

            var decoded = OkPayload(report.ReturnValue.Evaluate());
            decoded.Should().Be(ElmValueEncoding.TagAsPineValue("String", [blob]));
            decoded.Should().BeOfType<PineValue.ListValue>().Which.Items.Span[2].Should().BeSameAs(blob);
            report.InstructionCount.Should().BeLessThan(100 + 48L * 4 * repetitions);

            return report.InstructionCount;
        }

        Count(0);
        var small = Count(128);
        Count(2048).Should().BeLessThanOrEqualTo(small * 16);
    }

    [Fact]
    public void PineLanguage_conversion_rejects_malformed_blobs()
    {
        AssertError("intFromValue", PineValue.EmptyList, "must be a blob");
        AssertError("intFromValue", PineValue.Blob([4]), "requires a sign byte");
        AssertError("intFromValue", PineValue.Blob([3, 1]), "Invalid signed integer sign byte");
        AssertError("intFromValue", PineValue.Blob([2, 0]), "Noncanonical");
        AssertError("intFromValue", PineValue.Blob([4, 0, 1]), "Noncanonical");
        AssertError("stringFromValue", PineValue.EmptyList, "must be a UTF-32 big-endian blob");
        AssertError("stringFromValue", PineValue.Blob([0, 0, 0, 65, 0]), "must be a multiple of four");
        AssertError("stringFromValue", PineValue.Blob([0, 0, 216, 0]), "Invalid Unicode scalar");
        AssertError("stringFromValue", PineValue.Blob([0, 17, 0, 0]), "Invalid Unicode scalar");
    }

    private static void AssertError(string function, PineValue blob, string message)
    {
        var result = Evaluate(function, PineLanguageValueEncoding.Encode(blob)).ReturnValue.Evaluate();

        PineLanguageValueEncoding.TryReadUnaryChoice(result, out var tag, out var payload).Should().BeTrue();
        tag.Should().Be(ElmValueInterop.String_Err_Value);
        PineLanguageValueEncoding.TryReadUnaryChoice(payload, out var stringTag, out var text).Should().BeTrue();
        stringTag.Should().Be(ElmValue.ElmStringTypeTagNameAsValue);
        StringEncoding.StringFromValue(text).IsOkOrNull().Should().Contain(message);
    }

    private static PineValue OkPayload(PineValue value)
    {
        PineLanguageValueEncoding.TryReadUnaryChoice(value, out var tag, out var payload).Should().BeTrue();
        tag.Should().Be(ElmValueInterop.String_Ok_Value);
        return payload;
    }

    private static void AssertConstantWork(
        IReadOnlyList<EvalWorkCounters> reports,
        long instructionLimit,
        long invocationLimit = 0)
    {
        reports.Max(report => report.InvocationCount).Should().BeLessThanOrEqualTo(invocationLimit);
        reports.Max(report => report.LoopIterationCount).Should().Be(0);
        reports.Max(report => report.InstructionCount).Should().BeLessThanOrEqualTo(instructionLimit);

        (reports.Max(report => report.InstructionCount) - reports.Min(report => report.InstructionCount))
            .Should().BeLessThanOrEqualTo(2);

        reports.Select(report => report.BuildListItemCount).Distinct().Should().ContainSingle();
    }

    private static void AssertRewrapShape(string function, int[] payloadPath, bool renamed)
    {
        var body = GetFunction(function, renamed).InnerFunction;
        var outer = body.Should().BeOfType<Expression.List>().Which;
        outer.Items.Count.Should().Be(3);
        var bytes = outer.Items[2].Should().BeOfType<Expression.List>().Which;
        bytes.Items.Count.Should().Be(3);
        PineCodeAnalysis.TryParseExprAsPathInEnv(bytes.Items[2]).Should().Equal(payloadPath);
    }

    private static FunctionRecord GetFunction(string function, bool renamed) =>
        (renamed ? s_renamed : s_compiled).Value[function];

    private static EvaluationReport Evaluate(string function, PineValue input, bool renamed = false)
    {
        var (expression, environment) =
            ElmInteractiveEnvironment.ApplyFunctionArgumentsForEvalExpr(GetFunction(function, renamed), [input])
            .Extract(error => throw new InvalidOperationException(error));

        return
            s_vm.EvaluateExpressionOnCustomStack(expression, environment, VM.EvaluationConfig.Default)
            .Extract(error => throw new InvalidOperationException(error.ToString()));
    }

    private static Dictionary<string, FunctionRecord> CompileConversions(bool renamed)
    {
        var module = renamed ? "RenamedConversions" : "PineLanguage";

        var file =
            (FileTree.FileNode)BundledFiles.CompilerSourceContainerFilesDefault.Value
            .GetNodeAtPath(["src", "PineLanguage.elm"])!;

        var source = Encoding.UTF8.GetString(file.Bytes.Span);

        if (renamed)
        {
            source = source.Replace("PineLanguage", module, StringComparison.Ordinal);

            foreach (var function in s_functions)
                source = source.Replace(function, Name(function), StringComparison.Ordinal);
        }

        var tree =
            FileTree.EmptyTree.SetNodeAtPathSorted([module + ".elm"], FileTree.File(Encoding.UTF8.GetBytes(source)));

        var roots = s_functions.Select(name => DeclQualifiedName.Create([module], Name(name))).ToArray();

        var compiled =
            ElmCompiler.CompileInteractiveEnvironment(tree, roots)
            .Extract(error => throw new InvalidOperationException(error)).compiledEnvValue;

        var parseCache = new PineVMParseCache();

        return
            s_functions.ToDictionary(
                name => name,
                name => ElmInteractiveEnvironment.ParseFunctionFromElmModule(compiled, module, Name(name), parseCache)
                .Extract(error => throw new InvalidOperationException(error)).functionRecord);

        string Name(string name) => renamed ? "measure" + char.ToUpperInvariant(name[0]) + name[1..] : name;
    }
}

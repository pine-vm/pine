using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm;
using Pine.Core.Encodings;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Linq;
using Xunit;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet.SequentialIR;

public class StringIndexSearchTests
{
    private const string ModuleText =
        """
        module Test exposing (..)

        marker text = List.head (String.indexes "__" text)

        header text =
            case List.head (String.indexes "*/" text) of
                Nothing -> -1
                Just index -> index + 2

        optimized text = String.indexes "__$" text |> List.head

        variable key text = String.indexes key text |> List.head

        empty text = List.head (String.indexes "" text)

        all text = String.indexes "__" text

        type Outcome a = Missing | Found a

        first items =
            case items of
                x :: _ -> Found x
                [] -> Missing

        custom text = first (String.indexes "__" text)
        """;

    private static readonly Lazy<IReadOnlyDictionary<string, PineValue>> s_functions =
        new(
            () => ElmCompilerTestHelper.CompileElmModules([ModuleText], disableInlining: false).parsedEnv
            .Modules.Single(module => module.moduleName is "Test").moduleContent.FunctionDeclarations);

    [Theory]
    [InlineData("marker", "__", "___more__", 0, 0)]
    [InlineData("marker", "__", "x😀__", 2, 2)]
    [InlineData("marker", "__", "x😀_", -1, 3)]
    [InlineData("marker", "__", "", -1, 0)]
    [InlineData("header", "*/", "/* hello */ more */", 11, 9)]
    [InlineData("header", "*/", "/*", -1, 2)]
    [InlineData("optimized", "__$", "___$x__$", 1, 1)]
    public void Delimiter_search_scans_once_and_stops_at_the_first_match(
        string function, string delimiter, string text, int result, int advances)
    {
        var (report, instructions) = Evaluate(function, text);
        report.ReturnValue.Evaluate().Should().Be(function == "header" ? Integer(result) : Maybe(result));

        var scan =
            instructions.Should().ContainSingle(i => i.Kind == StackInstructionKind.Scan_Slice_Until_Const).Which;

        scan.SkipCount.Should().Be(4);
        scan.Literal!.Evaluate().Should().Be(PineValue.List([StringEncoding.BlobValueFromString(delimiter)]));
        report.LoopIterationCount.Should().Be(advances);
        instructions.Should().NotContain(i => i.Kind == StackInstructionKind.Jump_Const && i.JumpOffset < 0);
    }

    [Fact]
    public void User_defined_head_preserves_its_result_constructors()
    {
        var (hit, instructions) = Evaluate("custom", "a__b");
        instructions.Should().ContainSingle(i => i.Kind == StackInstructionKind.Scan_Slice_Until_Const);
        hit.ReturnValue.Evaluate().Should().Be(ElmValueEncoding.TagAsPineValue("Found", [Integer(1)]));

        Evaluate("custom", "_").Report.ReturnValue.Evaluate().Should().Be(
            ElmValueEncoding.TagAsPineValue("Missing", []));
    }

    [Fact]
    public void Runtime_pattern_stops_before_a_long_suffix()
    {
        var (report, _) = Evaluate("variable", "x", "x" + new string('y', 4096));
        report.ReturnValue.Evaluate().Should().Be(Maybe(0));
        report.LoopIterationCount.Should().Be(0);
    }

    [Fact]
    public void Offsets_are_canonical_even_when_the_byte_offset_needs_more_digits()
    {
        var (report, _) = Evaluate("marker", new string('a', 64) + "__");
        report.ReturnValue.Evaluate().Should().Be(Maybe(64));
    }

    [Theory]
    [InlineData("", "", -1)]
    [InlineData("", "abc", -1)]
    [InlineData("long", "lon", -1)]
    [InlineData("😀b", "x😀b😀b", 1)]
    [InlineData("aba", "aababa", 1)]
    public void Runtime_pattern_preserves_empty_and_unicode_semantics(string key, string text, int expected)
    {
        var (report, _) = Evaluate("variable", key, text);
        report.ReturnValue.Evaluate().Should().Be(Maybe(expected));
    }

    [Fact]
    public void Empty_pattern_never_matches_and_whole_list_still_contains_overlapping_matches()
    {
        Evaluate("empty", "abc").Report.ReturnValue.Evaluate().Should().Be(Maybe(-1));
        Evaluate("all", "___").Report.ReturnValue.Evaluate().Should().Be(PineValue.List([Integer(0), Integer(1)]));
    }

    private static PineValue Maybe(int index) =>
        index < 0
        ?
        ElmValueEncoding.TagAsPineValue("Nothing", [])
        :
        ElmValueEncoding.TagAsPineValue("Just", [Integer(index)]);

    private static PineValue Integer(int value) => IntegerEncoding.EncodeSignedInteger(value);

    private static (EvaluationReport Report, List<StackInstruction> Instructions) Evaluate(
        string name, params string[] arguments)
    {
        var cache = new PineVMParseCache();

        var function =
            FunctionRecord.ParseFunctionRecordTagged(s_functions.Value[name], cache)
            .Extract(error => throw new InvalidOperationException(error));

        var (expression, environment) =
            ElmInteractiveEnvironment.ApplyFunctionArgumentsForEvalExpr(
                function,
                [.. arguments.Select(ElmValueEncoding.StringAsPineValue)])
            .Extract(error => throw new InvalidOperationException(error));

        var portable =
            ExpressionInterpreter.WithoutEvalCaching(cache).EvaluateExpression(expression, environment)
            .Extract(error => throw new InvalidOperationException(error));

        var instructions = new List<StackInstruction>();

        var vm =
            ElmCompilerTestHelper.PineVMForProfiling(
                _ => { },
                enableTailRecursionOptimization: true,
                reportExecutedStackInstruction: (in step) => instructions.Add(step.Instruction));

        var report =
            vm.EvaluateExpressionOnCustomStack(
                expression,
                environment,
                ElmCompilerTestHelper.DefaultTestEvaluationConfig)
            .Extract(error => throw new InvalidOperationException(error.ToString()));

        report.ReturnValue.Evaluate().Should().Be(portable);
        return (report, instructions);
    }
}

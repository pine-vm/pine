using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.CodeGen.Pine;
using Pine.Core.Elm;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.Elm.ElmInElm;
using Pine.Core.Encodings;
using Pine.Core.Files;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Text;
using Xunit;

using ScanSliceBody = Pine.Core.Runtime.InternalExpression.Expression.ScanSliceBody;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet.SequentialIR;

public class ParserStringScanTests
{
    private const string ParserModule = "ElmSyntax.Concrete.Parser.StringParsing";

    private const string OverlappingStopModule =
        """
        module OverlappingStop exposing (scan)

        scan : String -> Int -> Int -> Int -> ( Int, Int, Int )
        scan text index line column =
            case String.left 2 (String.dropLeft index text) of
                " x" ->
                    scan text (index + 2) (line + 1) 1

                _ ->
                    case String.left 1 (String.dropLeft index text) of
                        "\n" ->
                            scan text (index + 1) (line + 1) 1

                        " " ->
                            scan text (index + 1) line (column + 1)

                        _ ->
                            ( index, line, column )
        """;

    private static readonly Lazy<IReadOnlyDictionary<string, FunctionRecord>> s_functions =
        new(
            () =>
            {
                string[] names =
                    [
                    "skipInlineWhitespace", "skipWhitespaceAt", "skipToIdentifierEnd", "skipToAsciiDecimalDigitEnd", "skipToAsciiHexDigitEnd",
                    "lineCommentEnd", "isFloatLiteralAt", "findDoubleQuotedLiteralRunEnd", "findTripleQuotedLiteralRunEnd",
                    "multilineCommentRunEnd", "skipOperatorChars"
                    ];

                var package =
                    BundledFiles.CompilerSourceContainerFilesDefault.Value
                    .GetNodeAtPath(["pine-elm-syntax", "src"])
                    ?? throw new InvalidOperationException("Missing pine-elm-syntax sources.");

                var (environment, _) =
                    ElmCompiler.CompileInteractiveEnvironment(
                        package.SetNodeAtPathSorted(
                            [
                            "OverlappingStop.elm"
                            ],
                            FileTree.File(Encoding.UTF8.GetBytes(OverlappingStopModule))),
                        [
                            .. names.Select(name => DeclQualifiedName.FromString(ParserModule + "." + name)),
                            DeclQualifiedName.FromString("OverlappingStop.scan")
                        ])
                    .Extract(error => throw new InvalidOperationException(error));

                var parsed =
                    ElmInteractiveEnvironment.ParseInteractiveEnvironment(environment)
                    .Extract(error => throw new InvalidOperationException(error));

                var parseCache = new PineVMParseCache();

                return
                    parsed.Modules.SelectMany(module => module.moduleContent.FunctionDeclarations)
                    .ToDictionary(
                        entry => entry.Key,
                        entry => FunctionRecord.ParseFunctionRecordTagged(entry.Value, parseCache)
                        .Extract(error => throw new InvalidOperationException(error)));
            });

    [Theory]
    [InlineData("skipInlineWhitespace", "x \t\U0001F600", " \t", 3)]
    [InlineData("skipToIdentifierEnd", "x_Ab9\U0001F600", "_0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ", 5)]
    [InlineData("skipToAsciiDecimalDigitEnd", "x123", "0123456789", 4)]
    [InlineData("skipToAsciiHexDigitEnd", "xF3a:", "0123456789aAbBcCdDeEfF", 4)]
    public void Parser_string_scans_while_membership_matches(string entry, string source, string keys, int end)
    {
        var progressing = Evaluate(entry, source, 1);
        var stopped = Evaluate(entry, "x\U0001F600", 1);

        AssertScan(
            progressing,
            Integer(end),
            StackInstructionKind.Scan_Slice_While_Const,
            [
            .. keys.Select(c => c.ToString())
            ],
            end - 1);

        AssertScan(
            stopped,
            Integer(1),
            StackInstructionKind.Scan_Slice_While_Const,
            [
            .. keys.Select(c => c.ToString())
            ],
            0);

        progressing.Work.PhysicalDispatchCount.Should().Be(stopped.Work.PhysicalDispatchCount);
        (progressing.Work.InstructionCount - stopped.Work.InstructionCount).Should().Be(end - 1);
    }

    [Fact]
    public void Location_aware_whitespace_scans_a_run_without_per_character_dispatches()
    {
        var shorter = Evaluate("skipWhitespaceAt", "x \t   \U0001F600", 1, 7, 5);
        var longer = Evaluate("skipWhitespaceAt", "x" + new string(' ', 64) + "\t\U0001F600", 1, 7, 5);

        shorter.Result.Should().Be(PineValue.List([Integer(6), Integer(7), Integer(10)]));
        longer.Result.Should().Be(PineValue.List([Integer(66), Integer(7), Integer(70)]));

        foreach (var evaluation in new[] { shorter, longer })
        {
            var scan =
                evaluation.Executed.Should()
                .ContainSingle(instruction => instruction.Kind == StackInstructionKind.Scan_Slice_While_Const).Which;

            scan.SkipCount.Should().Be(4);

            scan.Literal!.Evaluate().Should().Be(
                PineValue.List(
                    [StringEncoding.ValueFromString(" "), StringEncoding.ValueFromString("\t")]));
        }

        longer.Work.PhysicalDispatchCount.Should().Be(shorter.Work.PhysicalDispatchCount);
        (longer.Work.InstructionCount - shorter.Work.InstructionCount).Should().Be(60);
    }

    [Theory]
    [InlineData("\t  \r\n \t\n \r \tX", 0, 12, 10, 3)]
    [InlineData("x\U0001F600 \t", 2, 4, 7, 7)]
    [InlineData("x", 3, 3, 7, 5)]
    [InlineData("\r", 0, 1, 8, 1)]
    [InlineData("\r\n", 0, 2, 8, 1)]
    [InlineData("\r\nx", -2, 2, 9, 1)]
    [InlineData("  x", -3, 2, 7, 10)]
    [InlineData("x", -2, -2, 7, 5)]
    public void Location_aware_whitespace_preserves_parser_coordinates(
        string source, int start, int offset, int row, int column)
    {
        Evaluate("skipWhitespaceAt", source, start, 7, 5).Result.Should()
            .Be(PineValue.List([Integer(offset), Integer(row), Integer(column)]));
    }

    [Fact]
    public void Location_aware_whitespace_refuses_to_skip_an_overlapping_stop()
    {
        var evaluation = Evaluate("scan", "    x_", 0, 7, 5);
        evaluation.Result.Should().Be(PineValue.List([Integer(5), Integer(8), Integer(1)]));

        evaluation.Executed.Should().NotContain(
            instruction => instruction.Kind == StackInstructionKind.Scan_Slice_While_Const);
    }

    [Fact]
    public void Location_aware_whitespace_does_not_scan_a_singleton()
    {
        var evaluation = Evaluate("skipWhitespaceAt", "x\t\U0001F600", 1, 7, 5);
        evaluation.Result.Should().Be(PineValue.List([Integer(2), Integer(7), Integer(6)]));

        evaluation.Executed.Should().NotContain(
            instruction => instruction.Kind == StackInstructionKind.Scan_Slice_While_Const);
    }

    [Fact]
    public void Location_aware_whitespace_reuses_the_projection_in_the_next_slice_test()
    {
        var evaluation = Evaluate("skipWhitespaceAt", "x\U0001F600", 1, 7, 5);
        evaluation.Result.Should().Be(PineValue.List([Integer(1), Integer(7), Integer(5)]));

        evaluation.Executed.Count(
            instruction =>
            instruction.Kind == StackInstructionKind.Switch_Jump_If_Slice_Skip_Var_Equal_Const).Should().Be(2);

        evaluation.Executed.Should().ContainSingle(
            instruction =>
            instruction.Kind == StackInstructionKind.Skip_Head_Const &&
            instruction.SkipCount == 2);
    }

    [Theory]
    [InlineData("x\U0001F600y\r\nz", 1, 3)]
    [InlineData("x\U0001F600y", 1, 3)]
    [InlineData("a\n", 3, 3)]
    public void Line_comment_scan_stops_at_the_first_delimiter_or_end(string source, int start, int end) =>
        AssertScan(
            Evaluate("lineCommentEnd", source, start),
            Integer(end),
            StackInstructionKind.Scan_Slice_Until_Const,
            ["\n", "\r"],
            end - start);

    [Fact]
    public void Parser_string_scans_preserve_negative_offsets() =>
        Evaluate("lineCommentEnd", "\nrest", -2).Result.Should().Be(Integer(-2));

    [Theory]
    [InlineData("x++==abc", 1, 3, 3)]
    [InlineData("x++", 1, 10, 3)]
    [InlineData("x++==abc", 3, 2, 3)]
    public void Operator_scan_respects_the_runtime_end_offset(string source, int start, int limit, int end) =>
        AssertScan(
            Evaluate("skipOperatorChars", source, start, limit),
            Integer(end),
            StackInstructionKind.Scan_Slice_While_Const,
            [.. "+-/*=.$<>:&|^?%#!".Select(c => c.ToString())],
            end - start);

    [Theory]
    [InlineData("x12E3", true, 2)]
    [InlineData("x123", false, 3)]
    public void Number_class_scan_keeps_the_end_and_hit_results(string source, bool isFloat, int advances) =>
        AssertScan(
            Evaluate("isFloatLiteralAt", source, 1),
            BuiltinFunction.ValueFromBool(isFloat),
            StackInstructionKind.Scan_Slice_Until_Const,
            [".", "e", "E"],
            advances);

    [Fact]
    public void Evaluation_closed_VM_compilation_retains_the_scan()
    {
        var expression =
            ScanSliceBody.While.CallWith(
                ExpressionBuilder.BuildExpressionForPathInExpression([0], Expression.EnvironmentInstance),
                ExpressionBuilder.BuildExpressionForPathInExpression([1], Expression.EnvironmentInstance),
                Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(4)),
                Expression.LitralInst(PineValue.List([StringEncoding.BlobValueFromString(" ")])));

        var compiled =
            ExpressionCompilation.CompileExpression(
                expression,
                specializations: [],
                new PineVMParseCache(),
                disableReduction: false,
                skipInlining: (_, _) => true,
                enableTailRecursionOptimization: true,
                inlineCallRegionBudget: 256);

        compiled.Generic.Instructions.Should()
            .ContainSingle(instruction => instruction.Kind == StackInstructionKind.Scan_Slice_While_Const);
    }

    [Theory]
    [InlineData("findDoubleQuotedLiteralRunEnd", "x\U0001F600q\r\nz", "LiteralRunNewlineCRLF", 3)]
    [InlineData("findDoubleQuotedLiteralRunEnd", "x\U0001F600q\"", "LiteralRunTermination", 3)]
    [InlineData("findTripleQuotedLiteralRunEnd", "x\U0001F600\"\"z\"\"\"", "LiteralRunTermination", 5)]
    [InlineData("findTripleQuotedLiteralRunEnd", "xq\"\"", "LiteralRunUnterminated", 4)]
    [InlineData("multilineCommentRunEnd", "x\U0001F600{-suffix", "MultilineCommentRunEnd_StartComment", 2)]
    [InlineData("multilineCommentRunEnd", "x\U0001F600\r\nsuffix", "MultilineCommentRunEnd_NewlineCRLF", 2)]
    [InlineData("multilineCommentRunEnd", "x\U0001F600{", "MultilineCommentRunEnd_EndOfInput", 3)]
    public void Parser_scan_replays_the_exit_to_keep_branch_priority(string entry, string source, string tag, int end)
    {
        var keys =
            entry == "multilineCommentRunEnd"
            ?
            new[] { "{-", "-}", "\r\n", "\n", "\r" }
            :
            new[] { entry == "findDoubleQuotedLiteralRunEnd" ? "\"" : "\"\"\"", "\\", "\n", "\r" };

        AssertScan(
            Evaluate(entry, source, 1),
            PineValue.List([Integer(end), ElmValueEncoding.TagAsPineValue(tag, [])]),
            StackInstructionKind.Scan_Slice_Until_Const,
            keys,
            end - 1);
    }

    private static void AssertScan(
        Evaluation evaluation, PineValue expected, StackInstructionKind kind, string[] keys, int advances)
    {
        evaluation.Result.Should().Be(expected);

        var scan =
            evaluation.Executed.Should()
            .ContainSingle(
                instruction => instruction.Kind == StackInstructionKind.Scan_Slice_While_Const ||
                    instruction.Kind == StackInstructionKind.Scan_Slice_Until_Const).Which;

        scan.Kind.Should().Be(kind);
        scan.SkipCount.Should().Be(4);
        scan.Literal!.Evaluate().Should().Be(PineValue.List([.. keys.Select(StringEncoding.ValueFromString)]));
        evaluation.Work.LoopIterationCount.Should().Be(advances);

        evaluation.Executed.Should().NotContain(
            instruction =>
            instruction.Kind == StackInstructionKind.Jump_Const && instruction.JumpOffset < 0);
    }

    private static Evaluation Evaluate(string name, string source, int start, params int[] additionalArguments)
    {
        var (expression, environment) =
            ElmInteractiveEnvironment.ApplyFunctionArgumentsForEvalExpr(
                s_functions.Value[name],
                [ElmValueEncoding.StringAsPineValue(source), Integer(start), .. additionalArguments.Select(Integer)])
            .Extract(error => throw new InvalidOperationException(error));

        var expectedPortable =
            ExpressionInterpreter.WithoutEvalCaching(new PineVMParseCache()).EvaluateExpression(expression, environment)
            .Extract(error => throw new InvalidOperationException(error));

        var instructions = new List<StackInstruction>();

        var vm =
            ElmCompilerTestHelper.PineVMForProfiling(
                _ => { },
                enableTailRecursionOptimization: true,
                reportExecutedStackInstruction: (in ExecutedStackInstruction step) => instructions.Add(step.Instruction));

        var report =
            vm.EvaluateExpressionOnCustomStack(
                expression,
                environment,
                ElmCompilerTestHelper.DefaultTestEvaluationConfig)
            .Extract(error => throw new InvalidOperationException(error.ToString()));

        report.ReturnValue.Evaluate().Should().Be(expectedPortable);
        return new(report.ReturnValue.Evaluate(), report.Counters, instructions);
    }

    private static PineValue Integer(int value) => IntegerEncoding.EncodeSignedInteger(value);

    private sealed record Evaluation(PineValue Result, EvalWorkCounters Work, IReadOnlyList<StackInstruction> Executed);
}

using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Linq;
using Xunit;

using Retained = Pine.Core.Runtime.InternalExpression;
using ScanSliceBody = Pine.Core.Runtime.InternalExpression.Expression.ScanSliceBody;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet.SequentialIR;

public class ScanTests
{
    private const string Source =
        """
        module Main exposing (..)

        testWhile : List Int -> Int -> Int
        testWhile source start =
            scanWhile source (max 0 start)

        testUntil : List Int -> Int -> Int
        testUntil source start =
            scanUntil source (max 0 start)

        scanWhile source offset =
            if offset < List.length source && matchesAt source offset then
                scanWhile source (offset + 3)
            else
                offset

        scanUntil source offset =
            if offset < List.length source && not (matchesAt source offset) then
                scanUntil source (offset + 3)
            else
                offset

        matchesAt source offset =
            case List.drop offset source of
                1 :: _ ->
                    True

                2 :: 3 :: _ ->
                    True

                _ ->
                    False

        testString : String -> Int -> Int
        testString source start =
            scanString source (max 0 start)

        scanString source offset =
            if offset < String.length source then
                case String.left 1 (String.dropLeft offset source) of
                    "\t" ->
                        offset

                    ":" ->
                        offset

                    _ ->
                        scanString source (offset + 1)
            else
                offset

        readM : { r | m : Int } -> Int
        readM record =
            record.m

        updateM : Int -> { r | m : Int } -> { r | m : Int }
        updateM replacement record =
            { record | m = replacement }
        """;

    private static readonly Lazy<IReadOnlyDictionary<string, FunctionRecord>> s_functions =
        new(
            () =>
            {
                var cache = new PineVMParseCache();
                var (parsed, _) = ElmCompilerTestHelper.CompileElmModules([Source], disableInlining: false);

                var functions =
                    parsed.Modules.Single(module => module.moduleName is "Main").moduleContent.FunctionDeclarations;

                CompiledBuiltinTests.AssertSupportedBuiltins(functions.Values);

                return
                    functions.ToDictionary(
                        pair => pair.Key,
                        pair => FunctionRecord.ParseFunctionRecordTagged(pair.Value, cache)
                        .Extract(error => throw new InvalidOperationException(error)));
            });

    private readonly List<StackInstruction> _executed = [];

    private readonly Pine.Core.Runtime.IntermediateVM.PineVM _vm;

    public ScanTests()
    {
        _vm =
            ElmCompilerTestHelper.PineVMForProfiling(
                _ => { },
                enableTailRecursionOptimization: true,
                reportExecutedStackInstruction: (in ExecutedStackInstruction step) => _executed.Add(step.Instruction));
    }

    [Theory]
    [InlineData("scanWhile", true)]
    [InlineData("scanUntil", false)]
    public void Emitted_scan_binds_the_expected_body_and_step(string name, bool whileMatching)
    {
        var body = Retained.ExpressionConversion.FromCanonical(s_functions.Value[name].InnerFunction);

        var scan =
            Retained.Expression.EnumerateSelfAndDescendants(body)
            .Select(Retained.RecognizedCall.TryRecognize)
            .OfType<Retained.RecognizedCall.ScanSlice>().Single();

        scan.Body.Should().BeSameAs(whileMatching ? ScanSliceBody.While : ScanSliceBody.Until);
        scan.Step.Should().Be(new Retained.Expression.Literal(Encode(ElmValue.Integer(3))));

        scan.Keys.Should().Be(
            new Retained.Expression.Literal(PineValue.List([Encode(IntList([1])), Encode(IntList([2, 3]))])));
    }

    [Fact]
    public void Constant_list_window_scans()
    {
        var inputs =
            new (int[] List, int Start, int While, int WhileAdvances, int Until, int UntilAdvances)[]
            {
                ([0, 1, 0, 0, 2, 3, 0, 0], 1, 7, 2, 1, 0),
                ([0, 0, 0, 0, 0, 3, 0, 0], 1, 1, 0, 10, 3),
                ([0, 1, 0, 0, 2, 3, 0, 0], 0, 0, 0, 9, 3),
                ([0, 0, 0, 2, 3], 0, 0, 0, 3, 1),
                ([0, 2], 1, 1, 0, 4, 1),
                ([1], -2, 3, 1, 0, 0),
                ([], 4, 4, 0, 4, 0)
            };

        var keys = PineValue.List([Encode(IntList([1])), Encode(IntList([2, 3]))]);

        var whileRuns =
            inputs.Select(
                input =>
                Check(
                    Run("testWhile", IntList(input.List), ElmValue.Integer(input.Start)),
                    ElmValue.Integer(input.While),
                    StackInstructionKind.Scan_Slice_While_Const,
                    keys,
                    3,
                    input.WhileAdvances)).ToArray();

        var untilRuns =
            inputs.Select(
                input =>
                Check(
                    Run("testUntil", IntList(input.List), ElmValue.Integer(input.Start)),
                    ElmValue.Integer(input.Until),
                    StackInstructionKind.Scan_Slice_Until_Const,
                    keys,
                    3,
                    input.UntilAdvances)).ToArray();

        AssertWorkDelta(whileRuns[0], whileRuns[1], 2);
        AssertWorkDelta(untilRuns[1], untilRuns[0], 3);
    }

    [Fact]
    public void String_delimiter_scan_counts_code_points()
    {
        var keys =
            PineValue.List(
                [Encode(ElmValue.CharInstance('\t')), Encode(ElmValue.CharInstance(':'))]);

        var inputs =
            new (string Text, int Start, int Result, int Advances)[]
            {
                ("x\U0001F600y\tz", 1, 3, 2),
                ("x:\U0001F600yz", 1, 1, 0),
                ("x\U0001F600y:z", 3, 3, 0),
                ("\U0001F600y", 0, 2, 2)
            };

        var runs =
            inputs.Select(
                input =>
                Check(
                    Run("testString", ElmValue.StringInstance(input.Text), ElmValue.Integer(input.Start)),
                    ElmValue.Integer(input.Result),
                    StackInstructionKind.Scan_Slice_Until_Const,
                    keys,
                    4,
                    input.Advances)).ToArray();

        AssertWorkDelta(runs[0], runs[1], 2);
    }

    [Fact]
    public void Open_records_scan_only_field_names_and_update_the_original_list()
    {
        var keys = PineValue.List([PineValue.List([Encode(ElmValue.CharInstance('m'))])]);

        var cases =
            new (int Value, (string name, ElmValue value)[] Fields)[]
            {
                (11, [("n", ElmValue.StringInstance("keep")), ("z", IntList([1, 2]))]),
                (22, [("a", ElmValue.CharInstance('m')), ("z", IntList([1, 2]))]),
                (33,
                [
                ("a", ElmValue.CharInstance('m')),
                ("b", ElmValue.TagInstance("Just", [ElmValue.StringInstance("keep")]))
                ])
            };

        var reads = new List<EvalWorkCounters>();
        var updates = new List<EvalWorkCounters>();

        foreach (var (value, fields) in cases)
        {
            var advances = fields.Count(field => string.CompareOrdinal(field.name, "m") < 0);
            var original = Encode(new ElmValue.ElmRecord([.. fields, ("m", ElmValue.Integer(value))]));
            var expected = new ElmValue.ElmRecord([.. fields, ("m", ElmValue.Integer(99))]);
            var read = RunPine("readM", original);
            var update = RunPine("updateM", Encode(ElmValue.Integer(99)), original);

            reads.Add(
                Check(
                    read,
                    ElmValue.Integer(value),
                    StackInstructionKind.Scan_Slice_Until_Const,
                    keys,
                    2,
                    advances));

            updates.Add(Check(update, expected, StackInstructionKind.Scan_Slice_Until_Const, keys, 2, advances));

            var set =
                update.Executed.Should()
                .ContainSingle(instruction => instruction.Kind == StackInstructionKind.List_Set_Index).Which;

            var scan =
                update.Executed.Single(instruction => instruction.Kind == StackInstructionKind.Scan_Slice_Until_Const);

            set.Slots!.Inputs[0].Should().Be(scan.Slots!.Inputs[0]);
            original.Should().Be(Encode(new ElmValue.ElmRecord([.. fields, ("m", ElmValue.Integer(value))])));
        }

        AssertWorkDelta(reads[1], reads[0], 1);
        AssertWorkDelta(reads[2], reads[0], 2);
        AssertWorkDelta(updates[1], updates[0], 1);
        AssertWorkDelta(updates[2], updates[0], 2);
    }

    [Fact]
    public void Open_record_scan_preserves_the_helper_miss()
    {
        var missing = Encode(new ElmValue.ElmRecord([("a", ElmValue.CharInstance('m'))]));
        var read = RunPine("readM", missing);
        var update = RunPine("updateM", Encode(ElmValue.Integer(99)), missing);

        read.Value.Should().Be(PineValue.EmptyList);
        update.Value.Should().Be(PineValue.EmptyList);
        update.Executed.Should().NotContain(instruction => instruction.Kind == StackInstructionKind.List_Set_Index);
    }

    [Fact]
    public void Portable_scan_template_is_executable_without_vm_lowering()
    {
        var keys = PineValue.List([Encode(IntList([1])), Encode(IntList([2, 3]))]);

        var expression =
            ScanSliceBody.Until.CallWith(
                Expression.EnvironmentInstance,
                Expression.LitralInst(Encode(ElmValue.Integer(1))),
                Expression.LitralInst(Encode(ElmValue.Integer(3))),
                Expression.LitralInst(keys));

        var interpreter = ExpressionInterpreter.WithoutEvalCaching(new PineVMParseCache());

        interpreter.EvaluateExpression(expression, Encode(IntList([0, 2])))
            .Extract(error => throw new InvalidOperationException(error))
            .Should().Be(Encode(ElmValue.Integer(4)));
    }

    private static EvalWorkCounters Check(
        RunResult run,
        ElmValue expected,
        StackInstructionKind kind,
        PineValue keys,
        int step,
        int advances)
    {
        run.Value.Should().Be(Encode(expected));

        var scan =
            run.Executed.Should().ContainSingle(
                instruction =>
                instruction.Kind == StackInstructionKind.Scan_Slice_While_Const ||
                instruction.Kind == StackInstructionKind.Scan_Slice_Until_Const).Which;

        scan.Kind.Should().Be(kind);
        scan.Literal!.Evaluate().Should().Be(keys);
        scan.SkipCount.Should().Be(step);
        scan.Slots!.Inputs.Length.Should().Be(2);
        run.Work.LoopIterationCount.Should().Be(advances);
        return run.Work;
    }

    private static void AssertWorkDelta(EvalWorkCounters run, EvalWorkCounters baseline, int delta)
    {
        (run.InstructionCount - baseline.InstructionCount).Should().Be(delta);
        run.PhysicalDispatchCount.Should().Be(baseline.PhysicalDispatchCount);
    }

    private static ElmValue IntList(IEnumerable<int> items) =>
        ElmValue.ListInstance([.. items.Select(item => ElmValue.Integer(item))]);

    private static PineValue Encode(ElmValue value) => ElmValueEncoding.ElmValueAsPineValue(value);

    private RunResult Run(string function, params ElmValue[] args) =>
        RunPine(function, [.. args.Select(Encode)]);

    private RunResult RunPine(string function, params PineValue[] args)
    {
        var (expression, environment) =
            ElmInteractiveEnvironment.ApplyFunctionArgumentsForEvalExpr(s_functions.Value[function], args)
            .Extract(error => throw new InvalidOperationException(error));

        _executed.Clear();

        var report =
            _vm.EvaluateExpressionOnCustomStack(
                expression,
                environment,
                ElmCompilerTestHelper.DefaultTestEvaluationConfig)
            .Extract(error => throw new InvalidOperationException(error.ToString()));

        return new(report.ReturnValue.Evaluate(), report.Counters, [.. _executed]);
    }

    private sealed record RunResult(PineValue Value, EvalWorkCounters Work, IReadOnlyList<StackInstruction> Executed);
}

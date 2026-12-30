using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.DotNet;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Runtime.IntermediateVM;
using System.Collections.Generic;
using System.Linq;
using Xunit;

using VM = Pine.Core.Runtime.IntermediateVM.PineVM;

namespace Pine.Core.Tests.Runtime.IntermediateVM;

public class MalformedExpressionTests
{
    private static readonly PineValue s_seven = IntegerEncoding.EncodeSignedInteger(7);

    private static readonly Expression s_sevenLiteral = Expression.LitralInst(s_seven);

    private static readonly PineValue s_sevenCode = ExpressionEncoding2026.EncodeExpressionAsValue(s_sevenLiteral);

    private static readonly PineValue s_bad = StringEncoding.ValueFromString("malformed code");

    private static readonly Expression s_failure = Eval(s_bad, Expression.EmptyList);

    private static readonly PineValue s_badList = Node("List", s_bad, s_sevenCode);

    private static readonly PineValue s_badConditional =
        Node("Conditional", Node("Litral", PineKernelValues.TrueValue), s_bad, s_sevenCode);

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Malformed_operands_do_not_invalidate_their_parents(bool direct)
    {
        var vm = CreateVm();
        var partialList = Eval(s_badList, s_failure);
        Expression malformedPredicate = new Expression.Conditional(s_failure, s_sevenLiteral, s_sevenLiteral);

        var constructedListCode =
            Expression.ListInst(
                [Expression.LitralInst(StringEncoding.ValueFromString("List")), s_failure]);

        (Expression Expr, PineValue Expected)[] cases =
            [
                (Eval(s_sevenCode, s_failure), s_seven),
                (Eval(s_badConditional, s_failure), s_seven),
                (Builtin("head", Expression.ListInst([s_sevenLiteral, s_failure])), s_seven),
                (Builtin("length", Expression.ListInst([malformedPredicate])), IntegerEncoding.EncodeSignedInteger(1)),
                (Builtin("length", partialList), IntegerEncoding.EncodeSignedInteger(2)),
                (Builtin("head", Builtin("reverse", partialList)), s_seven),
                (Builtin(
                    "skip",
                    Expression.ListInst([Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(1)), partialList])),
                PineValue.List([s_seven])),
                (Builtin(
                    "head",
                    Builtin(
                        "concat",
                        Expression.ListInst([Expression.ListInst([s_sevenLiteral]), partialList]))),
                s_seven),
                (Builtin("equal", Expression.ListInst([partialList, Expression.EmptyList])),
                PineKernelValues.FalseValue),
                (Builtin("length", new Expression.Eval(constructedListCode, s_failure)),
                IntegerEncoding.EncodeSignedInteger(1)),
                (Eval(Node("Label", s_bad, Node("Litral", s_bad)), s_failure), s_bad),
                (Eval(
                    Node("Builtin", StringEncoding.ValueFromString("head"), Node("Environment")),
                    Expression.ListInst([s_sevenLiteral, s_failure])),
                s_seven)
            ];

        foreach (var (expr, expected) in cases)
        {
            if (direct)
                Direct().EvaluateExpressionDefault(expr, PineValue.EmptyList).Should().Be(expected, expr.ToString());

            else
                Evaluate(vm, expr).IsOkOrNull()!.ReturnValue.Evaluate().Should().Be(expected, expr.ToString());
        }

        ExpressionEncoding2026.ParseExpressionFromValue(s_badConditional).IsErrOrNull().Should().NotBeNull();
    }

    [Theory]
    [InlineData("or")]
    [InlineData("negate")]
    [InlineData("int_is_sorted_asc")]
    public void Substitution_is_local_for_static_and_dynamic_code(string unknownName)
    {
        var vm = CreateVm();
        var empty = PineValue.EmptyList;
        var zero = IntegerEncoding.EncodeSignedInteger(0);
        var length = StringEncoding.ValueFromString("length");

        var input =
            unknownName is "int_is_sorted_asc"
            ?
            Node("List", s_sevenCode, s_sevenCode)
            :
            Node("Litral", PineKernelValues.TrueValue);

        var unknown = Node("Builtin", StringEncoding.ValueFromString(unknownName), input);

        (PineValue Code, PineValue Expected)[] cases =
            [
                (s_bad, empty),
                (s_badList, PineValue.List([empty, s_seven])),
                (Node("Conditional", s_bad, s_sevenCode, s_bad), s_seven),
                (Node("Conditional", Node("Litral", PineKernelValues.TrueValue), s_sevenCode, s_bad), empty),
                (Node("Builtin", length, s_bad), zero),
                (Node("Builtin", length, unknown), zero),
                (unknown, empty),
                (Node("List", unknown, s_sevenCode), PineValue.List([empty, s_seven])),
                (Node("Conditional", unknown, s_sevenCode, s_bad), s_seven),
                (Node("Builtin", PineValue.List([length]), s_bad), empty),
                (Node("Builtin", length, s_bad, s_bad), empty),
                (Node("Eval", Node("Litral", Node("Builtin", length, Node("Environment"))), s_bad), zero),
                (Node("List", Node("Label", s_bad, s_bad), Node("Litral", unknown)), PineValue.List([empty, unknown]))
            ];

        foreach (var (code, expected) in cases)
        {
            ValueInterpreterDifferentialTests.Check(code, empty, expected);
            var expression = Eval(code, Expression.EmptyList);
            var dynamicEval = new Expression.Eval(Expression.EnvironmentInstance, Expression.EmptyList);
            var decoded = ExpressionEncoding2026.DecodeExpressionFromValue(code);
            ExpressionEncoding.EncodeExpressionAsValue(decoded).Should().Be(code);
            Evaluate(vm, decoded).IsOkOrNull()!.ReturnValue.Evaluate().Should().Be(expected);
            Direct().EvaluateExpressionDefault(expression, empty).Should().Be(expected);
            Evaluate(vm, expression).IsOkOrNull()!.ReturnValue.Evaluate().Should().Be(expected);
            Evaluate(vm, dynamicEval, code).IsOkOrNull()!.ReturnValue.Evaluate().Should().Be(expected);
        }
    }

    [Fact]
    public void Shared_IR_contains_one_sentinel_per_malformed_arm_even_without_an_observer()
    {
        var otherBad = Node("Unknown");
        var body = Node("Conditional", Node("Environment"), otherBad, Node("List", s_bad, s_bad));

        var call =
            new Expression.Eval(Expression.EnvironmentInstance, Expression.LitralInst(PineKernelValues.TrueValue));

        var vm = CreateVm();
        var frames = new List<StackFrameInstructions>();
        var reports = new List<MalformedExpression>();

        void Enter(in EnteredStackFrame frame) => frames.Add(frame.Instructions);

        var first = vm.EvaluateExpressionOnCustomStack(call, body, VM.EvaluationConfig.Unbounded, Enter).IsOkOrNull()!;

        var second =
            vm.EvaluateExpressionOnCustomStack(
                call, body, VM.EvaluationConfig.Unbounded, Enter,
                reportMalformedExpression: (in item) => reports.Add(item)).IsOkOrNull()!;

        frames.Should().HaveCount(4);
        frames[2].Should().BeSameAs(frames[0]);
        frames[3].Should().BeSameAs(frames[1]);
        frames[0].Instructions.Should().NotContain(i => i.Kind == StackInstructionKind.Report_Malformed_Branch);
        frames[1].Instructions.Count(i => i.Kind == StackInstructionKind.Report_Malformed_Branch).Should().Be(2);
        reports.Should().ContainSingle().Which.LoadBranchExpression().Should().Be(Node("List", s_bad, s_bad));
        second.Counters.Should().Be(first.Counters);
        second.ReturnValue.Evaluate().Should().Be(first.ReturnValue.Evaluate());
    }

    [Fact]
    public void Malformed_branch_encodings_remain_distinct_in_the_compilation_cache()
    {
        var vm = CreateVm();
        var call = new Expression.Eval(Expression.EnvironmentInstance, s_sevenLiteral);
        var reports = new List<MalformedExpression>();
        var otherBad = Node("Unknown");

        foreach (var code in new[] { s_bad, Node("Litral", PineValue.EmptyList), otherBad })
        {
            vm.EvaluateExpression(call, code, (in item) => reports.Add(item))
                .IsOkOrNull().Should().Be(PineValue.EmptyList);
        }

        reports.Select(item => item.LoadBranchExpression()).Should().Equal(s_bad, otherBad);
        reports.Select(item => item.LoadEvalExpression()).Should().Equal(s_bad, otherBad);
    }

    [Fact]
    public void Constant_folding_keeps_malformed_eval_in_a_condition_but_not_the_untaken_arm()
    {
        var root = Expression.ConditionalInst(s_failure, s_sevenLiteral, Eval(Node("Unknown"), s_sevenLiteral));
        var reports = new List<MalformedExpression>();

        CreateVm().EvaluateExpression(root, s_seven, (in item) => reports.Add(item))
            .IsOkOrNull().Should().Be(s_seven);

        var report = reports.Should().ContainSingle().Which;
        report.LoadBranchExpression().Should().Be(s_bad);
        report.LoadEnvironment().Should().Be(PineValue.EmptyList);
    }

    [Fact]
    public void Reports_only_the_selected_branch_once_with_original_syntax_and_callee_environment()
    {
        var otherBad = Node("Builtin", StringEncoding.ValueFromString("unknown"), s_sevenCode);
        var branch = Node("List", s_bad, Node("Label", s_seven, otherBad), Node("Environment"));
        var body = Node("Conditional", Node("Environment"), s_sevenCode, branch);
        var call = Eval(body, Expression.EnvironmentInstance);
        var vm = CreateVm();
        var reports = new List<MalformedExpression>();
        void Report(in MalformedExpression context) => reports.Add(context);

        vm.EvaluateExpression(call, PineKernelValues.TrueValue).IsOk().Should().BeTrue();
        vm.EvaluateExpression(call, PineKernelValues.FalseValue, Report).IsOkOrNull().Should().Be(s_seven);
        reports.Should().BeEmpty();

        vm.EvaluateExpression(call, PineKernelValues.TrueValue, Report).IsOkOrNull().Should().Be(
            PineValue.List([PineValue.EmptyList, PineValue.EmptyList, PineKernelValues.TrueValue]));

        var notification = reports.Should().ContainSingle().Which;
        notification.LoadBranchExpression().Should().Be(branch);
        notification.LoadEvalExpression().Should().Be(body);
        var selected = ExpressionEncoding2026.DecodeExpressionFromValue(notification.LoadBranchExpression());

        Expression.EnumerateSelfAndDescendants(selected).OfType<Expression.Malformed>()
            .Select(node => node.Encoding).ToHashSet().SetEquals([s_bad, otherBad]).Should().BeTrue();

        notification.LoadEnvironment().Should().Be(PineKernelValues.TrueValue);
    }

    [Fact]
    public void Dynamic_eval_preserves_nested_branch_boundaries_and_defers_environment_materialization()
    {
        var inner = Node("Conditional", s_bad, s_badList, s_bad);
        var body = Node("Conditional", Node("Litral", PineKernelValues.TrueValue), s_bad, inner);
        var environment = Expression.ListInst([s_sevenLiteral, Expression.EnvironmentInstance]);
        var call = new Expression.Eval(Expression.EnvironmentInstance, environment);
        var reports = new List<MalformedExpression>();
        PineValueInProcess? calleeInput = null;
        ExpressionIdentity? calleeIdentity = null;

        var result =
            CreateVm().EvaluateExpressionOnCustomStack(
                call,
                body,
                VM.EvaluationConfig.Unbounded,
                reportEnteredStackFrame:
                (in frame) =>
                {
                    if (frame.FrameIndex > 0)
                    {
                        calleeInput = frame.LoadFrameInput().Arguments.Single();
                        calleeIdentity = frame.Identity;
                    }
                },
                reportMalformedExpression: (in context) => reports.Add(context));

        result.IsOkOrNull()!.ReturnValue.Evaluate().Should().Be(PineValue.List([PineValue.EmptyList, s_seven]));
        reports.Select(item => item.LoadBranchExpression()).Should().Equal(inner, s_badList);
        calleeInput.Should().NotBeNull();
        calleeInput!.EvaluatedOrNull.Should().BeNull();
        calleeIdentity!.IsCanonicalExpressionCreated.Should().BeFalse();
        calleeIdentity.IsEncodedValueCreated.Should().BeFalse();
        calleeIdentity.EncodedValue.Should().NotBe(body);

        foreach (var report in reports)
        {
            report.LoadEvalExpression().Should().BeSameAs(body);
            report.LoadEnvironment().Should().Be(PineValue.List([s_seven, body]));
        }
    }

    [Fact]
    public void Nested_eval_reports_the_innermost_body_and_does_not_change_builtin_results()
    {
        var input = Node("List", Node("Environment"), s_sevenCode);

        var body =
            Node(
                "List",
                s_bad,
                Node("Builtin", StringEncoding.ValueFromString("bit_xor"), input),
                Node("Builtin", StringEncoding.ValueFromString("length"), s_bad));

        var outer = Node("Eval", Node("Litral", body), s_sevenCode);
        var reports = new List<MalformedExpression>();

        var result =
            CreateVm().EvaluateExpression(
                Eval(outer, Expression.EmptyList),
                PineValue.EmptyBlob,
                (in item) => reports.Add(item));

        result.IsOkOrNull().Should().Be(
            PineValue.List(
                [
                PineValue.EmptyList,
                BuiltinFunction.bit_xor(PineValue.List([s_seven, s_seven])),
                IntegerEncoding.EncodeSignedInteger(0)
                ]));

        var report = reports.Should().ContainSingle().Which;
        report.LoadEvalExpression().Should().Be(body);
        report.LoadEnvironment().Should().Be(s_seven);
    }

    [Fact]
    public void Repeated_calls_report_each_entry_without_aliasing_valid_empty_list_literals()
    {
        var valid = Node("Litral", PineValue.EmptyList);
        var call = Eval(s_bad, s_sevenLiteral);
        var root = Expression.ListInst([call, Eval(valid, s_sevenLiteral), call]);
        var reports = new List<MalformedExpression>();
        var vm = CreateVm();

        vm.EvaluateExpression(root, PineValue.EmptyList, (in item) => reports.Add(item))
            .IsOkOrNull().Should().Be(PineValue.List([PineValue.EmptyList, PineValue.EmptyList, PineValue.EmptyList]));

        vm.EvaluateExpression(root, PineValue.EmptyList).IsOk().Should().BeTrue();

        reports.Should().HaveCount(2);

        foreach (var report in reports)
        {
            report.LoadBranchExpression().Should().Be(s_bad);
            report.LoadEvalExpression().Should().Be(s_bad);
            report.LoadEnvironment().Should().Be(s_seven);
        }
    }

    [Fact]
    public void Decoded_root_reports_its_own_branch_but_not_unselected_nested_arms()
    {
        var rootValue = Node("List", s_bad, s_badConditional);
        var root = ExpressionEncoding2026.DecodeExpressionFromValue(rootValue);
        var reports = new List<MalformedExpression>();

        CreateVm().EvaluateExpression(root, s_seven, (in context) => reports.Add(context))
            .IsOkOrNull().Should().Be(PineValue.List([PineValue.EmptyList, s_seven]));

        var report = reports.Should().ContainSingle().Which;
        report.LoadBranchExpression().Should().Be(rootValue);
        report.LoadEvalExpression().Should().Be(rootValue);
        report.LoadEnvironment().Should().Be(s_seven);
    }

    [Fact]
    public void Compiled_CSharp_preserves_valid_parents_and_the_callee_environment()
    {
        var code =
            Node(
                "List",
                Node("Conditional", s_bad, Node("Environment"), s_bad),
                Node("Builtin", StringEncoding.ValueFromString("negate"), s_sevenCode),
                Node("Builtin", StringEncoding.ValueFromString("int_is_sorted_asc"), Node("List", s_sevenCode)),
                Node("Builtin", StringEncoding.ValueFromString("length"), s_bad),
                s_badList);

        var compilation =
            PineCSharpCompiler.Compile(Eval(code, Expression.EnvironmentInstance))
            .Extract(error => throw new System.InvalidOperationException(error.Describe()));

        using var assembly =
            PineCSharpAssembly.Load(compilation)
            .Extract(errors => throw new System.InvalidOperationException(string.Join("\n", errors)));

        assembly.Evaluate(PineValueInProcess.Create(s_seven))!.Evaluate().Should().Be(
            PineValue.List(
                [
                s_seven,
                PineValue.EmptyList,
                PineValue.EmptyList,
                IntegerEncoding.EncodeSignedInteger(0),
                PineValue.List([PineValue.EmptyList, s_seven])
                ]));
    }

    [Fact]
    public void Unknown_builtin_has_a_fixed_value_even_when_constructed_directly()
    {
        var expression = Expression.BuiltinInst("or", Expression.LitralInst(PineKernelValues.TrueValue));
        Direct().EvaluateExpressionDefault(expression, PineValue.EmptyList).Should().Be(PineValue.EmptyList);
        Evaluate(CreateVm(), expression).IsOkOrNull()!.ReturnValue.Evaluate().Should().Be(PineValue.EmptyList);
        BuiltinFunction.ApplyFunctionGeneric("or", PineKernelValues.TrueValue).Should().Be(PineValue.EmptyList);
    }

    [Fact]
    public void A_successful_request_uses_existing_vm_instructions_without_replay()
    {
        var report =
            Evaluate(CreateVm(), new Expression.Eval(Expression.EnvironmentInstance, Expression.EmptyList), s_sevenCode)
            .IsOkOrNull()!;

        report.ReturnValue.Evaluate().Should().Be(s_seven);
        report.Counters.InstructionCount.Should().BePositive();
        report.Counters.ExpressionInterpreterExpressionCount.Should().Be(0);
    }

    [Fact]
    public void Malformed_code_uses_the_same_invocation_budget_as_explicit_empty_lists()
    {
        var expression = Builtin("length", new Expression.Eval(Expression.EnvironmentInstance, Expression.EmptyList));
        var vm = CreateVm();
        var validList = Node("List", Node("Litral", PineValue.EmptyList), s_sevenCode);
        var budget = Evaluate(vm, expression, validList).IsOkOrNull()!.Counters.InvocationCount;
        var config = VM.EvaluationConfig.Unbounded with { InvocationCountLimit = checked((int)budget) };

        vm.EvaluateExpressionOnCustomStack(expression, s_badList, config with { InvocationCountLimit = 0 })
            .IsErrOrNull()!.Reason.Should().Be(
            new EvaluationErrorReason.QuotaExhausted(EvaluationQuotaKind.InvocationCount, 0));

        var report =
            vm.EvaluateExpressionOnCustomStack(expression, s_badList, config)
            .Extract(error => throw new System.InvalidOperationException(error.ToString()));

        report.ReturnValue.Evaluate().Should().Be(IntegerEncoding.EncodeSignedInteger(2));
        report.Counters.ExpressionInterpreterExpressionCount.Should().Be(0);
    }

    [Fact]
    public void The_vm_reports_no_stop_for_malformed_nodes()
    {
        var stops = new List<EvaluationErrorReason?>();

        var vm =
            CreateVm(
                (in item) =>
                {
                    if (item.Kind is EvaluationEventKind.EvaluationStopped)
                        stops.Add(item.StopReason);
                });

        var partialList = new Expression.Eval(Expression.EnvironmentInstance, Expression.EmptyList);
        Evaluate(vm, Builtin("length", partialList), s_badList).IsOk().Should().BeTrue();
        Evaluate(vm, partialList, s_badList).IsOk().Should().BeTrue();
        stops.Should().BeEmpty();
    }

    private static Result<EvaluationError, EvaluationReport> Evaluate(
        VM vm, Expression expression, PineValue? environment = null) =>
        vm.EvaluateExpressionOnCustomStack(
            expression,
            environment ?? PineValue.EmptyList,
            VM.EvaluationConfig.Unbounded);

    private static Expression Eval(PineValue code, Expression environment) =>
        new Expression.Eval(Expression.LitralInst(code), environment);

    private static Expression Builtin(string name, Expression input) =>
        Expression.BuiltinInst(name, input);

    private static PineValue Node(string tag, params PineValue[] fields) =>
        PineValue.List([StringEncoding.ValueFromString(tag), .. fields]);

    private static ExpressionInterpreter Direct() => ExpressionInterpreter.WithoutEvalCaching(new PineVMParseCache());

    private static VM CreateVm(ReportEvaluationEvent? reportEvaluationEvent = null) =>
        VM.CreateCustom(
            evalCache: null,
            evaluationConfigDefault: null,
            reportFunctionApplication: null,
            compilationEnvClasses: null,
            disableReductionInCompilation: false,
            selectPrecompiled: null,
            skipInlineForExpression: null,
            enableTailRecursionOptimization: true,
            parseCache: null,
            precompiledLeaves: null,
            reportEnterPrecompiledLeaf: null,
            reportExitPrecompiledLeaf: null,
            optimizationParametersSerial: null,
            cacheFileStore: null,
            reportEvaluationEvent: reportEvaluationEvent);
}

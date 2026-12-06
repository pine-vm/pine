using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using Xunit;

using VM = Pine.Core.Runtime.IntermediateVM.PineVM;

namespace Pine.Core.Tests.Runtime.IntermediateVM;

public class NonStrictEvaluationTests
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
    public void Undemanded_failures_do_not_prevent_a_result(bool direct)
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

    [Fact]
    public void Demanded_malformed_code_fails_at_the_node_needed_by_the_observation()
    {
        var vm = CreateVm();
        var outerBad = StringEncoding.ValueFromString("unused environment");
        var environment = Eval(outerBad, Expression.EmptyList);

        (PineValue Code, PineValue DemandedNode)[] cases =
            [
                (s_bad, s_bad),
                (s_badList, s_bad),
                (Node("Conditional", s_bad, s_sevenCode, s_sevenCode), s_bad),
                (Node("Builtin", StringEncoding.ValueFromString("unknown"), s_bad),
                Node("Builtin", StringEncoding.ValueFromString("unknown"), s_bad)),
                (Node("Builtin", PineValue.List([StringEncoding.ValueFromString("head")]), s_bad),
                Node("Builtin", PineValue.List([StringEncoding.ValueFromString("head")]), s_bad)),
                (Node("Builtin", StringEncoding.ValueFromString("head"), s_bad, s_bad),
                Node("Builtin", StringEncoding.ValueFromString("head"), s_bad, s_bad))
            ];

        foreach (var (code, demanded) in cases)
        {
            var expression = Eval(code, environment);

            Evaluate(vm, expression).IsErrOrNull()!.Reason.Should()
                .BeOfType<EvaluationErrorReason.ParseExpressionFailed>().Which.ExpressionValue.Should().Be(demanded);

            Action runDirect = () => Direct().EvaluateExpressionDefault(expression, PineValue.EmptyList);

            runDirect.Should().Throw<ParseExpressionException>().WithMessage("*Failed to parse expression*")
                .And.Message.Should().NotContain("unused environment");
        }

        Evaluate(vm, Eval(Node("Environment"), environment)).IsErrOrNull()!.Reason.Should()
            .BeOfType<EvaluationErrorReason.ParseExpressionFailed>().Which.ExpressionValue.Should().Be(outerBad);
    }

    [Fact]
    public void A_successful_request_uses_existing_vm_instructions_without_replay()
    {
        var report =
            Evaluate(CreateVm(), new Expression.Eval(Expression.EnvironmentInstance, Expression.EmptyList), s_sevenCode)
            .IsOkOrNull()!;

        report.ReturnValue.Evaluate().Should().Be(s_seven);
        report.Counters.InstructionCount.Should().BePositive();
        report.Counters.DirectInterpreterExpressionCount.Should().Be(0);
    }

    [Fact]
    public void Recovery_cannot_use_more_than_the_request_invocation_quota()
    {
        var expression = Builtin("length", new Expression.Eval(Expression.EnvironmentInstance, Expression.EmptyList));
        var vm = CreateVm();
        var config = VM.EvaluationConfig.Unbounded with { InvocationCountLimit = 1 };

        vm.EvaluateExpressionOnCustomStack(expression, s_badList, config)
            .IsErrOrNull()!.Reason.Should().Be(
            new EvaluationErrorReason.QuotaExhausted(EvaluationQuotaKind.InvocationCount, 1));

        Evaluate(vm, expression, s_badList).IsOkOrNull()!.ReturnValue.Evaluate().Should().Be(
            IntegerEncoding.EncodeSignedInteger(2));
    }

    [Fact]
    public void The_vm_reports_a_stop_only_when_recovery_confirms_failure()
    {
        var stops = new List<EvaluationErrorReason?>();

        var vm =
            CreateVm(
                (in EvaluationEvent item) =>
                {
                    if (item.Kind is EvaluationEventKind.EvaluationStopped)
                        stops.Add(item.StopReason);
                });

        var partialList = new Expression.Eval(Expression.EnvironmentInstance, Expression.EmptyList);
        Evaluate(vm, Builtin("length", partialList), s_badList).IsOk().Should().BeTrue();
        stops.Should().BeEmpty();

        var error = Evaluate(vm, partialList, s_badList).IsErrOrNull()!;
        stops.Should().ContainSingle().Which.Should().Be(error.Reason);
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

    private static DirectInterpreter Direct() => DirectInterpreter.WithoutEvalCaching(new PineVMParseCache());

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

using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Numerics;
using System.Threading;
using Xunit;
using VM = Pine.Core.Runtime.IntermediateVM.PineVM;

namespace Pine.Core.Tests.Runtime.IntermediateVM;

public class NonStrictEvaluationTests
{
    private static readonly PineValue s_seven = IntegerEncoding.EncodeSignedInteger(7);
    private static readonly Expression s_sevenLiteral = Expression.LitralInst(s_seven);
    private static readonly Expression s_loop = new Expression.Eval(Expression.EnvironmentInstance, Expression.EnvironmentInstance);
    private static readonly PineValue s_loopCode = ExpressionEncoding2026.EncodeExpressionAsValue(s_loop);
    private static readonly Expression s_bad = Eval(PineValue.EmptyBlob, s_loop);

    [Theory]
    [InlineData(0)]
    [InlineData(12)]
    public void Undemanded_computations_do_not_fail_or_block(int speculativeLimit)
    {
        var (vm, config) = Create(speculativeLimit);
        var sevenCode = ExpressionEncoding2026.EncodeExpressionAsValue(s_sevenLiteral);
        var badList = Node("List", PineValue.EmptyBlob, sevenCode);
        var conditional = Node("Conditional", ExpressionEncoding2026.EncodeExpressionAsValue(
            Expression.LitralInst(PineKernelValues.TrueValue)), PineValue.EmptyBlob, sevenCode);

        (Expression Expr, PineValue Expected)[] cases =
        [
            (Eval(sevenCode, s_loop), s_seven),
            (Eval(conditional, s_loop), s_seven),
            (Builtin("head", Expression.ListInst([s_sevenLiteral, s_loop])), s_seven),
            (Builtin("length", Expression.ListInst([s_loop])), IntegerEncoding.EncodeSignedInteger(1)),
            (Builtin("length", Eval(badList, s_loop)), IntegerEncoding.EncodeSignedInteger(2)),
            (Builtin("head", Builtin("skip", Expression.ListInst(
                [Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(1)), Eval(badList, s_loop)]))), s_seven),
            (Builtin("length", new Expression.Eval(
                Expression.ListInst([Expression.LitralInst(StringEncoding.ValueFromString("List")), s_loop]),
                s_loop)), IntegerEncoding.EncodeSignedInteger(1))
        ];

        using var timeout = new CancellationTokenSource(TimeSpan.FromSeconds(10));

        foreach (var (expr, expected) in cases)
        {
            vm.EvaluateExpressionOnCustomStack(expr, s_loopCode, config, timeout.Token)
                .Extract(error => throw new Exception(error.ToString())).ReturnValue.Evaluate().Should().Be(expected);

            DirectInterpreter.WithoutEvalCaching(new PineVMParseCache())
                .EvaluateExpression(expr, s_loopCode, timeout.Token).IsOkOrNull().Should().Be(expected);
        }

        ExpressionEncoding2026.ParseExpressionFromValue(conditional).IsErrOrNull().Should().NotBeNull();
    }

    [Theory]
    [InlineData(0)]
    [InlineData(12)]
    public void Demanded_malformed_code_is_not_a_value_and_does_not_need_the_environment(int speculativeLimit)
    {
        var (vm, config) = Create(speculativeLimit);
        var sevenCode = ExpressionEncoding2026.EncodeExpressionAsValue(s_sevenLiteral);

        Expression[] cases =
        [
            s_bad,
            Eval(Node("List", PineValue.EmptyBlob, sevenCode), s_loop),
            Eval(Node("Conditional", PineValue.EmptyBlob, sevenCode, sevenCode), s_loop),
            Eval(Node("Builtin", StringEncoding.ValueFromString("not-a-builtin"), s_loopCode), s_loop),
            Eval(Node("Builtin", PineValue.List([StringEncoding.ValueFromString("head")]), s_loopCode), s_loop),
            Eval(Node("Environment", s_loopCode), s_loop)
        ];

        foreach (var expr in cases)
        {
            var error = vm.EvaluateExpressionOnCustomStack(expr, s_loopCode, config).IsErrOrNull();
            error!.Reason.Should().BeOfType<EvaluationErrorReason.ParseExpressionFailed>();
        }
    }

    [Fact]
    public void Exhausting_speculation_does_not_cache_a_result_or_consume_the_request_budget()
    {
        var (vm, config) = Create(2);
        var list = Expression.ListInst([s_sevenLiteral, s_loop]);

        vm.EvaluateExpressionOnCustomStack(Builtin("head", list), s_loopCode, config)
            .IsOkOrNull()!.ReturnValue.Evaluate().Should().Be(s_seven);

        var demanded = vm.EvaluateExpressionOnCustomStack(list, s_loopCode, config).IsErrOrNull();
        demanded!.Reason.Should().Be(new EvaluationErrorReason.QuotaExhausted(EvaluationQuotaKind.InvocationCount, 30));

        using var cancellation = new CancellationTokenSource();
        cancellation.Cancel();
        vm.EvaluateExpressionOnCustomStack(list, s_loopCode, config, cancellation.Token)
            .IsErrOrNull()!.Reason.Should().BeOfType<EvaluationErrorReason.CancellationRequested>();
    }

    [Fact]
    public void Speculation_does_not_report_an_undemanded_parse_failure_as_a_request_stop()
    {
        var observedSpeculation = false;
        var (vm, config) = Create(
            12,
            (in EvaluationEvent item) =>
            {
                item.Kind.Should().NotBe(EvaluationEventKind.EvaluationStopped);

                if (item.Kind is EvaluationEventKind.SpeculationStopped)
                {
                    item.IsSpeculative.Should().BeTrue();
                    item.StopReason.Should().BeNull();
                    observedSpeculation = true;
                }
            });

        var code = Node("List", PineValue.EmptyBlob);
        var request = Builtin("length", new Expression.Eval(Expression.EnvironmentInstance, Expression.EmptyList));

        vm.EvaluateExpressionOnCustomStack(request, code, config)
            .IsOkOrNull()!.ReturnValue.Evaluate().Should().Be(IntegerEncoding.EncodeSignedInteger(1));
        observedSpeculation.Should().BeTrue();
    }

    [Fact]
    public void Cancellation_interrupts_demanded_divergence_without_an_evaluation_quota()
    {
        var (vm, _) = Create(0);
        using var cancellation = new CancellationTokenSource(TimeSpan.FromMilliseconds(100));

        var error = vm.EvaluateExpressionOnCustomStack(
            s_loop, s_loopCode, VM.EvaluationConfig.Unbounded with { SpeculativeWorkLimit = 0 }, cancellation.Token)
            .IsErrOrNull();

        error!.Reason.Should().BeOfType<EvaluationErrorReason.CancellationRequested>();
    }

    [Fact]
    public void An_unused_failure_does_not_form_an_eval_cache_key()
    {
        var cache = new Dictionary<DirectInterpreter.EvalCacheEntryKey, PineValue>();
        var vm = DirectInterpreter.WithSharedEvalCache(new PineVMParseCache(), cache);

        vm.EvaluateExpressionDefault(Eval(ExpressionEncoding2026.EncodeExpressionAsValue(s_sevenLiteral), s_bad), s_loopCode)
            .Should().Be(s_seven);
        cache.Should().BeEmpty();

        var exception = Record.Exception(() =>
            vm.EvaluateExpressionDefault(Eval(
                ExpressionEncoding2026.EncodeExpressionAsValue(Expression.EnvironmentInstance), s_bad), s_loopCode));
        exception.Should().BeOfType<ParseExpressionException>();
        cache.Should().BeEmpty();
    }

    [Fact]
    public void A_finite_observation_of_a_productive_recursive_list_returns()
    {
        var (vm, config) = Create(5);
        var recurse = new Expression.Eval(Builtin("head", Expression.EnvironmentInstance), Expression.EnvironmentInstance);
        var body = Expression.ListInst([s_sevenLiteral, recurse]);
        var code = ExpressionEncoding2026.EncodeExpressionAsValue(body);
        var environment = PineValue.List([code]);
        var rest = Builtin("head", Builtin("skip", Expression.ListInst(
            [Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(1)), recurse])));

        vm.EvaluateExpressionOnCustomStack(Builtin("head", rest), environment, config)
            .IsOkOrNull()!.ReturnValue.Evaluate().Should().Be(s_seven);
    }

    [Theory]
    [InlineData(0)]
    [InlineData(12)]
    public void Large_slice_counts_do_not_overflow_the_eager_or_demand_evaluator(int speculativeLimit)
    {
        var (vm, config) = Create(speculativeLimit);
        var sequence = PineValue.Blob([7, 8]);
        var environment = PineValue.List([IntegerEncoding.EncodeSignedInteger(BigInteger.One << 80), sequence]);

        foreach (var (expr, expected) in new[]
        {
            (Builtin("head", Builtin("skip", Expression.EnvironmentInstance)), PineValue.EmptyBlob),
            (Builtin("take", Expression.EnvironmentInstance), sequence)
        })
        {
            vm.EvaluateExpressionOnCustomStack(expr, environment, config)
                .IsOkOrNull()!.ReturnValue.Evaluate().Should().Be(expected);
        }
    }

    private static Expression Eval(PineValue code, Expression environment) =>
        new Expression.Eval(Expression.LitralInst(code), environment);

    private static Expression Builtin(string name, Expression input) => Expression.BuiltinInst(name, input);

    private static PineValue Node(string tag, params PineValue[] fields) =>
        PineValue.List([StringEncoding.ValueFromString(tag), .. fields]);

    private static (VM Vm, VM.EvaluationConfig Config) Create(int speculativeLimit, ReportEvaluationEvent? report = null) =>
        (
            VM.CreateCustom(
                evalCache: new Dictionary<EvalCacheEntryKey, PineValue>(),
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
                reportEvaluationEvent: report),
            new VM.EvaluationConfig(InvocationCountLimit: 30, LoopIterationCountLimit: null, StackDepthLimit: null)
            {
                SpeculativeWorkLimit = speculativeLimit
            }
        );
}

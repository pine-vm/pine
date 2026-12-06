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

    private static readonly Expression s_loop =
        new Expression.Eval(Expression.EnvironmentInstance, Expression.EnvironmentInstance);

    private static readonly PineValue s_loopCode = ExpressionEncoding2026.EncodeExpressionAsValue(s_loop);

    private static readonly Expression s_bad = Eval(PineValue.EmptyBlob, Expression.EmptyList);

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Undemanded_failures_do_not_prevent_a_result(bool direct)
    {
        var (vm, _) = Create();
        ICancellablePineVM evaluator = direct ? Direct() : vm;
        var sevenCode = ExpressionEncoding2026.EncodeExpressionAsValue(s_sevenLiteral);
        var badList = Node("List", PineValue.EmptyBlob, sevenCode);

        var conditional =
            Node(
                "Conditional",
                ExpressionEncoding2026.EncodeExpressionAsValue(
                    Expression.LitralInst(PineKernelValues.TrueValue)),
                PineValue.EmptyBlob,
                sevenCode);

        (Expression Expr, PineValue Expected)[] cases =
            [
                (Eval(sevenCode, s_bad), s_seven),
                (Eval(conditional, s_bad), s_seven),
                (Builtin("head", Expression.ListInst([s_sevenLiteral, s_bad])), s_seven),
                (Builtin("length", Expression.ListInst([s_bad])), IntegerEncoding.EncodeSignedInteger(1)),
                (Builtin("length", Eval(badList, s_bad)), IntegerEncoding.EncodeSignedInteger(2)),
                (Builtin(
                    "head",
                    Builtin(
                        "skip",
                        Expression.ListInst(
                            [Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(1)), Eval(badList, s_bad)]))),
                s_seven),
                (Builtin(
                    "length",
                    new Expression.Eval(
                        Expression.ListInst([Expression.LitralInst(StringEncoding.ValueFromString("List")), s_bad]),
                        s_bad)),
                IntegerEncoding.EncodeSignedInteger(1))
            ];

        using var timeout = new CancellationTokenSource(TimeSpan.FromSeconds(10));

        foreach (var (expr, expected) in cases)
            evaluator.EvaluateExpression(expr, PineValue.EmptyList, timeout.Token).IsOkOrNull().Should().Be(expected);

        ExpressionEncoding2026.ParseExpressionFromValue(conditional).IsErrOrNull().Should().NotBeNull();
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Demanded_malformed_code_is_not_a_value(bool direct)
    {
        var (vm, _) = Create();
        ICancellablePineVM evaluator = direct ? Direct() : vm;
        var environment = direct ? s_loop : Expression.EmptyList;
        var sevenCode = ExpressionEncoding2026.EncodeExpressionAsValue(s_sevenLiteral);

        Expression[] cases =
            [
                Eval(PineValue.EmptyBlob, environment),
                Eval(Node("List", PineValue.EmptyBlob, sevenCode), environment),
                Eval(Node("Conditional", PineValue.EmptyBlob, sevenCode, sevenCode), environment),
                Eval(Node("Builtin", StringEncoding.ValueFromString("not-a-builtin"), s_loopCode), environment),
                Eval(
                    Node("Builtin", PineValue.List([StringEncoding.ValueFromString("head")]), s_loopCode),
                    environment),
                Eval(Node("Environment", s_loopCode), environment)
            ];

        using var timeout = new CancellationTokenSource(TimeSpan.FromSeconds(10));

        foreach (var expr in cases)
        {
            if (direct)
            {
                Action evaluate = () => evaluator.EvaluateExpression(expr, s_loopCode, timeout.Token);
                evaluate.Should().Throw<ParseExpressionException>();
            }
            else
            {
                evaluator.EvaluateExpression(expr, s_loopCode, timeout.Token).IsErrOrNull().Should()
                    .StartWith("Failed to parse expression");
            }
        }
    }

    [Fact]
    public void Direct_evaluation_does_not_demand_unused_divergent_computations()
    {
        using var timeout = new CancellationTokenSource(TimeSpan.FromSeconds(10));
        var direct = Direct();
        var sevenCode = ExpressionEncoding2026.EncodeExpressionAsValue(s_sevenLiteral);

        direct.EvaluateExpression(Eval(sevenCode, s_loop), s_loopCode, timeout.Token)
            .IsOkOrNull().Should().Be(s_seven);

        direct.EvaluateExpression(
            Builtin("head", Expression.ListInst([s_sevenLiteral, s_loop])),
            s_loopCode,
            timeout.Token)
            .IsOkOrNull().Should().Be(s_seven);

        direct.EvaluateExpression(Builtin("length", Expression.ListInst([s_loop])), s_loopCode, timeout.Token)
            .IsOkOrNull().Should().Be(IntegerEncoding.EncodeSignedInteger(1));
    }

    [Fact]
    public void Loop_quota_exhaustion_is_a_host_stop()
    {
        var (vm, _) = Create();
        using var timeout = new CancellationTokenSource(TimeSpan.FromSeconds(10));
        var config = VM.EvaluationConfig.Unbounded with { LoopIterationCountLimit = 30 };
        var error = vm.EvaluateExpressionOnCustomStack(s_loop, s_loopCode, config, timeout.Token).IsErrOrNull();
        error!.Reason.Should().Be(new EvaluationErrorReason.QuotaExhausted(EvaluationQuotaKind.LoopIterationCount, 30));
        error.Counters.LoopIterationCount.Should().Be(31);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Malformed_list_item_is_evaluated_once(bool encodedList)
    {
        var (vm, config) = Create();

        var list =
            encodedList
            ?
            Eval(Node("List", PineValue.EmptyBlob), Expression.EmptyList)
            :
            Expression.ListInst([s_bad]);

        var request = Builtin("length", list);

        var report =
            vm.EvaluateExpressionOnCustomStack(request, PineValue.EmptyList, config with { InvocationCountLimit = 1 })
            .IsOkOrNull()!;

        report.ReturnValue.Evaluate().Should().Be(IntegerEncoding.EncodeSignedInteger(1));
        report.Counters.InvocationCount.Should().Be(1);
    }

    [Fact]
    public void A_failed_condition_is_a_failed_item_not_a_false_branch_or_a_request_stop()
    {
        var (vm, config) = Create();
        var conditional = new Expression.Conditional(s_bad, s_sevenLiteral, Expression.EmptyList);
        var list = Expression.ListInst([conditional, s_sevenLiteral]);

        vm.EvaluateExpressionOnCustomStack(Builtin("length", list), PineValue.EmptyList, config)
            .IsOkOrNull()!.ReturnValue.Evaluate().Should().Be(IntegerEncoding.EncodeSignedInteger(2));

        vm.EvaluateExpressionOnCustomStack(Builtin("head", list), PineValue.EmptyList, config)
            .IsErrOrNull()!.Reason.Should().BeOfType<EvaluationErrorReason.ParseExpressionFailed>();
    }

    [Fact]
    public void Cancellation_interrupts_demanded_divergence_without_an_evaluation_quota()
    {
        var (vm, _) = Create();
        using var cancellation = new CancellationTokenSource(TimeSpan.FromMilliseconds(100));

        var error =
            vm.EvaluateExpressionOnCustomStack(
                s_loop,
                s_loopCode,
                VM.EvaluationConfig.Unbounded,
                cancellation.Token)
            .IsErrOrNull();

        error!.Reason.Should().BeOfType<EvaluationErrorReason.CancellationRequested>();
    }

    [Fact]
    public void An_unused_failure_does_not_form_an_eval_cache_key()
    {
        var cache = new Dictionary<DirectInterpreter.EvalCacheEntryKey, PineValue>();
        var vm = DirectInterpreter.WithSharedEvalCache(new PineVMParseCache(), cache);

        vm.EvaluateExpressionDefault(
            Eval(ExpressionEncoding2026.EncodeExpressionAsValue(s_sevenLiteral), s_bad),
            s_loopCode)
            .Should().Be(s_seven);

        cache.Should().BeEmpty();

        var exception =
            Record.Exception(
                () =>
                vm.EvaluateExpressionDefault(
                    Eval(
                        ExpressionEncoding2026.EncodeExpressionAsValue(Expression.EnvironmentInstance),
                        s_bad),
                    s_loopCode));

        exception.Should().BeOfType<ParseExpressionException>();
        cache.Should().BeEmpty();
    }

    [Fact]
    public void The_vm_caches_concrete_inputs_but_not_failed_environments()
    {
        var cache = new Dictionary<EvalCacheEntryKey, PineValue>();
        var (vm, config) = Create(evalCache: cache);
        var code = ExpressionEncoding2026.EncodeExpressionAsValue(s_sevenLiteral);

        vm.EvaluateExpressionOnCustomStack(Eval(code, s_bad), PineValue.EmptyList, config)
            .IsOkOrNull()!.ReturnValue.Evaluate().Should().Be(s_seven);

        vm.EvaluateExpressionOnCustomStack(Eval(code, Expression.ListInst([s_bad])), PineValue.EmptyList, config)
            .IsOkOrNull()!.ReturnValue.Evaluate().Should().Be(s_seven);

        cache.Should().BeEmpty();

        var request = Eval(code, Expression.EmptyList);
        var initial = vm.EvaluateExpressionOnCustomStack(request, PineValue.EmptyList, config).IsOkOrNull()!;
        initial.ReturnValue.Evaluate().Should().Be(s_seven);
        cache.Should().ContainSingle();

        var cached = vm.EvaluateExpressionOnCustomStack(request, PineValue.EmptyList, config).IsOkOrNull()!;
        cached.ReturnValue.Evaluate().Should().Be(s_seven);

        cached.Counters.DirectInterpreterExpressionCount.Should().BeLessThan(
            initial.Counters.DirectInterpreterExpressionCount);
    }

    [Fact]
    public void A_failed_builtin_result_is_not_cached_as_empty_list()
    {
        var cache = new Dictionary<DirectInterpreter.EvalCacheEntryKey, PineValue>();
        var vm = DirectInterpreter.WithSharedEvalCache(new PineVMParseCache(), cache);
        var builtin = Builtin("skip", Expression.ListInst([s_bad, s_sevenLiteral]));
        var code = ExpressionEncoding2026.EncodeExpressionAsValue(builtin);
        var request = Eval(code, Expression.EmptyList);

        for (var index = 0; index < 2; index++)
        {
            Action evaluate = () => vm.EvaluateExpressionDefault(request, PineValue.EmptyList);
            evaluate.Should().Throw<ParseExpressionException>();
        }

        cache.Should().BeEmpty();
    }

    [Fact]
    public void A_finite_observation_of_a_productive_recursive_list_returns()
    {
        var recurse =
            new Expression.Eval(Builtin("head", Expression.EnvironmentInstance), Expression.EnvironmentInstance);

        var body = Expression.ListInst([s_sevenLiteral, recurse]);
        var code = ExpressionEncoding2026.EncodeExpressionAsValue(body);
        var environment = PineValue.List([code]);

        var rest =
            Builtin(
                "head",
                Builtin(
                    "skip",
                    Expression.ListInst(
                        [Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(1)), recurse])));

        using var timeout = new CancellationTokenSource(TimeSpan.FromSeconds(10));

        Direct().EvaluateExpression(Builtin("head", rest), environment, timeout.Token)
            .IsOkOrNull().Should().Be(s_seven);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Large_slice_counts_do_not_overflow_the_eager_or_demand_evaluator(bool direct)
    {
        var (vm, _) = Create();
        ICancellablePineVM evaluator = direct ? Direct() : vm;
        var sequence = PineValue.Blob([7, 8]);
        var environment = PineValue.List([IntegerEncoding.EncodeSignedInteger(BigInteger.One << 80), sequence]);

        foreach (var (expr, expected) in new[]
        {
            (Builtin("head", Builtin("skip", Expression.EnvironmentInstance)), PineValue.EmptyBlob),
            (Builtin("take", Expression.EnvironmentInstance), sequence)
        })
        {
            evaluator.EvaluateExpression(expr, environment).IsOkOrNull().Should().Be(expected);
        }
    }

    private static Expression Eval(PineValue code, Expression environment) =>
        new Expression.Eval(Expression.LitralInst(code), environment);

    private static Expression Builtin(string name, Expression input) => Expression.BuiltinInst(name, input);

    private static PineValue Node(string tag, params PineValue[] fields) =>
        PineValue.List([StringEncoding.ValueFromString(tag), .. fields]);

    private static DirectInterpreter Direct() => DirectInterpreter.WithoutEvalCaching(new PineVMParseCache());

    private static (VM Vm, VM.EvaluationConfig Config) Create(
        IDictionary<EvalCacheEntryKey, PineValue>? evalCache = null) =>
        (VM.CreateCustom(
            evalCache: evalCache,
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
            invocationCacheConfiguration: new(0, 0, 0, 0)),
        new VM.EvaluationConfig(InvocationCountLimit: 30, LoopIterationCountLimit: null, StackDepthLimit: null));
}

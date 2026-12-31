using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Runtime.IntermediateVM;
using System.Collections.Generic;
using System.Linq;
using System.Threading;
using Xunit;

using VM = Pine.Core.Runtime.IntermediateVM.PineVM;

namespace Pine.Core.Tests.Runtime.IntermediateVM;

public class HybridExecutionTests
{
    private static readonly VM.EvaluationConfig s_hybrid =
        VM.EvaluationConfig.Default with { InterpretColdLiteralCalls = true };

    private static PineValue Encode(Expression program) =>
        ExpressionEncoding.EncodeExpressionAsValue(program);

    private static Expression Call(Expression program, Expression? argument = null) =>
        new Expression.Eval(
            Expression.LitralInst(Encode(program)),
            argument ?? Expression.LitralInst(PineValue.EmptyList));

    private static VM Create(
        ConcurrentExpressionCompilationCache compiled,
        IReadOnlyDictionary<PineValue, PrecompiledLeaf>? leaves = null,
        bool cacheLeaves = false) =>
        VM.CreateCustom(
            evalCache: null,
            evaluationConfigDefault: s_hybrid,
            reportFunctionApplication: null,
            compilationEnvClasses: null,
            disableReductionInCompilation: false,
            selectPrecompiled: null,
            skipInlineForExpression: null,
            enableTailRecursionOptimization: true,
            parseCache: new(),
            precompiledLeaves: leaves,
            reportEnterPrecompiledLeaf: null,
            reportExitPrecompiledLeaf: null,
            optimizationParametersSerial: null,
            cacheFileStore: null,
            expressionCompilationCache: compiled,
            invocationCache: new ConcurrentInvocationCache(),
            invocationCacheConfiguration:
            cacheLeaves
            ?
            InvocationCacheConfiguration.Default with { AlwaysCacheExpressions = [.. leaves!.Keys] }
            :
            null);

    [Fact]
    public void Distinct_closed_calls_with_pending_lists_share_the_compiled_callee()
    {
        var cache = new ConcurrentExpressionCompilationCache();
        var vm = Create(cache);
        var length = Expression.BuiltinInst("length", Expression.EnvironmentInstance);

        for (var n = 1; n <= 12; ++n)
        {
            var input = PineValue.Blob(new byte[n]);
            var target = Call(length, Expression.EnvironmentInstance);
            var thunk = Call(target, Expression.LitralInst(input));
            var body = Expression.ListInst([Call(thunk)]);
            var root = Call(Call(body));

            var report =
                vm.EvaluateExpressionOnCustomStack(root, PineValue.EmptyBlob, s_hybrid)
                .Extract(err => throw new System.InvalidOperationException(err.ToString()));

            report.ReturnValue.Evaluate().Should().Be(PineValue.List([IntegerEncoding.EncodeSignedInteger(n)]));
            report.Counters.InvocationCount.Should().Be(5);
            report.Counters.BuildListCount.Should().Be(1);
            report.Counters.BuildListItemCount.Should().Be(1);
        }

        cache.Count.Should().Be(1);
        vm.ParseCache.GetValidatedExpression(Encode(length)).Should().NotBeNull();
    }

    [Fact]
    public void Cold_prefix_handles_nonempty_input_siblings_and_branch_selection_without_decoding()
    {
        var cache = new ConcurrentExpressionCompilationCache();
        var vm = Create(cache);
        var value = PineValue.Blob([7, 8]);
        var identity = Call(Expression.EnvironmentInstance, Expression.EnvironmentInstance);
        var condition = Call(Expression.LitralInst(PineKernelValues.TrueValue));
        var branch = Expression.ConditionalInst(condition, Call(Expression.LitralInst(PineValue.EmptyBlob)), identity);

        var body = Expression.ListInst([identity, branch, Expression.EnvironmentInstance]);
        var root = Call(body, Expression.LitralInst(value));

        vm.EvaluateExpression(root, PineValue.EmptyBlob).IsOkOrNull().Should().Be(
            PineValue.List([value, value, value]));

        cache.Count.Should().Be(0);
        vm.ParseCache.Count.Should().Be(0);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void Resumes_chosen_branch_and_computed_call_operands_after_handoff(bool select)
    {
        var input = PineValue.Blob([11, 12, 13]);
        var reverse = Expression.BuiltinInst("reverse", Expression.EnvironmentInstance);
        var length = Expression.BuiltinInst("length", Expression.EnvironmentInstance);

        var branch =
            Expression.ConditionalInst(
                Call(Expression.LitralInst(select ? PineKernelValues.TrueValue : PineKernelValues.FalseValue)),
                Call(Expression.LitralInst(Encode(length))),
                Call(Expression.LitralInst(Encode(reverse))));

        var computed = new Expression.Eval(branch, Call(reverse, Expression.EnvironmentInstance));

        var root =
            Call(
                Expression.ListInst(
                    [
                    Call(Expression.EnvironmentInstance),
                    Call(Expression.EnvironmentInstance),
                    computed,
                    Expression.EnvironmentInstance,
                    ]),
                Expression.LitralInst(input));

        var expected =
            ValueInterpreter.Reference.Evaluate(
                PineValueInProcess.Create(Encode(root)),
                PineValueInProcess.EmptyList);

        var vm = Create(new());
        vm.EvaluateExpression(root, PineValue.EmptyList).IsOkOrNull().Should().Be(expected.Evaluate());
    }

    [Fact]
    public void Calls_with_dynamic_arguments_still_reuse_their_compilation()
    {
        var cache = new ConcurrentExpressionCompilationCache();
        var vm = Create(cache);
        var root = Call(Expression.EnvironmentInstance, Expression.EnvironmentInstance);

        foreach (var input in new PineValue[] { PineValue.EmptyList, PineValue.EmptyBlob })
            vm.EvaluateExpression(root, input).IsOkOrNull().Should().Be(input);

        cache.Count.Should().Be(1);
    }

    [Fact]
    public void Delegated_callbacks_are_cached_and_resume_without_replaying_completed_operands()
    {
        var calls = 0;
        var leaf = Expression.BuiltinInst("reverse", Expression.EnvironmentInstance);
        var code = Encode(leaf);
        var input = PineValue.Blob([1, 2]);
        var replacement = PineValue.Blob([42]);

        var vm =
            Create(
                new(),
                new Dictionary<PineValue, PrecompiledLeaf>
                {
                    [code] =
                    _ =>
                    {
                        ++calls;
                        return PineValueInProcess.Create(replacement);
                    }
                },
                cacheLeaves: true);

        var get = Call(leaf, Expression.EnvironmentInstance);
        var root = Call(Expression.ListInst([get, Expression.EnvironmentInstance, get]), Expression.LitralInst(input));

        vm.EvaluateExpression(root, PineValue.EmptyBlob).IsOkOrNull()
            .Should().Be(PineValue.List([replacement, input, replacement]));

        calls.Should().Be(1);
    }

    [Fact]
    public void Shared_budget_and_quotas_include_interpreted_and_delegated_siblings()
    {
        var leaf = Expression.BuiltinInst("length", Expression.EnvironmentInstance);
        var body = Expression.ListInst([Call(leaf), Call(leaf), Call(leaf), Call(leaf)]);
        var root = Call(body);
        var vm = Create(new());

        foreach (var limit in new[] { 0, 2, 4 })
        {
            var error =
                vm.EvaluateExpressionOnCustomStack(
                    root,
                    PineValue.EmptyBlob,
                    s_hybrid with { InvocationCountLimit = limit })
                .IsErrOrNull();

            error!.Reason.Should().BeOfType<EvaluationErrorReason.QuotaExhausted>();
            error.Counters.InvocationCount.Should().Be(limit + 1);
        }

        var depthError =
            vm.EvaluateExpressionOnCustomStack(
                root,
                PineValue.EmptyBlob,
                s_hybrid with { StackDepthLimit = 1 })
            .IsErrOrNull();

        depthError!.Reason.Should().BeOfType<EvaluationErrorReason.QuotaExhausted>();
    }

    [Fact]
    public void Already_compiled_root_and_diagnostic_evaluations_keep_the_original_dispatch()
    {
        var cache = new ConcurrentExpressionCompilationCache();
        var vm = Create(cache);
        var root = Call(Expression.EnvironmentInstance);

        vm.EvaluateExpressionOnCustomStack(root, PineValue.EmptyBlob, VM.EvaluationConfig.Default)
            .IsOkOrNull().Should().NotBeNull();

        cache.Count.Should().Be(1);

        vm.EvaluateExpressionOnCustomStack(root, PineValue.EmptyBlob, s_hybrid)
            .IsOkOrNull()!.Counters.FrameCount.Should().BeGreaterThan(0);

        var malformed =
            new Expression.Eval(Expression.LitralInst(PineValue.EmptyBlob), Expression.LitralInst(PineValue.EmptyList));

        var reports = 0;

        vm.EvaluateExpression(malformed, PineValue.EmptyBlob, (in _) => ++reports)
            .IsOkOrNull().Should().Be(PineValue.EmptyList);

        reports.Should().Be(1);
    }

    [Fact]
    public void Cancellation_after_handoff_aborts_pending_operations()
    {
        using var cancellation = new CancellationTokenSource();
        var leaf = Expression.BuiltinInst("length", Expression.EnvironmentInstance);

        var vm =
            Create(
                new(),
                new Dictionary<PineValue, PrecompiledLeaf>
                {
                    [Encode(leaf)] =
                    _ =>
                    {
                        cancellation.Cancel();
                        return PineValueInProcess.EmptyList;
                    }
                });

        var root = Call(Expression.ListInst([Call(leaf), Expression.EnvironmentInstance]));

        var result =
            vm.EvaluateExpressionOnCustomStack(root, PineValue.EmptyBlob, s_hybrid, cancellation.Token);

        result.IsErrOrNull()!.Reason.Should().BeOfType<EvaluationErrorReason.CancellationRequested>();
    }

    [Fact]
    public void Wide_or_deep_syntax_falls_back_but_literal_payload_size_does_not_matter()
    {
        var vm = Create(new());
        var wide = Expression.ListInst([.. Enumerable.Repeat(Expression.EnvironmentInstance, 600)]);
        Expression deep = Expression.EnvironmentInstance;

        for (var i = 0; i < 40; ++i)
            deep = Expression.ListInst([deep]);

        foreach (var body in new[] { wide, deep })
        {
            var root = Call(body);

            var expected =
                ValueInterpreter.Reference.Evaluate(
                    PineValueInProcess.Create(Encode(root)),
                    PineValueInProcess.EmptyList);

            var report = vm.EvaluateExpressionOnCustomStack(root, PineValue.EmptyBlob, s_hybrid).IsOkOrNull()!;
            report.ReturnValue.Evaluate().Should().Be(expected.Evaluate());
            report.Counters.FrameCount.Should().BeGreaterThan(0);
        }

        var literalCache = new ConcurrentExpressionCompilationCache();
        var data = Encode(wide);

        Create(literalCache).EvaluateExpression(Call(Expression.LitralInst(data)), PineValue.EmptyBlob)
            .IsOkOrNull().Should().Be(data);

        literalCache.Count.Should().Be(0);
    }

    [Fact]
    public void Constructor_after_four_programs_needs_no_parse_plan_or_compilation()
    {
        var compiled = new ConcurrentExpressionCompilationCache();
        var vm = Create(compiled);
        var data = PineValue.Blob([42]);
        var constructor = Expression.ListInst([Expression.EnvironmentInstance, Expression.LitralInst(data)]);
        var fifth = Call(constructor, Expression.LitralInst(data));
        var root = Call(Call(Call(Call(fifth))));

        var report = vm.EvaluateExpressionOnCustomStack(root, PineValue.EmptyList, s_hybrid).IsOkOrNull()!;

        report.ReturnValue.Evaluate().Should().Be(PineValue.List([data, data]));
        report.Counters.InvocationCount.Should().Be(5);
        report.Counters.BuildListCount.Should().Be(1);
        report.Counters.BuildListItemCount.Should().Be(2);
        report.CachedWorkCounters.ExpressionTemplatePlanParseCount.Should().Be(0);
        vm.ParseCache.Count.Should().Be(0);
        compiled.Count.Should().Be(0);

        var limited = s_hybrid with { InvocationCountLimit = 4 };

        vm.EvaluateExpressionOnCustomStack(root, PineValue.EmptyList, limited).IsErrOrNull()!
            .Reason.Should().BeOfType<EvaluationErrorReason.QuotaExhausted>();
    }

    [Fact]
    public void A_constructor_proof_does_not_exempt_shared_syntax_from_work_limits()
    {
        var env = Expression.EnvironmentInstance;
        Expression body = env;

        for (var i = 0; i < 10; ++i)
            body = Expression.ListInst([body, body]);

        var code = (PineValue.ListValue)Encode(body);
        var interpreter = new ConstructorInterpreter();
        code.Stages[0].Should().Be(ProgramStages.Stage.Constructor);
        interpreter.TryEvaluate(code, PineValueInProcess.EmptyList).Should().BeNull();
    }
}

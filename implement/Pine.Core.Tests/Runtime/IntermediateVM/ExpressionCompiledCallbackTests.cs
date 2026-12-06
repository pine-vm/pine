using AwesomeAssertions;
using Pine.Core.Addressing;
using Pine.Core.CodeAnalysis;
using Pine.Core.CodeGen.Pine;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Threading;
using Xunit;

using Retained = Pine.Core.Runtime.InternalExpression.Expression;
using Conversion = Pine.Core.Runtime.InternalExpression.ExpressionConversion;
using VM = Pine.Core.Runtime.IntermediateVM.PineVM;

namespace Pine.Core.Tests.Runtime.IntermediateVM;

/// <summary>
/// Tests for the <see cref="ReportExpressionCompiled"/> callback of
/// <see cref="IntermediateVM.PineVM"/>.
/// <para />
/// The callback is the per-entry signal of a "dispatch table snapshot": the VM
/// compiles each expression to IR (stack-frame instructions) the first time it
/// is evaluated, then caches the result. Recording every notification yields
/// the set of expressions currently cached for execution.
/// </summary>
public class ExpressionCompiledCallbackTests
{
    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void Shared_cache_preserves_root_and_nested_overrides(bool useLegacyCache, bool overrideFirst)
    {
        var cache = new ConcurrentExpressionCompilationCache();
        var child = Expression.BuiltinInst(nameof(BuiltinFunction.length), Expression.EnvironmentInstance);
        var retainedChild = Conversion.FromCanonicalCached(child);

        var root =
            new Expression.Eval(
                Expression.LitralInst(ExpressionEncoding.EncodeExpressionAsValue(child)),
                Expression.EnvironmentInstance);

        var input = PineValue.List([PineValue.EmptyBlob]);

        VM Create(int? replacement) =>
            CreateWithCache(
                cache,
                useLegacyCache,
                inlineCallRegionBudget: 10_000,
                overrides:
                replacement is { } number
                ?
                new Dictionary<Retained, ExpressionCompilation>
                {
                    [retainedChild] =
                    new(
                        new StackFrameInstructions(
                            StaticFunctionInterface.Generic,
                            [
                            StackInstruction.Push_Literal(IntegerEncoding.EncodeSignedInteger(number)),
                            StackInstruction.Return
                            ]),
                        []),
                }
                :
                null);

        var plain = Create(null);
        var firstOverride = Create(41);
        var secondOverride = Create(42);

        foreach (var (vm, expected) in overrideFirst ? new[] { (firstOverride, 41), (plain, 1) } : [(plain, 1), (firstOverride, 41)])
            Check(vm, expected);

        Check(secondOverride, 42);
        Check(plain, 1);
        Check(firstOverride, 41);

        void Check(VM vm, int expected)
        {
            var value = IntegerEncoding.EncodeSignedInteger(expected);
            vm.EvaluateExpression(root, input).IsOkOrNull().Should().Be(value);
            vm.EvaluateExpression(child, input).IsOkOrNull().Should().Be(value);
        }
    }

    [Fact]
    public void Native_leaf_membership_but_not_delegate_identity_partitions_compilation()
    {
        var cache = new ConcurrentExpressionCompilationCache();
        var child = Expression.BuiltinInst(nameof(BuiltinFunction.length), Expression.EnvironmentInstance);
        var code = ExpressionEncoding.EncodeExpressionAsValue(child);
        var root = new Expression.Eval(Expression.LitralInst(code), Expression.EnvironmentInstance);
        var input = PineValue.List([PineValue.EmptyList]);
        var normal = CreateWithCache(cache, false);

        normal.EvaluateExpression(root, input).IsOkOrNull().Should().Be(IntegerEncoding.EncodeSignedInteger(1));

        var compiled = new List<ExpressionCompiled>();

        foreach (var output in new[] { 41, 42 })
        {
            var replacement = IntegerEncoding.EncodeSignedInteger(output);

            var vm =
                CreateWithCache(
                    cache,
                    false,
                    leaves:
                    new Dictionary<PineValue, PrecompiledLeaf>
                    {
                        [code] =
                        _ => Core.Internal.PineValueInProcess.Create(replacement)
                    },
                    onCompiled: (in ExpressionCompiled entry) => compiled.Add(entry));

            vm.EvaluateExpression(root, input).IsOkOrNull().Should().Be(replacement);
        }

        compiled.Select(entry => entry.Expression).Should().Equal(root);
    }

    [Fact]
    public void Shared_cache_keys_environment_classes_by_value_including_callee_assumptions()
    {
        var cache = new ConcurrentExpressionCompilationCache();
        var child = ExpressionBuilder.BuildExpressionForPathInExpression([0], Expression.EnvironmentInstance);
        var target = Conversion.FromCanonicalCached(child);

        var parent =
            new Expression.Eval(
                Expression.LitralInst(ExpressionEncoding.EncodeExpressionAsValue(child)),
                Expression.ListInst([Expression.LitralInst(PineValue.EmptyBlob)]));

        var compiled = new List<ExpressionCompiled>();

        void Run(PineValue assumption)
        {
            var classes =
                new Dictionary<Retained, IReadOnlyList<PineValueClass>>
                {
                    [target] =
                    [
                    PineValueClass.Create([new KeyValuePair<IReadOnlyList<int>, PineValue>([0], assumption)])
                    ],
                };

            CreateWithCache(
                cache,
                false,
                classes: classes,
                onCompiled: (in ExpressionCompiled entry) => compiled.Add(entry))
                .EvaluateExpression(parent, PineValue.EmptyList).IsOkOrNull().Should().Be(PineValue.EmptyBlob);
        }

        Run(PineValue.EmptyBlob);
        Run(PineValue.EmptyBlob);
        Run(PineValue.EmptyList);
        compiled.Where(entry => entry.Expression == parent).Should().HaveCount(2);
    }

    private static VM CreateWithCache(
        ConcurrentExpressionCompilationCache cache,
        bool useLegacyCache,
        IReadOnlyDictionary<Retained, ExpressionCompilation>? overrides = null,
        IReadOnlyDictionary<PineValue, PrecompiledLeaf>? leaves = null,
        IReadOnlyDictionary<Retained, IReadOnlyList<PineValueClass>>? classes = null,
        ReportExpressionCompiled? onCompiled = null,
        int inlineCallRegionBudget = 0) =>
        VM.CreateCustom(
            expressionTemplatePlanCache: new PineVMExpressionTemplatePlanCache(),
            inlineCallRegionBudget: inlineCallRegionBudget,
            evalCache: null,
            evaluationConfigDefault: VM.EvaluationConfig.RawCompiled,
            reportFunctionApplication: null,
            compilationEnvClasses: classes,
            disableReductionInCompilation: true,
            selectPrecompiled: null,
            skipInlineForExpression: null,
            enableTailRecursionOptimization: true,
            parseCache: null,
            precompiledLeaves: leaves,
            reportEnterPrecompiledLeaf: null,
            reportExitPrecompiledLeaf: null,
            optimizationParametersSerial: null,
            cacheFileStore: null,
            expressionCompilationOverrides: overrides,
            reportExpressionCompiled: onCompiled,
            tryGetExpressionCompilation: useLegacyCache ? cache.TryGet : null,
            getOrAddExpressionCompilation: useLegacyCache ? cache.GetOrAdd : null,
            expressionCompilationCache: useLegacyCache ? null : cache);

    [Fact]
    public void Callback_fires_once_for_root_expression_compiled_to_IR()
    {
        var compiled = new List<ExpressionCompiled>();

        var vm =
            Core.Runtime.IntermediateVM.PineVM.CreateCustom(
                evalCache: null,
                evaluationConfigDefault: VM.EvaluationConfig.RawCompiled,
                reportFunctionApplication: null,
                compilationEnvClasses: null,
                disableReductionInCompilation: true,
                selectPrecompiled: null,
                skipInlineForExpression: _ => false,
                enableTailRecursionOptimization: false,
                parseCache: null,
                precompiledLeaves: null,
                reportEnterPrecompiledLeaf: null,
                reportExitPrecompiledLeaf: null,
                optimizationParametersSerial: null,
                cacheFileStore: null,
                reportExpressionCompiled:
                (in expressionCompiled) =>
                compiled.Add(expressionCompiled));

        var expression =
            Expression.BuiltinInst(
                nameof(BuiltinFunction.int_add),
                Expression.ListInst(
                    [
                    Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(3)),
                    Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(4))
                    ]));

        var result = vm.EvaluateExpression(expression, PineValue.EmptyBlob);

        result.IsOkOrNull().Should().Be(IntegerEncoding.EncodeSignedInteger(7));

        // The root expression has been compiled to IR exactly once.
        compiled.Should().HaveCount(1);

        var only = compiled[0];

        only.Identity.IsCanonicalExpressionCreated.Should().BeFalse();
        only.Identity.IsEncodedValueCreated.Should().BeFalse();
        only.Identity.IsHashCreated.Should().BeFalse();
        only.Expression.Should().Be(expression);
        only.Identity.IsEncodedValueCreated.Should().BeFalse();
        only.Identity.IsHashCreated.Should().BeFalse();
        only.Compilation.Should().NotBeNull();
        only.Compilation.Generic.Should().NotBeNull();
        only.Compilation.Generic.Instructions.Should().NotBeEmpty();

        // The hash is a 64-character lower-case hex string (32-byte hash).
        only.ExpressionHashBase16.Should().HaveLength(64);
        only.ExpressionHashBase16.Should().MatchRegex("^[0-9a-f]+$");

        only.ExpressionHashBase16.Should().Be(
            Convert.ToHexStringLower(
                PineValueHashFlat.ComputeHashForValue(ExpressionEncoding.EncodeExpressionAsValue(expression))
                .hashBytes.Span));
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(true, true)]
    public void Execution_and_counter_only_observers_defer_canonical_views_in_custom_caches(
        bool observe, bool overrideCompilation)
    {
        var compilations = new Dictionary<Retained, ExpressionCompilationCacheEntry>();
        var encodings = new PineVMExpressionEncodingCache();
        var identities = new List<ExpressionIdentity>();
        var applicationReports = new List<EvaluationReport>();
        var child = Expression.BuiltinInst("length", Expression.EnvironmentInstance);
        var childValue = ExpressionEncoding.EncodeExpressionAsValue(child);
        var root = new Expression.Eval(Expression.LitralInst(childValue), Expression.EnvironmentInstance);
        var retainedRoot = Conversion.FromCanonicalCached(root);

        var overrides =
            new Dictionary<Retained, ExpressionCompilation>
            {
                [retainedRoot] =
                new(
                    new StackFrameInstructions(
                        StaticFunctionInterface.Generic,
                        [
                        StackInstruction.Local_Get(0),
                        StackInstruction.Eval_Const(childValue),
                        StackInstruction.Return
                        ]),
                    [])
            };

        Core.Runtime.IntermediateVM.PineVM CreateVm() =>
            Core.Runtime.IntermediateVM.PineVM.CreateCustom(
                evalCache: null,
                evaluationConfigDefault: VM.EvaluationConfig.RawCompiled,
                reportFunctionApplication: observe ? report => applicationReports.Add(report) : null,
                compilationEnvClasses: null,
                disableReductionInCompilation: true,
                selectPrecompiled:
                (identity, _, _) =>
                {
                    identities.Add(identity);
                    return null;
                },
                skipInlineForExpression:
                identity =>
                {
                    identities.Add(identity);
                    return true;
                },
                enableTailRecursionOptimization: false,
                parseCache: null,
                precompiledLeaves: null,
                reportEnterPrecompiledLeaf: null,
                reportExitPrecompiledLeaf: null,
                optimizationParametersSerial: null,
                cacheFileStore: null,
                expressionCompilationOverrides: overrideCompilation ? overrides : null,
                disableDirectContinueForSimpleEval: true,
                disableDirectEvalForSimpleTemplate: true,
                reportExpressionCompiled: observe ? (in item) => identities.Add(item.Identity) : null,
                reportExecutedStackInstruction: observe ? (in item) => identities.Add(item.Identity) : null,
                reportEvaluationEvent:
                observe
                ?
                (in item) =>
                {
                    identities.Add(item.Identity);
                    _ = item.LoadCounters();
                    identities.AddRange(item.LoadStackTrace().Select(frame => frame.Identity));
                }
        :
                null,
                tryGetExpressionCompilation:
                (Retained expression, out ExpressionCompilationCacheEntry entry) =>
                compilations.TryGetValue(expression, out entry),
                getOrAddExpressionCompilation:
                (expression, build) =>
                {
                    if (!compilations.TryGetValue(expression, out var entry))
                        compilations.Add(expression, entry = build());

                    return entry;
                },
                expressionEncodingCache: encodings);

        for (var index = 0; index < 2; ++index)
        {
            var report =
                CreateVm().EvaluateExpressionOnCustomStack(
                    root,
                    PineValue.List([PineValue.EmptyBlob, PineValue.EmptyList]),
                    Core.Runtime.IntermediateVM.PineVM.EvaluationConfig.Unbounded,
                    observe ? (in item) => identities.Add(item.Identity) : null)
                .Extract(error => throw new Exception(error.ToString()));

            report.ReturnValue.Evaluate().Should().Be(IntegerEncoding.EncodeSignedInteger(2));
            identities.Add(report.Identity);
            identities.AddRange(report.ExpressionStackTrace);
        }

        compilations.Should().HaveCount(2);
        applicationReports.Should().HaveCount(observe ? 2 : 0);
        identities.AddRange(compilations.Values.Select(entry => entry.Identity));
        identities.AddRange(applicationReports.Select(report => report.Identity));
        identities.AddRange(applicationReports.SelectMany(report => report.ExpressionStackTrace));

        foreach (var identity in identities)
        {
            identity.IsCanonicalExpressionCreated.Should().BeFalse();
            identity.IsEncodedValueCreated.Should().BeFalse();
            identity.IsHashCreated.Should().BeFalse();
        }

        encodings.GetIdentity(retainedRoot).CanonicalExpression.Should().Be(root);
        encodings.GetIdentity(retainedRoot).IsEncodedValueCreated.Should().BeFalse();
        encodings.GetIdentity(retainedRoot).IsHashCreated.Should().BeFalse();
    }

    [Fact]
    public void Structured_error_snapshots_do_not_materialize_canonical_views()
    {
        using var cancellation = new CancellationTokenSource();
        var snapshots = new List<EvaluationStackTraceFrame>();

        var vm =
            Core.Runtime.IntermediateVM.PineVM.CreateCustom(
                evalCache: null,
                evaluationConfigDefault: VM.EvaluationConfig.RawCompiled,
                reportFunctionApplication: null,
                compilationEnvClasses: null,
                disableReductionInCompilation: true,
                selectPrecompiled: null,
                skipInlineForExpression: null,
                enableTailRecursionOptimization: false,
                parseCache: null,
                precompiledLeaves: null,
                reportEnterPrecompiledLeaf: null,
                reportExitPrecompiledLeaf: null,
                optimizationParametersSerial: null,
                cacheFileStore: null,
                reportEvaluationEvent:
                (in item) =>
                {
                    snapshots.AddRange(item.LoadStackTrace());
                    cancellation.Cancel();
                });

        var expression = new Expression.Eval(Expression.EnvironmentInstance, Expression.EnvironmentInstance);

        var error =
            vm.EvaluateExpressionOnCustomStack(
                expression, PineValue.EmptyList,
                Core.Runtime.IntermediateVM.PineVM.EvaluationConfig.Unbounded,
                cancellation.Token)
            .IsErrOrNull()!;

        error.Reason.Should().BeOfType<EvaluationErrorReason.CancellationRequested>();
        snapshots.AddRange(error.StackTrace);
        snapshots.Should().NotBeEmpty();

        foreach (var frame in snapshots)
        {
            frame.Identity.IsCanonicalExpressionCreated.Should().BeFalse();
            frame.Identity.IsEncodedValueCreated.Should().BeFalse();
            frame.Identity.IsHashCreated.Should().BeFalse();
        }

        error.StackTrace[0].Expression.Should().Be(expression);
    }

    [Fact]
    public void Equal_invoked_values_share_the_compilation_identity_and_lazy_views()
    {
        var reports = new List<EvaluationReport>();
        var compilations = new ConcurrentExpressionCompilationCache();
        var encodings = new PineVMExpressionEncodingCache();

        var child =
            Expression.ConditionalInst(
                Expression.EnvironmentInstance,
                Expression.LitralInst(PineValue.EmptyBlob),
                Expression.LitralInst(PineValue.EmptyList));

        var canonicalValue = ExpressionEncoding.EncodeExpressionAsValue(child);
        var equalValue = new PineValue.ListValue(canonicalValue.Items.ToArray());
        var identity = encodings.GetIdentity(Conversion.FromCanonicalCached(child));
        equalValue.Should().Be(canonicalValue).And.NotBeSameAs(canonicalValue);

        var root =
            new Expression.Eval(
                Expression.EnvironmentInstance,
                Expression.LitralInst(PineKernelValues.TrueValue));

        var vm =
            Core.Runtime.IntermediateVM.PineVM.CreateCustom(
                evalCache: null,
                evaluationConfigDefault: VM.EvaluationConfig.RawCompiled,
                reportFunctionApplication: reports.Add,
                compilationEnvClasses: null,
                disableReductionInCompilation: true,
                selectPrecompiled: null,
                skipInlineForExpression: null,
                enableTailRecursionOptimization: false,
                parseCache: null,
                precompiledLeaves: null,
                reportEnterPrecompiledLeaf: null,
                reportExitPrecompiledLeaf: null,
                optimizationParametersSerial: null,
                cacheFileStore: null,
                disableDirectContinueForSimpleEval: true,
                disableDirectEvalForSimpleTemplate: true,
                tryGetExpressionCompilation: compilations.TryGet,
                getOrAddExpressionCompilation: compilations.GetOrAdd,
                expressionEncodingCache: encodings);

        foreach (var encoded in new[] { canonicalValue, equalValue })
            vm.EvaluateExpression(root, encoded).IsOkOrNull().Should().Be(PineValue.EmptyList);

        compilations.Count.Should().Be(2);
        reports.Should().HaveCount(2);
        reports[0].Identity.Should().BeSameAs(identity);
        reports[1].Identity.Should().BeSameAs(identity);
        compilations.TryGet(child, out var compilation).Should().BeTrue();
        compilation.Identity.Should().BeSameAs(identity);

        foreach (var report in reports)
        {
            report.Identity.IsCanonicalExpressionCreated.Should().BeFalse();
            report.Identity.IsEncodedValueCreated.Should().BeFalse();
            report.Identity.IsHashCreated.Should().BeFalse();
        }

        reports[0].ExpressionValue.Should().BeSameAs(canonicalValue);
        reports[1].ExpressionValue.Should().BeSameAs(canonicalValue);

        reports[0].Identity.HashBase16.Should().Be(
            Convert.ToHexStringLower(PineValueHashFlat.ComputeHashForValue(canonicalValue).hashBytes.Span));
    }

    [Fact]
    public void Callback_fires_once_per_unique_expression_compiled()
    {
        // Evaluate two distinct root expressions on the same VM. Each unique
        // expression should be compiled to IR exactly once and reported once.
        var compiled = new List<ExpressionCompiled>();

        var vm =
            Core.Runtime.IntermediateVM.PineVM.CreateCustom(
                evalCache: null,
                evaluationConfigDefault: VM.EvaluationConfig.RawCompiled,
                reportFunctionApplication: null,
                compilationEnvClasses: null,
                disableReductionInCompilation: true,
                selectPrecompiled: null,
                skipInlineForExpression: _ => false,
                enableTailRecursionOptimization: false,
                parseCache: null,
                precompiledLeaves: null,
                reportEnterPrecompiledLeaf: null,
                reportExitPrecompiledLeaf: null,
                optimizationParametersSerial: null,
                cacheFileStore: null,
                reportExpressionCompiled:
                (in expressionCompiled) =>
                compiled.Add(expressionCompiled));

        var exprA =
            Expression.BuiltinInst(
                nameof(BuiltinFunction.int_add),
                Expression.ListInst(
                    [
                    Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(1)),
                    Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(2))
                    ]));

        var exprB =
            Expression.BuiltinInst(
                nameof(BuiltinFunction.int_mul),
                Expression.ListInst(
                    [
                    Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(3)),
                    Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(4))
                    ]));

        vm.EvaluateExpression(exprA, PineValue.EmptyBlob)
            .IsOkOrNull().Should().Be(IntegerEncoding.EncodeSignedInteger(3));

        vm.EvaluateExpression(exprB, PineValue.EmptyBlob)
            .IsOkOrNull().Should().Be(IntegerEncoding.EncodeSignedInteger(12));

        // Re-evaluate exprA: it must NOT be reported again because its
        // compilation is already cached.
        vm.EvaluateExpression(exprA, PineValue.EmptyBlob)
            .IsOkOrNull().Should().Be(IntegerEncoding.EncodeSignedInteger(3));

        compiled.Select(item => item.Expression).Should().Equal([exprA, exprB]);

        // Different expressions must yield different hashes.
        compiled[0].ExpressionHashBase16.Should().NotBe(compiled[1].ExpressionHashBase16);
    }

    [Fact]
    public void Callback_fires_for_nested_expression_compiled_on_first_evaluation()
    {
        // The root expression is a ParseAndEval that, on evaluation, parses an
        // inner expression and dispatches to it. The VM must compile both the
        // root expression and the inner expression to IR — the latter on first
        // dispatch — and report each compilation exactly once.
        var compiled = new List<ExpressionCompiled>();

        var vm =
            Core.Runtime.IntermediateVM.PineVM.CreateCustom(
                evalCache: null,
                evaluationConfigDefault: VM.EvaluationConfig.RawCompiled,
                reportFunctionApplication: null,
                compilationEnvClasses: null,
                disableReductionInCompilation: true,
                disableDirectEvalForSimpleTemplate: true,
                selectPrecompiled: null,
                skipInlineForExpression: _ => false,
                enableTailRecursionOptimization: false,
                parseCache: null,
                precompiledLeaves: null,
                reportEnterPrecompiledLeaf: null,
                reportExitPrecompiledLeaf: null,
                optimizationParametersSerial: null,
                cacheFileStore: null,
                reportExpressionCompiled:
                (in expressionCompiled) =>
                compiled.Add(expressionCompiled));

        var nestedEnvironment = IntegerEncoding.EncodeSignedInteger(7);

        var rootExpression =
            new Expression.Eval(
                encoded:
                Expression.EnvironmentInstance,
                environment:
                Expression.LitralInst(nestedEnvironment));

        var result =
            vm.EvaluateExpression(
                rootExpression,
                ExpressionEncoding.EncodeExpressionAsValue(Expression.EnvironmentInstance));

        result.IsOkOrNull().Should().Be(nestedEnvironment);

        var compiledExpressions = compiled.Select(item => item.Expression).ToList();

        compiledExpressions.Should().Contain(
            rootExpression,
            "the root expression is compiled to IR on first evaluation");

        compiledExpressions.Should().Contain(
            Expression.EnvironmentInstance,
            "the inner expression dispatched via ParseAndEval is compiled to IR on its first invocation");

        // Each unique expression compiled exactly once: no duplicates.
        compiledExpressions.Distinct().Should().HaveCount(compiledExpressions.Count);
    }

    [Fact]
    public void Callback_is_not_invoked_when_no_callback_is_provided()
    {
        // Sanity check: a VM with no reportExpressionCompiled callback must
        // still evaluate correctly without throwing.
        var vm =
            Core.Runtime.IntermediateVM.PineVM.CreateCustom(
                evalCache: null,
                evaluationConfigDefault: VM.EvaluationConfig.RawCompiled,
                reportFunctionApplication: null,
                compilationEnvClasses: null,
                disableReductionInCompilation: true,
                selectPrecompiled: null,
                skipInlineForExpression: _ => false,
                enableTailRecursionOptimization: false,
                parseCache: null,
                precompiledLeaves: null,
                reportEnterPrecompiledLeaf: null,
                reportExitPrecompiledLeaf: null,
                optimizationParametersSerial: null,
                cacheFileStore: null);

        var expression =
            Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(11));

        vm.EvaluateExpression(expression, PineValue.EmptyBlob)
            .IsOkOrNull().Should().Be(IntegerEncoding.EncodeSignedInteger(11));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Shared_cache_reuses_compilation_across_VM_instances(bool useTypedCache)
    {
        var cache = new ConcurrentExpressionCompilationCache();
        var compilationCount = 0;

        Core.Runtime.IntermediateVM.PineVM CreateVm() =>
            Core.Runtime.IntermediateVM.PineVM.CreateCustom(
                evalCache: null,
                evaluationConfigDefault: VM.EvaluationConfig.RawCompiled,
                reportFunctionApplication: null,
                compilationEnvClasses: null,
                disableReductionInCompilation: true,
                selectPrecompiled: null,
                skipInlineForExpression: _ => false,
                enableTailRecursionOptimization: false,
                parseCache: null,
                precompiledLeaves: null,
                reportEnterPrecompiledLeaf: null,
                reportExitPrecompiledLeaf: null,
                optimizationParametersSerial: null,
                cacheFileStore: null,
                reportExpressionCompiled:
                (in _) =>
                compilationCount++,
                tryGetExpressionCompilation: useTypedCache ? null : cache.TryGet,
                getOrAddExpressionCompilation: useTypedCache ? null : cache.GetOrAdd,
                expressionCompilationCache: useTypedCache ? cache : null);

        var expression =
            Expression.BuiltinInst(
                nameof(BuiltinFunction.int_add),
                Expression.ListInst(
                    [
                    Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(5)),
                    Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(8))
                    ]));

        CreateVm().EvaluateExpression(expression, PineValue.EmptyBlob)
            .IsOkOrNull().Should().Be(IntegerEncoding.EncodeSignedInteger(13));

        CreateVm().EvaluateExpression(expression, PineValue.EmptyBlob)
            .IsOkOrNull().Should().Be(IntegerEncoding.EncodeSignedInteger(13));

        compilationCount.Should().Be(1);
    }

    [Fact]
    public void Shared_auxiliary_caches_survive_VM_replacement()
    {
        var sharedCaches = new PineVMSharedCaches();

        Core.Runtime.IntermediateVM.PineVM CreateVm() =>
            Core.Runtime.IntermediateVM.PineVM.CreateCustom(
                evalCache: null,
                evaluationConfigDefault: VM.EvaluationConfig.RawCompiled,
                reportFunctionApplication: null,
                compilationEnvClasses: null,
                disableReductionInCompilation: false,
                selectPrecompiled: null,
                skipInlineForExpression: _ => false,
                enableTailRecursionOptimization: false,
                parseCache: sharedCaches.ParsedExpressions,
                precompiledLeaves: null,
                reportEnterPrecompiledLeaf: null,
                reportExitPrecompiledLeaf: null,
                optimizationParametersSerial: null,
                cacheFileStore: null,
                expressionEncodingCache: sharedCaches.EncodedExpressions,
                reducedExpressionCache: sharedCaches.ReducedExpressions);

        var expression =
            Expression.BuiltinInst(
                nameof(BuiltinFunction.int_add),
                Expression.ListInst(
                    [
                    Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(21)),
                    Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(34))
                    ]));

        CreateVm().EvaluateExpression(expression, PineValue.EmptyBlob)
            .IsOkOrNull().Should().Be(IntegerEncoding.EncodeSignedInteger(55));

        var encodedExpressionCount = sharedCaches.EncodedExpressions.Count;
        var reducedExpressionCount = sharedCaches.ReducedExpressions.Count;

        encodedExpressionCount.Should().BeGreaterThan(0);
        reducedExpressionCount.Should().BeGreaterThan(0);

        CreateVm().EvaluateExpression(expression, PineValue.EmptyBlob)
            .IsOkOrNull().Should().Be(IntegerEncoding.EncodeSignedInteger(55));

        sharedCaches.EncodedExpressions.Count.Should().Be(encodedExpressionCount);
        sharedCaches.ReducedExpressions.Count.Should().Be(reducedExpressionCount);
    }
}

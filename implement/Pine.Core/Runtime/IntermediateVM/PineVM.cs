using Pine.Core.CodeAnalysis;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.Internal;
using Pine.Core.IO;
using Pine.Core.PineLanguage;
using Pine.Core.PineVM;
using Pine.Core.Runtime.InternalExpression;
using System;
using System.Collections.Concurrent;
using System.Collections.Frozen;
using System.Collections.Generic;
using System.Linq;
using System.Runtime.CompilerServices;

using Retained = Pine.Core.Runtime.InternalExpression.Expression;
using Expression = Pine.Core.PineLanguage.Expression;
using BuiltinFunction = Pine.Core.PineLanguage.BuiltinFunction;

using BuiltinFunctionSpecialized = Pine.Core.Internal.BuiltinFunctionSpecialized;

namespace Pine.Core.Runtime.IntermediateVM;

/// <summary>
/// Evaluates Pine expressions by compiling them to intermediate instructions and executing them with optional specialization, caching, and precompiled leaves.
/// </summary>
/// <remarks>
/// Default compilation caches support concurrent access. Caller-supplied caches and diagnostic callbacks
/// must also support concurrent access when sharing a VM across evaluations.
/// </remarks>
public partial class PineVM : ICancellablePineVM
{
    internal const int DefaultInlineCallRegionBudget = 8_192;

    private readonly IInvocationCacheAccess? _invocationCache;

    private readonly InvocationCacheConfiguration _invocationCacheConfiguration;

    private readonly EvaluationConfig? _evaluationConfigDefault;

    private readonly Action<EvaluationReport>? _reportFunctionApplication;

    private readonly ReportExecutedStackInstruction? _reportExecutedStackInstruction;

    private readonly ReportTailLoopIteration? _reportTailLoopIteration;

    private readonly ReportExpressionCompiled? _reportExpressionCompiled;

    private readonly ReportEvaluationEvent? _reportEvaluationEvent;

    internal ExpressionCompilationConfiguration CompilationConfiguration { get; }

    private readonly Func<ExpressionIdentity, PineValueInProcess, PineVMParseCache, Func<PrecompiledResult>?>?
        _selectPrecompiled =
        null;

    /// <summary>
    /// Caches parsed expressions so repeated decode-and-evaluate steps can reuse expression objects.
    /// </summary>
    public readonly PineVMParseCache ParseCache;

    private readonly PineVMExpressionEncodingCache _expressionEncodingCache;

    private readonly IReadOnlyDictionary<PineValue, PrecompiledLeaf>? _precompiledLeaves;

    private readonly IReadOnlyDictionary<PineValue, CancellablePrecompiledLeaf>? _cancellablePrecompiledLeaves;

    private readonly Action<PineValue, PineValueInProcess>? _reportEnterPrecompiledLeaf;

    private readonly Action<PineValue, PineValueInProcess, PineValueInProcess?>? _reportExitPrecompiledLeaf;

    private readonly IReadOnlyDictionary<Retained, ExpressionCompilation>? _expressionCompilationOverrides;

    private readonly ConcurrentExpressionCompilationCache _expressionCompilationCache;

    private readonly TryGetExpressionCompilation? _tryGetLegacyCompilation;

    private readonly GetOrAddExpressionCompilation? _getOrAddLegacyCompilation;

    private readonly IDictionary<(Retained, ReductionConfig), Retained> _reducedExpressionCache;

    private readonly bool _disableDirectContinueForSimpleEval;

    private readonly bool _disableDirectEvalForSimpleTemplate;

    private readonly bool _disableDirectInvocation;

    private readonly PineVMExpressionTemplatePlanCache _expressionTemplatePlanCache;

    private readonly PineVMWorkProfile? _workProfile;

    private readonly InternalExpressionCompilation.StaticDispatchCache _staticDispatchCache;

    private sealed class DeferredTemplateMaterializationAccounting
    {
        public ExpressionInterpreterCounters Counters { get; } = new();

        public long MaterializationCount { get; private set; }

        private readonly Action _reportMaterialization;

        public DeferredTemplateMaterializationAccounting()
        {
            _reportMaterialization = ReportMaterialization;
        }

        public void ReportMaterialization() => ++MaterializationCount;

        public PineValueInProcess CreateValue(
            ExpressionTemplatePlan plan,
            CollectedTemplateEnvironments environments) =>
            PineValueInProcess.CreateDeferredTemplateValue(
                plan,
                environments,
                collected => plan.Materialize(collected, Counters),
                _reportMaterialization);
    }

    /// <summary>
    /// Creates a PineVM with caller-supplied caches, precompiled leaves, optimization settings, and diagnostic callbacks.
    /// </summary>
    public static PineVM CreateCustom(
        IDictionary<EvalCacheEntryKey, PineValue>? evalCache,
        EvaluationConfig? evaluationConfigDefault,
        Action<EvaluationReport>? reportFunctionApplication,
        IReadOnlyDictionary<Retained, IReadOnlyList<PineValueClass>>? compilationEnvClasses,
        bool disableReductionInCompilation,
        Func<ExpressionIdentity, PineValueInProcess, PineVMParseCache, Func<PrecompiledResult>?>? selectPrecompiled,
        Func<ExpressionIdentity, bool>? skipInlineForExpression,
        bool enableTailRecursionOptimization,
        PineVMParseCache? parseCache,
        IReadOnlyDictionary<PineValue, PrecompiledLeaf>? precompiledLeaves,
        Action<PineValue, PineValueInProcess>? reportEnterPrecompiledLeaf,
        Action<PineValue, PineValueInProcess, PineValueInProcess?>? reportExitPrecompiledLeaf,
        OptimizationParametersSerial? optimizationParametersSerial,
        IFileStore? cacheFileStore,
        ReportExecutedStackInstruction? reportExecutedStackInstruction = null,
        IReadOnlyDictionary<Retained, ExpressionCompilation>? expressionCompilationOverrides = null,
        int pathMaxLowExclusive = ExpressionCompilation.DefaultPathMaxLowExclusive,
        int pathMaxHighInclusive = ExpressionCompilation.DefaultPathMaxHighInclusive,
        bool disableGenericApplicationChainConsolidation = false,
        bool disableDirectContinueForSimpleEval = false,
        bool disableDirectEvalForSimpleTemplate = false,
        ReportTailLoopIteration? reportTailLoopIteration = null,
        ReportExpressionCompiled? reportExpressionCompiled = null,
        IInvocationCacheAccess? invocationCache = null,
        InvocationCacheConfiguration? invocationCacheConfiguration = null,
        TryGetExpressionCompilation? tryGetExpressionCompilation = null,
        GetOrAddExpressionCompilation? getOrAddExpressionCompilation = null,
        PineVMExpressionEncodingCache? expressionEncodingCache = null,
        IDictionary<(Retained, ReductionConfig), Retained>? reducedExpressionCache = null,
        ReportEvaluationEvent? reportEvaluationEvent = null,
        bool disableDirectInvocation = false,
        PineVMWorkProfile? workProfile = null,
        ConcurrentExpressionCompilationCache? expressionCompilationCache = null) =>
        CreateCustom(
            new PineVMExpressionTemplatePlanCache(),
            evalCache,
            evaluationConfigDefault,
            reportFunctionApplication,
            compilationEnvClasses,
            disableReductionInCompilation,
            selectPrecompiled,
            skipInlineForExpression,
            enableTailRecursionOptimization,
            parseCache,
            precompiledLeaves,
            reportEnterPrecompiledLeaf,
            reportExitPrecompiledLeaf,
            optimizationParametersSerial,
            cacheFileStore,
            reportExecutedStackInstruction,
            expressionCompilationOverrides,
            pathMaxLowExclusive,
            pathMaxHighInclusive,
            disableGenericApplicationChainConsolidation,
            disableDirectContinueForSimpleEval,
            disableDirectEvalForSimpleTemplate,
            reportTailLoopIteration,
            reportExpressionCompiled,
            invocationCache,
            invocationCacheConfiguration,
            tryGetExpressionCompilation,
            getOrAddExpressionCompilation,
            expressionEncodingCache,
            reducedExpressionCache,
            reportEvaluationEvent,
            disableDirectInvocation,
            workProfile,
            expressionCompilationCache);

    /// <summary>Creates a VM with a retained template-plan cache and caller-selected compilation configuration.</summary>
    public static PineVM CreateCustom(
        PineVMExpressionTemplatePlanCache expressionTemplatePlanCache,
        IDictionary<EvalCacheEntryKey, PineValue>? evalCache,
        EvaluationConfig? evaluationConfigDefault,
        Action<EvaluationReport>? reportFunctionApplication,
        IReadOnlyDictionary<Retained, IReadOnlyList<PineValueClass>>? compilationEnvClasses,
        bool disableReductionInCompilation,
        Func<ExpressionIdentity, PineValueInProcess, PineVMParseCache, Func<PrecompiledResult>?>? selectPrecompiled,
        Func<ExpressionIdentity, bool>? skipInlineForExpression,
        bool enableTailRecursionOptimization,
        PineVMParseCache? parseCache,
        IReadOnlyDictionary<PineValue, PrecompiledLeaf>? precompiledLeaves,
        Action<PineValue, PineValueInProcess>? reportEnterPrecompiledLeaf,
        Action<PineValue, PineValueInProcess, PineValueInProcess?>? reportExitPrecompiledLeaf,
        OptimizationParametersSerial? optimizationParametersSerial,
        IFileStore? cacheFileStore,
        ReportExecutedStackInstruction? reportExecutedStackInstruction = null,
        IReadOnlyDictionary<Retained, ExpressionCompilation>? expressionCompilationOverrides = null,
        int pathMaxLowExclusive = ExpressionCompilation.DefaultPathMaxLowExclusive,
        int pathMaxHighInclusive = ExpressionCompilation.DefaultPathMaxHighInclusive,
        bool disableGenericApplicationChainConsolidation = false,
        bool disableDirectContinueForSimpleEval = false,
        bool disableDirectEvalForSimpleTemplate = false,
        ReportTailLoopIteration? reportTailLoopIteration = null,
        ReportExpressionCompiled? reportExpressionCompiled = null,
        IInvocationCacheAccess? invocationCache = null,
        InvocationCacheConfiguration? invocationCacheConfiguration = null,
        TryGetExpressionCompilation? tryGetExpressionCompilation = null,
        GetOrAddExpressionCompilation? getOrAddExpressionCompilation = null,
        PineVMExpressionEncodingCache? expressionEncodingCache = null,
        IDictionary<(Retained, ReductionConfig), Retained>? reducedExpressionCache = null,
        ReportEvaluationEvent? reportEvaluationEvent = null,
        bool disableDirectInvocation = false,
        PineVMWorkProfile? workProfile = null,
        ConcurrentExpressionCompilationCache? expressionCompilationCache = null,
        IReadOnlyDictionary<PineValue, CancellablePrecompiledLeaf>? cancellablePrecompiledLeaves = null) =>
        CreateCustom(
            expressionTemplatePlanCache,
            inlineCallRegionBudget: DefaultInlineCallRegionBudget,
            evalCache,
            evaluationConfigDefault,
            reportFunctionApplication,
            compilationEnvClasses,
            disableReductionInCompilation,
            selectPrecompiled,
            skipInlineForExpression,
            enableTailRecursionOptimization,
            parseCache,
            precompiledLeaves,
            reportEnterPrecompiledLeaf,
            reportExitPrecompiledLeaf,
            optimizationParametersSerial,
            cacheFileStore,
            reportExecutedStackInstruction,
            expressionCompilationOverrides,
            pathMaxLowExclusive,
            pathMaxHighInclusive,
            disableGenericApplicationChainConsolidation,
            disableDirectContinueForSimpleEval,
            disableDirectEvalForSimpleTemplate,
            reportTailLoopIteration,
            reportExpressionCompiled,
            invocationCache,
            invocationCacheConfiguration,
            tryGetExpressionCompilation,
            getOrAddExpressionCompilation,
            expressionEncodingCache,
            reducedExpressionCache,
            reportEvaluationEvent,
            disableDirectInvocation,
            workProfile,
            expressionCompilationCache,
            cancellablePrecompiledLeaves);

    /// <summary>
    /// Creates a VM that can close statically resolved call regions on demand, within the given instruction budget.
    /// Zero disables region inlining. A custom skip-inlining predicate must return stable decisions for the VM's lifetime.
    /// </summary>
    public static PineVM CreateCustom(
        PineVMExpressionTemplatePlanCache expressionTemplatePlanCache,
        int inlineCallRegionBudget,
        IDictionary<EvalCacheEntryKey, PineValue>? evalCache,
        EvaluationConfig? evaluationConfigDefault,
        Action<EvaluationReport>? reportFunctionApplication,
        IReadOnlyDictionary<Retained, IReadOnlyList<PineValueClass>>? compilationEnvClasses,
        bool disableReductionInCompilation,
        Func<ExpressionIdentity, PineValueInProcess, PineVMParseCache, Func<PrecompiledResult>?>? selectPrecompiled,
        Func<ExpressionIdentity, bool>? skipInlineForExpression,
        bool enableTailRecursionOptimization,
        PineVMParseCache? parseCache,
        IReadOnlyDictionary<PineValue, PrecompiledLeaf>? precompiledLeaves,
        Action<PineValue, PineValueInProcess>? reportEnterPrecompiledLeaf,
        Action<PineValue, PineValueInProcess, PineValueInProcess?>? reportExitPrecompiledLeaf,
        OptimizationParametersSerial? optimizationParametersSerial,
        IFileStore? cacheFileStore,
        ReportExecutedStackInstruction? reportExecutedStackInstruction = null,
        IReadOnlyDictionary<Retained, ExpressionCompilation>? expressionCompilationOverrides = null,
        int pathMaxLowExclusive = ExpressionCompilation.DefaultPathMaxLowExclusive,
        int pathMaxHighInclusive = ExpressionCompilation.DefaultPathMaxHighInclusive,
        bool disableGenericApplicationChainConsolidation = false,
        bool disableDirectContinueForSimpleEval = false,
        bool disableDirectEvalForSimpleTemplate = false,
        ReportTailLoopIteration? reportTailLoopIteration = null,
        ReportExpressionCompiled? reportExpressionCompiled = null,
        IInvocationCacheAccess? invocationCache = null,
        InvocationCacheConfiguration? invocationCacheConfiguration = null,
        TryGetExpressionCompilation? tryGetExpressionCompilation = null,
        GetOrAddExpressionCompilation? getOrAddExpressionCompilation = null,
        PineVMExpressionEncodingCache? expressionEncodingCache = null,
        IDictionary<(Retained, ReductionConfig), Retained>? reducedExpressionCache = null,
        ReportEvaluationEvent? reportEvaluationEvent = null,
        bool disableDirectInvocation = false,
        PineVMWorkProfile? workProfile = null,
        ConcurrentExpressionCompilationCache? expressionCompilationCache = null,
        IReadOnlyDictionary<PineValue, CancellablePrecompiledLeaf>? cancellablePrecompiledLeaves = null)
    {
        ArgumentNullException.ThrowIfNull(expressionTemplatePlanCache);
        ArgumentOutOfRangeException.ThrowIfNegative(inlineCallRegionBudget);

        if (expressionCompilationCache is not null &&
            (tryGetExpressionCompilation is not null || getOrAddExpressionCompilation is not null))
        {
            throw new ArgumentException(
                "Configure either expressionCompilationCache or the expression-compilation cache delegates, not both.");
        }

        if ((tryGetExpressionCompilation is null) != (getOrAddExpressionCompilation is null))
        {
            throw new ArgumentException(
                "Configure both expression-compilation cache delegates or neither.");
        }

        return
            new PineVM(
                expressionTemplatePlanCache: expressionTemplatePlanCache,
                evalCache: evalCache,
                evaluationConfigDefault: evaluationConfigDefault,
                reportFunctionApplication: reportFunctionApplication,
                compilationEnvClasses: compilationEnvClasses,
                disableReductionInCompilation: disableReductionInCompilation,
                selectPrecompiled: selectPrecompiled,
                skipInlineForExpression: skipInlineForExpression,
                enableTailRecursionOptimization: enableTailRecursionOptimization,
                parseCache: parseCache,
                precompiledLeaves: precompiledLeaves,
                reportEnterPrecompiledLeaf: reportEnterPrecompiledLeaf,
                reportExitPrecompiledLeaf: reportExitPrecompiledLeaf,
                optimizationParametersSerial: optimizationParametersSerial,
                cacheFileStore: cacheFileStore,
                reportExecutedStackInstruction: reportExecutedStackInstruction,
                expressionCompilationOverrides: expressionCompilationOverrides,
                pathMaxLowExclusive: pathMaxLowExclusive,
                pathMaxHighInclusive: pathMaxHighInclusive,
                disableGenericApplicationChainConsolidation: disableGenericApplicationChainConsolidation,
                disableDirectInvocation: disableDirectInvocation,
                disableDirectContinueForSimpleEval: disableDirectContinueForSimpleEval,
                disableDirectEvalForSimpleTemplate: disableDirectEvalForSimpleTemplate,
                reportTailLoopIteration: reportTailLoopIteration,
                reportExpressionCompiled: reportExpressionCompiled,
                invocationCache: invocationCache,
                invocationCacheConfiguration: invocationCacheConfiguration,
                tryGetExpressionCompilation: tryGetExpressionCompilation,
                getOrAddExpressionCompilation: getOrAddExpressionCompilation,
                expressionEncodingCache:
                expressionEncodingCache ??
                new PineVMExpressionEncodingCache(),
                reportEvaluationEvent: reportEvaluationEvent,
                workProfile: workProfile,
                expressionCompilationCache: expressionCompilationCache ?? new ConcurrentExpressionCompilationCache(),
                inlineCallRegionBudget: inlineCallRegionBudget,
                reducedExpressionCache:
                reducedExpressionCache,
                cancellablePrecompiledLeaves: cancellablePrecompiledLeaves);

    }

    private PineVM(
        PineVMExpressionTemplatePlanCache expressionTemplatePlanCache,
        IDictionary<EvalCacheEntryKey, PineValue>? evalCache,
        EvaluationConfig? evaluationConfigDefault,
        Action<EvaluationReport>? reportFunctionApplication,
        IReadOnlyDictionary<Retained, IReadOnlyList<PineValueClass>>? compilationEnvClasses,
        bool disableReductionInCompilation,
        Func<ExpressionIdentity, PineValueInProcess, PineVMParseCache, Func<PrecompiledResult>?>? selectPrecompiled,
        Func<ExpressionIdentity, bool>? skipInlineForExpression,
        bool enableTailRecursionOptimization,
        PineVMParseCache? parseCache,
        IReadOnlyDictionary<PineValue, PrecompiledLeaf>? precompiledLeaves,
        Action<PineValue, PineValueInProcess>? reportEnterPrecompiledLeaf,
        Action<PineValue, PineValueInProcess, PineValueInProcess?>? reportExitPrecompiledLeaf,
        OptimizationParametersSerial? optimizationParametersSerial,
        IFileStore? cacheFileStore,
        ReportExecutedStackInstruction? reportExecutedStackInstruction,
        IReadOnlyDictionary<Retained, ExpressionCompilation>? expressionCompilationOverrides,
        TryGetExpressionCompilation? tryGetExpressionCompilation,
        GetOrAddExpressionCompilation? getOrAddExpressionCompilation,
        PineVMExpressionEncodingCache expressionEncodingCache,
        IDictionary<(Retained, ReductionConfig), Retained>? reducedExpressionCache,
        ConcurrentExpressionCompilationCache expressionCompilationCache,
        int inlineCallRegionBudget,
        int pathMaxLowExclusive = ExpressionCompilation.DefaultPathMaxLowExclusive,
        int pathMaxHighInclusive = ExpressionCompilation.DefaultPathMaxHighInclusive,
        bool disableGenericApplicationChainConsolidation = false,
        bool disableDirectContinueForSimpleEval = false,
        bool disableDirectEvalForSimpleTemplate = false,
        ReportTailLoopIteration? reportTailLoopIteration = null,
        ReportExpressionCompiled? reportExpressionCompiled = null,
        IInvocationCacheAccess? invocationCache = null,
        InvocationCacheConfiguration? invocationCacheConfiguration = null,
        ReportEvaluationEvent? reportEvaluationEvent = null,
        bool disableDirectInvocation = false,
        PineVMWorkProfile? workProfile = null,
        IReadOnlyDictionary<PineValue, CancellablePrecompiledLeaf>? cancellablePrecompiledLeaves = null)
    {
        _expressionTemplatePlanCache = expressionTemplatePlanCache;

        _expressionCompilationCache = expressionCompilationCache;
        _tryGetLegacyCompilation = tryGetExpressionCompilation;
        _getOrAddLegacyCompilation = getOrAddExpressionCompilation;

        _precompiledLeaves = precompiledLeaves?.ToFrozenDictionary();
        _cancellablePrecompiledLeaves = cancellablePrecompiledLeaves?.ToFrozenDictionary();
        _expressionCompilationOverrides = expressionCompilationOverrides?.ToFrozenDictionary();
        _invocationCacheConfiguration = invocationCacheConfiguration ?? InvocationCacheConfiguration.Default;

        var configuration =
            new ExpressionCompilationConfiguration(
                new(
                    disableReductionInCompilation,
                    enableTailRecursionOptimization,
                    pathMaxLowExclusive,
                    pathMaxHighInclusive,
                    disableGenericApplicationChainConsolidation,
                    !disableDirectInvocation && selectPrecompiled is null,
                    inlineCallRegionBudget),
                compilationEnvClasses,
                _expressionCompilationOverrides?.Keys,
                (_precompiledLeaves?.Keys ?? []).Concat(_cancellablePrecompiledLeaves?.Keys ?? []),
                skipInlineForExpression,
                inlineCallRegionBudget > 0
                ?
                (_precompiledLeaves ?? FrozenDictionary<PineValue, PrecompiledLeaf>.Empty)
                .Where(pair => !Core.IntermediateVM.SetupVM.IsDefaultPrecompiledLeaf(pair.Key, pair.Value))
                .Select(pair => pair.Key)
                .Concat(_cancellablePrecompiledLeaves?.Keys ?? [])
                :
                null,
                _invocationCacheConfiguration.AlwaysCacheExpressions);

        (CompilationConfiguration, _staticDispatchCache) = expressionCompilationCache.GetPartition(configuration);

        _workProfile = workProfile;

        if (evalCache is not null && invocationCache is not null)
        {
            throw new ArgumentException(
                "Configure either evalCache or invocationCache, not both.");
        }

        var memoryInvocationCache =
            invocationCache
            ??
            (evalCache is null
            ?
            null
            :
            new InvocationCacheAccessFromDictionary(evalCache));

        _invocationCache =
            cacheFileStore is null || optimizationParametersSerial is null
            ?
            memoryInvocationCache
            :
            new PersistentInvocationCacheAccess(
                memoryInvocationCache,
                cacheFileStore,
                optimizationParametersSerial);

        _evaluationConfigDefault = evaluationConfigDefault;

        _reportFunctionApplication = reportFunctionApplication;

        _reportExecutedStackInstruction = reportExecutedStackInstruction;

        _reportTailLoopIteration = reportTailLoopIteration;

        _reportExpressionCompiled = reportExpressionCompiled;
        _reportEvaluationEvent = reportEvaluationEvent;

        _selectPrecompiled = selectPrecompiled;

        _expressionEncodingCache = expressionEncodingCache;

        ParseCache =
            parseCache
            ??
            new PineVMParseCache();

        _reportEnterPrecompiledLeaf = reportEnterPrecompiledLeaf;
        _reportExitPrecompiledLeaf = reportExitPrecompiledLeaf;

        _reducedExpressionCache =
            reducedExpressionCache ?? new ConcurrentDictionary<(Retained, ReductionConfig), Retained>();

        _disableDirectContinueForSimpleEval = disableDirectContinueForSimpleEval;
        _disableDirectEvalForSimpleTemplate = disableDirectEvalForSimpleTemplate;
        _disableDirectInvocation = disableDirectInvocation;
    }

    /// <inheritdoc/>
    public Result<string, PineValue> EvaluateExpression(
        Expression expression,
        PineValue environment) =>
        EvaluateExpression(expression, environment, cancellationToken: default);

    /// <inheritdoc/>
    public Result<string, PineValue> EvaluateExpression(
        Expression expression,
        PineValue environment,
        System.Threading.CancellationToken cancellationToken) =>
        EvaluateExpression(expression, environment, reportMalformedExpression: null, cancellationToken);

    /// <summary>
    /// Evaluates with optional notification on entry to each branch containing malformed syntax.
    /// </summary>
    public Result<string, PineValue> EvaluateExpression(
        Expression expression,
        PineValue environment,
        ReportMalformedExpression? reportMalformedExpression,
        System.Threading.CancellationToken cancellationToken = default)
    {
        using var workScope =
            PineVMWorkProfile.EnterEvaluation(_workProfile, cancellationToken, _expressionTemplatePlanCache);

        var evalReportResult =
            EvaluateExpressionOnCustomStack(
                expression,
                environment,
                config:
                _evaluationConfigDefault ??
                EvaluationConfig.Default,
                cancellationToken,
                reportMalformedExpression);

        if (evalReportResult.IsErrOrNull() is { } err)
        {
            if (err.Reason is EvaluationErrorReason.CancellationRequested)
            {
                throw new OperationCanceledException(cancellationToken);
            }

            return EvaluationError.RenderDisplayString(err);
        }

        if (evalReportResult.IsOkOrNull() is not { } evalReport)
        {
            throw new NotImplementedException(
                "Unexpected result type: " + evalReportResult.GetType().FullName);
        }

        using var returnCause = _workProfile?.WithCause(PineVMWorkProfile.MaterializationCause.RootReturn);
        return evalReport.ReturnValue.Evaluate();
    }

    static StackFrame BuildInternalStackFrame(
        PineValue? expressionValue,
        ExpressionIdentity identity,
        StackFrameInstructions instructions,
        StackFrameInput stackFrameInput,
        StackFrameProfilingBaseline profilingBaseline)
    {
        var storageCount = instructions.SlotCount;

        var storage =
            storageCount is 0 ? [] : new PineValueInProcess[storageCount];

        if (stackFrameInput.Arguments.Count > instructions.LocalSlotCount)
            throw new InvalidOperationException("More arguments than local slots.");

        for (var i = 0; i < stackFrameInput.Arguments.Count; ++i)
        {
            storage[i] = stackFrameInput.Arguments[i];
        }

        return
            new StackFrame(
                expressionValue,
                identity,
                instructions,
                inputValues: stackFrameInput,
                slots: storage,
                profilingBaseline: profilingBaseline,
                specialization: null);
    }

    private ExpressionCompilationCacheKey CompilationKey(Retained expression) =>
        _expressionCompilationOverrides?.GetValueOrDefault(expression) is { } overrideCompilation
        ?
        new(expression, configuration: null, overrideCompilation)
        :
        new(expression, CompilationConfiguration);

    private bool TryGetExpressionEntry(ExpressionCompilationCacheKey key, out ExpressionCompilationCacheEntry entry) =>
        _expressionCompilationCache.TryGet(key, out entry) ||
        (_tryGetLegacyCompilation?.Invoke(key.Expression, out entry) is true && entry.CacheKey is { } stored &&
        stored.Equals(key));

    private ExpressionCompilationCacheEntry GetExpressionEntry(Retained rootExpression)
    {
        var key = CompilationKey(rootExpression);

        return TryGetExpressionEntry(key, out var cachedCompilation) ? cachedCompilation : CompileMissingEntry(key);
    }

    private ExpressionCompilationCacheEntry CompileMissingEntry(ExpressionCompilationCacheKey key)
    {
        ExpressionCompilationCacheEntry Compile()
        {
            var compilation = ExpressionEntryLessCache(key);

            if (_reportExpressionCompiled is { } reportExpressionCompiled)
            {
                var compiledNotification = new ExpressionCompiled(compilation.Identity, compilation.Compilation);
                reportExpressionCompiled(in compiledNotification);
            }

            return compilation;
        }

        return
            _expressionCompilationCache.GetOrAdd(
                key,
                () =>
                {
                    // Expression-only callbacks may be backed by another VM's cache. Never trust an
                    // entry they return unless we can verify its compilation inputs.
                    var legacy = _getOrAddLegacyCompilation?.Invoke(key.Expression, Compile);
                    return legacy is { CacheKey: { } legacyKey } && legacyKey.Equals(key) ? legacy.Value : Compile();
                });
    }

    private ExpressionCompilationCacheEntry ExpressionEntryLessCache(ExpressionCompilationCacheKey key)
    {
        var rootExpression = key.Expression;

        var compilation =
            key.Override ??
            CreateStaticDispatchCompilation(
                rootExpression,
                CompilationConfiguration.EnvironmentClasses.GetValueOrDefault(rootExpression) ?? [])
            .CompileExpression();

        return new(compilation, _expressionEncodingCache.GetIdentity(rootExpression)) { CacheKey = key };
    }

    private InternalExpressionCompilation.StaticDispatchCompilation CreateStaticDispatchCompilation(
        Retained rootExpression,
        IReadOnlyList<PineValueClass> specializations)
    {
        var configuration = CompilationConfiguration;
        var options = configuration.CompilerOptions;
        var compilationEnvClasses = configuration.EnvironmentClasses;
        var overrideTargets = configuration.OverrideTargets;
        var parseCache = ParseCache;
        var encodings = _expressionEncodingCache;
        var reducedExpressionCache = _reducedExpressionCache;

        bool SkipInlining(Retained expr, PineValueClass? envConstraintId)
        {
            if (configuration.SkipInlining?.Invoke(encodings.GetIdentity(expr)) is true ||
                (configuration.AlwaysCacheExpressions.Count > 0 &&
                configuration.AlwaysCacheExpressions.Contains(encodings.GetIdentity(expr).EncodedValue)) ||
                overrideTargets.Contains(expr))
            {
                return true;
            }

            if (envConstraintId is null && compilationEnvClasses.ContainsKey(expr))
            {
                return true;
            }

            return false;
        }

        return
            new InternalExpressionCompilation.StaticDispatchCompilation(
                rootExpression,
                specializations,
                parseCache: parseCache,
                disableReduction: options.DisableReduction,
                skipInlining:
                configuration.SkipInlining is null && overrideTargets.Count == 0 &&
                compilationEnvClasses.Count == 0 && configuration.AlwaysCacheExpressions.Count == 0
                ?
                static (_, _) => false
                :
                SkipInlining,
                enableTailRecursionOptimization: options.EnableTailRecursionOptimization,
                reducedExpressionCache: reducedExpressionCache,
                pathMaxLowExclusive: options.PathMaxLowExclusive,
                pathMaxHighInclusive: options.PathMaxHighInclusive,
                disableGenericApplicationChainConsolidation: options.DisableGenericApplicationChainConsolidation,
                enableDirectInvocation: options.EnableDirectInvocation,
                skipDirectInvocation:
                expressionValue =>
                configuration.NativeLeafTargets.Contains(expressionValue) ||
                (overrideTargets.Count > 0 &&
                parseCache.ParseInternalExpression(expressionValue).IsOkOrNull() is { } overridden &&
                overrideTargets.Contains(overridden)),
                compilationEnvClasses: compilationEnvClasses,
                sharedCache: _staticDispatchCache,
                enableVmScanFusion: true,
                trySpecializedCallRegion:
                options.InlineCallRegionBudget > 0 && options.EnableDirectInvocation &&
                options.EnableTailRecursionOptimization && !options.DisableReduction
                ?
                (target, constraint) =>
                TryCompileCallRegion(target, constraint, configuration, parseCache, encodings, reducedExpressionCache)
                :
                null);
    }

    private static InternalExpressionCompilation.StaticFunction? TryCompileCallRegion(
        Retained expression,
        PineValueClass constraint,
        ExpressionCompilationConfiguration configuration,
        PineVMParseCache parseCache,
        PineVMExpressionEncodingCache encodings,
        IDictionary<(Retained, ReductionConfig), Retained> reducedExpressionCache)
    {
        // Small recursive helpers generally already lower to local loops in the ordinary path.
        // Speculative compilation is reserved for bodies with enough calls to amortize it.
        if (expression.EvalCount < 12 ||
            !ClosureReferencesCode(constraint, encodings.GetIdentity(expression).EncodedValue))
        {
            return null;
        }

        var options = configuration.CompilerOptions;

        var dispatch =
            new InternalExpressionCompilation.StaticDispatchCompilation(
                expression,
                [constraint],
                parseCache,
                disableReduction: false,
                enableTailRecursionOptimization: true,
                skipInlining: static (_, _) => true,
                reducedExpressionCache: reducedExpressionCache,
                pathMaxLowExclusive: options.PathMaxLowExclusive,
                pathMaxHighInclusive: options.PathMaxHighInclusive,
                disableGenericApplicationChainConsolidation: options.DisableGenericApplicationChainConsolidation,
                enableDirectInvocation: true,
                skipDirectInvocation:
                encoded =>
                configuration.ProtectedNativeLeafTargets.Contains(encoded) ||
                configuration.AlwaysCacheExpressions.Contains(encoded) ||
                (configuration.OverrideTargets.Count != 0 &&
                parseCache.ParseInternalExpression(encoded).IsOkOrNull() is { } parsed &&
                configuration.OverrideTargets.Contains(parsed)),
                compilationEnvClasses: configuration.EnvironmentClasses,
                requireStaticClosure: true,
                enableVmScanFusion: true,
                inlineCallRegionBudget: options.InlineCallRegionBudget);

        var candidate = dispatch.GetFunction(expression, constraint);

        if (candidate.TryCreateClosedGraph?.Invoke(true) is not { } graph)
            return null;

        var parameters = candidate.Parameters;
        var returns = candidate.Returns;

        return
            new(
                candidate.PreparedExpression,
                parameters,
                returns,
                () => graph,
                new(() => graph.LowerToFrame(parameters, constraint, returns)));
    }

    private static bool ClosureReferencesCode(PineValueClass constraint, PineValue code)
    {
        foreach (var item in constraint.ParsedItems)
        {
            if (item.Value.Equals(code))
                return true;

            if (item.Value is PineValue.ListValue table)
            {
                foreach (var entry in table.Items.Span)
                {
                    if (entry.Equals(code))
                        return true;
                }
            }
        }

        return false;
    }

    private static Lazy<StackFrameInstructions?> PrepareTemplateCompilation(
        ExpressionTemplatePlan.Fixed plan,
        InternalExpressionCompilation.StaticDispatchCompilation compilation) =>
        new(() => compilation.CompileTemplate(plan));

    /// <summary>
    /// Configuration controlling evaluation limits in the intermediate VM.
    /// </summary>
    /// <param name="InvocationCountLimit">
    /// Maximum number of invocations (both parse-and-eval and direct stack-frame invocations) allowed
    /// before the evaluation returns an error. When <c>null</c>, no invocation limit is enforced.
    /// </param>
    /// <param name="LoopIterationCountLimit">
    /// Maximum number of loop iterations (including backward jumps and internal traversal steps)
    /// allowed before the evaluation returns an error.
    /// When <c>null</c>, no loop iteration limit is enforced.
    /// </param>
    /// <param name="StackDepthLimit">
    /// Maximum number of stack frames allowed on the evaluation stack before the evaluation returns an error.
    /// When <c>null</c>, no stack depth limit is enforced.
    /// </param>
    public record EvaluationConfig(
        int? InvocationCountLimit,
        int? LoopIterationCountLimit,
        int? StackDepthLimit)
    {
        /// <summary>Forces the root return value before taking final counters; otherwise preserves lazy results.</summary>
        public bool MaterializeResult { get; init; }

        /// <summary>
        /// Interpret a bounded prefix of a cold literal Eval before handing calls to
        /// the ordinary dispatcher. Intended for workloads with one-shot entry points.
        /// </summary>
        public bool InterpretColdLiteralCalls { get; init; }

        /// <summary>
        /// Bounded defaults used by <see cref="EvaluateExpression(Expression, PineValue)"/>
        /// when the VM was not constructed with a custom default configuration.
        /// </summary>
        public static EvaluationConfig Default { get; } =
            new(
                InvocationCountLimit: 10_000_000,
                LoopIterationCountLimit: 10_000_000,
                StackDepthLimit: 100_000);

        /// <summary>
        /// A configuration that disables every quota.
        /// </summary>
        public static EvaluationConfig Unbounded { get; } =
            new(
                InvocationCountLimit: null,
                LoopIterationCountLimit: null,
                StackDepthLimit: null);
    }

    /// <summary>
    /// Evaluates an expression using the intermediate VM stack-frame machinery.
    /// </summary>
    public Result<EvaluationError, EvaluationReport> EvaluateExpressionOnCustomStack(
        Expression rootExpression,
        PineValue rootEnvironment,
        EvaluationConfig config,
        ReportEnteredStackFrame? reportEnteredStackFrame = null,
        ReportMalformedExpression? reportMalformedExpression = null) =>
        EvaluateExpressionOnCustomStack(
            rootExpression,
            rootEnvironment,
            config,
            reportEnteredStackFrame,
            cancellationToken: default,
            reportMalformedExpression);

    /// <summary>
    /// Evaluates an expression with cooperative cancellation.
    /// </summary>
    public Result<EvaluationError, EvaluationReport> EvaluateExpressionOnCustomStack(
        Expression rootExpression,
        PineValue rootEnvironment,
        EvaluationConfig config,
        System.Threading.CancellationToken cancellationToken,
        ReportMalformedExpression? reportMalformedExpression = null) =>
        EvaluateExpressionOnCustomStack(
            rootExpression,
            rootEnvironment,
            config,
            reportEnteredStackFrame: null,
            cancellationToken,
            reportMalformedExpression);

    /// <summary>
    /// Evaluates an expression with per-frame reporting and cooperative cancellation.
    /// </summary>
    public Result<EvaluationError, EvaluationReport> EvaluateExpressionOnCustomStack(
        Expression rootExpression,
        PineValue rootEnvironment,
        EvaluationConfig config,
        ReportEnteredStackFrame? reportEnteredStackFrame,
        System.Threading.CancellationToken cancellationToken,
        ReportMalformedExpression? reportMalformedExpression = null) =>
        EvaluateInternalExpressionOnCustomStack(
            rootExpression,
            rootEnvironment,
            config,
            reportEnteredStackFrame,
            cancellationToken,
            reportMalformedExpression);

    private Result<EvaluationError, EvaluationReport> EvaluateInternalExpressionOnCustomStack(
        Expression canonicalRootExpression,
        PineValue rootEnvironment,
        EvaluationConfig config,
        ReportEnteredStackFrame? reportEnteredStackFrame,
        System.Threading.CancellationToken cancellationToken,
        ReportMalformedExpression? reportMalformedExpression)
    {
        using var workScope =
            PineVMWorkProfile.EnterEvaluation(_workProfile, cancellationToken, _expressionTemplatePlanCache);

        _workProfile?.Checkpoint(force: true);

        long instructionCount = 0;
        long physicalDispatchCount = 0;
        long slotCopyCount = 0;
        long frameCount = 0;
        long frameSlotCount = 0;
        long logicalFrameSlotCount = 0;
        long argumentSlotCount = 0;
        long physicalListBuildCount = 0;
        long reifiedListBuildCount = 0;
        long mergeCheckCount = 0;
        long mergeReuseCount = 0;
        long listReuseCheckCount = 0;
        long listReuseCount = 0;
        long invocationCount = 0;
        long loopIterationCount = 0;
        long evalCount = 0;
        long buildListCount = 0;
        long buildListItemCount = 0;
        var planParsingCounters = new ExpressionInterpreterCounters();
        var materializationAccounting = new DeferredTemplateMaterializationAccounting();

        using var materializationScope =
            PineValueInProcess.UseTemplateMaterializationReporter(materializationAccounting.ReportMaterialization);

        long stackFrameCount = 0;
        long stackFrameReplaceCount = 0;
        long lastCacheEntryInstructionCount = 0;
        long lastCacheEntryEvalCount = 0;
        long tailLoopIterationCount = 0;
        long expressionTemplatePlanParseCount = 0;
        Action? reportPlanParse = null;
        long deferredTemplateValueAllocationCount = 0;
        long templateDirectInvocationCount = 0;
        long templateConsolidatedEvalCount = 0;

        EvalWorkCountersByOrigin CurrentCountersByOrigin() =>
            new(
                VirtualMachine: CurrentVmCounters(),
                CachedWorkCounters:
                new(
                    ExpressionTemplatePlanParseCount: expressionTemplatePlanParseCount,
                    ExpressionTemplatePlanParsing: planParsingCounters.Snapshot()),
                DeferredTemplateValueMaterialization:
                materializationAccounting.Counters.Snapshot() with
                {
                    DeferredTemplateValueMaterializationCount = materializationAccounting.MaterializationCount
                });

        EvalWorkCounters CurrentCounters() => CurrentCountersByOrigin().Total;

        StackFrameProfilingBaseline FrameBaseline() =>
            _reportFunctionApplication is null
            ?
            StackFrameProfilingBaseline.ForAdmission(instructionCount, stackFrameCount)
            :
            new(CurrentCountersByOrigin(), evalCount, stackFrameCount);

        EvalWorkCounters CurrentVmCounters() =>
            new(
                InstructionCount: instructionCount,
                InvocationCount: invocationCount,
                BuildListCount: buildListCount,
                BuildListItemCount: buildListItemCount,
                LoopIterationCount: loopIterationCount,
                DeferredTemplateValueAllocationCount: deferredTemplateValueAllocationCount,
                TemplateDirectInvocationCount: templateDirectInvocationCount,
                TemplateConsolidatedEvalCount: templateConsolidatedEvalCount,
                PhysicalDispatchCount: physicalDispatchCount,
                SlotCopyCount: slotCopyCount,
                FrameCount: frameCount,
                FrameSlotCount: frameSlotCount,
                LogicalFrameSlotCount: logicalFrameSlotCount,
                ArgumentSlotCount: argumentSlotCount,
                PhysicalListBuildCount: physicalListBuildCount,
                ReifiedListBuildCount: reifiedListBuildCount,
                MergeCheckCount: mergeCheckCount,
                MergeReuseCount: mergeReuseCount,
                ListReuseCheckCount: listReuseCheckCount,
                ListReuseCount: listReuseCount);

        EvaluationError BuildEvaluationError(EvaluationErrorReason reason)
        {
            ReportStopped(reason);

            return
                new(
                    Reason: reason,
                    StackTrace: CompileEvaluationErrorStackTrace(100),
                    Counters: CurrentCounters())
                {
                    CountersByOrigin = CurrentCountersByOrigin()
                };
        }

        EvaluationError? CheckCancellation() =>
            cancellationToken.IsCancellationRequested
            ?
            BuildEvaluationError(new EvaluationErrorReason.CancellationRequested())
            :
            null;

        EvaluationError? EnforceInvocationCountLimit()
        {
            if (config.InvocationCountLimit is { } limit && invocationCount > limit)
            {
                return
                    BuildEvaluationError(
                        new EvaluationErrorReason.QuotaExhausted(
                            EvaluationQuotaKind.InvocationCount,
                            limit));
            }

            return null;
        }

        EvaluationError? EnforceLoopIterationCountLimit()
        {
            if (config.LoopIterationCountLimit is { } limit && loopIterationCount > limit)
            {
                return
                    BuildEvaluationError(
                        new EvaluationErrorReason.QuotaExhausted(
                            EvaluationQuotaKind.LoopIterationCount,
                            limit));
            }

            return null;
        }

        EvaluationError? EnforceCountLimits() =>
            EnforceInvocationCountLimit() ?? EnforceLoopIterationCountLimit();

        EvaluationError? IncrementInvocationCountAndEnforceLimits()
        {
            if (CheckCancellation() is { } cancellationError)
            {
                return cancellationError;
            }

            ++invocationCount;

            return EnforceInvocationCountLimit();
        }

        void CountLoopIteration(StackFrame frame)
        {
            loopIterationCount++;
            frame.LoopIterationCount++;
        }

        EvaluationError? IncrementLoopIterationCountAndEnforceLimits(StackFrame frame, StackFrameInput frameInput)
        {
            CountLoopIteration(frame);
            FireEvaluationEvent(EvaluationEventKind.BackwardJump, frame);
            FireTailLoopIteration(TailLoopIterationKind.BackwardJump, frame.Identity, frameInput);

            return EnforceLoopIterationCountLimit();
        }

        var stack = new Stack<StackFrame>();

        IEnumerable<EvaluationStackTraceFrame> EnumerateLiveStack()
        {
            foreach (var frame in stack)
            {
                yield return new EvaluationStackTraceFrame(
                    frame.Identity, frame.InputValues, frame.Instructions, frame.InstructionPointer,
                    () => frame.LocalsValues.ToArray(),
                    frame.InstructionCount, frame.LoopIterationCount, frame.FrameIndex);
            }
        }

        Func<EvalWorkCounters>? loadEventCounters =
            _reportEvaluationEvent is null ? null : CurrentCounters;

        Func<EvalWorkCountersByOrigin>? loadEventOrigins =
            _reportEvaluationEvent is null ? null : CurrentCountersByOrigin;

        Func<IEnumerable<EvaluationStackTraceFrame>>? loadEventStack =
            _reportEvaluationEvent is null ? null : EnumerateLiveStack;

        void FireEvaluationEvent(EvaluationEventKind kind, StackFrame frame, EvaluationErrorReason? reason = null)
        {
            if (_reportEvaluationEvent is not { } report)
                return;

            var evaluationEvent =
                new EvaluationEvent(
                    kind,
                    frame.FrameIndex,
                    frame.Identity,
                    frame.InstructionPointer,
                    stack.Count,
                    frame.InstructionCount,
                    frame.LoopIterationCount,
                    loadEventCounters!,
                    loadEventStack!,
                    reason,
                    frame.Instructions,
                    loadEventOrigins);

            report(in evaluationEvent);
        }

        void ReportStopped(EvaluationErrorReason reason)
        {
            if (stack.TryPeek(out var frame))
                FireEvaluationEvent(EvaluationEventKind.EvaluationStopped, frame, reason);
        }

        if (CheckCancellation() is { } initialCancellationError)
        {
            return initialCancellationError;
        }

        var rootExpression = ExpressionConversion.FromCanonicalCached(canonicalRootExpression);

        using var hybrid =
            config.InterpretColdLiteralCalls && reportMalformedExpression is null && reportEnteredStackFrame is null
            ?
            TryStartHybridEntry(rootExpression)
            :
            null;

        var interpretConstructors =
            CanInterpretValues && !_disableDirectInvocation &&
            reportMalformedExpression is null && reportEnteredStackFrame is null;

        var rootInstructions =
            hybrid is null
            ?
            GetExpressionEntry(rootExpression)
            .Compilation
            .SelectInstructionsForEnvironment(PineValueInProcess.Create(rootEnvironment))
            :
            null;

        var rootStackFrameInput =
            StackFrameInput.FromEnvironmentValue(
                environmentValue: rootEnvironment,
                parameters: rootInstructions?.Parameters ?? StaticFunctionInterface.ZeroParameters,
                environmentConstraint: rootInstructions?.TrackEnvConstraint);

        void FireTailLoopIteration(
            TailLoopIterationKind kind,
            ExpressionIdentity identity,
            StackFrameInput frameInput)
        {
            if (_reportTailLoopIteration is not { } reportTailLoopIteration)
            {
                return;
            }

            var iteration =
                new TailLoopIteration(
                    IterationIndex: tailLoopIterationCount,
                    StackFrameDepth: stack.Count,
                    Kind: kind,
                    Identity: identity,
                    FrameInput: frameInput);

            tailLoopIterationCount++;

            reportTailLoopIteration(in iteration);
        }

        EvaluationError? InvokePrecompiledOrBuildStackFrame(
            PineValue? expressionValue,
            Retained expression,
            PineValueInProcess environmentValue,
            bool replaceCurrentFrame,
            Func<PrecompiledResult>? selectedPrecompiled = null,
            bool precompiledSelectionAttempted = false)
        {
            while (true)
            {
                if (CheckCancellation() is { } cancellationError)
                {
                    return cancellationError;
                }

                var currentFrame = stack.Peek();

                var malformed = expression.ContainsMalformed;

                var alwaysCache =
                    expressionValue is not null &&
                    _invocationCacheConfiguration.AlwaysCacheExpressions.Contains(expressionValue);

                var precompiledDelegate =
                    malformed
                    ?
                    null
                    :
                    selectedPrecompiled ??
                    (precompiledSelectionAttempted
                    ?
                    null
                    :
                    _selectPrecompiled?.Invoke(_expressionEncodingCache.GetIdentity(expression), environmentValue, ParseCache));

                selectedPrecompiled = null;
                precompiledSelectionAttempted = false;

                if (precompiledDelegate is not null)
                {
                    var precompiledResult = precompiledDelegate();

                    switch (precompiledResult)
                    {
                        case PrecompiledResult.FinalValue finalValue:

                            stackFrameCount += finalValue.StackFrameCount;

                            currentFrame.CompleteCall(PineValueInProcess.Create(finalValue.Value));

                            return null;

                        case PrecompiledResult.ContinueEval continueEval:
                            {
                                if (IncrementInvocationCountAndEnforceLimits() is { } limitError)
                                {
                                    return limitError;
                                }

                                expressionValue = continueEval.ExpressionValue;
                                expression = DecodeExpression(expressionValue);
                                environmentValue = PineValueInProcess.Create(continueEval.EnvironmentValue);

                                continue;
                            }

                        default:
                            throw new NotImplementedException(
                                nameof(InvokePrecompiledOrBuildStackFrame) +
                                " does not handle precompiled result variant: " + precompiledResult.GetType().Name);
                    }
                }
                else
                {
                    if (!malformed && expressionValue is not null &&
                        CompilationConfiguration.NativeLeafTargets.Contains(expressionValue))
                    {
                        var cache = alwaysCache && !environmentValue.MayContainDeferred ? _invocationCache : null;
                        EvalCacheEntryKey? leafKey = null;

                        EvalCacheEntryKey BuildLeafKey() =>
                            new(
                                expressionValue,
                                StackFrameInput.FromArguments(StaticFunctionInterface.Generic, [environmentValue]));

                        if (cache?.MayContainExpression(expressionValue) is true)
                        {
                            leafKey = BuildLeafKey();

                            if (cache.TryGetResult(leafKey.Value, ReturnValueLayout.Canonical, out var fromCache))
                            {
                                currentFrame.CompleteCall(fromCache.Materialize());
                                return null;
                            }
                        }

                        _reportEnterPrecompiledLeaf?.Invoke(expressionValue, environmentValue);

                        PineValueInProcess? valueComputedInLeaf;

                        try
                        {
                            valueComputedInLeaf =
                                _cancellablePrecompiledLeaves?.TryGetValue(expressionValue, out var cancellableLeaf) is
                                true
                                ?
                                cancellableLeaf(environmentValue, cancellationToken)
                                :
                                _precompiledLeaves![expressionValue](environmentValue);
                        }
                        catch (OperationCanceledException) when (cancellationToken.IsCancellationRequested)
                        {
                            _reportExitPrecompiledLeaf?.Invoke(expressionValue, environmentValue, null);
                            return CheckCancellation();
                        }
                        catch (UnsupportedLeafInputException)
                        {
                            valueComputedInLeaf = null;
                        }

                        _reportExitPrecompiledLeaf?.Invoke(expressionValue, environmentValue, valueComputedInLeaf);

                        if (valueComputedInLeaf is { } computedValue)
                        {
                            if (cache?.ShouldAdmitExpression(expressionValue) is true)
                            {
                                OfferInvocationResult(cache, leafKey ?? BuildLeafKey(), computedValue);
                            }

                            currentFrame.CompleteCall(computedValue);

                            return null;
                        }
                    }

                    if (!malformed && !alwaysCache &&
                        !TryGetExpressionEntry(CompilationKey(expression), out _) &&
                        !(_expressionCompilationOverrides?.ContainsKey(expression) ?? false))
                    {
                        if (!_disableDirectContinueForSimpleEval &&
                            DirectContinuationIfSimpleEnough(expression, environmentValue) is { } directContResult)
                        {
                            buildListCount += directContResult.EvalWorkCounters.BuildListCount;
                            buildListItemCount += directContResult.EvalWorkCounters.BuildListItemCount;
                            invocationCount += directContResult.EvalWorkCounters.InvocationCount + 1;
                            loopIterationCount += directContResult.EvalWorkCounters.LoopIterationCount;
                            instructionCount += directContResult.EvalWorkCounters.InstructionCount;

                            if (EnforceCountLimits() is { } quotaError)
                            {
                                return quotaError;
                            }

                            expressionValue = directContResult.EncodedExprValue.Evaluate();
                            expression = DecodeExpression(expressionValue);
                            environmentValue = directContResult.EnvironmentValue;

                            continue;
                        }

                        if (!_disableDirectEvalForSimpleTemplate &&
                            currentFrame.Instructions is not null &&
                            DirectEvalIfSimpleTemplate(expression, environmentValue) is { } directEvalResult)
                        {
                            buildListCount += directEvalResult.evalWorkCounters.BuildListCount;
                            buildListItemCount += directEvalResult.evalWorkCounters.BuildListItemCount;
                            invocationCount += directEvalResult.evalWorkCounters.InvocationCount + 1;
                            loopIterationCount += directEvalResult.evalWorkCounters.LoopIterationCount;
                            instructionCount += directEvalResult.evalWorkCounters.InstructionCount;

                            if (EnforceCountLimits() is { } quotaError)
                            {
                                return quotaError;
                            }

                            currentFrame.CompleteCall(directEvalResult.value);

                            return null;
                        }
                    }

                    var exprEntry = GetExpressionEntry(expression);

                    var instructions =
                        exprEntry.Compilation.SelectInstructionsForEnvironment(environmentValue);

                    var stackFrameInput =
                        StackFrameInput.FromEnvironmentValue(
                            environmentValue: environmentValue,
                            parameters: instructions.Parameters,
                            environmentConstraint: instructions.TrackEnvConstraint);

                    return
                        InvokeStackFrame
                        (
                            expressionValue: expressionValue,
                            expression: expression,
                            instructions: instructions,
                            stackFrameInput: stackFrameInput,
                            replaceCurrentFrame: replaceCurrentFrame);
                }
            }
        }

        // Exact plans win on reuse. The interpreter does not populate a
        // second cache and never interprets across custom dispatch boundaries.
        bool ColdConstructor(PineValue.ListValue code) =>
            !_expressionTemplatePlanCache.Entries.ContainsKey(code) && IsColdTarget(code);

        void ChargeConstruction(ConstructorInterpreter interpreter)
        {
            instructionCount += interpreter.Nodes;
            buildListCount += interpreter.Lists;
            buildListItemCount += interpreter.Items;
        }

        PineValueInProcess? TrySimpleConstructor(PineValue code, PineValueInProcess argument)
        {
            if (code is not PineValue.ListValue list ||
                list.Stages[0] is not ProgramStages.Stage.Constructor ||
                list.Stages[1] is not (ProgramStages.Stage.Unknown or ProgramStages.Stage.Invalid) ||
                !ColdConstructor(list))
            {
                return null;
            }

            var interpreter = new ConstructorInterpreter();

            if (interpreter.TryEvaluate(list, argument) is not { } result)
                return null;

            ChargeConstruction(interpreter);
            return result;
        }

        EvaluationError? TryApplyConstructors(
            PineValueInProcess function,
            ReadOnlySpan<PineValueInProcess> arguments,
            bool replaceCurrentFrame,
            out bool handled)
        {
            handled = false;

            if (!interpretConstructors || arguments.Length > ProgramStages.Capacity ||
                CompilationConfiguration.ProtectedNativeLeafTargets.Count != 0 ||
                CompilationConfiguration.AlwaysCacheExpressions.Count != 0 ||
                function.DeferredTemplateValueOrNull is not null)
            {
                return null;
            }

            var partial = function.DeferredConstructor;
            var program = partial?.Program ?? function.Evaluate();

            if (program is not PineValue.ListValue code ||
                code.Stages[0] is not (ProgramStages.Stage.Constructor or ProgramStages.Stage.TerminalEval))
            {
                return null;
            }

            var interpreter = new ConstructorInterpreter();
            var supplied = arguments.Length;

            if (partial is not null)
            {
                if (supplied + partial.Arguments.Length > ProgramStages.Capacity)
                    return null;

                PineValueInProcess[] combined = [.. partial.Arguments, .. arguments];
                arguments = combined;
            }
            else if (code.Stages[0] is ProgramStages.Stage.TerminalEval)
            {
                // Only a fixed-code terminal can consolidate a single call.
                if (supplied != 1 || code.Items.Span[1] is not PineValue.ListValue encodedOperand ||
                    ProgramStages.Of(encodedOperand.Items.Span[0])[0] is not ProgramStages.Stage.LiteralTag)
                {
                    return null;
                }
            }
            else if (supplied == 1 &&
                code.Stages[1] is
                not
                (ProgramStages.Stage.Constructor or ProgramStages.Stage.TerminalEval))
            {
                return null;
            }

            if (!ColdConstructor(code) || !interpreter.TryApply(code, arguments, out var target, out var value))
                return null;

            handled = true;

            // Single Eval instructions have already charged their own Eval.
            if (supplied > 1)
                evalCount += supplied;

            ChargeConstruction(interpreter);

            if (IncrementInvocationCountAndEnforceLimits() is { } error)
                return error;

            if (target is null)
            {
                stack.Peek().CompleteCall(value!);
                return null;
            }

            // As for a resolved template, charge the consolidated invocation
            // once and dispatch the terminal with the original return convention.
            var encoded = target.Evaluate();

            if (TrySimpleConstructor(encoded, value!) is { } simple)
            {
                stack.Peek().CompleteCall(simple);
                return null;
            }

            return
                InvokePrecompiledOrBuildStackFrame(
                    encoded,
                    DecodeExpression(encoded),
                    value!,
                    replaceCurrentFrame);
        }

        bool TryResolveExpressionTemplate(
            PineValueInProcess templateValue,
            out ExpressionTemplatePlan? plan,
            out CollectedTemplateEnvironments existingEnvironments)
        {
            if (_disableDirectInvocation)
            {
                plan = null;
                existingEnvironments = CollectedTemplateEnvironments.Empty;
                return false;
            }

            if (templateValue.DeferredTemplateValueOrNull is { } deferredTemplateValue &&
                deferredTemplateValue.TemplatePlan is { } templatePlan)
            {
                _workProfile?.Count(PineVMWorkProfile.Metric.DeferredProducerHits);
                plan = templatePlan;
                existingEnvironments = deferredTemplateValue.Environments;
            }
            else
            {
                PineValue materializedTemplateValue;

                using (_workProfile?.WithCause(PineVMWorkProfile.MaterializationCause.Recognition))
                    materializedTemplateValue = templateValue.Evaluate();

                if (CompilationConfiguration.NativeLeafTargets.Contains(materializedTemplateValue))
                {
                    plan = null;
                    existingEnvironments = CollectedTemplateEnvironments.Empty;
                    return false;
                }

                plan =
                    ResolveExpressionTemplatePlan(
                        materializedTemplateValue,
                        reportPlanParse ??= () => ++expressionTemplatePlanParseCount,
                        planParsingCounters);

                existingEnvironments = CollectedTemplateEnvironments.Empty;
            }

            return
                plan is not null &&
                existingEnvironments.Count < plan.EnvironmentCount;
        }

        CollectedTemplateEnvironments CombineEnvironments(
            CollectedTemplateEnvironments existingEnvironments,
            IReadOnlyList<PineValueInProcess> newEnvironments,
            int newEnvironmentCount)
        {
            var combinedEnvironments = existingEnvironments;

            for (var i = 0; i < newEnvironmentCount; ++i)
            {
                combinedEnvironments = AppendEnvironment(combinedEnvironments, newEnvironments[i]);
            }

            return combinedEnvironments;
        }

        CollectedTemplateEnvironments AppendEnvironment(
            CollectedTemplateEnvironments existingEnvironments,
            PineValueInProcess environment)
        {
            _workProfile?.Checkpoint();
            _workProfile?.Count(PineVMWorkProfile.Metric.TemplateEnvironmentStagesCollected);
            return existingEnvironments.Append(environment);
        }

        PineValueInProcess CreateDeferredTemplateValue(
            ExpressionTemplatePlan plan,
            CollectedTemplateEnvironments environments)
        {
            ++deferredTemplateValueAllocationCount;

            return
                materializationAccounting.CreateValue(plan, environments);
        }

        EvaluationError? TryEvaluateTemplate(
            PineValueInProcess templateValue,
            PineValueInProcess environment,
            bool replaceCurrentFrame,
            out bool evaluated,
            ExpressionTemplatePlan? establishedPlan = null)
        {
            // This path has its own work bound and remains available on
            // handoff from an exhausted hybrid entry, even without instructions.
            if (establishedPlan is null && interpretConstructors &&
                templateValue.EvaluatedOrNull is { } concrete &&
                TrySimpleConstructor(concrete, environment) is { } result)
            {
                evaluated = true;

                if (IncrementInvocationCountAndEnforceLimits() is { } error)
                    return error;

                stack.Peek().CompleteCall(result);
                return null;
            }

            if (establishedPlan is null && interpretConstructors)
            {
                var error = TryApplyConstructors(templateValue, [environment], replaceCurrentFrame, out evaluated);

                if (evaluated)
                    return error;
            }

            var plan = establishedPlan;
            var existingEnvironments = CollectedTemplateEnvironments.Empty;

            if (plan is null &&
                !TryResolveExpressionTemplate(
                    templateValue,
                    out plan,
                    out existingEnvironments))
            {
                evaluated = false;
                return null;
            }

            evaluated = true;

            return EvaluateResolvedTemplate(plan!, existingEnvironments, environment, replaceCurrentFrame);
        }

        EvaluationError? EvaluateResolvedTemplate(
            ExpressionTemplatePlan plan,
            CollectedTemplateEnvironments existingEnvironments,
            PineValueInProcess environment,
            bool replaceCurrentFrame)
        {
            var combinedEnvironments =
                AppendEnvironment(existingEnvironments, environment);

            if (combinedEnvironments.Count < plan.EnvironmentCount)
            {
                ++templateConsolidatedEvalCount;

                stack.Peek().CompleteCall(
                    CreateDeferredTemplateValue(plan, combinedEnvironments));

                return null;
            }

            if (PrepareTerminal(plan, out var fixedPlan) is { } limitError)
                return limitError;

            if (fixedPlan is null)
            {
                return
                    InvokeTerminalEval(
                        (ExpressionTemplatePlan.TerminalEval)plan,
                        combinedEnvironments,
                        [],
                        0,
                        replaceCurrentFrame);
            }

            return InvokeTemplateDirectly(fixedPlan, combinedEnvironments, replaceCurrentFrame);
        }

        EvaluationError? PrepareTerminal(
            ExpressionTemplatePlan plan,
            out ExpressionTemplatePlan.Fixed? target)
        {
            target = plan as ExpressionTemplatePlan.Fixed;

            // An argument-dependent call goes through ContinueEval, including its
            // normal invocation charge. Check a fixed call's quota before decoding.
            if (plan is ExpressionTemplatePlan.TerminalEval { Code: not TemplateValueRecipe.Constant })
                return null;

            if (IncrementInvocationCountAndEnforceLimits() is { } error)
                return error;

            if (target is null)
            {
                var eval = (ExpressionTemplatePlan.TerminalEval)plan;
                var resolved = _staticDispatchCache.ResolvedTerminals;

                if (!resolved.TryGetValue(eval, out target))
                {
                    var code = ((TemplateValueRecipe.Constant)eval.Code).Value;
                    var decoded = ParseCache.ParseInternalExpressionWithoutResultAllocation(code);

                    // Leave malformed code to ordinary Eval and its reporting.
                    if (decoded.Expression is { } terminal)
                        target = resolved.GetOrAdd(eval, eval.BindTarget(code, terminal));
                }
            }

            if (target is { ElidesTerminalEval: true })
                ++templateConsolidatedEvalCount;

            return null;
        }

        EvaluationError? InvokeTerminalEval(
            ExpressionTemplatePlan.TerminalEval plan,
            CollectedTemplateEnvironments environments,
            IReadOnlyList<PineValueInProcess> supplied,
            int nextEnvironment,
            bool replaceCurrentFrame)
        {
            // Collapse the wrapper, then dispatch its Eval through the ordinary VM
            // continuation. A malformed constant was already charged by PrepareTerminal.
            ++templateConsolidatedEvalCount;

            var (code, environment) = plan.Instantiate(environments);

            var step =
                new ApplyStepwise.StepResult.ContinueEval(
                    ExpressionValue: code,
                    EnvironmentValue: environment,
                    Callback: result => BuildEvalSteps(result, supplied, nextEnvironment),
                    CountInvocation: plan.Code is not TemplateValueRecipe.Constant);

            return PushEvalContinuation(step, replaceCurrentFrame);
        }

        EvaluationError? CompleteSearch(
            StackFrame frame, StackFrameInput input, in IndexedInstruction search, PineValueInProcess? match, int? index = null)
        {
            if (match is null)
            {
                ++frame.InstructionPointer;
                return null;
            }

            frame.Slots[search.Destination] = match;

            if (index is { } foundIndex)
                frame.Slots[search.Destination + 1] = PineValueInProcess.CreateInteger(foundIndex);

            var jump = search.Immediate!.Value;
            frame.InstructionPointer += jump;
            return jump < 0 ? IncrementLoopIterationCountAndEnforceLimits(frame, input) : null;
        }

        EvaluationError? InvokeListMapItem(StackFrame.ListMapOperation map)
        {
            ++evalCount;

            var item = map.CurrentItem;

            if (map.Template is { } template)
                return EvaluateResolvedTemplate(template, map.TemplateEnvironments, item, replaceCurrentFrame: false);

            if (IncrementInvocationCountAndEnforceLimits() is { } limitError)
                return limitError;

            return
                InvokePrecompiledOrBuildStackFrame(
                    map.EncodedCallback,
                    map.Callback!,
                    item,
                    replaceCurrentFrame: false);
        }

        (StackFrameInstructions instructions, StackFrameInput input) ProjectTemplateInput(
            ExpressionTemplatePlan.Fixed plan,
            IReadOnlyList<PineValueInProcess> environments)
        {
            var compilation = GetExpressionEntry(plan.RetainedTerminalExpression).Compilation;

            var instructions =
                compilation.Specialized.Count is 0 &&
                _selectPrecompiled is null &&
                !(_expressionCompilationOverrides?.ContainsKey(plan.RetainedTerminalExpression) ?? false)
                ?
                (_staticDispatchCache.Templates.TryGetValue(plan, out var cachedTemplate)
                ?
                cachedTemplate
                :
                _staticDispatchCache.Templates.GetValue(
                    plan,
                    key => PrepareTemplateCompilation(
                        key,
                        CreateStaticDispatchCompilation(key.RetainedTerminalExpression, [])))).Value
                ?? compilation.Generic
                :
                compilation.SelectInstructionsForTemplate(plan.TerminalEnvironmentRecipe, environments);

            var prepared = PreparedTemplateInput.Get(instructions, plan.TerminalEnvironmentRecipe);
            return (instructions, prepared.Instantiate(environments));
        }

        (PineValueInProcess? environment, Func<PrecompiledResult>? selected) SelectTemplateNative(
            ExpressionTemplatePlan.Fixed plan,
            IReadOnlyList<PineValueInProcess> environments)
        {
            if (_selectPrecompiled is null)
                return default;

            // An opaque native selector is a consumer of the canonical environment.
            // Give it a demand-driven recipe view, not an eagerly instantiated envelope.
            var environment =
                PineValueInProcess.CreateFromTemplateRecipe(plan.TerminalEnvironmentRecipe, environments);

            var selected =
                _selectPrecompiled(
                    _expressionEncodingCache.GetIdentity(plan.RetainedTerminalExpression),
                    environment,
                    ParseCache);

            return selected is null ? default : (environment, selected);
        }

        EvaluationError? InvokeTemplateDirectly(
            ExpressionTemplatePlan.Fixed plan,
            IReadOnlyList<PineValueInProcess> environments,
            bool replaceCurrentFrame)
        {
            ++templateDirectInvocationCount;

            if (CheckCancellation() is { } cancellationError)
                return cancellationError;

            var native = SelectTemplateNative(plan, environments);

            if (native.selected is not null)
            {
                return
                    InvokePrecompiledOrBuildStackFrame(
                        plan.EncodedTerminalExpression,
                        plan.RetainedTerminalExpression,
                        native.environment!,
                        replaceCurrentFrame,
                        selectedPrecompiled: native.selected);
            }

            if (CompilationConfiguration.NativeLeafTargets.Contains(plan.EncodedTerminalExpression))
            {
                return
                    InvokePrecompiledOrBuildStackFrame(
                        plan.EncodedTerminalExpression,
                        plan.RetainedTerminalExpression,
                        plan.BuildTerminalEnvironment(environments),
                        replaceCurrentFrame,
                        precompiledSelectionAttempted: true);
            }

            var projected = ProjectTemplateInput(plan, environments);

            return
                InvokeStackFrame(
                    expressionValue: plan.EncodedTerminalExpression,
                    expression: plan.RetainedTerminalExpression,
                    instructions: projected.instructions,
                    stackFrameInput: projected.input,
                    replaceCurrentFrame: replaceCurrentFrame);
        }

        ApplyStepwise.StepResult BuildEvalSteps(
            PineValueInProcess templateValue,
            IReadOnlyList<PineValueInProcess> environments,
            int environmentIndex)
        {
            if (environmentIndex >= environments.Count)
            {
                return new ApplyStepwise.StepResult.Complete(templateValue);
            }

            return
                new ApplyStepwise.StepResult.ContinueEval(
                    ExpressionValue: templateValue,
                    EnvironmentValue: environments[environmentIndex],
                    Callback:
                    result =>
                    BuildEvalSteps(
                        result,
                        environments,
                        environmentIndex + 1),
                    CountInvocation: true);
        }

        EvaluationError? PushEvalContinuation(
            ApplyStepwise.StepResult initialStep,
            bool replaceCurrentFrame)
        {
            var currentFrame = stack.Peek();
            replaceCurrentFrame = replaceCurrentFrame && !PreserveCacheBoundary(currentFrame);

            var profilingBaseline = replaceCurrentFrame ? currentFrame.ProfilingBaseline : FrameBaseline();

            var continuationFrame =
                new StackFrame(
                    expressionValue: null,
                    identity: currentFrame.Identity,
                    instructions: null,
                    inputValues: null,
                    slots: [],
                    profilingBaseline: profilingBaseline,
                    specialization:
                    initialStep switch
                    {
                        ApplyStepwise.StepResult.Continue continueStep =>
                        new ApplyStepwise(continueStep),

                        ApplyStepwise.StepResult.ContinueEval continueEvalStep =>
                        new ApplyStepwise(continueEvalStep),

                        _ =>
                        throw new ArgumentException(
                            "Eval continuation must begin with an evaluation step.",
                            nameof(initialStep))
                    });

            return PushStackFrame(continuationFrame, replaceCurrentFrame);
        }

        EvaluationError? InvokeStackFrame(
            PineValue? expressionValue,
            Retained expression,
            StackFrameInstructions instructions,
            StackFrameInput stackFrameInput,
            bool replaceCurrentFrame)
        {
            var currentFrame = stack.Peek();

            if (expressionValue is not null &&
                (!expression.ContainsMalformed || reportMalformedExpression is null) &&
                (currentFrame.Instructions is not null ||
                (hybrid is not null && ReferenceEquals(hybrid.Frame, currentFrame.Specialization)) ||
                _invocationCacheConfiguration.AlwaysCacheExpressions.Contains(expressionValue)) &&
                _invocationCache is { } invocationCache &&
                invocationCache.MayContainExpression(expressionValue) &&
                !PineValueInProcess.ContainsDeferred(stackFrameInput.Arguments))
            {
                var cacheKey = new EvalCacheEntryKey(expressionValue, stackFrameInput);

                if (invocationCache.TryGetResult(cacheKey, instructions.ReturnLayout, out var fromCache))
                {
                    CompleteInvocation(currentFrame, fromCache);

                    return null;
                }
            }

            return
                BuildAndPushStackFrame(
                    expressionValue,
                    expression,
                    instructions,
                    stackFrameInput,
                    replaceCurrentFrame);
        }

        EvaluationError? BuildAndPushStackFrame(
            PineValue? expressionValue,
            Retained expression,
            StackFrameInstructions instructions,
            StackFrameInput stackFrameInput,
            bool replaceCurrentFrame)
        {
            replaceCurrentFrame = replaceCurrentFrame && !PreserveCacheBoundary(stack.Peek());

            var newFrameProfilingBaseline = replaceCurrentFrame ? stack.Peek().ProfilingBaseline : FrameBaseline();

            ++frameCount;
            frameSlotCount += instructions.SlotCount;
            logicalFrameSlotCount += instructions.LogicalSlotCount;
            argumentSlotCount += stackFrameInput.Arguments.Count;
            _workProfile?.Count(PineVMWorkProfile.Metric.FrameSlots, instructions.SlotCount);
            _workProfile?.Count(PineVMWorkProfile.Metric.LogicalFrameSlots, instructions.LogicalSlotCount);
            _workProfile?.Count(PineVMWorkProfile.Metric.ArgumentSlots, stackFrameInput.Arguments.Count);

            var newFrame =
                BuildInternalStackFrame(
                    expressionValue: expressionValue,
                    identity: _expressionEncodingCache.GetIdentity(expression),
                    instructions: instructions,
                    stackFrameInput: stackFrameInput,
                    profilingBaseline: newFrameProfilingBaseline);

            return PushStackFrame(newFrame, replaceCurrentFrame: replaceCurrentFrame);
        }

        bool PreserveCacheBoundary(StackFrame frame) =>
            _invocationCache is not null &&
            frame.ExpressionValue is { } expressionValue &&
            _invocationCacheConfiguration.AlwaysCacheExpressions.Contains(expressionValue);

        EvaluationError? PushStackFrame(
            StackFrame newFrame,
            bool replaceCurrentFrame)
        {
            if (replaceCurrentFrame)
            {
                FireEvaluationEvent(EvaluationEventKind.FrameExited, stack.Peek());
                stack.Pop();

                ++stackFrameReplaceCount;
            }

            stack.Push(newFrame);

            ++stackFrameCount;
            newFrame.FrameIndex = stackFrameCount - 1;
            FireEvaluationEvent(EvaluationEventKind.FrameEntered, newFrame);

            if (replaceCurrentFrame &&
                newFrame.Specialization is null &&
                newFrame.InputValues is not null)
            {
                FireTailLoopIteration(
                    TailLoopIterationKind.TailCallReplace,
                    newFrame.Identity,
                    newFrame.InputValues);
            }

            if (config.StackDepthLimit is { } stackDepthLimit && stack.Count > stackDepthLimit)
            {
                return
                    BuildEvaluationError(
                        new EvaluationErrorReason.QuotaExhausted(
                            EvaluationQuotaKind.StackDepth,
                            stackDepthLimit));
            }

            if (reportEnteredStackFrame is { } reportEnteredStackFrameLocal &&
                newFrame.Instructions is { } frameInstructions &&
                newFrame.InputValues is { } frameInput)
            {
                var enteredStackFrame =
                    new EnteredStackFrame(
                        FrameIndex: newFrame.FrameIndex,
                        StackFrameDepth: stack.Count,
                        Instructions: frameInstructions,
                        Identity: newFrame.Identity,
                        LoadFrameInput: frameInput.DiagnosticLoader);

                reportEnteredStackFrameLocal(in enteredStackFrame);
            }

            return null;
        }

        void CompleteInvocation(StackFrame parent, InvocationResult result)
        {
            if (parent.Specialization is not null)
            {
                parent.CompleteCall(result.Materialize());
                return;
            }

            var parentInstructions =
                parent.Instructions ?? throw new InvalidOperationException("Missing parent frame instructions.");

            ref readonly var instruction = ref parentInstructions.Code[parent.InstructionPointer];

            if (instruction.Opcode is VmOpcode.Invoke_StackFrame_Const &&
                parentInstructions.Operands.Call(instruction.Data) is { } direct)
            {
                var count = direct.ReturnLayout.SlotCount;

                result.CopyTo(
                    direct.ReturnLayout,
                    new Span<PineValueInProcess?>(parent.Slots, instruction.Destination, count));

                parent.InstructionPointer++;
            }
            else
                parent.CompleteCall(result.Materialize());
        }

        void OfferInvocationResult(IInvocationCacheAccess cache, EvalCacheEntryKey key, InvocationResult result)
        {
            using var cause = _workProfile?.WithCause(PineVMWorkProfile.MaterializationCause.InvocationCache);

            if (!result.MayContainDeferred && !PineValueInProcess.ContainsDeferred(key.StackFrameInput.Arguments) &&
                cache.TryAddResult(key, result))
            {
                lastCacheEntryInstructionCount = instructionCount;
                lastCacheEntryEvalCount = evalCount;
            }
        }

        EvaluationReport? ReturnFromStackFrame(InvocationResult result)
        {
            var currentFrame = stack.Peek();
            PineValueInProcess? materialized = null;
            PineValueInProcess Canonical() => materialized ??= result.Materialize();

            if (stack.Count is 1 && config.MaterializeResult)
            {
                using var cause = _workProfile?.WithCause(PineVMWorkProfile.MaterializationCause.RootReturn);
                Canonical().Evaluate();
            }

            FireEvaluationEvent(EvaluationEventKind.FrameExited, currentFrame);

            if (currentFrame.ExpressionValue is { } currentFrameExprValue &&
                currentFrame.InputValues is { } frameInput)
            {
                var frameTotalInstructionCount =
                    instructionCount - currentFrame.ProfilingBaseline.BeginInstructionCount;

                var frameStackFrameCount = stackFrameCount - currentFrame.ProfilingBaseline.BeginStackFrameCount;

                var evalCountSinceLastCacheEntry =
                    evalCount - lastCacheEntryEvalCount;

                var instructionCountSinceLastCacheEntry =
                    instructionCount - lastCacheEntryInstructionCount;

                if (_invocationCache is { } invocationCache &&
                    invocationCache.ShouldAdmitExpression(currentFrameExprValue) &&
                    (_invocationCacheConfiguration.AlwaysCacheExpressions.Contains(currentFrameExprValue) ||
                    _invocationCacheConfiguration.ShouldOfferEntry(
                        frameInstructionCount: frameTotalInstructionCount,
                        frameStackFrameCount: frameStackFrameCount,
                        instructionCountSinceLastEntry: instructionCountSinceLastCacheEntry,
                        evalCountSinceLastEntry: evalCountSinceLastCacheEntry)))
                {
                    OfferInvocationResult(
                        invocationCache,
                        new EvalCacheEntryKey(currentFrameExprValue, frameInput),
                        result);
                }

                if (_reportFunctionApplication is { } reportFunctionApplication)
                {
                    var frameOrigins =
                        EvalWorkCountersByOrigin.Subtract(
                            CurrentCountersByOrigin(),
                            currentFrame.ProfilingBaseline.BeginCountersByOrigin);

                    frameOrigins =
                        frameOrigins with
                        {
                            VirtualMachine =
                            frameOrigins.VirtualMachine with { LoopIterationCount = currentFrame.LoopIterationCount }
                        };

                    reportFunctionApplication(
                        new EvaluationReport(
                            Identity: currentFrame.Identity,
                            frameInput,
                            Counters: frameOrigins.Total,
                            ReturnValue: Canonical(),
                            ExpressionStackTrace: CompileStackTrace(10))
                        {
                            CountersByOrigin = frameOrigins
                        });
                }
            }

            stack.Pop();

            if (stack.Count is 0)
            {
                return
                    new EvaluationReport(
                        Identity: hybrid?.Identity ?? _expressionEncodingCache.GetIdentity(rootExpression),
                        Input: rootStackFrameInput,
                        Counters: CurrentCounters(),
                        ReturnValue: Canonical(),
                        ExpressionStackTrace: [])
                    {
                        CountersByOrigin = CurrentCountersByOrigin()
                    };
            }

            var previousFrame = stack.Peek();

            CompleteInvocation(previousFrame, result);

            return null;
        }

        IReadOnlyList<ExpressionIdentity> CompileStackTrace(int frameCountMax)
        {
            var frameCount = Math.Min(frameCountMax, stack.Count - 1);

            var stackTrace = new ExpressionIdentity[frameCount];

            for (var i = 0; i < frameCount; i++)
            {
                stackTrace[i] = stack.ElementAt(i + 1).Identity;
            }

            return stackTrace;
        }

        IReadOnlyList<EvaluationStackTraceFrame> CompileEvaluationErrorStackTrace(int frameCountMax)
        {
            var frameCount = Math.Min(frameCountMax, stack.Count);
            var stackTrace = new EvaluationStackTraceFrame[frameCount];

            for (var i = 0; i < frameCount; i++)
            {
                var frame = stack.ElementAt(i);

                stackTrace[i] =
                    new EvaluationStackTraceFrame(
                        Identity: frame.Identity,
                        Input: frame.InputValues,
                        Instructions: frame.Instructions,
                        InstructionPointer:
                        frame.InstructionPointer);
            }

            return stackTrace;
        }

        var rootStackDepthError =
            hybrid is null
            ?
            BuildAndPushStackFrame(
                expressionValue: null,
                rootExpression,
                rootInstructions!,
                rootStackFrameInput,
                replaceCurrentFrame: false)
            :
            PushStackFrame(
                new StackFrame(
                    expressionValue: null,
                    identity: hybrid.Identity,
                    instructions: null,
                    inputValues: rootStackFrameInput,
                    slots: [],
                    profilingBaseline: FrameBaseline(),
                    specialization: hybrid.Frame),
                replaceCurrentFrame: false);

        if (rootStackDepthError is not null)
            return rootStackDepthError;

        static ExecutionErrorReport BuildErrorReport(StackFrame stackFrame)
        {
            return
                new(
                    Identity: stackFrame.Identity,
                    InputValues: stackFrame.InputValues,
                    Instructions: stackFrame.Instructions,
                    FrameInstructionPointer:
                    stackFrame.InstructionPointer);
        }

        while (true)
        {
            var currentFrame = stack.Peek();

            ++instructionCount;

            ++currentFrame.InstructionCount;

            try
            {
                if (currentFrame.Specialization is { } specializedFrame)
                {
                    var stepResult = specializedFrame.CurrentStep;

                    if (stepResult is ApplyStepwise.StepResult.Complete complete)
                    {
                        if (hybrid is not null && ReferenceEquals(specializedFrame, hybrid.Frame) &&
                            hybrid.HasPendingOperations)
                        {
                            hybrid.Advance(
                                complete.PineValue,
                                environment: null,
                                cancellationToken,
                                ref instructionCount,
                                ref buildListCount,
                                ref buildListItemCount);

                            continue;
                        }

                        var returnOverall =
                            ReturnFromStackFrame(complete.PineValue);

                        if (returnOverall is not null)
                        {
                            return returnOverall;
                        }

                        continue;
                    }

                    if (stepResult is ApplyStepwise.StepResult.Continue cont)
                    {
                        if (cont.CountInvocation &&
                            IncrementInvocationCountAndEnforceLimits() is { } limitError)
                        {
                            return limitError;
                        }

                        if (cont.ProjectedInput is { } projectedInput)
                        {
                            if (InvokeStackFrame(
                                cont.ExpressionValue,
                                cont.Identity.InternalExpression,
                                cont.ProjectedInstructions!,
                                projectedInput,
                                replaceCurrentFrame: false) is { } projectedError)
                            {
                                return projectedError;
                            }

                            continue;
                        }

                        if (InvokePrecompiledOrBuildStackFrame(
                            expressionValue: cont.ExpressionValue,
                            expression: cont.Identity.InternalExpression,
                            environmentValue: cont.EnvironmentValue,
                            replaceCurrentFrame: false,
                            selectedPrecompiled: cont.SelectedPrecompiled,
                            precompiledSelectionAttempted: cont.PrecompiledSelectionAttempted) is { } error)
                        {
                            return error;
                        }

                        continue;
                    }

                    if (stepResult is ApplyStepwise.StepResult.ContinueEval continueEval)
                    {
                        if (CheckCancellation() is { } cancellationError)
                            return cancellationError;

                        if (continueEval.CountInvocation)
                        {
                            ++evalCount;

                            if (hybrid is not null && ReferenceEquals(specializedFrame, hybrid.Frame) &&
                                hybrid.CanEnter(this, continueEval.ExpressionValue))
                            {
                                if (IncrementInvocationCountAndEnforceLimits() is { } callError)
                                    return callError;

                                hybrid.Advance(
                                    continueEval.ExpressionValue,
                                    continueEval.EnvironmentValue,
                                    cancellationToken,
                                    ref instructionCount,
                                    ref buildListCount,
                                    ref buildListItemCount);

                                continue;
                            }

                            if (TryEvaluateTemplate(
                                continueEval.ExpressionValue,
                                continueEval.EnvironmentValue,
                                replaceCurrentFrame: false,
                                out var evaluated) is { } templateError)
                            {
                                return templateError;
                            }

                            if (evaluated)
                                continue;

                            if (IncrementInvocationCountAndEnforceLimits() is { } limitError)
                            {
                                return limitError;
                            }
                        }

                        var expressionValue = continueEval.ExpressionValue.Evaluate();
                        var parsedExpression = DecodeExpression(expressionValue);

                        if (InvokePrecompiledOrBuildStackFrame(
                            expressionValue,
                            parsedExpression,
                            continueEval.EnvironmentValue,
                            replaceCurrentFrame: false) is { } error)
                        {
                            return error;
                        }

                        continue;
                    }

                    throw new NotImplementedException(
                        "Unexpected step result type: " + stepResult.GetType().FullName);
                }

                if (currentFrame.Instructions is not { } frameInstructions ||
                    currentFrame.InputValues is not { } frameInput)
                {
                    throw new InvalidOperationException("An instruction frame must have both instructions and inputs.");
                }

                if (currentFrame.PendingListMap is { } pendingMap)
                {
                    if (CheckCancellation() is { } cancellationError)
                        return cancellationError;

                    CountLoopIteration(currentFrame);

                    if (EnforceLoopIterationCountLimit() is { } loopError)
                        return loopError;

                    if (pendingMap.HasNext)
                    {
                        if (InvokeListMapItem(pendingMap) is { } invocationError)
                            return invocationError;
                    }
                    else
                    {
                        currentFrame.PendingListMap = null;
                        ref readonly var mapOperation = ref frameInstructions.Code[currentFrame.InstructionPointer];

                        if (pendingMap.Results is { } results)
                        {
                            ++physicalListBuildCount;
                            ++buildListCount;
                            buildListItemCount += results.Length;
                            currentFrame.WriteResult(mapOperation.Destination, PineValueInProcess.CreateList(results));
                        }
                        else if (CompleteSearch(currentFrame, frameInput, mapOperation, pendingMap.Match) is { } jumpError)
                        {
                            return jumpError;
                        }
                    }

                    continue;
                }

                if (frameInstructions.Code.Length <= currentFrame.InstructionPointer)
                {
                    return
                        BuildEvaluationError(
                            new EvaluationErrorReason.InstructionPointerOutOfBounds());
                }

                ref readonly var operation = ref frameInstructions.Code[currentFrame.InstructionPointer];
                var input0 = operation.Input0;
                var input1 = operation.Input1;

                var operands = frameInstructions.Operands;
                var output = operation.Destination;
                instructionCount += operation.LogicalCount - 1;
                currentFrame.InstructionCount += operation.LogicalCount - 1;

                if (_reportExecutedStackInstruction is { } reportExecutedStackInstruction)
                {
                    var executedStackInstruction =
                        new ExecutedStackInstruction(
                            InstructionIndex: physicalDispatchCount,
                            StackFrameDepth: stack.Count,
                            InstructionPointer: currentFrame.InstructionPointer,
                            FrameSlotCount: frameInstructions.SlotCount,
                            Instruction: frameInstructions.Instructions[currentFrame.InstructionPointer],
                            Identity: currentFrame.Identity,
                            LoadFrameInput: frameInput.DiagnosticLoader,
                            FrameInstructions: frameInstructions,
                            FrameIndex: currentFrame.FrameIndex);

                    reportExecutedStackInstruction(in executedStackInstruction);
                }

                var opcode = operation.Opcode;
                ++physicalDispatchCount;

                if (_workProfile is { } profile)
                {
                    profile.Count(PineVMWorkProfile.Metric.PhysicalDispatches);

                    if (opcode is VmOpcode.Copy_Slots)
                        profile.Count(PineVMWorkProfile.Metric.SlotCopies, operands.Moves(operation.Data).Length);

                    else if (opcode is VmOpcode.Copy_Slot)
                        profile.Count(PineVMWorkProfile.Metric.SlotCopies);

                    if (opcode is
                        VmOpcode.Build_List or VmOpcode.Build_List_With_Prefix or VmOpcode.Build_List_With_Literals)
                    {
                        profile.Count(PineVMWorkProfile.Metric.PhysicalListBuilds);
                    }
                }

                switch (opcode)
                {
                    case VmOpcode.Report_Malformed_Branch:
                        {
                            var inlineEnvironment =
                                operation.Immediate is 1 ? currentFrame.Read(input0) : null;

                            if (reportMalformedExpression is not null)
                            {
                                var branch =
                                    operands.Literal(operation.Data) ??
                                    throw new InvalidOperationException("Missing malformed branch encoding.");

                                var context =
                                    new MalformedExpression(
                                        branch.Evaluate,
                                        inlineEnvironment is null
                                        ?
                                        LoadExpressionValue(currentFrame.ExpressionValue, canonicalRootExpression)
                                        :
                                        branch.Evaluate,
                                        (inlineEnvironment ?? frameInput.Arguments[0]).Evaluate);

                                reportMalformedExpression(in context);
                            }

                            currentFrame.InstructionPointer++;
                            continue;
                        }

                    case VmOpcode.Load_Literals:
                        {
                            foreach (var write in operands.LiteralRun(operation))
                                currentFrame.Slots[write.Destination] = write.Value;

                            ++currentFrame.InstructionPointer;
                            continue;
                        }

                    case VmOpcode.Load_Literal:
                        {
                            currentFrame.WriteResult(
                                output,
                                operands.Literal(operation.Data)
                                ??
                                throw new Exception("Invalid operation form: Missing literal value"));

                            continue;
                        }

                    case VmOpcode.Equal_Generic:
                        {
                            var input = currentFrame.Read(input0);

                            currentFrame.WriteResult(output, EvaluateGenericEquality(input));

                            continue;
                        }

                    case VmOpcode.Equal_Binary:
                        {
                            var right = currentFrame.Read(input1);
                            var left = currentFrame.Read(input0);

                            var areEqual =
                                PineValueInProcess.AreEqual(left, right);

                            currentFrame.WriteResult(
                                output,
                                PineValueInProcess.CreateBool(areEqual));

                            continue;
                        }

                    case VmOpcode.Equal_Any_Binary:
                        {
                            var found = currentFrame.Read(input0).EqualAny(currentFrame.Read(input1));
                            currentFrame.WriteResult(output, PineValueInProcess.CreateBool(found));
                            continue;
                        }

                    case VmOpcode.Equal_Any_Const:
                        {
                            var members = operands.MembershipKeys(operation.Data);
                            var found = currentFrame.Read(input0).EqualAnyConst(members);
                            currentFrame.WriteResult(output, PineValueInProcess.CreateBool(found));
                            continue;
                        }

                    case VmOpcode.Slice_Skip_Var_Equal_Any_Const:
                        {
                            var members = operands.MembershipKeys(operation.Data);
                            var multiplier = operands.Integer(operation.Immediate!.Value)!.Value;

                            var found =
                                currentFrame.Read(input0).SliceSkipVarEqualAnyConst(
                                    currentFrame.Read(input1).AsInteger(),
                                    multiplier,
                                    members);

                            currentFrame.WriteResult(output, PineValueInProcess.CreateBool(found));
                            continue;
                        }

                    case VmOpcode.List_Distinct_Equal:
                        {
                            var distinct = PineValueInProcess.ListDistinctEqual(currentFrame.Read(input0));
                            currentFrame.WriteResult(output, distinct);
                            continue;
                        }

                    case VmOpcode.List_Set_Index:
                        {
                            var source = currentFrame.Read(input0);
                            var index = currentFrame.Read(operands.Input(operation, 1)).AsInteger();
                            var replacement = currentFrame.Read(operands.Input(operation, 2));

                            currentFrame.WriteResult(
                                output,
                                PineValueInProcess.ListSetIndex(source, index, replacement));

                            continue;
                        }

                    case VmOpcode.List_Cursor_Init:
                        {
                            currentFrame.InitListCursor(
                                operation.Data,
                                currentFrame.Read(input0),
                                reverse: input1 is 1);

                            ++currentFrame.InstructionPointer;
                            continue;
                        }

                    case VmOpcode.List_Cursor_Next:
                        {
                            if (CheckCancellation() is { } cancellationError)
                                return cancellationError;

                            var item = currentFrame.ReadListCursor(operation.Data).Next(input1);

                            if (item is not null)
                            {
                                currentFrame.WriteResult(output, item);
                                continue;
                            }

                            var jump = operation.Immediate!.Value;
                            currentFrame.InstructionPointer += jump;

                            if (jump < 0 &&
                                IncrementLoopIterationCountAndEnforceLimits(currentFrame, frameInput) is { } jumpError)
                            {
                                return jumpError;
                            }

                            continue;
                        }

                    case VmOpcode.List_Cursor_Index:
                        {
                            var index = currentFrame.ReadListCursor(operation.Data).CurrentIndex;
                            currentFrame.WriteResult(output, PineValueInProcess.CreateInteger(index));
                            continue;
                        }

                    case VmOpcode.List_Find:
                        {
                            var source = new PineValueInProcess.ListTraversalSource(currentFrame.Read(input0));
                            var plan = operands.FindPlan(operation.Data);
                            var step = plan.Options.Reverse ? -1 : 1;
                            var index = plan.Options.Reverse ? source.Count - 1 : 0;
                            var remaining = source.Count;
                            PineValueInProcess? matched = null;

                            while (remaining > 0)
                            {
                                if (CheckCancellation() is { } cancellationError)
                                    return cancellationError;

                                const int chunkSize = 1024;
                                var count = Math.Min(remaining, chunkSize);

                                if (config.LoopIterationCountLimit is { } limit)
                                    count = (int)Math.Clamp(limit - loopIterationCount + 1, 1, count);

                                matched = plan.Find(source, index, step, count, currentFrame.Slots, out var tested);
                                loopIterationCount += tested;
                                currentFrame.LoopIterationCount += tested;
                                instructionCount += tested;
                                currentFrame.InstructionCount += tested;

                                if (EnforceLoopIterationCountLimit() is { } loopError)
                                    return loopError;

                                if (matched is not null)
                                {
                                    index += step * (tested - 1);
                                    break;
                                }

                                index += step * tested;
                                remaining -= tested;
                            }

                            if (CompleteSearch(
                                currentFrame,
                                frameInput,
                                operation,
                                matched,
                                plan.Options.IncludeIndex ? index : null)
                                is { } jumpError)
                            {
                                return jumpError;
                            }

                            continue;
                        }

                    case VmOpcode.Scan_Slice_While_Const:
                    case VmOpcode.Scan_Slice_Until_Const:
                        {
                            var offset = currentFrame.Read(input1);

                            if (offset.AsInteger() is not { } start)
                            {
                                currentFrame.WriteResult(output, offset);
                                continue;
                            }

                            if (int.MaxValue < start)
                            {
                                currentFrame.WriteResult(output, offset);
                                continue;
                            }

                            var source = currentFrame.Read(input0);
                            var plan = operands.ScanPlan(operation.Data);
                            var step = operation.Immediate!.Value;

                            var whileMatching = operation.Opcode is VmOpcode.Scan_Slice_While_Const;

                            long cursor = start.Sign < 0 ? 0 : (int)start;

                            if (start.Sign < 0)
                            {
                                if (CheckCancellation() is { } cancelled)
                                    return cancelled;

                                // Every negative offset tests the same prefix. If it advances,
                                // jump to the first nonnegative offset on the original stride.
                                plan.Scan(source, 0, step, whileMatching, 1, out var advancesAtZero);

                                if (advancesAtZero == 0)
                                {
                                    currentFrame.WriteResult(output, offset);
                                    continue;
                                }

                                var jumps = System.Numerics.BigInteger.DivRem(-start, step, out var remainder);

                                if (!remainder.IsZero)
                                {
                                    jumps++;
                                    cursor = step - (int)remainder;
                                }

                                // One beyond the largest configurable quota suffices even for
                                // arbitrary-precision offsets that cannot fit in the counters.
                                var work = (long)System.Numerics.BigInteger.Min(jumps, int.MaxValue + 1L);
                                loopIterationCount += work;
                                currentFrame.LoopIterationCount += work;
                                instructionCount += work;
                                currentFrame.InstructionCount += work;

                                if (EnforceLoopIterationCountLimit() is { } quotaError)
                                    return quotaError;
                            }

                            do
                            {
                                if (CheckCancellation() is { } cancellationError)
                                    return cancellationError;

                                const int chunkSize = 1024;

                                var maxAdvances =
                                    config.LoopIterationCountLimit is { } limit
                                    ?
                                    (int)Math.Clamp(limit - loopIterationCount + 1, 1, chunkSize)
                                    :
                                    chunkSize;

                                cursor =
                                    plan.Scan(source, (int)cursor, step, whileMatching, maxAdvances, out var advances);

                                loopIterationCount += advances;
                                currentFrame.LoopIterationCount += advances;
                                instructionCount += advances;
                                currentFrame.InstructionCount += advances;

                                if (EnforceLoopIterationCountLimit() is { } loopError)
                                    return loopError;

                                if (advances < maxAdvances)
                                    break;
                            }
                            while (cursor < source.GetLength());

                            currentFrame.WriteResult(
                                output,
                                cursor == start ? offset : PineValueInProcess.CreateInteger(cursor));

                            continue;
                        }

                    case VmOpcode.Equal_Binary_Const:
                        {
                            var right =
                                operands.Literal(operation.Data)
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var left =
                                currentFrame.Read(input0);

                            var areEqual =
                                PineValueInProcess.AreEqual(left, right);

                            currentFrame.WriteResult(
                                output,
                                PineValueInProcess.CreateBool(areEqual));

                            continue;
                        }

                    case VmOpcode.Not_Equal_Binary:
                        {
                            var right = currentFrame.Read(input1);
                            var left = currentFrame.Read(input0);

                            var areEqual =
                                PineValueInProcess.AreEqual(left, right);

                            currentFrame.WriteResult(
                                output,
                                PineValueInProcess.CreateBool(!areEqual));

                            continue;
                        }

                    case VmOpcode.Not_Equal_Binary_Const:
                        {
                            var right =
                                operands.Literal(operation.Data)
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var left = currentFrame.Read(input0);

                            var areEqual =
                                PineValueInProcess.AreEqual(left, right);

                            currentFrame.WriteResult(
                                output,
                                PineValueInProcess.CreateBool(!areEqual));

                            continue;
                        }

                    case VmOpcode.Length:
                        {
                            var sourceValue = currentFrame.Read(input0);

                            var length = sourceValue.GetLength();

                            currentFrame.WriteResult(output, PineValueInProcess.CreateInteger(length));

                            continue;
                        }

                    case VmOpcode.Length_Equal_Const:
                        {
                            var topmostValue = currentFrame.Read(input0);

                            var testedLength =
                                operands.Integer(operation.Data)
                                ??
                                throw new Exception(
                                    "Invalid operation form: Missing integer literal value for length comparison");

                            var areEqual =
                                testedLength >= 0 && testedLength <= long.MaxValue &&
                                topmostValue.LengthEqual((long)testedLength);

                            currentFrame.WriteResult(
                                output,
                                PineValueInProcess.CreateBool(areEqual));

                            continue;
                        }

                    case VmOpcode.Skip_Head_Const:
                        {
                            var index =
                                operation.Immediate
                                ??
                                throw new Exception("Invalid operation form: Missing index value");

                            var sourceValue = currentFrame.Read(input0);

                            var fromIndexValue =
                                sourceValue.GetElementAt(index);

                            currentFrame.WriteResult(output, fromIndexValue);

                            continue;
                        }

                    case VmOpcode.Skip_Head_Binary:
                        {
                            var indexValue = currentFrame.Read(input1);

                            var sourceValue = currentFrame.Read(input0);

                            var resultValue = PineValueInProcess.EmptyList;

                            if (indexValue.AsInteger() is { } skipCount)
                            {
                                resultValue =
                                    sourceValue.GetElementAt(int.CreateSaturating(skipCount));
                            }

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Head_Generic:
                        {
                            var sourceValue = currentFrame.Read(input0);

                            var headValue = sourceValue.GetElementAt(0);

                            currentFrame.WriteResult(output, headValue);

                            continue;
                        }

                    case VmOpcode.Skip_Binary:
                        {
                            var skipCountValue = currentFrame.Read(input1);

                            var sourceValue = currentFrame.Read(input0);

                            var resultValue =
                                PineValueInProcess.EmptyList;

                            if (skipCountValue.AsInteger() is { } skipCount)
                            {
                                resultValue =
                                    PineValueInProcess.Skip(int.CreateSaturating(skipCount), sourceValue);
                            }

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Skip_Const:
                        {
                            var skipCount =
                                operation.Immediate
                                ??
                                throw new Exception("Invalid operation form: Missing skip count");

                            var sourceValue = currentFrame.Read(input0);

                            var resultValue =
                                PineValueInProcess.Skip(skipCount, sourceValue);

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Take_Binary:
                        {
                            var takeCountValue = currentFrame.Read(input1);

                            var sourceValue = currentFrame.Read(input0);

                            var resultValue =
                                PineValueInProcess.EmptyList;

                            if (takeCountValue.AsInteger() is { } takeCount)
                            {
                                resultValue =
                                    PineValueInProcess.Take(int.CreateSaturating(takeCount), sourceValue);
                            }

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Take_Const:
                        {
                            var takeCount =
                                operation.Immediate
                                ??
                                throw new Exception("Invalid operation form: Missing take count");

                            var sourceValue = currentFrame.Read(input0);

                            var resultValue =
                                PineValueInProcess.Take(takeCount, sourceValue);

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Take_Last_Const:
                        {
                            var takeCount =
                                operation.Immediate
                                ??
                                throw new Exception("Invalid operation form: Missing take count");

                            var sourceValue = currentFrame.Read(input0);

                            var resultValue =
                                PineValueInProcess.TakeLast(takeCount, sourceValue);

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Merge_Equal:
                        {
                            var value = currentFrame.Read(input0);
                            var candidate = currentFrame.Read(input1);
                            ++mergeCheckCount;

                            if (!ReferenceEquals(value, candidate) && PineValueInProcess.AreEqual(value, candidate))
                            {
                                ++mergeReuseCount;
                                value = candidate;
                            }

                            currentFrame.WriteResult(output, value);
                            continue;
                        }

                    case VmOpcode.Build_List_Or_Reuse:
                        {
                            var count = operation.Immediate!.Value;
                            var candidate = currentFrame.Read(operands.Input(operation, count));

                            var prefix =
                                operation.Data < 0 ? null : operands.Literal(operation.Data)!.ListItemsOrNull();

                            ++listReuseCheckCount;

                            if (MatchesList(candidate, prefix, count, currentFrame, operands, operation))
                            {
                                ++listReuseCount;
                                ++buildListCount;
                                buildListItemCount += (prefix?.Count ?? 0) + count;
                                currentFrame.WriteResult(output, candidate);
                                continue;
                            }

                            _workProfile?.Count(PineVMWorkProfile.Metric.PhysicalListBuilds);

                            if (operation.Data >= 0)
                                goto case VmOpcode.Build_List_With_Prefix;
                            // A scattered third (comparison) operand can turn
                            // even a two-item build into a gather.
                            if (count == 2)
                                input1 = operands.Input(operation, 1);

                            goto case VmOpcode.Build_List;
                        }

                    case VmOpcode.Build_List:
                        {
                            ++physicalListBuildCount;
                            // Fused constructors retain the original logical work and cache thresholds.
                            if (operation.Data > 1)
                            {
                                ++reifiedListBuildCount;
                                _workProfile?.Count(PineVMWorkProfile.Metric.ReifiedListBuilds);
                                buildListCount += operation.Data - 1;
                            }

                            var itemsCount =
                                operation.Immediate
                                ??
                                throw new Exception("Invalid operation form: Missing take count");

                            if (itemsCount is 1)
                            {
                                currentFrame.WriteResult(
                                    output,
                                    PineValueInProcess.CreateList1(currentFrame.Read(input0)));

                                ++buildListCount;
                                buildListItemCount += 1;
                                continue;
                            }

                            if (itemsCount is 2)
                            {
                                var item1 = currentFrame.Read(input1);
                                var item0 = currentFrame.Read(input0);

                                currentFrame.WriteResult(
                                    output,
                                    PineValueInProcess.CreateList2(item0, item1));

                                ++buildListCount;
                                buildListItemCount += 2;
                                continue;
                            }

                            var items = new PineValueInProcess[itemsCount];
                            _workProfile?.ChildArray(items.Length);

                            for (var i = 0; i < itemsCount; ++i)
                            {
                                items[i] = currentFrame.Read(operands.Input(operation, i));
                            }

                            currentFrame.WriteResult(
                                output,
                                PineValueInProcess.CreateList(items));

                            ++buildListCount;
                            buildListItemCount += items.Length;

                            continue;
                        }

                    case VmOpcode.Build_List_With_Literals:
                        {
                            var operandsInOrder = operands.ListItems(operation);
                            var builds = input0;
                            ++physicalListBuildCount;

                            if (builds > 1)
                            {
                                ++reifiedListBuildCount;
                                _workProfile?.Count(PineVMWorkProfile.Metric.ReifiedListBuilds);
                            }

                            buildListCount += Math.Max(1, builds);
                            buildListItemCount += operandsInOrder.Length;

                            PineValueInProcess ReadItem(InstructionOperands.ListItemOperand item) =>
                                item.IsLiteral ? operands.Literal(item.Index)! : currentFrame.Read(item.Index);

                            PineValueInProcess value;

                            if (operandsInOrder is [var first])
                                value = PineValueInProcess.CreateList1(ReadItem(first));

                            else if (operandsInOrder is [var left, var right])
                                value = PineValueInProcess.CreateList2(ReadItem(left), ReadItem(right));

                            else
                            {
                                var items = new PineValueInProcess[operandsInOrder.Length];
                                _workProfile?.ChildArray(items.Length);

                                for (var index = 0; index < items.Length; ++index)
                                    items[index] = ReadItem(operandsInOrder[index]);

                                value = PineValueInProcess.CreateList(items);
                            }

                            currentFrame.WriteResult(output, value);
                            continue;
                        }

                    case VmOpcode.Build_List_With_Prefix:
                        {
                            ++physicalListBuildCount;

                            var prefixItems =
                                operands.Literal(operation.Data)
                                ?.ListItemsOrNull()
                                ??
                                throw new Exception(
                                    "Invalid operation form: Literal prefix has no direct list representation");

                            var itemsCount =
                                operation.Immediate
                                ??
                                throw new Exception("Invalid operation form: Missing take count");

                            if (prefixItems.Count is 1 && itemsCount is 1)
                            {
                                currentFrame.WriteResult(
                                    output,
                                    PineValueInProcess.CreateList2(
                                        prefixItems[0],
                                        currentFrame.Read(input0)));

                                ++buildListCount;
                                buildListItemCount += 2;
                                continue;
                            }

                            var items = new PineValueInProcess[prefixItems.Count + itemsCount];
                            _workProfile?.ChildArray(items.Length);

                            for (var i = 0; i < prefixItems.Count; ++i)
                            {
                                items[i] = prefixItems[i];
                            }

                            for (var i = 0; i < itemsCount; ++i)
                            {
                                items[prefixItems.Count + i] = currentFrame.Read(operands.Input(operation, i));
                            }

                            currentFrame.WriteResult(
                                output,
                                PineValueInProcess.CreateList(items));

                            ++buildListCount;
                            buildListItemCount += items.Length;
                            continue;
                        }

                    case VmOpcode.Concat_Binary:
                        {
                            var right = currentFrame.Read(input1);
                            var left = currentFrame.Read(input0);

                            var resultValue =
                                PineValueInProcess.ConcatBinary(left, right);

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Prepend_List_Items:
                        {
                            var itemsCount =
                                operation.Immediate
                                ??
                                throw new Exception("Invalid operation form: Missing take count for Prepend_List_Items");

                            var targetList = currentFrame.Read(operands.Input(operation, itemsCount));

                            if (itemsCount is 1)
                            {
                                var item0 = currentFrame.Read(input0);

                                currentFrame.WriteResult(
                                    output,
                                    targetList.IsList()
                                    ?
                                    PineValueInProcess.PrependItem(item0, targetList)
                                    :
                                    PineValueInProcess.EmptyList);

                                continue;
                            }

                            var items = new PineValueInProcess[itemsCount];
                            _workProfile?.ChildArray(items.Length);

                            for (var i = 0; i < itemsCount; ++i)
                            {
                                items[i] = currentFrame.Read(operands.Input(operation, i));
                            }

                            var resultValue = PineValueInProcess.EmptyList;

                            if (targetList.IsList())
                            {
                                resultValue =
                                    PineValueInProcess.ConcatBinary(
                                        PineValueInProcess.CreateList(items),
                                        targetList);
                            }

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Append_List_Items:
                        {
                            var itemsCount =
                                operation.Immediate
                                ??
                                throw new Exception("Invalid operation form: Missing take count for Append_List_Items");

                            if (itemsCount is 1)
                            {
                                var item0 = currentFrame.Read(input1);
                                var targetList1 = currentFrame.Read(input0);

                                currentFrame.WriteResult(
                                    output,
                                    targetList1.IsList()
                                    ?
                                    PineValueInProcess.ConcatBinary(
                                        targetList1,
                                        PineValueInProcess.CreateList1(item0))
                                    :
                                    PineValueInProcess.EmptyList);

                                continue;
                            }

                            var items = new PineValueInProcess[itemsCount];
                            _workProfile?.ChildArray(items.Length);

                            for (var i = 0; i < itemsCount; ++i)
                            {
                                items[i] = currentFrame.Read(operands.Input(operation, i + 1));
                            }

                            var targetList = currentFrame.Read(input0);

                            var resultValue = PineValueInProcess.EmptyList;

                            if (targetList.IsList())
                            {
                                resultValue =
                                    PineValueInProcess.ConcatBinary(
                                        targetList,
                                        PineValueInProcess.CreateList(items));
                            }

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Concat_Generic:
                        {
                            currentFrame.WriteResult(output, PineValueInProcess.Concat(currentFrame.Read(input0)));

                            continue;
                        }

                    case VmOpcode.Slice_Skip_Var_Take_Var:
                        {
                            var takeCountValue = currentFrame.Read(operation.Immediate!.Value);
                            var skipCountValue = currentFrame.Read(input1);

                            var sourceValue = currentFrame.Read(input0);

                            var resultValue = PineValueInProcess.EmptyList;

                            if (takeCountValue.AsInteger() is { } takeCount)
                            {
                                if (skipCountValue.AsInteger() is { } skipCount)
                                {
                                    resultValue =
                                        PineValueInProcess.Slice(
                                            int.CreateSaturating(skipCount),
                                            int.CreateSaturating(takeCount),
                                            sourceValue);
                                }
                            }

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Slice_Skip_Var_Take_Const:
                        {
                            var takeCount =
                                operation.Immediate
                                ??
                                throw new Exception("Invalid operation form: Missing take count");

                            var skipCountValue = currentFrame.Read(input1);

                            var sourceValue = currentFrame.Read(input0);

                            var resultValue =
                                PineValueInProcess.EmptyList;

                            if (skipCountValue.AsInteger() is { } skipCount)
                            {
                                var skipCountInt =
                                    Math.Max(0, int.CreateSaturating(skipCount));

                                resultValue =
                                    PineValueInProcess.Slice(skipCountInt, takeCount, sourceValue);
                            }

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Reverse:
                        {
                            var listValue = currentFrame.Read(input0).Evaluate();

                            var reversed = BuiltinFunction.reverse(listValue);

                            currentFrame.WriteResult(output, PineValueInProcess.Create(reversed));

                            continue;
                        }

                    case VmOpcode.Account_Work:
                        ++currentFrame.InstructionPointer;
                        continue;

                    case VmOpcode.Copy_Slot:
                        ++slotCopyCount;
                        currentFrame.WriteResult(output, currentFrame.Read(input0));
                        continue;

                    case VmOpcode.Copy_Slots:
                        {
                            var moves = operands.Moves(operation.Data);
                            slotCopyCount += moves.Length;

                            foreach (var move in moves)
                                currentFrame.Slots[move.Destination] = currentFrame.Read(move.Source);

                            currentFrame.InstructionPointer++;

                            continue;
                        }

                    case VmOpcode.Int_Add_Binary:
                        {
                            var right = currentFrame.Read(input1);
                            var left = currentFrame.Read(input0);

                            var resultValue = PineValueInProcess.EmptyList;

                            if (left.AsInteger() is { } leftInt)
                            {
                                if (right.AsInteger() is { } rightInt)
                                {
                                    resultValue =
                                        PineValueInProcess.CreateInteger(leftInt + rightInt);
                                }
                            }

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Int_Add_Const:
                        {
                            var rightInt =
                                operands.Integer(operation.Data)
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var leftValue = currentFrame.Read(input0);

                            var resultValue = PineValueInProcess.EmptyList;

                            if (leftValue.AsInteger() is { } leftInt)
                            {
                                resultValue =
                                    PineValueInProcess.CreateInteger(leftInt + rightInt);
                            }

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Int_Unsigned_Add_Const:
                        {
                            var rightInt =
                                operands.Integer(operation.Data)
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var leftValue = currentFrame.Read(input0).Evaluate();

                            var resultValue = PineValueInProcess.EmptyList;

                            if (BuiltinFunction.UnsignedIntegerFromValueRelaxed(leftValue) is { } leftInt)
                            {
                                resultValue = PineValueInProcess.CreateInteger(leftInt + rightInt);
                            }

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Int_Mul_Const_Add_Binary:
                        {
                            var multiplier =
                                operands.Integer(operation.Data)
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var right = currentFrame.Read(input1);
                            var left = currentFrame.Read(input0);

                            var resultValue =
                                PineValueInProcess.EmptyList;

                            if (left.AsInteger() is { } leftInt)
                            {
                                if (right.AsInteger() is { } rightInt)
                                {
                                    resultValue =
                                        PineValueInProcess.CreateInteger(leftInt + multiplier * rightInt);
                                }
                            }

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Int_Mul_Binary:
                        {
                            var right = currentFrame.Read(input1);
                            var left = currentFrame.Read(input0);

                            var resultValue = PineValueInProcess.EmptyList;

                            if (left.AsInteger() is { } leftInt)
                            {
                                if (right.AsInteger() is { } rightInt)
                                {
                                    resultValue =
                                        PineValueInProcess.CreateInteger(leftInt * rightInt);
                                }
                            }

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Int_Mul_Const:
                        {
                            var right =
                                operands.Integer(operation.Data)
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var left = currentFrame.Read(input0);

                            var resultValue = PineValueInProcess.EmptyList;

                            if (left.AsInteger() is { } leftInt)
                            {
                                resultValue =
                                    PineValueInProcess.CreateInteger(leftInt * right);
                            }

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Int_Less_Than_Binary:
                        {
                            var right = currentFrame.Read(input1);
                            var left = currentFrame.Read(input0);

                            var resultValue = PineValueInProcess.EmptyList;

                            if (left.AsInteger() is { } leftInt)
                            {
                                if (right.AsInteger() is { } rightInt)
                                {
                                    resultValue =
                                        PineValueInProcess.CreateBool(leftInt < rightInt);
                                }
                            }

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Int_Less_Than_Or_Equal_Binary:
                        {
                            var right = currentFrame.Read(input1);
                            var left = currentFrame.Read(input0);

                            var resultValue = PineValueInProcess.EmptyList;

                            if (left.AsInteger() is { } leftInt &&
                                right.AsInteger() is { } rightInt)
                            {
                                resultValue =
                                    PineValueInProcess.CreateBool(leftInt <= rightInt);
                            }

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Int_Less_Than_Const:
                        {
                            var right =
                                operands.Integer(operation.Data)
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var left = currentFrame.Read(input0);

                            var resultValue = PineValueInProcess.EmptyList;

                            if (left.AsInteger() is { } leftInt)
                            {
                                resultValue =
                                    PineValueInProcess.CreateBool(leftInt < right);
                            }

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Int_Less_Than_Or_Equal_Const:
                        {
                            var right =
                                operands.Integer(operation.Data)
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var left =
                                currentFrame.Read(input0);

                            var resultValue = PineValueInProcess.EmptyList;

                            if (left.AsInteger() is { } leftInt)
                            {
                                resultValue =
                                    PineValueInProcess.CreateBool(leftInt <= right);
                            }

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Int_Unsigned_Less_Than_Or_Equal_Const:
                        {
                            var right =
                                operands.Integer(operation.Data)
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var left =
                                currentFrame.Read(input0).Evaluate();

                            var resultValue = PineValueInProcess.EmptyList;

                            if (BuiltinFunction.UnsignedIntegerFromValueRelaxed(left) is { } leftInt)
                            {
                                resultValue =
                                    PineValueInProcess.CreateBool(leftInt <= right);
                            }

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Int_Greater_Than_Or_Equal_Const:
                        {
                            var right =
                                operands.Integer(operation.Data)
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var left = currentFrame.Read(input0);

                            var resultValue = PineValueInProcess.EmptyList;

                            if (left.AsInteger() is { } leftInt)
                            {
                                resultValue =
                                    PineValueInProcess.CreateBool(leftInt >= right);
                            }

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Int_Unsigned_Greater_Than_Or_Equal_Const:
                        {
                            var right =
                                operands.Integer(operation.Data)
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var left = currentFrame.Read(input0).Evaluate();

                            var resultValue = PineValueInProcess.EmptyList;

                            if (BuiltinFunction.UnsignedIntegerFromValueRelaxed(left) is { } leftInt)
                            {
                                resultValue =
                                    PineValueInProcess.CreateBool(leftInt >= right);
                            }

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Int_In_Range_Const:
                    case VmOpcode.Int_Unsigned_In_Range_Const:
                        {
                            var (lower, upper) = operands.IntegerRange(operation.Data);
                            var input = currentFrame.Read(input0);

                            var integer =
                                operation.Opcode == VmOpcode.Int_In_Range_Const
                                ?
                                input.AsInteger()
                                :
                                BuiltinFunction.UnsignedIntegerFromValueRelaxed(input.Evaluate());

                            var resultValue =
                                integer is { } value
                                ?
                                PineValueInProcess.CreateBool(lower <= value && value <= upper)
                                :
                                PineValueInProcess.EmptyList;

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Return:
                        {
                            var frameReturnValue =
                                new InvocationResult(
                                    frameInstructions.ReturnLayout,
                                    new ReadOnlyMemory<PineValueInProcess?>(
                                        currentFrame.Slots,
                                        input0,
                                        frameInstructions.ReturnLayout.SlotCount));

                            var returnOverall =
                                ReturnFromStackFrame(frameReturnValue);

                            if (returnOverall is not null)
                            {
                                return returnOverall;
                            }

                            continue;
                        }

                    case VmOpcode.Skip_Generic:
                        {
                            var genericValue = currentFrame.Read(input0).Evaluate();

                            var resultValue = BuiltinFunction.skip(genericValue);

                            currentFrame.WriteResult(output, PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case VmOpcode.Take_Generic:
                        {
                            var genericValue = currentFrame.Read(input0).Evaluate();

                            var resultValue = BuiltinFunction.take(genericValue);

                            currentFrame.WriteResult(output, PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case VmOpcode.Eval_Binary:
                        {
                            ++evalCount;

                            if (CheckCancellation() is { } cancellationError)
                                return cancellationError;

                            var expressionValueInProcess = currentFrame.Read(input1);

                            var environmentValue = currentFrame.Read(input0);

                            var replaceCurrentFrame =
                                frameInstructions.CanForwardReturn(
                                    currentFrame.InstructionPointer,
                                    ReturnValueLayout.Canonical);

                            if (TryEvaluateTemplate(
                                expressionValueInProcess,
                                environmentValue,
                                replaceCurrentFrame,
                                out var evaluated) is { } templateError)
                            {
                                return templateError;
                            }

                            if (evaluated)
                            {
                                continue;
                            }

                            if (IncrementInvocationCountAndEnforceLimits() is { } limitError)
                                return limitError;

                            var expressionValue = expressionValueInProcess.Evaluate();

                            if (InvokePrecompiledOrBuildStackFrame(
                                expressionValue,
                                DecodeExpression(expressionValue),
                                environmentValue,
                                replaceCurrentFrame) is { } error)
                            {
                                return error;
                            }

                            continue;
                        }

                    case VmOpcode.List_Map:
                    case VmOpcode.List_Map_Find:
                        {
                            if (CheckCancellation() is { } cancellationError)
                                return cancellationError;

                            var source = currentFrame.Read(input0);
                            var length = source.IsList() ? source.GetLength() : 0;

                            var find = opcode is VmOpcode.List_Map_Find;
                            var reverse = find && operation.Data != 0;

                            if (length is 0)
                            {
                                if (find)
                                    ++currentFrame.InstructionPointer;

                                else
                                    currentFrame.WriteResult(output, PineValueInProcess.EmptyList);

                                continue;
                            }

                            var callback = currentFrame.Read(input1);

                            StackFrame.ListMapOperation state;

                            if (TryResolveExpressionTemplate(callback, out var template, out var capturedEnvironments))
                            {
                                state =
                                    new(source, length, find, reverse)
                                    {
                                        Template = template,
                                        TemplateEnvironments = capturedEnvironments,
                                    };
                            }
                            else
                            {
                                var encoded = callback.Evaluate();

                                state =
                                    new(source, length, find, reverse)
                                    {
                                        EncodedCallback = encoded,
                                        Callback = DecodeExpression(encoded),
                                    };
                            }

                            if (state.Results is { } results)
                                _workProfile?.ChildArray(results.Length);

                            currentFrame.PendingListMap = state;

                            if (InvokeListMapItem(state) is { } invocationError)
                                return invocationError;

                            continue;
                        }

                    case VmOpcode.Eval_Multi:
                        {
                            if (CheckCancellation() is { } cancellationError)
                                return cancellationError;

                            var environmentCount =
                                operation.Immediate
                                ??
                                throw new Exception(
                                    "Invalid operation form: Missing environment count for Eval_Multi");

                            var templateValue = currentFrame.Read(operands.Input(operation, environmentCount));
                            var environments = new PineValueInProcess[environmentCount];

                            for (var i = 0; i < environmentCount; ++i)
                            {
                                environments[i] =
                                    currentFrame.Read(operands.Input(operation, environmentCount - i - 1));
                            }

                            if (TryApplyConstructors(
                                templateValue,
                                environments,
                                frameInstructions.CanForwardReturn(
                                    currentFrame.InstructionPointer,
                                    ReturnValueLayout.Canonical),
                                out var handled) is { } constructorError)
                            {
                                return constructorError;
                            }

                            if (handled)
                                continue;

                            if (TryResolveExpressionTemplate(
                                templateValue,
                                out var plan,
                                out var existingEnvironments))
                            {
                                var remainingEnvironmentCount =
                                    plan!.EnvironmentCount -
                                    existingEnvironments.Count;

                                var environmentsForTerminal =
                                    Math.Min(remainingEnvironmentCount, environments.Length);

                                evalCount += environmentsForTerminal;

                                templateConsolidatedEvalCount +=
                                    Math.Min(environmentsForTerminal, remainingEnvironmentCount - 1);

                                var combinedEnvironments =
                                    CombineEnvironments(
                                        existingEnvironments,
                                        environments,
                                        environmentsForTerminal);

                                if (environments.Length < remainingEnvironmentCount)
                                {
                                    currentFrame.WriteResult(
                                        output,
                                        CreateDeferredTemplateValue(plan, combinedEnvironments));

                                    continue;
                                }

                                if (PrepareTerminal(plan, out var fixedPlan) is { } limitError)
                                    return limitError;

                                if (fixedPlan is null)
                                {
                                    if (InvokeTerminalEval(
                                        (ExpressionTemplatePlan.TerminalEval)plan,
                                        combinedEnvironments,
                                        environments,
                                        remainingEnvironmentCount,
                                        frameInstructions.CanForwardReturn(
                                            currentFrame.InstructionPointer,
                                            ReturnValueLayout.Canonical)) is { } evalError)
                                    {
                                        return evalError;
                                    }

                                    continue;
                                }

                                if (environments.Length == remainingEnvironmentCount)
                                {
                                    if (InvokeTemplateDirectly(
                                        fixedPlan,
                                        combinedEnvironments,
                                        replaceCurrentFrame:
                                        frameInstructions.CanForwardReturn(
                                            currentFrame.InstructionPointer,
                                            ReturnValueLayout.Canonical)) is { } error)
                                    {
                                        return error;
                                    }

                                    continue;
                                }

                                ++templateDirectInvocationCount;
                                var native = SelectTemplateNative(fixedPlan, combinedEnvironments);

                                var nativeLeaf =
                                    CompilationConfiguration.NativeLeafTargets.Contains(
                                        fixedPlan.EncodedTerminalExpression);

                                var projected =
                                    native.selected is not null || nativeLeaf
                                    ?
                                    default
                                    :
                                    ProjectTemplateInput(fixedPlan, combinedEnvironments);

                                var extraEnvironments =
                                    new PineValueInProcess[environments.Length - remainingEnvironmentCount];

                                Array.Copy(
                                    environments,
                                    remainingEnvironmentCount,
                                    extraEnvironments,
                                    0,
                                    extraEnvironments.Length);

                                var initialStep =
                                    new ApplyStepwise.StepResult.Continue(
                                        Identity:
                                        _expressionEncodingCache.GetIdentity(fixedPlan.RetainedTerminalExpression),
                                        EnvironmentValue:
                                        native.environment ??
                                        (nativeLeaf
                                        ?
                                        fixedPlan.BuildTerminalEnvironment(combinedEnvironments)
                                        :
                                        PineValueInProcess.EmptyList),
                                        Callback:
                                        result =>
                                        BuildEvalSteps(
                                            result,
                                            extraEnvironments,
                                            environmentIndex: 0),
                                        CountInvocation: false,
                                        ExpressionValue: fixedPlan.EncodedTerminalExpression,
                                        ProjectedInput: projected.input,
                                        ProjectedInstructions: projected.instructions,
                                        SelectedPrecompiled: native.selected,
                                        PrecompiledSelectionAttempted: true);

                                if (PushEvalContinuation(
                                    initialStep,
                                    replaceCurrentFrame:
                                    frameInstructions.CanForwardReturn(
                                        currentFrame.InstructionPointer,
                                        ReturnValueLayout.Canonical)) is { } continuationError)
                                {
                                    return continuationError;
                                }

                                continue;
                            }

                            var genericInitialStep =
                                BuildEvalSteps(
                                    templateValue,
                                    environments,
                                    environmentIndex: 0);

                            if (PushEvalContinuation(
                                genericInitialStep,
                                replaceCurrentFrame:
                                frameInstructions.CanForwardReturn(
                                    currentFrame.InstructionPointer,
                                    ReturnValueLayout.Canonical)) is { } genericError)
                            {
                                return genericError;
                            }

                            continue;
                        }

                    case VmOpcode.Eval_Const:
                        {
                            if (CheckCancellation() is { } cancellationError)
                                return cancellationError;

                            var template = operands.Template(operation.Data);

                            var expressionValueInProcess =
                                template.Literal
                                ??
                                throw new Exception("Invalid operation form: Missing literal");

                            var environmentValue = currentFrame.Read(input0);

                            if (template.Producer)
                            {
                                currentFrame.WriteResult(
                                    output,
                                    CreateDeferredTemplateValue(
                                        template.Plan!,
                                        CollectedTemplateEnvironments.Empty.Append(environmentValue)));

                                continue;
                            }

                            ++evalCount;

                            var replaceCurrentFrame =
                                frameInstructions.CanForwardReturn(
                                    currentFrame.InstructionPointer,
                                    ReturnValueLayout.Canonical);

                            if (TryEvaluateTemplate(
                                expressionValueInProcess,
                                environmentValue,
                                replaceCurrentFrame,
                                out var evaluated,
                                establishedPlan: template.Plan) is { } templateError)
                            {
                                return templateError;
                            }

                            if (evaluated)
                            {
                                continue;
                            }

                            if (IncrementInvocationCountAndEnforceLimits() is { } limitError)
                                return limitError;

                            var expressionValue = expressionValueInProcess.Evaluate();

                            if (InvokePrecompiledOrBuildStackFrame(
                                expressionValue,
                                DecodeExpression(expressionValue),
                                environmentValue,
                                replaceCurrentFrame) is { } error)
                            {
                                return error;
                            }

                            continue;
                        }

                    case VmOpcode.Jump_Const:
                        {
                            if (CheckCancellation() is { } cancellationError)
                            {
                                return cancellationError;
                            }

                            var jumpOffset =
                                operation.Immediate
                                ??
                                throw new Exception("Invalid operation form: Missing jump offset");

                            currentFrame.InstructionPointer += jumpOffset;

                            if (jumpOffset < 0)
                            {
                                if (IncrementLoopIterationCountAndEnforceLimits(currentFrame, frameInput) is
                                    { } loopLimitError)
                                {
                                    return loopLimitError;
                                }
                            }

                            continue;
                        }

                    case VmOpcode.Invoke_StackFrame_Const:
                        {
                            if (IncrementInvocationCountAndEnforceLimits() is { } limitError)
                            {
                                return limitError;
                            }

                            var directInvocation =
                                operands.Call(operation.Data)
                                ??
                                throw new Exception(
                                    "Invalid operation form: Missing direct stack-frame invocation expression");

                            var invocationExpression =
                                directInvocation.InternalExpression;

                            var invocationInterface =
                                directInvocation.InvocationInterface
                                ??
                                throw new Exception(
                                    "Invalid operation form: Missing direct stack-frame invocation interface");

                            var forwardedValueCount =
                                operation.Immediate
                                ??
                                throw new Exception(
                                    "Invalid operation form: Missing take count for direct stack-frame invocation");

                            var forwardedArguments = new PineValueInProcess[forwardedValueCount];

                            for (var i = 0; i < forwardedValueCount; ++i)
                            {
                                forwardedArguments[i] = currentFrame.Read(operands.Input(operation, i));
                            }

                            var directInput =
                                StackFrameInput.FromArguments(
                                    invocationInterface,
                                    forwardedArguments,
                                    directInvocation.EnvironmentConstraint);

                            var replaceCurrentFrame =
                                frameInstructions.CanForwardReturn(
                                    currentFrame.InstructionPointer,
                                    directInvocation.ReturnLayout);

                            var targetInstructions =
                                directInvocation.LinkedStackFrameInstructions
                                ??
                                GetExpressionEntry(invocationExpression)
                                .Compilation
                                .SelectInstructionsForInput(directInput);

                            if (InvokeStackFrame(
                                expressionValue: directInvocation.ExpressionEncoded,
                                expression: invocationExpression,
                                instructions: targetInstructions,
                                stackFrameInput: directInput.ForInstructions(targetInstructions),
                                replaceCurrentFrame: replaceCurrentFrame) is { } stackDepthError)
                            {
                                return stackDepthError;
                            }

                            continue;
                        }

                    case VmOpcode.Jump_If_Equal_Const:
                        {
                            if (CheckCancellation() is { } cancellationError)
                            {
                                return cancellationError;
                            }

                            var conditionValue = currentFrame.Read(input0);

                            var literal =
                                operands.Literal(operation.Data)
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            if (PineValueInProcess.AreEqual(conditionValue, literal))
                            {
                                var jumpOffset =
                                    operation.Immediate
                                    ??
                                    throw new Exception("Invalid operation form: Missing jump offset");

                                currentFrame.InstructionPointer += jumpOffset;

                                if (jumpOffset < 0)
                                {
                                    if (IncrementLoopIterationCountAndEnforceLimits(currentFrame, frameInput) is
                                        { } loopLimitError)
                                    {
                                        return loopLimitError;
                                    }
                                }

                                continue;
                            }

                            currentFrame.InstructionPointer++;
                            continue;
                        }

                    case VmOpcode.Jump_If_Length_Equal_Const:
                        {
                            if (CheckCancellation() is { } cancellationError)
                            {
                                return cancellationError;
                            }

                            var value = currentFrame.Read(input0);

                            var length =
                                operands.Integer(operation.Data)
                                ?? throw new Exception("Invalid operation form: Missing length literal");

                            if (value.GetLength() == length)
                            {
                                var jumpOffset =
                                    operation.Immediate
                                    ?? throw new Exception("Invalid operation form: Missing jump offset");

                                currentFrame.InstructionPointer += jumpOffset;

                                if (jumpOffset < 0)
                                {
                                    if (IncrementLoopIterationCountAndEnforceLimits(currentFrame, frameInput) is
                                        { } loopLimitError)
                                    {
                                        return loopLimitError;
                                    }
                                }

                                continue;
                            }

                            currentFrame.InstructionPointer++;
                            continue;
                        }

                    case VmOpcode.Select_Value_Const:
                        {
                            if (CheckCancellation() is { } cancellationError)
                                return cancellationError;

                            var key = currentFrame.Read(input0).Evaluate();

                            var selection = operands.Map(operation.Data);

                            var map =
                                selection.Map
                                ?? throw new Exception("Invalid operation form: Missing value map");

                            if (map.TryGetValue(key, out var mappedValue))
                            {
                                currentFrame.WriteResult(
                                    output,
                                    PineValueInProcess.CreateFullyRepresented(mappedValue));

                                continue;
                            }

                            if (selection.Fallback is { } fallback)
                            {
                                currentFrame.WriteResult(output, fallback);
                                continue;
                            }

                            var jumpOffset =
                                operation.Immediate
                                ?? throw new Exception("Invalid operation form: Missing value map fallback");

                            currentFrame.InstructionPointer += jumpOffset;

                            if (jumpOffset < 0 &&
                                IncrementLoopIterationCountAndEnforceLimits(currentFrame, frameInput) is
                                { } loopLimitError)
                            {
                                return loopLimitError;
                            }

                            continue;
                        }

                    case VmOpcode.Switch_Jump_If_Equal_Const:
                        {
                            if (CheckCancellation() is { } cancellationError)
                            {
                                return cancellationError;
                            }

                            var conditionValue = currentFrame.Read(input0).Evaluate();

                            var jumpTable =
                                operands.Switch(operation.Data)
                                ??
                                throw new Exception("Invalid operation form: Missing switch jump table");

                            if (jumpTable.TryGetValue(conditionValue, out var jumpOffset))
                            {
                                currentFrame.InstructionPointer += jumpOffset;

                                if (jumpOffset < 0)
                                {
                                    if (IncrementLoopIterationCountAndEnforceLimits(currentFrame, frameInput) is
                                        { } loopLimitError)
                                    {
                                        return loopLimitError;
                                    }
                                }

                                continue;
                            }

                            currentFrame.InstructionPointer++;

                            continue;
                        }

                    case VmOpcode.Switch_Jump_If_Slice_Skip_Var_Equal_Const:
                        {
                            if (CheckCancellation() is { } cancellationError)
                            {
                                return cancellationError;
                            }

                            var skipCountValue = currentFrame.Read(input1);
                            var slicedValue = currentFrame.Read(input0);

                            var slice = operands.Slice(operation.Data);
                            var switchCasesArray = slice.Cases;

                            if (switchCasesArray.IsDefault)
                            {
                                throw new Exception(
                                    "Invalid operation form: Missing slice switch cases");
                            }

                            var switchCases = switchCasesArray.AsSpan();
                            var skipCount = skipCountValue.AsInteger();

                            var skipCountMultiplier =
                                slice.Multiplier
                                ?? throw new Exception("Invalid operation form: Missing skip count multiplier");

                            var matchedJumpOffset = 0;
                            var foundMatch = false;

                            if (skipCount is { } skipCountInteger)
                            {
                                var multipliedSkipCount = skipCountInteger * skipCountMultiplier;

                                var skipCountInt =
                                    Math.Max(0, int.CreateSaturating(multipliedSkipCount));

                                for (var caseIndex = 0; caseIndex < switchCases.Length; ++caseIndex)
                                {
                                    var switchCase = switchCases[caseIndex];

                                    if (slicedValue.SliceSkipVarEqualConst(
                                        skipCount: skipCountInt,
                                        literal: switchCase.Literal))
                                    {
                                        matchedJumpOffset = switchCase.JumpOffset;
                                        foundMatch = true;
                                        break;
                                    }
                                }
                            }
                            else
                            {
                                for (var caseIndex = 0; caseIndex < switchCases.Length; ++caseIndex)
                                {
                                    if (switchCases[caseIndex].Literal == PineValue.EmptyList)
                                    {
                                        matchedJumpOffset = switchCases[caseIndex].JumpOffset;
                                        foundMatch = true;
                                        break;
                                    }
                                }
                            }

                            if (foundMatch)
                            {
                                currentFrame.InstructionPointer += matchedJumpOffset;

                                if (matchedJumpOffset < 0)
                                {
                                    if (IncrementLoopIterationCountAndEnforceLimits(currentFrame, frameInput) is
                                        { } loopLimitError)
                                    {
                                        return loopLimitError;
                                    }
                                }

                                continue;
                            }

                            currentFrame.InstructionPointer++;

                            continue;
                        }

                    case VmOpcode.Word_Load_Const:
                        currentFrame.WordSlots[output] = operands.WordConstant(operation.Data);
                        ++currentFrame.InstructionPointer;
                        continue;

                    case VmOpcode.Word_From_Integer:
                        currentFrame.WordSlots[output] =
                            FixedWidthWord.FromInteger(currentFrame.Read(input0), operation.Immediate!.Value);

                        ++currentFrame.InstructionPointer;
                        continue;

                    case VmOpcode.Word_From_Blob:
                        {
                            if (currentFrame.Read(input0).EvaluateIfBlob() is not { } blob)
                            {
                                var jump = operation.Data;

                                if (jump is 0)
                                    throw new InvalidOperationException("Word_From_Blob requires a Pine blob.");

                                currentFrame.InstructionPointer += jump;

                                if (jump < 0 &&
                                    IncrementLoopIterationCountAndEnforceLimits(currentFrame, frameInput) is
                                    { } jumpError)
                                {
                                    return jumpError;
                                }

                                continue;
                            }

                            currentFrame.WordSlots[output] =
                                FixedWidthWord.ReadBlob(blob.Bytes.Span, operation.Immediate!.Value);

                            ++currentFrame.InstructionPointer;
                            continue;
                        }

                    case VmOpcode.Word_To_Integer_Signed:
                    case VmOpcode.Word_To_Integer_Unsigned:
                        currentFrame.WriteResult(
                            output,
                            FixedWidthWord.ToInteger(
                                currentFrame.WordSlots[input0],
                                operation.Immediate!.Value,
                                signed: operation.Opcode == VmOpcode.Word_To_Integer_Signed));

                        continue;

                    case VmOpcode.Word_To_Blob:
                        currentFrame.WriteResult(
                            output,
                            FixedWidthWord.ToBlob(currentFrame.WordSlots[input0], operation.Immediate!.Value));

                        continue;

                    case VmOpcode.Word_Not:
                        currentFrame.WordSlots[output] =
                            ~currentFrame.WordSlots[input0] & FixedWidthWord.Mask(operation.Immediate!.Value);

                        ++currentFrame.InstructionPointer;
                        continue;

                    case VmOpcode.Word_And:
                    case VmOpcode.Word_Or:
                    case VmOpcode.Word_Xor:
                    case VmOpcode.Word_Shift_Left:
                    case VmOpcode.Word_Shift_Right_Unsigned:
                    case VmOpcode.Word_Shift_Right_Signed:
                        {
                            var words = currentFrame.WordSlots;
                            var width = operation.Immediate!.Value;
                            var mask = FixedWidthWord.Mask(width);
                            var left = words[input0];
                            var right = words[input1];

                            words[output] =
                                (operation.Opcode switch
                                {
                                    VmOpcode.Word_And => left & right,
                                    VmOpcode.Word_Or => left | right,
                                    VmOpcode.Word_Xor => left ^ right,

                                    VmOpcode.Word_Shift_Left =>
                                    right >= (ulong)width ? 0 : left << (int)right,

                                    VmOpcode.Word_Shift_Right_Unsigned =>
                                    right >= (ulong)width ? 0 : (left & mask) >> (int)right,

                                    VmOpcode.Word_Shift_Right_Signed =>
                                    FixedWidthWord.ShiftRightSigned(left, right, width),

                                    _ =>
                                    throw new InvalidOperationException("Expected a binary word opcode.")
                                }) & mask;

                            ++currentFrame.InstructionPointer;
                            continue;
                        }

                    case VmOpcode.Bit_And_Generic:
                    case VmOpcode.Bit_Or_Generic:
                    case VmOpcode.Bit_Xor_Generic:
                    case VmOpcode.Bit_Shift_Left_Generic:
                    case VmOpcode.Bit_Shift_Right_Generic:
                        {
                            var input = currentFrame.Read(input0).Evaluate();

                            var result =
                                opcode switch
                                {
                                    VmOpcode.Bit_And_Generic => BuiltinFunction.bit_and(input),
                                    VmOpcode.Bit_Or_Generic => BuiltinFunction.bit_or(input),
                                    VmOpcode.Bit_Xor_Generic => BuiltinFunction.bit_xor(input),

                                    VmOpcode.Bit_Shift_Left_Generic =>
                                    BuiltinFunction.bit_shift_left(input),

                                    VmOpcode.Bit_Shift_Right_Generic =>
                                    BuiltinFunction.bit_shift_right(input),

                                    _ =>
                                    throw new NotImplementedException("Unexpected bit operation: " + opcode)
                                };

                            currentFrame.WriteResult(output, PineValueInProcess.Create(result));
                            continue;
                        }

                    case VmOpcode.Bit_And_Binary:
                        {
                            var right = currentFrame.Read(input1).Evaluate();
                            var left = currentFrame.Read(input0).Evaluate();

                            var resultValue =
                                BuiltinFunctionSpecialized.bit_and(left, right);

                            currentFrame.WriteResult(output, PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case VmOpcode.Bit_And_Const:
                        {
                            var right =
                                operands.Literal(operation.Data)
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var left = currentFrame.Read(input0).Evaluate();

                            var resultValue =
                                BuiltinFunctionSpecialized.bit_and(left, right.Evaluate());

                            currentFrame.WriteResult(output, PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case VmOpcode.Bit_Or_Binary:
                        {
                            var right = currentFrame.Read(input1).Evaluate();
                            var left = currentFrame.Read(input0).Evaluate();

                            var resultValue =
                                BuiltinFunctionSpecialized.bit_or(left, right);

                            currentFrame.WriteResult(output, PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case VmOpcode.Bit_Or_Const:
                        {
                            var right =
                                operands.Literal(operation.Data)
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var left = currentFrame.Read(input0).Evaluate();

                            var resultValue =
                                BuiltinFunctionSpecialized.bit_or(left, right.Evaluate());

                            currentFrame.WriteResult(output, PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case VmOpcode.Bit_Xor_Binary:
                        {
                            var right = currentFrame.Read(input1).Evaluate();
                            var left = currentFrame.Read(input0).Evaluate();

                            var resultValue =
                                BuiltinFunctionSpecialized.bit_xor(left, right);

                            currentFrame.WriteResult(output, PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case VmOpcode.Bit_Not:
                        {
                            var value = currentFrame.Read(input0).Evaluate();

                            var resultValue = BuiltinFunction.bit_not(value);

                            currentFrame.WriteResult(output, PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case VmOpcode.Bit_Shift_Left_Binary:
                        {
                            var shiftValue = currentFrame.Read(input1).Evaluate();
                            var value = currentFrame.Read(input0).Evaluate();

                            PineValue resultValue = PineValue.EmptyList;

                            if (BuiltinFunction.SignedIntegerFromValueRelaxed(shiftValue) is { } shiftCount)
                            {
                                resultValue =
                                    BuiltinFunctionSpecialized.bit_shift_left(shiftCount, value);
                            }

                            currentFrame.WriteResult(output, PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case VmOpcode.Bit_Shift_Left_Const:
                        {
                            var shiftCount =
                                operation.Immediate
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var value = currentFrame.Read(input0).Evaluate();

                            var resultValue =
                                BuiltinFunctionSpecialized.bit_shift_left(shiftCount, value);

                            currentFrame.WriteResult(output, PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case VmOpcode.Bit_Shift_Right_Binary:
                        {
                            var shiftValue = currentFrame.Read(input1);

                            var sourceValue = currentFrame.Read(input0).Evaluate();

                            var resultValue = PineValueInProcess.EmptyList;

                            if (shiftValue.AsInteger() is { } shiftCount)
                            {
                                resultValue =
                                    PineValueInProcess.Create(
                                        BuiltinFunctionSpecialized.bit_shift_right(shiftCount, sourceValue));
                            }

                            currentFrame.WriteResult(output, resultValue);

                            continue;
                        }

                    case VmOpcode.Bit_Shift_Right_Const:
                        {
                            var shiftCount =
                                operation.Immediate
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var value = currentFrame.Read(input0).Evaluate();

                            var resultValue =
                                BuiltinFunctionSpecialized.bit_shift_right(shiftCount, value);

                            currentFrame.WriteResult(output, PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case VmOpcode.Int_Add_Generic:
                        {
                            var listValue = currentFrame.Read(input0).Evaluate();

                            var sumValue = BuiltinFunction.int_add(listValue);

                            currentFrame.WriteResult(output, PineValueInProcess.Create(sumValue));

                            continue;
                        }

                    case VmOpcode.Int_Mul_Generic:
                        {
                            var listValue = currentFrame.Read(input0).Evaluate();

                            var productValue = BuiltinFunction.int_mul(listValue);

                            currentFrame.WriteResult(output, PineValueInProcess.Create(productValue));

                            continue;
                        }

                    case VmOpcode.Clear_Slots:
                        {
                            currentFrame.Slots
                                .AsSpan(operation.Input0, operation.Immediate ?? 0).Clear();

                            currentFrame.InstructionPointer++;

                            continue;
                        }

                    case VmOpcode.Logical_And_Binary:
                        {
                            var right = currentFrame.Read(input1).Evaluate();
                            var left = currentFrame.Read(input0).Evaluate();

                            var resultValue = PineKernelValues.FalseValue;

                            if (left == PineKernelValues.TrueValue && right == PineKernelValues.TrueValue)
                            {
                                resultValue = PineKernelValues.TrueValue;
                            }

                            currentFrame.WriteResult(output, PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case VmOpcode.Blob_Trim_Leading_Zeros:
                        {
                            var minRemainingCount =
                                operation.Immediate
                                ??
                                throw new Exception("Invalid operation form: Missing min remaining count");

                            var blobValue = currentFrame.Read(input0).Evaluate();

                            PineValue resultValue = PineValue.EmptyList;

                            if (blobValue is PineValue.BlobValue blob)
                            {
                                var blobBytes = blob.Bytes.Span;

                                if (minRemainingCount <= blobBytes.Length)
                                {
                                    var sliceStartIndex = 0;

                                    while (sliceStartIndex < blobBytes.Length - minRemainingCount)
                                    {
                                        if (blobBytes[sliceStartIndex] is not 0)
                                        {
                                            break;
                                        }

                                        ++sliceStartIndex;
                                    }

                                    if (sliceStartIndex is 0)
                                    {
                                        resultValue = blobValue;
                                    }
                                    else if (sliceStartIndex < blob.Bytes.Length)
                                    {
                                        var trimmedBytes =
                                            blob.Bytes[sliceStartIndex..];

                                        resultValue = PineValue.Blob(trimmedBytes);
                                    }
                                    else
                                    {
                                        resultValue = PineValue.EmptyBlob;
                                    }
                                }
                            }

                            currentFrame.WriteResult(output, PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case VmOpcode.Is_Blob_Value:
                        {
                            var topmostValue = currentFrame.Read(input0);

                            var isBlob = topmostValue.IsBlob();

                            currentFrame.WriteResult(
                                output,
                                PineValueInProcess.CreateBool(isBlob));

                            continue;
                        }

                    case VmOpcode.Is_List_Value:
                        {
                            var topmostValue = currentFrame.Read(input0);

                            var isList = topmostValue.IsList();

                            currentFrame.WriteResult(
                                output,
                                PineValueInProcess.CreateBool(isList));

                            continue;
                        }

                    case VmOpcode.Slice_Skip_Var_Equal_Const:
                        {
                            var literalValue =
                                operands.Literal(operation.Data)
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var skipCountValue = currentFrame.Read(input1);

                            var slicedValue = currentFrame.Read(input0);

                            var resultValue = false;

                            if (skipCountValue.AsInteger() is { } skipCount)
                            {
                                var skipCountInt =
                                    Math.Max(0, int.CreateSaturating(skipCount));

                                resultValue =
                                    slicedValue.SliceSkipVarEqualConst(
                                        skipCount: skipCountInt,
                                        literal: literalValue.Evaluate());
                            }
                            else
                            {
                                resultValue =
                                    PineValueInProcess.AreEqual(
                                        literalValue,
                                        PineValueInProcess.EmptyList);
                            }

                            currentFrame.WriteResult(
                                output,
                                PineValueInProcess.CreateBool(resultValue));

                            continue;
                        }

                    default:
                        throw new NotImplementedException(
                            "Unexpected VM opcode: " + opcode);
                }
            }
            catch (OperationCanceledException) when (
                hybrid is not null && ReferenceEquals(currentFrame.Specialization, hybrid.Frame) &&
                cancellationToken.IsCancellationRequested)
            {
                return BuildEvaluationError(new EvaluationErrorReason.CancellationRequested());
            }
            catch (Exception e) when (e is not OperationCanceledException || _workProfile is null)
            {
                var errorReport = BuildErrorReport(currentFrame);

                throw new InvalidIntermediateCodeException(
                    e.Message,
                    innerException: e,
                    errorReport);
            }
        }
    }

    private static bool MatchesList(
        PineValueInProcess candidate,
        IReadOnlyList<PineValueInProcess>? prefix,
        int count,
        StackFrame frame,
        InstructionOperands operands,
        in IndexedInstruction operation)
    {
        var prefixCount = prefix?.Count ?? 0;
        var length = prefixCount + count;

        if (!candidate.IsList() || candidate.GetLength() != length)
            return false;

        var direct = candidate.ListItemsOrNull();
        var evaluated = candidate.EvaluatedOrNull as PineValue.ListValue;

        for (var i = 0; i < length; ++i)
        {
            var item = i < prefixCount ? prefix![i] : frame.Read(operands.Input(operation, i - prefixCount));

            if (evaluated is not null && direct is null
            ?
            !PineValueInProcess.AreEqual(item, evaluated.Items.Span[i])
            :
            !PineValueInProcess.AreEqual(item, direct is null ? candidate.GetElementAt(i) : direct[i]))
            {
                return false;
            }
        }

        return true;
    }

    private static Func<PineValue> LoadExpressionValue(PineValue? body, Expression root) =>
        body is null ? () => ExpressionEncoding2026.EncodeExpressionAsValue(root) : () => body;

    private ExpressionTemplatePlan? ResolveExpressionTemplatePlan(
        PineValue templateValue,
        Action reportPlanParse,
        ExpressionInterpreterCounters counters)
    {
        _workProfile?.Count(PineVMWorkProfile.Metric.TemplateCacheProbes);

        var entries = _expressionTemplatePlanCache.Entries;

        if (entries.TryGetValue(templateValue, out var resolution))
        {
            _workProfile?.Count(PineVMWorkProfile.Metric.TemplateCacheHits);

            if (resolution is PineVMExpressionTemplatePlanCache.AwaitingValidation pending &&
                ParseCache.GetValidatedExpression(pending.Code) is not null)
            {
                // The parameterized shape may still have a negative proof. Recognition
                // always retries the exact value when that proof cannot supply a plan.
                resolution = ParseTemplate(templateValue, reportPlanParse, counters);
                entries.TryUpdate(templateValue, resolution, pending);
            }
        }
        else
        {
            _workProfile?.Count(PineVMWorkProfile.Metric.TemplateCacheMisses);

            resolution =
                entries.GetOrAdd(
                    templateValue,
                    static (value, state) => state.Vm.ParseTemplate(value, state.Report, state.Counters),
                    (Vm: this, Report: reportPlanParse, Counters: counters));
        }

        if (resolution.Plan is null)
            _workProfile?.Count(PineVMWorkProfile.Metric.TemplateCacheNullResults);

        return resolution.Plan;
    }

    private PineVMExpressionTemplatePlanCache.Resolution ParseTemplate(
        PineValue value, Action reportPlanParse, ExpressionInterpreterCounters counters)
    {
        _workProfile?.Count(PineVMWorkProfile.Metric.TemplateCacheFactoryRuns);
        reportPlanParse();
        var budgetFailuresBefore = _workProfile?[PineVMWorkProfile.Metric.RecognizerBudgetFailures] ?? 0;
        var plan = ExpressionTemplatePlan.TryParseTemplate(value, ParseCache, out var awaitingValidation);

        if (plan is null && _workProfile is not null)
        {
            _workProfile.Count(
                _workProfile[PineVMWorkProfile.Metric.RecognizerBudgetFailures] > budgetFailuresBefore
                ?
                PineVMWorkProfile.Metric.RecognizerRejectedByBudget
                :
                PineVMWorkProfile.Metric.RecognizerMalformedOrUnsupportedFailures);
        }

        return
            plan is null && awaitingValidation is not null
            ?
            new PineVMExpressionTemplatePlanCache.AwaitingValidation(awaitingValidation)
            :
            new PineVMExpressionTemplatePlanCache.Resolution(plan);
    }

    private Retained DecodeExpression(PineValue expressionValue)
    {
        var decoded = ParseCache.ParseInternalExpressionWithoutResultAllocation(expressionValue);

        // Substitution changes the encoding. Never register malformed code as the identity of a valid tree.
        if (decoded.Error is null)
            _expressionEncodingCache.RegisterParsedEncoding(decoded.Executable, expressionValue);

        return decoded.Executable;
    }

    private record struct DirectContinuation(
        PineValueInProcess EncodedExprValue,
        PineValueInProcess EnvironmentValue,
        EvalWorkCounters EvalWorkCounters);

    private static DirectContinuation? DirectContinuationIfSimpleEnough(
        Expression expression,
        PineValueInProcess envValue)
    {
        if (expression is not Expression.Eval evalExpr)
            return null;

        if (evalExpr.Encoded.EvalCount > 0 || evalExpr.Environment.EvalCount > 0)
            return null;

        var encodedExprValue = EvalDirect(evalExpr.Encoded, envValue);

        if (encodedExprValue is null)
            return null;

        var innerEnvValue = EvalDirect(evalExpr.Environment, envValue);

        if (innerEnvValue is null)
            return null;

        var aggregateEvalWorkCounters =
            EvalWorkCounters.Add(encodedExprValue.Value.evalWorkCounters, innerEnvValue.Value.evalWorkCounters);

        return
            new DirectContinuation(
                EncodedExprValue: encodedExprValue.Value.value,
                EnvironmentValue: innerEnvValue.Value.value,
                EvalWorkCounters: aggregateEvalWorkCounters);
    }

    private static (PineValueInProcess value, EvalWorkCounters evalWorkCounters)? DirectEvalIfSimpleTemplate(
        Expression expression,
        PineValueInProcess envValue)
    {
        var profile = PineVMWorkProfile.Current;
        profile?.DirectTemplates.Recognize(ExpressionConversion.FromCanonicalCached(expression));

        if (expression.EvalCount > 0)
            return null;

        if (expression.BuiltinCount is not 0)
            return null;

        return
            profile is null
            ?
            EvalDirect(expression, envValue)
            :
            profile.DirectTemplates.Apply(ExpressionConversion.FromCanonicalCached(expression), envValue, profile);
    }

    internal static (PineValueInProcess value, EvalWorkCounters evalWorkCounters)? EvalDirect(
        Expression expression,
        PineValueInProcess envValue) =>
        EvalDirect(expression, envValue, preserveConstructorSharing: true);

    internal static (PineValueInProcess value, EvalWorkCounters evalWorkCounters)? EvalDirect(
        Expression expression,
        PineValueInProcess envValue,
        bool preserveConstructorSharing)
    {
        var profile = PineVMWorkProfile.Current;

        if (profile is not null)
        {
            return
                EvalDirectProfiled(
                    expression,
                    envValue,
                    profile,
                    preserveConstructorSharing,
                    expression.EvalCount is 0 && expression.BuiltinCount is 0,
                    CreateDirectConstructorMemo,
                    EvalDirect);
        }

        var evalWorkCounters = new MutableEvalWorkCounters();
        var memo = preserveConstructorSharing ? CreateDirectConstructorMemo(expression) : null;
        var value = EvalDirect(expression, envValue, ref evalWorkCounters, isRoot: true, constructorMemo: memo);
        return value is null ? null : (value, evalWorkCounters.ToImmutable());
    }

    private readonly record struct DirectConstructorMemoEntry(
        PineValueInProcess Value, long Instructions, long Lists, long ListItems);

    private static Dictionary<Expression, DirectConstructorMemoEntry>? CreateDirectConstructorMemo(
        Expression expression)
    {
        if (expression is not Expression.List list ||
            expression.EvalCount is not 0 ||
            expression.BuiltinCount is not 0 ||
            expression.ConditionCount is not 0)
        {
            return null;
        }

        // Flat, small constructors need no tracking unless a child reference actually repeats.
        if (list.MaxDepth <= 1 && list.Items.Count <= 4)
        {
            for (var i = 0; i < list.Items.Count; ++i)
            {
                for (var j = 0; j < i; ++j)
                {
                    if (ReferenceEquals(list.Items[i], list.Items[j]))
                        return new(ReferenceEqualityComparer.Instance);
                }
            }

            return null;
        }

        return new(ReferenceEqualityComparer.Instance);
    }

    private delegate PineValueInProcess? DirectEvaluator<TExpression>(
        TExpression expression,
        PineValueInProcess environment,
        ref MutableEvalWorkCounters counters,
        HashSet<TExpression>? references,
        bool isRoot,
        bool underRepeatFrontier,
        Dictionary<TExpression, DirectConstructorMemoEntry>? constructorMemo)
        where TExpression : class;

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static (PineValueInProcess value, EvalWorkCounters evalWorkCounters)? EvalDirectProfiled<TExpression>(
        TExpression expression,
        PineValueInProcess envValue,
        PineVMWorkProfile profile,
        bool preserveConstructorSharing,
        bool constructorEligible,
        Func<TExpression, Dictionary<TExpression, DirectConstructorMemoEntry>?> createMemo,
        DirectEvaluator<TExpression> evaluate)
        where TExpression : class
    {
        profile.Count(PineVMWorkProfile.Metric.EvalDirectCalls);
        profile.Checkpoint(force: true);
        HashSet<TExpression>? references = null;
        PineVMWorkProfile.ConstructorOpportunities previousOpportunities = default;

        profile.Count(
            constructorEligible
            ?
            PineVMWorkProfile.Metric.ConstructorEligibleInvocations
            :
            PineVMWorkProfile.Metric.ConstructorIneligibleInvocations);

        if (constructorEligible)
            previousOpportunities = profile.BeginConstructorInvocation();

        var evalWorkCounters = new MutableEvalWorkCounters();

        var completed = false;
        bool? resultAlreadyMaterialized = null;

        try
        {
            if (profile is { ReferenceCapacity: > 0 } && constructorEligible)
            {
                var allocatedBefore = GC.GetAllocatedBytesForCurrentThread();
                references = new HashSet<TExpression>(ReferenceEqualityComparer.Instance);

                profile.Count(
                    PineVMWorkProfile.Metric.TrackingAllocatedBytes,
                    GC.GetAllocatedBytesForCurrentThread() - allocatedBefore);

                profile.Count(PineVMWorkProfile.Metric.TrackingSets);
            }

            PineValueInProcess? value;

            if (constructorEligible)
            {
                profile.BeginConstructorBody();

                try
                {
                    var memo =
                        preserveConstructorSharing && profile.PreserveConstructorSharing
                        ?
                        createMemo(expression)
                        :
                        null;

                    value =
                        evaluate(
                            expression,
                            envValue,
                            ref evalWorkCounters,
                            references,
                            isRoot: true,
                            underRepeatFrontier: false,
                            constructorMemo: memo);
                }
                finally
                {
                    profile.EndConstructorBody();
                }
            }
            else
            {
                value =
                    evaluate(
                        expression,
                        envValue,
                        ref evalWorkCounters,
                        references,
                        isRoot: true,
                        underRepeatFrontier: false,
                        constructorMemo: null);
            }

            if (value is null)
                return null;

            completed = true;
            resultAlreadyMaterialized = value.EvaluatedOrNull is not null;
            var snapshot = evalWorkCounters.ToImmutable();

            return (value, snapshot);
        }
        finally
        {
            if (constructorEligible)
            {
                profile.EndConstructorInvocation(
                    previousOpportunities,
                    completed,
                    resultAlreadyMaterialized,
                    completed ? evalWorkCounters.ToImmutable() : null);
            }
        }
    }

    private record struct MutableEvalWorkCounters(
        long InvocationCount,
        long BuildListCount,
        long LoopIterationCount,
        long InstructionCount,
        long BuildListItemCount = 0)
    {
        public readonly EvalWorkCounters ToImmutable() =>
            new(
                InvocationCount,
                BuildListCount,
                LoopIterationCount,
                InstructionCount,
                BuildListItemCount: BuildListItemCount);
    }

    private static PineValueInProcess EvaluateGenericEquality(PineValueInProcess input)
    {
        if (input.IsBlob())
            return PineValueInProcess.Create(BuiltinFunction.equal(input.Evaluate()));

        var length = input.GetLength();

        if (length < 2)
            return PineValueInProcess.KernelTrueValue;

        var first = input.GetElementAt(0);

        for (var i = 1; i < length; ++i)
        {
            if (!PineValueInProcess.AreEqual(first, input.GetElementAt(i)))
                return PineValueInProcess.KernelFalseValue;
        }

        return PineValueInProcess.KernelTrueValue;
    }

    private static PineValueInProcess? EvalDirect(
        Expression expression,
        PineValueInProcess envValue,
        ref MutableEvalWorkCounters evalWorkCounters,
        HashSet<Expression>? references = null,
        bool isRoot = false,
        bool underRepeatFrontier = false,
        Dictionary<Expression, DirectConstructorMemoEntry>? constructorMemo = null)
    {
        var profile = PineVMWorkProfile.Current;
        // Prune only the counterfactual estimate's overlapping frontiers, never actual evaluation.
        var pruned = profile?.DirectEntry(expression, references, isRoot, underRepeatFrontier) ?? false;

        if (constructorMemo is not null && constructorMemo.TryGetValue(expression, out var cached))
        {
            evalWorkCounters.InstructionCount += cached.Instructions;
            evalWorkCounters.BuildListCount += cached.Lists;
            evalWorkCounters.BuildListItemCount += cached.ListItems;
            profile?.DirectConstructorMemoHit(expression);
            return cached.Value;
        }

        evalWorkCounters.InstructionCount++;

        if (expression is Expression.Litral literal)
        {
            profile?.Count(PineVMWorkProfile.Metric.LiteralWrapperCalls);
            var wrappersBefore = pruned ? profile![PineVMWorkProfile.Metric.WrapperAllocations] : 0;
            var result = PineValueInProcess.Create(literal.Value);

            if (pruned)
            {
                var wrappers = profile![PineVMWorkProfile.Metric.WrapperAllocations] - wrappersBefore;

                profile.CountConstructorOpportunity(
                    PineVMWorkProfile.Metric.ConstructorFrontierAvoidableWrappers,
                    wrappers);

                profile.CountConstructorOpportunity(
                    PineVMWorkProfile.Metric.ConstructorFrontierAvoidableLiteralWrappers,
                    wrappers);
            }

            constructorMemo?.Add(expression, new(result, 1, 0, 0));
            return result;
        }

        if (expression is Expression.List listExpr)
        {
            var instructionsBefore = evalWorkCounters.InstructionCount - 1;
            var listsBefore = evalWorkCounters.BuildListCount;
            var listItemsBefore = evalWorkCounters.BuildListItemCount;
            var pureConstructor = constructorMemo is not null;
            evalWorkCounters.BuildListCount++;
            evalWorkCounters.BuildListItemCount += listExpr.Items.Count;
            var items = new PineValueInProcess[listExpr.Items.Count];
            profile?.Count(PineVMWorkProfile.Metric.EvalDirectListArrays);
            profile?.Count(PineVMWorkProfile.Metric.EvalDirectListItems, items.Length);
            profile?.ChildArray(items.Length);

            if (pruned)
            {
                profile!.CountConstructorOpportunity(PineVMWorkProfile.Metric.ConstructorFrontierAvoidableListArrays);

                profile.CountConstructorOpportunity(
                    PineVMWorkProfile.Metric.ConstructorFrontierAvoidableListItems,
                    items.Length);
            }

            for (var i = 0; i < items.Length; ++i)
            {
                var itemExpr = listExpr.Items[i];

                var itemValue =
                    EvalDirect(
                        itemExpr,
                        envValue,
                        ref evalWorkCounters,
                        references,
                        underRepeatFrontier: pruned,
                        constructorMemo: constructorMemo);

                if (itemValue is null)
                {
                    return null;
                }

                items[i] = itemValue;
                // Labels (including their ancestors) are deliberately outside the memoized grammar.
                pureConstructor = pureConstructor && constructorMemo!.ContainsKey(itemExpr);
            }

            var wrappersBefore = pruned ? profile![PineVMWorkProfile.Metric.WrapperAllocations] : 0;
            var result = PineValueInProcess.CreateList(items);

            if (pruned)
            {
                var wrappers = profile![PineVMWorkProfile.Metric.WrapperAllocations] - wrappersBefore;

                profile.CountConstructorOpportunity(
                    PineVMWorkProfile.Metric.ConstructorFrontierAvoidableWrappers,
                    wrappers);

                profile.CountConstructorOpportunity(
                    PineVMWorkProfile.Metric.ConstructorFrontierAvoidableListWrappers,
                    wrappers);
            }

            if (pureConstructor)
            {
                constructorMemo!.Add(
                    expression,
                    new(
                        result,
                        evalWorkCounters.InstructionCount - instructionsBefore,
                        evalWorkCounters.BuildListCount - listsBefore,
                        evalWorkCounters.BuildListItemCount - listItemsBefore));
            }

            return result;
        }

        if (expression is Expression.Conditional conditionalExpr)
        {
            var conditionValue =
                EvalDirect(
                    conditionalExpr.Condition,
                    envValue,
                    ref evalWorkCounters,
                    references,
                    underRepeatFrontier: pruned);

            if (conditionValue is null)
            {
                return null;
            }

            if (PineValueInProcess.AreEqual(conditionValue, PineValueInProcess.KernelTrueValue))
            {
                return
                    EvalDirect(
                        conditionalExpr.TrueBranch,
                        envValue,
                        ref evalWorkCounters,
                        references,
                        underRepeatFrontier: pruned);
            }
            else
            {
                return
                    EvalDirect(
                        conditionalExpr.FalseBranch,
                        envValue,
                        ref evalWorkCounters,
                        references,
                        underRepeatFrontier: pruned);
            }
        }

        if (expression is Expression.Environment)
        {
            constructorMemo?.Add(expression, new(envValue, 1, 0, 0));
            return envValue;
        }

        if (expression is Expression.Builtin builtinExpr)
        {
            if (builtinExpr.Function is nameof(BuiltinFunction.length))
            {
                var inputValue = EvalDirect(builtinExpr.Input, envValue, ref evalWorkCounters);

                if (inputValue is null)
                    return null;

                return PineValueInProcess.CreateInteger(inputValue.GetLength());
            }

            if (builtinExpr.Function is nameof(BuiltinFunction.equal))
            {
                if (builtinExpr.Input is Expression.List equalInputList)
                {
                    if (equalInputList.Items.Count < 2)
                        return PineValueInProcess.KernelTrueValue;

                    if (EvalDirect(equalInputList.Items[0], envValue, ref evalWorkCounters) is not { } firstItemValue)
                        return null;

                    for (var i = 1; i < equalInputList.Items.Count; ++i)
                    {
                        if (EvalDirect(equalInputList.Items[i], envValue, ref evalWorkCounters) is
                            not { } nextItemValue)
                        {
                            return null;
                        }

                        if (!PineValueInProcess.AreEqual(firstItemValue, nextItemValue))
                            return PineValueInProcess.KernelFalseValue;
                    }

                    return PineValueInProcess.KernelTrueValue;
                }

                {
                    var inputValue = EvalDirect(builtinExpr.Input, envValue, ref evalWorkCounters);

                    if (inputValue is null)
                        return null;

                    return EvaluateGenericEquality(inputValue);
                }
            }

            if (builtinExpr.Function is nameof(BuiltinFunction.head))
            {
                if (builtinExpr.Input is Expression.Builtin innerBuiltinExpr &&
                    innerBuiltinExpr.Function is nameof(BuiltinFunction.skip))
                {
                    if (innerBuiltinExpr.Input is Expression.List skipInputListExpr)
                    {
                        if (skipInputListExpr.Items.Count is not 2)
                            return null;

                        System.Numerics.BigInteger? skipCount = null;

                        if (skipInputListExpr.Items[0] is Expression.Litral skipCountLiteral)
                        {
                            skipCount = BuiltinFunction.SignedIntegerFromValueRelaxed(skipCountLiteral.Value);
                        }

                        if (!skipCount.HasValue)
                        {
                            if (EvalDirect(skipInputListExpr.Items[0], envValue, ref evalWorkCounters) is
                                { } skipInputValue)
                            {
                                skipCount = skipInputValue.AsInteger();
                            }
                        }

                        if (skipCount.HasValue)
                        {
                            if (EvalDirect(skipInputListExpr.Items[1], envValue, ref evalWorkCounters) is
                                { } skipSubjectValue)
                            {
                                if (skipCount <= 0)
                                {
                                    return PineValueInProcess.Head(skipSubjectValue);
                                }

                                return skipSubjectValue.GetElementAt(int.CreateSaturating(skipCount.Value));
                            }
                        }
                    }
                    else
                    {
                        if (EvalDirect(innerBuiltinExpr.Input, envValue, ref evalWorkCounters) is { } skipInputValue)
                        {
                            var skipInputLength = skipInputValue.GetLength();

                            if (skipInputLength is 2)
                            {
                                var skipCountValue = skipInputValue.GetElementAt(0);

                                if (skipCountValue.AsInteger() is { } skipCount)
                                {
                                    if (skipInputValue.GetElementAt(1) is { } skipSubjectValue)
                                    {
                                        if (skipCount <= 0)
                                        {
                                            return PineValueInProcess.Head(skipSubjectValue);
                                        }

                                        return skipSubjectValue.GetElementAt(int.CreateSaturating(skipCount));
                                    }
                                }
                            }
                        }
                    }
                }

                var inputValue = EvalDirect(builtinExpr.Input, envValue, ref evalWorkCounters);

                if (inputValue is null)
                    return null;

                return PineValueInProcess.Head(inputValue);
            }

            if (builtinExpr.Function is nameof(BuiltinFunction.skip))
            {
                var inputValue = EvalDirect(builtinExpr.Input, envValue, ref evalWorkCounters);

                if (inputValue is null)
                    return null;

                if (!inputValue.IsList() || inputValue.GetLength() is not 2)
                    return PineValueInProcess.EmptyList;

                var skipCount = inputValue.GetElementAt(0).AsInteger();

                if (!skipCount.HasValue)
                    return PineValueInProcess.EmptyList;

                var source = inputValue.GetElementAt(1);

                if (skipCount.Value <= 0)
                    return source;

                if (int.MaxValue < skipCount.Value)
                    return null;

                return PineValueInProcess.Skip((int)skipCount.Value, source);
            }

            if (builtinExpr.Function is nameof(BuiltinFunction.take))
            {
                var inputValue = EvalDirect(builtinExpr.Input, envValue, ref evalWorkCounters);

                if (inputValue is null)
                    return null;

                if (!inputValue.IsList() || inputValue.GetLength() is not 2)
                    return PineValueInProcess.EmptyList;

                var takeCount = inputValue.GetElementAt(0).AsInteger();

                if (!takeCount.HasValue)
                    return PineValueInProcess.EmptyList;

                var source = inputValue.GetElementAt(1);

                if (takeCount.Value <= 0)
                {
                    return
                        source.IsBlob()
                        ?
                        PineValueInProcess.EmptyBlob
                        :
                        PineValueInProcess.EmptyList;
                }

                if (int.MaxValue < takeCount.Value)
                    return source;

                return PineValueInProcess.Take((int)takeCount.Value, source);
            }

            if (builtinExpr.Function is nameof(BuiltinFunction.concat))
            {
                if (builtinExpr.Input is Expression.List concatList && concatList.Items.Count is 2)
                {
                    if (EvalDirect(concatList.Items[0], envValue, ref evalWorkCounters) is { } leftValue &&
                        EvalDirect(concatList.Items[1], envValue, ref evalWorkCounters) is { } rightValue)
                    {
                        return PineValueInProcess.ConcatBinary(leftValue, rightValue);
                    }
                }

                var inputValue = EvalDirect(builtinExpr.Input, envValue, ref evalWorkCounters);

                if (inputValue is null)
                    return null;

                return PineValueInProcess.Concat(inputValue);
            }

            if (builtinExpr.Function is nameof(BuiltinFunction.int_add))
            {
                var inputValue = EvalDirect(builtinExpr.Input, envValue, ref evalWorkCounters);

                if (inputValue is null)
                    return null;

                return PineValueInProcess.Create(BuiltinFunction.int_add(inputValue.Evaluate()));
            }

            if (builtinExpr.Function is nameof(BuiltinFunction.int_mul))
            {
                var inputValue = EvalDirect(builtinExpr.Input, envValue, ref evalWorkCounters);

                if (inputValue is null)
                    return null;

                return PineValueInProcess.Create(BuiltinFunction.int_mul(inputValue.Evaluate()));
            }

            return null;
        }

        if (expression is Expression.Label stringTagExpr)
        {
            return
                EvalDirect(
                    stringTagExpr.Tagged,
                    envValue,
                    ref evalWorkCounters,
                    references,
                    underRepeatFrontier: pruned);
        }

        return null;
    }
}

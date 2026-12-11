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
        public DirectInterpreterCounters Counters { get; } = new();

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

        CompilationConfiguration =
            new(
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

        _staticDispatchCache = expressionCompilationCache.GetStaticDispatch(CompilationConfiguration);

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
        System.Threading.CancellationToken cancellationToken)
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
                cancellationToken);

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
        var storageCount = checked(instructions.LocalsCount + instructions.MaxStackUsage);

        var storage =
            storageCount is 0 ? [] : new PineValueInProcess[storageCount];

        var localsValues = storage.AsMemory(0, instructions.LocalsCount);

        for (var i = 0; i < stackFrameInput.Arguments.Count; ++i)
        {
            localsValues.Span[i] = stackFrameInput.Arguments[i];
        }

        return
            new StackFrame(
                expressionValue,
                identity,
                instructions,
                InputValues: stackFrameInput,
                StackValues:
                new Memory<PineValueInProcess?>(storage, instructions.LocalsCount, instructions.MaxStackUsage),
                LocalsValues: localsValues,
                ProfilingBaseline: profilingBaseline,
                Specialization: null);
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

        if (TryGetExpressionEntry(key, out var cachedCompilation))
            return cachedCompilation;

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
                    var legacy = _getOrAddLegacyCompilation?.Invoke(rootExpression, Compile);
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
                reducedExpressionCache: _reducedExpressionCache,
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
                trySpecializedCallRegion:
                options.InlineCallRegionBudget > 0 && options.EnableDirectInvocation &&
                options.EnableTailRecursionOptimization && !options.DisableReduction
                ?
                (target, constraint) => TryCompileCallRegion(target, constraint, configuration, parseCache, encodings)
                :
                null);
    }

    private static InternalExpressionCompilation.StaticFunction? TryCompileCallRegion(
        Retained expression,
        PineValueClass constraint,
        ExpressionCompilationConfiguration configuration,
        PineVMParseCache parseCache,
        PineVMExpressionEncodingCache encodings)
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
                reducedExpressionCache: null,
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
                inlineCallRegionBudget: options.InlineCallRegionBudget,
                // Return-shape inference can traverse callees beyond the CFG region's budget.
                // Internal jumps don't need an inter-frame return layout.
                useCanonicalReturns: true);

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
                new(
                    () => new StackFrameInstructions(parameters, graph.LowerToStackInstructions(), constraint, returns)));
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
        ExpressionTemplatePlan plan,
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
    /// Maximum number of loop iterations (backward jumps) allowed before the evaluation returns an error.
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
        ReportEnteredStackFrame? reportEnteredStackFrame = null) =>
        EvaluateExpressionOnCustomStack(
            rootExpression,
            rootEnvironment,
            config,
            reportEnteredStackFrame,
            cancellationToken: default);

    /// <summary>
    /// Evaluates an expression with cooperative cancellation.
    /// </summary>
    public Result<EvaluationError, EvaluationReport> EvaluateExpressionOnCustomStack(
        Expression rootExpression,
        PineValue rootEnvironment,
        EvaluationConfig config,
        System.Threading.CancellationToken cancellationToken) =>
        EvaluateExpressionOnCustomStack(
            rootExpression,
            rootEnvironment,
            config,
            reportEnteredStackFrame: null,
            cancellationToken);

    /// <summary>
    /// Evaluates an expression with per-frame reporting and cooperative cancellation.
    /// </summary>
    public Result<EvaluationError, EvaluationReport> EvaluateExpressionOnCustomStack(
        Expression rootExpression,
        PineValue rootEnvironment,
        EvaluationConfig config,
        ReportEnteredStackFrame? reportEnteredStackFrame,
        System.Threading.CancellationToken cancellationToken) =>
        EvaluateInternalExpressionOnCustomStack(
            rootExpression,
            rootEnvironment,
            config,
            reportEnteredStackFrame,
            cancellationToken);

    private Result<EvaluationError, EvaluationReport> EvaluateInternalExpressionOnCustomStack(
        Expression canonicalRootExpression,
        PineValue rootEnvironment,
        EvaluationConfig config,
        ReportEnteredStackFrame? reportEnteredStackFrame,
        System.Threading.CancellationToken cancellationToken)
    {
        using var workScope =
            PineVMWorkProfile.EnterEvaluation(_workProfile, cancellationToken, _expressionTemplatePlanCache);

        _workProfile?.Checkpoint(force: true);

        long instructionCount = 0;
        long invocationCount = 0;
        long loopIterationCount = 0;
        long evalCount = 0;
        long buildListCount = 0;
        long buildListItemCount = 0;
        var planParsingCounters = new DirectInterpreterCounters();
        var materializationAccounting = new DeferredTemplateMaterializationAccounting();

        using var materializationScope =
            PineValueInProcess.UseTemplateMaterializationReporter(materializationAccounting.ReportMaterialization);

        long stackFrameCount = 0;
        long stackFrameReplaceCount = 0;
        long lastCacheEntryInstructionCount = 0;
        long lastCacheEntryEvalCount = 0;
        long tailLoopIterationCount = 0;
        long expressionTemplatePlanParseCount = 0;
        long deferredTemplateValueAllocationCount = 0;
        long templateDirectInvocationCount = 0;
        long templateConsolidatedEvalCount = 0;

        // Host-supplied instructions or continuations need not implement canonical Pine.
        var canRetryByDemand = _expressionCompilationOverrides is null;
        EvalWorkCountersByOrigin? recoveredOrigins = null;

        EvalWorkCountersByOrigin CurrentCountersByOrigin() =>
            recoveredOrigins ??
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

        EvalWorkCounters CurrentVmCounters() =>
            new(
                InstructionCount: instructionCount,
                InvocationCount: invocationCount,
                BuildListCount: buildListCount,
                BuildListItemCount: buildListItemCount,
                LoopIterationCount: loopIterationCount,
                DeferredTemplateValueAllocationCount: deferredTemplateValueAllocationCount,
                TemplateDirectInvocationCount: templateDirectInvocationCount,
                TemplateConsolidatedEvalCount: templateConsolidatedEvalCount);

        EvaluationError BuildEvaluationError(EvaluationErrorReason reason)
        {
            if (!canRetryByDemand || reason is not EvaluationErrorReason.ParseExpressionFailed)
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

        EvaluationError BuildParseExpressionError(
            string parseError,
            PineValue expressionValue,
            PineValueInProcess environmentValue) =>
            BuildEvaluationError(
                new EvaluationErrorReason.ParseExpressionFailed(
                    ParseError: parseError,
                    ExpressionValue: expressionValue,
                    EnvironmentValue: environmentValue));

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

        EvaluationError? IncrementLoopIterationCountAndEnforceLimits(StackFrame frame, StackFrameInput frameInput)
        {
            loopIterationCount++;
            frame.LoopIterationCount++;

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

        Result<EvaluationError, EvaluationReport> ResolveFailure(EvaluationError error)
        {
            if (!canRetryByDemand || error.Reason is not EvaluationErrorReason.ParseExpressionFailed)
                return error;

            var demand =
                new DemandEvaluator(
                    config,
                    cancellationToken,
                    new() { InvocationCount = 1 },
                    priorWork: error.Counters);

            var result = demand.Evaluate(canonicalRootExpression, rootEnvironment);
            var origins = EvalWorkCountersByOrigin.Add(error.CountersByOrigin, new(demand.Counters, default, default));
            recoveredOrigins = origins;

            if (result is Result<EvaluationErrorReason, PineValue>.Err failed)
            {
                ReportStopped(failed.Value);
                return error with { Reason = failed.Value, Counters = origins.Total, CountersByOrigin = origins };
            }

            if (result is not Result<EvaluationErrorReason, PineValue>.Ok success)
                throw new NotImplementedException("Unexpected demand evaluation result: " + result.GetType().Name);

            if (_reportEvaluationEvent is not null)
            {
                while (stack.TryPeek(out var frame))
                {
                    FireEvaluationEvent(EvaluationEventKind.FrameExited, frame);
                    stack.Pop();
                }
            }

            return
                new EvaluationReport(
                    ExpressionIdentity.FromCanonical(canonicalRootExpression),
                    StackFrameInput.GenericFromEnvironmentValue(rootEnvironment),
                    origins.Total,
                    PineValueInProcess.Create(success.Value),
                    ExpressionStackTrace: [])
                {
                    CountersByOrigin = origins
                };
        }

        if (CheckCancellation() is { } initialCancellationError)
        {
            return initialCancellationError;
        }

        var rootExpression = ExpressionConversion.FromCanonicalCached(canonicalRootExpression);

        var rootInstructions =
            GetExpressionEntry(rootExpression)
            .Compilation
            .SelectInstructionsForEnvironment(PineValueInProcess.Create(rootEnvironment));

        var rootStackFrameInput =
            StackFrameInput.FromEnvironmentValue(
                environmentValue: rootEnvironment,
                parameters: rootInstructions.Parameters,
                environmentConstraint: rootInstructions.TrackEnvConstraint);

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

                var alwaysCache =
                    expressionValue is not null &&
                    _invocationCacheConfiguration.AlwaysCacheExpressions.Contains(expressionValue);

                var precompiledDelegate =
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
                    canRetryByDemand = false;
                    var precompiledResult = precompiledDelegate();

                    switch (precompiledResult)
                    {
                        case PrecompiledResult.FinalValue finalValue:

                            stackFrameCount += finalValue.StackFrameCount;

                            currentFrame.ReturnFromChildFrame(PineValueInProcess.Create(finalValue.Value));

                            return null;

                        case PrecompiledResult.ContinueEval continueEval:
                            {
                                if (IncrementInvocationCountAndEnforceLimits() is { } limitError)
                                {
                                    return limitError;
                                }

                                var contParseResult = ParseExpression(continueEval.ExpressionValue);

                                if (contParseResult.IsErrOrNull() is { } contParseErr)
                                {
                                    return
                                        BuildParseExpressionError(
                                            contParseErr,
                                            continueEval.ExpressionValue,
                                            PineValueInProcess.Create(continueEval.EnvironmentValue));
                                }

                                if (contParseResult.IsOkOrNull() is not { } contParseOk)
                                {
                                    throw new NotImplementedException(
                                        "Unexpected result type: " + contParseResult.GetType().FullName);
                                }

                                expressionValue = continueEval.ExpressionValue;
                                expression = contParseOk;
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
                    if (expressionValue is not null &&
                        CompilationConfiguration.NativeLeafTargets.Contains(expressionValue))
                    {
                        var cache = alwaysCache ? _invocationCache : null;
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
                                currentFrame.ReturnFromChildFrame(fromCache.Materialize());
                                return null;
                            }
                        }

                        _reportEnterPrecompiledLeaf?.Invoke(expressionValue, environmentValue);

                        PineValueInProcess? valueComputedInLeaf;

                        try
                        {
                            valueComputedInLeaf =
                                _cancellablePrecompiledLeaves?.TryGetValue(expressionValue, out var cancellableLeaf) is true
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
                        catch (ParseExpressionException failure)
                        {
                            _reportExitPrecompiledLeaf?.Invoke(expressionValue, environmentValue, null);
                            return BuildParseExpressionError(failure.Message, expressionValue, environmentValue);
                        }

                        _reportExitPrecompiledLeaf?.Invoke(expressionValue, environmentValue, valueComputedInLeaf);

                        if (valueComputedInLeaf is { } computedValue)
                        {
                            if (cache?.ShouldAdmitExpression(expressionValue) is true)
                            {
                                OfferInvocationResult(cache, leafKey ?? BuildLeafKey(), computedValue);
                            }

                            currentFrame.ReturnFromChildFrame(computedValue);

                            return null;
                        }
                    }

                    if (!alwaysCache &&
                        !TryGetExpressionEntry(CompilationKey(expression), out _) &&
                        !(_expressionCompilationOverrides?.ContainsKey(expression) ?? false))
                    {
                        if (!_disableDirectContinueForSimpleEval &&
                            DirectContinuationIfSimpleEnough(expression, environmentValue) is { } directContResult)
                        {
                            var encodedExprValueMaterialized = directContResult.EncodedExprValue.Evaluate();

                            var contParseResult = ParseExpression(encodedExprValueMaterialized);

                            if (contParseResult.IsErrOrNull() is { } contParseErr)
                            {
                                return
                                    BuildParseExpressionError(
                                        contParseErr,
                                        encodedExprValueMaterialized,
                                        environmentValue);
                            }

                            if (contParseResult.IsOkOrNull() is not { } contParseOk)
                            {
                                throw new NotImplementedException(
                                    "Unexpected result type: " + contParseResult.GetType().FullName);
                            }

                            buildListCount += directContResult.EvalWorkCounters.BuildListCount;
                            buildListItemCount += directContResult.EvalWorkCounters.BuildListItemCount;
                            invocationCount += directContResult.EvalWorkCounters.InvocationCount + 1;
                            loopIterationCount += directContResult.EvalWorkCounters.LoopIterationCount;
                            instructionCount += directContResult.EvalWorkCounters.InstructionCount;

                            if (EnforceCountLimits() is { } quotaError)
                            {
                                return quotaError;
                            }

                            expressionValue = encodedExprValueMaterialized;
                            expression = contParseOk;
                            environmentValue = directContResult.EnvironmentValue;

                            continue;
                        }

                        if (!_disableDirectEvalForSimpleTemplate &&
                            currentFrame.StackValues.Length > 0 &&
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

                            currentFrame.PushInstructionResult(directEvalResult.value);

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
                        reportPlanParse: () => ++expressionTemplatePlanParseCount,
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

            var combinedEnvironments =
                AppendEnvironment(existingEnvironments, environment);

            if (combinedEnvironments.Count < plan!.EnvironmentCount)
            {
                ++templateConsolidatedEvalCount;

                stack.Peek().ReturnFromChildFrame(
                    CreateDeferredTemplateValue(plan, combinedEnvironments));

                return null;
            }

            if (IncrementInvocationCountAndEnforceLimits() is { } limitError)
                return limitError;

            if (plan.ElidesTerminalEval)
                ++templateConsolidatedEvalCount;

            return InvokeTemplateDirectly(plan, combinedEnvironments, replaceCurrentFrame);
        }

        (StackFrameInstructions instructions, StackFrameInput input) ProjectTemplateInput(
            ExpressionTemplatePlan plan,
            IReadOnlyList<PineValueInProcess> environments)
        {
            var compilation = GetExpressionEntry(plan.RetainedTerminalExpression).Compilation;

            var instructions =
                compilation.Specialized.Count is 0 &&
                _selectPrecompiled is null &&
                !(_expressionCompilationOverrides?.ContainsKey(plan.RetainedTerminalExpression) ?? false)
                ?
                _staticDispatchCache.Templates.GetValue(
                    plan,
                    key => PrepareTemplateCompilation(
                        key,
                        CreateStaticDispatchCompilation(key.RetainedTerminalExpression, []))).Value
                ?? compilation.Generic
                :
                compilation.SelectInstructionsForTemplate(plan.TerminalEnvironmentRecipe, environments);

            var prepared = PreparedTemplateInput.Get(instructions, plan.TerminalEnvironmentRecipe);
            return (instructions, prepared.Instantiate(environments));
        }

        (PineValueInProcess? environment, Func<PrecompiledResult>? selected) SelectTemplateNative(
            ExpressionTemplatePlan plan,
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
            ExpressionTemplatePlan plan,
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

            var profilingBaseline =
                replaceCurrentFrame
                ?
                currentFrame.ProfilingBaseline
                :
                new StackFrameProfilingBaseline(
                    BeginCountersByOrigin: CurrentCountersByOrigin(),
                    BeginEvalCount: evalCount,
                    BeginStackFrameCount: stackFrameCount);

            var continuationFrame =
                new StackFrame(
                    ExpressionValue: null,
                    Identity: currentFrame.Identity,
                    Instructions: null,
                    InputValues: null,
                    StackValues: Memory<PineValueInProcess?>.Empty,
                    LocalsValues: Memory<PineValueInProcess>.Empty,
                    ProfilingBaseline: profilingBaseline,
                    Specialization:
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
                (currentFrame.StackValues.Length > 0 ||
                _invocationCacheConfiguration.AlwaysCacheExpressions.Contains(expressionValue)) &&
                _invocationCache is { } invocationCache &&
                invocationCache.MayContainExpression(expressionValue))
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

            var newFrameProfilingBaseline =
                replaceCurrentFrame
                ?
                stack.Peek().ProfilingBaseline
                :
                new StackFrameProfilingBaseline(
                    BeginCountersByOrigin: CurrentCountersByOrigin(),
                    BeginEvalCount: evalCount,
                    BeginStackFrameCount: stackFrameCount);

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
                parent.ReturnFromChildFrame(result.Materialize());
                return;
            }

            var parentInstructions =
                parent.Instructions ?? throw new InvalidOperationException("Missing parent frame instructions.");

            var instruction = parentInstructions.Instructions[parent.InstructionPointer];

            if (instruction.Kind is StackInstructionKind.Invoke_StackFrame_Const &&
                instruction.OptimizedInvocation is { } direct)
            {
                var count = direct.ReturnLayout.SlotCount;
                result.CopyTo(direct.ReturnLayout, parent.StackValues.Span.Slice(parent.StackPointer, count));
                parent.StackPointer += count;
                parent.InstructionPointer++;
            }
            else
                parent.ReturnFromChildFrame(result.Materialize());
        }

        void OfferInvocationResult(IInvocationCacheAccess cache, EvalCacheEntryKey key, InvocationResult result)
        {
            using var cause = _workProfile?.WithCause(PineVMWorkProfile.MaterializationCause.InvocationCache);

            if (cache.TryAddResult(key, result))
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
                    instructionCount -
                    currentFrame.ProfilingBaseline.BeginCountersByOrigin.VirtualMachine.InstructionCount;

                var frameEvalCount = evalCount - currentFrame.ProfilingBaseline.BeginEvalCount;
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
                        Identity: _expressionEncodingCache.GetIdentity(rootExpression),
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
                        InstructionPointer: frame.InstructionPointer);
            }

            return stackTrace;
        }

        if (BuildAndPushStackFrame(
            expressionValue: null,
            rootExpression,
            rootInstructions,
            rootStackFrameInput,
            replaceCurrentFrame: false) is { } rootStackDepthError)
        {
            return rootStackDepthError;
        }

        static ExecutionErrorReport BuildErrorReport(StackFrame stackFrame)
        {
            return
                new(
                    Identity: stackFrame.Identity,
                    InputValues: stackFrame.InputValues,
                    Instructions: stackFrame.Instructions,
                    FrameInstructionPointer: stackFrame.InstructionPointer);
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
                            return ResolveFailure(error);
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

                            if (TryEvaluateTemplate(
                                continueEval.ExpressionValue,
                                continueEval.EnvironmentValue,
                                replaceCurrentFrame: false,
                                out var evaluated) is { } templateError)
                            {
                                return ResolveFailure(templateError);
                            }

                            if (evaluated)
                                continue;

                            if (IncrementInvocationCountAndEnforceLimits() is { } limitError)
                            {
                                return limitError;
                            }
                        }

                        var expressionValue = continueEval.ExpressionValue.Evaluate();
                        var parseResult = ParseExpression(expressionValue);

                        if (parseResult.IsErrOrNull() is { } parseError)
                        {
                            return
                                ResolveFailure(
                                    BuildParseExpressionError(
                                        parseError,
                                        expressionValue,
                                        continueEval.EnvironmentValue));
                        }

                        if (parseResult.IsOkOrNull() is not { } parsedExpression)
                        {
                            throw new NotImplementedException(
                                "Unexpected result type: " + parseResult.GetType().FullName);
                        }

                        if (InvokePrecompiledOrBuildStackFrame(
                            expressionValue,
                            parsedExpression,
                            continueEval.EnvironmentValue,
                            replaceCurrentFrame: false) is { } error)
                        {
                            return ResolveFailure(error);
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

                if (frameInstructions.Instructions.Count <= currentFrame.InstructionPointer)
                {
                    return
                        BuildEvaluationError(
                            new EvaluationErrorReason.InstructionPointerOutOfBounds());
                }

                var currentInstruction =
                    frameInstructions.Instructions[currentFrame.InstructionPointer]
                    ??
                    throw new InvalidOperationException("currentInstruction is null");

                if (_reportExecutedStackInstruction is { } reportExecutedStackInstruction)
                {
                    var executedStackInstruction =
                        new ExecutedStackInstruction(
                            InstructionIndex: instructionCount - 1,
                            StackFrameDepth: stack.Count,
                            InstructionPointer: currentFrame.InstructionPointer,
                            EvaluationStackDepth: currentFrame.StackPointer,
                            Instruction: currentInstruction,
                            Identity: currentFrame.Identity,
                            LoadFrameInput: frameInput.DiagnosticLoader,
                            FrameInstructions: frameInstructions,
                            FrameIndex: currentFrame.FrameIndex);

                    reportExecutedStackInstruction(in executedStackInstruction);
                }

                var instructionKind = currentInstruction.Kind;

                switch (instructionKind)
                {
                    case StackInstructionKind.Push_Literal:
                        {
                            currentFrame.PushInstructionResult(
                                currentInstruction.Literal
                                ??
                                throw new Exception("Invalid operation form: Missing literal value"));

                            continue;
                        }

                    case StackInstructionKind.Equal_Generic:
                        {
                            var input = currentFrame.PopTopmostFromStack();

                            currentFrame.PushInstructionResult(EvaluateGenericEquality(input));

                            continue;
                        }

                    case StackInstructionKind.Equal_Binary:
                        {
                            var right = currentFrame.PopTopmostFromStack();
                            var left = currentFrame.PopTopmostFromStack();

                            var areEqual =
                                PineValueInProcess.AreEqual(left, right);

                            currentFrame.PushInstructionResult(
                                PineValueInProcess.CreateBool(areEqual));

                            continue;
                        }

                    case StackInstructionKind.Equal_Binary_Const:
                        {
                            var right =
                                currentInstruction.Literal
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var left =
                                currentFrame.PopTopmostFromStack();

                            var areEqual =
                                PineValueInProcess.AreEqual(left, right);

                            currentFrame.PushInstructionResult(
                                PineValueInProcess.CreateBool(areEqual));

                            continue;
                        }

                    case StackInstructionKind.Not_Equal_Binary:
                        {
                            var right = currentFrame.PopTopmostFromStack();
                            var left = currentFrame.PopTopmostFromStack();

                            var areEqual =
                                PineValueInProcess.AreEqual(left, right);

                            currentFrame.PushInstructionResult(
                                PineValueInProcess.CreateBool(!areEqual));

                            continue;
                        }

                    case StackInstructionKind.Not_Equal_Binary_Const:
                        {
                            var right =
                                currentInstruction.Literal
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var left = currentFrame.PopTopmostFromStack();

                            var areEqual =
                                PineValueInProcess.AreEqual(left, right);

                            currentFrame.PushInstructionResult(
                                PineValueInProcess.CreateBool(!areEqual));

                            continue;
                        }

                    case StackInstructionKind.Length:
                        {
                            var sourceValue = currentFrame.PopTopmostFromStack();

                            var length = sourceValue.GetLength();

                            currentFrame.PushInstructionResult(PineValueInProcess.CreateInteger(length));

                            continue;
                        }

                    case StackInstructionKind.Length_Equal_Const:
                        {
                            var topmostValue = currentFrame.PopTopmostFromStack();

                            var testedLength =
                                currentInstruction.IntegerLiteral
                                ??
                                throw new Exception(
                                    "Invalid operation form: Missing integer literal value for length comparison");

                            var areEqual =
                                testedLength < 0
                                ?
                                false
                                :
                                testedLength > long.MaxValue
                                ?
                                false
                                :
                                topmostValue.LengthEqual((long)testedLength);

                            currentFrame.PushInstructionResult(
                                PineValueInProcess.CreateBool(areEqual));

                            continue;
                        }

                    case StackInstructionKind.Skip_Head_Const:
                        {
                            var index =
                                currentInstruction.SkipCount
                                ??
                                throw new Exception("Invalid operation form: Missing index value");

                            var indexClamped =
                                index < 0 ? 0 : index;

                            var prevValue = currentFrame.PopTopmostFromStack();

                            var fromIndexValue =
                                prevValue.GetElementAt(index);

                            currentFrame.PushInstructionResult(fromIndexValue);

                            continue;
                        }

                    case StackInstructionKind.Skip_Head_Binary:
                        {
                            var indexValue = currentFrame.PopTopmostFromStack();

                            var prevValue = currentFrame.PopTopmostFromStack();

                            var resultValue = PineValueInProcess.EmptyList;

                            if (indexValue.AsInteger() is { } skipCount)
                            {
                                var skipCountInt = (int)skipCount;

                                var skipCountClamped =
                                    skipCountInt < 0 ? 0 : skipCountInt;

                                resultValue =
                                    prevValue.GetElementAt((int)skipCount);
                            }

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Head_Generic:
                        {
                            var prevValue = currentFrame.PopTopmostFromStack();

                            var headValue = prevValue.GetElementAt(0);

                            currentFrame.PushInstructionResult(headValue);

                            continue;
                        }

                    case StackInstructionKind.Skip_Binary:
                        {
                            var skipCountValue = currentFrame.PopTopmostFromStack();

                            var prevValue = currentFrame.PopTopmostFromStack();

                            var resultValue =
                                PineValueInProcess.EmptyList;

                            if (skipCountValue.AsInteger() is { } skipCount)
                            {
                                resultValue =
                                    PineValueInProcess.Skip((int)skipCount, prevValue);
                            }

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Skip_Const:
                        {
                            var skipCount =
                                currentInstruction.SkipCount
                                ??
                                throw new Exception("Invalid operation form: Missing skip count");

                            var prevValue = currentFrame.PopTopmostFromStack();

                            var resultValue =
                                PineValueInProcess.Skip(skipCount, prevValue);

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Take_Binary:
                        {
                            var takeCountValue = currentFrame.PopTopmostFromStack();

                            var prevValue = currentFrame.PopTopmostFromStack();

                            var resultValue =
                                PineValueInProcess.EmptyList;

                            if (takeCountValue.AsInteger() is { } takeCount)
                            {
                                resultValue =
                                    PineValueInProcess.Take((int)takeCount, prevValue);
                            }

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Take_Const:
                        {
                            var takeCount =
                                currentInstruction.TakeCount
                                ??
                                throw new Exception("Invalid operation form: Missing take count");

                            var prevValue = currentFrame.PopTopmostFromStack();

                            var resultValue =
                                PineValueInProcess.Take(takeCount, prevValue);

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Take_Last_Const:
                        {
                            var takeCount =
                                currentInstruction.TakeCount
                                ??
                                throw new Exception("Invalid operation form: Missing take count");

                            var prevValue = currentFrame.PopTopmostFromStack();

                            var resultValue =
                                PineValueInProcess.TakeLast(takeCount, prevValue);

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Build_List:
                        {
                            var itemsCount =
                                currentInstruction.TakeCount
                                ??
                                throw new Exception("Invalid operation form: Missing take count");

                            if (itemsCount is 1)
                            {
                                currentFrame.PushInstructionResult(
                                    PineValueInProcess.CreateList1(currentFrame.PopTopmostFromStack()));

                                ++buildListCount;
                                buildListItemCount += 1;
                                continue;
                            }

                            if (itemsCount is 2)
                            {
                                var item1 = currentFrame.PopTopmostFromStack();
                                var item0 = currentFrame.PopTopmostFromStack();

                                currentFrame.PushInstructionResult(
                                    PineValueInProcess.CreateList2(item0, item1));

                                ++buildListCount;
                                buildListItemCount += 2;
                                continue;
                            }

                            var items = new PineValueInProcess[itemsCount];
                            _workProfile?.ChildArray(items.Length);

                            for (var i = 0; i < itemsCount; ++i)
                            {
                                items[itemsCount - i - 1] = currentFrame.PopTopmostFromStack();
                            }

                            currentFrame.PushInstructionResult(
                                PineValueInProcess.CreateList(items));

                            ++buildListCount;
                            buildListItemCount += items.Length;

                            continue;
                        }

                    case StackInstructionKind.Build_List_With_Prefix:
                        {
                            var prefixItems =
                                currentInstruction.Literal
                                ?.ListItemsOrNull()
                                ??
                                throw new Exception(
                                    "Invalid operation form: Literal prefix has no direct list representation");

                            var itemsCount =
                                currentInstruction.TakeCount
                                ??
                                throw new Exception("Invalid operation form: Missing take count");

                            if (prefixItems.Count is 1 && itemsCount is 1)
                            {
                                currentFrame.PushInstructionResult(
                                    PineValueInProcess.CreateList2(
                                        prefixItems[0],
                                        currentFrame.PopTopmostFromStack()));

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
                                items[items.Length - i - 1] = currentFrame.PopTopmostFromStack();
                            }

                            currentFrame.PushInstructionResult(
                                PineValueInProcess.CreateList(items));

                            ++buildListCount;
                            buildListItemCount += items.Length;
                            continue;
                        }

                    case StackInstructionKind.Concat_Binary:
                        {
                            var right = currentFrame.PopTopmostFromStack();
                            var left = currentFrame.PopTopmostFromStack();

                            var resultValue =
                                PineValueInProcess.ConcatBinary(left, right);

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Prepend_List_Items:
                        {
                            var itemsCount =
                                currentInstruction.TakeCount
                                ??
                                throw new Exception("Invalid operation form: Missing take count for Prepend_List_Items");

                            // Pop the target list first (it's on top after the items)
                            var targetList = currentFrame.PopTopmostFromStack();

                            if (itemsCount is 1)
                            {
                                var item0 = currentFrame.PopTopmostFromStack();

                                currentFrame.PushInstructionResult(
                                    targetList.IsList()
                                    ?
                                    PineValueInProcess.PrependItem(item0, targetList)
                                    :
                                    PineValueInProcess.EmptyList);

                                continue;
                            }

                            // Pop items in reverse order (last pushed is first popped)
                            var items = new PineValueInProcess[itemsCount];
                            _workProfile?.ChildArray(items.Length);

                            for (var i = 0; i < itemsCount; ++i)
                            {
                                items[itemsCount - i - 1] = currentFrame.PopTopmostFromStack();
                            }

                            var resultValue = PineValueInProcess.EmptyList;

                            if (targetList.IsList())
                            {
                                resultValue =
                                    PineValueInProcess.ConcatBinary(
                                        PineValueInProcess.CreateList(items),
                                        targetList);
                            }

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Append_List_Items:
                        {
                            var itemsCount =
                                currentInstruction.TakeCount
                                ??
                                throw new Exception("Invalid operation form: Missing take count for Append_List_Items");

                            if (itemsCount is 1)
                            {
                                var item0 = currentFrame.PopTopmostFromStack();
                                var targetList1 = currentFrame.PopTopmostFromStack();

                                currentFrame.PushInstructionResult(
                                    targetList1.IsList()
                                    ?
                                    PineValueInProcess.ConcatBinary(
                                        targetList1,
                                        PineValueInProcess.CreateList1(item0))
                                    :
                                    PineValueInProcess.EmptyList);

                                continue;
                            }

                            // Pop items in reverse order (last pushed is first popped)
                            var items = new PineValueInProcess[itemsCount];
                            _workProfile?.ChildArray(items.Length);

                            for (var i = 0; i < itemsCount; ++i)
                            {
                                items[itemsCount - i - 1] = currentFrame.PopTopmostFromStack();
                            }

                            // Pop the target list (it was pushed first)
                            var targetList = currentFrame.PopTopmostFromStack();

                            var resultValue = PineValueInProcess.EmptyList;

                            if (targetList.IsList())
                            {
                                resultValue =
                                    PineValueInProcess.ConcatBinary(
                                        targetList,
                                        PineValueInProcess.CreateList(items));
                            }

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Concat_Generic:
                        {
                            var listValue = currentFrame.PopTopmostFromStack().Evaluate();

                            var concatenated = BuiltinFunction.concat(listValue);

                            currentFrame.PushInstructionResult(PineValueInProcess.Create(concatenated));

                            continue;
                        }

                    case StackInstructionKind.Slice_Skip_Var_Take_Var:
                        {
                            var takeCountValue = currentFrame.PopTopmostFromStack();
                            var skipCountValue = currentFrame.PopTopmostFromStack();

                            var prevValue = currentFrame.PopTopmostFromStack();

                            var resultValue = PineValueInProcess.EmptyList;

                            if (takeCountValue.AsInteger() is { } takeCount)
                            {
                                if (skipCountValue.AsInteger() is { } skipCount)
                                {
                                    resultValue =
                                        PineValueInProcess.Slice((int)skipCount, (int)takeCount, prevValue);
                                }
                            }

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Slice_Skip_Var_Take_Const:
                        {
                            var takeCount =
                                currentInstruction.TakeCount
                                ??
                                throw new Exception("Invalid operation form: Missing take count");

                            var skipCountValue = currentFrame.PopTopmostFromStack();

                            var prevValue = currentFrame.PopTopmostFromStack();

                            var resultValue =
                                PineValueInProcess.EmptyList;

                            if (skipCountValue.AsInteger() is { } skipCount)
                            {
                                var skipCountInt =
                                    skipCount < 0 ? 0 : (int)skipCount;

                                resultValue =
                                    PineValueInProcess.Slice(skipCountInt, takeCount, prevValue);
                            }

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Reverse:
                        {
                            var listValue = currentFrame.PopTopmostFromStack().Evaluate();

                            var reversed = BuiltinFunction.reverse(listValue);

                            currentFrame.PushInstructionResult(PineValueInProcess.Create(reversed));

                            continue;
                        }

                    case StackInstructionKind.Local_Set:
                        {
                            if (currentInstruction.LocalIndices.IsDefaultOrEmpty)
                                throw new Exception("Invalid operation form: Missing local indices");

                            for (var depth = 0; depth < currentInstruction.LocalIndices.Length; depth++)
                            {
                                currentFrame.LocalSet(
                                    currentInstruction.LocalIndices[depth],
                                    currentFrame.PeekFromStack(depth));
                            }

                            currentFrame.PopFromStack(currentInstruction.PopCount ?? 0);

                            currentFrame.InstructionPointer++;

                            continue;
                        }

                    case StackInstructionKind.Local_Set_Literal:
                        {
                            currentFrame.LocalSet(
                                currentInstruction.SingleLocalIndex,
                                currentInstruction.Literal
                                ?? throw new Exception("Invalid operation form: Missing literal value"));

                            currentFrame.InstructionPointer++;
                            continue;
                        }

                    case StackInstructionKind.Local_Set_Sparse:
                        {
                            foreach (var write in currentInstruction.SparseLocalWrites)
                                currentFrame.LocalSet(write.LocalIndex, currentFrame.PeekFromStack(write.Depth));

                            currentFrame.PopFromStack(currentInstruction.PopCount!.Value);
                            currentFrame.InstructionPointer++;

                            continue;
                        }

                    case StackInstructionKind.Local_Get:
                        {
                            if (currentInstruction.LocalIndices.IsDefaultOrEmpty)
                                throw new Exception("Invalid operation form: Missing local indices");

                            foreach (var localIndex in currentInstruction.LocalIndices)
                            {
                                currentFrame.PushInstructionResult(currentFrame.LocalGet(localIndex));
                                currentFrame.InstructionPointer--;
                            }

                            currentFrame.InstructionPointer++;

                            continue;
                        }

                    case StackInstructionKind.Local_Get_Skip_Head_Const:
                        {
                            if (currentInstruction.LocalIndices.IsDefaultOrEmpty)
                                throw new Exception("Invalid operation form: Missing local indices");

                            var skipCount =
                                currentInstruction.SkipCount
                                ??
                                throw new Exception("Invalid operation form: Missing skip count");

                            foreach (var localIndex in currentInstruction.LocalIndices)
                            {
                                var value = currentFrame.LocalGet(localIndex).GetElementAt(skipCount);

                                currentFrame.PushInstructionResult(value);
                                currentFrame.InstructionPointer--;
                            }

                            currentFrame.InstructionPointer++;
                            continue;
                        }

                    case StackInstructionKind.Int_Add_Binary:
                        {
                            var right = currentFrame.PopTopmostFromStack();
                            var left = currentFrame.PopTopmostFromStack();

                            var resultValue = PineValueInProcess.EmptyList;

                            if (left.AsInteger() is { } leftInt)
                            {
                                if (right.AsInteger() is { } rightInt)
                                {
                                    resultValue =
                                        PineValueInProcess.CreateInteger(leftInt + rightInt);
                                }
                            }

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Int_Add_Const:
                        {
                            var rightInt =
                                currentInstruction.IntegerLiteral
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var leftValue = currentFrame.PopTopmostFromStack();

                            var resultValue = PineValueInProcess.EmptyList;

                            if (leftValue.AsInteger() is { } leftInt)
                            {
                                resultValue =
                                    PineValueInProcess.CreateInteger(leftInt + rightInt);
                            }

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Local_Int_Add_Const:
                        {
                            if (currentInstruction.LocalIndices.IsDefaultOrEmpty)
                                throw new Exception("Invalid operation form: Missing local indices");

                            var increment =
                                currentInstruction.IntegerLiteral
                                ?? throw new Exception("Invalid operation form: Missing literal value");

                            foreach (var localIndex in currentInstruction.LocalIndices)
                            {
                                var resultValue = PineValueInProcess.EmptyList;

                                if (currentFrame.LocalGet(localIndex).AsInteger() is { } currentValue)
                                    resultValue = PineValueInProcess.CreateInteger(currentValue + increment);

                                currentFrame.LocalSet(localIndex, resultValue);
                            }

                            currentFrame.InstructionPointer++;
                            continue;
                        }

                    case StackInstructionKind.Int_Unsigned_Add_Const:
                        {
                            var rightInt =
                                currentInstruction.IntegerLiteral
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var leftValue = currentFrame.PopTopmostFromStack().Evaluate();

                            var resultValue = PineValueInProcess.EmptyList;

                            if (BuiltinFunction.UnsignedIntegerFromValueRelaxed(leftValue) is { } leftInt)
                            {
                                resultValue = PineValueInProcess.CreateInteger(leftInt + rightInt);
                            }

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Int_Mul_Const_Add_Binary:
                        {
                            var multiplier =
                                currentInstruction.IntegerLiteral
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var right = currentFrame.PopTopmostFromStack();
                            var left = currentFrame.PopTopmostFromStack();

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

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Int_Mul_Binary:
                        {
                            var right = currentFrame.PopTopmostFromStack();
                            var left = currentFrame.PopTopmostFromStack();

                            var resultValue = PineValueInProcess.EmptyList;

                            if (left.AsInteger() is { } leftInt)
                            {
                                if (right.AsInteger() is { } rightInt)
                                {
                                    resultValue =
                                        PineValueInProcess.CreateInteger(leftInt * rightInt);
                                }
                            }

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Int_Mul_Const:
                        {
                            var right =
                                currentInstruction.IntegerLiteral
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var left = currentFrame.PopTopmostFromStack();

                            var resultValue = PineValueInProcess.EmptyList;

                            if (left.AsInteger() is { } leftInt)
                            {
                                resultValue =
                                    PineValueInProcess.CreateInteger(leftInt * right);
                            }

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Int_Less_Than_Binary:
                        {
                            var right = currentFrame.PopTopmostFromStack();
                            var left = currentFrame.PopTopmostFromStack();

                            var resultValue = PineValueInProcess.EmptyList;

                            if (left.AsInteger() is { } leftInt)
                            {
                                if (right.AsInteger() is { } rightInt)
                                {
                                    resultValue =
                                        PineValueInProcess.CreateBool(leftInt < rightInt);
                                }
                            }

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Int_Less_Than_Or_Equal_Binary:
                        {
                            var right = currentFrame.PopTopmostFromStack();
                            var left = currentFrame.PopTopmostFromStack();

                            var resultValue = PineValueInProcess.EmptyList;

                            if (left.AsInteger() is { } leftInt &&
                                right.AsInteger() is { } rightInt)
                            {
                                resultValue =
                                    PineValueInProcess.CreateBool(leftInt <= rightInt);
                            }

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Int_Less_Than_Const:
                        {
                            var right =
                                currentInstruction.IntegerLiteral
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var left = currentFrame.PopTopmostFromStack();

                            var resultValue = PineValueInProcess.EmptyList;

                            if (left.AsInteger() is { } leftInt)
                            {
                                resultValue =
                                    PineValueInProcess.CreateBool(leftInt < right);
                            }

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Int_Less_Than_Or_Equal_Const:
                        {
                            var right =
                                currentInstruction.IntegerLiteral
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var left =
                                currentFrame.PopTopmostFromStack();

                            var resultValue = PineValueInProcess.EmptyList;

                            if (left.AsInteger() is { } leftInt)
                            {
                                resultValue =
                                    PineValueInProcess.CreateBool(leftInt <= right);
                            }

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Int_Unsigned_Less_Than_Or_Equal_Const:
                        {
                            var right =
                                currentInstruction.IntegerLiteral
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var left =
                                currentFrame.PopTopmostFromStack().Evaluate();

                            var resultValue = PineValueInProcess.EmptyList;

                            if (BuiltinFunction.UnsignedIntegerFromValueRelaxed(left) is { } leftInt)
                            {
                                resultValue =
                                    PineValueInProcess.CreateBool(leftInt <= right);
                            }

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Int_Greater_Than_Or_Equal_Const:
                        {
                            var right =
                                currentInstruction.IntegerLiteral
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var left = currentFrame.PopTopmostFromStack();

                            var resultValue = PineValueInProcess.EmptyList;

                            if (left.AsInteger() is { } leftInt)
                            {
                                resultValue =
                                    PineValueInProcess.CreateBool(leftInt >= right);
                            }

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Int_Unsigned_Greater_Than_Or_Equal_Const:
                        {
                            var right =
                                currentInstruction.IntegerLiteral
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var left = currentFrame.PopTopmostFromStack().Evaluate();

                            var resultValue = PineValueInProcess.EmptyList;

                            if (BuiltinFunction.UnsignedIntegerFromValueRelaxed(left) is { } leftInt)
                            {
                                resultValue =
                                    PineValueInProcess.CreateBool(leftInt >= right);
                            }

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Negate:
                        {
                            var value = currentFrame.PopTopmostFromStack().Evaluate();

                            var resultValue = BuiltinFunction.negate(value);

                            currentFrame.PushInstructionResult(PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case StackInstructionKind.Return:
                        {
                            var frameReturnValue =
                                new InvocationResult(
                                    frameInstructions.ReturnLayout,
                                    currentFrame.StackValues.Slice(
                                        currentFrame.StackPointer - frameInstructions.ReturnLayout.SlotCount,
                                        frameInstructions.ReturnLayout.SlotCount));

                            var returnOverall =
                                ReturnFromStackFrame(frameReturnValue);

                            if (returnOverall is not null)
                            {
                                return returnOverall;
                            }

                            continue;
                        }

                    case StackInstructionKind.Skip_Generic:
                        {
                            var genericValue = currentFrame.PopTopmostFromStack().Evaluate();

                            var resultValue = BuiltinFunction.skip(genericValue);

                            currentFrame.PushInstructionResult(PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case StackInstructionKind.Take_Generic:
                        {
                            var genericValue = currentFrame.PopTopmostFromStack().Evaluate();

                            var resultValue = BuiltinFunction.take(genericValue);

                            currentFrame.PushInstructionResult(PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case StackInstructionKind.Int_Is_Sorted_Asc_Generic:
                        {
                            var listValue = currentFrame.PopTopmostFromStack().Evaluate();

                            var isSorted = BuiltinFunction.int_is_sorted_asc(listValue);

                            currentFrame.PushInstructionResult(PineValueInProcess.Create(isSorted));

                            continue;
                        }

                    case StackInstructionKind.Eval_Binary:
                        {
                            ++evalCount;

                            if (CheckCancellation() is { } cancellationError)
                                return cancellationError;

                            var expressionValueInProcess = currentFrame.PopTopmostFromStack();

                            var environmentValue = currentFrame.PopTopmostFromStack();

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
                                return ResolveFailure(templateError);
                            }

                            if (evaluated)
                            {
                                continue;
                            }

                            if (IncrementInvocationCountAndEnforceLimits() is { } limitError)
                                return limitError;

                            var expressionValue = expressionValueInProcess.Evaluate();

                            var parseResult = ParseExpression(expressionValue);

                            if (parseResult.IsErrOrNull() is { } parseErr)
                            {
                                return
                                    ResolveFailure(
                                        BuildParseExpressionError(
                                            parseErr,
                                            expressionValue,
                                            environmentValue));
                            }

                            if (parseResult.IsOkOrNull() is not { } parseOk)
                            {
                                throw new NotImplementedException(
                                    "Unexpected result type: " + parseResult.GetType().FullName);
                            }

                            {
                                if (InvokePrecompiledOrBuildStackFrame(
                                    expressionValue: expressionValue,
                                    parseOk,
                                    environmentValue,
                                    replaceCurrentFrame: replaceCurrentFrame) is { } error)
                                {
                                    return ResolveFailure(error);
                                }

                                continue;
                            }
                        }

                    case StackInstructionKind.Eval_Multi:
                        {
                            if (CheckCancellation() is { } cancellationError)
                                return cancellationError;

                            var environmentCount =
                                currentInstruction.TakeCount
                                ??
                                throw new Exception(
                                    "Invalid operation form: Missing environment count for Eval_Multi");

                            var templateValue = currentFrame.PopTopmostFromStack();
                            var environments = new PineValueInProcess[environmentCount];

                            for (var i = 0; i < environmentCount; ++i)
                            {
                                environments[i] = currentFrame.PopTopmostFromStack();
                            }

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
                                    currentFrame.PushInstructionResult(
                                        CreateDeferredTemplateValue(plan, combinedEnvironments));

                                    continue;
                                }

                                if (IncrementInvocationCountAndEnforceLimits() is { } limitError)
                                    return limitError;

                                if (plan.ElidesTerminalEval)
                                    ++templateConsolidatedEvalCount;

                                if (environments.Length == remainingEnvironmentCount)
                                {
                                    if (InvokeTemplateDirectly(
                                        plan,
                                        combinedEnvironments,
                                        replaceCurrentFrame:
                                        frameInstructions.CanForwardReturn(
                                            currentFrame.InstructionPointer,
                                            ReturnValueLayout.Canonical)) is { } error)
                                    {
                                        return ResolveFailure(error);
                                    }

                                    continue;
                                }

                                ++templateDirectInvocationCount;
                                var native = SelectTemplateNative(plan, combinedEnvironments);

                                var nativeLeaf =
                                    CompilationConfiguration.NativeLeafTargets.Contains(plan.EncodedTerminalExpression);

                                var projected =
                                    native.selected is not null || nativeLeaf
                                    ?
                                    default
                                    :
                                    ProjectTemplateInput(plan, combinedEnvironments);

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
                                        Identity: _expressionEncodingCache.GetIdentity(plan.RetainedTerminalExpression),
                                        EnvironmentValue:
                                        native.environment ??
                                        (nativeLeaf
                                        ?
                                        plan.BuildTerminalEnvironment(combinedEnvironments)
                                        :
                                        PineValueInProcess.EmptyList),
                                        Callback:
                                        result =>
                                        BuildEvalSteps(
                                            result,
                                            extraEnvironments,
                                            environmentIndex: 0),
                                        CountInvocation: false,
                                        ExpressionValue: plan.EncodedTerminalExpression,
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
                                    return ResolveFailure(continuationError);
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
                                return ResolveFailure(genericError);
                            }

                            continue;
                        }

                    case StackInstructionKind.Parse_Error_Const:
                        {
                            if (CheckCancellation() is { } cancellationError)
                                return cancellationError;

                            var environment = currentFrame.PopTopmostFromStack();
                            ++evalCount;

                            if (IncrementInvocationCountAndEnforceLimits() is { } limitError)
                                return limitError;

                            return
                                ResolveFailure(
                                    BuildParseExpressionError(
                                        currentInstruction.ParseError ??
                                        throw new InvalidOperationException("Missing static parse error."),
                                        currentInstruction.Literal!.Evaluate(),
                                        environment));
                        }

                    case StackInstructionKind.Eval_Const:
                        {
                            if (CheckCancellation() is { } cancellationError)
                                return cancellationError;

                            var expressionValueInProcess =
                                currentInstruction.Literal
                                ??
                                throw new Exception("Invalid operation form: Missing literal");

                            var environmentValue = currentFrame.PopTopmostFromStack();

                            if (currentInstruction.TemplateProducer)
                            {
                                currentFrame.PushInstructionResult(
                                    CreateDeferredTemplateValue(
                                        currentInstruction.TemplatePlan!,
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
                                establishedPlan: currentInstruction.TemplatePlan) is { } templateError)
                            {
                                return ResolveFailure(templateError);
                            }

                            if (evaluated)
                            {
                                continue;
                            }

                            if (IncrementInvocationCountAndEnforceLimits() is { } limitError)
                                return limitError;

                            var expressionValue = expressionValueInProcess.Evaluate();

                            var parseResult = ParseExpression(expressionValue);

                            if (parseResult.IsErrOrNull() is { } parseErr)
                            {
                                return
                                    ResolveFailure(
                                        BuildParseExpressionError(
                                            parseErr,
                                            expressionValue,
                                            environmentValue));
                            }

                            if (parseResult.IsOkOrNull() is not { } parseOk)
                            {
                                throw new NotImplementedException(
                                    "Unexpected result type: " + parseResult.GetType().FullName);
                            }

                            if (InvokePrecompiledOrBuildStackFrame(
                                expressionValue: expressionValue,
                                parseOk,
                                environmentValue,
                                replaceCurrentFrame: replaceCurrentFrame) is { } error)
                            {
                                return ResolveFailure(error);
                            }

                            continue;
                        }

                    case StackInstructionKind.Jump_Const:
                        {
                            if (CheckCancellation() is { } cancellationError)
                            {
                                return cancellationError;
                            }

                            var jumpOffset =
                                currentInstruction.JumpOffset
                                ??
                                throw new Exception("Invalid operation form: Missing jump offset");

                            currentFrame.InstructionPointer += jumpOffset;

                            if (jumpOffset < 0)
                            {
                                if (IncrementLoopIterationCountAndEnforceLimits(currentFrame, frameInput) is { } loopLimitError)
                                {
                                    return loopLimitError;
                                }
                            }

                            continue;
                        }

                    case StackInstructionKind.Invoke_StackFrame_Const:
                        {
                            if (IncrementInvocationCountAndEnforceLimits() is { } limitError)
                            {
                                return limitError;
                            }

                            var directInvocation =
                                currentInstruction.OptimizedInvocation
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
                                currentInstruction.TakeCount
                                ??
                                throw new Exception(
                                    "Invalid operation form: Missing take count for direct stack-frame invocation");

                            var forwardedArguments = new PineValueInProcess[forwardedValueCount];

                            for (var i = 0; i < forwardedValueCount; ++i)
                            {
                                var reverseIndex = forwardedValueCount - i - 1;

                                forwardedArguments[reverseIndex] =
                                    currentFrame.PopTopmostFromStack();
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

                    case StackInstructionKind.Jump_If_Equal_Const:
                        {
                            if (CheckCancellation() is { } cancellationError)
                            {
                                return cancellationError;
                            }

                            var conditionValue = currentFrame.PopTopmostFromStack();

                            var literal =
                                currentInstruction.Literal
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            if (PineValueInProcess.AreEqual(conditionValue, literal))
                            {
                                var jumpOffset =
                                    currentInstruction.JumpOffset
                                    ??
                                    throw new Exception("Invalid operation form: Missing jump offset");

                                currentFrame.InstructionPointer += jumpOffset;

                                if (jumpOffset < 0)
                                {
                                    if (IncrementLoopIterationCountAndEnforceLimits(currentFrame, frameInput) is { } loopLimitError)
                                    {
                                        return loopLimitError;
                                    }
                                }

                                continue;
                            }

                            currentFrame.InstructionPointer++;
                            continue;
                        }

                    case StackInstructionKind.Jump_If_Length_Equal_Const:
                        {
                            if (CheckCancellation() is { } cancellationError)
                            {
                                return cancellationError;
                            }

                            var value = currentFrame.PopTopmostFromStack();

                            var length =
                                currentInstruction.IntegerLiteral
                                ?? throw new Exception("Invalid operation form: Missing length literal");

                            if (value.GetLength() == length)
                            {
                                var jumpOffset =
                                    currentInstruction.JumpOffset
                                    ?? throw new Exception("Invalid operation form: Missing jump offset");

                                currentFrame.InstructionPointer += jumpOffset;

                                if (jumpOffset < 0)
                                {
                                    if (IncrementLoopIterationCountAndEnforceLimits(currentFrame, frameInput) is { } loopLimitError)
                                    {
                                        return loopLimitError;
                                    }
                                }

                                continue;
                            }

                            currentFrame.InstructionPointer++;
                            continue;
                        }

                    case StackInstructionKind.Select_Value_Const:
                        {
                            if (CheckCancellation() is { } cancellationError)
                                return cancellationError;

                            var key = currentFrame.PopTopmostFromStack().Evaluate();

                            var map =
                                currentInstruction.ValueMap
                                ?? throw new Exception("Invalid operation form: Missing value map");

                            if (map.TryGetValue(key, out var mappedValue))
                            {
                                currentFrame.PushInstructionResult(
                                    PineValueInProcess.CreateFullyRepresented(mappedValue));

                                continue;
                            }

                            if (currentInstruction.Literal is { } fallback)
                            {
                                currentFrame.PushInstructionResult(fallback);
                                continue;
                            }

                            var jumpOffset =
                                currentInstruction.JumpOffset
                                ?? throw new Exception("Invalid operation form: Missing value map fallback");

                            currentFrame.InstructionPointer += jumpOffset;

                            if (jumpOffset < 0 &&
                                IncrementLoopIterationCountAndEnforceLimits(currentFrame, frameInput) is { } loopLimitError)
                            {
                                return loopLimitError;
                            }

                            continue;
                        }

                    case StackInstructionKind.Switch_Jump_If_Equal_Const:
                        {
                            if (CheckCancellation() is { } cancellationError)
                            {
                                return cancellationError;
                            }

                            var conditionValue = currentFrame.PopTopmostFromStack().Evaluate();

                            var jumpTable =
                                currentInstruction.SwitchJumpTable
                                ??
                                throw new Exception("Invalid operation form: Missing switch jump table");

                            if (jumpTable.TryGetValue(conditionValue, out var jumpOffset))
                            {
                                currentFrame.InstructionPointer += jumpOffset;

                                if (jumpOffset < 0)
                                {
                                    if (IncrementLoopIterationCountAndEnforceLimits(currentFrame, frameInput) is { } loopLimitError)
                                    {
                                        return loopLimitError;
                                    }
                                }

                                continue;
                            }

                            currentFrame.InstructionPointer++;

                            continue;
                        }

                    case StackInstructionKind.Switch_Jump_If_Slice_Skip_Var_Equal_Const:
                        {
                            if (CheckCancellation() is { } cancellationError)
                            {
                                return cancellationError;
                            }

                            var skipCountValue = currentFrame.PopTopmostFromStack();
                            var slicedValue = currentFrame.PopTopmostFromStack();

                            var switchCasesArray = currentInstruction.SliceSwitchCases;

                            if (switchCasesArray.IsDefault)
                            {
                                throw new Exception(
                                    "Invalid operation form: Missing slice switch cases");
                            }

                            var switchCases = switchCasesArray.AsSpan();
                            var skipCount = skipCountValue.AsInteger();

                            var skipCountMultiplier =
                                currentInstruction.IntegerLiteral
                                ?? throw new Exception("Invalid operation form: Missing skip count multiplier");

                            var matchedJumpOffset = 0;
                            var foundMatch = false;

                            if (skipCount is { } skipCountInteger)
                            {
                                var multipliedSkipCount = skipCountInteger * skipCountMultiplier;

                                var skipCountInt =
                                    multipliedSkipCount < 0
                                    ?
                                    0
                                    :
                                    (int)multipliedSkipCount;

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
                                    if (IncrementLoopIterationCountAndEnforceLimits(currentFrame, frameInput) is { } loopLimitError)
                                    {
                                        return loopLimitError;
                                    }
                                }

                                continue;
                            }

                            currentFrame.InstructionPointer++;

                            continue;
                        }

                    case StackInstructionKind.Bit_And_Binary:
                        {
                            var right = currentFrame.PopTopmostFromStack().Evaluate();
                            var left = currentFrame.PopTopmostFromStack().Evaluate();

                            var resultValue =
                                BuiltinFunctionSpecialized.bit_and(left, right);

                            currentFrame.PushInstructionResult(PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case StackInstructionKind.Bit_And_Const:
                        {
                            var right =
                                currentInstruction.Literal
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var left = currentFrame.PopTopmostFromStack().Evaluate();

                            var resultValue =
                                BuiltinFunctionSpecialized.bit_and(left, right.Evaluate());

                            currentFrame.PushInstructionResult(PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case StackInstructionKind.Bit_Or_Binary:
                        {
                            var right = currentFrame.PopTopmostFromStack().Evaluate();
                            var left = currentFrame.PopTopmostFromStack().Evaluate();

                            var resultValue =
                                BuiltinFunctionSpecialized.bit_or(left, right);

                            currentFrame.PushInstructionResult(PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case StackInstructionKind.Bit_Or_Const:
                        {
                            var right =
                                currentInstruction.Literal
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var left = currentFrame.PopTopmostFromStack().Evaluate();

                            var resultValue =
                                BuiltinFunctionSpecialized.bit_or(left, right.Evaluate());

                            currentFrame.PushInstructionResult(PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case StackInstructionKind.Bit_Xor_Binary:
                        {
                            var right = currentFrame.PopTopmostFromStack().Evaluate();
                            var left = currentFrame.PopTopmostFromStack().Evaluate();

                            var resultValue =
                                BuiltinFunctionSpecialized.bit_xor(left, right);

                            currentFrame.PushInstructionResult(PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case StackInstructionKind.Bit_Not:
                        {
                            var value = currentFrame.PopTopmostFromStack().Evaluate();

                            var resultValue = BuiltinFunction.bit_not(value);

                            currentFrame.PushInstructionResult(PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case StackInstructionKind.Bit_Shift_Left_Binary:
                        {
                            var shiftValue = currentFrame.PopTopmostFromStack().Evaluate();
                            var value = currentFrame.PopTopmostFromStack().Evaluate();

                            PineValue resultValue = PineValue.EmptyList;

                            if (BuiltinFunction.SignedIntegerFromValueRelaxed(shiftValue) is { } shiftCount)
                            {
                                resultValue =
                                    BuiltinFunctionSpecialized.bit_shift_left(shiftCount, value);
                            }

                            currentFrame.PushInstructionResult(PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case StackInstructionKind.Bit_Shift_Left_Const:
                        {
                            var shiftCount =
                                currentInstruction.ShiftCount
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var value = currentFrame.PopTopmostFromStack().Evaluate();

                            var resultValue =
                                BuiltinFunctionSpecialized.bit_shift_left(shiftCount, value);

                            currentFrame.PushInstructionResult(PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case StackInstructionKind.Bit_Shift_Right_Binary:
                        {
                            var shiftValue = currentFrame.PopTopmostFromStack();

                            var prevValue = currentFrame.PopTopmostFromStack().Evaluate();

                            var resultValue = PineValueInProcess.EmptyList;

                            if (shiftValue.AsInteger() is { } shiftCount)
                            {
                                resultValue =
                                    PineValueInProcess.Create(
                                        BuiltinFunctionSpecialized.bit_shift_right(shiftCount, prevValue));
                            }

                            currentFrame.PushInstructionResult(resultValue);

                            continue;
                        }

                    case StackInstructionKind.Bit_Shift_Right_Const:
                        {
                            var shiftCount =
                                currentInstruction.ShiftCount
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var value = currentFrame.PopTopmostFromStack().Evaluate();

                            var resultValue =
                                BuiltinFunctionSpecialized.bit_shift_right(shiftCount, value);

                            currentFrame.PushInstructionResult(PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case StackInstructionKind.Int_Add_Generic:
                        {
                            var listValue = currentFrame.PopTopmostFromStack().Evaluate();

                            var sumValue = BuiltinFunction.int_add(listValue);

                            currentFrame.PushInstructionResult(PineValueInProcess.Create(sumValue));

                            continue;
                        }

                    case StackInstructionKind.Int_Mul_Generic:
                        {
                            var listValue = currentFrame.PopTopmostFromStack().Evaluate();

                            var productValue = BuiltinFunction.int_mul(listValue);

                            currentFrame.PushInstructionResult(PineValueInProcess.Create(productValue));

                            continue;
                        }

                    case StackInstructionKind.Pop:
                        {
                            currentFrame.PopFromStack(
                                currentInstruction.PopCount
                                ??
                                throw new Exception("Invalid operation form: Missing pop count"));

                            currentFrame.InstructionPointer++;

                            continue;
                        }

                    case StackInstructionKind.Logical_And_Binary:
                        {
                            var right = currentFrame.PopTopmostFromStack().Evaluate();
                            var left = currentFrame.PopTopmostFromStack().Evaluate();

                            var resultValue = PineKernelValues.FalseValue;

                            if (left == PineKernelValues.TrueValue && right == PineKernelValues.TrueValue)
                            {
                                resultValue = PineKernelValues.TrueValue;
                            }

                            currentFrame.PushInstructionResult(PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case StackInstructionKind.Blob_Trim_Leading_Zeros:
                        {
                            var minRemainingCount =
                                currentInstruction.TakeCount
                                ??
                                throw new Exception("Invalid operation form: Missing min remaining count");

                            var blobValue = currentFrame.PopTopmostFromStack().Evaluate();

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

                            currentFrame.PushInstructionResult(PineValueInProcess.Create(resultValue));

                            continue;
                        }

                    case StackInstructionKind.Is_Blob_Value:
                        {
                            var topmostValue = currentFrame.PopTopmostFromStack();

                            var isBlob = topmostValue.IsBlob();

                            currentFrame.PushInstructionResult(
                                PineValueInProcess.CreateBool(isBlob));

                            continue;
                        }

                    case StackInstructionKind.Is_List_Value:
                        {
                            var topmostValue = currentFrame.PopTopmostFromStack();

                            var isList = topmostValue.IsList();

                            currentFrame.PushInstructionResult(
                                PineValueInProcess.CreateBool(isList));

                            continue;
                        }

                    case StackInstructionKind.Slice_Skip_Var_Equal_Const:
                        {
                            var literalValue =
                                currentInstruction.Literal
                                ??
                                throw new Exception("Invalid operation form: Missing literal value");

                            var skipCountValue = currentFrame.PopTopmostFromStack();

                            var slicedValue = currentFrame.PopTopmostFromStack();

                            var resultValue = false;

                            if (skipCountValue.AsInteger() is { } skipCount)
                            {
                                var skipCountInt =
                                    skipCount < 0 ? 0 : (int)skipCount;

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

                            currentFrame.PushInstructionResult(
                                PineValueInProcess.CreateBool(resultValue));

                            continue;
                        }

                    default:
                        throw new NotImplementedException(
                            "Unexpected instruction kind: " + instructionKind);
                }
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

    private ExpressionTemplatePlan? ResolveExpressionTemplatePlan(
        PineValue templateValue,
        Action reportPlanParse,
        DirectInterpreterCounters counters)
    {
        _workProfile?.Count(PineVMWorkProfile.Metric.TemplateCacheProbes);

        _workProfile?.Count(
                _expressionTemplatePlanCache.Entries.ContainsKey(templateValue)
                ?
                PineVMWorkProfile.Metric.TemplateCacheHits
                :
                PineVMWorkProfile.Metric.TemplateCacheMisses);

        var resolution =
            _expressionTemplatePlanCache.Entries.GetOrAdd(
                templateValue,
                value =>
                {
                    _workProfile?.Count(PineVMWorkProfile.Metric.TemplateCacheFactoryRuns);
                    reportPlanParse();
                    var budgetFailuresBefore = _workProfile?[PineVMWorkProfile.Metric.RecognizerBudgetFailures] ?? 0;
                    var plan = ExpressionTemplatePlan.TryParseTemplate(value, ParseCache, counters);

                    if (plan is null && _workProfile is not null)
                    {
                        _workProfile.Count(
                            _workProfile[PineVMWorkProfile.Metric.RecognizerBudgetFailures] > budgetFailuresBefore
                            ?
                            PineVMWorkProfile.Metric.RecognizerRejectedByBudget
                            :
                            PineVMWorkProfile.Metric.RecognizerMalformedOrUnsupportedFailures);
                    }

                    return new PineVMExpressionTemplatePlanCache.Resolution(plan);
                });

        if (resolution.Plan is null)
            _workProfile?.Count(PineVMWorkProfile.Metric.TemplateCacheNullResults);

        return resolution.Plan;
    }

    private Result<string, Retained> ParseExpression(PineValue expressionValue)
    {
        var fromCache =
            ParseCache.ParseInternalExpression(expressionValue);

        if (fromCache.IsOkOrNull() is { } parseOk)
        {
            _expressionEncodingCache.RegisterParsedEncoding(parseOk, expressionValue);
        }

        return fromCache;
    }

    /// <summary>
    /// Formats a Pine value for error messages by showing its string contents when the value decodes as text.
    /// </summary>
    public static string DescribeValueForErrorMessage(PineValue pineValue) =>
        StringEncoding.StringFromValue(pineValue)
        .Unpack(fromErr: _ => "not a string", fromOk: asString => "string \'" + asString + "\'");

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
                        if (EvalDirect(equalInputList.Items[i], envValue, ref evalWorkCounters) is not { } nextItemValue)
                            return null;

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

                        int? skipCount = null;

                        if (skipInputListExpr.Items[0] is Expression.Litral skipCountLiteral)
                        {
                            skipCount = (int?)BuiltinFunction.SignedIntegerFromValueRelaxed(skipCountLiteral.Value);
                        }

                        if (!skipCount.HasValue)
                        {
                            if (EvalDirect(skipInputListExpr.Items[0], envValue, ref evalWorkCounters) is { } skipInputValue)
                            {
                                skipCount = (int?)skipInputValue.AsInteger();
                            }
                        }

                        if (skipCount.HasValue)
                        {
                            if (EvalDirect(skipInputListExpr.Items[1], envValue, ref evalWorkCounters) is { } skipSubjectValue)
                            {
                                if (skipCount <= 0)
                                {
                                    return PineValueInProcess.Head(skipSubjectValue);
                                }

                                return skipSubjectValue.GetElementAt((int)skipCount);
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

                                        return skipSubjectValue.GetElementAt((int)skipCount);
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

            if (builtinExpr.Function is nameof(BuiltinFunction.int_is_sorted_asc))
            {
                var inputValue = EvalDirect(builtinExpr.Input, envValue, ref evalWorkCounters);

                if (inputValue is null)
                    return null;

                return PineValueInProcess.Create(BuiltinFunction.int_is_sorted_asc(inputValue.Evaluate()));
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

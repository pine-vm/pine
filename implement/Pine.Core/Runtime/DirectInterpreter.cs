using Pine.Core.CodeAnalysis;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Threading;

using VM = Pine.Core.Runtime.IntermediateVM.PineVM;

namespace Pine.Core.Runtime;

/// <summary>Interprets canonical Pine without compiling it to intermediate instructions.</summary>
public class DirectInterpreter : ICancellablePineVM
{
    private readonly DirectInterpreterCounters _counters;

    private readonly IDictionary<EvalCacheEntryKey, PineValue>? _evalCache;

    private DirectInterpreter(
        PineVMParseCache parseCache,
        IDictionary<EvalCacheEntryKey, PineValue>? evalCache,
        DirectInterpreterCounters? counters = null)
    {
        ArgumentNullException.ThrowIfNull(parseCache);
        _counters = counters ?? new();
        _evalCache = evalCache;
    }

    /// <summary>Work performed since construction, counting only computations the interpreter entered.</summary>
    public EvalWorkCounters Counters => _counters.Snapshot();

    /// <summary>Creates an interpreter with its own cache of fully returned Eval results.</summary>
    public static DirectInterpreter WithLocalEvalCache(PineVMParseCache parseCache) =>
        WithLocalEvalCache(parseCache, new DirectInterpreterCounters());

    /// <summary>
    /// Creates an interpreter sharing a cache of fully returned Eval results.
    /// Cache keys are used only when both inputs are already known without forcing the environment.
    /// </summary>
    public static DirectInterpreter WithSharedEvalCache(
        PineVMParseCache parseCache,
        IDictionary<EvalCacheEntryKey, PineValue> evalCache) =>
        new(parseCache, evalCache);

    /// <summary>Creates an interpreter without an Eval result cache.</summary>
    public static DirectInterpreter WithoutEvalCaching(PineVMParseCache parseCache) =>
        new(parseCache, evalCache: null);

    internal static DirectInterpreter WithLocalEvalCache(
        PineVMParseCache parseCache,
        DirectInterpreterCounters counters) =>
        new(parseCache, new Dictionary<EvalCacheEntryKey, PineValue>(), counters);

    internal static DirectInterpreter WithoutEvalCaching(
        PineVMParseCache parseCache,
        DirectInterpreterCounters counters) =>
        new(parseCache, evalCache: null, counters);

    /// <summary>A cache key made only of complete, concrete Pine values.</summary>
    public record struct EvalCacheEntryKey(PineValue ExprValue, PineValue EnvValue);

    /// <summary>Fully materializes the result of the given expression.</summary>
    public PineValue EvaluateExpressionDefault(Expression expression, PineValue environment) =>
        Evaluate(expression, environment, CancellationToken.None);

    /// <inheritdoc cref="EvaluateExpressionDefault"/>
    public PineValue EvaluateListExpression(Expression.List listExpression, PineValue environment) =>
        EvaluateExpressionDefault(listExpression, environment);

    /// <inheritdoc cref="EvaluateExpressionDefault"/>
    public PineValue EvaluateParseAndEvalExpression(Expression.Eval parseAndEval, PineValue environment) =>
        EvaluateExpressionDefault(parseAndEval, environment);

    /// <inheritdoc cref="EvaluateExpressionDefault"/>
    public PineValue EvaluateBuiltinExpression(PineValue environment, Expression.Builtin application) =>
        EvaluateExpressionDefault(application, environment);

    /// <inheritdoc cref="EvaluateExpressionDefault"/>
    public PineValue EvaluateBuiltinExpressionGeneric(PineValue environment, Expression.Builtin application) =>
        EvaluateExpressionDefault(application, environment);

    /// <inheritdoc cref="EvaluateExpressionDefault"/>
    public PineValue EvaluateConditionalExpression(PineValue environment, Expression.Conditional conditional) =>
        EvaluateExpressionDefault(conditional, environment);

    /// <inheritdoc/>
    public Result<string, PineValue> EvaluateExpression(Expression expression, PineValue environment) =>
        EvaluateExpressionDefault(expression, environment);

    /// <inheritdoc/>
    public Result<string, PineValue> EvaluateExpression(
        Expression expression,
        PineValue environment,
        CancellationToken cancellationToken) =>
        Evaluate(expression, environment, cancellationToken);

    private PineValue Evaluate(Expression expression, PineValue environment, CancellationToken cancellationToken)
    {
        var demand = new DemandEvaluator(VM.EvaluationConfig.Unbounded, cancellationToken, _counters, _evalCache);

        return demand.Evaluate(expression, environment) switch
        {
            Result<EvaluationErrorReason, PineValue>.Ok ok => ok.Value,

            Result<EvaluationErrorReason, PineValue>.Err err =>
            throw ToException(err.Value, cancellationToken),

            var result =>
            throw new NotImplementedException(nameof(Evaluate) + " does not handle result variant: " + result.GetType().Name)
        };
    }

    private static Exception ToException(EvaluationErrorReason reason, CancellationToken cancellationToken) =>
        reason switch
        {
            EvaluationErrorReason.ParseExpressionFailed malformed =>
            new ParseExpressionException(EvaluationError.RenderParseFailure(malformed)),

            EvaluationErrorReason.CancellationRequested => new OperationCanceledException(cancellationToken),

            EvaluationErrorReason.QuotaExhausted =>
            new InvalidOperationException("Unexpected quota in the unbounded interpreter."),

            EvaluationErrorReason.InstructionPointerOutOfBounds =>
            new InvalidOperationException("The direct interpreter does not execute instructions."),

            _ =>
            throw new NotImplementedException(nameof(ToException) + " does not handle error reason: " + reason.GetType().Name)
        };
}

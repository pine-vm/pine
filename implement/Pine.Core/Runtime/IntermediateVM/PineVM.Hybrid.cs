using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.InternalExpression;
using System;
using System.Threading;

using Retained = Pine.Core.Runtime.InternalExpression.Expression;

namespace Pine.Core.Runtime.IntermediateVM;

public partial class PineVM
{
    // The policy is local to one root invocation. A cold entry is a closed call
    // whose operands are already values. Do not replace a compiled entry or
    // bypass custom dispatch, instruction tracing or malformed-code reporting.
    private HybridEntry? TryStartHybridEntry(Retained root)
    {
        if (root is not Retained.Eval { Encoded: Retained.Literal code, Environment: Retained.Literal argument } ||
            !CanInterpretValues ||
            TryGetExpressionEntry(CompilationKey(root), out _))
        {
            return null;
        }

        var nodesLeft = HybridEntry.NodeBudget;

        if (!CanInterpret(code.Value, ref nodesLeft))
            return null;

        return new HybridEntry(root, code.Value, argument.Value, nodesLeft);
    }

    private bool CanInterpretValues =>
        _selectPrecompiled is null &&
        _expressionCompilationOverrides is null &&
        _reportFunctionApplication is null &&
        _reportExecutedStackInstruction is null &&
        _reportTailLoopIteration is null &&
        _reportEvaluationEvent is null &&
        _workProfile is null &&
        !_disableDirectContinueForSimpleEval &&
        !_disableDirectEvalForSimpleTemplate;

    private bool IsColdTarget(PineValue code) =>
        !CompilationConfiguration.NativeLeafTargets.Contains(code) &&
        !_invocationCacheConfiguration.AlwaysCacheExpressions.Contains(code) &&
        _invocationCache?.MayContainExpression(code) is not true &&
        !(ParseCache.GetValidatedExpression(code) is { } parsed &&
        TryGetExpressionEntry(CompilationKey(parsed), out _));

    private bool CanInterpret(PineValue code, ref int nodesLeft) =>
        IsColdTarget(code) &&
        ExpressionValueEncoding.FitsInterpretationBudget(code, ref nodesLeft, depthLeft: 32);

    // A single stepwise VM frame owns the interpreter stack. Yielding a call
    // preserves all pending work, even a list or branch around a non-tail Eval.
    // Nothing in this object is retained by a compilation or invocation cache.
    private sealed class HybridEntry(Retained root, PineValue code, PineValue argument, int nodesLeft) : IDisposable
    {
        internal const int NodeBudget = 512;

        private const int ProgramBudget = 4;

        private int _nodesLeft = nodesLeft;

        private int _entered;

        private ValueInterpreter.Machine _machine;

        internal ExpressionIdentity Identity { get; } = new(root);

        internal ApplyStepwise Frame { get; } =
            new(Call(PineValueInProcess.Create(code), PineValueInProcess.Create(argument)));

        private static ApplyStepwise.StepResult.ContinueEval Call(
            PineValueInProcess target,
            PineValueInProcess environment) =>
            new(target, environment, static value => new ApplyStepwise.StepResult.Complete(value));

        // The first call was checked before we chose this root over compilation.
        // Only inspect concrete targets. In particular, do not expand a deferred
        // template to decide whether to send it to the template dispatcher.
        internal bool CanEnter(PineVM vm, PineValueInProcess target) =>
            _entered is 0 ||
            (_entered < ProgramBudget &&
            target.EvaluatedOrNull is { } concrete &&
            vm.CanInterpret(concrete, ref _nodesLeft));

        internal bool HasPendingOperations => _machine.HasPendingOperations;

        internal void Advance(
            PineValueInProcess codeOrResult,
            PineValueInProcess? environment,
            CancellationToken cancellationToken,
            ref long instructionCount,
            ref long buildListCount,
            ref long buildListItemCount)
        {
            if (environment is not null)
                ++_entered;

            var nodes = _machine.Nodes;
            var lists = _machine.ListsBuilt;
            var items = _machine.ListItemsBuilt;

            var result =
                _machine.Run(codeOrResult, environment, interpreter: null, cancellationToken, out var nextEnvironment);

            instructionCount += _machine.Nodes - nodes;
            buildListCount += _machine.ListsBuilt - lists;
            buildListItemCount += _machine.ListItemsBuilt - items;

            Frame.CurrentStep =
                nextEnvironment is null
                ?
                new ApplyStepwise.StepResult.Complete(result)
                :
                Call(result, nextEnvironment);
        }

        public void Dispose() => _machine.Dispose();
    }
}

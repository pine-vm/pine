using Pine.Core.CodeAnalysis;
using Pine.Core.CodeGen.Pine;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Expression = Pine.Core.PineLanguage.Expression;
using MembershipVM = Pine.Core.Runtime.IntermediateVM.PineVM;

namespace Pine.Core.Elm.ElmCompilerInDotnet;

internal static class MembershipLowering
{
    private const int HardMaxExpandedListLength = 64;

    private const int HardMaxSubstitutedValueSize = 16_384;

    private const int MaxEvaluationExpressionSize = 1_024;

    private const int MaxEvaluationLiteralSize = 1_048_576;

    private const int MaxWork = 100_000;

    internal static bool IsZero(Expression expression) =>
        expression is Expression.Litral literal && literal.Value == IntegerEncoding.EncodeSignedInteger(0);

    internal static Expression Emit(
        Expression item,
        Expression items,
        PineVMParseCache parseCache,
        ElmSyntaxOptimizationConfig.ListMembershipOptimization configuration)
    {
        var listLimit = Math.Min(configuration.MaxExpandedListLength, HardMaxExpandedListLength);
        var valueLimit = Math.Min(configuration.MaxSubstitutedValueSize, HardMaxSubstitutedValueSize);

        // Only substitute small closed lists. The backend decides whether to
        // use constant membership, a switch, or the ordinary recursive call.
        if (listLimit > 0 && valueLimit > 0 &&
            TryGetList(items, listLimit, valueLimit, configuration.MaxClosedEvaluationWork, parseCache) is { } members)
        {
            items = Expression.LitralInst(members);
        }

        return ListMembershipExpressionTemplate.Emit(item, items);
    }

    // A case whose tests are already structural Pine equality needs no further Elm type proof.
    internal static Expression? TryEmitBooleanCase(
        Expression scrutinee, Expression branches, ElmSyntaxOptimizationConfig.ListMembershipOptimization configuration)
    {
        // Keep compound selectors visible to the existing case optimizations
        // (for example, projecting the backing blob from String.slice).
        if (scrutinee.EvalCount != 0 || scrutinee.SubexpressionCount > 16 ||
            branches is not Expression.Conditional { FalseBranch: Expression.Conditional })
        {
            return null;
        }

        var keys = new List<PineValue>();

        while (branches is
            Expression.Conditional
            {
                Condition: Expression.Builtin
                {
                    Function: nameof(BuiltinFunction.equal),
                    Input: Expression.List { Items: [var tested, Expression.Litral key] }
                },
                TrueBranch: Expression.Litral yes,
                FalseBranch: var rest
            } && tested == scrutinee && yes.Value == PineKernelValues.TrueValue)
        {
            if (keys.Count >= Math.Min(configuration.MaxExpandedListLength, HardMaxExpandedListLength))
                return null;

            keys.Add(key.Value);
            branches = rest;
        }

        if (branches is not Expression.Litral no || no.Value != PineKernelValues.FalseValue)
            return null;

        var members = PineValue.List([.. keys]);

        return
            Size(members) <= Math.Min(configuration.MaxSubstitutedValueSize, HardMaxSubstitutedValueSize)
            ?
            ListMembershipExpressionTemplate.Emit(scrutinee, Expression.LitralInst(members))
            :
            null;
    }

    private static PineValue.ListValue? TryGetList(
        Expression expression, int listLimit, int valueLimit, int configuredWork, PineVMParseCache parseCache)
    {
        if (expression is Expression.Litral { Value: PineValue.ListValue literal })
            return IsSmall(literal) ? literal : null;

        if (expression is Expression.List list)
        {
            if (list.Items.Count is 0 || listLimit < list.Items.Count)
                return null;

            if (list.Items.All(item => item is Expression.Litral))
            {
                var constant = PineValue.List([.. list.Items.Cast<Expression.Litral>().Select(item => item.Value)]);
                return IsSmall(constant) ? constant : null;
            }
        }

        var work = Math.Min(configuredWork, MaxWork);

        if (work <= 0 || expression.ReferencesEnvironment ||
            MaxEvaluationExpressionSize < expression.SubexpressionCount ||
            Expression.EnumerateSelfAndDescendants(expression).Any(
                node => node is Expression.Litral { Value: var value } && MaxEvaluationLiteralSize < Size(value)))
        {
            return null;
        }

        var remaining = work;

        var vm =
            MembershipVM.CreateCustom(
                evalCache: null,
                evaluationConfigDefault: null,
                reportFunctionApplication: null,
                compilationEnvClasses: null,
                disableReductionInCompilation: true,
                selectPrecompiled: null,
                skipInlineForExpression: null,
                enableTailRecursionOptimization: true,
                parseCache,
                precompiledLeaves: ImmutableDictionary<PineValue, PrecompiledLeaf>.Empty,
                reportEnterPrecompiledLeaf: null,
                reportExitPrecompiledLeaf: null,
                optimizationParametersSerial: null,
                cacheFileStore: null,
                reportExecutedStackInstruction:
                (in ExecutedStackInstruction _) =>
                {
                    if (remaining-- <= 0)
                        throw new WorkLimitReachedException();
                },
                disableDirectContinueForSimpleEval: true,
                disableDirectEvalForSimpleTemplate: true);

        try
        {
            var evaluated =
                vm.EvaluateExpressionOnCustomStack(
                    expression,
                    PineValue.EmptyList,
                    new(InvocationCountLimit: work, LoopIterationCountLimit: work, StackDepthLimit: 256));

            if (evaluated.IsOkOrNull() is not { } report || work < report.InstructionCount ||
                !report.ReturnValue.IsList() || report.ReturnValue.GetLength() is 0 ||
                listLimit < report.ReturnValue.GetLength() ||
                !IsWithinSubstitutionBudget(report.ReturnValue, ref valueLimit))
            {
                return null;
            }

            return report.ReturnValue.EvaluateIfList();
        }
        catch (InvalidIntermediateCodeException)
        {
            return null;
        }

        bool IsSmall(PineValue.ListValue value) =>
            0 < value.Items.Length && value.Items.Length <= listLimit && Size(value) <= valueLimit;
    }

    private static long Size(PineValue value) =>
        value switch
        {
            PineValue.ListValue list => 1 + list.NodesCount + list.BlobsBytesCount,
            PineValue.BlobValue blob => 1 + blob.Bytes.Length,

            _ =>
            throw new NotImplementedException()
        };

    private static bool IsWithinSubstitutionBudget(PineValueInProcess value, ref int remaining, int depth = 0)
    {
        if (--remaining < 0 || 32 < depth)
            return false;

        var length = value.GetLength();

        if (!value.IsList())
        {
            remaining -= length;
            return 0 <= remaining;
        }

        if (remaining < length)
            return false;

        for (var index = 0; index < length; index++)
        {
            var child = PineValueInProcess.Head(PineValueInProcess.Skip(index, value));

            if (!IsWithinSubstitutionBudget(child, ref remaining, depth + 1))
                return false;
        }

        return true;
    }

    private sealed class WorkLimitReachedException : Exception;
}

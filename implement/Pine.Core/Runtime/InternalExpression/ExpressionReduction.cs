using Pine.Core.CodeAnalysis;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Numerics;

using BuiltinId = Pine.Core.Runtime.InternalExpression.BuiltinFunction;
using Kernel = Pine.Core.PineLanguage.BuiltinFunction;

using BuiltinFunctionSpecialized = Pine.Core.Internal.BuiltinFunctionSpecialized;

namespace Pine.Core.Runtime.InternalExpression;

internal static class ExpressionReduction
{
    internal readonly struct ValueEvalResult
    {
        private ValueEvalResult(PineValue? value, string? error)
        {
            Value = value;
            Error = error;
        }

        public PineValue? Value { get; }

        public string? Error { get; }

        public bool IsOk => Value is not null;

        public static ValueEvalResult Ok(PineValue value) =>
            new(value, error: null);

        public static ValueEvalResult Err(string error) =>
            new(value: null, error);

        public Result<string, PineValue> ToPublicResult() =>
            Value is { } value
            ?
            value
            :
            Error ??
            throw new InvalidOperationException(
                "Independent evaluation result contains neither a value nor an error");
    }

    /// <summary>
    /// Attempts to evaluate an <see cref="Expression"/> that does not depend on the environment.
    /// Returns a <c>Result</c> whose <c>Ok</c> value is the computed <see cref="PineValue"/>,
    /// or an error message if the expression cannot be evaluated independently.
    /// </summary>
    /// <param name="expression">The expression to evaluate.</param>
    /// <param name="parseCache">Cache used when parsing encoded expressions.</param>
    /// <returns>A <see cref="Result{TError, TOk}"/> with an error description or the computed value.</returns>
    public static Result<string, PineValue> TryEvaluateExpressionIndependent(
        Expression expression,
        PineVMParseCache parseCache) =>
        TryEvalIndependent(expression, parseCache).ToPublicResult();

    internal static ValueEvalResult TryEvalIndependent(
        Expression expression,
        PineVMParseCache parseCache) =>
        TryEvalIndependent(expression, new IndependentEvaluation(parseCache, ForReduction: false));

    internal static ValueEvalResult TryFoldIndependent(Expression expression, PineVMParseCache parseCache) =>
        expression.ContainsMalformed
        ?
        ValueEvalResult.Err("Malformed syntax requires a branch-entry instruction")
        :
        TryEvalIndependent(expression, new IndependentEvaluation(parseCache, ForReduction: true));

    private readonly record struct IndependentEvaluation(PineVMParseCache Cache, bool ForReduction);

    private static ValueEvalResult TryEvalIndependent(Expression expression, IndependentEvaluation context) =>
        expression switch
        {
            Expression.Environment =>
            ValueEvalResult.Err("Expression depends on environment"),

            Expression.Literal literal =>
            ValueEvalResult.Ok(literal.Value),

            Expression.List list =>
            TryEvalIndependent(list, context),

            Expression.Builtin builtinExpr =>
            TryEvalIndependent(builtinExpr, context),

            Expression.Eval evalExpr =>
            TryEvalIndependent(evalExpr, context),

            Expression.Conditional conditional =>
            TryEvalIndependent(conditional, context),

            Expression.ConditionalChain chain =>
            TryEvalConditionalChain(chain, context),

            Expression.Switch dispatch =>
            TryEvalSwitch(dispatch, context),

            Expression.Label labelExpr =>
            TryEvalIndependent(labelExpr.Tagged, context),

            Expression.BuiltinBinary equal =>
            TryEvalBuiltinBinary(equal, context),

            Expression.IntegerComparison comparison =>
            TryEvalIntegerComparison(comparison, context),

            Expression.Length_Equal_Binary length =>
            length.LengthOnLeft
            ?
            TryEvalBinary(length.Sequence, length.Other, context, lengthOnLeft: true)
            :
            TryEvalBinary(length.Other, length.Sequence, context, lengthOnLeft: false),

            Expression.HeadSkip head =>
            TryEvalHeadSkip(head, context),

            Expression.Call or Expression.LetFunctions =>
            ValueEvalResult.Err("Scoped function bindings require lowering before evaluation"),

            _ =>
            throw new NotImplementedException(
                "TryEvalIndependent does not handle expression variant: " +
                expression.GetType().Name)
        };

    private static ValueEvalResult TryEvalSwitch(Expression.Switch dispatch, IndependentEvaluation context)
    {
        var selected = TryEvalIndependent(dispatch.Selector, context);

        return
            selected.Value is { } key
            ?
            TryEvalIndependent(dispatch.SelectBranch(key), context)
            :
            selected;
    }

    private static ValueEvalResult TryEvalConditionalChain(
        Expression.ConditionalChain chain,
        IndependentEvaluation context)
    {
        foreach (var condition in chain.Conditions)
        {
            var result = TryEvalIndependent(condition, context);

            if (result.Value is not { } value)
                return result;

            if (value != PineKernelValues.TrueValue)
                return TryEvalIndependent(chain.FalseBranch, context);
        }

        return TryEvalIndependent(chain.TrueBranch, context);
    }

    private static ValueEvalResult TryEvalBuiltinBinary(Expression.BuiltinBinary binary, IndependentEvaluation context)
    {
        var left = TryEvalIndependent(binary.Left, context);

        if (!left.IsOk)
            return left;

        var right = TryEvalIndependent(binary.Right, context);

        if (!right.IsOk)
            return right;

        return
            ValueEvalResult.Ok(
                binary.Function is BuiltinId.Equal
                ?
                (left.Value!.Equals(right.Value) ? PineKernelValues.TrueValue : PineKernelValues.FalseValue)
                :
                Kernel.ApplyFunctionGeneric(
                    BuiltinFunctions.ToName(binary.Function),
                    PineValue.List([left.Value!, right.Value!])));
    }

    private static ValueEvalResult TryEvalIntegerComparison(
        Expression.IntegerComparison comparison,
        IndependentEvaluation context)
    {
        var right = TryEvalIndependent(comparison.Right, context);

        if (!right.IsOk)
            return right;

        var left = TryEvalIndependent(comparison.Left, context);

        if (!left.IsOk)
            return left;

        return
            ValueEvalResult.Ok(
                Kernel.SignedIntegerFromValueRelaxed(right.Value!) is { } b &&
                Kernel.SignedIntegerFromValueRelaxed(left.Value!) is { } a
                ?
                Kernel.ValueFromBool(comparison.Strict ? a > b : a >= b)
                :
                PineValue.EmptyList);
    }

    private static ValueEvalResult TryEvalBinary(
        Expression left, Expression right, IndependentEvaluation context, bool? lengthOnLeft)
    {
        var first = TryEvalIndependent(left, context);

        if (!first.IsOk)
            return first;

        var second = TryEvalIndependent(right, context);

        if (!second.IsOk)
            return second;

        var firstValue = lengthOnLeft is true ? Kernel.length(first.Value!) : first.Value!;
        var secondValue = lengthOnLeft is false ? Kernel.length(second.Value!) : second.Value!;

        return
            ValueEvalResult.Ok(
                firstValue.Equals(secondValue) ? PineKernelValues.TrueValue : PineKernelValues.FalseValue);
    }

    private static ValueEvalResult TryEvalHeadSkip(Expression.HeadSkip head, IndependentEvaluation context)
    {
        var input = TryEvalIndependent(head.Input, context);

        return
            input.IsOk
            ?
            ValueEvalResult.Ok(Kernel.head(BuiltinFunctionSpecialized.skip(head.Count, input.Value!)))
            :
            input;
    }

    /// <summary>
    /// Attempts to evaluate a list expression by evaluating each item independently.
    /// On success, returns a concrete <see cref="PineValue.ListValue"/>; otherwise the first error encountered.
    /// </summary>
    /// <param name="listExpr">The list expression to evaluate.</param>
    /// <param name="parseCache">Cache used when parsing encoded expressions.</param>
    /// <returns>The evaluated list value or an error message.</returns>
    public static Result<string, PineValue> TryEvaluateExpressionIndependent(
        Expression.List listExpr,
        PineVMParseCache parseCache) =>
        TryEvalIndependent(listExpr, parseCache).ToPublicResult();

    private static ValueEvalResult TryEvalIndependent(
        Expression.List listExpr,
        IndependentEvaluation context)
    {
        var itemsValues = new PineValue[listExpr.Items.Length];

        for (var i = 0; i < listExpr.Items.Length; i++)
        {
            var itemResult =
                TryEvalIndependent(
                    listExpr.Items[i],
                    context);

            if (itemResult.Value is { } itemValue)
            {
                itemsValues[i] = itemValue;
            }
            else
            {
                return itemResult;
            }
        }

        return ValueEvalResult.Ok(PineValue.List(itemsValues));
    }

    /// <summary>
    /// Attempts to evaluate an Eval expression without a runtime environment.
    /// The encoded expression is parsed using <paramref name="parseCache"/>, the provided environment is inlined,
    /// and the inner expression is then evaluated independently.
    /// </summary>
    public static Result<string, PineValue> TryEvaluateExpressionIndependent(
        Expression.Eval evalExpr,
        PineVMParseCache parseCache) =>
        TryEvalIndependent(evalExpr, parseCache).ToPublicResult();

    private static ValueEvalResult TryEvalIndependent(
        Expression.Eval evalExpr,
        IndependentEvaluation context)
    {
        var evalEnvResult =
            TryEvalIndependent(
                evalExpr.Environment,
                context);

        if (evalEnvResult.Error is { } err)
        {
            return
                ValueEvalResult.Err(
                    "Failed evaluating env of eval expression: " + err);
        }

        if (evalEnvResult.Value is not { } envValue)
        {
            throw new InvalidOperationException(
                "Independent evaluation result contains neither a value nor an error");
        }

        var evalEncodedExprResult =
            TryEvalIndependent(
                evalExpr.Encoded,
                context);

        if (evalEncodedExprResult.Error is { } encodedErr)
        {
            return
                ValueEvalResult.Err(
                    "Failed to evaluate encoded expression: " + encodedErr);
        }

        if (evalEncodedExprResult.Value is not { } encodedOk)
        {
            throw new InvalidOperationException(
                "Independent evaluation result contains neither a value nor an error");
        }

        var decoded = context.Cache.ParseInternalExpressionWithoutResultAllocation(encodedOk);

        // A constant result is not a substitute for an Eval that must report branch entry.
        if (context.ForReduction && decoded.Error is { } error)
            return ValueEvalResult.Err(error);

        var parseOk = decoded.Executable;

        if (!parseOk.ReferencesEnvironment)
        {
            return
                TryEvalIndependent(parseOk, context);
        }

        /*
         * 2025-09-16: Disabled after observing Stack overflow here.
         * 

        Expression? Replacement(Expression expr)
        {
            if (expr is Expression.Environment)
            {
                return Expression.LiteralInstance(envValue);
            }

            return null;
        }

        var exprAfterInliningEnv =
            TransformPineExpressionWithOptionalReplacement(
                Replacement,
                parseOk);

        var evalInnerExprResult =
            TryEvaluateExpressionIndependent(exprAfterInliningEnv.expr, parseCache);

        if (evalInnerExprResult.IsErrOrNull() is { } innerErr)
        {
            return
                "Failed to evaluate inner expression: " + innerErr;
        }

        if (evalInnerExprResult.IsOkOrNull() is not { } innerOk)
        {
            throw new NotImplementedException(
                "Unexpected result type from evaluating inner expression: " + evalInnerExprResult);
        }

        return innerOk;
        */

        return ValueEvalResult.Err("Not following parse&eval");
    }

    /// <summary>
    /// Attempts to evaluate a conditional expression independently.
    /// Evaluates the condition and returns the value of either the true or false branch accordingly.
    /// </summary>
    /// <param name="conditionalExpr">The conditional expression.</param>
    /// <param name="parseCache">Cache used when parsing encoded expressions.</param>
    /// <returns>The result of the selected branch, or an error message if evaluation fails.</returns>
    public static Result<string, PineValue> TryEvaluateExpressionIndependent(
        Expression.Conditional conditionalExpr,
        PineVMParseCache parseCache) =>
        TryEvalIndependent(conditionalExpr, parseCache).ToPublicResult();

    private static ValueEvalResult TryEvalIndependent(
        Expression.Conditional conditionalExpr,
        IndependentEvaluation context)
    {
        var evalConditionResult =
            TryEvalIndependent(
                conditionalExpr.Condition,
                context);

        if (evalConditionResult.Error is { } conditionErr)
        {
            return
                ValueEvalResult.Err(
                    "Failed to evaluate condition: " + conditionErr);
        }

        if (evalConditionResult.Value is not { } conditionOk)
        {
            throw new InvalidOperationException(
                "Independent evaluation result contains neither a value nor an error");
        }

        if (conditionOk == PineKernelValues.TrueValue)
        {
            return
                TryEvalIndependent(
                    conditionalExpr.TrueBranch,
                    context);
        }

        return
            TryEvalIndependent(
                conditionalExpr.FalseBranch,
                context);
    }

    /// <summary>
    /// Attempts to evaluate a built-in function application independently.
    /// The input is first evaluated, then dispatched to <see cref="Kernel.ApplyFunctionGeneric(string, PineValue)"/>.
    /// </summary>
    /// <param name="builtinExpr">The built-in application expression.</param>
    /// <param name="parseCache">Cache used when parsing encoded expressions.</param>
    /// <returns>The computed value, or an error message if evaluation fails.</returns>
    public static Result<string, PineValue> TryEvaluateExpressionIndependent(
        Expression.Builtin builtinExpr,
        PineVMParseCache parseCache) =>
        TryEvalIndependent(builtinExpr, parseCache).ToPublicResult();

    private static ValueEvalResult TryEvalIndependent(
        Expression.Builtin builtinExpr,
        IndependentEvaluation context)
    {
        var evalInputResult =
            TryEvalIndependent(
                builtinExpr.Input,
                context);

        if (evalInputResult.Error is { } inputErr)
        {
            return
                ValueEvalResult.Err(
                    "Failed to evaluate built-in application input: " + inputErr);
        }

        if (evalInputResult.Value is not { } inputOk)
        {
            throw new InvalidOperationException(
                "Independent evaluation result contains neither a value nor an error");
        }

        return
            ValueEvalResult.Ok(
                Kernel.ApplyFunctionGeneric(BuiltinFunctions.ToName(builtinExpr.Function), inputOk));
    }

    /// <summary>
    /// Searches for a local reduction opportunity in the given <paramref name="expression"/>.
    /// If a reduction is found, returns the reduced expression; otherwise returns <c>null</c>.
    /// Optional environment constraints may enable more reductions.
    /// </summary>
    /// <param name="expression">The expression to inspect.</param>
    /// <param name="envConstraintId">Optional structural constraints for values taken from the environment.</param>
    /// <param name="parseCache">Cache used when parsing encoded expressions.</param>
    /// <returns>A reduced expression or <c>null</c> if no reduction applies.</returns>
    public static Expression? SearchForExpressionReduction(
        Expression expression,
        PineValueClass? envConstraintId,
        PineVMParseCache parseCache)
    {
        if (expression is Expression.Literal)
            return null;

        if (ExpressionAnalysis.TryParseAsLiteral(expression) is { } literalValue)
        {
            return Expression.LiteralInstance(literalValue);
        }

        if (envConstraintId is not null &&
            ExpressionAnalysis.TryParseExprAsPathInEnv(expression) is { } parsedAsPath)
        {
            if (envConstraintId.TryGetValue(parsedAsPath) is { } fromEnvConstraint)
            {
                return Expression.LiteralInstance(fromEnvConstraint);
            }
        }

        var attemptedEvaluation = false;

        Expression? AttemptReduceViaEval()
        {
            if (expression.ReferencesEnvironment || attemptedEvaluation)
            {
                return null;
            }

            attemptedEvaluation = true;

            return
                TryFoldIndependent(expression, parseCache).Value is { } value
                ?
                Expression.LiteralInstance(value)
                :
                null;
        }

        if (expression is Expression.BuiltinBinary or Expression.Length_Equal_Binary or Expression.HeadSkip &&
            AttemptReduceViaEval() is { } evaluated)
        {
            return evaluated;
        }

        switch (expression)
        {
            case Expression.Builtin:
            case Expression.BuiltinBinary:
                var rootBuiltinExpr =
                    Expression.TryGetBuiltinApplication(expression)
                    ?? throw new InvalidOperationException("Expected a builtin application.");

                Expression ContinueWithReducedInput(Expression newInput) =>
                    Expression.BuiltinInst(
                        function: rootBuiltinExpr.Function,
                        input: newInput);

                switch (rootBuiltinExpr.Function)
                {
                    case BuiltinId.Equal:
                        {
                            if (rootBuiltinExpr.Input is { IsList: true } inputList)
                            {
                                if (TryReduceEqualityOfSingleFieldTags(inputList, parseCache) is { } reducedEquality)
                                {
                                    return reducedEquality;
                                }

                                if (envConstraintId is not null)
                                {
                                    var reducedArguments = new Expression[inputList.Length];

                                    for (var index = 0; index < reducedArguments.Length; index++)
                                    {
                                        reducedArguments[index] =
                                            SearchForExpressionReductionRecursive(
                                                maxDepth: 5,
                                                expression: inputList[index],
                                                parseCache: parseCache,
                                                envConstraintId: envConstraintId);
                                    }

                                    var listLengthLowerBounds = new List<int>();

                                    var listConcreteValues = new List<PineValue>();

                                    foreach (var item in reducedArguments)
                                    {
                                        foreach (var itemBounds in EnumerateInferListLengthBounds(item, envConstraintId, parseCache))
                                        {
                                            if (itemBounds.lower is { } lowerBound)
                                            {
                                                listLengthLowerBounds.Add(lowerBound);
                                            }
                                        }

                                        if (item is Expression.Literal literal)
                                        {
                                            listConcreteValues.Add(literal.Value);
                                        }
                                    }

                                    if (1 < listConcreteValues.Count)
                                    {
                                        for (var i = 1; i < listConcreteValues.Count; i++)
                                        {
                                            if (listConcreteValues[i] != listConcreteValues[0])
                                            {
                                                return Expression.LiteralInstance(PineKernelValues.FalseValue);
                                            }
                                        }
                                    }

                                    var listLengthLowerBound =
                                        listLengthLowerBounds.Count is 0
                                        ?
                                        (int?)null
                                        :
                                        listLengthLowerBounds.Max();

                                    int? prevItemFixedLength = null;

                                    foreach (var item in inputList.Items)
                                    {
                                        int? itemFixedLength = null;

                                        if (item is Expression.Literal equalArgLiteral)
                                        {
                                            if (equalArgLiteral.Value is PineValue.ListValue equalArgLiteralList)
                                            {
                                                itemFixedLength = equalArgLiteralList.Items.Length;
                                            }
                                        }

                                        if (item is Expression.List equalArgList)
                                        {
                                            itemFixedLength = equalArgList.Items.Length;
                                        }

                                        if (itemFixedLength.HasValue)
                                        {
                                            if (itemFixedLength < listLengthLowerBound ||
                                                (prevItemFixedLength.HasValue &&
                                                itemFixedLength.Value != prevItemFixedLength.Value))
                                            {
                                                return Expression.LiteralInstance(PineKernelValues.FalseValue);
                                            }

                                            prevItemFixedLength = itemFixedLength;
                                        }
                                    }
                                }
                            }

                            return AttemptReduceViaEval();
                        }

                    case BuiltinId.Head:
                        {
                            if (ApplyBuiltinFunctionHeadToAllBranches(rootBuiltinExpr.Input) is { } reducedBranches)
                            {
                                return
                                    SearchForExpressionReduction(reducedBranches, envConstraintId, parseCache)
                                    ??
                                    reducedBranches;
                            }

                            return AttemptReduceViaEval();
                        }

                    case BuiltinId.Skip:
                        {
                            if (rootBuiltinExpr.Input is { IsList: true, Length: 2 } inputList)
                            {
                                var countExpr = inputList.Items[0];
                                var seqExpr = inputList.Items[1];

                                if (TryFoldIndependent(countExpr, parseCache).Value is
                                    { } okSkipCountValue &&
                                    Kernel.SignedIntegerFromValueRelaxed(okSkipCountValue) is { } okSkipCount)
                                {
                                    var count = (int)BigInteger.Min(int.MaxValue, BigInteger.Max(0, okSkipCount));

                                    if (ApplyBuiltinFunctionSkipToAllBranches(count, seqExpr) is { } reducedSkip)
                                    {
                                        return
                                            SearchForExpressionReduction(reducedSkip, envConstraintId, parseCache)
                                            ??
                                            reducedSkip;
                                    }
                                }

                                return AttemptReduceViaEval();
                            }

                            return AttemptReduceViaEval();
                        }

                    case BuiltinId.Take:
                        {
                            if (rootBuiltinExpr.Input is { IsList: true, Length: 2 } takeInput)
                            {
                                var countExpr = takeInput.Items[0];
                                var srcExpr = takeInput.Items[1];

                                if (TryFoldIndependent(countExpr, parseCache).Value is
                                    { } okTakeCountValue &&
                                    Kernel.SignedIntegerFromValueRelaxed(okTakeCountValue) is { } okTakeCount)
                                {
                                    var count = (int)BigInteger.Min(int.MaxValue, BigInteger.Max(0, okTakeCount));

                                    if (ApplyBuiltinFunctionTakeToAllBranches(count, srcExpr) is { } reducedTake)
                                    {
                                        return
                                            SearchForExpressionReduction(reducedTake, envConstraintId, parseCache)
                                            ??
                                            reducedTake;
                                    }
                                }

                                return AttemptReduceViaEval();
                            }

                            return AttemptReduceViaEval();
                        }

                    case BuiltinId.Reverse:
                        {
                            if (ApplyBuiltinFunctionReverseToAllBranches(rootBuiltinExpr.Input) is { } reducedRev)
                            {
                                return
                                    SearchForExpressionReduction(reducedRev, envConstraintId, parseCache)
                                    ??
                                    reducedRev;
                            }

                            return AttemptReduceViaEval();
                        }

                    case BuiltinId.Concat:
                        {
                            if (rootBuiltinExpr.Input is { IsList: true } inputList)
                            {
                                if (inputList.Items.Length is 0)
                                {
                                    return AttemptReduceViaEval();
                                }

                                if (inputList.Items.Length is 1)
                                {
                                    return inputList.Items[0];
                                }

                                var firstArgExpr = inputList.Items[0];

                                /*
                                if (firstArgExpr is Expression.ListExpression ||
                                    firstArgExpr is Expression.LiteralExpression firstLiteral && firstLiteral.Value is PineValue.ListValue)
                                */
                                {
                                    var nonEmptyItems = new List<Expression>(capacity: inputList.Items.Length);

                                    for (var i = 0; i < inputList.Items.Length; ++i)
                                    {
                                        var argItem = inputList.Items[i];

                                        if (argItem is Expression.List argList && argList.Items.Length is 0)
                                            continue;

                                        if (argItem is Expression.Literal argLiteral)
                                        {
                                            if (argLiteral.Value is PineValue.ListValue listValue &&
                                                listValue.Items.Length is 0)
                                            {
                                                continue;
                                            }
                                        }

                                        nonEmptyItems.Add(argItem);
                                    }

                                    if (nonEmptyItems.Count < inputList.Items.Length)
                                    {
                                        if (nonEmptyItems.Count is 0)
                                        {
                                            return Expression.LiteralInstance(PineValue.EmptyList);
                                        }

                                        if (nonEmptyItems.Count is 1)
                                        {
                                            return nonEmptyItems[0];
                                        }

                                        return
                                            ContinueWithReducedInput(Expression.ListInst(nonEmptyItems));
                                    }
                                }

                                var items = new List<Expression>();

                                foreach (var argument in inputList.Items)
                                {
                                    if (argument is not Expression.List subList)
                                    {
                                        if (argument is Expression.Literal subLiteral &&
                                            subLiteral.Value is PineValue.ListValue subLiteralList)
                                        {
                                            for (var i = 0; i < subLiteralList.Items.Length; i++)
                                            {
                                                items.Add(Expression.LiteralInstance(subLiteralList.Items.Span[i]));
                                            }

                                            continue;
                                        }

                                        return AttemptReduceViaEval();
                                    }

                                    items.AddRange(subList.Items);
                                }

                                return Expression.ListInst(items);
                            }

                            return AttemptReduceViaEval();
                        }

                    case BuiltinId.Length:
                        return TryReduceLength(rootBuiltinExpr.Input) ?? AttemptReduceViaEval();

                    case BuiltinId.IntAdd:
                        {
                            if (rootBuiltinExpr.Input is { IsList: true } addInputList)
                            {
                                var reducedBuiltinExpr =
                                    ReduceFlattenedIntegerBuiltinApplication(
                                        BuiltinId.IntAdd,
                                        addInputList.Items,
                                        parseCache);

                                if (reducedBuiltinExpr is not null)
                                {
                                    return reducedBuiltinExpr;
                                }
                            }

                            return AttemptReduceViaEval();
                        }

                    case BuiltinId.IntMul:
                        {
                            if (rootBuiltinExpr.Input is { IsList: true } mulInputList)
                            {
                                var reducedBuiltinExpr =
                                    ReduceFlattenedIntegerBuiltinApplication(
                                        BuiltinId.IntMul,
                                        mulInputList.Items,
                                        parseCache);

                                if (reducedBuiltinExpr is not null)
                                {
                                    return reducedBuiltinExpr;
                                }
                            }

                            return AttemptReduceViaEval();
                        }

                    default:
                        return AttemptReduceViaEval();
                }

            case Expression.Conditional conditional:
                {
                    if (TryReduceHeadMatchWithNonemptyCheck(conditional) is { } reducedHeadMatch)
                    {
                        return reducedHeadMatch;
                    }

                    if (TryMergeAdjacentSliceMatches(conditional) is { } mergedSliceMatch)
                    {
                        return mergedSliceMatch;
                    }

                    if (!conditional.Condition.ReferencesEnvironment)
                    {
                        if (TryFoldIndependent(
                            conditional.Condition,
                            parseCache).Value is { } conditionValue)
                        {
                            return
                                conditionValue == PineKernelValues.TrueValue
                                ?
                                conditional.TrueBranch
                                :
                                conditional.FalseBranch;
                        }
                    }

                    if (conditional.TrueBranch == conditional.FalseBranch)
                    {
                        return conditional.TrueBranch;
                    }

                    if (Expression.TryGetBuiltinInput(conditional.Condition, BuiltinId.Equal)
                        is { IsList: true, Length: 2 } equalArgsList)
                    {
                        if (equalArgsList.Items[1] is Expression.Literal { Value: var val1 })
                        {
                            if (val1 == PineKernelValues.FalseValue &&
                                IsKnownBooleanExpression(equalArgsList.Items[0]))
                            {
                                return
                                    Expression.ConditionalInst(
                                        condition: equalArgsList.Items[0],
                                        trueBranch: conditional.FalseBranch,
                                        falseBranch: conditional.TrueBranch);

                            }

                            if (val1 == PineKernelValues.TrueValue &&
                                IsKnownBooleanExpression(equalArgsList.Items[0]))
                            {
                                return
                                    Expression.ConditionalInst(
                                        condition: equalArgsList.Items[0],
                                        falseBranch: conditional.FalseBranch,
                                        trueBranch: conditional.TrueBranch);
                            }
                        }

                        if (equalArgsList.Items[0] is Expression.Literal { Value: var val0 })
                        {
                            if (val0 == PineKernelValues.FalseValue &&
                                IsKnownBooleanExpression(equalArgsList.Items[1]))
                            {
                                return
                                    Expression.ConditionalInst(
                                        condition: equalArgsList.Items[1],
                                        trueBranch: conditional.FalseBranch,
                                        falseBranch: conditional.TrueBranch);
                            }

                            if (val0 == PineKernelValues.TrueValue &&
                                IsKnownBooleanExpression(equalArgsList.Items[1]))
                            {
                                return
                                    Expression.ConditionalInst(
                                        condition: equalArgsList.Items[1],
                                        falseBranch: conditional.FalseBranch,
                                        trueBranch: conditional.TrueBranch);
                            }
                        }
                    }

                    return AttemptReduceViaEval();
                }

            case Expression.Length_Equal_Binary length:
                if (TryReduceLength(length.Sequence) is { } reducedLength)
                {
                    var equality =
                        length.LengthOnLeft
                        ?
                        Expression.BuiltinBinaryInst(BuiltinId.Equal, reducedLength, length.Other)
                        :
                        Expression.BuiltinBinaryInst(BuiltinId.Equal, length.Other, reducedLength);

                    return SearchForExpressionReduction(equality, envConstraintId, parseCache) ?? equality;
                }

                return AttemptReduceViaEval();

            case Expression.IntegerComparison:
                return AttemptReduceViaEval();

            case Expression.HeadSkip head:
                return TryReduceSelectListItem(head.Input, head.Count) ?? AttemptReduceViaEval();

            case Expression.Switch dispatch:
                return SearchForExpressionReduction(dispatch.Expand(), envConstraintId, parseCache);

            case Expression.ConditionalChain chain:
                return SearchForExpressionReduction(chain.Expand(), envConstraintId, parseCache);

            case Expression.Literal:
            case Expression.List:
            case Expression.Eval:
            case Expression.Environment:
            case Expression.Label:
                return AttemptReduceViaEval();

            case Expression.Call:
            case Expression.LetFunctions:
                return null;

            default:
                throw new NotImplementedException(
                    nameof(SearchForExpressionReduction) + " does not handle expression variant: " +
                    expression.GetType().Name);
        }
    }

    private static Expression? TryReduceLength(ExpressionInput input)
    {
        if (input.IsList)
            return Expression.LiteralInstance(IntegerEncoding.EncodeSignedInteger(input.Length));

        if (input.GeneralExpression is Expression.Literal literal)
            return Expression.LiteralInstance(Kernel.length(literal.Value));

        if (Expression.TryGetBuiltinInput(input.GeneralExpression, BuiltinId.Concat) is not { IsList: true } sequences)
            return null;

        var length = BigInteger.Zero;

        foreach (var sequence in sequences)
        {
            if (sequence is Expression.List list)
                length += list.Items.Length;

            else if (sequence is Expression.Literal { Value: PineValue.ListValue value })
                length += value.Items.Length;

            else
                return null;
        }

        return Expression.LiteralInstance(IntegerEncoding.EncodeSignedInteger(length));
    }

    private static Expression? ApplyBuiltinFunctionHeadToAllBranches(ExpressionInput input) =>
        input.IsList
        ?
        input.Length is 0 ? Expression.LiteralInstance(PineValue.EmptyList) : input[0]
        :
        ApplyBuiltinFunctionHeadToAllBranches(input.ToExpression());

    private static Expression? ApplyBuiltinFunctionReverseToAllBranches(ExpressionInput input)
    {
        if (!input.IsList)
            return ApplyBuiltinFunctionReverseToAllBranches(input.ToExpression());

        if (input.Length <= 1)
            return input.ToExpression();

        var reversed = new Expression[input.Length];

        for (var index = 0; index < reversed.Length; index++)
            reversed[index] = input[reversed.Length - index - 1];

        return
            new Expression.List(
                System.Runtime.InteropServices.ImmutableCollectionsMarshal.AsImmutableArray(reversed));
    }

    private static Expression? TryReduceEqualityOfSingleFieldTags(
        ExpressionInput input,
        PineVMParseCache parseCache)
    {
        if (input.Items.Length is not 2)
            return null;

        var left = TryUnwrapSingleFieldTagFromAllBranches(input.Items[0], parseCache);
        var right = TryUnwrapSingleFieldTagFromAllBranches(input.Items[1], parseCache);

        if (left is null ||
            right is null ||
            left.Value.marker != right.Value.marker ||
            left.Value.tag != right.Value.tag)
        {
            return null;
        }

        return Expression.BuiltinBinaryInst(BuiltinId.Equal, left.Value.inner, right.Value.inner);
    }

    internal static (PineValue? marker, PineValue tag, Expression inner)? TryUnwrapSingleFieldTagFromAllBranches(
        Expression expression,
        PineVMParseCache parseCache)
    {
        switch (expression)
        {
            case Expression.List
            {
                Items.Length: 3,
                Items:
                [
                    Expression.Literal marker,
                    Expression.Literal tag,
                    var inner
                ]
            }:
                return (marker.Value, tag.Value, inner);

            case Expression.List
            {
                Items.Length: 2,
                Items:
                [
                    Expression.Literal tag,
                    Expression.List { Items.Length: 1 } fields
                ]
            }:
                return (null, tag.Value, fields.Items[0]);

            case Expression.Literal
            {
                Value: PineValue.ListValue
                {
                    Items.Length: 3
                } taggedValue
            }:
                {
                    var items = taggedValue.Items.Span;

                    return
                        (items[0],
                        items[1],
                        Expression.LiteralInstance(items[2]));
                }

            case Expression.Literal
            {
                Value: PineValue.ListValue
                {
                    Items.Length: 2
                } taggedValue
            }:
                {
                    var items = taggedValue.Items.Span;

                    if (items[1] is not PineValue.ListValue { Items.Length: 1 } fields)
                        return null;

                    return (null, items[0], Expression.LiteralInstance(fields.Items.Span[0]));
                }

            case Expression.Switch dispatch:
                return TryUnwrapSingleFieldTagFromAllBranches(dispatch.Expand(), parseCache);

            case Expression.ConditionalChain chain:
                return TryUnwrapSingleFieldTagFromAllBranches(chain.Expand(), parseCache);

            case Expression.Conditional conditional:
                {
                    var trueBranch =
                        TryUnwrapSingleFieldTagFromAllBranches(
                            conditional.TrueBranch,
                            parseCache);

                    var falseBranch =
                        TryUnwrapSingleFieldTagFromAllBranches(
                            conditional.FalseBranch,
                            parseCache);

                    if (trueBranch is null ||
                        falseBranch is null ||
                        trueBranch.Value.marker != falseBranch.Value.marker ||
                        trueBranch.Value.tag != falseBranch.Value.tag)
                    {
                        return null;
                    }

                    return
                        (trueBranch.Value.marker,
                        trueBranch.Value.tag,
                        Expression.ConditionalInst(
                            conditional.Condition,
                            falseBranch: falseBranch.Value.inner,
                            trueBranch: trueBranch.Value.inner));
                }

            case Expression.Eval
            {
                Encoded: Expression.Literal encoded
            } eval:
                {
                    var parsed =
                        parseCache.ParseInternalExpressionWithoutResultAllocation(encoded.Value).Expression;

                    if (parsed is null)
                        return null;

                    var unwrapped =
                        TryUnwrapSingleFieldTagFromAllBranches(parsed, parseCache);

                    if (unwrapped is null)
                        return null;

                    var specializedEncoded =
                        ExpressionValueEncoding.EncodeExpressionAsValue(unwrapped.Value.inner);

                    return
                        (unwrapped.Value.marker,
                        unwrapped.Value.tag,
                        new Expression.Eval(
                            Expression.LiteralInstance(specializedEncoded),
                            eval.Environment));
                }

            case Expression.Label label:
                {
                    var unwrapped =
                        TryUnwrapSingleFieldTagFromAllBranches(label.Tagged, parseCache);

                    if (unwrapped is null)
                        return null;

                    return
                        (unwrapped.Value.marker,
                        unwrapped.Value.tag,
                        new Expression.Label(label.Value, unwrapped.Value.inner));
                }

            case Expression.Literal:
            case Expression.List:
            case Expression.Eval:
            case Expression.Builtin:
            case Expression.Environment:
            case Expression.BuiltinBinary:
            case Expression.IntegerComparison:
            case Expression.Length_Equal_Binary:
            case Expression.HeadSkip:
            case Expression.Call:
            case Expression.LetFunctions:
                return null;

            default:
                throw new NotImplementedException(
                    nameof(TryUnwrapSingleFieldTagFromAllBranches) + " does not handle expression variant: " +
                    expression.GetType().Name);
        }
    }

    private static Expression? TryReduceHeadMatchWithNonemptyCheck(
        Expression.Conditional conditional)
    {
        if (!IsFalseLiteral(conditional.FalseBranch))
            return null;

        if (TryParseHeadEqualsLiteral(conditional.Condition) is { } headMatch &&
            TryParseNotEmpty(conditional.TrueBranch) is { } notEmptySource &&
            (headMatch.source, headMatch.offset) == notEmptySource)
        {
            return BuildSliceMatch(headMatch.source, headMatch.offset, [headMatch.expectedValue]);
        }

        if (TryParseNotEmpty(conditional.Condition) is { } conditionNotEmptySource &&
            TryParseHeadEqualsLiteral(conditional.TrueBranch) is { } trueHeadMatch &&
            conditionNotEmptySource == (trueHeadMatch.source, trueHeadMatch.offset))
        {
            return BuildSliceMatch(trueHeadMatch.source, trueHeadMatch.offset, [trueHeadMatch.expectedValue]);
        }

        return null;
    }

    private static Expression? TryMergeAdjacentSliceMatches(
        Expression.Conditional conditional)
    {
        if (!IsFalseLiteral(conditional.FalseBranch) ||
            TryParseSliceMatch(conditional.Condition) is not { } conditionMatch ||
            TryParseSliceMatch(conditional.TrueBranch) is not { } trueMatch ||
            conditionMatch.source != trueMatch.source)
        {
            return null;
        }

        if (conditionMatch.offset > int.MaxValue - conditionMatch.expectedValues.Items.Length ||
            trueMatch.offset > int.MaxValue - trueMatch.expectedValues.Items.Length)
        {
            return null;
        }

        var conditionEnd = conditionMatch.offset + conditionMatch.expectedValues.Items.Length;
        var trueEnd = trueMatch.offset + trueMatch.expectedValues.Items.Length;

        if (Math.Min(conditionMatch.offset, trueMatch.offset) is not 0 ||
            (conditionEnd != trueMatch.offset && trueEnd != conditionMatch.offset))
        {
            return null;
        }

        var combinedValues = new PineValue[Math.Max(conditionEnd, trueEnd)];

        conditionMatch.expectedValues.Items.Span.CopyTo(combinedValues.AsSpan(conditionMatch.offset));
        trueMatch.expectedValues.Items.Span.CopyTo(combinedValues.AsSpan(trueMatch.offset));

        return BuildSliceMatch(conditionMatch.source, offset: 0, combinedValues);
    }

    private static (Expression source, int offset, PineValue expectedValue)? TryParseHeadEqualsLiteral(
        Expression expression)
    {
        if (TryParseBinaryEqual(expression) is not { } equalArgs)
            return null;

        if (TryParseHeadSource(equalArgs.left) is { } leftSource &&
            equalArgs.right is Expression.Literal rightLiteral &&
            CanRepresentHeadMatchAsListSlice(rightLiteral.Value))
        {
            return (leftSource.source, leftSource.offset, rightLiteral.Value);
        }

        if (TryParseHeadSource(equalArgs.right) is { } rightSource &&
            equalArgs.left is Expression.Literal leftLiteral &&
            CanRepresentHeadMatchAsListSlice(leftLiteral.Value))
        {
            return (rightSource.source, rightSource.offset, leftLiteral.Value);
        }

        return null;
    }

    private static bool CanRepresentHeadMatchAsListSlice(PineValue expectedValue) =>
        expectedValue is not PineValue.BlobValue { Bytes.Length: 1 };

    private static (Expression source, int offset)? TryParseHeadSource(Expression expression) =>
        expression is Expression.HeadSkip head
        ?
        (head.Input, Math.Max(0, head.Count))
        :
        Expression.TryGetBuiltinInput(expression, BuiltinId.Head) is { GeneralExpression: { } source }
        ?
        ParseSliceSource(source)
        :
        null;

    private static (Expression source, int offset) ParseSliceSource(Expression expression) =>
        Expression.TryGetBuiltinInput(expression, BuiltinId.Skip) is { IsList: true, Length: 2 } input &&
        input[0] is Expression.Literal count &&
        Kernel.SignedIntegerFromValueRelaxed(count.Value) is { } integer && integer <= int.MaxValue
        ?
        (input[1], (int)BigInteger.Max(0, integer))
        :
        (expression, 0);

    private static (Expression source, int offset)? TryParseNotEmpty(Expression expression)
    {
        if (TryParseBinaryEqual(expression) is not { } outerEqual)
            return null;

        Expression? emptyCheck = null;

        if (IsFalseLiteral(outerEqual.left))
            emptyCheck = outerEqual.right;

        if (IsFalseLiteral(outerEqual.right))
            emptyCheck = outerEqual.left;

        if (emptyCheck is Expression.Length_Equal_Binary length && IsIntegerZero(length.Other))
            return ParseSliceSource(length.Sequence);

        if (emptyCheck is null || TryParseBinaryEqual(emptyCheck) is not { } emptyEqual)
            return null;

        if (TryParseLengthComparedWithZero(emptyEqual.left, emptyEqual.right) is { } leftSource)
            return leftSource;

        return TryParseLengthComparedWithZero(emptyEqual.right, emptyEqual.left);
    }

    private static (Expression source, int offset)? TryParseLengthComparedWithZero(
        Expression lengthExpression,
        Expression zeroExpression)
    {
        if (Expression.TryGetBuiltinInput(lengthExpression, BuiltinId.Length)
            is not { GeneralExpression: { } source } || !IsIntegerZero(zeroExpression))
        {
            return null;
        }

        return ParseSliceSource(source);
    }

    private static bool IsIntegerZero(Expression expression) =>
        expression is Expression.Literal literal && literal.Value == IntegerEncoding.EncodeSignedInteger(0);

    private static (
        Expression source,
        int offset,
        PineValue.ListValue expectedValues)? TryParseSliceMatch(
        Expression expression)
    {
        if (TryParseBinaryEqual(expression) is not { } equalArgs)
            return null;

        if (TryParseSliceComparedWithLiteral(equalArgs.left, equalArgs.right) is { } leftMatch)
            return leftMatch;

        return TryParseSliceComparedWithLiteral(equalArgs.right, equalArgs.left);
    }

    private static (
        Expression source,
        int offset,
        PineValue.ListValue expectedValues)? TryParseSliceComparedWithLiteral(
        Expression sliceExpression,
        Expression literalExpression)
    {
        if (Expression.TryGetBuiltinInput(sliceExpression, BuiltinId.Take) is
            not { IsList: true, Length: 2 } takeArguments ||
            takeArguments.Items[0] is not Expression.Literal takeCountLiteral ||
            Kernel.SignedIntegerFromValueRelaxed(takeCountLiteral.Value) is not { } takeCount ||
            takeCount < 0 ||
            literalExpression is
            not Expression.Literal
            {
                Value: PineValue.ListValue expectedValues
            } ||
            takeCount != expectedValues.Items.Length)
        {
            return null;
        }

        var source = takeArguments.Items[1];
        var offset = 0;

        if (Expression.TryGetBuiltinInput(source, BuiltinId.Skip) is { IsList: true, Length: 2 } skipArguments &&
            skipArguments.Items[0] is Expression.Literal skipCountLiteral &&
            Kernel.SignedIntegerFromValueRelaxed(skipCountLiteral.Value) is { } skipCount &&
            skipCount >= 0 &&
            skipCount <= int.MaxValue)
        {
            offset = (int)skipCount;
            source = skipArguments.Items[1];
        }

        return (source, offset, expectedValues);
    }

    private static (Expression left, Expression right)? TryParseBinaryEqual(
        Expression expression)
    {
        if (Expression.TryGetBuiltinInput(expression, BuiltinId.Equal) is { IsList: true, Length: 2 } arguments)
        {
            return (arguments.Items[0], arguments.Items[1]);
        }

        return null;
    }

    private static bool IsFalseLiteral(Expression expression) =>
        expression is Expression.Literal { Value: var value } &&
        value == PineKernelValues.FalseValue;

    private static Expression BuildSliceMatch(
        Expression source,
        int offset,
        ReadOnlySpan<PineValue> expectedValues)
    {
        var sliceSource = source;

        if (offset is not 0)
        {
            sliceSource =
                Expression.BuiltinBinaryInst(
                    BuiltinId.Skip,
                    Expression.LiteralInstance(IntegerEncoding.EncodeSignedInteger(offset)),
                    source);
        }

        var slice =
            Expression.BuiltinBinaryInst(
                BuiltinId.Take,
                Expression.LiteralInstance(IntegerEncoding.EncodeSignedInteger(expectedValues.Length)),
                sliceSource);

        return
            Expression.BuiltinBinaryInst(
                BuiltinId.Equal,
                slice,
                Expression.LiteralInstance(PineValue.List(expectedValues.ToArray())));
    }


    /// <summary>
    /// Returns <c>true</c> when <paramref name="expression"/> is statically
    /// known to evaluate to a Pine built-in boolean value
    /// (<see cref="PineKernelValues.TrueValue"/> or
    /// <see cref="PineKernelValues.FalseValue"/>).
    /// <para>
    /// This is conservative: it only returns <c>true</c> when the expression
    /// is one of a small set of forms guaranteed to produce a boolean.
    /// It is used to gate optimizations that would otherwise be unsound for
    /// non-boolean values whose byte representation collides with that of
    /// <see cref="PineKernelValues.TrueValue"/> (<c>Blob([4])</c>) or
    /// <see cref="PineKernelValues.FalseValue"/> (<c>Blob([2])</c>).
    /// In particular, the byte sequence <c>[0x02]</c> arises from
    /// <c>Pine_kernel.skip [ 1, 2 ]</c> and
    /// <c>[0x04]</c> from <c>Pine_kernel.skip [ 1, 4 ]</c>, neither of which
    /// is intended to be interpreted as a boolean.
    /// </para>
    /// </summary>
    /// <param name="expression">The expression to inspect.</param>
    /// <returns><c>true</c> if the expression is provably boolean; otherwise <c>false</c>.</returns>
    public static bool IsKnownBooleanExpression(Expression expression)
    {
        return expression switch
        {
            Expression.Literal literal =>
            literal.Value == PineKernelValues.TrueValue ||
            literal.Value == PineKernelValues.FalseValue,

            Expression.Builtin builtinExpr =>
            builtinExpr.Function switch
            {
                BuiltinId.Equal => true,
                BuiltinId.IntIsSortedAsc => true,

                _ =>
                false,
            },

            Expression.Conditional conditional =>
            IsKnownBooleanExpression(conditional.TrueBranch) &&
            IsKnownBooleanExpression(conditional.FalseBranch),

            Expression.ConditionalChain chain =>
            IsKnownBooleanExpression(chain.TrueBranch) && IsKnownBooleanExpression(chain.FalseBranch),

            Expression.Switch dispatch =>
            IsKnownBooleanExpression(dispatch.Default) &&
            dispatch.Arms.All(arm => IsKnownBooleanExpression(arm.Branch)),

            Expression.Label labelExpr =>
            IsKnownBooleanExpression(labelExpr.Tagged),

            Expression.BuiltinBinary binary => binary.Function is BuiltinId.Equal or BuiltinId.IntIsSortedAsc,
            Expression.Length_Equal_Binary => true,

            // A comparison can also return [] for an invalid integer.
            Expression.IntegerComparison or Expression.Environment or Expression.Eval or Expression.HeadSkip or Expression.List or
            Expression.Call or Expression.LetFunctions =>
            false,

            _ =>
            throw new NotImplementedException(
                nameof(IsKnownBooleanExpression) + " does not handle expression variant: " + expression.GetType().Name),
        };
    }

    /// <summary>
    /// For example, <c>int_add([int_add([a, b]), c])</c> becomes <c>[a, b, c]</c>.
    /// Returns <c>null</c> if no flattening was possible (no nested same-function applications found).
    /// </summary>
    private static IReadOnlyList<Expression>? FlattenNestedBuiltinApplication(
        BuiltinId functionName,
        IReadOnlyList<Expression> items)
    {
        List<Expression>? flattened = null;

        for (var i = 0; i < items.Count; i++)
        {
            var item = items[i];

            if (Expression.TryGetBuiltinInput(item, functionName) is { IsList: true } innerList)
            {
                if (flattened is null)
                {
                    flattened = new(items.Count);

                    for (var prior = 0; prior < i; prior++)
                        flattened.Add(items[prior]);
                }

                for (var j = 0; j < innerList.Items.Length; j++)
                {
                    flattened.Add(innerList.Items[j]);
                }
            }
            else
            {
                flattened?.Add(item);
            }
        }

        return flattened;
    }

    private static Expression? ReduceFlattenedIntegerBuiltinApplication(
        BuiltinId functionName,
        IReadOnlyList<Expression> originalItems,
        PineVMParseCache parseCache)
    {
        var flattenedItems =
            FlattenNestedBuiltinApplication(functionName, originalItems);

        var reducedItems =
            flattenedItems ?? originalItems;

        var changed =
            flattenedItems is not null;

        var firstConstant = -1;
        var foldedConstant = BigInteger.Zero;
        List<Expression>? variables = null;

        for (var i = 0; i < reducedItems.Count; i++)
        {
            if (reducedItems[i] is not Expression.Literal literal ||
                Kernel.SignedIntegerFromValueRelaxed(literal.Value) is not { } constant)
            {
                variables?.Add(reducedItems[i]);
                continue;
            }

            if (firstConstant < 0)
            {
                firstConstant = i;
                foldedConstant = constant;
                continue;
            }

            if (variables is null)
            {
                variables = new(reducedItems.Count - 2);

                for (var prior = 0; prior < i; prior++)
                {
                    if (prior != firstConstant)
                        variables.Add(reducedItems[prior]);
                }
            }

            foldedConstant =
                functionName switch
                {
                    BuiltinId.IntAdd => foldedConstant + constant,
                    BuiltinId.IntMul => foldedConstant * constant,

                    _ =>
                    throw new NotSupportedException($"Unsupported integer kernel application: {functionName}")
                };
        }

        if (variables is not null)
        {
            reducedItems =
                [
                Expression.LiteralInstance(IntegerEncoding.EncodeSignedInteger(foldedConstant)),
                .. variables
                ];

            changed = true;
        }

        if (functionName is BuiltinId.IntAdd &&
            CombineRepeatedLinearIntegerTerms(reducedItems) is { } combinedItems)
        {
            if (combinedItems.Count is 1)
                return combinedItems[0];

            reducedItems = combinedItems;
            changed = true;
        }

        if (!changed)
        {
            return null;
        }

        var reducedExpr =
            Expression.BuiltinListInst(functionName, reducedItems);

        if (!reducedExpr.ReferencesEnvironment)
        {
            if (TryFoldIndependent(reducedExpr, parseCache).Value is { } okValue)
            {
                return Expression.LiteralInstance(okValue);
            }
        }

        return reducedExpr;
    }

    /// <summary>
    /// Combines structurally equal linear terms while retaining one integer kernel application
    /// to preserve validation and canonicalization of the shared operand.
    /// </summary>
    private static IReadOnlyList<Expression>? CombineRepeatedLinearIntegerTerms(
        IReadOnlyList<Expression> items)
    {
        var groupIndexByBase = new Dictionary<Expression, int>();
        var groups = new List<(Expression Base, BigInteger Coefficient, int Count, Expression FirstTerm)>();
        var changed = false;

        for (var i = 0; i < items.Count; i++)
        {
            var term = ParseLinearIntegerTerm(items[i]);

            if (groupIndexByBase.TryGetValue(term.Base, out var groupIndex))
            {
                var group = groups[groupIndex];

                groups[groupIndex] =
                    group with
                    {
                        Coefficient = group.Coefficient + term.Coefficient,
                        Count = group.Count + 1
                    };

                changed = true;
            }
            else
            {
                groupIndexByBase.Add(term.Base, groups.Count);
                groups.Add((term.Base, term.Coefficient, Count: 1, FirstTerm: items[i]));
            }
        }

        if (!changed)
            return null;

        var combined = new List<Expression>(capacity: groups.Count);

        foreach (var group in groups)
        {
            if (group.Count is 1)
            {
                combined.Add(group.FirstTerm);
                continue;
            }

            combined.Add(
                Expression.BuiltinBinaryInst(
                    BuiltinId.IntMul,
                    Expression.LiteralInstance(IntegerEncoding.EncodeSignedInteger(group.Coefficient)),
                    group.Base));
        }

        return combined;
    }

    private static (Expression Base, BigInteger Coefficient) ParseLinearIntegerTerm(
        Expression expression)
    {
        if (Expression.TryGetBuiltinInput(expression, BuiltinId.IntMul) is not { IsList: true } factors)
        {
            return (expression, BigInteger.One);
        }

        var coefficient = BigInteger.One;
        Expression? variable = null;

        foreach (var factor in factors.Items)
        {
            if (factor is Expression.Literal literal &&
                Kernel.SignedIntegerFromValueRelaxed(literal.Value) is { } constant)
            {
                coefficient *= constant;
            }
            else if (variable is null)
                variable = factor;

            else
                return (expression, BigInteger.One);
        }

        return variable is null ? (expression, BigInteger.One) : (variable, coefficient);
    }

    /// <summary>
    /// Infers lower and upper bounds for the length of lists produced by the given expression,
    /// using optional environment constraints and local reasoning.
    /// </summary>
    public static (int? lower, int? upper) InferListLengthBounds(
        Expression expression,
        PineValueClass envConstraintId,
        PineVMParseCache parseCache)
    {
        int? lowerBound = null;
        int? upperBound = null;

        if (expression != null)
        {
            foreach (var nextBounds in EnumerateInferListLengthBounds(expression, envConstraintId, parseCache))
            {
                if (lowerBound.HasValue)
                {
                    if (nextBounds.lower > lowerBound.Value)
                    {
                        lowerBound = nextBounds.lower;
                    }
                }
                else
                {
                    lowerBound = nextBounds.lower;
                }

                if (upperBound.HasValue)
                {
                    if (nextBounds.upper < upperBound.Value)
                    {
                        upperBound = nextBounds.upper;
                    }
                }
                else
                {
                    upperBound = nextBounds.upper;
                }
            }
        }

        return (lowerBound, upperBound);
    }

    /// <summary>
    /// Infers lower and upper bounds for the length of lists produced by the given expression,
    /// using optional environment constraints and local reasoning.
    /// </summary>
    /// <param name="expression">The expression to analyze.</param>
    /// <param name="envConstraintId">Constraints for values reachable from the environment.</param>
    /// <param name="parseCache">Cache used when parsing encoded expressions.</param>
    /// <returns>An enumeration of lower bound candidates for the list length.</returns>
    public static IEnumerable<(int? lower, int? upper)> EnumerateInferListLengthBounds(
        Expression expression,
        PineValueClass envConstraintId,
        PineVMParseCache parseCache)
    {
        if (expression is Expression.Literal literalExpr)
        {
            if (literalExpr.Value is PineValue.ListValue literalList)
            {
                yield return (literalList.Items.Length, literalList.Items.Length);
            }
        }

        if (expression is Expression.List listExpr)
        {
            yield return (listExpr.Items.Length, listExpr.Items.Length);
        }

        if (ExpressionAnalysis.TryParseAsLiteral(expression) is { } literal)
        {
            if (literal is PineValue.ListValue literalList)
            {
                yield return (literalList.Items.Length, literalList.Items.Length);
            }
        }

        if (ExpressionAnalysis.TryParseExprAsPathInEnv(expression) is { } itemPath)
        {
            var itemConstraint = envConstraintId.PartUnderPath(itemPath);

            foreach (var itemConstraintItem in itemConstraint.ParsedItems)
            {
                if (itemConstraintItem.Key.Count is 0)
                {
                    if (itemConstraintItem.Value is PineValue.ListValue itemListValue)
                    {
                        yield return (itemListValue.Items.Length, null);
                    }
                }
                else
                {
                    yield return (itemConstraintItem.Key[0] + 1, null);
                }
            }
        }

        if (Expression.TryGetBuiltinInput(expression, BuiltinId.Skip) is { IsList: true, Length: 2 } skipInputList)
        {
            if (TryFoldIndependent(
                skipInputList.Items[0],
                parseCache).Value is { } okSkipCountValue &&
                IntegerEncoding.ParseSignedIntegerRelaxed(okSkipCountValue).IsOkOrNullable() is { } okSkipCount &&
                okSkipCount <= int.MaxValue)
            {
                var skipCountClamped = (int)BigInteger.Max(0, okSkipCount);

                foreach (var offsetBound in EnumerateInferListLengthBounds(skipInputList.Items[1], envConstraintId, parseCache))
                {
                    yield return (
                        offsetBound.lower is { } lower ? Math.Max(0, lower - skipCountClamped) : null,
                        offsetBound.upper is { } upper ? Math.Max(0, upper - skipCountClamped) : null);
                }
            }
        }
    }

    /// <summary>
    /// Transforms an expression tree by attempting to replace nodes using a provided function.
    /// Returns the transformed expression along with a flag indicating whether the original
    /// environment is still referenced by any node in the transformed tree.
    /// </summary>
    /// <param name="findReplacement">Function that returns a replacement expression for a node, or <c>null</c> to keep it.</param>
    /// <param name="expression">The root expression to transform.</param>
    /// <returns>The transformed expression and whether it references the original environment.</returns>
    public static (Expression expr, bool referencesOriginalEnv) TransformPineExpressionWithOptionalReplacement(
        Func<Expression, Expression?> findReplacement,
        Expression expression)
    {
        return
            TransformPineExpressionWithOptionalReplacement(
                findReplacement,
                expression,
                cache: []);
    }

    private static (Expression expr, bool referencesOriginalEnv) TransformPineExpressionWithOptionalReplacement(
        Func<Expression, Expression?> findReplacement,
        Expression expression,
        Dictionary<Expression, (Expression expr, bool referencesOriginalEnv)> cache)
    {
        if (cache.TryGetValue(expression, out var cached))
            return cached;

        (Expression expr, bool referencesOriginalEnv) LessCache()
        {
            if (findReplacement(expression) is { } fromReplacement)
                return (fromReplacement, false);

            switch (expression)
            {
                case Expression.Literal:
                    return (expression, false);

                case Expression.List list:
                    {
                        var referencesOriginalEnv = false;

                        Expression[]? mappedItems = null;

                        for (var i = 0; i < list.Items.Length; i++)
                        {
                            var (mappedItem, itemReferencesOriginalEnv) =
                                TransformPineExpressionWithOptionalReplacement(
                                    findReplacement: findReplacement,
                                    expression: list.Items[i],
                                    cache);

                            if (mappedItems is null && mappedItem != list.Items[i])
                                mappedItems = [.. list.Items];

                            mappedItems?[i] = mappedItem;

                            referencesOriginalEnv = referencesOriginalEnv || itemReferencesOriginalEnv;
                        }

                        if (mappedItems is null)
                        {
                            return (list, referencesOriginalEnv);
                        }

                        return
                            (new Expression.List(
                                System.Runtime.InteropServices.ImmutableCollectionsMarshal.AsImmutableArray(
                                    mappedItems)),
                            referencesOriginalEnv);
                    }

                case Expression.Eval evalExpr:
                    {
                        var encodedTransform =
                            TransformPineExpressionWithOptionalReplacement(
                                findReplacement,
                                evalExpr.Encoded,
                                cache);

                        var envTransform =
                            TransformPineExpressionWithOptionalReplacement(
                                findReplacement,
                                evalExpr.Environment,
                                cache);

                        var referencesOriginalEnv =
                            encodedTransform.referencesOriginalEnv ||
                            envTransform.referencesOriginalEnv;

                        if (encodedTransform.expr == evalExpr.Encoded &&
                            envTransform.expr == evalExpr.Environment)
                        {
                            return (evalExpr, referencesOriginalEnv);
                        }

                        return
                            (new Expression.Eval(
                                encoded: encodedTransform.expr,
                                environment: envTransform.expr),
                            referencesOriginalEnv);
                    }

                case Expression.Builtin kernelApp:
                    {
                        var argumentTransform =
                            TransformPineExpressionWithOptionalReplacement(
                                findReplacement,
                                kernelApp.Input,
                                cache);

                        if (argumentTransform.expr == kernelApp.Input)
                        {
                            return (kernelApp, argumentTransform.referencesOriginalEnv);
                        }

                        return
                            (Expression.BuiltinInst(
                                function: kernelApp.Function,
                                input: argumentTransform.expr),
                            argumentTransform.referencesOriginalEnv);
                    }

                case Expression.Conditional conditional:
                    {
                        var conditionTransform =
                            TransformPineExpressionWithOptionalReplacement(
                                findReplacement,
                                conditional.Condition,
                                cache);

                        var trueBranchTransform =
                            TransformPineExpressionWithOptionalReplacement(
                                findReplacement,
                                conditional.TrueBranch,
                                cache);

                        var falseBranchTransform =
                            TransformPineExpressionWithOptionalReplacement(
                                findReplacement,
                                conditional.FalseBranch,
                                cache);

                        var referencesOriginalEnv =
                            conditionTransform.referencesOriginalEnv ||
                            falseBranchTransform.referencesOriginalEnv ||
                            trueBranchTransform.referencesOriginalEnv;

                        if (conditionTransform.expr == conditional.Condition &&
                            trueBranchTransform.expr == conditional.TrueBranch &&
                            falseBranchTransform.expr == conditional.FalseBranch)
                        {
                            return (conditional, referencesOriginalEnv);
                        }

                        return
                            (Expression.ConditionalInst
                            (
                                condition: conditionTransform.expr,
                                falseBranch: falseBranchTransform.expr,
                                trueBranch: trueBranchTransform.expr),
                            referencesOriginalEnv);
                    }

                case Expression.Environment:
                    return (expression, true);

                case Expression.BuiltinBinary equal:
                    {
                        var left = TransformPineExpressionWithOptionalReplacement(findReplacement, equal.Left, cache);
                        var right = TransformPineExpressionWithOptionalReplacement(findReplacement, equal.Right, cache);

                        return
                            (ReferenceEquals(left.expr, equal.Left) && ReferenceEquals(right.expr, equal.Right)
                            ?
                            equal
                            :
                            Expression.BuiltinBinaryInst(equal.Function, left.expr, right.expr),
                            left.referencesOriginalEnv || right.referencesOriginalEnv);
                    }

                case Expression.IntegerComparison comparison:
                    {
                        var right =
                            TransformPineExpressionWithOptionalReplacement(findReplacement, comparison.Right, cache);

                        var left =
                            TransformPineExpressionWithOptionalReplacement(findReplacement, comparison.Left, cache);

                        return
                            (comparison.Update(left.expr, right.expr),
                            right.referencesOriginalEnv || left.referencesOriginalEnv);
                    }

                case Expression.Length_Equal_Binary length:
                    {
                        var sequence =
                            TransformPineExpressionWithOptionalReplacement(findReplacement, length.Sequence, cache);

                        var other =
                            TransformPineExpressionWithOptionalReplacement(findReplacement, length.Other, cache);

                        return
                            (ReferenceEquals(sequence.expr, length.Sequence) &&
                            ReferenceEquals(other.expr, length.Other)
                            ?
                            length
                            :
                            new Expression.Length_Equal_Binary(sequence.expr, other.expr, length.LengthOnLeft),
                            sequence.referencesOriginalEnv || other.referencesOriginalEnv);
                    }

                case Expression.HeadSkip head:
                    {
                        var input = TransformPineExpressionWithOptionalReplacement(findReplacement, head.Input, cache);

                        return
                            (ReferenceEquals(input.expr, head.Input)
                            ?
                            head
                            :
                            new Expression.HeadSkip(head.Count, input.expr),
                            input.referencesOriginalEnv);
                    }

                case Expression.Switch dispatch:
                    {
                        var expanded = dispatch.Expand();

                        var transformed =
                            TransformPineExpressionWithOptionalReplacement(findReplacement, expanded, cache);

                        return
                            (transformed.expr == expanded ? dispatch : transformed.expr,
                            transformed.referencesOriginalEnv);
                    }

                case Expression.ConditionalChain chain:
                    {
                        var expanded = chain.Expand();

                        var transformed =
                            TransformPineExpressionWithOptionalReplacement(findReplacement, expanded, cache);

                        return
                            (transformed.expr == expanded ? chain : transformed.expr,
                            transformed.referencesOriginalEnv);
                    }

                case Expression.Label labelExpr:
                    {
                        var taggedTransform =
                            TransformPineExpressionWithOptionalReplacement(
                                findReplacement,
                                labelExpr.Tagged,
                                cache);

                        if (taggedTransform.expr == labelExpr.Tagged)
                        {
                            return
                                (labelExpr, taggedTransform.referencesOriginalEnv);
                        }

                        return
                            (new Expression.Label(
                                labelExpr.Value,
                                taggedTransform.expr),
                            taggedTransform.referencesOriginalEnv);
                    }

                case Expression.Call:
                case Expression.LetFunctions:
                    throw Expression.UnloweredFunctionBindings();

                default:
                    throw new NotImplementedException(
                        "Expression type not implemented: " + expression.GetType().FullName);
            }
        }

        var result = LessCache();

        cache[expression] = result;

        return result;
    }

    /// <summary>
    /// Recursively searches for reductions up to a maximum depth.
    /// Applies <see cref="SearchForExpressionReduction"/> repeatedly until no change occurs or the depth limit is reached.
    /// </summary>
    /// <param name="maxDepth">Maximum number of recursive reduction rounds.</param>
    /// <param name="expression">The expression to reduce.</param>
    /// <param name="parseCache">Cache used when parsing encoded expressions.</param>
    /// <param name="envConstraintId">Optional environment constraints to enable reductions.</param>
    /// <returns>The possibly reduced expression.</returns>
    public static Expression SearchForExpressionReductionRecursive(
        int maxDepth,
        Expression expression,
        PineVMParseCache parseCache,
        PineValueClass? envConstraintId = null)
    {
        if (maxDepth < 1)
            return expression;

        var transformed =
            TransformPineExpressionWithOptionalReplacement(
                expr => SearchForExpressionReduction(expr, envConstraintId, parseCache),
                expression).expr;

        if (transformed == expression)
            return transformed;

        return
            SearchForExpressionReductionRecursive(
                maxDepth - 1,
                transformed,
                parseCache,
                envConstraintId: envConstraintId);
    }

    /// <summary>
    /// Performs a single bottom-up reduction pass with the default <see cref="ReductionConfig"/>:
    ///   1. Recursively reduces children first.
    ///   2. Attempts to reduce the resulting node via <see cref="SearchForExpressionReduction"/>.
    /// </summary>
    /// <param name="expression">The expression to reduce.</param>
    /// <param name="parseCache">Cache used when parsing encoded expressions.</param>
    /// <param name="reducedExpressionCache">Optional memoization cache keyed by
    /// <c>(expression, config)</c>. When supplied, lookups and inserts are scoped per
    /// <see cref="ReductionConfig"/> so entries from different configurations cannot collide.</param>
    /// <returns>The reduced expression if any reduction was possible; otherwise the original expression.</returns>
    public static Expression ReduceExpressionBottomUp(
        Expression expression,
        PineVMParseCache parseCache,
        IDictionary<(Expression, ReductionConfig), Expression>? reducedExpressionCache = null)
    {
        return
            ReduceExpressionBottomUp(
                expression,
                ReductionConfig.Default,
                parseCache,
                reducedExpressionCache);
    }

    /// <summary>
    /// Performs a single bottom-up reduction pass:
    ///   1. Recursively reduces children first.
    ///   2. Attempts to reduce the resulting node via <see cref="SearchForExpressionReduction"/>.
    /// </summary>
    /// <param name="expression">The expression to reduce.</param>
    /// <param name="config">Configuration controlling optional reduction behaviors.
    /// Also forms part of the <paramref name="reducedExpressionCache"/> key.</param>
    /// <param name="parseCache">Cache used when parsing encoded expressions.</param>
    /// <param name="reducedExpressionCache">Optional memoization cache keyed by
    /// <c>(expression, config)</c>. When supplied, lookups and inserts are scoped per
    /// <see cref="ReductionConfig"/> so entries from different configurations cannot collide.</param>
    /// <returns>The reduced expression if any reduction was possible; otherwise the original expression.</returns>
    public static Expression ReduceExpressionBottomUp(
        Expression expression,
        ReductionConfig config,
        PineVMParseCache parseCache,
        IDictionary<(Expression, ReductionConfig), Expression>? reducedExpressionCache = null)
    {
        if (reducedExpressionCache is not null &&
            reducedExpressionCache.TryGetValue((expression, config), out var cachedReducedExpression))
        {
            return cachedReducedExpression;
        }

        // First, reduce the sub-expressions.
        var expressionWithReducedChildren =
            expression switch
            {
                Expression.Literal => expression,

                Expression.List listExpr =>
                ReduceListExpressionBottomUp(
                    listExpr,
                    parseCache,
                    reducedExpressionCache,
                    config),

                Expression.Builtin or Expression.BuiltinBinary =>
                ReduceIntegerBuiltinWithReducedChildren(
                    ReduceBuiltinChildrenBottomUp(expression, parseCache, reducedExpressionCache, config),
                    parseCache),

                Expression.Eval evalExpr =>
                ReduceEvalBottomUp(
                    evalExpr,
                    parseCache,
                    reducedExpressionCache,
                    config),

                Expression.Conditional conditional =>
                ReduceConditionalBottomUp(
                    conditional,
                    parseCache,
                    reducedExpressionCache,
                    config),

                Expression.Switch dispatch =>
                ReduceSwitchBottomUp(dispatch, config, parseCache, reducedExpressionCache),

                Expression.ConditionalChain chain =>
                ReduceConditionalChainBottomUp(chain, config, parseCache, reducedExpressionCache),

                Expression.Label labelExpr =>
                ReduceLabelBottomUp(
                    labelExpr,
                    parseCache,
                    reducedExpressionCache,
                    config),

                // These are direct references to the environment or stack.
                // No further children to reduce.
                Expression.Environment => expression,

                Expression.IntegerComparison or Expression.Length_Equal_Binary or Expression.HeadSkip =>
                ReduceBuiltinChildrenBottomUp(expression, parseCache, reducedExpressionCache, config),

                Expression.Call or Expression.LetFunctions =>
                throw Expression.UnloweredFunctionBindings(),

                _ =>
                throw new NotImplementedException(
                    $"Expression type not implemented: {expression.GetType().FullName}")
            };

        // Next, try to reduce this node itself unless the caller forbids it.
        {
            // If we can reduce further, return the reduced expression:
            var reduced =
                SearchForExpressionReduction(expressionWithReducedChildren, envConstraintId: null, parseCache);

            if (reduced is not null)
            {
                reducedExpressionCache?[(expression, config)] = reduced;

                return reduced;
            }
        }

        // If no further reduction, just return our (possibly child-reduced) node.
        reducedExpressionCache?[(expression, config)] = expressionWithReducedChildren;

        return expressionWithReducedChildren;
    }

    private static Expression ReduceBuiltinChildrenBottomUp(
        Expression expression,
        PineVMParseCache parseCache,
        IDictionary<(Expression, ReductionConfig), Expression>? reducedExpressionCache,
        ReductionConfig config)
    {
        Expression ReduceChild(Expression child) =>
            ReduceExpressionBottomUp(child, config, parseCache, reducedExpressionCache);

        switch (expression)
        {
            case Expression.Builtin builtin:
                var input = ReduceChild(builtin.Input);

                return
                    ReferenceEquals(input, builtin.Input) ? builtin : Expression.BuiltinInst(builtin.Function, input);

            case Expression.BuiltinBinary binary:
                var left = ReduceChild(binary.Left);
                var right = ReduceChild(binary.Right);

                return
                    ReferenceEquals(left, binary.Left) && ReferenceEquals(right, binary.Right)
                    ?
                    binary
                    :
                    Expression.BuiltinBinaryInst(binary.Function, left, right);

            case Expression.IntegerComparison comparison:
                return comparison.Update(ReduceChild(comparison.Left), ReduceChild(comparison.Right));

            case Expression.Length_Equal_Binary length:
                var sequence = ReduceChild(length.Sequence);
                var other = ReduceChild(length.Other);

                return
                    ReferenceEquals(sequence, length.Sequence) && ReferenceEquals(other, length.Other)
                    ?
                    length
                    :
                    new Expression.Length_Equal_Binary(sequence, other, length.LengthOnLeft);

            case Expression.HeadSkip head:
                var source = ReduceChild(head.Input);
                return ReferenceEquals(source, head.Input) ? head : new Expression.HeadSkip(head.Count, source);

            default:
                throw new ArgumentException("Expected a builtin expression.", nameof(expression));
        }
    }

    /// <summary>
    /// Reduces a list expression bottom-up by first reducing each item, then attempting a local reduction.
    /// </summary>
    /// <param name="listExpr">The list expression to reduce.</param>
    /// <param name="parseCache">Cache used when parsing encoded expressions.</param>
    /// <param name="reducedExpressionCache">Optional memoization cache forwarded to recursive reductions.</param>
    /// <param name="config">Configuration controlling optional reduction behaviors.</param>
    /// <returns>The reduced list expression or the original if no change occurs.</returns>
    public static Expression ReduceListExpressionBottomUp(
        Expression.List listExpr,
        PineVMParseCache parseCache,
        IDictionary<(Expression, ReductionConfig), Expression>? reducedExpressionCache,
        ReductionConfig config = default)
    {
        var items = listExpr.Items;
        Expression[]? newItems = null;

        for (var i = 0; i < items.Length; i++)
        {
            var reducedChild =
                ReduceExpressionBottomUp(
                    items[i],
                    config,
                    parseCache,
                    reducedExpressionCache);

            if (newItems is null && reducedChild != items[i])
                newItems = [.. items];

            newItems?[i] = reducedChild;
        }

        // If none of the subexpressions changed, return the original; else build a new list.
        return
            newItems is null
            ?
            listExpr
            :
            new Expression.List(System.Runtime.InteropServices.ImmutableCollectionsMarshal.AsImmutableArray(newItems));
    }

    /// <summary>
    /// Reduces a built-in application bottom-up by first reducing its input, then attempting a local reduction.
    /// </summary>
    /// <param name="builtinExpr">The built-in application to reduce.</param>
    /// <param name="parseCache">Cache used when parsing encoded expressions.</param>
    /// <param name="reducedExpressionCache">Optional memoization cache forwarded to recursive reductions.</param>
    /// <param name="config">Configuration controlling optional reduction behaviors.</param>
    /// <returns>The reduced expression or the original if no change occurs.</returns>
    public static Expression ReduceBuiltinBottomUp(
        Expression builtinExpr,
        PineVMParseCache parseCache,
        IDictionary<(Expression, ReductionConfig), Expression>? reducedExpressionCache,
        ReductionConfig config = default)
    {
        var rebuilt =
            ExpressionFusion.Rebuild(
                builtinExpr,
                child => ReduceExpressionBottomUp(child, config, parseCache, reducedExpressionCache));

        return ReduceIntegerBuiltinWithReducedChildren(rebuilt, parseCache);
    }

    private static Expression ReduceIntegerBuiltinWithReducedChildren(Expression rebuilt, PineVMParseCache parseCache) =>
        Expression.TryGetBuiltinApplication(rebuilt) is
        { Function: BuiltinId.IntAdd or BuiltinId.IntMul, Input: { IsList: true } operands } builtin
        ?
        ReduceFlattenedIntegerBuiltinApplication(builtin.Function, operands, parseCache) ?? rebuilt
        :
        rebuilt;

    /// <summary>
    /// Reduces an Eval expression bottom-up by reducing both the encoded expression and the environment.
    /// </summary>
    /// <param name="evalExpr">The Eval expression to reduce.</param>
    /// <param name="parseCache">Cache used when parsing encoded expressions.</param>
    /// <param name="reducedExpressionCache">Optional memoization cache forwarded to recursive reductions.</param>
    /// <param name="config">Configuration controlling optional reduction behaviors,
    /// including whether
    /// <see cref="TryConsolidateGenericFunctionApplicationChain(Expression.Eval, PineVMParseCache, ReductionConfig)"/>
    /// is applied.</param>
    /// <returns>The reduced expression or the original if no change occurs.</returns>
    public static Expression ReduceEvalBottomUp(
        Expression.Eval evalExpr,
        PineVMParseCache parseCache,
        IDictionary<(Expression, ReductionConfig), Expression>? reducedExpressionCache,
        ReductionConfig config = default)
    {
        var reducedEncoded =
            ReduceExpressionBottomUp(
                evalExpr.Encoded,
                config,
                parseCache,
                reducedExpressionCache);

        var reducedEnv =
            ReduceExpressionBottomUp(
                evalExpr.Environment,
                config,
                parseCache,
                reducedExpressionCache);

        var reduced =
            (reducedEncoded == evalExpr.Encoded && reducedEnv == evalExpr.Environment)
            ?
            evalExpr
            :
            new Expression.Eval(encoded: reducedEncoded, environment: reducedEnv);

        // Try to consolidate a chain of nested Eval expressions emitted by frontend
        // compilers as the generic form of a function application. This collapses the chain into
        // a single Eval when the innermost function expression is a literal and there
        // is more than one argument applied generically.
        if (TryConsolidateGenericFunctionApplicationChain(
            reduced,
            parseCache,
            config) is { } consolidated)
        {
            // The consolidation symbolically inlines the structural-encoding wrapper that
            // FunctionValueBuilder emits, which can leave behind built-in applications
            // (concat/head/skip) over partly-literal lists that are statically reducible.
            // Run a bottom-up reduction pass on the result so those simplifications happen
            // before downstream codegen sees the expression.
            var reducedConsolidated =
                ReduceExpressionBottomUp(
                    consolidated,
                    config,
                    parseCache,
                    reducedExpressionCache);

            return reducedConsolidated;
        }

        if (TryInlineEvalBottomUp(reduced, config, parseCache, reducedExpressionCache) is { } inlined)
        {
            return inlined;
        }

        return reduced;
    }

    /// <summary>
    /// Attempts to inline a <see cref="Expression.Eval"/> whose
    /// <see cref="Expression.Eval.Encoded"/> resolves to a known
    /// constant Pine-encoded expression value, by substituting the parsed inner
    /// expression's <see cref="Expression.Environment"/> nodes with the outer
    /// <see cref="Expression.Eval.Environment"/>.
    /// </summary>
    public static Expression? TryInlineEvalBottomUp(
        Expression.Eval evalExpr,
        ReductionConfig config,
        PineVMParseCache parseCache,
        IDictionary<(Expression, ReductionConfig), Expression>? reducedExpressionCache)
    {
        if (config.InlineEvalEnvironmentSizeLimit <= evalExpr.SubexpressionCount)
            return null;

        if (evalExpr.Encoded.ReferencesEnvironment)
            return null;

        if (TryFoldIndependent(
            evalExpr.Encoded,
            parseCache).Value is not { } encodedExprValue)
        {
            return null;
        }

        if (parseCache.ParseInternalExpressionWithoutResultAllocation(encodedExprValue).Expression is not { } innerExpr)
            return null;

        if (IntermediateVM.WordInliningCost.PreferCall(innerExpr, evalExpr.Environment, parseCache))
            return null;

        var evalCountBefore = evalExpr.Environment.EvalCount;

        // Inlining a pure predicate that only forwards to a fixed membership
        // call preserves that one Eval and exposes the selector to slice fusion.
        if (evalCountBefore == 0 &&
            RecognizedCall.TryRecognize(innerExpr) is
            RecognizedCall.EqualAny
            {
                Item.EvalCount: 0, Sequence: Expression.Literal { Value: PineValue.ListValue }
            })
        {
            var predicate = EnvironmentSubstitution.SubstituteEnvironmentNode(innerExpr, evalExpr.Environment);
            return ReduceExpressionBottomUp(predicate, config, parseCache, reducedExpressionCache);
        }

        if (innerExpr.EvalCount > 0)
        {
            foreach (var innerSubExpr in Expression.EnumerateSelfAndDescendants(innerExpr))
            {
                if (innerSubExpr is Expression.Eval { ReferencesEnvironment: true })
                {
                    return null;
                }
            }
        }

        var innerExprReduced =
            ReduceExpressionBottomUp(
                innerExpr,
                config,
                parseCache,
                reducedExpressionCache);

        var substituted =
            EnvironmentSubstitution.SubstituteEnvironmentNode(
                expression: innerExprReduced,
                environmentReplacement: evalExpr.Environment);

        var reducedViaEval =
            ReduceExpressionBottomUp(
                substituted,
                config,
                parseCache,
                reducedExpressionCache);

        var evalCountAfter = reducedViaEval.EvalCount;

        // Substitution must not discard a potentially failing environment evaluation either.
        if (evalCountAfter != evalCountBefore)
        {
            return null;
        }

        return reducedViaEval;
    }

    /// <summary>
    /// Attempts to collapse a chain of nested <see cref="Expression.Eval"/> expressions
    /// produced by the generic form of function application
    /// (<see cref="ExpressionAnalysis.BuildGenericFunctionApplication(Expression, IReadOnlyList{Expression})"/>)
    /// into a single, equivalent expression.
    /// <para>
    /// Triggers only when the recovered argument list contains more than one argument and
    /// the recovered function expression is an <see cref="Expression.Literal"/> whose value
    /// parses successfully as a Pine expression. The transformation symbolically simulates
    /// each application step using the structural encoding emitted by
    /// <c>FunctionValueBuilder</c>: it inlines the literal-encoded function body for the
    /// first argument and then "decodes" the resulting construction expression for each
    /// subsequent argument, producing a single equivalent expression that no longer requires
    /// one <see cref="Expression.Eval"/> per argument.
    /// </para>
    /// </summary>
    /// <param name="evalExpr">The outermost <see cref="Expression.Eval"/> of the chain.</param>
    /// <param name="parseCache">Cache used when parsing encoded expressions.</param>
    /// <param name="config">Configuration controlling optional reduction behaviors. When
    /// <see cref="ReductionConfig.DisableGenericApplicationChainConsolidation"/> is <c>true</c>,
    /// the method returns <c>null</c> regardless of the chain shape. Intended exclusively for
    /// diagnostic / inspection scenarios where the caller wants to observe the
    /// pre-consolidation behavior side-by-side with the optimized one.</param>
    /// <returns>The collapsed expression, or <c>null</c> when no consolidation applies.</returns>
    public static Expression? TryConsolidateGenericFunctionApplicationChain(
        Expression.Eval evalExpr,
        PineVMParseCache parseCache,
        ReductionConfig config = default)
    {
        if (config.DisableGenericApplicationChainConsolidation)
        {
            return null;
        }

        if (ExpressionAnalysis.ParseGenericFunctionApplication(evalExpr) is not { } chain)
        {
            return null;
        }

        var (functionExpr, arguments) = chain;

        if (arguments.Count <= 1)
        {
            return null;
        }

        if (functionExpr is not Expression.Literal functionLiteral)
        {
            return null;
        }

        if (parseCache.ParseInternalExpression(functionLiteral.Value).IsOkOrNull() is not { } functionBody)
        {
            return null;
        }

        // First step: Eval(Literal(L), arguments[0]) ≡ functionBody[Environment := arguments[0]].
        var currentExpr = EnvironmentSubstitution.SubstituteEnvironmentNode(functionBody, arguments[0]);

        // For each subsequent argument, treat currentExpr as a "construction" expression that
        // builds an encoded Pine expression at runtime, and decode the application of that
        // argument into a single equivalent Pine expression.
        for (var i = 1; i < arguments.Count; ++i)
        {
            if (TryDecodeApplicationOfConstructedEncoding(currentExpr, arguments[i], parseCache) is not { } decoded)
            {
                return null;
            }

            currentExpr = decoded;
        }

        return currentExpr;
    }

    /// <summary>
    /// Symbolically computes an expression equivalent to
    /// <c>Eval(<paramref name="construction"/>, <paramref name="envArg"/>)</c>,
    /// assuming <paramref name="construction"/> uses the same structural encoding scheme as
    /// <see cref="ExpressionValueEncoding.EncodeExpressionAsValue(Expression)"/>.
    /// Returns <c>null</c> when the construction does not match a recognized encoded shape.
    /// </summary>
    /// <param name="construction">An expression that, when evaluated, would yield an
    /// encoded Pine expression value (matching the structural encoding scheme).</param>
    /// <param name="envArg">The environment expression that the encoded inner expression
    /// would receive at runtime.</param>
    /// <param name="parseCache">Cache used when parsing encoded expressions.</param>
    public static Expression? TryDecodeApplicationOfConstructedEncoding(
        Expression construction,
        Expression envArg,
        PineVMParseCache parseCache)
    {
        // If the construction is itself a Eval whose Encoded part is a literal,
        // first inline that step (parse the literal as an expression, substitute Environment
        // with the inner Eval's Environment) and then continue the decoding.
        if (construction is Expression.Eval innerPe &&
            innerPe.Encoded is Expression.Literal innerEncodedLiteral)
        {
            if (parseCache.ParseInternalExpression(innerEncodedLiteral.Value).IsOkOrNull() is { } innerFunctionBody)
            {
                var inlined =
                    EnvironmentSubstitution.SubstituteEnvironmentNode(innerFunctionBody, innerPe.Environment);

                return TryDecodeApplicationOfConstructedEncoding(inlined, envArg, parseCache);
            }

            return null;
        }

        // If the construction itself is a literal, parse it as an expression and substitute
        // Environment with envArg.
        if (construction is Expression.Literal constructionLiteral)
        {
            if (parseCache.ParseInternalExpression(constructionLiteral.Value).IsOkOrNull() is { } parsedInner)
            {
                return EnvironmentSubstitution.SubstituteEnvironmentNode(parsedInner, envArg);
            }

            return null;
        }

        // Otherwise, the construction must be a ListExpr matching the structural encoding shape.
        if (construction is not Expression.List constructionList)
        {
            return null;
        }

        if (constructionList.Items.Length is 0 ||
            constructionList.Items[0] is not Expression.Literal tagLiteral)
        {
            return null;
        }

        if (tagLiteral.Value is not PineValue.BlobValue tagBlob ||
            StringEncoding.StringFromBlobValue(tagBlob.Bytes).IsOkOrNull() is not { } tag)
        {
            return null;
        }

        return TryDecodeConstructedEncoding2026(constructionList, tag, envArg, parseCache);
    }

    private static Expression? TryDecodeConstructedEncoding2026(
        Expression.List construction,
        string tag,
        Expression envArg,
        PineVMParseCache parseCache)
    {
        switch (tag)
        {
            case "Litral":
                return
                    construction.Items.Length is 2
                    ?
                    construction.Items[1]
                    :
                    null;

            case "Environment":
                return
                    construction.Items.Length is 1
                    ?
                    envArg
                    :
                    null;

            case "List":
                {
                    var decodedItems = new Expression[construction.Items.Length - 1];

                    for (var i = 1; i < construction.Items.Length; ++i)
                    {
                        if (TryDecodeApplicationOfConstructedEncoding(
                            construction.Items[i],
                            envArg,
                            parseCache) is not { } decodedItem)
                        {
                            return null;
                        }

                        decodedItems[i - 1] = decodedItem;
                    }

                    return Expression.ListInst(decodedItems);
                }

            case "Builtin":
                {
                    if (construction.Items.Length is not 3 ||
                        construction.Items[1] is not Expression.Literal functionLiteral ||
                        !ExpressionValueEncoding.TryParseBuiltinName(functionLiteral.Value, out var function) ||
                        TryDecodeApplicationOfConstructedEncoding(
                            construction.Items[2],
                            envArg,
                            parseCache) is not { } decodedInput)
                    {
                        return null;
                    }

                    return Expression.BuiltinInst(function, decodedInput);
                }

            case "Conditional":
                {
                    if (construction.Items.Length is not 4 ||
                        TryDecodeApplicationOfConstructedEncoding(
                            construction.Items[1],
                            envArg,
                            parseCache) is not { } decodedCondition ||
                        TryDecodeApplicationOfConstructedEncoding(
                            construction.Items[2],
                            envArg,
                            parseCache) is not { } decodedFalseBranch ||
                        TryDecodeApplicationOfConstructedEncoding(
                            construction.Items[3],
                            envArg,
                            parseCache) is not { } decodedTrueBranch)
                    {
                        return null;
                    }

                    return
                        Expression.ConditionalInst(
                            decodedCondition,
                            decodedFalseBranch,
                            decodedTrueBranch);
                }

            case "Eval":
                {
                    if (construction.Items.Length is not 3 ||
                        TryDecodeApplicationOfConstructedEncoding(
                            construction.Items[1],
                            envArg,
                            parseCache) is not { } decodedEncoded ||
                        TryDecodeApplicationOfConstructedEncoding(
                            construction.Items[2],
                            envArg,
                            parseCache) is not { } decodedEnvironment)
                    {
                        return null;
                    }

                    return new Expression.Eval(decodedEncoded, decodedEnvironment);
                }

            case "Label":
                {
                    if (construction.Items.Length is not 3 ||
                        construction.Items[1] is not Expression.Literal labelLiteral ||
                        TryDecodeApplicationOfConstructedEncoding(
                            construction.Items[2],
                            envArg,
                            parseCache) is not { } decodedLabeled)
                    {
                        return null;
                    }

                    return new Expression.Label(labelLiteral.Value, decodedLabeled);
                }

            default:
                return null;
        }
    }

    /// <summary>
    /// Reduces a conditional expression bottom-up by reducing its components and then attempting a local reduction.
    /// </summary>
    /// <param name="conditional">The conditional expression to reduce.</param>
    /// <param name="parseCache">Cache used when parsing encoded expressions.</param>
    /// <param name="reducedExpressionCache">Optional memoization cache forwarded to recursive reductions.</param>
    /// <param name="config">Configuration controlling optional reduction behaviors.</param>
    /// <returns>The reduced expression or the original if no change occurs.</returns>
    public static Expression ReduceConditionalBottomUp(
        Expression.Conditional conditional,
        PineVMParseCache parseCache,
        IDictionary<(Expression, ReductionConfig), Expression>? reducedExpressionCache,
        ReductionConfig config = default)
    {
        var reducedCondition =
            ReduceExpressionBottomUp(
                conditional.Condition,
                config,
                parseCache,
                reducedExpressionCache);

        var reducedTrue =
            ReduceExpressionBottomUp(
                conditional.TrueBranch,
                config,
                parseCache,
                reducedExpressionCache);

        reducedTrue =
            ReduceBranchWhenConditionIsTrue(
                reducedTrue,
                reducedCondition,
                config,
                parseCache,
                reducedExpressionCache);

        var reducedFalse =
            ReduceExpressionBottomUp(
                conditional.FalseBranch,
                config,
                parseCache,
                reducedExpressionCache);

        if (reducedFalse.ContainsFunctionBindings)
            throw Expression.UnloweredFunctionBindings();

        if (reducedCondition == conditional.Condition &&
            reducedTrue == conditional.TrueBranch &&
            reducedFalse == conditional.FalseBranch)
        {
            return conditional;
        }

        return
            Expression.ConditionalInst(
                condition: reducedCondition,
                falseBranch: reducedFalse,
                trueBranch: reducedTrue);
    }

    private static Expression ReduceSwitchBottomUp(
        Expression.Switch dispatch,
        ReductionConfig config,
        PineVMParseCache parseCache,
        IDictionary<(Expression, ReductionConfig), Expression>? cache)
    {
        // Reuse the existing branch-assumption logic, which reasons about individual equality tests.
        var expanded = dispatch.Expand();
        var reduced = ReduceExpressionBottomUp(expanded, config, parseCache, cache);
        return reduced == expanded ? dispatch : reduced;
    }

    private static Expression ReduceConditionalChainBottomUp(
        Expression.ConditionalChain chain,
        ReductionConfig config,
        PineVMParseCache parseCache,
        IDictionary<(Expression, ReductionConfig), Expression>? cache)
    {
        var expanded = chain.Expand();
        var reduced = ReduceExpressionBottomUp(expanded, config, parseCache, cache);
        return reduced == expanded ? chain : reduced;
    }

    private static Expression ReduceBranchWhenConditionIsTrue(
        Expression branch,
        Expression condition,
        ReductionConfig config,
        PineVMParseCache parseCache,
        IDictionary<(Expression, ReductionConfig), Expression>? reducedExpressionCache)
    {
        var rewriter = new TrueBranchRewriter(condition);
        var specialized = rewriter.Rewrite(branch);

        if (specialized == branch)
            return branch;

        return
            ReduceExpressionBottomUp(
                specialized,
                config,
                parseCache,
                reducedExpressionCache);
    }

    private struct TrueBranchRewriter
    {
        private readonly Expression _condition;

        private readonly ExpressionInput? _sortedOperands;

        private readonly int _minimumDepth;

        private readonly bool _requiresEnvironment;

        private Dictionary<Expression, Expression>? _memo;

        public TrueBranchRewriter(Expression condition)
        {
            _condition = condition;

            _sortedOperands =
                Expression.TryGetBuiltinInput(condition, BuiltinId.IntIsSortedAsc) is { IsList: true } operands
                ?
                operands
                :
                default(ExpressionInput?);

            _minimumDepth = _sortedOperands.HasValue ? 1 : condition.MaxDepth;
            _requiresEnvironment = !_sortedOperands.HasValue && condition.ReferencesEnvironment;
        }

        public Expression Rewrite(Expression expression)
        {
            // These bounds also cover the guards synthesized by Switch.Expand.
            if ((expression.MaxDepth < _minimumDepth || (_requiresEnvironment && !expression.ReferencesEnvironment)) &&
                !expression.ContainsFunctionBindings)
            {
                return expression;
            }

            if (expression == _condition)
                return Expression.LiteralInstance(PineKernelValues.TrueValue);

            if (_condition is Expression.PrefixCheck { Prefix: Expression.Literal sign } positive &&
                sign.Value == PineValue.BlobSingleByte(4) &&
                expression is Expression.PrefixCheck { Prefix: Expression.Literal other } negative &&
                other.Value == PineValue.BlobSingleByte(2) &&
                CannotHaveNegativeSign(negative.Sequence, positive.Sequence))
            {
                return Expression.LiteralInstance(PineKernelValues.FalseValue);
            }

            if (expression is Expression.Literal or Expression.Environment)
                return expression;

            if (_memo is not null && _memo.TryGetValue(expression, out var cached))
                return cached;

            var rewritten =
                _sortedOperands is { } operands && IsSortedUnderCondition(expression, operands)
                ?
                Expression.LiteralInstance(PineKernelValues.TrueValue)
                :
                RewriteChildren(expression);

            (_memo ??= [])[expression] = rewritten;

            return rewritten;
        }

        // A positive sign byte alone does not prove a valid integer. Adding nonnegative
        // constants to a malformed blob yields [], which also cannot start with 0x02.
        private static bool CannotHaveNegativeSign(Expression value, Expression positive)
        {
            if (value == positive)
                return true;

            if (Expression.TryGetBuiltinInput(value, BuiltinId.IntAdd) is not { IsList: true } terms)
                return false;

            foreach (var term in terms)
            {
                if (term != positive &&
                    (term is not Expression.Literal literal ||
                    Kernel.SignedIntegerFromValueRelaxed(literal.Value) is not { } integer || integer < 0))
                {
                    return false;
                }
            }

            return true;
        }

        private Expression RewriteChildren(Expression expression)
        {
            switch (expression)
            {
                case Expression.List list:
                    Expression[]? items = null;

                    for (var index = 0; index < list.Items.Length; index++)
                    {
                        var rewritten = Rewrite(list.Items[index]);

                        if (items is null && rewritten != list.Items[index])
                            items = [.. list.Items];

                        items?[index] = rewritten;
                    }

                    return
                        items is null
                        ?
                        list
                        :
                        new Expression.List(
                            System.Runtime.InteropServices.ImmutableCollectionsMarshal.AsImmutableArray(items));

                case Expression.Builtin builtin:
                    var input = Rewrite(builtin.Input);
                    return input == builtin.Input ? builtin : Expression.BuiltinInst(builtin.Function, input);

                case Expression.BuiltinBinary binary:
                    var left = Rewrite(binary.Left);
                    var right = Rewrite(binary.Right);

                    return
                        ReferenceEquals(left, binary.Left) && ReferenceEquals(right, binary.Right)
                        ?
                        binary
                        :
                        Expression.BuiltinBinaryInst(binary.Function, left, right);

                case Expression.IntegerComparison comparison:
                    return comparison.Update(Rewrite(comparison.Left), Rewrite(comparison.Right));

                case Expression.Length_Equal_Binary length:
                    var sequence = Rewrite(length.Sequence);
                    var other = Rewrite(length.Other);

                    return
                        ReferenceEquals(sequence, length.Sequence) && ReferenceEquals(other, length.Other)
                        ?
                        length
                        :
                        new Expression.Length_Equal_Binary(sequence, other, length.LengthOnLeft);

                case Expression.HeadSkip head:
                    var source = Rewrite(head.Input);
                    return ReferenceEquals(source, head.Input) ? head : new Expression.HeadSkip(head.Count, source);

                case Expression.Eval eval:
                    var encoded = Rewrite(eval.Encoded);
                    var environment = Rewrite(eval.Environment);

                    return
                        encoded == eval.Encoded && environment == eval.Environment
                        ?
                        eval
                        :
                        new Expression.Eval(encoded, environment);

                case Expression.Conditional conditional:
                    var condition = Rewrite(conditional.Condition);
                    var whenTrue = Rewrite(conditional.TrueBranch);
                    var whenFalse = Rewrite(conditional.FalseBranch);

                    return
                        condition == conditional.Condition &&
                        whenTrue == conditional.TrueBranch &&
                        whenFalse == conditional.FalseBranch
                        ?
                        conditional
                        :
                        Expression.ConditionalInst(condition, whenFalse, whenTrue);

                case Expression.Switch dispatch:
                    var expanded = dispatch.Expand();
                    var rewrittenExpansion = Rewrite(expanded);
                    return rewrittenExpansion == expanded ? dispatch : rewrittenExpansion;

                case Expression.ConditionalChain chain:
                    var expandedChain = chain.Expand();
                    var rewrittenChain = Rewrite(expandedChain);
                    return rewrittenChain == expandedChain ? chain : rewrittenChain;

                case Expression.Label label:
                    var tagged = Rewrite(label.Tagged);
                    return tagged == label.Tagged ? label : new Expression.Label(label.Value, tagged);

                case Expression.Call or Expression.LetFunctions:
                    throw Expression.UnloweredFunctionBindings();

                default:
                    throw new NotImplementedException(
                        $"{nameof(TrueBranchRewriter)} does not handle expression variant: {expression.GetType().Name}");
            }
        }
    }

    private static bool IsSortedUnderCondition(Expression expression, ExpressionInput conditionOperands)
    {
        if (Expression.TryGetBuiltinInput(expression, BuiltinId.IntIsSortedAsc) is
            not { IsList: true } expressionOperands)
        {
            return false;
        }

        if (expressionOperands.Items.Length is 1 &&
            !IsKnownIntegerExpression(
                expressionOperands.Items[0],
                conditionOperands.Items))
        {
            return false;
        }

        for (var operandIndex = 1; operandIndex < expressionOperands.Items.Length; operandIndex++)
        {
            if (!TryProveIntegerLessThanOrEqual(
                expressionOperands.Items[operandIndex - 1],
                expressionOperands.Items[operandIndex],
                conditionOperands.Items))
            {
                return false;
            }
        }

        return true;
    }

    private static bool TryProveIntegerLessThanOrEqual(
        Expression left,
        Expression right,
        ExpressionInput sortedExpressions)
    {
        if (left == right)
            return IsKnownIntegerExpression(left, sortedExpressions);

        for (var expressionIndex = 1; expressionIndex < sortedExpressions.Count; expressionIndex++)
        {
            if (sortedExpressions[expressionIndex - 1] == left &&
                sortedExpressions[expressionIndex] == right)
            {
                return true;
            }
        }

        if (Expression.TryGetBuiltinInput(right, BuiltinId.IntAdd) is not { IsList: true } addends ||
            !IsKnownIntegerExpression(left, sortedExpressions))
        {
            return false;
        }

        var matchedLeft = false;

        foreach (var addend in addends.Items)
        {
            if (!matchedLeft && addend == left)
            {
                matchedLeft = true;
                continue;
            }

            if (addend is not Expression.Literal literal ||
                Kernel.SignedIntegerFromValueRelaxed(literal.Value) is not { } integer ||
                integer < 0)
            {
                return false;
            }
        }

        return matchedLeft;
    }

    private static bool IsKnownIntegerExpression(
        Expression expression,
        ExpressionInput sortedExpressions) =>
        expression is Expression.Literal literal &&
        Kernel.SignedIntegerFromValueRelaxed(literal.Value) is not null ||
        sortedExpressions.Contains(expression);

    /// <summary>
    /// Reduces a labelled expression bottom-up by reducing the tagged subexpression.
    /// </summary>
    /// <param name="labelExpr">The labelled expression to reduce.</param>
    /// <param name="parseCache">Cache used when parsing encoded expressions.</param>
    /// <param name="reducedExpressionCache">Optional memoization cache forwarded to recursive reductions.</param>
    /// <param name="config">Configuration controlling optional reduction behaviors.</param>
    /// <returns>The reduced expression or the original if no change occurs.</returns>
    public static Expression ReduceLabelBottomUp(
        Expression.Label labelExpr,
        PineVMParseCache parseCache,
        IDictionary<(Expression, ReductionConfig), Expression>? reducedExpressionCache,
        ReductionConfig config = default)
    {
        var reducedTagged =
            ReduceExpressionBottomUp(
                labelExpr.Tagged,
                config,
                parseCache,
                reducedExpressionCache);

        if (reducedTagged == labelExpr.Tagged)
            return labelExpr;

        return new Expression.Label(labelExpr.Value, reducedTagged);
    }

    /// <summary>
    /// Attempts to push a reverse operation into the structure of an expression without evaluation.
    /// Supports reversing concrete lists and list-literals, cancels double-reverse built-in function applications,
    /// and propagates into both branches of conditionals and into string-tagged subexpressions.
    /// </summary>
    /// <param name="expression">The expression representing a list whose result should be reversed.</param>
    /// <returns>
    /// A structurally transformed expression equivalent to applying <c>reverse</c>,
    /// or <c>null</c> if no structural reduction is applicable.
    /// </returns>
    public static Expression? ApplyBuiltinFunctionReverseToAllBranches(
        Expression expression)
    {
        switch (expression)
        {
            case Expression.List listExpr:
                {
                    if (listExpr.Items.Length <= 1)
                        return listExpr;

                    var reversed = listExpr.Items.Reverse().ToArray();

                    return Expression.ListInst(reversed);
                }

            case Expression.Literal literal:
                return Expression.LiteralInstance(Kernel.reverse(literal.Value));

            case Expression.Builtin:
            case Expression.BuiltinBinary:
                {
                    return Expression.TryGetBuiltinInput(expression, BuiltinId.Reverse)?.ToExpression();
                }

            case Expression.Switch dispatch:
                return ApplyBuiltinFunctionReverseToAllBranches(dispatch.Expand());

            case Expression.ConditionalChain chain:
                return ApplyBuiltinFunctionReverseToAllBranches(chain.Expand());

            case Expression.Conditional cond:
                {
                    if (ApplyBuiltinFunctionReverseToAllBranches(cond.FalseBranch) is { } falseOk &&
                        ApplyBuiltinFunctionReverseToAllBranches(cond.TrueBranch) is { } trueOk)
                    {
                        return
                            Expression.ConditionalInst(
                                cond.Condition,
                                falseBranch: falseOk,
                                trueBranch: trueOk);
                    }

                    return null;
                }

            case Expression.Label tag:
                {
                    if (ApplyBuiltinFunctionReverseToAllBranches(tag.Tagged) is { } inner)
                    {
                        return new Expression.Label(tag.Value, inner);
                    }

                    return null;
                }

            case Expression.Eval:
            case Expression.Environment:
            case Expression.IntegerComparison:
            case Expression.Length_Equal_Binary:
            case Expression.HeadSkip:
            case Expression.Call:
            case Expression.LetFunctions:
                break;

            default:
                throw new NotImplementedException(
                    nameof(ApplyBuiltinFunctionReverseToAllBranches) + " does not handle expression variant: " +
                    expression.GetType().Name);
        }

        return null;
    }

    /// <summary>
    /// Attempts to push a skip operation into the expression tree without evaluation.
    /// Supports concrete lists, list-literals, nested <c>skip</c> built-in function applications (which are combined),
    /// and propagation into both branches of a conditional and into string-tagged expressions.
    /// </summary>
    /// <param name="count">Number of elements to skip. Negative values are treated as zero.</param>
    /// <param name="expression">The source expression from which to skip elements.</param>
    /// <returns>
    /// A structurally transformed expression that represents the skip, or <c>null</c>
    /// if the transformation cannot be applied safely.
    /// </returns>
    public static Expression? ApplyBuiltinFunctionSkipToAllBranches(
        int count,
        Expression expression)
    {
        var countClamped =
            count < 0 ? 0 : count;

        if (countClamped is 0)
            return expression;

        switch (expression)
        {
            case Expression.List list:
                {
                    if (countClamped <= 0)
                        return list;

                    if (countClamped >= list.Items.Length)
                        return Expression.LiteralInstance(PineValue.EmptyList);

                    return Expression.ListInst([.. list.Items.Skip(countClamped)]);
                }

            case Expression.Literal literal:
                return Expression.LiteralInstance(BuiltinFunctionSpecialized.skip(countClamped, literal.Value));

            case Expression.Builtin:
            case Expression.BuiltinBinary:
                {
                    if (Expression.TryGetBuiltinInput(expression, BuiltinId.Skip) is { IsList: true, Length: 2 } args &&
                        args.Items[0] is Expression.Literal litCount &&
                        Kernel.SignedIntegerFromValueRelaxed(litCount.Value) is { } innerCount)
                    {
                        if (innerCount > int.MaxValue)
                            return null;

                        var innerCountClamped =
                            innerCount < 0 ? 0 : (int)innerCount;

                        if (innerCountClamped > int.MaxValue - countClamped)
                            return null;

                        var combinedCount = countClamped + innerCountClamped;

                        return
                            ApplyBuiltinFunctionSkipToAllBranches(combinedCount, args.Items[1])
                            ??
                            Expression.BuiltinBinaryInst(
                                BuiltinId.Skip,
                                Expression.LiteralInstance(IntegerEncoding.EncodeSignedInteger(combinedCount)),
                                args.Items[1]);
                    }

                    return null;
                }

            case Expression.Switch dispatch:
                return ApplyBuiltinFunctionSkipToAllBranches(countClamped, dispatch.Expand());

            case Expression.ConditionalChain chain:
                return ApplyBuiltinFunctionSkipToAllBranches(countClamped, chain.Expand());

            case Expression.Conditional conditional:
                {
                    if (ApplyBuiltinFunctionSkipToAllBranches(countClamped, conditional.FalseBranch) is { } falseOk &&
                        ApplyBuiltinFunctionSkipToAllBranches(countClamped, conditional.TrueBranch) is { } trueOk)
                    {
                        return
                            Expression.ConditionalInst(
                                conditional.Condition,
                                falseBranch: falseOk,
                                trueBranch: trueOk);
                    }

                    return null;
                }

            case Expression.Label tag:
                {
                    if (ApplyBuiltinFunctionSkipToAllBranches(countClamped, tag.Tagged) is { } taggedOk)
                    {
                        return new Expression.Label(tag.Value, taggedOk);
                    }

                    return null;
                }

            case Expression.Eval:
            case Expression.Environment:
            case Expression.IntegerComparison:
            case Expression.Length_Equal_Binary:
            case Expression.HeadSkip:
            case Expression.Call:
            case Expression.LetFunctions:
                break;

            default:
                throw new NotImplementedException(
                    nameof(ApplyBuiltinFunctionSkipToAllBranches) + " does not handle expression variant: " +
                    expression.GetType().Name);
        }

        return null;
    }

    /// <summary>
    /// Attempts to push a take operation into the expression tree without evaluation.
    /// Supports concrete lists, list-literals, nested <c>take</c> built-in function applications (which are combined),
    /// and propagation into both branches of a conditional and into string-tagged expressions.
    /// </summary>
    /// <param name="count">Number of elements to take. Negative values are treated as zero.</param>
    /// <param name="expression">The source expression from which to take elements.</param>
    /// <returns>
    /// A structurally transformed expression that represents the take, or <c>null</c>
    /// if the transformation cannot be applied safely.
    /// </returns>
    public static Expression? ApplyBuiltinFunctionTakeToAllBranches(
        int count,
        Expression expression)
    {
        var countClamped =
            count < 0 ? 0 : count;

        switch (expression)
        {
            case Expression.List list:
                {
                    if (countClamped <= 0)
                        return Expression.LiteralInstance(PineValue.EmptyList);

                    if (countClamped >= list.Items.Length)
                        return list;

                    return Expression.ListInst([.. list.Items.Take(countClamped)]);
                }

            case Expression.Literal literal:
                return Expression.LiteralInstance(BuiltinFunctionSpecialized.take(countClamped, literal.Value));

            case Expression.Builtin:
            case Expression.BuiltinBinary:
                {
                    if (Expression.TryGetBuiltinInput(expression, BuiltinId.Take) is { IsList: true, Length: 2 } args &&
                        args.Items[0] is Expression.Literal litCount &&
                        Kernel.SignedIntegerFromValueRelaxed(litCount.Value) is { } innerCount)
                    {
                        var combined = (int)BigInteger.Min(countClamped, BigInteger.Max(0, innerCount));

                        return
                            ApplyBuiltinFunctionTakeToAllBranches(combined, args[1]) ??
                            Expression.BuiltinBinaryInst(
                                BuiltinId.Take,
                                Expression.LiteralInstance(IntegerEncoding.EncodeSignedInteger(combined)),
                                args[1]);
                    }

                    return null;
                }

            case Expression.Switch dispatch:
                return ApplyBuiltinFunctionTakeToAllBranches(countClamped, dispatch.Expand());

            case Expression.ConditionalChain chain:
                return ApplyBuiltinFunctionTakeToAllBranches(countClamped, chain.Expand());

            case Expression.Conditional conditional:
                {
                    if (ApplyBuiltinFunctionTakeToAllBranches(countClamped, conditional.FalseBranch) is { } falseOk &&
                        ApplyBuiltinFunctionTakeToAllBranches(countClamped, conditional.TrueBranch) is { } trueOk)
                    {
                        return
                            Expression.ConditionalInst(
                                conditional.Condition,
                                falseBranch: falseOk,
                                trueBranch: trueOk);
                    }

                    return null;
                }

            case Expression.Label tag:
                {
                    if (ApplyBuiltinFunctionTakeToAllBranches(countClamped, tag.Tagged) is { } taggedOk)
                    {
                        return new Expression.Label(tag.Value, taggedOk);
                    }

                    return null;
                }

            case Expression.Eval:
            case Expression.Environment:
            case Expression.IntegerComparison:
            case Expression.Length_Equal_Binary:
            case Expression.HeadSkip:
            case Expression.Call:
            case Expression.LetFunctions:
                break;

            default:
                throw new NotImplementedException(
                    nameof(ApplyBuiltinFunctionTakeToAllBranches) + " does not handle expression variant: " +
                    expression.GetType().Name);
        }

        return null;
    }

    /// <summary>
    /// Attempts to push a head operation (select first element) into the expression tree without evaluation.
    /// If the input is a concrete list or list-literal, returns the first element or an empty list when out of bounds.
    /// Propagates into both branches of a conditional and into string-tagged expressions when possible.
    /// </summary>
    /// <param name="expression">The source expression representing a list from which to select the head.</param>
    /// <returns>
    /// A structurally transformed expression representing the head selection, or <c>null</c>
    /// if no structural reduction is applicable.
    /// </returns>
    public static Expression? ApplyBuiltinFunctionHeadToAllBranches(Expression expression)
    {
        if (TryReduceSelectListItem(expression, 0) is { } selected)
        {
            return selected;
        }

        switch (expression)
        {
            case Expression.Switch dispatch:
                return ApplyBuiltinFunctionHeadToAllBranches(dispatch.Expand());

            case Expression.ConditionalChain chain:
                return ApplyBuiltinFunctionHeadToAllBranches(chain.Expand());

            case Expression.Conditional cond:
                {
                    if (ApplyBuiltinFunctionHeadToAllBranches(cond.FalseBranch) is { } falseOk &&
                        ApplyBuiltinFunctionHeadToAllBranches(cond.TrueBranch) is { } trueOk)
                    {
                        return
                            Expression.ConditionalInst(
                                condition: cond.Condition,
                                falseBranch: falseOk,
                                trueBranch: trueOk);
                    }

                    return null;
                }

            case Expression.Label tag:
                {
                    if (ApplyBuiltinFunctionHeadToAllBranches(tag.Tagged) is { } taggedOk)
                    {
                        return new Expression.Label(tag.Value, taggedOk);
                    }

                    return null;
                }

            case Expression.Literal:
            case Expression.List:
            case Expression.Eval:
            case Expression.Builtin:
            case Expression.Environment:
            case Expression.BuiltinBinary:
            case Expression.IntegerComparison:
            case Expression.Length_Equal_Binary:
            case Expression.HeadSkip:
            case Expression.Call:
            case Expression.LetFunctions:
                break;

            default:
                throw new NotImplementedException(
                    nameof(ApplyBuiltinFunctionHeadToAllBranches) + " does not handle expression variant: " +
                    expression.GetType().Name);
        }

        return null;
    }

    /// <summary>
    /// Attempts to select the list item at a given index from the provided expression without
    /// evaluating with a runtime environment. Supports:
    /// - Expression.List: returns the item or EmptyList if out of bounds.
    /// - Expression.Literal(list): returns a literal of the item or EmptyList if out of bounds.
    /// - Expression.Conditional: pushes the selection into both branches when possible.
    /// - Expression.StringTag: unwraps and attempts on the tagged expression.
    /// Returns null if no structural reduction can be applied.
    /// </summary>
    public static Expression? TryReduceSelectListItem(Expression inputExpression, int index)
    {
        if (index < 0)
            index = 0;

        if (Expression.TryGetBuiltinInput(inputExpression, BuiltinId.Skip) is { IsList: true, Length: 2 } skipped &&
            skipped[0] is Expression.Literal count &&
            Kernel.SignedIntegerFromValueRelaxed(count.Value) is { } integer)
        {
            var combined = BigInteger.Max(0, integer) + index;

            if (combined <= int.MaxValue)
            {
                return
                    TryReduceSelectListItem(skipped[1], (int)combined) ??
                    new Expression.HeadSkip((int)combined, skipped[1]);
            }
        }

        switch (inputExpression)
        {
            case Expression.List list:
                {
                    if (index < list.Items.Length)
                    {
                        return list.Items[index];
                    }

                    return Expression.LiteralInstance(PineValue.EmptyList);
                }

            case Expression.Literal lit:
                {
                    if (lit.Value is PineValue.ListValue lv)
                    {
                        if (index < lv.Items.Length)
                        {
                            return Expression.LiteralInstance(lv.Items.Span[index]);
                        }

                        return Expression.LiteralInstance(PineValue.EmptyList);
                    }

                    // Not a list-literal: no structural reduction.
                    return null;
                }

            case Expression.Switch dispatch:
                return TryReduceSelectListItem(dispatch.Expand(), index);

            case Expression.ConditionalChain chain:
                return TryReduceSelectListItem(chain.Expand(), index);

            case Expression.Conditional cond:
                {
                    var falseOut = TryReduceSelectListItem(cond.FalseBranch, index);
                    var trueOut = TryReduceSelectListItem(cond.TrueBranch, index);

                    if (falseOut is not null && trueOut is not null)
                    {
                        return
                            Expression.ConditionalInst(
                                condition: cond.Condition,
                                falseBranch: falseOut,
                                trueBranch: trueOut);
                    }

                    return null;
                }

            case Expression.Label label:
                {
                    return TryReduceSelectListItem(label.Tagged, index);
                }

            case Expression.Eval:
            case Expression.Builtin:
            case Expression.Environment:
            case Expression.BuiltinBinary:
            case Expression.IntegerComparison:
            case Expression.Length_Equal_Binary:
            case Expression.HeadSkip:
            case Expression.Call:
            case Expression.LetFunctions:
                break;

            default:
                throw new NotImplementedException(
                    nameof(TryReduceSelectListItem) + " does not handle expression variant: " +
                    inputExpression.GetType().Name);
        }

        return null;
    }
}

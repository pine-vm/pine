using System.Collections.Generic;

using static Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel.ResolvedExpressionFacts;

namespace Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel;

internal static class ListMembership
{
    internal sealed record Loop(bool RequiresZeroIndex, bool UsesStructuralEquality);

    internal static Loop? Recognize(FunctionId id, IReadOnlyDictionary<FunctionId, Function> functions)
    {
        var function = functions[id];

        if (function.Parameters is [Pattern.VarPattern item, Pattern.VarPattern items])
        {
            if (function.Body is Expression.Match { Branches.Count: 2 } match &&
                IsLocal(match.Value, items.Binding))
            {
                var (empty, cons) =
                    match.Branches[0].Pattern is Pattern.ListPattern
                    ?
                    (match.Branches[0], match.Branches[1])
                    :
                    (match.Branches[1], match.Branches[0]);

                if (empty.Pattern is Pattern.ListPattern { Elements.Count: 0 } &&
                    IsBool(empty.Body, false) &&
                    cons is
                    {
                        Pattern: Pattern.UnConsPattern
                        {
                            Head: Pattern.VarPattern head, Tail: Pattern.VarPattern tail
                        },
                        Body: Expression.Conditional test
                    } &&
                    IsBool(test.Then, true) &&
                    ArgumentsTo(test.Else, id) is [var nextItem, var rest] &&
                    IsLocal(nextItem, item.Binding) && IsLocal(rest, tail.Binding) &&
                    Equality(test.Condition, item.Binding, candidate => IsLocal(candidate, head.Binding))
                        is { } structural)
                {
                    return new(RequiresZeroIndex: false, UsesStructuralEquality: structural);
                }
            }

            if (function.Body is
                Expression.Application
                {
                    Function: Expression.ReferenceExpression { Reference: Reference.Function helper },
                    Arguments: [var zero, var needle, var source]
                } &&
                IsInteger(zero, 0) && IsLocal(needle, item.Binding) && IsLocal(source, items.Binding) &&
                functions.TryGetValue(helper.Id, out var indexed) &&
                RecognizeIndexed(helper.Id, indexed, functions) is { } loop)
            {
                return loop with { RequiresZeroIndex = false };
            }
        }

        return RecognizeIndexed(id, function, functions);
    }

    private static Loop? RecognizeIndexed(
        FunctionId id, Function function, IReadOnlyDictionary<FunctionId, Function> functions)
    {
        if (function.Parameters is
            not
            [Pattern.VarPattern index, Pattern.VarPattern item, Pattern.VarPattern items] ||
            function.Body is
            not Expression.Conditional
            {
                Condition: var guard, Then: Expression.Conditional test, Else: var fallback
            } ||
            !IsBool(fallback, false) || !IsBool(test.Then, true) ||
            ArgumentsTo(test.Else, id) is not [var nextIndex, var nextItem, var nextItems] ||
            !IsIncrement(nextIndex, index.Binding) ||
            !IsLocal(nextItem, item.Binding) || !IsLocal(nextItems, items.Binding))
        {
            return null;
        }

        var bounded =
            BuiltinArguments(guard, "int_is_sorted_asc") is
            [var first, var limit] &&
            IsIncrement(first, index.Binding) && IsLength(limit, items.Binding, functions) ||
            NativeArguments(guard, "Basics", "lt") is [var current, var length] &&
            IsLocal(current, index.Binding) && IsLength(length, items.Binding, functions);

        if (!bounded ||
            Equality(
                test.Condition,
                item.Binding,
                candidate =>
                BuiltinInput(candidate, "head") is { } input &&
                BuiltinArguments(input, "skip") is [var offset, var source] &&
                IsLocal(offset, index.Binding) && IsLocal(source, items.Binding)) is not { } structural)
        {
            return null;
        }

        return new(RequiresZeroIndex: true, UsesStructuralEquality: structural);
    }

    private static bool? Equality(
        Expression condition, BindingId item, System.Func<Expression, bool> isCandidate)
    {
        if (BuiltinArguments(condition, "equal") is [var left, var right] && IsPair(left, right))
            return true;

        if (NativeArguments(condition, "Basics", "eq") is [var a, var b] && IsPair(a, b))
            return false;

        return null;

        bool IsPair(Expression a, Expression b) =>
            IsLocal(a, item) && isCandidate(b) || IsLocal(b, item) && isCandidate(a);
    }

    private static bool IsLength(
        Expression expression, BindingId items, IReadOnlyDictionary<FunctionId, Function> functions) =>
        BuiltinInput(expression, "length") is { } input && IsLocal(input, items) ||
        expression is
        Expression.Application
        {
            Function: Expression.ReferenceExpression { Reference: Reference.Function reference },
            Arguments: [var argument]
        } &&
        IsLocal(argument, items) && functions.TryGetValue(reference.Id, out var length) &&
        length.Parameters is [Pattern.VarPattern parameter] &&
        BuiltinInput(length.Body, "length") is { } body && IsLocal(body, parameter.Binding);

    private static bool IsIncrement(Expression expression, BindingId index)
    {
        var operands = BuiltinArguments(expression, "int_add") ?? NativeArguments(expression, "Basics", "add");

        return
            operands is [var first, var second] &&
            (IsLocal(first, index) && IsInteger(second, 1) || IsInteger(first, 1) && IsLocal(second, index));
    }

    private static ValueList<Expression>? ArgumentsTo(Expression expression, FunctionId id) =>
        expression is
        Expression.Application
        {
            Function: Expression.ReferenceExpression { Reference: Reference.Function reference }
        } application && reference.Id == id
        ?
        application.Arguments
        :
        null;

}

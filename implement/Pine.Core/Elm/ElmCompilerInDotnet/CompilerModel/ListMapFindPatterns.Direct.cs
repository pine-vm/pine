using Pine.Core.PineLanguage;
using System;
using System.Linq;

using static Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel.ResolvedExpressionFacts;

namespace Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel;

internal sealed partial class ListMapFindPatterns
{
    // Recognize a tail search that advances exactly once on a short callback result.
    // The loop returns the winning list. The original hit and exhaustion branches run
    // outside it, so they must not depend on the position where the search stopped.
    internal Expression? DirectSearch(FunctionId id, Function function)
    {
        if (function.Parameters is not [Pattern.VarPattern callback, Pattern.VarPattern items] ||
            ListCase(function.Body, items.Binding) is not (var item, Pattern.VarPattern rest, var step, var done))
        {
            return null;
        }

        if (step is Expression.Match test && InvokesCallback(test.Value) && test.Branches.Count >= 2)
        {
            var first = test.Branches[0];
            var last = test.Branches[^1];

            // (a :: b :: _) as answer -> ...  |  _ -> retry
            if (test.Branches.Count == 2 && MinimumLength(first.Pattern) is > 0 and var minimum &&
                Irrefutable(last.Pattern) && IsRetry(last.Body))
            {
                return
                    Build(
                        minimum,
                        first.Body,
                        first.Pattern,
                        result => test with { Value = result, Branches = [first, last with { Body = done }] });
            }

            // [] -> retry  |  [_] -> retry  |  answer -> ...
            // The sentinel is always [], so only the first miss branch is needed after the loop.
            var required = test.Branches.Count - 1;

            for (var length = 0; length < required; ++length)
            {
                var branch = test.Branches[length];

                if (branch.Pattern is not Pattern.ListPattern list || list.Elements.Count != length ||
                    !list.Elements.All(Irrefutable) || !IsRetry(branch.Body))
                {
                    return null;
                }
            }

            if (MinimumLength(last.Pattern) is { } lower && lower <= required)
            {
                return
                    Build(
                        required,
                        last.Body,
                        last.Pattern,
                        result => test with { Value = result, Branches = [first with { Body = done }, last] });
            }
        }

        if (step is
            Expression.Let
            {
                Bindings: [{ Pattern: Pattern.VarPattern answer } binding],
                Body: Expression.Conditional guard
            } let && InvokesCallback(binding.Value) &&
            LengthGuard(guard.Condition, answer.Binding) is (var minimumLength, var hitWhenTrue))
        {
            var (hit, retry) = hitWhenTrue ? (guard.Then, guard.Else) : (guard.Else, guard.Then);

            if (IsRetry(retry))
            {
                return
                    Build(
                        minimumLength,
                        hit,
                        answer,
                        result => let with
                        {
                            Bindings = [binding with { Value = result }],
                            Body = hitWhenTrue ? guard with { Else = done } : guard with { Then = done }
                        });
            }
        }

        return null;

        bool InvokesCallback(Expression expression) =>
            expression is Expression.Application { Arguments: [var argument] } call &&
            IsLocal(call.Function, callback.Binding) && IsLocal(argument, item);

        bool IsRetry(Expression expression) =>
            expression is
            Expression.Application
            {
                Function: Expression.ReferenceExpression { Reference: Reference.Function self },
                Arguments: [var mapper, var source]
            } && self.Id == id && IsLocal(mapper, callback.Binding) && IsLocal(source, rest.Binding);

        Expression? Build(int minimum, Expression hit, Pattern pattern, Func<Expression, Expression> finish)
        {
            var identity =
                IsEmpty(done) &&
                (pattern is Pattern.VarPattern variable && IsLocal(hit, variable.Binding) ||
                pattern is Pattern.AsPattern alias && IsLocal(hit, alias.Binding));

            if (!identity &&
                (ExpressionTransform.FreeBindings(hit).Overlaps([item, rest.Binding, items.Binding]) ||
                ExpressionTransform.FreeBindings(done).Contains(items.Binding)))
            {
                return null;
            }

            var result =
                ListMapFind.Search(
                    new Expression.ReferenceExpression(new Reference.Local(callback.Binding)),
                    new Expression.ReferenceExpression(new Reference.Local(items.Binding)),
                    minimum);

            return identity ? result : finish(result);
        }
    }

    private static bool Irrefutable(Pattern pattern) =>
        pattern is Pattern.VarPattern or Pattern.AllPattern;

    // Count only a prefix of unconstrained elements with an open tail. An exact length
    // or a test on any element cannot be represented by a minimum.
    private static int? MinimumLength(Pattern pattern)
    {
        if (pattern is Pattern.AsPattern alias)
            pattern = alias.Pattern;

        var count = 0;

        while (pattern is Pattern.UnConsPattern pair && Irrefutable(pair.Head))
        {
            ++count;
            pattern = pair.Tail;
        }

        return Irrefutable(pattern) ? count : null;
    }

    private (int Minimum, bool HitWhenTrue)? LengthGuard(Expression condition, BindingId answer)
    {
        if (IntegerComparison(condition) is not (var lower, var upper, var strict))
            return null;

        // n <= length means hit, length < n means retry. Normalize strict comparisons
        // without ever accepting a zero-length hit, which collides with the sentinel.
        var hitWhenTrue = lower is Expression.Literal;
        var (bound, length) = hitWhenTrue ? (lower, upper) : (upper, lower);

        if (bound is not Expression.Literal literal ||
            BuiltinFunction.SignedIntegerFromValueRelaxed(literal.Value) is not { } value ||
            BuiltinInput(length, "length", _functions) is not { } input || !IsLocal(input, answer))
        {
            return null;
        }

        var minimum = value + (strict == hitWhenTrue ? 1 : 0);
        return minimum > 0 && minimum <= int.MaxValue ? ((int)minimum, hitWhenTrue) : null;
    }
}

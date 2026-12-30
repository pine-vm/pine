using Pine.Core.Encodings;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.InternalExpression;

using Expression = Pine.Core.PineLanguage.Expression;
using Function = Pine.Core.Runtime.InternalExpression.BuiltinFunction;
using Kernel = Pine.Core.PineLanguage.BuiltinFunction;
using Retained = Pine.Core.Runtime.InternalExpression.Expression;

namespace Pine.Core.CodeGen.Pine;

/// <summary>
/// Portable Pine implementations of searches starting at the first or last item. The intermediate VM
/// can select an instruction for the same implementation without extending the Pine expression format.
/// </summary>
internal static class ListFindExpressionTemplate
{
    internal sealed record Search(
        int FieldIndex,
        bool Reverse,
        bool IncludeIndex,
        PineValue.ListValue HitPrefix,
        PineValue Miss);

    private static readonly PineValue s_forward = BuildLoop(reverse: false, includeIndex: true);

    private static readonly PineValue s_forwardItem = BuildLoop(reverse: false, includeIndex: false);

    private static readonly PineValue s_reverse = BuildLoop(reverse: true, includeIndex: true);

    private static readonly PineValue s_reverseItem = BuildLoop(reverse: true, includeIndex: false);

    internal static Expression Body(Search search)
    {
        var loop = Expression.LitralInst(Loop(search.Reverse, search.IncludeIndex));
        var source = Parameter(2);

        return
            new Expression.Eval(
                loop,
                Expression.ListInst(
                    [
                    loop, Parameter(1), source,
                    search.Reverse ? Apply(Function.IntAdd, Builtin(Function.Length, source), Integer(-1)) : Integer(0),
                    Integer(search.FieldIndex), Expression.LitralInst(search.HitPrefix), Expression.LitralInst(search.Miss)
                    ]));
    }

    internal static Search? Recognize(Retained expression)
    {
        if (expression is
            not Retained.Eval
            {
                Encoded: Retained.Literal loop,
                Environment: Retained.List { Items: [_, _, _, _, Retained.Literal field, Retained.Literal prefix, Retained.Literal miss] }
            } ||
            field.Value is not PineValue.BlobValue { Bytes.Length: <= 5 } ||
            prefix.Value is not PineValue.ListValue hitPrefix)
        {
            return null;
        }

        var reverse = loop.Value.Equals(s_reverse) || loop.Value.Equals(s_reverseItem);
        var includeIndex = loop.Value.Equals(s_forward) || loop.Value.Equals(s_reverse);

        if ((!reverse && !includeIndex && !loop.Value.Equals(s_forwardItem)) ||
            Kernel.SignedIntegerFromValueRelaxed(field.Value) is not { } fieldIndex ||
            fieldIndex < 0 || int.MaxValue < fieldIndex)
        {
            return null;
        }

        var search = new Search((int)fieldIndex, reverse, includeIndex, hitPrefix, miss.Value);
        return expression.Equals(ExpressionConversion.FromCanonicalCached(Body(search))) ? search : null;
    }

    internal static Expression Predicate(int fieldIndex) =>
        Apply(Function.Equal, Project(Parameter(0), fieldIndex), Parameter(1));

    private static PineValue Loop(bool reverse, bool includeIndex) =>
        reverse
        ?
        includeIndex ? s_reverse : s_reverseItem
        :
        includeIndex ? s_forward : s_forwardItem;

    private static PineValue BuildLoop(bool reverse, bool includeIndex)
    {
        var loop = Parameter(0);
        var key = Parameter(1);
        var source = Parameter(2);
        var index = Parameter(3);
        var field = Parameter(4);
        var prefix = Parameter(5);
        var miss = Parameter(6);
        var item = Head(Apply(Function.Skip, index, source));
        var nextIndex = Apply(Function.IntAdd, index, Integer(reverse ? -1 : 1));
        var payload = includeIndex ? Expression.ListInst([item, index]) : item;

        var next =
            new Expression.Eval(loop, Expression.ListInst([loop, key, source, nextIndex, field, prefix, miss]));

        var found =
            Expression.ConditionalInst(
                Apply(Function.Equal, Head(Apply(Function.Skip, field, item)), key),
                next,
                Apply(Function.Concat, prefix, Expression.ListInst([payload])));

        var inRange =
            reverse
            ?
            Retained.PrefixCheck.CallWith(index, Expression.LitralInst(PineKernelValues.TrueValue))
            :
            Retained.IntegerComparison.CallWith(Builtin(Function.Length, source), index, strict: true);

        var body =
            Expression.ConditionalInst(
                Apply(
                    Function.Equal,
                    Apply(Function.Take, Integer(0), source),
                    Expression.LitralInst(PineValue.EmptyList)),
                miss,
                Expression.ConditionalInst(inRange, miss, found));

        return ExpressionEncoding.EncodeExpressionAsValue(body);
    }

    private static Expression Integer(int value) =>
        Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(value));

    private static Expression Parameter(int index) =>
        Project(Expression.EnvironmentInstance, index);

    private static Expression Project(Expression source, int index) =>
        Head(index is 0 ? source : Apply(Function.Skip, Integer(index), source));

    private static Expression Head(Expression source) =>
        Builtin(Function.Head, source);

    private static Expression Apply(Function function, params Expression[] arguments) =>
        Builtin(function, Expression.ListInst(arguments));

    private static Expression Builtin(Function function, Expression input) =>
        Expression.BuiltinInst(BuiltinFunctions.ToName(function), input);
}

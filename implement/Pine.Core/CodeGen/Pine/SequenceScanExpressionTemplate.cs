using Pine.Core.Encodings;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.InternalExpression;
using System;

using ScanSliceBody = Pine.Core.Runtime.InternalExpression.Expression.ScanSliceBody;
using Expression = Pine.Core.PineLanguage.Expression;
using BuiltinFunction = Pine.Core.PineLanguage.BuiltinFunction;

namespace Pine.Core.CodeGen.Pine;

/// <summary>
/// Portable Pine loops for scanning windows of a sequence without passing a callback.
/// The VM compiler recognizes saturated calls with constant keys and stride.
/// </summary>
public static class SequenceScanExpressionTemplate
{
    // Preserve recognition of previously emitted scans with explicit offset normalization.
    private static readonly PineValue s_matchKeys = ExpressionEncoding.EncodeExpressionAsValue(BuildMatchKeys());

    private static readonly Expression s_whileBody = BuildLoop(whileMatching: true);

    private static readonly Expression s_untilBody = BuildLoop(whileMatching: false);

    private static readonly PineValue s_scanWhile = ExpressionEncoding.EncodeExpressionAsValue(s_whileBody);

    private static readonly PineValue s_scanUntil = ExpressionEncoding.EncodeExpressionAsValue(s_untilBody);

    private static readonly Lazy<(Runtime.InternalExpression.Expression While, Runtime.InternalExpression.Expression Until)>
        s_retained =
        new(() => (ExpressionConversion.FromCanonical(s_whileBody), ExpressionConversion.FromCanonical(s_untilBody)));

    /// <summary>Builds a fixed-key scan with independent step, using Pine skip semantics at each offset.</summary>
    public static Expression Build(
        Expression sequence,
        Expression offset,
        PineValue.ListValue keys,
        int step,
        bool whileMatching)
    {
        ArgumentOutOfRangeException.ThrowIfNegativeOrZero(step);

        if (!ValidKeys(keys))
            throw new ArgumentException("Scan keys must be nonempty list or blob windows.", nameof(keys));

        var body = whileMatching ? ScanSliceBody.While : ScanSliceBody.Until;
        return body.CallWith(sequence, offset, Integer(step), Expression.LitralInst(keys));
    }

    internal static bool? RecognizeLegacy(PineValue expression) =>
        expression == s_scanWhile
        ?
        true
        :
        expression == s_scanUntil
        ?
        false
        :
        null;

    internal static bool IsLegacyBody(Runtime.InternalExpression.Expression expression) =>
        expression == s_retained.Value.While || expression == s_retained.Value.Until;

    internal static bool ValidKeys(PineValue.ListValue keys)
    {
        foreach (var key in keys.Items.Span)
        {
            if (key is not (PineValue.ListValue { Items.Length: > 0 } or PineValue.BlobValue { Bytes.Length: > 0 }))
                return false;
        }

        return keys.Items.Length > 0;
    }

    private static Expression BuildLoop(bool whileMatching)
    {
        var self = Argument(0);
        var sequence = Argument(1);
        var offset = Argument(2);
        var step = Argument(3);
        var keys = Argument(4);
        var zero = Integer(0);

        Expression Call(Expression start) =>
            new Expression.Eval(self, Expression.ListInst([self, sequence, start, step, keys]));

        var matchKeys = Expression.LitralInst(s_matchKeys);
        var remaining = Builtin(nameof(BuiltinFunction.skip), offset, sequence);
        var matches = new Expression.Eval(matchKeys, Expression.ListInst([matchKeys, remaining, keys]));
        var advance = Call(Builtin(nameof(BuiltinFunction.int_add), offset, step));

        var stop =
            Expression.ConditionalInst(
                matches,
                falseBranch: whileMatching ? offset : advance,
                trueBranch: whileMatching ? advance : offset);

        var beforeEnd =
            Builtin(
                nameof(BuiltinFunction.int_is_sorted_asc),
                Builtin(nameof(BuiltinFunction.int_add), offset, Integer(1)),
                Unary(nameof(BuiltinFunction.length), sequence));

        return
            Expression.ConditionalInst(
                Builtin(nameof(BuiltinFunction.int_is_sorted_asc), zero, offset),
                falseBranch:
                Expression.ConditionalInst(
                    Builtin(nameof(BuiltinFunction.int_is_sorted_asc), offset, Integer(-1)),
                    falseBranch: Expression.EmptyList,
                    trueBranch: Call(zero)),
                trueBranch: Expression.ConditionalInst(beforeEnd, falseBranch: offset, trueBranch: stop));
    }

    private static Expression BuildMatchKeys()
    {
        var self = Argument(0);
        var remaining = Argument(1);
        var keys = Argument(2);
        var key = Unary(nameof(BuiltinFunction.head), keys);
        var prefix = Builtin(nameof(BuiltinFunction.take), Unary(nameof(BuiltinFunction.length), key), remaining);

        return
            Expression.ConditionalInst(
                Builtin(nameof(BuiltinFunction.equal), keys, Expression.EmptyList),
                falseBranch:
                Expression.ConditionalInst(
                    Builtin(nameof(BuiltinFunction.equal), prefix, key),
                    falseBranch:
                    new Expression.Eval(
                        self,
                        Expression.ListInst(
                            [self, remaining, Builtin(nameof(BuiltinFunction.skip), Integer(1), keys)])),
                    trueBranch: Expression.LitralInst(PineKernelValues.TrueValue)),
                trueBranch: Expression.LitralInst(PineKernelValues.FalseValue));
    }

    private static Expression Argument(int index) =>
        Unary(
            nameof(BuiltinFunction.head),
            Builtin(nameof(BuiltinFunction.skip), Integer(index), Expression.EnvironmentInstance));

    private static Expression Integer(int value) => Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(value));

    private static Expression Unary(string name, Expression argument) => Expression.BuiltinInst(name, argument);

    private static Expression Builtin(string name, params Expression[] arguments) =>
        Unary(name, Expression.ListInst(arguments));
}

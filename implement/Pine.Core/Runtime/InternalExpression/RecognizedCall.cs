using Pine.Core.PineLanguage;
using System;

namespace Pine.Core.Runtime.InternalExpression;

/// <summary>
/// A view of a complete call to a known loop. All operands keep their original syntax.
/// A backend can independently decide which operands it needs to be constant.
/// </summary>
public abstract record RecognizedCall
{
    private RecognizedCall() { }

    /// <summary>Tests for a structurally equal element.</summary>
    public sealed record EqualAny(Expression Item, Expression Sequence) : RecognizedCall;

    /// <summary>Returns the first nonempty result of applying the callback to each list item.</summary>
    public sealed record ListMapFind(Expression Sequence, Expression Callback) : RecognizedCall;

    /// <summary>Tests prefixes of the sequence at successive offsets.</summary>
    public sealed record ScanSlice(
        Expression.ScanSliceBody Body,
        Expression Sequence,
        Expression Offset,
        Expression Step,
        Expression Keys) : RecognizedCall;

    /// <summary>Recognizes a literal callee with an exact frame and matching self binding.</summary>
    public static RecognizedCall? TryRecognize(Expression expression) =>
        expression is Expression.Eval { Encoded: Expression.Literal { MalformedEncoding: null } code } call
        ?
        TryRecognize(code.Value, call.Environment)
        :
        null;

    internal static RecognizedCall? TryRecognize(PineValue encoded, Expression environment)
    {
        if (environment is not Expression.List { ContainsMalformed: false, Items: [Expression.Literal self, ..] } frame ||
            self.Value != encoded)
        {
            return null;
        }

        var body = Expression.RecursiveBody.Recognize(encoded);

        return body switch
        {
            Expression.EqualAnyBody when frame.Items is [_, var item, var sequence] => new EqualAny(item, sequence),

            Expression.ListMapFindBody when frame.Items is [_, var list, var callback] =>
            new ListMapFind(list, callback),

            Expression.ScanSliceBody scan when frame.Items is [_, var sequence, var offset, var step, var keys] =>
            new ScanSlice(scan, sequence, offset, step, keys),

            Expression.EqualAnyBody or Expression.ListMapFindBody or Expression.ScanSliceBody or null => null,

            _ =>
            throw new NotImplementedException(
                nameof(TryRecognize) + " does not handle body variant: " + body.GetType().Name)
        };
    }
}

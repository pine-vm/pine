using Pine.Core.CodeGen.Pine;
using Pine.Core.PineLanguage;
using System;
using System.Threading;

using Body = Pine.Core.Runtime.InternalExpression.Expression.RecursiveBody;
using Membership = Pine.Core.Runtime.InternalExpression.Expression.EqualAnyBody;
using Scan = Pine.Core.Runtime.InternalExpression.Expression.ScanSliceBody;
using Value = Pine.Core.Internal.PineValueInProcess;

namespace Pine.Core.Runtime;

/// <summary>
/// Handles the root or a nested Eval after both operands are available. Return null
/// to interpret the original code. A successful substitute must preserve its result.
/// </summary>
public delegate Value? TrySubstituteEval(Value encodedExpression, Value environment, CancellationToken cancellationToken);

public sealed partial class ValueInterpreter
{
    /// <summary>
    /// Recognize the published membership and scan calls. A recognized body can
    /// still call arbitrary code when its self binding has been replaced.
    /// </summary>
    public static Value? SubstituteKnownCalls(
        Value encodedExpression,
        Value environment,
        CancellationToken cancellationToken = default)
    {
        cancellationToken.ThrowIfCancellationRequested();

        var code = new ValueView(encodedExpression);

        if (code.ListLength != 4)
            return null;

        var body = RecognizeBody(code);

        if (body is null)
            return null;

        var frame = new ValueView(environment);

        if (frame.ListLength != (body is Membership ? 3 : 5) || !frame.Item(0).MatchesConstant(body.Encoded))
            return null;

        if (body is Membership)
        {
            var item = frame.Item(1).ToInProcess();
            var members = frame.Item(2).ToInProcess();
            return Value.CreateBool(item.EqualAny(members, cancellationToken));
        }

        var offset = frame.Item(2).ToInProcess();

        if (offset.AsInteger() is not { } start || start > int.MaxValue)
            return offset;

        // Only the positive-stride case is guaranteed to make progress.
        // Avoid materializing a deferred key collection to prepare a plan.
        if (frame.Item(3).ToInProcess().AsInteger() is not { } stride || stride <= 0 || stride > int.MaxValue ||
            frame.Item(4).Concrete is not PineValue.ListValue keys || !SequenceScanExpressionTemplate.ValidKeys(keys))
        {
            return null;
        }

        var source = frame.Item(1).ToInProcess();
        var plan = new Value.SliceScanPlan(keys);
        var step = (int)stride;
        var whileMatching = ReferenceEquals(body, Scan.While);
        long cursor;

        if (start.Sign < 0)
        {
            // Negative offsets test the same prefix, but the stride remains relative
            // to the original offset. A first miss can leave that offset unchanged.
            plan.Scan(source, 0, step, whileMatching, 1, out var advancesAtZero);

            if (advancesAtZero == 0)
                return offset;

            cursor = (step - (int)(-start % step)) % step;
        }
        else
        {
            cursor = (int)start;
        }

        var chunk = Math.Max(1, 1024 / keys.Items.Length);

        do
        {
            cancellationToken.ThrowIfCancellationRequested();
            cursor = plan.Scan(source, (int)cursor, step, whileMatching, chunk, out var advances);

            if (advances < chunk)
                break;
        }
        while (cursor <= int.MaxValue);

        // Preserve noncanonical integer bytes if the body returned its offset directly.
        return cursor == start ? offset : Value.CreateInteger(cursor);
    }

    private static Body? RecognizeBody(ValueView code)
    {
        if (code.Concrete is { } concrete)
            return Body.Recognize(concrete);

        if (code.MatchesConstant(Membership.Instance.Encoded))
            return Membership.Instance;

        if (code.MatchesConstant(Scan.While.Encoded))
            return Scan.While;

        return code.MatchesConstant(Scan.Until.Encoded) ? Scan.Until : null;
    }
}

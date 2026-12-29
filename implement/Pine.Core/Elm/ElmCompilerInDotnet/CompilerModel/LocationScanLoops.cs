using Pine.Core.CodeGen.Pine;
using Pine.Core.Encodings;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;

using ScanSliceBody = Pine.Core.Runtime.InternalExpression.Expression.ScanSliceBody;
using PineExpression = Pine.Core.PineLanguage.Expression;

using static Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel.ResolvedExpressionFacts;
using static Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel.ScanLoops;

namespace Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel;

internal static class LocationScanLoops
{
    private static readonly PineValue s_afterRunLocation =
        ExpressionEncoding.EncodeExpressionAsValue(BuildAfterRunLocation());

    internal sealed record LocationScan(
        PineValue.BlobValue WideNewline,
        ValueList<PineValue.BlobValue> SingleNewlines,
        ValueList<PineValue.BlobValue> InlineKeys) : Plan;

    internal static LocationScan? Recognize(
        FunctionId id, Function function, IReadOnlyDictionary<FunctionId, Function> functions)
    {
        if (function.Parameters is
            not
            [Pattern.VarPattern source, Pattern.VarPattern offset, Pattern.VarPattern row, Pattern.VarPattern column] ||
            function.Body is
            not Expression.Match
            {
                Branches:
                [
                { Pattern: Pattern.StringPattern wide, Body: var wideAdvance },
                { Pattern: Pattern.AllPattern, Body: Expression.Match narrow }
                ]
            } outer ||
            StringWindowWidth(outer.Value, source.Binding, offset.Binding, functions) != 8 ||
            StringWindowWidth(narrow.Value, source.Binding, offset.Binding, functions) != 4 ||
            narrow.Branches.Count is < 3 or > 9 ||
            narrow.Branches[^1] is
            not
            {
                Pattern: Pattern.AllPattern,
                Body: Expression.List { Items: [var finalOffset, var finalRow, var finalColumn] }
            } ||
            !IsLocal(finalOffset, offset.Binding) ||
            !IsLocal(finalRow, row.Binding) ||
            !IsLocal(finalColumn, column.Binding) ||
            Advance(wideAdvance, 2) is not (var wideRow, var wideColumn) || !IsNewline(wideRow, wideColumn))
        {
            return null;
        }

        var wideKey = StringEncoding.BlobValueFromString(wide.Value);

        if (wideKey.Bytes.Length != 8)
            return null;

        var seen = new HashSet<PineValue.BlobValue>();
        var singleNewlines = new List<PineValue.BlobValue>();
        var inlineKeys = new List<PineValue.BlobValue>();

        for (var i = 0; i < narrow.Branches.Count - 1; i++)
        {
            if (narrow.Branches[i] is not { Pattern: Pattern.StringPattern pattern, Body: var advance } ||
                Advance(advance, 1) is not (var nextRow, var nextColumn))
            {
                return null;
            }

            var key = StringEncoding.BlobValueFromString(pattern.Value);

            if (key.Bytes.Length != 4 || !seen.Add(key))
                return null;

            if (IsNewline(nextRow, nextColumn))
                singleNewlines.Add(key);

            else if (IsLocal(nextRow, row.Binding) && IsIncrement(nextColumn, column.Binding, 1) &&
                !wideKey.Bytes.Span.StartsWith(key.Bytes.Span))
            {
                inlineKeys.Add(key);
            }
            else
                return null;
        }

        return
            inlineKeys.Count is > 0 and <= 4 && singleNewlines.Count > 0
            ?
            new(wideKey, new(singleNewlines), new(inlineKeys))
            :
            null;

        bool IsNewline(Expression nextRow, Expression nextColumn) =>
            IsIncrement(nextRow, row.Binding, 1) && IsInteger(nextColumn, 1);

        (Expression Row, Expression Column)? Advance(Expression expression, int step) =>
            expression is
            Expression.Application
            {
                Function: Expression.ReferenceExpression { Reference: Reference.Function self },
                Arguments: [var input, var nextOffset, var nextRow, var nextColumn]
            } &&
            self.Id == id && IsLocal(input, source.Binding) && IsIncrement(nextOffset, offset.Binding, step)
            ?
            (nextRow, nextColumn)
            :
            null;
    }

    internal static PineExpression Emit(LocationScan plan)
    {
        var source = BuiltinHelpers.BuildPathToParameter(0);
        var offset = BuiltinHelpers.BuildPathToParameter(1);
        var row = BuiltinHelpers.BuildPathToParameter(2);
        var column = BuiltinHelpers.BuildPathToParameter(3);
        var functions = ExpressionBuilder.BuildExpressionForPathInExpression([0], PineExpression.EnvironmentInstance);
        var self = ExpressionBuilder.BuildExpressionForPathInExpression([0, 0], PineExpression.EnvironmentInstance);
        var blob = BuiltinHelpers.ApplyBuiltinHead(BuiltinHelpers.ApplyBuiltinSkip(2, source));
        var byteOffset = Kernel("int_mul", offset, Integer(4));
        var remaining = BuiltinHelpers.ApplyBuiltinSkip(byteOffset, blob);
        var single = BuiltinHelpers.ApplyBuiltinTake(4, remaining);
        var pair = BuiltinHelpers.ApplyBuiltinTake(8, remaining);

        PineExpression Recur(PineExpression nextOffset, PineExpression nextRow, PineExpression nextColumn) =>
            new PineExpression.Eval(
                self,
                PineExpression.ListInst([functions, source, nextOffset, nextRow, nextColumn]));

        PineExpression Newline(int width) => Recur(Add(offset, width), Add(row, 1), Integer(1));

        var next = Add(offset, 1);

        var afterInline =
            CanonicalCodePointOffset(
                ScanSliceBody.While.CallWith(
                    blob,
                    Kernel("int_add", byteOffset, Integer(8)),
                    Integer(4),
                    PineExpression.LitralInst(PineValue.List([.. plan.InlineKeys]))));

        var afterRun =
            new PineExpression.Eval(
                PineExpression.LitralInst(s_afterRunLocation),
                PineExpression.ListInst([offset, column, afterInline]));

        var run =
            Recur(
                BuiltinHelpers.ApplyBuiltinHead(afterRun),
                row,
                BuiltinHelpers.ApplyBuiltinHead(BuiltinHelpers.ApplyBuiltinSkip(1, afterRun)));

        var singleInline = Recur(next, row, Add(column, 1));
        var singleNewline = Newline(1);
        PineExpression result = PineExpression.ListInst([offset, row, column]);

        foreach (var key in plan.SingleNewlines)
            result = Match(single, key, singleNewline, result);

        foreach (var key in plan.InlineKeys)
            result = Match(single, key, singleInline, result);

        // Keep singletons on the scalar path and merge all two-character paths into one switch.
        foreach (var first in plan.InlineKeys)
        {
            foreach (var second in plan.InlineKeys)
            {
                var bytes = new byte[8];
                first.Bytes.Span.CopyTo(bytes);
                second.Bytes.Span.CopyTo(bytes.AsSpan(4));
                result = Match(pair, PineValue.Blob(bytes), run, result);
            }
        }

        return Match(pair, plan.WideNewline, Newline(2), result);
    }

    private static PineExpression BuildAfterRunLocation()
    {
        var offset = Argument(0);
        var column = Argument(1);
        var afterInline = Argument(2);
        var delta = Kernel("int_add", afterInline, Kernel("int_mul", offset, Integer(-1)));

        return PineExpression.ListInst([afterInline, Kernel("int_add", column, delta)]);

        static PineExpression Argument(int index) =>
            ExpressionBuilder.BuildExpressionForPathInExpression([index], PineExpression.EnvironmentInstance);
    }

    private static bool IsIncrement(Expression expression, BindingId binding, int step) =>
        BuiltinArguments(expression, "int_add") is [var left, var right] &&
        (IsLocal(left, binding) && IsInteger(right, step) || IsLocal(right, binding) && IsInteger(left, step));

    private static PineExpression Add(PineExpression value, int step) => Kernel("int_add", value, Integer(step));

    private static PineExpression Match(
        PineExpression value, PineValue key, PineExpression hit, PineExpression miss) =>
        PineExpression.ConditionalInst(
            Kernel("equal", value, PineExpression.LitralInst(key)),
            falseBranch: miss,
            trueBranch: hit);
}

using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;
using System.Text;

namespace Pine.Core.DotNet;

/// <summary>
/// Decision lowering shared by exact equality and offset-based prefix matches.
/// Matches of the same shape share common slot checks and combine alternatives that share a target.
/// </summary>
internal static class PineCSharpConstantMatch
{
    internal readonly record struct Plan((bool Blob, int Length) Shape, IReadOnlyList<int> Varying);

    public static Plan? TryPlan<TTarget>(
        ReadOnlySpan<(PineValue Literal, TTarget Target)> cases,
        (bool Blob, int Length) shape,
        int limit)
    {
        if (limit <= 0 || shape.Length == 0 || cases.IsEmpty)
            return null;

        var first = cases[0].Literal;
        List<int>? varying = null;

        for (var index = 0; index < shape.Length; index++)
        {
            for (var item = 1; item < cases.Length; item++)
            {
                if (SameAt(first, cases[item].Literal, index, shape.Blob))
                    continue;

                if (--limit < 0)
                    return null;

                (varying ??= []).Add(index);
                break;
            }
        }

        return new(shape, varying is null ? [] : varying);
    }

    private static bool SameAt(PineValue a, PineValue b, int index, bool blob) =>
        blob
        ?
        ((PineValue.BlobValue)a).Bytes.Span[index] == ((PineValue.BlobValue)b).Bytes.Span[index]
        :
        ((PineValue.ListValue)a).Items.Span[index].Equals(((PineValue.ListValue)b).Items.Span[index]);

    public static (bool Blob, int Length) Shape(PineValue literal) =>
        literal switch
        {
            PineValue.BlobValue blob => (true, blob.Bytes.Length),
            PineValue.ListValue list => (false, list.Items.Length),

            _ =>
            throw new NotImplementedException("Shape does not handle: " + literal.GetType().Name)
        };

    public static void Emit<TTarget>(
        StringBuilder text,
        ReadOnlySpan<(PineValue Literal, TTarget Target)> cases,
        Plan plan,
        string memory,
        string offset,
        string suffix,
        Func<PineValue, string> canonicalLiteral,
        Action<TTarget> matched,
        Action? noMatch = null)
        where TTarget : notnull
    {
        var (shape, varying) = plan;
        string Slot(int index) => memory + ".Span[" + offset + (index == 0 ? "" : " + " + index) + "]";

        string Constant(PineValue literal, int index) =>
            shape.Blob
            ?
            ((PineValue.BlobValue)literal).Bytes.Span[index].ToString(
                System.Globalization.CultureInfo.InvariantCulture)
            :
            canonicalLiteral(((PineValue.ListValue)literal).Items.Span[index]);

        string Test(string slot, string constant) =>
            shape.Blob
            ?
            slot + " == " + constant
            :
            slot + ".Equals(" + constant + ")";

        var first = cases[0].Literal;
        var commonTests = new string[shape.Length - varying.Count];
        var varyingIndex = 0;
        var commonIndex = 0;

        for (var index = 0; index < shape.Length; index++)
        {
            if (varyingIndex < varying.Count && varying[varyingIndex] == index)
                varyingIndex++;

            else
                commonTests[commonIndex++] = Test(Slot(index), Constant(first, index));
        }

        string? commonCondition = null;

        if (commonTests.Length > 3)
        {
            commonCondition = "common_" + suffix;
            text.AppendLine("bool " + commonCondition + " = true;");

            for (var index = 0; index < commonTests.Length; index++)
            {
                if (index % 3 == 0)
                    text.Append(commonCondition).Append(" = ").Append(commonCondition);

                text.Append(" && ").Append(commonTests[index]);

                if (index % 3 == 2 || index == commonTests.Length - 1)
                    text.AppendLine(";");
            }
        }
        else if (commonTests.Length > 0)
            commonCondition = string.Join(" && ", commonTests);

        if (commonCondition is not null)
        {
            if (noMatch is not null)
            {
                text.Append("if (!(").Append(commonCondition).AppendLine("))");
                text.AppendLine("{");
                noMatch();
                text.AppendLine("}");
                text.AppendLine("else");
            }
            else
                text.AppendLine("if (" + commonCondition + ")");

            text.AppendLine("{");
        }

        foreach (var index in varying)
        {
            text.AppendLine(
                (shape.Blob ? "byte " : "PineValue ") + "item_" + suffix + "_" + index + " = " + Slot(index) + ";");
        }

        if (varying.Count is 0)
        {
            matched(cases[0].Target);
        }
        else
        {
            var groupIndices = new Dictionary<TTarget, int>();
            var groups = new List<(TTarget Target, PineValue First, List<PineValue>? Others)>();

            foreach (var (literal, target) in cases)
            {
                if (!groupIndices.TryGetValue(target, out var groupIndex))
                {
                    groupIndices.Add(target, groups.Count);
                    groups.Add((target, literal, null));
                    continue;
                }

                var group = groups[groupIndex];

                if (group.Others is null)
                {
                    group.Others = [];
                    groups[groupIndex] = group;
                }

                group.Others.Add(literal);
            }

            // Distinct literals of the same shape cannot overlap.
            foreach (var (target, firstLiteral, others) in groups)
            {
                var composite = varying.Count > 1 && others is not null;

                // Break long OR chains up front instead of relying on repeated formatting passes.
                text.Append("if (");
                EmitAlternative(firstLiteral);

                if (others is not null)
                {
                    foreach (var literal in others)
                    {
                        text.Append(" ||\n");
                        EmitAlternative(literal);
                    }
                }

                text.AppendLine(")");

                text.AppendLine("{");
                matched(target);
                text.AppendLine("}");

                void EmitAlternative(PineValue literal)
                {
                    if (composite)
                        text.Append('(');

                    for (var index = 0; index < varying.Count; index++)
                    {
                        if (index > 0)
                            text.Append(" && ");

                        var slot = varying[index];
                        text.Append(Test("item_" + suffix + "_" + slot, Constant(literal, slot)));
                    }

                    if (composite)
                        text.Append(')');
                }
            }

            noMatch?.Invoke();
        }

        if (commonCondition is not null)
            text.AppendLine("}");
    }
}

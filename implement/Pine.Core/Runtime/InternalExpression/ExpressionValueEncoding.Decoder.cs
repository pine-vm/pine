using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;
using System.Runtime.InteropServices;

namespace Pine.Core.Runtime.InternalExpression;

public static partial class ExpressionValueEncoding
{
    internal enum Kind
    {
        Literal, List, Eval, Builtin, Conditional, Environment, Label, BuiltinBinary, Length_Equal_Binary, HeadSkip, IntegerComparison
    }

    private readonly record struct Shape(
        Kind Kind, ReadOnlyMemory<PineValue> Items = default, PineValue? Payload = null,
        PineValue? First = null, PineValue? Second = null, PineValue? Third = null,
        BuiltinFunction Function = default, int Count = default, bool LengthOnLeft = true, bool Strict = false)
    {
        internal int ChildCount =>
            Kind is Kind.List
            ?
            Items.Length
            :
            Third is not null ? 3 : Second is not null ? 2 : First is not null ? 1 : 0;

        internal PineValue Child(int index) =>
            Kind is Kind.List
            ?
            Items.Span[index]
            :
            index switch
            {
                0 => First!,
                1 => Second!,
                2 => Third!,

                _ =>
                throw new ArgumentOutOfRangeException(nameof(index))
            };
    }

    private readonly record struct Work(PineValue Node, Shape Shape = default, bool Expanded = false);

    // Evaluation uses the executable tree even when full-tree validation rejects the encoding.
    internal readonly record struct Decoded(Expression Executable, string? Error)
    {
        internal Expression? Expression => Error is null ? Executable : null;

        internal Result<string, Expression> ToPublicResult() =>
            Error is { } error ? Result<string, Expression>.err(error) : Result<string, Expression>.ok(Executable);
    }

    /// <summary>
    /// Parses only the standard compact encoding, retaining exact payloads and shared children.
    /// Re-encoding every successful result is structurally equal to the input, including fused
    /// builtin/list/literal wrappers. Alternate tags and legacy name strings are rejected.
    /// </summary>
    public static Result<string, Expression> ParseExpressionFromValue(PineValue value, bool fusePopularShapes = true)
    {
        var parsed = new Dictionary<PineValue, Decoded>(ReferenceEqualityComparer.Instance);
        return ParseExpressionFromValueCached(value, fusePopularShapes, parsed).ToPublicResult();
    }

    internal static Decoded ParseExpressionFromValueCached(
        PineValue value, bool fusePopularShapes, IDictionary<PineValue, Decoded> parsed)
    {
        ArgumentNullException.ThrowIfNull(value);

        if (parsed.TryGetValue(value, out var cached))
            return cached;

        var pending = new Stack<Work>();
        pending.Push(new(value));

        while (pending.TryPop(out var work))
        {
            if (parsed.ContainsKey(work.Node))
                continue;

            Decoded result;

            if (!work.Expanded)
            {
                var shape = ReadShape(work.Node, fusePopularShapes);

                if (shape.IsOk)
                {
                    if (fusePopularShapes && shape.Value.Kind is Kind.Conditional &&
                        Expression.RecursiveBody.Recognize(work.Node) is { } body)
                    {
                        parsed[work.Node] = new(body, null);
                        continue;
                    }

                    pending.Push(work with { Shape = shape.Value, Expanded = true });

                    for (var index = shape.Value.ChildCount - 1; index >= 0; index--)
                        pending.Push(new(shape.Value.Child(index)));

                    continue;
                }

                result = new(Expression.Literal.Malformed(work.Node), shape.Error);
            }
            else
                result = Construct(work.Shape, fusePopularShapes, parsed);

            parsed[work.Node] = result;
        }

        return parsed[value];
    }

    private static Decoded Construct(
        Shape shape, bool fusePopularShapes, IDictionary<PineValue, Decoded> parsed)
    {
        string? error = null;

        Expression Child(int index)
        {
            var child = parsed[shape.Child(index)];
            error ??= child.Error;
            return child.Executable;
        }

        Expression.List BuildList()
        {
            var items = new Expression[shape.Items.Length];

            for (var index = 0; index < items.Length; index++)
                items[index] = Child(index);

            return new(ImmutableCollectionsMarshal.AsImmutableArray(items));
        }

        var executable =
            shape.Kind switch
            {
                Kind.Literal => new Expression.Literal(shape.Payload!),
                Kind.List => BuildList(),
                Kind.Eval => new Expression.Eval(Child(0), Child(1)),
                Kind.Builtin => new Expression.Builtin(shape.Function, Child(0)),

                Kind.Conditional =>
                fusePopularShapes
                ?
                Expression.FuseConditional(Child(0), Child(1), Child(2))
                :
                new Expression.Conditional(Child(0), Child(1), Child(2)),

                Kind.Environment => Expression.Environment.Instance,
                Kind.Label => new Expression.Label(shape.Payload!, Child(0)),
                Kind.BuiltinBinary => Expression.BuiltinBinaryInst(shape.Function, Child(0), Child(1)),
                Kind.Length_Equal_Binary => new Expression.Length_Equal_Binary(Child(0), Child(1), shape.LengthOnLeft),
                Kind.IntegerComparison => new Expression.IntegerComparison(Child(1), Child(0), shape.Strict),
                Kind.HeadSkip => new Expression.HeadSkip(shape.Count, Child(0)),

                _ =>
                throw new NotImplementedException(nameof(Construct) + " does not handle shape: " + shape.Kind)
            };

        return new(executable, error);
    }

    // Inspect syntax only. Literal payloads can contain entire programs and must
    // never be traversed as children. Count occurrences, including repeated DAG
    // edges, because the interpreter visits each occurrence independently.
    internal static bool FitsInterpretationBudget(PineValue code, ref int nodesLeft, int depthLeft)
    {
        if (depthLeft <= 0 || nodesLeft <= 0)
            return false;

        --nodesLeft;

        var parsed = ReadShape(code, fuse: false, describeUnknown: false);

        if (parsed.IsErr || parsed.Value.ChildCount > nodesLeft)
            return false;

        var shape = parsed.Value;

        for (var i = 0; i < shape.ChildCount; ++i)
        {
            if (!FitsInterpretationBudget(shape.Child(i), ref nodesLeft, depthLeft - 1))
                return false;
        }

        return true;
    }

    private static ValueResult<string, Shape> ReadShape(PineValue value, bool fuse, bool describeUnknown = true)
    {
        if (value is not PineValue.ListValue list || list.Items.Length is 0)
            return "Expected a nonempty expression list.";

        var tag = list.Items.Span[0];
        var fields = list.Items[1..];
        var header = ReadHeader(tag, fields.Length, describeUnknown);

        if (header.IsErr)
            return header.Error;

        switch (header.Value)
        {
            case Kind.Literal:
                return new Shape(Kind.Literal, Payload: fields.Span[0]);

            case Kind.Environment:
                return new Shape(Kind.Environment);

            case Kind.List:
                return new Shape(Kind.List, Items: fields);

            case Kind.Eval:
                return new Shape(Kind.Eval, First: fields.Span[0], Second: fields.Span[1]);

            case Kind.Conditional:
                return
                    new Shape(
                        Kind.Conditional,
                        First: fields.Span[0],
                        Second: fields.Span[1],
                        Third: fields.Span[2]);

            case Kind.Label:
                return new Shape(Kind.Label, Payload: fields.Span[0], First: fields.Span[1]);

            case Kind.Builtin:
                if (!TryParseBuiltinName(fields.Span[0], out var function))
                    return "Unknown Pine builtin function or noncanonical name.";

                var builtin = new Shape(Kind.Builtin, First: fields.Span[1], Function: function);
                return fuse ? Fuse(builtin) : builtin;

            default:
                throw new NotImplementedException(nameof(ReadShape) + " does not handle node: " + header.Value);
        }
    }

    internal static ValueResult<string, Kind> ReadHeader(PineValue tag, int fieldCount, bool describeUnknown = true)
    {
        if (tag.Equals(s_literalTag))
            return fieldCount is 1 ? Kind.Literal : "Invalid literal arity.";

        if (tag.Equals(s_environmentTag))
            return fieldCount is 0 ? Kind.Environment : "Invalid environment arity.";

        if (tag.Equals(s_listTag))
            return Kind.List;

        if (tag.Equals(s_evalTag))
            return fieldCount is 2 ? Kind.Eval : "Invalid Eval arity.";

        if (tag.Equals(s_conditionalTag))
            return fieldCount is 3 ? Kind.Conditional : "Invalid conditional arity.";

        if (tag.Equals(s_labelTag))
            return fieldCount is 2 ? Kind.Label : "Invalid label arity.";

        if (tag.Equals(s_builtinTag))
            return fieldCount is 2 ? Kind.Builtin : "Invalid builtin arity.";

        if (!describeUnknown)
            return "Unknown expression tag.";

        var unknown = StringEncoding.StringFromValueWithoutResultAllocation(tag);
        return unknown.IsOk ? "Unknown expression tag: " + unknown.Value : "Invalid expression tag: " + unknown.Error;
    }

    private static Shape Fuse(Shape builtin)
    {
        if (TryPair(builtin.First!, out var left, out var right))
        {
            if (builtin.Function is BuiltinFunction.Equal && TryBuiltin(left, BuiltinFunction.Length, out var sequence))
                return new(Kind.Length_Equal_Binary, First: sequence, Second: right);

            if (builtin.Function is BuiltinFunction.Equal && TryBuiltin(right, BuiltinFunction.Length, out sequence) &&
                !TryBuiltin(left, BuiltinFunction.Take, out _))
            {
                return new(Kind.Length_Equal_Binary, First: sequence, Second: left, LengthOnLeft: false);
            }

            return new(Kind.BuiltinBinary, First: left, Second: right, Function: builtin.Function);
        }

        if (builtin.Function is not BuiltinFunction.Head)
            return builtin;

        var inner = ReadShape(builtin.First!, fuse: false);

        if (!inner.IsOk || inner.Value.Kind is not Kind.Builtin)
            return builtin;

        if (inner.Value.Function is BuiltinFunction.Skip &&
            TryPair(inner.Value.First!, out var count, out var input))
        {
            var literal = ReadShape(count, fuse: false);

            if (literal.IsOk && literal.Value.Kind is Kind.Literal &&
                literal.Value.Payload is PineValue.BlobValue blob &&
                ExpressionBinary.TryCanonicalInt32(blob.Bytes.Span, out var integer))
            {
                return new(Kind.HeadSkip, First: input, Count: integer);
            }
        }

        if (inner.Value.Function is BuiltinFunction.IntAdd &&
            inner.Value.First is PineValue.ListValue terms && terms.Items.Length is 3 or 4 &&
            terms.Items.Span[0].Equals(s_listTag) &&
            TryBuiltin(terms.Items.Span[1], BuiltinFunction.IntMul, out var product) &&
            TryPair(product, out var operand, out var factor) && IsMinusOne(factor) &&
            (terms.Items.Length is 3 || IsMinusOne(terms.Items.Span[3])))
        {
            return
                new(
                    Kind.IntegerComparison,
                    First: operand,
                    Second: terms.Items.Span[2],
                    Strict: terms.Items.Length is 4);
        }

        return builtin;
    }

    private static bool IsMinusOne(PineValue value) =>
        value is PineValue.ListValue literal &&
        literal.Items.Span is [var tag, var payload] &&
        tag.Equals(s_literalTag) && payload.Equals(Expression.IntegerComparison.MinusOne);

    private static bool TryBuiltin(PineValue value, BuiltinFunction function, out PineValue input)
    {
        var shape = ReadShape(value, fuse: false);

        if (shape.IsOk && shape.Value.Kind is Kind.Builtin && shape.Value.Function == function)
        {
            input = shape.Value.First!;
            return true;
        }

        input = value;
        return false;
    }

    private static bool TryPair(PineValue value, out PineValue left, out PineValue right)
    {
        var shape = ReadShape(value, fuse: false);

        if (shape.IsOk && shape.Value.Kind is Kind.List && shape.Value.Items.Length is 2)
        {
            left = shape.Value.Items.Span[0];
            right = shape.Value.Items.Span[1];
            return true;
        }

        left = right = value;
        return false;
    }
}

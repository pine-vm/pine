using Pine.Core.Internal;
using System;

using Builtin = Pine.Core.Runtime.InternalExpression.BuiltinFunction;
using Encoding = Pine.Core.Runtime.InternalExpression.ExpressionValueEncoding;
using Kind = Pine.Core.Runtime.InternalExpression.ExpressionValueEncoding.Kind;
using Value = Pine.Core.Internal.PineValueInProcess;

namespace Pine.Core.Runtime;

public sealed partial class ValueInterpreter
{
    private enum Fusion : byte
    {
        Binary,
        HeadSkip,
        GreaterThan,
        GreaterThanOrEqual,
        LengthLeft,
        LengthRight,
        LiteralPrefix,
        DynamicPrefix
    }

    // Match only the surrounding syntax. The two returned operands are evaluated
    // on the ordinary stack, in the order in which Pine first encounters them.
    private static bool TryFuse(
        Builtin function,
        ValueView input,
        out ValueView first,
        out ValueView second,
        out Fusion fusion)
    {
        fusion = Fusion.Binary;

        if (TryPair(input, out first, out second))
        {
            if (function is Builtin.Equal)
            {
                if (TryBuiltin(first, Builtin.Length, out var sequence))
                {
                    first = sequence;
                    fusion = Fusion.LengthLeft;
                }
                else if (TryBuiltin(first, Builtin.Take, out var take) &&
                    TryPair(take, out var width, out sequence) &&
                    TryPrefix(width, second, out var dynamicWidth))
                {
                    first = dynamicWidth ? second : sequence;
                    second = dynamicWidth ? sequence : second;
                    fusion = dynamicWidth ? Fusion.DynamicPrefix : Fusion.LiteralPrefix;
                }
                else if (TryBuiltin(second, Builtin.Length, out sequence))
                {
                    second = sequence;
                    fusion = Fusion.LengthRight;
                }
            }

            return true;
        }

        if (function is not Builtin.Head)
            return false;

        if (TryBuiltin(input, Builtin.Skip, out var skip) && TryPair(skip, out first, out second))
        {
            fusion = Fusion.HeadSkip;
            return true;
        }

        // head(int_add [int_mul [right, -1], left, optional -1])
        if (TryBuiltin(input, Builtin.IntAdd, out var terms) &&
            terms.ListLength is 3 or 4 && ReadKind(terms, terms.ListLength) is Kind.List &&
            TryBuiltin(terms.Item(1), Builtin.IntMul, out var product) &&
            TryPair(product, out first, out var factor) && IsMinusOne(factor) &&
            (terms.ListLength == 3 || IsMinusOne(terms.Item(3))))
        {
            second = terms.Item(2);
            fusion = terms.ListLength == 4 ? Fusion.GreaterThan : Fusion.GreaterThanOrEqual;
            return true;
        }

        return false;
    }

    private static bool TryPair(ValueView code, out ValueView left, out ValueView right)
    {
        if (code.ListLength == 3 && ReadKind(code, 3) is Kind.List)
        {
            left = code.Item(1);
            right = code.Item(2);
            return true;
        }

        left = right = default;
        return false;
    }

    private static bool TryBuiltin(ValueView code, Builtin expected, out ValueView input)
    {
        if (code.ListLength == 3 && ReadKind(code, 3) is Kind.Builtin &&
            code.Item(1).NameBlob() is { } name && Encoding.TryParseBuiltinName(name, out var id) && id == expected)
        {
            input = code.Item(2);
            return true;
        }

        input = default;
        return false;
    }

    private static bool IsLiteral(ValueView code) => code.ListLength == 2 && ReadKind(code, 2) is Kind.Literal;

    private static bool IsMinusOne(ValueView code) =>
        IsLiteral(code) && code.Item(1).MatchesConstant(InternalExpression.Expression.IntegerComparison.MinusOne);

    private static bool TryPrefix(ValueView width, ValueView prefix, out bool dynamicWidth)
    {
        dynamicWidth = TryBuiltin(width, Builtin.Length, out var repeated);

        return
            dynamicWidth
            ?
            repeated.SameExpression(prefix)
            :
            IsLiteral(width) && IsLiteral(prefix) && prefix.Item(1).Concrete is { } literal &&
            width.Item(1).MatchesConstant(PineLanguage.BuiltinFunction.length(literal));
    }

    private static Value ApplyFusion(Fusion fusion, Builtin function, Value first, Value second) =>
        fusion switch
        {
            Fusion.Binary => ApplyBinary(function, first, second),
            Fusion.HeadSkip => Slice(Builtin.Head, first, second),

            Fusion.GreaterThan or Fusion.GreaterThanOrEqual =>
            first.AsInteger() is { } lower && second.AsInteger() is { } upper
            ?
            Value.CreateBool(fusion is Fusion.GreaterThan ? upper > lower : upper >= lower)
            :
            Value.EmptyList,

            Fusion.LengthLeft => Value.CreateBool(Value.AreEqual(Value.CreateInteger(first.GetLength()), second)),
            Fusion.LengthRight => Value.CreateBool(Value.AreEqual(Value.CreateInteger(second.GetLength()), first)),
            Fusion.DynamicPrefix => StartsWith(second, first),

            _ =>
            throw new InvalidOperationException("Unknown fusion.")
        };

    private static Value StartsWith(Value source, Value prefix) =>
        Value.CreateBool(
            prefix.EvaluatedOrNull is { } literal
            ?
            source.SliceSkipVarEqualConst(0, literal)
            :
            Value.AreEqual(Value.Take(prefix.GetLength(), source), prefix));

    private static Value Slice(Builtin operation, Value count, Value source)
    {
        if (count.AsInteger() is not { } integer)
            return Value.EmptyList;

        var index = int.CreateSaturating(integer);

        if (operation is Builtin.Take)
            return Value.Take(Math.Max(0, index), source);

        return operation is Builtin.Head ? source.GetElementAt(index) : Value.Skip(index, source);
    }

    private static Value ApplyBinary(Builtin function, Value left, Value right) =>
        function switch
        {
            Builtin.Equal => Value.CreateBool(Value.AreEqual(left, right)),
            Builtin.Length => Value.CreateInteger(2),
            Builtin.Head => left,
            Builtin.Skip or Builtin.Take => Slice(function, left, right),
            Builtin.Concat => Value.ConcatBinary(left, right),
            Builtin.Reverse => Value.CreateList2(right, left),
            Builtin.IntAdd => Value.CreateIntegerOrEmpty(left.AsInteger() + right.AsInteger()),
            Builtin.IntMul => Value.CreateIntegerOrEmpty(left.AsInteger() * right.AsInteger()),
            Builtin.BitAnd => Value.Create(BuiltinFunctionSpecialized.bit_and(left.Evaluate(), right.Evaluate())),
            Builtin.BitOr => Value.Create(BuiltinFunctionSpecialized.bit_or(left.Evaluate(), right.Evaluate())),
            Builtin.BitXor => Value.Create(BuiltinFunctionSpecialized.bit_xor(left.Evaluate(), right.Evaluate())),
            Builtin.BitNot => Value.EmptyList,

            Builtin.BitShiftLeft =>
            left.AsInteger() is { } l
            ?
            Value.Create(BuiltinFunctionSpecialized.bit_shift_left(l, right.Evaluate()))
            :
            Value.EmptyList,

            Builtin.BitShiftRight =>
            left.AsInteger() is { } r
            ?
            Value.Create(BuiltinFunctionSpecialized.bit_shift_right(r, right.Evaluate()))
            :
            Value.EmptyList,

            _ =>
            throw new InvalidOperationException("Unknown binary builtin.")
        };
}

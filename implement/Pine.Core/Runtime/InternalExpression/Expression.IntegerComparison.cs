using Pine.Core.Encodings;
using Pine.Core.PineLanguage;
using System;

using Canonical = Pine.Core.PineLanguage.Expression;

namespace Pine.Core.Runtime.InternalExpression;

public abstract partial record Expression
{
    /// <summary>Tests the sign of left minus right, subtracting one more for a strict comparison.</summary>
    public sealed record IntegerComparison : Expression
    {
        internal static readonly PineValue MinusOne = IntegerEncoding.EncodeSignedInteger(-1);

        /// <summary>The upper operand, evaluated second in the canonical sum.</summary>
        public Expression Left { get; }

        /// <summary>The lower operand, evaluated first in the canonical product.</summary>
        public Expression Right { get; }

        /// <summary>True for greater than, false for greater than or equal.</summary>
        public bool Strict { get; }

        /// <summary>Retains only the two operands and the choice of comparison.</summary>
        public IntegerComparison(Expression left, Expression right, bool strict)
            : base(HashCode.Combine(typeof(IntegerComparison), left, right, strict), Measure(left, right, strict))
        {
            Left = left;
            Right = right;
            Strict = strict;
        }

        private static Statistics Measure(Expression left, Expression right, bool strict) =>
            Statistics.Binary(left, right, subexpressions: strict ? 8 : 7, builtins: 3) with
            { Depth = Math.Max(left.MaxDepth + 3, right.MaxDepth + 5) };

        /// <summary>Build the canonical comparison without converting the two argument trees.</summary>
        public static Canonical CallWith(Canonical left, Canonical right, bool strict) =>
            Expand<Canonical>(
                left,
                right,
                strict,
                Canonical.LitralInst(MinusOne),
                static (function, input) => Canonical.BuiltinInst(BuiltinFunctions.ToName(function), input),
                static items => Canonical.ListInst(items));

        // Shared by public syntax, compact value encoding and the binary constructor programs.
        internal static T Expand<T>(
            T left,
            T right,
            bool strict,
            T minusOne,
            Func<BuiltinFunction, T, T> call,
            Func<T[], T> list)
        {
            var product = call(BuiltinFunction.IntMul, list([right, minusOne]));
            var terms = list(strict ? [product, left, minusOne] : [product, left]);
            return call(BuiltinFunction.Head, call(BuiltinFunction.IntAdd, terms));
        }

        internal static (Expression Left, Expression Right, bool Strict)? MatchHeadInput(Expression input)
        {
            if (TryGetBuiltinInput(input, BuiltinFunction.IntAdd) is { IsList: true, Length: 2 or 3 } terms &&
                TryGetBuiltinInput(terms[0], BuiltinFunction.IntMul) is { IsList: true, Length: 2 } factors &&
                factors[1] is Literal factor && factor.Value.Equals(MinusOne) &&
                (terms.Length is 2 || terms[2] is Literal offset && offset.Value.Equals(MinusOne)))
            {
                return (terms[1], factors[0], terms.Length is 3);
            }

            return null;
        }

        internal IntegerComparison Update(Expression left, Expression right) =>
            ReferenceEquals(left, Left) && ReferenceEquals(right, Right)
            ?
            this
            :
            new IntegerComparison(left, right, Strict);

        /// <inheritdoc/>
        public override int GetHashCode() => base.GetHashCode();
    }

    /// <summary>Models int_greater_than using the canonical sign of left - right - 1.</summary>
    public static IntegerComparison IntGreaterThan(Expression left, Expression right) =>
        new(left, right, strict: true);

    /// <summary>Models int_greater_than_or_equal using the canonical sign of left - right.</summary>
    public static IntegerComparison IntGreaterThanOrEqual(Expression left, Expression right) =>
        new(left, right, strict: false);
}

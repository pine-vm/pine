using Canonical = Pine.Core.PineLanguage.Expression;

namespace Pine.Core.Runtime.InternalExpression;

public abstract partial record Expression
{
    /// <summary>
    /// Tests a list or blob prefix. Keep the ordinary equality tree available to visitors,
    /// including the slice optimizations for a sequence that starts with a skip.
    /// </summary>
    public sealed record PrefixCheck : BuiltinBinary
    {
        /// <summary>The sequence being tested.</summary>
        public Expression Sequence => ((BuiltinBinary)Left).Right;

        /// <summary>The expected prefix, of the same kind as the sequence on a match.</summary>
        public Expression Prefix => Right;

        internal bool HasLiteralWidth => ((BuiltinBinary)Left).Left is Literal;

        private PrefixCheck(BuiltinBinary take, Expression prefix)
            : base(BuiltinFunction.Equal, take, prefix) { }

        internal static PrefixCheck Create(Expression sequence, Expression prefix, bool foldWidth)
        {
            Expression width =
                foldWidth && prefix is Literal literal
                ?
                new Literal(PineLanguage.BuiltinFunction.length(literal.Value))
                :
                BuiltinInst(BuiltinFunction.Length, prefix);

            return new(new BuiltinBinary(BuiltinFunction.Take, width, sequence), prefix);
        }

        internal static PrefixCheck? Recognize(Expression left, Expression right)
        {
            if (left is not BuiltinBinary { Function: BuiltinFunction.Take } take)
                return null;

            if (TryGetBuiltinInput(take.Left, BuiltinFunction.Length) is { } length && length.ToExpression() == right ||
                take.Left is Literal width && right is Literal prefix &&
                width.Value == PineLanguage.BuiltinFunction.length(prefix.Value))
            {
                return new(take, right);
            }

            return null;
        }

        /// <summary>Builds the ordinary Pine expression directly for a frontend emitting canonical syntax.</summary>
        public static Canonical.Builtin CallWith(Canonical sequence, Canonical prefix)
        {
            Canonical width =
                prefix is Canonical.Litral literal
                ?
                Canonical.LitralInst(PineLanguage.BuiltinFunction.length(literal.Value))
                :
                Canonical.BuiltinInst("length", prefix);

            var take = Canonical.BuiltinInst("take", Canonical.ListInst([width, sequence]));
            return Canonical.BuiltinInst("equal", Canonical.ListInst([take, prefix]));
        }

        /// <inheritdoc/>
        public override int GetHashCode() => base.GetHashCode();
    }

    /// <summary>Checks whether a sequence starts with a prefix, folding a literal prefix's length.</summary>
    public static PrefixCheck StartsWith(Expression sequence, Expression prefix) =>
        PrefixCheck.Create(sequence, prefix, foldWidth: true);
}

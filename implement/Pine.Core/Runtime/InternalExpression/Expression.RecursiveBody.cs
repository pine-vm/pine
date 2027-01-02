using Pine.Core.Encodings;
using Pine.Core.PineLanguage;

using Canonical = Pine.Core.PineLanguage.Expression;

namespace Pine.Core.Runtime.InternalExpression;

public abstract partial record Expression
{
    /// <summary>
    /// Shared conditional trees. Ordinary visitors, substitution and execution see the real
    /// Pine branches, including the indirect call through slot zero. Only a call with the
    /// correct self argument can be replaced by a loop.
    /// </summary>
    public abstract record RecursiveBody : Conditional
    {
        /// <summary>The ordinary Pine program, also passed in environment[0].</summary>
        public PineValue.ListValue Encoded { get; }

        private protected RecursiveBody(Conditional expansion)
            : base(expansion.Condition, expansion.FalseBranch, expansion.TrueBranch) =>
            Encoded = ExpressionValueEncoding.EncodeExpressionAsValue(expansion);

        internal static RecursiveBody? Recognize(PineValue value) =>
            value == EqualAnyBody.Instance.Encoded
            ?
            EqualAnyBody.Instance
            :
            value == ListMapFindBody.Instance.Encoded
            ?
            ListMapFindBody.Instance
            :
            value == ScanSliceBody.While.Encoded
            ?
            ScanSliceBody.While
            :
            value == ScanSliceBody.Until.Encoded
            ?
            ScanSliceBody.Until
            :
            null;

        internal static RecursiveBody? Recognize(Expression condition, Expression whenFalse, Expression whenTrue)
        {
            bool Matches(RecursiveBody body) =>
                condition == body.Condition && whenFalse == body.FalseBranch && whenTrue == body.TrueBranch;

            return
                Matches(EqualAnyBody.Instance)
                ?
                EqualAnyBody.Instance
                :
                Matches(ListMapFindBody.Instance)
                ?
                ListMapFindBody.Instance
                :
                Matches(ScanSliceBody.While)
                ?
                ScanSliceBody.While
                :
                Matches(ScanSliceBody.Until)
                ?
                ScanSliceBody.Until
                :
                null;
        }

        private protected static readonly Expression Self = new Builtin(BuiltinFunction.Head, EnvironmentInstance);

        private protected static Expression Arg(int index) => new HeadSkip(index, EnvironmentInstance);

        private protected static readonly Literal Yes = new(PineKernelValues.TrueValue);

        private protected static readonly Literal No = new(PineKernelValues.FalseValue);

        private protected static readonly Literal Zero = new(IntegerEncoding.EncodeSignedInteger(0));

        private protected static readonly Literal One = new(IntegerEncoding.EncodeSignedInteger(1));

        private protected static Expression IsEmpty(Expression sequence) => new Length_Equal_Binary(sequence, Zero);

        // Shared by membership and the scan's prefix search. For a blob, head yields a one-byte blob.
        private protected static Conditional Search(Expression item, Expression items, Expression test) =>
            new(
                IsEmpty(items),
                falseBranch:
                new Conditional(
                    test,
                    falseBranch:
                    new Eval(
                        Self,
                        ListInst([Self, item, new BuiltinBinary(BuiltinFunction.Skip, One, items)])),
                    trueBranch: Yes),
                trueBranch: No);
    }

    /// <summary>Searches list items or individual bytes. Environment is [self, item, sequence].</summary>
    public sealed record EqualAnyBody : RecursiveBody
    {
        /// <summary>The unique canonical membership body.</summary>
        public static EqualAnyBody Instance { get; } = new(Arg(1), Arg(2));

        private EqualAnyBody(Expression item, Expression items)
            : base(Search(item, items, new BuiltinBinary(BuiltinFunction.Equal, item, new Builtin(BuiltinFunction.Head, items))))
        {
        }

        /// <summary>Builds a portable call with its self argument bound.</summary>
        public Canonical.Eval CallWith(Canonical item, Canonical sequence)
        {
            var self = Canonical.LitralInst(Encoded);
            return new(self, Canonical.ListInst([self, item, sequence]));
        }

        /// <inheritdoc/>
        public override string ToString() => nameof(EqualAnyBody);
    }

    /// <summary>
    /// Search [self, list, callback] for the first nonempty callback result, returning [] on exhaustion.
    /// The callback receives each item as its environment. Both empty lists and empty blobs mean continue.
    /// </summary>
    public sealed record ListMapFindBody : RecursiveBody
    {
        private static readonly Literal s_empty = new(PineValue.EmptyList);

        /// <summary>The shared, portable search body.</summary>
        public static ListMapFindBody Instance { get; } = new(Arg(1), Arg(2));

        private ListMapFindBody(Expression items, Expression callback)
            : base(
                new Conditional(
                    IsEmpty(items),
                    falseBranch:
                    new Conditional(
                        PrefixCheck.Create(items, s_empty, foldWidth: true),
                        falseBranch: s_empty,
                        trueBranch: Step(items, callback)),
                    trueBranch: s_empty))
        {
        }

        // Bind the result once, even for an opaque or expensive callback.
        private static Eval Step(Expression items, Expression callback)
        {
            var result = Arg(3);

            var after =
                new Conditional(
                    IsEmpty(result),
                    falseBranch: result,
                    trueBranch: new Eval(Self, ListInst([Self, Arg(1), Arg(2)])));

            return
                new Eval(
                    new Literal(ExpressionValueEncoding.EncodeExpressionAsValue(after)),
                    ListInst(
                        [
                        Self, new BuiltinBinary(BuiltinFunction.Skip, One, items), callback,
                        new Eval(callback, new Builtin(BuiltinFunction.Head, items))
                        ]));
        }

        /// <summary>Builds an ordinary Pine call, binding the self argument to this exact body.</summary>
        public Canonical.Eval CallWith(Canonical sequence, Canonical callback)
        {
            var self = Canonical.LitralInst(Encoded);
            return new(self, Canonical.ListInst([self, sequence, callback]));
        }

        /// <inheritdoc/>
        public override string ToString() => nameof(ListMapFindBody);
    }

    /// <summary>Scans prefixes. Environment is [self, sequence, offset, step, keys].</summary>
    public sealed record ScanSliceBody : RecursiveBody
    {
        private static readonly Expression s_sequence = Arg(1);

        private static readonly Expression s_offset = Arg(2);

        private static readonly Expression s_step = Arg(3);

        private static readonly Expression s_keys = Arg(4);

        private static readonly Expression s_remaining = new BuiltinBinary(BuiltinFunction.Skip, s_offset, s_sequence);

        private static readonly Expression s_matches = MatchPrefixes();

        private static readonly Expression s_advance =
            new Eval(
                Self,
                ListInst(
                    [
                    Self,
                    s_sequence,
                    new BuiltinBinary(BuiltinFunction.IntAdd, s_offset, s_step),
                    s_step,
                    s_keys
                    ]));

        /// <summary>Advances on a match.</summary>
        public static ScanSliceBody While { get; } = new(whenFalse: s_offset, whenTrue: s_advance);

        /// <summary>Advances on a miss.</summary>
        public static ScanSliceBody Until { get; } = new(whenFalse: s_advance, whenTrue: s_offset);

        private ScanSliceBody(Expression whenFalse, Expression whenTrue)
            : base(new Conditional(
                IsEmpty(s_remaining),
                falseBranch: new Conditional(s_matches, whenFalse, whenTrue),
                trueBranch: s_offset))
        {
        }

        private static Eval MatchPrefixes()
        {
            // In the helper's environment, slot one is the remaining sequence and slot two the keys.
            var remaining = Arg(1);
            var keys = Arg(2);
            var key = new Builtin(BuiltinFunction.Head, keys);
            var helper = Search(remaining, keys, StartsWith(remaining, key));
            var code = new Literal(ExpressionValueEncoding.EncodeExpressionAsValue(helper));
            return new Eval(code, ListInst([code, s_remaining, s_keys]));
        }

        /// <summary>Builds a portable call. Keys and step can both be computed expressions.</summary>
        public Canonical.Eval CallWith(Canonical sequence, Canonical offset, Canonical step, Canonical keys)
        {
            var self = Canonical.LitralInst(Encoded);
            return new(self, Canonical.ListInst([self, sequence, offset, step, keys]));
        }

        /// <inheritdoc/>
        public override string ToString() => this == While ? "ScanSliceBody.While" : "ScanSliceBody.Until";
    }
}

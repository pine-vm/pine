using Pine.Core.Addressing;
using Pine.Core.Encodings;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Frozen;
using System.Collections.Generic;
using System.Linq;

using Canonical = Pine.Core.PineLanguage.Expression;

namespace Pine.Core.Runtime.InternalExpression;

public static partial class ExpressionBinary
{
    private enum Constructor
    {
        Literal,
        List,
        Eval,
        Builtin,
        Conditional,
        Environment,
        Label,
        BuiltinBinary,
        Length_Equal_Binary,
        HeadSkip,
        Switch,
        ConditionalChain,
        IntGreaterThan,
        IntGreaterThanOrEqual,
        EqualAnyBody,
        ScanSliceWhileBody,
        ScanSliceUntilBody,
        PrefixCheck,
        PrefixCheckLiteral,
        ListMapFindBody
    }

    private static class ConstructorExpressions
    {
        internal static readonly IReadOnlyDictionary<string, PineValue> Values =
            BuildValues();

        private static IReadOnlyDictionary<string, PineValue> BuildValues()
        {
            var values = new Dictionary<string, PineValue>(StringComparer.Ordinal);

            foreach (var kind in Enum.GetValues<Constructor>())
            {
                var value = ExpressionEncoding.EncodeExpressionAsValue(BuildConstructor(kind));
                var hash = PineValueHashTree.ComputeHash(value);

                if (!hash.Span.SequenceEqual(ConstructorHash(kind)))
                {
                    throw new InvalidOperationException(
                        "Internal constructor hash needs regeneration: " + kind + " " +
                        Convert.ToHexStringLower(hash.Span));
                }

                values.Add(kind.ToString(), value);
            }

            return values.ToFrozenDictionary(StringComparer.Ordinal);
        }
    }

    private static readonly byte[] s_constructorHashes =
        Convert.FromHexString(
            "1bc49725adcb42160f215ba8be507f9222e084984e9e067e09822a4aad2185a5" +
            "ae7fdffadc2c7288c849f9059ca9e7b0f309105ecf92f13f04b59642d0cc7b57" +
            "36f1ad73ee3902f179cb64831866c61c2fa9728eea7ba2dd929609c5d4c8bd5f" +
            "aa9505faca5a7520b86b208bd79f0efca528c56790ec9b19d626153811a17afc" +
            "5235ffe6f91469b33205b41944b1a6f8c28a5eeb99e0039087e1d25c4fbab361" +
            "8de96843187da81f001af05d563609093b806eb0fdc59d633312d046b61cb296" +
            "1448655241228ac4f2cc635eeb89a3857a9b881c8ca9fbe917c6ed060870cab9" +
            "642db6acdd953bad3f1a5ee1ea76f9db9d1588cf35b939c7754706703948079e" +
            "7577b17aa5ba759567b72843ac379167a409a9e2115ea47421fab31ad147a479" +
            "b9937055783274d3a36bf45b4cf2a56c3be282325678742baf38769ef1d22f09" +
            "470ad261d51114ed33e148f61e53a4327482035834df118d85ee761ce2b9472f" +
            "c750b95a6b0d23d09598492f34da8c0bbc0b8c9c8c129d84430c0dc32b79cf75" +
            "173ca34293e672cac3e5d55e3157fb87d8dc35f1d7547847b1e8af3eb7b0815f" +
            "75a5c9683ce1ae114103828028dd20c1d9665f5babaa8af2372d2f3e4bbf9300" +
            "63c3a836e955eac6dffb7aa4682407c992b07c60443654c31722ea822bf2f27e" +
            "2947e79c458c0d1b935a9be913775facfeed8acd71b8ece49a4949c47f87e413" +
            "91ea5b18a05fc2719bf4489dc7919a0ef7acfc2dec6f3ccf0f569d5af3f2de7d" +
            "3eabf2fb9158d61d0a7630d9b014242ec01bcf76bcf480b2a254a5fe0b3029d6" +
            "02fb6941d51ab712e686a5dd157ed6ef753772356a4e7e66853691b7b39a4230" +
            "09a57e983d7b10c0093c6ab5e3c46d448c4949ffe76738d11170203faedb8377");

    private static ReadOnlySpan<byte> ConstructorHash(Constructor constructor) =>
        s_constructorHashes.AsSpan((int)constructor * 32, 32);

    /// <summary>
    /// Constructor programs for regeneration and independent Pine decoding. Access initializes
    /// canonical programs; ordinary retained decoding/encoding does not need their objects.
    /// </summary>
    public static IReadOnlyDictionary<string, PineValue> GetConstructorExpressions() => ConstructorExpressions.Values;

    /// <summary>Resolves only the constructor programs admitted by this retained-model profile.</summary>
    public static PineValue? ResolveConstructorExpression(ReadOnlyMemory<byte> hash)
    {
        foreach (var kind in Enum.GetValues<Constructor>())
        {
            if (ConstructorHash(kind).SequenceEqual(hash.Span))
                return ConstructorExpressions.Values[kind.ToString()];
        }

        return null;
    }

    private static Canonical Literal(PineValue value) => Canonical.LitralInst(value);

    private static Canonical Number(int value) => Literal(IntegerEncoding.EncodeSignedInteger(value));

    private static Canonical List(params Canonical[] items) => Canonical.ListInst(items);

    private static Canonical Builtin(string name, params Canonical[] items) => Canonical.BuiltinInst(name, List(items));

    private static Canonical At(int index) =>
        At(index, Canonical.EnvironmentInstance);

    private static Canonical At(int index, Canonical list) =>
        Canonical.BuiltinInst("head", Builtin("skip", Number(index), list));

    private static Canonical Tag(string name, params Canonical[] fields) =>
        List([Literal(StringEncoding.ValueFromString(name)), .. fields]);

    private static Canonical Call(string name, Canonical input) =>
        Tag("Builtin", Literal(StringEncoding.ValueFromString(name)), input);

    private static Canonical PrefixConstructor(bool literal)
    {
        var prefix = literal ? Tag("Litral", At(1)) : At(1);
        var count = literal ? Tag("Litral", Canonical.BuiltinInst("length", At(1))) : Call("length", prefix);
        var take = Call("take", Tag("List", count, At(0)));
        return Call("equal", Tag("List", take, prefix));
    }

    private static Canonical BuildConstructor(Constructor constructor) =>
        constructor switch
        {
            Constructor.Literal => Tag("Litral", At(0)),

            Constructor.List =>
            Builtin(
                "concat",
                List(Literal(StringEncoding.ValueFromString("List"))),
                Canonical.EnvironmentInstance),

            Constructor.Eval => Tag("Eval", At(0), At(1)),

            Constructor.Builtin =>
            Tag("Builtin", BuiltinName(At(0)), At(1)),

            Constructor.Conditional => Tag("Conditional", At(0), At(1), At(2)),
            Constructor.ListMapFindBody => Literal(Expression.ListMapFindBody.Instance.Encoded),
            Constructor.EqualAnyBody => Literal(Expression.EqualAnyBody.Instance.Encoded),
            Constructor.ScanSliceWhileBody => Literal(Expression.ScanSliceBody.While.Encoded),
            Constructor.ScanSliceUntilBody => Literal(Expression.ScanSliceBody.Until.Encoded),
            Constructor.Environment => Tag("Environment"),
            Constructor.Label => Tag("Label", At(0), At(1)),

            Constructor.PrefixCheck => PrefixConstructor(literal: false),
            Constructor.PrefixCheckLiteral => PrefixConstructor(literal: true),

            Constructor.BuiltinBinary =>
            Tag("Builtin", BuiltinName(At(0)), Tag("List", At(1), At(2))),

            Constructor.Length_Equal_Binary =>
            Canonical.ConditionalInst(
                Builtin("equal", At(2), Number(1)),
                Call("equal", Tag("List", At(1), Call("length", At(0)))),
                Call("equal", Tag("List", Call("length", At(0)), At(1)))),

            Constructor.IntGreaterThan or Constructor.IntGreaterThanOrEqual =>
            Expression.IntegerComparison.Expand<Canonical>(
                At(0),
                At(1),
                constructor is Constructor.IntGreaterThan,
                Tag("Litral", Number(-1)),
                static (function, input) => Call(BuiltinFunctions.ToName(function), input),
                static items => Tag("List", items)),

            Constructor.HeadSkip => Call("head", Call("skip", Tag("List", Tag("Litral", At(0)), At(1)))),
            Constructor.Switch => SwitchConstructor(),
            Constructor.ConditionalChain => ConditionalChainConstructor(),

            _ =>
            throw new NotImplementedException(
                nameof(BuildConstructor) + " does not handle constructor: " + constructor)
        };

    private static Canonical SwitchConstructor()
    {
        // The worker consumes flat (key, orientation, branch) triples in source order.
        var fields = At(3);
        var selector = At(1);
        var literal = Tag("Litral", At(0, fields));

        var operands =
            Canonical.ConditionalInst(
                Builtin("equal", At(1, fields), Number(1)),
                Tag("List", selector, literal),
                Tag("List", literal, selector));

        var tail = new Canonical.Eval(At(0), List(At(0), selector, At(2), Builtin("skip", Number(3), fields)));

        var worker =
            Canonical.ConditionalInst(
                Builtin("equal", fields, Literal(PineValue.EmptyList)),
                Tag("Conditional", Call("equal", operands), tail, At(2, fields)),
                At(2));

        var encodedWorker = Literal(ExpressionEncoding.EncodeExpressionAsValue(worker));

        return
            new Canonical.Eval(
                encodedWorker,
                List(encodedWorker, At(0), At(1), Builtin("skip", Number(2), Canonical.EnvironmentInstance)));
    }

    private static Canonical BuiltinName(Canonical identifier) =>
        Canonical.BuiltinInst(
            "head",
            Builtin(
                "skip",
                identifier,
                Literal(
                    PineValue.List(
                        [
                            .. Enum.GetValues<BuiltinFunction>().Select(
                                function => StringEncoding.ValueFromString(BuiltinFunctions.ToName(function)))
                        ]))));

    private static Canonical ConditionalChainConstructor()
    {
        var conditions = At(3);
        var whenFalse = At(1);
        var whenTrue = At(2);
        var rest = new Canonical.Eval(At(0), List(At(0), whenFalse, whenTrue, Builtin("skip", Number(1), conditions)));

        var worker =
            Canonical.ConditionalInst(
                Builtin("equal", conditions, Literal(PineValue.EmptyList)),
                Tag("Conditional", At(0, conditions), whenFalse, rest),
                whenTrue);

        var encodedWorker = Literal(ExpressionEncoding.EncodeExpressionAsValue(worker));

        return
            new Canonical.Eval(
                encodedWorker,
                List(encodedWorker, At(0), At(1), Builtin("skip", Number(2), Canonical.EnvironmentInstance)));
    }
}

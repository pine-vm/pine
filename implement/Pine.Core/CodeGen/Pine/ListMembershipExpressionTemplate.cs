using Pine.Core.CodeAnalysis;
using Pine.Core.Encodings;
using Pine.Core.PineLanguage;
using System;

using Kernel = Pine.Core.PineLanguage.BuiltinFunction;
using InternalExpression = Pine.Core.Runtime.InternalExpression.Expression;
using PineExpression = Pine.Core.PineLanguage.Expression;

namespace Pine.Core.CodeGen.Pine;

internal static class ListMembershipExpressionTemplate
{
    private static readonly Lazy<PineValue> s_body = new(() => ExpressionEncoding.EncodeExpressionAsValue(BuildBody()));

    private static readonly Lazy<InternalExpression> s_internalBody =
        new(() => new PineVMParseCache().ParseInternalExpressionWithoutResultAllocation(EncodedBody).Expression!);

    internal static PineValue EncodedBody => s_body.Value;

    internal static bool IsBody(InternalExpression expression) => expression == s_internalBody.Value;

    internal static PineExpression Emit(PineExpression item, PineExpression items)
    {
        var body = PineExpression.LitralInst(EncodedBody);
        return new PineExpression.Eval(body, PineExpression.ListInst([body, item, items]));
    }

    private static PineExpression BuildBody()
    {
        var self = Argument(0);
        var item = Argument(1);
        var items = Argument(2);
        var zero = PineExpression.LitralInst(IntegerEncoding.EncodeSignedInteger(0));
        var one = PineExpression.LitralInst(IntegerEncoding.EncodeSignedInteger(1));
        var no = PineExpression.LitralInst(PineKernelValues.FalseValue);
        var yes = PineExpression.LitralInst(PineKernelValues.TrueValue);

        var recurse =
            new PineExpression.Eval(self, PineExpression.ListInst([self, item, Pair(nameof(Kernel.skip), one, items)]));

        var loop =
            PineExpression.ConditionalInst(
                condition: Pair(nameof(Kernel.equal), items, PineExpression.EmptyList),
                trueBranch: no,
                falseBranch:
                PineExpression.ConditionalInst(
                    condition: Pair(nameof(Kernel.equal), item, PineExpression.BuiltinInst(nameof(Kernel.head), items)),
                    trueBranch: yes,
                    falseBranch: recurse));

        // Only lists contain members; take zero preserves the kind of the sequence.
        return
            PineExpression.ConditionalInst(
                condition: Pair(nameof(Kernel.equal), Pair(nameof(Kernel.take), zero, items), PineExpression.EmptyList),
                trueBranch: loop,
                falseBranch: no);

        static PineExpression Argument(int index) =>
            ExpressionBuilder.BuildExpressionForPathInExpression([index], PineExpression.EnvironmentInstance);

        static PineExpression Pair(string builtin, PineExpression a, PineExpression b) =>
            PineExpression.BuiltinInst(builtin, PineExpression.ListInst([a, b]));
    }
}

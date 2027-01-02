using Pine.Core.CodeGen.Pine;
using Pine.Core.Encodings;
using Pine.Core.PineLanguage;

using PineExpression = Pine.Core.PineLanguage.Expression;

using static Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel.ResolvedExpressionFacts;
using static Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel.ScanLoops;

namespace Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel;

internal sealed partial class ListMapFindPatterns
{
    // Prove the order and contents of the result from the resolved kernel implementation.
    // In particular a loop prepending offsets would give the LAST occurrence to head.
    internal bool StringIndexes(Function function)
    {
        // Also cover a forwarding alias, e.g. String.indices, without following arbitrary call chains.
        if (function.Parameters is [Pattern.VarPattern first, Pattern.VarPattern second] &&
            function.Body is
            Expression.Application
            {
                Function: Expression.ReferenceExpression { Reference: Reference.Function target },
                Arguments: [var key, var text]
            } &&
            IsLocal(key, first.Binding) && IsLocal(text, second.Binding) &&
            _functions.TryGetValue(target.Id, out var forwarded))
        {
            function = forwarded;
        }

        return StartsOffsetCollection(function);
    }

    private bool StartsOffsetCollection(Function function) =>
        function.Parameters is
        [
            Pattern.NamedPattern { Name.DeclName: "String", Arguments: [Pattern.VarPattern needle] } first,
            Pattern.NamedPattern { Arguments: [Pattern.VarPattern source] } second
        ] &&
        first.Name == second.Name &&
        function.Body is
        Expression.Application
        {
            Function: Expression.ReferenceExpression { Reference: Reference.Function helper },
            Arguments: [var zero, var empty, var key, var text]
        } &&
        IsInteger(zero, 0) && IsEmpty(empty) && IsLocal(key, needle.Binding) && IsLocal(text, source.Binding) &&
        _functions.TryGetValue(helper.Id, out var loop) && CollectsOffsets(helper.Id, loop);

    private static bool CollectsOffsets(FunctionId id, Function loop)
    {
        if (loop.Parameters is
            not
            [
                Pattern.VarPattern offset, Pattern.VarPattern found,
                Pattern.VarPattern needle, Pattern.VarPattern source
            ] ||
            loop.Body is
            not Expression.Let
            {
                Bindings: [{ Pattern: Pattern.VarPattern slice, Value: var window }],
                Body: Expression.Conditional end
            } ||
            BuiltinArguments(window, "take") is not [var width, var suffix] ||
            BuiltinInput(width, "length") is not { } key || !IsLocal(key, needle.Binding) ||
            BuiltinArguments(suffix, "skip") is not [var start, var text] || !IsLocal(text, source.Binding) ||
            BuiltinArguments(start, "int_mul") is not [var index, var stride] ||
            !IsLocal(index, offset.Binding) || !IsInteger(stride, 4))
        {
            return false;
        }

        return
            BuiltinArguments(end.Condition, "equal") is [var length, var zero] && IsInteger(zero, 0) &&
            BuiltinInput(length, "length") is { } part && IsLocal(part, slice.Binding) &&
            IsLocal(end.Then, found.Binding) && end.Else is Expression.Conditional compare &&
            BuiltinArguments(compare.Condition, "equal") is [var left, var right] &&
            IsLocal(left, slice.Binding) && IsLocal(right, needle.Binding) &&
            Next(compare.Else) is { } unchanged && IsLocal(unchanged, found.Binding) &&
            Next(compare.Then) is { } appended &&
            BuiltinArguments(appended, "concat") is [var prior, Expression.List { Items: [var item] }] &&
            IsLocal(prior, found.Binding) && IsLocal(item, offset.Binding);

        Expression? Next(Expression call) =>
            call is
            Expression.Application
            {
                Function: Expression.ReferenceExpression { Reference: Reference.Function self },
                Arguments: [var advance, var accumulator, var pattern, var input]
            } &&
            self.Id == id && IsLocal(pattern, needle.Binding) && IsLocal(input, source.Binding) &&
            BuiltinArguments(advance, "int_add") is [var current, var one] &&
            IsLocal(current, offset.Binding) && IsInteger(one, 1)
            ?
            accumulator
            :
            null;
    }
}

internal static class StringIndexSearch
{
    internal static Expression Emit(Expression needle, Expression source, ListMapFindPatterns.Choice output)
    {
        var miss = PineExpression.LitralInst(ElmValueEncoding.TagAsPineValue(output.Miss.DeclName, []));

        PineExpression Hit(PineExpression offset) =>
            PineExpression.ListInst(
                [
                PineExpression.LitralInst(ElmValue.ElmChoiceTypeTagNameAsValue),
                PineExpression.LitralInst(StringEncoding.ValueFromString(output.Hit.DeclName)),
                CanonicalCodePointOffset(offset)
                ]);

        if (StringLiteral(needle) is { } pattern)
        {
            if (pattern.Bytes.IsEmpty)
                return new Expression.Application(Encode(miss), [source]);


            // Bind the offset and length once, including in portable Pine. Exhaustion returns
            // the byte length because both the string encoding and the step use four bytes.
            var chars = At(2);

            var scan =
                SequenceScanExpressionTemplate.Build(
                    chars,
                    Integer(0),
                    PineValue.List([pattern]),
                    step: 4,
                    whileMatching: false);

            var result = PineExpression.ConditionalInst(BuiltinHelpers.IntLessThan(At(0), At(1)), miss, Hit(At(0)));

            var project =
                new PineExpression.Eval(
                    PineExpression.LitralInst(ExpressionEncoding.EncodeExpressionAsValue(result)),
                    PineExpression.ListInst([scan, BuiltinHelpers.ApplyBuiltinLength(chars)]));

            return new Expression.Application(Encode(project), [source]);
        }

        // For a runtime pattern the multi-key template would search a singleton key list
        // at every position. Emit a tail loop over [self, needle, source, byte offset] instead.
        // Like indexesHelper, an empty window ends the search even for an empty needle.
        var key = At(1, 2);
        var offset = At(3);
        var window = Kernel("take", BuiltinHelpers.ApplyBuiltinLength(key), Kernel("skip", offset, At(2, 2)));

        var next =
            new PineExpression.Eval(
                At(0),
                PineExpression.ListInst([At(0), At(1), At(2), Kernel("int_add", offset, Integer(4))]));

        var loop =
            Encode(
                PineExpression.ConditionalInst(
                    Kernel("equal", BuiltinHelpers.ApplyBuiltinLength(window), Integer(0)),
                    falseBranch: PineExpression.ConditionalInst(Kernel("equal", window, key), next, Hit(offset)),
                    trueBranch: miss));

        var zero = new Expression.Literal(IntegerEncoding.EncodeSignedInteger(0));
        return new Expression.Application(loop, [new Expression.List([loop, needle, source, zero])]);
    }

    private static Expression.Literal Encode(PineExpression expression) =>
        new(ExpressionEncoding.EncodeExpressionAsValue(expression));

    private static PineExpression At(params int[] path) =>
        ExpressionBuilder.BuildExpressionForPathInExpression(path, PineExpression.EnvironmentInstance);
}

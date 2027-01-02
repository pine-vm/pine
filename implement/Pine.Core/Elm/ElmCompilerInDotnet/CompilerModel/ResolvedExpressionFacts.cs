using Pine.Core.Encodings;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;

namespace Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel;

internal static class ResolvedExpressionFacts
{
    internal static ValueList<Expression>? NativeArguments(Expression expression, string module, string function) =>
        expression is
        Expression.Application
        {
            Function: Expression.ReferenceExpression { Reference: Reference.Native reference }
        } application && reference.Name.Namespaces is [var name] && name == module &&
        reference.Name.DeclName == function
        ?
        application.Arguments
        :
        null;

    internal static Expression? BuiltinInput(Expression expression, string name) =>
        (NativeArguments(expression, "Pine_builtin", name) ?? NativeArguments(expression, "Pine_kernel", name))
        is [var input]
        ?
        input
        :
        null;

    // Accept a direct primitive or a unary wrapper whose body applies exactly that primitive.
    internal static Expression? BuiltinInput(
        Expression expression, string name, IReadOnlyDictionary<FunctionId, Function> functions)
    {
        if (BuiltinInput(expression, name) is { } input)
            return input;

        if (expression is
            Expression.Application
            {
                Function: Expression.ReferenceExpression { Reference: Reference.Function reference },
                Arguments: [var argument]
            } && functions.TryGetValue(reference.Id, out var wrapper) &&
            wrapper.Parameters is [Pattern.VarPattern parameter] &&
            BuiltinInput(wrapper.Body, name) is { } body && IsLocal(body, parameter.Binding))
        {
            return argument;
        }

        return null;
    }

    internal static ValueList<Expression>? BuiltinArguments(Expression expression, string name) =>
        BuiltinInput(expression, name) is Expression.List list ? list.Items : null;

    internal static (Expression Lower, Expression Upper, bool Strict)? IntegerComparison(Expression expression) =>
        MatchComparison(expression, BuiltinInput, static input => (input as Expression.List)?.Items, IsInteger);

    // The source and resolved trees use different representations for builtin arguments.
    // Match the exact order emitted by IntegerComparison.Expand in both trees.
    internal static (T Lower, T Upper, bool Strict)? MatchComparison<T>(
        T expression,
        Func<T, string, T?> input,
        Func<T, IReadOnlyList<T>?> list,
        Func<T, int, bool> integer)
        where T : class =>
        input(expression, "head") is { } sum &&
        input(sum, "int_add") is { } terms && list(terms) is { Count: 2 or 3 } items &&
        input(items[0], "int_mul") is { } product && list(product) is [var lower, var multiplier] &&
        integer(multiplier, -1) && (items.Count is 2 || integer(items[2], -1))
        ?
        (lower, items[1], items.Count is 3)
        :
        null;

    internal static bool IsLocal(Expression expression, BindingId binding) =>
        expression is Expression.ReferenceExpression { Reference: Reference.Local local } && local.Binding == binding;

    internal static PineValue.BlobValue? StringLiteral(Expression expression) =>
        expression is Expression.Literal { Value: PineValue.ListValue value } &&
        value.Items.Span is [var marker, var tag, PineValue.BlobValue text] &&
        marker == ElmValue.ElmChoiceTypeTagNameAsValue &&
        tag == ElmValue.ElmStringTypeTagNameAsValue
        ?
        text
        :
        null;

    internal static bool IsInteger(Expression expression, int value) =>
        expression is Expression.Literal literal && literal.Value == IntegerEncoding.EncodeSignedInteger(value);

    internal static bool IsBool(Expression expression, bool value) =>
        expression is Expression.Literal literal && literal.Value == BuiltinFunction.ValueFromBool(value) ||
        expression is Expression.ReferenceExpression { Reference: Reference.Native reference } &&
        reference.Name.Namespaces is ["Basics"] && reference.Name.DeclName == (value ? "True" : "False");
}

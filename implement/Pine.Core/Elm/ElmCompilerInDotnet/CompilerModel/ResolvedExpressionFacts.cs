using Pine.Core.Encodings;
using Pine.Core.PineLanguage;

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

    internal static ValueList<Expression>? BuiltinArguments(Expression expression, string name) =>
        BuiltinInput(expression, name) is Expression.List list ? list.Items : null;

    internal static bool IsLocal(Expression expression, BindingId binding) =>
        expression is Expression.ReferenceExpression { Reference: Reference.Local local } && local.Binding == binding;

    internal static bool IsInteger(Expression expression, int value) =>
        expression is Expression.Literal literal && literal.Value == IntegerEncoding.EncodeSignedInteger(value);

    internal static bool IsBool(Expression expression, bool value) =>
        expression is Expression.Literal literal && literal.Value == BuiltinFunction.ValueFromBool(value) ||
        expression is Expression.ReferenceExpression { Reference: Reference.Native reference } &&
        reference.Name.Namespaces is ["Basics"] && reference.Name.DeclName == (value ? "True" : "False");
}

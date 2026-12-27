using Pine.Core.CodeAnalysis;

using static Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel.ResolvedExpressionFacts;

namespace Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel;

/// <summary>
/// Constructor payload annotations can be the only evidence that selected an
/// integer implementation before unpacking. Use the numeric operation shared
/// with the corresponding polymorphic tuple at an erased constructor boundary.
/// An unconstrained Elm number must still work when instantiated as Float.
/// </summary>
internal static class PrivateArithmetic
{
    private static Expression Basics(string name, Expression left, Expression right) =>
        new Expression.Application(
            new Expression.ReferenceExpression(new Reference.Native(DeclQualifiedName.Create(["Basics"], name))),
            [WithoutPayloadType(left), WithoutPayloadType(right)]);

    internal static Expression WithoutPayloadType(Expression expression)
    {
        if (BuiltinArguments(expression, "int_is_sorted_asc") is [var lower, var upper] &&
            BuiltinArguments(lower, "int_add") is [var first, var offset] && IsInteger(offset, 1))
        {
            return Basics("lt", first, upper);
        }

        if (BuiltinArguments(expression, "int_add") is [var left, var right])
        {
            if (BuiltinArguments(right, "int_mul") is [var sign, var operand] && IsInteger(sign, -1))
                return Basics("sub", left, operand);

            return Basics("add", left, right);
        }

        if (BuiltinArguments(expression, "int_mul") is [var a, var b])
            return Basics("mul", a, b);

        if (expression is Expression.Conditional conditional)
            return ExpressionTransform.MapChildren(conditional, WithoutPayloadType);

        return expression;
    }

    // In the other direction, an integer operation consuming components
    // constrains all operands of a chain of same-type number operations.
    internal static Expression PropagateIntegerContext(Expression expression)
    {
        if (BuiltinArguments(expression, "int_add") is [var left, var right])
            return Integer("int_add", left, right);

        if (BuiltinArguments(expression, "int_mul") is [var a, var b])
            return Integer("int_mul", a, b);

        return expression;
    }

    private static Expression Integer(string name, Expression left, Expression right) =>
        new Expression.Application(
            new Expression.ReferenceExpression(new Reference.Native(DeclQualifiedName.Create(["Pine_builtin"], name))),
            [new Expression.List([IntegerOperand(left), IntegerOperand(right)])]);

    private static Expression IntegerOperand(Expression expression)
    {
        if (NativeArguments(expression, "Basics", "add") is [var left, var right])
            return Integer("int_add", left, right);

        if (NativeArguments(expression, "Basics", "mul") is [var a, var b])
            return Integer("int_mul", a, b);

        return PropagateIntegerContext(expression);
    }
}

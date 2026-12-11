using Pine.Core.CodeAnalysis;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;

namespace Pine.Core.Elm.ElmCompilerInDotnet;

internal static class DebugResult
{
    private static readonly Expression.Litral s_ok = Text("DebugOk");

    private static readonly Expression.Litral s_todo = Text("DebugTodo");

    private static readonly Expression s_choice = Expression.LitralInst(ElmValue.ElmChoiceTypeTagNameAsValue);

    private static readonly Expression s_emptyLogs = Expression.LitralInst(PineValue.EmptyList);

    private static readonly Expression.Litral s_label = Text("Label");
    // Tag the calling convention without making the callable an invalid Pine expression.
    private static readonly Expression.Litral s_callable = Text("$elm-debug-callable");

    internal static bool IsTodo(DeclQualifiedName name) => name.Namespaces is ["Debug"] && name.DeclName is "todo";

    internal static Expression Ok(Expression value) => Expression.ListInst([s_choice, s_ok, value, s_emptyLogs]);

    internal static Expression Todo(Expression message) =>
        Expression.ListInst([s_choice, s_todo, message, s_emptyLogs]);

    internal static Expression IsOk(Expression result) => Equal(Item(result, 1), s_ok);

    internal static Expression Payload(Expression result) => Item(result, 2);

    internal static Expression? GetKnownSuccess(Expression result) =>
        result is Expression.List { Items: [var choice, var tag, var payload, var logs] } &&
        choice == s_choice && tag == s_ok && logs == s_emptyLogs
        ?
        payload
        :
        null;

    internal static Expression UnwrapSuccess(Expression result) =>
        WithValue(
            result,
            Expression.ConditionalInst(
                condition: IsOk(Expression.EnvironmentInstance),
                trueBranch: Payload(Expression.EnvironmentInstance),
                falseBranch: Expression.EnvironmentInstance));

    internal static Result<string, PineValue> Observe(PineValue result)
    {
        if (result is not PineValue.ListValue { Items.Length: 4 } list ||
            !list.Items.Span[0].Equals(ElmValue.ElmChoiceTypeTagNameAsValue))
        {
            return "Expected an Elm DebugResult value.";
        }

        var items = list.Items.Span;

        if (items[1].Equals(s_ok.Value))
            return items[2];

        if (items[1].Equals(s_todo.Value))
        {
            return
                ElmValueEncoding.PineValueAsElmValue(items[2], null, null).AndThen(
                    value => value is ElmValue.ElmString message
                    ?
                    $"Debug.todo: \"{message.Value}\""
                    :
                    Result<string, PineValue>.err("Expected an Elm String for DebugTodo."));
        }

        return "Invalid Elm DebugResult tag.";
    }

    internal static Expression Callable(Expression encoded, int arity) =>
        Callable(encoded, Int(arity));

    private static Expression Callable(Expression encoded, Expression remaining) =>
        Expression.ListInst([s_label, Expression.ListInst([s_callable, remaining]), encoded]);

    internal static PineValue? GetCallableBody(PineValue callable)
    {
        if (callable is PineValue.ListValue outer &&
            outer.Items.Span is [var tag, PineValue.ListValue label, var body] &&
            tag.Equals(s_label.Value) &&
            label.Items.Span is [var convention, _] && convention.Equals(s_callable.Value))
        {
            return body;
        }

        return null;
    }

    internal static Expression Apply(Expression function, Expression argument)
    {
        var label = Item(function, 1);
        var remaining = Item(label, 1);
        var applied = new Expression.Eval(Item(function, 2), argument);

        return
            Expression.ConditionalInst(
                condition:
                CoreLibraryModule.CoreBasics.Generic_And(
                    Equal(Item(function, 0), s_label),
                    Equal(Item(label, 0), s_callable)),
                trueBranch:
                Expression.ConditionalInst(
                    condition: Equal(remaining, Int(1)),
                    trueBranch: applied,
                    falseBranch: Ok(Callable(applied, BuiltinHelpers.ApplyBuiltinIntAdd([remaining, Int(-1)])))),
                falseBranch: Ok(new Expression.Eval(function, argument)));
    }

    internal static Expression WithValue(Expression value, Expression body) =>
        new Expression.Eval(Expression.LitralInst(ExpressionEncoding.EncodeExpressionAsValue(body)), value);

    internal static Expression Item(Expression list, int index) =>
        BuiltinHelpers.ApplyBuiltinHead(BuiltinHelpers.ApplyBuiltinSkip(index, list));

    private static Expression Equal(Expression left, Expression right) =>
        BuiltinHelpers.ApplyBuiltinEqualBinary(left, right);

    private static Expression.Litral Text(string text) => Expression.LitralInst(StringEncoding.ValueFromString(text));

    private static Expression Int(int value) => Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(value));
}

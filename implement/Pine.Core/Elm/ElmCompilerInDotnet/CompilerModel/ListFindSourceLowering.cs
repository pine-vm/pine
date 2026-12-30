using Pine.Core.CodeAnalysis;
using Pine.Core.CodeGen.Pine;
using Pine.Core.Elm.Syntax.Abstract;
using Pine.Core.Encodings;
using Pine.Core.PineLanguage;
using System;
using System.Linq;

using Source = Pine.Core.Elm.Syntax.Abstract.Expression;
using SourcePattern = Pine.Core.Elm.Syntax.Abstract.Pattern;
using Type = Pine.Core.Elm.ElmCompilerInDotnet.TypeInference.InferredType;

namespace Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel;

/// <summary>Proves a whole-list traversal at an Elm entry point with a known record layout.</summary>
internal sealed class ListFindSourceLowering(
    Func<DeclQualifiedName, (DeclQualifiedName Name, FunctionStruct Function)?> resolveFunction,
    Func<DeclQualifiedName, int, bool> isConstructor)
{
    internal PineValue? TryBuild(DeclQualifiedName name, FunctionStruct function, Type.RecordType record)
    {
        if (function.Declaration.Arguments is not [SourcePattern.VarPattern key, SourcePattern.VarPattern items] ||
            key.Name == items.Name)
        {
            return null;
        }

        var body = function.Declaration.Expression;
        var reverse = false;
        var includeIndex = false;
        string? field;

        if (Call(body) is { Arguments: [var keyArg, var secondArg, var thirdArg] } call &&
            Local(keyArg, key.Name) &&
            resolveFunction(call.Name) is { } target &&
            target.Function.Declaration.Arguments is
            [SourcePattern.VarPattern helperKey, SourcePattern.VarPattern second, SourcePattern.VarPattern third])
        {
            var forward = Integer(secondArg, 0) && Local(thirdArg, items.Name);
            reverse = Local(secondArg, items.Name) && Offset(thirdArg, item => Length(item, items.Name), -1);

            if (!forward && !reverse)
                return null;

            field =
                MatchLoop(
                    target.Name,
                    target.Function.Declaration.Expression,
                    helperKey.Name,
                    reverse ? second.Name : third.Name,
                    reverse ? third.Name : second.Name,
                    reverse);

            includeIndex = true;
        }
        else
        {
            field = MatchLoop(name, body, key.Name, items.Name, index: null, reverse: false);
        }

        if (field is null)
            return null;

        var fields = record.Fields.OrderBy(field => field.FieldName, StringComparer.Ordinal).ToArray();
        var position = Array.FindIndex(fields, candidate => candidate.FieldName == field);

        if (position < 0 || fields[position].FieldType is not Type.IntType)
            return null;

        var prefix =
            PineValue.List([ElmValue.ElmChoiceTypeTagNameAsValue, StringEncoding.ValueFromString("Just")]);

        var search =
            new ListFindExpressionTemplate.Search(
                checked(2 * position + 2),
                reverse,
                includeIndex,
                prefix,
                ElmValueEncoding.TagAsPineValue("Nothing", []));

        return FunctionValueBuilder.TryBuildCurriedFunctionValueAsTemplate(ListFindExpressionTemplate.Body(search), 2);
    }

    private string? MatchLoop(
        DeclQualifiedName self,
        Source body,
        string key,
        string items,
        string? index,
        bool reverse)
    {
        if (key == items || key == index || items == index)
            return null;

        string item;
        string? tail = null;
        Source candidate;

        if (reverse)
        {
            if (index is null ||
                body is not Source.IfBlock guard || !Negative(guard.Condition, index) || !Nothing(guard.ThenBlock) ||
                guard.ElseBlock is not Source.CaseExpression search || !Drop(search.Expression, index, items) ||
                ConsCase(search) is not { } step ||
                step.Pattern is
                not SourcePattern.UnConsPattern
                { Head: SourcePattern.VarPattern head, Tail: SourcePattern.AllPattern })
            {
                return null;
            }

            item = head.Name;
            candidate = step.Expression;
        }
        else if (body is Source.CaseExpression cons && Local(cons.Expression, items))
        {
            if (ConsCase(cons) is not { } step ||
                step.Pattern is
                not SourcePattern.UnConsPattern
                { Head: SourcePattern.VarPattern head, Tail: SourcePattern.VarPattern rest })
            {
                return null;
            }

            item = head.Name;
            tail = rest.Name;
            candidate = step.Expression;
        }
        else if (index is not null && body is Source.CaseExpression indexed &&
            Call(indexed.Expression) is { Arguments: [var dropped] } headCall &&
            Drop(dropped, index, items) && IsListHead(headCall.Name))
        {
            if (indexed.Cases is not [var first, var second])
                return null;

            if (first.Pattern is SourcePattern.NamedPattern { Arguments.Count: 0 })
                (first, second) = (second, first);

            if (first.Pattern is not SourcePattern.NamedPattern { Arguments: [SourcePattern.VarPattern head] } hit ||
                !Choice(DeclQualifiedName.Create(hit.Name.ModuleName, hit.Name.Name), "Just", 1) ||
                second.Pattern is not SourcePattern.NamedPattern { Arguments.Count: 0 } miss ||
                !Choice(DeclQualifiedName.Create(miss.Name.ModuleName, miss.Name.Name), "Nothing", 0) ||
                !Nothing(second.Expression))
            {
                return null;
            }

            item = head.Name;
            candidate = first.Expression;
        }
        else if (index is not null && body is Source.IfBlock bounds &&
            LessThan(bounds.Condition) is (var current, var length) && Local(current, index) &&
            Length(length, items) && Nothing(bounds.ElseBlock) &&
            bounds.ThenBlock is
            Source.LetExpression
            {
                Declarations: [LetDeclaration.LetFunction { Function.Declaration: { Arguments.Count: 0 } binding }],
                Expression: var match
            } &&
            Builtin(binding.Expression, "head") is { } slice &&
            BinaryBuiltin(slice, "skip") is [var offset, var source] &&
            Local(offset, index) && Local(source, items))
        {
            item = binding.Name;
            candidate = match;
        }
        else
        {
            return null;
        }

        if (item == key || item == items || item == index ||
            tail is not null && (tail == key || tail == items || tail == index || tail == item) ||
            candidate is not Source.IfBlock conditional ||
            Field(conditional.Condition, item, key) is not { } field ||
            JustPayload(conditional.ThenBlock) is not { } payload ||
            !HitPayload(payload, item, index) ||
            Call(conditional.ElseBlock) is not { } recurse ||
            resolveFunction(recurse.Name)?.Name != self)
        {
            return null;
        }

        var remaining = tail ?? items;

        if (index is null)
        {
            return
                recurse.Arguments is [var nextKey, var nextList] && Local(nextKey, key) && Local(nextList, remaining)
                ?
                field
                :
                null;
        }

        var stepMatches =
            recurse.Arguments is [var captured, var secondArgument, var thirdArgument] && Local(captured, key) &&
            Local(reverse ? secondArgument : thirdArgument, remaining) &&
            Offset(reverse ? thirdArgument : secondArgument, operand => Local(operand, index), reverse ? -1 : 1);

        return stepMatches ? field : null;
    }

    private Case? ConsCase(Source.CaseExpression selection)
    {
        if (selection.Cases is not [var head, var empty])
            return null;

        if (head.Pattern is SourcePattern.ListPattern { Elements.Count: 0 })
            (head, empty) = (empty, head);

        return
            head.Pattern is SourcePattern.UnConsPattern &&
            empty.Pattern is SourcePattern.ListPattern { Elements.Count: 0 } or SourcePattern.AllPattern &&
            Nothing(empty.Expression)
            ?
            head
            :
            null;
    }

    private bool IsListHead(DeclQualifiedName name) =>
        resolveFunction(name)?.Function.Declaration is
        {
            Arguments: [SourcePattern.VarPattern items],
            Expression: Source.CaseExpression selection
        } &&
        Local(selection.Expression, items.Name) &&
        ConsCase(selection) is
        {
            Pattern: SourcePattern.UnConsPattern
            {
                Head: SourcePattern.VarPattern first,
                Tail: SourcePattern.VarPattern or SourcePattern.AllPattern
            },
            Expression: var hit
        } &&
        JustPayload(hit) is { } payload && Local(payload, first.Name);

    private bool Drop(Source expression, string index, string items) =>
        Call(expression) is { Arguments: [var count, var source] } call &&
        Local(count, index) && Local(source, items) &&
        resolveFunction(call.Name)?.Function.Declaration is
        {
            Arguments: [SourcePattern.VarPattern countArg, SourcePattern.VarPattern sourceArg],
            Expression: var body
        } &&
        BinaryBuiltin(body, "skip") is [var offset, var sequence] &&
        Local(offset, countArg.Name) && Local(sequence, sourceArg.Name);

    private bool Length(Source expression, string items) =>
        Builtin(expression, "length") is { } input && Local(input, items) ||
        Call(expression) is { Arguments: [var argument] } call && Local(argument, items) &&
        resolveFunction(call.Name)?.Function.Declaration is
        { Arguments: [SourcePattern.VarPattern arg], Expression: var body } &&
        Builtin(body, "length") is { } source && Local(source, arg.Name);

    private static (Source Lower, Source Upper)? LessThan(Source expression)
    {
        if (expression is Source.OperatorApplication { Operator: "<" } op)
            return (op.Left, op.Right);

        return
            ResolvedExpressionFacts.MatchComparison(
                expression,
                Builtin,
                static input => (input as Source.ListExpr)?.Elements,
                Integer) is
            (var lower, var upper, true)
            ?
            (lower, upper)
            :
            null;
    }

    private static bool Negative(Source condition, string index) =>
        LessThan(condition) is (var left, var right) && Local(left, index) && Integer(right, 0) ||
        BinaryBuiltin(condition, "equal") is [var prefix, var sign] &&
        BinaryBuiltin(prefix, "take") is [var width, var value] && Integer(width, 1) && Local(value, index) &&
        BinaryBuiltin(sign, "take") is [var count, var negative] && Integer(count, 1) && Integer(negative, -1);

    private static bool Offset(Source expression, Func<Source, bool> input, int offset) =>
        expression is Source.OperatorApplication op && input(op.Left) &&
        (op.Operator == "+" && Integer(op.Right, offset) || op.Operator == "-" && Integer(op.Right, -offset)) ||
        (BinaryBuiltin(expression, "int_add") ?? Basics(expression, "add")) is [var first, var second] &&
        (input(first) && Integer(second, offset) || Integer(first, offset) && input(second));

    private static string? Field(Source predicate, string item, string key)
    {
        var operands =
            predicate is Source.OperatorApplication { Operator: "==" } equation
            ?
            new[] { equation.Left, equation.Right }
            :
            BinaryBuiltin(predicate, "equal") ?? Basics(predicate, "eq");

        if (operands is not [var left, var right])
            return null;

        if (Local(left, key))
            (left, right) = (right, left);

        return
            Local(right, key) && left is Source.RecordAccess access && Local(access.Record, item)
            ?
            access.FieldName
            :
            null;
    }

    private static bool HitPayload(Source expression, string item, string? index) =>
        index is null
        ?
        Local(expression, item)
        :
        expression is Source.TupledExpression { Elements: [var record, var ordinal] } &&
        Local(record, item) && Local(ordinal, index);

    private bool Nothing(Source expression) =>
        expression is Source.Identifier identifier && Choice(identifier.QualifiedName, "Nothing", 0);

    private Source? JustPayload(Source expression) =>
        Call(expression) is { Arguments: [var payload] } call && Choice(call.Name, "Just", 1) ? payload : null;

    private bool Choice(DeclQualifiedName name, string tag, int arity) =>
        name.DeclName == tag && isConstructor(name, arity);

    private static bool Local(Source expression, string name) =>
        expression is Source.Identifier identifier &&
        identifier.QualifiedName.Namespaces.Count == 0 && identifier.QualifiedName.DeclName == name;

    private static bool Integer(Source expression, int value) =>
        LiteralInteger(expression) == value ||
        BinaryBuiltin(expression, "int_mul") is [var first, var second] &&
        LiteralInteger(first) * LiteralInteger(second) == value;

    private static System.Numerics.BigInteger? LiteralInteger(Source expression) =>
        expression switch
        {
            Source.IntegerLiteral integer => integer.Value,
            Source.Negation { Expression: Source.IntegerLiteral magnitude } => -magnitude.Value,

            _ =>
            null
        };

    private static Source? Builtin(Source expression, string name) =>
        expression is
        Source.Application
        {
            Function: Source.Identifier { QualifiedName.Namespaces: ["Pine_builtin" or "Pine_kernel"] } identifier,
            Arguments: [var input]
        } && identifier.QualifiedName.DeclName == name
        ?
        input
        :
        null;

    private static Source[]? BinaryBuiltin(Source expression, string name) =>
        Builtin(expression, name) is Source.ListExpr { Elements: [var first, var second] } ? [first, second] : null;

    private static Source[]? Basics(Source expression, string name) =>
        Call(expression) is { Name.Namespaces: ["Basics"], Arguments: [var left, var right] } call &&
        call.Name.DeclName == name
        ?
        [left, right]
        :
        null;

    private static (DeclQualifiedName Name, System.Collections.Generic.IReadOnlyList<Source> Arguments)? Call(
        Source expression) =>
        expression is Source.Application { Function: Source.Identifier identifier } call &&
        identifier.QualifiedName.Namespaces.Count > 0
        ?
        (identifier.QualifiedName, call.Arguments)
        :
        null;
}

using Pine.Core.CodeAnalysis;
using System.Collections.Generic;

using Declaration = Pine.Core.Elm.Syntax.Abstract.Declaration;

using static Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel.ResolvedExpressionFacts;

namespace Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel;

/// <summary>
/// Prove the producer and consumer independently from resolved bodies. Only the list primitives
/// are intrinsic. Function names, parameter names and constructor spellings play no role.
/// </summary>
internal sealed partial class ListMapFindPatterns
{
    internal sealed record Choice(DeclQualifiedName Hit, DeclQualifiedName Miss);

    // A Boolean filter forwards the item itself. A projecting filter forwards the unary payload.
    internal sealed record Filter(Choice? Projection);

    private sealed record Step(Filter Filter, BindingId Value, Expression Keep, Expression Drop);

    private readonly IReadOnlyDictionary<FunctionId, Function> _functions;

    private readonly Dictionary<DeclQualifiedName, Choice> _choices = [];

    internal ListMapFindPatterns(Program program)
    {
        _functions = program.Functions;

        foreach (var (name, declaration) in program.SourceDeclarations)
        {
            if (declaration is
                not Declaration.ChoiceTypeDeclaration
                { TypeDeclaration.Constructors: [var first, var second] })
            {
                continue;
            }

            var (hit, miss) = first.Arguments.Count == 1 ? (first, second) : (second, first);

            if (hit.Arguments.Count == 1 && miss.Arguments.Count == 0)
            {
                var success = DeclQualifiedName.Create(name.Namespaces, hit.Name);
                _choices.Add(success, new(success, DeclQualifiedName.Create(name.Namespaces, miss.Name)));
            }
        }
    }

    internal Choice? Head(Function function) =>
        function.Parameters is [Pattern.VarPattern items] &&
        ListCase(function.Body, items.Binding) is (var item, _, var cons, var empty) &&
        cons is
        Expression.Application
        {
            Function: Expression.ReferenceExpression { Reference: Reference.Constructor hit },
            Arguments: [var value]
        } &&
        IsLocal(value, item) &&
        empty is Expression.ReferenceExpression { Reference: Reference.Constructor miss } &&
        _choices.TryGetValue(hit.Name, out var choice) && choice.Miss == miss.Name
        ?
        choice
        :
        null;

    internal Filter? Producer(FunctionId id, Function function)
    {
        if (function.Parameters is [Pattern.VarPattern partialCallback] &&
            function.Body is
            Expression.Application
            {
                Function: Expression.ReferenceExpression { Reference: Reference.Function fold }
            } partial && _functions.TryGetValue(fold.Id, out var folder))
        {
            return FoldRight(partial, folder, partialCallback.Binding, items: null);
        }

        if (function.Parameters is not [Pattern.VarPattern callback, Pattern.VarPattern items])
            return null;

        if (ListCase(function.Body, items.Binding) is (var item, Pattern.VarPattern rest, var cons, var empty) &&
            IsEmpty(empty) &&
            ReadStep(cons, callback.Binding, item) is { } step &&
            step.Drop is
            Expression.Application
            {
                Function: Expression.ReferenceExpression { Reference: Reference.Function recursive },
                Arguments: [var nextCallback, var tail]
            } &&
            recursive.Id == id && IsLocal(nextCallback, callback.Binding) && IsLocal(tail, rest.Binding) &&
            ConsTail(step.Keep, step.Value) == step.Drop)
        {
            return step.Filter;
        }

        if (function.Body is
            Expression.Application
            {
                Function: Expression.ReferenceExpression { Reference: Reference.Function target }
            } call && _functions.TryGetValue(target.Id, out var helper))
        {
            return
                Accumulator(call, helper, callback.Binding, items.Binding, captured: false) ??
                FoldRight(call, helper, callback.Binding, items.Binding);
        }

        if (function.Body is
            Expression.Let
            {
                Bindings: [{ Pattern: Pattern.VarPattern local, Value: Expression.Lambda loop }],
                Body: Expression.Application start
            } && IsLocal(start.Function, local.Binding))
        {
            return
                Accumulator(
                    start,
                    new Function(loop.Parameters, loop.Body),
                    callback.Binding,
                    items.Binding,
                    captured: true);
        }

        return null;
    }

    // Check every argument at entry and on both recursive paths. Only the input may advance
    // and only the keep path may prepend to the accumulator. Reversal restores source order.
    private Filter? Accumulator(
        Expression.Application start, Function loop, BindingId callback, BindingId items, bool captured)
    {
        if (start.Arguments.Count != loop.Parameters.Count || loop.Parameters.Count is not (2 or 3))
            return null;

        BindingId? source = null;
        BindingId? mapper = null;
        BindingId? accumulator = null;

        for (var i = 0; i < loop.Parameters.Count; ++i)
        {
            if (loop.Parameters[i] is not Pattern.VarPattern parameter)
                return null;

            var argument = start.Arguments[i];

            if (IsLocal(argument, items) && source is null)
                source = parameter.Binding;

            else if (IsLocal(argument, callback) && mapper is null)
                mapper = parameter.Binding;

            else if (IsEmpty(argument) && accumulator is null)
                accumulator = parameter.Binding;

            else
                return null;
        }

        if (mapper is null && captured)
            mapper = callback;

        if (mapper is null || source is null || accumulator is null ||
            ListCase(loop.Body, source) is not (var item, Pattern.VarPattern rest, var cons, var empty) ||
            Reversed(empty) is not { } result || !IsLocal(result, accumulator) ||
            ReadStep(cons, mapper, item) is not { } step ||
            step.Keep is not Expression.Application keep || step.Drop is not Expression.Application drop ||
            keep.Function != start.Function || drop.Function != start.Function ||
            keep.Arguments.Count != loop.Parameters.Count || drop.Arguments.Count != loop.Parameters.Count)
        {
            return null;
        }

        for (var i = 0; i < loop.Parameters.Count; ++i)
        {
            var binding = ((Pattern.VarPattern)loop.Parameters[i]).Binding;
            var unchanged = drop.Arguments[i];

            if (!IsLocal(unchanged, binding == source ? rest.Binding : binding))
                return null;

            var onHit = keep.Arguments[i];

            if ((binding == accumulator ? ConsTail(onHit, step.Value) : onHit) != unchanged)
                return null;
        }

        return step.Filter;
    }

    // A right fold over the source is the left fold over its reversal. Check the fold
    // implementations too, so an unrelated function with the same signature cannot match.
    private Filter? FoldRight(Expression.Application call, Function fold, BindingId callback, BindingId? items)
    {
        if (call.Arguments.Count != (items is null ? 2 : 3) || !IsEmpty(call.Arguments[1]) ||
            items is not null && !IsLocal(call.Arguments[2], items) ||
            fold.Parameters is not [Pattern.VarPattern combine, Pattern.VarPattern seed, Pattern.VarPattern source] ||
            fold.Body is
            not Expression.Application
            {
                Function: Expression.ReferenceExpression { Reference: Reference.Function left },
                Arguments: [var op, var initial, var reversed]
            } leftCall ||
            !IsLocal(op, combine.Binding) || !IsLocal(initial, seed.Binding) ||
            Reversed(reversed) is not { } list || !IsLocal(list, source.Binding) ||
            !_functions.TryGetValue(left.Id, out var loop) ||
            loop.Parameters is not [Pattern.VarPattern f, Pattern.VarPattern acc, Pattern.VarPattern xs] ||
            ListCase(loop.Body, xs.Binding) is
            not (var x, Pattern.VarPattern tail, Expression.Application next, var done) ||
            !IsLocal(done, acc.Binding) || next.Function != leftCall.Function ||
            next.Arguments is not [var same, Expression.Application step, var rest] ||
            !IsLocal(same, f.Binding) || !IsLocal(rest, tail.Binding) || !IsLocal(step.Function, f.Binding) ||
            step.Arguments is not [var item, var previous] || !IsLocal(item, x) || !IsLocal(previous, acc.Binding))
        {
            return null;
        }

        if (call.Arguments[0] is
            Expression.Lambda
            { Parameters: [Pattern.VarPattern element, Pattern.VarPattern result] } lambda)
        {
            return Reducer(lambda.Body, callback, element.Binding, result.Binding);
        }

        if (call.Arguments[0] is
            Expression.Application
            {
                Function: Expression.ReferenceExpression { Reference: Reference.Function helper },
                Arguments: [var mapper]
            } && IsLocal(mapper, callback) && _functions.TryGetValue(helper.Id, out var reducer) &&
            reducer.Parameters is [Pattern.VarPattern project, Pattern.VarPattern head, Pattern.VarPattern accumulated])
        {
            return Reducer(reducer.Body, project.Binding, head.Binding, accumulated.Binding);
        }

        return null;

        Filter? Reducer(Expression body, BindingId map, BindingId value, BindingId accumulator) =>
            ReadStep(body, map, value) is { } action && IsLocal(action.Drop, accumulator) &&
            ConsTail(action.Keep, action.Value) == action.Drop
            ?
            action.Filter
            :
            null;
    }

    private Step? ReadStep(Expression expression, BindingId callback, BindingId item)
    {
        if (expression is Expression.Conditional test && Applies(test.Condition))
            return new(new Filter(null), item, test.Then, test.Else);

        if (expression is not Expression.Match { Branches: [var first, var second] } match || !Applies(match.Value))
            return null;

        var (keep, drop) =
            first.Pattern is Pattern.NamedPattern { Arguments.Count: 1 } ? (first, second) : (second, first);

        if (keep.Pattern is not Pattern.NamedPattern { Arguments: [Pattern.VarPattern value] } hit ||
            !_choices.TryGetValue(hit.Name, out var choice) ||
            !(drop.Pattern is Pattern.NamedPattern { Arguments.Count: 0 } miss && miss.Name == choice.Miss ||
            drop.Pattern is Pattern.AllPattern && drop == second))
        {
            return null;
        }

        return new(new Filter(choice), value.Binding, keep.Body, drop.Body);

        bool Applies(Expression value) =>
            value is Expression.Application { Arguments: [var argument] } call &&
            IsLocal(call.Function, callback) && IsLocal(argument, item);
    }

    private static (BindingId Item, Pattern Tail, Expression Cons, Expression Empty)? ListCase(
        Expression expression, BindingId input)
    {
        if (expression is not Expression.Match { Branches: [var first, var second] } match ||
            !IsLocal(match.Value, input))
        {
            return null;
        }

        var (cons, empty) = first.Pattern is Pattern.UnConsPattern ? (first, second) : (second, first);

        if (cons.Pattern is
            Pattern.UnConsPattern { Head: Pattern.VarPattern item, Tail: Pattern.VarPattern or Pattern.AllPattern } pair &&
            (empty.Pattern is Pattern.ListPattern { Elements.Count: 0 } ||
            empty.Pattern is Pattern.AllPattern && empty == second))
        {
            return (item.Binding, pair.Tail, cons.Body, empty.Body);
        }

        return null;
    }

    private static bool IsEmpty(Expression expression) =>
        expression is Expression.List { Items.Count: 0 } ||
        expression is Expression.Literal literal && literal.Value == PineLanguage.PineValue.EmptyList;

    private Expression? ConsTail(Expression expression, BindingId value)
    {
        if (Prepend(expression, value) is { } tail)
            return tail;

        if (expression is
            Expression.Application
            {
                Function: Expression.ReferenceExpression { Reference: Reference.Function target },
                Arguments: [var head, var rest]
            } && IsLocal(head, value) && _functions.TryGetValue(target.Id, out var cons) &&
            cons.Parameters is [Pattern.VarPattern element, Pattern.VarPattern items] &&
            Prepend(cons.Body, element.Binding) is { } list && IsLocal(list, items.Binding))
        {
            return rest;
        }

        return null;

        static Expression? Prepend(Expression body, BindingId key) =>
            BuiltinArguments(body, "concat") is [Expression.List { Items: [var item] }, var tail] && IsLocal(item, key)
            ?
            tail
            :
            null;
    }

    private Expression? Reversed(Expression expression) =>
        BuiltinInput(expression, "reverse", _functions);
}

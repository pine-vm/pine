using System.Collections.Generic;
using System.Linq;

namespace Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel;

/// <summary>
/// Inline a choice eliminator when its single callback invocation can be beta
/// reduced, or when a second eliminator consumes the constructors it produces.
/// Inspect original callees only, so recursive calls cannot expand indefinitely.
/// </summary>
internal static class ChoiceInlining
{
    public static Program Apply(Program program)
    {
        var candidates = new Dictionary<FunctionId, Expression.Match>();

        foreach (var (id, function) in program.Functions)
        {
            if (function.Parameters is [Pattern.VarPattern callback, Pattern.VarPattern input] &&
                function.Body is Expression.Match match &&
                ResolvedExpressionFacts.IsLocal(match.Value, input.Binding) &&
                match.Branches.All(
                    branch => branch.Pattern is Pattern.NamedPattern named &&
                        named.Arguments.All(argument => argument is Pattern.VarPattern) && Simple(branch.Body)))
            {
                var references = Compilation.References(match).OfType<Reference.Local>().ToArray();

                if (references.Count(local => local.Binding == callback.Binding) == 1 &&
                    references.Count(local => local.Binding == input.Binding) == 1)
                {
                    candidates.Add(id, match);
                }
            }
        }

        if (candidates.Count == 0)
            return program;

        var functions = program.Functions.ToBuilder();

        foreach (var (owner, function) in program.Functions)
        {
            if (!Compilation.References(function.Body).OfType<Reference.Function>()
                .Any(target => candidates.ContainsKey(target.Id)))
            {
                continue;
            }

            var next = ExpressionTransform.NextTemporary(function);

            BindingId Fresh() => new BindingId.Temporary(owner, next++);

            Expression? Inline(Expression node, bool allowLocal, bool allowMatch = false)
            {
                if (node is
                    not Expression.Application
                    {
                        Function: Expression.ReferenceExpression { Reference: Reference.Function target },
                        Arguments: [var callback, var value]
                    } || !candidates.TryGetValue(target.Id, out var match))
                {
                    return null;
                }

                if (!allowLocal && callback is Expression.ReferenceExpression { Reference: Reference.Local })
                    return null;

                var parameter = ((Pattern.VarPattern)program.Functions[target.Id].Parameters[0]).Binding;
                var branches = new List<Branch>();
                var invoked = false;
                var success = true;

                foreach (var branch in match.Branches)
                {
                    var pattern = (Pattern.NamedPattern)branch.Pattern;
                    var replacements = new Dictionary<BindingId, Expression>();
                    var renamed = FreshPattern(pattern, Fresh, replacements);

                    Expression Rewrite(Expression expression)
                    {
                        if (expression is Expression.Application application &&
                            ResolvedExpressionFacts.IsLocal(application.Function, parameter))
                        {
                            invoked = true;
                            var args = application.Arguments.Select(Rewrite).ToArray();

                            if (allowLocal && callback is Expression.ReferenceExpression { Reference: Reference.Local })
                                return application with { Function = callback, Arguments = new(args) };

                            if (BetaReduce(program, callback, args, allowMatch ? Fresh : null) is { } reduced)
                                return reduced;

                            success = false;
                        }

                        if (expression is Expression.ReferenceExpression { Reference: Reference.Local local } &&
                            replacements.TryGetValue(local.Binding, out var replacement))
                        {
                            return replacement;
                        }

                        return ExpressionTransform.MapChildren(expression, Rewrite);
                    }

                    branches.Add(new(renamed, Rewrite(branch.Body)));
                }

                if (!success || !invoked)
                    return null;

                return new Expression.Match(value, new(branches), match.IsExhaustive);
            }

            // Recognize the eliminator structurally. Its success arm is the identity,
            // and the nullary arm returns the supplied default. Only duplicate a value.
            Expression? FuseWithDefault(Expression node)
            {
                if (node is
                    not Expression.Application
                    {
                        Function: Expression.ReferenceExpression { Reference: Reference.Function target },
                        Arguments: [var fallback, Expression.Application map]
                    } || fallback is not (Expression.Literal or Expression.ReferenceExpression) ||
                    !candidates.TryGetValue(target.Id, out var consumer) ||
                    consumer.Branches is
                    not
                    [
                    { Pattern: Pattern.NamedPattern { Arguments: [Pattern.VarPattern payload] } some } present,
                    { Pattern: Pattern.NamedPattern { Arguments.Count: 0 } none } absent
                    ] ||
                    !ResolvedExpressionFacts.IsLocal(present.Body, payload.Binding) ||
                    program.Functions[target.Id].Parameters[0] is not Pattern.VarPattern defaultParameter ||
                    !ResolvedExpressionFacts.IsLocal(absent.Body, defaultParameter.Binding))
                {
                    return null;
                }

                if (Inline(map, true, allowMatch: true) is not Expression.Match mapped ||
                    mapped.Branches is
                    not
                    [
                    {
                        Body: Expression.Application
                        {
                            Function: Expression.ReferenceExpression { Reference: Reference.Constructor output },
                            Arguments: [var projected]
                        }
                    } success,
                    { Body: Expression.ReferenceExpression { Reference: Reference.Constructor missing } } failure
                    ] ||
                    output.Name != some.Name || missing.Name != none.Name ||
                    Inline(mapped.Value, true, allowMatch: true) is not Expression.Match first ||
                    first.Branches is
                    not
                    [
                    { Pattern: Pattern.NamedPattern { Arguments.Count: 1 } } found,
                    { Body: Expression.ReferenceExpression { Reference: Reference.Constructor empty } } absentInput
                    ] || empty.Name != none.Name || failure.Pattern is not Pattern.NamedPattern missingPattern ||
                    missingPattern.Name != none.Name)
                {
                    return null;
                }

                var inner =
                    mapped with
                    {
                        Value = found.Body,
                        Branches = new([success with { Body = projected }, failure with { Body = fallback }])
                    };

                return
                    first with
                    {
                        Branches = new([found with { Body = inner }, absentInput with { Body = fallback }])
                    };
            }

            Expression Visit(Expression node)
            {
                if (FuseWithDefault(node) is { } pipeline)
                    return pipeline;

                if (node is Expression.Application { Arguments: [_, Expression.Application] } &&
                    Inline(node, true) is Expression.Match outer &&
                    Inline(outer.Value, true) is Expression.Match inner && Fuse(inner, outer) is { } fused)
                {
                    return fused;
                }

                return Inline(node, false) ?? ExpressionTransform.MapChildren(node, Visit);
            }

            functions[owner] = function with { Body = Visit(function.Body) };
        }

        return program with { Functions = functions.ToImmutable() };
    }

    private static bool Simple(Expression node) =>
        node is not (Expression.Match or Expression.Let) && ExpressionTransform.Children(node).All(Simple);

    private static Expression? BetaReduce(
        Program program, Expression callback, Expression[] arguments, System.Func<BindingId>? fresh)
    {
        if (callback is Expression.Application closure)
        {
            arguments = [.. closure.Arguments, .. arguments];
            callback = closure.Function;
        }

        if (callback is
            not Expression.ReferenceExpression { Reference: Reference.Function { Id: FunctionId.Lifted id } } ||
            program.Functions[id] is not { } lambda || lambda.Parameters.Count != arguments.Length)
        {
            return null;
        }

        // Lambda lifting packs multiple captures into the first argument.
        // Substitute the individual bindings only for a matching tuple of values.
        var parameters = lambda.Parameters;

        if (fresh is not null && parameters is [Pattern.TuplePattern captures, ..] &&
            arguments is [Expression.List values, ..] && captures.Elements.Count == values.Items.Count)
        {
            parameters = new(captures.Elements.Concat(parameters.Skip(1)));
            arguments = [.. values.Items, .. arguments.Skip(1)];
        }

        if (arguments.Any(arg => arg is not (Expression.ReferenceExpression or Expression.Literal)))
            return null;

        if (Simple(lambda.Body))
            return Substitute(parameters, arguments, lambda.Body);

        // Moving a case into the caller must also move its pattern bindings.
        if (fresh is null || lambda.Body is not Expression.Match match || !Simple(match.Value))
            return null;

        var branches = new List<Branch>();

        foreach (var branch in match.Branches)
        {
            if (branch.Pattern is not Pattern.NamedPattern pattern || !Simple(branch.Body) ||
                pattern.Arguments.Any(arg => arg is not (Pattern.VarPattern or Pattern.AllPattern)))
            {
                return null;
            }

            var bindings = new Dictionary<BindingId, Expression>();
            var renamed = FreshPattern(pattern, fresh, bindings);
            branches.Add(new(renamed, Replace(branch.Body, bindings)));
        }

        return Substitute(parameters, arguments, match with { Branches = new(branches) });
    }

    private static Pattern.NamedPattern FreshPattern(
        Pattern.NamedPattern pattern,
        System.Func<BindingId> fresh,
        Dictionary<BindingId, Expression> replacements)
    {
        Pattern Rename(Pattern argument)
        {
            if (argument is not Pattern.VarPattern variable)
                return argument;

            var binding = fresh();
            replacements.Add(variable.Binding, new Expression.ReferenceExpression(new Reference.Local(binding)));
            return new Pattern.VarPattern(binding);
        }

        return new Pattern.NamedPattern(pattern.Name, new(pattern.Arguments.Select(Rename)));
    }

    private static Expression? Fuse(Expression.Match inner, Expression.Match outer)
    {
        var branches = new List<Branch>();

        foreach (var branch in inner.Branches)
        {
            if (branch.Body is
                not Expression.Application
                { Function: Expression.ReferenceExpression { Reference: Reference.Constructor constructor } } produced ||
                outer.Branches.FirstOrDefault(
                    item => item.Pattern is Pattern.NamedPattern named &&
                        named.Name == constructor.Name) is not { Pattern: Pattern.NamedPattern pattern } consumer ||
                pattern.Arguments.Count != produced.Arguments.Count ||
                Substitute(pattern.Arguments, produced.Arguments, consumer.Body) is not { } body)
            {
                return null;
            }

            branches.Add(branch with { Body = body });
        }

        return inner with { Branches = new(branches) };
    }

    private static Expression? Substitute(
        ValueList<Pattern> parameters, IReadOnlyList<Expression> arguments, Expression body)
    {
        var replacements = new Dictionary<BindingId, Expression>();

        for (var index = 0; index < parameters.Count; index++)
        {
            if (parameters[index] is not Pattern.VarPattern variable)
                return null;

            if (arguments[index] is not Expression.ReferenceExpression &&
                Compilation.References(body).OfType<Reference.Local>().Count(local => local.Binding == variable.Binding) !=
                1)
            {
                return null;
            }

            replacements.Add(variable.Binding, arguments[index]);
        }

        return Replace(body, replacements);
    }

    private static Expression Replace(Expression body, IReadOnlyDictionary<BindingId, Expression> replacements)
    {
        Expression Rewrite(Expression node) =>
            node is Expression.ReferenceExpression { Reference: Reference.Local local } &&
            replacements.TryGetValue(local.Binding, out var replacement)
            ?
            replacement
            :
            ExpressionTransform.MapChildren(node, Rewrite);

        return Rewrite(body);
    }
}

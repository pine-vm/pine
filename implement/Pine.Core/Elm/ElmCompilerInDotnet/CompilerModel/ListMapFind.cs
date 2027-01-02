using Pine.Core.CodeGen.Pine;
using Pine.Core.Encodings;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;
using System.Linq;

using Choice = Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel.ListMapFindPatterns.Choice;
using Filter = Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel.ListMapFindPatterns.Filter;
using ListMapFindBody = Pine.Core.Runtime.InternalExpression.Expression.ListMapFindBody;
using PineExpression = Pine.Core.PineLanguage.Expression;

namespace Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel;

/// <summary>Fuse direct searches and first-item projections before lifting the callback.</summary>
internal static class ListMapFind
{
    private static readonly PineExpression s_empty = PineExpression.LitralInst(PineValue.EmptyList);

    private static readonly PineExpression s_value = PineExpression.EnvironmentInstance;

    internal static Program Apply(Program program, ElmSyntaxOptimizationConfig.SyntaxOptimizationEnabled options)
    {
        if (!options.EnableListMapFind && !options.EnableStringIndexesHead)
            return program;

        var patterns = new ListMapFindPatterns(program);
        var direct = new Dictionary<FunctionId, Expression>();
        var heads = new Dictionary<FunctionId, Choice>();
        var filters = new Dictionary<FunctionId, Filter>();
        var indexes = new HashSet<FunctionId>();

        foreach (var (id, function) in program.Functions)
        {
            if (options.EnableListMapFind && patterns.DirectSearch(id, function) is { } search)
                direct.Add(id, search);

            if (patterns.Head(function) is { } head)
                heads.Add(id, head);

            if (options.EnableListMapFind && patterns.Producer(id, function) is { } filter)
                filters.Add(id, filter);

            if (options.EnableStringIndexesHead && patterns.StringIndexes(function))
                indexes.Add(id);
        }

        if (direct.Count == 0 && (heads.Count == 0 || filters.Count + indexes.Count == 0))
            return program;

        // A higher-order callback can receive Debug.todo even without referencing it itself.
        // Dropping a later invocation would lose the error and may change the calling convention.
        var candidates = new List<FunctionId>();

        foreach (var (id, function) in program.Functions)
        {
            var usesHead = false;
            var usesProducer = false;

            foreach (var reference in Compilation.References(function.Body))
            {
                if (reference is Reference.Native { Name.Namespaces: ["Debug"], Name.DeclName: "todo" or "log" })
                    return program;

                if (reference is Reference.Function target)
                {
                    usesHead |= heads.ContainsKey(target.Id);
                    usesProducer |= filters.ContainsKey(target.Id) || indexes.Contains(target.Id);
                }
            }

            if (usesHead && usesProducer || direct.ContainsKey(id))
                candidates.Add(id);
        }

        var adapters = new Dictionary<(Choice? Projection, Choice Result), Adapter>();
        var functions = program.Functions.ToBuilder();

        foreach (var id in candidates)
        {
            var function = functions[id];
            var body = direct.GetValueOrDefault(id, function.Body);
            functions[id] = function with { Body = Rewrite(body) };
        }

        return program with { Functions = functions.ToImmutable() };

        Expression Rewrite(Expression node)
        {
            var rewritten = ExpressionTransform.MapChildren(node, Rewrite);

            if (rewritten is
                not Expression.Application
                {
                    Function: Expression.ReferenceExpression { Reference: Reference.Function head },
                    Arguments: [Expression.Application call]
                } || !heads.TryGetValue(head.Id, out var output))
            {
                return rewritten;
            }

            // Operator lowering can leave (filterMap f) xs as two applications.
            if (call is
                { Function: Expression.Application { Arguments: [var first] } partial, Arguments: [var second] })
            {
                call = new Expression.Application(partial.Function, [first, second]);
            }

            if (call is
                not
                {
                    Function: Expression.ReferenceExpression { Reference: Reference.Function target },
                    Arguments: [var firstArgument, var source]
                })
            {
                return rewritten;
            }

            if (indexes.Contains(target.Id))
                return StringIndexSearch.Emit(firstArgument, source, output);

            if (!filters.TryGetValue(target.Id, out var producer))
                return rewritten;

            var key = (producer.Projection, output);

            if (!adapters.TryGetValue(key, out var adapter))
                adapters.Add(key, adapter = new Adapter(producer.Projection, output));

            return adapter.Search(firstArgument, source);
        }
    }

    internal static Expression Search(Expression callback, Expression source, int minimumLength = 1)
    {
        // A short answer means "continue". Bind the result of the user callback exactly
        // once and keep all length requirements in the callback, outside the search body.
        if (minimumLength > 1)
        {
            var transform =
                Encode(
                    PineExpression.ConditionalInst(
                        BuiltinHelpers.IntLessThanOrEqual(
                            PineExpression.LitralInst(IntegerEncoding.EncodeSignedInteger(minimumLength)),
                            BuiltinHelpers.ApplyBuiltinLength(s_value)),
                        s_empty,
                        s_value));

            callback = new Expression.Application(CallbackAdapter(transform), [callback]);
        }

        var self = new Expression.Literal(ListMapFindBody.Instance.Encoded);
        return new Expression.Application(self, [new Expression.List([self, source, callback])]);
    }

    private static Expression.Literal Encode(PineExpression expression) =>
        new(ExpressionEncoding.EncodeExpressionAsValue(expression));

    // Partially apply the adapter once, before traversal.
    private static Expression.Literal CallbackAdapter(Expression.Literal transform) =>
        CallbackAdapter((_, result) => new PineExpression.Eval(PineExpression.LitralInst(transform.Value), result));

    private static Expression.Literal CallbackAdapter(Func<PineExpression, PineExpression, PineExpression> adapt)
    {
        var argument = BuiltinHelpers.BuildPathToParameter(1);
        var result = new PineExpression.Eval(BuiltinHelpers.BuildPathToParameter(0), argument);

        var adapter =
            FunctionValueBuilder.TryBuildCurriedFunctionValueAsTemplate(adapt(argument, result), 2) ??
            throw new InvalidOperationException("Cannot build list search adapter.");

        return new Expression.Literal(adapter);
    }

    // The producer and consumer can use different choice types. Emit the consumer's tag
    // on a hit, keeping even an empty payload distinct from the empty search sentinel.
    private sealed class Adapter(Choice? projection, Choice output)
    {
        private readonly PineValue _hitTag = StringEncoding.ValueFromString(output.Hit.DeclName);

        private readonly Expression.Literal _toChoice =
            Encode(
                PineExpression.ConditionalInst(
                    BuiltinHelpers.ApplyBuiltinEqualBinary(
                        BuiltinHelpers.ApplyBuiltinLength(s_value),
                        PineExpression.LitralInst(IntegerEncoding.EncodeSignedInteger(0))),
                    s_value,
                    PineExpression.LitralInst(ElmValueEncoding.TagAsPineValue(output.Miss.DeclName, []))));

        private Expression.Literal? _toHit;

        private Expression.Literal? _adapter;

        internal Expression Search(Expression callback, Expression source) =>
            new Expression.Application(_toChoice, [ListMapFind.Search(Adapt(callback), source)]);

        private Expression Adapt(Expression callback)
        {
            if (callback is Expression.Lambda { Parameters: [_] } lambda)
            {
                if (projection is not null)
                    return lambda with { Body = AdaptResult(lambda.Body, projection) };

                if (lambda.Parameters[0] is Pattern.VarPattern item)
                {
                    return
                        lambda with
                        {
                            Body =
                            new Expression.Conditional(
                                lambda.Body,
                                Hit(new Expression.ReferenceExpression(new Reference.Local(item.Binding))),
                                new Expression.Literal(PineValue.EmptyList))
                        };
                }
            }

            // Bind a named, partial or dynamically supplied function just once, even for [].
            return new Expression.Application(_adapter ??= BuildAdapter(), [callback]);
        }

        private Expression Hit(Expression payload) =>
            new Expression.List(
                [
                new Expression.Literal(ElmValue.ElmChoiceTypeTagNameAsValue),
                new Expression.Literal(_hitTag),
                payload
                ]);

        private PineExpression Hit(PineExpression payload) =>
            PineExpression.ListInst(
                [
                PineExpression.LitralInst(ElmValue.ElmChoiceTypeTagNameAsValue),
                PineExpression.LitralInst(_hitTag),
                payload
                ]);

        // Known result constructors need no run-time test. For opaque results, bind the
        // mapper's answer once and translate between the producer and consumer tag layouts.
        private Expression AdaptResult(Expression result, Choice input) =>
            result switch
            {
                Expression.ReferenceExpression { Reference: Reference.Constructor absent } when absent.Name == input.Miss =>
                new Expression.Literal(PineValue.EmptyList),

                Expression.Application
                {
                    Function: Expression.ReferenceExpression { Reference: Reference.Constructor present },
                    Arguments: [var payload]
                } when present.Name == input.Hit =>
                Hit(payload),

                Expression.Conditional branch =>
                branch with { Then = AdaptResult(branch.Then, input), Else = AdaptResult(branch.Else, input) },

                Expression.Match match =>
                match with
                {
                    Branches =
                    new(
                        match.Branches.Select(branch => branch with { Body = AdaptResult(branch.Body, input) }))
                },

                Expression.Let let => let with { Body = AdaptResult(let.Body, input) },

                Expression.ReferenceExpression or Expression.Application or Expression.Literal or
                Expression.List or Expression.Lambda or Expression.Record or Expression.RecordAccess or
                Expression.RecordAccessor or Expression.RecordUpdate or Expression.Project or
                Expression.Operator or Expression.PrefixOperator or Expression.Negate or Expression.Shader =>
                new Expression.Application(ToHit(input), [result]),

                _ =>
                throw new NotImplementedException(
                    nameof(AdaptResult) + " does not handle expression variant: " + result.GetType().Name)
            };

        private Expression.Literal ToHit(Choice input) =>
            _toHit ??=
                Encode(
                    PineExpression.ConditionalInst(
                        BuiltinHelpers.ApplyBuiltinEqualBinary(
                            s_value,
                            PineExpression.LitralInst(ElmValueEncoding.TagAsPineValue(input.Miss.DeclName, []))),
                        input == output
                        ?
                        s_value
                        :
                        Hit(BuiltinHelpers.ApplyBuiltinHead(BuiltinHelpers.ApplyBuiltinSkip(2, s_value))),
                        s_empty));

        private Expression.Literal BuildAdapter() =>
            projection is null
            ?
            CallbackAdapter((argument, result) => PineExpression.ConditionalInst(result, s_empty, Hit(argument)))
            :
            CallbackAdapter(ToHit(projection));
    }
}

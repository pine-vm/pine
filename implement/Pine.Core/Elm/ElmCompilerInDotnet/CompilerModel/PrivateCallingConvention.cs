using Pine.Core.CodeAnalysis;
using System;
using System.Collections.Generic;
using System.Linq;

namespace Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel;

/// <summary>
/// Pick at most one private layout per declaration, from its own implementation.
/// Calls that cannot supply that layout (including partial applications) retain
/// the canonical entry point. Only materialize private bodies reached by a call.
/// </summary>
internal sealed class PrivateCallingConvention(Program program)
{
    private readonly Dictionary<FunctionId, Plan> _plans = [];

    private readonly Dictionary<DeclQualifiedName, int> _singleTags =
        program.SourceDeclarations
        .Where(
            entry =>
            entry.Value is Syntax.Abstract.Declaration.ChoiceTypeDeclaration { TypeDeclaration.Constructors.Count: 1 })
        .ToDictionary(
            entry => DeclQualifiedName.Create(entry.Key.Namespaces, Constructor(entry.Value).Name),
            entry => Constructor(entry.Value).Arguments.Count);

    private static Syntax.Abstract.ValueConstructor Constructor(Syntax.Abstract.Declaration declaration) =>
        ((Syntax.Abstract.Declaration.ChoiceTypeDeclaration)declaration).TypeDeclaration.Constructors[0];

    private sealed record Plan(ValueList<Layout> Inputs, Function Implementation, Layout Result);

    // Tuple positions and constructor arguments keep source order. Record slots
    // are in ordinal label order, including when lowering has already assigned offsets.
    private sealed record Layout(
        ValueList<Layout> Parts,
        ValueList<string>? Fields = null,
        DeclQualifiedName? Tag = null)
    {
        public static readonly Layout Scalar = new([]);

        public bool Unpack(Expression value, List<Expression> output)
        {
            if (Parts.Count == 0)
            {
                output.Add(value);
                return true;
            }

            IReadOnlyList<Expression> items;

            if (Fields is not null)
            {
                if (value is not Expression.Record record || record.Fields.Count != Parts.Count)
                    return false;

                var sorted = record.Fields.OrderBy(field => field.Name, StringComparer.Ordinal).ToArray();

                if (Fields.Count > 0 && !sorted.Select(field => field.Name).SequenceEqual(Fields))
                    return false;

                items = sorted.Select(field => field.Value).ToArray();
            }
            else if (Tag is not null)
            {
                if (value is
                    not Expression.Application
                    { Function: Expression.ReferenceExpression { Reference: Reference.Constructor constructor } } call ||
                    constructor.Name != Tag)
                {
                    return false;
                }

                items = call.Arguments;
            }
            else if (value is Expression.List list)
                items = list.Items;

            else
                return false;

            var start = output.Count;

            if (!UnpackItems(Parts, items, output))
                return false;

            if (Tag is not null)
            {
                for (var i = start; i < output.Count; i++)
                    output[i] = PrivateArithmetic.WithoutPayloadType(output[i]);
            }

            return true;
        }

        public static bool UnpackItems(
            ValueList<Layout> layouts, IReadOnlyList<Expression> items, List<Expression> output)
        {
            if (items.Count != layouts.Count)
                return false;

            for (var index = 0; index < layouts.Count; index++)
            {
                if (!layouts[index].Unpack(items[index], output))
                    return false;
            }

            return true;
        }
    }

    public Program Apply()
    {
        foreach (var (id, function) in program.Functions)
        {
            if (function.Parameters.Count > 0)
                _plans.Add(id, Analyze(id, function));
        }

        // A tail transfer must produce the very same slots. Withdraw incompatible
        // result layouts to a fixed point before rewriting any member of a cycle.
        var changed = true;

        while (changed)
        {
            changed = false;

            foreach (var (id, plan) in _plans)
            {
                if (plan.Result != Layout.Scalar &&
                    !Exits(plan.Implementation.Body).All(exit => CanReturn(exit, plan.Result)))
                {
                    _plans[id] = plan with { Result = Layout.Scalar };
                    changed = true;
                }
            }
        }

        var functions = program.Functions.ToBuilder();

        var pending = new Queue<FunctionId.Private>();
        var requested = new HashSet<FunctionId.Private>();

        void Add(FunctionId id, Function function, Layout result)
        {
            var rewritten = RewriteFunction(id, function, result);
            functions[id] = rewritten;

            foreach (var reference in Compilation.References(rewritten.Body).OfType<Reference.Function>())
            {
                if (reference.Id is FunctionId.Private target && requested.Add(target))
                    pending.Enqueue(target);
            }
        }

        foreach (var (id, function) in program.Functions)
            Add(id, function, Layout.Scalar);

        while (pending.TryDequeue(out var id))
        {
            var plan = _plans[id.Original];
            Add(id, plan.Implementation, plan.Result);
        }

        return program with { Functions = functions.ToImmutable() };
    }

    private Plan Analyze(FunctionId id, Function function)
    {
        var body = function.Body;
        var parameters = new List<Pattern>();
        var next = 0;

        Layout Parameter(Pattern pattern)
        {
            if (pattern is Pattern.TuplePattern tuple)
                return new(new(tuple.Elements.Select(Parameter)));

            if (pattern is Pattern.VarPattern variable)
            {
                var receiver = Local(variable.Binding);

                if (body is Expression.Match { Branches: [var branch] } match && match.Value == receiver &&
                    branch.Pattern is Pattern.NamedPattern single && IsSingleTag(single) &&
                    !ExpressionTransform.FreeBindings(branch.Body).Contains(variable.Binding))
                {
                    body = branch.Body;
                    pattern = single;
                }
                else if (ReadLayout(body, receiver) is { } record)
                {
                    var fields = new List<Pattern>();

                    if (ReplaceReads(ref body, receiver, record, fields, new FunctionId.Private(id), ref next))
                    {
                        parameters.AddRange(fields);
                        return record;
                    }
                }
            }

            if (pattern is Pattern.NamedPattern named && IsSingleTag(named))
                return new(new(named.Arguments.Select(Parameter)), Tag: named.Name);

            parameters.Add(pattern);
            return Layout.Scalar;
        }

        var inputs = new ValueList<Layout>(function.Parameters.Select(Parameter));

        var result =
            Exits(body).Select(ResultLayout).FirstOrDefault(layout => layout != Layout.Scalar) ?? Layout.Scalar;

        if (inputs.Any(input => input.Tag is not null))
            body = PrivateArithmetic.WithoutPayloadType(body);

        return new(inputs, new(new(parameters), body), result);
    }

    private bool IsSingleTag(Pattern.NamedPattern named) =>
        named.Arguments.Count > 0 && _singleTags.GetValueOrDefault(named.Name) == named.Arguments.Count;

    private static Expression Local(BindingId id) => new Expression.ReferenceExpression(new Reference.Local(id));

    private static Layout? ReadLayout(Expression body, Expression receiver)
    {
        var names = new SortedSet<string>(StringComparer.Ordinal);
        var indices = new HashSet<int>();

        void Visit(Expression node)
        {
            if (node is Expression.RecordAccess read && read.Value == receiver)
                names.Add(read.FieldName);

            else if (node is Expression.Project project && project.Value == receiver && project.Index % 2 == 0)
                indices.Add(project.Index / 2 - 1);

            else
            {
                foreach (var child in ExpressionTransform.Children(node))
                    Visit(child);
            }
        }

        Visit(body);

        if (indices.Count > 0 && (names.Count > 0 || indices.Min() != 0 || indices.Max() != indices.Count - 1))
            return null;

        var count = names.Count + indices.Count;
        return count == 0 ? null : new(new(Enumerable.Repeat(Layout.Scalar, count)), new(names));
    }

    private static bool ReplaceReads(
        ref Expression body, Expression receiver, Layout layout, List<Pattern> fields, FunctionId owner, ref int next)
    {
        var replacements = new Dictionary<Expression, Expression>();

        for (var i = 0; i < layout.Parts.Count; ++i)
        {
            var binding = new BindingId.Temporary(owner, next++);
            fields.Add(new Pattern.VarPattern(binding));
            replacements[new Expression.Project(receiver, 2 * i + 2)] = Local(binding);

            if (layout.Fields!.Count > 0)
                replacements[new Expression.RecordAccess(receiver, layout.Fields[i])] = Local(binding);
        }

        var escapes = false;

        Expression Rewrite(Expression node)
        {
            if (replacements.TryGetValue(node, out var replacement))
                return replacement;

            if (node == receiver)
                escapes = true;

            return ExpressionTransform.MapChildren(node, Rewrite);
        }

        var rewritten = Rewrite(body);

        if (escapes)
            return false;

        body = rewritten;
        return true;
    }

    private static IEnumerable<Expression> Exits(Expression node)
    {
        if (node is Expression.Conditional conditional)
            return Exits(conditional.Then).Concat(Exits(conditional.Else));

        if (node is Expression.Match match)
            return match.Branches.SelectMany(branch => Exits(branch.Body));

        if (node is Expression.Let let)
            return Exits(let.Body);

        return [node];
    }

    private Layout ResultLayout(Expression exit)
    {
        if (exit is Expression.Record { Fields.Count: > 0 } record)
        {
            return
                new(
                    new(Enumerable.Repeat(Layout.Scalar, record.Fields.Count)),
                    new(record.Fields.Select(field => field.Name).Order(StringComparer.Ordinal)));
        }

        if (exit is
            Expression.Application
            { Function: Expression.ReferenceExpression { Reference: Reference.Constructor constructor } } call &&
            call.Arguments.Count > 0 && _singleTags.GetValueOrDefault(constructor.Name) == call.Arguments.Count)
        {
            return new(new(Enumerable.Repeat(Layout.Scalar, call.Arguments.Count)), Tag: constructor.Name);
        }

        // Lists and tuples share an encoding. Only a matching tuple pattern at
        // the call site authorizes a change to the positional result.
        if (exit is Expression.List list && list.Items.Any(item => item is Expression.List))
            return TupleLayout(list);

        return Layout.Scalar;
    }

    private static Layout TupleLayout(Expression node) =>
        node is Expression.List { Items.Count: 2 or 3 } list
        ?
        new(new(list.Items.Select(TupleLayout)))
        :
        Layout.Scalar;

    private bool CanReturn(Expression exit, Layout result) =>
        result.Unpack(exit, []) ||
        (TryCall(exit, out var id, out var arguments) && _plans[id].Result == result &&
        Layout.UnpackItems(_plans[id].Inputs, arguments, []));

    private bool TryCall(Expression node, out FunctionId id, out ValueList<Expression> arguments)
    {
        if (node is
            Expression.Application
            { Function: Expression.ReferenceExpression { Reference: Reference.Function function } } call &&
            _plans.TryGetValue(function.Id, out var plan) && plan.Inputs.Count == call.Arguments.Count)
        {
            id = function.Id;
            arguments = call.Arguments;
            return true;
        }

        id = null!;
        arguments = null!;
        return false;
    }

    private Expression? PrivateCall(Expression node, Layout result)
    {
        if (!TryCall(node, out var id, out var arguments))
            return null;

        var plan = _plans[id];

        if (plan.Result != result || (result == Layout.Scalar && plan.Inputs.All(input => input == Layout.Scalar)))
            return null;

        var flat = new List<Expression>();

        if (!Layout.UnpackItems(plan.Inputs, arguments, flat))
            return null;

        return
            new Expression.Application(
                new Expression.ReferenceExpression(new Reference.Function(new FunctionId.Private(id))),
                new(flat));
    }

    private Function RewriteFunction(FunctionId owner, Function function, Layout result)
    {
        var next = ExpressionTransform.NextTemporary(function);

        Expression Rewrite(Expression node) => Visit(node, Layout.Scalar);

        Expression Visit(Expression node, Layout returned)
        {
            if (node is Expression.Let let)
            {
                var body = let.Body;
                var bindings = new List<Binding>();

                foreach (var binding in let.Bindings)
                {
                    var pattern = binding.Pattern;
                    var value = Rewrite(binding.Value);

                    if (TryCall(value, out var id, out _) && _plans[id].Result != Layout.Scalar &&
                        PrivateCall(value, _plans[id].Result) is { } call)
                    {
                        var layout = _plans[id].Result;
                        var fields = new List<Pattern>();

                        if ((pattern is Pattern.TuplePattern && FlattenPattern(pattern, layout, fields)) ||
                            (pattern is Pattern.VarPattern variable && let.Bindings.Count == 1 &&
                            layout.Fields is not null &&
                            ReplaceReads(ref body, Local(variable.Binding), layout, fields, owner, ref next)))
                        {
                            pattern = new Pattern.TuplePattern(new(fields));
                            value = call;
                        }
                    }

                    bindings.Add(new(pattern, value));
                }

                if (bindings.Any(
                    binding => binding.Pattern is Pattern.TuplePattern &&
                        binding.Value is
                        Expression.Application
                        { Function: Expression.ReferenceExpression { Reference: Reference.Function } }))
                {
                    body = PrivateArithmetic.PropagateIntegerContext(body);
                }

                return new Expression.Let(new(bindings), Visit(body, returned));
            }

            if (node is Expression.Match match)
            {
                var value = Rewrite(match.Value);

                if (match.Branches is [var branch] && branch.Pattern is Pattern.NamedPattern named &&
                    named.Arguments.All(pattern => pattern is Pattern.VarPattern or Pattern.AllPattern) &&
                    TryCall(value, out var id, out _) && _plans[id].Result.Tag == named.Name &&
                    PrivateCall(value, _plans[id].Result) is { } call)
                {
                    return
                        new Expression.Let(
                            [new(new Pattern.TuplePattern(named.Arguments), call)],
                            Visit(branch.Body, returned));
                }

                return
                    match with
                    {
                        Value = value,
                        Branches =
                        new(
                            match.Branches.Select(branch => branch with { Body = Visit(branch.Body, returned) }))
                    };
            }

            if (node is Expression.Conditional conditional)
            {
                return
                    new Expression.Conditional(
                        Rewrite(conditional.Condition),
                        Visit(conditional.Then, returned),
                        Visit(conditional.Else, returned));
            }

            var mapped = ExpressionTransform.MapChildren(node, Rewrite);

            if (PrivateCall(mapped, returned) is { } application)
                return application;

            if (returned == Layout.Scalar)
                return mapped;

            var items = new List<Expression>();

            if (!returned.Unpack(mapped, items))
                throw new InvalidOperationException("Inconsistent private result layout.");

            return new Expression.List(new(items));
        }

        return function with { Body = Visit(function.Body, result) };
    }

    private static bool FlattenPattern(Pattern pattern, Layout layout, List<Pattern> output)
    {
        if (layout == Layout.Scalar)
        {
            output.Add(pattern);
            return true;
        }

        if (pattern is not Pattern.TuplePattern tuple || layout.Fields is not null || layout.Tag is not null ||
            tuple.Elements.Count != layout.Parts.Count)
        {
            return false;
        }

        for (var i = 0; i < layout.Parts.Count; ++i)
        {
            if (!FlattenPattern(tuple.Elements[i], layout.Parts[i], output))
                return false;
        }

        return true;
    }
}

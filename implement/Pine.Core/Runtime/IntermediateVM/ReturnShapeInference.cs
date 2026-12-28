using Pine.Core.Addressing;
using Pine.Core.CodeAnalysis;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.InternalExpression;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Expression = Pine.Core.Runtime.InternalExpression.Expression;

namespace Pine.Core.Runtime.IntermediateVM;

/// <summary>Bounded, monotone return-shape inference over known Pine callees, including recursive groups.</summary>
internal sealed class ReturnShapeInference(int remainingWork)
{
    private const int MaxComponents = 256;

    private static readonly Shape.Bottom s_bottom = new();

    private static readonly Shape.Dynamic s_dynamic = new();

    private sealed class BudgetExceeded : Exception;

    private void Spend(int count = 1)
    {
        if (count > remainingWork)
            throw new BudgetExceeded();

        remainingWork -= count;
    }

    private abstract record Shape
    {
        public sealed record Bottom : Shape;

        public sealed record Dynamic : Shape;

        public sealed record Constant(PineValue Value) : Shape;

        public sealed record Items(ImmutableArray<Shape> Values) : Shape;

        public sealed record Union(ImmutableArray<Shape> Cases) : Shape;
    }

    public static ReturnValueLayout Infer(
        Expression root,
        PineVMParseCache parseCache,
        Func<Expression, PineValue, Expression, Expression?> prepareCallee,
        ReturnValueTaggingPolicy? taggingPolicy = null,
        int workLimit = 32_768)
    {
        ArgumentOutOfRangeException.ThrowIfNegative(workLimit);

        try
        {
            return
                new ReturnShapeInference(workLimit).InferWithinBudget(root, parseCache, prepareCallee, taggingPolicy);
        }
        catch (BudgetExceeded)
        {
            // Never use an incomplete fixed point as a calling convention.
            return ReturnValueLayout.Canonical;
        }
    }

    private ReturnValueLayout InferWithinBudget(
        Expression root,
        PineVMParseCache parseCache,
        Func<Expression, PineValue, Expression, Expression?> prepareCallee,
        ReturnValueTaggingPolicy? taggingPolicy)
    {
        var results = new Dictionary<Expression, Shape> { [root] = s_bottom };
        Dictionary<Expression.Eval, (Expression? Body, bool Template)>? callees = null;
        var complete = false;

        // A call's prepared body is invariant over the fixed point. Only
        // its inferred return shape can change between iterations.
        (Expression? Body, bool Template) Resolve(Expression.Eval call)
        {
            if (ExpressionReduction.TryEvalIndependent(call.Encoded, parseCache).Value is not { } encoded)
                return default;

            var template = ExpressionTemplatePlan.TryParseTemplate(encoded, parseCache);

            if (template is { EnvironmentCount: > 1 })
                return default;

            var target = parseCache.ParseInternalExpressionWithoutResultAllocation(encoded).Executable;
            return (prepareCallee(target, encoded, call.Environment), template is not null);
        }

        for (var iteration = 0; iteration < 16; iteration++)
        {
            var changed = false;

            foreach (var expression in results.Keys.ToArray())
            {
                var budget = 4096;

                Shape Analyze(Expression item)
                {
                    Spend();

                    if (--budget < 0)
                        return s_dynamic;

                    switch (item)
                    {
                        case Expression.Literal literal:
                            return new Shape.Constant(literal.Value);

                        case Expression.List list:
                            var items = ImmutableArray.CreateBuilder<Shape>(list.Items.Length);
                            var pending = false;

                            foreach (var child in list.Items)
                            {
                                var shape = Analyze(child);
                                pending |= shape is Shape.Bottom;
                                items.Add(shape);
                            }

                            return pending ? s_bottom : new Shape.Items(items.MoveToImmutable());

                        case Expression.Conditional conditional:
                            return Join(Analyze(conditional.FalseBranch), Analyze(conditional.TrueBranch));

                        case Expression.ConditionalChain chain:
                            return Join(Analyze(chain.FalseBranch), Analyze(chain.TrueBranch));

                        case Expression.Switch dispatch:
                            var joined = Analyze(dispatch.Default);

                            for (var i = dispatch.Arms.Count - 1; i >= 0; --i)
                                joined = Join(joined, Analyze(dispatch.Arms[i].Branch));

                            return joined;

                        case Expression.Label label:
                            return Analyze(label.Tagged);

                        case Expression.Eval eval:
                            if (eval.Encoded.EvalCount is 0 && !eval.Encoded.ReferencesEnvironment)
                            {
                                callees ??= [];

                                if (!callees.TryGetValue(eval, out var callee))
                                    callees.Add(eval, callee = Resolve(eval));

                                if (callee.Body is not { } prepared)
                                    return s_dynamic;

                                if (!results.TryGetValue(prepared, out var value))
                                {
                                    if (results.Count >= 128)
                                        return s_dynamic;

                                    value = s_bottom;
                                    results.Add(prepared, value);
                                    changed = true;
                                }

                                // Keep the shared template path for scalar code-valued
                                // arguments. Only an aggregate requires a spread call.
                                return
                                    callee.Template && value is Shape.Constant { Value: not PineValue.ListValue }
                                    ?
                                    s_dynamic
                                    :
                                    value;
                            }

                            return s_dynamic;

                        case Expression.Environment:
                        case Expression.Builtin:
                        case Expression.BuiltinBinary:
                        case Expression.IntegerComparison:
                        case Expression.Length_Equal_Binary:
                        case Expression.HeadSkip:
                            return s_dynamic;

                        case Expression.Call:
                        case Expression.LetFunctions:
                            throw Expression.UnloweredFunctionBindings();

                        default:
                            throw new NotImplementedException(
                                "Infer does not handle expression: " + item.GetType().Name);
                    }
                }

                var inferred = Join(results[expression], Analyze(expression));

                if (ReferenceEquals(expression, root) && inferred is Shape.Dynamic)
                    return ReturnValueLayout.Canonical;

                if (!Same(results[expression], inferred))
                {
                    results[expression] = inferred;
                    changed = true;
                }
            }

            if (!changed)
            {
                complete = true;
                break;
            }
        }

        if (!complete || results[root] is Shape.Bottom or Shape.Dynamic)
            return ReturnValueLayout.Canonical;

        var slots = ImmutableArray.CreateBuilder<ReturnValueLayout.Slot>();

        ReturnValueLayout.Node Build(
            Shape shape,
            ImmutableArray<int> path,
            ImmutableArray<ReturnValueLayout.Guard> guards,
            int depth)
        {
            Spend();

            if (depth > 16)
                return Component([]);

            ReturnValueLayout.Node Component(ImmutableArray<PineValue> values)
            {
                var index = slots.Count;
                slots.Add(new(path, values, guards));
                return new ReturnValueLayout.Node.Component(index, values);
            }

            switch (shape)
            {
                case Shape.Bottom:
                case Shape.Dynamic:
                    return Component([]);

                case Shape.Constant constant:
                    return new ReturnValueLayout.Node.Fixed(constant.Value);

                case Shape.Items items:
                    return
                        new ReturnValueLayout.Node.List(
                            [
                            .. items.Values.Select((item, index) => Build(item, path.Add(index), guards, depth + 1))
                            ]);

                case Shape.Union union:
                    if (union.Cases.All(item => item is Shape.Constant))
                    {
                        return
                            Component(
                                [
                                .. union.Cases.Cast<Shape.Constant>().Select(item => item.Value).OrderBy(
                                    Hash,
                                    StringComparer.Ordinal)
                                ]);
                    }

                    var lists = union.Cases.Select(Expand).OfType<Shape.Items>().ToArray();

                    if (lists.Length != union.Cases.Length)
                        return Component([]);

                    for (var discriminator = 0; discriminator < lists.Min(list => list.Values.Length); discriminator++)
                    {
                        if (!lists.All(list => list.Values[discriminator] is Shape.Constant))
                            continue;

                        var tags = lists.Select(list => ((Shape.Constant)list.Values[discriminator]).Value).ToArray();

                        if (tags.Distinct().Count() != tags.Length)
                            continue;

                        var order =
                            Enumerable.Range(0, tags.Length)
                            .OrderBy(index => Hash(tags[index]), StringComparer.Ordinal).ToArray();

                        var index = slots.Count;
                        var tagValues = order.Select(item => tags[item]).ToImmutableArray();
                        slots.Add(new(path.Add(discriminator), tagValues, guards));

                        var cases =
                            order.Select(
                                item =>
                                Build(
                                    lists[item],
                                    path,
                                    guards.Add(new(path.Add(discriminator), tags[item])),
                                    depth + 1))
                            .ToImmutableArray();

                        return new ReturnValueLayout.Node.Variant(index, tagValues, cases);
                    }

                    return Component([]);

                default:
                    throw new NotImplementedException("Build does not handle shape: " + shape.GetType().Name);
            }
        }

        var recipe = Build(results[root], [], [], 0);

        return
            slots.Count > MaxComponents ? ReturnValueLayout.Canonical : new(recipe, slots.ToImmutable(), taggingPolicy);
    }

    private static string Hash(PineValue value) => Convert.ToHexStringLower(PineValueHashTree.ComputeHash(value).Span);

    private Shape Expand(Shape shape)
    {
        if (shape is not Shape.Constant { Value: PineValue.ListValue list } || list.Items.Length > MaxComponents)
            return shape;

        Spend(list.Items.Length);
        var values = ImmutableArray.CreateBuilder<Shape>(list.Items.Length);

        foreach (var item in list.Items.Span)
            values.Add(new Shape.Constant(item));

        return new Shape.Items(values.MoveToImmutable());
    }

    private Shape Join(Shape left, Shape right, int depth = 0)
    {
        if (Same(left, right) || right is Shape.Bottom)
            return left;

        if (left is Shape.Bottom)
            return right;

        if (depth > 16 || left is Shape.Dynamic || right is Shape.Dynamic)
            return s_dynamic;

        if (left is Shape.Constant && right is Shape.Constant &&
            (left is not Shape.Constant { Value: PineValue.ListValue first } ||
            right is not Shape.Constant { Value: PineValue.ListValue second } ||
            !HasSharedField(first, second)))
        {
            return new Shape.Union([left, right]);
        }

        var expandedLeft = Expand(left);
        var expandedRight = Expand(right);

        if (expandedLeft is Shape.Items a && expandedRight is Shape.Items b && a.Values.Length == b.Values.Length)
        {
            var items = ImmutableArray.CreateBuilder<Shape>(a.Values.Length);

            for (var i = 0; i < a.Values.Length; ++i)
                items.Add(Join(a.Values[i], b.Values[i], depth + 1));

            return new Shape.Items(items.MoveToImmutable());
        }

        var choices = new List<Shape>();

        var structured =
            expandedLeft is Shape.Items || expandedRight is Shape.Items ||
            left is Shape.Union leftUnion && leftUnion.Cases.Any(shape => shape is Shape.Items) ||
            right is Shape.Union rightUnion && rightUnion.Cases.Any(shape => shape is Shape.Items);

        void AddCase(Shape item)
        {
            foreach (var choice in choices)
            {
                if (Same(choice, item))
                    return;
            }

            // Widen the payload, not the entire union, when multiple arms
            // describe the same alternative with different field values.
            if (structured &&
                item is Shape.Items or Shape.Constant { Value: PineValue.ListValue { Items.Length: <= MaxComponents } } &&
                Expand(item) is Shape.Items list)
            {
                var match = MatchingAlternative(choices, list);

                if (match >= 0)
                {
                    choices[match] = Join(choices[match], list, depth + 1);
                    return;
                }

                choices.Add(list);
            }
            else
                choices.Add(item);
        }

        void AddCases(Shape shape)
        {
            if (shape is Shape.Union union)
            {
                foreach (var item in union.Cases)
                    AddCase(item);
            }
            else
                AddCase(shape);
        }

        AddCases(left);
        AddCases(right);

        return choices.Count switch
        {
            1 => choices[0],
            > 32 => s_dynamic,

            _ =>
            new Shape.Union([.. choices])
        };
    }

    private static bool HasSharedField(PineValue.ListValue first, PineValue.ListValue second)
    {
        if (first.Items.Length > MaxComponents || second.Items.Length > MaxComponents)
            return false;

        for (var i = 0; i < Math.Min(first.Items.Length, second.Items.Length); ++i)
        {
            if (first.Items.Span[i].Equals(second.Items.Span[i]))
                return true;
        }

        return false;
    }

    private int MatchingAlternative(List<Shape> choices, Shape.Items list)
    {
        for (var field = 0; field < list.Values.Length; ++field)
        {
            Spend();

            if (list.Values[field] is not Shape.Constant tag)
                continue;

            var match = -1;

            for (var index = 0; index < choices.Count; ++index)
            {
                if (choices[index] is not Shape.Items other || other.Values.Length <= field ||
                    other.Values[field] is not Shape.Constant candidate)
                {
                    match = -1;
                    break;
                }

                if (!tag.Value.Equals(candidate.Value))
                    continue;

                if (match >= 0 || other.Values.Length != list.Values.Length)
                {
                    match = -1;
                    break;
                }

                match = index;
            }

            if (match >= 0)
                return match;
        }

        return -1;
    }

    // Inferred shapes can share entire subtrees across branches and callees.
    private bool Same(Shape left, Shape right)
    {
        Spend();

        if (ReferenceEquals(left, right))
            return true;

        switch (left)
        {
            case Shape.Bottom:
                return right is Shape.Bottom;

            case Shape.Dynamic:
                return right is Shape.Dynamic;

            case Shape.Constant constant:
                return right is Shape.Constant other && constant.Value.Equals(other.Value);

            case Shape.Items items:
                if (right is not Shape.Items sequence || items.Values.Length != sequence.Values.Length)
                    return false;

                for (var i = 0; i < items.Values.Length; ++i)
                {
                    if (!Same(items.Values[i], sequence.Values[i]))
                        return false;
                }

                return true;

            case Shape.Union union:
                if (right is not Shape.Union alternatives || union.Cases.Length != alternatives.Cases.Length)
                    return false;

                foreach (var item in union.Cases)
                {
                    var found = false;

                    foreach (var candidate in alternatives.Cases)
                    {
                        if (Same(item, candidate))
                        {
                            found = true;
                            break;
                        }
                    }

                    if (!found)
                        return false;
                }

                return true;

            default:
                throw new NotImplementedException("Same does not handle shape: " + left.GetType().Name);
        }
    }
}

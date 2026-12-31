using Pine.Core.CodeAnalysis;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;

namespace Pine.Core.Runtime.IntermediateVM;

/// <summary>
/// A chain of constructor stages proved independently of the supplied environments.
/// Only the terminal operation needs to know whether a callee has been validated.
/// </summary>
internal abstract record ExpressionTemplatePlan(
    PineValue TemplateValue,
    int EnvironmentCount,
    IReadOnlyList<TemplateValueRecipe> IntermediateRecipes,
    TemplateValueRecipe TerminalEnvironmentRecipe)
{
    internal sealed record Fixed(
        PineValue TemplateValue,
        PineValue EncodedTerminalExpression,
        InternalExpression.Expression RetainedTerminalExpression,
        int EnvironmentCount,
        IReadOnlyList<TemplateValueRecipe> IntermediateRecipes,
        TemplateValueRecipe TerminalEnvironmentRecipe,
        bool ElidesTerminalEval = false)
        : ExpressionTemplatePlan(TemplateValue, EnvironmentCount, IntermediateRecipes, TerminalEnvironmentRecipe)
    {
        public Fixed(
            PineValue TemplateValue,
            PineValue EncodedTerminalExpression,
            Expression TerminalExpression,
            int EnvironmentCount,
            IReadOnlyList<TemplateValueRecipe> IntermediateRecipes,
            TemplateValueRecipe TerminalEnvironmentRecipe,
            bool ElidesTerminalEval = false)
            : this(TemplateValue, EncodedTerminalExpression,
                InternalExpression.ExpressionConversion.FromCanonicalCached(TerminalExpression),
                EnvironmentCount, IntermediateRecipes, TerminalEnvironmentRecipe, ElidesTerminalEval)
        {
        }

        public Expression TerminalExpression =>
            InternalExpression.ExpressionConversion.ToCanonicalCached(RetainedTerminalExpression);
    }

    /// <summary>
    /// The constructor prefix ends in an ordinary Eval. Both operands may depend on
    /// supplied arguments. The code is data until the last environment arrives.
    /// </summary>
    internal sealed record TerminalEval(
        PineValue TemplateValue,
        TemplateValueRecipe Code,
        int EnvironmentCount,
        IReadOnlyList<TemplateValueRecipe> IntermediateRecipes,
        TemplateValueRecipe TerminalEnvironmentRecipe)
        : ExpressionTemplatePlan(TemplateValue, EnvironmentCount, IntermediateRecipes, TerminalEnvironmentRecipe)
    {
        internal Fixed BindTarget(PineValue code, InternalExpression.Expression terminal) =>
            new(
                TemplateValue,
                code,
                terminal,
                EnvironmentCount,
                IntermediateRecipes,
                TerminalEnvironmentRecipe,
                ElidesTerminalEval: true);

        internal (PineValueInProcess code, PineValueInProcess environment) Instantiate(
            IReadOnlyList<PineValueInProcess> environments)
        {
            Dictionary<TemplateValueRecipe, PineValueInProcess>? memo = null;
            var environment = TerminalEnvironmentRecipe.Instantiate(environments, ref memo, preserveSharing: true);
            var code = Code.Instantiate(environments, ref memo, preserveSharing: true);
            return (code, environment);
        }
    }

    public int RemainingEnvironmentCount => EnvironmentCount;

    /// <summary>
    /// Recognition never runs arbitrary Pine code. Exhausted budgets and uncertain code shapes
    /// are ordinary misses, including values which would fail only at a later Eval.
    /// </summary>
    public static ExpressionTemplatePlan? TryParseTemplate(
        PineValue templateValue,
        PineVMParseCache parseCache,
        ExpressionInterpreterCounters? counters = null) =>
        TryParseTemplate(templateValue, parseCache, out _);

    internal static ExpressionTemplatePlan? TryParseTemplate(
        PineValue templateValue,
        PineVMParseCache parseCache,
        out PineValue? awaitingValidation)
    {
        awaitingValidation = null;

        if (parseCache.TemplateProofs.TryResolve(templateValue, parseCache) is { } shared)
            return shared;

        return
            TryParseTemplateUncached(
                templateValue,
                new TemplateValueRecipe.Constant(templateValue),
                parseCache,
                0,
                out awaitingValidation);
    }

    internal static ExpressionTemplatePlan? TryParseTemplateUncached(
        PineValue templateValue,
        TemplateValueRecipe current,
        PineVMParseCache parseCache,
        int environmentOffset,
        out PineValue? awaitingValidation)
    {
        awaitingValidation = null;
        var budget = new RecognitionBudget();
        var intermediates = new List<TemplateValueRecipe>();
        (PineValue Code, int Stage)? lastInvariantConstructor = null;

        for (var stage = 0; stage < 256; ++stage)
        {
            PineVMWorkProfile.Current?.Count(PineVMWorkProfile.Metric.RecognizerStages);
            var environment = TemplateValueRecipe.EnvironmentSlot(stage + environmentOffset);
            var constructedNodes = new Dictionary<TemplateValueRecipe, TemplateValueRecipe?>();
            var constructed = TryConstruct(current, environment, budget, 0, constructedNodes);

            if (constructed is not null)
            {
                PineVMWorkProfile.Current?.Count(PineVMWorkProfile.Metric.RecognizerConstructorStages);

                if (stage > 0 && current.TryGetConstant() is { } invariantCode)
                    lastInvariantConstructor = (invariantCode, stage);

                intermediates.Add(constructed);
                current = constructed;
                continue;
            }

            if (budget.Exhausted)
                return null;

            if (TryGetEvalArguments(current, out var encoded, out var input))
            {
                var terminalCode = TryConstruct(encoded, environment, budget, 0, constructedNodes);
                var terminalInput = TryConstruct(input, environment, budget, 0, constructedNodes);

                if (terminalCode is not null && terminalInput is not null)
                {
                    // After a constructor there is no need to inspect the body at all.
                    // Even a small constant may escape without ever being executed.
                    if (terminalCode.TryGetConstant() is { } code &&
                        (stage > 0
                        ?
                        parseCache.GetValidatedExpression(code)
                        :
                        ParseBounded(code, parseCache, budget, ref awaitingValidation, hasConstructorPrefix: false)) is { } terminal)
                    {
                        return
                            new Fixed(
                                templateValue,
                                code,
                                terminal,
                                stage + 1,
                                [.. intermediates],
                                terminalInput,
                                ElidesTerminalEval: true);
                    }

                    // Both operands were proved before trying to specialize the callee.
                    // Keep this proof even when the callee is dynamic or too large.
                    // A bare dynamic Eval has no constructor stage to consolidate.
                    if (stage > 0)
                    {
                        return
                            new TerminalEval(
                                templateValue,
                                terminalCode,
                                stage + 1,
                                [.. intermediates],
                                terminalInput);
                    }
                }
            }

            // An invariant arbitrary computation can end a constructor chain directly.
            // A literal containing a slot is not invariant code, even though its encoding tag is fixed.
            if (intermediates.Count > 0 &&
                current.TryGetConstant() is { } constantCode &&
                ParseBounded(constantCode, parseCache, budget, ref awaitingValidation) is { } body)
            {
                return
                    new Fixed(
                        templateValue,
                        constantCode,
                        body,
                        stage + 1,
                        [.. intermediates],
                        environment);
            }

            // A fixed constructor may itself be the terminal computation: for example,
            // a literal returning a blob or Environment returning arbitrary user data.
            // Do not mistake an unfamiliar result for malformed code to execute now.
            if (lastInvariantConstructor is { } boundary &&
                ParseBounded(boundary.Code, parseCache, budget, ref awaitingValidation) is { } constructorBody)
            {
                return
                    new Fixed(
                        templateValue,
                        boundary.Code,
                        constructorBody,
                        boundary.Stage + 1,
                        [.. intermediates.GetRange(0, boundary.Stage)],
                        TemplateValueRecipe.EnvironmentSlot(boundary.Stage + environmentOffset));
            }

            return null;
        }

        PineVMWorkProfile.Current?.Count(PineVMWorkProfile.Metric.RecognizerBudgetFailures);
        return null;
    }

    private static InternalExpression.Expression? ParseBounded(
        PineValue value,
        PineVMParseCache parseCache,
        RecognitionBudget budget,
        ref PineValue? awaitingValidation,
        bool hasConstructorPrefix = true)
    {
        // A cache hit avoids walking the terminal, including large opaque literal payloads.
        // It must never bypass a budget exhausted while proving the constructor prefix.
        if (budget.Exhausted)
            return null;

        // Keep the original budget for bare Eval. It has no constructor to fuse and
        // admitting it based on cache history can displace static call optimizations.
        if (hasConstructorPrefix && parseCache.GetValidatedExpression(value) is { } known)
            return known;

        if (!parseCache.TemplateProofs.CheckValue(value, budget))
        {
            if (hasConstructorPrefix)
                awaitingValidation = value;

            return null;
        }

        var parsed = parseCache.ParseInternalExpression(value).IsOkOrNull();

        if (parsed is null)
            PineVMWorkProfile.Current?.Count(PineVMWorkProfile.Metric.RecognizerTerminalParseFailures);

        return parsed;
    }

    private static TemplateValueRecipe? TryConstruct(
        TemplateValueRecipe encoded,
        TemplateValueRecipe environment,
        RecognitionBudget budget,
        int depth,
        Dictionary<TemplateValueRecipe, TemplateValueRecipe?> constructedNodes)
    {
        if (constructedNodes.TryGetValue(encoded, out var cached))
            return cached;

        var result = TryConstructUncached(encoded, environment, budget, depth, constructedNodes);
        constructedNodes[encoded] = result;
        return result;
    }

    private static TemplateValueRecipe? TryConstructUncached(
        TemplateValueRecipe encoded,
        TemplateValueRecipe environment,
        RecognitionBudget budget,
        int depth,
        Dictionary<TemplateValueRecipe, TemplateValueRecipe?> constructedNodes)
    {
        if (!budget.Visit(depth) ||
            encoded.GetListItems() is not { Count: > 0 } items ||
            items[0].TryGetConstant() is not { } tagValue)
        {
            return null;
        }

        // Compare against fixed tags, rather than decoding arbitrary user values as strings.
        if (tagValue == s_literalTag && items.Count is 2)
            return items[1];

        if (tagValue == s_environmentTag && items.Count is 1)
            return environment;

        if (tagValue != s_listTag)
            return null;

        if (!budget.AllowItems(items.Count - 1))
            return null;

        var resultItems = new TemplateValueRecipe[items.Count - 1];
        PineVMWorkProfile.Current?.Count(PineVMWorkProfile.Metric.RecognizerRecipeChildArrays);
        PineVMWorkProfile.Current?.Count(PineVMWorkProfile.Metric.RecognizerRecipeChildItems, resultItems.Length);

        for (var index = 1; index < items.Count; ++index)
        {
            if (TryConstruct(items[index], environment, budget, depth + 1, constructedNodes) is not { } child)
                return null;

            resultItems[index - 1] = child;
        }

        return TemplateValueRecipe.BuildList(resultItems);
    }

    private static bool TryGetEvalArguments(
        TemplateValueRecipe encoded,
        out TemplateValueRecipe code,
        out TemplateValueRecipe environment)
    {
        code = environment = TemplateValueRecipe.EmptyList;

        if (encoded.GetListItems() is not { } items)
            return false;

        if (items.Count is 3 && items[0].TryGetConstant() == s_evalTag)
        {
            code = items[1];
            environment = items[2];
            return true;
        }

        return false;
    }

    /// <summary>Reconstructs the exact escaped value, preserving its original encoding.</summary>
    public PineValue Materialize(
        IReadOnlyList<PineValueInProcess> environments,
        ExpressionInterpreterCounters counters)
    {
        if (environments.Count is 0)
            return TemplateValue;

        if (environments.Count >= EnvironmentCount)
            throw new ArgumentOutOfRangeException(nameof(environments), "The template is already saturated.");

        return IntermediateRecipes[environments.Count - 1].Instantiate(environments).Evaluate();
    }

    public PineValueInProcess BuildTerminalEnvironment(
        IReadOnlyList<PineValueInProcess> environments) =>
        TerminalEnvironmentRecipe.Instantiate(environments);

    private static readonly PineValue s_listTag = StringEncoding.ValueFromString("List");

    private static readonly PineValue s_literalTag = StringEncoding.ValueFromString("Litral");

    private static readonly PineValue s_environmentTag = StringEncoding.ValueFromString("Environment");

    private static readonly PineValue s_evalTag = StringEncoding.ValueFromString("Eval");

    internal sealed class RecognitionBudget(bool reportFailures = true)
    {
        internal const int MaxNodes = 16_384;

        internal const int MaxDepth = 128;

        private int _remaining = MaxNodes;

        internal int Consumed => MaxNodes - _remaining;

        public bool Exhausted { get; private set; }

        internal bool ApplyValueProof(int? nodes)
        {
            var profile = PineVMWorkProfile.Current;
            profile?.Checkpoint();

            if (Exhausted || nodes is null || nodes.Value > _remaining)
            {
                if (!Exhausted)
                    profile?.Count(PineVMWorkProfile.Metric.RecognizerBudgetFailures);

                Exhausted = true;
                profile?.Count(PineVMWorkProfile.Metric.FixedCodeBudgetRejections);
                return false;
            }

            _remaining -= nodes.Value;
            return true;
        }

        public bool Visit(int depth)
        {
            var profile = PineVMWorkProfile.Current;
            profile?.Count(PineVMWorkProfile.Metric.RecognizerVisits);
            profile?.Checkpoint();

            if (Exhausted || depth > MaxDepth || --_remaining < 0)
            {
                if (!Exhausted && reportFailures)
                    profile?.Count(PineVMWorkProfile.Metric.RecognizerBudgetFailures);

                Exhausted = true;
                return false;
            }

            return true;
        }

        public bool AllowItems(int count)
        {
            if (count > _remaining)
            {
                if (!Exhausted && reportFailures)
                    PineVMWorkProfile.Current?.Count(PineVMWorkProfile.Metric.RecognizerBudgetFailures);

                Exhausted = true;
                return false;
            }

            return !Exhausted;
        }

        public bool CheckValue(PineValue value)
        {
            var pending = new Stack<(PineValue Value, int Depth)>();
            pending.Push((value, 0));

            while (pending.TryPop(out var item))
            {
                PineVMWorkProfile.Current?.Count(PineVMWorkProfile.Metric.FixedCodeProofVisits);

                if (!Visit(item.Depth))
                    return false;

                switch (item.Value)
                {
                    case PineValue.BlobValue:
                        break;

                    case PineValue.ListValue list:
                        if (list.Items.Length > _remaining)
                        {
                            if (!Exhausted && reportFailures)
                                PineVMWorkProfile.Current?.Count(PineVMWorkProfile.Metric.RecognizerBudgetFailures);

                            Exhausted = true;
                            return false;
                        }

                        foreach (var child in list.Items.Span)
                            pending.Push((child, item.Depth + 1));

                        break;

                    default:
                        throw new NotImplementedException(
                            "CheckValue does not handle value variant: " + item.Value.GetType().Name);
                }
            }

            return true;
        }
    }
}

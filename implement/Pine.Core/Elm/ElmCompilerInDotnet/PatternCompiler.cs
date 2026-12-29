using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using SyntaxTypes = Pine.Core.Elm.ElmCompilerInDotnet.IntermediateRepresentation;
using Pattern = Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel.Pattern;

namespace Pine.Core.Elm.ElmCompilerInDotnet;

/// <summary>
/// Compiles Elm pattern matching to Pine expressions.
/// </summary>
public class PatternCompiler
{
    private const long MaxInlinedScrutineeSize = 400;

    private const long MaxInlinedScrutineeExpansion = 1_000;

    /// <summary>
    /// Represents a condition tree for pattern matching.
    /// </summary>
    public abstract record PatternCondition
    {
        /// <summary>Always matches - no condition needed.</summary>
        public sealed record Always : PatternCondition;

        /// <summary>Equality check: scrutinee equals a specific value.</summary>
        public sealed record ValueEquals(Expression Expected) : PatternCondition;

        /// <summary>Length check: scrutinee has exactly the specified length.</summary>
        public sealed record LengthEquals(int ExpectedLength) : PatternCondition;

        /// <summary>Non-empty check: scrutinee is not empty (length > 0).</summary>
        public sealed record NotEmpty : PatternCondition;

        /// <summary>Conjunction of multiple conditions - all must match.</summary>
        public sealed record Conjunction(IReadOnlyList<PatternCondition> Conditions) : PatternCondition;

        /// <summary>Condition on a sub-item accessed by an accessor function.</summary>
        public sealed record ItemCondition(
            Func<Expression, Expression> Accessor,
            PatternCondition SubCondition) : PatternCondition;
    }

    /// <summary>
    /// Result of analyzing a pattern: bindings and condition.
    /// </summary>
    public record PatternAnalysis(
        ImmutableDictionary<CompilerModel.BindingId, Expression> Bindings,
        PatternCondition Condition)
    {
        /// <summary>Empty analysis with no bindings and always-matching condition.</summary>
        public static PatternAnalysis Empty { get; } =
            new([], new PatternCondition.Always());

        /// <summary>Creates an analysis with just a condition and no bindings.</summary>
        public static PatternAnalysis WithCondition(PatternCondition condition) =>
            new([], condition);

        /// <summary>Creates an analysis with a single binding and always-matching condition.</summary>
        public static PatternAnalysis WithBinding(CompilerModel.BindingId name, Expression value) =>
            new(
                ImmutableDictionary<CompilerModel.BindingId, Expression>.Empty.Add(name, value),
                new PatternCondition.Always());
    }

    /// <summary>
    /// Compiles a case expression to a Pine expression.
    /// </summary>
    public static Result<CompilationError, Expression> CompileCaseExpression(
        SyntaxTypes.Expression.CaseExpression caseExpression,
        ExpressionCompilationContext context)
    {
        var scrutineeResult = ExpressionCompiler.Compile(caseExpression.Expression, context);

        if (scrutineeResult.IsErrOrNull() is { } scrutineeErr)
        {
            return scrutineeErr;
        }

        if (scrutineeResult.IsOkOrNull() is not { } scrutinee)
        {
            throw new NotImplementedException(
                "CompileCaseExpression: unexpected result type: " + scrutineeResult.GetType().Name);
        }

        return CompileCaseBlock(scrutinee, caseExpression.Cases, context, caseExpression.IsExhaustive);
    }

    /// <summary>
    /// Compiles a case block expression to a Pine expression.
    /// </summary>
    public static Result<CompilationError, Expression> CompileCaseBlock(
        Expression scrutineeExpr,
        IReadOnlyList<SyntaxTypes.Case> cases,
        ExpressionCompilationContext context,
        bool isExhaustive = false)
    {
        Result<CompilationError, Expression> CompileViaInvocation()
        {
            var invokedResult =
                CompileCaseBlockViaInvocation(
                    scrutineeExpr,
                    cases,
                    context,
                    isExhaustive);

            if (invokedResult.IsErrOrNull() is { } invokedErr)
            {
                return
                    invokedErr
                    .Scoped(
                        "CompileCaseBlockViaInvocation failed for case block with scrutinee expression of size " +
                        scrutineeExpr.SubexpressionCount);
            }

            if (invokedResult.IsOkOrNull() is not { } invokedExpr)
            {
                throw new NotImplementedException(
                    "CompileCaseBlock: unexpected result type from invocation-based compilation: " +
                    invokedResult.GetType().Name);
            }

            return invokedExpr;
        }

        if (scrutineeExpr.SubexpressionCount > MaxInlinedScrutineeSize)
        {
            return CompileViaInvocation();
        }

        var inlinedResult =
            CompileCaseBlockInliningScrutinee(
                scrutineeExpr,
                cases,
                context,
                isExhaustive);

        if (inlinedResult.IsErrOrNull() is { } inlinedErr)
        {
            return
                inlinedErr
                .Scoped(
                    "CompileCaseBlockInliningScrutinee failed for case block with scrutinee expression of size " +
                    scrutineeExpr.SubexpressionCount);
        }

        if (inlinedResult.IsOkOrNull() is not { } inlinedExpr)
        {
            throw new NotImplementedException(
                "CompileCaseBlock: unexpected result type from inlined compilation: " + inlinedResult.GetType().Name);
        }

        if (context.ResolvedFunctions.MembershipOptimization is { } membership &&
            MembershipLowering.TryEmitBooleanCase(scrutineeExpr, inlinedExpr, membership) is { } call)
        {
            return call;
        }

        if (ShouldShareCaseScrutinee(scrutineeExpr, inlinedExpr))
        {
            return CompileViaInvocation();
        }

        return inlinedExpr;
    }

    internal static bool ShouldShareCaseScrutinee(Expression scrutinee, Expression inlinedCase)
    {
        if (scrutinee.EvalCount is 0)
            return false;

        // Keep the code-size bound even when the work of the call is visible to the compiler.
        if (MaxInlinedScrutineeExpansion <
            scrutinee.SubexpressionCount *
            CodeAnalysis.CodeAnalysis.CountOccurrencesInSelfAndDescendants(inlinedCase, scrutinee))
        {
            return true;
        }

        // In particular, SCC calls read their code from the environment. The size of that
        // lookup tells us nothing about the work of evaluating the callee.
        // Require an unconditional use so the worker won't pull work out of an optional arm.
        return
            Expression.EnumerateSelfAndDescendants(scrutinee)
            .Any(node => node is Expression.Eval { Encoded.ReferencesEnvironment: true }) &&
            Expression.EnumerateSelfAndDescendants(
                inlinedCase,
                SkipDescendants,
                skipConditionalBranches: true).Contains(scrutinee) &&
            UsesOnOnePath(inlinedCase, remaining: 2) is 2;

        bool SkipDescendants(Expression expression) =>
            expression.EvalCount < scrutinee.EvalCount || expression.SubexpressionCount < scrutinee.SubexpressionCount;

        int UsesOnOnePath(Expression expression, int remaining)
        {
            if (remaining is 0 || SkipDescendants(expression))
            {
                return 0;
            }

            if (expression == scrutinee)
                return 1;

            switch (expression)
            {
                case Expression.Conditional conditional:
                    var inCondition = UsesOnOnePath(conditional.Condition, remaining);
                    var truePath = inCondition + UsesOnOnePath(conditional.TrueBranch, remaining - inCondition);

                    return
                        truePath == remaining
                        ?
                        remaining
                        :
                        Math.Max(
                            truePath,
                            inCondition + UsesOnOnePath(conditional.FalseBranch, remaining - inCondition));

                case Expression.Eval eval:
                    var inCode = UsesOnOnePath(eval.Encoded, remaining);
                    return inCode + UsesOnOnePath(eval.Environment, remaining - inCode);

                case Expression.List list:
                    var count = 0;

                    foreach (var item in list.Items)
                    {
                        count += UsesOnOnePath(item, remaining - count);

                        if (count == remaining)
                            break;
                    }

                    return count;

                case Expression.Builtin builtin:
                    return UsesOnOnePath(builtin.Input, remaining);

                case Expression.Label label:
                    return UsesOnOnePath(label.Tagged, remaining);

                case Expression.Malformed:
                case Expression.Litral:
                case Expression.Environment:
                    return 0;

                default:
                    throw new NotImplementedException(
                        $"{nameof(UsesOnOnePath)} does not handle expression variant: {expression.GetType().Name}");
            }
        }
    }

    /// <summary>
    /// Compiles a case block expression to a Pine expression via inlining the scrutinee expression into each pattern match condition.
    /// This inlining means the scrutinee expression is duplicated in the generated code for each pattern match condition.
    /// In combination with nested case blocks, this can lead to exponential growth in
    /// the size of the resulting expression if there are many patterns or if the scrutinee is complex.
    /// </summary>
    public static Result<CompilationError, Expression> CompileCaseBlockInliningScrutinee(
        Expression scrutineeExpr,
        IReadOnlyList<SyntaxTypes.Case> cases,
        ExpressionCompilationContext context,
        bool isExhaustive = false)
    {
        Expression? result = null;

        for (var i = cases.Count - 1; i >= 0; i--)
        {
            var caseItem = cases[i];
            var pattern = caseItem.Pattern;

            var patternBindings =
                ExtractPatternBindings(
                    pattern,
                    scrutineeExpr);

            var caseContext = context.WithLocalBindings(patternBindings);

            var caseBodyResult = ExpressionCompiler.Compile(caseItem.Expression, caseContext);

            if (caseBodyResult.IsErrOrNull() is { } caseErr)
            {
                return caseErr;
            }

            if (caseBodyResult.IsOkOrNull() is not { } caseBody)
            {
                throw new NotImplementedException(
                    "CompileCaseExpression: unexpected result type: " + caseBodyResult.GetType().Name);
            }

            var conditionExpr =
                isExhaustive && i == cases.Count - 1 ? null : CompilePatternCondition(pattern, scrutineeExpr);

            if (conditionExpr is null)
            {
                result = caseBody;
            }
            else
            {
                result =
                    Expression.ConditionalInst(
                        condition: conditionExpr,
                        trueBranch: caseBody,
                        falseBranch: result ?? Expression.EmptyList);
            }
        }

        if (result is null)
        {
            return new CompilationError.CaseExpressionNoPatterns();
        }

        return result;
    }

    /// <summary>
    /// Compiles a case block using an eval invocation to contain all case arms.
    /// </summary>
    public static Result<CompilationError, Expression> CompileCaseBlockViaInvocation(
        Expression scrutineeOuterExpr,
        IReadOnlyList<SyntaxTypes.Case> cases,
        ExpressionCompilationContext outerContext,
        bool isExhaustive = false)
    {
        // Find out which bindings are used and must be forwarded

        var bindingsNames = ImmutableHashSet<CompilerModel.BindingId>.Empty;

        for (var caseIndex = 0; caseIndex < cases.Count; caseIndex++)
        {
            var caseItem = cases[caseIndex];

            var caseExpressionRefs = new HashSet<CompilerModel.BindingId>();
            ExpressionCompiler.CollectBindingReferences(caseItem.Expression, caseExpressionRefs);

            var casePatternNames = new HashSet<CompilerModel.BindingId>();
            CollectPatternBindings(caseItem.Pattern, casePatternNames);

            bindingsNames =
                bindingsNames.Union(
                    caseExpressionRefs
                    .Except(casePatternNames)
                    .Where(
                        name =>
                        outerContext.ParameterNames.ContainsKey(name) ||
                        (outerContext.LocalBindings?.ContainsKey(name) ?? false)));
        }

        var bindingsNamesSorted =
            bindingsNames
            .OrderBy(name => name, CompilerModel.IdentityComparer.Instance)
            .ToImmutableList();

        /*
         * Compose the layout for the inner expression so it follows the
         * established convention used by all other compiled bodies:
         *
         *   Item 0:     the env-functions list (forwarded from the outer
         *               environment so that sibling-SCC references inside
         *               the case-arm bodies â€” which always look up
         *               Env[0][functionIndex] â€” keep working).
         *   Item 1:     the scrutinee.
         *   Item 2 - N: local values and environment projections used by case arms.
         * */

        var scrutineeInnerExpr = GetListElementExpression(Expression.EnvironmentInstance, 1);

        var argumentList =
            new List<Expression>
            {
                GetListElementExpression(Expression.EnvironmentInstance, 0),
                scrutineeOuterExpr
            };

        var bindings = ImmutableDictionary.CreateBuilder<CompilerModel.BindingId, Expression>();
        var forwarded = new Dictionary<Expression, Expression>();
        HashSet<Expression.Eval>? scrutineeCalls = null;

        Expression Forward(Expression value)
        {
            if (!forwarded.TryGetValue(value, out var projection))
            {
                projection = GetListElementExpression(Expression.EnvironmentInstance, argumentList.Count);
                argumentList.Add(value);
                forwarded.Add(value, projection);
            }

            return projection;
        }

        Expression? RewriteCapture(Expression expression)
        {
            if (expression is Expression.Eval call && scrutineeOuterExpr.EvalCount > 0)
            {
                if (call == scrutineeOuterExpr)
                    return scrutineeInnerExpr;

                scrutineeCalls ??=
                    Expression.EnumerateSelfAndDescendants(
                        scrutineeOuterExpr,
                        skipDescendants: node => node.EvalCount is 0,
                        skipConditionalBranches: true)
                    .OfType<Expression.Eval>()
                    .ToHashSet();

                // Keep both uses in the argument list so CSE can share the producer
                // when the scrutinee and a capture project different parts of its result.
                if (scrutineeCalls.Contains(call))
                    return Forward(call);
            }

            return
                CodeAnalysis.CodeAnalysis.TryParseExprAsPathInEnv(expression) is { } path
                ?
                path is [0, ..] ? expression : Forward(expression)
                :
                null;
        }

        foreach (var name in bindingsNamesSorted)
        {
            var nameExprResult =
                ExpressionCompiler.CompileResolvedReference(
                    new CompilerModel.Reference.Local(name),
                    outerContext);

            if (nameExprResult.IsErrOrNull() is { } nameExprErr)
            {
                return
                    nameExprErr
                    .Scoped(
                        $"CompileCaseBlockViaInvocation: failed to compile expression for binding {name} required by case arms");
            }

            if (nameExprResult.IsOkOrNull() is not { } nameExpr)
            {
                throw new NotImplementedException(
                    "CompileCaseBlockViaInvocation: unexpected result type when compiling binding expression: " +
                    nameExprResult.GetType().Name);
            }

            // A call not already demanded by the scrutinee stays in its arm.
            bindings.Add(
                name,
                nameExpr.EvalCount is 0
                ?
                Forward(nameExpr)
                :
                CodeAnalysis.ReducePineExpression.TransformPineExpressionWithOptionalReplacement(
                    RewriteCapture,
                    nameExpr).expr);
        }

        var innerContext =
            outerContext
            .WithReplacedLocalBindings(bindings.ToImmutable())
            with
            { ParameterNames = new Dictionary<CompilerModel.BindingId, int>() };

        Expression? invokedBodyExpr = null;

        for (var i = cases.Count - 1; i >= 0; i--)
        {
            var caseItem = cases[i];
            var pattern = caseItem.Pattern;

            var patternBindings =
                ExtractPatternBindings(
                    pattern,
                    scrutineeInnerExpr);

            var caseContext = innerContext.WithLocalBindings(patternBindings);

            var caseBodyResult = ExpressionCompiler.Compile(caseItem.Expression, caseContext);

            if (caseBodyResult.IsErrOrNull() is { } caseErr)
            {
                return caseErr;
            }

            if (caseBodyResult.IsOkOrNull() is not { } caseBody)
            {
                throw new NotImplementedException(
                    "CompileCaseExpression: unexpected result type: " + caseBodyResult.GetType().Name);
            }

            var conditionExpr =
                isExhaustive && i == cases.Count - 1 ? null : CompilePatternCondition(pattern, scrutineeInnerExpr);

            if (conditionExpr is null)
            {
                invokedBodyExpr = caseBody;
            }
            else
            {
                invokedBodyExpr =
                    Expression.ConditionalInst(
                        condition: conditionExpr,
                        trueBranch: caseBody,
                        falseBranch: invokedBodyExpr ?? Expression.EmptyList);
            }
        }

        if (invokedBodyExpr is null)
        {
            return new CompilationError.CaseExpressionNoPatterns();
        }

        var invokedBodyExprReduced =
            CodeAnalysis.ReducePineExpression.ReduceExpressionBottomUp(
                invokedBodyExpr,
                parseCache: outerContext.ParseCache,
                reducedExpressionCache: outerContext.ReducedExpressionCache);

        var invokedBodyExprEncoded =
            ExpressionEncoding.EncodeExpressionAsValue(invokedBodyExpr);

        return
            new Expression.Eval(
                encoded: Expression.LitralInst(invokedBodyExprEncoded),
                environment: Expression.ListInst(argumentList));
    }

    /// <summary>
    /// Analyzes a pattern and returns both variable bindings and the condition tree.
    /// </summary>
    /// <param name="pattern">The pattern being analyzed.</param>
    /// <param name="scrutinee">An expression for the value being matched.</param>
    public static PatternAnalysis AnalyzePattern(
        Pattern pattern,
        Expression scrutinee) =>
        AnalyzePatternRecursive(
            pattern,
            scrutinee);

    private static PatternAnalysis AnalyzePatternRecursive(
        Pattern pattern,
        Expression scrutinee)
    {
        return pattern switch
        {
            Pattern.AllPattern => PatternAnalysis.Empty,

            Pattern.VarPattern varPattern =>
            PatternAnalysis.WithBinding(varPattern.Binding, scrutinee),

            Pattern.IntPattern intPattern =>
            PatternAnalysis.WithCondition(
                new PatternCondition.ValueEquals(
                    Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(intPattern.Value)))),

            Pattern.CharPattern charPattern =>
            PatternAnalysis.WithCondition(
                new PatternCondition.ValueEquals(
                    Expression.LitralInst(ElmValueEncoding.ElmCharAsPineValue(charPattern.Value)))),

            Pattern.StringPattern stringPattern =>
            PatternAnalysis.WithCondition(
                new PatternCondition.ValueEquals(
                    Expression.LitralInst(ElmValueEncoding.StringAsPineValue(stringPattern.Value)))),

            Pattern.AsPattern asPattern =>
            AnalyzeAsPattern(
                asPattern,
                scrutinee),

            Pattern.ListPattern listPattern =>
            AnalyzeListPattern(listPattern, scrutinee),

            Pattern.UnConsPattern unConsPattern =>
            AnalyzeUnConsPattern(
                unConsPattern,
                scrutinee),

            Pattern.TuplePattern tuplePattern =>
            AnalyzeTuplePattern(tuplePattern, scrutinee),

            Pattern.NamedPattern namedPattern =>
            AnalyzeNamedPattern(namedPattern, scrutinee),

            Pattern.UnitPattern =>
            PatternAnalysis.WithCondition(new PatternCondition.LengthEquals(0)),

            Pattern.FloatPattern =>
            throw new NotImplementedException($"Pattern type not yet supported: {pattern.GetType().Name}"),

            _ =>
            throw new NotImplementedException(
                $"{nameof(AnalyzePatternRecursive)} does not handle pattern variant: {pattern.GetType().Name}")
        };
    }

    private static PatternAnalysis AnalyzeListPattern(
        Pattern.ListPattern listPattern,
        Expression scrutinee)
    {
        if (listPattern.Elements.Count is 0)
        {
            return PatternAnalysis.WithCondition(new PatternCondition.LengthEquals(0));
        }

        if (AsConstantPattern(listPattern) is { } constantValue)
        {
            return
                PatternAnalysis.WithCondition(
                    new PatternCondition.ValueEquals(Expression.LitralInst(constantValue)));
        }

        var conditions =
            new List<PatternCondition>
            {
                new PatternCondition.LengthEquals(listPattern.Elements.Count)
            };

        var allBindings = ImmutableDictionary<CompilerModel.BindingId, Expression>.Empty;

        for (var i = 0; i < listPattern.Elements.Count; i++)
        {
            var elementPattern = listPattern.Elements[i];
            var elementExpr = GetListElementExpression(scrutinee, i);

            var elementAnalysis =
                AnalyzePatternRecursive(
                    elementPattern,
                    elementExpr);

            allBindings = allBindings.SetItems(elementAnalysis.Bindings);

            if (elementAnalysis.Condition is not PatternCondition.Always)
            {
                var index = i;

                conditions.Add(
                    new PatternCondition.ItemCondition(
                        s => GetListElementExpression(s, index),
                        elementAnalysis.Condition));
            }
        }

        var finalCondition =
            conditions.Count is 1
            ?
            conditions[0]
            :
            new PatternCondition.Conjunction(conditions);

        return new PatternAnalysis(allBindings, finalCondition);
    }

    private static PatternAnalysis AnalyzeUnConsPattern(
        Pattern.UnConsPattern unConsPattern,
        Expression scrutinee)
    {
        var headExpr = BuiltinHelpers.ApplyBuiltinHead(scrutinee);
        var tailExpr = BuiltinHelpers.ApplyBuiltinSkip(1, scrutinee);

        var headAnalysis =
            AnalyzePatternRecursive(
                unConsPattern.Head,
                headExpr);

        var tailAnalysis =
            AnalyzePatternRecursive(
                unConsPattern.Tail,
                tailExpr);

        var allBindings =
            ImmutableDictionary<CompilerModel.BindingId, Expression>.Empty
            .SetItems(headAnalysis.Bindings)
            .SetItems(tailAnalysis.Bindings);

        var conditions =
            new List<PatternCondition>
            {
                new PatternCondition.NotEmpty()
            };

        if (headAnalysis.Condition is not PatternCondition.Always)
        {
            conditions.Add(
                new PatternCondition.ItemCondition(
                    BuiltinHelpers.ApplyBuiltinHead,
                    headAnalysis.Condition));
        }

        if (tailAnalysis.Condition is not PatternCondition.Always)
        {
            conditions.Add(
                new PatternCondition.ItemCondition(
                    s => BuiltinHelpers.ApplyBuiltinSkip(1, s),
                    tailAnalysis.Condition));
        }

        var finalCondition =
            conditions.Count is 1
            ?
            conditions[0]
            :
            new PatternCondition.Conjunction(conditions);

        return new PatternAnalysis(allBindings, finalCondition);
    }

    private static PatternAnalysis AnalyzeTuplePattern(
        Pattern.TuplePattern tuplePattern,
        Expression scrutinee)
    {
        if (AsConstantPattern(tuplePattern) is { } constantValue)
        {
            return
                PatternAnalysis.WithCondition(
                    new PatternCondition.ValueEquals(Expression.LitralInst(constantValue)));
        }

        var conditions =
            new List<PatternCondition>
            {
                new PatternCondition.LengthEquals(tuplePattern.Elements.Count)
            };

        var allBindings = ImmutableDictionary<CompilerModel.BindingId, Expression>.Empty;

        for (var i = 0; i < tuplePattern.Elements.Count; i++)
        {
            var elementPattern = tuplePattern.Elements[i];
            var elementExpr = GetListElementExpression(scrutinee, i);

            var elementAnalysis =
                AnalyzePatternRecursive(
                    elementPattern,
                    elementExpr);

            allBindings = allBindings.SetItems(elementAnalysis.Bindings);

            if (elementAnalysis.Condition is not PatternCondition.Always)
            {
                var index = i;

                conditions.Add(
                    new PatternCondition.ItemCondition(
                        s => GetListElementExpression(s, index),
                        elementAnalysis.Condition));
            }
        }

        var finalCondition =
            conditions.Count is 1
            ?
            conditions[0]
            :
            new PatternCondition.Conjunction(conditions);

        return new PatternAnalysis(allBindings, finalCondition);
    }

    private static PatternAnalysis AnalyzeNamedPattern(
        Pattern.NamedPattern namedPattern,
        Expression scrutinee)
    {
        var tagName = namedPattern.Name.DeclName;

        if (AsConstantPattern(namedPattern) is { } constantValue)
        {
            return
                PatternAnalysis.WithCondition(
                    new PatternCondition.ValueEquals(Expression.LitralInst(constantValue)));
        }

        var expectedTagName = Expression.LitralInst(StringEncoding.ValueFromString(tagName));

        var conditions =
            new List<PatternCondition>
            {
                new PatternCondition.ItemCondition(
                    s => GetListElementExpression(s, 1),
                    new PatternCondition.ValueEquals(expectedTagName))
            };

        var allBindings = ImmutableDictionary<CompilerModel.BindingId, Expression>.Empty;

        if (namedPattern.Arguments.Count > 0)
        {
            for (var i = 0; i < namedPattern.Arguments.Count; i++)
            {
                var argPattern = namedPattern.Arguments[i];
                var argExpr = GetListElementExpression(scrutinee, 2 + i);

                var argAnalysis =
                    AnalyzePatternRecursive(
                        argPattern,
                        argExpr);

                allBindings = allBindings.SetItems(argAnalysis.Bindings);

                if (argAnalysis.Condition is not PatternCondition.Always)
                {
                    var index = i;

                    conditions.Add(
                        new PatternCondition.ItemCondition(
                            s => GetListElementExpression(s, 2 + index),
                            argAnalysis.Condition));
                }
            }
        }

        var finalCondition =
            conditions.Count is 1
            ?
            conditions[0]
            :
            new PatternCondition.Conjunction(conditions);

        return new PatternAnalysis(allBindings, finalCondition);
    }

    private static PatternAnalysis AnalyzeAsPattern(
        Pattern.AsPattern asPattern,
        Expression scrutinee)
    {
        // First, analyze the inner pattern
        var innerAnalysis =
            AnalyzePatternRecursive(
                asPattern.Pattern,
                scrutinee);

        // Add the "as" binding - this binds the entire scrutinee to the alias name
        var bindings = innerAnalysis.Bindings.Add(asPattern.Binding, scrutinee);

        return new PatternAnalysis(bindings, innerAnalysis.Condition);
    }

    /// <summary>
    /// Compiles a condition tree into an Expression that evaluates to a boolean.
    /// </summary>
    public static Expression? CompileConditionToExpression(
        PatternCondition condition,
        Expression scrutinee)
    {
        return condition switch
        {
            PatternCondition.Always => null,

            PatternCondition.ValueEquals equals =>
            BuiltinHelpers.ApplyBuiltinEqualBinary(scrutinee, equals.Expected),

            PatternCondition.LengthEquals lengthEquals =>
            BuiltinHelpers.ApplyBuiltinEqualBinary(
                BuiltinHelpers.ApplyBuiltinLength(scrutinee),
                Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(lengthEquals.ExpectedLength))),

            PatternCondition.NotEmpty =>
            BuiltinHelpers.ApplyBuiltinEqualBinary(
                BuiltinHelpers.ApplyBuiltinEqualBinary(
                    BuiltinHelpers.ApplyBuiltinLength(scrutinee),
                    Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(0))),
                Expression.LitralInst(BuiltinFunction.ValueFromBool(false))),

            PatternCondition.ItemCondition itemCondition =>
            CompileConditionToExpression(itemCondition.SubCondition, itemCondition.Accessor(scrutinee)),

            PatternCondition.Conjunction conjunction =>
            CompileConjunction(conjunction.Conditions, scrutinee),

            _ =>
            throw new NotImplementedException(
                $"Condition type not yet supported: {condition.GetType().Name}")
        };
    }

    private static Expression? CompileConjunction(
        IReadOnlyList<PatternCondition> conditions,
        Expression scrutinee)
    {
        Expression? result = null;

        foreach (var condition in conditions)
        {
            var conditionExpr = CompileConditionToExpression(condition, scrutinee);

            if (conditionExpr is null)
                continue;

            if (result is null)
            {
                result = conditionExpr;
            }
            else
            {
                result =
                    Expression.ConditionalInst(
                        condition: conditionExpr,
                        trueBranch: result,
                        falseBranch: Expression.LitralInst(BuiltinFunction.ValueFromBool(false)));
            }
        }

        return result;
    }

    /// <summary>
    /// Extract variable bindings from a pattern and return expressions to access their values.
    /// </summary>
    /// <param name="pattern">The pattern to extract bindings for.</param>
    /// <param name="scrutinee">An expression for the value being matched.</param>
    public static IReadOnlyDictionary<CompilerModel.BindingId, Expression> ExtractPatternBindings(
        Pattern pattern,
        Expression scrutinee)
    {
        var analysis = AnalyzePattern(pattern, scrutinee);
        return analysis.Bindings;
    }

    /// <summary>
    /// Compiles a pattern's condition by analyzing it and converting the condition tree to an Expression.
    /// </summary>
    public static Expression? CompilePatternCondition(
        Pattern pattern,
        Expression scrutinee)
    {
        var analysis =
            AnalyzePatternRecursive(
                pattern,
                scrutinee);

        return CompileConditionToExpression(analysis.Condition, scrutinee);
    }

    /// <summary>
    /// Get an expression that extracts the element at the given index from a list.
    /// </summary>
    public static Expression GetListElementExpression(Expression listExpr, int index)
    {
        if (index is 0)
        {
            return BuiltinHelpers.ApplyBuiltinHead(listExpr);
        }

        var skipExpr = BuiltinHelpers.ApplyBuiltinSkip(index, listExpr);
        return BuiltinHelpers.ApplyBuiltinHead(skipExpr);
    }

    /// <summary>
    /// Attempts to convert a pattern to a constant PineValue.
    /// Returns the constant value if the pattern contains only constants,
    /// or null if the pattern contains variables.
    /// </summary>
    /// <param name="pattern">The pattern to analyze.</param>
    /// <returns>The constant PineValue if the pattern is constant, or null if it contains variables.</returns>
    /// <exception cref="NotImplementedException">Thrown for unsupported pattern types.</exception>
    public static PineValue? AsConstantPattern(Pattern pattern)
    {
        return pattern switch
        {
            Pattern.IntPattern intPattern =>
            IntegerEncoding.EncodeSignedInteger(intPattern.Value),

            Pattern.CharPattern charPattern =>
            ElmValueEncoding.ElmCharAsPineValue(charPattern.Value),

            Pattern.StringPattern stringPattern =>
            ElmValueEncoding.StringAsPineValue(stringPattern.Value),

            Pattern.AllPattern =>
            null, // Wildcard pattern contains no constant value

            Pattern.VarPattern =>
            null, // Variable pattern is not constant

            Pattern.ListPattern listPattern =>
            AsConstantListPattern(listPattern),

            Pattern.TuplePattern tuplePattern =>
            AsConstantTuplePattern(tuplePattern),

            Pattern.NamedPattern namedPattern =>
            AsConstantNamedPattern(namedPattern),

            Pattern.UnConsPattern =>
            null, // UnCons pattern always binds variables

            Pattern.AsPattern =>
            null, // As pattern always binds a variable

            Pattern.UnitPattern =>
            PineValue.EmptyList, // Unit is the empty list

            Pattern.FloatPattern =>
            throw new NotImplementedException(
                $"Pattern type not yet supported for constant analysis: {pattern.GetType().Name}"),

            _ =>
            throw new NotImplementedException(
                $"{nameof(AsConstantPattern)} does not handle pattern variant: {pattern.GetType().Name}")
        };
    }

    private static PineValue? AsConstantListPattern(Pattern.ListPattern listPattern)
    {
        var elements = new PineValue[listPattern.Elements.Count];

        for (var i = 0; i < listPattern.Elements.Count; i++)
        {
            var elementValue = AsConstantPattern(listPattern.Elements[i]);

            if (elementValue is null)
                return null;

            elements[i] = elementValue;
        }

        return PineValue.List(elements);
    }

    private static PineValue? AsConstantTuplePattern(Pattern.TuplePattern tuplePattern)
    {
        var elements = new PineValue[tuplePattern.Elements.Count];

        for (var i = 0; i < tuplePattern.Elements.Count; i++)
        {
            var elementValue = AsConstantPattern(tuplePattern.Elements[i]);

            if (elementValue is null)
                return null;

            elements[i] = elementValue;
        }

        return PineValue.List(elements);
    }

    private static PineValue? AsConstantNamedPattern(Pattern.NamedPattern namedPattern)
    {
        // Special handling for Bool constructors: True and False use the kernel
        // representation (Blob([4]) and Blob([2])) rather than the generic tag representation.
        if (namedPattern.Arguments.Count is 0)
        {
            if (namedPattern.Name.DeclName is "True")
                return ExpressionCompiler.EmitBooleanLiteral(true);

            if (namedPattern.Name.DeclName is "False")
                return ExpressionCompiler.EmitBooleanLiteral(false);
        }

        var arguments = new PineValue[namedPattern.Arguments.Count];

        for (var i = 0; i < namedPattern.Arguments.Count; i++)
        {
            var argValue = AsConstantPattern(namedPattern.Arguments[i]);

            if (argValue is null)
                return null;

            arguments[i] = argValue;
        }

        return ElmValueEncoding.TagAsPineValue(namedPattern.Name.DeclName, arguments);
    }

    /// <summary>
    /// Collects pattern names (variables bound by the pattern).
    /// </summary>
    public static void CollectPatternBindings(
        Pattern pattern,
        HashSet<CompilerModel.BindingId> names)
    {
        switch (pattern)
        {
            case Pattern.VarPattern varPattern:
                names.Add(varPattern.Binding);
                break;

            case Pattern.TuplePattern tuplePattern:
                foreach (var elem in tuplePattern.Elements)
                {
                    CollectPatternBindings(elem, names);
                }

                break;

            case Pattern.ListPattern listPattern:
                foreach (var elem in listPattern.Elements)
                {
                    CollectPatternBindings(elem, names);
                }

                break;

            case Pattern.UnConsPattern unConsPattern:
                CollectPatternBindings(unConsPattern.Head, names);
                CollectPatternBindings(unConsPattern.Tail, names);
                break;

            case Pattern.AsPattern asPattern:
                names.Add(asPattern.Binding);
                CollectPatternBindings(asPattern.Pattern, names);
                break;

            case Pattern.NamedPattern namedPattern:
                foreach (var arg in namedPattern.Arguments)
                {
                    CollectPatternBindings(arg, names);
                }

                break;

            case Pattern.AllPattern:
            case Pattern.UnitPattern:
            case Pattern.CharPattern:
            case Pattern.StringPattern:
            case Pattern.IntPattern:
            case Pattern.FloatPattern:
                break;

            default:
                throw new NotImplementedException(
                    $"{nameof(CollectPatternBindings)} does not handle pattern variant: {pattern.GetType().Name}");
        }
    }

}

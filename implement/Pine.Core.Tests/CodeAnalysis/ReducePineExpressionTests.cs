using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.Json;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Testing;
using System;
using System.IO;
using System.Linq;
using System.Text.Json;
using Xunit;

namespace Pine.Core.Tests.CodeAnalysis;

public class ReducePineExpressionTests
{
    private static readonly PineVMParseCache s_parseCache = new();

    [Fact]
    public void TryEvaluateExpressionIndependent_EvaluatesLiteral_ListAndLengthKernel()
    {
        // literal
        var lit = Expression.LitralInst(PineValue.Blob([1, 2]));

        ReducePineExpression.TryEvaluateExpressionIndependent(lit, s_parseCache)
            .IsOkOrNull().Should().Be(PineValue.Blob([1, 2]));

        // list of literals
        var list =
            Expression.ListInst(
                [
                Expression.LitralInst(PineValue.Blob([3])),
                Expression.LitralInst(PineValue.EmptyList)
                ]);

        var evalList = ReducePineExpression.TryEvaluateExpressionIndependent(list, s_parseCache).IsOkOrNull();

        (evalList is PineValue.ListValue).Should().BeTrue();

        var evalListItems = ((PineValue.ListValue)evalList!).Items;

        evalListItems.Length.Should().Be(2);

        // kernel length([x,y]) -> 2
        var lengthOfList =
            Expression.BuiltinInst(
                nameof(BuiltinFunction.length),
                list);

        var lengthValue =
            ReducePineExpression.TryEvaluateExpressionIndependent(lengthOfList, s_parseCache).IsOkOrNull();

        lengthValue.Should().Be(IntegerEncoding.EncodeSignedInteger(2));
    }

    [Fact]
    public void Reduce_expression_bottom_up_from_files()
    {
        var results =
            TestResultSummary.RunFileBasedTestCases(
                "ReduceExpressionBottomUp",
                caseDir =>
                {
                    var expressionJson = File.ReadAllText(Path.Combine(caseDir, "expression.json"));
                    var expression = EncodePineExpressionAsJson.SingleFromJsonString(expressionJson);

                    var expectedReducedJson =
                        File.ReadAllText(Path.Combine(caseDir, "expression-reduced.json")).TrimEnd();

                    var reduced =
                        ReducePineExpression.ReduceExpressionBottomUp(expression, s_parseCache);

                    var reducedJson = SerializeExpressionPretty(reduced).TrimEnd();

                    return (expected: expectedReducedJson, actual: reducedJson);
                },
                trimWhitespace: true);

        var summary = TestResultSummary.RenderSummary(results);

        results.Where(r => !r.Passed).Should().BeEmpty(summary);
    }

    [Theory]
    [MemberData(nameof(IntegerValuesIncludingInvalidEncoding))]
    public void Cancelling_identical_integer_terms_preserves_validation(PineValue operand)
    {
        var subtraction =
            Expression.BuiltinInst(
                nameof(BuiltinFunction.int_add),
                Expression.ListInst(
                    [
                    Expression.EnvironmentInstance,
                    Expression.BuiltinInst(
                        nameof(BuiltinFunction.int_mul),
                        Expression.ListInst(
                            [
                            Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(-1)),
                            Expression.EnvironmentInstance
                            ]))
                    ]));

        var reduced =
            ReducePineExpression.ReduceExpressionBottomUp(subtraction, s_parseCache);

        var interpreter = DirectInterpreter.WithoutEvalCaching(s_parseCache);

        var originalValue = interpreter.EvaluateExpressionDefault(subtraction, operand);
        var reducedValue = interpreter.EvaluateExpressionDefault(reduced, operand);

        reducedValue.Should().Be(originalValue);

        if (BuiltinFunction.SignedIntegerFromValueRelaxed(operand) is null)
            reducedValue.Should().Be(PineValue.EmptyList);

        else
            reducedValue.Should().Be(IntegerEncoding.EncodeSignedInteger(0));
    }

    public static TheoryData<PineValue> IntegerValuesIncludingInvalidEncoding =>
        [
            IntegerEncoding.EncodeSignedInteger(17),
            PineValue.Blob([4, 0, 17]),
            PineValue.EmptyList,
            PineValue.Blob([1])
        ];

    [Fact]
    public void Conditional_assumption_does_not_prove_unknown_singleton_integer()
    {
        var condition =
            Expression.BuiltinInst(
                nameof(BuiltinFunction.int_is_sorted_asc),
                Expression.ListInst(
                    [
                    Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(0)),
                    Expression.EnvironmentInstance
                    ]));

        var unknownInteger =
            Expression.BuiltinInst(
                nameof(BuiltinFunction.head),
                Expression.EnvironmentInstance);

        var singletonCheck =
            Expression.BuiltinInst(
                nameof(BuiltinFunction.int_is_sorted_asc),
                Expression.ListInst([unknownInteger]));

        var expression =
            Expression.ConditionalInst(
                condition,
                falseBranch: Expression.LitralInst(PineValue.EmptyList),
                trueBranch: singletonCheck);

        ReducePineExpression.ReduceExpressionBottomUp(expression, s_parseCache)
            .Should().Be(expression);
    }

    [Fact]
    public void False_branch_preserves_condition_value_that_may_not_be_boolean()
    {
        var condition =
            Expression.BuiltinInst(
                nameof(BuiltinFunction.int_is_sorted_asc),
                Expression.ListInst(
                    [
                    Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(0)),
                    Expression.EnvironmentInstance
                    ]));

        var expression =
            Expression.ConditionalInst(
                condition,
                falseBranch: condition,
                trueBranch: Expression.LitralInst(PineKernelValues.TrueValue));

        ReducePineExpression.ReduceExpressionBottomUp(expression, s_parseCache)
            .Should().Be(expression);
    }

    [Fact]
    public void TryEvaluateExpressionIndependent_ParseAndEval_WithLiteralArgs_EvaluatesInnerExpression()
    {
        // Build encoded expression value representing a simple literal
        var innerLiteral = Expression.LitralInst(PineValue.Blob([42]));
        var encodedValue = ExpressionEncoding.EncodeExpressionAsValue(innerLiteral);

        var parseAndEval =
            new Expression.Eval(
                encoded: Expression.LitralInst(encodedValue),
                environment: Expression.LitralInst(PineValue.EmptyList));

        var result = ReducePineExpression.TryEvaluateExpressionIndependent(parseAndEval, s_parseCache);

        result.IsOkOrNull().Should().Be(PineValue.Blob([42]));
    }

    [Fact]
    public void Equal_single_field_tags_specializes_literal_eval_and_unwraps_literal()
    {
        var tag = PineValue.Blob([1]);
        var falseInner = Expression.LitralInst(PineValue.Blob([2]));
        var trueInner = Expression.LitralInst(PineValue.Blob([3]));

        var wrappedBody =
            Expression.ConditionalInst(
                Expression.EnvironmentInstance,
                falseBranch: Tagged(tag, falseInner),
                trueBranch: Tagged(tag, trueInner));

        var eval =
            new Expression.Eval(
                Expression.LitralInst(ExpressionEncoding.EncodeExpressionAsValue(wrappedBody)),
                Expression.EnvironmentInstance);

        var equality =
            Expression.BuiltinInst(
                nameof(BuiltinFunction.equal),
                Expression.ListInst(
                    [
                    eval,
                    Expression.LitralInst(
                        PineValue.List(
                            [
                            tag,
                            PineValue.List([PineValue.Blob([4])])
                            ]))
                    ]));

        var reduced =
            ReducePineExpression.SearchForExpressionReduction(
                equality,
                envConstraintId: null,
                s_parseCache);

        var reducedEqual = reduced.Should().BeOfType<Expression.Builtin>().Subject;
        var reducedArguments = reducedEqual.Input.Should().BeOfType<Expression.List>().Subject;
        var specializedEval = reducedArguments.Items[0].Should().BeOfType<Expression.Eval>().Subject;
        var specializedEncoding = specializedEval.Encoded.Should().BeOfType<Expression.Litral>().Subject;

        var specializedBody =
            s_parseCache.ParseExpression(specializedEncoding.Value)
            .Extract(error => throw new Exception(error));

        specializedBody.Should().Be(
            Expression.ConditionalInst(
                Expression.EnvironmentInstance,
                falseBranch: falseInner,
                trueBranch: trueInner));

        reducedArguments.Items[1].Should().Be(
            Expression.LitralInst(PineValue.Blob([4])));
    }

    [Fact]
    public void Equal_flat_single_field_tags_unwraps_inner_values()
    {
        var marker = PineValue.Blob([1]);
        var tag = PineValue.Blob([2]);
        var leftInner = Expression.EnvironmentInstance;
        var rightInner = Expression.LitralInst(PineValue.Blob([3]));

        var equality =
            Expression.BuiltinInst(
                nameof(BuiltinFunction.equal),
                Expression.ListInst(
                    [
                    FlatTagged(marker, tag, leftInner),
                    FlatTagged(marker, tag, rightInner)
                    ]));

        ReducePineExpression.SearchForExpressionReduction(
            equality,
            envConstraintId: null,
            s_parseCache)
            .Should().Be(
            Expression.BuiltinInst(
                nameof(BuiltinFunction.equal),
                Expression.ListInst([leftInner, rightInner])));
    }

    [Fact]
    public void Equal_search_uses_distinct_values_from_environment_constraint()
    {
        var firstItem =
            Expression.BuiltinInst(nameof(BuiltinFunction.head), Expression.EnvironmentInstance);

        var equality =
            Expression.BuiltinInst(
                nameof(BuiltinFunction.equal),
                Expression.ListInst([firstItem, Expression.LitralInst(PineValue.Blob([42]))]));

        var constraint = PineValueClass.Create([new([0], PineValue.Blob([43]))]);

        ReducePineExpression.SearchForExpressionReduction(equality, constraint, s_parseCache)
            .Should().Be(Expression.LitralInst(PineKernelValues.FalseValue));

        ReducePineExpression.SearchForExpressionReduction(equality, envConstraintId: null, s_parseCache)
            .Should().BeNull();
    }

    [Fact]
    public void Equal_single_field_tags_does_not_rewrite_different_tags()
    {
        var equality =
            Expression.BuiltinInst(
                nameof(BuiltinFunction.equal),
                Expression.ListInst(
                    [
                    Tagged(PineValue.Blob([1]), Expression.EnvironmentInstance),
                    Tagged(PineValue.Blob([2]), Expression.EnvironmentInstance)
                    ]));

        ReducePineExpression.SearchForExpressionReduction(
            equality,
            envConstraintId: null,
            s_parseCache)
            .Should().BeNull();
    }

    [Fact]
    public void Equal_flat_single_field_tags_does_not_rewrite_different_markers()
    {
        var tag = PineValue.Blob([1]);

        var equality =
            Expression.BuiltinInst(
                nameof(BuiltinFunction.equal),
                Expression.ListInst(
                    [
                    FlatTagged(PineValue.Blob([2]), tag, Expression.EnvironmentInstance),
                    FlatTagged(PineValue.Blob([3]), tag, Expression.EnvironmentInstance)
                    ]));

        ReducePineExpression.SearchForExpressionReduction(
            equality,
            envConstraintId: null,
            s_parseCache)
            .Should().BeNull();
    }

    [Fact]
    public void Equal_single_field_tags_does_not_rewrite_mixed_encodings()
    {
        var tag = PineValue.Blob([1]);

        var equality =
            Expression.BuiltinInst(
                nameof(BuiltinFunction.equal),
                Expression.ListInst(
                    [
                    Tagged(tag, Expression.EnvironmentInstance),
                    FlatTagged(PineValue.Blob([2]), tag, Expression.EnvironmentInstance)
                    ]));

        ReducePineExpression.SearchForExpressionReduction(
            equality,
            envConstraintId: null,
            s_parseCache)
            .Should().BeNull();
    }

    [Fact]
    public void Equal_single_field_tags_does_not_rewrite_nonuniform_conditional()
    {
        var tag = PineValue.Blob([1]);

        var conditional =
            Expression.ConditionalInst(
                Expression.EnvironmentInstance,
                falseBranch: Tagged(tag, Expression.EnvironmentInstance),
                trueBranch: Expression.EnvironmentInstance);

        var equality =
            Expression.BuiltinInst(
                nameof(BuiltinFunction.equal),
                Expression.ListInst(
                    [
                    conditional,
                    Tagged(tag, Expression.EnvironmentInstance)
                    ]));

        ReducePineExpression.SearchForExpressionReduction(
            equality,
            envConstraintId: null,
            s_parseCache)
            .Should().BeNull();
    }

    private static Expression Tagged(PineValue tag, Expression inner) =>
        Expression.ListInst(
            [
            Expression.LitralInst(tag),
            Expression.ListInst([inner])
            ]);

    private static Expression FlatTagged(PineValue marker, PineValue tag, Expression inner) =>
        Expression.ListInst(
            [
            Expression.LitralInst(marker),
            Expression.LitralInst(tag),
            inner
            ]);

    [Fact]
    public void Independent_evaluation_internal_result_is_a_value_type()
    {
        typeof(ReducePineExpression.ValueEvalResult).IsValueType.Should().BeTrue();
    }

    [Fact]
    public void Independent_evaluation_internal_path_does_not_allocate_for_recursive_labels()
    {
        Expression expression = Expression.LitralInst(PineValue.BlobSingleByte(42));

        for (var i = 0; i < 100; ++i)
            expression = new Expression.Label("label", expression);

        for (var i = 0; i < 10; ++i)
            _ = ReducePineExpression.TryEvalIndependent(expression, s_parseCache);

        var allocatedBefore = GC.GetAllocatedBytesForCurrentThread();

        ReducePineExpression.ValueEvalResult result = default;

        for (var i = 0; i < 100; ++i)
        {
            result =
                ReducePineExpression.TryEvalIndependent(
                    expression,
                    s_parseCache);
        }

        var allocatedBytes =
            GC.GetAllocatedBytesForCurrentThread() - allocatedBefore;

        GC.KeepAlive(result.Value);

        result.Value.Should().Be(PineValue.BlobSingleByte(42));
        allocatedBytes.Should().Be(0);
    }

    [Fact]
    public void Independent_evaluation_internal_path_does_not_allocate_for_cached_eval()
    {
        var expectedValue = PineValue.BlobSingleByte(43);

        var evalExpression =
            new Expression.Eval(
                encoded:
                Expression.LitralInst(
                    ExpressionEncoding.EncodeExpressionAsValue(
                        Expression.LitralInst(expectedValue))),
                environment: Expression.LitralInst(PineValue.EmptyList));

        for (var i = 0; i < 10; ++i)
            _ = ReducePineExpression.TryEvalIndependent(evalExpression, s_parseCache);

        var allocatedBefore = GC.GetAllocatedBytesForCurrentThread();

        ReducePineExpression.ValueEvalResult result = default;

        for (var i = 0; i < 100; ++i)
        {
            result =
                ReducePineExpression.TryEvalIndependent(
                    evalExpression,
                    s_parseCache);
        }

        var allocatedBytes =
            GC.GetAllocatedBytesForCurrentThread() - allocatedBefore;

        GC.KeepAlive(result.Value);

        result.Value.Should().Be(expectedValue);
        allocatedBytes.Should().Be(0);
    }

    [Fact]
    public void Transform_ReplacingEnvironmentWithLiteral_RemovesEnvAndReportsNoReference()
    {
        var expr =
            Expression.ListInst(
                [
                Expression.EnvironmentInstance,

                Expression.BuiltinInst(
                    nameof(BuiltinFunction.head),
                    Expression.LitralInst(
                        PineValue.List(
                            [
                            PineValue.Blob([1])
                            ])))
                ]);

        var (mapped, referencesOriginalEnv) =
            ReducePineExpression.TransformPineExpressionWithOptionalReplacement(
                e => e is Expression.Environment ? Expression.LitralInst(PineValue.EmptyList) : null,
                expr);

        referencesOriginalEnv.Should().BeFalse();

        // Ensure no Environment nodes remain
        foreach (var node in Expression.EnumerateSelfAndDescendants(mapped))
        {
            (node is Expression.Environment).Should().BeFalse();
        }
    }

    [Fact]
    public void TryInferListLengthLowerBounds_SkipConst_OnLiteralList_ReturnsLowerBound()
    {
        var list =
            Expression.LitralInst(
                PineValue.List(
                    [
                    PineValue.Blob([1]),
                    PineValue.Blob([2]),
                    PineValue.Blob([3]),
                    PineValue.Blob([4]),
                    PineValue.Blob([5])
                    ]));

        var skip =
            Expression.BuiltinInst(
                nameof(BuiltinFunction.skip),
                Expression.ListInst(
                    [
                    Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(2)),
                    list
                    ]));

        var dummyClass = PineValueClass.CreateEquals(PineValue.EmptyList);

        var bounds = ReducePineExpression.EnumerateInferListLengthBounds(skip, dummyClass, s_parseCache).ToArray();

        bounds.Select(b => b.lower).Should().Contain(3);
    }

    [Fact]
    public void IsKnownBooleanExpression_returns_true_for_Boolean_literals_and_predicate_kernels()
    {
        // Literals: TrueValue / FalseValue
        ReducePineExpression
            .IsKnownBooleanExpression(Expression.LitralInst(PineKernelValues.TrueValue))
            .Should().BeTrue();

        ReducePineExpression
            .IsKnownBooleanExpression(Expression.LitralInst(PineKernelValues.FalseValue))
            .Should().BeTrue();

        // Predicate kernels
        ReducePineExpression
            .IsKnownBooleanExpression(
            Expression.BuiltinInst(
                nameof(BuiltinFunction.equal),
                Expression.ListInst(
                    [
                    Expression.EnvironmentInstance,
                    Expression.LitralInst(PineValue.Blob([7])),
                    ])))
            .Should().BeTrue();

        ReducePineExpression
            .IsKnownBooleanExpression(
            Expression.BuiltinInst(
                nameof(BuiltinFunction.int_is_sorted_asc),
                Expression.LitralInst(PineValue.EmptyList)))
            .Should().BeTrue();
    }

    [Fact]
    public void IsKnownBooleanExpression_returns_false_for_environment_and_non_predicate_kernels()
    {
        // Environment access: not provably Boolean.
        ReducePineExpression
            .IsKnownBooleanExpression(Expression.EnvironmentInstance)
            .Should().BeFalse();

        // skip[1, 2] reduces to a literal byte sequence [0x02] whose bytes match
        // PineKernelValues.FalseValue, but the value semantically represents the
        // integer 2, not Boolean false. The literal must therefore not be treated
        // as Boolean here. (Note: a Literal whose Value compares-equal to
        // FalseValue is, however, accepted - that is the only case where the
        // ambiguous bit pattern can safely be treated as Boolean, since the
        // calling reduction is the one that produced the ambiguity.)
        ReducePineExpression
            .IsKnownBooleanExpression(
            Expression.BuiltinInst(
                nameof(BuiltinFunction.skip),
                Expression.ListInst(
                    [
                    Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(1)),
                    Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(2)),
                    ])))
            .Should().BeFalse();

        // Arithmetic: not Boolean.
        ReducePineExpression
            .IsKnownBooleanExpression(
            Expression.BuiltinInst(
                nameof(BuiltinFunction.int_add),
                Expression.LitralInst(PineValue.EmptyList)))
            .Should().BeFalse();
    }

    [Fact]
    public void Reduce_does_not_flip_branches_when_equal_compares_against_byte_2_with_non_Boolean_operand()
    {
        // Conditional( equal[ skip[1, n], skip[1, 2] ], trueBranch, falseBranch )
        //
        // skip[1, 2] reduces to a literal [0x02] which is byte-identical to
        // PineKernelValues.FalseValue. A naive reducer would treat this as
        // "equal to False" and flip the branches, even though the other operand
        // (skip[1, n]) is a byte sequence that may or may not be Boolean.
        //
        // After the fix, this reduction is gated on the other operand being a
        // known-Boolean expression, so the conditional is preserved.

        var nibble =
            Expression.BuiltinInst(
                nameof(BuiltinFunction.skip),
                Expression.ListInst(
                    [
                    Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(1)),
                    Expression.EnvironmentInstance,
                    ]));

        var byteLiteralTwo = Expression.LitralInst(PineValue.Blob([0x02]));

        var conditional =
            Expression.ConditionalInst(
                condition:
                Expression.BuiltinInst(
                    nameof(BuiltinFunction.equal),
                    Expression.ListInst([nibble, byteLiteralTwo])),
                falseBranch: Expression.LitralInst(PineValue.Blob([0x07])),
                trueBranch: Expression.LitralInst(PineValue.Blob([0x09])));

        var reduced =
            ReducePineExpression.ReduceExpressionBottomUp(conditional, s_parseCache);

        // The conditional must remain a Conditional whose condition is still the
        // equal-application; the branches must be unchanged.
        var reducedConditional = reduced.Should().BeOfType<Expression.Conditional>().Subject;

        reducedConditional.Condition.Should().BeOfType<Expression.Builtin>()
            .Which.Function.Should().Be(nameof(BuiltinFunction.equal));

        reducedConditional.TrueBranch.Should().BeOfType<Expression.Litral>()
            .Which.Value.Should().Be(PineValue.Blob([0x09]));

        reducedConditional.FalseBranch.Should().BeOfType<Expression.Litral>()
            .Which.Value.Should().Be(PineValue.Blob([0x07]));
    }

    private static string SerializeExpressionPretty(Expression expression)
    {
        var options = EncodePineExpressionAsJson.BuildJsonSerializerOptions();
        options.WriteIndented = true;
        return JsonSerializer.Serialize(expression, options);
    }
}

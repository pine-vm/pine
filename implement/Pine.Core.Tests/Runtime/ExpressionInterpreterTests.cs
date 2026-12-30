using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Runtime.IntermediateVM;
using Pine.Core.Tests.Testing;
using System.Collections.Generic;
using Xunit;

namespace Pine.Core.Tests.Runtime;

public class ExpressionInterpreterTests
{
    [Fact]
    public void Head_after_skip_matches_generic_builtins_on_blobs_and_lists()
    {
        var interpreter = ExpressionInterpreter.WithoutEvalCaching(new PineVMParseCache());
        var blob = PineValue.Blob(new byte[] { 65, 66 });
        var list = PineValue.List(PineValue.EmptyBlob, blob);

        PineValue[] counts =
            [
            IntegerEncoding.EncodeSignedInteger(-1),
            IntegerEncoding.EncodeSignedInteger(0),
            IntegerEncoding.EncodeSignedInteger(1),
            IntegerEncoding.EncodeSignedInteger(2),
            IntegerEncoding.EncodeSignedInteger(System.Numerics.BigInteger.One << 80),
            PineValue.EmptyList
            ];

        foreach (var count in counts)
        {
            var expression =
                Expression.BuiltinInst(
                    "head",
                    Expression.BuiltinInst(
                        "skip",
                        Expression.ListInst([Expression.LitralInst(count), Expression.EnvironmentInstance])));

            foreach (var input in new[] { blob, list, PineValue.EmptyBlob, PineValue.EmptyList })
            {
                var expected = interpreter.EvaluateBuiltinExpressionGeneric(input, expression);
                interpreter.EvaluateExpressionDefault(expression, input).Should().Be(expected);
            }
        }
    }

    [Fact]
    public void Direct_counters_include_recursive_kinds_but_only_one_external_entry()
    {
        var expression =
            new Expression.Label(
                "root",
                Expression.ListInst(
                    [
                    Expression.LitralInst(PineValue.EmptyList),
                    Expression.EnvironmentInstance,
                    new Expression.Conditional(
                        condition: Expression.LitralInst(PineKernelValues.TrueValue),
                        trueBranch:
                        Expression.BuiltinInst(
                            nameof(BuiltinFunction.length),
                            Expression.ListInst(
                                [
                                Expression.LitralInst(PineValue.EmptyList),
                                Expression.EnvironmentInstance
                                ])),
                        falseBranch: new Expression.Eval(Expression.EnvironmentInstance, Expression.EnvironmentInstance))
                    ]));

        var interpreter = ExpressionInterpreter.WithoutEvalCaching(new PineVMParseCache());
        interpreter.EvaluateExpression(expression, PineValue.EmptyList).IsOkOrNull().Should().NotBeNull();

        EvalWorkCountersFormatting.FormatCounts(interpreter.Counters).ShouldBeWithDiff(
            """
            InvocationCount: 0
            BuildListCount: 2
            BuildListItemCount: 5
            LoopIterationCount: 0
            InstructionCount: 0
            PhysicalDispatchCount: 0
            SlotCopyCount: 0
            FrameCount: 0
            FrameSlotCount: 0
            LogicalFrameSlotCount: 0
            ArgumentSlotCount: 0
            PhysicalListBuildCount: 0
            ReifiedListBuildCount: 0
            MergeCheckCount: 0
            MergeReuseCount: 0
            ListReuseCheckCount: 0
            ListReuseCount: 0
            DeferredTemplateValueAllocationCount: 0
            TemplateDirectInvocationCount: 0
            DeferredTemplateValueMaterializationCount: 0
            TemplateConsolidatedEvalCount: 0
            ExpressionInterpreterInvocationCount: 1
            ExpressionInterpreterExpressionCount: 10
            ExpressionInterpreterLiteralCount: 3
            ExpressionInterpreterListCount: 2
            ExpressionInterpreterEvalCount: 0
            ExpressionInterpreterBuiltinCount: 1
            ExpressionInterpreterConditionalCount: 1
            ExpressionInterpreterEnvironmentCount: 2
            """);
    }

    [Theory]
    [InlineData(1)]
    [InlineData(20)]
    public void Specialized_direct_entry_count_is_independent_of_tree_depth(int depth)
    {
        var expression = Expression.ListInst([Expression.EnvironmentInstance]);

        for (var i = 1; i < depth; ++i)
            expression = Expression.ListInst([expression]);

        var interpreter = ExpressionInterpreter.WithoutEvalCaching(new PineVMParseCache());
        interpreter.EvaluateListExpression(expression, PineValue.EmptyList);
        interpreter.Counters.ExpressionInterpreterInvocationCount.Should().Be(1);
        interpreter.Counters.ExpressionInterpreterExpressionCount.Should().Be(depth + 1);
        interpreter.Counters.BuildListItemCount.Should().Be(depth);
    }

    [Fact]
    public void Direct_eval_cache_hits_count_the_work_performed_not_the_cached_body()
    {
        var target = Expression.ListInst([Expression.EnvironmentInstance, Expression.LitralInst(PineValue.EmptyList)]);

        var expression =
            new Expression.Eval(
                Expression.LitralInst(ExpressionEncoding.EncodeExpressionAsValue(target)),
                Expression.LitralInst(PineValue.EmptyList));

        var interpreter = ExpressionInterpreter.WithLocalEvalCache(new PineVMParseCache());
        interpreter.EvaluateParseAndEvalExpression(expression, PineValue.EmptyList);
        var first = interpreter.Counters;
        interpreter.EvaluateExpressionDefault(expression, PineValue.EmptyList);
        var second = EvalWorkCounters.Subtract(interpreter.Counters, first);
        first.ExpressionInterpreterExpressionCount.Should().Be(6);
        first.BuildListItemCount.Should().Be(2);
        second.ExpressionInterpreterInvocationCount.Should().Be(1);
        second.ExpressionInterpreterExpressionCount.Should().Be(3);
        second.ExpressionInterpreterEvalCount.Should().Be(1);
        second.ExpressionInterpreterLiteralCount.Should().Be(2);
        second.BuildListItemCount.Should().Be(0);
    }

    [Fact]
    public void Direct_interpreter_substitutes_once_without_replay()
    {
        var interpreter = ExpressionInterpreter.WithoutEvalCaching(new PineVMParseCache());

        var invalid =
            new Expression.Eval(
                Expression.LitralInst(PineValue.EmptyList),
                Expression.LitralInst(PineValue.EmptyList));

        interpreter.EvaluateExpressionDefault(invalid, PineValue.EmptyList).Should().Be(PineValue.EmptyList);
        interpreter.Counters.ExpressionInterpreterInvocationCount.Should().Be(1);
        interpreter.Counters.ExpressionInterpreterExpressionCount.Should().Be(4);
        interpreter.Counters.ExpressionInterpreterEvalCount.Should().Be(1);
    }

    [Fact]
    public void Evaluate_populates_eval_cache()
    {
        var targetExpression = Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(42));

        var expression =
            new Expression.Eval(
                Expression.LitralInst(ExpressionEncoding.EncodeExpressionAsValue(targetExpression)),
                Expression.EmptyList);

        var evalCache = new Dictionary<ExpressionInterpreter.EvalCacheEntryKey, PineValue>();

        var interpreter =
            ExpressionInterpreter.WithSharedEvalCache(new PineVMParseCache(), evalCache);

        interpreter.EvaluateExpressionDefault(expression, PineValue.EmptyList)
            .Should().Be(IntegerEncoding.EncodeSignedInteger(42));

        evalCache.Should().ContainSingle();

        var cacheKey = evalCache.Keys.Should().ContainSingle().Which;
        var replacementResult = IntegerEncoding.EncodeSignedInteger(99);
        evalCache[cacheKey] = replacementResult;

        interpreter.EvaluateExpressionDefault(expression, PineValue.EmptyList)
            .Should().Be(replacementResult);
    }
}

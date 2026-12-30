using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Encodings;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using System.Numerics;
using Xunit;

using Catalog = Pine.Core.Runtime.InternalExpression.Expression;
using Value = Pine.Core.Internal.PineValueInProcess;

namespace Pine.Core.Tests.Runtime;

public class ValueInterpreterFusionTests
{
    private static readonly Expression s_env = Expression.EnvironmentInstance;

    private static Expression Integer(BigInteger number) =>
        Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(number));

    private static Expression Pair(string name, Expression left, Expression right) =>
        Expression.BuiltinInst(name, Expression.ListInst([left, right]));

    private static Value Program(Expression expression) =>
        Value.Create(ExpressionEncoding2026.EncodeExpressionAsValue(expression));

    private static void Check(Expression expression, PineValue environment, int nodes = 3)
    {
        var code = Program(expression);
        var input = Value.Create(environment);
        var decoded = ExpressionInterpreter.WithoutEvalCaching(new PineVMParseCache());
        var expected = decoded.EvaluateExpressionDefault(expression, environment);

        var reference = ValueInterpreter.Reference.Evaluate(code, input, out var baseline);
        reference.Evaluate().Should().Be(expected);
        baseline.LocalFusions.Should().Be(0);
        baseline.Substitutions.Should().Be(0);

        var optimized = new ValueInterpreter().Evaluate(code, input, out var work);
        optimized.Evaluate().Should().Be(expected);
        work.LocalFusions.Should().Be(1);
        work.Nodes.Should().Be(nodes);
    }

    [Fact]
    public void Comparisons_recognize_only_the_canonical_product_and_offset()
    {
        var huge = BigInteger.One << 140;

        foreach (var strict in new[] { true, false })
        {
            foreach (var number in new[] { -huge, -1, 0, huge })
            {
                var expression = Catalog.IntegerComparison.CallWith(s_env, Integer(number), strict);
                Check(expression, PineValue.EmptyList);
                Check(expression, PineValue.Blob([2, 0]));
                Check(expression, IntegerEncoding.EncodeSignedInteger(number));
                Check(expression, IntegerEncoding.EncodeSignedInteger(number - 1));
                Check(expression, IntegerEncoding.EncodeSignedInteger(number + 1));
            }
        }

        var product = Pair("int_mul", s_env, Integer(-2));
        var other = Expression.BuiltinInst("head", Pair("int_add", product, Integer(3)));
        var result = new ValueInterpreter().Evaluate(Program(other), Value.CreateInteger(2), out var work);
        result.Evaluate().Should().Be(PineKernelValues.FalseValue);
        work.Nodes.Should().BeGreaterThan(3);
    }

    [Fact]
    public void Length_tests_preserve_structural_equality_and_prefix_checks_preserve_sequence_kind()
    {
        var blob = PineValue.Blob([1, 2, 3]);
        var prefix = PineValue.Blob([1, 2]);
        var length = Expression.BuiltinInst("length", s_env);
        var noncanonical = Expression.LitralInst(PineValue.Blob([4, 0, 3]));

        Check(Pair("equal", length, Integer(3)), blob);
        Check(Pair("equal", noncanonical, length), blob);
        Check(Catalog.PrefixCheck.CallWith(s_env, Expression.LitralInst(prefix)), blob, nodes: 2);
        Check(Catalog.PrefixCheck.CallWith(Expression.LitralInst(blob), s_env), prefix);
        Check(Catalog.PrefixCheck.CallWith(s_env, s_env), PineValue.List([blob, prefix]));
        Check(Catalog.PrefixCheck.CallWith(s_env, Expression.LitralInst(PineValue.EmptyList)), blob, nodes: 2);

        var truncated = Pair("take", Integer(1), s_env);
        var other = Pair("equal", truncated, Expression.LitralInst(prefix));
        var result = new ValueInterpreter().Evaluate(Program(other), Value.Create(blob), out var work);
        result.Evaluate().Should().Be(PineKernelValues.FalseValue);
        work.LocalFusions.Should().Be(2);
    }

    [Fact]
    public void Head_skip_preserves_empty_blob_and_handles_huge_counts_on_deferred_slices()
    {
        var blob = PineValue.Blob([1, 2, 3]);
        var huge = BigInteger.One << 140;
        var source = Value.Skip(1, Value.Create(blob));

        foreach (var number in new[] { -huge, -1, 0, 1, 2, huge })
        {
            var expression = Expression.BuiltinInst("head", Pair("skip", Integer(number), s_env));
            Check(expression, blob);
            Check(expression, PineValue.List([blob]));

            var expected =
                ValueInterpreter.Reference.Evaluate(Program(expression), Value.Create(PineValue.Blob([2, 3])));

            var result = new ValueInterpreter().Evaluate(Program(expression), source);
            result.Evaluate().Should().Be(expected.Evaluate());
        }

        Check(Expression.BuiltinInst("head", Pair("skip", s_env, s_env)), PineValue.EmptyList);
    }

    [Fact]
    public void Substitutions_and_local_fusions_are_independent()
    {
        var body = Value.Create(Catalog.EqualAnyBody.Instance.Encoded);
        var environment = Value.CreateList([body, Value.EmptyList, Value.CreateList1(Value.EmptyList)]);

        foreach (var substitutions in new[] { false, true })
        {
            foreach (var fusions in new[] { false, true })
            {
                var interpreter =
                    substitutions
                    ?
                    new ValueInterpreter(enableLocalFusions: fusions)
                    :
                    new ValueInterpreter(null, fusions);

                var result = interpreter.Evaluate(body, environment, out var work);
                result.Evaluate().Should().Be(PineKernelValues.TrueValue);
                work.Substitutions.Should().Be(substitutions ? 1 : 0);
                (work.LocalFusions > 0).Should().Be(!substitutions && fusions);
            }
        }
    }
}

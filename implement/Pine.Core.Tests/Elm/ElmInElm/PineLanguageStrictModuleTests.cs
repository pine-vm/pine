using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.Elm.ElmInElm;
using Pine.Core.Encodings;
using Pine.Core.Files;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Tests.Elm.ElmCompilerInDotnet.CoreLibraryModule;
using Pine.Core.Tests.Runtime;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Numerics;
using System.Text;
using Xunit;

namespace Pine.Core.Tests.Elm.ElmInElm;

public class PineLanguageStrictModuleTests
{
    private static readonly Lazy<IReadOnlyDictionary<string, PineValue>> s_functions =
        new(CompileFunctions);

    [Fact]
    public void PineLanguageStrict_roundtrips_and_evaluates_every_expression_variant()
    {
        var literal = Expression.LitralInst(PineValue.Blob([1, 2, 255]));
        var environment = PineValue.List([PineValue.Blob([17]), PineValue.EmptyList]);
        var inner = Expression.BuiltinInst("head", Expression.EnvironmentInstance);

        Expression[] expressions =
            [
                literal,
                Expression.EmptyList,
                Expression.ListInst([literal, Expression.EnvironmentInstance]),
                Expression.BuiltinInst("length", Expression.EnvironmentInstance),
                Expression.ConditionalInst(
                    Expression.LitralInst(PineKernelValues.TrueValue),
                    Expression.EmptyList,
                    literal),
                Expression.EnvironmentInstance,
                new Expression.Eval(
                    Expression.LitralInst(ExpressionEncoding2026.EncodeExpressionAsValue(inner)),
                    Expression.EnvironmentInstance),
                new Expression.Label(PineValue.List([PineValue.EmptyBlob, environment]), inner)
            ];

        var oracle = ExpressionInterpreter.WithoutEvalCaching(new PineVMParseCache());

        foreach (var expression in expressions)
        {
            var encoded = ExpressionEncoding2026.EncodeExpressionAsValue(expression);

            Invoke("roundtrip", encoded).Extract(error => throw new Exception(error))
                .Should().Be(encoded);

            Invoke("evaluate", encoded, environment).Extract(error => throw new Exception(error))
                .Should().Be(
                oracle.EvaluateExpression(expression, environment)
                .Extract(error => throw new Exception(error)));
        }
    }

    [Fact]
    public void PineLanguageStrict_builtins_match_the_DotNet_reference()
    {
        Func<BigInteger, PineValue> integer = IntegerEncoding.EncodeSignedInteger;
        var large = integer(BigInteger.One << 128);
        var sequence = PineValue.Blob([18, 52]);
        var pair = PineValue.List([PineValue.Blob([255, 170]), PineValue.Blob([15])]);

        (string function, PineValue input)[] examples =
            [
                ("equal", pair),
                ("length", sequence),
                ("head", sequence),
                ("skip", PineValue.List([integer(1), sequence])),
                ("take", PineValue.List([integer(1), sequence])),
                ("reverse", sequence),
                ("concat", PineValue.List([PineValue.EmptyList, sequence, sequence])),
                ("int_add", PineValue.List([large, large])),
                ("int_mul", PineValue.List([large, integer(-3)])),
                ("bit_and", pair),
                ("bit_or", pair),
                ("bit_xor", pair),
                ("bit_not", sequence),
                ("bit_shift_left", PineValue.List([integer(4), sequence])),
                ("bit_shift_right", PineValue.List([integer(4), sequence])),
                ("bit_shift_left", PineValue.List([large, sequence])),
                ("bit_shift_right", PineValue.List([integer(-9), sequence])),
                ("skip", PineValue.List([large, sequence])),
                ("take", PineValue.List([large, sequence])),
                ("concat", PineValue.List([sequence, pair, sequence]))
            ];

        foreach (var (function, input) in examples)
        {
            var expression = Expression.BuiltinInst(function, Expression.LitralInst(input));

            Invoke("evaluate", ExpressionEncoding2026.EncodeExpressionAsValue(expression), PineValue.EmptyList)
                .Extract(error => throw new Exception(error))
                .Should().Be(BuiltinFunction.ApplyFunctionGeneric(function, input), function);
        }
    }

    [Theory]
    [InlineData("negate")]
    [InlineData("int_is_sorted_asc")]
    public void PineLanguageStrict_treats_removed_builtins_as_malformed_code(string name)
    {
        PineValue input = name is "negate" ? PineKernelValues.TrueValue : PineValue.EmptyList;
        var expression = Expression.BuiltinInst(name, Expression.LitralInst(input));
        var encoded = ExpressionEncoding2026.EncodeExpressionAsValue(expression);

        Invoke("evaluate", encoded, PineValue.EmptyList)
            .Extract(error => throw new Exception(error)).Should().Be(PineValue.EmptyList);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void PineLanguageStrict_evaluates_integer_comparisons(bool strict)
    {
        var large = BigInteger.One << 128;

        foreach (var left in new[] { -large, BigInteger.Zero, large })
        {
            foreach (var right in new[] { -large, BigInteger.Zero, large })
            {
                var expression =
                    Pine.Core.Runtime.InternalExpression.Expression.IntegerComparison.CallWith(
                        Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(left)),
                        Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(right)),
                        strict);

                Invoke("evaluate", ExpressionEncoding2026.EncodeExpressionAsValue(expression), PineValue.EmptyList)
                    .Extract(error => throw new Exception(error))
                    .Should().Be(BuiltinFunction.ValueFromBool(strict ? left > right : left >= right));
            }
        }
    }

    [Fact]
    public void PineLanguageStrict_roundtrips_malformed_code_and_substitutes_at_each_node()
    {
        PineValue[] malformed =
            [
                PineValue.EmptyBlob,
                PineValue.EmptyList,
                PineValue.List([StringEncoding.ValueFromString("Litral")]),
                PineValue.List([StringEncoding.ValueFromString("Environment"), PineValue.EmptyList]),
                ExpressionEncoding2024.EncodeExpressionAsValue(Expression.EnvironmentInstance),
                PineValue.List(
                    [
                    StringEncoding.ValueFromString("Builtin"),
                    StringEncoding.ValueFromString("or"),
                    PineValue.EmptyBlob
                    ])
            ];

        foreach (var encoded in malformed)
        {
            Invoke("roundtrip", encoded).IsOkOrNull().Should().Be(encoded);
            Invoke("evaluate", encoded, PineKernelValues.TrueValue).IsOkOrNull().Should().Be(PineValue.EmptyList);
        }

        var crash =
            new Expression.Eval(
                Expression.LitralInst(PineValue.EmptyBlob),
                Expression.EnvironmentInstance);

        var lazy =
            Expression.ConditionalInst(
                Expression.LitralInst(PineKernelValues.TrueValue),
                crash,
                Expression.EnvironmentInstance);

        var environment = PineValue.Blob([42]);

        Invoke("evaluate", ExpressionEncoding2026.EncodeExpressionAsValue(lazy), environment)
            .Extract(error => throw new Exception(error))
            .Should().Be(environment);

        Invoke("evaluate", ExpressionEncoding2026.EncodeExpressionAsValue(crash), environment)
            .IsOkOrNull().Should().Be(PineValue.EmptyList);

        var trueCode =
            ExpressionEncoding2026.EncodeExpressionAsValue(Expression.LitralInst(PineKernelValues.TrueValue));

        var environmentCode = ExpressionEncoding2026.EncodeExpressionAsValue(Expression.EnvironmentInstance);

        var conditional =
            PineValue.List(
                [
                StringEncoding.ValueFromString("Conditional"),
                trueCode,
                PineValue.EmptyBlob,
                environmentCode
                ]);

        var list = PineValue.List([StringEncoding.ValueFromString("List"), PineValue.EmptyBlob, environmentCode]);

        var length =
            PineValue.List([StringEncoding.ValueFromString("Builtin"), StringEncoding.ValueFromString("length"), list]);

        Invoke("roundtrip", conditional).IsOkOrNull().Should().Be(conditional);
        Invoke("evaluate", conditional, environment).IsOkOrNull().Should().Be(environment);
        Invoke("evaluate", length, environment).IsOkOrNull().Should().Be(IntegerEncoding.EncodeSignedInteger(2));

        Invoke("evaluate", list, environment).IsOkOrNull().Should().Be(
            PineValue.List([PineValue.EmptyList, environment]));

        var malformedCondition =
            PineValue.List(
                [
                StringEncoding.ValueFromString("Conditional"),
                PineValue.EmptyBlob,
                environmentCode,
                trueCode
                ]);

        Invoke("evaluate", malformedCondition, environment).IsOkOrNull().Should().Be(environment);
    }

    private static Result<string, PineValue> Invoke(string function, params PineValue[] arguments)
    {
        var result =
            CoreLibraryTestHelper.ApplyGenericPine(
                s_functions.Value[function],
                [.. arguments.Select(PineLanguageValueEncoding.Encode)]);

        var decoded = PineLanguageValueEncoding.Decode(result);

        if (function is "evaluate" && decoded.IsOkOrNull() is { } expected)
            ValueInterpreterDifferentialTests.Check(arguments[0], arguments[1], expected);

        return decoded;
    }

    private static IReadOnlyDictionary<string, PineValue> CompileFunctions()
    {
        const string adapter =
            """
            module PineLanguageStrictTestAdapter exposing (roundtrip, evaluate)
            import PineLanguage exposing (Value)
            import PineLanguageStrict exposing (Expression(..))

            roundtrip : Value -> Value
            roundtrip encoded =
                PineLanguageStrict.parseExpressionFromValue encoded
                    |> PineLanguageStrict.encodeExpressionAsValue

            evaluate : Value -> Value -> Value
            evaluate encoded environment =
                PineLanguageStrict.evalExpression (EvalExpression (LitralExpression encoded) EnvironmentExpression) environment
            """;

        var sources =
            BundledFiles.CompilerSourceContainerFilesDefault.Value
            .SetNodeAtPathSorted(
                ["src", "PineLanguageStrictTestAdapter.elm"],
                FileTree.File(Encoding.UTF8.GetBytes(adapter)));

        var (environment, _) =
            ElmCompiler.CompileInteractiveEnvironment(
                sources,
                [
                    DeclQualifiedName.Create(["PineLanguageStrictTestAdapter"], "roundtrip"),
                    DeclQualifiedName.Create(["PineLanguageStrictTestAdapter"], "evaluate")
                ])
            .Extract(error => throw new Exception(error));

        return
            ElmInteractiveEnvironment.ParseInteractiveEnvironment(environment)
            .Extract(error => throw new Exception(error))
            .Modules.Single(module => module.moduleName is "PineLanguageStrictTestAdapter")
            .moduleContent.FunctionDeclarations.ToDictionary();
    }
}

using AwesomeAssertions;
using Pine.Core.Elm;
using Pine.Core.Elm.ElmCompilerInDotnet.PrecompiledLeaves;
using Pine.Core.Encodings;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using Pine.Core.Tests.Elm.ElmCompilerInDotnet;
using Pine.Core.Tests.Elm.ElmCompilerInDotnet.CoreLibraryModule;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Numerics;
using System.Threading.Tasks;
using Xunit;

using ElmInterpreter = Pine.Core.Elm.Syntax.Interpreter.ElmSyntaxInterpreter;
using NativeBasics = Pine.Core.Elm.ElmCompilerInDotnet.CoreLibraryModule.CoreBasics;

namespace Pine.Core.Tests.Elm.Syntax.Interpreter;

/// <summary>
/// Exercises functions from <c>elm-kernel-modules/Basics.elm</c> — <c>eq</c>, <c>neq</c>,
/// <c>idiv</c>, and <c>mul</c> — analogous to <see cref="BasicsBuiltinTests"/> (which covers
/// <c>compare</c>). The kernel modules are loaded verbatim and canonicalized into a single
/// <see cref="ElmInterpreter.Prepared"/> program, then each scenario is evaluated to a
/// concrete <see cref="PineValue"/> via
/// <see cref="InterpreterTestHelper.EvaluateInModulesToPineValue(string, ElmInterpreter.Prepared)"/>
/// and compared against the <see cref="PineValue"/> of an expected Elm expression. Operating
/// on the <see cref="PineValue"/> directly avoids any conversion to <see cref="ElmValue"/>;
/// the equality operands may contain functions, but the boolean results always materialize
/// cleanly. Function-bearing operands are covered by <see cref="FunctionEqualityTests"/>.
/// <para>
/// <c>eq</c> / <c>neq</c> are exercised both via direct application and via their infix
/// operators (<c>==</c> and <c>/=</c>), and <c>idiv</c> / <c>mul</c> both via direct
/// application and via their operators (<c>//</c> and <c>*</c>). The <c>Dict</c> scenarios
/// pin that <c>eq</c> treats two dicts holding the same key/value pairs as equal regardless
/// of the insertion order that built them (red-black trees with different internal balancing).
/// </para>
/// </summary>
public class BasicsEqualityAndArithmeticBuiltinTests
{
    // Beyond the range of an int-indexed cache, so these operands exercise deferred encoding.
    private const long UnencodedInteger = 3_000_000_001;

    private static readonly Lazy<ElmInterpreter.Prepared> s_prepared =
        new(
            () => InterpreterTestHelper.PrepareKernelModules(
                "Basics.elm",
                "List.elm",
                "Maybe.elm",
                "Char.elm",
                "Dict.elm",
                "Set.elm",
                "String.elm"));

    private static PineValue Evaluate(string expression) =>
        InterpreterTestHelper.EvaluateInModulesToPineValue(expression, s_prepared.Value);

    private static void AssertEvaluatesEqual(string expression, string expectedExpression) =>
        Evaluate(expression).Should().Be(Evaluate(expectedExpression));

    [Theory]
    [InlineData("fdiv", "3", "2")]
    [InlineData("fdiv", "1.5", "-0.5")]
    [InlineData("fdiv", "-5", "2")]
    [InlineData("fdiv", "1", "0")]
    [InlineData("fdiv", "0", "0")]
    [InlineData("add", "1.5", "2")]
    [InlineData("add", "1", "-0.5")]
    [InlineData("sub", "32.0", "0.5")]
    [InlineData("sub", "0.25", "0.5")]
    [InlineData("logBase", "2", "3")]
    [InlineData("logBase", "2", "1114111")]
    [InlineData("logBase", "10", "1000")]
    [InlineData("logBase", "0.5", "8")]
    [InlineData("logBase", "3", "0.25")]
    [InlineData("logBase", "1", "10")]
    [InlineData("logBase", "2", "0")]
    [InlineData("logBase", "-2", "3")]
    public void Numeric_builtins_match_compiler_native_rational_semantics(string name, string left, string right)
    {
        var function =
            name switch
            {
                "fdiv" => NativeBasics.Float_div_FunctionValue(),
                "add" => NativeBasics.Add_FunctionValue(),
                "sub" => NativeBasics.Sub_FunctionValue(),
                "logBase" => NativeBasics.LogBase_FunctionValue(),

                _ =>
                throw new ArgumentOutOfRangeException(nameof(name))
            };

        var expected = CoreLibraryTestHelper.ApplyGenericPine(function, [Evaluate(left), Evaluate(right)]);
        var actual = Evaluate("Basics." + name + " (" + left + ") (" + right + ")");

        if (name != "logBase")
            actual.Should().Be(expected);

        ElmValueEncoding.PineValueAsElmValue(actual, null, null).Extract(error => throw new Exception(error))
            .Should().Be(
            ElmValueEncoding.PineValueAsElmValue(expected, null, null).Extract(error => throw new Exception(error)));
    }

    [Fact]
    public void Numeric_reference_evaluation_is_safe_across_parallel_calls()
    {
        var function = NativeBasics.LogBase_FunctionValue();
        var referenceVM = ElmCompilerTestHelper.PineVMForProfiling(_ => { });
        var logarithmBase = IntegerEncoding.EncodeSignedInteger(2);

        var arguments =
            Enumerable.Range(0, 16)
            .Select(index => IntegerEncoding.EncodeSignedInteger(1_114_111 + index))
            .ToArray();

        var expected =
            arguments.Select(
                argument =>
                CoreLibraryTestHelper.ApplyGenericPine(function, [logarithmBase, argument], referenceVM))
            .ToArray();

        Parallel.For(
            0,
            arguments.Length,
            new ParallelOptions { MaxDegreeOfParallelism = 8 },
            index =>
            {
                var actual = CoreLibraryTestHelper.ApplyGenericPine(function, [logarithmBase, arguments[index]]);

                actual.Should().Be(expected[index]);

                ElmValueEncoding.PineValueAsElmValue(actual, null, null)
                    .Extract(error => throw new Exception(error)).Should().NotBeNull();
            });
    }

    [Theory]
    [InlineData("-1.5")]
    [InlineData("0")]
    [InlineData("0.5")]
    [InlineData("2.0")]
    public void Ceiling_builtin_matches_compiler_native_semantics(string argument) =>
        Evaluate("Basics.ceiling (" + argument + ")").Should().Be(
            CoreLibraryTestHelper.ApplyGenericPine(NativeBasics.Ceiling_FunctionValue(), [Evaluate(argument)]));

    [Theory]
    [InlineData("(Basics.fdiv 6) 2", "3")]
    [InlineData("List.map (Basics.logBase 2) [ 1, 2, 4, 8 ]", "[ 0, 1, 2, 3 ]")]
    [InlineData("List.map Basics.ceiling [ 0.5, 1.5 ]", "[ 1, 2 ]")]
    [InlineData("List.map Basics.abs [ -0.5, 1.5 ]", "[ 0.5, 1.5 ]")]
    [InlineData("List.sum [ 0.5, 1.5 ]", "2")]
    public void Native_numeric_functions_support_partial_application(string expression, string expected) =>
        AssertEvaluatesEqual(expression, expected);

    [Fact]
    public void Compare_and_equality_short_circuit_identical_unevaluated_values()
    {
        var value =
            PineValueInProcess.CreateList(
                [PineValueInProcess.CreateInteger(20_001)]);

        var compare = CoreBasicsPrecompiledLeaves.BasicsCompare(value, value);
        var equal = CoreBasicsPrecompiledLeaves.BasicsEqual(value, value);

        compare.Evaluate().Should().Be(
            ElmValueEncoding.ElmValueAsPineValue(ElmValue.TagInstance("EQ", [])));

        equal.Should().BeTrue();
        value.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void Compare_and_equality_recurse_through_direct_list_items_without_materializing()
    {
        var leftItem = PineValueInProcess.CreateInteger(UnencodedInteger);
        var rightItem = PineValueInProcess.CreateInteger(UnencodedInteger + 1);
        var left = PineValueInProcess.CreateList([leftItem]);
        var right = PineValueInProcess.CreateList([rightItem]);

        var compare = CoreBasicsPrecompiledLeaves.BasicsCompare(left, right);
        var equal = CoreBasicsPrecompiledLeaves.BasicsEqual(left, right);

        compare.Evaluate().Should().Be(
            ElmValueEncoding.ElmValueAsPineValue(ElmValue.TagInstance("LT", [])));

        equal.Should().BeFalse();
        left.EvaluatedOrNull.Should().BeNull();
        right.EvaluatedOrNull.Should().BeNull();
        leftItem.EvaluatedOrNull.Should().BeNull();
        rightItem.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void Basics_comparison_resolvers_do_not_materialize_integer_operands()
    {
        var left = PineValueInProcess.CreateInteger(UnencodedInteger);
        var right = PineValueInProcess.CreateInteger(UnencodedInteger + 1);

        ElmInterpreter.ResolveBasicsCompare([left, right])!
            .Evaluate()
            .Should()
            .Be(ElmValueEncoding.ElmValueAsPineValue(ElmValue.TagInstance("LT", [])));

        ElmInterpreter.ResolveBasicsEq([left, right])
            .Should()
            .BeSameAs(PineValueInProcess.KernelFalseValue);

        ElmInterpreter.ResolveBasicsNeq([left, right])
            .Should()
            .BeSameAs(PineValueInProcess.KernelTrueValue);

        left.EvaluatedOrNull.Should().BeNull();
        right.EvaluatedOrNull.Should().BeNull();
    }

    [Theory]
    [MemberData(nameof(IntegerBuiltinFastPathCases))]
    public void Integer_builtins_use_integer_representations_without_materializing_operands(
        Func<IReadOnlyList<PineValueInProcess>, PineValueInProcess?> resolver,
        BigInteger leftInteger,
        BigInteger rightInteger,
        BigInteger expected)
    {
        var left = PineValueInProcess.CreateInteger(leftInteger);
        var right = PineValueInProcess.CreateInteger(rightInteger);

        var result = resolver([left, right]);

        result.Should().NotBeNull();
        result!.IntegerOrNull.Should().Be(expected);
        left.EvaluatedOrNull.Should().BeNull();
        right.EvaluatedOrNull.Should().BeNull();
    }

    public static TheoryData<
        Func<IReadOnlyList<PineValueInProcess>, PineValueInProcess?>,
        BigInteger,
        BigInteger,
        BigInteger> IntegerBuiltinFastPathCases =>
        new()
        {
            { ElmInterpreter.ResolveBasicsIdiv, 2 * UnencodedInteger, UnencodedInteger, 2 },
            { ElmInterpreter.ResolveBasicsMul, UnencodedInteger, UnencodedInteger + 1, 9_000_000_009_000_000_002 },
            { ElmInterpreter.ResolveBasicsAdd, UnencodedInteger, UnencodedInteger + 1, 6_000_000_003 },
            { ElmInterpreter.ResolveBasicsSub, 6_000_000_003, UnencodedInteger + 1, UnencodedInteger },
            { ElmInterpreter.ResolveBasicsModBy, UnencodedInteger, 2 * UnencodedInteger + 1, 1 },
        };

    // ============================================================
    // eq / == on primitives and structural values
    // ============================================================

    [Theory]
    [InlineData("Basics.eq 1 1", "True")]
    [InlineData("Basics.eq 1 2", "False")]
    [InlineData("Basics.eq -3 -3", "True")]
    [InlineData("Basics.eq \"abc\" \"abc\"", "True")]
    [InlineData("Basics.eq \"abc\" \"abd\"", "False")]
    [InlineData("Basics.eq 'a' 'a'", "True")]
    [InlineData("Basics.eq 'a' 'b'", "False")]
    [InlineData("Basics.eq [ 1, 2, 3 ] [ 1, 2, 3 ]", "True")]
    [InlineData("Basics.eq [ 1, 2, 3 ] [ 1, 2, 4 ]", "False")]
    [InlineData("Basics.eq ( 1, \"a\" ) ( 1, \"a\" )", "True")]
    [InlineData("Basics.eq ( 1, \"a\" ) ( 1, \"b\" )", "False")]
    [InlineData("Basics.eq { x = 1, y = 2 } { x = 1, y = 2 }", "True")]
    [InlineData("Basics.eq { x = 1, y = 2 } { x = 1, y = 3 }", "False")]
    [InlineData("Basics.eq 71 71.0", "True")]
    [InlineData("Basics.eq 41.0 41", "True")]
    [InlineData("Basics.eq 350 (Maybe.withDefault 0 (String.toFloat \"3.5e2\"))", "True")]
    [InlineData("Basics.eq (Maybe.withDefault 0 (String.toFloat \"3.5e2\")) 350", "True")]
    public void Eq_matches_Elm_semantics(string expression, string expected) =>
        AssertEvaluatesEqual(expression, expected);

    [Theory]
    [InlineData("1 == 1", "True")]
    [InlineData("1 == 2", "False")]
    [InlineData("\"abc\" == \"abc\"", "True")]
    [InlineData("[ 1, 2 ] == [ 1, 2 ]", "True")]
    [InlineData("( 1, 2 ) == ( 1, 3 )", "False")]
    [InlineData("( 31, 37 ) == ( 31, 37 )", "True")]
    public void Eq_infix_operator_matches_Elm_semantics(string expression, string expected) =>
        AssertEvaluatesEqual(expression, expected);

    // ============================================================
    // neq / /=
    // ============================================================

    [Theory]
    [InlineData("Basics.neq 1 1", "False")]
    [InlineData("Basics.neq 1 2", "True")]
    [InlineData("Basics.neq \"abc\" \"abd\"", "True")]
    [InlineData("Basics.neq [ 1, 2 ] [ 1, 2 ]", "False")]
    public void Neq_matches_Elm_semantics(string expression, string expected) =>
        AssertEvaluatesEqual(expression, expected);

    [Theory]
    [InlineData("1 /= 1", "False")]
    [InlineData("1 /= 2", "True")]
    [InlineData("\"a\" /= \"b\"", "True")]
    public void Neq_infix_operator_matches_Elm_semantics(string expression, string expected) =>
        AssertEvaluatesEqual(expression, expected);

    // neq is the negation of eq for the same operands.
    [Theory]
    [InlineData("1 1")]
    [InlineData("1 2")]
    [InlineData("\"abc\" \"abc\"")]
    [InlineData("[ 1, 2, 3 ] [ 1, 2, 4 ]")]
    public void Neq_is_the_negation_of_eq(string operands) =>
        AssertEvaluatesEqual(
            "Basics.neq " + operands,
            "Basics.not (Basics.eq " + operands + ")");

    // ============================================================
    // eq on Dict values — independent of insertion order
    //
    // Dict.elm is a red-black tree, so different insertion orders can produce
    // structurally different trees that nevertheless represent the same key/value
    // mapping. `eq` routes RBNode values through an in-order traversal before
    // comparing, so the observable equality is order-independent.
    // ============================================================

    [Fact]
    public void Eq_on_empty_dicts_returns_True() =>
        AssertEvaluatesEqual("Basics.eq Dict.empty Dict.empty", "True");

    [Fact]
    public void Eq_on_dicts_built_in_different_insertion_orders_returns_True()
    {
        const string DictAscending =
            "Dict.fromList [ ( \"a\", 1 ), ( \"b\", 2 ), ( \"c\", 3 ), ( \"d\", 4 ), ( \"e\", 5 ) ]";

        const string DictPermuted =
            "Dict.fromList [ ( \"e\", 5 ), ( \"c\", 3 ), ( \"a\", 1 ), ( \"d\", 4 ), ( \"b\", 2 ) ]";

        AssertEvaluatesEqual(
            "Basics.eq (" + DictAscending + ") (" + DictPermuted + ")",
            "True");
    }

    [Fact]
    public void Eq_via_operator_on_dicts_built_in_different_insertion_orders_returns_True()
    {
        // Seven keys exercise the red-black tree's rebalancing rotations. Whatever the
        // internal tree shape, `==` must report the two dicts as equal.
        const string Ascending =
            "Dict.fromList [ ( 1, \"a\" ), ( 2, \"b\" ), ( 3, \"c\" ), ( 4, \"d\" ), ( 5, \"e\" ), ( 6, \"f\" ), ( 7, \"g\" ) ]";

        const string Descending =
            "Dict.fromList [ ( 7, \"g\" ), ( 6, \"f\" ), ( 5, \"e\" ), ( 4, \"d\" ), ( 3, \"c\" ), ( 2, \"b\" ), ( 1, \"a\" ) ]";

        AssertEvaluatesEqual("(" + Ascending + ") == (" + Descending + ")", "True");
    }

    [Fact]
    public void Eq_on_dicts_with_one_value_differing_returns_False()
    {
        const string DictA =
            "Dict.fromList [ ( \"a\", 1 ), ( \"b\", 2 ), ( \"c\", 3 ) ]";

        const string DictB =
            "Dict.fromList [ ( \"a\", 1 ), ( \"b\", 9 ), ( \"c\", 3 ) ]";

        AssertEvaluatesEqual(
            "Basics.eq (" + DictA + ") (" + DictB + ")",
            "False");
    }

    [Fact]
    public void Eq_on_sets_is_independent_of_insertion_order() =>
        AssertEvaluatesEqual(
            "Basics.eq (Set.fromList [ 1, 2, 3 ]) (Set.fromList [ 3, 1, 2 ])",
            "True");

    [Fact]
    public void Eq_on_sets_with_different_members_returns_False() =>
        AssertEvaluatesEqual(
            "Basics.eq (Set.fromList [ 1, 2, 3 ]) (Set.fromList [ 1, 2, 4 ])",
            "False");

    // ============================================================
    // idiv ( // ) — integer division truncating toward zero
    // ============================================================

    [Theory]
    [InlineData("Basics.idiv 7 2", "3")]
    [InlineData("Basics.idiv 6 2", "3")]
    [InlineData("Basics.idiv 7 3", "2")]
    [InlineData("Basics.idiv 0 5", "0")]
    [InlineData("Basics.idiv -7 2", "-3")]
    [InlineData("Basics.idiv 7 -2", "-3")]
    [InlineData("Basics.idiv -7 -2", "3")]
    [InlineData("Basics.idiv 5 0", "0")]
    public void Idiv_matches_Elm_semantics(string expression, string expected) =>
        AssertEvaluatesEqual(expression, expected);

    [Theory]
    [InlineData("7 // 2", "3")]
    [InlineData("9 // 3", "3")]
    [InlineData("-7 // 2", "-3")]
    public void Idiv_infix_operator_matches_Elm_semantics(string expression, string expected) =>
        AssertEvaluatesEqual(expression, expected);

    // ============================================================
    // mul ( * )
    // ============================================================

    [Theory]
    [InlineData("Basics.mul 6 7", "42")]
    [InlineData("Basics.mul 0 5", "0")]
    [InlineData("Basics.mul -3 4", "-12")]
    [InlineData("Basics.mul -3 -4", "12")]
    [InlineData("Basics.mul 123 1000", "123000")]
    public void Mul_matches_Elm_semantics(string expression, string expected) =>
        AssertEvaluatesEqual(expression, expected);

    [Theory]
    [InlineData("6 * 7", "42")]
    [InlineData("-3 * 4", "-12")]
    [InlineData("2 * 3 * 4", "24")]
    public void Mul_infix_operator_matches_Elm_semantics(string expression, string expected) =>
        AssertEvaluatesEqual(expression, expected);

    // ============================================================
    // modBy — modulo carrying the sign of the divisor
    // ============================================================

    [Theory]
    [InlineData("Basics.modBy 4 14", "2")]
    [InlineData("Basics.modBy 4 13", "1")]
    [InlineData("Basics.modBy 4 12", "0")]
    [InlineData("Basics.modBy 2 1", "1")]
    [InlineData("Basics.modBy 1 7", "0")]
    // Negative dividend: the result follows the (positive) divisor's sign.
    [InlineData("Basics.modBy 4 -1", "3")]
    [InlineData("Basics.modBy 4 -14", "2")]
    [InlineData("Basics.modBy 12 -1", "11")]
    [InlineData("Basics.modBy 3 -3", "0")]
    // Division by zero yields the dividend, matching the Elm kernel implementation.
    [InlineData("Basics.modBy 0 5", "5")]
    [InlineData("Basics.modBy 0 -5", "-5")]
    public void ModBy_matches_Elm_semantics(string expression, string expected) =>
        AssertEvaluatesEqual(expression, expected);

    // The builtin must produce exactly the same value as the user-defined Elm implementation
    // (compared with the default builtins disabled) for every operand-sign combination,
    // including negative divisors where modBy differs from remainderBy.
    [Theory]
    [InlineData("Basics.modBy 4 14")]
    [InlineData("Basics.modBy 4 -14")]
    [InlineData("Basics.modBy 7 100")]
    [InlineData("Basics.modBy 7 -100")]
    [InlineData("Basics.modBy -3 7")]
    [InlineData("Basics.modBy -3 -7")]
    [InlineData("Basics.modBy 1 123")]
    [InlineData("Basics.modBy 0 5")]
    [InlineData("17 |> Basics.modBy 5")]
    public void ModBy_builtin_matches_Elm_implementation(string expression) =>
        InterpreterTestHelper.EvaluateInModulesToPineValue(expression, s_prepared.Value)
        .Should().Be(
            InterpreterTestHelper.EvaluateInModulesWithoutBuiltinsToPineValue(expression, s_prepared.Value));
}

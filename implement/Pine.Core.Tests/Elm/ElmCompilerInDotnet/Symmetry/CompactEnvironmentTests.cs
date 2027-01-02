using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.Encodings;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;
using System.Linq;
using Xunit;

using Retained = Pine.Core.Runtime.InternalExpression;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet.Symmetry;

public class CompactEnvironmentTests
{
    private const string Source =
        """
        module Compact exposing (..)

        empty xs =
            case xs of
                [] -> 1
                _ -> 2

        nested xs =
            case xs of
                [[]] -> 1
                _ -> 2

        wrapped x =
            case x of
                Just [] -> 1
                _ -> 2

        member item items =
            case items of
                [] -> False
                x :: tail ->
                    if Pine_builtin.equal [ item, x ] then True else member item tail

        final xs =
            case xs of
                [] -> 0
                x :: tail ->
                    case tail of
                        [] -> x
                        _ -> final tail

        apply f xs =
            f xs

        viaPartial item xs =
            apply (member item) xs

        viaDirect item xs =
            member item xs

        use f item xs =
            f item xs

        viaReference item xs =
            use member item xs

        even xs =
            case xs of
                [] -> True
                _ :: tail -> odd tail

        odd xs =
            case xs of
                [] -> False
                _ :: tail -> even tail
        """;

    private static readonly Lazy<IReadOnlyDictionary<string, PineValue>> s_functions =
        new(() => Compile(disableInlining: true));

    private static IReadOnlyDictionary<string, PineValue> Compile(bool disableInlining) =>
        ElmCompilerTestHelper.CompileElmModules([Source], disableInlining).parsedEnv
        .Modules.Single(m => m.moduleName == "Compact").moduleContent.FunctionDeclarations;

    private static FunctionRecord Parse(PineValue value) =>
        FunctionRecord.ParseFunctionRecordTagged(value, new PineVMParseCache())
        .Extract(error => throw new InvalidOperationException(error));

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void Empty_list_alone_uses_length_but_nested_constants_use_one_equality(bool disableInlining)
    {
        var functions = disableInlining ? s_functions.Value : Compile(false);
        var xs = BuiltinHelpers.BuildPathToParameter(0);

        Check("empty", BuiltinHelpers.ApplyBuiltinLength(xs), IntegerEncoding.EncodeSignedInteger(0));
        Check("nested", xs, PineValue.List([PineValue.EmptyList]));
        Check("wrapped", xs, ElmValueEncoding.TagAsPineValue("Just", [PineValue.EmptyList]));

        void Check(string name, Expression actual, PineValue constant)
        {
            var branch = Parse(functions[name]).InnerFunction.Should().BeOfType<Expression.Conditional>().Which;

            branch.Condition.Should().Be(
                BuiltinHelpers.ApplyBuiltinEqualBinary(actual, Expression.LitralInst(constant)));
        }
    }

    [Fact]
    public void Recursive_membership_matches_the_handwritten_Pine_body_and_frame()
    {
        var member = Parse(s_functions.Value["member"]);
        var expected = Retained.Expression.EqualAnyBody.Instance;
        ExpressionEncoding.EncodeExpressionAsValue(member.InnerFunction).Should().Be(expected.Encoded);

        var item = IntegerEncoding.EncodeSignedInteger(42);
        var items = PineValue.List([PineValue.EmptyList, item]);

        var (_, frame) =
            ElmInteractiveEnvironment.ApplyFunctionArgumentsForEvalExpr(member, [item, items])
            .Extract(error => throw new InvalidOperationException(error));

        frame.Should().Be(PineValue.List([expected.Encoded, item, items]));

        var (_, _, constraint) =
            NamesFromCompiledEnv.BuildApplicationFromFunctionRecord(member, [], new PineVMParseCache());

        constraint.TryGetValue([0]).Should().Be(expected.Encoded);
    }

    [Fact]
    public void Only_singleton_code_tables_are_unwrapped()
    {
        var functions = s_functions.Value;
        var single = Parse(functions["final"]);

        PineValue.List(single.EnvFunctions).Should().Be(
            ExpressionEncoding.EncodeExpressionAsValue(single.InnerFunction));

        Parse(functions["empty"]).EnvFunctions.Length.Should().Be(0);

        var even = Parse(functions["even"]);
        var odd = Parse(functions["odd"]);
        even.EnvFunctions.Length.Should().Be(2);
        PineValue.List(even.EnvFunctions).Should().Be(PineValue.List(odd.EnvFunctions));
        even.EnvFunctions.ToArray().Should().Contain(ExpressionEncoding.EncodeExpressionAsValue(odd.InnerFunction));
        even.EnvFunctions.ToArray().Should().Contain(ExpressionEncoding.EncodeExpressionAsValue(even.InnerFunction));
    }

    [Theory]
    [InlineData("viaDirect")]
    [InlineData("viaPartial")]
    [InlineData("viaReference")]
    public void Calls_and_escaped_closures_use_the_same_self_value(string function)
    {
        var item = IntegerEncoding.EncodeSignedInteger(42);
        var other = IntegerEncoding.EncodeSignedInteger(11);
        var apply = ElmCompilerTestHelper.CreateFunctionInvocationDelegate(Parse(s_functions.Value[function]));

        apply([item, PineValue.List([other, item])]).evalReport.ReturnValue.Evaluate().Should().Be(
            PineKernelValues.TrueValue);

        apply([item, PineValue.List([other])]).evalReport.ReturnValue.Evaluate().Should().Be(
            PineKernelValues.FalseValue);
    }
}

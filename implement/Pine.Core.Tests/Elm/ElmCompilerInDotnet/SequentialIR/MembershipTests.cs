using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.Encodings;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using Pine.Core.Tests.Elm.ElmCompilerTests;
using System;
using System.Collections.Generic;
using System.Linq;
using Xunit;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet.SequentialIR;

public class MembershipTests
{
    private const string Tail =
        """
        contains : a -> List a -> Bool
        contains needle values =
            case values of
                [] ->
                    False

                candidate :: remaining ->
                    if needle == candidate then
                        True
                    else
                        contains needle remaining
        """;

    private const string TailReversed =
        """
        seek : a -> List a -> Bool
        seek value candidates =
            case candidates of
                one :: rest ->
                    if one == value then
                        True
                    else
                        seek value rest

                [] ->
                    False
        """;

    private const string Indexed =
        """
        contains : a -> List a -> Bool
        contains item list =
            searchFrom 0 item list

        searchFrom : Int -> a -> List a -> Bool
        searchFrom index item list =
            if Pine_builtin.int_is_sorted_asc [ index + 1, Pine_builtin.length list ] then
                if Pine_builtin.head (Pine_builtin.skip [ index, list ]) == item then
                    True
                else
                    searchFrom (index + 1) item list
            else
                False
        """;

    private const string IndexedElmLength =
        """
        inspect : Int -> a -> List a -> Bool
        inspect index needle list =
            if index < List.length list then
                if Pine_builtin.head (Pine_builtin.skip [ index, list ]) == needle then
                    True
                else
                    inspect (index + 1) needle list
            else
                False
        """;

    private const string ClosedList = "(List.range 8 11 |> List.map ((*) 2 >> (+) 1))";

    [Fact]
    public void Membership_literal_emission_symmetry()
    {
        var expected =
            Compile(
                """
                test : Int -> Bool
                test item =
                    case item of
                        13 -> True
                        17 -> True
                        19 -> True
                        21 -> True
                        23 -> True
                        _ -> False
                """);

        const string values = "[ 13, 17, 19, 21, 23 ]";
        Compile("test : Int -> Bool\ntest item = contains item " + values + "\n\n" + Tail).Should().Be(expected);
        Compile("test : Int -> Bool\ntest item = seek item " + values + "\n\n" + TailReversed).Should().Be(expected);
        Compile("test : Int -> Bool\ntest item = List.member item " + values).Should().Be(expected);
    }

    [Fact]
    public void Membership_closed_emission_symmetry_and_limits()
    {
        var cache = new Canonicalization.DeclarationCache();

        var expected =
            Compile(
                """
                test : Int -> Bool
                test item =
                    case item of
                        17 -> True
                        19 -> True
                        21 -> True
                        23 -> True
                        _ -> False
                """,
                cache: cache);

        var tailSource = "test : Int -> Bool\ntest item = contains item " + ClosedList + "\n\n" + Tail;
        Compile(tailSource, cache: cache).Should().Be(expected);

        Compile("test : Int -> Bool\ntest item = contains item " + ClosedList + "\n\n" + Indexed, cache: cache)
            .Should().Be(expected);

        Compile(
            "test : Int -> Bool\ntest item = inspect 0 item " + ClosedList + "\n\n" + IndexedElmLength,
            cache: cache)
            .Should().Be(expected);

        var defaults = ElmCompiler.SyntaxOptimizationConfigDefault;
        var settings = defaults.ListMembership!;

        Compile(tailSource, defaults with { ListMembership = settings with { MaxExpandedListLength = 3 } }, cache)
            .Should().NotBe(expected);

        Compile(tailSource, defaults with { ListMembership = settings with { MaxClosedEvaluationWork = 1 } }, cache)
            .Should().NotBe(expected);

        Compile(tailSource, defaults with { ListMembership = settings with { MaxSubstitutedValueSize = 4 } }, cache)
            .Should().NotBe(expected);
    }

    [Fact]
    public void Membership_fixed_uses_one_Equal_Any_Const_on_tuple_keys()
    {
        var compiled =
            Compile(
                """
                test item =
                    case item of
                        (17, "alfa") -> True
                        (19, "beta") -> True
                        (21, "gamma") -> True
                        (23, "delta") -> True
                        _ -> False
                """);

        static PineValue Tuple(int integer, string text) =>
            PineValue.List([Integer(integer), ElmValueEncoding.StringAsPineValue(text)]);

        var keys = PineValue.List([Tuple(17, "alfa"), Tuple(19, "beta"), Tuple(21, "gamma"), Tuple(23, "delta")]);

        foreach (var (key, expected) in new[] { (Tuple(21, "gamma"), true), (Tuple(21, "beta"), false) })
        {
            var (actual, instructions) = Run(compiled, key);
            actual.Should().Be(BuiltinFunction.ValueFromBool(expected));

            var membership =
                instructions.Should().ContainSingle(
                    step => step.Instruction.Kind == StackInstructionKind.Equal_Any_Const,
                    "trace: " + string.Join(", ", instructions.Select(item => item.Instruction.Kind))).Which;

            membership.Instruction.Literal!.Evaluate().Should().Be(keys);

            membership.LoadFrameInput().EvaluatedArguments[membership.Instruction.Slots!.Inputs.Single()].Should().Be(
                key);
        }
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Membership_fixed_feeding_a_branch_uses_one_fused_switch(bool negate)
    {
        var condition = negate ? "not (isMember item)" : "isMember item";

        var compiled =
            Compile(
                $$"""
                isMember : Int -> Bool
                isMember item =
                    case item of
                        17 -> True
                        19 -> True
                        23 -> True
                        _ -> False

                test : Int -> Int -> Int -> List Int
                test item found missing =
                    if {{condition}} then
                        [ found, item ]
                    else
                        [ missing ]
                """);

        var found = Integer(40);
        var missing = Integer(50);

        foreach (var (key, matches) in new[] { (Integer(19), true), (Integer(29), false) })
        {
            var (actual, instructions) = Run(compiled, key, found, missing);
            actual.Should().Be(matches != negate ? PineValue.List([found, key]) : PineValue.List([missing]));

            instructions.Should().NotContain(step => step.Instruction.Kind == StackInstructionKind.Equal_Any_Const);

            var dispatch =
                instructions.Should().ContainSingle(
                    step => step.Instruction.Kind == StackInstructionKind.Switch_Jump_If_Equal_Const).Which;

            dispatch.Instruction.SwitchJumpTable!.Keys.Should().HaveCount(3).And.Contain(
                new[] { Integer(17), Integer(19), Integer(23) });
        }
    }

    [Theory]
    [InlineData("contains item items", Tail)]
    [InlineData("seek item items", TailReversed)]
    [InlineData("contains item items", Indexed)]
    [InlineData("inspect 0 item items", IndexedElmLength)]
    public void Membership_variable_uses_one_Equal_Any_Binary_on_proven_structural_items(
        string call,
        string definition)
    {
        var compiled =
            Compile(
                """
                type Maybe a = Just a | Nothing

                type alias ItemType =
                    (String, Maybe Int)

                test : ItemType -> List ItemType -> Bool
                test item items =
                """ + "\n    " + call + "\n\n" + definition);

        static PineValue Item(string text, int? value) =>
            PineValue.List(
                [
                ElmValueEncoding.StringAsPineValue(text),
                value is { } integer
                ?
                ElmValueEncoding.TagAsPineValue("Just", [Integer(integer)])
                :
                ElmValueEncoding.TagAsPineValue("Nothing", [])
                ]);

        var members = PineValue.List([Item("alfa", 17), Item("beta", null), Item("gamma", 21), Item("delta", 23)]);

        foreach (var (item, values, expected) in new[]
        {
            (Item("gamma", 21), members, true),
            (Item("gamma", 23), members, false),
            (Item("beta", null), PineValue.EmptyList, false)
        })
        {
            var (actual, instructions) = Run(compiled, item, values);
            actual.Should().Be(BuiltinFunction.ValueFromBool(expected));

            var membership =
                instructions.Should().ContainSingle(
                    step => step.Instruction.Kind == StackInstructionKind.Equal_Any_Binary,
                    "trace: " + string.Join(", ", instructions.Select(step => step.Instruction.Kind).Distinct())).Which;

            var operands = membership.Instruction.Slots!.Inputs;
            var frameInput = membership.LoadFrameInput().EvaluatedArguments;
            operands.Length.Should().Be(2);
            frameInput[operands[0]].Should().Be(item);
            frameInput[operands[1]].Should().Be(values);
        }
    }

    [Fact]
    public void Membership_keeps_generic_numeric_equality_and_nonzero_index()
    {
        var generic = Compile("test value = contains value [ 17, 19 ]\n\n" + Tail);
        var floating = ElmValueEncoding.TagAsPineValue("Elm_Float", [Integer(17), Integer(1)]);
        var (found, genericExecution) = Run(generic, floating);
        found.Should().Be(PineKernelValues.TrueValue);

        genericExecution.Should().NotContain(
            step => step.Instruction.Kind == StackInstructionKind.Equal_Any_Binary ||
                step.Instruction.Kind == StackInstructionKind.Equal_Any_Const);

        var suffix =
            Compile("test : Int -> List Int -> Bool\ntest key items = searchFrom 1 key items\n\n" + Indexed);

        var (skipped, _) = Run(suffix, Integer(17), PineValue.List([Integer(17), Integer(19)]));
        skipped.Should().Be(PineKernelValues.FalseValue);
    }

    [Fact]
    public void Membership_keeps_Elm_equality_for_nested_Dict_values()
    {
        var compiled =
            Compile(
                """
                import Dict

                type alias Item = (String, Dict.Dict Int Int)

                test : Item -> List Item -> Bool
                test item items = contains item items
                """ + "\n\n" + Tail);

        var empty = ElmValueEncoding.TagAsPineValue("RBEmpty_elm_builtin", []);

        PineValue Node(int key, PineValue? left = null, PineValue? right = null, bool red = false) =>
            ElmValueEncoding.TagAsPineValue(
                "RBNode_elm_builtin",
                [
                ElmValueEncoding.TagAsPineValue(red ? "Red" : "Black", []),
                Integer(key), Integer(key * 10), left ?? empty, right ?? empty
                ]);

        static PineValue WithText(PineValue dictionary) =>
            PineValue.List([ElmValueEncoding.StringAsPineValue("data"), dictionary]);

        var first = WithText(Node(2, Node(1), Node(4, Node(3, red: true))));
        var second = WithText(Node(3, Node(2, Node(1, red: true)), Node(4)));
        var (found, instructions) = Run(compiled, first, PineValue.List([second]));

        found.Should().Be(PineKernelValues.TrueValue);

        instructions.Should().NotContain(
            step => step.Instruction.Kind == StackInstructionKind.Equal_Any_Binary ||
                step.Instruction.Kind == StackInstructionKind.Equal_Any_Const);
    }

    private static PineValue Compile(
        string source,
        ElmSyntaxOptimizationConfig? configuration = null,
        Canonicalization.DeclarationCache? cache = null)
    {
        var code = TestCase.DefaultAppWithoutPackages(["module Main exposing (test)\n\n" + source]).AsFileTree();

        var (environment, _) =
            ElmCompiler.CompileInteractiveEnvironment(
                code,
                [
                DeclQualifiedName.FromString("Main.test")
                ],
                syntaxOptimization: configuration,
                canonicalizationCache: cache)
            .Extract(error => throw new InvalidOperationException(error));

        return
            ElmInteractiveEnvironment.ParseInteractiveEnvironment(environment)
            .Extract(error => throw new InvalidOperationException(error))
            .Modules.Single().moduleContent.FunctionDeclarations["test"];
    }

    private static (PineValue Result, IReadOnlyList<ExecutedStackInstruction> Instructions) Run(
        PineValue function, params PineValue[] arguments)
    {
        var instructions = new List<ExecutedStackInstruction>();

        var vm =
            ElmCompilerTestHelper.PineVMForProfiling(
                _ => { },
                enableTailRecursionOptimization: true,
                reportExecutedStackInstruction: (in ExecutedStackInstruction step) => instructions.Add(step));

        var record =
            FunctionRecord.ParseFunctionRecordTagged(function, vm.ParseCache)
            .Extract(error => throw new InvalidOperationException(error));

        var call =
            ElmInteractiveEnvironment.ApplyFunctionArgumentsForEvalExpr(record, appendArguments: arguments)
            .Extract(error => throw new InvalidOperationException(error));

        var result =
            vm.EvaluateExpressionOnCustomStack(
                call.expression,
                call.environment,
                ElmCompilerTestHelper.DefaultTestEvaluationConfig)
            .Extract(error => throw new InvalidOperationException(error.ToString()));

        return (result.ReturnValue.Evaluate(), instructions);
    }

    private static PineValue Integer(int value) => IntegerEncoding.EncodeSignedInteger(value);
}

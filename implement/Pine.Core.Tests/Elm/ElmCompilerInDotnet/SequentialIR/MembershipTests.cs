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

using Retained = Pine.Core.Runtime.InternalExpression;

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
            if Pine_builtin.head (Pine_builtin.int_add [ Pine_builtin.int_mul [ index, -1 ], Pine_builtin.length list, -1 ]) then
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

    private const string Upper = "ABCDEFGHIJKLMNOPQRSTUVWXYZ";

    private const string Lower = "abcdefghijklmnopqrstuvwxyz";

    private const string Digits = "0123456789";

    [Theory]
    [InlineData("isDigit", Digits)]
    [InlineData("isOctDigit", "01234567")]
    [InlineData("isHexDigit", Digits + "ABCDEFabcdef")]
    [InlineData("isUpper", Upper)]
    [InlineData("isLower", Lower)]
    [InlineData("isAlpha", Upper + Lower)]
    [InlineData("isAlphaNum", Upper + Lower + Digits)]
    public void Kernel_character_predicates_are_constant_membership(string name, string characters)
    {
        const string Signature = "test : Char -> Bool\ntest c = ";
        var cache = new Canonicalization.DeclarationCache();
        var compiled = Compile(Signature + "Char." + name + " c", cache: cache);
        var literals = string.Join(", ", characters.Select(c => $"'{c}'"));
        var explicitList = Compile(Signature + $"List.member c [ {literals} ]", cache: cache);

        compiled.Should().Be(explicitList);
        AssertCharacterMembership(compiled, characters);
    }

    [Fact]
    public void Character_case_and_closed_List_member_emit_the_same_constant_membership()
    {
        const string Characters = Upper + Lower + Digits;
        const string Signature = "test : Char -> Bool\ntest c =\n    ";
        var literals = string.Join(", ", Characters.Select(c => $"'{c}'"));
        var arms = string.Join("\n", Characters.Select(c => $"        '{c}' -> True"));
        var cache = new Canonicalization.DeclarationCache();
        var member = Compile(Signature + $"List.member c [ {literals} ]", cache: cache);
        var cases = Compile(Signature + $"case c of\n{arms}\n        _ -> False", cache: cache);
        cases.Should().Be(member);
        AssertCharacterMembership(member, Characters);
    }

    [Fact]
    public void Concatenated_character_ranges_compile_to_the_same_membership_as_literals()
    {
        var compiled =
            Compile(
                """
                test c =
                    List.member c (Char.range 'a' 'c' ++ Char.range 'z' 'a' ++ Char.range 'Ā' 'Ă')
                """);

        AssertCharacterMembership(compiled, "abcĀāĂ");
    }

    [Fact]
    public void Character_membership_evaluates_a_closed_list_at_compile_time()
    {
        var compiled =
            Compile(
                """
                test : Char -> Bool
                test c =
                    List.member c (List.map Char.fromCode (List.range 65 90))
                """);

        AssertCharacterMembership(compiled, Upper);
    }

    [Fact]
    public void Character_membership_infers_equality_from_a_named_literal_list()
    {
        var compiled =
            Compile(
                """
                vowels = [ 'ä', 'ö', 'ü' ]

                test c = List.member c vowels
                """);

        AssertCharacterMembership(compiled, "äöü");
    }

    private static void AssertCharacterMembership(PineValue compiled, string characters)
    {
        var record =
            FunctionRecord.ParseFunctionRecordTagged(compiled, new PineVMParseCache())
            .Extract(error => throw new InvalidOperationException(error));

        var body = Retained.ExpressionConversion.FromCanonical(record.InnerFunction);

        var call =
            Retained.RecognizedCall.TryRecognize(body).Should().BeOfType<Retained.RecognizedCall.EqualAny>().Which;

        var keys = PineValue.List([.. characters.Select(c => ElmValueEncoding.ElmCharAsPineValue(c))]);
        call.Sequence.Should().Be(new Retained.Expression.Literal(keys));

        (int Probe, bool Expected)[] examples =
            [(characters[0], true), (characters[^1], true), ('_', false), (0x1F600, false)];

        foreach (var (probe, expected) in examples)
        {
            var (actual, instructions) = Run(compiled, ElmValueEncoding.ElmCharAsPineValue(probe));
            actual.Should().Be(BuiltinFunction.ValueFromBool(expected));

            instructions.Select(step => step.Instruction.Kind).Should().Equal(
                StackInstructionKind.Equal_Any_Const,
                StackInstructionKind.Return);

            instructions[0].Instruction.Literal!.Evaluate().Should().Be(keys);
        }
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
    public void Concatenating_lists_does_not_assume_structural_equality_for_polymorphic_numbers()
    {
        var compiled = Compile("test value = List.member value ([ 17 ] ++ [ 19 ])");
        var floating = ElmValueEncoding.TagAsPineValue("Elm_Float", [Integer(17), Integer(1)]);
        var (found, instructions) = Run(compiled, floating);

        found.Should().Be(PineKernelValues.TrueValue);

        instructions.Should().NotContain(
            step => step.Instruction.Kind == StackInstructionKind.Equal_Any_Binary ||
                step.Instruction.Kind == StackInstructionKind.Equal_Any_Const);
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

        CompiledBuiltinTests.AssertSupportedBuiltins([environment]);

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

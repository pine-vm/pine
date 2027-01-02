using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm;
using Pine.Core.Encodings;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Linq;
using Xunit;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet.SequentialIR;

public class ListMapFindTests
{
    private const string ModuleText =
        """
        module Test exposing (..)

        type Declaration = Function Int (List Int) | Other

        type ChoiceType a = Alfa | Beta a

        type Outcome a = Selected a | Missing

        mysearch : (i -> List b) -> List i -> List b
        mysearch callback list =
            case list of
                firstItem :: rest ->
                    case callback firstItem of
                        [] -> mysearch callback rest
                        match -> match

                [] -> []

        describe callback items =
            case items of
                [] -> Alfa
                item :: tail ->
                    case callback item of
                        [] -> describe callback tail
                        match -> Beta (List.length match)

        atLeastTwo callback items =
            case items of
                [] -> []
                item :: tail ->
                    case callback item of
                        (_ :: _ :: _) as match -> match
                        _ -> atLeastTwo callback tail

        byLength callback items =
            case items of
                [] -> []
                item :: tail ->
                    let
                        answer = callback item
                    in
                    if List.length answer >= 2 then answer else byLength callback tail

        describeThree callback items =
            case items of
                [] -> Alfa
                item :: tail ->
                    let
                        result = callback item
                    in
                    if List.length result < 3 then describeThree callback tail else Beta result

        combineTwo callback items =
            case items of
                [] -> Alfa
                item :: tail ->
                    case callback item of
                        a :: b :: _ -> Beta (a + b)
                        _ -> combineTwo callback tail

        sized key x =
            if x < key then []
            else if x == key then [ x ]
            else if x == 8 then [ x, x + 1 ]
            else [ x, x + 1, x + 2 ]

        twoByPattern key items =
            atLeastTwo (sized key) items

        twoByLength key items =
            byLength (sized key) items

        fromEnd key items =
            atLeastTwo (sized key) (List.reverse items)

        reversing _ items =
            atLeastTwo List.reverse items

        three key items =
            describeThree (sized key) items

        sumTwo key items =
            combineTwo (sized key) items

        makeResult key x =
            if key == x then [ x, x + 1, x + 2 ] else []

        direct key items =
            mysearch (makeResult key) items

        transformed key items =
            describe (makeResult key) items

        collect project items =
            case items of
                [] -> []
                x :: tail ->
                    case project x of
                        Beta y -> y :: collect project tail
                        Alfa -> collect project tail

        first items =
            case items of
                item :: _ -> Selected item
                [] -> Missing

        choose key item =
            if item == key then Beta (item + 1) else Alfa

        custom key items =
            items |> collect (choose key) |> first

        customToLibrary key items =
            List.head (collect (choose key) items)

        libraryToCustom key items =
            first (List.filterMap (byKey key) items)

        customEmpty key items =
            items |> collect (\item -> if item == key then Beta [] else Alfa) |> first

        definition : Int -> List Declaration -> Maybe (List Int)
        definition key items =
            if key < 0 then
                Nothing
            else
                items
                    |> List.filterMap
                        (\item ->
                            case item of
                                Function name payload ->
                                    if name == key then Just payload else Nothing

                                Other ->
                                    Nothing
                        )
                    |> List.head

        byKey key item =
            if key == item then Just (item + 1) else Nothing

        partial key items =
            List.head (List.filterMap (byKey key) items)

        predicate key items =
            items |> List.filter (\item -> item == key) |> List.head

        higherOrder f items =
            List.head (List.filterMap f items)

        indirect key items =
            higherOrder (byKey key) items

        surrounded key items =
            ( key, List.head (List.filterMap (byKey key) items), items )
        """;

    private static readonly Lazy<IReadOnlyDictionary<string, PineValue>> s_functions =
        new(
            () => ElmCompilerTestHelper.CompileElmModules([ModuleText], disableInlining: false).parsedEnv
            .Modules.Single(module => module.moduleName is "Test").moduleContent.FunctionDeclarations);

    private static readonly PineValue s_nothing = ElmValueEncoding.TagAsPineValue("Nothing", []);

    [Fact]
    public void Direct_search_returns_the_whole_first_nonempty_callback_result()
    {
        var items = PineValue.List([Integer(5), Integer(7), Integer(9), Integer(7)]);
        var expected = PineValue.List([Integer(7), Integer(8), Integer(9)]);
        AssertSearch("direct", items, expected, tested: 2, matched: true);

        AssertSearch(
            "direct",
            PineValue.List([Integer(2), Integer(3)]),
            PineValue.EmptyList,
            tested: 2,
            matched: false);

        AssertSearch("direct", PineValue.EmptyList, PineValue.EmptyList, tested: 0, matched: false);
    }

    [Theory]
    [InlineData("twoByPattern")]
    [InlineData("twoByLength")]
    public void First_list_with_at_least_two_items_wins_intact(string function)
    {
        var pair = PineValue.List([Integer(8), Integer(9)]);
        var triple = PineValue.List([Integer(9), Integer(10), Integer(11)]);

        AssertSearch(
            function,
            PineValue.List([Integer(6), Integer(7), Integer(8), Integer(9)]),
            pair,
            tested: 3,
            matched: true);

        AssertSearch(function, PineValue.List([Integer(7), Integer(9), Integer(8)]), triple, tested: 2, matched: true);

        AssertSearch(
            function,
            PineValue.List([Integer(6), Integer(7)]),
            PineValue.EmptyList,
            tested: 2,
            matched: false);

        AssertSearch(function, PineValue.EmptyList, PineValue.EmptyList, tested: 0, matched: false);
    }

    [Fact]
    public void Length_check_and_hit_share_a_single_callback_evaluation_per_visited_item()
    {
        var pair = PineValue.List([Integer(8), Integer(9)]);
        var items = PineValue.List([PineValue.EmptyList, PineValue.List([Integer(7)]), pair, pair]);
        var expected = PineValue.List([Integer(9), Integer(8)]);
        var trace = AssertSearch("reversing", items, expected, tested: 3, matched: true);

        trace.Single(step => step.Instruction.Kind is StackInstructionKind.List_Map_Find)
            .Instruction.TakeCount.Should().BeNull();

        trace.Count(step => step.Instruction.Kind is StackInstructionKind.Reverse).Should().Be(3);
    }

    [Fact]
    public void Reverse_source_scans_from_the_end_without_materializing_a_reversal()
    {
        var items = PineValue.List([Integer(8), Integer(9), Integer(7)]);
        var expected = PineValue.List([Integer(9), Integer(10), Integer(11)]);
        var trace = AssertSearch("fromEnd", items, expected, tested: 2, matched: true);

        trace.Single(step => step.Instruction.Kind is StackInstructionKind.List_Map_Find)
            .Instruction.MapFindReverse.Should().BeTrue();

        trace.Should().NotContain(step => step.Instruction.Kind == StackInstructionKind.Reverse);

        AssertSearch(
            "fromEnd",
            PineValue.List([Integer(6), Integer(7)]),
            PineValue.EmptyList,
            tested: 2,
            matched: false);

        AssertSearch("fromEnd", PineValue.EmptyList, PineValue.EmptyList, tested: 0, matched: false);
    }

    [Fact]
    public void Reversed_guard_with_a_different_bound_preserves_both_continuations()
    {
        var triple = PineValue.List([Integer(9), Integer(10), Integer(11)]);
        var hit = ElmValueEncoding.TagAsPineValue("Beta", [triple]);
        var miss = ElmValueEncoding.TagAsPineValue("Alfa", []);
        AssertSearch("three", PineValue.List([Integer(8), Integer(9)]), hit, tested: 2, matched: true);
        AssertSearch("three", PineValue.List([Integer(7), Integer(8)]), miss, tested: 2, matched: false);
    }

    [Fact]
    public void Transformed_hit_can_destructure_the_first_two_items()
    {
        var hit = ElmValueEncoding.TagAsPineValue("Beta", [Integer(19)]);
        var miss = ElmValueEncoding.TagAsPineValue("Alfa", []);
        AssertSearch("sumTwo", PineValue.List([Integer(7), Integer(9), Integer(8)]), hit, tested: 2, matched: true);
        AssertSearch("sumTwo", PineValue.List([Integer(6), Integer(7)]), miss, tested: 2, matched: false);
    }

    [Fact]
    public void Direct_search_transforms_the_winning_result_and_preserves_the_custom_miss()
    {
        var hit = ElmValueEncoding.TagAsPineValue("Beta", [Integer(3)]);
        var miss = ElmValueEncoding.TagAsPineValue("Alfa", []);
        AssertSearch("transformed", PineValue.List([Integer(7), Integer(9)]), hit, tested: 1, matched: true);
        AssertSearch("transformed", PineValue.List([Integer(3)]), miss, tested: 1, matched: false);
        AssertSearch("transformed", PineValue.EmptyList, miss, tested: 0, matched: false);
    }

    [Theory]
    [InlineData("custom", "Selected", "Missing")]
    [InlineData("customToLibrary", "Just", "Nothing")]
    [InlineData("libraryToCustom", "Selected", "Missing")]
    public void Opaque_callbacks_return_the_consumers_own_tags(string function, string hitTag, string missTag)
    {
        var hit = ElmValueEncoding.TagAsPineValue(hitTag, [Integer(8)]);
        var miss = ElmValueEncoding.TagAsPineValue(missTag, []);

        AssertSearch(function, PineValue.List([Integer(1), Integer(7), Integer(7)]), hit, tested: 2, matched: true);
        AssertSearch(function, PineValue.List([Integer(1), Integer(2)]), miss, tested: 2, matched: false);
        AssertSearch(function, PineValue.EmptyList, miss, tested: 0, matched: false);
    }

    [Fact]
    public void Empty_custom_payload_is_a_hit_even_when_the_consumer_uses_another_type()
    {
        var expected = ElmValueEncoding.TagAsPineValue("Selected", [PineValue.EmptyList]);
        AssertSearch("customEmpty", PineValue.List([Integer(7), Integer(1)]), expected, tested: 1, matched: true);
    }

    [Fact]
    public void Nested_search_preserves_empty_payload_and_stops_at_the_first_hit()
    {
        var items =
            PineValue.List(
                [
                ElmValueEncoding.TagAsPineValue("Other", []),
                ElmValueEncoding.TagAsPineValue("Function", [Integer(7), PineValue.EmptyList]),
                ElmValueEncoding.TagAsPineValue("Function", [Integer(7), PineValue.List([Integer(8)])])
                ]);

        AssertSearch("definition", items, Just(PineValue.EmptyList), tested: 2);
    }

    [Theory]
    [InlineData("partial", 8)]
    [InlineData("indirect", 8)]
    [InlineData("predicate", 7)]
    public void Search_covers_first_last_empty_and_exhaustion(string function, int hit)
    {
        AssertSearch(function, PineValue.List([Integer(7), Integer(8)]), Just(Integer(hit)), tested: 1);
        AssertSearch(function, PineValue.List([Integer(1), Integer(7)]), Just(Integer(hit)), tested: 2);
        AssertSearch(function, PineValue.List([Integer(1), Integer(2)]), s_nothing, tested: 2);
        AssertSearch(function, PineValue.EmptyList, s_nothing, tested: 0);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void Both_branches_rejoin_with_the_surrounding_values_intact(bool hit)
    {
        var items = PineValue.List([Integer(1), Integer(hit ? 7 : 2), Integer(3)]);
        var expected = PineValue.List([Integer(7), hit ? Just(Integer(8)) : s_nothing, items]);
        AssertSearch("surrounded", items, expected, tested: hit ? 2 : 3, matched: hit);
    }

    private static IReadOnlyList<ExecutedStackInstruction> AssertSearch(
        string name, PineValue items, PineValue expected, int tested, bool? matched = null)
    {
        var cache = new PineVMParseCache();

        var function =
            FunctionRecord.ParseFunctionRecordTagged(s_functions.Value[name], cache)
            .Extract(error => throw new InvalidOperationException(error));

        var (expression, environment) =
            ElmInteractiveEnvironment.ApplyFunctionArgumentsForEvalExpr(function, [Integer(7), items])
            .Extract(error => throw new InvalidOperationException(error));

        ExpressionInterpreter.WithoutEvalCaching(cache).EvaluateExpression(expression, environment)
            .Extract(error => throw new InvalidOperationException(error))
            .Should().Be(expected);

        var trace = new List<ExecutedStackInstruction>();

        var vm =
            ElmCompilerTestHelper.PineVMForProfiling(
                _ => { },
                enableTailRecursionOptimization: true,
                reportExecutedStackInstruction: (in step) => trace.Add(step));

        var report =
            vm.EvaluateExpressionOnCustomStack(
                expression,
                environment,
                ElmCompilerTestHelper.DefaultTestEvaluationConfig)
            .Extract(error => throw new InvalidOperationException(error.ToString()));

        report.ReturnValue.Evaluate().Should().Be(expected);

        var find =
            trace.Where(step => step.Instruction.Kind is StackInstructionKind.List_Map_Find)
            .Should().ContainSingle().Which;

        var next = trace.Skip(trace.IndexOf(find) + 1).First(step => step.FrameIndex == find.FrameIndex);
        var hit = matched ?? !expected.Equals(s_nothing);
        next.InstructionPointer.Should().Be(find.InstructionPointer + (hit ? find.Instruction.JumpOffset!.Value : 1));

        if (!hit)
        {
            next.Instruction.Kind.Should().Be(StackInstructionKind.Load_Literal);
            next.Instruction.Literal!.Evaluate().Should().Be(PineValue.EmptyList);
            next.Instruction.Slots!.Outputs.Should().Equal(find.Instruction.Slots!.Outputs);
        }

        report.LoopIterationCount.Should().Be(tested);
        return trace;
    }

    private static PineValue Integer(int value) => IntegerEncoding.EncodeSignedInteger(value);

    private static PineValue Just(PineValue value) => ElmValueEncoding.TagAsPineValue("Just", [value]);
}

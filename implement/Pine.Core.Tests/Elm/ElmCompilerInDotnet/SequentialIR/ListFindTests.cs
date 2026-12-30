using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.DotNet;
using Pine.Core.Elm;
using Pine.Core.Encodings;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Linq;
using Xunit;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet.SequentialIR;

public class ListFindTests
{
    private const string ModuleText =
        """
        module Test exposing (..)

        type alias Item =
            { key : Int, payload : String }

        testFirst : Int -> List Item -> Maybe ( Item, Int )
        testFirst key items =
            findFirst key 0 items

        findFirst key index items =
            case items of
                item :: rest ->
                    if item.key == key then
                        Just ( item, index )
                    else
                        findFirst key (index + 1) rest

                [] ->
                    Nothing

        testLast : Int -> List Item -> Maybe ( Item, Int )
        testLast key items =
            findLast key items (List.length items - 1)

        findLast key items index =
            if index < 0 then
                Nothing
            else
                case List.drop index items of
                    item :: _ ->
                        if item.key == key then
                            Just ( item, index )
                        else
                            findLast key items (index - 1)

                    [] ->
                        Nothing

        testFirstIndexed : Int -> List Item -> Maybe ( Item, Int )
        testFirstIndexed key items =
            findFirstIndexed key 0 items

        findFirstIndexed : Int -> Int -> List Item -> Maybe ( Item, Int )
        findFirstIndexed key index items =
            case List.head (List.drop index items) of
                Just item ->
                    if item.key == key then
                        Just ( item, index )
                    else
                        findFirstIndexed key (index + 1) items

                Nothing ->
                    Nothing

        testFirstIndexedBuiltin : Int -> List Item -> Maybe ( Item, Int )
        testFirstIndexedBuiltin key items =
            findFirstIndexedBuiltin key 0 items

        findFirstIndexedBuiltin : Int -> Int -> List Item -> Maybe ( Item, Int )
        findFirstIndexedBuiltin key index items =
            if Pine_builtin.head (Pine_builtin.int_add [ Pine_builtin.int_mul [ index, -1 ], Pine_builtin.length items, -1 ]) then
                let
                    item =
                        Pine_builtin.head (Pine_builtin.skip [ index, items ])
                in
                if item.key == key then
                    Just ( item, index )
                else
                    findFirstIndexedBuiltin key (index + 1) items
            else
                Nothing

        testFirstWithoutIndex : Int -> List Item -> Maybe Item
        testFirstWithoutIndex key items =
            case items of
                item :: rest ->
                    if item.key == key then
                        Just item
                    else
                        testFirstWithoutIndex key rest

                [] ->
                    Nothing

        testSingletonHead : Int -> List Item -> Maybe ( Item, Int )
        testSingletonHead key items =
            findSingletonHead key 0 items

        findSingletonHead : Int -> Int -> List Item -> Maybe ( Item, Int )
        findSingletonHead key index items =
            case singletonHead (List.drop index items) of
                Just item ->
                    if item.key == key then
                        Just ( item, index )
                    else
                        findSingletonHead key (index + 1) items

                Nothing ->
                    Nothing

        singletonHead : List a -> Maybe a
        singletonHead items =
            case items of
                item :: [] ->
                    Just item

                _ ->
                    Nothing
        """;

    private static readonly Lazy<IReadOnlyDictionary<string, PineValue>> s_functions =
        new(
            () => ElmCompilerTestHelper.CompileElmModules([ModuleText], disableInlining: false).parsedEnv
            .Modules.Single(module => module.moduleName is "Test").moduleContent.FunctionDeclarations);

    private static readonly PineValue s_before = Item(4, "before");

    private static readonly PineValue s_first = Item(7, "first");

    private static readonly PineValue s_last = Item(7, "last");

    private static readonly PineValue s_after = Item(9, "after");

    private static readonly PineValue s_items = PineValue.List([s_before, s_first, s_last, s_after]);

    private static readonly PineValue s_nothing = ElmValueEncoding.TagAsPineValue("Nothing", []);

    [Fact]
    public void Portable_search_bodies_use_supported_builtins() =>
        CompiledBuiltinTests.AssertSupportedBuiltins(s_functions.Value.Values);

    [Theory]
    [InlineData("testFirst", false)]
    [InlineData("testFirstIndexed", false)]
    [InlineData("testFirstIndexedBuiltin", false)]
    [InlineData("testLast", true)]
    public void Find_captured_key_returns_the_requested_occurrence(string functionName, bool reverse)
    {
        var duplicate =
            AssertFind(functionName, 7, s_items, reverse ? Just(s_last, 2) : Just(s_first, 1), 2, reverse, true);

        var first = AssertFind(functionName, 4, s_items, Just(s_before, 0), reverse ? 4 : 1, reverse, true);
        var miss = AssertFind(functionName, 5, s_items, s_nothing, 4, reverse, true);
        var empty = AssertFind(functionName, 7, PineValue.EmptyList, s_nothing, 0, reverse, true);

        first.PhysicalDispatchCount.Should().Be(duplicate.PhysicalDispatchCount);
        (first.InstructionCount - duplicate.InstructionCount).Should().Be(reverse ? 2 : -1);
        miss.PhysicalDispatchCount.Should().Be(empty.PhysicalDispatchCount);
        (miss.InstructionCount - empty.InstructionCount).Should().Be(4);
    }

    [Theory]
    [InlineData("findFirstIndexed")]
    [InlineData("findFirstIndexedBuiltin")]
    public void Find_captured_key_indexed_helper_honors_a_nonzero_start(string functionName)
    {
        var (report, _) = Evaluate(functionName, [Integer(7), Integer(2), s_items]);
        report.ReturnValue.Evaluate().Should().Be(Just(s_last, 2));
    }

    [Fact]
    public void Find_captured_key_can_return_the_item_without_an_index()
    {
        AssertFind("testFirstWithoutIndex", 7, s_items, Just(s_first), 2, false, false);
        AssertFind("testFirstWithoutIndex", 5, s_items, s_nothing, 4, false, false);
    }

    [Fact]
    public void Find_captured_key_does_not_fuse_a_head_with_a_tail_pattern()
    {
        var (report, trace) = Evaluate("testSingletonHead", [Integer(7), s_items]);
        report.ReturnValue.Evaluate().Should().Be(s_nothing);
        trace.Should().NotContain(step => step.Instruction.Kind == StackInstructionKind.List_Find);
    }

    [Fact]
    public void Find_captured_key_template_runs_on_the_shared_CSharp_path()
    {
        var (expression, environment) = Prepare("testLast", [Integer(7), s_items], new PineVMParseCache());

        var compiled =
            PineCSharpCompiler.Compile(expression)
            .Extract(error => throw new InvalidOperationException(error.Describe()));

        using var assembly =
            PineCSharpAssembly.Load(compiled).Extract(
                error => throw new InvalidOperationException(string.Join("\n", error)));

        assembly.Evaluate(PineValueInProcess.Create(environment))!.Evaluate().Should().Be(Just(s_last, 2));
    }

    private static EvalWorkCounters AssertFind(
        string functionName, int key, PineValue items, PineValue expected, int tested, bool reverse, bool includeIndex)
    {
        var (report, trace) = Evaluate(functionName, [Integer(key), items], expected);
        report.ReturnValue.Evaluate().Should().Be(expected);

        var find =
            trace.Where(step => step.Instruction.Kind == StackInstructionKind.List_Find).Should()
            .ContainSingle().Which;

        find.Instruction.Find!.Reverse.Should().Be(reverse);
        find.Instruction.Find.IncludeIndex.Should().Be(includeIndex);
        find.Instruction.Find.Predicate.EvalCount.Should().Be(0);
        find.Instruction.Find.CaptureCount.Should().Be(1);

        var address = find.Instruction.Slots!;
        var frameInput = find.LoadFrameInput().EvaluatedArguments;
        frameInput[address.Inputs[0]].Should().Be(items);
        frameInput[address.Inputs[1]].Should().Be(Integer(key));
        address.Outputs.Length.Should().Be(includeIndex ? 2 : 1);

        var next = trace[trace.IndexOf(find) + 1];
        next.FrameIndex.Should().Be(find.FrameIndex);
        var hit = !expected.Equals(s_nothing);
        next.InstructionPointer.Should().Be(find.InstructionPointer + (hit ? find.Instruction.JumpOffset!.Value : 1));

        if (!hit)
        {
            var missPath = trace.Skip(trace.IndexOf(find) + 1).TakeWhile(step => step.FrameIndex == find.FrameIndex);

            missPath.SelectMany(step => step.Instruction.Slots!.Inputs.Concat(step.Instruction.Slots.Outputs)).Should()
                .NotIntersectWith(address.Outputs);
        }

        report.Counters.LoopIterationCount.Should().Be(tested);
        return report.Counters;
    }

    private static (EvaluationReport, List<ExecutedStackInstruction>) Evaluate(
        string functionName, IReadOnlyList<PineValue> arguments, PineValue? portableResult = null)
    {
        var trace = new List<ExecutedStackInstruction>();
        var parseCache = new PineVMParseCache();
        var (expression, environment) = Prepare(functionName, arguments, parseCache);

        if (portableResult is not null)
        {
            ExpressionInterpreter.WithoutEvalCaching(parseCache).EvaluateExpression(expression, environment)
                .Extract(error => throw new InvalidOperationException(error))
                .Should().Be(portableResult);
        }

        var vm =
            ElmCompilerTestHelper.PineVMForProfiling(
                _ => { },
                enableTailRecursionOptimization: true,
                reportExecutedStackInstruction: (in step) => trace.Add(step));

        return
            (vm.EvaluateExpressionOnCustomStack(
                expression,
                environment,
                ElmCompilerTestHelper.DefaultTestEvaluationConfig)
            .Extract(error => throw new InvalidOperationException(error.ToString())),
            trace);
    }

    private static (Expression, PineValue) Prepare(
        string functionName, IReadOnlyList<PineValue> arguments, PineVMParseCache parseCache)
    {
        var function =
            FunctionRecord.ParseFunctionRecordTagged(s_functions.Value[functionName], parseCache)
            .Extract(error => throw new InvalidOperationException(error));

        return
            ElmInteractiveEnvironment.ApplyFunctionArgumentsForEvalExpr(function, arguments)
            .Extract(error => throw new InvalidOperationException(error));
    }

    private static PineValue Item(int key, string payload) =>
        ElmValueEncoding.ElmValueAsPineValue(
            new ElmValue.ElmRecord([("key", ElmValue.Integer(key)), ("payload", ElmValue.StringInstance(payload))]));

    private static PineValue Integer(int value) =>
        IntegerEncoding.EncodeSignedInteger(value);

    private static PineValue Just(PineValue item, int? index = null) =>
        ElmValueEncoding.TagAsPineValue("Just", [index is { } i ? PineValue.List([item, Integer(i)]) : item]);
}

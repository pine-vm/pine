using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.Elm.ElmCompilerInDotnet.PrecompiledLeaves;
using Pine.Core.Elm.Syntax.Interpreter;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Tests.Elm.ElmCompilerTests;
using System;
using System.Linq;
using Xunit;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet.ElmCompilerTests;

public class RuntimeErrorParityTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Elm_caller_propagates_debug_todo_as_data_without_confusing_it_with_an_empty_list(bool disableInlining)
    {
        var (compiled, pipeline) =
            ElmCompilerTestHelper.CompileElmModules(
                [
                    """
                    module Callee exposing (choose)

                    choose : Bool -> List Int
                    choose shouldCrash =
                        if shouldCrash then Debug.todo "example" else []
                    """,
                    """
                    module Test exposing (observe, pure)

                    import Callee

                    observe : Bool -> List Int
                    observe shouldCrash =
                        List.reverse (Callee.choose shouldCrash)

                    pure : Bool -> List Int
                    pure _ =
                        []
                    """
                ],
                disableInlining);

        var parseCache = new PineVMParseCache();
        var vm = ExpressionInterpreter.WithoutEvalCaching(parseCache);

        var functions =
            compiled.Modules.Single(module => module.moduleName is "Test").moduleContent.FunctionDeclarations;

        Evaluate("observe", PineKernelValues.FalseValue).Should().Be(DebugOk(PineValue.EmptyList));
        Evaluate("observe", PineKernelValues.TrueValue).Should().Be(DebugTodo("example"));
        Evaluate("pure", PineKernelValues.TrueValue).Should().Be(PineValue.EmptyList);

        pipeline.RootFunctionReturnsDebugResult.Keys.Should().BeEquivalentTo(pipeline.RootDeclarationNames);
        pipeline.RootFunctionReturnsDebugResult[DeclQualifiedName.FromString("Callee.choose")].Should().BeTrue();
        pipeline.RootFunctionReturnsDebugResult[DeclQualifiedName.FromString("Test.observe")].Should().BeTrue();
        pipeline.RootFunctionReturnsDebugResult[DeclQualifiedName.FromString("Test.pure")].Should().BeFalse();

        PineValue Evaluate(string name, PineValue argument) =>
            EvaluateFunction(vm, parseCache, functions[name], argument);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Debug_todo_propagates_through_higher_order_calls_and_preserves_dynamic_messages(bool disableInlining)
    {
        var compiled =
            ElmCompilerTestHelper.CompileElmModules(
                [
                    """
                    module Test exposing (..)

                    crash = Debug.todo

                    apply function argument = 1 + function argument

                    direct shouldCrash message =
                        if shouldCrash then
                            Debug.todo message
                        else
                            42

                    indirect shouldCrash message =
                        apply (if shouldCrash then crash else always 41) message

                    pure message =
                        apply (always 41) message

                    call function argument =
                        identity function argument

                    overApplied message =
                        call crash message

                    partiallyApplied message =
                        let
                            f prefix suffix = Debug.todo (prefix ++ suffix)
                            partial = f "prefix: "
                        in
                        [ partial message ]
                    """
                ],
                disableInlining).parsedEnv;

        const string text = "unfinished\n\"details\": \u03bb";
        var message = ElmValueEncoding.StringAsPineValue(text);
        var fortyTwo = IntegerEncoding.EncodeSignedInteger(42);

        var declarations =
            compiled.Modules.Single(module => module.moduleName is "Test").moduleContent.FunctionDeclarations;

        var parseCache = new PineVMParseCache();

        foreach (var vm in new IPineVM[]
        {
            ExpressionInterpreter.WithoutEvalCaching(parseCache),
            ElmCompilerTestHelper.PineVMForProfiling(_ => { }),
        })
        {
            foreach (var name in new[] { "direct", "indirect" })
            {
                Evaluate(name, PineKernelValues.FalseValue, message).Should().Be(DebugOk(fortyTwo));
                Evaluate(name, PineKernelValues.TrueValue, message).Should().Be(DebugTodo(text));
            }

            Evaluate("pure", message).Should().Be(fortyTwo);
            Evaluate("overApplied", message).Should().Be(DebugTodo(text));
            Evaluate("partiallyApplied", message).Should().Be(DebugTodo("prefix: " + text));

            PineValue Evaluate(string name, params PineValue[] arguments) =>
                EvaluateFunction(vm, parseCache, declarations[name], arguments);
        }

        ElmInterpreterEnvironment.Create(Array.Empty<string>())
            .Extract(error => throw new Exception(error))
            .Evaluate("Debug.todo \"unfinished\\n\\\"details\\\": \\u{03BB}\"")
            .IsErrOrNull()!.Message.Should().Contain($"Debug.todo: \"{text}\"");
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Debug_todo_sequences_demanded_values_without_changing_ordinary_elm_tags(bool disableInlining)
    {
        var (compiled, _) =
            ElmCompilerTestHelper.CompileElmModules(
                [
                    """
                    module Test exposing (..)

                    type Example = DebugTodo String (List String)

                    apply function argument = function argument

                    tag shouldCrash =
                        case apply (if shouldCrash then Debug.todo else \s -> DebugTodo s []) "message" of
                            DebugTodo message _ -> message

                    shortCircuit flag =
                        flag && Debug.todo "right operand"

                    ignored message =
                        let
                            _ = Debug.todo message
                        in
                        1

                    loop remaining =
                        if remaining == 0 then Debug.todo "recursive" else relay (remaining - 1)

                    relay remaining =
                        loop remaining

                    piped message =
                        message |> (identity >> Debug.todo)
                    """
                ],
                disableInlining);

        var parseCache = new PineVMParseCache();
        var vm = ExpressionInterpreter.WithoutEvalCaching(parseCache);

        var functions =
            compiled.Modules.Single(module => module.moduleName is "Test").moduleContent.FunctionDeclarations;

        Evaluate("tag", PineKernelValues.FalseValue).Should().Be(
            DebugOk(ElmValueEncoding.StringAsPineValue("message")));

        Evaluate("tag", PineKernelValues.TrueValue).Should().Be(DebugTodo("message"));
        Evaluate("shortCircuit", PineKernelValues.FalseValue).Should().Be(DebugOk(PineKernelValues.FalseValue));
        Evaluate("shortCircuit", PineKernelValues.TrueValue).Should().Be(DebugTodo("right operand"));

        Evaluate("ignored", ElmValueEncoding.StringAsPineValue("unused binding")).Should().Be(
            DebugTodo("unused binding"));

        Evaluate("relay", IntegerEncoding.EncodeSignedInteger(3)).Should().Be(DebugTodo("recursive"));
        Evaluate("piped", ElmValueEncoding.StringAsPineValue("pipeline")).Should().Be(DebugTodo("pipeline"));

        PineValue Evaluate(string name, PineValue argument) =>
            EvaluateFunction(vm, parseCache, functions[name], argument);
    }

    private static PineValue EvaluateFunction(
        IPineVM vm, PineVMParseCache parseCache, PineValue function, params PineValue[] arguments) =>
        ElmInteractiveEnvironment.ApplyFunction(
            vm,
            FunctionRecord.ParseFunctionRecordTagged(function, parseCache).Extract(error => throw new Exception(error)),
            arguments)
        .Extract(error => throw new Exception(error));

    private static PineValue DebugOk(PineValue value) =>
        ElmValueEncoding.TagAsPineValue("DebugOk", [value, PineValue.EmptyList]);

    private static PineValue DebugTodo(string message) =>
        ElmValueEncoding.TagAsPineValue(
            "DebugTodo",
            [
            ElmValueEncoding.StringAsPineValue(message),
            PineValue.EmptyList
            ]);

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void Invalid_raw_record_operations_return_the_default_without_a_Pine_crash(bool update, bool missingField)
    {
        var record =
            missingField
            ?
            ElmValueEncoding.ElmRecordAsPineValue([("present", IntegerEncoding.EncodeSignedInteger(1))])
            :
            IntegerEncoding.EncodeSignedInteger(1234);

        var field = StringEncoding.ValueFromString("missing");

        var argument =
            update
            ?
            PineValue.List([PineValue.List([field, IntegerEncoding.EncodeSignedInteger(2)])])
            :
            field;

        var environment = PineValue.List([record, argument]);

        var function =
            update
            ?
            RecordRuntime.PineFunctionForRecordUpdateAsValue
            :
            RecordRuntime.PineFunctionForRecordAccessAsValue;

        var expression =
            ExpressionEncoding.ParseExpressionFromValue(function).Extract(error => throw new Exception(error));

        foreach (var vm in new IPineVM[]
        {
            ExpressionInterpreter.WithoutEvalCaching(new PineVMParseCache()),
            ElmCompilerTestHelper.PineVMForProfiling(_ => { }),
        })
        {
            vm.EvaluateExpression(expression, environment).IsOkOrNull().Should().Be(PineValue.EmptyList);
        }

        var leaf =
            update
            ?
            CoreRecordPrecompiledLeaves.RecordUpdateLeafDelegate(PineValueInProcess.Create(environment))
            :
            CoreRecordPrecompiledLeaves.RecordAccessLeafDelegate(PineValueInProcess.Create(environment));

        leaf.Should().BeNull("invalid raw inputs must use the portable helper's default");
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(true, true)]
    public void Non_exhaustive_integer_and_list_cases_are_rejected_before_emission(
        bool disableInlining,
        bool largeScrutinee)
    {
        var caseSource =
            largeScrutinee
            ?
            "case [ " + string.Join(", ", Enumerable.Repeat("n", 401)) +
            " ] of\n        [] -> 10\n        [ one ] -> 20"
            :
            "case n of\n        0 -> 10\n        1 -> 20";

        AssertFrontendError(
            $$"""
            module Test exposing (..)
            f n =
                {{caseSource}}
            """,
            "f",
            "Non-exhaustive case expression",
            disableInlining);
    }

    [Theory]
    [InlineData("let r = 1234 in r.missing", ElmRuntimeErrorMessages.RecordAccessOnNonRecord)]
    [InlineData("let r = 1234 in { r | missing = 2 }", ElmRuntimeErrorMessages.RecordUpdateOnNonRecord)]
    [InlineData("{ present = 1 }.missing", "Record does not contain a field named 'missing'.")]
    [InlineData("let r = { present = 1 } in { r | missing = 2 }", "Cannot update field \"missing\" because it does not exist on the record.")]
    [InlineData(".missing 1234", ElmRuntimeErrorMessages.RecordAccessOnNonRecord)]
    [InlineData("let { missing } = { present = 1 } in missing", "Record does not contain a field named 'missing'.")]
    public void Invalid_record_operations_are_rejected_before_emission(string source, string expected)
    {
        foreach (var disableInlining in new[] { false, true })
        {
            AssertFrontendError(
                "module Test exposing (..)\nvalue =\n    " + source,
                "value",
                expected,
                disableInlining);
        }

        ElmInterpreterEnvironment.Create(Array.Empty<string>())
            .Extract(error => throw new Exception(error)).Evaluate(source)
            .IsErrOrNull()!.Message.Should().Contain(expected);
    }

    [Theory]
    [InlineData("    Item [] -> 0\n    Empty -> 1", false)]
    [InlineData("    Item (_ :: _) -> 0\n    Empty -> 1", false)]
    [InlineData("    Item [] -> 0\n    Item (_ :: _) -> 2\n    Empty -> 1", true)]
    [InlineData("    Item _ -> 0\n    _ -> 1", true)]
    public void Case_coverage_checks_nested_patterns_without_requiring_a_wildcard(
        string branches, bool exhaustive)
    {
        var source =
            "module Test exposing (..)\ntype Value = Empty | Item (List Int)\nf value =\n  case value of\n" + branches;

        var result = CompileOnly(source, "f", disableInlining: false);

        if (exhaustive)
            result.IsOk().Should().BeTrue();

        else
            result.IsErrOrNull().Should().Contain("Non-exhaustive case expression");
    }

    private static void AssertFrontendError(string source, string root, string expected, bool disableInlining) =>
        CompileOnly(source, root, disableInlining).IsErrOrNull().Should().Contain($"Test.{root}").And.Contain(expected);

    private static Result<string, (PineValue compiledEnvValue, CompilationPipelineStageResults pipelineStageResults)>
        CompileOnly(string source, string root, bool disableInlining)
    {
        return
            ElmCompiler.CompileInteractiveEnvironment(
                TestCase.DefaultAppWithoutPackages([source]).AsFileTree(),
                [DeclQualifiedName.Create(["Test"], root)],
                syntaxOptimization: ElmCompilerTestHelper.SyntaxOptimizationFromDisableInlining(disableInlining));
    }
}

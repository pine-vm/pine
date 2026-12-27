using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.Elm.ElmInElm;
using Pine.Core.Encodings;
using Pine.Core.Files;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Text;
using Xunit;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet.SequentialIR;

public class SharedCallInputsTests
{
    [Theory]
    [InlineData("runPair")]
    [InlineData("runInt")]
    public void A_branching_consumer_reuses_the_scanned_location_without_a_frame(string entry)
    {
        const string module =
            """
            module Main exposing (runPair, runInt)

            import ElmSyntax.Concrete.Parser.StringParsing exposing (skipInlineWhitespace)

            runPair : String -> ( Int, Int )
            runPair source =
                afterWhitespacePair source (location (skipInlineWhitespace source 0))

            runInt : String -> Int
            runInt source =
                afterWhitespaceInt source (location (skipInlineWhitespace source 0))

            location : Int -> ( Int, Int, Int )
            location offset =
                ( offset, 1, offset + 1 )

            afterWhitespacePair : String -> ( Int, Int, Int ) -> ( Int, Int )
            afterWhitespacePair source ( offset, row, column ) =
                case String.left 2 (String.dropLeft offset source) of
                    "--" ->
                        ( offset, column )

                    _ ->
                        ( offset, row )

            afterWhitespaceInt : String -> ( Int, Int, Int ) -> Int
            afterWhitespaceInt source ( offset, row, column ) =
                case String.left 2 (String.dropLeft offset source) of
                    "--" ->
                        offset + column

                    _ ->
                        offset + row
            """;

        var package =
            BundledFiles.CompilerSourceContainerFilesDefault.Value
            .GetNodeAtPath(["pine-elm-syntax", "src"]) ??
            throw new InvalidOperationException("Missing parser sources.");

        var (compiled, _) =
            ElmCompiler.CompileInteractiveEnvironment(
                package.SetNodeAtPathSorted(["Main.elm"], FileTree.File(Encoding.UTF8.GetBytes(module))),
                [DeclQualifiedName.FromString("Main." + entry)])
            .Extract(error => throw new InvalidOperationException(error));

        var parsed =
            ElmInteractiveEnvironment.ParseInteractiveEnvironment(compiled)
            .Extract(error => throw new InvalidOperationException(error));

        var parser =
            FunctionRecord.ParseFunctionRecordTagged(
                parsed.Modules.Single(item => item.moduleName == "Main").moduleContent.FunctionDeclarations[entry],
                new PineVMParseCache())
            .Extract(error => throw new InvalidOperationException(error));

        var trace = new List<ExecutedStackInstruction>();

        var vm =
            ElmCompilerTestHelper.PineVMForProfiling(
                _ => { },
                enableTailRecursionOptimization: true,
                reportExecutedStackInstruction: (in step) => trace.Add(step));

        var hit = Evaluate("    --", 4, 5);
        Evaluate("    x", 4, 1);
        var longerHit = Evaluate(new string(' ', 64) + "--", 64, 65);

        longerHit.PhysicalDispatchCount.Should().Be(hit.PhysicalDispatchCount);
        (longerHit.InstructionCount - hit.InstructionCount).Should().Be(60);

        EvaluationReport Evaluate(string input, int offset, int expected)
        {
            trace.Clear();

            var (expression, environment) =
                ElmInteractiveEnvironment.ApplyFunctionArgumentsForEvalExpr(
                    parser,
                    [ElmValueEncoding.StringAsPineValue(input)])
                .Extract(error => throw new InvalidOperationException(error));

            var result =
                vm.EvaluateExpressionOnCustomStack(
                    expression,
                    environment,
                    ElmCompilerTestHelper.DefaultTestEvaluationConfig)
                .Extract(error => throw new InvalidOperationException(error.ToString()));

            var expectedValue =
                entry == "runPair"
                ?
                PineValue.List(
                    [IntegerEncoding.EncodeSignedInteger(offset), IntegerEncoding.EncodeSignedInteger(expected)])
                :
                IntegerEncoding.EncodeSignedInteger(offset + expected);

            result.ReturnValue.Evaluate().Should().Be(expectedValue);
            trace.Should().ContainSingle(step => step.Instruction.Kind == StackInstructionKind.Scan_Slice_While_Const);
            result.FrameCount.Should().Be(1);
            result.InvocationCount.Should().Be(0);
            return result;
        }
    }
}

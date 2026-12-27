using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Encodings;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Linq;
using Xunit;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet.SequentialIR;

public class ChoiceInliningTests
{
    [Theory]
    [InlineData("mapped")]
    [InlineData("chained")]
    [InlineData("pipeline")]
    public void Mapping_a_recursive_result_does_not_repeat_the_producer(string entry)
    {
        const string module =
            """
            module Main exposing (..)

            walk n =
                if n <= 0 then
                    Ok { first = n, second = n - 1 }
                else
                    walk (n - 1)

            project state =
                ( state.first, state.second )

            named n =
                walk n |> Result.map project

            mapped n =
                walk n |> Result.map (\state -> ( state.first, state.second ))

            chained n =
                walk n |> Result.andThen (\state -> Ok ( state.first, state.second ))

            pipeline n =
                walk n
                    |> Result.map (\state -> ( state.first, state.second ))
                    |> Result.mapError (\error -> error + 1)
            """;

        var functions =
            ElmCompilerTestHelper.CompileElmModules([module], disableInlining: false)
            .parsedEnv.Modules.Single(item => item.moduleName == "Main").moduleContent.FunctionDeclarations;

        // Measure the additional work per input step without an invocation cache.
        // A tag check and two field reads must still traverse the input only once.
        EvaluationReport Evaluate(string name, int depth)
        {
            var function =
                FunctionRecord.ParseFunctionRecordTagged(functions[name], new PineVMParseCache())
                .Extract(error => throw new InvalidOperationException(error));

            return
                ElmCompilerTestHelper.CreateFunctionInvocationDelegate(function)(
                    [IntegerEncoding.EncodeSignedInteger(depth)]).evalReport;
        }

        static long Work(EvaluationReport report) =>
            report.InvocationCount + report.LoopIterationCount;

        var shallow = Evaluate("named", 8);
        var deep = Evaluate("named", 40);
        var shortRun = Evaluate(entry, 8);
        var longRun = Evaluate(entry, 40);

        shortRun.ReturnValue.Evaluate().Should().Be(shallow.ReturnValue.Evaluate());
        longRun.ReturnValue.Evaluate().Should().Be(deep.ReturnValue.Evaluate());

        var oneTraversal = Work(deep) - Work(shallow);
        oneTraversal.Should().BeGreaterThan(0);
        (Work(longRun) - Work(shortRun)).Should().Be(oneTraversal);
    }
}

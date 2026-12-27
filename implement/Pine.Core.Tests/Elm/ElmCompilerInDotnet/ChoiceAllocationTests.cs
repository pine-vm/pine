using AwesomeAssertions;
using Pine.Core.Encodings;
using Pine.Core.IntermediateVM;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Linq;
using Xunit;

using VM = Pine.Core.Runtime.IntermediateVM.PineVM;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet;

public class ChoiceAllocationTests
{
    private static readonly Lazy<IReadOnlyDictionary<string, PineValue>> s_functions =
        new(
            () =>
            {
                var arms =
                    string.Join(
                        "\n\n",
                        Enumerable.Range(1, 160).Select(
                            i =>
                            $"        {i} ->\n            Ok {i * 3}"));

                var source =
                    $$"""
            module Pipeline exposing (..)

            lookup n =
                case n of
                    0 -> Err n
                    _ -> Ok n

            decode n =
                case n of
                    1 -> Err n
                    _ -> Ok n

            problem e =
                case e of
                    0 -> 10
                    1 -> 20
                    _ -> e

            prepare n =
                lookup n
                    |> Result.mapError problem
                    |> Result.andThen (\x -> decode x |> Result.mapError problem)
                    |> Result.andThen lookup
                    |> Result.withDefault 0

            inspect n =
                case lookup n of
                    Ok x ->
                        x

                    Err e ->
                        problem e

            exposure n =
                case n of
                    0 -> Nothing
                    _ -> Just n

            exposed x =
                case x of
                    1 -> False
                    _ -> True

            exists x =
                case x of
                    5 -> True
                    _ -> False

            accepts n =
                (exposure n |> Maybe.map exposed |> Maybe.withDefault False)
                    && (lookup n |> Result.map exists |> Result.withDefault False)

            matching ns =
                List.filter accepts ns

            large n =
                case n of
            {{arms}}

                    _ ->
                        Err n

            mapped n =
                lookup n |> Result.mapError problem |> Result.andThen large |> Result.map problem |> Result.withDefault 0

            optional n =
                case n of
            {{arms.Replace("Ok ", "Just ")}}

                    202 ->
                        Just n

                    _ ->
                        Nothing

            mappedMaybe n =
                exposure n |> Maybe.map problem |> Maybe.andThen optional |> Maybe.map problem |> Maybe.withDefault 0
            """;

                return
                    ElmCompilerTestHelper.CompileElmModules([source], disableInlining: false)
                    .parsedEnv.Modules.Single(m => m.moduleName == "Pipeline").moduleContent.FunctionDeclarations;
            });

    [Theory]
    [InlineData("inspect", 0, 10)]
    [InlineData("inspect", 4, 4)]
    [InlineData("prepare", 1, 0)]
    [InlineData("prepare", 0, 0)]
    [InlineData("prepare", 4, 4)]
    [InlineData("accepts", 0, 0)]
    [InlineData("accepts", 1, 0)]
    [InlineData("accepts", 5, 1)]
    [InlineData("mapped", 6, 18)]
    [InlineData("mapped", 201, 0)]
    [InlineData("mappedMaybe", 6, 18)]
    [InlineData("mappedMaybe", 201, 0)]
    [InlineData("mappedMaybe", 202, 202)]
    public void Immediate_choice_consumers_do_not_build_lists(string name, int input, int expected)
    {
        var (report, frames) = Run(name, IntegerEncoding.EncodeSignedInteger(input));

        var result =
            name == "accepts"
            ?
            (expected == 1 ? PineKernelValues.TrueValue : PineKernelValues.FalseValue)
            :
            IntegerEncoding.EncodeSignedInteger(expected);

        report.ReturnValue.Evaluate().Should().Be(result);
        report.BuildListCount.Should().Be(0);
        report.PhysicalListBuildCount.Should().Be(0);
        var code = frames.SelectMany(f => f.Instructions).ToArray();

        code.Select(op => op.Kind).Should().NotContain(
            kind =>
            kind == StackInstructionKind.Build_List || kind == StackInstructionKind.Build_List_With_Prefix ||
            kind == StackInstructionKind.Build_List_Or_Reuse);

        if (name.StartsWith("mapped", StringComparison.Ordinal))
        {
            var producer = frames.Skip(1).Single(f => f.Instructions.Count > 150);
            producer.ReturnLayout.SlotCount.Should().Be(2);
            producer.ReturnLayout.Slots[0].Path.Should().Equal(1);
            producer.ReturnLayout.Slots[1].Path.Should().Equal(2);
            var call = code.Single(op => ReferenceEquals(op.LinkedStackFrameInstructions, producer));
            call.Slots!.Outputs.Should().HaveCount(2);

            frames.Length.Should().BeLessThanOrEqualTo(
                3,
                "the small choice-mapping worker can consume and return the spread values in the caller");
        }
    }

    [Fact]
    public void Filter_combines_choice_predicates()
    {
        var result =
            Run(
                "matching",
                PineValue.List([.. new[] { 0, 1, 4, 5 }.Select(n => IntegerEncoding.EncodeSignedInteger(n))]));

        result.Report.ReturnValue.Evaluate().Should().Be(PineValue.List([IntegerEncoding.EncodeSignedInteger(5)]));
        result.Report.BuildListCount.Should().Be(0);
        // List.filter itself has branches constructing one or two selected items.
        var builders =
            result.Frames.SelectMany(f => f.Instructions).Where(
                op =>
                op.Kind is StackInstructionKind.Build_List or StackInstructionKind.Build_List_With_Prefix);

        builders.Select(op => (op.Kind, op.TakeCount)).Should().OnlyContain(
            item =>
            item.Kind == StackInstructionKind.Build_List && item.TakeCount <= 2);
    }

    internal static VM CreateVM(PineVMWorkProfile? profile = null) =>
        VM.CreateCustom(
            evalCache: null,
            evaluationConfigDefault: null,
            reportFunctionApplication: null,
            compilationEnvClasses: null,
            disableReductionInCompilation: false,
            selectPrecompiled: null,
            skipInlineForExpression: null,
            enableTailRecursionOptimization: true,
            parseCache: null,
            precompiledLeaves: SetupVM.DefaultPrecompiledLeaves,
            reportEnterPrecompiledLeaf: null,
            reportExitPrecompiledLeaf: null,
            optimizationParametersSerial: null,
            cacheFileStore: null,
            workProfile: profile);

    internal static Expression Application(string name) =>
        new Expression.Eval(Expression.LitralInst(s_functions.Value[name]), Expression.EnvironmentInstance);

    private static (EvaluationReport Report, StackFrameInstructions[] Frames) Run(string name, PineValue input)
    {
        var frames = new List<StackFrameInstructions>();
        using var profile = new PineVMWorkProfile(referenceCapacity: 0);
        var vm = CreateVM(profile);
        var expression = Application(name);

        EvaluationReport Evaluate() =>
            vm.EvaluateExpressionOnCustomStack(
                expression,
                input,
                VM.EvaluationConfig.Default,
                reportEnteredStackFrame: (in frame) => frames.Add(frame.Instructions))
            .Extract(error => throw new InvalidOperationException(error.ToString()));

        Evaluate();
        frames.Clear();
        var dispatches = profile[PineVMWorkProfile.Metric.PhysicalDispatches];
        var wrappers = profile[PineVMWorkProfile.Metric.CreateListCalls];
        var lists = profile[PineVMWorkProfile.Metric.ListValueConstructorAllocations];
        var report = Evaluate();

        (profile[PineVMWorkProfile.Metric.PhysicalDispatches] - dispatches)
            .Should().Be(report.PhysicalDispatchCount).And.BeGreaterThan(0);

        if (name != "matching")
        {
            profile[PineVMWorkProfile.Metric.CreateListCalls].Should().Be(wrappers);
            profile[PineVMWorkProfile.Metric.ListValueConstructorAllocations].Should().Be(lists);
        }

        var marker = StringEncoding.ValueFromString("<Choice>");

        foreach (var op in frames.SelectMany(f => f.Instructions))
        {
            if (op.Literal?.Evaluate() is not { } literal)
                continue;

            var items = literal is PineValue.ListValue list ? list.Items.ToArray() : [literal];
            items.Should().NotContain(marker);

            if (op.Kind == StackInstructionKind.Load_Literals)
            {
                foreach (var child in items.OfType<PineValue.ListValue>())
                    child.Items.ToArray().Should().NotContain(marker);
            }
        }

        return (report, [.. frames]);
    }
}

using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Threading;
using Xunit;

using VM = Pine.Core.Runtime.IntermediateVM.PineVM;

namespace Pine.Core.Tests.Runtime.IntermediateVM;

public class ListMapInstructionTests
{
    private static readonly Expression s_root = Expression.EnvironmentInstance;

    internal static StackFrameInstructions MapFrame(
        IReadOnlyList<int> callbackPath,
        IReadOnlyList<int> listPath) =>
        TestFrame.Create(
            StaticFunctionInterface.FromPathsSorted([callbackPath, listPath]),
            [
            StackInstruction.Local_Get(1),
            StackInstruction.Local_Get(0),
            StackInstruction.List_Map,
            StackInstruction.Return,
            ]);

    internal static VM CreateVm(
        Expression root,
        StackFrameInstructions? mapFrame = null,
        PineVMWorkProfile? profile = null,
        ReportExecutedStackInstruction? trace = null,
        IReadOnlyDictionary<PineValue, PrecompiledLeaf>? precompiledLeaves = null) =>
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
            precompiledLeaves: precompiledLeaves ?? new Dictionary<PineValue, PrecompiledLeaf>(),
            reportEnterPrecompiledLeaf: null,
            reportExitPrecompiledLeaf: null,
            optimizationParametersSerial: null,
            cacheFileStore: null,
            reportExecutedStackInstruction: trace,
            workProfile: profile,
            expressionCompilationOverrides:
            mapFrame is null
            ?
            null
            :
            new Dictionary<Core.Runtime.InternalExpression.Expression, ExpressionCompilation>
            {
                [Core.Runtime.InternalExpression.ExpressionConversion.FromCanonicalCached(root)] =
                new(Generic: mapFrame, Specialized: [])
            });

    [Fact]
    public void List_map_roundtrips_and_resumes_after_each_callback()
    {
        var frame = MapFrame([0], [1]);

        var rendering =
            StackInstructionTraceRenderer.RenderStackFrameInstructions(
                frame,
                StackInstructionTraceRenderer.RenderingOptions.Persistence);

        var restored =
            StackInstructionTextFormat.ParseStackFrameInstructions(
                rendering.Text,
                hash => rendering.ObservedValues.GetValueOrDefault(hash));

        var callback =
            Expression.BuiltinInst(
                "int_add",
                Expression.ListInst([Expression.EnvironmentInstance, Expression.LitralInst(Integer(1))]));

        var input = PineValue.List([.. Enumerable.Range(1, 200).Select(Integer)]);
        var dispatches = 0;

        var vm =
            CreateVm(
                s_root,
                restored,
                trace:
                (in ExecutedStackInstruction step) =>
                {
                    if (step.Instruction.Kind is StackInstructionKind.List_Map)
                        ++dispatches;
                });

        var report =
            vm.EvaluateExpressionOnCustomStack(
                s_root,
                PineValue.List([ExpressionEncoding.EncodeExpressionAsValue(callback), input]),
                VM.EvaluationConfig.Default with { StackDepthLimit = 2 })
            .Extract(error => throw new InvalidOperationException(error.ToString()));

        report.ReturnValue.Evaluate().Should().Be(PineValue.List([.. Enumerable.Range(2, 200).Select(Integer)]));
        report.LoopIterationCount.Should().Be(200);
        report.Counters.PhysicalListBuildCount.Should().Be(1);
        dispatches.Should().Be(1);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void List_map_does_not_invoke_the_callback_if_there_are_no_list_items(bool emptyList)
    {
        var vm = CreateVm(s_root, MapFrame([0], [1]));
        var input = emptyList ? PineValue.EmptyList : PineValue.Blob([7]);

        var report =
            vm.EvaluateExpressionOnCustomStack(
                s_root,
                PineValue.List([PineValue.Blob([99]), input]),
                VM.EvaluationConfig.Default with { InvocationCountLimit = 0 })
            .Extract(error => throw new InvalidOperationException(error.ToString()));

        report.ReturnValue.Evaluate().Should().Be(PineValue.EmptyList);
        report.InvocationCount.Should().Be(0);
    }

    [Fact]
    public void List_map_enforces_loop_quota_and_cancels_between_callbacks()
    {
        var frame = MapFrame([0], [1]);
        var callback = Expression.BuiltinInst("length", Expression.EnvironmentInstance);

        var input =
            PineValue.List(
                [ExpressionEncoding.EncodeExpressionAsValue(callback), PineValue.List([Integer(8), Integer(9)])]);

        var result =
            CreateVm(s_root, frame).EvaluateExpressionOnCustomStack(
                s_root,
                input,
                VM.EvaluationConfig.Default with { LoopIterationCountLimit = 1 });

        result.IsErrOrNull()!.Reason.Should().Be(
            new EvaluationErrorReason.QuotaExhausted(EvaluationQuotaKind.LoopIterationCount, 1));

        using var cancellation = new CancellationTokenSource();

        var vm =
            CreateVm(
                s_root,
                frame,
                trace:
                (in ExecutedStackInstruction step) =>
                {
                    if (step.Instruction.Kind is StackInstructionKind.Length)
                        cancellation.Cancel();
                });

        vm.EvaluateExpressionOnCustomStack(s_root, input, VM.EvaluationConfig.Default, cancellation.Token)
            .IsErrOrNull()!.Reason.Should().BeOfType<EvaluationErrorReason.CancellationRequested>();
    }

    [Fact]
    public void List_map_resumes_when_a_callback_completes_without_a_child_frame()
    {
        var encodedCallback =
            ExpressionEncoding.EncodeExpressionAsValue(
                Expression.BuiltinInst("length", Expression.EnvironmentInstance));

        var visited = new List<PineValue>();
        var items = new[] { Integer(8), Integer(1), Integer(9) };

        var vm =
            CreateVm(
                s_root,
                MapFrame([0], [1]),
                precompiledLeaves:
                new Dictionary<PineValue, PrecompiledLeaf>
                {
                    [encodedCallback] =
                    item =>
                    {
                        visited.Add(item.Evaluate());
                        return PineValueInProcess.CreateList([item, item]);
                    }
                });

        var report =
            vm.EvaluateExpressionOnCustomStack(
                s_root,
                PineValue.List([encodedCallback, PineValue.List(items)]),
                VM.EvaluationConfig.Default with { StackDepthLimit = 1 })
            .Extract(error => throw new InvalidOperationException(error.ToString()));

        visited.Should().Equal(items);

        report.ReturnValue.Evaluate().Should().Be(
            PineValue.List([.. items.Select(item => PineValue.List([item, item]))]));

        report.Counters.FrameCount.Should().Be(1);
    }

    private static PineValue Integer(int value) => IntegerEncoding.EncodeSignedInteger(value);
}

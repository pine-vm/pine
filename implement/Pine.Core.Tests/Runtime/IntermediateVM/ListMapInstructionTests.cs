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

    private static StackFrameInstructions FindFrame(bool reverse = false) =>
        new(
            StaticFunctionInterface.FromPathsSorted([[0], [1]]),
            [
            StackInstruction.List_Map_Find(foundJumpOffset: 2, reverse) with { Slots = new([1, 0], [1]) },
            // The original input must survive a miss, even though it aliases the result slot.
            StackInstruction.Return with { Slots = new([1], []) },
            StackInstruction.Return with { Slots = new([1], []) }
            ],
            slotCount: 2,
            localSlotCount: 2,
            logicalSlotCount: 2);

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void List_map_find_roundtrips_and_leaves_the_destination_untouched_on_miss(bool reverse)
    {
        var rendering =
            StackInstructionTraceRenderer.RenderStackFrameInstructions(
                FindFrame(reverse),
                StackInstructionTraceRenderer.RenderingOptions.Persistence);

        var restored =
            StackInstructionTextFormat.ParseStackFrameInstructions(
                rendering.Text,
                hash => rendering.ObservedValues.GetValueOrDefault(hash));

        restored.Instructions[0].JumpOffset.Should().Be(2);
        restored.Instructions[0].MapFindReverse.Should().Be(reverse);
        var callback = ExpressionEncoding.EncodeExpressionAsValue(Expression.EnvironmentInstance);
        var invalid = PineValue.Blob([99]);
        var hit = PineValue.Blob([0]);
        var misses = PineValue.List([PineValue.EmptyBlob, PineValue.EmptyList]);
        // Use a distinct override key so the identity callback executes its real body.
        var root = Expression.LitralInst(PineValue.EmptyBlob);
        var vm = CreateVm(root, restored);

        Check(invalid, PineValue.EmptyList, PineValue.EmptyList, 0);
        Check(invalid, hit, hit, 0);
        Check(callback, misses, misses, 2);

        Check(
            callback,
            PineValue.List([PineValue.EmptyList, hit, Integer(8)]),
            reverse ? Integer(8) : hit,
            reverse ? 1 : 2);

        void Check(PineValue code, PineValue input, PineValue expected, int tested)
        {
            var report =
                vm.EvaluateExpressionOnCustomStack(
                    root,
                    PineValue.List([code, input]),
                    VM.EvaluationConfig.Default with { LoopIterationCountLimit = tested })
                .Extract(error => throw new InvalidOperationException(error.ToString()));

            report.ReturnValue.Evaluate().Should().Be(expected);
            report.LoopIterationCount.Should().Be(tested);
            report.Counters.PhysicalListBuildCount.Should().Be(0);
        }
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void List_map_find_observes_inline_callback_results_and_stops_immediately(bool reverse)
    {
        var callback = ExpressionEncoding.EncodeExpressionAsValue(Expression.EnvironmentInstance);
        var items = new[] { Integer(5), Integer(9), Integer(12) };
        var visited = new List<PineValue>();
        var hit = PineValue.List([PineValue.EmptyList]);

        var vm =
            CreateVm(
                s_root,
                FindFrame(reverse),
                precompiledLeaves:
                new Dictionary<PineValue, PrecompiledLeaf>
                {
                    [callback] =
                    item =>
                    {
                        visited.Add(item.Evaluate());
                        return PineValueInProcess.Create(visited.Count == 1 ? PineValue.EmptyBlob : hit);
                    }
                });

        var report =
            vm.EvaluateExpressionOnCustomStack(
                s_root,
                PineValue.List([callback, PineValue.List(items)]),
                VM.EvaluationConfig.Default with { StackDepthLimit = 1 })
            .Extract(error => throw new InvalidOperationException(error.ToString()));

        report.ReturnValue.Evaluate().Should().Be(hit);
        visited.Should().Equal((reverse ? items.Reverse() : items).Take(2));
    }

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
                (in step) =>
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

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void List_map_enforces_loop_quota_and_cancels_between_callbacks(bool find)
    {
        var frame = find ? FindFrame() : MapFrame([0], [1]);
        var callback = Expression.BuiltinInst("head", Expression.EnvironmentInstance);

        var input =
            PineValue.List(
                [
                ExpressionEncoding.EncodeExpressionAsValue(callback),
                PineValue.List([PineValue.EmptyList, PineValue.EmptyList])
                ]);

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
                (in step) =>
                {
                    if (step.StackFrameDepth > 1)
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

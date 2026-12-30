using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Runtime.IntermediateVM;
using Pine.Core.Tests.Testing;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Threading;
using Xunit;

using IntermediatePineVM = Pine.Core.Runtime.IntermediateVM.PineVM;

namespace Pine.Core.Tests.Runtime.IntermediateVM;

public class EvaluationCancellationTests
{
    private static readonly IntermediatePineVM.EvaluationConfig s_unboundedConfig =
        new(
            InvocationCountLimit: null,
            LoopIterationCountLimit: null,
            StackDepthLimit: null);

    [Fact]
    public void Cancellation_is_checked_before_evaluation_starts()
    {
        using var cancellation = new CancellationTokenSource();
        cancellation.Cancel();

        var error =
            CreateVm()
            .EvaluateExpressionOnCustomStack(
                Expression.EnvironmentInstance,
                PineValue.EmptyList,
                s_unboundedConfig,
                cancellationToken: cancellation.Token)
            .IsErrOrNull();

        error.Should().NotBeNull();
        error!.Reason.Should().Be(new EvaluationErrorReason.CancellationRequested());
        error.StackTrace.Should().BeEmpty();

        EvalWorkCountersFormatting.FormatCounts(error.Counters).ShouldBeWithDiff(
            """
            InvocationCount: 0
            BuildListCount: 0
            BuildListItemCount: 0
            LoopIterationCount: 0
            InstructionCount: 0
            PhysicalDispatchCount: 0
            SlotCopyCount: 0
            FrameCount: 0
            FrameSlotCount: 0
            LogicalFrameSlotCount: 0
            ArgumentSlotCount: 0
            PhysicalListBuildCount: 0
            ReifiedListBuildCount: 0
            MergeCheckCount: 0
            MergeReuseCount: 0
            ListReuseCheckCount: 0
            ListReuseCount: 0
            DeferredTemplateValueAllocationCount: 0
            TemplateDirectInvocationCount: 0
            DeferredTemplateValueMaterializationCount: 0
            TemplateConsolidatedEvalCount: 0
            ExpressionInterpreterInvocationCount: 0
            ExpressionInterpreterExpressionCount: 0
            ExpressionInterpreterLiteralCount: 0
            ExpressionInterpreterListCount: 0
            ExpressionInterpreterEvalCount: 0
            ExpressionInterpreterBuiltinCount: 0
            ExpressionInterpreterConditionalCount: 0
            ExpressionInterpreterEnvironmentCount: 0
            """);
    }

    [Fact]
    public void Cancellable_VM_interface_reports_cancellation_to_host()
    {
        using var cancellation = new CancellationTokenSource();
        cancellation.Cancel();

        Action evaluate =
            () =>
            ((ICancellablePineVM)CreateVm())
            .EvaluateExpression(
                Expression.EnvironmentInstance,
                PineValue.EmptyList,
                cancellation.Token);

        evaluate.Should().Throw<OperationCanceledException>();
    }

    [Fact]
    public void Cancellation_is_checked_before_an_invocation()
    {
        var headOfEnvironment =
            Expression.BuiltinInst(
                function: nameof(BuiltinFunction.head),
                input: Expression.EnvironmentInstance);

        var expression =
            new Expression.Eval(
                encoded: headOfEnvironment,
                environment: Expression.EnvironmentInstance);

        var environment =
            PineValue.List(
                [
                ExpressionEncoding.EncodeExpressionAsValue(expression),
                ]);

        using var cancellation = new CancellationTokenSource();

        var error =
            CreateVm(disableDirectContinueForSimpleEval: true)
            .EvaluateExpressionOnCustomStack(
                expression,
                environment,
                s_unboundedConfig,
                reportEnteredStackFrame:
                (in enteredFrame) =>
                {
                    if (enteredFrame.FrameExpression == expression)
                    {
                        cancellation.Cancel();
                    }
                },
                cancellationToken: cancellation.Token)
            .IsErrOrNull();

        error.Should().NotBeNull();
        error!.Reason.Should().Be(new EvaluationErrorReason.CancellationRequested());
        error.StackTrace.Should().ContainSingle();
        error.StackTrace[0].Expression.Should().Be(expression);
    }

    [Fact]
    public void List_find_counts_candidates_and_does_not_match_past_the_loop_quota()
    {
        var expression = Expression.EnvironmentInstance;
        var key = PineValue.Blob([63]);

        var predicate =
            Expression.BuiltinInst(
                nameof(BuiltinFunction.equal),
                Expression.ListInst(
                    [
                    Expression.BuiltinInst(nameof(BuiltinFunction.head), expression),
                    Expression.LitralInst(key)
                    ]));

        var frame =
            new StackFrameInstructions(
                StaticFunctionInterface.Generic,
                [
                    StackInstruction.List_Find(predicate, captureCount: 0, foundJumpOffset: 2)
                    with { Slots = new([0], [1]) },
                    StackInstruction.Return with { Slots = new([0], []) },
                    StackInstruction.Return with { Slots = new([1], []) }
                ],
                2,
                1,
                2);

        var source = PineValue.List([.. Enumerable.Repeat(PineValue.EmptyBlob, 1026), key]);

        var error =
            CreateVm(
                expressionCompilationOverrides:
                new Dictionary<Expression, ExpressionCompilation> { [expression] = new(frame, []) })
            .EvaluateExpressionOnCustomStack(
                expression,
                source,
                s_unboundedConfig with { LoopIterationCountLimit = 1025 })
            .IsErrOrNull();

        error.Should().NotBeNull();

        error!.Reason.Should().Be(
            new EvaluationErrorReason.QuotaExhausted(EvaluationQuotaKind.LoopIterationCount, 1025));

        error.Counters.LoopIterationCount.Should().Be(1026);
    }

    [Fact]
    public void Slice_scan_enforces_the_loop_quota_at_the_first_excess_advance()
    {
        var expression = Expression.EnvironmentInstance;

        var frame =
            new StackFrameInstructions(
                StaticFunctionInterface.FromPathsSorted([[0], [1]]),
                [
                    StackInstruction.Scan_Slice_While_Const(PineValue.List([PineValue.Blob([1])]), 1)
                    with { Slots = new([0, 1], [1]) },
                    StackInstruction.Return with { Slots = new([1], []) }
                ],
                2,
                2,
                2);

        var environment =
            PineValue.List(
                [
                PineValue.Blob([.. Enumerable.Repeat((byte)1, 2048)]),
                IntegerEncoding.EncodeSignedInteger(0)
                ]);

        var error =
            CreateVm(
                expressionCompilationOverrides:
                new Dictionary<Expression, ExpressionCompilation> { [expression] = new(frame, []) })
            .EvaluateExpressionOnCustomStack(
                expression,
                environment,
                s_unboundedConfig with { LoopIterationCountLimit = 1025 })
            .IsErrOrNull();

        error.Should().NotBeNull();

        error!.Reason.Should().Be(
            new EvaluationErrorReason.QuotaExhausted(EvaluationQuotaKind.LoopIterationCount, 1025));

        error.Counters.LoopIterationCount.Should().Be(1026);
    }

    [Fact]
    public void Cancellation_is_checked_on_every_jump_instruction_kind()
    {
        StackInstruction[][] instructionVariants =
            [
            [
                StackInstruction.Jump_Unconditional(1),
                StackInstruction.Push_Literal(PineValue.EmptyList),
                StackInstruction.Return,
            ],
            [
                StackInstruction.Push_Literal(PineValue.EmptyList),
                StackInstruction.Jump_If_Equal(1, PineValue.EmptyList),
                StackInstruction.Push_Literal(PineValue.EmptyList),
                StackInstruction.Return,
            ],
            [
                StackInstruction.Push_Literal(PineValue.EmptyList),
                new StackInstruction(
                    StackInstructionKind.Switch_Jump_If_Equal_Const,
                    SwitchJumpTable: []),
                StackInstruction.Push_Literal(PineValue.EmptyList),
                StackInstruction.Return,
            ],
            [
                StackInstruction.Push_Literal(PineValue.EmptyList),
                StackInstruction.Push_Literal(IntegerEncoding.EncodeSignedInteger(0)),
                StackInstruction.Switch_Jump_If_Slice_Skip_Var_Equal_Const(
                    [],
                    skipCountMultiplier: 1),
                StackInstruction.Push_Literal(PineValue.EmptyList),
                StackInstruction.Return,
            ],
            ];

        foreach (var instructions in instructionVariants)
        {
            var targetExpression = Expression.EnvironmentInstance;

            var targetInstructions =
                TestFrame.Create(
                    parameters: StaticFunctionInterface.FromPathsSorted([]),
                    instructions: instructions,
                    trackEnvConstraint: null);

            var rootExpression =
                new Expression.Eval(
                    encoded:
                    Expression.LitralInst(
                        ExpressionEncoding.EncodeExpressionAsValue(targetExpression)),
                    environment: Expression.EnvironmentInstance);

            var expressionCompilationOverrides =
                new Dictionary<Expression, ExpressionCompilation>
                {
                    [rootExpression] =
                    new ExpressionCompilation(
                        Generic:
                        TestFrame.Create(
                            parameters: StaticFunctionInterface.Generic,
                            instructions:
                            [
                            StackInstruction.Local_Get(0),
                            StackInstruction.Eval_Const(
                                ExpressionEncoding.EncodeExpressionAsValue(targetExpression)),
                            StackInstruction.Return,
                            ],
                            trackEnvConstraint: null),
                        Specialized: []),
                    [targetExpression] =
                    new ExpressionCompilation(
                        Generic: targetInstructions,
                        Specialized: []),
                };

            using var cancellation = new CancellationTokenSource();

            var error =
                CreateVm(expressionCompilationOverrides: expressionCompilationOverrides)
                .EvaluateExpressionOnCustomStack(
                    rootExpression,
                    PineValue.EmptyList,
                    s_unboundedConfig,
                    reportEnteredStackFrame:
                    (in enteredFrame) =>
                    {
                        if (enteredFrame.FrameExpression == targetExpression)
                        {
                            cancellation.Cancel();
                        }
                    },
                    cancellationToken: cancellation.Token)
                .IsErrOrNull();

            error.Should().NotBeNull();
            error!.Reason.Should().Be(new EvaluationErrorReason.CancellationRequested());
            error.StackTrace[0].Expression.Should().Be(targetExpression);
        }
    }

    private static IntermediatePineVM CreateVm(
        bool disableDirectContinueForSimpleEval = false,
        IReadOnlyDictionary<Expression, ExpressionCompilation>? expressionCompilationOverrides = null) =>
        IntermediatePineVM.CreateCustom(
            evalCache: null,
            evaluationConfigDefault: null,
            reportFunctionApplication: null,
            compilationEnvClasses: null,
            disableReductionInCompilation: true,
            disableDirectContinueForSimpleEval: disableDirectContinueForSimpleEval,
            selectPrecompiled: null,
            skipInlineForExpression: _ => false,
            enableTailRecursionOptimization: false,
            parseCache: null,
            precompiledLeaves: null,
            reportEnterPrecompiledLeaf: null,
            reportExitPrecompiledLeaf: null,
            optimizationParametersSerial: null,
            cacheFileStore: null,
            reportExecutedStackInstruction: null,
            expressionCompilationOverrides:
            expressionCompilationOverrides?.ToDictionary(
                pair => Core.Runtime.InternalExpression.ExpressionConversion.FromCanonicalCached(pair.Key),
                pair => pair.Value));
}

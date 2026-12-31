using AwesomeAssertions;
using Pine.Core.Addressing;
using Pine.Core.CodeAnalysis;
using Pine.Core.CodeGen.Pine;
using Pine.Core.Encodings;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Globalization;
using System.Linq;
using System.Numerics;
using System.Text.RegularExpressions;
using Xunit;

namespace Pine.Core.Tests.Runtime.IntermediateVM;

public partial class StackInstructionTextFormatTests
{
    private static readonly StackInstructionTraceRenderer.RenderingOptions s_persistence =
        StackInstructionTraceRenderer.RenderingOptions.Persistence;

    public static IEnumerable<object[]> InstructionKinds() =>
        Enum.GetValues<StackInstructionKind>().Select(kind => new object[] { kind });

    public static IEnumerable<object[]> Values() =>
        new PineValue[]
        {
            PineValue.EmptyBlob,
            PineValue.EmptyList,
            PineValue.Blob([255]),
            PineValue.Blob([4, 0, 1]),
            IntegerEncoding.EncodeSignedInteger(-123),
            StringEncoding.ValueFromString("quote \" slash \\ newline \n (x, y): hash 0x1234"),
            StringEncoding.ValueFromString(new string('x', 10000)),
            PineValue.Blob([.. Enumerable.Repeat((byte)255, 10000)]),
            IntegerEncoding.EncodeSignedInteger(BigInteger.One << 40000),
            PineValue.List([PineValue.EmptyBlob, PineValue.List([PineValue.Blob([255])])]),
            PineValue.List([.. Enumerable.Repeat<PineValue>(PineValue.EmptyList, 10000)])
        }
        .Select(value => new object[] { value });

    [Theory]
    [MemberData(nameof(InstructionKinds))]
    public void Persistence_round_trips_every_kind_and_every_instruction_field(StackInstructionKind kind)
    {
        var literal = PineValue.List([PineValue.Blob([255]), PineValue.EmptyBlob]);
        var expression = Expression.LitralInst(literal);

        var instruction =
            new StackInstruction(
                kind,
                Literal: PineValueInProcess.CreateFullyRepresented(literal),
                IntegerLiteral: -(BigInteger.One << 400),
                SkipCount: int.MinValue,
                TakeCount: int.MaxValue,
                ShiftCount: -32,
                JumpOffset: -1,
                OptimizedInvocation:
                new DirectInvocation(
                    expression,
                    ExpressionEncoding2024.EncodeExpressionAsValue(expression),
                    StaticFunctionInterface.FromPathsSorted([[1, 0], [], [2]])),
                SwitchJumpTable:
                ImmutableDictionary<PineValue, int>.Empty
                .Add(literal, 1)
                .Add(PineValue.EmptyBlob, -1),
                SliceSwitchCases: [new(literal, 3), new(PineValue.EmptyList, -1)])
            {
                Slots = new([3, 0, 3, int.MaxValue], [4, 2, 17], Work: 0, Builds: 2),
                IntegerRange = new(-(BigInteger.One << 380), BigInteger.One << 350),
                WordWidth = kind.IsWordInstruction() ? 32 : null,
                Find =
                kind is StackInstructionKind.List_Find ? new(expression, 2, Reverse: true, IncludeIndex: true) : null,
                Cursor =
                kind switch
                {
                    StackInstructionKind.List_Cursor_Init => new(5, Reverse: true),
                    StackInstructionKind.List_Cursor_Next => new(5, Projection: 2),
                    StackInstructionKind.List_Cursor_Index => new(5),

                    _ =>
                    null
                },
                TemplatePlan = PlanWithEveryRecipeVariant(),
                TemplateProducer = true
            };

        if (!Enum.TryParse<VmOpcode>(kind.ToString(), out _))
        {
            var persist = () => Render([instruction]);
            persist.Should().Throw<ArgumentException>();
            return;
        }

        var rendered = Render([instruction]);
        var parsed = StackInstructionTextFormat.ParseInstructions(rendered.Text, hash => rendered.ObservedValues[hash]);

        AssertInstruction(instruction, parsed.Should().ContainSingle().Which);
        Render(parsed).Text.Should().Be(rendered.Text);
        AssertFullHashes(rendered);
    }

    [Theory]
    [MemberData(nameof(Values))]
    public void Persistence_restores_exact_value_encodings_with_bounded_summaries(PineValue value)
    {
        var rendered = Render([Load(value)]);
        var parsed = StackInstructionTextFormat.ParseInstructions(rendered.Text, hash => rendered.ObservedValues[hash]);

        parsed[0].Literal!.Evaluate().Should().Be(value);
        rendered.Text.Length.Should().BeLessThan(700);
        rendered.ObservedValues[Hash(value)].Should().Be(value);
        AssertFullHashes(rendered);
    }

    [Fact]
    public void Persistence_uses_the_shared_readable_listing_and_full_references()
    {
        var value = IntegerEncoding.EncodeSignedInteger(3);
        var rendered = Render([Load(value), StackInstruction.Jump_If_Equal(0, value) with { Slots = new([0], []) }]);

        rendered.Text.Should().Be(
            $"""
            pine-ir 2

            sequence
            0: Load_Literal (Out: [0], Literal: Blob [2] (0x0403 | int 3 | hash 0x{Hash(value)}))
            jumps_arriving_from 1 (1)
            1: Jump_If_Equal_Const (In: [0], Literal: Blob [2] (0x0403 | int 3 | hash 0x{Hash(value)}), JumpOffset: 0 (to 1))
            """);

        var calls = new List<string>();

        StackInstructionTextFormat.ParseInstructions(
            rendered.Text,
            hash =>
            {
                calls.Add(hash);
                return rendered.ObservedValues[hash];
            });

        calls.Should().Equal(Hash(value));
    }

    [Fact]
    public void Persistence_preserves_default_empty_and_null_fields()
    {
        StackInstruction[] instructions =
            [
                StackInstruction.Return,
                new(
                    StackInstructionKind.Return,
                    SliceSwitchCases: [],
                    SwitchJumpTable: []),
                new(StackInstructionKind.Jump_Const, JumpOffset: 0) { Slots = new([], []) },
                new(StackInstructionKind.Return, TakeCount: 0) { Slots = new([], [], Work: 0) },
                StackInstruction.Int_Mul_Const_Add_Binary(-1),
                new(StackInstructionKind.Return) { TemplateProducer = true }
            ];

        var rendered = Render(instructions);
        var parsed = StackInstructionTextFormat.ParseInstructions(rendered.Text, hash => rendered.ObservedValues[hash]);

        for (var index = 0; index < instructions.Length; ++index)
            AssertInstruction(instructions[index], parsed[index]);
    }

    [Fact]
    public void Persistence_preserves_slice_case_priority_and_dictionary_determinism()
    {
        var shortValue = PineValue.Blob([4]);
        var longValue = PineValue.Blob([4, 5]);

        var slices =
            new StackInstruction(
                StackInstructionKind.Switch_Jump_If_Slice_Skip_Var_Equal_Const,
                IntegerLiteral: 4,
                SliceSwitchCases: [new(longValue, 8), new(shortValue, -1)]);

        var firstTable = ImmutableDictionary<PineValue, int>.Empty.Add(shortValue, 4).Add(longValue, 4);
        var secondTable = ImmutableDictionary<PineValue, int>.Empty.Add(longValue, 4).Add(shortValue, 4);
        var first = Render([slices, new(StackInstructionKind.Switch_Jump_If_Equal_Const, SwitchJumpTable: firstTable)]);

        var second =
            Render([slices, new(StackInstructionKind.Switch_Jump_If_Equal_Const, SwitchJumpTable: secondTable)]);

        first.Text.Should().Be(second.Text);
        var parsed = StackInstructionTextFormat.ParseInstructions(first.Text, hash => first.ObservedValues[hash]);
        parsed[0].SliceSwitchCases.Should().Equal(slices.SliceSwitchCases);
    }

    [Theory]
    [InlineData(32)]
    [InlineData(33)]
    [InlineData(1000)]
    public void Persistence_bounds_large_switch_details_without_losing_cases(int count)
    {
        var cases =
            Enumerable.Range(0, count)
            .Select(index => new SliceSwitchCase(IntegerEncoding.EncodeSignedInteger(index), count - index))
            .ToImmutableArray();

        StackInstruction[] instructions =
            [
                new(
                    StackInstructionKind.Switch_Jump_If_Equal_Const,
                    SwitchJumpTable: cases.ToImmutableDictionary(item => item.Literal, item => item.JumpOffset)),
                new(
                    StackInstructionKind.Switch_Jump_If_Slice_Skip_Var_Equal_Const,
                    IntegerLiteral: 4,
                    SliceSwitchCases: cases)
            ];

        var persisted = Render(instructions);

        var parsed =
            StackInstructionTextFormat.ParseInstructions(persisted.Text, hash => persisted.ObservedValues[hash]);

        for (var index = 0; index < instructions.Length; ++index)
            AssertInstruction(instructions[index], parsed[index]);

        if (count > 32)
        {
            persisted.Text.Length.Should().BeLessThan(700);

            StackInstructionTraceRenderer.RenderInstructions(
                instructions,
                new StackInstructionTraceRenderer.RenderingOptions()).Text.Length.Should().BeLessThan(400);

            string.Join("\n", instructions.Select(instruction => instruction.ToString())).Length.Should().BeLessThan(
                400);
        }

        AssertFullHashes(persisted);
    }

    [Fact]
    public void Persistence_bounds_incoming_jump_annotations_and_returns_their_referenced_values()
    {
        StackInstruction[] instructions =
            [
            .. Enumerable.Range(0, 100).Select(index => StackInstruction.Jump_Unconditional(100 - index)),
            StackInstruction.Return
            ];

        var rendered = Render(instructions);

        var annotation =
            rendered.Text.Split('\n').Single(line => line.StartsWith("jumps_arriving_from ", StringComparison.Ordinal));

        annotation.Length.Should().BeLessThan(200);
        annotation.Should().Contain("hash 0x");
        var parsed = StackInstructionTextFormat.ParseInstructions(rendered.Text, hash => rendered.ObservedValues[hash]);
        parsed.Should().Equal(instructions);
        AssertFullHashes(rendered);
    }

    [Fact]
    public void Dynamic_membership_reads_a_list_or_blob_from_a_slot_and_persists()
    {
        var frame =
            RoundTripValueOperation(
                StackInstruction.Equal_Any_Binary with { Slots = new([1, 0], [2]) },
                StaticFunctionInterface.FromPathsSorted([[0], [1]]));

        var probe = PineValue.List([IntegerEncoding.EncodeSignedInteger(7)]);
        var expression = Expression.EnvironmentInstance;

        Execute(expression, frame, PineValue.List([PineValue.List([PineValue.EmptyBlob, probe, probe]), probe]))
            .Should().Be(PineKernelValues.TrueValue);

        Execute(
            expression,
            frame,
            PineValue.List([PineValue.List([PineValue.List([PineValue.Blob([4, 0, 7])])]), probe]))
            .Should().Be(PineKernelValues.FalseValue);

        Execute(expression, frame, PineValue.List([PineValue.EmptyList, probe]))
            .Should().Be(PineKernelValues.FalseValue);

        Execute(expression, frame, PineValue.List([PineValue.Blob([4, 7]), PineValue.Blob([7])]))
            .Should().Be(PineKernelValues.TrueValue);

        Execute(expression, frame, PineValue.List([PineValue.Blob([4, 7]), probe]))
            .Should().Be(PineKernelValues.FalseValue);
    }

    [Fact]
    public void Constant_membership_persists_and_compares_complete_values()
    {
        var nested = PineValue.List([PineValue.Blob([9])]);
        var members = PineValue.List([PineValue.Blob([1, 2]), nested, PineValue.EmptyList]);

        var frame =
            RoundTripValueOperation(
                StackInstruction.Equal_Any_Const(members) with { Slots = new([0], [2]) },
                StaticFunctionInterface.Generic);

        var expression = Expression.EnvironmentInstance;

        Execute(expression, frame, nested).Should().Be(PineKernelValues.TrueValue);
        Execute(expression, frame, PineValue.EmptyList).Should().Be(PineKernelValues.TrueValue);
        Execute(expression, frame, PineValue.EmptyBlob).Should().Be(PineKernelValues.FalseValue);
        Execute(expression, frame, PineValue.Blob([1, 2, 3])).Should().Be(PineKernelValues.FalseValue);
    }

    [Fact]
    public void Slice_membership_persists_the_multiplier_and_checks_a_complete_window()
    {
        var members = PineValue.List([PineValue.Blob([1, 2]), PineValue.Blob([3, 4])]);

        var frame =
            RoundTripValueOperation(
                StackInstruction.Slice_Skip_Var_Equal_Any_Const(members, 2) with { Slots = new([0, 1], [2]) },
                StaticFunctionInterface.FromPathsSorted([[0], [1]]));

        var expression = Expression.EnvironmentInstance;
        var source = PineValue.Blob([1, 2, 0, 0, 3, 4, 1]);

        Execute(expression, frame, PineValue.List([source, IntegerEncoding.EncodeSignedInteger(2)]))
            .Should().Be(PineKernelValues.TrueValue);

        Execute(expression, frame, PineValue.List([source, IntegerEncoding.EncodeSignedInteger(-1)]))
            .Should().Be(PineKernelValues.TrueValue);

        Execute(expression, frame, PineValue.List([source, IntegerEncoding.EncodeSignedInteger(1)]))
            .Should().Be(PineKernelValues.FalseValue);

        Execute(expression, frame, PineValue.List([source, IntegerEncoding.EncodeSignedInteger(3)]))
            .Should().Be(PineKernelValues.FalseValue);

        Execute(expression, frame, PineValue.List([source, IntegerEncoding.EncodeSignedInteger(int.MaxValue)]))
            .Should().Be(PineKernelValues.FalseValue);

        Execute(expression, frame, PineValue.List([source, PineValue.EmptyList]))
            .Should().Be(PineKernelValues.FalseValue);
    }

    [Fact]
    public void Slice_membership_matches_across_blob_segments_without_materializing_the_source()
    {
        var left = PineValueInProcess.Create(PineValue.Blob([1, 2]));
        var right = PineValueInProcess.Create(PineValue.Blob([3, 4]));
        var source = PineValueInProcess.ConcatManyRight([left, right]);
        var members = PineValue.List([PineValue.Blob([2, 3])]);

        var frame =
            new StackFrameInstructions(
                StaticFunctionInterface.Generic,
                [
                    new(StackInstructionKind.Load_Literal, Literal: source) { Slots = new([], [1]) },
                    StackInstruction.Slice_Skip_Var_Equal_Any_Const(members, 1) with { Slots = new([1, 0], [1]) },
                    StackInstruction.Return with { Slots = new([1], []) }
                ],
                slotCount: 2,
                localSlotCount: 1,
                logicalSlotCount: 2);

        Execute(Expression.EnvironmentInstance, frame, IntegerEncoding.EncodeSignedInteger(1))
            .Should().Be(PineKernelValues.TrueValue);

        source.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void Slice_membership_accepts_variable_width_keys_but_rejects_empty_ones()
    {
        var parameters = StaticFunctionInterface.FromPathsSorted([[0], [1]]);
        var keys = PineValue.List([PineValue.Blob([1]), PineValue.Blob([2, 3])]);

        var frame =
            RoundTripValueOperation(
                StackInstruction.Slice_Skip_Var_Equal_Any_Const(keys, 1) with { Slots = new([0, 1], [2]) },
                parameters);

        Execute(
            Expression.EnvironmentInstance,
            frame,
            PineValue.List([PineValue.Blob([1, 2, 3]), IntegerEncoding.EncodeSignedInteger(1)]))
            .Should().Be(PineKernelValues.TrueValue);

        Execute(
            Expression.EnvironmentInstance,
            frame,
            PineValue.List([PineValue.Blob([1, 2]), IntegerEncoding.EncodeSignedInteger(1)]))
            .Should().Be(PineKernelValues.FalseValue);

        foreach (var members in new[]
        {
            PineValue.List([]),
            PineValue.List([PineValue.EmptyBlob])
        })
        {
            var assemble =
                () =>
                RoundTripValueOperation(
                    StackInstruction.Slice_Skip_Var_Equal_Any_Const(members, 1) with { Slots = new([0, 1], [2]) },
                    parameters);

            assemble.Should().Throw<FormatException>().WithMessage("*non-empty membership keys*");
        }
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void Slice_scans_persist_with_mixed_widths_and_step_for_blobs_and_lists(bool whileMatching)
    {
        var a = PineValue.Blob([1]);
        var b = PineValue.Blob([2]);
        var c = PineValue.Blob([3]);
        var d = PineValue.Blob([4]);
        var keys = PineValue.List([a, PineValue.Blob([2, 3]), PineValue.List([a]), PineValue.List([b, c])]);

        var instruction =
            whileMatching
            ?
            StackInstruction.Scan_Slice_While_Const(keys, 2)
            :
            StackInstruction.Scan_Slice_Until_Const(keys, 2);

        var frame =
            RoundTripValueOperation(
                instruction with { Slots = new([0, 1], [2]) },
                StaticFunctionInterface.FromPathsSorted([[0], [1]]));

        var start = IntegerEncoding.EncodeSignedInteger(1);
        var expected = whileMatching ? 5 : 1;
        var expression = Expression.EnvironmentInstance;

        Execute(expression, frame, PineValue.List([PineValue.Blob([4, 1, 4, 2, 3, 4]), start]))
            .Should().Be(IntegerEncoding.EncodeSignedInteger(expected));

        Execute(expression, frame, PineValue.List([PineValue.List([d, a, d, b, c, d]), start]))
            .Should().Be(IntegerEncoding.EncodeSignedInteger(expected));

        var shortWindow = ExecuteReport(expression, frame, PineValue.List([PineValue.Blob([4, 2]), start]));
        shortWindow.ReturnValue.Evaluate().Should().Be(IntegerEncoding.EncodeSignedInteger(whileMatching ? 1 : 3));
        shortWindow.LoopIterationCount.Should().Be(whileMatching ? 0 : 1);

        Execute(expression, frame, PineValue.List([PineValue.Blob([4, 2]), PineValue.EmptyList]))
            .Should().Be(PineValue.EmptyList);
    }

    [Fact]
    public void Scans_preserve_invalid_offsets_and_the_original_stride()
    {
        var keys = PineValue.List([PineValue.Blob([1])]);
        var source = PineValue.Blob([1, 2]);
        var expression = Expression.EnvironmentInstance;

        foreach (var kind in new[]
        {
            StackInstructionKind.Scan_Slice_While_Const,
            StackInstructionKind.Scan_Slice_Until_Const
        })
        {
            var frame =
                RoundTripValueOperation(
                    new StackInstruction(kind, Literal: PineValueInProcess.Create(keys), SkipCount: 2)
                    {
                        Slots = new([0, 1], [2])
                    },
                    StaticFunctionInterface.FromPathsSorted([[0], [1]]));

            Execute(expression, frame, PineValue.List([source, PineValue.Blob([255])])).Should().Be(
                PineValue.Blob([255]));

            Execute(expression, frame, PineValue.List([source, IntegerEncoding.EncodeSignedInteger(-1)]))
                .Should().Be(
                IntegerEncoding.EncodeSignedInteger(
                    kind == StackInstructionKind.Scan_Slice_While_Const ? 1 : -1));
        }
    }

    [Theory]
    [InlineData(0)]
    [InlineData(-1)]
    public void Slice_scan_rejects_non_positive_steps(int step)
    {
        var assemble =
            () =>
            RoundTripValueOperation(
                StackInstruction.Scan_Slice_Until_Const(PineValue.List([PineValue.Blob([1])]), step)
                with
                { Slots = new([0, 1], [2]) },
                StaticFunctionInterface.FromPathsSorted([[0], [1]]));

        assemble.Should().Throw<FormatException>().WithMessage("*positive scan step*");
    }

    [Fact]
    public void List_set_index_persists_gathered_operands_and_preserves_input_on_a_miss()
    {
        var frame =
            RoundTripValueOperation(
                StackInstruction.List_Set_Index with { Slots = new([0, 2, 1], [2]) },
                StaticFunctionInterface.FromPathsSorted([[0], [1], [2]]));

        var one = PineValue.Blob([1]);
        var two = PineValue.Blob([2]);
        var three = PineValue.Blob([3]);
        var source = PineValue.List([one, two]);
        var expression = Expression.EnvironmentInstance;

        Execute(expression, frame, PineValue.List([source, three, IntegerEncoding.EncodeSignedInteger(1)]))
            .Should().Be(PineValue.List([one, three]));

        foreach (var index in new[] { -1, 2, int.MaxValue })
        {
            var report =
                ExecuteReport(
                    expression,
                    frame,
                    PineValue.List([source, three, IntegerEncoding.EncodeSignedInteger(index)]));

            report.ReturnValue.Should().BeSameAs(report.Input.Arguments[0]);
        }
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void List_cursor_persists_and_yields_projected_items_and_original_indices(bool reverse)
    {
        var frame =
            RoundTripCursorFrame(
                [
                    Load(PineValue.EmptyList) with { Slots = new([], [3]) },
                    StackInstruction.List_Cursor_Init(12, reverse) with { Slots = new([0], []) },
                    StackInstruction.List_Cursor_Next(12, 5, projection: 1) with { Slots = new([], [1]) },
                    StackInstruction.List_Cursor_Index(12) with { Slots = new([], [2]) },
                    StackInstruction.Build_List(2) with { Slots = new([1, 2], [4]) },
                    StackInstruction.Append_List_Items(1) with { Slots = new([3, 4], [3]) },
                    StackInstruction.Jump_Unconditional(-4) with { Slots = new([], []) },
                    StackInstruction.Build_List(3) with { Slots = new([3, 1, 2], [5]) },
                    StackInstruction.Return with { Slots = new([5], []) }
                ],
                StaticFunctionInterface.FromPathsSorted([[0], [1], [2]]),
                6);

        var first = PineValue.Blob([7]);
        var last = PineValue.Blob([8]);
        var zero = IntegerEncoding.EncodeSignedInteger(0);
        var one = IntegerEncoding.EncodeSignedInteger(1);
        var two = IntegerEncoding.EncodeSignedInteger(2);
        var firstPair = PineValue.List([first, zero]);
        var middlePair = PineValue.List([PineValue.EmptyBlob, one]);
        var lastPair = PineValue.List([last, two]);
        var seed = PineValue.Blob([9]);
        var source = PineValue.List([PineValue.List([seed, first]), PineValue.Blob([1]), PineValue.List([seed, last])]);

        var report = ExecuteReport(Expression.EnvironmentInstance, frame, PineValue.List([source, seed, seed]));

        var ordered =
            reverse
            ?
            PineValue.List([lastPair, middlePair, firstPair])
            :
            PineValue.List([firstPair, middlePair, lastPair]);

        report.ReturnValue.Evaluate().Should().Be(
            PineValue.List([ordered, reverse ? first : last, reverse ? zero : two]));

        report.LoopIterationCount.Should().Be(3);

        foreach (var empty in new PineValue[] { PineValue.EmptyList, PineValue.Blob([1, 2]) })
        {
            Execute(Expression.EnvironmentInstance, frame, PineValue.List([empty, seed, seed]))
                .Should().Be(PineValue.List([PineValue.EmptyList, seed, seed]));
        }
    }

    [Fact]
    public void List_cursor_search_allocates_no_index_values_on_large_misses()
    {
        const int hitIndex = 65_536;
        var miss = PineValue.Blob([7]);
        var hit = PineValue.Blob([8]);
        var beforeHit = Enumerable.Repeat(miss, hitIndex);

        var frame =
            RoundTripCursorFrame(
                [
                    StackInstruction.List_Cursor_Init(12) with { Slots = new([0], []) },
                    StackInstruction.List_Cursor_Next(12, 3) with { Slots = new([], [1]) },
                    StackInstruction.Jump_If_Equal(4, hit) with { Slots = new([1], []) },
                    StackInstruction.Jump_Unconditional(-2) with { Slots = new([], []) },
                    Load(PineValue.EmptyList) with { Slots = new([], [1]) },
                    StackInstruction.Return with { Slots = new([1], []) },
                    StackInstruction.List_Cursor_Index(12) with { Slots = new([], [1]) },
                    StackInstruction.Return with { Slots = new([1], []) }
                ],
                StaticFunctionInterface.Generic,
                2);

        var expr = Expression.EnvironmentInstance;
        var vm = CreateFrameVm(expr, frame);
        var config = new Core.Runtime.IntermediateVM.PineVM.EvaluationConfig(null, null, null);
        var shortMiss = PineValue.List([miss, miss]);
        var longMiss = PineValue.List([.. beforeHit]);
        var lateHit = PineValue.List([.. beforeHit, hit]);

        for (var warmup = 0; warmup < 4; ++warmup)
        {
            Run(shortMiss);
            Run(longMiss);
        }

        var (shortResult, shortBytes) = Measure(shortMiss);
        var (longResult, longBytes) = Measure(longMiss);

        shortResult.ReturnValue.Evaluate().Should().Be(PineValue.EmptyList);
        longResult.ReturnValue.Evaluate().Should().Be(PineValue.EmptyList);
        longResult.LoopIterationCount.Should().Be(hitIndex);
        longBytes.Should().Be(shortBytes);
        Run(lateHit).ReturnValue.Evaluate().Should().Be(IntegerEncoding.EncodeSignedInteger(hitIndex));

        EvaluationReport Run(PineValue source) =>
            vm.EvaluateExpressionOnCustomStack(expr, source, config)
            .Extract(error => throw new InvalidOperationException("Failed eval: " + error));

        (EvaluationReport Result, long Bytes) Measure(PineValue source)
        {
            var before = GC.GetAllocatedBytesForCurrentThread();
            var result = Run(source);
            return (result, GC.GetAllocatedBytesForCurrentThread() - before);
        }
    }

    [Fact]
    public void List_cursors_advance_independently_and_reinitialization_restarts_traversal()
    {
        var frame =
            RoundTripCursorFrame(
                [
                    StackInstruction.List_Cursor_Init(12) with { Slots = new([0], []) },
                    StackInstruction.List_Cursor_Init(int.MaxValue, reverse: true) with { Slots = new([0], []) },
                    StackInstruction.List_Cursor_Next(12, 7) with { Slots = new([], [1]) },
                    StackInstruction.List_Cursor_Next(int.MaxValue, 6) with { Slots = new([], [2]) },
                    StackInstruction.List_Cursor_Next(12, 5) with { Slots = new([], [3]) },
                    StackInstruction.List_Cursor_Init(12, reverse: true) with { Slots = new([0], []) },
                    StackInstruction.List_Cursor_Next(12, 3) with { Slots = new([], [4]) },
                    StackInstruction.Build_List(4) with { Slots = new([1, 2, 3, 4], [1]) },
                    StackInstruction.Return with { Slots = new([1], []) },
                    StackInstruction.Return with { Slots = new([0], []) }
                ],
                StaticFunctionInterface.Generic,
                5);

        var first = PineValue.Blob([1]);
        var second = PineValue.Blob([2]);
        var last = PineValue.Blob([3]);

        Execute(Expression.EnvironmentInstance, frame, PineValue.List([first, second, last]))
            .Should().Be(PineValue.List([first, last, second, last]));
    }

    private static StackFrameInstructions RoundTripCursorFrame(
        StackInstruction[] instructions,
        StaticFunctionInterface parameters,
        int slots)
    {
        var frame = new StackFrameInstructions(parameters, instructions, slots, parameters.ParamsPaths.Count, slots);
        var rendered = StackInstructionTraceRenderer.RenderStackFrameInstructions(frame, s_persistence);

        var restored =
            StackInstructionTextFormat.ParseStackFrameInstructions(
                rendered.Text,
                hash => rendered.ObservedValues[hash]);

        restored.Instructions.Should().Equal(instructions);
        return restored;
    }

    [Fact]
    public void List_find_jumps_with_the_whole_item_and_original_index_in_either_direction()
    {
        var predicate = BuiltinFunctionApplication(nameof(BuiltinFunction.equal), FindInput(1), Head(FindInput(0)));
        var key = PineValue.Blob([7]);
        var first = PineValue.List([key, PineValue.EmptyList]);
        var last = PineValue.List([key, PineValue.EmptyBlob]);
        var middle = PineValue.List([PineValue.Blob([8]), PineKernelValues.TrueValue]);
        var list = PineValue.List([first, middle, last]);
        var expression = Expression.EnvironmentInstance;

        foreach (var reverse in new[] { false, true })
        {
            var frame = RoundTripFind(predicate, reverse, includeIndex: true);
            var hit = ExecuteReport(expression, frame, PineValue.List([key, list]));

            hit.ReturnValue.Evaluate().Should().Be(
                PineValue.List([reverse ? last : first, IntegerEncoding.EncodeSignedInteger(reverse ? 2 : 0)]));

            hit.LoopIterationCount.Should().Be(1);

            var absent = PineValue.Blob([9]);
            var miss = ExecuteReport(expression, frame, PineValue.List([absent, list]));
            miss.ReturnValue.Evaluate().Should().Be(PineValue.List([absent, list]));
            miss.LoopIterationCount.Should().Be(3);

            Execute(expression, frame, PineValue.List([key, PineValue.EmptyBlob]))
                .Should().Be(PineValue.List([key, PineValue.EmptyBlob]));
        }
    }

    [Fact]
    public void List_find_handles_arbitrary_eval_free_builtins_conditionals_and_captured_slots()
    {
        var item = FindInput(0);

        var masked =
            BuiltinFunctionApplication(nameof(BuiltinFunction.bit_and), item, FindInput(1));

        var predicate =
            new Expression.Conditional(
                condition: BuiltinFunctionApplication(nameof(BuiltinFunction.equal), masked, FindInput(2)),
                falseBranch: Expression.LitralInst(PineValue.EmptyList),
                trueBranch: Expression.LitralInst(PineKernelValues.TrueValue));

        var find =
            StackInstruction.List_Find(predicate, captureCount: 2, foundJumpOffset: 2)
            with
            { Slots = new([1, 2, 0], [1]) };

        var frame =
            new StackFrameInstructions(
                StaticFunctionInterface.FromPathsSorted([[0], [1], [2]]),
                [
                find,
                StackInstruction.Return with
                {
                    Slots =
                    new([0], [])
                },
                StackInstruction.Return with { Slots = new([1], []) }
                ],
                3,
                3,
                3);

        var rendered = StackInstructionTraceRenderer.RenderStackFrameInstructions(frame, s_persistence);

        var restored =
            StackInstructionTextFormat.ParseStackFrameInstructions(
                rendered.Text,
                hash => rendered.ObservedValues[hash]);

        AssertInstruction(find, restored.Instructions[0]);
        restored.Instructions[0].Slots!.Outputs.Should().Equal(1);

        var input =
            PineValue.List(
                [
                PineValue.Blob([2]),
                PineValue.List([PineValue.Blob([1]), PineValue.Blob([6]), PineValue.Blob([7])]),
                PineValue.Blob([3])
                ]);

        var report = ExecuteReport(Expression.EnvironmentInstance, restored, input);

        report.ReturnValue.Evaluate().Should().Be(PineValue.Blob([6]));
        report.LoopIterationCount.Should().Be(2);
    }

    [Fact]
    public void List_find_rejects_eval_even_in_an_untaken_branch()
    {
        var eval = new Expression.Eval(Expression.LitralInst(PineValue.EmptyList), Expression.EnvironmentInstance);

        var predicate =
            new Expression.Conditional(
                condition: Expression.LitralInst(PineKernelValues.FalseValue),
                falseBranch: Expression.LitralInst(PineKernelValues.TrueValue),
                trueBranch: eval);

        var assemble = () => RoundTripFind(predicate, reverse: false, includeIndex: false);
        assemble.Should().Throw<FormatException>().WithMessage("*free of Eval nodes*");
    }

    private static StackFrameInstructions RoundTripFind(Expression predicate, bool reverse, bool includeIndex)
    {
        var find =
            StackInstruction.List_Find(predicate, captureCount: 1, foundJumpOffset: 3, reverse, includeIndex)
            with
            { Slots = new([1, 0], includeIndex ? [0, 1] : [0]) };

        var frame =
            new StackFrameInstructions(
                StaticFunctionInterface.FromPathsSorted([[0], [1]]),
                [
                    find,
                    StackInstruction.Build_List(2) with { Slots = new([0, 1], [2]) },
                    StackInstruction.Return with { Slots = new([2], []) },
                    .. (includeIndex
                    ?
                    new[] { StackInstruction.Build_List(2) with { Slots = new([0, 1], [0]) } }
                    :
                    []),
                    StackInstruction.Return with { Slots = new([0], []) }
                ],
                3,
                2,
                3);

        var rendered = StackInstructionTraceRenderer.RenderStackFrameInstructions(frame, s_persistence);
        rendered.Text.Should().Contain("jumps_arriving_from 1 (0)");

        var restored =
            StackInstructionTextFormat.ParseStackFrameInstructions(
                rendered.Text,
                hash => rendered.ObservedValues[hash]);

        AssertInstruction(find, restored.Instructions[0]);
        return restored;
    }

    private static Expression FindInput(int index) =>
        index is 0
        ?
        Head(Expression.EnvironmentInstance)
        :
        Head(
            BuiltinFunctionApplication(
                nameof(BuiltinFunction.skip),
                Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(index)),
                Expression.EnvironmentInstance));

    private static Expression Head(Expression source) =>
        Expression.BuiltinInst(nameof(BuiltinFunction.head), source);

    private static Expression BuiltinFunctionApplication(string name, params Expression[] inputs) =>
        Expression.BuiltinInst(name, Expression.ListInst(inputs));

    [Fact]
    public void List_distinct_persists_and_keeps_first_occurrences_by_builtin_equality()
    {
        var frame =
            RoundTripValueOperation(
                StackInstruction.List_Distinct_Equal with { Slots = new([0], [2]) },
                StaticFunctionInterface.Generic);

        var expression = Expression.EnvironmentInstance;
        var integer = IntegerEncoding.EncodeSignedInteger(7);
        var otherEncoding = PineValue.Blob([4, 0, 7]);
        var nested = PineValue.List([integer]);

        var input =
            PineValue.List([nested, otherEncoding, integer, nested, PineValue.EmptyList, integer, otherEncoding]);

        Execute(expression, frame, input).Should().Be(
            PineValue.List([nested, otherEncoding, integer, PineValue.EmptyList]));

        Execute(expression, frame, PineValue.EmptyList).Should().Be(PineValue.EmptyList);
        Execute(expression, frame, PineValue.Blob([1, 2, 1])).Should().Be(PineValue.EmptyList);
    }

    [Fact]
    public void Merge_reuses_the_existing_instance_only_for_equal_values()
    {
        var value = PineValue.List([PineValue.Blob([23]), PineValue.EmptyBlob]);

        var frame =
            new StackFrameInstructions(
                StaticFunctionInterface.Generic,
                [
                    Load(value) with { Slots = new([], [1]) },
                    new(StackInstructionKind.Merge_Equal) { Slots = new([1, 0], [1]) },
                    StackInstruction.Return with { Slots = new([1], []) }
                ],
                2,
                1,
                2);

        var rendered = StackInstructionTraceRenderer.RenderStackFrameInstructions(frame, s_persistence);

        var parsed =
            StackInstructionTextFormat.ParseStackFrameInstructions(
                rendered.Text,
                hash => rendered.ObservedValues[hash]);

        var equal = ExecuteReport(Expression.EnvironmentInstance, parsed, value);
        equal.ReturnValue.Should().BeSameAs(equal.Input.Arguments[0]);
        equal.MergeCheckCount.Should().Be(1);
        equal.MergeReuseCount.Should().Be(1);

        var different = ExecuteReport(Expression.EnvironmentInstance, parsed, PineValue.EmptyList);
        different.ReturnValue.Should().BeSameAs(parsed.Instructions[0].Literal);
        different.MergeReuseCount.Should().Be(0);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void List_reuse_compares_before_building_and_preserves_gather_order_on_a_miss(bool prefixed)
    {
        var first = PineValue.Blob([1]);
        var second = PineValue.Blob([2]);
        var expected = PineValue.List([first, second]);

        var frame =
            new StackFrameInstructions(
                StaticFunctionInterface.Generic,
                [
                    Load(first) with { Slots = new([], [3]) },
                    Load(second) with { Slots = new([], [2]) },
                    new(
                        StackInstructionKind.Build_List_Or_Reuse,
                        Literal: prefixed ? PineValueInProcess.CreateFullyRepresented(PineValue.List([first])) : null,
                        TakeCount: prefixed ? 1 : 2)
                    {
                        Slots = new(prefixed ? [2, 0] : [3, 2, 0], [0])
                    },
                    StackInstruction.Return with { Slots = new([0], []) }
                ],
                4,
                1,
                4);

        var rendered = StackInstructionTraceRenderer.RenderStackFrameInstructions(frame, s_persistence);

        var parsed =
            StackInstructionTextFormat.ParseStackFrameInstructions(
                rendered.Text,
                hash => rendered.ObservedValues[hash]);

        var hit = ExecuteReport(Expression.EnvironmentInstance, parsed, expected);
        hit.ReturnValue.Should().BeSameAs(hit.Input.Arguments[0]);
        hit.ListReuseCheckCount.Should().Be(1);
        hit.ListReuseCount.Should().Be(1);
        hit.PhysicalListBuildCount.Should().Be(0);
        hit.BuildListCount.Should().Be(1);
        hit.BuildListItemCount.Should().Be(2);

        foreach (var other in new PineValue[]
        {
            PineValue.List([second, second]), PineValue.List([first, first]),
            PineValue.List([first]), PineValue.Blob([1, 2])
        })
        {
            var miss = ExecuteReport(Expression.EnvironmentInstance, parsed, other);
            miss.ListReuseCount.Should().Be(0);
            miss.PhysicalListBuildCount.Should().Be(1);
            miss.ReturnValue.Evaluate().Should().Be(expected);
        }
    }

    [Fact]
    public void Slot_program_preserves_gathers_repeated_literals_and_source_reuse()
    {
        var first = PineValue.Blob([22]);
        var second = PineValue.Blob([33]);
        var environment = PineValue.Blob([44]);

        var instructions =
            new StackFrameInstructions(
                StaticFunctionInterface.Generic,
                [
                    new(
                        StackInstructionKind.Load_Literals,
                        Literal: PineValueInProcess.Create(PineValue.List([first, second, first])),
                        TakeCount: 3)
                    {
                        Slots = new([], [5, 2, 4])
                    },
                    StackInstruction.Build_List(5) with { Slots = new([2, 5, 0, 4, 2], [2]) },
                    StackInstruction.Return with { Slots = new([2], []) }
                ],
                slotCount: 6,
                localSlotCount: 1,
                logicalSlotCount: 6);

        var document = StackInstructionTraceRenderer.RenderStackFrameInstructions(instructions, s_persistence);

        var restored =
            StackInstructionTextFormat.ParseStackFrameInstructions(
                document.Text,
                hash => document.ObservedValues[hash]);

        restored.Instructions.Should().Equal(instructions.Instructions);

        Execute(Expression.EnvironmentInstance, restored, environment).Should().Be(
            PineValue.List([second, first, environment, first, second]));
    }

    [Theory]
    [InlineData("Return (In: [-1])")]
    [InlineData("Return (In: [2])")]
    [InlineData("Return (In: [0,1])")]
    [InlineData("Local_Get (LocalIndices: [0])")]
    [InlineData("Load_Literal (Out: [1])")]
    [InlineData("Invoke_StackFrame_Const (Out: [0], TakeCount: 0)")]
    [InlineData("Jump_Const (JumpOffset: -1)")]
    [InlineData("Jump_Const (JumpOffset: 1)")]
    [InlineData("Int_Add_Binary (In: [0], Out: [1])")]
    public void Invalid_executable_operands_are_rejected_at_load_time(string operation)
    {
        var parameters = PineValue.EmptyList;

        var text =
            $"pine-ir 2\nframe 0 (Parameters: hash 0x{Hash(parameters)}, Slots: 2, Bindings: 0, LogicalSlots: 2)\n0: {operation}";

        var parse = () => StackInstructionTextFormat.ParseStackFrameInstructions(text, _ => parameters);
        parse.Should().Throw<FormatException>();
    }

    [Fact]
    public void Persistence_restores_frame_metadata_and_recursive_shared_link_graphs()
    {
        var rootCall =
            StackInstruction.Invoke_StackFrame_Const(Expression.EnvironmentInstance, StaticFunctionInterface.Generic);

        var childCall =
            StackInstruction.Invoke_StackFrame_Const(Expression.EnvironmentInstance, StaticFunctionInterface.Generic);

        var root =
            TestFrame.Create(
                StaticFunctionInterface.FromPathsSorted([[0, 1], [1]]),
                [StackInstruction.Local_Get(0), rootCall, rootCall, StackInstruction.Return],
                PineValueClass.Create(
                    [
                        new KeyValuePair<IReadOnlyList<int>, PineValue>([0, 0], PineValue.EmptyBlob),
                        new KeyValuePair<IReadOnlyList<int>, PineValue>([1], PineValue.List([PineValue.Blob([255])]))
                    ]));

        var child =
            TestFrame.Create(
                StaticFunctionInterface.Generic,
                [StackInstruction.Local_Get(0), childCall, StackInstruction.Return],
                PineValueClass.Empty);

        rootCall.SetLinkedStackFrameInstructions(child);
        childCall.SetLinkedStackFrameInstructions(root);

        var rendered = StackInstructionTraceRenderer.RenderStackFrameInstructions(root, s_persistence);

        var parsed =
            StackInstructionTextFormat.ParseStackFrameInstructions(
                rendered.Text,
                hash => rendered.ObservedValues[hash]);

        var restoredChild = parsed.Instructions[1].LinkedStackFrameInstructions!;

        parsed.Parameters.Should().Be(root.Parameters);
        parsed.TrackEnvConstraint.Should().Be(root.TrackEnvConstraint);
        parsed.SlotCount.Should().Be(root.SlotCount);
        parsed.LocalSlotCount.Should().Be(root.LocalSlotCount);
        restoredChild.TrackEnvConstraint.Should().Be(PineValueClass.Empty);
        parsed.Instructions[2].LinkedStackFrameInstructions.Should().BeSameAs(restoredChild);
        restoredChild.Instructions[1].LinkedStackFrameInstructions.Should().BeSameAs(parsed);

        StackInstructionTraceRenderer.RenderStackFrameInstructions(parsed, s_persistence).Text.Should().Be(
            rendered.Text);

        AssertFullHashes(rendered);
    }

    [Fact]
    public void Persistence_handles_empty_sequences_and_frames_and_unlinked_invocations()
    {
        var empty = Render([]);
        StackInstructionTextFormat.ParseInstructions(empty.Text, _ => null).Should().BeEmpty();

        var frame = TestFrame.Create(StaticFunctionInterface.ZeroParameters, []);
        var rendered = StackInstructionTraceRenderer.RenderStackFrameInstructions(frame, s_persistence);

        var parsed =
            StackInstructionTextFormat.ParseStackFrameInstructions(
                rendered.Text,
                hash => rendered.ObservedValues[hash]);

        parsed.Instructions.Should().BeEmpty();
        parsed.TrackEnvConstraint.Should().BeNull();
        parsed.SlotCount.Should().Be(0);

        var call =
            StackInstruction.Invoke_StackFrame_Const(
                Expression.EnvironmentInstance,
                StaticFunctionInterface.ZeroParameters);

        var unlinked = Render([call]);

        var parsedCall =
            StackInstructionTextFormat.ParseInstructions(unlinked.Text, hash => unlinked.ObservedValues[hash])[0];

        AssertInstruction(call, parsedCall);
        parsedCall.LinkedStackFrameInstructions.Should().BeNull();

        var requireFrame = () => StackInstructionTextFormat.ParseStackFrameInstructions(empty.Text, _ => null);
        requireFrame.Should().Throw<FormatException>().WithMessage("*root frame*");
    }

    [Fact]
    public void Persistence_distinguishes_structurally_equal_linked_frames()
    {
        var child =
            TestFrame.Create(
                StaticFunctionInterface.Generic,
                [
                StackInstruction.Local_Get(0),
                StackInstruction.Return
                ]);

        var otherChild = child with { TrackEnvConstraint = PineValueClass.Empty };
        var first = StackInstruction.Invoke_StackFrame_Const(Expression.EnvironmentInstance, child.Parameters);
        var second = StackInstruction.Invoke_StackFrame_Const(Expression.EnvironmentInstance, otherChild.Parameters);
        first.SetLinkedStackFrameInstructions(child);
        second.SetLinkedStackFrameInstructions(otherChild);

        var rendered = Render([first, second]);
        var parsed = StackInstructionTextFormat.ParseInstructions(rendered.Text, hash => rendered.ObservedValues[hash]);
        parsed[0].LinkedStackFrameInstructions.Should().NotBeSameAs(parsed[1].LinkedStackFrameInstructions);
        parsed[0].LinkedStackFrameInstructions!.TrackEnvConstraint.Should().BeNull();
        parsed[1].LinkedStackFrameInstructions!.TrackEnvConstraint.Should().Be(PineValueClass.Empty);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Persistence_restores_recognized_template_plan_behavior(bool producer)
    {
        var entry = FunctionValueBuilder.TryBuildCurriedFunctionValueAsTemplate(Expression.EnvironmentInstance, 4)!;
        var plan = ExpressionTemplatePlan.TryParseTemplate(entry, new PineVMParseCache())!;
        var instruction = StackInstruction.CreateTemplate(plan, producer);
        var rendered = Render([instruction]);

        var parsed =
            StackInstructionTextFormat.ParseInstructions(rendered.Text, hash => rendered.ObservedValues[hash])[0];

        AssertInstruction(instruction, parsed);

        PineValueInProcess[] environments =
            [
                PineValueInProcess.Create(PineValue.Blob([1])),
                PineValueInProcess.Create(PineValue.List([PineValue.EmptyBlob])),
                PineValueInProcess.EmptyList,
                PineValueInProcess.EmptyBlob
            ];

        for (var count = 0; count < 4; ++count)
        {
            parsed.TemplatePlan!.Materialize(environments[..count], new ExpressionInterpreterCounters())
                .Should().Be(plan.Materialize(environments[..count], new ExpressionInterpreterCounters()));
        }

        parsed.TemplatePlan!.BuildTerminalEnvironment(environments).Evaluate()
            .Should().Be(plan.BuildTerminalEnvironment(environments).Evaluate());
    }

    [Fact]
    public void Persistence_preserves_recipe_DAG_sharing_without_expanding_shared_subtrees()
    {
        TemplateValueRecipe recipe = new TemplateValueRecipe.Slot(0);

        for (var depth = 0; depth < 500; ++depth)
            recipe = new TemplateValueRecipe.List([recipe, recipe]);

        var plan =
            new ExpressionTemplatePlan.Fixed(
                PineValue.EmptyList,
                ExpressionEncoding.EncodeExpressionAsValue(Expression.EnvironmentInstance),
                Expression.EnvironmentInstance,
                1,
                [recipe, recipe],
                recipe);

        var instruction = StackInstruction.CreateTemplate(plan, producer: true);
        var rendered = Render([instruction]);
        rendered.Text.Length.Should().BeLessThan(700);

        rendered.ObservedValues.Values.OfType<PineValue.ListValue>().Max(value => value.NodesCount).Should().BeLessThan(
            10000);

        var restored =
            StackInstructionTextFormat.ParseInstructions(rendered.Text, hash => rendered.ObservedValues[hash])[0].TemplatePlan!;

        restored.IntermediateRecipes[0].Should().BeSameAs(restored.IntermediateRecipes[1]);
        restored.IntermediateRecipes[0].Should().BeSameAs(restored.TerminalEnvironmentRecipe);
        var current = restored.TerminalEnvironmentRecipe;

        for (var depth = 0; depth < 500; ++depth)
        {
            var list = current.Should().BeOfType<TemplateValueRecipe.List>().Which;
            list.Items[0].Should().BeSameAs(list.Items[1]);
            current = list.Items[0];
        }

        current.Should().BeOfType<TemplateValueRecipe.Slot>().Which.Index.Should().Be(0);

        AssertInstruction(
            instruction,
            StackInstructionTextFormat.ParseInstructions(rendered.Text, hash => rendered.ObservedValues[hash])[0]);
    }

    [Fact]
    public void Persistence_captures_recipe_dependencies_once_for_traversal_and_encoding()
    {
        var shared = new TemplateValueRecipe.Slot(0);
        var path = new SingleReadList<int>([2, 1]);

        var children =
            new SingleReadList<TemplateValueRecipe>(
                [shared, new TemplateValueRecipe.ProjectedSlot(1, path), shared]);

        var recipe = new TemplateValueRecipe.List(children);
        var intermediates = new SingleReadList<TemplateValueRecipe>([recipe, recipe]);

        var plan =
            new ExpressionTemplatePlan.Fixed(
                PineValue.EmptyList,
                ExpressionEncoding.EncodeExpressionAsValue(Expression.EnvironmentInstance),
                Expression.EnvironmentInstance,
                2,
                intermediates,
                recipe);

        var encoded = StackInstructionMetadataEncoding.EncodePlan(plan);
        var restored = StackInstructionMetadataEncoding.DecodePlan(encoded);
        var list = restored.TerminalEnvironmentRecipe.Should().BeOfType<TemplateValueRecipe.List>().Which;

        path.ReadCounts.Should().Equal(1, 1);
        children.ReadCounts.Should().Equal(1, 1, 1);
        intermediates.ReadCounts.Should().Equal(1, 1);
        restored.IntermediateRecipes[0].Should().BeSameAs(list);
        restored.IntermediateRecipes[1].Should().BeSameAs(list);
        list.Items[0].Should().BeSameAs(list.Items[2]);
        list.Items[1].Should().BeOfType<TemplateValueRecipe.ProjectedSlot>().Which.Path.Should().Equal(2, 1);
        StackInstructionMetadataEncoding.EncodePlan(restored).Should().Be(encoded);
    }

    [Fact]
    public void Persistence_rejects_invalid_recipe_graphs_and_plan_flags()
    {
        var plan = PlanWithEveryRecipeVariant();
        var encoded = StackInstructionMetadataEncoding.EncodePlan(plan).Should().BeOfType<PineValue.ListValue>().Which;
        var mutations = new List<PineValue[]>();

        var badRoot = encoded.Items.ToArray();
        badRoot[5] = IntegerEncoding.EncodeSignedInteger(999);
        mutations.Add(badRoot);

        var badFlag = encoded.Items.ToArray();
        badFlag[6] = IntegerEncoding.EncodeSignedInteger(2);
        mutations.Add(badFlag);

        var forwardReference = encoded.Items.ToArray();

        forwardReference[7] =
            PineValue.List(
                [
                PineValue.List(
                    [
                    IntegerEncoding.EncodeSignedInteger(2),
                    PineValue.List([IntegerEncoding.EncodeSignedInteger(0)])
                    ])
                ]);

        mutations.Add(forwardReference);

        var unknownTag = encoded.Items.ToArray();

        unknownTag[7] =
            PineValue.List(
                [
                PineValue.List([IntegerEncoding.EncodeSignedInteger(99), PineValue.EmptyList])
                ]);

        mutations.Add(unknownTag);

        foreach (var fields in mutations)
        {
            var value = PineValue.List(fields);
            var text = $"pine-ir 2\nsequence\n0: Eval_Const (TemplatePlan: hash 0x{Hash(value)})";
            var parse = () => StackInstructionTextFormat.ParseInstructions(text, _ => value);
            parse.Should().Throw<FormatException>();
        }

        var items = new List<TemplateValueRecipe>();
        var cyclic = new TemplateValueRecipe.List(items);
        items.Add(cyclic);

        var render =
            () => Render(
                [
                StackInstruction.CreateTemplate(plan with { TerminalEnvironmentRecipe = cyclic }, producer: false)
                ]);

        render.Should().Throw<InvalidOperationException>().WithMessage("*Cyclic template recipe*");
    }

    [Theory]
    [InlineData(3)]
    [InlineData(4)]
    public void Persistence_restored_compiler_output_executes_in_PineVM(int argument)
    {
        var expression =
            Expression.ConditionalInst(
                Expression.BuiltinInst(
                    nameof(BuiltinFunction.equal),
                    Expression.ListInst(
                        [
                        Expression.EnvironmentInstance,
                        Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(3))
                        ])),
                falseBranch: Expression.LitralInst(PineValue.EmptyList),
                trueBranch:
                Expression.BuiltinInst(
                    nameof(BuiltinFunction.int_add),
                    Expression.ListInst(
                        [
                        Expression.EnvironmentInstance,
                        Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(1))
                        ])));

        var compiled =
            ExpressionCompilation.CompileExpression(
                expression,
                specializations: [],
                new PineVMParseCache(),
                disableReduction: true,
                skipInlining: (_, _) => false,
                enableTailRecursionOptimization: false);

        var rendered = StackInstructionTraceRenderer.RenderStackFrameInstructions(compiled.Generic, s_persistence);

        var restored =
            StackInstructionTextFormat.ParseStackFrameInstructions(
                rendered.Text,
                hash => rendered.ObservedValues[hash]);

        var result = Execute(expression, restored, IntegerEncoding.EncodeSignedInteger(argument));
        result.Should().Be(argument is 3 ? IntegerEncoding.EncodeSignedInteger(4) : PineValue.EmptyList);
    }

    [Fact]
    public void Persistence_restored_linked_invocations_execute_in_PineVM()
    {
        var expression = Expression.EnvironmentInstance;

        var child =
            TestFrame.Create(
                StaticFunctionInterface.Generic,
                [StackInstruction.Local_Get(0), StackInstruction.Int_Add_Const(1), StackInstruction.Return]);

        var first = StackInstruction.Invoke_StackFrame_Const(expression, child.Parameters);
        var second = StackInstruction.Invoke_StackFrame_Const(expression, child.Parameters);
        first.SetLinkedStackFrameInstructions(child);
        second.SetLinkedStackFrameInstructions(child);

        var frame =
            TestFrame.Create(
                StaticFunctionInterface.Generic,
                [StackInstruction.Local_Get(0), first, second, StackInstruction.Return]);

        var rendered = StackInstructionTraceRenderer.RenderStackFrameInstructions(frame, s_persistence);

        var restored =
            StackInstructionTextFormat.ParseStackFrameInstructions(
                rendered.Text,
                hash => rendered.ObservedValues[hash]);

        Execute(expression, restored, IntegerEncoding.EncodeSignedInteger(3))
            .Should().Be(IntegerEncoding.EncodeSignedInteger(5));
    }

    [Fact]
    public void Persistence_ignores_redundant_summaries_and_accepts_CRLF()
    {
        StackInstruction[] instructions =
            [
                Load(IntegerEncoding.EncodeSignedInteger(3)),
                StackInstruction.Jump_If_Equal(-1, IntegerEncoding.EncodeSignedInteger(3))
            ];

        var rendered = Render(instructions);

        var modified =
            rendered.Text
            .Replace("Blob [2]", "Blob [999]", StringComparison.Ordinal)
            .Replace("0x0403 | int 3", "0xffff | int 123", StringComparison.Ordinal)
            .Replace("(to 0)", "(to 999)", StringComparison.Ordinal)
            .Replace("jumps_arriving_from 1 (1)", "jumps_arriving_from ignored", StringComparison.Ordinal)
            .Replace("\n", "\r\n", StringComparison.Ordinal);

        var parsed =
            StackInstructionTextFormat.ParseInstructions(
                "\r\n" + modified + "\r\n",
                hash => rendered.ObservedValues[hash]);

        for (var index = 0; index < instructions.Length; ++index)
            AssertInstruction(instructions[index], parsed[index]);
    }

    [Fact]
    public void Persistence_reports_missing_corrupt_and_malformed_references()
    {
        var rendered = Render([Load(PineValue.Blob([255]))]);
        var missing = () => StackInstructionTextFormat.ParseInstructions(rendered.Text, _ => null);
        missing.Should().Throw<FormatException>().WithMessage("*Missing value*");
        var corrupt = () => StackInstructionTextFormat.ParseInstructions(rendered.Text, _ => PineValue.EmptyBlob);
        corrupt.Should().Throw<FormatException>().WithMessage("*does not match SHA256*");

        foreach (var replacement in new[] { "abc", new string('a', 63), new string('a', 65), new string('z', 64) })
        {
            var malformed = rendered.Text.Replace(Hash(PineValue.Blob([255])), replacement, StringComparison.Ordinal);

            var parse =
                () => StackInstructionTextFormat.ParseInstructions(
                    malformed,
                    _ => throw new InvalidOperationException("Must not call resolver."));

            parse.Should().Throw<FormatException>().WithMessage("*64 hexadecimal*");
        }

        var failure = new InvalidOperationException("Storage unavailable.");
        var resolverError = () => StackInstructionTextFormat.ParseInstructions(rendered.Text, _ => throw failure);
        resolverError.Should().Throw<InvalidOperationException>().Which.Should().BeSameAs(failure);
    }

    [Theory]
    [InlineData("")]
    [InlineData("pine-ir 1\nsequence")]
    [InlineData("pine-ir 2")]
    [InlineData("pine-ir 2\nsequence\nsequence")]
    [InlineData("pine-ir 2\nsequence\n1: Return")]
    [InlineData("pine-ir 2\nsequence\n0: NotAnInstruction")]
    [InlineData("pine-ir 2\nsequence\n0: 0")]
    [InlineData("pine-ir 2\nsequence\n0: Return (Unknown: 1)")]
    [InlineData("pine-ir 2\nsequence\n0: Pop (PopCount: 1, PopCount: 2)")]
    [InlineData("pine-ir 2\nsequence\n0: Pop (PopCount: 2147483648)")]
    [InlineData("pine-ir 2\nsequence\n0: Return (TemplateProducer: false)")]
    [InlineData("pine-ir 2\nsequence\n0: Return (LinkedFrame: 0)")]
    [InlineData("pine-ir 2\nsequence\n0: Return (LocalIndices: [1, 2)")]
    [InlineData("pine-ir 2\nsequence\n0: Return (Literal: Blob [2] (int 1))")]
    [InlineData("pine-ir 2\nsequence\n0: Return (IntegerLiteral: nonsense)")]
    [InlineData("pine-ir 2\nsequence\n0: Int_In_Range_Const (LowerBound: 0)")]
    [InlineData("pine-ir 2\nsequence\n0: Return (LocalIndices: [1, x])")]
    [InlineData("pine-ir 2\nsequence\n0: Return (SwitchJumpTable: 1)\ncase : jump (1, 2)")]
    [InlineData("pine-ir 2\nsequence\n0: Return (SliceSwitchCases: 1)\nslice case : jump (1, 2)")]
    [InlineData("pine-ir 2\nsequence\n0: Return (SwitchJumpTable: 1)\ncase missing jump")]
    [InlineData("pine-ir 2\nsequence\n0: Return (SliceSwitchCases: 1)\nslice case missing jump")]
    public void Persistence_rejects_malformed_documents(string text)
    {
        var parse = () => StackInstructionTextFormat.ParseInstructions(text, _ => null);
        parse.Should().Throw<FormatException>();
    }

    [Theory]
    [InlineData("InvocationExpression")]
    [InlineData("InvocationInterface")]
    [InlineData("In")]
    [InlineData("TemplatePlan")]
    public void Persistence_rejects_invalid_referenced_metadata(string field)
    {
        var invalid = IntegerEncoding.EncodeSignedInteger(1);

        var extra =
            field is "InvocationExpression"
            ?
            $", InvocationExpressionEncoded: hash 0x{Hash(invalid)}, InvocationInterface: hash 0x{Hash(invalid)}"
            :
            "";

        var text = $"pine-ir 2\nsequence\n0: Return ({field}: hash 0x{Hash(invalid)}{extra})";
        var parse = () => StackInstructionTextFormat.ParseInstructions(text, _ => invalid);
        parse.Should().Throw<FormatException>();
    }

    [Fact]
    public void Persistence_rejects_duplicate_constraint_paths_and_invalid_metadata_integers()
    {
        var duplicatePath = PineValue.List([PineValue.EmptyList, PineValue.EmptyBlob]);
        var duplicateConstraint = PineValue.List([duplicatePath, duplicatePath]);
        var parameters = PineValue.EmptyList;

        var text =
            $"pine-ir 2\nframe 0 (Parameters: hash 0x{Hash(parameters)}, Slots: 0, Bindings: 0, LogicalSlots: 0, TrackEnvConstraint: hash 0x{Hash(duplicateConstraint)})";

        var parse =
            () => StackInstructionTextFormat.ParseStackFrameInstructions(
                text,
                hash => hash == Hash(parameters) ? parameters : duplicateConstraint);

        parse.Should().Throw<FormatException>().WithMessage("*Duplicate environment constraint path*");

        foreach (var invalid in new[]
        {
            PineValue.List([IntegerEncoding.EncodeSignedInteger(BigInteger.One << 32)]),
            PineValue.List([PineValue.EmptyList]),
            PineValue.List([PineValue.Blob([4, 0, 1])])
        })
        {
            var invalidPath = $"pine-ir 2\nsequence\n0: Return (In: hash 0x{Hash(invalid)})";
            var load = () => StackInstructionTextFormat.ParseInstructions(invalidPath, _ => invalid);
            load.Should().Throw<FormatException>();
        }
    }

    [Fact]
    public void Persistence_rejects_undefined_links_duplicate_frames_and_cases()
    {
        var frame =
            TestFrame.Create(
                StaticFunctionInterface.Generic,
                [
                StackInstruction.Local_Get(0),
                StackInstruction.Return
                ]);

        var call = StackInstruction.Invoke_StackFrame_Const(Expression.EnvironmentInstance, frame.Parameters);
        call.SetLinkedStackFrameInstructions(frame);
        var rendered = Render([call]);

        var undefined =
            () => StackInstructionTextFormat.ParseInstructions(
                rendered.Text.Replace("LinkedFrame: 0", "LinkedFrame: 99", StringComparison.Ordinal),
                hash => rendered.ObservedValues[hash]);

        undefined.Should().Throw<FormatException>().WithMessage("*Unknown linked frame*");

        var section = rendered.Text[rendered.Text.IndexOf("frame 0", StringComparison.Ordinal)..];

        var duplicate =
            () => StackInstructionTextFormat.ParseInstructions(
                rendered.Text + "\n" + section,
                hash => rendered.ObservedValues[hash]);

        duplicate.Should().Throw<FormatException>().WithMessage("*duplicate frame*");

        var switchText =
            Render(
                [
                new(
                    StackInstructionKind.Switch_Jump_If_Equal_Const,
                    SwitchJumpTable: ImmutableDictionary<PineValue, int>.Empty.Add(PineValue.EmptyBlob, 1))
                ]);

        var detail = switchText.Text.Split('\n').Last();

        var duplicateCase =
            () => StackInstructionTextFormat.ParseInstructions(
                switchText.Text + "\n" + detail,
                hash => switchText.ObservedValues[hash]);

        duplicateCase.Should().Throw<FormatException>().WithMessage("*duplicate switch case*");
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Persistence_parses_referenced_case_collections_without_losing_duplicate_semantics(bool slice)
    {
        var value = PineValue.Blob([255]);

        var cases =
            PineValue.List(
                [
                    PineValue.List([value, IntegerEncoding.EncodeSignedInteger(1)]),
                    PineValue.List([value, IntegerEncoding.EncodeSignedInteger(2)])
                ]);

        var field = slice ? "SliceSwitchCases" : "SwitchJumpTable";
        var text = $"pine-ir 2\nsequence\n0: Return ({field}: List [2] (hash 0x{Hash(cases)}))";
        var parse = () => StackInstructionTextFormat.ParseInstructions(text, _ => cases);

        if (slice)
        {
            parse().Should().ContainSingle().Which.SliceSwitchCases.Should().Equal(
                new SliceSwitchCase(value, 1),
                new SliceSwitchCase(value, 2));
        }
        else
            parse.Should().Throw<FormatException>().WithMessage("*Duplicate switch case*");
    }

    [Fact]
    public void Inspection_bounds_all_variable_size_inline_details_and_collects_observed_values()
    {
        var huge = BigInteger.One << 40000;
        var manyLocals = Enumerable.Range(0, 10000).ToImmutableArray();
        var prefix = PineValue.List([.. Enumerable.Repeat<PineValue>(PineValue.EmptyBlob, 10000)]);
        var expression = Expression.LitralInst(StringEncoding.ValueFromString(new string('x', 10000)));

        StackInstruction[] instructions =
            [
                Load(IntegerEncoding.EncodeSignedInteger(huge)),
                StackInstruction.Int_Add_Const(huge),
                StackInstruction.Build_List(manyLocals.Length) with { Slots = new(manyLocals, [1]) },
                StackInstruction.Build_List_With_Prefix(prefix, 1),
                StackInstruction.Invoke_StackFrame_Const(expression, StaticFunctionInterface.ZeroParameters)
            ];

        var rendered =
            StackInstructionTraceRenderer.RenderInstructions(
                instructions,
                new StackInstructionTraceRenderer.RenderingOptions(HashHexLength: 64));

        rendered.Text.Length.Should().BeLessThan(2000);
        string.Join("\n", instructions.Select(instruction => instruction.ToString())).Length.Should().BeLessThan(2000);
        AssertFullHashes(rendered);
        rendered.ObservedValues.Should().ContainKey(Hash(IntegerEncoding.EncodeSignedInteger(huge)));
        rendered.ObservedValues.Should().ContainKey(Hash(prefix));
        rendered.ObservedValues.Should().ContainKey(Hash(ExpressionEncoding.EncodeExpressionAsValue(expression)));
        rendered.ObservedValues.Should().ContainKey(Hash(StackInstructionMetadataEncoding.EncodePath(manyLocals)));

        var persisted = Render(instructions);

        var parsed =
            StackInstructionTextFormat.ParseInstructions(persisted.Text, hash => persisted.ObservedValues[hash]);

        for (var index = 0; index < instructions.Length; ++index)
            AssertInstruction(instructions[index], parsed[index]);
    }

    [Fact]
    public void Inspection_includes_a_reference_when_UTF32_text_is_truncated_at_a_surrogate_pair()
    {
        var blob = StringEncoding.ValueFromString(string.Concat(Enumerable.Repeat(char.ConvertFromUtf32(0x1f600), 32)));

        var rendered =
            StackInstructionTraceRenderer.RenderInstructions(
                [StackInstruction.Push_Literal(blob)],
                new StackInstructionTraceRenderer.RenderingOptions());

        rendered.Text.Should().Contain("hash 0x" + Hash(blob)[..8]);
        rendered.Text.Should().Contain("...");
    }

    [Fact]
    public void Inspection_custom_string_limits_and_large_integers_use_hash_fallbacks()
    {
        var text = StringEncoding.ValueFromString("abcdef");

        var frame =
            TestFrame.Create(
                StaticFunctionInterface.ZeroParameters,
                [StackInstruction.Push_Literal(text), StackInstruction.Return]);

        var rendered =
            StackInstructionTraceRenderer.RenderStackFrameInstructions(
                frame,
                StackInstructionTraceRenderer.BuildDefaultBlobRepresentations(2, 2));

        rendered.Should().Contain("UTF32 \"ab...\"");
        rendered.Should().Contain("hash 0x" + Hash(text)[..8]);

        var huge = IntegerEncoding.EncodeSignedInteger(BigInteger.One << 4000);
        var hugeBlob = huge.Should().BeOfType<PineValue.BlobValue>().Which;
        StackInstructionTraceRenderer.BuildBlobRepresentationStrictPineInteger().Render(hugeBlob).Should().BeNull();

        StackInstructionTraceRenderer.BuildBlobRepresentationCanonicalHash().Render(hugeBlob)
            .Should().Be("hash 0x" + Hash(huge)[..8]);
    }

    [Fact]
    public void Persistence_is_culture_independent_and_forces_full_hashes()
    {
        var previous = CultureInfo.CurrentCulture;

        try
        {
            var instructions =
                new[] { StackInstruction.Int_Add_Const(-123), Load(PineValue.Blob([255])) };

            var expected = Render(instructions);
            var culture = (CultureInfo)CultureInfo.InvariantCulture.Clone();
            culture.NumberFormat.NegativeSign = "minus";
            CultureInfo.CurrentCulture = culture;

            var actual =
                StackInstructionTraceRenderer.RenderInstructions(
                    instructions,
                    new StackInstructionTraceRenderer.RenderingOptions(ForPersistence: true, HashHexLength: 1));

            actual.Text.Should().Be(expected.Text);
            var parsed = StackInstructionTextFormat.ParseInstructions(actual.Text, hash => actual.ObservedValues[hash]);
            parsed[0].IntegerLiteral.Should().Be(new BigInteger(-123));
        }
        finally
        {
            CultureInfo.CurrentCulture = previous;
        }
    }

    [Theory]
    [InlineData(0)]
    [InlineData(65)]
    public void Inspection_rejects_invalid_hash_lengths(int length)
    {
        var render =
            () => StackInstructionTraceRenderer.RenderInstructions(
                [],
                new StackInstructionTraceRenderer.RenderingOptions(HashHexLength: length));

        render.Should().Throw<ArgumentOutOfRangeException>();
    }

    [Fact]
    public void Inspection_options_preserve_the_existing_listing_format()
    {
        var frame =
            TestFrame.Create(
                StaticFunctionInterface.Generic,
                [
                    StackInstruction.Local_Get(0),
                    StackInstruction.Push_Literal(
                        PineValue.List([.. Enumerable.Repeat<PineValue>(PineValue.EmptyBlob, 1234)])),
                    StackInstruction.Concat_Binary,
                    StackInstruction.Return
                ]);

        StackInstructionTraceRenderer.RenderStackFrameInstructions(
            frame,
            new StackInstructionTraceRenderer.RenderingOptions())
            .Text.Should().Be(StackInstructionTraceRenderer.RenderStackFrameInstructions(frame));
    }

    private static ExpressionTemplatePlan PlanWithEveryRecipeVariant()
    {
        TemplateValueRecipe[] recipes =
            [
                new TemplateValueRecipe.Constant(PineValue.Blob([255])),
                new TemplateValueRecipe.Slot(0),
                new TemplateValueRecipe.ProjectedSlot(1, [0, 2]),
                new TemplateValueRecipe.List([new TemplateValueRecipe.Slot(2), new TemplateValueRecipe.List([])])
            ];

        return
            new ExpressionTemplatePlan.Fixed(
                PineValue.EmptyBlob,
                ExpressionEncoding2024.EncodeExpressionAsValue(Expression.EnvironmentInstance),
                Expression.EnvironmentInstance,
                5,
                recipes,
                new TemplateValueRecipe.List(recipes),
                ElidesTerminalEval: true);
    }

    private static StackInstructionTraceRenderer.RenderedInstructions Render(
        IReadOnlyList<StackInstruction> instructions) =>
        StackInstructionTraceRenderer.RenderInstructions(instructions, s_persistence);

    private static StackFrameInstructions RoundTripValueOperation(
        StackInstruction instruction,
        StaticFunctionInterface parameters)
    {
        var frame =
            new StackFrameInstructions(
                parameters,
                [instruction, StackInstruction.Return with { Slots = new([2], []) }],
                slotCount: 3,
                localSlotCount: parameters.ParamsPaths.Count,
                logicalSlotCount: 3);

        var rendered = StackInstructionTraceRenderer.RenderStackFrameInstructions(frame, s_persistence);

        var restored =
            StackInstructionTextFormat.ParseStackFrameInstructions(
                rendered.Text,
                hash => rendered.ObservedValues[hash]);

        AssertInstruction(instruction, restored.Instructions[0]);
        return restored;
    }

    private static PineValue Execute(Expression expression, StackFrameInstructions frame, PineValue environment) =>
        ExecuteReport(expression, frame, environment).ReturnValue.Evaluate();

    private static EvaluationReport ExecuteReport(
        Expression expression,
        StackFrameInstructions frame,
        PineValue environment)
    {
        var trace = new List<ExecutedStackInstruction>();
        var vm = CreateFrameVm(expression, frame, (in item) => trace.Add(item));

        var result =
            vm.EvaluateExpressionOnCustomStack(
                expression,
                environment,
                new Core.Runtime.IntermediateVM.PineVM.EvaluationConfig(
                    InvocationCountLimit: null,
                    LoopIterationCountLimit: null,
                    StackDepthLimit: null))
            .Extract(error => throw new InvalidOperationException("Failed eval: " + error));

        trace.Should().Contain(item => ReferenceEquals(item.Instruction, frame.Instructions[0]));
        return result;
    }

    private static Core.Runtime.IntermediateVM.PineVM CreateFrameVm(
        Expression expression,
        StackFrameInstructions frame,
        ReportExecutedStackInstruction? onInstruction = null) =>
        Core.Runtime.IntermediateVM.PineVM.CreateCustom(
            evalCache: null,
            evaluationConfigDefault: null,
            reportFunctionApplication: null,
            compilationEnvClasses: null,
            disableReductionInCompilation: true,
            selectPrecompiled: null,
            skipInlineForExpression: _ => false,
            enableTailRecursionOptimization: false,
            parseCache: null,
            precompiledLeaves: null,
            reportEnterPrecompiledLeaf: null,
            reportExitPrecompiledLeaf: null,
            optimizationParametersSerial: null,
            cacheFileStore: null,
            reportExecutedStackInstruction: onInstruction,
            expressionCompilationOverrides:
            new Dictionary<Core.Runtime.InternalExpression.Expression, ExpressionCompilation>
            {
                [Core.Runtime.InternalExpression.ExpressionConversion.FromCanonicalCached(expression)] =
                new(frame, [])
            });

    private static string Hash(PineValue value) =>
        Convert.ToHexStringLower(PineValueHashTree.ComputeHash(value).Span);

    private static void AssertFullHashes(StackInstructionTraceRenderer.RenderedInstructions rendered)
    {
        foreach (Match match in ExpressionHashRegex().Matches(rendered.Text))
        {
            var hash = match.Groups[1].Value;
            hash.Length.Should().Be(64);
            rendered.ObservedValues.Should().ContainKey(hash);
        }

        foreach (var (hash, value) in rendered.ObservedValues)
            hash.Should().Be(Hash(value));
    }

    private static StackInstruction Load(PineValue value) =>
        new(StackInstructionKind.Load_Literal, Literal: PineValueInProcess.Create(value)) { Slots = new([], [0]) };

    private static void AssertInstruction(StackInstruction expected, StackInstruction actual)
    {
        actual.Kind.Should().Be(expected.Kind);
        actual.Literal?.Evaluate().Should().Be(expected.Literal?.Evaluate());
        actual.IntegerLiteral.Should().Be(expected.IntegerLiteral);
        actual.IntegerRange.Should().Be(expected.IntegerRange);
        actual.SkipCount.Should().Be(expected.SkipCount);
        actual.TakeCount.Should().Be(expected.TakeCount);
        actual.JumpOffset.Should().Be(expected.JumpOffset);
        actual.ShiftCount.Should().Be(expected.ShiftCount);
        actual.Slots.Should().Be(expected.Slots);
        actual.Find.Should().Be(expected.Find);
        actual.Cursor.Should().Be(expected.Cursor);
        actual.WordWidth.Should().Be(expected.WordWidth);

        actual.TemplateProducer.Should().Be(expected.TemplateProducer);
        (actual.TemplatePlan is null).Should().Be(expected.TemplatePlan is null);

        if (expected.TemplatePlan is { } plan)
        {
            StackInstructionMetadataEncoding.EncodePlan(actual.TemplatePlan!).Should().Be(
                StackInstructionMetadataEncoding.EncodePlan(plan));
        }

        (actual.OptimizedInvocation is null).Should().Be(expected.OptimizedInvocation is null);

        if (expected.OptimizedInvocation is { } invocation)
        {
            actual.OptimizedInvocation!.Expression.Should().Be(invocation.Expression);
            actual.OptimizedInvocation.ExpressionEncoded.Should().Be(invocation.ExpressionEncoded);
            actual.OptimizedInvocation.InvocationInterface.Should().Be(invocation.InvocationInterface);
        }

        (actual.SwitchJumpTable is null).Should().Be(expected.SwitchJumpTable is null);

        if (expected.SwitchJumpTable is { } table)
            actual.SwitchJumpTable.Should().BeEquivalentTo(table);

        actual.SliceSwitchCases.IsDefault.Should().Be(expected.SliceSwitchCases.IsDefault);

        if (!expected.SliceSwitchCases.IsDefault)
            actual.SliceSwitchCases.Should().Equal(expected.SliceSwitchCases);
    }

    private sealed class SingleReadList<T>(IReadOnlyList<T> items) : IReadOnlyList<T>
    {
        public int[] ReadCounts { get; } = new int[items.Count];

        public int Count => ReadCounts.Length;

        public T this[int index]
        {
            get
            {
                if (++ReadCounts[index] != 1)
                    throw new InvalidOperationException("The source item was read more than once.");

                return items[index];
            }
        }

        public IEnumerator<T> GetEnumerator()
        {
            for (var index = 0; index < Count; ++index)
                yield return this[index];
        }

        System.Collections.IEnumerator System.Collections.IEnumerable.GetEnumerator() =>
            GetEnumerator();
    }

    [GeneratedRegex(@"hash 0x([0-9a-f]+)")]
    private static partial Regex ExpressionHashRegex();
}

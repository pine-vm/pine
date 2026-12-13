using AwesomeAssertions;
using Pine.Core.Addressing;
using Pine.Core.CodeAnalysis;
using Pine.Core.Encodings;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Globalization;
using System.Linq;
using Xunit;

namespace Pine.Core.Tests.Runtime.IntermediateVM;

public class StackInstructionTraceRendererTests
{
    [Fact]
    public void Rendering_preserves_semantic_operand_validation()
    {
        var instruction = new StackInstruction(StackInstructionKind.Local_Get);
        Action render = () => StackInstruction.RenderInstructionDisplay(instruction, _ => "literal");

        render.Should().Throw<Exception>().WithMessage("Missing LocalIndices for Local_Get instruction");
    }

    [Fact]
    public void Compatibility_details_only_format_when_the_display_is_requested()
    {
        var formatted = 0;
        var observed = 0;
        var instruction = StackInstruction.Build_List_With_Prefix(PineValue.List([PineValue.EmptyBlob]), 2);

        var details =
            StackInstruction.GetDetails(
                instruction,
                _ =>
                {
                    formatted++;
                    return "item";
                },
                observeValue: _ => observed++);

        details.InputCount.Should().Be(2);
        details.OutputCount.Should().Be(1);
        formatted.Should().Be(0);
        observed.Should().Be(0);

        details.Display().DetailLines.Should().Equal("item");
        formatted.Should().Be(1);
        observed.Should().Be(1);
    }

    [Fact]
    public void Jump_details_preserve_inspection_number_formatting()
    {
        var previous = CultureInfo.CurrentCulture;

        try
        {
            var culture = (CultureInfo)CultureInfo.InvariantCulture.Clone();
            culture.NumberFormat.NegativeSign = "minus";
            CultureInfo.CurrentCulture = culture;
            var instruction = StackInstruction.Jump_Unconditional(-2);

            StackInstruction.RenderInstructionDisplay(instruction, _ => "literal")
                .Should().Be("Jump_Const (minus2)");

            StackInstruction.RenderInstructionDisplay(instruction, _ => "literal", instructionIndex: 1)
                .Should().Be("Jump_Const (minus2, minus1)");
        }
        finally
        {
            CultureInfo.CurrentCulture = previous;
        }
    }

    [Theory]
    [InlineData(false, false, 0)]
    [InlineData(false, true, 0)]
    [InlineData(true, false, 0)]
    [InlineData(true, true, 0)]
    [InlineData(false, false, 32)]
    [InlineData(false, true, 32)]
    [InlineData(true, false, 32)]
    [InlineData(true, true, 32)]
    [InlineData(false, false, 33)]
    [InlineData(false, true, 33)]
    [InlineData(true, false, 33)]
    [InlineData(true, true, 33)]
    public void Switch_bounds_sorting_and_jump_destinations_reuse_each_rendered_case(
        bool slice,
        bool indexed,
        int count)
    {
        var cases =
            Enumerable.Range(0, count)
            .Select(index => new SliceSwitchCase(IntegerEncoding.EncodeSignedInteger(index), 2))
            .ToImmutableArray();

        var instruction =
            slice
            ?
            new StackInstruction(
                StackInstructionKind.Switch_Jump_If_Slice_Skip_Var_Equal_Const,
                IntegerLiteral: 4,
                SliceSwitchCases: cases)
            :
            new StackInstruction(
                StackInstructionKind.Switch_Jump_If_Equal_Const,
                SwitchJumpTable: cases.ToImmutableDictionary(item => item.Literal, item => item.JumpOffset));

        var labels =
            cases.Select((item, index) => (item.Literal, Text: $"value {count - index - 1:D2}"))
            .ToDictionary(item => item.Literal, item => item.Text);

        var observed = new HashSet<PineValue>();

        string RenderLiteral(PineValue value)
        {
            observed.Add(value).Should().BeTrue("each case must be rendered only once");
            return labels.GetValueOrDefault(value, "referenced cases");
        }

        var rendered =
            StackInstruction.RenderInstructionDisplay(
                instruction,
                RenderLiteral,
                instructionIndex: indexed ? 5 : null);

        var details = rendered.Split('\n').Skip(1).Select(line => line.Trim());

        if (count <= 32)
        {
            observed.SetEquals(cases.Select(item => item.Literal)).Should().BeTrue();

            details.Should().Equal(
                Enumerable.Range(0, count)
                .Select(index => $"case value {index:D2}: jump " + (indexed ? "(2, 7)" : "2")));
        }
        else
        {
            observed.Should().ContainSingle().Which.Should().Be(
                slice
                ?
                StackInstructionMetadataEncoding.EncodeSliceCases(cases)
                :
                StackInstructionMetadataEncoding.EncodeJumpTable(
                    cases.Select(item => new KeyValuePair<PineValue, int>(item.Literal, item.JumpOffset))));

            details.Should().Equal("cases referenced cases");
        }
    }

    [Theory]
    [InlineData(0)]
    [InlineData(8)]
    [InlineData(9)]
    public void List_prefix_bounds_and_observation_use_the_same_captured_value(int count)
    {
        var items = Enumerable.Range(0, count).Select(index => IntegerEncoding.EncodeSignedInteger(index)).ToArray();
        var prefix = PineValue.List(items);
        var observed = new List<PineValue>();
        var displayed = new List<PineValue>();
        var source = items.Select(PineValueInProcess.Create).ToList();

        var rendered =
            StackInstruction.RenderInstructionDisplay(
                new StackInstruction(
                    StackInstructionKind.Build_List_With_Prefix,
                    Literal: PineValueInProcess.CreateList(source),
                    TakeCount: 1),
                value =>
                {
                    displayed.Add(value);
                    return "value";
                },
                observeValue:
                value =>
                {
                    observed.Add(value);
                    source.Add(PineValueInProcess.EmptyBlob);
                });

        observed.Should().Equal(prefix);
        displayed.Should().Equal(count <= 8 ? items : [prefix]);
        rendered.Split('\n')[0].Should().Be($"Build_List_With_Prefix ({count}, 1)");

        var listing =
            StackInstructionTraceRenderer.RenderInstructions(
                [StackInstruction.Build_List_With_Prefix(prefix, 1)],
                new StackInstructionTraceRenderer.RenderingOptions());

        var hash = Convert.ToHexStringLower(PineValueHashTree.ComputeHash(prefix).Span);
        listing.ObservedValues[hash].Should().Be(prefix);
    }

    [Fact]
    public void Replacing_a_built_in_blob_callback_preserves_custom_rendering()
    {
        var representation =
            StackInstructionTraceRenderer.BuildBlobRepresentationUtf32String(32) with
            {
                Render = _ => "custom representation"
            };

        var frame =
            TestFrame.Create(
                StaticFunctionInterface.ZeroParameters,
                [StackInstruction.Push_Literal(StringEncoding.ValueFromString("text")), StackInstruction.Return]);

        StackInstructionTraceRenderer.RenderStackFrameInstructions(frame, [representation])
            .Should().Be("0: s0 <- Load_Literal (Blob [16] (custom representation))\n1: Return s0");
    }

    [Fact]
    public void Composing_callbacks_preserves_all_invocations_and_the_final_result()
    {
        var calls = 0;

        Func<PineValue.BlobValue, string?> custom =
            _ =>
            {
                ++calls;
                return "custom";
            };

        var builtIn = StackInstructionTraceRenderer.BuildBlobRepresentationUtf32String(32);
        var combined = new StackInstructionTraceRenderer.BlobRepresentation(custom + builtIn.Render);

        var frame =
            TestFrame.Create(
                StaticFunctionInterface.ZeroParameters,
                [StackInstruction.Push_Literal(StringEncoding.ValueFromString("text")), StackInstruction.Return]);

        StackInstructionTraceRenderer.RenderStackFrameInstructions(frame, [combined])
            .Should().Be("0: s0 <- Load_Literal (Blob [16] (UTF32 \"text\"))\n1: Return s0");

        calls.Should().Be(1);
    }

    [Theory]
    [InlineData(0)]
    [InlineData(2)]
    [InlineData(32)]
    public void Composed_blob_rendering_matches_the_standalone_representations(int stringLimit)
    {
        var representations = StackInstructionTraceRenderer.BuildDefaultBlobRepresentations(2, stringLimit);

        PineValue[] values =
            [
                StringEncoding.ValueFromString("abcdef"),
                StringEncoding.ValueFromString(char.ConvertFromUtf32(0x1f600)),
                IntegerEncoding.EncodeSignedInteger(3),
                IntegerEncoding.EncodeSignedInteger(System.Numerics.BigInteger.One << 4000),
                PineValue.Blob([255]),
                PineValue.Blob([4, 0, 1])
            ];

        foreach (var value in values)
        {
            var blob = value.Should().BeOfType<PineValue.BlobValue>().Which;

            var expected =
                representations.Select(representation => representation.Render(blob))
                .Where(text => !string.IsNullOrWhiteSpace(text));

            var frame =
                TestFrame.Create(
                    StaticFunctionInterface.ZeroParameters,
                    [StackInstruction.Push_Literal(blob), StackInstruction.Return]);

            StackInstructionTraceRenderer.RenderStackFrameInstructions(frame, representations)
                .Should().Be(
                $"0: s0 <- Load_Literal (Blob [{blob.Bytes.Length}] ({string.Join(" | ", expected)}))\n1: Return s0");
        }
    }

    [Fact]
    public void Local_instructions_render_indices_as_lists_and_use_unified_kinds()
    {
        var examples =
            new (StackInstruction Instruction, string Expected)[]
            {
                (StackInstruction.Local_Get(2), "Local_Get ([ 2 ])"),
                (StackInstruction.Local_Get([0, 3]), "Local_Get ([ 0, 3 ])"),
                (StackInstruction.Local_Get([2, 1, 2]), "Local_Get ([ 2, 1, 2 ])"),
                (StackInstruction.Local_Set(3), "Local_Set ([ 3 ])"),
                (StackInstruction.Local_Set([3, 1]), "Local_Set ([ 3, 1 ])"),
                (StackInstruction.Local_Set([3, 1], popCount: 2), "Local_Set ([ 3, 1 ]), Pop(2)"),
                (StackInstruction.Local_Set([1], popCount: 1), "Local_Set ([ 1 ]), Pop(1)"),
                (StackInstruction.Local_Get_Skip_Head_Const([2, 1, 2], 0),
                "Local_Get_Skip_Head_Const ([ 2, 1, 2 ], 0)"),
                (StackInstruction.Local_Set_Literal(3, IntegerEncoding.EncodeSignedInteger(3)),
                "Local_Set_Literal ([ 3 ], Blob [2] (int 3))"),
                (StackInstruction.Local_Int_Add_Const([2, 1], 4), "Local_Int_Add_Const ([ 2, 1 ], 4)")
            };

        foreach (var (instruction, expected) in examples)
            instruction.ToString().Should().Be(expected);

        StackInstructionTraceRenderer.RenderInstructions(
            [.. examples.Select(example => example.Instruction)],
            new()).Text
            .Should().Be(
            string.Join(
                "\n",
                examples.Select(
                    (example, index) =>
                    $"{index}: {example.Expected.Replace("Blob [2] (int 3)", "Blob [2] (0x0403 | int 3)")}")));
    }

    [Fact]
    public void Environment_expression_renders_as_its_encoded_value_hash()
    {
        var instruction =
            StackInstruction.Invoke_StackFrame_Const(
                expression: Expression.EnvironmentInstance,
                invocationInterface: StaticFunctionInterface.FromPathsSorted([]));

        StackInstructionTraceRenderer.RenderStackFrameInstructions(
            TestFrame.Create(
                parameters: StaticFunctionInterface.FromPathsSorted([]),
                instructions: [instruction, StackInstruction.Return]))
            .Should().Contain("Invoke_StackFrame_Const (hash 0xcb2c8951, 0)");
    }

    [Theory]
    [InlineData(-1, "Int_Sub_Binary")]
    [InlineData(0, "Int_Mul_Const_Add_Binary (0)")]
    [InlineData(4, "Int_Mul_Const_Add_Binary (4)")]
    public void Int_mul_const_add_binary_uses_legacy_subtraction_rendering_for_minus_one(
        int multiplier,
        string expected)
    {
        StackInstruction.Int_Mul_Const_Add_Binary(multiplier)
            .ToString()
            .Should()
            .Be(expected);
    }

    [Fact]
    public void RenderInstructionTraceWithDefaultBlobRepresentations_renders_index_and_blob_mappings()
    {
        var trace =
            new List<ExecutedStackInstruction>
            {
                new(
                    InstructionIndex: 8,
                    StackFrameDepth: 1,
                    InstructionPointer: 4,
                    FrameSlotCount: 0,
                    Instruction:
                    StackInstruction.Build_List_With_Prefix(
                        PineValue.List([StringEncoding.ValueFromString("Literal")]),
                        1),
                    Identity: ExpressionIdentity.FromCanonical(Expression.EnvironmentInstance),
                    LoadFrameInput: () => StackFrameInput.GenericFromEnvironmentValue(PineValue.EmptyBlob)),
                new(
                    InstructionIndex: 12,
                    StackFrameDepth: 2,
                    InstructionPointer: 0,
                    FrameSlotCount: 0,
                    Instruction: StackInstruction.Push_Literal(IntegerEncoding.EncodeSignedInteger(3)),
                    Identity: ExpressionIdentity.FromCanonical(Expression.EnvironmentInstance),
                    LoadFrameInput: () => StackFrameInput.GenericFromEnvironmentValue(PineValue.EmptyBlob))
            };

        var rendered =
            StackInstructionTraceRenderer.RenderInstructionTraceWithDefaultBlobRepresentations(
                trace,
                maxBase16ByteCount: 32,
                maxUtf32StringCharCount: 32,
                renderInstructionIndex: true);

        rendered.Should().Be(
            """
             8. ip=4 Build_List_With_Prefix (1, 1)
              Blob [28] (0x0000004c00000069000000740000006500000072000000610000006c | UTF32 "Literal")
            12. ip=0 Push_Literal (Blob [2] (0x0403 | int 3))
            """);
    }

    [Fact]
    public void RenderStackFrameInstructions_renders_absolute_jump_destinations_and_incoming_locations()
    {
        var switchJumpTable =
            new Dictionary<PineValue, int>
            {
                [IntegerEncoding.EncodeSignedInteger(1)] = 2,
                [IntegerEncoding.EncodeSignedInteger(2)] = 3,
            }
            .ToImmutableDictionary();

        var frameInstructions =
            new StackFrameInstructions(
                parameters: StaticFunctionInterface.ZeroParameters,
                slotCount: 2,
                localSlotCount: 0,
                logicalSlotCount: 2,
                instructions:
                [
                StackInstruction.Jump_Unconditional(6) with { Slots = new([], []) },
                Load(1, 7),
                StackInstruction.Jump_If_Equal(4, IntegerEncoding.EncodeSignedInteger(7)) with { Slots = new([1], []) },
                Load(0, 1),
                new StackInstruction(
                    StackInstructionKind.Switch_Jump_If_Equal_Const,
                    SwitchJumpTable: switchJumpTable){ Slots = new([0], []) },
                Load(0, 0),
                Load(0, 1),
                Load(1, 2),
                StackInstruction.Return with { Slots = new([1], []) }
                ]);

        static StackInstruction Load(int slot, int value) =>
            StackInstruction.Push_Literal(IntegerEncoding.EncodeSignedInteger(value)) with
            {
                Kind = StackInstructionKind.Load_Literal,
                Slots = new([], [slot])
            };

        StackInstructionTraceRenderer.RenderStackFrameInstructions(frameInstructions).Should().Be(
            """
            0: Jump_Const (6, 6)
            1: s1 <- Load_Literal (Blob [2] (0x0407 | int 7))
            2: Jump_If_Equal_Const (Blob [2] (0x0407 | int 7), 4, 6) s1
            3: s0 <- Load_Literal (Blob [2] (0x0401 | int 1))
            4: Switch_Jump_If_Equal_Const (2) s0
              case Blob [2] (0x0401 | int 1): jump (2, 6)
              case Blob [2] (0x0402 | int 2): jump (3, 7)
            5: s0 <- Load_Literal (Blob [2] (0x0400 | int 0))
            jumps_arriving_from 3 (0, 2, 4)
            6: s0 <- Load_Literal (Blob [2] (0x0401 | int 1))
            jumps_arriving_from 1 (4)
            7: s1 <- Load_Literal (Blob [2] (0x0402 | int 2))
            8: Return s1
            """);
    }

    [Fact]
    public void Default_literal_rendering_appends_hash_only_for_non_simple_values()
    {
        var complexBlob = PineValue.Blob([255]);
        var listValue = PineValue.List([complexBlob]);

        var expectedBlobHash =
            Convert.ToHexStringLower(PineValueHashTree.ComputeHash(complexBlob).Span)[..8];

        var expectedListHash =
            Convert.ToHexStringLower(PineValueHashTree.ComputeHash(listValue).Span)[..8];

        var frameInstructions =
            TestFrame.Create(
                parameters: StaticFunctionInterface.FromPathsSorted([]),
                instructions:
                [
                StackInstruction.Push_Literal(complexBlob),
                StackInstruction.Push_Literal(listValue),
                StackInstruction.Push_Literal(StringEncoding.ValueFromString("text")),
                StackInstruction.Push_Literal(IntegerEncoding.EncodeSignedInteger(3)),
                StackInstruction.Return,
                ]);

        StackInstructionTraceRenderer.RenderStackFrameInstructions(frameInstructions)
            .Should()
            .Be(
            $"""
            0: s0 <- Load_Literal (Blob [1] (0xff | hash 0x{expectedBlobHash}))
            1: s1 <- Load_Literal (List [1] (1 | hash 0x{expectedListHash}))
            2: s2 <- Load_Literal (Blob [16] (0x00000074000000650000007800000074 | UTF32 "text"))
            3: s3 <- Load_Literal (Blob [2] (0x0403 | int 3))
            4: Return s3
            """);
    }

    [Fact]
    public void RenderStackFrameIdentifier_uses_canonical_expression_hash_and_constraint()
    {
        var expression = Expression.LitralInst(PineValue.List([PineValue.Blob([255])]));
        var expressionValue = ExpressionEncoding.EncodeExpressionAsValue(expression);

        var expressionHash =
            Convert.ToHexStringLower(PineValueHashTree.ComputeHash(expressionValue).Span)[..8];

        var instructions =
            TestFrame.Create(
                parameters: StaticFunctionInterface.FromPathsSorted([]),
                instructions: [StackInstruction.Push_Literal(PineValue.EmptyBlob), StackInstruction.Return]);

        StackInstructionTraceRenderer.RenderStackFrameIdentifier(expression, instructions)
            .Should().Be($"expr-0x{expressionHash}-no-constraint");

        StackInstructionTraceRenderer.RenderStackFrameIdentifier(
            expression,
            instructions with { TrackEnvConstraint = PineValueClass.Empty })
            .Should().Be($"expr-0x{expressionHash}-no-constraint");

        var constraint = PineValueClass.CreateEquals(PineValue.Blob([1]));

        StackInstructionTraceRenderer.RenderStackFrameIdentifier(
            expression,
            instructions with { TrackEnvConstraint = constraint })
            .Should().Be($"expr-0x{expressionHash}-0x{constraint.HashBase16[..8]}");
    }

    [Fact]
    public void RenderInstructionTrace_marks_frame_entries_and_returns()
    {
        var root = Expression.EnvironmentInstance;
        var child = Expression.LitralInst(PineValue.EmptyBlob);
        var otherChild = Expression.LitralInst(PineValue.Blob([1]));

        var instructions =
            TestFrame.Create(
                parameters: StaticFunctionInterface.FromPathsSorted([]),
                instructions: [StackInstruction.Push_Literal(PineValue.EmptyBlob), StackInstruction.Return]);

        ExecutedStackInstruction Item(long index, int depth, Expression expression, long frameIndex) =>
            new(
                InstructionIndex: index,
                StackFrameDepth: depth,
                InstructionPointer: 0,
                FrameSlotCount: 0,
                Instruction: instructions.Instructions[0],
                Identity: ExpressionIdentity.FromCanonical(expression),
                LoadFrameInput: () => StackFrameInput.GenericFromEnvironmentValue(PineValue.EmptyBlob),
                FrameInstructions: instructions,
                FrameIndex: frameIndex);

        var rootId = StackInstructionTraceRenderer.RenderStackFrameIdentifier(root, instructions);
        var childId = StackInstructionTraceRenderer.RenderStackFrameIdentifier(child, instructions);
        var otherId = StackInstructionTraceRenderer.RenderStackFrameIdentifier(otherChild, instructions);

        StackInstructionTraceRenderer.RenderInstructionTrace(
            [
            Item(0, 1, root, 0), Item(1, 2, child, 1), Item(2, 2, child, 2),
            Item(3, 2, otherChild, 3), Item(4, 1, root, 0)
            ])
            .Should().Be(
            $"""

            entering frame (no-frame -> {rootId}) - depth 1
            ip=0 s0 <- Load_Literal (Blob [0])

            entering frame ({rootId} -> {childId}) - depth 2
            ip=0 s0 <- Load_Literal (Blob [0])

            returning frame ({childId} -> {rootId}) - depth 1

            entering frame ({rootId} -> {childId}) - depth 2
            ip=0 s0 <- Load_Literal (Blob [0])

            returning frame ({childId} -> {rootId}) - depth 1

            entering frame ({rootId} -> {otherId}) - depth 2
            ip=0 s0 <- Load_Literal (Blob [0])

            returning frame ({otherId} -> {rootId}) - depth 1
            ip=0 s0 <- Load_Literal (Blob [0])
            """);

        StackInstructionTraceRenderer.RenderInstructionTrace(
            [
            Item(0, 1, root, 0) with { FrameInstructions = null },
            Item(1, 2, child, 1),
            Item(2, 1, root, 0) with { FrameInstructions = null }
            ])
            .Should().Be(
            $"""
            ip=0 s0 <- Load_Literal (Blob [0])

            entering frame (unknown-frame -> {childId}) - depth 2
            ip=0 s0 <- Load_Literal (Blob [0])

            returning frame ({childId} -> unknown-frame) - depth 1
            ip=0 s0 <- Load_Literal (Blob [0])
            """);

        StackInstructionTraceRenderer.RenderInstructionTrace(
            [
            Item(0, 1, root, 0),
            Item(1, 1, child, 1) with { FrameInstructions = null },
            Item(2, 2, otherChild, 2)
            ])
            .Should().Be(
            $"""

            entering frame (no-frame -> {rootId}) - depth 1
            ip=0 s0 <- Load_Literal (Blob [0])

            returning frame ({rootId} -> no-frame) - depth 0
            ip=0 s0 <- Load_Literal (Blob [0])

            entering frame (unknown-frame -> {otherId}) - depth 2
            ip=0 s0 <- Load_Literal (Blob [0])
            """);

        StackInstructionTraceRenderer.RenderInstructionTraceWithDefaultBlobRepresentations(
            [Item(0, 1, root, 0), Item(1, 2, child, 1), Item(2, 1, root, 0)],
            maxBase16ByteCount: 32,
            maxUtf32StringCharCount: 32,
            renderEnteringFrame:
            transition =>
            [
                $"enter {transition.PreviousFrameIdentifier} -> {transition.CurrentFrameIdentifier}",
                $"at depth {transition.Depth}, frame {transition.CurrentFrameIndex}, instruction {transition.TraceItem.InstructionIndex}"
            ],
            renderReturningFrame:
            transition =>
            [
                $"return {transition.PreviousFrameIdentifier} -> {transition.CurrentFrameIdentifier}",
                $"at depth {transition.Depth}, frame {transition.PreviousFrameIndex} -> {transition.CurrentFrameIndex}"
            ])
            .Should().Be(
            $"""
            enter no-frame -> {rootId}
            at depth 1, frame 0, instruction 0
            ip=0 s0 <- Load_Literal (Blob [0])
            enter {rootId} -> {childId}
            at depth 2, frame 1, instruction 1
            ip=0 s0 <- Load_Literal (Blob [0])
            return {childId} -> {rootId}
            at depth 1, frame 1 -> 0
            ip=0 s0 <- Load_Literal (Blob [0])
            """);
    }

    [Fact]
    public void BuildBlobRepresentationBase16_limits_rendered_bytes()
    {
        var trace =
            new[]
            {
                new ExecutedStackInstruction(
                    InstructionIndex: 1,
                    StackFrameDepth: 1,
                    InstructionPointer: 0,
                    FrameSlotCount: 0,
                    Instruction: StackInstruction.Push_Literal(PineValue.Blob([0, 1, 2, 3])),
                    Identity: ExpressionIdentity.FromCanonical(Expression.EnvironmentInstance),
                    LoadFrameInput: () => StackFrameInput.GenericFromEnvironmentValue(PineValue.EmptyBlob))
            };

        var rendered =
            StackInstructionTraceRenderer.RenderInstructionTrace(
                trace,
                blobRepresentations:
                [
                StackInstructionTraceRenderer.BuildBlobRepresentationBase16(maxByteCount: 2)
                ]);

        rendered.Should().Be(
            "ip=0 Push_Literal (Blob [4] (0x0001...))");
    }

    [Fact]
    public void BuildBlobRepresentationUtf32String_can_render_no_string_marker()
    {
        var blobRepresentation =
            StackInstructionTraceRenderer.BuildBlobRepresentationUtf32String(
                maxCharCount: 8,
                noStringRepresentation: "no UTF32 string");

        var rendered =
            StackInstructionTraceRenderer.RenderInstructionTrace(
                [
                new ExecutedStackInstruction(
                    InstructionIndex: 1,
                    StackFrameDepth: 1,
                    InstructionPointer: 0,
                    FrameSlotCount: 0,
                    Instruction: StackInstruction.Push_Literal(IntegerEncoding.EncodeSignedInteger(3)),
                    Identity: ExpressionIdentity.FromCanonical(Expression.EnvironmentInstance),
                    LoadFrameInput: () => StackFrameInput.GenericFromEnvironmentValue(PineValue.EmptyBlob))
                ],
                blobRepresentations: [blobRepresentation]);

        rendered.Should().Be(
            "ip=0 Push_Literal (Blob [2] (no UTF32 string))");
    }

    [Fact]
    public void BuildBlobRepresentationStrictPineInteger_can_render_no_int_marker()
    {
        var blobRepresentation =
            StackInstructionTraceRenderer.BuildBlobRepresentationStrictPineInteger(
                noIntegerRepresentation: "no int");

        var rendered =
            StackInstructionTraceRenderer.RenderInstructionTrace(
                [
                new ExecutedStackInstruction(
                    InstructionIndex: 1,
                    StackFrameDepth: 1,
                    InstructionPointer: 0,
                    FrameSlotCount: 0,
                    Instruction: StackInstruction.Push_Literal(StringEncoding.ValueFromString("Literal")),
                    Identity: ExpressionIdentity.FromCanonical(Expression.EnvironmentInstance),
                    LoadFrameInput: () => StackFrameInput.GenericFromEnvironmentValue(PineValue.EmptyBlob))
                ],
                blobRepresentations: [blobRepresentation]);

        rendered.Should().Be(
            "ip=0 Push_Literal (Blob [28] (no int))");
    }

    [Fact]
    public void RenderInstructionTrace_allows_custom_blob_content_rendering()
    {
        var rendered =
            StackInstructionTraceRenderer.RenderInstructionTraceWithDefaultBlobRepresentations(
                [
                new ExecutedStackInstruction(
                    InstructionIndex: 8,
                    StackFrameDepth: 1,
                    InstructionPointer: 1,
                    FrameSlotCount: 0,
                    Instruction: StackInstruction.Push_Literal(StringEncoding.ValueFromString("Literal")),
                    Identity: ExpressionIdentity.FromCanonical(Expression.EnvironmentInstance),
                    LoadFrameInput: () => StackFrameInput.GenericFromEnvironmentValue(PineValue.EmptyBlob))
                ],
                maxBase16ByteCount: 32,
                maxUtf32StringCharCount: 32,
                renderInstructionIndex: true,
                renderBlobContents:
                (blob, representations) =>
                "tag=" + string.Join(" ; ", representations.Where(text => !string.IsNullOrWhiteSpace(text))));

        rendered.Should().Be(
            """
            8. ip=1 Push_Literal (Blob [28] (tag=0x0000004c00000069000000740000006500000072000000610000006c ; UTF32 "Literal"))
            """);
    }

    [Fact]
    public void RenderInstructionTrace_renders_invoke_stack_frame_const_description()
    {
        var linkedInstructions =
            TestFrame.Create(
                parameters: StaticFunctionInterface.FromPathsSorted([[0]]),
                instructions:
                [
                StackInstruction.Local_Get(0),
                StackInstruction.Return,
                ],
                trackEnvConstraint: null);

        var invokeInstruction =
            StackInstruction.Invoke_StackFrame_Const(
                expression: Expression.LitralInst(StringEncoding.ValueFromString("increment")),
                invocationInterface: linkedInstructions.Parameters);

        invokeInstruction.SetLinkedStackFrameInstructions(linkedInstructions);

        var rendered =
            StackInstructionTraceRenderer.RenderInstructionTrace(
                [
                new ExecutedStackInstruction(
                    InstructionIndex: 2,
                    StackFrameDepth: 1,
                    InstructionPointer: 1,
                    FrameSlotCount: 1,
                    Instruction: invokeInstruction,
                    Identity: ExpressionIdentity.FromCanonical(Expression.EnvironmentInstance),
                    LoadFrameInput: () => StackFrameInput.GenericFromEnvironmentValue(PineValue.EmptyBlob))
                ]);

        rendered.Should().Be(
            "ip=1 Invoke_StackFrame_Const (hash 0x492b1e29, 1)");
    }
}

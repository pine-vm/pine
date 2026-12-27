using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;

using Kind = Pine.Core.Runtime.IntermediateVM.StackInstructionKind;

namespace Pine.Core.Runtime.IntermediateVM;

public sealed partial record PineControlFlowGraph
{
    private sealed record WordRegion(int Width, List<WordStep> Steps, int SlotCount, VmOpcode Export)
    {
        internal static WordRegion? TryCreate(Definition root)
        {
            var export = VmOpcode.Word_To_Blob;
            var value = root;
            Definition? decoding = null;

            if (TryUnsignedInteger(root, out var bits, out var concat))
            {
                export = VmOpcode.Word_To_Integer_Unsigned;
                value = bits;
                decoding = concat;
            }

            if (value.Producer?.Kind is
                not
                (Kind.Bit_And_Const or Kind.Bit_Or_Const or Kind.Bit_Xor_Binary or
                 Kind.Bit_And_Binary or Kind.Bit_Or_Binary or Kind.Bit_Not or
                 Kind.Bit_Shift_Left_Const or Kind.Bit_Shift_Right_Const or
                 Kind.Bit_Shift_Left_Binary or Kind.Bit_Shift_Right_Binary))
            {
                return null;
            }

            if (CandidateWidth(value) is not { } width)
                return null;

            var steps = new List<WordStep>();
            var leaves = new List<Definition>();
            var absorbed = new List<Definition>();
            var maxSlots = 0;

            if (!Visit(value, width, slot: 0, depth: 0) || leaves.Count == 0)
                return null;

            if (decoding is not null)
                AbsorbUnsignedPrefix(decoding);

            foreach (var node in absorbed)
                node.Elided = node != root;

            root.Inputs = [.. leaves];
            return new(width, steps, maxSlots, export);

            bool Visit(Definition node, int wordWidth, int slot, int depth)
            {
                if (depth >= 12 || steps.Count >= 48 || node.Elided || node.Producer is not { } producer)
                    return false;

                if (producer.Kind == Kind.Push_Literal)
                {
                    if (producer.Literal?.EvaluatedOrNull is not PineValue.BlobValue literal ||
                        literal.Bytes.Length != wordWidth / 8)
                    {
                        return false;
                    }

                    AddConstant(slot, FixedWidthWord.ReadBlob(literal.Bytes.Span, wordWidth));

                    if (node.Uses == 1)
                        absorbed.Add(node);

                    return true;
                }

                if (node != root && node.Uses != 1)
                    return false;

                // AND clips the low bytes, then OR with zero restores the exact width.
                if (producer.Kind == Kind.Bit_Or_Const && HasMask(producer, wordWidth, 0) &&
                    node.Inputs[0] is { Uses: 1, Producer: { Kind: Kind.Bit_And_Const } clip } clipped &&
                    HasMask(clip, wordWidth, byte.MaxValue))
                {
                    var source = clipped.Inputs[0];
                    steps.Add(new(VmOpcode.Word_From_Blob, slot, leaves.Count));
                    leaves.Add(source);
                    absorbed.Add(clipped);
                    absorbed.Add(node);
                    maxSlots = Math.Max(maxSlots, slot + 1);
                    return true;
                }

                var operation =
                    producer.Kind switch
                    {
                        Kind.Bit_And_Const or Kind.Bit_And_Binary => VmOpcode.Word_And,
                        Kind.Bit_Or_Const or Kind.Bit_Or_Binary => VmOpcode.Word_Or,
                        Kind.Bit_Xor_Binary => VmOpcode.Word_Xor,
                        Kind.Bit_Not => VmOpcode.Word_Not,
                        Kind.Bit_Shift_Left_Const or Kind.Bit_Shift_Left_Binary => VmOpcode.Word_Shift_Left,
                        Kind.Bit_Shift_Right_Const or Kind.Bit_Shift_Right_Binary => VmOpcode.Word_Shift_Right_Unsigned,

                        _ =>
                        (VmOpcode?)null
                    };

                if (operation is null || !Visit(node.Inputs[0], wordWidth, slot, depth + 1))
                    return false;

                if (producer.Kind is Kind.Bit_And_Const or Kind.Bit_Or_Const)
                {
                    if (producer.Literal?.EvaluatedOrNull is not PineValue.BlobValue literal ||
                        literal.Bytes.Length != wordWidth / 8)
                    {
                        return false;
                    }

                    AddConstant(slot + 1, FixedWidthWord.ReadBlob(literal.Bytes.Span, wordWidth));
                }
                else if (producer.Kind is Kind.Bit_Shift_Left_Const or Kind.Bit_Shift_Right_Const)
                {
                    if (producer.ShiftCount is not >= 0)
                        return false;

                    AddConstant(slot + 1, (ulong)Math.Min(wordWidth, producer.ShiftCount.Value));
                }
                else if (producer.Kind is Kind.Bit_Shift_Left_Binary or Kind.Bit_Shift_Right_Binary)
                {
                    if (!VisitShiftCount(node.Inputs[1], wordWidth, slot + 1, depth + 1))
                        return false;
                }
                else if (producer.Kind != Kind.Bit_Not && !Visit(node.Inputs[1], wordWidth, slot + 1, depth + 1))
                {
                    return false;
                }

                steps.Add(new(operation.Value, slot, slot, operation == VmOpcode.Word_Not ? -1 : slot + 1));
                absorbed.Add(node);
                return true;
            }

            bool VisitShiftCount(Definition node, int wordWidth, int slot, int depth)
            {
                // A sign-prefixed, masked word decodes to a nonnegative Pine count
                // below the width. Do not apply modulo shifts to general Pine counts.
                if (node.Uses != 1 || !TryUnsignedInteger(node, out var operand, out var prefix) ||
                    operand is
                    not
                    { Producer: { Kind: Kind.Bit_And_Const, Literal.EvaluatedOrNull: PineValue.BlobValue mask } } word ||
                    !FixedWidthWord.IsShiftCountMask(mask, wordWidth) ||
                    !Visit(word, wordWidth, slot, depth))
                {
                    return false;
                }

                absorbed.Add(node);

                if (prefix is not null)
                    AbsorbUnsignedPrefix(prefix);

                return true;
            }

            void AbsorbUnsignedPrefix(Definition prefix)
            {
                absorbed.Add(prefix);

                if (prefix.Inputs[0] is { Uses: 1 } signDefinition)
                    absorbed.Add(signDefinition);
            }

            void AddConstant(int slot, ulong bits)
            {
                steps.Add(new(VmOpcode.Word_Load_Const, slot, Constant: bits));
                maxSlots = Math.Max(maxSlots, slot + 1);
            }
        }

        private static bool TryUnsignedInteger(Definition node, out Definition word, out Definition? concat)
        {
            if (node.Producer is { Kind: Kind.Int_Unsigned_Add_Const, IntegerLiteral.IsZero: true })
            {
                word = node.Inputs[0];
                concat = null;
                return true;
            }

            if (node.Producer is { Kind: Kind.Int_Add_Const, IntegerLiteral.IsZero: true } &&
                node.Inputs[0] is { Uses: 1, Producer.Kind: Kind.Concat_Binary } prefix &&
                prefix.Inputs[0].Producer is
                { Kind: Kind.Push_Literal, Literal.EvaluatedOrNull: PineValue.BlobValue sign } &&
                sign.Bytes.Span is [4])
            {
                word = prefix.Inputs[1];
                concat = prefix;
                return true;
            }

            word = null!;
            concat = null;
            return false;
        }

        private static int? CandidateWidth(Definition node)
        {
            for (var depth = 0; depth < 12 && node.Producer is { } producer; ++depth)
            {
                if (producer.Kind is Kind.Bit_And_Const or Kind.Bit_Or_Const or Kind.Push_Literal)
                {
                    if (producer.Literal?.EvaluatedOrNull is PineValue.BlobValue { Bytes.Length: 2 or 4 or 8 } blob)
                        return blob.Bytes.Length * 8;

                    return null;
                }

                if (producer.Kind is
                    not (Kind.Bit_And_Binary or Kind.Bit_Or_Binary or Kind.Bit_Xor_Binary or
                    Kind.Bit_Not or Kind.Bit_Shift_Left_Const or Kind.Bit_Shift_Right_Const or
                    Kind.Bit_Shift_Left_Binary or Kind.Bit_Shift_Right_Binary))
                {
                    return null;
                }

                node = node.Inputs[0];
            }

            return null;
        }

        private static bool HasMask(StackInstruction instruction, int width, byte value) =>
            instruction.Literal?.EvaluatedOrNull is PineValue.BlobValue blob &&
            FixedWidthWord.IsMask(blob, width / 8, value);
    }

    private readonly record struct WordStep(
        VmOpcode Operation, int Destination, int Input0 = -1, int Input1 = -1, ulong Constant = 0);

    private sealed partial class ValueProgram
    {
        private HashSet<int>? _relativeWordJumps;

        public int WordSlotCount { get; private set; }

        private void EmitWordRegion(WordRegion region, Definition node, int work)
        {
            WordSlotCount = Math.Max(WordSlotCount, region.SlotCount);
            var start = _code.Count;
            var invalid = start + region.Steps.Count + 2;

            foreach (var step in region.Steps)
            {
                var input0 = step.Operation == VmOpcode.Word_From_Blob ? node.Inputs[step.Input0].Slot : step.Input0;

                var data =
                    step.Operation switch
                    {
                        VmOpcode.Word_From_Blob => invalid - _code.Count,
                        VmOpcode.Word_Load_Const => Operands.AddWordConstant(step.Constant),

                        _ =>
                        0
                    };

                _code.Add(new(step.Operation, step.Destination, input0, step.Input1, work, region.Width, data));
                work = 0;
            }

            _code.Add(new(region.Export, node.Slot, 0, -1, 0, region.Width, 0));
            (_relativeWordJumps ??= []).Add(_code.Count);
            _code.Add(new(VmOpcode.Jump_Const, -1, -1, -1, 0, 2, 0));

            _code.Add(Operands.EncodeLiteralWrites([new(node.Slot, PineValueInProcess.EmptyList)], 0));
        }
    }
}

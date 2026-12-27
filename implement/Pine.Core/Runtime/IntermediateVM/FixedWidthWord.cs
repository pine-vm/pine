using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using System;
using System.Buffers.Binary;
using System.Numerics;

namespace Pine.Core.Runtime.IntermediateVM;

internal static class FixedWidthWord
{
    internal static bool IsWordInstruction(this StackInstructionKind kind) =>
        kind is >= StackInstructionKind.Word_Load_Const and <= StackInstructionKind.Word_Shift_Right_Signed;

    internal static bool ReadsWords(this StackInstructionKind kind) =>
        kind.IsWordInstruction() &&
        kind is
        not
            (StackInstructionKind.Word_Load_Const or StackInstructionKind.Word_From_Integer or
             StackInstructionKind.Word_From_Blob);

    internal static bool WritesWord(this StackInstructionKind kind) =>
        kind.IsWordInstruction() &&
        kind is
        not
            (StackInstructionKind.Word_To_Integer_Signed or StackInstructionKind.Word_To_Integer_Unsigned or
             StackInstructionKind.Word_To_Blob);

    internal static ulong Mask(int width) => ulong.MaxValue >> (64 - width);

    internal static bool IsMask(PineValue.BlobValue blob, int byteCount, byte expected) =>
        blob.Bytes.Length == byteCount && blob.Bytes.Span.IndexOfAnyExcept(expected) < 0;

    internal static bool IsShiftCountMask(PineValue.BlobValue mask, int width) =>
        mask.Bytes.Length == width / 8 && ReadBlob(mask.Bytes.Span, width) < (ulong)width;

    internal static ulong ReadBlob(ReadOnlySpan<byte> bytes, int width)
    {
        var maxLength = width / 8;
        var start = Math.Max(0, bytes.Length - maxLength);
        ulong bits = 0;

        foreach (var value in bytes[start..])
            bits = (bits << 8) | value;

        return bits;
    }

    internal static ulong FromInteger(PineValueInProcess value, int width)
    {
        if (value.IntegerOrNull is { } integer)
        {
            if (long.MinValue <= integer && integer <= long.MaxValue)
                return unchecked((ulong)(long)integer) & Mask(width);

            return (ulong)(integer & Mask(width));
        }

        if (value.EvaluateIfBlob() is not { Bytes.Length: >= 2 } blob || blob.Bytes.Span[0] is not (2 or 4))
            throw new InvalidOperationException("Word_From_Integer requires a Pine integer.");

        var bytes = blob.Bytes.Span;
        var magnitude = ReadBlob(bytes[1..], width);
        return bytes[0] is 2 ? unchecked(0UL - magnitude) & Mask(width) : magnitude;
    }

    internal static PineValueInProcess ToInteger(ulong bits, int width, bool signed) =>
        PineValueInProcess.CreateInteger(
            signed ? new BigInteger(SignExtend(bits, width)) : new BigInteger(bits & Mask(width)));

    internal static PineValueInProcess ToBlob(ulong bits, int width)
    {
        if (width is 16)
            return PineValueInProcess.Create(PineValue.BlobTwoBytes((byte)(bits >> 8), (byte)bits));

        var bytes = new byte[width / 8];

        if (width is 32)
            BinaryPrimitives.WriteUInt32BigEndian(bytes, (uint)bits);

        else
            BinaryPrimitives.WriteUInt64BigEndian(bytes, bits);

        return PineValueInProcess.Create(PineValue.Blob(bytes));
    }

    internal static long SignExtend(ulong bits, int width)
    {
        var shift = 64 - width;
        return unchecked((long)(bits << shift)) >> shift;
    }

    internal static ulong ShiftRightSigned(ulong bits, ulong count, int width)
    {
        var signed = SignExtend(bits, width);
        return unchecked((ulong)(signed >> (count >= (ulong)width ? 63 : (int)count)));
    }
}

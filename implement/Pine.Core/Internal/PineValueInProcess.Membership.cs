using Pine.Core.DotNet.Builtins;
using Pine.Core.PineLanguage;
using System;
using System.Buffers;
using System.Numerics;

namespace Pine.Core.Internal;

public partial class PineValueInProcess
{
    /// <summary>Compares this value to constant keys without materializing the probe.</summary>
    public bool EqualAnyConst(PineValue.ListValue members)
    {
        foreach (var member in members.Items.Span)
        {
            if (MatchesConstantWindow(0, member, whole: true))
                return true;
        }

        return false;
    }

    /// <summary>Tests a slice against constant, non-empty keys of the same length, without constructing the slice.</summary>
    public bool SliceSkipVarEqualAnyConst(BigInteger? skipCount, BigInteger multiplier, PineValue.ListValue members)
    {
        if (skipCount is not { } count)
            return false;

        var scaled = count * multiplier;

        if (scaled > int.MaxValue)
            return false;

        var start = scaled.Sign <= 0 ? 0 : (int)scaled;

        foreach (var member in members.Items.Span)
        {
            if (MatchesConstantWindow(start, member, whole: false))
                return true;
        }

        return false;
    }

    private bool MatchesConstantWindow(int start, PineValue key, bool whole)
    {
        if (_evaluated is { } evaluated)
        {
            return
                whole
                ?
                evaluated.Equals(key)
                :
                ContainsWindow(evaluated, start, key);
        }

        var length = BuiltinFunctionSpecialized.length_as_int(key);

        if (DirectListOrNull is { } items)
        {
            if (key is not PineValue.ListValue list || !Fits(items.Count, start, length, whole))
                return false;

            for (var index = 0; index < length; index++)
            {
                if (!items[start + index].MatchesConstantWindow(0, list.Items.Span[index], whole: true))
                    return false;
            }

            return true;
        }

        if (SliceBuilderOrNull is { } slice)
        {
            if (!Fits(slice.GetLength(), start, length, whole))
                return false;

            var source = slice.FinalValue ?? slice.Original;

            if (length == 0)
                return (source is PineValue.BlobValue) == (key is PineValue.BlobValue);

            var offset = slice.FinalValue is null ? slice.SkipCount : 0;
            return ContainsWindow(source, offset + start, key);
        }

        if (IntegerOrNull is { } integer)
        {
            return key is PineValue.BlobValue blob && IntegerMatchesWindow(integer, start, blob.Bytes.Span, whole);
        }

        if (ConcatBuilderOrNull is { } concat)
        {
            if (concat.IsBlob() != (key is PineValue.BlobValue) || !Fits(concat.PredictLength(), start, length, whole))
                return false;

            var checkedLength = 0;

            while (checkedLength < length)
            {
                var (segment, offset) = FindConcatSegment(concat, start + checkedLength);

                var count =
                    Math.Min(BuiltinFunctionSpecialized.length_as_int(segment) - offset, length - checkedLength);

                if (!ConstantWindowsEqual(segment, offset, key, checkedLength, count))
                    return false;

                checkedLength += count;
            }

            return true;
        }

        if (DeferredTemplateValueOrNull?.NonListView is { } view)
            return view.MatchesConstantWindow(start, key, whole);

        throw new InvalidOperationException("Missing in-process value representation for membership.");
    }

    private static bool Fits(int length, int start, int count, bool whole) =>
        whole ? length == count : start <= length && count <= length - start;

    private static bool ContainsWindow(PineValue source, int start, PineValue key)
    {
        var length = BuiltinFunctionSpecialized.length_as_int(key);

        return
            Fits(BuiltinFunctionSpecialized.length_as_int(source), start, length, whole: false) &&
            ConstantWindowsEqual(source, start, key, 0, length);
    }

    private static bool ConstantWindowsEqual(PineValue source, int start, PineValue key, int keyStart, int length) =>
        source switch
        {
            PineValue.BlobValue blob =>
            key is PineValue.BlobValue otherBlob &&
            blob.Bytes.Span.Slice(start, length).SequenceEqual(otherBlob.Bytes.Span.Slice(keyStart, length)),

            PineValue.ListValue list =>
            key is PineValue.ListValue otherList &&
            list.Items.Span.Slice(start, length).SequenceEqual(otherList.Items.Span.Slice(keyStart, length)),

            _ =>
            throw new NotImplementedException(
                nameof(ConstantWindowsEqual) + " does not handle value: " + source.GetType().Name)
        };

    private static bool IntegerMatchesWindow(BigInteger integer, int start, ReadOnlySpan<byte> key, bool whole)
    {
        var magnitude = BigInteger.Abs(integer);
        var byteCount = magnitude.GetByteCount(isUnsigned: true);

        if (!Fits(byteCount + 1, start, key.Length, whole))
            return false;

        if (key.IsEmpty)
            return true;

        if (start == 0)
        {
            if (key[0] != (integer.Sign < 0 ? 2 : 4))
                return false;

            key = key[1..];

            if (key.IsEmpty)
                return true;
        }
        else
        {
            start--;
        }

        byte[]? rented = null;
        Span<byte> bytes = byteCount <= 64 ? stackalloc byte[64] : (rented = ArrayPool<byte>.Shared.Rent(byteCount));

        try
        {
            return
                magnitude.TryWriteBytes(bytes, out _, isUnsigned: true, isBigEndian: true) &&
                bytes.Slice(start, key.Length).SequenceEqual(key);
        }
        finally
        {
            if (rented is not null)
                ArrayPool<byte>.Shared.Return(rented);
        }
    }

    private static (PineValue Segment, int Offset) FindConcatSegment(ImmutableConcatBuilder builder, int offset)
    {
        while (true)
        {
            switch (builder)
            {
                case ImmutableConcatBuilder.Node node:
                    var index = 0;

                    while (node.Items[index].PredictLength() <= offset)
                        offset -= node.Items[index++].PredictLength();

                    builder = node.Items[index];
                    break;

                case ImmutableConcatBuilder.Leaf leaf:
                    foreach (var segment in leaf.Values.Span)
                    {
                        var length = BuiltinFunctionSpecialized.length_as_int(segment);

                        if (offset < length)
                            return (segment, offset);

                        offset -= length;
                    }

                    throw new InvalidOperationException("Concat segment offset is outside the value.");

                default:
                    throw new NotImplementedException(
                        nameof(FindConcatSegment) + " does not handle builder: " + builder.GetType().Name);
            }
        }
    }
}

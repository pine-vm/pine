using Pine.Core.DotNet.Builtins;
using Pine.Core.PineLanguage;
using System;
using System.Buffers;
using System.Numerics;
using System.Threading;

namespace Pine.Core.Internal;

public partial class PineValueInProcess
{
    /// <summary>Tests structural membership among list elements or single-byte blobs.</summary>
    public bool EqualAny(PineValueInProcess members) => EqualAny(members, default);

    internal bool EqualAny(PineValueInProcess members, CancellationToken cancellationToken)
    {
        while (members._evaluated is null && members.DeferredTemplateValueOrNull?.NonListView is { } view)
            members = view;

        if (members.IsBlob())
        {
            if (members.GetLength() == 0 || EvaluateIfBlob() is not { Bytes.Length: 1 } probe)
                return false;

            var bytes = members.EvaluateIfBlob()!.Bytes.Span;
            var needle = probe.Bytes.Span[0];

            if (!cancellationToken.CanBeCanceled)
                return bytes.Contains(needle);

            while (!bytes.IsEmpty)
            {
                cancellationToken.ThrowIfCancellationRequested();
                var count = Math.Min(65536, bytes.Length);

                if (bytes[..count].Contains(needle))
                    return true;

                bytes = bytes[count..];
            }

            return false;
        }

        if (members._evaluated is { } evaluated)
            return evaluated is PineValue.ListValue list && EqualAnyConcrete(list.Items.Span, cancellationToken);

        if (members.DirectListOrNull is { } items)
        {
            var count = items.Count;

            for (var index = 0; index < count; ++index)
            {
                if ((index & 1023) == 0)
                    cancellationToken.ThrowIfCancellationRequested();

                if (EqualForMembership(this, items[index]))
                    return true;
            }

            return false;
        }

        if (members.TryGetSliceListItems(out var slice))
            return EqualAnyConcrete(slice, cancellationToken);

        if (members.ConcatBuilderOrNull is { } concat && concat.IsList())
        {
            var length = concat.PredictLength();

            for (var index = 0; index < length;)
            {
                var (segment, offset) = FindConcatSegment(concat, index);
                var segmentItems = ((PineValue.ListValue)segment).Items.Span[offset..];

                if (EqualAnyConcrete(segmentItems, cancellationToken))
                    return true;

                index += segmentItems.Length;
            }
        }

        return false;
    }

    private static bool EqualForMembership(PineValueInProcess left, PineValueInProcess right) =>
        left._evaluated is { } leftValue
        ?
        right.MatchesConstantWindow(0, leftValue, whole: true)
        :
        right._evaluated is { } rightValue
        ?
        left.MatchesConstantWindow(0, rightValue, whole: true)
        :
        AreEqual(left, right);

    private bool TryGetSliceListItems(out ReadOnlySpan<PineValue> items)
    {
        var found = TryGetSliceListMemory(out var memory);
        items = memory.Span;
        return found;
    }

    private bool TryGetSliceListMemory(out ReadOnlyMemory<PineValue> items)
    {
        if (SliceBuilderOrNull is { } slice && (slice.FinalValue ?? slice.Original) is PineValue.ListValue list)
        {
            var length = slice.GetLength();
            var start = slice.FinalValue is null ? slice.SkipCount : 0;
            items = length is 0 ? default : list.Items.Slice(start, length);
            return true;
        }

        items = default;
        return false;
    }

    /// <summary>Compares this value to constant keys without materializing the probe.</summary>
    public bool EqualAnyConst(PineValue.ListValue members) =>
        EqualAnyConcrete(members.Items.Span);

    private bool EqualAnyConcrete(ReadOnlySpan<PineValue> members, CancellationToken cancellationToken = default)
    {
        if (!cancellationToken.CanBeCanceled && _evaluated is { } evaluated)
            return members.Contains(evaluated);

        for (var index = 0; index < members.Length; ++index)
        {
            if ((index & 1023) == 0)
                cancellationToken.ThrowIfCancellationRequested();

            if (MatchesConstantWindow(0, members[index], whole: true))
                return true;
        }

        return false;
    }

    /// <summary>Tests a window of each key's length without constructing any slices.</summary>
    public bool SliceSkipVarEqualAnyConst(BigInteger? skipCount, BigInteger multiplier, PineValue.ListValue members)
    {
        if (skipCount is not { } count)
            return false;

        var start = 0;

        if (count.Sign != 0 && count.Sign == multiplier.Sign)
        {
            if (count < -int.MaxValue || int.MaxValue < count || multiplier < -int.MaxValue ||
                int.MaxValue < multiplier)
            {
                return false;
            }

            var scaled = (long)(int)count * (int)multiplier;

            if (scaled > int.MaxValue)
                return false;

            start = (int)scaled;
        }

        return MatchesAnyWindow(start, members);
    }

    private bool MatchesAnyWindow(int start, PineValue.ListValue members)
    {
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

            if (length is 0)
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

        if (start is 0)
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
        var bytes = byteCount <= 64 ? stackalloc byte[64] : (rented = ArrayPool<byte>.Shared.Rent(byteCount));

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

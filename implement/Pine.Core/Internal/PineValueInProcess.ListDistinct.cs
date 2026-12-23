using Pine.Core.PineLanguage;
using System;
using System.Buffers;
using System.Collections.Generic;
using System.Numerics;

namespace Pine.Core.Internal;

public partial class PineValueInProcess
{
    private const int DistinctLinearScanLimit = 8;

    private const int DistinctStackBufferLimit = 128;

    /// <summary>Keeps the first occurrence of each item by structural Pine equality.</summary>
    public static PineValueInProcess ListDistinctEqual(PineValueInProcess input)
    {
        if (input._evaluated is { } evaluated)
            return evaluated is PineValue.ListValue list ? Distinct(input, new(list.Items.Span, null)) : EmptyList;

        if (input.DirectListOrNull is { } deferred)
            return Distinct(input, new(default, deferred));

        if (input.TryGetSliceListItems(out var slice))
            return Distinct(input, new(slice, null));

        return input.EvaluateIfList() is { } fallback ? Distinct(input, new(fallback.Items.Span, null)) : EmptyList;
    }

    private static PineValueInProcess Distinct(PineValueInProcess input, DistinctItems items)
    {
        var count = items.Count;

        if (count <= 1)
            return input;

        if (count <= DistinctLinearScanLimit)
        {
            Span<int> kept = stackalloc int[count];
            var keptCount = 0;

            for (var index = 0; index < count; ++index)
            {
                var previous = keptCount - 1;

                while (previous >= 0 && !items.Equal(index, kept[previous]))
                    --previous;

                if (previous < 0)
                    kept[keptCount++] = index;
            }

            return keptCount == count ? input : items.Build(kept[..keptCount]);
        }

        return DistinctUsingHashTable(input, items, count);
    }

    private static PineValueInProcess DistinctUsingHashTable(
        PineValueInProcess input,
        DistinctItems items,
        int count)
    {
        // Buckets reference source items (index plus one leaves zero as the empty bucket).
        var bucketCount = checked((int)BitOperations.RoundUpToPowerOf2((uint)count) * 2);
        var scratchLength = checked(bucketCount + count);
        int[]? rented = null;

        Span<int> scratch =
            count <= DistinctStackBufferLimit
            ?
            stackalloc int[scratchLength]
            :
            (rented = ArrayPool<int>.Shared.Rent(scratchLength)).AsSpan(0, scratchLength);

        try
        {
            var buckets = scratch[..bucketCount];
            var kept = scratch[bucketCount..];
            var mask = bucketCount - 1;
            var keptCount = 0;
            buckets.Clear();

            for (var index = 0; index < count; ++index)
            {
                var bucket = items.Hash(index) & mask;
                var entry = buckets[bucket];

                while (entry != 0 && !items.Equal(index, entry - 1))
                {
                    bucket = (bucket + 1) & mask;
                    entry = buckets[bucket];
                }

                if (entry is 0)
                {
                    buckets[bucket] = index + 1;
                    kept[keptCount++] = index;
                }
            }

            return keptCount == count ? input : items.Build(kept[..keptCount]);
        }
        finally
        {
            if (rented is not null)
                ArrayPool<int>.Shared.Return(rented);
        }
    }

    private readonly ref struct DistinctItems(ReadOnlySpan<PineValue> concrete, IReadOnlyList<PineValueInProcess>? deferred)
    {
        private readonly ReadOnlySpan<PineValue> _concrete = concrete;

        private readonly IReadOnlyList<PineValueInProcess>? _deferred = deferred;

        public int Count => _deferred?.Count ?? _concrete.Length;

        public int Hash(int index) =>
            _deferred is null ? _concrete[index].GetHashCode() : _deferred[index].DistinctItemHash();

        public bool Equal(int left, int right) =>
            _deferred is null
            ?
            _concrete[left].Equals(_concrete[right])
            :
            EqualForMembership(_deferred[left], _deferred[right]);

        public PineValueInProcess Build(ReadOnlySpan<int> kept)
        {
            if (_deferred is null)
            {
                var values = new PineValue[kept.Length];

                for (var index = 0; index < values.Length; ++index)
                    values[index] = _concrete[kept[index]];

                return Create(PineValue.List(values));
            }

            if (kept.Length is 1)
                return CreateList1(_deferred[kept[0]]);

            if (kept.Length is 2)
                return CreateList2(_deferred[kept[0]], _deferred[kept[1]]);

            var items = new PineValueInProcess[kept.Length];

            for (var index = 0; index < items.Length; ++index)
                items[index] = _deferred[kept[index]];

            return CreateList(items);
        }
    }

    private int DistinctItemHash()
    {
        if (_evaluated is { } evaluated)
            return evaluated.GetHashCode();

        if (DirectListOrNull is { } list)
        {
            // Match the concrete list hash so deferred and concrete representations can share buckets.
            var hash = new HashCode();

            for (var index = 0; index < list.Count; ++index)
                hash.Add(list[index].DistinctItemHash());

            return hash.ToHashCode();
        }

        if (IntegerOrNull is { } integer)
        {
            var magnitude = BigInteger.Abs(integer);
            Span<byte> bytes = stackalloc byte[64];

            if (magnitude.TryWriteBytes(bytes[1..], out var written, isUnsigned: true, isBigEndian: true))
            {
                bytes[0] = integer.Sign < 0 ? (byte)2 : (byte)4;
                var hash = new HashCode();
                hash.AddBytes(bytes[..(written + 1)]);
                return hash.ToHashCode();
            }
        }

        return InvocationArgumentHash();
    }
}

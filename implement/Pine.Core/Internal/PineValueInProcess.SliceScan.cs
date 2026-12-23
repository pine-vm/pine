using Pine.Core.PineLanguage;
using System;
using System.Buffers.Binary;

namespace Pine.Core.Internal;

public partial class PineValueInProcess
{
    internal sealed class SliceScanPlan
    {
        private readonly int _packedWidth;

        private readonly ulong _low;

        private readonly ulong _high;

        internal PineValue.ListValue Keys { get; }

        internal SliceScanPlan(PineValue.ListValue keys)
        {
            Keys = keys;
            var width = 0;
            ulong low = 0, high = 0;

            foreach (var key in keys.Items.Span)
            {
                if (key is not PineValue.BlobValue blob || blob.Bytes.Length is not (1 or 4))
                    return;

                if (width is not 0 && width != blob.Bytes.Length)
                    return;

                width = blob.Bytes.Length;
                var value = width is 1 ? blob.Bytes.Span[0] : BinaryPrimitives.ReadUInt32BigEndian(blob.Bytes.Span);

                if (value >= 128)
                    return;

                if (value < 64)
                    low |= 1ul << (int)value;

                else
                    high |= 1ul << (int)(value - 64);
            }

            _packedWidth = width;
            _low = low;
            _high = high;
        }

        internal long Scan(
            PineValueInProcess source,
            int start,
            int step,
            bool whileMatching,
            int maxAdvances,
            out int advances)
        {
            while (source._evaluated is null && source.DeferredTemplateValueOrNull?.NonListView is { } view)
                source = view;

            if (source._evaluated is PineValue.BlobValue blob)
                return ScanBlob(blob.Bytes.Span, start, step, whileMatching, maxAdvances, out advances);

            if (source.SliceBuilderOrNull is { } slice &&
                (slice.FinalValue ?? slice.Original) is PineValue.BlobValue slicedBlob)
            {
                var count = slice.GetLength();
                var offset = slice.FinalValue is null ? slice.SkipCount : 0;
                var bytes = count is 0 ? default : slicedBlob.Bytes.Span.Slice(offset, count);
                return ScanBlob(bytes, start, step, whileMatching, maxAdvances, out advances);
            }

            var length = source.GetLength();
            long cursor = start;
            advances = 0;

            while (cursor < length && advances < maxAdvances &&
                source.MatchesAnyWindow((int)cursor, Keys) == whileMatching)
            {
                cursor += step;
                ++advances;
            }

            return cursor;
        }

        internal long ScanBlob(
            ReadOnlySpan<byte> source,
            int start,
            int step,
            bool whileMatching,
            int maxAdvances,
            out int advances)
        {
            long cursor = start;
            advances = 0;

            while (cursor < source.Length && advances < maxAdvances &&
                MatchesBlob(source[(int)cursor..]) == whileMatching)
            {
                cursor += step;
                ++advances;
            }

            return cursor;
        }

        private bool MatchesBlob(ReadOnlySpan<byte> remaining)
        {
            if (_packedWidth is not 0)
            {
                if (remaining.Length < _packedWidth)
                    return false;

                var value = _packedWidth is 1 ? remaining[0] : BinaryPrimitives.ReadUInt32BigEndian(remaining);

                return
                    value < 128 &&
                    (((value < 64 ? _low : _high) >> (int)(value & 63)) & 1) is not 0;
            }

            foreach (var key in Keys.Items.Span)
            {
                if (key is PineValue.BlobValue blob && remaining.StartsWith(blob.Bytes.Span))
                    return true;
            }

            return false;
        }
    }
}

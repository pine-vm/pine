using Pine.Core.DotNet.Builtins;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;

namespace Pine.Core.Internal;

public partial class PineValueInProcess
{
    internal readonly struct ListTraversalSource
    {
        private readonly ReadOnlyMemory<PineValue> _items;

        private readonly ImmutableConcatBuilder? _concat;

        internal IReadOnlyList<PineValueInProcess>? DeferredItems { get; }

        internal int Count { get; }

        internal ListTraversalSource(PineValueInProcess source)
        {
            while (source._evaluated is null && source.DeferredTemplateValueOrNull?.NonListView is { } view)
                source = view;

            if (source._evaluated is { } evaluated)
            {
                if (evaluated is PineValue.ListValue list)
                {
                    _items = list.Items;
                    Count = _items.Length;
                }
            }
            else if (source.DirectListOrNull is { } deferred)
            {
                DeferredItems = deferred;
                Count = deferred.Count;
            }
            else if (source.TryGetSliceListMemory(out var items))
            {
                _items = items;
                Count = items.Length;
            }
            else if (source.ConcatBuilderOrNull is { } concat && concat.IsList())
            {
                _concat = concat;
                Count = concat.PredictLength();
            }
        }

        internal ReadOnlyMemory<PineValue> Segment(int index, out int offset)
        {
            if (_concat is null)
            {
                offset = index;
                return _items;
            }

            var (segment, skip) = FindConcatSegment(_concat, index);
            offset = skip;
            return ((PineValue.ListValue)segment).Items;
        }
    }

    internal struct ListCursor
    {
        private ListTraversalSource _source;

        private ReadOnlyMemory<PineValue> _segment;

        private int _segmentStart;

        private int _nextIndex;

        private readonly int _step;

        internal ListCursor(PineValueInProcess source, bool reverse)
        {
            _source = new ListTraversalSource(source);
            _step = reverse ? -1 : 1;
            _nextIndex = reverse ? _source.Count - 1 : 0;
        }

        internal readonly int CurrentIndex
        {
            get
            {
                var index = _nextIndex - _step;

                if ((uint)index >= (uint)_source.Count)
                    throw new InvalidOperationException("List_Cursor_Index requires a current item.");

                return index;
            }
        }

        internal PineValueInProcess? Next(int projection = -1)
        {
            if (_step is 0)
                throw new InvalidOperationException("List_Cursor_Next used before List_Cursor_Init.");

            var index = _nextIndex;

            if ((uint)index >= (uint)_source.Count)
            {
                _source = default;
                _segment = default;
                return null;
            }

            _nextIndex += _step;

            if (_source.DeferredItems is { } items)
            {
                var item = items[index];
                return projection >= 0 ? Project(item, projection) : item;
            }

            var offset = index - _segmentStart;

            if ((uint)offset >= (uint)_segment.Length)
            {
                _segment = _source.Segment(index, out offset);
                _segmentStart = index - offset;
            }

            var concrete = _segment.Span[offset];
            return Create(projection >= 0 ? Project(concrete, projection) : concrete);
        }
    }

    private static PineValue Project(PineValue item, int index) =>
        item switch
        {
            PineValue.ListValue list =>
            index < list.Items.Length ? list.Items.Span[index] : PineValue.EmptyList,

            PineValue.BlobValue blob =>
            index < blob.Bytes.Length ? PineValue.BlobSingleByte(blob.Bytes.Span[index]) : PineValue.EmptyBlob,

            _ =>
            throw new NotImplementedException(nameof(Project) + " does not handle value: " + item.GetType().Name)
        };

    private static PineValueInProcess Project(PineValueInProcess item, int index)
    {
        if (item.SliceBuilderOrNull is { } slice && slice.GetLength() <= index)
            return slice.IsList() ? EmptyList : EmptyBlob;

        return item.GetElementAt(index);
    }
}

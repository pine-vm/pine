using Pine.Core.PineLanguage;
using System;
using System.Collections;
using System.Collections.Generic;
using System.Threading;

using Value = Pine.Core.Internal.PineValueInProcess;

namespace Pine.Core.Runtime;

internal partial struct ConstructorInterpreter
{
    // Only a bounded, proved list result can escape. The list interface gives
    // head, slices and projections access to individual fields. A subsequent
    // Eval can instead reuse the source and arguments without reading any field.
    internal sealed class DeferredList : IReadOnlyList<Value>
    {
        private readonly View _view;

        private readonly Value[] _arguments;

        private Value?[]? _items;

        internal PineValue.ListValue Program { get; }

        internal ReadOnlySpan<Value> Arguments => _arguments;

        public int Count => _view.Fields.Length;

        internal DeferredList(PineValue.ListValue program, ReadOnlySpan<Value> arguments, View view, int usedSlots)
        {
            Program = program;
            _view = view;
            _arguments = new Value[arguments.Length];

            // Preserve slot numbering without retaining unused environments.
            for (var i = 0; i < arguments.Length; ++i)
                _arguments[i] = (usedSlots & (1 << i)) != 0 ? arguments[i] : Value.EmptyList;
        }

        public Value this[int index]
        {
            get
            {
                if ((uint)index >= (uint)Count)
                    throw new ArgumentOutOfRangeException(nameof(index));

                var items = _items ?? LazyInitializer.EnsureInitialized(ref _items, () => new Value?[Count]);

                if (Volatile.Read(ref items[index]) is { } hit)
                    return hit;

                var interpreter = new ConstructorInterpreter();
                var field = interpreter.Item(_view, index, DepthLimit - 1);

                var result =
                    interpreter.Resolve(field, _arguments, DepthLimit - 1)
                    ?? throw new InvalidOperationException("Deferred field exceeded its original work bound.");

                return Interlocked.CompareExchange(ref items[index], result, null) ?? result;
            }
        }

        public IEnumerator<Value> GetEnumerator()
        {
            for (var i = 0; i < Count; ++i)
                yield return this[i];
        }

        IEnumerator IEnumerable.GetEnumerator() => GetEnumerator();
    }
}

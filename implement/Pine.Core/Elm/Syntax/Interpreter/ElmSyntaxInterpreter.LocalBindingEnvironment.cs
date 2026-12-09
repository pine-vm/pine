using Pine.Core.Internal;
using System.Collections;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

namespace Pine.Core.Elm.Syntax.Interpreter;

public partial class ElmSyntaxInterpreter
{
    /// <summary>
    /// Linked local-binding environment used by the interpreter runtime. Each layer carries only
    /// the bindings introduced at one scope boundary and points at its parent for older bindings.
    /// Lookup therefore avoids copying all parent bindings when entering <c>let</c>, <c>case</c>,
    /// or function-call scopes. Parameter layers share a prepared name layout and own only
    /// their values; mutable <c>let</c> layers retain their dictionary storage.
    /// </summary>
    internal sealed class LocalBindingEnvironment : IReadOnlyDictionary<string, PineValueInProcess>
    {
        private readonly LocalBindingEnvironment? _parent;

        private readonly PreparedParameterBindingLayout? _bindingLayout;

        // When _bindingLayout is null: holds IReadOnlyDictionary<string, PineValueInProcess>.
        // When _bindingLayout.BindingCount is 1 or 2: holds slot 0 (PineValueInProcess) directly.
        // When _bindingLayout.BindingCount >= 3: holds PineValueInProcess[].
        private readonly object? _slot0;

        // When _bindingLayout.BindingCount is 2: holds slot 1 directly.
        private readonly PineValueInProcess? _slot1;

        private readonly bool _localBindingsMayMutate;

        public static LocalBindingEnvironment Empty { get; } =
            new(
                parent: null,
                localBindings: ImmutableDictionary<string, PineValueInProcess>.Empty,
                localBindingsMayMutate: false);

        private LocalBindingEnvironment(
            LocalBindingEnvironment? parent,
            IReadOnlyDictionary<string, PineValueInProcess> localBindings,
            bool localBindingsMayMutate)
        {
            _parent = parent;
            _slot0 = localBindings;
            _localBindingsMayMutate = localBindingsMayMutate;
        }

        private LocalBindingEnvironment(
            LocalBindingEnvironment parent,
            PreparedParameterBindingLayout bindingLayout,
            PineValueInProcess[] bindingValues)
        {
            _parent = parent;
            _bindingLayout = bindingLayout;
            _slot0 = bindingValues;
        }

        private LocalBindingEnvironment(
            LocalBindingEnvironment parent,
            PreparedParameterBindingLayout bindingLayout,
            PineValueInProcess value0)
        {
            _parent = parent;
            _bindingLayout = bindingLayout;
            _slot0 = value0;
        }

        private LocalBindingEnvironment(
            LocalBindingEnvironment parent,
            PreparedParameterBindingLayout bindingLayout,
            PineValueInProcess value0,
            PineValueInProcess value1)
        {
            _parent = parent;
            _bindingLayout = bindingLayout;
            _slot0 = value0;
            _slot1 = value1;
        }

        public IEnumerable<string> Keys =>
            this.Select(static binding => binding.Key);

        public IEnumerable<PineValueInProcess> Values =>
            this.Select(static binding => binding.Value);

        public int Count =>
            _parent is null
            ?
            LocalBindingCount
            :
            CountVisibleBindings();

        public PineValueInProcess this[string key] =>
            TryGetValue(key, out var value)
            ?
            value
            :
            throw new KeyNotFoundException("The given key '" + key + "' was not present in the environment.");

        public static LocalBindingEnvironment FromBindings(
            IReadOnlyDictionary<string, PineValueInProcess>? bindings)
        {
            if (bindings is null || bindings.Count is 0)
                return Empty;

            if (bindings is LocalBindingEnvironment environment)
                return environment;

            return
                new LocalBindingEnvironment(
                    parent: Empty,
                    localBindings: SnapshotLayer(bindings),
                    localBindingsMayMutate: false);
        }

        internal LocalBindingEnvironment CreateChild(
            IReadOnlyDictionary<string, PineValueInProcess> bindings)
        {
            if (bindings.Count is 0)
                return this;

            return
                new LocalBindingEnvironment(
                    parent: this,
                    localBindings: bindings,
                    localBindingsMayMutate: false);
        }

        internal LocalBindingEnvironment CreateChild1(
            PreparedParameterBindingLayout bindingLayout,
            PineValueInProcess value0) =>
            new(this, bindingLayout, value0);

        internal LocalBindingEnvironment CreateChild2(
            PreparedParameterBindingLayout bindingLayout,
            PineValueInProcess value0,
            PineValueInProcess value1) =>
            new(this, bindingLayout, value0, value1);

        internal LocalBindingEnvironment CreateChild(
            PreparedParameterBindingLayout bindingLayout,
            PineValueInProcess[] bindingValues) =>
            bindingLayout.BindingCount switch
            {
                0 => this,
                1 => new LocalBindingEnvironment(this, bindingLayout, bindingValues[0]),
                2 => new LocalBindingEnvironment(this, bindingLayout, bindingValues[0], bindingValues[1]),

                _ =>
                new LocalBindingEnvironment(this, bindingLayout, bindingValues)
            };

        public LocalBindingEnvironment CreateMutableChild(
            Dictionary<string, PineValueInProcess> bindings) =>
            new(
                parent: this,
                localBindings: bindings,
                localBindingsMayMutate: true);

        public LocalBindingEnvironment Snapshot()
        {
            if (ReferenceEquals(this, Empty))
                return this;

            var snapshottedParent =
                _parent?.Snapshot()
                ??
                Empty;

            if (!_localBindingsMayMutate && ReferenceEquals(snapshottedParent, _parent))
                return this;

            if (_bindingLayout is { } layout)
            {
                return
                    layout.BindingCount switch
                    {
                        1 => new LocalBindingEnvironment(snapshottedParent, layout, (PineValueInProcess)_slot0!),

                        2 =>
                        new LocalBindingEnvironment(snapshottedParent, layout, (PineValueInProcess)_slot0!, _slot1!),

                        _ =>
                        new LocalBindingEnvironment(snapshottedParent, layout, (PineValueInProcess[])_slot0!)
                    };
            }

            var localBindings = (IReadOnlyDictionary<string, PineValueInProcess>)_slot0!;

            return
                new LocalBindingEnvironment(
                    parent: snapshottedParent,
                    localBindings:
                    _localBindingsMayMutate
                    ?
                    SnapshotLayer(localBindings)
                    :
                    localBindings,
                    localBindingsMayMutate: false);
        }

        public bool ContainsKey(string key) =>
            TryGetValue(key, out _);

        public bool TryGetValue(string key, out PineValueInProcess value)
        {
            for (var current = this; current is not null; current = current._parent)
            {
                if (current._bindingLayout is { } layout)
                {
                    var count = layout.BindingCount;

                    if (count is 1)
                    {
                        if (string.Equals(key, layout.Name0, System.StringComparison.Ordinal))
                        {
                            value = (PineValueInProcess)current._slot0!;
                            return true;
                        }
                    }
                    else if (count is 2)
                    {
                        if (string.Equals(key, layout.Name0, System.StringComparison.Ordinal))
                        {
                            value = (PineValueInProcess)current._slot0!;
                            return true;
                        }

                        if (string.Equals(key, layout.Name1, System.StringComparison.Ordinal))
                        {
                            value = current._slot1!;
                            return true;
                        }
                    }
                    else if (layout.TryGetSlot(key, out var slot))
                    {
                        value = ((PineValueInProcess[])current._slot0!)[slot];
                        return true;
                    }
                }
                else if (((IReadOnlyDictionary<string, PineValueInProcess>)current._slot0!).TryGetValue(
                    key,
                    out var localValue))
                {
                    value = localValue;
                    return true;
                }
            }

            value = default!;
            return false;
        }

        public IEnumerator<KeyValuePair<string, PineValueInProcess>> GetEnumerator()
        {
            if (_parent is null)
                return EnumerateLocalBindings().GetEnumerator();

            return EnumerateVisibleBindings().GetEnumerator();
        }

        IEnumerator IEnumerable.GetEnumerator() =>
            GetEnumerator();

        private int LocalBindingCount =>
            _bindingLayout?.BindingCount ?? ((IReadOnlyDictionary<string, PineValueInProcess>)_slot0!).Count;

        private IEnumerable<KeyValuePair<string, PineValueInProcess>> EnumerateLocalBindings()
        {
            if (_bindingLayout is { } layout)
            {
                var count = layout.BindingCount;

                if (count is 1)
                {
                    yield return new KeyValuePair<string, PineValueInProcess>(layout.Name0!, (PineValueInProcess)_slot0!);
                }
                else if (count is 2)
                {
                    yield return new KeyValuePair<string, PineValueInProcess>(layout.Name0!, (PineValueInProcess)_slot0!);
                    yield return new KeyValuePair<string, PineValueInProcess>(layout.Name1!, _slot1!);
                }
                else
                {
                    var values = (PineValueInProcess[])_slot0!;

                    for (var slot = 0; slot < count; ++slot)
                        yield return new KeyValuePair<string, PineValueInProcess>(layout.NameAt(slot), values[slot]);
                }
            }
            else
            {
                foreach (var binding in (IReadOnlyDictionary<string, PineValueInProcess>)_slot0!)
                    yield return binding;
            }
        }

        private int CountVisibleBindings()
        {
            var seen = new HashSet<string>(System.StringComparer.Ordinal);
            var count = 0;

            foreach (var layer in EnumerateLayersNewestFirst())
            {
                foreach (var binding in layer.EnumerateLocalBindings())
                {
                    if (seen.Add(binding.Key))
                        ++count;
                }
            }

            return count;
        }

        private IEnumerable<KeyValuePair<string, PineValueInProcess>> EnumerateVisibleBindings()
        {
            var seen = new HashSet<string>(System.StringComparer.Ordinal);

            foreach (var layer in EnumerateLayersNewestFirst())
            {
                foreach (var binding in layer.EnumerateLocalBindings())
                {
                    if (seen.Add(binding.Key))
                        yield return binding;
                }
            }
        }

        private IEnumerable<LocalBindingEnvironment> EnumerateLayersNewestFirst()
        {
            for (var current = this; current is not null; current = current._parent)
            {
                yield return current;
            }
        }

        private static IReadOnlyDictionary<string, PineValueInProcess> SnapshotLayer(
            IReadOnlyDictionary<string, PineValueInProcess> bindings)
        {
            if (bindings.Count is 0)
                return ImmutableDictionary<string, PineValueInProcess>.Empty;

            if (bindings is ImmutableDictionary<string, PineValueInProcess> immutableBindings)
                return immutableBindings;

            return bindings.ToImmutableDictionary();
        }
    }
}

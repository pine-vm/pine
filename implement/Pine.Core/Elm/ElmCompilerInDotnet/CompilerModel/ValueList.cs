using System;
using System.Collections;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Runtime.CompilerServices;
using System.Runtime.InteropServices;
using System.Text.Json.Serialization;

namespace Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel;

/// <summary>An immutable sequence with element-wise equality, suitable for compiler inputs and identities.</summary>
[CollectionBuilder(typeof(ValueList), nameof(ValueList.Create))]
[JsonConverter(typeof(ValueListJsonConverterFactory))]
public sealed class ValueList<T> : IReadOnlyList<T>, IEquatable<ValueList<T>>
{
    private readonly ImmutableArray<T> _items;

    private readonly int _hashCode;

    /// <summary>Copies a sequence into an immutable value.</summary>
    public ValueList(IEnumerable<T> items)
        : this(CopyToImmutableArray(items))
    {
    }

    internal ValueList(ImmutableArray<T> items)
    {
        _items = items.IsDefault ? [] : items;
        var hash = new HashCode();

        for (var index = 0; index < _items.Length; index++)
        {
            var item = _items[index];

            if (item is null)
                throw new ArgumentException("Compiler sequences cannot contain null elements.", nameof(items));

            hash.Add(item);
        }

        _hashCode = hash.ToHashCode();
    }

    private static ImmutableArray<T> CopyToImmutableArray(IEnumerable<T> items)
    {
        ArgumentNullException.ThrowIfNull(items);

        if (items is ValueList<T> existing)
            return existing._items;

        if (items is ImmutableArray<T> immutable)
            return immutable.IsDefault ? [] : immutable;

        return [.. items];
    }

    internal ImmutableArray<T> Items => _items;

    internal static ValueList<T> FromOwnedArray(T[] items) =>
        new(ImmutableCollectionsMarshal.AsImmutableArray(items));

    /// <inheritdoc/>
    public int Count => _items.Length;

    /// <inheritdoc/>
    public T this[int index] => _items[index];

    /// <inheritdoc/>
    public bool Equals(ValueList<T>? other) =>
        ReferenceEquals(this, other) ||
        other is not null && _hashCode == other._hashCode && _items.SequenceEqual(other._items);

    /// <inheritdoc/>
    public override bool Equals(object? obj) => obj is ValueList<T> other && Equals(other);

    /// <inheritdoc/>
    public override int GetHashCode() => _hashCode;

    /// <summary>Returns a non-allocating struct enumerator over the immutable elements.</summary>
    public ImmutableArray<T>.Enumerator GetEnumerator() => _items.GetEnumerator();

    IEnumerator<T> IEnumerable<T>.GetEnumerator() => ((IEnumerable<T>)_items).GetEnumerator();

    IEnumerator IEnumerable.GetEnumerator() => ((IEnumerable)_items).GetEnumerator();
}

/// <summary>Collection-expression support for immutable compiler sequences.</summary>
public static class ValueList
{
    /// <summary>Copies collection-expression elements.</summary>
    public static ValueList<T> Create<T>(ReadOnlySpan<T> items) =>
        items.IsEmpty ? new([]) : ValueList<T>.FromOwnedArray(items.ToArray());
}

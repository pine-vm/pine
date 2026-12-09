using System;
using System.Collections.Generic;
using System.Threading;

namespace Pine.Core.CodeAnalysis;

/// <summary>
/// Represents the fully qualified name of a declaration consisting of a (possibly empty) sequence
/// of namespace identifiers and the simple declaration name.
/// </summary>
public record DeclQualifiedName
    : IComparable<DeclQualifiedName>, IEquatable<DeclQualifiedName>
{
    // Bounded, lock-free 2-way set-associative reuse pools (same memory-vs-allocation trade-off as
    // PineValue's reused blob tables, capped at fixed array sizes so long-running processes never leak).
    private const int ReusedNameSetCount = 8_192;

    private const int ReusedNameSetMask = ReusedNameSetCount - 1;

    private static readonly DeclQualifiedName?[] s_reusedNames =
        new DeclQualifiedName?[ReusedNameSetCount * 2];

    private const int ReusedNamespaceSetCount = 1_024;

    private const int ReusedNamespaceSetMask = ReusedNamespaceSetCount - 1;

    private static readonly string[]?[] s_reusedNamespaces =
        new string[]?[ReusedNamespaceSetCount * 2];

    private long _cachedHashCode;

    private string? _fullName;

    /// <summary>Copies a name without carrying over a memoized hash or cached full name.</summary>
    protected DeclQualifiedName(DeclQualifiedName original)
    {
        Namespaces = original.Namespaces;
        DeclName = original.DeclName;
    }

    /// <summary>
    /// Ordered list of namespace identifiers from outermost to innermost. Can be empty for global namespace.
    /// </summary>
    public IReadOnlyList<string> Namespaces { get; init; }

    /// <summary>
    /// The simple (unqualified) name of the declaration.
    /// </summary>
    public string DeclName { get; init; }

    /// <summary>
    /// Gets the full name composed from <see cref="Namespaces"/> (if any) and <see cref="DeclName"/>, separated by dots.
    /// </summary>
    public string FullName
    {
        get
        {
            if (Volatile.Read(ref _fullName) is { } existing)
                return existing;

            var built = BuildFullName(Namespaces, DeclName);
            Volatile.Write(ref _fullName, built);
            return built;
        }
        init => _fullName = value;
    }

    private DeclQualifiedName(
        string[] namespaces,
        string declName,
        string? fullName,
        int cachedHashCode)
    {
        Namespaces = namespaces;
        DeclName = declName;
        _fullName = fullName;
        _cachedHashCode = EncodeHashCode(cachedHashCode);
    }

    private static long EncodeHashCode(int hashCode) =>
        (long)unchecked((uint)hashCode) + 1;

    private static string BuildFullName(IReadOnlyList<string> namespaces, string declName) =>
        namespaces.Count switch
        {
            0 => declName,
            1 => namespaces[0] + "." + declName,

            _ =>
            string.Join(".", namespaces) + "." + declName
        };

    private static int ComputeHashCode(IReadOnlyList<string> namespaces, string declName)
    {
        var hash = new HashCode();
        hash.Add(string.GetHashCode(declName.AsSpan()));

        for (var index = 0; index < namespaces.Count; index++)
            hash.Add(string.GetHashCode(namespaces[index].AsSpan()));

        return hash.ToHashCode();
    }

    private static int ComputeNamespacesHashCode(IReadOnlyList<string> namespaces)
    {
        var hash = new HashCode();

        for (var index = 0; index < namespaces.Count; index++)
            hash.Add(string.GetHashCode(namespaces[index].AsSpan()));

        return hash.ToHashCode();
    }

    private static bool NamespacesEqual(IReadOnlyList<string> left, IReadOnlyList<string> right)
    {
        if (ReferenceEquals(left, right))
            return true;

        var count = left.Count;

        if (count != right.Count)
            return false;

        for (var index = 0; index < count; index++)
        {
            if (!string.Equals(left[index], right[index], StringComparison.Ordinal))
                return false;
        }

        return true;
    }

    private static bool Matches(
        DeclQualifiedName candidate,
        IReadOnlyList<string> namespaces,
        string declName) =>
        string.Equals(candidate.DeclName, declName, StringComparison.Ordinal) &&
        NamespacesEqual(candidate.Namespaces, namespaces);

    private static string[] GetOrAddNamespaces(IReadOnlyList<string> namespaces, string[]? owned)
    {
        var count = namespaces.Count;

        if (count is 0)
            return [];

        var nsHash = ComputeNamespacesHashCode(namespaces);
        var baseIndex = (nsHash & ReusedNamespaceSetMask) << 1;

        var way0 = Volatile.Read(ref s_reusedNamespaces[baseIndex]);

        if (way0 is not null && NamespacesEqual(way0, namespaces))
            return way0;

        var way1 = Volatile.Read(ref s_reusedNamespaces[baseIndex + 1]);

        if (way1 is not null && NamespacesEqual(way1, namespaces))
            return way1;

        string[] created;

        if (owned is not null)
        {
            created = owned;
        }
        else
        {
            created = new string[count];

            for (var index = 0; index < count; index++)
                created[index] = namespaces[index];
        }

        Volatile.Write(ref s_reusedNamespaces[baseIndex + 1], way0);
        Volatile.Write(ref s_reusedNamespaces[baseIndex], created);
        return created;
    }

    private static DeclQualifiedName GetOrCreate(
        IReadOnlyList<string> namespaces,
        string[]? ownedNamespaces,
        string declName)
    {
        var hash = ComputeHashCode(namespaces, declName);
        var baseIndex = (hash & ReusedNameSetMask) << 1;

        var way0 = Volatile.Read(ref s_reusedNames[baseIndex]);

        if (way0 is not null && Matches(way0, namespaces, declName))
            return way0;

        var way1 = Volatile.Read(ref s_reusedNames[baseIndex + 1]);

        if (way1 is not null && Matches(way1, namespaces, declName))
            return way1;

        var internedNamespaces =
            namespaces.Count is 0
            ?
            []
            :
            GetOrAddNamespaces(namespaces, ownedNamespaces);

        var created =
            new DeclQualifiedName(
                internedNamespaces,
                declName,
                fullName: internedNamespaces.Length is 0 ? declName : null,
                cachedHashCode: hash);

        Volatile.Write(ref s_reusedNames[baseIndex + 1], way0);
        Volatile.Write(ref s_reusedNames[baseIndex], created);
        return created;
    }

    /// <summary>
    /// Creates a new <see cref="DeclQualifiedName"/> from the given namespace and declaration name components.
    /// </summary>
    static public DeclQualifiedName Create(
        IReadOnlyList<string> namespaces,
        string declName) =>
        GetOrCreate(namespaces, ownedNamespaces: null, declName);

    internal static DeclQualifiedName CreateOwned(
        string[] ownedNamespaces,
        string declName) =>
        GetOrCreate(ownedNamespaces, ownedNamespaces, declName);

    /// <inheritdoc/>
    public override string ToString()
    {
        return FullName;
    }

    /// <inheritdoc/>
    public virtual bool Equals(DeclQualifiedName? other)
    {
        if (other is null)
            return false;

        if (ReferenceEquals(this, other))
            return true;

        var h1 = Volatile.Read(ref _cachedHashCode);
        var h2 = Volatile.Read(ref other._cachedHashCode);

        if (h1 != 0 && h2 != 0 && h1 != h2)
            return false;

        return
            string.Equals(DeclName, other.DeclName, StringComparison.Ordinal) &&
            NamespacesEqual(Namespaces, other.Namespaces);
    }

    /// <inheritdoc/>
    public override int GetHashCode()
    {
        var encoded = Volatile.Read(ref _cachedHashCode);

        if (encoded is not 0)
            return unchecked((int)(encoded - 1));

        var value = ComputeHashCode(Namespaces, DeclName);
        Volatile.Write(ref _cachedHashCode, EncodeHashCode(value));
        return value;
    }

    /// <summary>
    /// Parses a string representation of a fully qualified declaration name.
    /// </summary>
    /// <param name="fullName">The dot separated full name (e.g. "System.Collections.Generic.List").
    /// A name without dots is interpreted as <see cref="DeclName"/> in the global namespace.</param>
    /// <returns>A <see cref="DeclQualifiedName"/> instance representing the supplied <paramref name="fullName"/>.</returns>
    /// <exception cref="ArgumentException">Thrown when <paramref name="fullName"/> is empty.</exception>
    public static DeclQualifiedName FromString(string fullName)
    {
        var lastDot = fullName.LastIndexOf('.');

        if (lastDot < 0)
            return GetOrCreate([], [], fullName);

        var span = fullName.AsSpan();
        var nsSpan = span[..lastDot];
        var declSpan = span[(lastDot + 1)..];

        var hashBuilder = new HashCode();
        hashBuilder.Add(string.GetHashCode(declSpan));

        var segmentCount = 1;
        var start = 0;

        for (var i = 0; i < nsSpan.Length; i++)
        {
            if (nsSpan[i] is '.')
            {
                hashBuilder.Add(string.GetHashCode(nsSpan[start..i]));
                start = i + 1;
                segmentCount++;
            }
        }

        hashBuilder.Add(string.GetHashCode(nsSpan[start..]));
        var hash = hashBuilder.ToHashCode();
        var baseIndex = (hash & ReusedNameSetMask) << 1;

        var way0 = Volatile.Read(ref s_reusedNames[baseIndex]);

        if (way0 is not null && MatchesFullName(way0, fullName, nsSpan, declSpan, segmentCount))
            return way0;

        var way1 = Volatile.Read(ref s_reusedNames[baseIndex + 1]);

        if (way1 is not null && MatchesFullName(way1, fullName, nsSpan, declSpan, segmentCount))
            return way1;

        var namespaces = new string[segmentCount];

        if (segmentCount is 1)
        {
            namespaces[0] = nsSpan.ToString();
        }
        else
        {
            var segIndex = 0;
            start = 0;

            for (var i = 0; i < nsSpan.Length; i++)
            {
                if (nsSpan[i] is '.')
                {
                    namespaces[segIndex++] = nsSpan[start..i].ToString();
                    start = i + 1;
                }
            }

            namespaces[segIndex] = nsSpan[start..].ToString();
        }

        var internedNamespaces = GetOrAddNamespaces(namespaces, namespaces);

        var created =
            new DeclQualifiedName(
                internedNamespaces,
                declSpan.ToString(),
                fullName,
                cachedHashCode: hash);

        Volatile.Write(ref s_reusedNames[baseIndex + 1], way0);
        Volatile.Write(ref s_reusedNames[baseIndex], created);
        return created;
    }

    private static bool MatchesFullName(
        DeclQualifiedName candidate,
        string fullName,
        ReadOnlySpan<char> nsSpan,
        ReadOnlySpan<char> declSpan,
        int segmentCount)
    {
        if (candidate.Namespaces.Count != segmentCount)
            return false;

        if (Volatile.Read(ref candidate._fullName) is { } cachedFull)
            return string.Equals(cachedFull, fullName, StringComparison.Ordinal);

        if (!declSpan.SequenceEqual(candidate.DeclName.AsSpan()))
            return false;

        var ns = candidate.Namespaces;

        if (segmentCount is 1)
        {
            if (!nsSpan.SequenceEqual(ns[0].AsSpan()))
                return false;

            Volatile.Write(ref candidate._fullName, fullName);
            return true;
        }

        var segIndex = 0;
        var start = 0;

        for (var i = 0; i < nsSpan.Length; i++)
        {
            if (nsSpan[i] is '.')
            {
                if (!nsSpan[start..i].SequenceEqual(ns[segIndex++].AsSpan()))
                    return false;

                start = i + 1;
            }
        }

        if (!nsSpan[start..].SequenceEqual(ns[segIndex].AsSpan()))
            return false;

        Volatile.Write(ref candidate._fullName, fullName);
        return true;
    }

    /// <summary>
    /// Returns a new <see cref="DeclQualifiedName"/> representing a declaration named <paramref name="containedDeclName"/> 
    /// contained within the current declaration. The new qualified name appends the current <see cref="DeclName"/> 
    /// to the <see cref="Namespaces"/> and sets <see cref="DeclName"/> to <paramref name="containedDeclName"/>.
    /// </summary>
    /// <param name="containedDeclName">The name of the contained declaration.</param>
    /// <returns>
    /// A <see cref="DeclQualifiedName"/> with namespaces extended by the current <see cref="DeclName"/>, 
    /// and <see cref="DeclName"/> set to <paramref name="containedDeclName"/>.
    /// </returns>
    public DeclQualifiedName ContainedDeclName(string containedDeclName)
    {
        var existingCount = Namespaces.Count;
        var nextNamespaces = new string[existingCount + 1];

        for (var index = 0; index < existingCount; index++)
            nextNamespaces[index] = Namespaces[index];

        nextNamespaces[existingCount] = DeclName;
        return CreateOwned(nextNamespaces, containedDeclName);
    }

    /// <inheritdoc/>
    public int CompareTo(DeclQualifiedName? other)
    {
        if (ReferenceEquals(this, other))
            return 0;

        if (other is null)
            return 1;

        var leftFull = Volatile.Read(ref _fullName);
        var rightFull = Volatile.Read(ref other._fullName);

        if (leftFull is not null && rightFull is not null)
            return string.Compare(leftFull, rightFull, StringComparison.Ordinal);

        if (Namespaces.Count is 0 && other.Namespaces.Count is 0)
            return string.Compare(DeclName, other.DeclName, StringComparison.Ordinal);

        return CompareVirtualFullName(this, other);
    }

    private static int CompareVirtualFullName(DeclQualifiedName left, DeclQualifiedName right)
    {
        var leftCursor = new FullNameCursor(left.Namespaces, left.DeclName);
        var rightCursor = new FullNameCursor(right.Namespaces, right.DeclName);

        ReadOnlySpan<char> leftSpan = default;
        ReadOnlySpan<char> rightSpan = default;

        while (true)
        {
            if (leftSpan.IsEmpty && !leftCursor.TryNext(out leftSpan))
                return rightSpan.IsEmpty && !rightCursor.TryNext(out _) ? 0 : -1;

            if (rightSpan.IsEmpty && !rightCursor.TryNext(out rightSpan))
                return 1;

            var minLen = Math.Min(leftSpan.Length, rightSpan.Length);
            var cmp = leftSpan[..minLen].SequenceCompareTo(rightSpan[..minLen]);

            if (cmp != 0)
                return cmp;

            leftSpan = leftSpan[minLen..];
            rightSpan = rightSpan[minLen..];
        }
    }

    private struct FullNameCursor(IReadOnlyList<string> namespaces, string declName)
    {
        private int _step;

        public bool TryNext(out ReadOnlySpan<char> span)
        {
            var nsCount = namespaces.Count;
            var totalSteps = nsCount * 2 + 1;

            while (_step < totalSteps)
            {
                var current = _step++;

                if (current == nsCount * 2)
                {
                    span = declName.AsSpan();
                }
                else if ((current & 1) == 0)
                {
                    span = namespaces[current >> 1].AsSpan();
                }
                else
                {
                    span = ".".AsSpan();
                }

                if (!span.IsEmpty)
                    return true;
            }

            span = default;
            return false;
        }
    }
}

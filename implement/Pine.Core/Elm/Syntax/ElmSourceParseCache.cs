using Pine.Core.Elm.Syntax.Concrete;
using Pine.Core.Functional;
using System;
using System.Buffers;
using System.Collections.Generic;
using System.Text;
using System.Text.Unicode;
using System.Threading;

namespace Pine.Core.Elm.Syntax;

/// <summary>Shares original, unrewritten Elm syntax by exact UTF-8 content within one server session.</summary>
public sealed class ElmSourceParseCache
{
    private readonly Lock _gate = new();

    private readonly Dictionary<ReadOnlyMemory<byte>, LinkedListNode<Entry>> _byContent = new(new ContentComparer());

    private readonly LinkedList<Entry> _recent = new();

    private readonly int _sourceByteBudget;

    private long _weight;

    /// <summary>Creates a cache with an eight-MiB source weight budget.</summary>
    public ElmSourceParseCache() : this(8 * 1024 * 1024)
    {
    }

    internal ElmSourceParseCache(int sourceByteBudget)
    {
        _sourceByteBudget = sourceByteBudget;
    }

    /// <summary>Gets the original parse result, including errors, for the supplied bytes.</summary>
    public Result<ParseError, File> Parse(ReadOnlyMemory<byte> utf8) => Parse(utf8, originalText: null);

    /// <summary>Looks up editor text in the same cache as UTF-8 project sources.</summary>
    public Result<ParseError, File> Parse(string text)
    {
        var byteCount = Encoding.UTF8.GetByteCount(text);

        if (Math.Max(byteCount, 4096) > _sourceByteBudget)
            return ElmSyntaxParser.ParseModuleText(text);

        var buffer = ArrayPool<byte>.Shared.Rent(byteCount);

        try
        {
            var status =
                Utf8.FromUtf16(
                    text,
                    buffer.AsSpan(0, byteCount),
                    out _,
                    out var byteCountWritten,
                    replaceInvalidSequences: false);

            return
                status switch
                {
                    OperationStatus.Done => Parse(buffer.AsMemory(0, byteCountWritten), text),

                    // Replacement encoding could alias distinct input strings with invalid UTF-16.
                    OperationStatus.InvalidData or OperationStatus.NeedMoreData =>
                    ElmSyntaxParser.ParseModuleText(text),

                    _ =>
                    throw new InvalidOperationException("Could not encode editor text for the Elm syntax cache: " + status)
                };
        }
        finally
        {
            ArrayPool<byte>.Shared.Return(buffer, clearArray: true);
        }
    }

    private Result<ParseError, File> Parse(ReadOnlyMemory<byte> utf8, string? originalText)
    {
        // Charge small files a minimum weight to bound the number of retained trees as well as input bytes.
        var weight = Math.Max(utf8.Length, 4096);

        if (weight > _sourceByteBudget)
            return ParseUncached(utf8);

        LinkedListNode<Entry> node;

        lock (_gate)
        {
            if (_byContent.TryGetValue(utf8, out var existing))
            {
                node = existing;

                if (node != _recent.First)
                {
                    _recent.Remove(node);
                    _recent.AddFirst(node);
                }

                if (node.Value.Result.IsValueCreated)
                    return node.Value.Result.Value;
            }
            else
            {
                ReadOnlyMemory<byte> owned = utf8.ToArray();

                node =
                    _recent.AddFirst(
                        new Entry(
                            owned,
                            weight,
                            new(
                                () => ElmSyntaxParser.ParseModuleText(originalText ?? Encoding.UTF8.GetString(owned.Span)))));

                _byContent.Add(owned, node);
                _weight += weight;
                Trim();
            }
        }

        try
        {
            return node.Value.Result.Value;
        }
        finally
        {
            lock (_gate)
            {
                if (!node.Value.Result.IsValueCreated && node.List is not null)
                    Remove(node);

                Trim();
            }
        }
    }

    private void Trim()
    {
        for (var node = _recent.Last; _weight > _sourceByteBudget && node is not null;)
        {
            var previous = node.Previous;

            // Keep in-flight parses visible until they finish so concurrent callers can join them.
            if (node.Value.Result.IsValueCreated)
                Remove(node);

            node = previous;
        }
    }

    private void Remove(LinkedListNode<Entry> node)
    {
        _recent.Remove(node);
        _byContent.Remove(node.Value.Bytes);
        _weight -= node.Value.Weight;
    }

    private static Result<ParseError, File> ParseUncached(ReadOnlyMemory<byte> utf8) =>
        ElmSyntaxParser.ParseModuleText(Encoding.UTF8.GetString(utf8.Span));

    private sealed record Entry(ReadOnlyMemory<byte> Bytes, int Weight, Lazy<Result<ParseError, File>> Result);

    private sealed class ContentComparer : IEqualityComparer<ReadOnlyMemory<byte>>
    {
        public bool Equals(ReadOnlyMemory<byte> x, ReadOnlyMemory<byte> y) => x.Span.SequenceEqual(y.Span);

        public int GetHashCode(ReadOnlyMemory<byte> content)
        {
            var hash = new HashCode();
            hash.AddBytes(content.Span);
            return hash.ToHashCode();
        }
    }
}

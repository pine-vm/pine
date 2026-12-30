using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using System;
using System.Buffers;
using System.Buffers.Binary;
using System.Collections.Generic;
using System.Diagnostics.CodeAnalysis;
using System.IO;
using System.Numerics;
using System.Runtime.CompilerServices;
using System.Runtime.InteropServices;
using System.Threading;

namespace Pine.Core.Encodings;

public static partial class PineTreeBinaryEncoding
{
    /// <summary>
    /// Supplies retained representations for the shared reader. Implement as a struct to avoid
    /// boxing. An external Eval specialization may consume a shallow environment directly.
    /// </summary>
    public interface IDecoding<TNode, TItem>
        where TNode : class
        where TItem : class
    {
        /// <summary>Creates a retained blob representation, possibly owning the immutable source slice.</summary>
        TNode Blob(ReadOnlyMemory<byte> bytes);

        /// <summary>Creates a retained list. Its child array is owned, never pooled.</summary>
        TNode List(TNode[] items);

        /// <summary>Resolves an ordinary external reference, or returns null when absent.</summary>
        TNode? ResolveExternal(ReadOnlyMemory<byte> reference);

        /// <summary>Evaluates fully decoded expression and environment nodes without a result-wrapper allocation.</summary>
        ValueResult<string, TNode> Evaluate(TNode expression, TNode environment);

        /// <summary>Preserves the adapter's structured evaluation rejection.</summary>
        DecodeError Rejected(long offset, TNode expression, TNode environment, string reason);

        /// <summary>Enables the restricted external-expression path instead of normal argument decoding.</summary>
        bool HasExternalEvaluation { get; }

        /// <summary>Maximum nesting of specialized reader calls; normal iterative traversal does not recurse.</summary>
        int MaximumDepth { get; }

        /// <summary>Dispatches a whitelisted expression hash and consumes its environment directly.</summary>
        TNode EvaluateExternal(ref TreeDecoder<TItem> decoder, ReadOnlyMemory<byte> reference);
    }

    /// <summary>A shared wire-format failure, with its original structured error.</summary>
    public sealed class DecodeException(DecodeError error) : Exception(error.ToString())
    {
        /// <summary>The original structured wire-format failure.</summary>
        public DecodeError Error { get; } = error;
    }

    [InlineArray(16)]
    private struct InlineEntries<T>
    {
        private T _first;
    }

    private struct PooledStack<T>
    {
        private InlineEntries<T> _inline;

        private T[]? _items;

        public int Count { get; private set; }

        [UnscopedRef]
        public ref T Peek() => ref At(Count - 1);

        [UnscopedRef]
        public ref T At(int index)
        {
            if (_items is { } items)
                return ref items[index];

            return ref _inline[index];
        }

        public void Push(T value)
        {
            if (Count == (_items?.Length ?? 16))
            {
                var next = ArrayPool<T>.Shared.Rent(checked(Count * 2));

                if (_items is { } previous)
                {
                    previous.AsSpan(0, Count).CopyTo(next);
                    ArrayPool<T>.Shared.Return(previous, clearArray: true);
                }
                else
                {
                    for (var index = 0; index < Count; ++index)
                        next[index] = _inline[index];
                }

                _inline = default;
                _items = next;
            }

            if (_items is { } array)
                array[Count++] = value;

            else
                _inline[Count++] = value;
        }

        public void Pop()
        {
            Peek() = default!;
            --Count;
        }

        public void Dispose()
        {
            if (_items is { } items)
                ArrayPool<T>.Shared.Return(items, clearArray: true);

            _items = null;
            _inline = default;
            Count = 0;
        }
    }

    /// <summary>
    /// A shared scope for one or more roots. A new definition reserves a slot in preorder.
    /// Only a completed value of the requested type may be read back from that slot.
    /// </summary>
    public ref struct TreeDecoder<TItem> where TItem : class
    {
        private readonly ReadOnlyMemory<byte> _source;

        private PooledStack<TItem?> _definitions;

        // Only old streams need the map from byte address to slot. Only constructor
        // expressions need a second view of an external reference as source bytes.
        private Dictionary<int, int>? _legacyIndices;

        private PooledStack<(int Index, int Offset)> _externalOffsets;

        private int _depth;

        private bool _disposed;

        /// <summary>Starts an independent scope. Legacy tags begin with a zero byte.</summary>
        public TreeDecoder(ReadOnlyMemory<byte> source)
        {
            _source = source;

            if (!source.IsEmpty && source.Span[0] == 0)
                _legacyIndices = [];
        }

        /// <summary>Consumed extent, permitting embedding and multiple roots.</summary>
        public int BytesRead { readonly get; private set; }

        /// <summary>Bytes still available in the enclosing input.</summary>
        public readonly int Remaining => _source.Length - BytesRead;

        /// <summary>Upper bound on the number of children that fit in the remaining bytes.</summary>
        public readonly int MaximumRemainingItems => Remaining / (_legacyIndices is null ? HeaderSize : 8);

        private readonly uint Word(string expected)
        {
            if (_disposed)
                throw new ObjectDisposedException(nameof(TreeDecoder<>));

            if (Remaining < HeaderSize)
                throw new DecodeException(new DecodeError.UnexpectedEndOfInput(BytesRead, expected));

            return BinaryPrimitives.ReadUInt32BigEndian(_source.Span[BytesRead..]);
        }

        private static int LegacyTag(int tag, int address) =>
            tag switch
            {
                1 => TagBlob,
                3 => TagList,
                4 => TagReferenceInternal,
                5 => TagReferenceExternal256,
                6 => TagEval,

                _ =>
                throw new DecodeException(new DecodeError.UnknownTag(address, tag))
            };

        /// <summary>Inspects the wire tag without advancing or reserving a slot.</summary>
        public readonly int PeekTag()
        {
            var word = Word("tag");
            return _legacyIndices is null ? (int)(word >> 24) : LegacyTag((int)word, BytesRead);
        }

        // Normalize the extended tags so all readers share length, type and index checks.
        private int Header(out long argument)
        {
            var address = BytesRead;
            var word = Word("tag");
            BytesRead += HeaderSize;

            if (_legacyIndices is not null)
            {
                var legacy = LegacyTag((int)word, address);
                argument = 0;

                if (legacy is TagList or TagBlob or TagReferenceInternal)
                {
                    argument =
                        (int)Word(
                            legacy switch
                            {
                                TagBlob => "byte count of blob",
                                TagList => "item count of list",

                                _ =>
                                "relative address of reference"
                            });

                    BytesRead += HeaderSize;

                    if (legacy is TagReferenceInternal)
                        argument += (long)address + HeaderSize;
                }

                return legacy;
            }

            var tag = (int)(word >> 24);
            argument = word & ShortMaximum;

            switch (tag)
            {
                case TagBlobLong:
                case TagListLong:
                case TagReferenceInternalLong:
                    argument = (argument << 32) | Word("extended entry argument");
                    BytesRead += HeaderSize;
                    return tag - 1;

                case TagEval:
                case TagReferenceExternal256:
                    CheckPadding(address + 1, 3);
                    break;
            }

            return tag;
        }

        private int Reserve(int address)
        {
            var index = _definitions.Count;
            _legacyIndices?.Add(address, index);
            _definitions.Push(null);
            return index;
        }

        private void Complete<TNode>(int index, TNode value) where TNode : class
        {
            if (value is not TItem item)
                throw new InvalidOperationException("Decoded node is not a reference-table item.");

            _definitions.At(index) = item;
        }

        private readonly int ReferenceIndex(int address, long target)
        {
            if (_legacyIndices is { } legacy)
            {
                if (target >= 0 && target < address && legacy.TryGetValue((int)target, out var index))
                    return index;
            }
            else if ((ulong)target < (ulong)_definitions.Count)
            {
                return (int)target;
            }

            throw new DecodeException(new DecodeError.InvalidInternalReference(address, target));
        }

        private TNode Reference<TNode>(int address, long target) where TNode : class
        {
            var index = ReferenceIndex(address, target);

            if (_definitions.At(index) is TNode value)
                return value;

            throw new DecodeException(new DecodeError.InvalidInternalReference(address, target));
        }

        private readonly int Length(int address, int tag, long length)
        {
            if (length < 0)
                throw new DecodeException(new DecodeError.NegativeLength(address, tag, (int)length));

            if (length > int.MaxValue)
                throw new DecodeException(new DecodeError.UnsupportedLength(address, tag, length));

            if (tag is TagBlob ? ((length + 3) & ~3L) > Remaining : length > MaximumRemainingItems)
            {
                throw new DecodeException(
                    new DecodeError.LengthExceedsRemainingInput(address, tag, (int)length, Remaining));
            }

            return (int)length;
        }

        /// <summary>Reads an inline environment. Its slot is reserved but never published.</summary>
        public int ReadInlineListLength()
        {
            var address = BytesRead;

            if (Header(out var length) is not TagList)
                throw Invalid("Expected an inline list");

            Reserve(address);
            return Length(address, TagList, length);
        }

        /// <summary>Reads a raw, unreferenceable blob slice without constructing a node.</summary>
        public ReadOnlyMemory<byte> ReadInlineBlob()
        {
            var address = BytesRead;
            var tag = Header(out var argument);

            if (tag is not (TagBlob or TagBlob1 or TagBlob2 or TagBlob3))
                throw Invalid("Expected an inline blob");

            Reserve(address);
            return BlobBytes(address, tag, argument);
        }

        /// <summary>Consumes an inline Eval and its constructor. The caller reads its environment.</summary>
        public ReadOnlyMemory<byte> ReadInlineExternalEval()
        {
            var address = BytesRead;

            if (Header(out _) is not TagEval)
                throw Invalid("Expected an inline Eval");

            Reserve(address);
            return ReadConstructorReference();
        }

        private readonly void CheckPadding(int start, int count)
        {
            for (var i = 0; i < count; ++i)
            {
                if (_source.Span[start + i] != 0)
                    throw new DecodeException(new DecodeError.InvalidPadding(start + i));
            }
        }

        private ReadOnlyMemory<byte> BlobBytes(int address, int tag, long argument)
        {
            if (tag is not TagBlob)
            {
                var size = tag - TagBlob1 + 1;
                CheckPadding(address + 1 + size, 3 - size);
                return _source.Slice(address + 1, size);
            }

            var length = Length(address, tag, argument);
            var result = _source.Slice(BytesRead, length);
            var padding = (-length) & 3;
            CheckPadding(BytesRead + length, padding);
            BytesRead += length + padding;
            return result;
        }

        /// <summary>Builds a profile-specific failure with the current byte offset.</summary>
        public readonly InvalidDataException Invalid(string reason) =>
            new(reason + " at offset " + BytesRead + ".");

        private ReadOnlyMemory<byte> ExternalReference(int index)
        {
            if (Remaining < ReferenceExternal256Length)
            {
                throw new DecodeException(
                    new DecodeError.UnexpectedEndOfInput(BytesRead, "reference of external reference"));
            }

            _externalOffsets.Push((index, BytesRead));
            var reference = _source.Slice(BytesRead, ReferenceExternal256Length);
            BytesRead += ReferenceExternal256Length;
            return reference;
        }

        private ReadOnlyMemory<byte> ReadConstructorReference()
        {
            var address = BytesRead;
            var tag = Header(out var target);

            if (tag is TagReferenceExternal256)
                return ExternalReference(Reserve(address));

            if (tag is TagReferenceInternal)
            {
                var index = ReferenceIndex(address, target);

                // Only external definitions need source offsets. They arrive in index order.
                var low = 0;
                var high = _externalOffsets.Count - 1;

                while (low <= high)
                {
                    var middle = low + ((high - low) >> 1);
                    var entry = _externalOffsets.At(middle);

                    if (entry.Index == index)
                        return _source.Slice(entry.Offset, ReferenceExternal256Length);

                    if (entry.Index < index)
                        low = middle + 1;

                    else
                        high = middle - 1;
                }

                throw new DecodeException(new DecodeError.InvalidInternalReference(address, target));
            }

            throw Invalid("Expected an external constructor expression or a reference to one");
        }

        private struct Pending<TNode> where TNode : class
        {
            public int _referenceIndex;

            public int _address;

            public int _tag;

            public TNode[]? _items;

            public int _next;

            public TNode? _expression;
        }

        /// <summary>
        /// Reads a node with a statically dispatched adapter. Normal lists/Evals are iterative;
        /// specialized external Evals may read their retained fields through this same cursor.
        /// </summary>
        public TNode Read<TNode, TAdapter>(TAdapter adapter)
            where TNode : class
            where TAdapter : struct, IDecoding<TNode, TItem>
        {
            // Recursive adapters can exhaust a small OS thread stack before MaximumDepth.
            if (adapter.HasExternalEvaluation && !RuntimeHelpers.TryEnsureSufficientExecutionStack())
                throw Invalid("Insufficient execution stack for specialized tree nesting");

            ++_depth;
            var pending = new PooledStack<Pending<TNode>>();

            try
            {
                if (_depth > adapter.MaximumDepth)
                    throw Invalid("Specialized tree nesting exceeds " + adapter.MaximumDepth + " levels");

                while (true)
                {
                    var address = BytesRead;
                    var tag = Header(out var argument);
                    TNode completed;

                    if (tag is TagReferenceInternal)
                        completed = Reference<TNode>(address, argument);

                    else if (tag is TagBlob or TagBlob1 or TagBlob2 or TagBlob3)
                    {
                        var index = Reserve(address);
                        completed = adapter.Blob(BlobBytes(address, tag, argument));
                        Complete(index, completed);
                    }
                    else if (tag is TagReferenceExternal256)
                    {
                        var index = Reserve(address);
                        var reference = ExternalReference(index);

                        completed =
                            adapter.ResolveExternal(reference) ??
                            throw new DecodeException(new DecodeError.ExternalReferenceNotFound(address, reference));

                        Complete(index, completed);
                    }
                    else if (tag is TagList)
                    {
                        var index = Reserve(address);
                        var length = Length(address, tag, argument);

                        if (length is not 0)
                        {
                            pending.Push(
                                new()
                                {
                                    _referenceIndex = index,
                                    _address = address,
                                    _tag = tag,
                                    _items = new TNode[length]
                                });

                            continue;
                        }

                        completed = adapter.List([]);
                        Complete(index, completed);
                    }
                    else if (tag is TagEval)
                    {
                        var index = Reserve(address);

                        if (adapter.HasExternalEvaluation)
                        {
                            var reference = ReadConstructorReference();
                            completed = adapter.EvaluateExternal(ref this, reference);
                            Complete(index, completed);
                        }
                        else
                        {
                            pending.Push(
                                new()
                                {
                                    _referenceIndex = index,
                                    _address = address,
                                    _tag = tag
                                });

                            continue;
                        }
                    }
                    else
                        throw new DecodeException(new DecodeError.UnknownTag(address, tag));

                    while (true)
                    {
                        if (pending.Count is 0)
                            return completed;

                        var parent = pending.Peek();

                        if (parent._tag is TagList)
                        {
                            parent._items![parent._next++] = completed;

                            if (parent._next < parent._items.Length)
                            {
                                pending.Peek() = parent;
                                break;
                            }

                            completed = adapter.List(parent._items);
                        }
                        else if (parent._next is 0)
                        {
                            parent._expression = completed;
                            parent._next = 1;
                            pending.Peek() = parent;
                            break;
                        }
                        else
                        {
                            var evaluated = adapter.Evaluate(parent._expression!, completed);

                            if (evaluated.IsErr)
                            {
                                throw new DecodeException(
                                    adapter.Rejected(
                                        parent._address,
                                        parent._expression!,
                                        completed,
                                        evaluated.Error));
                            }

                            completed = evaluated.Value;
                        }

                        pending.Pop();
                        Complete(parent._referenceIndex, completed);
                    }
                }
            }
            finally
            {
                pending.Dispose();
                --_depth;
            }
        }

        /// <summary>Releases scratch arrays and clears retained references. The cursor cannot be reused.</summary>
        public void Dispose()
        {
            _definitions.Dispose();
            _legacyIndices = null;
            _externalOffsets.Dispose();
            _disposed = true;
        }
    }

    private static class DictionaryPool<T> where T : notnull
    {
        private static Dictionary<T, long>? s_available;

        private static Dictionary<T, long>? s_second;

        public static Dictionary<T, long> Rent(IEqualityComparer<T>? comparer)
        {
            comparer ??= EqualityComparer<T>.Default;
            var first = Interlocked.Exchange(ref s_available, null);

            if (first is not null && ReferenceEquals(first.Comparer, comparer))
                return first;

            var second = Interlocked.Exchange(ref s_second, null);

            if (first is not null)
                Return(first);

            if (second is not null && ReferenceEquals(second.Comparer, comparer))
                return second;

            if (second is not null)
                Return(second);

            return new(comparer);
        }

        public static void Return(Dictionary<T, long> entries)
        {
            var count = entries.Count;
            entries.Clear();

            if (count <= 4096 && Interlocked.CompareExchange(ref s_available, entries, null) is not null)
                Interlocked.CompareExchange(ref s_second, entries, null);
        }
    }

    private readonly record struct ExternalReferenceKey(ulong First, ulong Second, ulong Third, ulong Fourth)
    {
        public ExternalReferenceKey(ReadOnlySpan<byte> bytes) : this(
            BinaryPrimitives.ReadUInt64BigEndian(bytes),
            BinaryPrimitives.ReadUInt64BigEndian(bytes[8..]),
            BinaryPrimitives.ReadUInt64BigEndian(bytes[16..]),
            BinaryPrimitives.ReadUInt64BigEndian(bytes[24..]))
        { }
    }

    /// <summary>
    /// Shared streaming entry writer. No node descriptors or canonical values are required.
    /// Optional bounded dictionary reuse is intended for short-lived syntax sessions.
    /// </summary>
    /// <remarks>Starts a fresh scope; optional dictionary reuse retains at most two bounded tables.</remarks>
    public struct TreeEncoder<TItem>(
        Action<ReadOnlySpan<byte>> write,
        bool reuseReferences = false,
        IEqualityComparer<TItem>? referenceComparer = null) : IDisposable where TItem : notnull
    {
        private readonly Action<ReadOnlySpan<byte>> _write = write;

        private readonly bool _reuseReferences = reuseReferences;

        private Dictionary<TItem, long>? _nodes;

        private Dictionary<TItem, long>? _blobs;

        private Dictionary<ExternalReferenceKey, long>? _externalReferences;

        private bool _disposed;

        /// <summary>Extent of bytes synchronously delivered to the destination.</summary>
        public long BytesWritten { readonly get; private set; }

        internal readonly int RegisteredNodeCount => _nodes?.Count ?? 0;

        internal readonly int RegisteredBlobCount => _blobs?.Count ?? 0;

        internal long BackreferenceCount { readonly get; private set; }

        internal readonly void EnsureActive()
        {
            if (_disposed)
                throw new ObjectDisposedException(nameof(TreeEncoder<>));
        }

        private void Bytes(ReadOnlySpan<byte> bytes)
        {
            EnsureActive();

            _write(bytes);
            BytesWritten += bytes.Length;
        }

        private const long LongMaximum = 0x00FF_FFFF_FFFF_FFFF;

        private long _definitionCount;

        private void Header(int tag, long argument = 0)
        {
            Span<byte> bytes = stackalloc byte[8];

            if ((ulong)argument <= ShortMaximum)
            {
                BinaryPrimitives.WriteUInt32BigEndian(bytes, (uint)tag << 24 | (uint)argument);
                Bytes(bytes[..HeaderSize]);
                return;
            }

            if ((ulong)argument > LongMaximum)
                throw new ArgumentOutOfRangeException(nameof(argument));

            // Extended tags immediately follow their short counterparts.
            BinaryPrimitives.WriteUInt64BigEndian(bytes, (ulong)(tag + 1) << 56 | (ulong)argument);
            Bytes(bytes);
        }

        private void Definition(int tag, long argument = 0)
        {
            Header(tag, argument);
            ++_definitionCount;
        }

        private bool Reference(ref Dictionary<TItem, long>? entries, TItem key)
        {
            EnsureActive();

            entries ??=
                _reuseReferences
                ?
                DictionaryPool<TItem>.Rent(referenceComparer)
                :
                new(referenceComparer);

            ref var index = ref CollectionsMarshal.GetValueRefOrAddDefault(entries, key, out var exists);

            if (!exists)
            {
                index = _definitionCount;
                return false;
            }

            // Prefer the earliest reference on ties. A four-byte literal beats a long reference.
            if (index > ShortMaximum &&
                key is PineValue.BlobValue { Bytes.Length: <= 3 } or PineValue.ListValue { Items.Length: 0 })
            {
                return false;
            }

            WriteReference(index);
            return true;
        }

        private void WriteReference(long index)
        {
            Header(TagReferenceInternal, index);
            ++BackreferenceCount;
        }

        /// <summary>Writes an earlier-node reference, or records the index of the next new node.</summary>
        public bool TryReference(TItem item) => Reference(ref _nodes, item);

        /// <summary>Looks up a blob in a separate dictionary sharing the same definition numbering.</summary>
        public bool TryBlobReference(TItem item) => Reference(ref _blobs, item);

        /// <summary>Writes a list header. The caller then emits exactly count children.</summary>
        public void StartList(int count) => StartList((long)count);

        /// <summary>Starts a streamed list with up to 2^56 - 1 children.</summary>
        public void StartList(long count)
        {
            ArgumentOutOfRangeException.ThrowIfNegative(count);
            Definition(TagList, count);
        }

        /// <summary>Writes an Eval with a shared external expression and an inline environment.</summary>
        public void StartExternalEval(ReadOnlySpan<byte> reference, int argumentCount)
        {
            if (reference.Length is not ReferenceExternal256Length)
                throw new ArgumentException("An external reference must contain exactly 32 bytes.", nameof(reference));

            ArgumentOutOfRangeException.ThrowIfNegative(argumentCount);
            EnsureActive();

            _externalReferences ??= _reuseReferences ? DictionaryPool<ExternalReferenceKey>.Rent(null) : [];

            Definition(TagEval);

            ref var index =
                ref CollectionsMarshal.GetValueRefOrAddDefault(
                _externalReferences, new(reference), out var exists);

            if (exists)
            {
                WriteReference(index);
            }
            else
            {
                index = _definitionCount;
                Definition(TagReferenceExternal256);
                Bytes(reference);
            }

            StartList(argumentCount);
        }

        /// <summary>Streams a blob, embedding one to three bytes in a single header word.</summary>
        public void Blob(ReadOnlySpan<byte> bytes)
        {
            if (bytes.Length is >= 1 and <= 3)
            {
                Span<byte> header = stackalloc byte[HeaderSize];
                header.Clear();
                header[0] = (byte)(TagBlob1 + bytes.Length - 1);
                bytes.CopyTo(header[1..]);
                ++_definitionCount;
                Bytes(header);
                return;
            }

            Definition(TagBlob, bytes.Length);

            if (!bytes.IsEmpty)
            {
                BlobChunk(bytes);
                EndBlob(bytes.Length);
            }
        }

        /// <summary>Starts a streamed blob. Embedded forms emit just the tag before the chunks.</summary>
        public void StartBlob(int length) => StartBlob((long)length);

        /// <summary>Starts a streamed blob containing up to 2^56 - 1 bytes.</summary>
        public void StartBlob(long length)
        {
            ArgumentOutOfRangeException.ThrowIfNegative(length);

            if (length is >= 1 and <= 3)
            {
                ++_definitionCount;
                Bytes([(byte)(TagBlob1 + length - 1)]);
            }
            else
            {
                Definition(TagBlob, length);
            }
        }

        /// <summary>Writes part of a blob payload without a header or alignment padding.</summary>
        public void BlobChunk(ReadOnlySpan<byte> bytes) => Bytes(bytes);

        /// <summary>Finishes a streamed blob with zero padding up to the next word.</summary>
        public void EndBlob(int length) => EndBlob((long)length);

        /// <summary>Writes alignment padding for a streamed blob with a 56-bit length.</summary>
        public void EndBlob(long length)
        {
            ArgumentOutOfRangeException.ThrowIfNegative(length);
            EnsureActive();

            ArgumentOutOfRangeException.ThrowIfGreaterThan(length, LongMaximum);
            var count = (int)(length is >= 1 and <= 3 ? 3 - length : (-length) & 3);

            if (count is 0)
                return;

            Span<byte> padding = stackalloc byte[3];
            padding.Clear();
            Bytes(padding[..count]);
        }

        /// <summary>Writes a signed integer without boxing or constructing a Pine blob.</summary>
        public void Integer(BigInteger value)
        {
            var magnitude = BigInteger.Abs(value);
            var length = checked(magnitude.GetByteCount(isUnsigned: true) + 1);
            byte[]? rented = null;
            Span<byte> buffer = length <= 256 ? stackalloc byte[256] : (rented = ArrayPool<byte>.Shared.Rent(length));

            try
            {
                buffer[0] = value.Sign < 0 ? (byte)2 : (byte)4;

                if (!magnitude.TryWriteBytes(buffer[1..], out var written, isUnsigned: true, isBigEndian: true))
                    throw new InvalidOperationException("Failed writing an integer.");

                Blob(buffer[..(written + 1)]);
            }
            finally
            {
                if (rented is not null)
                    ArrayPool<byte>.Shared.Return(rented);
            }
        }

        /// <summary>Clears reference ownership, returning eligible dictionaries to the bounded pool.</summary>
        public void Dispose()
        {
            if (_reuseReferences)
            {
                if (_nodes is { } nodes)
                    DictionaryPool<TItem>.Return(nodes);

                if (_blobs is { } blobs)
                    DictionaryPool<TItem>.Return(blobs);

                if (_externalReferences is { } externalReferences)
                    DictionaryPool<ExternalReferenceKey>.Return(externalReferences);
            }

            _nodes = null;
            _blobs = null;
            _externalReferences = null;
            _disposed = true;
        }
    }
}

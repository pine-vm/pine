using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Frozen;
using System.Collections.Generic;

namespace Pine.Core.Encodings;

/// <summary>Deterministic binary Pine trees, also usable through retained-model adapters.</summary>
public static partial class PineTreeBinaryEncoding
{
    /// <summary>Every entry begins with a one-byte tag in a four-byte word.</summary>
    public const int TagSize = 1;

    /// <summary>Size of a short header, including its 24-bit argument.</summary>
    public const int HeaderSize = 4;

    internal const int ShortMaximum = 0xFF_FFFF;

    /// <summary>Blob with a 24-bit byte length.</summary>
    public const int TagBlob = 1;

    /// <summary>Blob with a 56-bit byte length.</summary>
    public const int TagBlobLong = 2;

    /// <summary>List with a 24-bit child count.</summary>
    public const int TagList = 3;

    /// <summary>List with a 56-bit child count.</summary>
    public const int TagListLong = 4;

    /// <summary>24-bit index of a completed definition.</summary>
    public const int TagReferenceInternal = 5;

    /// <summary>Earlier spelling of <see cref="TagReferenceInternal"/>.</summary>
    public const int TagReferenceInteral = TagReferenceInternal;

    /// <summary>56-bit index of a completed definition.</summary>
    public const int TagReferenceInternalLong = 6;

    /// <summary>External 256-bit identifier resolved by the caller.</summary>
    public const int TagReferenceExternal256 = 7;

    /// <summary>An encoded expression followed by its environment.</summary>
    public const int TagEval = 8;

    /// <summary>One payload byte and two zero bytes inside the header.</summary>
    public const int TagBlob1 = 9;

    /// <summary>Two payload bytes and one zero byte inside the header.</summary>
    public const int TagBlob2 = 10;

    /// <summary>Three payload bytes inside the header.</summary>
    public const int TagBlob3 = 11;

    /// <summary>External references contain exactly this many bytes.</summary>
    public const int ReferenceExternal256Length = 32;

    /// <summary>Encodes a Pine tree without closing the destination.</summary>
    public static void Encode(System.IO.Stream stream, PineValue composition) =>
        Encode(stream.Write, composition);

    /// <summary>Encodes a Pine tree iteratively in compact preorder.</summary>
    public static void Encode(Action<ReadOnlySpan<byte>> write, PineValue composition) =>
        EncodeWithStatistics(write, composition);

    /// <summary>Counts emitted definitions and references, not expanded descendants skipped by a reference.</summary>
    public readonly record struct EncodingStatistics(
        long EncodedBytesLength,
        int UniqueListCount,
        int UniqueBlobCount,
        long BackreferenceCount)
    {
        /// <summary>Number of structurally distinct list/blob definitions in this standalone encoding.</summary>
        public long UniqueItemCount => (long)UniqueListCount + UniqueBlobCount;
    }

    /// <summary>Encodes a standalone Pine tree and reports statistics from the actual writer.</summary>
    public static EncodingStatistics EncodeWithStatistics(System.IO.Stream stream, PineValue composition) =>
        EncodeWithStatistics(stream.Write, composition);

    /// <summary>Encodes a standalone Pine tree and reports statistics from the actual writer.</summary>
    public static EncodingStatistics EncodeWithStatistics(Action<ReadOnlySpan<byte>> write, PineValue composition)
    {
        using var encoder = new TreeEncoder<PineValue>(write);
        var pending = new Stack<PineValue>();
        pending.Push(composition);

        while (pending.TryPop(out var current))
        {
            switch (current)
            {
                case PineValue.ListValue list:
                    if (encoder.TryReference(list))
                        break;

                    encoder.StartList(list.Items.Length);

                    for (var index = list.Items.Length - 1; index >= 0; --index)
                        pending.Push(list.Items.Span[index]);

                    break;

                case PineValue.BlobValue blob:
                    if (!encoder.TryBlobReference(blob))
                        encoder.Blob(blob.Bytes.Span);

                    break;

                default:
                    throw new NotImplementedException(
                        nameof(Encode) + " does not handle Pine value variant: " + current.GetType().Name);
            }
        }

        return
            new(
                encoder.BytesWritten,
                encoder.RegisteredNodeCount,
                encoder.RegisteredBlobCount,
                encoder.BackreferenceCount);
    }

    /// <summary>
    /// Decodes one root. Each Eval invokes the callback once; internal references reuse completed
    /// results. Callbacks receive fully decoded arguments and use allocation-free ValueResult.
    /// Trailing bytes belong to the enclosing format.
    /// </summary>
    public static Result<DecodeError, PineValue> DecodeRoot(
        ReadOnlyMemory<byte> sourceBytes,
        IReadOnlyDictionary<int, FrozenSet<PineValue.BlobValue>>? blobInstancesToReuse = null,
        IReadOnlyDictionary<int, FrozenSet<PineValue.ListValue>>? listInstancesToReuse = null,
        Func<ReadOnlyMemory<byte>, PineValue?>? resolveExternalReference = null,
        Func<PineValue, PineValue, ValueResult<string, PineValue>>? evaluate = null)
    {
        using var decoder = new TreeDecoder<PineValue>(sourceBytes);

        try
        {
            return
                decoder.Read<PineValue, PineDecoding<PineValue>>(
                    new(blobInstancesToReuse, listInstancesToReuse, resolveExternalReference, evaluate));
        }
        catch (DecodeException error)
        {
            return error.Error;
        }
    }

    /// <summary>Pine factories reusable with a wider reference-table item type.</summary>
    public readonly struct PineDecoding<TItem>(
        IReadOnlyDictionary<int, FrozenSet<PineValue.BlobValue>>? blobs = null,
        IReadOnlyDictionary<int, FrozenSet<PineValue.ListValue>>? lists = null,
        Func<ReadOnlyMemory<byte>, PineValue?>? resolve = null,
        Func<PineValue, PineValue, ValueResult<string, PineValue>>? evaluate = null)
        : IDecoding<PineValue, TItem> where TItem : class
    {
        /// <inheritdoc/>
        public PineValue Blob(ReadOnlyMemory<byte> bytes)
        {
            var value = PineValue.Blob(bytes);

            if (blobs is not null && blobs.TryGetValue(bytes.Length, out var reusable) &&
                reusable.TryGetValue(value, out var reused))
            {
                return reused;
            }

            return value;
        }

        /// <inheritdoc/>
        public PineValue List(PineValue[] items)
        {
            var value = PineValue.List(items);

            if (lists is not null && lists.TryGetValue(items.Length, out var reusable) &&
                reusable.TryGetValue(value, out var reused))
            {
                return reused;
            }

            return value;
        }

        /// <inheritdoc/>
        public PineValue? ResolveExternal(ReadOnlyMemory<byte> reference) => resolve?.Invoke(reference);

        /// <inheritdoc/>
        public ValueResult<string, PineValue> Evaluate(PineValue expression, PineValue environment) =>
            evaluate is null
            ?
            ValueResult<string, PineValue>.err("No evaluation delegate was provided.")
            :
            evaluate(expression, environment);

        /// <inheritdoc/>
        public DecodeError Rejected(long offset, PineValue expression, PineValue environment, string reason) =>
            new DecodeError.EvalRejected(offset, expression, environment, reason);

        /// <inheritdoc/>
        public bool HasExternalEvaluation => false;

        /// <inheritdoc/>
        public int MaximumDepth => int.MaxValue;

        /// <inheritdoc/>
        public PineValue EvaluateExternal(ref TreeDecoder<TItem> decoder, ReadOnlyMemory<byte> reference) =>
            throw new InvalidOperationException("Pine evaluation requires a resolved expression.");
    }
}

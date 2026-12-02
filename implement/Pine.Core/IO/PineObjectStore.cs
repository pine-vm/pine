using Pine.Core.Addressing;
using Pine.Core.Encodings;
using Pine.Core.Files;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using System;
using System.Buffers;
using System.Collections.Generic;
using System.IO;
using System.Security.Cryptography;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.Core.IO;

/// <summary>Local SHA-256 object storage for canonical Pine values and arbitrary binary artifacts.</summary>
public sealed class PineObjectStore
{
    private readonly string _directory;

    /// <summary>Uses the shared object store under the Pine cache unless a root is supplied.</summary>
    public PineObjectStore(string? directory = null) =>
        _directory = directory ?? Path.Combine(Filesystem.PineDataCacheDirectory, "objects", "v1");

    /// <summary>Stores an ordered file tree as independently deduplicated canonical Pine nodes.</summary>
    public string StoreTree(FileTree tree, CancellationToken cancellationToken = default)
    {
        var stored = new Dictionary<PineValue, ReadOnlyMemory<byte>>();
        return Convert.ToHexStringLower(Store(FileTreeEncoding.Encode(FileTree.Sort(tree))).Span);

        ReadOnlyMemory<byte> Store(PineValue value)
        {
            cancellationToken.ThrowIfCancellationRequested();

            if (stored.TryGetValue(value, out var existing))
                return existing;

            var (bytes, _) = PineValueHashTree.ComputeHashTreeNodeSerialRepresentation(value, child => Store(child));
            var hash = SHA256.HashData(bytes.Span);
            var path = ObjectPath(Convert.ToHexStringLower(hash));

            if (!File.Exists(path))
            {
                Directory.CreateDirectory(Path.GetDirectoryName(path)!);
                AtomicFile.WriteAllBytes(path, bytes, cancellationToken);
            }

            stored.Add(value, hash);
            return hash;
        }
    }

    /// <summary>Reads and verifies a canonical file tree and its dependencies.</summary>
    public FileTree LoadTree(string hash, CancellationToken cancellationToken = default)
    {
        var cache = new Dictionary<string, PineValue>(StringComparer.Ordinal);

        var value =
            PineValueHashTree.DeserializeFromHashTree(
                Load(hash),
                key => Load(key),
                key => cache.GetValueOrDefault(key),
                (key, node) => cache.TryAdd(key, node));

        if (value.IsOkOrNull() is not { } parsed || FileTreeEncoding.Parse(parsed).IsOkOrNull() is not { } tree)
            throw new InvalidDataException($"Object {hash} is not a canonical Pine file tree.");

        return tree;

        byte[] Load(string key)
        {
            cancellationToken.ThrowIfCancellationRequested();
            var bytes = File.ReadAllBytes(ObjectPath(key));

            if (!string.Equals(key, Convert.ToHexStringLower(SHA256.HashData(bytes)), StringComparison.Ordinal))
                throw new InvalidDataException($"Object {key} has content that does not match its address.");

            return bytes;
        }
    }

    /// <summary>Streams an artifact into the same address space, publishing only a complete object.</summary>
    public Task<StoredObject> StoreAsync(Stream source, CancellationToken cancellationToken = default) =>
        StoreAsync(source, cancellationToken, long.MaxValue);

    /// <summary>Streams an object into the store, rejecting content over <paramref name="maximumLength"/> before publication.</summary>
    public async Task<StoredObject> StoreAsync(Stream source, CancellationToken cancellationToken, long maximumLength)
    {
        ArgumentOutOfRangeException.ThrowIfNegative(maximumLength);
        Directory.CreateDirectory(_directory);
        var temporary = Path.Combine(_directory, Guid.NewGuid().ToString("N") + ".incoming");
        var buffer = ArrayPool<byte>.Shared.Rent(64 * 1024);

        try
        {
            using var hash = IncrementalHash.CreateHash(HashAlgorithmName.SHA256);
            long length = 0;

            await using (var file = new FileStream(temporary, FileMode.CreateNew, FileAccess.Write, FileShare.None, 4096, true))
            {
                int count;

                while ((count = await source.ReadAsync(buffer.AsMemory(), cancellationToken).ConfigureAwait(false)) > 0)
                {
                    if (count > maximumLength - length)
                        throw new ObjectTooLargeException();

                    hash.AppendData(buffer.AsSpan(0, count));
                    await file.WriteAsync(buffer.AsMemory(0, count), cancellationToken).ConfigureAwait(false);
                    length += count;
                }
            }

            var address = Convert.ToHexStringLower(hash.GetHashAndReset());
            var path = ObjectPath(address);
            Directory.CreateDirectory(Path.GetDirectoryName(path)!);
            cancellationToken.ThrowIfCancellationRequested();

            try
            {
                File.Move(temporary, path);
            }
            catch (IOException) when (File.Exists(path))
            {
                // Another writer may already have published this content.
            }

            return new(address, length);
        }
        finally
        {
            ArrayPool<byte>.Shared.Return(buffer);
            File.Delete(temporary);
        }
    }

    /// <summary>Opens a stored object for streaming; the caller owns the stream.</summary>
    public FileStream OpenRead(string hash) =>
        new(ObjectPath(hash), FileMode.Open, FileAccess.Read, FileShare.Read | FileShare.Delete, 4096, true);

    private string ObjectPath(string hash)
    {
        if (hash.Length != 64 || hash.AsSpan().ContainsAnyExcept("0123456789abcdef"))
            throw new ArgumentException("Expected 64 lowercase SHA-256 hex digits.", nameof(hash));

        return Path.Combine(_directory, hash[..2], hash[2..]);
    }

    /// <summary>The address and length of a raw stored object.</summary>
    public sealed record StoredObject(string Hash, long Length);

    /// <summary>The source exceeded the configured object size limit before publication.</summary>
    public sealed class ObjectTooLargeException() : IOException("The object exceeded the configured size limit.");
}

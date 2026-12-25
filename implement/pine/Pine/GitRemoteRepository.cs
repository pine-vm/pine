using GitCore;
using Pine.Core;
using Pine.Core.Files;
using Pine.Core.IO;
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Net.Http;
using System.Text;
using System.Threading;

namespace Pine;

internal sealed class GitRemoteRepository
{
    internal sealed record Node(string Hash, string Mode)
    {
        public bool IsDirectory => Mode is "40000" or "040000";

        public bool IsBlob =>
            Mode is "120000" ||
            (Mode.Length is 6 && Mode.StartsWith("100", StringComparison.Ordinal) &&
            Mode.All(c => c is >= '0' and <= '7'));
    }

    private static readonly UTF8Encoding s_gitNames = new(false, true);

    private IGitObjectSource _objects;

    private GitObjectReader _reader;

    private readonly Func<IReadOnlyList<string>, bool, CancellationToken, IGitObjectSource> _fetch;

    private readonly Dictionary<string, ReadOnlyMemory<byte>> _blobs = new(StringComparer.Ordinal);

    private readonly Dictionary<string, ReadOnlyMemory<byte>> _cachedFiles;

    private readonly Dictionary<string, IReadOnlyList<GitTreeEntry>> _trees =
        new(StringComparer.Ordinal);

    private readonly string? _blobCacheDirectory;

    public GitObjects.CommitObject Commit { get; }

    internal GitRemoteRepository(
        IGitObjectSource objects,
        string commit,
        Func<IReadOnlyList<string>, bool, CancellationToken, IGitObjectSource> fetch,
        IReadOnlyDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>>? cachedFiles = null,
        string? blobCacheDirectory = null,
        CancellationToken token = default)
    {
        _objects = objects;
        _reader = new GitObjectReader(objects);
        _fetch = fetch;
        Commit = ReadCommit(commit, token);

        _cachedFiles =
            cachedFiles?.ToDictionary(file => string.Join("/", file.Key), file => file.Value, StringComparer.Ordinal) ??
            [];

        _blobCacheDirectory = blobCacheDirectory;
    }

    internal static GitRemoteRepository Open(
        string cloneUrl,
        string commit,
        CancellationToken token = default,
        IReadOnlyDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>>? cachedFiles = null,
        string? cacheDirectory = null,
        HttpClient? httpClient = null)
    {
        var directory = Path.Combine(cacheDirectory ?? Filesystem.PineDataCacheDirectory, "git");

        var client =
            new GitRemoteClient(
                httpClient,
                new GitRemoteOptions { Cache = new GitSnapshotMetadataCache(Path.Combine(directory, "metadata")) });

        var snapshot =
            client.OpenSnapshotAsync(
                new GitSourceRequest(TransportUri(cloneUrl), new GitRevision.Commit(commit)),
                token)
            .GetAwaiter().GetResult();

        return
            new(
                snapshot,
                commit,
                (ids, history, cancellationToken) =>
                snapshot =
                    (history
                    ?
                    client.FetchHistoryAsync(snapshot, cancellationToken)
                    :
                    client.FetchObjectsAsync(snapshot, ids, cancellationToken)).GetAwaiter().GetResult(),
                cachedFiles,
                Path.Combine(directory, "blobs"),
                token);
    }

    internal static Uri TransportUri(string cloneUrl)
    {
        var uri = new Uri(cloneUrl);

        return
            uri.Scheme is "http" && uri.IsDefaultPort && uri.Host is "github.com" or "gitlab.com"
            ?
            new UriBuilder(uri) { Scheme = "https", Port = -1 }.Uri
            :
            uri;
    }

    public GitObjects.CommitObject ReadCommit(string id, CancellationToken token = default)
    {
        var result = _reader.ReadCommitAsync(id, token).GetAwaiter().GetResult();

        if (result.Value is null)
        {
            Fetch([id], history: true, token);
            result = _reader.ReadCommitAsync(id, token).GetAwaiter().GetResult();
        }

        return result.Value ?? throw (Exception?)result.Error ?? new IOException("Git commit not found: " + id);
    }

    public string ReadCommitMessage(string id, CancellationToken token = default)
    {
        var result = _reader.ReadCommitMessageAsync(id, token).GetAwaiter().GetResult();
        var message = result.Value ?? throw (Exception?)result.Error ?? new IOException("Git commit not found: " + id);
        return Encoding.UTF8.GetString(message.Bytes.Span);
    }

    public Node? Find(IReadOnlyList<string> path, CancellationToken token = default) =>
        Find(path, Commit, token);

    public Node? Find(
        IReadOnlyList<string> path, GitObjects.CommitObject commit, CancellationToken token = default)
    {
        var node = new Node(commit.TreeHash, "40000");

        foreach (var segment in path)
        {
            if (!node.IsDirectory)
                return null;

            var nameBytes = s_gitNames.GetBytes(segment);

            var entry =
                Entries(node.Hash, token).SingleOrDefault(item => item.NameBytes.AsSpan().SequenceEqual(nameBytes));

            if (entry is null)
                return null;

            node = new(entry.ObjectId, entry.Mode);
        }

        return node;
    }

    public IReadOnlyList<(IReadOnlyList<string> Path, string Hash)> ListFiles(
        IReadOnlyList<string> path, CancellationToken token = default)
    {
        var node = GetPath(path, token);
        var files = new List<(IReadOnlyList<string>, string)>();

        void Visit(Node current, IReadOnlyList<string> currentPath)
        {
            token.ThrowIfCancellationRequested();

            if (current.IsBlob)
            {
                files.Add((currentPath, current.Hash));
                return;
            }

            if (!current.IsDirectory)
                throw new IOException("Expected a Git file or directory: " + string.Join("/", currentPath));

            foreach (var entry in Entries(current.Hash, token))
            {
                if (!entry.IsGitLink)
                    Visit(new(entry.ObjectId, entry.Mode), [.. currentPath, EntryName(entry)]);
            }
        }

        Visit(node, path);
        return files;
    }

    public FileTree ReadPath(IReadOnlyList<string> path, CancellationToken token = default)
    {
        var node = GetPath(path, token);
        _ = ReadFiles(ListFiles(path, token).Select(file => file.Path), token);
        return Build(node);

        FileTree Build(Node current)
        {
            token.ThrowIfCancellationRequested();

            return
                current.IsDirectory
                ?
                FileTree.NonSortedDirectory(
                    [
                        .. Entries(current.Hash, token).Where(entry => !entry.IsGitLink)
                        .Select(entry => (name: EntryName(entry), component: Build(new(entry.ObjectId, entry.Mode))))
                        .OrderBy(entry => entry.name, StringComparer.Ordinal)
                    ])
                :
                FileTree.File(_blobs[current.Hash]);
        }
    }

    public IReadOnlyDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>> ReadFiles(
        IEnumerable<IReadOnlyList<string>> paths, CancellationToken token = default)
    {
        var selected =
            paths.Distinct(EnumerableExtensions.EqualityComparer<IReadOnlyList<string>>())
            .Select(path => (Path: path, Node: Find(path, token))).Where(item => item.Node is not null).ToArray();

        foreach (var (path, node) in selected)
        {
            token.ThrowIfCancellationRequested();

            if (!node!.IsBlob)
                throw new IOException("Expected a Git file: " + string.Join("/", path));

            if (_blobs.ContainsKey(node.Hash))
                continue;

            ReadOnlyMemory<byte>? bytes = null;

            if (_cachedFiles.TryGetValue(string.Join("/", path), out var cached))
                bytes = cached;

            else
                bytes = LookupBlob(node.Hash, token);

            var cachedOnDisk = false;

            if (bytes is null && _blobCacheDirectory is not null)
            {
                var cacheFile = Path.Combine(_blobCacheDirectory, node.Hash);

                try
                {
                    using var file =
                        new FileStream(cacheFile, FileMode.Open, FileAccess.Read, FileShare.Read | FileShare.Delete);

                    using var buffer = new MemoryStream();
                    file.CopyTo(buffer);
                    bytes = buffer.ToArray();
                    cachedOnDisk = true;
                }
                catch (FileNotFoundException)
                {
                }
                catch (DirectoryNotFoundException)
                {
                }
            }

            if (bytes is { } available)
            {
                RememberBlob(node.Hash, available, token, publish: !cachedOnDisk);
            }
        }

        var missing =
            selected.Select(item => item.Node!.Hash).Distinct(StringComparer.Ordinal)
            .Where(hash => !_blobs.ContainsKey(hash)).ToArray();

        if (missing.Length > 0)
        {
            Fetch(missing, history: false, token);

            foreach (var hash in missing)
            {
                var bytes = LookupBlob(hash, token) ?? throw new IOException("Git server did not supply blob " + hash);

                RememberBlob(hash, bytes, token, publish: true);
            }
        }

        token.ThrowIfCancellationRequested();

        return
            selected.ToDictionary(
                item => item.Path,
                item => _blobs[item.Node!.Hash],
                EnumerableExtensions.EqualityComparer<IReadOnlyList<string>>());
    }

    private Node GetPath(IReadOnlyList<string> path, CancellationToken token) =>
        Find(path, token) ?? throw new FileNotFoundException("Git path not found: " + string.Join("/", path));

    private static string EntryName(GitTreeEntry entry) => s_gitNames.GetString(entry.NameBytes.AsSpan());

    private IReadOnlyList<GitTreeEntry> Entries(string hash, CancellationToken token)
    {
        if (_trees.TryGetValue(hash, out var entries))
            return entries;

        var result = _reader.ReadTreeAsync(hash, token).GetAwaiter().GetResult();

        if (result.Value is null)
        {
            Fetch([hash], history: false, token);
            result = _reader.ReadTreeAsync(hash, token).GetAwaiter().GetResult();
        }

        entries =
            (result.Value ?? throw (Exception?)result.Error ?? new IOException("Git tree not found: " + hash)).Entries;

        _trees.Add(hash, entries);
        return entries;
    }

    private ReadOnlyMemory<byte>? LookupBlob(string hash, CancellationToken token)
    {
        var blob = _objects.LookupAvailableObjectAsync(hash, token).GetAwaiter().GetResult().Value;

        if (blob is null)
            return null;

        if (blob.Type is not PackFile.ObjectType.Blob)
            throw new IOException("Expected a Git blob: " + hash);

        return blob.Data;
    }

    private void Fetch(IReadOnlyList<string> ids, bool history, CancellationToken token)
    {
        _objects = _fetch(ids, history, token);
        token.ThrowIfCancellationRequested();
        _reader = new GitObjectReader(_objects);
    }

    private void RememberBlob(string hash, ReadOnlyMemory<byte> bytes, CancellationToken token, bool publish)
    {
        VerifyBlob(hash, bytes);

        if (publish && _blobCacheDirectory is not null)
        {
            Directory.CreateDirectory(_blobCacheDirectory);
            AtomicFile.WriteAllBytes(Path.Combine(_blobCacheDirectory, hash), bytes, token);
        }

        _blobs.Add(hash, bytes);
    }

    internal static string BlobHash(ReadOnlyMemory<byte> bytes) =>
        GitObjects.ComputeObjectId(PackFile.ObjectType.Blob, bytes.Span);

    private static void VerifyBlob(string expected, ReadOnlyMemory<byte> bytes)
    {
        var actual = BlobHash(bytes);

        if (!string.Equals(expected, actual, StringComparison.OrdinalIgnoreCase))
            throw new InvalidDataException("Git blob integrity check failed: expected " + expected + ", got " + actual);
    }
}

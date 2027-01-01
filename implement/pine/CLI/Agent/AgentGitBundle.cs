using GitCore;
using System;
using System.Buffers.Binary;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Formats.Tar;
using System.IO;
using System.IO.Compression;
using System.Linq;
using System.Security.Cryptography;
using System.Text;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.CLI.Agent;

/// <summary>
/// Turn a self-contained "git bundle create ... HEAD" into a detached repository
/// in the Docker archive. Never extract uploaded paths on the controller.
/// </summary>
internal static class AgentGitBundle
{
    private static readonly UTF8Encoding s_utf8 = new(false, true);

    internal static async Task WriteCheckoutAsync(Stream output, Stream bundle, CancellationToken token)
    {
        var (head, repository) = await ReadBundleAsync(bundle, token);
        var entries = await CheckoutEntriesAsync(repository, head, token);
        var history = History(repository, head, token).ToArray();

        await using var writer = new TarWriter(output, TarEntryFormat.Pax, leaveOpen: true);
        await FileAsync(".git/HEAD", Encoding.ASCII.GetBytes(head.Hex + "\n"));

        var config =
            head.Format == GitObjectFormat.Sha256
            ?
            "[core]\n\trepositoryformatversion = 1\n\tbare = false\n\tfilemode = true\n[extensions]\n\tobjectFormat = sha256\n"
            :
            "[core]\n\trepositoryformatversion = 0\n\tbare = false\n\tfilemode = true\n";

        await FileAsync(".git/config", Encoding.ASCII.GetBytes(config));
        await DirectoryAsync(".git/refs/heads");
        await FileAsync(".git/index", Index(entries, head.Format, token));

        // Publish loose objects so the repository includes history without any
        // remote, hooks, or user-controlled Git configuration.
        foreach (var item in history)
        {
            var id = item.Id.Hex;
            using var data = new MemoryStream();

            await using (var zlib = new ZLibStream(data, CompressionLevel.Fastest, leaveOpen: true))
            {
                var header = FormattableString.Invariant($"{item.Type.ToString().ToLowerInvariant()} {item.Size}\0");
                await zlib.WriteAsync(Encoding.ASCII.GetBytes(header), token);
                await zlib.WriteAsync(item.Data, token);
            }

            data.Position = 0;

            await writer.WriteEntryAsync(
                new PaxTarEntry(TarEntryType.RegularFile, $".git/objects/{id[..2]}/{id[2..]}")
                {
                    DataStream = data
                },
                token);
        }

        foreach (var (name, entry) in entries)
        {
            token.ThrowIfCancellationRequested();
            var path = s_utf8.GetString(name);

            if (entry.IsGitLink)
                await DirectoryAsync(path);

            else if (entry.Mode == "120000")
            {
                await writer.WriteEntryAsync(
                    new PaxTarEntry(TarEntryType.SymbolicLink, path)
                    {
                        LinkName = s_utf8.GetString(repository.Objects[entry.ObjectId].Data.Span)
                    },
                    token);
            }
            else
                await FileAsync(path, repository.Objects[entry.ObjectId].Data.ToArray(), entry.Mode == "100755");
        }

        async Task FileAsync(string name, byte[] contents, bool executable = false)
        {
            using var input = new MemoryStream(contents, writable: false);
            var file = new PaxTarEntry(TarEntryType.RegularFile, name) { DataStream = input };

            if (executable)
                file.Mode |= UnixFileMode.UserExecute | UnixFileMode.GroupExecute | UnixFileMode.OtherExecute;

            await writer.WriteEntryAsync(file, token);
        }

        Task DirectoryAsync(string name) =>
            writer.WriteEntryAsync(new PaxTarEntry(TarEntryType.Directory, name), token);
    }

    private static async Task<(GitObjectId Head, Repository Repository)> ReadBundleAsync(
        Stream bundle, CancellationToken token)
    {
        token.ThrowIfCancellationRequested();
        long length = 0;
        WorkspaceArchive.CheckSize(ref length, bundle.Length);
        var bytes = new byte[bundle.Length];
        await bundle.ReadExactlyAsync(bytes, token);
        var (head, start) = ReadHeader(bytes);

        var limits =
            new PackDecodeOptions
            {
                MaximumInputBytes = WorkspaceArchive.SnapshotLimit,
                MaximumObjectBytes = WorkspaceArchive.SnapshotLimit,
                MaximumDecodedBytes = WorkspaceArchive.SnapshotLimit,
                MaximumObjects = 1_000_000,
                MaximumDeltaDepth = 128
            };

        var decoded = PackFile.Decode(bytes.AsMemory(start), head.Format, limits, token);
        var objects = ImmutableDictionary.CreateBuilder<string, PackFile.PackObject>(StringComparer.Ordinal);

        foreach (var item in decoded)
        {
            token.ThrowIfCancellationRequested();

            if (!objects.TryAdd(item.Id.Hex, item.ToPackObject()))
                throw new InvalidDataException("Duplicate Git bundle object: " + item.Id.Hex);
        }

        return (head, new Repository(head.Format, objects.ToImmutable()));
    }

    private static async Task<List<(byte[] Name, GitTreeEntry Entry)>> CheckoutEntriesAsync(
        Repository repository, GitObjectId head, CancellationToken token)
    {
        var reader = new GitObjectReader(repository);
        var result = await reader.ReadRootTreeIdAsync(head, token);
        var tree = result.Value ?? throw new InvalidDataException("Missing Git bundle HEAD.", result.Error);

        var selection =
            GitCommitTree.SelectFiles(
                name => WorkspaceArchive.IsGitMetadata(name)
                ?
                throw new InvalidDataException("Git metadata in the checkout tree.")
                :
                false,
                _ => true,
                WorkspaceArchive.SnapshotDepthLimit - 1);

        var entries = new List<(byte[] Name, GitTreeEntry Entry)>();
        long checkoutBytes = 0;

        await foreach (var item in reader.EnumerateTreeAsync(tree, selection, token))
        {
            var path = GitCommitTree.Path(item);
            var name = WorkspaceArchive.SafeRelativePath(string.Join('/', path));
            var entry = item.Entry;

            if (entry.Mode is not ("100644" or "100755" or "120000" or "160000"))
                throw new InvalidDataException("Disallowed Git bundle entry: " + name);

            if (!entry.IsGitLink)
            {
                if (repository.GetObject(entry.ObjectId) is not { Type: PackFile.ObjectType.Blob } blob)
                    throw new InvalidDataException("Missing Git bundle blob: " + entry.ObjectId);

                WorkspaceArchive.CheckSize(ref checkoutBytes, blob.Size);

                if (entry.Mode == "120000")
                    CheckLink(path.Length - 1, s_utf8.GetString(blob.Data.Span));
            }

            entries.Add((s_utf8.GetBytes(name), entry));
        }

        entries.Sort((left, right) => left.Name.AsSpan().SequenceCompareTo(right.Name));
        return entries;
    }

    private static void CheckLink(int depth, string target)
    {
        if (target.Length == 0 || target.StartsWith('/') || target.Contains('\0') || target.Contains('\\'))
            throw new InvalidDataException("Expected a relative Git symlink.");

        foreach (var segment in target.Split('/'))
        {
            depth +=
                segment switch
                {
                    "" or "." => 0,
                    ".." => -1,

                    _ =>
                    1
                };

            if (depth < 0 || WorkspaceArchive.IsGitMetadata(segment))
                throw new InvalidDataException("Git symlink leaves the workspace or targets Git metadata.");
        }
    }

    private static (GitObjectId Head, int Start) ReadHeader(ReadOnlySpan<byte> bytes)
    {
        var v3 = bytes.StartsWith("# v3 git bundle\n"u8);

        if (!v3 && !bytes.StartsWith("# v2 git bundle\n"u8))
            throw new InvalidDataException("Expected a Git bundle v2 or v3 header.");

        const int maximumHeader = 1024 * 1024;
        var start = bytes[..Math.Min(bytes.Length, maximumHeader + 2)].IndexOf("\n\n"u8);

        if (start < 0)
            throw new InvalidDataException("Missing or oversized Git bundle header.");

        GitObjectId? head = null;
        GitObjectFormat? declaredFormat = null;
        var seenReference = false;

        foreach (var line in Encoding.ASCII.GetString(bytes[..start]).Split('\n').Skip(1))
        {
            if (line.StartsWith('-'))
                throw new InvalidDataException("Workspace bundles must be self-contained, without prerequisites.");

            if (line.StartsWith('@'))
            {
                if (!v3 || seenReference || declaredFormat is not null)
                    throw new InvalidDataException("Unexpected Git bundle capability: " + line);

                declaredFormat =
                    line switch
                    {
                        "@object-format=sha1" => GitObjectFormat.Sha1,
                        "@object-format=sha256" => GitObjectFormat.Sha256,

                        _ =>
                        throw new InvalidDataException("Unsupported Git bundle capability: " + line)
                    };

                continue;
            }

            seenReference = true;
            var format = declaredFormat ?? GitObjectFormat.Sha1;
            var separator = line.IndexOf(' ');

            if (separator < 1 || separator == line.Length - 1 ||
                !GitObjectId.TryParse(format, line[..separator], out var id))
            {
                throw new InvalidDataException("Invalid Git bundle reference.");
            }

            if (line.AsSpan(separator + 1).SequenceEqual("HEAD"))
                head = head is null ? id : throw new InvalidDataException("Duplicate Git bundle HEAD.");
        }

        return (head ?? throw new InvalidDataException("Git bundle must advertise HEAD."), start + 2);
    }

    // A bundle may advertise additional refs. Only publish objects reachable from
    // HEAD, and require complete history without chasing submodule repositories.
    private static IEnumerable<PackFile.PackObject> History(
        Repository repository, GitObjectId head, CancellationToken token)
    {
        var pending = new Stack<(string Id, PackFile.ObjectType Type)>();
        var seen = new HashSet<string>(StringComparer.Ordinal);
        pending.Push((head.Hex, PackFile.ObjectType.Commit));

        while (pending.TryPop(out var next))
        {
            token.ThrowIfCancellationRequested();
            var item = repository.GetObject(next.Id);

            if (item?.Type != next.Type)
                throw new InvalidDataException($"Missing Git bundle {next.Type}: {next.Id}");

            if (!seen.Add(next.Id))
                continue;

            yield return item;

            if (item.Type == PackFile.ObjectType.Commit)
            {
                var commit = GitObjects.ParseCommit(item.Data, head.Format);
                pending.Push((commit.TreeHash, PackFile.ObjectType.Tree));

                foreach (var parent in commit.ParentHashes)
                    pending.Push((parent, PackFile.ObjectType.Commit));
            }
            else if (item.Type == PackFile.ObjectType.Tree)
            {
                foreach (var entry in GitObjects.ParseTreeWithRawNames(item.Data, head.Format).Entries)
                {
                    if (!entry.IsGitLink)
                    {
                        pending.Push(
                            (entry.ObjectId, entry.IsTree ? PackFile.ObjectType.Tree : PackFile.ObjectType.Blob));
                    }
                }
            }
        }
    }

    // Index v2, stage zero. Leave stat fields unset so the first status checks
    // the actual files, including any subsequently overlaid workspace snapshot.
    private static byte[] Index(
        List<(byte[] Name, GitTreeEntry Entry)> entries, GitObjectFormat format, CancellationToken token)
    {
        using var data = new MemoryStream();
        data.Write("DIRC\0\0\0\u0002"u8);
        var buffer = new byte[40 + format.ByteLength() + 2];
        BinaryPrimitives.WriteInt32BigEndian(buffer, entries.Count);
        data.Write(buffer, 0, 4);

        foreach (var (name, entry) in entries)
        {
            token.ThrowIfCancellationRequested();
            Array.Clear(buffer);
            BinaryPrimitives.WriteInt32BigEndian(buffer.AsSpan(24), Convert.ToInt32(entry.Mode, 8));
            Convert.FromHexString(entry.ObjectId).CopyTo(buffer, 40);

            BinaryPrimitives.WriteUInt16BigEndian(
                buffer.AsSpan(buffer.Length - 2),
                (ushort)Math.Min(name.Length, 4095));

            data.Write(buffer);
            data.Write(name);
            data.Write(buffer, 0, 8 - ((buffer.Length + name.Length) % 8));
        }

        var body = data.GetBuffer().AsSpan(0, (int)data.Length);
        data.Write(format == GitObjectFormat.Sha256 ? SHA256.HashData(body) : SHA1.HashData(body));
        return data.ToArray();
    }
}

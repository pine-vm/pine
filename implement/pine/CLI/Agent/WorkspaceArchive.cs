using Pine.Core.Files;
using System;
using System.Collections.Generic;
using System.Formats.Tar;
using System.IO;
using System.Linq;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.CLI.Agent;

internal static class WorkspaceArchive
{
    internal const long SnapshotLimit = 512L * 1024 * 1024;

    internal const int SnapshotDepthLimit = 128;

    private const UnixFileMode FileModeBits =
        UnixFileMode.UserRead | UnixFileMode.UserWrite | UnixFileMode.GroupRead | UnixFileMode.OtherRead;

    public static async Task WriteTreeAsync(Stream output, FileTree tree, CancellationToken token)
    {
        if (tree is not FileTree.DirectoryNode root)
            throw new InvalidDataException("A workspace snapshot must be a directory.");

        await using var writer = new TarWriter(output, TarEntryFormat.Pax, leaveOpen: true);
        await WriteAsync(root, "");

        async Task WriteAsync(FileTree.DirectoryNode directory, string prefix)
        {
            var names = new HashSet<string>(StringComparer.Ordinal);

            foreach (var (name, node) in directory.Items)
            {
                ValidateSegment(name);

                if (IsGitMetadata(name) || !names.Add(name))
                    throw new InvalidDataException($"Invalid or duplicate workspace entry: {prefix}{name}");

                var path = prefix + name;

                switch (node)
                {
                    case FileTree.DirectoryNode child:
                        await writer.WriteEntryAsync(
                            new PaxTarEntry(TarEntryType.Directory, path)
                            {
                                Mode =
                                FileModeBits | UnixFileMode.UserExecute |
                                UnixFileMode.GroupExecute | UnixFileMode.OtherExecute
                            },
                            token);

                        await WriteAsync(child, path + "/");
                        break;

                    case FileTree.FileNode file:
                        await using (var data = new MemoryStream(file.Bytes.ToArray(), writable: false))
                            await writer.WriteEntryAsync(FileEntry(path, data), token);

                        break;

                    default:
                        throw new NotImplementedException(
                            "WriteAsync does not handle file tree variant: " + node.GetType().Name);
                }
            }
        }
    }

    public static async Task WriteFileAsync(Stream output, string name, Stream data, CancellationToken token)
    {
        ValidateSegment(name);
        await using var writer = new TarWriter(output, TarEntryFormat.Pax, leaveOpen: true);
        await writer.WriteEntryAsync(FileEntry(name, data), token);
    }

    private static PaxTarEntry FileEntry(string name, Stream data) =>
        new(TarEntryType.RegularFile, name) { DataStream = data, Mode = FileModeBits };

    public static async Task<FileTree> ReadTreeAsync(
        Stream input,
        string? root,
        CancellationToken token,
        bool skipSpecialFiles = false)
    {
        var files = new Dictionary<string, FileTree>(StringComparer.Ordinal) { [""] = FileTree.EmptyTree };
        await using var reader = new TarReader(input, leaveOpen: true);
        long length = 0;

        while (await reader.GetNextEntryAsync(cancellationToken: token) is { } entry)
        {
            var name = entry.Name.TrimEnd('/');

            var segments =
                (root is null && name.StartsWith("./", StringComparison.Ordinal) ? name[2..] : name).Split('/');

            if (segments.Length == 1 && (root is null ? name == "." : name == root))
            {
                if (entry.EntryType is not TarEntryType.Directory)
                    throw new InvalidDataException("The workspace archive root must be a directory.");

                continue;
            }

            if ((root is not null && segments[0] != root) ||
                segments.Length > SnapshotDepthLimit ||
                segments.Any(
                    segment => segment is "" or "." or ".." || segment.Contains('\\') || segment.Contains('\0')))
            {
                throw new InvalidDataException("Unexpected workspace archive path: " + entry.Name);
            }

            var relative = segments.Skip(root is null ? 0 : 1);

            if (relative.Any(IsGitMetadata))
                continue;

            var path = string.Join('/', relative);
            FileTree node;

            if (entry.EntryType is TarEntryType.Directory)
                node = FileTree.EmptyTree;

            else if (IsRegular(entry))
            {
                CheckSize(ref length, entry.Length);
                using var buffer = new MemoryStream();

                if (entry.DataStream is { } data)
                    await data.CopyToAsync(buffer, token);

                node = FileTree.File(buffer.ToArray());
            }
            else if (skipSpecialFiles)
                continue;

            else
                throw new InvalidDataException("Unsupported workspace archive entry: " + entry.Name);

            if (!files.TryAdd(path, node))
                throw new InvalidDataException("Duplicate workspace archive path: " + path);
        }

        foreach (var path in files.Keys.Where(path => path.Length > 0).ToArray())
        {
            var parent = Parent(path);

            while (files.TryAdd(parent, FileTree.EmptyTree))
                parent = Parent(parent);
        }

        var children = files.Keys.Where(path => path.Length > 0).ToLookup(Parent);
        return Build("");

        FileTree Build(string path) =>
            files[path] is FileTree.FileNode file
            ?
            !children[path].Any()
            ?
            file
            :
            throw new InvalidDataException("Archive contains children of a file: " + path)
            :
            FileTree.SortedDirectory(
                [
                .. children[path].Select(child => (child[(child.LastIndexOf('/') + 1)..], Build(child)))
                ]);
    }

    public static bool IsRegular(TarEntry entry) =>
        entry.EntryType is TarEntryType.RegularFile or TarEntryType.V7RegularFile;

    public static string SafeRelativePath(string path)
    {
        foreach (var segment in path.Split('/'))
            ValidateSegment(segment);

        return path;
    }

    private static string Parent(string path) => path[..Math.Max(0, path.LastIndexOf('/'))];

    private static void ValidateSegment(string segment)
    {
        if (segment is "" or "." or ".." || segment.Contains('/') || segment.Contains('\\') || segment.Contains('\0'))
            throw new ArgumentException("Expected a relative POSIX file or directory name.", nameof(segment));
    }

    internal static bool IsGitMetadata(string name) => string.Equals(name, ".git", StringComparison.OrdinalIgnoreCase);

    internal static void CheckSize(ref long length, long entry)
    {
        if (entry > SnapshotLimit - length)
            throw new InvalidDataException("Workspace snapshot exceeds the 512 MiB limit.");

        length += entry;
    }
}

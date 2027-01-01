using GitCore;
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Text;
using System.Threading;
using System.Threading.Tasks;

namespace Pine;

/// <summary>Maps GitCore's raw, offline traversal to Pine's UTF-8 paths and snapshot policies.</summary>
internal static class GitCommitTree
{
    internal static async Task<List<(IReadOnlyList<string> Path, ReadOnlyMemory<byte> Contents)>> ReadLocalAsync(
        string root,
        string commit,
        Func<string, bool> skipName,
        Func<GitSnapshotTreeEntry, bool> selectFile,
        long maximumBytes,
        CancellationToken token,
        int? maximumDepth = null)
    {
        var options =
            new LocalRepositoryOptions
            {
                MaximumMaterializedObjectSize = Math.Min(maximumBytes, Array.MaxLength),
                MissingObjectPolicy = MissingObjectPolicy.LocalOnly
            };

        using var repository = LocalGitRepository.Open(root, options, token);
        var id = GitObjectId.Parse(repository.ObjectFormat, commit);
        var result = await repository.Reader.ReadRootTreeIdAsync(id, token).ConfigureAwait(false);
        var tree = result.Value ?? throw result.Error!;
        var selection = SelectFiles(skipName, selectFile, maximumDepth ?? options.MaximumTreeDepth);
        var blobs = new Dictionary<string, ReadOnlyMemory<byte>>(StringComparer.Ordinal);
        var files = new List<(IReadOnlyList<string>, ReadOnlyMemory<byte>)>();

        // GitCore charges logical size per selected path before we open the blob.
        // Reuse its bytes when a second path points to the same object.
        await foreach (var info in repository.Reader.EnumerateBlobInfoAsync(tree, maximumBytes, selection, token)
            .ConfigureAwait(false))
        {
            var key = info.Item.Entry.ObjectId;

            if (!blobs.TryGetValue(key, out var bytes))
            {
                var blob = await repository.GetRequiredObjectAsync(key, token).ConfigureAwait(false);

                if (blob.Type != PackFile.ObjectType.Blob || blob.Size != info.Size)
                    throw new InvalidDataException("Git blob disagrees with its metadata: " + key);

                bytes = blob.Data;
                blobs.Add(key, bytes);
            }

            files.Add((Path(info.Item), bytes));
        }

        return files;
    }

    // One selection per depth-first walk. Validate names before joining any path, including
    // directories. Keep sibling sets only for the current ancestors, even for shared subtrees.
    internal static GitSnapshotSelection SelectFiles(
        Func<string, bool> skipName,
        Func<GitSnapshotTreeEntry, bool> selectFile,
        int maximumDepth)
    {
        var siblings = new Stack<HashSet<string>>();
        siblings.Push(new(StringComparer.Ordinal));

        return
            new GitSnapshotSelection
            {
                MaximumTreeDepth = maximumDepth,
                // Also bound repeated trees of empty files that consume no blob budget.
                MaximumVisitedEntries = 1_000_000,
                IncludeEntry =
                item =>
                {
                    while (siblings.Count > item.Path.Length)
                        siblings.Pop();

                    var name = item.Entry.GetNameStrict();

                    if (name is "" or "." or ".." || name.Contains('/') || !siblings.Peek().Add(name))
                        throw new InvalidDataException("Invalid or duplicate Git tree entry.");

                    if (skipName(name))
                        return false;

                    if (item.Entry.IsTree)
                        siblings.Push(new(StringComparer.Ordinal));

                    return true;
                },
                // Inspect the mode, including gitlinks, before GitCore filters for blobs.
                YieldEntry = item => !item.Entry.IsTree && selectFile(item)
            };
    }

    internal static string[] Path(GitSnapshotTreeEntry item) =>
        [.. item.Path.Select(segment => Encoding.UTF8.GetString(segment.AsSpan()))];
}

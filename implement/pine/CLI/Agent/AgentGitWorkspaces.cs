using GitCore;
using Pine.Core.Files;
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.CLI.Agent;

/// <summary>A commit in a repository inside a configured workspace root.</summary>
internal sealed record AgentGitWorkspace(int RootId, string RepositoryPath, string Commit);

/// <summary>A discovered Git worktree, relative to the configured root.</summary>
internal sealed record AgentWorkspaceRepository(string Path);

/// <summary>A commit selectable as a workspace source.</summary>
internal sealed record AgentWorkspaceCommit(string Id, string Subject, DateTimeOffset CommittedAt);

internal static class AgentGitWorkspaces
{
    internal const int CommitPageSize = 10;

    internal const int CommitLimit = 100;

    public static AgentWorkspaceRepository[] Discover(DirectoryInfo root, CancellationToken token)
    {
        var matches = new List<AgentWorkspaceRepository>();
        var pending = new Stack<DirectoryInfo>();
        var comparison = OperatingSystem.IsWindows() ? StringComparison.OrdinalIgnoreCase : StringComparison.Ordinal;
        pending.Push(root);

        while (pending.TryPop(out var directory))
        {
            token.ThrowIfCancellationRequested();

            if (HasGitEntry(directory) && GitWorkingTree.Discover(directory.FullName) is { } tree &&
                string.Equals(tree.RootDirectory, directory.FullName, comparison))
            {
                var path = Path.GetRelativePath(root.FullName, directory.FullName);
                matches.Add(new(path is "." ? "" : path.Replace(Path.DirectorySeparatorChar, '/')));
            }

            foreach (var child in directory.EnumerateDirectories())
            {
                if (AgentLocalWorkspaces.IsWorkspaceEntry(child) && AgentLocalWorkspaces.IsSafeSegment(child.Name))
                    pending.Push(child);
            }
        }

        matches.Sort((left, right) => StringComparer.Ordinal.Compare(left.Path, right.Path));
        return matches.ToArray();
    }

    public static async Task<AgentWorkspaceCommit[]> CommitsAsync(
        DirectoryInfo directory, string? from, int limit, CancellationToken token)
    {
        if (limit is < 1 or > CommitLimit)
            throw new ArgumentOutOfRangeException(nameof(limit), $"Request between 1 and {CommitLimit} commits.");

        using var repo = Open(directory);
        var start = from is null ? repo.ResolveHead() : CommitId(from);

        if (start is null)
            return [];

        var first =
            await ReadCommitAsync(start) ??
            throw new ArgumentException("Git commit not found in the selected repository.");

        var commits = new List<AgentWorkspaceCommit>(limit) { Describe(start, first) };
        var seen = new HashSet<string>(StringComparer.Ordinal) { start };
        var frontier = new PriorityQueue<(string Id, GitObjects.CommitObject Commit), (long Time, string Id)>();

        await AddParentsAsync(first);

        while (commits.Count < limit && frontier.TryDequeue(out var next, out _))
        {
            commits.Add(Describe(next.Id, next.Commit));
            await AddParentsAsync(next.Commit);
        }

        return [commits[0], .. commits.Skip(1).OrderByDescending(commit => commit.CommittedAt)];

        async Task<GitObjects.CommitObject?> ReadCommitAsync(string id)
        {
            token.ThrowIfCancellationRequested();
            var item = await repo.GetObjectAsync(id, token);
            return item?.Type is PackFile.ObjectType.Commit ? GitObjects.ParseCommit(item.Data) : null;
        }

        async Task AddParentsAsync(GitObjects.CommitObject commit)
        {
            if (commits.Count >= limit)
                return;

            foreach (var id in commit.ParentHashes)
            {
                if (seen.Add(id) && await ReadCommitAsync(id) is { } parent)
                    frontier.Enqueue((id, parent), (-parent.Committer.Timestamp.UtcTicks, id));
            }
        }

        static AgentWorkspaceCommit Describe(string id, GitObjects.CommitObject commit) =>
            new(id, commit.Message.Split('\n', 2)[0].TrimEnd('\r'), commit.Committer.Timestamp);
    }

    public static async Task<FileTree> ReadAsync(DirectoryInfo directory, string sha, CancellationToken token)
    {
        var id = CommitId(sha);
        using var repo = Open(directory);
        var item = await repo.GetObjectAsync(id, token);

        if (item?.Type is not PackFile.ObjectType.Commit)
            throw new ArgumentException("Git commit not found in the selected repository.");

        long length = 0;
        return await ReadTreeAsync(GitObjects.ParseCommit(item.Data).TreeHash, 0);

        async Task<FileTree> ReadTreeAsync(string hash, int depth)
        {
            token.ThrowIfCancellationRequested();

            if (depth >= WorkspaceArchive.SnapshotDepthLimit)
                throw new InvalidDataException("Git tree exceeds the snapshot nesting limit.");

            var tree = await repo.GetRequiredObjectAsync(hash, token);

            if (tree.Type is not PackFile.ObjectType.Tree)
                throw new InvalidDataException("Expected a Git tree object.");

            var entries = new List<(string name, FileTree component)>();

            foreach (var entry in GitObjects.ParseTree(tree.Data).Entries)
            {
                token.ThrowIfCancellationRequested();

                if (entry.Mode is "120000" or "160000" || WorkspaceArchive.IsGitMetadata(entry.Name))
                    continue;

                WorkspaceArchive.SafeRelativePath(entry.Name);

                if (entry.Name.Contains('/'))
                    throw new InvalidDataException("Invalid Git tree entry name.");

                if (entry.Mode is "40000" or "040000")
                    entries.Add((entry.Name, await ReadTreeAsync(entry.HashBase16, depth + 1)));

                else
                {
                    var blob = await repo.GetRequiredObjectAsync(entry.HashBase16, token);

                    if (blob.Type is not PackFile.ObjectType.Blob)
                        throw new InvalidDataException("Expected a Git blob object.");

                    WorkspaceArchive.CheckSize(ref length, blob.Data.Length);
                    entries.Add((entry.Name, FileTree.File(blob.Data)));
                }
            }

            return FileTree.NonSortedDirectory(entries);
        }
    }

    private static LocalGitRepository Open(DirectoryInfo directory)
    {
        if (!HasGitEntry(directory) || GitWorkingTree.Discover(directory.FullName) is null)
            throw new ArgumentException("The selected directory is not a Git worktree.");

        return LocalGitRepository.Open(directory.FullName);
    }

    private static bool HasGitEntry(DirectoryInfo directory)
    {
        var path = Path.Combine(directory.FullName, ".git");
        return Path.Exists(path) && !File.GetAttributes(path).HasFlag(FileAttributes.ReparsePoint);
    }

    private static string CommitId(string? id) =>
        id is { Length: 40 } && !id.AsSpan().ContainsAnyExcept("0123456789abcdefABCDEF")
        ?
        id.ToLowerInvariant()
        :
        throw new ArgumentException("Supply a full 40-character Git commit SHA.");
}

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
        return [.. matches];
    }

    public static async Task<AgentWorkspaceCommit[]> CommitsAsync(
        DirectoryInfo directory, string? from, int limit, CancellationToken token)
    {
        if (limit is < 1 or > CommitLimit)
            throw new ArgumentOutOfRangeException(nameof(limit), $"Request between 1 and {CommitLimit} commits.");

        RequireWorktree(directory);

        using var repo =
            LocalGitRepository.Open(
                directory.FullName,
                new LocalRepositoryOptions
                {
                    MaximumMaterializedObjectSize = WorkspaceArchive.SnapshotLimit
                },
                token);

        var start = from is null ? repo.ResolveHead() : GitObjectId.Parse(repo.ObjectFormat, from).Hex;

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

            return
                item?.Type is PackFile.ObjectType.Commit ? GitObjects.ParseCommit(item.Data, repo.ObjectFormat) : null;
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
        RequireWorktree(directory);

        var files =
            await GitCommitTree.ReadLocalAsync(
                directory.FullName,
                sha,
                name => WorkspaceArchive.IsGitMetadata(WorkspaceArchive.SafeRelativePath(name)),
                item => item.Entry.Mode is "100644" or "100755",
                WorkspaceArchive.SnapshotLimit,
                token,
                maximumDepth: WorkspaceArchive.SnapshotDepthLimit - 1);

        return FileTree.FromSetOfFilesWithStringPath(files);
    }

    private static void RequireWorktree(DirectoryInfo directory)
    {
        if (!HasGitEntry(directory) || GitWorkingTree.Discover(directory.FullName) is null)
            throw new ArgumentException("The selected directory is not a Git worktree.");
    }

    private static bool HasGitEntry(DirectoryInfo directory)
    {
        var path = Path.Combine(directory.FullName, ".git");
        return Path.Exists(path) && !File.GetAttributes(path).HasFlag(FileAttributes.ReparsePoint);
    }
}

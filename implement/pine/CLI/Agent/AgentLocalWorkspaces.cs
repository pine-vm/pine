using Pine.Core.Files;
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.CLI.Agent;

/// <summary>Source directory selected from the controller's configured workspace roots.</summary>
internal sealed record AgentLocalWorkspace(int RootId, string? RelativePath = null);

/// <summary>A root made available by the controller operator.</summary>
internal sealed record AgentLocalWorkspaceRoot(int Id, string Path);

/// <summary>Immediate subdirectories of the selected workspace directory.</summary>
internal sealed record AgentLocalWorkspaceDirectory(string[] Children);

internal interface IAgentLocalWorkspaces
{
    AgentLocalWorkspaceRoot[] Roots { get; }

    AgentLocalWorkspaceDirectory Browse(AgentLocalWorkspace source, CancellationToken token);

    Task<FileTree> ReadAsync(AgentLocalWorkspace source, CancellationToken token);

    AgentWorkspaceRepository[] Repositories(int rootId, CancellationToken token);

    Task<AgentWorkspaceCommit[]> CommitsAsync(
        int rootId,
        string? repository,
        string? from,
        int limit,
        CancellationToken token);

    Task<FileTree> ReadCommitAsync(AgentGitWorkspace source, CancellationToken token);
}

internal sealed class AgentLocalWorkspaces : IAgentLocalWorkspaces
{
    public AgentLocalWorkspaceRoot[] Roots { get; }

    public AgentLocalWorkspaces(IEnumerable<string> roots)
    {
        Roots =
            [
            .. roots.Select(path => Path.TrimEndingDirectorySeparator(Path.GetFullPath(path)))
            .Distinct(OperatingSystem.IsWindows() ? StringComparer.OrdinalIgnoreCase : StringComparer.Ordinal)
            .Select((path, id) => new AgentLocalWorkspaceRoot(id, path))
            ];

        foreach (var root in Roots)
            RequireDirectory(root.Path);
    }

    public AgentLocalWorkspaceDirectory Browse(AgentLocalWorkspace source, CancellationToken token)
    {
        var root = Resolve(source);
        var children = new List<string>();

        foreach (var child in root.EnumerateDirectories())
        {
            token.ThrowIfCancellationRequested();

            if (IsWorkspaceEntry(child) && IsSafeSegment(child.Name))
                children.Add(child.Name);
        }

        children.Sort(StringComparer.Ordinal);
        return new(children.ToArray());
    }

    public async Task<FileTree> ReadAsync(AgentLocalWorkspace source, CancellationToken token)
    {
        long length = 0;
        return await ReadDirectoryAsync(Resolve(source), 0);

        async Task<FileTree> ReadDirectoryAsync(DirectoryInfo directory, int depth)
        {
            if (depth >= WorkspaceArchive.SnapshotDepthLimit)
                throw new IOException("Workspace directory exceeds the snapshot nesting limit.");

            var nodes = new List<(string name, FileTree component)>();

            foreach (var entry in directory.EnumerateFileSystemInfos())
            {
                token.ThrowIfCancellationRequested();

                if (!IsWorkspaceEntry(entry))
                    continue;

                if (!IsSafeSegment(entry.Name))
                    throw new IOException("A workspace entry has an unsupported file name.");

                if (entry is DirectoryInfo child)
                    nodes.Add((entry.Name, await ReadDirectoryAsync(child, depth + 1)));

                else
                {
                    await using var file =
                        new FileStream(entry.FullName, FileMode.Open, FileAccess.Read, FileShare.Read, 4096, true);

                    WorkspaceArchive.CheckSize(ref length, file.Length);
                    var bytes = new byte[checked((int)file.Length)];
                    await file.ReadExactlyAsync(bytes, token);
                    nodes.Add((entry.Name, FileTree.File(bytes)));
                }
            }

            return FileTree.NonSortedDirectory(nodes);
        }
    }

    public AgentWorkspaceRepository[] Repositories(int rootId, CancellationToken token) =>
        AgentGitWorkspaces.Discover(Resolve(new(rootId)), token);

    public Task<AgentWorkspaceCommit[]> CommitsAsync(
        int rootId,
        string? repository,
        string? from,
        int limit,
        CancellationToken token) =>
        AgentGitWorkspaces.CommitsAsync(Resolve(new(rootId, repository)), from, limit, token);

    public Task<FileTree> ReadCommitAsync(AgentGitWorkspace source, CancellationToken token) =>
        AgentGitWorkspaces.ReadAsync(Resolve(new(source.RootId, source.RepositoryPath)), source.Commit, token);

    private DirectoryInfo Resolve(AgentLocalWorkspace source)
    {
        if (source.RootId < 0 || source.RootId >= Roots.Length)
            throw new ArgumentException("Unknown workspace root.");

        var directory = RequireDirectory(Roots[source.RootId].Path);

        if (string.IsNullOrEmpty(source.RelativePath))
            return directory;

        var segments = source.RelativePath.Split('/');

        if (segments.Length >= WorkspaceArchive.SnapshotDepthLimit)
            throw new ArgumentException("Workspace path is nested too deeply.");

        foreach (var segment in segments)
        {
            if (!IsSafeSegment(segment) || WorkspaceArchive.IsGitMetadata(segment))
                throw new ArgumentException("Select a relative subdirectory inside the workspace root.");

            directory = RequireDirectory(Path.Combine(directory.FullName, segment));
        }

        return directory;
    }

    private static DirectoryInfo RequireDirectory(string path)
    {
        var info = new DirectoryInfo(path);

        if (!info.Exists || info.Attributes.HasFlag(FileAttributes.ReparsePoint))
        {
            throw new ArgumentException(
                "The selected directory must exist and must not be a symbolic link or junction: " + path);
        }

        return info;
    }

    internal static bool IsWorkspaceEntry(FileSystemInfo entry) =>
        !WorkspaceArchive.IsGitMetadata(entry.Name) &&
        (entry.Attributes & (FileAttributes.ReparsePoint | FileAttributes.Device)) == 0;

    internal static bool IsSafeSegment(string name) =>
        name is not ("" or "." or "..") && !name.Contains('\\') &&
        name.IndexOfAny(Path.GetInvalidFileNameChars()) < 0 &&
        !(OperatingSystem.IsWindows() && (name.EndsWith('.') || name.EndsWith(' ')));
}

using Pine.Core.Files;
using Pine.Core.IO;
using System;
using System.IO;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.CLI.Agent;

internal sealed record WorkspaceSeed(string? SnapshotHash, string? GitBundleHash);

internal sealed record AgentExecResult(
    int? ExitCode, PineObjectStore.StoredObject Stdout, PineObjectStore.StoredObject Stderr, string? CaptureError);

internal interface IAgentTransport
{
    Task<IAgentEnvironment> StartAsync(
        Guid sessionId,
        WorkspaceSeed seed,
        AgentWorkerRequest worker,
        Func<string, CancellationToken, Task> confirmFingerprint,
        CancellationToken token);
}

internal interface IAgentEnvironment : IAsyncDisposable
{
    string Identity { get; }

    string ImageIdentity { get; }

    Task<AgentExecResult> ExecAsync(string[] arguments, CancellationToken token);

    Task<AgentExecResult> ApplyPatchAsync(string diff, CancellationToken token);

    Task<PineObjectStore.StoredObject> ReadFileAsync(string path, bool artifact, CancellationToken token);

    Task WriteFileAsync(string path, ReadOnlyMemory<byte> data, CancellationToken token);

    Task<AgentContainerProcesses> ListProcessesAsync(CancellationToken token);

    Task<FileTree> SnapshotAsync(string directory, bool stopContainer, CancellationToken token);
}

/// <summary>Docker process table, including the container's own supervisor processes.</summary>
internal sealed record AgentContainerProcesses(string[] Titles, string[][]? Processes);

internal sealed class AgentEnvironmentBusyException(string message) : IOException(message);

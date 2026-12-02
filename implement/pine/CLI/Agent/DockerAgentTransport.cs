using Pine.Core.Files;
using Pine.Core.IO;
using System;
using System.Buffers;
using System.Buffers.Binary;
using System.Collections.Generic;
using System.Formats.Tar;
using System.IO;
using System.IO.Pipelines;
using System.Linq;
using System.Net;
using System.Net.Http;
using System.Net.Http.Json;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.CLI.Agent;

internal sealed class DockerAgentTransport(HttpClient http, PineObjectStore objects, string image)
{
    private const string Api = "v1.44/";

    internal const int SessionSeconds = 4 * 60 * 60;

    internal const long Memory = 8L * 1024 * 1024 * 1024;

    internal const long NanoCpus = 4_000_000_000;

    internal const int PidsLimit = 1024;

    private PineObjectStore Objects => objects;

    public async Task<IAgentEnvironment> StartAsync(Guid sessionId, WorkspaceSeed seed, CancellationToken token)
    {
        var container = new Container(this, "pine-agent-" + sessionId.ToString("N"));

        try
        {
            using var created =
                await SendAsync(
                    HttpMethod.Post,
                    $"containers/create?name={container.Identity}",
                    JsonContent.Create(
                        new
                        {
                            Image = image,
                            Entrypoint = new[] { "/bin/sleep" },
                            Cmd = new[] { SessionSeconds.ToString(System.Globalization.CultureInfo.InvariantCulture) },
                            WorkingDir = "/",
                            Labels =
                            new System.Collections.Generic.Dictionary<string, string>
                            {
                                ["pine.agent.session"] =
                                sessionId.ToString()
                            },
                            HostConfig =
                            new
                            {
                                Init = true,
                                Memory,
                                NanoCpus,
                                PidsLimit,
                                NetworkMode = "none",
                                SecurityOpt = new[] { "no-new-privileges" }
                            }
                        }),
                    token);

            var identity =
                await created.Content.ReadFromJsonAsync<CreateResponse>(token)
                ?? throw new InvalidDataException("Docker create did not return a container ID.");

            container = new Container(this, identity.Id);

            using var started = await SendAsync(HttpMethod.Post, $"containers/{container.Identity}/start", null, token);
            using var inspected = await SendAsync(HttpMethod.Get, $"containers/{container.Identity}/json", null, token);

            var inspect =
                await inspected.Content.ReadFromJsonAsync<ContainerResponse>(token)
                ?? throw new InvalidDataException("Docker inspect did not return the image ID.");

            container.ImageIdentity = inspect.Image;
            await container.RequireAsync(["mkdir", "-p", "/workspace", "/artifacts"], token, "/", user: "0");

            if (seed.GitBundleHash is { } bundleHash)
            {
                await using var bundle = objects.OpenRead(bundleHash);

                await container.PutAsync(
                    "/tmp",
                    (target, ct) => WorkspaceArchive.WriteFileAsync(target, "pine-source.bundle", bundle, ct),
                    token);

                await container.RequireAsync(["git", "init", "-q"], token, "/workspace", user: "0");

                await container.RequireAsync(
                    [
                    "git",
                    "fetch",
                    "--no-tags",
                    "/tmp/pine-source.bundle",
                    "HEAD"
                    ],
                    token,
                    "/workspace",
                    user: "0");

                await container.RequireAsync(["git", "checkout", "--detach", "FETCH_HEAD"], token, "/workspace", user: "0");
                await container.RequireAsync(["rm", "/tmp/pine-source.bundle"], token, "/", user: "0");
            }

            if (seed.SnapshotHash is { } snapshot)
            {
                var tree = objects.LoadTree(snapshot, token);

                await container.PutAsync(
                    "/workspace",
                    (target, ct) => WorkspaceArchive.WriteTreeAsync(target, tree, ct),
                    token);
            }

            // Docker's archive endpoint extracts as root. Keep the workspace writable as the image user.
            await container.AssumeOwnershipAsync(token);
            await container.RecordSupervisorAsync(token);
            return container;
        }
        catch (Exception original)
        {
            try
            {
                await container.DisposeAsync();
            }
            catch (Exception cleanup)
            {
                throw new AggregateException("Docker setup and cleanup both failed.", original, cleanup);
            }

            throw;
        }
    }

    private async Task<HttpResponseMessage> SendAsync(
        HttpMethod method, string path, HttpContent? body, CancellationToken token, bool missingOk = false, bool unchangedOk = false)
    {
        using var request =
            new HttpRequestMessage(method, Api + path) { Content = body, Version = HttpVersion.Version11 };

        var response = await http.SendAsync(request, HttpCompletionOption.ResponseHeadersRead, token);

        if (response.IsSuccessStatusCode ||
            (missingOk && response.StatusCode is HttpStatusCode.NotFound) ||
            (unchangedOk && response.StatusCode is HttpStatusCode.NotModified))
        {
            return response;
        }

        using (response)
        {
            var error = await response.Content.ReadAsStringAsync(token);

            throw new HttpRequestException(
                $"Docker {method} {path.Split('?')[0]} returned {(int)response.StatusCode}: {error}",
                null,
                response.StatusCode);
        }
    }

    private sealed record CreateResponse(string Id);

    private sealed record ContainerResponse(string Image);

    private sealed record InspectResponse(bool Running, int? ExitCode);

    private sealed class Container(DockerAgentTransport owner, string id) : IAgentEnvironment
    {
        public string Identity => id;

        public string ImageIdentity { get; set; } = "";

        private readonly SemaphoreSlim _workspace = new(1);

        private readonly HashSet<string> _supervisorPids = new(StringComparer.Ordinal);

        private bool _stopped, _removed;

        public async Task RecordSupervisorAsync(CancellationToken token) =>
            _supervisorPids.UnionWith(ProcessIds(await ListProcessesAsync(token)));

        public async Task AssumeOwnershipAsync(CancellationToken token)
        {
            var uid = await RequireAsync(["id", "-u"], token, "/", user: null);
            var gid = await RequireAsync(["id", "-g"], token, "/", user: null);
            var user = (await ReadTextAsync(uid.Stdout.Hash, token)).Trim();
            var group = (await ReadTextAsync(gid.Stdout.Hash, token)).Trim();

            if (!uint.TryParse(user, out _) || !uint.TryParse(group, out _))
                throw new InvalidDataException("Docker image user did not report a numeric UID and GID.");

            await RequireAsync(["chown", "-R", user + ":" + group, "/workspace", "/artifacts"], token, "/", user: "0");
        }

        public async Task<AgentExecResult> RequireAsync(
            string[] args,
            CancellationToken token,
            string cwd,
            string? user)
        {
            var result = await ExecuteAsync(args, cwd, user, token);

            if (result.ExitCode is not 0 || result.CaptureError is not null)
            {
                throw new IOException(
                    $"Docker initialization command {args[0]} failed: " +
                    (result.CaptureError ?? await ReadTextAsync(result.Stderr.Hash, token)));
            }

            return result;
        }

        private async Task<string> ReadTextAsync(string hash, CancellationToken token)
        {
            await using var stream = owner.Objects.OpenRead(hash);
            using var reader = new StreamReader(stream);
            var buffer = new char[4096];
            var count = await reader.ReadBlockAsync(buffer, token);
            return new string(buffer, 0, count);
        }

        public async Task<AgentExecResult> ExecAsync(string[] arguments, CancellationToken token)
        {
            await _workspace.WaitAsync(token);

            try 
            {
                return await ExecuteAsync(arguments, "/workspace", null, token);
            }
            finally
            {
                _workspace.Release();
            }
        }

        private async Task<AgentExecResult> ExecuteAsync(
            string[] arguments,
            string cwd,
            string? user,
            CancellationToken token)
        {
            using var created =
                await owner.SendAsync(
                    HttpMethod.Post,
                    $"containers/{id}/exec",
                    JsonContent.Create(
                        new
                        {
                            AttachStdout = true,
                            AttachStderr = true,
                            AttachStdin = false,
                            Tty = false,
                            Cmd = arguments,
                            WorkingDir = cwd,
                            User = user ?? ""
                        }),
                    token);

            var exec =
                await created.Content.ReadFromJsonAsync<CreateResponse>(token)
                ?? throw new InvalidDataException("Docker exec did not return an ID.");

            using var started =
                await owner.SendAsync(
                    HttpMethod.Post,
                    $"exec/{exec.Id}/start",
                    JsonContent.Create(new { Detach = false, Tty = false }),
                    token);

            await using var output = await started.Content.ReadAsStreamAsync(token);

            var stdout = new Pipe();
            var stderr = new Pipe();
            var captureOut = DrainAsync(stdout.Reader);
            var captureErr = DrainAsync(stderr.Reader);
            string? captureError = null;
            var buffer = ArrayPool<byte>.Shared.Rent(64 * 1024);

            try
            {
                var frame = new byte[8];

                while (await output.ReadAsync(frame.AsMemory(0, 1), token) != 0)
                {
                    await output.ReadExactlyAsync(frame.AsMemory(1), token);
                    var remaining = BinaryPrimitives.ReadUInt32BigEndian(frame.AsSpan(4));

                    var destination =
                        frame[0] switch
                        {
                            1 => stdout.Writer,
                            2 => stderr.Writer,

                            _ =>
                            throw new IOException($"Unexpected Docker exec stream index: {frame[0]}.")
                        };

                    while (remaining > 0)
                    {
                        var count =
                            await output.ReadAsync(buffer.AsMemory(0, (int)Math.Min(remaining, buffer.Length)), token);

                        if (count is 0)
                            throw new EndOfStreamException("Docker exec stream ended inside a frame.");

                        if ((await destination.WriteAsync(buffer.AsMemory(0, count), token)).IsCompleted)
                            throw new IOException("Docker exec output could not be stored.");

                        remaining -= (uint)count;
                    }
                }
            }
            catch (Exception error) when (error is IOException or HttpRequestException)
            {
                captureError = error.Message;
            }
            catch (OperationCanceledException) when (token.IsCancellationRequested)
            {
                captureError = "Docker output capture was cancelled; the stored streams may be incomplete.";
            }
            finally
            {
                ArrayPool<byte>.Shared.Return(buffer);
                await stdout.Writer.CompleteAsync();
                await stderr.Writer.CompleteAsync();
                await Task.WhenAll(captureOut, captureErr);
            }

            InspectResponse? status = null;

            try
            {
                if (!token.IsCancellationRequested)
                {
                    using var inspect = await owner.SendAsync(HttpMethod.Get, $"exec/{exec.Id}/json", null, token);
                    status = await inspect.Content.ReadFromJsonAsync<InspectResponse>(token);
                }
            }
            catch (HttpRequestException error)
            {
                captureError = (captureError is null ? "" : captureError + " ") + error.Message;
            }
            catch (OperationCanceledException) when (token.IsCancellationRequested)
            {
                captureError ??= "Docker exit status collection was cancelled.";
            }

            return
                new(
                    status is { Running: false } ? status.ExitCode : null,
                    await captureOut,
                    await captureErr,
                    captureError ??
                    (status is { Running: false, ExitCode: not null }
                    ?
                    null
                    :
                    "Docker did not report a final exit code."));
        }

        private async Task<PineObjectStore.StoredObject> DrainAsync(PipeReader reader)
        {
            await using var stream = reader.AsStream(leaveOpen: true);

            try
            {
                return await owner.Objects.StoreAsync(stream);
            }
            finally
            {
                await reader.CompleteAsync();
            }
        }

        public async Task PutAsync(
            string directory,
            Func<Stream, CancellationToken, Task> writer,
            CancellationToken token)
        {
            using var response =
                await owner.SendAsync(
                    HttpMethod.Put,
                    ArchivePath(directory) + "&noOverwriteDirNonDir=true",
                    new TarContent(writer),
                    token);
        }

        public async Task WriteFileAsync(string path, ReadOnlyMemory<byte> data, CancellationToken token)
        {
            await _workspace.WaitAsync(token);

            try 
            {
                await WriteWorkspaceFileAsync(path, data, token);
            }
            finally
            {
                _workspace.Release();
            }
        }

        private async Task WriteWorkspaceFileAsync(string path, ReadOnlyMemory<byte> data, CancellationToken token)
        {
            path = WorkspaceArchive.SafeRelativePath(path);
            var split = path.LastIndexOf('/');
            var directory = split < 0 ? "/workspace" : "/workspace/" + path[..split];
            await using var content = new MemoryStream(data.ToArray(), writable: false);

            await PutAsync(
                directory,
                (stream, ct) => WorkspaceArchive.WriteFileAsync(stream, path[(split + 1)..], content, ct),
                token);

            await RequireAsync(
                [
                    "chown",
                    (await ReadTextAsync(
                        (await RequireAsync(["id", "-u"], token, "/", null)).Stdout.Hash,
                        token)).Trim(),
                    "/workspace/" + path
                ],
                token,
                "/",
                "0");
        }

        public async Task<PineObjectStore.StoredObject> ReadFileAsync(
            string path,
            bool artifact,
            CancellationToken token)
        {
            path = WorkspaceArchive.SafeRelativePath(path);

            using var response =
                await owner.SendAsync(
                    HttpMethod.Get,
                    ArchivePath((artifact ? "/artifacts/" : "/workspace/") + path),
                    null,
                    token);

            await using var stream = await response.Content.ReadAsStreamAsync(token);
            await using var reader = new TarReader(stream);
            var entry = await reader.GetNextEntryAsync(cancellationToken: token);

            if (entry is null || !WorkspaceArchive.IsRegular(entry))
                throw new IOException("Docker file export requires a regular file: " + path);

            return await owner.Objects.StoreAsync(entry.DataStream ?? Stream.Null, token);
        }

        public async Task<AgentContainerProcesses> ListProcessesAsync(CancellationToken token)
        {
            using var response = await owner.SendAsync(HttpMethod.Get, $"containers/{id}/top", null, token);

            return
                await response.Content.ReadFromJsonAsync<AgentContainerProcesses>(token)
                ?? throw new InvalidDataException("Docker did not return a process table.");
        }

        private static IEnumerable<string> ProcessIds(AgentContainerProcesses processes)
        {
            var index = Array.IndexOf(processes.Titles, "PID");

            if (index < 0)
                throw new InvalidDataException("Docker process table has no PID column.");

            return (processes.Processes ?? []).Select(row => row[index]);
        }

        public async Task<FileTree> SnapshotAsync(string directory, bool stopContainer, CancellationToken token)
        {
            if (stopContainer)
                await _workspace.WaitAsync(token);

            else if (!await _workspace.WaitAsync(0, token))
                throw new AgentEnvironmentBusyException("A workspace operation is running. Retry after it completes.");

            try
            {
                if (_stopped || _removed)
                    throw new AgentEnvironmentBusyException("The container is finishing or no longer available.");

                if (stopContainer)
                {
                    using var stopped =
                        await owner.SendAsync(HttpMethod.Post, $"containers/{id}/stop?t=10", null, token, unchangedOk: true);

                    _stopped = true;
                    return await ReadSnapshotAsync(directory, token);
                }

                token.ThrowIfCancellationRequested();
                using var pauseTimeout = new CancellationTokenSource(TimeSpan.FromSeconds(15));

                using var paused =
                    await owner.SendAsync(HttpMethod.Post, $"containers/{id}/pause", null, pauseTimeout.Token);

                try
                {
                    if (ProcessIds(await ListProcessesAsync(token)).Any(pid => !_supervisorPids.Contains(pid)))
                    {
                        throw new AgentEnvironmentBusyException(
                            "Workload processes are still present. Wait for them to exit before taking a snapshot.");
                    }

                    return await ReadSnapshotAsync(directory, token);
                }
                finally
                {
                    using var resumeTimeout = new CancellationTokenSource(TimeSpan.FromSeconds(15));

                    using var resumed =
                        await owner.SendAsync(HttpMethod.Post, $"containers/{id}/unpause", null, resumeTimeout.Token);
                }
            }
            finally
            {
                _workspace.Release();
            }
        }

        private async Task<FileTree> ReadSnapshotAsync(string directory, CancellationToken token)
        {
            var path = directory == "/" ? "/." : directory;
            using var response = await owner.SendAsync(HttpMethod.Get, ArchivePath(path), null, token);
            await using var stream = await response.Content.ReadAsStreamAsync(token);

            return
                await WorkspaceArchive.ReadTreeAsync(
                    stream,
                    directory == "/" ? null : directory.Split('/')[^1],
                    token,
                    skipSpecialFiles: true);
        }

        private string ArchivePath(string path) => $"containers/{id}/archive?path={Uri.EscapeDataString(path)}";

        public async ValueTask DisposeAsync()
        {
            using var timeout = new CancellationTokenSource(TimeSpan.FromSeconds(30));
            await _workspace.WaitAsync(timeout.Token);

            try
            {
                _removed = true;

                using var removed =
                    await owner.SendAsync(
                        HttpMethod.Delete,
                        $"containers/{id}?force=true&v=true",
                        null,
                        timeout.Token,
                        missingOk: true);
            }
            finally
            {
                _workspace.Release();
            }
        }
    }

    private sealed class TarContent(Func<Stream, CancellationToken, Task> write) : HttpContent
    {
        protected override Task SerializeToStreamAsync(Stream stream, TransportContext? context) =>
            SerializeToStreamAsync(stream, context, CancellationToken.None);

        protected override Task SerializeToStreamAsync(
            Stream stream,
            TransportContext? context,
            CancellationToken cancellationToken) =>
            write(stream, cancellationToken);

        protected override bool TryComputeLength(out long length)
        {
            length = 0;
            return false;
        }
    }
}

using Microsoft.Extensions.Hosting;
using Microsoft.Extensions.Logging;
using Pine.Core.Files;
using Pine.Core.IO;
using System;
using System.Buffers;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Diagnostics;
using System.IO;
using System.IO.Pipelines;
using System.Linq;
using System.Net.Http;
using System.Security.Cryptography;
using System.Text;
using System.Text.Json;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.CLI.Agent;

/// <summary>Starts a task using an optional canonical tree and/or a local Git bundle object.</summary>
internal sealed record CreateAgentSessionRequest(
    string Task, AgentWorkerRequest? Worker = null, string? SnapshotHash = null, string? GitBundleHash = null,
    AgentModelRequest? Model = null, Guid? WorkerProfileId = null, Guid? ProviderProfileId = null, string? ModelId = null,
    AgentLocalWorkspace? LocalWorkspace = null, Guid[]? AttachmentIds = null, AgentGitWorkspace? GitWorkspace = null);

/// <summary>Queues another task with optional uploaded attachments in an active session.</summary>
internal sealed record CreateAgentTaskRequest(string Task, Guid[]? AttachmentIds = null);

/// <summary>Identifies a queued task in the session journal.</summary>
internal sealed record AgentTaskResponse(Guid Id);

/// <summary>Records the intended inputs before the browser uploads workspace files.</summary>
internal sealed record AgentSessionIntent(CreateAgentSessionRequest Request, AgentUploadIntent? Snapshot = null, AgentUploadIntent? GitBundle = null);

/// <summary>Describes a selected workspace file without including its contents.</summary>
internal sealed record AgentUploadIntent(string Name, long Size);

/// <summary>Reports a browser-side failure before the session could start.</summary>
internal sealed record AgentPreparationFailure(string Stage, int? HttpStatus = null);

/// <summary>SSH connection details for one session. The password is never journaled.</summary>
internal sealed record AgentWorkerRequest(string Hostname, string Username, string Password, int Port = 22, string? Fingerprint = null)
{
    public override string ToString() => $"{Username}@{Hostname}";
}

/// <summary>Authorizes the displayed SSH host fingerprint for this session only.</summary>
internal sealed record ConfirmAgentWorkerRequest(string Fingerprint);

/// <summary>Identifies the durable journal for a coding session.</summary>
internal sealed record AgentSessionResponse(Guid Id);

/// <summary>Directory to capture; relative paths are resolved inside /workspace.</summary>
internal sealed record CreateAgentSnapshotRequest(string? Path = null);

/// <summary>Content address of a snapshot captured from the session container.</summary>
internal sealed record AgentSnapshotResponse(string Root, string Path);

internal interface IAgentSessions
{
    Guid RecordAttempt(string source, AgentSessionIntent? intent = null);

    bool Start(Guid id, CreateAgentSessionRequest request);

    AgentTaskResponse? EnqueueTask(Guid id, CreateAgentTaskRequest request);

    bool Exists(Guid id);

    bool FailPreparation(Guid id, string stage, string message, int? httpStatus = null);

    void RecordUpload(Guid id, string stage, string hash);

    Task<string> UploadSnapshotAsync(Stream archive, CancellationToken token);

    Task<string> UploadGitBundleAsync(PipeReader body, CancellationToken token);

    bool Stop(Guid id);

    bool ConfirmWorker(Guid id, string fingerprint);

    Task<AgentSessionList> ListAsync(IReadOnlyCollection<string> matchingTags, CancellationToken token);

    Task<IReadOnlyList<JsonElement>?> EventsAsync(Guid id, long after, bool wait, CancellationToken token);

    Stream? OpenArtifact(Guid id, string hash);

    FileTree? FinalWorkspace(Guid id, CancellationToken token);

    Task<AgentContainerProcesses> ListProcessesAsync(Guid id, CancellationToken token);

    Task<AgentSnapshotResponse> SnapshotAsync(Guid id, CreateAgentSnapshotRequest request, CancellationToken token);

    FileTree? ReadSnapshot(Guid id, string hash, CancellationToken token);
}

internal sealed record AgentSessionList(Guid[] Ids, string ETag, bool NotModified);

internal sealed class AgentSessions(
    IAgentTransport transport,
    IAgentModel model,
    PineObjectStore objects,
    string journals,
    IHostApplicationLifetime lifetime,
    ILogger<AgentSessions> logger,
    IAgentConnections? connections = null,
    IAgentLocalWorkspaces? localWorkspaces = null,
    IAgentAttachments? attachments = null) : IAgentSessions
{
    private readonly ConcurrentDictionary<Guid, ActiveSession> _running = new();

    private readonly ConcurrentDictionary<Guid, AgentJournal> _journal = new();

    private readonly AgentChangeSignal _sessionsChanged = new();

    public Guid RecordAttempt(string source, AgentSessionIntent? intent = null)
    {
        var id = Guid.NewGuid();
        var journal = AgentJournal.Create(journals, id, DateTimeOffset.UtcNow);

        journal.Add(
            "session.start_attempt",
            new
            {
                Source = source,
                ControllerVersion = PineCliCommand.AppVersionId,
                Intent = intent is null ? null : DescribeIntent(intent)
            });

        _journal[id] = journal;
        _sessionsChanged.Notify();
        logger.LogInformation("Session start attempt {SessionId} recorded at {JournalPath}", id, journal.FilePath);
        return id;
    }

    public bool FailPreparation(Guid id, string stage, string message, int? httpStatus = null)
    {
        var journal = GetJournal(id);

        if (journal is null ||
            !journal.TryCompletePreparation(
                "session.error",
                new { Stage = stage, Message = message, HttpStatus = httpStatus }))
        {
            return false;
        }

        journal.Add("session.finished", new { Status = "failed" });
        return true;
    }

    public void RecordUpload(Guid id, string stage, string hash) =>
        GetJournal(id)?.TryCompletePreparation("workspace.uploaded", new { Stage = stage, Hash = hash });

    public bool Start(Guid id, CreateAgentSessionRequest request)
    {
        var journal = GetJournal(id);

        if (journal is null || !journal.TryCompletePreparation("session.validating", DescribeIntent(new(request))))
            return false;

        try
        {
            var task = PrepareTask(request.Task, request.AttachmentIds);

            if (request.WorkerProfileId is not null || request.ProviderProfileId is not null)
            {
                if (connections is null)
                    throw new ArgumentException("Connection profiles are not available.");

                if (request.WorkerProfileId is { } workerId)
                {
                    if (request.Worker is not null)
                        throw new ArgumentException("Select either a worker profile or direct SSH credentials.");

                    request = request with { Worker = connections.Worker(workerId) };
                }

                if (request.ProviderProfileId is { } providerId)
                {
                    if (request.Model is not null)
                        throw new ArgumentException("Select either a provider profile or a direct model target.");

                    request = request with { Model = connections.Provider(providerId, request.ModelId) };
                }
            }

            var worker = request.Worker;

            if (worker is null || string.IsNullOrWhiteSpace(worker.Username) ||
                Uri.CheckHostName(worker.Hostname) == UriHostNameType.Unknown || worker.Port is < 1 or > 65535 ||
                string.IsNullOrEmpty(worker.Password) || worker.Password.IndexOfAny(['\r', '\n', '\0']) >= 0)
            {
                throw new ArgumentException("Supply an SSH hostname, username, and single-line password.");
            }

            var seed = new WorkspaceSeed(request.SnapshotHash, request.GitBundleHash);

            if ((request.LocalWorkspace is not null || request.GitWorkspace is not null) &&
                (localWorkspaces is null || seed.SnapshotHash is not null ||
                (request.LocalWorkspace is not null && request.GitWorkspace is not null)))
            {
                throw new ArgumentException(
                    "Select one workspace source: a Git commit, local directory, or snapshot.");
            }

            var target = request.Model is null ? AgentModelTarget.Default : AgentModelTarget.Parse(request.Model);
            CheckObject(seed.SnapshotHash, "snapshot");
            CheckObject(seed.GitBundleHash, "Git bundle");
            journal.Add("session.started", DescribeIntent(new(request)));
            var active = new ActiveSession();
            _running[id] = active;

            _ =
                Task.Run(
                    () => RunAsync(
                        id,
                        task,
                        seed,
                        request.LocalWorkspace,
                        request.GitWorkspace,
                        worker,
                        target,
                        journal,
                        active));

            return true;
        }
        catch (ArgumentException error)
        {
            journal.Add("session.error", new { Stage = "validation", Message = Redact(error.Message, request) });
            journal.Add("session.finished", new { Status = "failed" });
            throw;
        }

        void CheckObject(string? hash, string name)
        {
            if (hash is null)
                return;

            try
            {
                using var file = objects.OpenRead(hash);
            }
            catch (Exception error) when (error is FileNotFoundException or DirectoryNotFoundException or ArgumentException)
            {
                throw new ArgumentException($"The supplied {name} object is missing or its hash is invalid.");
            }
        }
    }

    public bool Exists(Guid id) => GetJournal(id) is not null;

    public AgentTaskResponse? EnqueueTask(Guid id, CreateAgentTaskRequest request)
    {
        if (!_running.TryGetValue(id, out var active) || GetJournal(id) is not { } journal)
            return null;

        var task = PrepareTask(request.Task, request.AttachmentIds);
        return active.Enqueue(task, journal) ? new AgentTaskResponse(task.Id) : null;
    }

    private QueuedTask PrepareTask(string text, Guid[]? attachmentIds)
    {
        if (string.IsNullOrWhiteSpace(text) || text.Length > 64_000)
            throw new ArgumentException("Supply task text no longer than 64,000 characters.");

        if (attachmentIds is { Length: > AgentAttachments.TaskAttachmentLimit })
        {
            throw new ArgumentException(
                $"A task can reference at most {AgentAttachments.TaskAttachmentLimit} attachments.");
        }

        var files =
            (attachmentIds ?? []).Distinct().Select(
                id =>
                attachments?.Find(id) ?? throw new ArgumentException($"Attachment {id} was not found.")).ToArray();

        if (files.Where(IsInlineImage).Sum(file => file.Length) > 2L * AgentAttachments.UploadLimit)
            throw new ArgumentException("Inline task images cannot exceed 16 MiB combined.");

        return new(Guid.NewGuid(), text, files);
    }

    private static bool IsInlineImage(AgentAttachmentResponse file) =>
        file.Length > 0 && file.MediaType is ("image/png" or "image/jpeg" or "image/webp" or "image/gif");

    private static object DescribeIntent(AgentSessionIntent intent)
    {
        var request = intent.Request;
        string? Safe(string? value) => value is null ? null : Redact(value, request);

        object? Upload(AgentUploadIntent? upload) =>
            upload is null ? null : new { Name = Safe(upload.Name), upload.Size };

        var endpoint =
            request.Model is { } model &&
            Uri.TryCreate(model.Endpoint, UriKind.Absolute, out var uri) && (uri.Scheme is "http" or "https")
            ?
            Safe(uri.GetComponents(UriComponents.SchemeAndServer | UriComponents.Path, UriFormat.UriEscaped))
            :
            null;

        return
            new
            {
                Task = Safe(request.Task),
                request.AttachmentIds,
                ControllerVersion = PineCliCommand.AppVersionId,
                request.WorkerProfileId,
                request.ProviderProfileId,
                ModelId = Safe(request.ModelId),
                Worker =
                request.Worker is { } worker
                ?
                new
                {
                    Hostname = Safe(worker.Hostname),
                    Username = Safe(worker.Username),
                    worker.Port,
                    Fingerprint = Safe(worker.Fingerprint),
                    PasswordProvided = !string.IsNullOrEmpty(worker.Password)
                }
                :
                null,
                Model =
                new
                {
                    Endpoint =
                    string.IsNullOrWhiteSpace(request.Model?.Endpoint) ? AgentModelTarget.DefaultEndpoint : endpoint,
                    Id = request.Model is null ? AgentModelTarget.Default.Id : Safe(request.Model.Id),
                    ApiKeyProvided = !string.IsNullOrEmpty(request.Model?.ApiKey)
                },
                Seed = new { SnapshotHash = Safe(request.SnapshotHash), GitBundleHash = Safe(request.GitBundleHash) },
                SnapshotUpload = Upload(intent.Snapshot),
                GitBundleUpload = Upload(intent.GitBundle),
                LocalWorkspace =
                request.LocalWorkspace is { } source
                ?
                new { source.RootId, RelativePath = Safe(source.RelativePath) }
                :
                null,
                GitWorkspace =
                request.GitWorkspace is { } git
                ?
                new
                {
                    git.RootId,
                    RepositoryPath = Safe(git.RepositoryPath),
                    Commit = Safe(git.Commit)
                }
                :
                null
            };
    }

    private static string Redact(string value, CreateAgentSessionRequest request)
    {
        foreach (var secret in new[] { request.Worker?.Password, request.Model?.ApiKey }.OfType<string>()
            .Where(secret => secret.Length > 0).OrderByDescending(secret => secret.Length))
        {
            value = value.Replace(secret, "[redacted]", StringComparison.Ordinal);
        }

        return value;
    }

    public async Task<string> UploadSnapshotAsync(Stream archive, CancellationToken token) =>
        objects.StoreTree(await WorkspaceArchive.ReadTreeAsync(archive, root: null, token), token);

    public async Task<string> UploadGitBundleAsync(PipeReader body, CancellationToken token)
    {
        const int HeaderLength = 16;
        var read = await body.ReadAtLeastAsync(HeaderLength, token);
        var buffer = read.Buffer;
        var header = new byte[HeaderLength];

        try
        {
            if (buffer.Length < HeaderLength)
                throw new InvalidDataException("Expected a Git bundle header.");

            buffer.Slice(0, HeaderLength).CopyTo(header);

            if (!header.AsSpan().SequenceEqual("# v2 git bundle\n"u8) &&
                !header.AsSpan().SequenceEqual("# v3 git bundle\n"u8))
            {
                throw new InvalidDataException("Expected a Git bundle v2 or v3 header.");
            }
        }
        finally
        {
            body.AdvanceTo(buffer.Start, buffer.GetPosition(Math.Min(buffer.Length, HeaderLength)));
        }

        using var stream = body.AsStream(leaveOpen: true);
        return (await objects.StoreAsync(stream, token)).Hash;
    }

    public async Task<AgentSessionList> ListAsync(IReadOnlyCollection<string> matchingTags, CancellationToken token)
    {
        var changed = _sessionsChanged.Observe();
        var list = ReadList();

        if (!list.NotModified)
            return list;

        await AgentChangeSignal.WaitAsync(changed, token);
        return ReadList();

        AgentSessionList ReadList()
        {
            token.ThrowIfCancellationRequested();
            var ids = AgentJournal.List(journals);
            var hash = SHA256.HashData(System.Runtime.InteropServices.MemoryMarshal.AsBytes(ids.AsSpan()));
            var tag = $"\"{Convert.ToHexStringLower(hash)}\"";
            return new(ids, tag, matchingTags.Contains(tag) || matchingTags.Contains("*"));
        }
    }

    public bool Stop(Guid id) =>
        _running.TryGetValue(id, out var session) && GetJournal(id) is { } journal && session.Stop(journal);

    public bool ConfirmWorker(Guid id, string fingerprint) =>
        _running.TryGetValue(id, out var session) && GetJournal(id) is { } journal &&
        session.ConfirmWorker(fingerprint, journal);

    public async Task<IReadOnlyList<JsonElement>?> EventsAsync(Guid id, long after, bool wait, CancellationToken token)
    {
        token.ThrowIfCancellationRequested();
        var journal = GetJournal(id);

        if (journal is null)
            return null;

        var changed = journal.ObserveChange();
        var events = journal.Read();

        if (wait && events is { Count: > 0 } &&
            events[^1].GetProperty("seq").GetInt64() <= after &&
            events[^1].GetProperty("type").GetString() is not "session.finished")
        {
            await AgentChangeSignal.WaitAsync(changed, token);
            events = journal.Read();
        }

        return events?.Where(item => item.GetProperty("seq").GetInt64() > after).ToArray();
    }

    public Stream? OpenArtifact(Guid id, string hash) =>
        GetJournal(id)?.FindArtifact(hash) is not null ? objects.OpenRead(hash) : null;

    public FileTree? FinalWorkspace(Guid id, CancellationToken token)
    {
        var snapshot =
            GetJournal(id)?.Read()?.LastOrDefault(item => item.GetProperty("type").GetString() == "workspace.snapshot");

        return
            snapshot is { ValueKind: JsonValueKind.Object } &&
            snapshot.Value.GetProperty("data").GetProperty("root").GetString() is { } hash
            ?
            objects.LoadTree(hash, token)
            :
            null;
    }

    public Task<AgentContainerProcesses> ListProcessesAsync(Guid id, CancellationToken token) =>
        RequireEnvironment(id).ListProcessesAsync(token);

    public async Task<AgentSnapshotResponse> SnapshotAsync(
        Guid id,
        CreateAgentSnapshotRequest request,
        CancellationToken token)
    {
        var directory =
            request.Path switch
            {
                null or "" or "." => "/workspace",
                "/" => "/",
                { } path when path.StartsWith('/') => "/" + WorkspaceArchive.SafeRelativePath(path[1..]),
                { } path => "/workspace/" + WorkspaceArchive.SafeRelativePath(path)
            };

        if (!_running.TryGetValue(id, out var active) || active.Environment is not { } environment)
            throw NoLiveContainer();

        using var timeout = CancellationTokenSource.CreateLinkedTokenSource(token);
        timeout.CancelAfter(TimeSpan.FromMinutes(2));
        FileTree tree;

        try 
        {
            tree = await environment.SnapshotAsync(directory, stopContainer: false, timeout.Token);
        }
        catch (OperationCanceledException error) when (!token.IsCancellationRequested && timeout.IsCancellationRequested)
        {
            throw new TimeoutException("Timed out capturing the Docker directory.", error);
        }

        var snapshot = new AgentSnapshotResponse(objects.StoreTree(tree, token), directory);

        if (!active.RecordCheckpoint(environment, GetJournal(id)!, snapshot))
            throw new AgentEnvironmentBusyException("The session finished while the checkpoint was being saved.");

        return snapshot;
    }

    public FileTree? ReadSnapshot(Guid id, string hash, CancellationToken token) =>
        GetJournal(id)?.Read()?.Any(item => item.GetProperty("type").GetString() is "workspace.checkpoint" or "workspace.snapshot" &&
            item.GetProperty("data").TryGetProperty("root", out var root) && root.GetString() == hash) == true
        ?
        objects.LoadTree(hash, token)
        :
        null;

    private IAgentEnvironment RequireEnvironment(Guid id) =>
        _running.TryGetValue(id, out var active) && active.Environment is { } environment
        ?
        environment
        :
        throw NoLiveContainer();

    private static AgentEnvironmentBusyException NoLiveContainer() => new("This session has no live Docker container.");

    private AgentJournal? GetJournal(Guid id) =>
        _journal.TryGetValue(id, out var journal)
        ?
        journal
        :
        AgentJournal.Find(journals, id) is { } existing ? _journal.GetOrAdd(id, existing) : null;

    private async Task RunAsync(
        Guid id,
        QueuedTask task,
        WorkspaceSeed seed,
        AgentLocalWorkspace? localWorkspace,
        AgentGitWorkspace? gitWorkspace,
        AgentWorkerRequest worker,
        AgentModelTarget target,
        AgentJournal journal,
        ActiveSession active)
    {
        var started = Stopwatch.StartNew();
        using var limit = new CancellationTokenSource(TimeSpan.FromSeconds(DockerAgentTransport.SessionSeconds));

        using var linked =
            CancellationTokenSource.CreateLinkedTokenSource(limit.Token, active.Token, lifetime.ApplicationStopping);

        var token = linked.Token;
        var attempt = Guid.NewGuid();
        IAgentEnvironment? environment = null;
        var status = "completed";
        var stage = "model_credentials";

        try
        {
            target = target with { ApiKey = target.ResolveApiKey() };

            if (localWorkspaces is not null && (localWorkspace is not null || gitWorkspace is not null))
            {
                stage = "workspace_import";

                var tree =
                    gitWorkspace is not null
                    ?
                    await localWorkspaces.ReadCommitAsync(gitWorkspace, token)
                    :
                    await localWorkspaces.ReadAsync(localWorkspace!, token);

                var hash = objects.StoreTree(tree, token);
                seed = seed with { SnapshotHash = hash };

                journal.Add(
                    "workspace.imported",
                    new { Source = localWorkspace, Git = gitWorkspace, Root = hash },
                    attempt: attempt);
            }

            stage = "environment_setup";
            journal.Add("environment.starting", new { }, attempt: attempt);

            environment =
                await transport.StartAsync(
                    id,
                    seed,
                    worker,
                    (fingerprint, ct) => active.WaitForTrustAsync(fingerprint, journal, ct),
                    token);

            active.SetEnvironment(environment);

            journal.Add(
                "environment.started",
                new
                {
                    environment.Identity,
                    environment.ImageIdentity,
                    DockerAgentTransport.Memory,
                    DockerAgentTransport.NanoCpus,
                    DockerAgentTransport.PidsLimit,
                    DockerAgentTransport.SessionSeconds
                },
                attempt: attempt);

            stage = "agent_run";
            var input = new List<JsonElement>();
            var availableAttachments = new Dictionary<Guid, AgentAttachmentResponse>();
            var turn = 0;
            QueuedTask? current = task;

            while (current is not null)
            {
                token.ThrowIfCancellationRequested();
                journal.Add("task.started", new { TaskId = current.Id, AttachmentIds = current.AttachmentIds });

                foreach (var attachment in current.Attachments)
                    availableAttachments.TryAdd(attachment.Id, attachment);

                input.Add(await MakeTaskInputAsync(current, token));

                turn =
                    await AgentLoopAsync(
                        input,
                        turn,
                        seed,
                        environment,
                        target,
                        journal,
                        current.Id,
                        availableAttachments,
                        token);

                journal.Add("task.finished", new { TaskId = current.Id });
                current = active.TakeNextOrClose();
            }

            stage = "workspace_export";
            active.SetEnvironment(null);

            var snapshot =
                objects.StoreTree(await environment.SnapshotAsync("/workspace", stopContainer: true, token), token);

            journal.Add("workspace.snapshot", new { Root = snapshot });
        }
        catch (OperationCanceledException) when (token.IsCancellationRequested)
        {
            status = limit.IsCancellationRequested ? "timed_out" : "cancelled";
        }
        catch (Exception error)
        {
            status = "failed";
            var message = error.Message.Replace(worker.Password, "[redacted]", StringComparison.Ordinal);

            if (!string.IsNullOrEmpty(target.ApiKey))
                message = message.Replace(target.ApiKey, "[redacted]", StringComparison.Ordinal);

            logger.LogError("Agent session {SessionId} failed ({Error}): {Message}", id, error.GetType().Name, message);

            journal.Add(
                "session.error",
                new { Stage = stage, Error = error.GetType().Name, Message = message },
                attempt: attempt);
        }
        finally
        {
            active.SetEnvironment(null);

            foreach (var pending in active.CloseAndDiscard())
                journal.Add("task.skipped", new { TaskId = pending.Id, SessionStatus = status });

            if (environment is not null)
            {
                try
                {
                    await environment.DisposeAsync();
                    journal.Add("environment.removed", new { environment.Identity }, attempt: attempt);
                }
                catch (Exception error)
                {
                    status = "cleanup_failed";
                    logger.LogError(error, "Failed to clean up agent session {SessionId}", id);

                    journal.Add(
                        "environment.cleanup_failed",
                        new { environment.Identity, error.Message },
                        attempt: attempt);
                }
            }

            active.Finish();
            _running.TryRemove(id, out _);
            journal.Add("session.finished", new { Status = status, DurationMs = started.ElapsedMilliseconds });
        }
    }

    private async Task<JsonElement> MakeTaskInputAsync(QueuedTask task, CancellationToken token)
    {
        if (task.Attachments.Length == 0)
            return JsonSerializer.SerializeToElement(new { role = "user", content = task.Text });

        var content = new List<object> { new { type = "input_text", text = task.Text } };

        foreach (var file in task.Attachments)
        {
            var descriptor = new { file.Id, file.OriginalFilename, file.MediaType, file.Length };

            content.Add(
                new { type = "input_text", text = "User attachment: " + JsonSerializer.Serialize(descriptor, AgentJournal.Json) });

            if (IsInlineImage(file))
            {
                await using var stream = objects.OpenRead(file.Hash);
                var bytes = new byte[checked((int)file.Length)];
                await stream.ReadExactlyAsync(bytes, token);

                content.Add(
                    new
                    {
                        type = "input_image",
                        detail = "auto",
                        image_url = $"data:{file.MediaType};base64,{Convert.ToBase64String(bytes)}"
                    });
            }
        }

        return JsonSerializer.SerializeToElement(new { role = "user", content });
    }

    private async Task<int> AgentLoopAsync(
        List<JsonElement> input,
        int turn,
        WorkspaceSeed seed,
        IAgentEnvironment environment,
        AgentModelTarget target,
        AgentJournal journal,
        Guid taskId,
        IReadOnlyDictionary<Guid, AgentAttachmentResponse> availableAttachments,
        CancellationToken token)
    {
        for (var step = 0; step < 32; ++step)
        {
            ++turn;

            var request =
                AgentProtocol.BuildRequest(
                    target,
                    input,
                    seed.GitBundleHash is not null,
                    availableAttachments.Count > 0);

            using var requestStream = new MemoryStream(request, writable: false);
            var requestObject = await objects.StoreAsync(requestStream, token);

            journal.Add(
                "model.request",
                new { TaskId = taskId, Endpoint = target.Endpoint, Model = target.Id, Object = requestObject },
                turn);

            RecordArtifact(journal, "model-request.json", requestObject, turn);
            var started = Stopwatch.StartNew();
            var response = await model.RespondAsync(target, request, token);
            var responseObject = await StoreTextAsync(response.GetRawText(), token);

            journal.Add(
                "model.response",
                new
                {
                    Object = responseObject,
                    DurationMs = started.ElapsedMilliseconds,
                    Usage = response.TryGetProperty("usage", out var usage) ? (JsonElement?)usage : null
                },
                turn);

            RecordArtifact(journal, "model-response.json", responseObject, turn);

            if (response.TryGetProperty("status", out var status) && status.GetString() is not "completed")
                throw new InvalidDataException("Model response did not complete: " + status.GetString());

            var output = response.GetProperty("output").EnumerateArray().ToArray();
            input.AddRange(output);
            var calls = 0;

            foreach (var item in output)
            {
                if (item.GetProperty("type").GetString() is "function_call")
                {
                    ++calls;

                    var call =
                        item.GetProperty("call_id").GetString() ??
                        throw new InvalidDataException("Missing model call ID.");

                    var name =
                        item.GetProperty("name").GetString() ??
                        throw new InvalidDataException("Missing model tool name.");

                    var arguments =
                        item.GetProperty("arguments").GetString() ??
                        throw new InvalidDataException("Missing model tool arguments.");

                    var result =
                        await RunToolAsync(environment, name, arguments, journal, turn, call, availableAttachments, token);

                    input.Add(
                        JsonSerializer.SerializeToElement(
                            new { type = "function_call_output", call_id = call, output = result }));
                }
                else if (item.GetProperty("type").GetString() is "message")
                {
                    foreach (var part in item.GetProperty("content").EnumerateArray())
                    {
                        if (part.GetProperty("type").GetString() is "output_text")
                            journal.Add("assistant.message", new { Text = part.GetProperty("text").GetString() }, turn);
                    }
                }
            }

            if (calls == 0)
                return turn;
        }

        throw new InvalidOperationException("Task reached the 32-turn model budget.");
    }

    private async Task<string> RunToolAsync(
        IAgentEnvironment environment,
        string name,
        string arguments,
        AgentJournal journal,
        int turn,
        string call,
        IReadOnlyDictionary<Guid, AgentAttachmentResponse> availableAttachments,
        CancellationToken token)
    {
        var attempt = Guid.NewGuid();
        var started = Stopwatch.StartNew();

        journal.Add(
            "tool.started",
            new { Name = name, Arguments = arguments, WorkingDirectory = "/workspace" },
            turn,
            call,
            attempt);

        try
        {
            using var json = JsonDocument.Parse(arguments);
            var data = json.RootElement;

            object result =
                name switch
                {
                    "exec" => await ExecAsync(ParseArgv(data), token),

                    "list" =>
                    await ExecAsync(
                        [
                        "ls",
                        "-la",
                        "--",
                        Text("path") is "." ? "." : WorkspaceArchive.SafeRelativePath(Text("path"))
                        ],
                        token),

                    "read" => await ReadAsync(Text("path"), artifact: false),
                    "read_attachment" => await ReadAttachmentAsync(Text("id")),
                    "write" => await WriteAsync(Text("path"), Text("content")),
                    "apply_patch" => await ApplyAsync(Text("diff")),
                    "export_artifact" => await ReadAsync(Text("path"), artifact: true),

                    _ =>
                    throw new ArgumentException("Unknown tool: " + name)
                };

            journal.Add(
                "tool.finished",
                new { Result = result, DurationMs = started.ElapsedMilliseconds },
                turn,
                call,
                attempt);

            return JsonSerializer.Serialize(result, AgentJournal.Json);

            string Text(string field) =>
                data.GetProperty(field).GetString() ?? throw new ArgumentException("Missing " + field);

            async Task<object> ReadAttachmentAsync(string id)
            {
                if (!Guid.TryParse(id, out var key) || !availableAttachments.TryGetValue(key, out var file))
                    throw new ArgumentException("This attachment is not referenced by a task in this session.");

                if (!data.TryGetProperty("offset", out var value) || value.ValueKind != JsonValueKind.Number ||
                    !value.TryGetInt64(out var offset) || offset < 0 || offset > file.Length)
                {
                    throw new ArgumentException("Attachment offset is outside the stored content.");
                }

                await using var stream = objects.OpenRead(file.Hash);
                stream.Position = offset;
                var bytes = new byte[(int)Math.Min(8192, file.Length - offset)];
                await stream.ReadExactlyAsync(bytes, token);

                var isText =
                    file.MediaType.StartsWith("text/", StringComparison.Ordinal) ||
                    file.MediaType == "application/json";

                return
                    new
                    {
                        file.MediaType,
                        ByteOffset = offset,
                        NextOffset = offset + bytes.Length,
                        HasMore = offset + bytes.Length < file.Length,
                        Encoding = isText ? "utf-8" : "base64",
                        Content = isText ? Encoding.UTF8.GetString(bytes) : Convert.ToBase64String(bytes)
                    };
            }

            async Task<object> ExecAsync(string[] argv, CancellationToken ct)
            {
                var command = await environment.ExecAsync(argv, ct);
                RecordArtifact(journal, "stdout", command.Stdout, turn, call, attempt);
                RecordArtifact(journal, "stderr", command.Stderr, turn, call, attempt);

                if (token.IsCancellationRequested && command.CaptureError is { } captureError)
                    journal.Add("tool.capture_incomplete", new { Error = captureError }, turn, call, attempt);

                ct.ThrowIfCancellationRequested();

                return
                    new
                    {
                        command.ExitCode,
                        command.CaptureError,
                        Stdout = await PreviewAsync(command.Stdout, ct),
                        Stderr = await PreviewAsync(command.Stderr, ct)
                    };
            }

            async Task<object> ReadAsync(string path, bool artifact)
            {
                var file = await environment.ReadFileAsync(path, artifact, token);
                RecordArtifact(journal, path, file, turn, call, attempt);
                return artifact ? new { Path = path, Object = file } : await PreviewAsync(file, token);
            }

            async Task<object> WriteAsync(string path, string content)
            {
                await environment.WriteFileAsync(path, Encoding.UTF8.GetBytes(content), token);
                return new { Path = path, Written = true };
            }

            async Task<object> ApplyAsync(string diff)
            {
                var temporary = ".pine-patch-" + attempt.ToString("N");
                await environment.WriteFileAsync(temporary, Encoding.UTF8.GetBytes(diff), token);

                try
                {
                    return await ExecAsync(["git", "apply", "--", temporary], token);
                }
                finally
                {
                    var cleanup = await environment.ExecAsync(["rm", "-f", "--", temporary], token);

                    if (cleanup.ExitCode is not 0 || cleanup.CaptureError is not null)
                    {
                        journal.Add(
                            "tool.cleanup_failed",
                            new { Path = temporary, cleanup.ExitCode, cleanup.CaptureError },
                            turn,
                            call,
                            attempt);
                    }
                }
            }
        }
        catch (OperationCanceledException) when (token.IsCancellationRequested)
        {
            journal.Add("tool.interrupted", new { OutputMayBeIncomplete = true }, turn, call, attempt);
            throw;
        }
        catch (Exception error) when (error is JsonException or IOException or HttpRequestException or
            ArgumentException or KeyNotFoundException or InvalidOperationException)
        {
            journal.Add(
                "tool.failed",
                new { Error = error.GetType().Name, error.Message, DurationMs = started.ElapsedMilliseconds },
                turn,
                call,
                attempt);

            return JsonSerializer.Serialize(new { Error = error.Message }, AgentJournal.Json);
        }
    }

    private static string[] ParseArgv(JsonElement data)
    {
        var args =
            data.GetProperty("argv").EnumerateArray().Select(
                arg => arg.GetString() ??
                    throw new ArgumentException("Null values are not valid argv entries.")).ToArray();

        if (args.Length == 0 || string.IsNullOrWhiteSpace(args[0]))
            throw new ArgumentException("exec requires a nonempty argv vector.");

        return args;
    }

    private async Task<object> PreviewAsync(PineObjectStore.StoredObject file, CancellationToken token)
    {
        await using var stream = objects.OpenRead(file.Hash);
        var bytes = new byte[(int)Math.Min(file.Length, 8 * 1024)];
        await stream.ReadExactlyAsync(bytes, token);

        return
            new { Object = file, Text = Encoding.UTF8.GetString(bytes), ByteOffset = 0, BytesShown = bytes.Length, Truncated = bytes.Length < file.Length };
    }

    private async Task<PineObjectStore.StoredObject> StoreTextAsync(string text, CancellationToken token)
    {
        using var stream = new MemoryStream(Encoding.UTF8.GetBytes(text), writable: false);
        return await objects.StoreAsync(stream, token);
    }

    private static void RecordArtifact(
        AgentJournal journal, string name, PineObjectStore.StoredObject blob, int? turn, string? call = null, Guid? attempt = null) =>
        journal.Add("artifact", new { Name = name, Object = blob }, turn, call, attempt);

    private sealed record QueuedTask(Guid Id, string Text, AgentAttachmentResponse[] Attachments)
    {
        public Guid[] AttachmentIds => [.. Attachments.Select(file => file.Id)];
    }

    private sealed class ActiveSession
    {
        private readonly object _gate = new();

        private readonly CancellationTokenSource _stop = new();

        private readonly TaskCompletionSource _approval = new(TaskCreationOptions.RunContinuationsAsynchronously);

        private string? _fingerprint;

        private bool _finished;

        private readonly Queue<QueuedTask> _tasks = new();

        private bool _acceptingTasks = true;

        private IAgentEnvironment? _environment;

        public IAgentEnvironment? Environment => Volatile.Read(ref _environment);

        public void SetEnvironment(IAgentEnvironment? environment)
        {
            lock (_gate)
            {
                Volatile.Write(ref _environment, environment);
            }
        }

        public bool RecordCheckpoint(
            IAgentEnvironment environment,
            AgentJournal journal,
            AgentSnapshotResponse snapshot)
        {
            lock (_gate)
            {
                if (!ReferenceEquals(_environment, environment))
                    return false;

                journal.Add("workspace.checkpoint", snapshot);
                return true;
            }
        }

        public CancellationToken Token => _stop.Token;

        public bool Enqueue(QueuedTask task, AgentJournal journal)
        {
            lock (_gate)
            {
                if (!_acceptingTasks || _finished || _stop.IsCancellationRequested || _tasks.Count >= 16)
                    return false;

                journal.Add(
                    "task.queued",
                    new { TaskId = task.Id, Task = task.Text, AttachmentIds = task.AttachmentIds });

                _tasks.Enqueue(task);
                return true;
            }
        }

        public QueuedTask? TakeNextOrClose()
        {
            lock (_gate)
            {
                if (_tasks.TryDequeue(out var task))
                    return task;

                _acceptingTasks = false;
                return null;
            }
        }

        public QueuedTask[] CloseAndDiscard()
        {
            lock (_gate)
            {
                _acceptingTasks = false;
                var pending = _tasks.ToArray();
                _tasks.Clear();
                return pending;
            }
        }

        public Task WaitForTrustAsync(string fingerprint, AgentJournal journal, CancellationToken token)
        {
            lock (_gate)
            {
                token.ThrowIfCancellationRequested();
                _fingerprint = fingerprint;
                journal.Add("worker.trust_required", new { Fingerprint = fingerprint });
            }

            return _approval.Task.WaitAsync(token);
        }

        public bool ConfirmWorker(string fingerprint, AgentJournal journal)
        {
            lock (_gate)
            {
                if (_finished || _stop.IsCancellationRequested || _fingerprint is null || _fingerprint != fingerprint)
                    return false;

                _fingerprint = null;
                journal.Add("worker.trusted", new { Fingerprint = fingerprint });
                _approval.SetResult();
                return true;
            }
        }

        public bool Stop(AgentJournal journal)
        {
            lock (_gate)
            {
                if (_finished || _stop.IsCancellationRequested)
                    return false;

                journal.Add("session.stop_requested", new { });
                _stop.Cancel();
                return true;
            }
        }

        public void Finish()
        {
            lock (_gate)
            {
                _finished = true;
                _stop.Dispose();
            }
        }
    }
}

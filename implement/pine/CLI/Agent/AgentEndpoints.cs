using Microsoft.AspNetCore.Builder;
using Microsoft.AspNetCore.Http;
using Microsoft.AspNetCore.Http.HttpResults;
using Microsoft.AspNetCore.Mvc;
using Microsoft.AspNetCore.Routing;
using Microsoft.Net.Http.Headers;
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Net;
using System.Net.Http;
using System.Text.Json;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.CLI.Agent;

internal static class AgentEndpoints
{
    public static void MapLocalWorkspaces(this WebApplication app)
    {
        var group = app.MapGroup("/api/workspaces/local");

        group.MapGet(
            "/",
            (IAgentLocalWorkspaces workspaces, CancellationToken token) =>
            {
                token.ThrowIfCancellationRequested();
                return TypedResults.Ok(workspaces.Roots);
            }).WithSummary("List configured controller workspace roots");

        group.MapGet(
            "/{id:int}",
            Results<Ok<AgentLocalWorkspaceDirectory>, ProblemHttpResult> (
            int id, string? path, IAgentLocalWorkspaces workspaces, CancellationToken token) =>
            {
                token.ThrowIfCancellationRequested();

                try
                {
                    return TypedResults.Ok(workspaces.Browse(new(id, path), token));
                }
                catch (ArgumentException)
                {
                    return
                        TypedResults.Problem(title: "Invalid workspace directory.", statusCode: 400);
                }
                catch (UnauthorizedAccessException)
                {
                    return
                        TypedResults.Problem(title: "Workspace directory is not readable.", statusCode: 403);
                }
                catch (DirectoryNotFoundException)
                {
                    return
                        TypedResults.Problem(title: "Workspace directory no longer exists.", statusCode: 404);
                }
            }).WithSummary("Browse immediate subdirectories under a configured workspace root");

        group.MapGet(
            "/{id:int}/repositories",
            Results<Ok<AgentWorkspaceRepository[]>, ProblemHttpResult> (
            int id, IAgentLocalWorkspaces workspaces, CancellationToken token) =>
            {
                try
                {
                    return TypedResults.Ok(workspaces.Repositories(id, token));
                }
                catch (Exception error) when (error is ArgumentException or IOException or UnauthorizedAccessException or GitCore.IGitContextException)
                {
                    return
                        TypedResults.Problem(
                            title: "Could not discover Git repositories.",
                            detail: error.Message,
                            statusCode: 400);
                }
            }).WithSummary("Discover Git repositories below a configured workspace root");

        group.MapGet(
            "/{id:int}/commits",
            async Task<Results<Ok<AgentWorkspaceCommit[]>, ProblemHttpResult>> (
            int id, string? repository, string? from, int? limit, IAgentLocalWorkspaces workspaces, CancellationToken token) =>
            {
                try
                {
                    return
                        TypedResults.Ok(
                            await workspaces.CommitsAsync(
                                id,
                                repository,
                                from,
                                limit ?? AgentGitWorkspaces.CommitPageSize,
                                token));
                }
                catch (Exception error) when (error is ArgumentException or IOException or UnauthorizedAccessException or GitCore.IGitContextException)
                {
                    return
                        TypedResults.Problem(
                            title: "Could not read Git commit history.",
                            detail: error.Message,
                            statusCode: 400);
                }
            }).WithSummary("List recent commits from HEAD or a specified SHA, ten by default");
    }

    private const long UploadLimit = 528L * 1024 * 1024;

    private const string TarType = "application/x-tar";

    private const string BundleType = "application/octet-stream";

    /// <summary>The content address to pass to the session creation API.</summary>
    internal sealed record WorkspaceUploadResponse(string Hash);

    public static void MapAgent(this WebApplication app)
    {
        app.MapGet("/", (CancellationToken _) => TypedResults.Content(s_page, "text/html; charset=utf-8"))
            .ExcludeFromDescription();

        app.MapPost(
            "/api/workspaces/snapshots",
            (HttpRequest request, Guid? sessionId, IAgentSessions service, CancellationToken token) =>
            UploadAsync(
                request,
                TarType,
                service,
                sessionId,
                "snapshot_upload",
                () => service.UploadSnapshotAsync(request.Body, token)))
            .WithMetadata(new RequestSizeLimitAttribute(UploadLimit))
            .WithSummary("Store a workspace tar archive as a canonical Pine snapshot");

        app.MapPost(
            "/api/workspaces/git-bundles",
            (HttpRequest request, Guid? sessionId, IAgentSessions service, CancellationToken token) =>
            UploadAsync(
                request,
                BundleType,
                service,
                sessionId,
                "git_bundle_upload",
                () => service.UploadGitBundleAsync(request.BodyReader, token)))
            .WithMetadata(new RequestSizeLimitAttribute(UploadLimit))
            .WithSummary("Store a Git bundle for initializing a workspace");

        var sessions = app.MapGroup("/api/sessions");

        sessions.MapGet(
            "/",
            async Task<Results<Ok<Guid[]>, StatusCodeHttpResult>> (
            HttpContext context, IAgentSessions service, CancellationToken token) =>
            {
                var matchingTags =
                    context.Request.GetTypedHeaders().IfNoneMatch.Select(tag => tag.Tag.Value ?? "").ToArray();

                var list = await service.ListAsync(matchingTags, token);
                context.Response.Headers.ETag = list.ETag;

                return
                    list.NotModified
                    ?
                    TypedResults.StatusCode(StatusCodes.Status304NotModified)
                    :
                    TypedResults.Ok(list.Ids);
            }).WithSummary("List recorded sessions, waiting up to ten seconds if the supplied ETag still matches")
            .Produces(StatusCodes.Status304NotModified);

        sessions.MapPost(
            "/",
            async Task<Results<Created<AgentSessionResponse>, ProblemHttpResult>> (
            HttpRequest request, IAgentSessions service, CancellationToken token) =>
            {
                var id = service.RecordAttempt("api");
                return await StartAsync(request, service, id, token);
            }).WithSummary("Record a session attempt and start it from an optional snapshot and Git bundle");

        sessions.MapPost(
            "/attempts",
            async Task<Results<Created<AgentSessionResponse>, ProblemHttpResult>> (
            HttpRequest request, IAgentSessions service, CancellationToken token) =>
            {
                AgentSessionIntent? intent;

                try
                {
                    intent = await request.ReadFromJsonAsync<AgentSessionIntent>(token);
                }
                catch (Exception error) when (error is JsonException or InvalidOperationException or OperationCanceledException or IOException)
                {
                    intent = null;
                }

                var id = service.RecordAttempt("browser", intent is { Request: not null } ? intent : null);

                if (intent?.Request is null)
                {
                    service.FailPreparation(id, "request", "Could not read the session intent.");
                    return StartProblem(request, id, 400, "Invalid session intent.");
                }

                return TypedResults.Created($"/api/sessions/{id}", new AgentSessionResponse(id));
            }).WithSummary("Record session intent before preparing browser uploads");

        sessions.MapPost(
            "/{id:guid}/start",
            (
            Guid id, HttpRequest request, IAgentSessions service, CancellationToken token) =>
            StartAsync(request, service, id, token)).WithSummary("Start a previously recorded session attempt");

        sessions.MapPost(
            "/{id:guid}/preparation-failure",
            Results<Accepted, Conflict, ProblemHttpResult> (
            Guid id, AgentPreparationFailure failure, IAgentSessions service, CancellationToken token) =>
            {
                token.ThrowIfCancellationRequested();

                var message =
                    failure.Stage switch
                    {
                        "snapshot_upload" => "Could not upload the selected workspace snapshot.",
                        "git_bundle_upload" => "Could not upload the selected Git bundle.",

                        "conflicting_inputs" =>
                        "Both a file and a stored object hash were supplied for the same workspace input.",

                        "start_request" => "The browser could not deliver the session start request.",
                        "workspace_selection" => "The initial workspace selection is incomplete.",

                        _ =>
                        null
                    };

                if (message is null)
                    return TypedResults.Problem(title: "Invalid preparation stage.", statusCode: 400);

                return
                    service.FailPreparation(id, failure.Stage, message, failure.HttpStatus)
                    ?
                    TypedResults.Accepted($"/api/sessions/{id}")
                    :
                    TypedResults.Conflict();
            }).WithSummary("Finish a recorded attempt when an input could not be prepared");

        sessions.MapGet(
            "/{id:guid}",
            async Task<Results<Ok<IReadOnlyList<JsonElement>>, NotFound>> (
            Guid id, long? after, bool? wait, IAgentSessions service, CancellationToken token) =>
            {
                token.ThrowIfCancellationRequested();

                return
                    await service.EventsAsync(id, after ?? 0, wait == true, token) is { } events
                    ?
                    TypedResults.Ok(events)
                    :
                    TypedResults.NotFound();
            }).WithSummary("Read journal entries after a sequence number, optionally waiting up to ten seconds");

        sessions.MapPost(
            "/{id:guid}/stop",
            Results<Accepted, NotFound> (
            Guid id, IAgentSessions service, CancellationToken token) =>
            {
                token.ThrowIfCancellationRequested();
                return service.Stop(id) ? TypedResults.Accepted($"/api/sessions/{id}") : TypedResults.NotFound();
            }).WithSummary("Request cancellation of a running session");

        sessions.MapPost(
            "/{id:guid}/tasks",
            Results<Accepted<AgentTaskResponse>, ProblemHttpResult> (
            Guid id, CreateAgentTaskRequest request, IAgentSessions service, CancellationToken token) =>
            {
                token.ThrowIfCancellationRequested();

                if (!service.Exists(id))
                    return TypedResults.Problem(title: "Session not found.", statusCode: 404);

                try
                {
                    return
                        service.EnqueueTask(id, request) is { } queued
                        ?
                        TypedResults.Accepted($"/api/sessions/{id}", queued)
                        :
                        TypedResults.Problem(title: "The session is not accepting more tasks.", statusCode: 409);
                }
                catch (ArgumentException error)
                {
                    return TypedResults.Problem(title: error.Message, statusCode: 400);
                }
            }).WithSummary("Queue a task and attachment references in a running session");

        sessions.MapPost(
            "/{id:guid}/trust-worker",
            Results<Accepted, Conflict> (
            Guid id, ConfirmAgentWorkerRequest request, IAgentSessions service, CancellationToken token) =>
            {
                token.ThrowIfCancellationRequested();

                return
                    service.ConfirmWorker(id, request.Fingerprint)
                    ?
                    TypedResults.Accepted($"/api/sessions/{id}")
                    :
                    TypedResults.Conflict();
            }).WithSummary("Confirm the exact SSH host fingerprint shown in the session journal");

        sessions.MapGet(
            "/{id:guid}/artifacts/{hash}",
            Results<FileStreamHttpResult, NotFound> (
            Guid id, string hash, IAgentSessions service, CancellationToken token) =>
            {
                token.ThrowIfCancellationRequested();

                return
                    service.OpenArtifact(id, hash) is { } file
                    ?
                    TypedResults.File(file, "application/octet-stream", hash, enableRangeProcessing: true)
                    :
                    TypedResults.NotFound();
            }).WithSummary("Download an object referenced by this session");

        sessions.MapGet(
            "/{id:guid}/processes",
            async Task<Results<Ok<AgentContainerProcesses>, ProblemHttpResult>> (
            Guid id, IAgentSessions service, CancellationToken token) =>
            {
                if (!service.Exists(id))
                    return TypedResults.Problem(title: "Session not found.", statusCode: 404);

                try
                {
                    return TypedResults.Ok(await service.ListProcessesAsync(id, token));
                }
                catch (Exception error) when (error is AgentEnvironmentBusyException or HttpRequestException)
                {
                    return EnvironmentProblem(error);
                }
            }).WithSummary("List all processes in the live session Docker container");

        sessions.MapPost(
            "/{id:guid}/snapshots",
            async Task<Results<Created<AgentSnapshotResponse>, ProblemHttpResult>> (
            Guid id, CreateAgentSnapshotRequest request, IAgentSessions service, CancellationToken token) =>
            {
                if (!service.Exists(id))
                    return TypedResults.Problem(title: "Session not found.", statusCode: 404);

                try
                {
                    var snapshot = await service.SnapshotAsync(id, request, token);
                    return TypedResults.Created($"/api/sessions/{id}/snapshots/{snapshot.Root}", snapshot);
                }
                catch (Exception error) when (error is ArgumentException or AgentEnvironmentBusyException or
                HttpRequestException or InvalidDataException or TimeoutException)
                {
                    return EnvironmentProblem(error);
                }
            })
            .WithSummary("Capture a directory when the container has no workload processes");

        sessions.MapGet(
            "/{id:guid}/snapshots/{hash}",
            Results<PushStreamHttpResult, NotFound> (
            Guid id, string hash, IAgentSessions service, CancellationToken token) =>
            {
                token.ThrowIfCancellationRequested();

                return
                    service.ReadSnapshot(id, hash, token) is { } tree
                    ?
                    TypedResults.Stream(
                        output => WorkspaceArchive.WriteTreeAsync(output, tree, token),
                        "application/x-tar",
                        "snapshot.tar")
                    :
                    TypedResults.NotFound();
            }).WithSummary("Download a previously stored snapshot as a tar archive");

        sessions.MapGet(
            "/{id:guid}/workspace",
            Results<PushStreamHttpResult, NotFound> (
            Guid id, IAgentSessions service, CancellationToken token) =>
            {
                token.ThrowIfCancellationRequested();

                return
                    service.FinalWorkspace(id, token) is { } workspace
                    ?
                    TypedResults.Stream(
                        output => WorkspaceArchive.WriteTreeAsync(output, workspace, token),
                        "application/x-tar",
                        "workspace.tar")
                    :
                    TypedResults.NotFound();
            }).WithSummary("Download the final workspace as a tar archive");
    }

    private static ProblemHttpResult EnvironmentProblem(Exception error) =>
        error switch
        {
            AgentEnvironmentBusyException => TypedResults.Problem(title: error.Message, statusCode: 409),
            ArgumentException or InvalidDataException => TypedResults.Problem(title: error.Message, statusCode: 400),

            HttpRequestException { StatusCode: HttpStatusCode.NotFound } =>
            TypedResults.Problem(title: "The container or directory was not found.", statusCode: 404),

            TimeoutException => TypedResults.Problem(title: error.Message, statusCode: 504),

            _ =>
            TypedResults.Problem(title: "Docker could not complete the request.", statusCode: 502)
        };

    private static async Task<Results<Created<AgentSessionResponse>, ProblemHttpResult>> StartAsync(
        HttpRequest request, IAgentSessions service, Guid id, CancellationToken token)
    {
        CreateAgentSessionRequest? input;

        try
        {
            input = await request.ReadFromJsonAsync<CreateAgentSessionRequest>(token);
        }
        catch (Exception error) when (error is JsonException or InvalidOperationException or OperationCanceledException or IOException)
        {
            input = null;
        }

        if (input is null)
        {
            service.FailPreparation(id, "request", "Could not read the session start request.");
            return StartProblem(request, id, 400, "Invalid session start request.");
        }

        try
        {
            return
                service.Start(id, input)
                ?
                TypedResults.Created($"/api/sessions/{id}", new AgentSessionResponse(id))
                :
                StartProblem(request, id, 409, "Session is not awaiting a start.");
        }
        catch (ArgumentException)
        {
            return StartProblem(request, id, 400, "Session inputs failed validation. See the session journal.");
        }
    }

    private static ProblemHttpResult StartProblem(HttpRequest request, Guid id, int status, string title)
    {
        request.HttpContext.Response.Headers.Location = $"/api/sessions/{id}";

        return
            TypedResults.Problem(
                title: title,
                statusCode: status,
                extensions: new Dictionary<string, object?> { ["sessionId"] = id });
    }

    private static async Task<Results<Ok<WorkspaceUploadResponse>, ProblemHttpResult>> UploadAsync(
        HttpRequest request, string contentType, IAgentSessions service, Guid? sessionId, string stage, Func<Task<string>> store)
    {
        if (!MediaTypeHeaderValue.TryParse(request.ContentType, out var mediaType) ||
            !string.Equals(mediaType.MediaType.Value, contentType, StringComparison.OrdinalIgnoreCase))
        {
            return Failure($"Expected {contentType}.", 415);
        }

        if (request.ContentLength is 0 or > UploadLimit)
        {
            return Failure("Invalid workspace upload size.", request.ContentLength == 0 ? 400 : 413);
        }

        try
        {
            var hash = await store();

            if (sessionId is { } id)
                service.RecordUpload(id, stage, hash);

            return TypedResults.Ok(new WorkspaceUploadResponse(hash));
        }
        catch (Exception error) when (error is InvalidDataException or EndOfStreamException)
        {
            return Failure("Invalid workspace upload.", 400, error.Message);
        }
        catch (BadHttpRequestException error)
        {
            return Failure("The server rejected the workspace request body.", error.StatusCode);
        }
        catch (OperationCanceledException)
        {
            if (sessionId is { } id)
                service.FailPreparation(id, stage, "The workspace upload was interrupted.");

            throw;
        }
        catch (IOException)
        {
            if (sessionId is { } id)
                service.FailPreparation(id, stage, "Could not read or store the workspace upload.", 500);

            throw;
        }

        ProblemHttpResult Failure(string reason, int status, string? detail = null)
        {
            if (sessionId is { } id)
                service.FailPreparation(id, stage, reason, status);

            return TypedResults.Problem(title: reason, detail: detail, statusCode: status);
        }
    }

    private static readonly string s_page =
        $$$"""
        <!doctype html>
        <html lang="en"><meta charset="utf-8"><meta name="viewport" content="width=device-width">
        <title>Pine Sessions</title>
        <style>
        body{max-width:70rem;margin:2rem auto;padding:0 1rem;font:1rem system-ui}textarea{width:100%;min-height:8rem}
        pre{white-space:pre-wrap;overflow-wrap:anywhere}li{margin:.5rem 0}#error{color:#a22}
        </style>
        <h1>Pine Sessions</h1>
        <p><a href="/connections">Manage connections</a></p>
        <form id="task-form" novalidate>
        <label for="task">Task</label><textarea id="task" required></textarea>
        <p><label>SSH worker profile <select id="worker-profile"><option value="">Enter SSH details below</option></select></label>
        <label>Model provider profile <select id="provider-profile"><option value="">Use OpenAI defaults or enter a target below</option></select></label></p>
        <div id="direct-worker">
        <p><label>Worker hostname <input id="host" required></label>
        <label>SSH username <input id="user" autocomplete="username" required></label>
        <label>SSH password <input id="password" type="password" autocomplete="current-password" required></label></p>
        </div>
        <p><label id="direct-endpoint">Model endpoint (blank uses OpenAI) <input id="model-endpoint" placeholder="https://api.openai.com/v1/"></label>
        <label>Model ID at that endpoint <input id="model-id" list="session-models" placeholder="gpt-5-mini"></label>
        <datalist id="session-models"><option value="gpt-6.2-sol"></datalist>
        <label id="direct-model-key">Endpoint API key <input id="model-key" type="password" autocomplete="off"></label></p>
        <fieldset>
          <legend>Initial workspace</legend>
          <label>Source <select id="workspace-source">
            <option value="git">Git commit (recommended)</option>
            <option value="local">Current directory contents</option>
            <option value="snapshot">Stored snapshot or tar upload</option>
            <option value="empty" selected>Empty workspace</option>
          </select></label>
          <div id="snapshot-source" hidden>
            <label>Snapshot hash <input id="snapshot"></label>
            <label>or upload a workspace tar <input type="file" id="snapshot-file" accept=".tar"></label>
          </div>
          <div id="local-workspace" hidden>
          <label>Workspace root <select id="workspace-root"><option value="">Select a root</option></select></label>
          <div id="git-browser" hidden>
            <label>Git repository <select id="workspace-repository"></select></label>
            <label>Commit <select id="workspace-commit"></select></label>
            <button type="button" id="workspace-commits-more" hidden
              data-page-size="{{{AgentGitWorkspaces.CommitPageSize}}}" data-limit="{{{AgentGitWorkspaces.CommitLimit}}}">Show 10 more commits</button>
            <label>Or enter a full commit SHA <input id="workspace-commit-sha"></label>
          </div>
          <div id="workspace-browser" hidden>
            <p>Selected directory: <output id="workspace-path"></output></p>
            <button type="button" id="workspace-up">Parent directory</button>
            <label>Open subdirectory <select id="workspace-subdirectory"></select></label>
          </div>
          </div>
        </fieldset>
        <label>Git bundle hash <input id="bundle"></label>
        <label>or upload a Git bundle <input type="file" id="bundle-file" accept=".bundle"></label>
        <button>Start session</button>
        </form>
        <p><label>Session <select id="sessions"><option value="">Select a session</option></select></label>
        <button id="stop" type="button">Request stop</button></p>
        <p id="error" role="alert"></p><ol id="timeline"></ol>
        <script>
        const get = id => document.getElementById(id);
        const base = '/api/sessions';
        let current = '', timelineRequest;
        const headers = {'Content-Type':'application/json','X-Pine-Agent':'1'};
        let connectionProfiles = [];
        let workspacePath = '';
        let workspaceRequest = 0, commitRequest = 0;
        const moreCommits = get('workspace-commits-more');
        const commitPageSize = Number(moreCommits.dataset.pageSize), maxCommits = Number(moreCommits.dataset.limit);
        let displayedCommitLimit = commitPageSize;
        async function request(url, options) {
            const response = await fetch(url, options);
            if (!response.ok && response.status !== 304) {
                const error = new Error(await response.text() || response.statusText);
                error.httpStatus = response.status;
                throw error;
            }
            return response;
        }
        function select(id) {
            timelineRequest?.abort();
            current = id; get('sessions').value = id; get('timeline').replaceChildren(); get('error').textContent = '';
            if (id) {
                timelineRequest = new AbortController();
                poll(id, timelineRequest.signal);
            }
        }
        function addSession(id) {
            if (![...get('sessions').options].some(o => o.value === id)) get('sessions').add(new Option(id, id));
        }
        function fail(error) { get('error').textContent = error.message; }
        function modelChoices() {
            const provider = connectionProfiles.find(profile => profile.id === get('provider-profile').value);
            const endpoint = (provider?.target ?? get('model-endpoint').value).trim().replace(/\/+$/, '');
            const models = new Set(provider?.testStatus === 'passed' ? provider.lastTest?.modelIds ?? [] : []);
            if (!endpoint || endpoint === 'https://api.openai.com/v1') models.add('gpt-6.2-sol');
            get('session-models').replaceChildren(...[...models].map(id => new Option(id)));
        }
        async function renderWorkspace() {
            const generation = ++workspaceRequest;
            ++commitRequest;
            const root = get('workspace-root').value, path = workspacePath, mode = get('workspace-source').value;
            get('local-workspace').hidden = mode !== 'git' && mode !== 'local';
            get('snapshot-source').hidden = mode !== 'snapshot';
            get('git-browser').hidden = !(root && mode === 'git');
            get('workspace-browser').hidden = !(root && mode === 'local');
            if (!root || get('local-workspace').hidden) return;
            if (mode === 'git') {
                const repos = get('workspace-repository');
                repos.replaceChildren(new Option('Searching...', ''));
                get('workspace-commit').replaceChildren();
                get('workspace-commit-sha').value = '';
                moreCommits.hidden = true;
                try {
                    const matches = await (await request('/api/workspaces/local/' + root + '/repositories')).json();
                    if (generation !== workspaceRequest) return;
                    repos.replaceChildren(new Option(matches.length ? 'Select a repository' : 'No repositories found', ''));
                    for (const repo of matches) repos.add(new Option(repo.path || '(workspace root)', repo.path || '.'));
                    if (matches.length === 1) {
                        repos.selectedIndex = 1;
                        renderCommits();
                    }
                } catch (error) { if (generation === workspaceRequest) fail(error); }
                return;
            }
            get('workspace-path').textContent = path || '/';
            get('workspace-up').disabled = !path;
            const children = get('workspace-subdirectory');
            children.replaceChildren(new Option('Select a subdirectory', ''));
            try {
                const url = '/api/workspaces/local/' + encodeURIComponent(root) + '?path=' + encodeURIComponent(path);
                const directory = await (await request(url)).json();
                if (generation === workspaceRequest)
                    directory.children.forEach(name => children.add(new Option(name, name)));
            } catch (error) { fail(error); }
        }
        async function renderCommits(expand = false) {
            const generation = ++commitRequest;
            const root = get('workspace-root').value, repo = get('workspace-repository').value;
            const commits = get('workspace-commit');
            const selected = expand ? commits.value : '';
            const limit = expand ? Math.min(displayedCommitLimit + commitPageSize, maxCommits) : commitPageSize;
            if (!expand) {
                displayedCommitLimit = commitPageSize;
                get('workspace-commit-sha').value = '';
                commits.replaceChildren(new Option(repo ? 'Loading commits...' : 'Select a repository first', ''));
                moreCommits.hidden = true;
            }
            if (!repo) return;
            moreCommits.disabled = true;
            try {
                const url = '/api/workspaces/local/' + root + '/commits?repository=' +
                    encodeURIComponent(repo === '.' ? '' : repo) + '&limit=' + limit;
                const items = await (await request(url)).json();
                if (generation !== commitRequest) return;
                commits.replaceChildren(new Option(items.length ? 'Select a commit' : 'No commits found', ''));
                items.forEach(item => commits.add(new Option(item.id.slice(0, 10) + '  ' + item.subject, item.id)));
                if (items.some(item => item.id === selected)) commits.value = selected;
                else if (items.length) commits.selectedIndex = 1;
                displayedCommitLimit = limit;
                moreCommits.hidden = items.length < limit || limit >= maxCommits;
            } catch (error) { if (generation === commitRequest) fail(error); }
            finally { if (generation === commitRequest) moreCommits.disabled = false; }
        }
        get('workspace-source').onchange = renderWorkspace;
        get('workspace-repository').onchange = () => renderCommits();
        moreCommits.onclick = () => renderCommits(true);
        get('workspace-commit').onchange = () => { get('workspace-commit-sha').value = ''; };
        get('workspace-root').onchange = () => { workspacePath = ''; renderWorkspace(); };
        get('workspace-up').onclick = () => {
            workspacePath = workspacePath.split('/').slice(0, -1).join('/');
            renderWorkspace();
        };
        get('workspace-subdirectory').onchange = event => {
            if (!event.target.value) return;
            workspacePath = [workspacePath, event.target.value].filter(Boolean).join('/');
            renderWorkspace();
        };
        request('/api/workspaces/local/').then(response => response.json()).then(roots => {
            roots.forEach(root => get('workspace-root').add(new Option(root.path, root.id)));
            get('workspace-source').options[0].disabled = !roots.length;
            get('workspace-source').options[1].disabled = !roots.length;
            if (roots.length) get('workspace-source').value = 'git';
            renderWorkspace();
        }).catch(fail);
        get('model-endpoint').addEventListener('input', modelChoices);
        get('worker-profile').onchange = () => {
            get('direct-worker').hidden = !!get('worker-profile').value;
            if (get('direct-worker').hidden) get('password').value = '';
        };
        get('provider-profile').onchange = () => {
            const provider = connectionProfiles.find(profile => profile.id === get('provider-profile').value);
            get('direct-endpoint').hidden = get('direct-model-key').hidden = !!provider;
            get('model-id').value = provider?.modelId ?? '';
            get('model-id').placeholder = provider ? 'Model ID at this provider' : 'gpt-5-mini';
            if (provider) get('model-key').value = '';
            modelChoices();
        };
        request('/api/connections/').then(response => response.json()).then(profiles => {
            connectionProfiles = profiles;
            profiles.forEach(profile => get(profile.kind === 'ssh' ? 'worker-profile' : 'provider-profile')
                .add(new Option(profile.name, profile.id)));
        }).catch(fail);
        const post = (url, body) => request(url, {method:'POST', headers, body:JSON.stringify(body)});
        const fileInfo = file => file ? {name:file.name, size:file.size} : null;
        async function upload(session, file, route, type) {
            const result = await request('/api/workspaces/' + route + '?sessionId=' + session, {
                method:'POST', headers:{...headers, 'Content-Type':type}, body:file
            });
            return (await result.json()).hash;
        }
        get('sessions').onchange = e => select(e.target.value);
        get('task-form').onsubmit = async e => {
            e.preventDefault();
            const button = e.submitter || get('task-form').querySelector('button');
            button.disabled = true;
            let session, stage;
            try {
                const endpoint = get('model-endpoint').value.trim(), id = get('model-id').value.trim(), apiKey = get('model-key').value;
                const workerProfileId = get('worker-profile').value || null, providerProfileId = get('provider-profile').value || null;
                const model = !providerProfileId && (endpoint || id || apiKey) ? {endpoint, id, apiKey:apiKey || null} : null;
                const mode = get('workspace-source').value;
                const snapshot = mode === 'snapshot' ? get('snapshot-file').files[0] : null, bundle = get('bundle-file').files[0];
                const workspaceRoot = get('workspace-root').value;
                const repo = get('workspace-repository').value;
                const commit = get('workspace-commit-sha').value.trim() || get('workspace-commit').value;
                const localWorkspace = mode === 'local' && workspaceRoot ? {rootId:Number(workspaceRoot),relativePath:workspacePath} : null;
                const gitWorkspace = mode === 'git' && workspaceRoot && repo && commit
                    ? {rootId:Number(workspaceRoot),repositoryPath:repo === '.' ? '' : repo,commit} : null;
                const input = {
                    task:get('task').value,
                    worker:workerProfileId ? null : {hostname:get('host').value.trim(),username:get('user').value,password:get('password').value},
                    workerProfileId, providerProfileId, modelId:providerProfileId ? id || null : null,
                    model, snapshotHash:mode === 'snapshot' ? get('snapshot').value.trim() || null : null,
                    gitBundleHash:get('bundle').value.trim() || null, localWorkspace, gitWorkspace
                };
                const attempt = await post(base + '/attempts', {request:input, snapshot:fileInfo(snapshot), gitBundle:fileInfo(bundle)});
                session = (await attempt.json()).id;
                get('password').value = ''; get('model-key').value = '';
                addSession(session); select(session);
                if ((mode === 'git' && !gitWorkspace) || (mode === 'local' && !localWorkspace) ||
                    (mode === 'snapshot' && !snapshot && !input.snapshotHash)) {
                    stage = 'workspace_selection';
                    throw new Error('Complete the workspace selection or choose Empty workspace.');
                }
                if ([snapshot, input.snapshotHash, localWorkspace].filter(Boolean).length > 1 || (bundle && input.gitBundleHash)) {
                    stage = 'conflicting_inputs';
                    throw new Error('Choose one initial directory, workspace archive, or snapshot hash. For Git, choose either a file or a hash.');
                }
                if (snapshot) {
                    stage = 'snapshot_upload';
                    input.snapshotHash = await upload(session, snapshot, 'snapshots', 'application/x-tar');
                }
                if (bundle) {
                    stage = 'git_bundle_upload';
                    input.gitBundleHash = await upload(session, bundle, 'git-bundles', 'application/octet-stream');
                }
                stage = 'start_request';
                await post(base + '/' + session + '/start', input);
            } catch (error) {
                if (session && stage && (stage !== 'start_request' || !error.httpStatus)) {
                    try {
                        await post(base + '/' + session + '/preparation-failure', {stage, httpStatus:error.httpStatus || null});
                    } catch (reportError) {
                        if (reportError.httpStatus !== 409) {
                            fail(new Error(error.message + ' Could not record failure: ' + reportError.message));
                            return;
                        }
                    }
                }
                fail(error);
            } finally { button.disabled = false; }
        };
        get('stop').onclick = async () => {
            if (current) try {
                await request(base + '/' + current + '/stop', {method:'POST', headers});
            } catch (error) { fail(error); }
        };
        const retryDelay = () => new Promise(resolve => setTimeout(resolve, 3000));
        async function poll(id, signal) {
            let seq = 0;
            while (!signal.aborted) {
            try {
                const events = await (await request(base + '/' + id + '?wait=true&after=' + seq, {signal})).json();
                if (signal.aborted) return;
                for (const e of events) {
                    seq = e.seq;
                    const item = document.createElement('li');
                    item.append(e.seq + ' ' + e.type);
                    if (e.type === 'artifact') {
                        const link = document.createElement('a');
                        link.href = base + '/' + id + '/artifacts/' + encodeURIComponent(e.data.object.hash);
                        link.download = e.data.name.split('/').pop();
                        link.textContent = e.data.name + ' (' + e.data.object.length + ' bytes)';
                        item.append(' ', link);
                    } else if (e.type === 'worker.trust_required') {
                        const fingerprint = e.data.fingerprint;
                        const approve = document.createElement('button');
                        approve.textContent = 'Trust verified key for this session';
                        approve.onclick = async () => {
                            try {
                                await request(base + '/' + id + '/trust-worker', {method:'POST', headers,
                                    body:JSON.stringify({fingerprint})});
                                approve.disabled = true;
                            } catch (error) { fail(error); }
                        };
                        item.append(' Verify against the worker console: ' + fingerprint + ' ', approve);
                    } else if (e.type === 'workspace.checkpoint' || e.type === 'workspace.snapshot') {
                        const link = document.createElement('a');
                        link.href = base + '/' + id + '/snapshots/' + e.data.root;
                        link.textContent = 'Download ' + (e.data.path || 'workspace') + ' (' + e.data.root + ')';
                        item.append(' ', link);
                    } else {
                        const pre = document.createElement('pre');
                        pre.textContent = e.type === 'assistant.message' ? e.data.text : JSON.stringify(e.data, null, 2);
                        item.append(pre);
                    }
                    get('timeline').append(item);
                    if (e.type === 'session.finished') return;
                }
            } catch (error) {
                if (signal.aborted) return;
                fail(error);
                if (error.httpStatus === 404) return;
                await retryDelay();
            }
            }
        }
        async function refreshSessions() {
            let etag;
            while (true) {
                try {
                    const response = await request(base + '/', {cache:'no-store', headers:etag ? {'If-None-Match':etag} : {}});
                    if (response.status === 304) continue;
                    const ids = await response.json();
                    ids.forEach(addSession);
                    etag = response.headers.get('ETag');
                } catch (error) { fail(error); await retryDelay(); }
            }
        }
        refreshSessions();
        </script>
        </html>
        """;
}

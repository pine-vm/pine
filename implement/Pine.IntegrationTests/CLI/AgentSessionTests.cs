using AwesomeAssertions;
using Microsoft.AspNetCore.Builder;
using Microsoft.AspNetCore.Hosting;
using Microsoft.AspNetCore.Hosting.Server;
using Microsoft.AspNetCore.Hosting.Server.Features;
using Microsoft.AspNetCore.Http;
using Microsoft.Extensions.DependencyInjection;
using Pine.CLI.Agent;
using Pine.Core.Addressing;
using Pine.Core.Encodings;
using Pine.Core.Files;
using Pine.Core.IO;
using System;
using System.Buffers.Binary;
using System.Collections.Generic;
using System.Diagnostics;
using System.Formats.Tar;
using System.IO;
using System.Linq;
using System.Net;
using System.Net.Http;
using System.Net.Http.Headers;
using System.Net.Http.Json;
using System.Net.Sockets;
using System.Text;
using System.Text.Json;
using System.Threading;
using System.Threading.Tasks;
using Xunit;

namespace Pine.IntegrationTests.CLI;

public class AgentSessionTests
{
    [Fact]
    public async Task Agent_session_commit_picker_limits_the_initial_history_and_keeps_head_first()
    {
        var root = Filesystem.CreateRandomDirectoryInTempDirectory();

        try
        {
            using var timeout = new CancellationTokenSource(TimeSpan.FromSeconds(30));
            var token = timeout.Token;
            await GitAsync(root, token, "init", "--quiet");

            var commits = new List<string>();
            var epoch = new DateTimeOffset(2026, 1, 1, 0, 0, 0, TimeSpan.Zero);

            for (var index = 0; index < 12; ++index)
            {
                var time =
                    index switch
                    {
                        11 => epoch,
                        8 => epoch.AddDays(40),

                        _ =>
                        epoch.AddDays(index + 1)
                    };

                await GitAsync(
                    root,
                    token,
                    time,
                    "commit",
                    "--quiet",
                    "--allow-empty",
                    "-m",
                    $"Commit {index}",
                    "-m",
                    "Body");

                commits.Add(await GitAsync(root, token, "rev-parse", "HEAD"));
            }

            var workspace = new AgentLocalWorkspaces([root]);
            var first = await workspace.CommitsAsync(0, null, null, AgentGitWorkspaces.CommitPageSize, token);
            int[] sorted = [11, 8, 10, 9, 7, 6, 5, 4, 3, 2, 1, 0];
            first.Select(commit => commit.Id).Should().Equal(sorted.Take(10).Select(index => commits[index]));
            first[0].Subject.Should().Be("Commit 11");
            first[0].CommittedAt.Should().Be(epoch);
            first.Skip(1).Select(commit => commit.CommittedAt).Should().BeInDescendingOrder();

            var expanded = await workspace.CommitsAsync(0, null, null, 20, token);
            expanded.Select(commit => commit.Id).Should().Equal(sorted.Select(index => commits[index]));
        }
        finally
        {
            Filesystem.DeleteLocalDirectoryRecursive(root);
        }
    }

    [Fact]
    public void Agent_session_windows_vault_round_trips_a_credential()
    {
        if (!OperatingSystem.IsWindows())
            return;

        const string fixture = "pine-credential-\u00e9";
        var id = ConnectionCredentials.Save(fixture);

        try
        {
            ConnectionCredentials.Read(null, id).Should().Be(fixture);
        }
        finally
        {
            ConnectionCredentials.Remove(id);
        }
    }

    [Fact]
    public async Task Agent_session_connections_save_test_and_resolve_without_creating_a_session()
    {
        var root = Filesystem.CreateRandomDirectoryInTempDirectory();
        var variable = "PINE_TEST_CONNECTION_" + Guid.NewGuid().ToString("N");
        const string secret = "profile-fixture-secret";
        Environment.SetEnvironmentVariable(variable, secret);

        try
        {
            using var timeout = new CancellationTokenSource(TimeSpan.FromSeconds(30));
            var token = timeout.Token;
            var builder = WebApplication.CreateBuilder();
            builder.WebHost.ConfigureKestrel(options => options.Listen(IPAddress.Loopback, 0));
            builder.Services.AddSingleton<IAgentModel, AgentModel>();

            builder.Services.AddSingleton<IAgentConnections>(
                services =>
                new AgentConnections(root, services.GetRequiredService<IAgentModel>()));

            await using var app = builder.Build();
            app.MapConnections();

            app.MapGet(
                "/v1/models",
                (HttpContext context) => context.Request.Headers.Authorization == "Bearer " + secret
                ?
                Results.Ok(new { data = new[] { new { id = "test-model" } } })
                :
                Results.Unauthorized());

            app.MapPost(
                "/v1/responses",
                async (HttpContext context) =>
                {
                    var input = await context.Request.ReadFromJsonAsync<JsonElement>(token);

                    return
                        context.Request.Headers.Authorization == "Bearer " + secret &&
                        input.GetProperty("model").GetString() == "test-model"
                        ?
                        Results.Ok(new { status = "completed" })
                        :
                        Results.Unauthorized();
                });

            await app.StartAsync(token);

            var address =
                app.Services.GetRequiredService<IServer>().Features.Get<IServerAddressesFeature>()!.Addresses.Single();

            using var http = new HttpClient { BaseAddress = new Uri(address) };

            (await http.GetStringAsync("/connections", token)).Should().Contain("SSH workers").And.Contain(
                "Model providers");

            var draft =
                new AgentConnectionRequest(
                    "Provider",
                    "model",
                    address + "/v1/",
                    ModelId: "test-model",
                    CredentialEnvironment: variable);

            var preview = await Test(draft);
            preview.Status.Should().Be("passed");
            preview.Stage.Should().Be("model_access");
            preview.ModelIds.Should().Equal("test-model");
            (await http.GetFromJsonAsync<AgentConnectionResponse[]>("/api/connections/", token)).Should().BeEmpty();

            using var saved = await http.PostAsJsonAsync("/api/connections/", draft, token);
            saved.StatusCode.Should().Be(HttpStatusCode.Created);
            var profile = (await saved.Content.ReadFromJsonAsync<AgentConnectionResponse>(token))!;
            profile.TestStatus.Should().Be("not_tested");
            var storedTest = await Test(draft, profile.Id);
            storedTest.Status.Should().Be("passed");

            (await http.GetFromJsonAsync<AgentConnectionResponse>(saved.Headers.Location!, token))!.TestStatus
                .Should().Be("passed");

            var reopened = new AgentConnections(root, new AgentModel()).Provider(profile.Id, "other-model");
            reopened.Id.Should().Be("other-model");
            reopened.ApiKey.Should().Be(secret);

            using var changed =
                await http.PutAsJsonAsync(saved.Headers.Location!, draft with { ModelId = "other-model" }, token);

            (await changed.Content.ReadFromJsonAsync<AgentConnectionResponse>(token))!.TestStatus.Should().Be(
                "changed");

            using var differentEndpoint =
                await http.PutAsJsonAsync(saved.Headers.Location!, draft with { Target = address + "/other/" }, token);

            differentEndpoint.StatusCode.Should().Be(HttpStatusCode.BadRequest);

            var worker =
                new AgentConnectionRequest(
                    "Worker",
                    "ssh",
                    "worker.example",
                    "pine",
                    Port: 2222,
                    CredentialEnvironment: variable);

            using var savedWorker = await http.PostAsJsonAsync("/api/connections/", worker, token);
            savedWorker.StatusCode.Should().Be(HttpStatusCode.Created);
            var workerProfile = (await savedWorker.Content.ReadFromJsonAsync<AgentConnectionResponse>(token))!;
            var resolved = new AgentConnections(root, new AgentModel()).Worker(workerProfile.Id);
            resolved.Port.Should().Be(2222);
            resolved.Password.Should().Be(secret);
            var persisted = Directory.EnumerateFiles(root).Select(File.ReadAllText);
            string.Join('\n', persisted).Should().NotContain(secret);
            (await http.GetStringAsync("/api/connections/", token)).Should().NotContain(secret);

            async Task<AgentConnectionTestResponse> Test(AgentConnectionRequest request, Guid? id = null)
            {
                using var response =
                    await http.PostAsJsonAsync("/api/connections/test" + (id is null ? "" : $"?id={id}"), request, token);

                response.EnsureSuccessStatusCode();
                return (await response.Content.ReadFromJsonAsync<AgentConnectionTestResponse>(token))!;
            }
        }
        finally
        {
            Environment.SetEnvironmentVariable(variable, null);
            Filesystem.DeleteLocalDirectoryRecursive(root);
        }
    }

    [Theory]
    [InlineData(null)]
    [InlineData("")]
    [InlineData("  ")]
    public void Agent_session_model_id_with_no_endpoint_uses_openai(string? endpoint)
    {
        var target = AgentModelTarget.Parse(new AgentModelRequest(endpoint, "requested-model", "fixture-key"));

        target.Endpoint.AbsoluteUri.Should().Be("https://api.openai.com/v1/");
        target.Id.Should().Be("requested-model");
        target.ResolveApiKey().Should().Be("fixture-key");
    }

    [Fact]
    public async Task Agent_session_history_long_polls_and_includes_rejected_requests_and_upload_failures()
    {
        var root = Filesystem.CreateRandomDirectoryInTempDirectory();

        try
        {
            using var timeout = new CancellationTokenSource(TimeSpan.FromSeconds(30));
            var token = timeout.Token;
            using var engine = new HttpClient();
            var objects = new PineObjectStore(Path.Combine(root, "objects"));
            var journals = Path.Combine(root, "journals");
            var builder = WebApplication.CreateBuilder();
            builder.WebHost.ConfigureKestrel(options => options.Listen(IPAddress.Loopback, 0));
            builder.Services.AddSingleton(objects);
            builder.Services.AddSingleton(journals);

            builder.Services.AddSingleton<IAgentTransport>(
                new FixtureTransport(new DockerAgentTransport(engine, objects, "fixture")));

            builder.Services.AddSingleton<IAgentModel, AgentModel>();
            builder.Services.AddSingleton<IAgentSessions, AgentSessions>();
            await using var app = builder.Build();
            app.MapAgent();
            await app.StartAsync(token);

            var address =
                app.Services.GetRequiredService<IServer>().Features.Get<IServerAddressesFeature>()!.Addresses.Single();

            using var gui = new HttpClient { BaseAddress = new Uri(address) };
            const string sshSecret = "ssh-secret";
            const string modelSecret = "model-secret";
            var worker = new AgentWorkerRequest("worker.example", "pine", sshSecret);

            using var malformed =
                await gui.PostAsync("/api/sessions", new StringContent("{", Encoding.UTF8, "application/json"), token);

            malformed.StatusCode.Should().Be(HttpStatusCode.BadRequest);
            await Check(malformed.Headers.Location!, "request");

            var input =
                new CreateAgentSessionRequest(
                    "Inspect a build",
                    worker,
                    Model:
                    new AgentModelRequest(
                        "https://user:url-secret@example.test/v1/?key=query-secret",
                        "fixture",
                        modelSecret));

            using var invalid = await gui.PostAsJsonAsync("/api/sessions", input, token);
            invalid.StatusCode.Should().Be(HttpStatusCode.BadRequest);
            var invalidEvents = await Check(invalid.Headers.Location!, "validation");

            string.Join('\n', invalidEvents).Should().Contain("Inspect a build").And.Contain("worker.example")
                .And.NotContain(modelSecret).And.NotContain(sshSecret).And.NotContain("url-secret").And.NotContain(
                "query-secret");

            using var initialList = await gui.GetAsync("/api/sessions", token);
            using var waitingForSession = ListRequest(initialList);
            var listUpdate = gui.SendAsync(waitingForSession, token);
            await Task.Delay(150, token);
            listUpdate.IsCompleted.Should().BeFalse();

            using var attempt =
                await gui.PostAsJsonAsync(
                    "/api/sessions/attempts",
                    new AgentSessionIntent(
                        input with { Model = null },
                        Snapshot: new AgentUploadIntent("checkout.tar", 10)),
                    token);

            attempt.StatusCode.Should().Be(HttpStatusCode.Created);
            var location = attempt.Headers.Location!;
            var prepared = (await gui.GetFromJsonAsync<JsonElement[]>(location, token))!;
            prepared.Select(EventType).Should().Equal("session.start_attempt");
            var session = (await attempt.Content.ReadFromJsonAsync<AgentSessionResponse>(token))!;
            using var updatedList = await listUpdate.WaitAsync(TimeSpan.FromSeconds(5), token);
            updatedList.StatusCode.Should().Be(HttpStatusCode.OK);
            (await updatedList.Content.ReadFromJsonAsync<Guid[]>(token)).Should().Contain(session.Id);

            var waitUrl = new Uri(location + "?after=1&wait=true", UriKind.Relative);
            using var unchangedRequest = ListRequest(updatedList);
            var elapsed = Stopwatch.StartNew();
            var unchangedList = gui.SendAsync(unchangedRequest, token);
            var unchangedTimeline = gui.GetFromJsonAsync<JsonElement[]>(waitUrl, token);
            using var unchanged = await unchangedList;
            (await unchangedTimeline).Should().BeEmpty();
            elapsed.Elapsed.TotalSeconds.Should().BeInRange(9.5, 15);
            unchanged.StatusCode.Should().Be(HttpStatusCode.NotModified);

            var waitForFailure = gui.GetFromJsonAsync<JsonElement[]>(waitUrl, token);
            await Task.Delay(150, token);
            waitForFailure.IsCompleted.Should().BeFalse();

            using var wrongType =
                await gui.PostAsync(
                    $"/api/workspaces/snapshots?sessionId={session.Id}",
                    new StringContent("not a tar"),
                    token);

            wrongType.StatusCode.Should().Be(HttpStatusCode.UnsupportedMediaType);

            (await waitForFailure.WaitAsync(TimeSpan.FromSeconds(5), token))!.Select(EventType).Should().Contain(
                "session.error");

            var uploadEvents = await Check(location, "snapshot_upload");

            (await gui.GetFromJsonAsync<JsonElement[]>(location + "?after=3&wait=true", token)
            .WaitAsync(TimeSpan.FromSeconds(5), token)).Should().BeEmpty();

            string.Join('\n', uploadEvents).Should().Contain("checkout.tar").And.Contain("415").And.NotContain(
                sshSecret);

            var directory = Directory.EnumerateDirectories(journals, "*-" + session.Id.ToString("N")).Single();
            Path.GetFileName(directory).Should().MatchRegex(@"^\d{4}-\d{2}-\d{2}T\d{2}-\d{2}-\d{2}");
            var reopened = AgentJournal.Find(journals, session.Id);
            reopened!.Read()!.Select(EventType).Should().Equal(uploadEvents.Select(EventType));
            (await gui.GetFromJsonAsync<Guid[]>("/api/sessions", token)).Should().HaveCount(3);

            static HttpRequestMessage ListRequest(HttpResponseMessage previous)
            {
                var request = new HttpRequestMessage(HttpMethod.Get, "/api/sessions");
                request.Headers.IfNoneMatch.Add(previous.Headers.ETag!);
                return request;
            }

            async Task<JsonElement[]> Check(Uri url, string stage)
            {
                var events = (await gui.GetFromJsonAsync<JsonElement[]>(url, token))!;
                EventType(events[0]).Should().Be("session.start_attempt");
                var error = events.Single(item => EventType(item) == "session.error");
                error.GetProperty("data").GetProperty("stage").GetString().Should().Be(stage);
                events[^1].GetProperty("data").GetProperty("status").GetString().Should().Be("failed");
                return events;
            }
        }
        finally
        {
            Filesystem.DeleteLocalDirectoryRecursive(root);
        }
    }

    [Fact]
    public void Agent_session_cli_needs_no_worker_workspace_or_model()
    {
        var command = SessionsCommand.Create();
        command.Name.Should().Be("sessions");
        string[] options = ["serve"];
        var parsed = command.Parse(options);
        parsed.Errors.Should().BeEmpty();

        var rootOption =
            command.Subcommands.Single(child => child.Name == "serve").Options
            .OfType<System.CommandLine.Option<string[]>>().Single(option => option.Name == "--workspace-root");

        var repeated = command.Parse(["serve", "--workspace-root", "first path", "--workspace-root", "second path"]);
        repeated.Errors.Should().BeEmpty();
        repeated.GetValue(rootOption).Should().Equal("first path", "second path");

        var checkOptions =
            command.Subcommands.Single(child => child.Name == "check-model")
            .Options.OfType<System.CommandLine.Option<string>>();

        var endpoint = checkOptions.Single(option => option.Name == "--model-endpoint");
        command.Parse(["serve", "--model", "custom-model"]).Errors.Should().NotBeEmpty();
        command.Parse(["serve", "--model-endpoint", "https://example.invalid/v1/"]).Errors.Should().NotBeEmpty();
        var check = command.Parse(["check-model", "--model", "custom-model"]);
        check.Errors.Should().BeEmpty();
        check.GetValue(endpoint).Should().Be("https://api.openai.com/v1/");
        command.Parse([.. options, "--workspace", "checkout"]).Errors.Should().NotBeEmpty();
        command.Parse([.. options, "--git-bundle", "source.bundle"]).Errors.Should().NotBeEmpty();
    }

    [Fact]
    public async Task Agent_session_migrates_journals_and_their_objects_out_of_the_cache()
    {
        var root = Filesystem.CreateRandomDirectoryInTempDirectory();
        var cache = Path.Combine(root, "legacy-cache");
        var state = Path.Combine(root, "state");

        try
        {
            var oldObjects = new PineObjectStore(Path.Combine(cache, "objects", "v1"));
            var tree = FileTree.SortedDirectory([("file", FileTree.File("workspace"u8.ToArray()))]);
            var hash = oldObjects.StoreTree(tree);
            using var bytes = new MemoryStream("artifact"u8.ToArray());
            var artifact = await oldObjects.StoreAsync(bytes);
            var session = Guid.NewGuid();
            var oldJournal = new AgentJournal(Path.Combine(cache, "agent", "sessions", "v1"), session);
            oldJournal.Add("workspace.snapshot", new { Root = hash });
            oldJournal.Add("artifact", new { Object = artifact });

            var storage = AgentSessionStorage.Open(state, cache);
            oldJournal.Read().Should().HaveCount(2);

            using (var original = oldObjects.OpenRead(artifact.Hash))
                original.Length.Should().Be(artifact.Length);

            Directory.Delete(cache, recursive: true);
            var reopened = AgentSessionStorage.Open(state, cache);
            reopened.Journals.Should().Be(storage.Journals);
            var journal = new AgentJournal(reopened.Journals, session);
            journal.Read()![0].GetProperty("data").GetProperty("root").GetString().Should().Be(hash);
            journal.FindArtifact(artifact.Hash).Should().Be(artifact);
            reopened.Objects.LoadTree(hash).Should().Be(tree);
            using var artifactReader = new StreamReader(reopened.Objects.OpenRead(artifact.Hash));
            (await artifactReader.ReadToEndAsync()).Should().Be("artifact");
        }
        finally
        {
            Filesystem.DeleteLocalDirectoryRecursive(root);
        }
    }

    [Fact]
    public async Task Agent_session_sends_docker_http_over_the_supplied_stream()
    {
        var builder = WebApplication.CreateBuilder();
        builder.WebHost.ConfigureKestrel(options => options.Listen(IPAddress.Loopback, 0));
        await using var app = builder.Build();
        app.MapGet("/_ping", () => "OK");
        await app.StartAsync();

        var address =
            app.Services.GetRequiredService<IServer>().Features.Get<IServerAddressesFeature>()!.Addresses.Single();

        using var docker =
            SshDockerAgentTransport.CreateClient(
                async token =>
                {
                    var socket = new Socket(SocketType.Stream, ProtocolType.Tcp);
                    await socket.ConnectAsync(IPAddress.Loopback, new Uri(address).Port, token);
                    return new NetworkStream(socket, ownsSocket: true);
                });

        (await docker.GetStringAsync("/_ping")).Should().Be("OK");
    }

    [Fact]
    public async Task Agent_session_stores_canonical_nodes_and_deduplicates_raw_objects()
    {
        var root = Filesystem.CreateRandomDirectoryInTempDirectory();

        try
        {
            var store = new PineObjectStore(root);

            var tree =
                FileTree.SortedDirectory(
                    [
                    ("a", FileTree.File("same"u8.ToArray())),
                    ("b", FileTree.File("same"u8.ToArray()))
                    ]);

            var hash = store.StoreTree(tree);

            hash.Should().Be(
                Convert.ToHexStringLower(PineValueHashTree.ComputeHash(FileTreeEncoding.Encode(tree)).Span));

            store.LoadTree(hash).Should().Be(tree);
            Directory.EnumerateFiles(root, "*", SearchOption.AllDirectories).Should().HaveCount(4);
            store.StoreTree(tree).Should().Be(hash);

            using var bytes = new MemoryStream("large artifact"u8.ToArray());
            var artifact = await store.StoreAsync(bytes);
            bytes.Position = 0;
            (await store.StoreAsync(bytes)).Should().Be(artifact);
            Directory.EnumerateFiles(root, "*", SearchOption.AllDirectories).Should().HaveCount(5);
        }
        finally
        {
            Filesystem.DeleteLocalDirectoryRecursive(root);
        }
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public async Task Agent_session_runs_responses_tools_over_docker_http_and_retains_artifacts_after_cleanup(
        bool withGit)
    {
        var root = Filesystem.CreateRandomDirectoryInTempDirectory();
        var workerVariable = "PINE_TEST_WORKER_" + Guid.NewGuid().ToString("N");
        var providerVariable = "PINE_TEST_PROVIDER_" + Guid.NewGuid().ToString("N");

        try
        {
            using var timeout = new CancellationTokenSource(TimeSpan.FromSeconds(30));
            var token = timeout.Token;
            var profile = new byte[] { 0, 0xFF, 3, 10 };
            var execs = new Dictionary<string, string>(StringComparer.Ordinal);
            var deleted = false;
            var stopped = false;
            var paused = false;
            var backgroundProcess = false;
            FileTree? uploaded = null;
            string? uploadedHead = null;
            string? patched = null;
            var newParentUid = -1;
            var gitCommands = 0;
            var turns = 0;
            var firstModelCall = new TaskCompletionSource(TaskCreationOptions.RunContinuationsAsynchronously);
            var allowModelResponse = new TaskCompletionSource(TaskCreationOptions.RunContinuationsAsynchronously);

            var screenshot =
                Convert.FromBase64String(
                    "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mP8/x8AAwMCAO+jRysAAAAASUVORK5CYII=");

            Guid followupAttachment = default;

            var remoteBuilder = WebApplication.CreateBuilder();
            remoteBuilder.WebHost.ConfigureKestrel(options => options.Listen(IPAddress.Loopback, 0));
            await using var remote = remoteBuilder.Build();
            var modelPath = withGit ? "/v1/" : "/compatible/v1/";
            var modelId = withGit ? "fixture-with-git" : "fixture-snapshot";
            const string modelKey = "fixture-endpoint-key";

            remote.MapPost(
                modelPath + "responses",
                async (HttpContext context) =>
                {
                    var input = await context.Request.ReadFromJsonAsync<JsonElement>(token);

                    if (input.GetProperty("model").GetString() != modelId ||
                        context.Request.Headers.Authorization != "Bearer " + modelKey)
                    {
                        throw new InvalidDataException(
                            "The coding loop did not use the requested endpoint's model and credentials.");
                    }

                    var items = input.GetProperty("input").EnumerateArray().ToArray();
                    ++turns;

                    if (turns == 1)
                    {
                        if (withGit)
                        {
                            var parts = items[0].GetProperty("content").EnumerateArray().ToArray();

                            parts.Single(part => part.GetProperty("type").GetString() == "input_image")
                                .GetProperty("image_url").GetString().Should().Be(
                                "data:image/png;base64," + Convert.ToBase64String(screenshot));

                            firstModelCall.SetResult();
                            await allowModelResponse.Task.WaitAsync(token);
                        }

                        return Call("exec", """{"argv":["dotnet-trace","collect"]}""");
                    }

                    if (turns == 5)
                    {
                        items[^1].GetProperty("content")[0].GetProperty("text").GetString().Should().Be(
                            "Read the follow-up attachment");

                        return
                            Call(
                                "read_attachment",
                                JsonSerializer.Serialize(new { id = followupAttachment, offset = 0 }));
                    }

                    var result = JsonDocument.Parse(items[^1].GetProperty("output").GetString() ?? "").RootElement;

                    if (turns == 2)
                    {
                        if (result.GetProperty("stdout").GetProperty("text").GetString() != "profile captured\n" ||
                            result.GetProperty("stderr").GetProperty("text").GetString() != "diagnostic\n")
                        {
                            throw new InvalidDataException("Model did not receive separated Docker output.");
                        }

                        return Call("export_artifact", """{"path":"sample.nettrace"}""");
                    }

                    if (turns == 3)
                    {
                        const string diff =
                            "--- a/document.txt\n+++ b/document.txt\n@@ -1 +1 @@\n-old\n+new\n" +
                            "--- /dev/null\n+++ b/created/file.txt\n@@ -0,0 +1 @@\n+content\n";

                        return Call("apply_patch", JsonSerializer.Serialize(new { diff }));
                    }

                    if (turns == 4)
                        result.GetProperty("exitCode").GetInt32().Should().Be(0);

                    if (turns == 6)
                        result.GetProperty("content").GetString().Should().Be("follow-up text");

                    return
                        Results.Json(
                            new
                            {
                                status = "completed",
                                output =
                                new[]
                                {
                                    new { type = "message", content = new[] { new { type = "output_text", text = "Trace saved." } } }
                                }
                            });

                    IResult Call(string name, string args) =>
                        Results.Json(
                            new
                            {
                                status = "completed",
                                output =
                                new[]
                                {
                                    new { type = "function_call", call_id = "call-" + turns, name, arguments = args }
                                }
                            });
                });

            remote.MapPost("/v1.44/containers/create", () => Results.Json(new { Id = "container" }, statusCode: 201));
            remote.MapPost("/v1.44/containers/container/start", () => Results.NoContent());
            remote.MapGet("/v1.44/containers/container/json", () => Results.Json(new { Image = "sha256:fixture" }));

            remote.MapGet(
                "/v1.44/containers/container/top",
                () => Results.Json(
                    new
                    {
                        Titles = new[] { "PID", "CMD" },
                        Processes =
                        backgroundProcess
                        ?
                        new[]
                        {
                            new[]
                            {
                                "10",
                                "docker-init"
                            },
                            ["11", "sleep"],
                            ["42", "background-writer"]
                        }
                        :
                        [new[] { "10", "docker-init" }, ["11", "sleep"]]
                    }));

            remote.MapPost("/v1.44/containers/container/pause", () => { paused = true; return Results.NoContent(); });

            remote.MapPost(
                "/v1.44/containers/container/unpause",
                () =>
                {
                    paused =
                        false;

                    return
                        Results.NoContent();
                });

            remote.MapPost("/v1.44/containers/container/stop", () => { stopped = true; return Results.NoContent(); });

            remote.MapPost(
                "/v1.44/containers/container/exec",
                async (HttpContext context) =>
                {
                    var input = await context.Request.ReadFromJsonAsync<JsonElement>(token);
                    var key = Guid.NewGuid().ToString("N");
                    var name = input.GetProperty("cmd")[0].GetString() ?? "";

                    if (name == "git")
                        Interlocked.Increment(ref gitCommands);

                    lock (execs)
                    {
                        execs[key] = name;
                    }

                    return Results.Json(new { Id = key }, statusCode: 201);
                });

            remote.MapPost(
                "/v1.44/exec/{id}/start",
                async (HttpContext context, string id) =>
                {
                    _ = await context.Request.ReadFromJsonAsync<JsonElement>(token);
                    string command;

                    lock (execs)
                    {
                        command = execs[id];
                    }

                    context.Response.ContentType = "application/vnd.docker.multiplexed-stream";
                    context.Response.Headers.Connection = "close";
                    var stream = context.Response.Body;

                    if (command is "id")
                        await Frame(stream, 1, "1000\n", token);

                    else if (command is "dotnet-trace")
                    {
                        await Frame(stream, 1, "profile captured\n", token);
                        await Frame(stream, 2, "diagnostic\n", token);
                    }
                });

            remote.MapGet("/v1.44/exec/{id}/json", () => Results.Json(new { Running = false, ExitCode = 0 }));

            remote.MapPut(
                "/v1.44/containers/container/archive",
                async (HttpContext context) =>
                {
                    context.Request.Query["path"].ToString().Should().Be("/workspace");
                    await using var reader = new TarReader(context.Request.Body, leaveOpen: true);

                    while (await reader.GetNextEntryAsync(cancellationToken: token) is { } entry)
                    {
                        if (entry.Name == ".git/HEAD")
                        {
                            using var text = new StreamReader(entry.DataStream!);
                            uploadedHead = (await text.ReadToEndAsync(token)).Trim();
                        }
                        else if (entry.Name == "document.txt")
                        {
                            using var text = new StreamReader(entry.DataStream!);
                            patched = await text.ReadToEndAsync(token);
                            entry.Mode.HasFlag(UnixFileMode.UserExecute).Should().BeTrue();
                            entry.Uid.Should().Be(1000);
                        }
                        else if (entry.Name == "created" && entry.EntryType == TarEntryType.Directory)
                            newParentUid = entry.Uid;

                        else if (entry.Name == "input.txt")
                        {
                            using var buffer = new MemoryStream();
                            await entry.DataStream!.CopyToAsync(buffer, token);
                            uploaded = FileTree.SortedDirectory([(entry.Name, FileTree.File(buffer.ToArray()))]);
                        }
                    }

                    return Results.Ok();
                });

            remote.MapMethods(
                "/v1.44/containers/container/archive",
                ["HEAD"],
                () => Results.NotFound());

            remote.MapGet(
                "/v1.44/containers/container/archive",
                async context =>
                {
                    var path = context.Request.Query["path"].ToString();
                    using var tar = new MemoryStream();

                    if (path == "/workspace")
                    {
                        if (!stopped)
                            throw new InvalidDataException("Final archive requested before the container stopped.");

                        using var data = new MemoryStream("workload"u8.ToArray());
                        await using var writer = new TarWriter(tar, leaveOpen: true);

                        await writer.WriteEntryAsync(
                            new PaxTarEntry(TarEntryType.RegularFile, "workspace/input.txt")
                            {
                                DataStream = data
                            },
                            token);
                    }
                    else if (path == "/workspace/created/file.txt")
                    {
                        context.Response.StatusCode = 404;
                        return;
                    }
                    else if (path == "/workspace/document.txt")
                    {
                        using var data = new MemoryStream("old\n"u8.ToArray());
                        await using var writer = new TarWriter(tar, leaveOpen: true);

                        await writer.WriteEntryAsync(
                            new PaxTarEntry(TarEntryType.RegularFile, "document.txt")
                            {
                                DataStream = data,
                                Mode = UnixFileMode.UserRead | UnixFileMode.UserExecute
                            },
                            token);
                    }
                    else if (path == "/workspace/subdir")
                    {
                        if (!paused || backgroundProcess)
                            throw new InvalidDataException("The snapshot was not safe to take.");

                        using var data = new MemoryStream("checkpoint"u8.ToArray());
                        await using var writer = new TarWriter(tar, leaveOpen: true);

                        await writer.WriteEntryAsync(
                            new PaxTarEntry(TarEntryType.RegularFile, "subdir/checkpoint.txt")
                            {
                                DataStream =
                                data
                            },
                            token);

                        await writer.WriteEntryAsync(
                            new PaxTarEntry(TarEntryType.SymbolicLink, "subdir/checkpoint-link")
                            {
                                LinkName =
                                "checkpoint.txt"
                            },
                            token);
                    }
                    else
                    {
                        if (path != "/artifacts/sample.nettrace")
                            throw new InvalidDataException("Unexpected file export: " + path);

                        using var data = new MemoryStream(profile);
                        await WorkspaceArchive.WriteFileAsync(tar, "sample.nettrace", data, token);
                    }

                    await context.Response.Body.WriteAsync(tar.ToArray(), token);
                });

            remote.MapDelete(
                "/v1.44/containers/container",
                () =>
                {
                    deleted = true;
                    return Results.NoContent();
                });

            await remote.StartAsync(token);

            var address =
                remote.Services.GetRequiredService<IServer>().Features.Get<IServerAddressesFeature>()!.Addresses.Single();

            using var engine = new HttpClient { BaseAddress = new Uri(address) };
            var store = new PineObjectStore(Path.Combine(root, "objects"));
            var attachmentDirectory = Path.Combine(root, "attachments");
            var initial = FileTree.SortedDirectory([("input.txt", FileTree.File("workload"u8.ToArray()))]);
            var builder = WebApplication.CreateBuilder();
            builder.WebHost.ConfigureKestrel(options => options.Listen(IPAddress.Loopback, 0));
            builder.Services.AddSingleton(store);
            builder.Services.AddSingleton<IAgentAttachments>(new AgentAttachments(attachmentDirectory, store));

            builder.Services.AddSingleton<IAgentTransport>(
                new FixtureTransport(new DockerAgentTransport(engine, store, "prebuilt")));

            builder.Services.AddSingleton<IAgentModel, AgentModel>();
            var journals = Path.Combine(root, "sessions");
            builder.Services.AddSingleton(journals);
            var pastSession = Guid.NewGuid();
            new AgentJournal(journals, pastSession).Add("session.finished", new { Status = "completed" });
            builder.Services.AddSingleton<IAgentSessions, AgentSessions>();

            builder.Services.AddSingleton<IAgentConnections>(
                services =>
                new AgentConnections(Path.Combine(root, "connections"), services.GetRequiredService<IAgentModel>()));

            var sourceRoot = Directory.CreateDirectory(Path.Combine(root, "source"));
            var selected = sourceRoot.CreateSubdirectory("selected");
            var inputPath = Path.Combine(selected.FullName, "input.txt");
            await File.WriteAllTextAsync(inputPath, "workload", token);
            await File.WriteAllTextAsync(Path.Combine(sourceRoot.FullName, "outside.txt"), "not selected", token);
            string? firstCommit = null;
            string? secondCommit = null;

            if (withGit)
            {
                await GitAsync(selected.FullName, token, "init", "--quiet");
                await GitAsync(selected.FullName, token, "add", "input.txt");
                await GitAsync(selected.FullName, token, "commit", "--quiet", "-m", "First workload");
                firstCommit = await GitAsync(selected.FullName, token, "rev-parse", "HEAD");
                await File.WriteAllTextAsync(inputPath, "different commit", token);
                await GitAsync(selected.FullName, token, "commit", "--quiet", "-am", "Second workload");
                secondCommit = await GitAsync(selected.FullName, token, "rev-parse", "HEAD");
                await File.WriteAllTextAsync(inputPath, "uncommitted and locked", token);
            }

            using var locked =
                withGit ? new FileStream(inputPath, FileMode.Open, FileAccess.Read, FileShare.None) : null;

            builder.Services.AddSingleton<IAgentLocalWorkspaces>(new AgentLocalWorkspaces([sourceRoot.FullName]));
            await using var app = builder.Build();
            app.MapAgent();
            app.MapLocalWorkspaces();
            app.MapAttachments();
            await app.StartAsync(token);

            var guiAddress =
                app.Services.GetRequiredService<IServer>().Features.Get<IServerAddressesFeature>()!.Addresses.Single();

            using var gui = new HttpClient { BaseAddress = new Uri(guiAddress) };

            (await gui.GetFromJsonAsync<AgentLocalWorkspaceRoot[]>("/api/workspaces/local/", token))!
                .Should().Equal(new AgentLocalWorkspaceRoot(0, sourceRoot.FullName));

            (await gui.GetFromJsonAsync<AgentLocalWorkspaceDirectory>("/api/workspaces/local/0", token))!
                .Children.Should().Equal("selected");

            (await gui.GetFromJsonAsync<AgentLocalWorkspaceDirectory>("/api/workspaces/local/0?path=selected", token))!
                .Children.Should().BeEmpty();

            using var invalidWorkspace = await gui.GetAsync("/api/workspaces/local/0?path=selected%2F%2E%2E", token);
            invalidWorkspace.StatusCode.Should().Be(HttpStatusCode.BadRequest);

            if (withGit)
            {
                var repositories =
                    await gui.GetFromJsonAsync<AgentWorkspaceRepository[]>("/api/workspaces/local/0/repositories", token);

                repositories.Should().Equal(new AgentWorkspaceRepository("selected"));

                var commits =
                    await gui.GetFromJsonAsync<AgentWorkspaceCommit[]>(
                        "/api/workspaces/local/0/commits?repository=selected",
                        token);

                commits!.Select(commit => (commit.Id, commit.Subject)).Should().Equal(
                    (secondCommit!, "Second workload"),
                    (firstCommit!, "First workload"));

                using var escape = await gui.GetAsync("/api/workspaces/local/0/commits?repository=%2E%2E", token);
                escape.StatusCode.Should().Be(HttpStatusCode.BadRequest);
            }

            (await gui.GetStringAsync("/", token)).Should().Contain("Pine Sessions");

            using var sourceTar = new MemoryStream();

            using (var data = new MemoryStream("workload"u8.ToArray()))
            {
                await using var writer = new TarWriter(sourceTar, leaveOpen: true);

                await writer.WriteEntryAsync(
                    new PaxTarEntry(TarEntryType.RegularFile, "./input.txt") { DataStream = data },
                    token);
            }

            var snapshot = await UploadAsync("snapshots", "application/x-tar", sourceTar.ToArray());

            snapshot.Should().Be(
                Convert.ToHexStringLower(PineValueHashTree.ComputeHash(FileTreeEncoding.Encode(initial)).Span));

            string? gitBundle = null;

            if (withGit)
            {
                var bundle = Path.Combine(root, "source.bundle");
                await GitAsync(selected.FullName, token, "bundle", "create", bundle, "HEAD");

                gitBundle =
                    await UploadAsync(
                        "git-bundles",
                        "application/octet-stream",
                        await File.ReadAllBytesAsync(bundle, token));
            }

            using (var invalid = new ByteArrayContent("not a git bundle"u8.ToArray()))
            {
                invalid.Headers.ContentType = new MediaTypeHeaderValue("application/octet-stream");
                using var response = await gui.PostAsync("/api/workspaces/git-bundles", invalid, token);
                response.StatusCode.Should().Be(HttpStatusCode.BadRequest);
            }

            const string password = "fixture-secret-do-not-log";
            var model = new AgentModelRequest(address + modelPath, modelId, modelKey);

            using var failed =
                await gui.PostAsJsonAsync(
                    "/api/sessions",
                    new CreateAgentSessionRequest(
                        "Worker failure",
                        new AgentWorkerRequest("offline.invalid", "test", password),
                        Model: model),
                    token);

            failed.StatusCode.Should().Be(HttpStatusCode.Created);
            JsonElement[] failedEvents;

            do
            {
                failedEvents = (await gui.GetFromJsonAsync<JsonElement[]>(failed.Headers.Location!, token))!;
                await Task.Delay(20, token);
            }
            while (!failedEvents.Any(item => EventType(item) == "session.finished"));

            failedEvents.Should().Contain(item => EventType(item) == "session.error");
            string.Join('\n', failedEvents).Should().NotContain(password);

            Guid? workerProfile = null;
            Guid? providerProfile = null;

            var start =
                new CreateAgentSessionRequest(
                    "Record a profile",
                    new AgentWorkerRequest("worker.example", "test", password),
                    snapshot,
                    gitBundle,
                    model);

            AgentAttachmentResponse? initialAttachment = null;

            if (withGit)
            {
                initialAttachment = await AttachAsync(screenshot, "image/png", "source=paste");
                initialAttachment.OriginalFilename.Should().BeNull();
                initialAttachment.SessionId.Should().BeNull();
                (await gui.GetFromJsonAsync<Guid[]>("/api/sessions", token)).Should().HaveCount(2);
                Environment.SetEnvironmentVariable(workerVariable, password);
                Environment.SetEnvironmentVariable(providerVariable, modelKey);
                var profiles = app.Services.GetRequiredService<IAgentConnections>();

                workerProfile =
                    profiles.Save(
                        null,
                        new(
                            "Worker",
                            "ssh",
                            "worker.example",
                            "test",
                            CredentialEnvironment: workerVariable)).Id;

                providerProfile =
                    profiles.Save(
                        null,
                        new(
                            "Provider",
                            "model",
                            model.Endpoint!,
                            CredentialEnvironment: providerVariable)).Id;

                start =
                    start with
                    {
                        Worker = null,
                        Model = null,
                        WorkerProfileId = workerProfile,
                        ProviderProfileId = providerProfile,
                        ModelId = modelId,
                        SnapshotHash = null,
                        GitWorkspace = new AgentGitWorkspace(0, "selected", firstCommit!),
                        AttachmentIds = [initialAttachment.Id]
                    };
            }

            using var created =
                await gui.PostAsJsonAsync(
                    "/api/sessions",
                    start,
                    token);

            created.StatusCode.Should().Be(HttpStatusCode.Created);
            var session = await created.Content.ReadFromJsonAsync<AgentSessionResponse>(token);
            var failedSession = await failed.Content.ReadFromJsonAsync<AgentSessionResponse>(token);

            (await gui.GetFromJsonAsync<Guid[]>("/api/sessions", token)).Should().BeEquivalentTo(
                [
                session!.Id,
                pastSession,
                failedSession!.Id
                ]);

            var history = await gui.GetFromJsonAsync<JsonElement[]>($"/api/sessions/{pastSession}", token);
            history!.Select(EventType).Should().Equal("session.finished");
            var location = created.Headers.Location!;
            JsonElement[] events;

            do
            {
                events = (await gui.GetFromJsonAsync<JsonElement[]>(location, token))!;
                await Task.Delay(20, token);
            }
            while (!events.Any(item => EventType(item) == "worker.trust_required"));

            using (var wrong = await gui.PostAsJsonAsync(location + "/trust-worker", new ConfirmAgentWorkerRequest("wrong"), token))
                wrong.StatusCode.Should().Be(HttpStatusCode.Conflict);

            using (var approval = await gui.PostAsJsonAsync(location + "/trust-worker",
                new ConfirmAgentWorkerRequest(FixtureTransport.Fingerprint), token))
            {
                approval.StatusCode.Should().Be(HttpStatusCode.Accepted);
            }

            Guid? followup = null;
            Uri? checkpointLocation = null;

            if (withGit)
            {
                await firstModelCall.Task.WaitAsync(token);

                backgroundProcess = true;
                var processes = await gui.GetFromJsonAsync<AgentContainerProcesses>(location + "/processes", token);
                processes!.Processes.Should().Contain(row => row.Contains("background-writer"));

                using var busy =
                    await gui.PostAsJsonAsync(location + "/snapshots", new CreateAgentSnapshotRequest("subdir"), token);

                busy.StatusCode.Should().Be(HttpStatusCode.Conflict);
                paused.Should().BeFalse();
                backgroundProcess = false;

                using var checkpoint =
                    await gui.PostAsJsonAsync(location + "/snapshots", new CreateAgentSnapshotRequest("subdir"), token);

                checkpoint.StatusCode.Should().Be(HttpStatusCode.Created);
                checkpointLocation = checkpoint.Headers.Location;
                paused.Should().BeFalse();

                var drop =
                    await AttachAsync(
                        "follow-up text"u8.ToArray(),
                        "text/plain",
                        $"source=drop&sessionId={session.Id}&originalFilename=notes.txt");

                followupAttachment = drop.Id;
                var duplicate = await AttachAsync(screenshot, "image/png", $"source=drop&sessionId={session.Id}");
                duplicate.Id.Should().NotBe(initialAttachment!.Id);
                duplicate.Hash.Should().Be(initialAttachment.Hash);

                var scoped =
                    await gui.GetFromJsonAsync<AgentAttachmentResponse[]>(
                        $"/api/attachments?sessionId={session.Id}&source=drop",
                        token);

                scoped!.Select(file => file.Id).Should().BeEquivalentTo([duplicate.Id, drop.Id]);

                var global =
                    await gui.GetFromJsonAsync<AgentAttachmentResponse[]>(
                        "/api/attachments?globalOnly=true&source=paste",
                        token);

                global!.Select(file => file.Id).Should().Equal(initialAttachment.Id);
                new AgentAttachments(attachmentDirectory, store).Find(drop.Id).Should().Be(drop);

                (await gui.GetFromJsonAsync<AgentAttachmentResponse>($"/api/attachments/{drop.Id}", token)).Should().Be(
                    drop);

                (await gui.GetByteArrayAsync($"/api/attachments/{duplicate.Id}/content", token)).Should().Equal(
                    screenshot);

                using var unknownOrigin =
                    await gui.PostAsync(
                        $"/api/attachments?sessionId={Guid.NewGuid()}",
                        new StringContent("test"),
                        token);

                unknownOrigin.StatusCode.Should().Be(HttpStatusCode.NotFound);

                using var oversized =
                    new HttpRequestMessage(HttpMethod.Post, "/api/attachments")
                    {
                        Content = new ByteArrayContent(new byte[AgentAttachments.UploadLimit + 1])
                    };

                oversized.Headers.ExpectContinue = true;
                using var tooLarge = await gui.SendAsync(oversized, token);
                tooLarge.StatusCode.Should().Be(HttpStatusCode.RequestEntityTooLarge);

                using var invalid =
                    await gui.PostAsJsonAsync(
                        location + "/tasks",
                        new CreateAgentTaskRequest("Bad reference", [Guid.NewGuid()]),
                        token);

                invalid.StatusCode.Should().Be(HttpStatusCode.BadRequest);

                using var queued =
                    await gui.PostAsJsonAsync(
                        location + "/tasks",
                        new CreateAgentTaskRequest("Read the follow-up attachment", [drop.Id]),
                        token);

                queued.StatusCode.Should().Be(HttpStatusCode.Accepted);
                followup = (await queued.Content.ReadFromJsonAsync<AgentTaskResponse>(token))!.Id;
                allowModelResponse.SetResult();
            }

            do
            {
                events = (await gui.GetFromJsonAsync<JsonElement[]>(location, token))!;
                await Task.Delay(20, token);
            }
            while (!events.Any(item => EventType(item) == "session.finished"));

            events.Last().GetProperty("data").GetProperty("status").GetString().Should().Be(
                "completed",
                string.Join("\n", events.Where(item => EventType(item) is "session.error" or "tool.failed")));

            deleted.Should().BeTrue();
            stopped.Should().BeTrue();
            uploaded.Should().Be(initial);
            gitCommands.Should().Be(0);
            uploadedHead.Should().Be(secondCommit);
            patched.Should().Be("new\n");
            newParentUid.Should().Be(1000);
            turns.Should().Be(withGit ? 6 : 4);

            if (withGit)
            {
                var begun = events.Single(item => EventType(item) == "session.started").GetProperty("data");
                begun.GetProperty("workerProfileId").GetGuid().Should().Be(workerProfile!.Value);
                begun.GetProperty("providerProfileId").GetGuid().Should().Be(providerProfile!.Value);
                begun.GetProperty("worker").GetProperty("hostname").GetString().Should().Be("worker.example");
                begun.GetProperty("model").GetProperty("id").GetString().Should().Be(modelId);
                var imported = events.Single(item => EventType(item) == "workspace.imported").GetProperty("data");
                imported.GetProperty("root").GetString().Should().Be(snapshot);
                imported.GetProperty("git").GetProperty("commit").GetString().Should().Be(firstCommit);
                await using var checkpoint = await gui.GetStreamAsync(checkpointLocation!, token);
                await using var reader = new TarReader(checkpoint);
                (await reader.GetNextEntryAsync(cancellationToken: token))!.Name.Should().Be("checkpoint.txt");
                (await reader.GetNextEntryAsync(cancellationToken: token)).Should().BeNull();
                using var inactive = await gui.GetAsync(location + "/processes", token);
                inactive.StatusCode.Should().Be(HttpStatusCode.Conflict);
                events.Where(item => EventType(item) == "task.finished").Should().HaveCount(2);

                events.Single(item => EventType(item) == "task.queued").GetProperty("data").GetProperty("taskId")
                    .GetGuid().Should().Be(followup!.Value);

                using var closed =
                    await gui.PostAsJsonAsync(location + "/tasks", new CreateAgentTaskRequest("Too late"), token);

                closed.StatusCode.Should().Be(HttpStatusCode.Conflict);
            }

            var calls =
                events.Where(item => EventType(item) == "model.request")
                .Select(item => item.GetProperty("data")).ToArray();

            calls.Should().HaveCount(turns);
            calls.Select(call => call.GetProperty("model").GetString()).Should().OnlyContain(value => value == modelId);

            calls.Select(call => call.GetProperty("endpoint").GetString()).Should().OnlyContain(
                value => value == model.Endpoint);

            string.Join('\n', events).Should().NotContain(modelKey);
            var final = events.Single(item => EventType(item) == "workspace.snapshot");
            final.GetProperty("data").GetProperty("root").GetString().Should().Be(snapshot);
            await using var workspace = await gui.GetStreamAsync(location + "/workspace", token);
            await using var tar = new TarReader(workspace, leaveOpen: true);
            (await tar.GetNextEntryAsync(cancellationToken: token))!.Name.Should().Be("input.txt");

            var artifact =
                events.Select(item => item.GetProperty("data"))
                .Single(data => data.TryGetProperty("name", out var name) && name.GetString() == "sample.nettrace");

            var hash = artifact.GetProperty("object").GetProperty("hash").GetString();
            (await gui.GetByteArrayAsync(location + "/artifacts/" + hash, token)).Should().Equal(profile);

            (await gui.GetFromJsonAsync<JsonElement[]>(location + "?after=1", token))!.Should().HaveCount(
                events.Length - 1);

            async Task<AgentAttachmentResponse> AttachAsync(byte[] bytes, string mediaType, string query)
            {
                using var content = new ByteArrayContent(bytes);
                content.Headers.ContentType = new MediaTypeHeaderValue(mediaType);
                using var response = await gui.PostAsync("/api/attachments?" + query, content, token);

                response.StatusCode.Should().Be(
                    HttpStatusCode.Created,
                    await response.Content.ReadAsStringAsync(token));

                return (await response.Content.ReadFromJsonAsync<AgentAttachmentResponse>(token))!;
            }

            async Task<string> UploadAsync(string route, string mediaType, byte[] bytes)
            {
                using var content = new ByteArrayContent(bytes);
                content.Headers.ContentType = new MediaTypeHeaderValue(mediaType);
                using var response = await gui.PostAsync("/api/workspaces/" + route, content, token);
                response.StatusCode.Should().Be(HttpStatusCode.OK, await response.Content.ReadAsStringAsync(token));
                return (await response.Content.ReadFromJsonAsync<AgentEndpoints.WorkspaceUploadResponse>(token))!.Hash;
            }
        }
        finally
        {
            Environment.SetEnvironmentVariable(workerVariable, null);
            Environment.SetEnvironmentVariable(providerVariable, null);
            Filesystem.DeleteLocalDirectoryRecursive(root);
        }
    }

    private static string? EventType(JsonElement item) => item.GetProperty("type").GetString();

    [Fact]
    public void Agent_patch_preserves_text_endings_and_handles_additions_deletions_and_multiple_hunks()
    {
        const string diff =
            """
            diff --git a/src/main.txt b/src/main.txt
            index 1111111..2222222 100644
            --- a/src/main.txt
            +++ b/src/main.txt
            @@ -1,2 +1,3 @@
             keep
            -was
            +now
            +extra
            @@ -4 +5 @@
            -old
            \ No newline at end of file
            +new
            \ No newline at end of file
            --- /dev/null
            +++ b/dir/new file
            @@ -0,0 +1 @@
            +created
            --- a/remove
            +++ /dev/null
            @@ -1 +0,0 @@
            -deleted
            """;

        var token = TestContext.Current.CancellationToken;
        var edits = AgentPatch.Parse(diff);
        edits.Select(edit => edit.Path).Should().Equal("src/main.txt", "dir/new file", "remove");

        edits[0].Apply("keep\nwas\nuntouched\r\nold"u8.ToArray(), token).Should().Equal(
            "keep\nnow\nextra\nuntouched\r\nnew"u8.ToArray());

        edits[1].Apply(null, token).Should().Equal("created\n"u8.ToArray());
        edits[2].Apply("deleted\n"u8.ToArray(), token).Should().BeNull();

        var mismatch = () => edits[0].Apply("stale\n"u8.ToArray(), token);
        mismatch.Should().Throw<InvalidDataException>();
        var collision = () => edits[1].Apply([], token);
        collision.Should().Throw<InvalidDataException>();
    }

    [Theory]
    [InlineData("../escape")]
    [InlineData(".git/HEAD")]
    [InlineData("dir/.GiT/index")]
    [InlineData("/outside")]
    [InlineData("a\\b")]
    public void Agent_patch_rejects_paths_outside_the_workspace_or_in_Git_metadata(string path)
    {
        var parse = () => AgentPatch.Parse($"--- /dev/null\n+++ b/{path}\n@@ -0,0 +1 @@\n+unwanted\n");
        parse.Should().Throw<Exception>().Where(error => error is ArgumentException || error is InvalidDataException);
    }

    [Theory]
    [InlineData("-{0} prerequisite\n{0} HEAD")]
    [InlineData("@filter=blob:none\n{0} HEAD")]
    [InlineData("@object-format=sha256\n{0} HEAD")]
    [InlineData("{0} refs/heads/main")]
    [InlineData("{0} HEAD\n{0} HEAD")]
    public async Task Agent_bundle_rejects_unsupported_or_ambiguous_headers_before_checkout(string references)
    {
        var lines = references.Replace("{0}", new string('a', 40));
        using var bundle = new MemoryStream(Encoding.ASCII.GetBytes($"# v3 git bundle\n{lines}\n\n"));
        using var output = new MemoryStream();
        var checkout = () => AgentGitBundle.WriteCheckoutAsync(output, bundle, TestContext.Current.CancellationToken);
        await checkout.Should().ThrowAsync<InvalidDataException>();
        output.Length.Should().Be(0);
    }

    [Theory]
    [InlineData("2", "sha1")]
    [InlineData("3", "sha1")]
    [InlineData("3", "sha256")]
    public async Task Agent_bundle_checkout_preserves_history_index_and_executable_files(string version, string format)
    {
        var token = TestContext.Current.CancellationToken;
        var root = Filesystem.CreateRandomDirectoryInTempDirectory();

        try
        {
            var source = Directory.CreateDirectory(Path.Combine(root, "source")).FullName;
            var destination = Directory.CreateDirectory(Path.Combine(root, "checkout")).FullName;
            await GitAsync(source, token, "init", "--object-format=" + format);
            var path = Path.Combine(source, "script.sh");
            var contents = new string('a', 12000);
            await File.WriteAllTextAsync(path, contents, token);
            await GitAsync(source, token, "add", "script.sh");
            await GitAsync(source, token, "commit", "-m", "parent");
            var parent = await GitAsync(source, token, "rev-parse", "HEAD");
            await File.AppendAllTextAsync(path, " edit", token);
            await GitAsync(source, token, "add", "--chmod=+x", "script.sh");
            await GitAsync(source, token, "commit", "-m", "tip");
            var head = await GitAsync(source, token, "rev-parse", "HEAD");
            var workspace = new AgentLocalWorkspaces([source]);
            var commits = await workspace.CommitsAsync(0, null, head, 10, token);
            commits.Select(item => item.Id).Should().Equal(head, parent);
            var snapshot = await workspace.ReadCommitAsync(new(0, "", parent), token);

            Encoding.UTF8.GetString(((FileTree.FileNode)snapshot.GetNodeAtPath(["script.sh"])!).Bytes.Span)
                .Should().Be(contents);

            // A second advertised ref must not leak history outside the requested HEAD.
            var unrelated = await GitAsync(source, token, "commit-tree", "HEAD^{tree}", "-m", "unrelated");
            await GitAsync(source, token, "update-ref", "refs/heads/other", unrelated);
            var bundle = Path.Combine(root, "source.bundle");

            await GitAsync(
                source,
                token,
                "bundle",
                "create",
                "--version=" + version,
                bundle,
                "HEAD",
                "refs/heads/other");

            using var archive = new MemoryStream();
            await using var input = File.OpenRead(bundle);
            await AgentGitBundle.WriteCheckoutAsync(archive, input, token);
            archive.Position = 0;
            await TarFile.ExtractToDirectoryAsync(archive, destination, overwriteFiles: false, token);

            File.Exists(Path.Combine(destination, ".git", "objects", unrelated[..2], unrelated[2..])).Should().BeFalse();
            (await GitAsync(destination, token, "rev-parse", "HEAD")).Should().Be(head);
            (await GitAsync(destination, token, "rev-parse", "HEAD^")).Should().Be(parent);
            (await GitAsync(destination, token, "show", "HEAD^:script.sh")).Should().Be(contents);
            (await GitAsync(destination, token, "ls-files", "-s")).Should().StartWith("100755 ");
            (await GitAsync(destination, token, "remote")).Should().BeEmpty();
            // The archive targets Linux. Windows cannot represent Unix execute bits on disk.
            var fileMode = OperatingSystem.IsWindows() ? "core.filemode=false" : "core.filemode=true";
            (await GitAsync(destination, token, "-c", fileMode, "status", "--porcelain")).Should().BeEmpty();

            (await File.ReadAllTextAsync(Path.Combine(destination, "script.sh"), token)).Should().Be(
                contents + " edit");

            await GitAsync(destination, token, "fsck", "--full");

            var corrupt = await File.ReadAllBytesAsync(bundle, token);
            corrupt[^1] ^= 1;

            using var brokenBundle = new MemoryStream(corrupt);
            var checkout = () => AgentGitBundle.WriteCheckoutAsync(Stream.Null, brokenBundle, token);
            await checkout.Should().ThrowAsync<InvalidDataException>();
        }
        finally
        {
            Filesystem.DeleteLocalDirectoryRecursive(root);
        }
    }

    private static Task<string> GitAsync(string directory, CancellationToken token, params string[] arguments) =>
        GitAsync(directory, token, null, arguments);

    private static async Task<string> GitAsync(
        string directory,
        CancellationToken token,
        DateTimeOffset? date,
        params string[] arguments)
    {
        var start =
            new ProcessStartInfo("git")
            {
                WorkingDirectory = directory,
                UseShellExecute = false,
                RedirectStandardOutput = true,
                RedirectStandardError = true
            };

        foreach (var key in start.Environment.Keys.Where(key => key.StartsWith("GIT_", StringComparison.OrdinalIgnoreCase)).ToArray())
            start.Environment.Remove(key);

        start.Environment["GIT_CONFIG_NOSYSTEM"] = "1";
        start.Environment["GIT_CONFIG_GLOBAL"] = Path.Combine(directory, ".git", "unused-config");

        if (date is { } time)
        {
            start.Environment["GIT_AUTHOR_DATE"] = time.ToString("O");
            start.Environment["GIT_COMMITTER_DATE"] = time.ToString("O");
        }

        foreach (var argument in new[] { "-c", "user.name=Fixture", "-c", "user.email=fixture@example.invalid" }.Concat(arguments))
            start.ArgumentList.Add(argument);

        using var git = Process.Start(start) ?? throw new InvalidOperationException("Could not start Git.");
        var output = git.StandardOutput.ReadToEndAsync(token);
        var errors = git.StandardError.ReadToEndAsync(token);
        await Task.WhenAll(output, errors, git.WaitForExitAsync(token));

        if (git.ExitCode != 0)
            throw new InvalidOperationException(await errors);

        return (await output).Trim();
    }

    private sealed class FixtureTransport(DockerAgentTransport docker) : IAgentTransport
    {
        internal const string Fingerprint = "SHA256:fixture";

        public async Task<IAgentEnvironment> StartAsync(
            Guid sessionId,
            WorkspaceSeed seed,
            AgentWorkerRequest worker,
            Func<string, CancellationToken, Task> confirmFingerprint,
            CancellationToken token)
        {
            if (worker.Hostname == "offline.invalid")
                throw new IOException("Worker unreachable. Fixture secret: " + worker.Password);

            await confirmFingerprint(Fingerprint, token);
            return await docker.StartAsync(sessionId, seed, token);
        }
    }

    private static async Task Frame(Stream stream, byte channel, string text, CancellationToken token)
    {
        var bytes = Encoding.UTF8.GetBytes(text);
        var header = new byte[8];
        header[0] = channel;
        BinaryPrimitives.WriteInt32BigEndian(header.AsSpan(4), bytes.Length);
        await stream.WriteAsync(header, token);
        await stream.WriteAsync(bytes, token);
    }
}

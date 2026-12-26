using AwesomeAssertions;
using ElmTime.Platform.WebService;
using ElmTime.Platform.WebService.ProcessStoreSupportingMigrations;
using Microsoft.AspNetCore.Builder;
using Microsoft.AspNetCore.Hosting;
using Microsoft.AspNetCore.Hosting.Server;
using Microsoft.AspNetCore.Hosting.Server.Features;
using Microsoft.AspNetCore.Http;
using Microsoft.Extensions.DependencyInjection;
using Pine.Core.Elm;
using Pine.Core.Encodings;
using Pine.Core.Files;
using Pine.Core.IO;
using Pine.Core.PineLanguage;
using Pine.Elm.Platform;
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Net;
using System.Net.Http;
using System.Net.Http.Json;
using System.Net.Sockets;
using System.Text;
using System.Text.Json;
using System.Threading;
using System.Threading.Tasks;
using Xunit;

namespace Pine.IntegrationTests;

public class WebServiceOutgoingHttpTests
{
    private static readonly string[] s_entryFile = ["src", "Backend", "Main.elm"];

    [Fact]
    public async Task Outgoing_http_delivers_upstream_response_and_missing_credentials_to_elm()
    {
        var received = new ConcurrentQueue<(string Method, string ContentType, string Authorization, byte[] Body)>();
        var upstreamBody = """{"error":{"code":"too_many_requests"}}"""u8.ToArray();

        await using var upstream = CreateUpstream();

        upstream.MapPost(
            "/pricing-preview",
            async context =>
            {
                using var requestBody = new MemoryStream();
                await context.Request.Body.CopyToAsync(requestBody);

                var body = requestBody.ToArray();

                received.Enqueue(
                    (context.Request.Method,
                    context.Request.Headers.ContentType.ToString(),
                    context.Request.Headers.Authorization.ToString(),
                    body));

                if (context.Request.Headers.Authorization.Count is 0)
                {
                    context.Response.StatusCode = StatusCodes.Status401Unauthorized;
                    return;
                }

                if (body.Length is 0)
                {
                    context.Response.StatusCode = StatusCodes.Status204NoContent;
                    return;
                }

                context.Response.StatusCode = StatusCodes.Status429TooManyRequests;
                context.Response.ContentType = "application/json";
                context.Response.Headers.RetryAfter = "15";
                await context.Response.Body.WriteAsync(upstreamBody);
            });

        await upstream.StartAsync();

        var address = GetUpstreamAddress(upstream);

        var keyName = "PINE_TEST_PADDLE_API_KEY_" + Guid.NewGuid().ToString("N");
        const string fakeKey = "test-only-key";

        var source = PaddleExampleSource(address, keyName);

        await using var service = CreateService(source);

        var payload =
            Encoding.UTF8.GetBytes("{\"items\":[{\"price_id\":\"pri_test\",\"quantity\":1}],\"test\":\"\u00e9\"}");

        Environment.SetEnvironmentVariable(keyName, fakeKey);

        try
        {
            var response = await SendAsync(service, "1", "POST", payload);

            var request = received.Should().ContainSingle().Which;
            request.Method.Should().Be("POST");
            request.ContentType.Should().Be("application/json");
            request.Authorization.Should().Be("Bearer " + fakeKey);
            request.Body.Should().Equal(payload);

            response.StatusCode.Should().Be(429);
            RequireBody(response).Should().Equal(upstreamBody);
            FindHeader(response, "Content-Type").Should().Equal("application/json");
            FindHeader(response, "Retry-After").Should().Equal("15");

            var noContent = await SendAsync(service, "2", "POST", null);
            noContent.StatusCode.Should().Be(204);
            noContent.Body.HasValue.Should().BeFalse();
        }
        finally
        {
            Environment.SetEnvironmentVariable(keyName, null);
        }

        var missingKeyResponse = await SendAsync(service, "3", "POST", payload);

        missingKeyResponse.StatusCode.Should().Be(401);
        received.Should().HaveCount(3);
        received.Last().Authorization.Should().BeEmpty();
    }

    [Fact]
    public async Task Web_service_admin_event_log_correlates_requests_and_retains_redacted_contents()
    {
        var received = new ConcurrentQueue<string>();

        await using var upstream = CreateUpstream();

        upstream.MapPost(
            "/pricing-preview",
            (HttpContext context) =>
            {
                received.Enqueue(context.Request.Headers.Authorization.ToString());
                return Results.NoContent();
            });

        await upstream.StartAsync();

        var keyName = "PINE_TEST_LOG_HTTP_KEY_" + Guid.NewGuid().ToString("N");
        const string fakeKey = "test-only-log-key";
        var source = PaddleExampleSource(GetUpstreamAddress(upstream), keyName);
        var path = StartupAdminInterface.PathApiEventLog;
        var eventsPath = path + "/events";
        string publicAddress;

        using (var listener = new TcpListener(IPAddress.Loopback, 0))
        {
            listener.Start();
            publicAddress = "http://" + listener.LocalEndpoint;
        }

        using var setup =
            WebHostAdminInterfaceTestSetup.Setup(
                webAppBuilderMap: null,
                fileStore: new FileStoreFromConcurrentDictionary(),
                deployAppAndInitElmState: FileTreeEncoding.Encode(source),
                adminWebHostUrlOverride: "http://127.0.0.1:0",
                publicWebHostUrlOverride: publicAddress);

        await using var host = setup.StartWebHost();
        using var admin = new HttpClient { BaseAddress = new Uri(GetUpstreamAddress(host)) };
        using var publicClient = setup.BuildPublicAppHttpClient();
        using var timeout = new CancellationTokenSource(TimeSpan.FromSeconds(30));

        using (var unauthorized = await admin.GetAsync(path, timeout.Token))
        {
            unauthorized.StatusCode.Should().Be(HttpStatusCode.Unauthorized);
        }

        setup.SetDefaultRequestHeaderAuthorizeForAdmin(admin);

        var status = await admin.GetFromJsonAsync<JsonElement>(path, timeout.Token);
        var processId = status.GetProperty("processId").GetGuid();
        status.GetProperty("hostProcessId").GetInt32().Should().Be(Environment.ProcessId);

        var queues = status.GetProperty("queues");
        queues.GetProperty("update").GetProperty("capacity").GetInt32().Should().Be(10);
        queues.GetProperty("command").GetProperty("capacity").GetInt32().Should().Be(10);
        queues.GetProperty("process").GetProperty("count").GetInt32().Should().Be(1);

        try
        {
            Environment.SetEnvironmentVariable(keyName, fakeKey);

            using var request = JsonContent.Create(new { test = "body" });
            using var response = await publicClient.PostAsync("/", request, timeout.Token);
            response.StatusCode.Should().Be(HttpStatusCode.NoContent);
        }
        finally
        {
            Environment.SetEnvironmentVariable(keyName, null);
        }

        received.Should().ContainSingle().Which.Should().Be("Bearer " + fakeKey);

        var listing = await admin.GetFromJsonAsync<JsonElement>(eventsPath, timeout.Token);

        var entries = listing.GetProperty("entries").EnumerateArray().ToArray();

        entries.Select(entry => entry.GetProperty("name").GetString()).Should()
            .Equal("started", "httpRequest", "SendHttpRequest", "commandResponse", "RespondToHttpRequest");

        var incoming = entries[1];
        var command = entries[2];
        var callback = entries[3];
        var responseCommand = entries[4];

        command.GetProperty("causeId").GetInt64().Should().Be(incoming.GetProperty("id").GetInt64());
        callback.GetProperty("causeId").GetInt64().Should().Be(command.GetProperty("id").GetInt64());
        responseCommand.GetProperty("causeId").GetInt64().Should().Be(callback.GetProperty("id").GetInt64());

        var requestId = incoming.GetProperty("httpRequestId").GetString();
        callback.GetProperty("httpRequestId").GetString().Should().Be(requestId);
        responseCommand.GetProperty("httpRequestId").GetString().Should().Be(requestId);
        callback.GetProperty("stateIndex").GetInt64().Should().Be(0);
        callback.GetProperty("resultingStateIndex").GetInt64().Should().Be(0);
        command.GetProperty("time").GetDateTimeOffset().Should().NotBe(default);
        command.TryGetProperty("contents", out _).Should().BeFalse();

        var commandId = command.GetProperty("id").GetInt64();
        var commandPath = $"{eventsPath}/{processId:D}/{commandId}";
        var detail = await admin.GetFromJsonAsync<JsonElement>(commandPath, timeout.Token);
        detail.GetProperty("reference").GetProperty("processId").GetGuid().Should().Be(processId);

        var contents = detail.GetProperty("contents");
        contents.GetProperty("environmentRedacted").GetBoolean().Should().BeTrue();

        var loggedRequest = contents.GetProperty("request");

        var auth =
            loggedRequest.GetProperty("headers").EnumerateArray()
            .Should().ContainSingle(header => header.GetProperty("name").GetString() == "Authorization").Which;

        auth.GetProperty("values")[0].GetString().Should().Be("Bearer <redacted>");
        Encoding.UTF8.GetString(loggedRequest.GetProperty("body").GetBytesFromBase64()).Should().Contain("\"body\"");

        var all = await admin.GetFromJsonAsync<JsonElement>(eventsPath + "?includeContents=true", timeout.Token);
        all.GetProperty("entries").GetArrayLength().Should().Be(entries.Length);
        all.GetRawText().Should().NotContain(fakeKey);

        all.GetProperty("entries")[3].GetProperty("contents").GetProperty("input").GetProperty("result")
            .GetProperty("response").GetProperty("statusCode").GetInt32().Should().Be(204);

        var loggedState =
            ProcessStoreReaderInFileStore.DeserializeValueFromJsonString(
                all.GetProperty("entries")[3].GetProperty("contents").GetProperty("stateAfter").GetRawText());

        var initialState =
            ProcessStoreReaderInFileStore.DeserializeValueFromJsonString(
                all.GetProperty("entries")[0].GetProperty("contents").GetProperty("state").GetRawText());

        loggedState.Should().Be(initialState);

        using (var invalid =
               await admin.PutAsJsonAsync(path + "/configuration", new { capacities = new { command = -1 } }, timeout.Token))
        {
            invalid.StatusCode.Should().Be(HttpStatusCode.BadRequest);
        }

        using (var updated =
               await admin.PutAsJsonAsync(path + "/configuration", new { capacities = new { command = 1 } }, timeout.Token))
        {
            updated.EnsureSuccessStatusCode();
        }

        using (var evicted = await admin.GetAsync(commandPath, timeout.Token))
        {
            evicted.StatusCode.Should().Be(HttpStatusCode.NotFound);
        }

        var commands =
            await admin.GetFromJsonAsync<JsonElement>(eventsPath + $"?kind=command&after={commandId}", timeout.Token);

        commands.GetProperty("entries").EnumerateArray().Should().ContainSingle().Which
            .GetProperty("name").GetString().Should().Be("RespondToHttpRequest");

        using (var disabled =
               await admin.PutAsJsonAsync(path + "/configuration", new { capacities = new { update = 0 } }, timeout.Token))
        {
            disabled.EnsureSuccessStatusCode();
        }

        using (var response = await publicClient.GetAsync("/", timeout.Token))
        {
            response.StatusCode.Should().Be(HttpStatusCode.MethodNotAllowed);
        }

        var afterDisable = await admin.GetFromJsonAsync<JsonElement>(path, timeout.Token);
        afterDisable.GetProperty("queues").GetProperty("update").GetProperty("count").GetInt32().Should().Be(0);
        afterDisable.GetProperty("queues").GetProperty("command").GetProperty("count").GetInt32().Should().Be(1);

        await host.StopAsync(timeout.Token);

        await using var restartedHost = setup.StartWebHost();
        using var restartedAdmin = new HttpClient { BaseAddress = new Uri(GetUpstreamAddress(restartedHost)) };
        setup.SetDefaultRequestHeaderAuthorizeForAdmin(restartedAdmin);
        using var restartTimeout = new CancellationTokenSource(TimeSpan.FromSeconds(10));

        var restarted = await restartedAdmin.GetFromJsonAsync<JsonElement>(eventsPath, restartTimeout.Token);
        restarted.GetProperty("processId").GetGuid().Should().NotBe(processId);

        restarted.GetProperty("entries").EnumerateArray().Should().ContainSingle().Which
            .GetProperty("name").GetString().Should().Be("started");

        using var gone = await restartedAdmin.GetAsync(commandPath, restartTimeout.Token);
        gone.StatusCode.Should().Be(HttpStatusCode.NotFound);

        await restartedHost.StopAsync(restartTimeout.Token);
    }

    [Fact]
    public async Task Outgoing_http_builder_transforms_environment_without_persisting_the_request()
    {
        var received =
            new TaskCompletionSource<(string Header, string Body)>(TaskCreationOptions.RunContinuationsAsynchronously);

        await using var upstream = CreateUpstream();

        upstream.MapPost(
            "/",
            async context =>
            {
                using var reader = new StreamReader(context.Request.Body);

                received.TrySetResult(
                    (context.Request.Headers["X-Test-Key"].ToString(), await reader.ReadToEndAsync()));

                context.Response.StatusCode = StatusCodes.Status204NoContent;
            });

        await upstream.StartAsync();

        var keyName = "PINE_TEST_HTTP_KEY_" + Guid.NewGuid().ToString("N");
        var unlistedKeyName = keyName + "_UNLISTED";
        const string fakeKey = "test-only-\"key\"";

        var main =
            $$"""
            module Backend.Main exposing (State, webServiceMain)

            import Bytes.Encode
            import Dict
            import Json.Encode
            import Platform.WebService exposing (Command(..), WebServiceConfig)

            type alias State = Int

            webServiceMain : WebServiceConfig State
            webServiceMain =
                { init = ( 0, [] )
                , subscriptions = \_ -> { httpRequest = update, posixTimeIsPast = Nothing }
                }

            update event state =
                ( state
                , [ SendHttpRequest { request = buildRequest event.request.method, onResponse = finish event.httpRequestId } ]
                )

            buildRequest method environment =
                let
                    variables =
                        Dict.fromList environment.environmentVariables

                    key =
                        Dict.get ("{{keyName}}_" ++ method) variables |> Maybe.withDefault ""

                    body =
                        Json.Encode.object
                            [ ( "key", Json.Encode.string key )
                            , ( "unlisted", Json.Encode.bool (Dict.member "{{unlistedKeyName}}" variables) )
                            ]
                            |> Json.Encode.encode 0
                            |> Bytes.Encode.string
                            |> Bytes.Encode.encode
                in
                { method = "POST"
                , uri = "{{GetUpstreamAddress(upstream)}}/"
                , headers = [ { name = "X-Test-Key", values = [ "before:" ++ key ++ ":after" ] } ]
                , body = Just body
                }

            finish requestId result state =
                let
                    statusCode =
                        case result of
                            Ok response ->
                                response.statusCode

                            Err _ ->
                                502
                in
                ( state + 1
                , [ RespondToHttpRequest
                        { httpRequestId = requestId
                        , response = { statusCode = statusCode, headersToAdd = [], body = Nothing }
                        }
                  ]
                )
            """;

        var files = ExampleAppsTests.ExampleAppFilesFromExampleName("paddle-pricing-preview");
        var source = FileTree.FromSetOfFilesWithStringPath(files.SetItem(s_entryFile, Encoding.UTF8.GetBytes(main)));
        var store = new FileStoreFromConcurrentDictionary();
        var now = DateTimeOffset.UtcNow;

        await using (var service =
                     PersistentProcessLive.Create(
                         new ProcessAppConfig(FileTreeEncoding.Encode(source)),
                         lastAppState: null,
                         new ProcessStoreWriterInFileStore(store, () => now, store, skipWritingComponentSecondTime: true),
                         () => now))
        {
            try
            {
                Environment.SetEnvironmentVariable(keyName + "_POST", fakeKey);
                Environment.SetEnvironmentVariable(unlistedKeyName, "test-only-unlisted");

                var response =
                    await service.ProcessHttpRequestAsync(HttpRequestEvent("1", "POST", null))
                    .WaitAsync(TimeSpan.FromSeconds(10));

                response.StatusCode.Should().Be(204);

                var request = await received.Task.WaitAsync(TimeSpan.FromSeconds(10));
                request.Header.Should().Be($"before:{fakeKey}:after");

                using var body = JsonDocument.Parse(request.Body);
                body.RootElement.GetProperty("key").GetString().Should().Be(fakeKey);
                body.RootElement.GetProperty("unlisted").GetBoolean().Should().BeTrue();

                service.GetAppStateOnMainBranchAsJson()
                    .Extract(error => throw new Exception(error)).GetInt32().Should().Be(1);

                var updates = service.EventLog.Read(WebServiceEventLog.Update, after: 0);
                updates.Select(entry => entry.Reference.StateIndex).Should().Equal(0, 0);
                updates.Select(entry => entry.Reference.ResultingStateIndex).Should().Equal(0, 1);
            }
            finally
            {
                Environment.SetEnvironmentVariable(keyName + "_POST", null);
                Environment.SetEnvironmentVariable(unlistedKeyName, null);
            }
        }

        var persisted = new ProcessStoreReaderInFileStore(store);
        var recordBytes = persisted.EnumerateSerializedCompositionLogRecordsReverse().Should().ContainSingle().Which;
        var record = JsonSerializer.Deserialize<CompositionLogRecordInFile>(recordBytes);

        var loggedArguments =
            record?.compositionEvent.ApplyFunctionOnLiteralAndState?.Arguments.LiteralStringUtf8
            ?? throw new Exception("Expected a persisted response callback.");

        var args = ProcessStoreReaderInFileStore.DeserializeValueFromJsonString(loggedArguments);

        var result =
            args.Should().BeOfType<PineValue.ListValue>().Which.Items.ToArray().Should().ContainSingle().Which;

        var tag = ElmValueEncoding.ParseAsTag(result).Extract(error => throw new Exception(error));
        tag.tagName.Should().Be("Ok");

        var elmResponse =
            ElmValueEncoding.PineValueAsElmValue(tag.tagArguments.Span[0], null, null)
            .Extract(error => throw new Exception(error))
            .Should().BeOfType<ElmValue.ElmRecord>().Which;

        elmResponse.Fields.Select(field => field.FieldName).Should().BeEquivalentTo(["statusCode", "headers", "body"]);
    }

    [Fact]
    public async Task Outgoing_http_distinguishes_bodyless_responses_from_empty_content()
    {
        await using var upstream = CreateUpstream();

        upstream.MapMethods(
            "/{status:int}",
            ["GET", "HEAD"],
            (HttpContext context, int status) =>
            {
                context.Response.StatusCode = status;
                context.Response.ContentLength = HttpMethods.IsHead(context.Request.Method) ? 42 : 0;
            });

        await upstream.StartAsync();

        var address = GetUpstreamAddress(upstream);

        using var client = new OutgoingHttpClient();

        (string Method, int Status, bool HasBody)[] cases =
            [("GET", 200, true), ("HEAD", 200, false), ("GET", 205, false), ("GET", 304, false)];

        foreach (var (method, status, hasBody) in cases)
        {
            var result =
                await client.SendAsync(
                    new WebServiceInterface.HttpRequestProperties(
                        method,
                        $"{address}/{status}",
                        Body: null,
                        Headers: []));

            var response = result.Extract(error => throw new Exception(error));

            response.StatusCode.Should().Be(status);

            response.Body.HasValue.Should().Be(
                hasBody,
                "{0} with status {1} determines whether content is allowed",
                method,
                status);

            if (hasBody)
            {
                response.Body.GetValueOrDefault().IsEmpty.Should().BeTrue();
            }

            if (method is "HEAD")
            {
                response.Headers.Should()
                    .ContainSingle(header => header.Name.Equals("Content-Length", StringComparison.OrdinalIgnoreCase))
                    .Which.Values.Should().Equal("42");
            }
        }
    }

    [Theory]
    [InlineData("GET", 101, "101 Switching Protocols\r\nConnection: Upgrade\r\nUpgrade: test")]
    [InlineData("CONNECT", 200, "200 Connection Established")]
    public async Task Outgoing_http_does_not_read_upgraded_connection_as_content(
        string method,
        int status,
        string statusAndHeaders)
    {
        using var timeout = new CancellationTokenSource(TimeSpan.FromSeconds(10));
        using var upstream = new TcpListener(IPAddress.Loopback, 0);
        upstream.Start();
        using var client = new OutgoingHttpClient();

        var authority = ((IPEndPoint)upstream.LocalEndpoint).ToString();

        WebServiceInterface.HttpHeader[] headers =
            method is "CONNECT"
            ?
            [new("Host", [authority])]
            :
            [new("Connection", ["Upgrade"]), new("Upgrade", ["test"])];

        var request =
            client.SendAsync(
                new WebServiceInterface.HttpRequestProperties(method, $"http://{authority}/", Body: null, headers));

        using var connection = await upstream.AcceptTcpClientAsync(timeout.Token);
        using var stream = connection.GetStream();
        using var reader = new StreamReader(stream, Encoding.ASCII, leaveOpen: true);

        while (await reader.ReadLineAsync(timeout.Token) is { Length: > 0 })
        {
        }

        await stream.WriteAsync(
            Encoding.ASCII.GetBytes($"HTTP/1.1 {statusAndHeaders}\r\n\r\nnot HTTP content"),
            timeout.Token);

        var result = await request.WaitAsync(timeout.Token);
        var response = result.Extract(error => throw new Exception(error));

        response.StatusCode.Should().Be(status);
        response.Body.HasValue.Should().BeFalse();
    }

    [Fact]
    public async Task Outgoing_http_runtime_also_loads_unchanged_legacy_web_service_interface()
    {
        var source =
            FileTree.FromSetOfFilesWithStringPath(
                ExampleAppsTests.ExampleAppFilesFromExampleName("minimal-backend-hello-world"));

        await using var service = CreateService(source);

        var response = await SendAsync(service, "1", "GET", null);

        response.StatusCode.Should().Be(200);
        Encoding.UTF8.GetString(RequireBody(response)).Should().Be("Hello, World!");
    }

    private static FileTree PaddleExampleSource(string address, string keyName)
    {
        const string sandboxUrl = "https://sandbox-api.paddle.com/pricing-preview";
        var files = ExampleAppsTests.ExampleAppFilesFromExampleName("paddle-pricing-preview");
        var originalMain = Encoding.UTF8.GetString(files[s_entryFile].Span);
        originalMain.Should().Contain(sandboxUrl).And.Contain("\"PADDLE_API_KEY\"");

        var main =
            originalMain
            .Replace(sandboxUrl, address + "/pricing-preview", StringComparison.Ordinal)
            .Replace("\"PADDLE_API_KEY\"", "\"" + keyName + "\"", StringComparison.Ordinal);

        return FileTree.FromSetOfFilesWithStringPath(files.SetItem(s_entryFile, Encoding.UTF8.GetBytes(main)));
    }

    private static ProcessLiveRepresentation CreateService(FileTree source) =>
        ProcessLiveRepresentation.Create(
            WebServiceInterface.ConfigFromSourceFilesAndEntryFileName(source, s_entryFile),
            lastAppState: null,
            new DiscardingProgressWriter(),
            () => DateTimeOffset.UtcNow,
            artifactSourceCompositions: []);

    private static WebApplication CreateUpstream()
    {
        var builder = WebApplication.CreateSlimBuilder();
        builder.WebHost.ConfigureKestrel(options => options.Listen(IPAddress.Loopback, 0));
        return builder.Build();
    }

    private static string GetUpstreamAddress(WebApplication upstream) =>
        upstream.Services.GetRequiredService<IServer>().Features.Get<IServerAddressesFeature>()!.Addresses.Single();

    private static Task<WebServiceInterface.HttpResponse> SendAsync(
        ProcessLiveRepresentation service,
        string requestId,
        string method,
        ReadOnlyMemory<byte>? body) =>
        service.ProcessHttpRequestAsync(HttpRequestEvent(requestId, method, body))
        .WaitAsync(TimeSpan.FromSeconds(10));

    private static WebServiceInterface.HttpRequestEventStruct HttpRequestEvent(
        string requestId,
        string method,
        ReadOnlyMemory<byte>? body) =>
        new(
            requestId,
            PosixTimeMilli: 0,
            new WebServiceInterface.HttpRequestContext(ClientAddress: null),
            new WebServiceInterface.HttpRequestProperties(method, "http://localhost/", body, []));

    private static byte[] RequireBody(WebServiceInterface.HttpResponse response) =>
        (response.Body ?? throw new Exception("Expected a response body.")).ToArray();

    private static IReadOnlyList<string> FindHeader(
        WebServiceInterface.HttpResponse response,
        string name) =>
        response.HeadersToAdd.Should()
        .ContainSingle(header => header.Name.Equals(name, StringComparison.OrdinalIgnoreCase)).Which.Values;
}

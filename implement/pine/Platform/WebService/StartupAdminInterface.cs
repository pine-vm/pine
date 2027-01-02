using ElmTime.Platform.WebService.ProcessStoreSupportingMigrations;
using Microsoft.AspNetCore.Builder;
using Microsoft.AspNetCore.Hosting;
using Microsoft.AspNetCore.Http;
using Microsoft.Extensions.Configuration;
using Microsoft.Extensions.DependencyInjection;
using Microsoft.Extensions.DependencyInjection.Extensions;
using Microsoft.Extensions.Hosting;
using Microsoft.Extensions.Logging;
using Pine.Core;
using Pine.Core.Addressing;
using Pine.Core.Encodings;
using Pine.Core.Files;
using Pine.Core.Functional;
using Pine.Core.IO;
using Pine.Platform.WebService.Https;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Globalization;
using System.IO;
using System.Linq;
using System.Net.Http.Headers;
using System.Text;
using System.Threading;
using System.Threading.Tasks;

using ApiRouteMethodConfig =
    System.Func<
        Microsoft.AspNetCore.Http.HttpContext,
        ElmTime.Platform.WebService.StartupAdminInterface.PublicHostProcess?,
        System.Threading.Tasks.Task>;

namespace ElmTime.Platform.WebService;

public class StartupAdminInterface : IDisposable
{
    public static string PathApiDeployAndInitAppState => "/api/deploy-and-init-app-state";

    public static string PathApiDeployAndMigrateAppState => "/api/deploy-and-migrate-app-state";

    public static string PathApiRevertProcessTo => "/api/revert-process-to";

    public static string PathApiElmAppState => "/api/elm-app-state";

    public static string PathApiGetDeployedAppConfig => "/api/get-deployed-app-config";

    public static string PathApiReplaceProcessHistory => "/api/replace-process-history";

    public static string PathApiTruncateProcessHistory => "/api/truncate-process-history";

    public static string PathApiProcessHistoryFileStore => "/api/process-history-file-store";

    public static string PathApiProcessHistoryFileStoreGetFileContent =>
        PathApiProcessHistoryFileStore + "/get-file-content";

    public static string PathApiProcessHistoryFileStoreListFilesInDirectory =>
        PathApiProcessHistoryFileStore + "/list-files-in-directory";

    public static string PathApiListDatabaseFunctions => "/api/list-database-functions";

    public static string PathApiApplyDatabaseFunction => "/api/apply-database-function";

    public static string PathApiGuiRequest => "/api/gui";

    public static string PathApiEventLog => WebServiceEventLogApi.Path;

    public static IReadOnlyList<string> WebServiceConfigFilePathDefault => ["web-service.json"];

    public static IReadOnlyList<IReadOnlyList<string>> WebServiceConfigFilePathAlternatives =>
        [
            WebServiceConfigFilePathDefault,

            /*
             * Support smooth migration of projects with backwards compatibility here:
             * Support the name used before 2023-05 as alternative.
             * */
            ["web-server.json"],
            ["elm-fullstack.json"]
        ];

    private readonly ILogger<StartupAdminInterface> logger;

    private readonly object avoidConcurrencyLock = new();

    private volatile PublicHostProcess? publicAppHost;

    private WebApplication? publicListener;

    internal IEnumerable<string>? PublicAppUrls => publicListener?.Urls;

    internal Exception? InitialPublicAppStartupException { get; private set; }

    private CancellationTokenSource? publicAppCancellation;

    private bool disposed;

    private readonly bool _useElm019;

    private readonly Task<Result<string, string>> _adminGuiHtml;

    public StartupAdminInterface(ILogger<StartupAdminInterface> logger, bool useElm019 = false)
    {
        this.logger = logger;
        TaskScheduler.UnobservedTaskException += LogUnobservedTaskException;

        _useElm019 = useElm019;

        _adminGuiHtml =
            (useElm019 ? Gui.MakeGuiCache.MakeGuiHtmlWithElm019Task : Gui.MakeGuiCache.MakeGuiHtmlTask).Value;
    }

    private void LogUnobservedTaskException(object? sender, UnobservedTaskExceptionEventArgs eventArgs) =>
        logger.LogError(
            eventArgs.Exception,
            "Unobserved task exception in sender {Sender}",
            sender?.ToString());

    public static void ConfigureServices(IServiceCollection services, bool useElm019 = false)
    {
        services.AddSingleton(
            provider =>
            new StartupAdminInterface(provider.GetRequiredService<ILogger<StartupAdminInterface>>(), useElm019));

        services.TryAddSingleton<Func<DateTimeOffset>>(() => DateTimeOffset.UtcNow);
    }

    public void Dispose()
    {
        lock (avoidConcurrencyLock)
        {
            if (disposed)
                return;

            disposed = true;
            TaskScheduler.UnobservedTaskException -= LogUnobservedTaskException;
            StopPublicApp();

            if (publicListener != null)
            {
                using (publicListener)
                    publicListener.StopAsync(TimeSpan.FromSeconds(10)).GetAwaiter().GetResult();

                publicListener = null;
            }
        }
    }

    private void StopPublicApp()
    {
        lock (avoidConcurrencyLock)
        {
            publicAppCancellation?.Cancel();
            publicAppCancellation?.Dispose();
            publicAppCancellation = null;

            PublicHostProcess host;
            Task drained;

            lock (requests)
            {
                if (publicAppHost is not { } current)
                    return;

                host = current;
                publicAppHost = null;
                drained = host.WhenIdle();
            }

            logger.LogInformation("Begin to stop the public app.");

            host.State?.ApplicationStoppingCancellationTokenSource.Cancel();
            drained.Wait(TimeSpan.FromSeconds(10));
            host.ProcessLiveRepresentation.DisposeAsync().AsTask().GetAwaiter().GetResult();
        }
    }

    private readonly object requests = new();

    private TaskCompletionSource? resumeRequests;

    public record PublicHostProcess(
        PersistentProcessLive ProcessLiveRepresentation,
        IHost WebHost)
    {
        internal PublicAppState? State { get; init; }

        // All access is under the listener's requests lock, including host selection.
        private int inFlight;

        private TaskCompletionSource? idle;

        internal void BeginRequest() => ++inFlight;

        internal void EndRequest()
        {
            if (--inFlight == 0)
            {
                idle?.TrySetResult();
                idle = null;
            }
        }

        internal Task WhenIdle() =>
            inFlight == 0
            ?
            Task.CompletedTask
            :
            (idle ??=
                new(TaskCreationOptions.RunContinuationsAsynchronously)).Task;
    }

    internal async Task DispatchPublicRequestAsync(HttpContext context)
    {
        PublicHostProcess? host;

        while (true)
        {
            Task resume;

            lock (requests)
            {
                if (resumeRequests is null)
                {
                    host = publicAppHost;
                    host?.BeginRequest();
                    break;
                }

                resume = resumeRequests.Task;
            }

            // A request waiting for cutover hasn't run any app code. Select the host
            // again after activation (or after a failed deployment resumes the old app).
            await resume.WaitAsync(context.RequestAborted);
            context.RequestAborted.ThrowIfCancellationRequested();
        }

        if (host is null)
        {
            context.Response.StatusCode = 503;
            await context.Response.WriteAsync("No application deployed.");
            return;
        }

        try
        {
            if (host.State is { } state)
                await state.HandleRequestAsync(context);

            else
                context.Response.StatusCode = StatusCodes.Status503ServiceUnavailable;
        }
        finally
        {
            lock (requests)
            {
                host.EndRequest();
            }
        }
    }

    // Only the holder of avoidConcurrencyLock can pause or resume admission.
    private void PauseForCutover(PublicHostProcess host, CancellationToken cancellationToken)
    {
        Task drained;

        lock (requests)
        {
            resumeRequests = new(TaskCreationOptions.RunContinuationsAsynchronously);
            drained = host.WhenIdle();
        }

        // Existing requests may need timer/command progress to complete.
        drained.Wait(cancellationToken);
        host.ProcessLiveRepresentation.PauseForCutover(cancellationToken);
    }

    private void ResumeAfterCutover()
    {
        lock (requests)
        {
            if (resumeRequests is null)
                return;

            resumeRequests.TrySetResult();
            resumeRequests = null;
        }
    }

    public void Configure(
        IApplicationBuilder app,
        IWebHostEnvironment env,
        IHostApplicationLifetime appLifetime,
        Func<DateTimeOffset> getDateTimeOffset,
        FileStoreForProcessStore processStoreForFileStore,
        int eventLogCountLimit = WebServiceEventLog.DefaultCountLimit)
    {
        if (env.IsDevelopment())
        {
            app.UseDeveloperExceptionPage();
        }

        var configuration = app.ApplicationServices.GetService<IConfiguration>();

        var adminPassword = configuration?.GetValue<string>(Configuration.AdminPasswordSettingKey);

        var processStoreFileStore = processStoreForFileStore.fileStore;

        // Stop promptly on graceful shutdown. Disposing the admin host without StopAsync
        // also disposes this singleton, even when ApplicationStopping never fires.
        appLifetime.ApplicationStopping.Register(Dispose);

        var processStoreWriter =
            new ProcessStoreWriterInFileStore(
                processStoreFileStore,
                getTimeForCompositionLogBatch: getDateTimeOffset,
                processStoreFileStore,
                skipWritingComponentSecondTime: true);

        // HTTP-01 must be reachable even during a deployment or before the first app exists.
        var https = app.ApplicationServices.GetService<HttpsManager>();

        void EnsurePublicListener()
        {
            if (publicListener != null)
                return;

            var listener =
                PublicAppState.BuildListener(
                    WebApplication.CreateBuilder(),
                    configuration.GetSettingPublicWebHostUrls(),
                    getDateTimeOffset,
                    https);

            if (env.IsDevelopment())
                listener.UseDeveloperExceptionPage();

            listener.Run(DispatchPublicRequestAsync);

            try
            {
                listener.StartAsync(appLifetime.ApplicationStopping).GetAwaiter().GetResult();
                publicListener = listener;

                if (https != null)
                    HttpsListener.Started(listener, https);

                logger.LogInformation("Started the public listener at '{urls}'.", string.Join(", ", listener.Urls));
            }
            catch (Exception e)
            {
                https?.Log.Write("listener.failed", $"Public listener failed to start ({e.GetType().Name}).");
                listener.DisposeAsync().AsTask().GetAwaiter().GetResult();
                throw;
            }
        }

        void StartPublicApp()
        {
            lock (avoidConcurrencyLock)
            {
                if (disposed)
                    return;

                StopPublicApp();

                if (https != null)
                    EnsurePublicListener();

                publicAppCancellation = new();

                logger.LogInformation("Begin to build the process live representation.");

                var restoreProcessResult =
                    PersistentProcessLive.LoadFromStoreAndRestoreProcess(
                        new ProcessStoreReaderInFileStore(processStoreFileStore),
                        processStoreWriter,
                        publicAppCancellation.Token,
                        getDateTimeOffset,
                        logger: logEntry => logger.LogInformation(logEntry),
                        overrideElmAppInterfaceConfig: ElmAppInterfaceConfig.Default with { UseElm019 = _useElm019 },
                        eventLogCountLimit: eventLogCountLimit);

                restoreProcessResult
                    .Unpack(
                    fromErr:
                    err =>
                    {
                        logger.LogError(err);
                        return 0;
                    },
                    fromOk:
                    restoreProcessOk =>
                    {
                        var processLiveRepresentation = restoreProcessOk.process;

                        logger.LogInformation("Completed building the process live representation.");

                        if (processLiveRepresentation?.LastAppConfig != null)
                        {
                            EnsurePublicListener();

                            var state =
                                new PublicAppState(
                                    new ServerAndElmAppConfig(
                                        ProcessHttpRequestAsync: processLiveRepresentation.ProcessHttpRequestAsync,
                                        InitOrMigrateCmds: restoreProcessOk.initOrMigrateCmds),
                                    getDateTimeOffset);

                            publicAppHost = new(processLiveRepresentation, publicListener!) { State = state };
                        }

                        return 0;
                    });
            }
        }

        try
        {
            /*
             * Attempt to start the public app immediately, but don't crash the admin interface if it fails.
             * The 'startPublicApp' can fail for example if the Elm app fails to compile.
             * The Elm app failing to compile can happen when a package author renamed their GitHub account.
             * A recent example of such a rename that caused an outage was discussed at <https://discourse.elm-lang.org/t/ryannhg-packages-renamed-to-ryan-haskell/9705>
             * 
             * By keeping the admin interface running despite such failures, we can deploy an adapted version of the Elm app to fix the issue.
             * */
            StartPublicApp();
        }
        catch (Exception e)
        {
            InitialPublicAppStartupException = e;
            logger.LogError(e, "Failed to start the public app.");
        }

        app.Run(
            AdminInterfaceRun(
                logger: logger,
                processStoreFileStore: processStoreFileStore,
                processStoreWriter: processStoreWriter,
                adminPassword: adminPassword,
                getPublicAppHost: () => publicAppHost,
                avoidConcurrencyLock: avoidConcurrencyLock,
                startPublicApp: StartPublicApp,
                stopPublicApp: StopPublicApp));
    }

    private RequestDelegate AdminInterfaceRun(
        ILogger logger,
        IFileStore processStoreFileStore,
        ProcessStoreWriterInFileStore processStoreWriter,
        string? adminPassword,
        Func<PublicHostProcess?> getPublicAppHost,
        object avoidConcurrencyLock,
        Action startPublicApp,
        Action stopPublicApp)
    {
        return
            async context =>
            await AdminInterfaceRunAsync(
                logger: logger,
                processStoreFileStore: processStoreFileStore,
                processStoreWriter: processStoreWriter,
                adminPassword: adminPassword,
                getPublicAppHost: getPublicAppHost,
                avoidConcurrencyLock: avoidConcurrencyLock,
                startPublicApp: startPublicApp,
                stopPublicApp: stopPublicApp,
                context: context);
    }

    private async System.Threading.Tasks.Task AdminInterfaceRunAsync(
        ILogger logger,
        IFileStore processStoreFileStore,
        ProcessStoreWriterInFileStore processStoreWriter,
        string? adminPassword,
        Func<PublicHostProcess?> getPublicAppHost,
        object avoidConcurrencyLock,
        Action startPublicApp,
        Action stopPublicApp,
        HttpContext context)
    {
        var bodyControlFeature = context.Features.Get<Microsoft.AspNetCore.Http.Features.IHttpBodyControlFeature>();

        bodyControlFeature?.AllowSynchronousIO = true;

        {
            context.Request.Headers.TryGetValue("Authorization", out var requestAuthorizationHeaderValue);

            context.Response.Headers.XPoweredBy = "Pine";

            _ =
                AuthenticationHeaderValue.TryParse(
                    requestAuthorizationHeaderValue.FirstOrDefault(),
                    out var requestAuthorization);

            if (!(0 < adminPassword?.Length))
            {
                context.Response.StatusCode = 403;

                await context.Response.WriteAsync(
                    "The admin interface is not available because the admin password is not yet configured.");

                return;
            }

            var buffer = new byte[400];

            var decodedRequestAuthorizationParameter =
                Convert.TryFromBase64String(requestAuthorization?.Parameter ?? "", buffer, out var bytesWritten)
                ?
                Encoding.UTF8.GetString(buffer, 0, bytesWritten)
                :
                null;

            var requestAuthorizationPassword =
                decodedRequestAuthorizationParameter?.Split(':')?.ElementAtOrDefault(1);

            if (!(string.Equals(adminPassword, requestAuthorizationPassword) &&
                string.Equals("basic", requestAuthorization?.Scheme, StringComparison.OrdinalIgnoreCase)))
            {
                context.Response.StatusCode = 401;

                context.Response.Headers.WWWAuthenticate =
                    @"Basic realm=""" + context.Request.Host + @""", charset=""UTF-8""";

                await context.Response.WriteAsync("Unauthorized");
                return;
            }
        }

        var https = context.RequestServices.GetService<HttpsManager>();

        if (https != null && await HttpsAdminApi.TryHandle(context, https))
            return;

        if (context.Request.Path.StartsWithSegments(PathApiEventLog, out var logPath))
        {
            await WebServiceEventLogApi.HandleAsync(context, logPath, getPublicAppHost()?.ProcessLiveRepresentation.EventLog);
            return;
        }

        {
            /*
             * Increase the request body size limit, which defaults to 30 megabytes in ASP.NET Core 8.
             * https://learn.microsoft.com/en-us/dotnet/api/microsoft.aspnetcore.server.kestrel.core.kestrelserverlimits.maxrequestbodysize?view=aspnetcore-8.0#microsoft-aspnetcore-server-kestrel-core-kestrelserverlimits-maxrequestbodysize
             * */

            var bodySizeFeature =
                context.Features.Get<Microsoft.AspNetCore.Http.Features.IHttpMaxRequestBodySizeFeature>();

            bodySizeFeature?.MaxRequestBodySize = 400_000_000;
        }

        async System.Threading.Tasks.Task deployElmApp(bool initElmAppState)
        {
            int? timeoutMs = null;

            if (context.Request.Query.TryGetValue(DeploymentDeadline.QueryParameter, out var parameter))
            {
                if (parameter.Count != 1 ||
                    !int.TryParse(parameter[0], NumberStyles.None, CultureInfo.InvariantCulture, out var value) ||
                    value < 1)
                {
                    context.Response.StatusCode = StatusCodes.Status400BadRequest;
                    await context.Response.WriteAsync("timeoutMs must be a single integer from 1 to 2147483647.");
                    return;
                }

                timeoutMs = value;
            }

            using var deadline =
                timeoutMs is { } ms
                ?
                new DeploymentDeadline(TimeSpan.FromMilliseconds(ms), context.RequestAborted)
                :
                null;

            try
            {
                await deployArchive(initElmAppState, deadline);
            }
            catch (OperationCanceledException ex) when (deadline != null && ex.CancellationToken == deadline.Token)
            {
                if (context.RequestAborted.IsCancellationRequested)
                    return;

                context.Response.StatusCode = StatusCodes.Status408RequestTimeout;
                await context.Response.WriteAsync("Deployment timed out before committing process history.");
            }
        }

        async Task deployArchive(bool initElmAppState, DeploymentDeadline? deadline)
        {
            var deploymentZipArchive = await Asp.CopyRequestBodyAsync(context.Request, deadline?.Token ?? default);

            FileTree deploymentTree;

            try
            {
                var files = ZipArchive.EntriesFromZipArchive(deploymentZipArchive).ToImmutableList();

                if (files.Count < 1)
                    throw new Exception("Contains no files.");

                deploymentTree = FileTree.FromSetOfFilesWithCommonFilePath(files);
            }
            catch (Exception e)
            {
                context.Response.StatusCode = 400;
                await context.Response.WriteAsync("Malformed web app config zip-archive:\n" + e);
                return;
            }

            deadline?.ThrowIfExpired();

            var deploymentPineValue = FileTreeEncoding.Encode(deploymentTree);

            var deploymentHashBase16 =
                Convert.ToHexStringLower(PineValueHashTree.ComputeHash(deploymentPineValue).Span);

            logger.LogInformation("Got request to deploy app " + deploymentHashBase16);

            deadline?.ThrowIfExpired();
            processStoreWriter.StoreComponent(deploymentPineValue);

            var deploymentEventValueInFile =
                new ValueInFileStructure
                {
                    HashBase16 = deploymentHashBase16
                };

            var compositionLogEvent =
                CompositionLogRecordInFile.CompositionEvent.EventForDeployAppConfig(
                    appConfigValueInFile: deploymentEventValueInFile,
                    initElmAppState: initElmAppState);

            await attemptContinueWithCompositionEventAndSendHttpResponse(compositionLogEvent, deadline);
        }

        Result<string, IReadOnlyList<StateShim.InterfaceToHost.NamedExposedFunction>> listDatabaseFunctions()
        {
            if (getPublicAppHost() is not { } publicAppHost)
                return "No application deployed.";

            return publicAppHost.ProcessLiveRepresentation.ListDatabaseFunctions();
        }

        Result<string, AdminInterface.ApplyDatabaseFunctionSuccess> applyDatabaseFunction(
            AdminInterface.ApplyDatabaseFunctionRequest request)
        {
            lock (avoidConcurrencyLock)
            {
                if (getPublicAppHost() is not { } publicAppHost)
                    return "No application deployed.";

                return publicAppHost.ProcessLiveRepresentation.ApplyFunctionOnMainBranch(request);
            }
        }

        IReadOnlyList<ApiRoute> apiRoutes = [];

        IEnumerable<Gui.EventToElmApp> HandleMessageFromGui(
            Gui.MessageToHost messageFromGui) =>
            messageFromGui switch
            {
                Gui.MessageToHost.ReadAdminInterfaceConfigRequest =>
                ImmutableList.Create(
                    new Gui.EventToElmApp.ReadAdminInterfaceConfigEvent(
                        new Gui.AdminInterfaceConfig(
                            elmTimeVersionId: Pine.CLI.PineCliCommand.AppVersionId,
                            httpRoutes:
                            [
                                new Gui.HttpRoute("/api/domains", ["GET"]),
                                new Gui.HttpRoute("/api/https/configuration", ["GET", "PUT"]),
                                new Gui.HttpRoute("/api/https/logs", ["GET"]),
                                .. apiRoutes.Select(
                                    apiRoute => new Gui.HttpRoute(
                                        path: apiRoute.path,
                                        methods: [.. apiRoute.methods.Keys]))
                            ],
                            databaseFunctions:
                            /*
                            listDatabaseFunctions()
                            .Extract(_ => [])
                            */
                            [])
                        )
                    ),

                _ =>
                throw new Exception("Unknown message from GUI: " + System.Text.Json.JsonSerializer.Serialize(messageFromGui))
            };

        apiRoutes =
            [
                new ApiRoute(
                    path : PathApiGetDeployedAppConfig,
                    methods :
                    ImmutableDictionary<string, ApiRouteMethodConfig>.Empty
                    .Add(
                        "get",
                        async (context, publicAppHost) =>
                        {
                            var appConfig = publicAppHost?.ProcessLiveRepresentation?.LastAppConfig.AppConfigComponent;

                            if (appConfig == null)
                            {
                                context.Response.StatusCode = 404;

                                await context.Response.WriteAsync(
                                    "I did not find an app config in the history. Looks like no app was deployed so far.");

                                return;
                            }

                            var appConfigHashBase16 =
                                Convert.ToHexStringLower(PineValueHashTree.ComputeHash(appConfig).Span);

                            var appConfigTreeResult = FileTreeEncoding.Parse(appConfig);

                            var appConfigZipArchive =
                                appConfigTreeResult
                                .Unpack(
                                    fromErr: _ => throw new Exception("Failed to parse as tree with string path"),
                                    fromOk:
                                    appConfigTree =>
                                    ZipArchive.ZipArchiveFromFiles(
                                        FileTreeExtensions.ToFlatDictionaryWithPathComparer(appConfigTree)));

                            context.Response.StatusCode = 200;
                            context.Response.Headers.ContentLength = appConfigZipArchive.LongLength;

                            context.Response.Headers.ContentDisposition =
                                new ContentDispositionHeaderValue("attachment")
                                {
                                    FileName =
                                    appConfigHashBase16 + ".zip"
                                }.ToString();

                            context.Response.Headers.ContentType =
                                new MediaTypeHeaderValue("application/zip").ToString();

                            await context.Response.Body.WriteAsync(appConfigZipArchive);
                        })),
                        new ApiRoute(
                            path: PathApiElmAppState,
                            methods:
                            ImmutableDictionary<string, ApiRouteMethodConfig>.Empty
                            .Add(
                                "get",
                                async (context, publicAppHost) =>
                                {
                                    if (publicAppHost == null)
                                    {
                                        context.Response.StatusCode = 400;
                                        await context.Response.WriteAsync("Not possible because there is no app (state).");
                                        return;
                                    }

                                    var processLiveRepresentation = publicAppHost?.ProcessLiveRepresentation;

                                    if (processLiveRepresentation is null)
                                    {
                                        context.Response.StatusCode = 500;

                                        await context.Response.WriteAsync(
                                            "Not possible because there is no Elm app deployed at the moment.");

                                        return;
                                    }

                                    var encodeAppStateResult =
                                        processLiveRepresentation.GetAppStateOnMainBranchAsJson();

                                    var appStateJsonElement =
                                        encodeAppStateResult
                                        .Extract(
                                            fromErr: err => throw new Exception("Failed to encode app state: " + err));

                                    context.Response.StatusCode = 200;

                                    context.Response.ContentType = "application/json";

                                    context.Response.Headers.ContentLength =
                                        null; // Let ASP.NET Core set the content length automatically.

                                    context.Response.Headers.ContentDisposition =
                                        new ContentDispositionHeaderValue("inline")
                                        {
                                            FileName =
                                            "app-state.json"
                                        }.ToString();

                                    await context.Response.WriteAsJsonAsync(appStateJsonElement);
                                })
                            .Add(
                                "post",
                                async (context, _) =>
                                {
                                    var totalStopwatch = System.Diagnostics.Stopwatch.StartNew();
                                    var beginTime = BytesConversions.TimeStringViewForReport(DateTimeOffset.UtcNow);

                                    var elmAppStateToSet =
                                        await System.Text.Json.JsonSerializer.DeserializeAsync<System.Text.Json.JsonElement>(
                                            context.Request.Body);

                                    Result<string, (CompositionLogRecordInFile.CompositionEvent compositionLogEvent, string)>
                                        setState;

                                    // Select the active process after reading the body. A deployment
                                    // may have replaced the host since this request was accepted.
                                    lock (avoidConcurrencyLock)
                                    {
                                        setState =
                                            getPublicAppHost() is { } host
                                            ?
                                            host.ProcessLiveRepresentation.SetStateOnMainBranchFromJson(
                                                elmAppStateToSet)
                                            :
                                            "Not possible because there is no app (state).";
                                    }

                                    var setAppStateResult =
                                        setState
                                        .Map(
                                            compositionLogEventAndResponse =>
                                            new AttemptContinueWithCompositionEventReport(
                                                beginTime: beginTime,
                                                compositionEvent: compositionLogEventAndResponse.compositionLogEvent,
                                                storeReductionReport: null,
                                                storeReductionTimeSpentMilli: null,
                                                totalTimeSpentMilli: (int)totalStopwatch.ElapsedMilliseconds,
                                                testContinueTimeSpentMilli: null,
                                                logEntries: null,
                                                result:
                                                Result<string, string>.ok(
                                                    "Successfully applied this composition event to the process.")));

                                    await WriteAsHttpResponse(setAppStateResult);
                                })),
                        new ApiRoute(
                            path: PathApiDeployAndInitAppState,
                            methods:
                            ImmutableDictionary<string, ApiRouteMethodConfig>.Empty
                            .Add("post", async (_, _) => await deployElmApp(initElmAppState: true))),
                        new ApiRoute(
                            path: PathApiDeployAndMigrateAppState,
                            methods:
                            ImmutableDictionary<string, ApiRouteMethodConfig>.Empty
                            .Add("post", async (_, _) => await deployElmApp(initElmAppState: false))),
                        new ApiRoute(
                            path: PathApiListDatabaseFunctions,
                            methods:
                            ImmutableDictionary<string, ApiRouteMethodConfig>.Empty
                            .Add(
                                "get",
                                async (context, _) =>
                                {
                                    try
                                    {
                                        var result = listDatabaseFunctions();

                                        context.Response.StatusCode =
                                            result.Unpack(fromErr: _ => 400, fromOk: _ => 200);

                                        await context.Response.WriteAsJsonAsync(result);
                                    }
                                    catch (Exception ex)
                                    {
                                        context.Response.StatusCode = 422;
                                        await context.Response.WriteAsJsonAsync("Failed with runtime exception: " + ex);
                                    }
                                })),
                        new ApiRoute(
                            path: PathApiApplyDatabaseFunction,
                            methods:
                            ImmutableDictionary<string, ApiRouteMethodConfig>.Empty
                            .Add(
                                "post",
                                async (context, _) =>
                                {
                                    try
                                    {
                                        var applyFunctionRequest =
                                            await context.Request
                                            .ReadFromJsonAsync<AdminInterface.ApplyDatabaseFunctionRequest>();

                                        if (applyFunctionRequest is null)
                                        {
                                            context.Response.StatusCode = 400;
                                            await context.Response.WriteAsJsonAsync("Request body is null or malformed.");
                                            return;
                                        }

                                        var result = applyDatabaseFunction(applyFunctionRequest);

                                        context.Response.StatusCode =
                                            result.Unpack(fromErr: _ => 400, fromOk: _ => 200);

                                        await context.Response.WriteAsJsonAsync(result);
                                    }
                                    catch (Exception ex)
                                    {
                                        context.Response.StatusCode = 422;
                                        await context.Response.WriteAsJsonAsync("Failed with runtime exception: " + ex);
                                    }
                                })),
                        new ApiRoute(
                            path: PathApiGuiRequest,
                            methods:
                            ImmutableDictionary<string, ApiRouteMethodConfig>.Empty
                            .Add(
                                "post",
                                async (context, _) =>
                                {
                                    try
                                    {
                                        var guiRequest = await context.Request.ReadFromJsonAsync<Gui.MessageToHost>();

                                        if (guiRequest is null)
                                        {
                                            context.Response.StatusCode = 400;
                                            await context.Response.WriteAsJsonAsync("Request body is null or malformed.");
                                            return;
                                        }

                                        var eventsToGui = HandleMessageFromGui(guiRequest);

                                        context.Response.StatusCode = 200;

                                        await context.Response.WriteAsJsonAsync(eventsToGui);
                                    }
                                    catch (Exception ex)
                                    {
                                        context.Response.StatusCode = 422;
                                        await context.Response.WriteAsJsonAsync("Failed with runtime exception: " + ex);
                                    }
                                })),
                        new ApiRoute(
                            path: PathApiReplaceProcessHistory,
                            methods:
                            ImmutableDictionary<string, ApiRouteMethodConfig>.Empty
                            .Add(
                                "post",
                                async (context, _) =>
                                {
                                    var historyZipArchive = await Asp.CopyRequestBodyAsync(context.Request);

                                    var replacementFiles =
                                        ZipArchive.EntriesFromZipArchive(historyZipArchive)
                                        .Select(
                                            filePathAndContent =>
                                            (path: filePathAndContent.name.Split('/', '\\').ToImmutableList(),
                                            filePathAndContent.content))
                                        .ToImmutableList();

                                    lock (avoidConcurrencyLock)
                                    {
                                        stopPublicApp();

                                        foreach (var filePath in processStoreFileStore.ListFilesInDirectory(ImmutableList<string>.Empty)
                                            .ToImmutableList())
                                        {
                                            processStoreFileStore.DeleteFile(filePath);
                                        }

                                        foreach (var (path, content) in replacementFiles)
                                            processStoreFileStore.SetFileContent(path, content.ToArray());

                                        processStoreWriter.ReloadAfterHistoryReplacement(processStoreFileStore);
                                        startPublicApp();
                                    }

                                    context.Response.StatusCode = 200;
                                    await context.Response.WriteAsync("Successfully replaced the process history.");
                                })),
            ];

        foreach (var apiRoute in apiRoutes)
        {
            if (!context.Request.Path.Equals(new PathString(apiRoute.path)))
                continue;

            var matchingMethod =
                apiRoute.methods
                .FirstOrDefault(
                    m => string.Equals(m.Key, context.Request.Method, StringComparison.InvariantCultureIgnoreCase));

            if (matchingMethod.Value is not { } matchingMethodDelegate)
            {
                var supportedMethodsNames =
                    apiRoute.methods.Keys.Select(m => m.ToUpperInvariant()).ToList();

                var guide =
                    HtmlFromLines(
                        "<h2>Method Not Allowed</h2>",
                        "",
                        context.Request.Path.ToString() +
                        " is a valid path, but the method " + context.Request.Method.ToUpperInvariant() +
                        " is not supported here.",
                        "Only following " +
                        (supportedMethodsNames.Count == 1 ? "method is" : "methods are") +
                        " supported here: " + string.Join(", ", supportedMethodsNames));

                context.Response.StatusCode = 405;
                await context.Response.WriteAsync(HtmlDocument(guide));
                return;
            }

            await matchingMethodDelegate.Invoke(context, getPublicAppHost());
            return;
        }

        if (context.Request.Path.StartsWithSegments(
            new PathString(PathApiRevertProcessTo),
            out var revertToRemainingPath))
        {
            if (!string.Equals(context.Request.Method, "post", StringComparison.InvariantCultureIgnoreCase))
            {
                context.Response.StatusCode = 405;
                await context.Response.WriteAsync("Method not supported.");
                return;
            }

            var processVersionId = revertToRemainingPath.ToString().Trim('/');

            var processVersionCompositionRecord =
                new ProcessStoreReaderInFileStore(processStoreFileStore)
                .EnumerateSerializedCompositionLogRecordsReverse()
                .FirstOrDefault(
                    compositionEntry =>
                    CompositionLogRecordInFile.HashBase16FromCompositionRecord(compositionEntry) == processVersionId);

            if (processVersionCompositionRecord == null)
            {
                context.Response.StatusCode = 404;
                await context.Response.WriteAsync("Did not find process version '" + processVersionId + "'.");
                return;
            }

            await attemptContinueWithCompositionEventAndSendHttpResponse(
                new CompositionLogRecordInFile.CompositionEvent
                {
                    RevertProcessTo = new ValueInFileStructure { HashBase16 = processVersionId },
                });

            return;
        }

        TruncateProcessHistoryReport truncateProcessHistory(TimeSpan productionBlockDurationLimit)
        {
            var beginTime = BytesConversions.TimeStringViewForReport(DateTimeOffset.UtcNow);

            var totalStopwatch = System.Diagnostics.Stopwatch.StartNew();

            const int numbersOfThreadsToDeleteFiles = 4;

            var filePathsInProcessStorePartitions =
                processStoreFileStore.ListFiles()
                .Select((s, i) => (s, i))
                .GroupBy(x => x.i % numbersOfThreadsToDeleteFiles)
                .Select(g => g.Select(x => x.s).ToImmutableList())
                .ToImmutableList();

            logger.LogInformation(
                message: nameof(truncateProcessHistory) + ": Found {filePathCount} file paths to delete",
                filePathsInProcessStorePartitions.Sum(partition => partition.Count));

            lock (avoidConcurrencyLock)
            {
                var lockStopwatch = System.Diagnostics.Stopwatch.StartNew();

                /*
                var storeReductionStopwatch = System.Diagnostics.Stopwatch.StartNew();

                var storeReductionReport =
                    getPublicAppHost()
                    ?.ProcessLiveRepresentation?.StoreReductionRecordForCurrentState(processStoreWriter).report;

                storeReductionStopwatch.Stop();

                logger.LogInformation(
                    message: nameof(truncateProcessHistory) + ": Stored reduction in {storeReductionDurationMs} ms",
                    storeReductionStopwatch.ElapsedMilliseconds);
                */

                var getFilesForRestoreStopwatch = System.Diagnostics.Stopwatch.StartNew();

                var filesForRestore =
                    PersistentProcessLive.GetFilesForRestoreProcess(
                        processStoreFileStore).files
                    .Select(filePathAndContent => filePathAndContent.Key)
                    .ToImmutableHashSet(EnumerableExtensions.EqualityComparer<IReadOnlyList<string>>());

                getFilesForRestoreStopwatch.Stop();

                var deleteFilesStopwatch = System.Diagnostics.Stopwatch.StartNew();

                var partitionsTasks =
                    filePathsInProcessStorePartitions
                    .Select(
                        partitionFilePaths => System.Threading.Tasks.Task.Run(
                            () =>
                            {
                                var partitionDeletedFilesCount = 0;

                                foreach (var filePath in partitionFilePaths)
                                {
                                    if (filesForRestore.Contains(filePath))
                                        continue;

                                    if (productionBlockDurationLimit < lockStopwatch.Elapsed)
                                        break;

                                    processStoreFileStore.DeleteFile(filePath);
                                    ++partitionDeletedFilesCount;
                                }

                                return partitionDeletedFilesCount;
                            }))
                    .ToImmutableList();

                var totalDeletedFilesCount = partitionsTasks.Sum(task => task.Result);

                deleteFilesStopwatch.Stop();

                logger.LogInformation(
                    message:
                    nameof(truncateProcessHistory) +
                    ": Deleted {totalDeletedFilesCount} files in {storeReductionDurationMs} ms",
                    totalDeletedFilesCount,
                    deleteFilesStopwatch.ElapsedMilliseconds);

                return
                    new TruncateProcessHistoryReport(
                        beginTime: beginTime,
                        filesForRestoreCount: filesForRestore.Count,
                        discoveredFilesCount: filePathsInProcessStorePartitions.Sum(partition => partition.Count),
                        deletedFilesCount: totalDeletedFilesCount,
                        storeReductionTimeSpentMilli: 0,
                        storeReductionReport: null,
                        getFilesForRestoreTimeSpentMilli: (int)getFilesForRestoreStopwatch.ElapsedMilliseconds,
                        deleteFilesTimeSpentMilli: (int)deleteFilesStopwatch.ElapsedMilliseconds,
                        lockedTimeSpentMilli: (int)lockStopwatch.ElapsedMilliseconds,
                        totalTimeSpentMilli: (int)totalStopwatch.ElapsedMilliseconds);
            }
        }

        if (context.Request.Path.Equals(new PathString(PathApiTruncateProcessHistory)))
        {
            var truncateResult = truncateProcessHistory(productionBlockDurationLimit: TimeSpan.FromMinutes(1));

            context.Response.StatusCode = 200;
            context.Response.ContentType = "application/json";
            await context.Response.WriteAsync(System.Text.Json.JsonSerializer.Serialize(truncateResult));
            return;
        }

        {
            if (context.Request.Path.StartsWithSegments(
                new PathString(PathApiProcessHistoryFileStoreGetFileContent),
                out var remainingPathString))
            {
                if (!string.Equals(context.Request.Method, "get", StringComparison.InvariantCultureIgnoreCase))
                {
                    context.Response.StatusCode = 405;
                    await context.Response.WriteAsync("Method not supported.");
                    return;
                }

                var filePathInStore =
                    remainingPathString.ToString().Trim('/').Split('/').ToImmutableList();

                var fileContent = processStoreFileStore.GetFileContent(filePathInStore);

                if (fileContent == null)
                {
                    context.Response.StatusCode = 404;
                    await context.Response.WriteAsync("No file at '" + string.Join("/", filePathInStore) + "'.");
                    return;
                }

                context.Response.StatusCode = 200;
                context.Response.ContentType = "application/octet-stream";
                await context.Response.Body.WriteAsync(fileContent.Value);
                return;
            }
        }

        {
            if (context.Request.Path.StartsWithSegments(
                new PathString(PathApiProcessHistoryFileStoreListFilesInDirectory),
                out var remainingPathString))
            {
                if (!string.Equals(context.Request.Method, "get", StringComparison.InvariantCultureIgnoreCase))
                {
                    context.Response.StatusCode = 405;
                    await context.Response.WriteAsync("Method not supported.");
                    return;
                }

                var filePathInStore =
                    remainingPathString.ToString().Trim('/').Split('/').ToImmutableList();

                var filesPaths = processStoreFileStore.ListFilesInDirectory(filePathInStore);

                var filesPathsList =
                    string.Join('\n', filesPaths.Select(path => string.Join('/', path)));

                context.Response.StatusCode = 200;
                context.Response.ContentType = "application/octet-stream";
                await context.Response.Body.WriteAsync(Encoding.UTF8.GetBytes(filesPathsList));
                return;
            }
        }

        (int statusCode, AttemptContinueWithCompositionEventReport responseReport) attemptContinueWithCompositionEvent(
            CompositionLogRecordInFile.CompositionEvent compositionLogEvent,
            DeploymentDeadline? deadline)
        {
            if (!Monitor.TryEnter(avoidConcurrencyLock, deadline?.RemainingMilliseconds ?? Timeout.Infinite))
                throw new OperationCanceledException(deadline!.Token);

            var host = getPublicAppHost();

            try
            {
                var (statusCode, report) =
                    AttemptContinueWithCompositionEventAndCommit(
                        compositionLogEvent,
                        processStoreFileStore,
                        deadline,
                        testContinueLogger: logEntry => logger.LogInformation(logEntry),
                        useElm019: _useElm019,
                        liveWriter: processStoreWriter,
                        pauseForCutover: host is null ? null : () => PauseForCutover(host, deadline?.Token ?? default));

                if (statusCode == StatusCodes.Status200OK)
                    startPublicApp();

                return (statusCode, report with { storeReductionTimeSpentMilli = 0 });
            }
            finally
            {
                if (host is not null && ReferenceEquals(host, getPublicAppHost()))
                    host.ProcessLiveRepresentation.ResumeAfterFailedCutover();

                ResumeAfterCutover();
                Monitor.Exit(avoidConcurrencyLock);
            }
        }

        async System.Threading.Tasks.Task WriteAsHttpResponse<ErrT, OkT>(Result<ErrT, OkT> result)
        {
            static string ReportAsString(object? report)
            {
                return report switch
                {
                    null => "",

                    string alreadyString => alreadyString,

                    _ =>
                    System.Text.Json.JsonSerializer.Serialize(report)
                };
            }

            var (statusCode, responseBodyString) =
                result.Unpack(
                    err => (400, ReportAsString(err)),
                    ok => (200, ReportAsString(ok)));

            context.Response.StatusCode = statusCode;
            await context.Response.WriteAsync(responseBodyString);
        }

        async System.Threading.Tasks.Task attemptContinueWithCompositionEventAndSendHttpResponse(
            CompositionLogRecordInFile.CompositionEvent compositionLogEvent,
            DeploymentDeadline? deadline = null)
        {
            var (statusCode, attemptReport) = attemptContinueWithCompositionEvent(compositionLogEvent, deadline);

            var responseBodyString =
                System.Text.Json.JsonSerializer.Serialize(
                    attemptReport,
                    options:
                    new System.Text.Json.JsonSerializerOptions
                    {
                        WriteIndented = true
                    });

            context.Response.StatusCode = statusCode;
            await context.Response.WriteAsync(responseBodyString);
        }

        if (context.Request.Path.Equals(PathString.Empty) || context.Request.Path.Equals(new PathString("/")))
        {
            var html = (await _adminGuiHtml).Unpack(fromErr: ComposeAdminGuiStaticHtml, fromOk: html => html);

            context.Response.StatusCode = 200;
            await context.Response.WriteAsync(html);
            return;
        }

        context.Response.StatusCode = 404;
        await context.Response.WriteAsync("Not Found");
    }

    private static string ComposeAdminGuiStaticHtml(string buildInteractiveGuiError)
    {
        var describeErrorElement =
            "<p " +
            HtmlAttributeCssStyle(
                ("color", "red"),
                ("white-space", "pre-wrap"),
                ("font-family", "monospace")) +
            ">Failed to build the interactive GUI:\n" + buildInteractiveGuiError + "</p>";

        return
            HtmlDocument(
                HtmlFromLines(
                    "Welcome to the Pine admin interface version " + Pine.CLI.PineCliCommand.AppVersionId + ".",
                    describeErrorElement));
    }

    public static string HtmlAttributeCssStyle(params (string property, string value)[] styles) =>
        "style=\"" +
        string.Join(" ", styles.Select(style => style.property + ": " + style.value + ";"))
        + "\"";

    private static string LinkHtmlElementFromUrl(string url) =>
        "<a href='" + url + "'>" + url + "</a>";

    private static string HtmlFromLines(params string[] lines) =>
        string.Join("<br>\n", lines);

    private record ApiRoute(
        string path,
        ImmutableDictionary<string, ApiRouteMethodConfig> methods);

    public static string HtmlDocument(string body) =>
        string.Join("\n", "<html>", "<body>", body, "</body>", "</html>");

    public static (int statusCode, AttemptContinueWithCompositionEventReport responseReport) AttemptContinueWithCompositionEventAndCommit(
        CompositionLogRecordInFile.CompositionEvent compositionLogEvent,
        IFileStore processStoreFileStore,
        Action<string>? testContinueLogger = null,
        bool useElm019 = false) =>
        AttemptContinueWithCompositionEventAndCommit(
            compositionLogEvent,
            processStoreFileStore,
            null,
            testContinueLogger,
            useElm019);

    internal static (int statusCode, AttemptContinueWithCompositionEventReport responseReport) AttemptContinueWithCompositionEventAndCommit(
        CompositionLogRecordInFile.CompositionEvent compositionLogEvent,
        IFileStore processStoreFileStore,
        DeploymentDeadline? deadline,
        Action<string>? testContinueLogger = null,
        bool useElm019 = false,
        ProcessStoreWriterInFileStore? liveWriter = null,
        Action? pauseForCutover = null)
    {
        deadline?.ThrowIfExpired();

        var beginTime = BytesConversions.TimeStringViewForReport(DateTimeOffset.UtcNow);

        var totalStopwatch = System.Diagnostics.Stopwatch.StartNew();

        var logEntries = new List<StringMessageWithTimeMilli>();

        void Log(string message)
        {
            logEntries.Add(new StringMessageWithTimeMilli(message, totalStopwatch.ElapsedMilliseconds));
            testContinueLogger?.Invoke(message);
        }

        Result<string, FileStoreReaderProjectionResult> Validate() =>
            PersistentProcessLive.TestContinueWithCompositionEvent(
                compositionLogEvent,
                processStoreFileStore,
                Log,
                useElm019,
                deadline?.Token ?? default);

        Result<string, FileStoreReaderProjectionResult> testContinueResult;

        if (liveWriter is not null && pauseForCutover is not null)
        {
            var (head, projection) = liveWriter.Project(processStoreFileStore, compositionLogEvent, deadline);

            testContinueResult =
                PersistentProcessLive.TestContinueWithProjection(
                    projection,
                    Log,
                    useElm019,
                    deadline?.Token ?? default);

            deadline?.ThrowIfExpired();

            if (testContinueResult.IsOkOrNull() is not null)
            {
                pauseForCutover();
                deadline?.ThrowIfExpired();

                // A successful migration on the earlier state says nothing about the
                // current one. Validate at most once more, now with all writers paused.
                if (head != liveWriter.HeadHash)
                {
                    Log("History advanced during validation. Validating against the latest state.");
                    testContinueResult = Validate();
                }
            }
        }
        else
        {
            testContinueResult = Validate();
        }

        // Validation may report cancellation as an ordinary compilation error.
        // Once commit starts, finish all projected writes and activation without interruption.
        deadline?.ThrowIfExpired();

        var testContinueTimeSpentMilli = totalStopwatch.ElapsedMilliseconds;

        return
            testContinueResult
            .Unpack(
                fromErr:
                error =>
                (statusCode: 400,
                new AttemptContinueWithCompositionEventReport(
                    beginTime: beginTime,
                    compositionEvent: compositionLogEvent,
                    storeReductionReport: null,
                    storeReductionTimeSpentMilli: null,
                    testContinueTimeSpentMilli: (int)testContinueTimeSpentMilli,
                    totalTimeSpentMilli: (int)totalStopwatch.ElapsedMilliseconds,
                    logEntries: logEntries,
                    result: Result<string, string>.err(error))),
                fromOk:
                testContinueOk =>
                {
                    if (liveWriter is not null)
                    {
                        // Use the same writer as the public app so its cached parent
                        // and log path advance with the committed deployment.
                        liveWriter.AppendCompositionLogRecord(compositionLogEvent);
                    }
                    else
                    {
                        foreach (var (filePath, fileContent) in testContinueOk.ProjectedFiles)
                            processStoreFileStore.SetFileContent(filePath, fileContent);
                    }

                    return
                        (statusCode: 200,
                        new AttemptContinueWithCompositionEventReport(
                            beginTime: beginTime,
                            compositionEvent: compositionLogEvent,
                            storeReductionReport: null,
                            storeReductionTimeSpentMilli: null,
                            testContinueTimeSpentMilli: (int)testContinueTimeSpentMilli,
                            totalTimeSpentMilli: (int)totalStopwatch.ElapsedMilliseconds,
                            logEntries: logEntries,
                            result:
                            Result<string, string>.ok("Successfully applied this composition event to the process.")));
                });
    }
}

public record AttemptContinueWithCompositionEventReport(
    string beginTime,
    CompositionLogRecordInFile.CompositionEvent compositionEvent,
    StoreProvisionalReductionReport? storeReductionReport,
    int? storeReductionTimeSpentMilli,
    int? testContinueTimeSpentMilli,
    int totalTimeSpentMilli,
    IReadOnlyList<StringMessageWithTimeMilli>? logEntries,
    Result<string, string> result);

public record StringMessageWithTimeMilli(
    string message,
    long timeMilli);

public record TruncateProcessHistoryReport(
    string beginTime,
    int filesForRestoreCount,
    int discoveredFilesCount,
    int deletedFilesCount,
    int lockedTimeSpentMilli,
    int totalTimeSpentMilli,
    int storeReductionTimeSpentMilli,
    StoreProvisionalReductionReport? storeReductionReport,
    int getFilesForRestoreTimeSpentMilli,
    int deleteFilesTimeSpentMilli);

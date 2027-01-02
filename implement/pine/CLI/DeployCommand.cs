using ElmTime;
using ElmTime.Platform.WebService;
using Pine.Core;
using Pine.Core.Addressing;
using Pine.Core.CLI;
using Pine.Core.Encodings;
using Pine.Core.Files;
using Pine.Core.IO;
using System;
using System.CommandLine;
using System.Globalization;

using ElmTimePlatform = ElmTime.Platform;

namespace Pine.CLI;

public static class DeployCommand
{
    public static Command Create()
    {
        var command =
            new Command(
                "deploy",
                "Deploy an app to an Elm backend process. Deployment implies migration from the previous app state if not specified otherwise.");

        var sourceArgument = PineCliCommand.RequiredArgument("source");

        var siteArgument = PineCliCommand.RequiredArgument("process-site");

        var sitePasswordOption = new Option<string?>("--site-password");

        var initAppStateOption = new Option<bool>("--init-app-state");

        var timeoutOption =
            new Option<double?>("--timeout")
            {
                Description =
                "Deployment timeout in seconds (also accepts 500ms, 10min, 1h). " +
                "Defaults to a 4-minute HTTP wait and no server or local validation deadline."
            };

        NumericOptionParsing.SetTimeParser(
            timeoutOption,
            TimeUnit.Seconds,
            seconds => seconds is { } value && (!double.IsFinite(value) || value * 1000 is < 1 or > int.MaxValue)
            ?
            "--timeout must be between 1 and 2147483647 milliseconds."
            :
            null);

        command.Add(timeoutOption);

        var useElm019Option = PineCliCommand.UseElm019Option();
        command.Add(useElm019Option);

        command.Add(sourceArgument);
        command.Add(siteArgument);
        command.Add(sitePasswordOption);
        command.Add(initAppStateOption);

        command.SetAction(
            (parseResult) =>
            {
                var source = parseResult.GetRequiredValue(sourceArgument);
                var site = parseResult.GetRequiredValue(siteArgument);
                var sitePassword = parseResult.GetValue(sitePasswordOption);
                var initAppState = parseResult.GetValue(initAppStateOption);

                var useElm019 = parseResult.GetValue(useElm019Option);

                if (useElm019 && !PineCliCommand.LooksLikeLocalSite(site))
                {
                    Console.Error.WriteLine(
                        "Remote deployments are compiled on the server. Start the receiving server with run-server --use-elm019.");

                    return 1;
                }

                var actualPassword = sitePassword ?? UserSecrets.LoadPasswordForSite(site);

                var deployReport =
                    DeployApp(
                        sourcePath: source,
                        site: site,
                        siteDefaultPassword: actualPassword,
                        initElmAppState: initAppState,
                        promptForPasswordOnConsole: true,
                        useElm019: useElm019,
                        timeout:
                        parseResult.GetValue(timeoutOption) is { } seconds
                        ?
                        TimeSpan.FromMilliseconds(Math.Round(seconds * 1000, MidpointRounding.AwayFromZero))
                        :
                        null);

                PineCliCommand.WriteReportToFileInReportDirectory(
                    reportContent:
                    System.Text.Json.JsonSerializer.Serialize(
                        deployReport,
                        PineCliCommand.ReportJsonSerializerOptions),
                    reportKind: "deploy.json");

                return deployReport.responseFromServer?.statusCode is >= 200 and < 300 ? 0 : 1;
            });

        return command;
    }

    public record DeployAppReport(
        bool initElmAppState,
        string site,
        string beginTime,
        string sourcePath,
        string sourceCompositionId,
        CompileCommand.SourceSummaryStructure sourceSummary,
        string filteredSourceCompositionId,
        PineCliCommand.ResponseFromServerReport? responseFromServer,
        string? deployException,
        int totalTimeSpentMilli);

    public static DeployAppReport DeployApp(
        string sourcePath,
        string site,
        string? siteDefaultPassword,
        bool initElmAppState,
        bool promptForPasswordOnConsole,
        bool useElm019 = false,
        TimeSpan? timeout = null)
    {
        var beginTime = BytesConversions.TimeStringViewForReport(DateTimeOffset.UtcNow);

        var totalStopwatch = System.Diagnostics.Stopwatch.StartNew();

        Console.WriteLine("Beginning to build configuration...");

        var buildResult =
            ElmTimePlatform.WebService.BuildConfigurationFromArguments.BuildConfigurationZipArchiveFromPath(
                sourcePath: sourcePath);

        var (sourceCompositionId, sourceSummary) = CompileCommand.CompileSourceSummary(buildResult.sourceTree);

        var appConfigZipArchive = buildResult.configZipArchive;

        var compiledCompositionId =
            Convert.ToHexStringLower(
                PineValueHashTree.ComputeHashSorted(
                    FileTree.FromSetOfFilesWithCommonFilePath(
                        ZipArchive.EntriesFromZipArchive(appConfigZipArchive))).Span);

        Console.WriteLine("Built app config " + compiledCompositionId + " from " + sourceCompositionId + ".");

        PineCliCommand.ResponseFromServerReport? responseFromServer = null;

        Exception? deployException = null;

        var local = PineCliCommand.LooksLikeLocalSite(site);

        try
        {
            if (!local)
            {
                var deployAddress =
                    site.TrimEnd('/') +
                    (initElmAppState
                    ?
                    ElmTimePlatform.WebService.StartupAdminInterface.PathApiDeployAndInitAppState
                    :
                    ElmTimePlatform.WebService.StartupAdminInterface.PathApiDeployAndMigrateAppState);

                if (timeout is { } duration)
                {
                    if (duration.TotalMilliseconds is < 1 or > int.MaxValue)
                        throw new ArgumentOutOfRangeException(nameof(timeout));

                    var milliseconds = (int)Math.Ceiling(duration.TotalMilliseconds);

                    deployAddress +=
                        "?" + DeploymentDeadline.QueryParameter + "=" +
                        milliseconds.ToString(CultureInfo.InvariantCulture);
                }

                Console.WriteLine(
                    "Attempting to deploy app '" + compiledCompositionId + "' to '" + deployAddress + "'...");

                using var httpResponse =
                    PineCliCommand.AttemptHttpRequest(
                        () =>
                        {
                            var httpContent = new System.Net.Http.ByteArrayContent(appConfigZipArchive);

                            httpContent.Headers.ContentType =
                                new System.Net.Http.Headers.MediaTypeHeaderValue("application/zip");

                            httpContent.Headers.ContentDisposition =
                                new System.Net.Http.Headers.ContentDispositionHeaderValue("attachment")
                                {
                                    FileName =
                                    compiledCompositionId + ".zip"
                                };

                            return
                                new System.Net.Http.HttpRequestMessage
                                {
                                    Method = System.Net.Http.HttpMethod.Post,
                                    RequestUri = PineCliCommand.MapUriForForAdminInterface(deployAddress),
                                    Content = httpContent,
                                };
                        },
                        defaultPassword: siteDefaultPassword,
                        promptForPasswordOnConsole: promptForPasswordOnConsole,
                        timeout: timeout).GetAwaiter().GetResult().httpResponse;

                var responseContentString = httpResponse.Content.ReadAsStringAsync().Result;

                Console.WriteLine(
                    "Server response: " + httpResponse.StatusCode + "\n" + responseContentString);

                object responseBodyReport = responseContentString;

                try
                {
                    responseBodyReport =
                        System.Text.Json.JsonSerializer.Deserialize<System.Text.Json.Nodes.JsonObject>(responseContentString)!;
                }
                catch
                { }

                responseFromServer =
                    new PineCliCommand.ResponseFromServerReport(
                        statusCode: (int)httpResponse.StatusCode,
                        body: responseBodyReport);
            }
            else
            {
                using var deadline = timeout is { } duration ? new DeploymentDeadline(duration) : null;

                var processStoreFileStore = new FileStoreFromSystemIOFile(site);

                var processStoreWriter =
                    new ElmTimePlatform.WebService.ProcessStoreSupportingMigrations.ProcessStoreWriterInFileStore(
                        processStoreFileStore,
                        getTimeForCompositionLogBatch: () => DateTimeOffset.UtcNow,
                        processStoreFileStore,
                        skipWritingComponentSecondTime: true);

                var appConfigTree =
                    FileTree.FromSetOfFilesWithCommonFilePath(
                        ZipArchive.EntriesFromZipArchive(appConfigZipArchive));

                var appConfigComponent = FileTreeEncoding.Encode(appConfigTree);

                deadline?.ThrowIfExpired();
                processStoreWriter.StoreComponent(appConfigComponent);

                var appConfigValueInFile =
                    new ElmTimePlatform.WebService.ProcessStoreSupportingMigrations.ValueInFileStructure
                    {
                        HashBase16 = Convert.ToHexStringLower(PineValueHashTree.ComputeHash(appConfigComponent).Span)
                    };

                var compositionLogEvent =
                    ElmTimePlatform.WebService
                    .ProcessStoreSupportingMigrations.CompositionLogRecordInFile.CompositionEvent
                    .EventForDeployAppConfig(
                        appConfigValueInFile: appConfigValueInFile,
                        initElmAppState: initElmAppState);

                var (statusCode, responseReport) =
                    ElmTimePlatform.WebService.StartupAdminInterface.AttemptContinueWithCompositionEventAndCommit(
                        compositionLogEvent,
                        processStoreFileStore,
                        deadline,
                        useElm019: useElm019);

                if (statusCode is not 200)
                    Console.Error.WriteLine("Deployment failed: " + responseReport.result);

                responseFromServer =
                    new PineCliCommand.ResponseFromServerReport(
                        statusCode: statusCode,
                        body: responseReport);
            }
        }
        catch (OperationCanceledException e)
        {
            var message =
                local
                ?
                "Deployment timed out before committing process history."
                :
                "Deployment request timed out. The server may have committed it. Check the deployed state before retrying.";

            Console.Error.WriteLine(message);
            deployException = new TimeoutException(message, e);
        }
        catch (Exception e)
        {
            Console.WriteLine("Failed with exception: " + e.Message);

            deployException = e;
        }

        return
            new DeployAppReport(
                initElmAppState: initElmAppState,
                site: site,
                beginTime: beginTime,
                sourcePath: sourcePath,
                sourceCompositionId: sourceCompositionId,
                sourceSummary: sourceSummary,
                filteredSourceCompositionId: compiledCompositionId,
                responseFromServer: responseFromServer,
                deployException: deployException?.ToString(),
                totalTimeSpentMilli: (int)totalStopwatch.ElapsedMilliseconds);
    }
}

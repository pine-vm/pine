using ElmTime;
using ElmTime.Platform.WebService;
using Microsoft.AspNetCore.Hosting;
using Microsoft.Extensions.Hosting;
using Pine.Platform.WebService.Https;
using System;
using System.CommandLine;
using System.Linq;

using static ElmTime.Platform.WebService.Configuration;

namespace Pine.CLI;

public static class RunServerCommand
{
    public static Command Create()
    {
        var command =
            new Command(
                "run-server",
                "Run a server with a web-based admin interface. The HTTP API supports deployments, migrations, and other operations to manage your app.");

        var adminUrlsDefault = "http://*:" + PineCliCommand.AdminInterfaceDefaultPort;

        var processStoreOption = new Option<string?>("--process-store");

        var processStoreReadonlyOption = new Option<string?>("--process-store-readonly");

        var deletePreviousProcessOption = new Option<bool>("--delete-previous-process");

        var adminUrlsOption =
            new Option<string?>("--admin-urls")
            {
                Description =
                "Defaults to '" + adminUrlsDefault + "'."
            };

        var adminPasswordOption = new Option<string?>("--admin-password");

        var publicAppUrlsOption =
            new Option<string?>("--public-urls")
            {
                Description =
                "Defaults to '" + string.Join(",", PublicWebHostUrlsDefault) + "'."
            };

        var copyProcessOption = new Option<string?>("--copy-process");

        var deployOption = new Option<string?>("--deploy");

        var eventLogCountLimitOption =
            new Option<int>("--event-log-count-limit-all")
            {
                Description =
                "Maximum number of entries to retain in each web service event log queue. Zero disables retention.",
                DefaultValueFactory = _ => WebServiceEventLog.DefaultCountLimit
            };

        eventLogCountLimitOption.Validators.Add(
            result =>
            {
                if (result.GetValue(eventLogCountLimitOption) < 0)
                {
                    result.AddError("--event-log-count-limit-all must be nonnegative.");
                }
            });

        var httpsStore =
            new Option<string?>("--https-store")
            {
                Description =
                "Parent directory for HTTPS state, accounts, certificates and logs (PINE_HTTPS_STORE or ./pine-https)."
            };

        var httpsState =
            new Option<string?>("--https-state") { Description = "Override HTTPS settings and rate-limit directory." };

        var httpsAccounts =
            new Option<string?>("--https-accounts") { Description = "Override ACME account key directory." };

        var httpsCertificates =
            new Option<string?>("--https-certificates")
            {
                Description =
                "Override certificate and private key directory."
            };

        var httpsLogs = new Option<string?>("--https-logs") { Description = "Override HTTPS event log directory." };

        var httpsLogFiles =
            new Option<int>("--https-log-files")
            {
                Description = "Maximum number of rotating HTTPS logs. Zero retains all files.",
                DefaultValueFactory = _ => 128
            };

        httpsLogFiles.Validators.Add(
            result =>
            {
                if (result.GetValue(httpsLogFiles) < 0)
                    result.AddError("--https-log-files must be nonnegative.");
            });

        command.Add(httpsLogFiles);
        command.Add(httpsStore);
        command.Add(httpsState);
        command.Add(httpsAccounts);
        command.Add(httpsCertificates);
        command.Add(httpsLogs);

        var useElm019Option = PineCliCommand.UseElm019Option();
        command.Add(useElm019Option);

        command.Add(processStoreOption);
        command.Add(processStoreReadonlyOption);
        command.Add(deletePreviousProcessOption);
        command.Add(adminUrlsOption);
        command.Add(adminPasswordOption);
        command.Add(publicAppUrlsOption);
        command.Add(copyProcessOption);
        command.Add(deployOption);
        command.Add(eventLogCountLimitOption);

        command.SetAction(
            (parseResult) =>
            {
                var processStorePath = parseResult.GetValue(processStoreOption);
                var processStoreReadonlyPath = parseResult.GetValue(processStoreReadonlyOption);
                var deletePreviousProcess = parseResult.GetValue(deletePreviousProcessOption);
                var adminUrls = parseResult.GetValue(adminUrlsOption);
                var adminPassword = parseResult.GetValue(adminPasswordOption);
                var publicUrls = parseResult.GetValue(publicAppUrlsOption);
                var copyProcess = parseResult.GetValue(copyProcessOption);
                var deploy = parseResult.GetValue(deployOption);

                var publicAppUrls =
                    publicUrls?.Split(',').Select(url => url.Trim()).ToArray() ??
                    PublicWebHostUrlsDefault;

                var adminInterfaceUrls = adminUrls ?? adminUrlsDefault;

                using var webHost =
                    RunServer.BuildWebHostToRunServer(
                        processStorePath: processStorePath,
                        processStoreReadonlyPath: processStoreReadonlyPath,
                        adminInterfaceUrls: adminInterfaceUrls,
                        adminPassword: adminPassword,
                        publicAppUrls: publicAppUrls,
                        deletePreviousProcess: deletePreviousProcess,
                        copyProcess: copyProcess,
                        deployApp: deploy,
                        eventLogCountLimit: parseResult.GetValue(eventLogCountLimitOption),
                        useElm019: parseResult.GetValue(useElm019Option),
                        httpsStorage:
                        HttpsStorage.Under(
                            parseResult.GetValue(httpsStore) ??
                            Environment.GetEnvironmentVariable("PINE_HTTPS_STORE") ?? "pine-https",
                            parseResult.GetValue(httpsState),
                            parseResult.GetValue(httpsAccounts),
                            parseResult.GetValue(httpsCertificates),
                            parseResult.GetValue(httpsLogs)) with
                        { LogFileLimit = parseResult.GetValue(httpsLogFiles) });

                Console.WriteLine("Starting web server with admin interface...");

                webHost.StartAsync().Wait();

                Console.WriteLine(
                    "Completed starting the web server with the admin interface at '" + adminInterfaceUrls + "'.");

                webHost.WaitForShutdownAsync().Wait();

                return 0;
            });

        return command;
    }
}

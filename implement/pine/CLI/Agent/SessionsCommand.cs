using Microsoft.AspNetCore.Builder;
using Microsoft.AspNetCore.Hosting;
using Microsoft.AspNetCore.Http;
using Microsoft.Extensions.DependencyInjection;
using Pine.Core.IO;
using System;
using System.ClientModel;
using System.CommandLine;
using System.Globalization;
using System.IO;
using System.Net;
using System.Net.Http;
using System.Text.Json;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.CLI.Agent;

internal static class SessionsCommand
{
    private const string PortRange = "Port must be between 1 and 65535.";

    public static Command Create()
    {
        var port = Port("--port", 5179, "Local GUI port.");

        var workspaceRoot =
            new Option<string[]>("--workspace-root")
            {
                Description =
                "Allow this local directory and its subdirectories as session workspace sources. Repeat for more roots."
            };

        var serve =
            new Command("serve", "Serve the local UI and HTTP API for starting and observing sessions.")
            {
                port, workspaceRoot
            };

        serve.SetAction(
            parsed => RunAsync(parsed.GetValue(port), parsed.GetValue(workspaceRoot) ?? []).GetAwaiter().GetResult());

        var checkEndpoint = ModelEndpointOption();
        var checkModel = Required("--model", "OpenAI-compatible model name.");

        var check =
            new Command("check-model", "Send a synthetic Responses API request without starting a worker.")
            {
                checkEndpoint, checkModel
            };

        check.SetAction(
            parsed => CheckModelAsync(
                parsed.GetRequiredValue(checkEndpoint),
                parsed.GetRequiredValue(checkModel)).GetAwaiter().GetResult());

        return new Command("sessions", "Start, observe, and review sessions.") { serve, check };
    }

    private static Option<string> ModelEndpointOption() =>
        new("--model-endpoint")
        {
            Description = "Responses API base URL, typically ending with /v1/.",
            DefaultValueFactory = _ => AgentModelTarget.DefaultEndpoint
        };

    private static Option<string> Required(string name, string description) =>
        new(name) { Description = description, Required = true };

    private static Option<int> Port(string name, int fallback, string description)
    {
        var port = new Option<int>(name) { Description = description, DefaultValueFactory = _ => fallback };
        NumericOptionParsing.SetIntegerParser(port, value => value is < 1 or > 65535 ? PortRange : null);
        return port;
    }

    private static async Task<int> RunAsync(int port, string[] workspaceRoots)
    {
        try
        {
            var localWorkspaces = new AgentLocalWorkspaces(workspaceRoots);
            var storage = AgentSessionStorage.Open(Filesystem.PineStateDirectory, Filesystem.LegacyPineCacheDirectory);
            var builder = WebApplication.CreateBuilder();
            builder.WebHost.ConfigureKestrel(options => options.Listen(IPAddress.Loopback, port));
            builder.Services.AddProblemDetails();
            builder.Services.AddSingleton(storage.Objects);

            builder.Services.AddSingleton<IAgentAttachments>(
                new AgentAttachments(
                    Path.Combine(Filesystem.PineStateDirectory, "sessions", "v1", "attachments"),
                    storage.Objects));

            builder.Services.AddSingleton<IAgentLocalWorkspaces>(localWorkspaces);
            builder.Services.AddSingleton<IAgentTransport, SshDockerAgentTransport>();
            builder.Services.AddSingleton<IAgentModel, AgentModel>();
            builder.Services.AddSingleton(storage.Journals);
            builder.Services.AddSingleton<IAgentSessions, AgentSessions>();

            builder.Services.AddSingleton<IAgentConnections>(
                services => new AgentConnections(
                    Path.Combine(Filesystem.PineStateDirectory, "connections"),
                    services.GetRequiredService<IAgentModel>()));

            await using var app = builder.Build();
            app.UseExceptionHandler();
            app.UseStatusCodePages();

            app.Use(
                async (context, next) =>
                {
                    var host = context.Request.Host.Host;

                    if ((host is not "127.0.0.1" &&
                        !string.Equals(host, "localhost", StringComparison.OrdinalIgnoreCase)) ||
                        ((HttpMethods.IsPost(context.Request.Method) || HttpMethods.IsPut(context.Request.Method)) &&
                        context.Request.Headers["X-Pine-Agent"] != "1"))
                    {
                        context.Response.StatusCode = StatusCodes.Status403Forbidden;
                        return;
                    }

                    context.Response.Headers.CacheControl = "no-store";
                    context.Response.Headers["X-Content-Type-Options"] = "nosniff";
                    await next(context);
                });

            app.MapAgent();
            app.MapAttachments();
            app.MapLocalWorkspaces();
            app.MapConnections();
            Console.WriteLine($"Pine Sessions: http://127.0.0.1:{port.ToString(CultureInfo.InvariantCulture)}");
            await app.RunAsync();
            return 0;
        }
        catch (Exception error) when (error is ArgumentException or IOException or UnauthorizedAccessException or System.Net.Sockets.SocketException)
        {
            Console.Error.WriteLine("Could not start Pine Sessions: " + error.Message);
            return 1;
        }
    }

    private static async Task<int> CheckModelAsync(string endpoint, string model)
    {
        try
        {
            var target = AgentModelTarget.Parse(new AgentModelRequest(endpoint, model));

            if (target.Endpoint.AbsoluteUri != AgentModelTarget.DefaultEndpoint)
                target = target with { ApiKey = Environment.GetEnvironmentVariable("PINE_MODEL_API_KEY") };

            var client = new AgentModel();
            using var timeout = new CancellationTokenSource(TimeSpan.FromSeconds(45));

            var request =
                AgentProtocol.BuildRequest(
                    target,
                    [
                    JsonSerializer.SerializeToElement(
                        new { role = "user", content = "Reply with OK. Do not call tools." })
                    ],
                    git: false);

            var response = await client.RespondAsync(target, request, timeout.Token);

            if (!response.TryGetProperty("status", out var status) || status.GetString() != "completed" ||
                !response.TryGetProperty("output", out var output) || output.GetArrayLength() == 0)
            {
                Console.Error.WriteLine("The model endpoint did not return a completed response with output.");
                return 1;
            }

            Console.WriteLine(
                $"Responses API check passed for {model} at {target.Endpoint.GetLeftPart(UriPartial.Authority)}.");

            return 0;
        }
        catch (ClientResultException error)
        {
            Console.Error.WriteLine($"Responses API check failed (HTTP {error.Status}).");
            return 1;
        }
        catch (Exception error) when (error is ArgumentException or HttpRequestException or
            JsonException or InvalidOperationException or OperationCanceledException)
        {
            Console.Error.WriteLine("Responses API check failed: " + error.Message);
            return 1;
        }
    }

}

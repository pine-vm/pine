using ElmTime.Platform.WebService.ProcessStoreSupportingMigrations;
using Microsoft.AspNetCore.Http;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;
using System.Globalization;
using System.Linq;
using System.Text.Json;
using System.Text.Json.Serialization;
using System.Threading.Tasks;

namespace ElmTime.Platform.WebService;

internal static class WebServiceEventLogApi
{
    internal const string Path = "/api/event-log";

    private static readonly JsonSerializerOptions s_jsonOptions =
        new(JsonSerializerDefaults.Web)
        {
            Converters = { new LogPineValueConverter() }
        };

    private sealed class LogPineValueConverter : JsonConverter<PineValue>
    {
        public override PineValue Read(ref Utf8JsonReader reader, Type typeToConvert, JsonSerializerOptions options) =>
            throw new NotSupportedException("Event log values are not accepted as input.");

        public override void Write(Utf8JsonWriter writer, PineValue value, JsonSerializerOptions options) =>
            writer.WriteRawValue(ProcessStoreWriterInFileStore.SerializeValueToJsonString(value));
    }

    private record ConfigurationUpdate(Dictionary<string, int>? Capacities);

    private record EventContents(WebServiceEventLog.EventReference Reference, object Contents);

    public static async Task HandleAsync(HttpContext context, PathString remainingPath, WebServiceEventLog? log)
    {
        context.Response.Headers.CacheControl = "no-store";

        if (log is null)
        {
            await ErrorAsync(context, 404, "No web service app is running.");
            return;
        }

        if (remainingPath.Equals("/configuration"))
        {
            if (!HttpMethods.IsPut(context.Request.Method))
            {
                await MethodNotAllowedAsync(context, "PUT");
                return;
            }

            await UpdateConfigurationAsync(context, log);
            return;
        }

        if (!HttpMethods.IsGet(context.Request.Method))
        {
            await MethodNotAllowedAsync(context, "GET");
            return;
        }

        if (!remainingPath.HasValue || remainingPath.Equals("/"))
        {
            await WriteStatusAsync(context, log);
            return;
        }

        if (remainingPath.Equals("/events"))
        {
            await ListEventsAsync(context, log);
            return;
        }

        var segments = remainingPath.Value?.Split('/');

        if (segments is ["", "events", var process, var eventId] &&
            Guid.TryParseExact(process, "D", out var processId) &&
            processId == log.ProcessId &&
            long.TryParse(eventId, NumberStyles.None, CultureInfo.InvariantCulture, out var id) &&
            log.Find(id) is { } entry)
        {
            await context.Response.WriteAsJsonAsync(
                new EventContents(entry.Reference, entry.Contents.Value),
                s_jsonOptions,
                context.RequestAborted);

            return;
        }

        await ErrorAsync(context, 404, "No retained event at this address.");
    }

    private static async Task UpdateConfigurationAsync(HttpContext context, WebServiceEventLog log)
    {
        if (!context.Request.HasJsonContentType())
        {
            await ErrorAsync(context, 415, "Expected a JSON object with capacities.");
            return;
        }

        ConfigurationUpdate? update;

        try
        {
            update = await context.Request.ReadFromJsonAsync<ConfigurationUpdate>(context.RequestAborted);
        }
        catch (JsonException)
        {
            await ErrorAsync(context, 400, "Expected a JSON object with integer capacities.");
            return;
        }

        if (update?.Capacities is not { Count: > 0 } capacities)
        {
            await ErrorAsync(context, 400, "Specify at least one queue capacity.");
            return;
        }

        var queues = log.Queues();

        foreach (var (kind, capacity) in capacities)
        {
            if (!queues.ContainsKey(kind) || capacity < 0)
            {
                await ErrorAsync(context, 400, "Capacities must be nonnegative counts for known queue kinds.");
                return;
            }
        }

        log.SetCapacities(capacities);

        await WriteStatusAsync(context, log);
    }

    private static async Task ListEventsAsync(HttpContext context, WebServiceEventLog log)
    {
        var query = context.Request.Query;
        var kind = query["kind"].Count is 0 ? null : query["kind"].ToString();

        if (kind is not null && !log.Queues().ContainsKey(kind))
        {
            await ErrorAsync(context, 400, "Unknown log queue kind.");
            return;
        }

        long after = 0;

        if (query.TryGetValue("after", out var afterParameter) &&
            !long.TryParse(afterParameter, NumberStyles.None, CultureInfo.InvariantCulture, out after))
        {
            await ErrorAsync(context, 400, "Expected a nonnegative event ID for after.");
            return;
        }

        var includeContents = false;

        if (query.TryGetValue("includeContents", out var includeContentsParameter) &&
            !bool.TryParse(includeContentsParameter, out includeContents))
        {
            await ErrorAsync(context, 400, "Expected true or false for includeContents.");
            return;
        }

        var entries = log.Read(kind, after);

        if (includeContents)
        {
            await context.Response.WriteAsJsonAsync(
                new { log.ProcessId, entries = entries.Select(entry => new EventContents(entry.Reference, entry.Contents.Value)) },
                s_jsonOptions,
                context.RequestAborted);

            return;
        }

        await context.Response.WriteAsJsonAsync(
            new { log.ProcessId, entries = entries.Select(entry => entry.Reference) },
            s_jsonOptions,
            context.RequestAborted);
    }

    private static Task WriteStatusAsync(HttpContext context, WebServiceEventLog log) =>
        context.Response.WriteAsJsonAsync(
            new { log.ProcessId, log.HostProcessId, queues = log.Queues() },
            s_jsonOptions,
            context.RequestAborted);

    private static Task MethodNotAllowedAsync(HttpContext context, string method)
    {
        context.Response.Headers.Allow = method;
        return ErrorAsync(context, 405, "Method not supported.");
    }

    private static Task ErrorAsync(HttpContext context, int status, string error)
    {
        context.Response.StatusCode = status;
        return context.Response.WriteAsJsonAsync(new { error }, context.RequestAborted);
    }
}

using Microsoft.AspNetCore.Http;
using Microsoft.AspNetCore.Http.Features;
using System;
using System.IO;
using System.Linq;
using System.Text.Json;
using System.Threading.Tasks;

namespace Pine.Platform.WebService.Https;

/// <summary>Mounted only after the existing Pine administrator authentication check.</summary>
internal static class HttpsAdminApi
{
    public static async Task<bool> TryHandle(HttpContext context, HttpsManager manager)
    {
        var request = context.Request;
        var response = context.Response;

        if (!request.Path.StartsWithSegments("/api/https") &&
            !request.Path.StartsWithSegments("/api/domains"))
        {
            return false;
        }

        response.Headers.CacheControl = "no-store";
        response.Headers.XContentTypeOptions = "nosniff";
        response.Headers.ContentSecurityPolicy = "default-src 'none'; frame-ancestors 'none'";

        async Task Reply(object value, int code = 200)
        {
            response.StatusCode = code;
            await response.WriteAsJsonAsync(value, HttpsConfiguration.Json, context.RequestAborted);
        }

        async Task<T> Body<T>() where T : class =>
            await request.ReadFromJsonAsync<T>(HttpsConfiguration.Json, context.RequestAborted) ??
            throw new JsonException();

        try
        {
            if (request.Method is "PUT" or "POST" && !request.HasJsonContentType())
            {
                await Reply(new { error = "Send application/json." }, 415);
                return true;
            }

            if (context.Features.Get<IHttpMaxRequestBodySizeFeature>() is { IsReadOnly: false } limit)
                limit.MaxRequestBodySize = 131072;

            if (request.Path == "/api/https/configuration" && request.Method is "GET" or "PUT")
            {
                if (request.Method == "PUT")
                    manager.Configure(await Body<HttpsConfiguration>());

                await Reply(manager.Configuration());
            }
            else if (request.Path == "/api/https/logs" && request.Method == "GET")
            {
                var query = request.Query;
                var count = 100;

                if (query.ContainsKey("limit") && !int.TryParse(query["limit"], out count))
                    throw new ArgumentException("Expected an integer limit.");

                var filter = query["address"].FirstOrDefault();

                await Reply(
                    manager.Log.Page(
                        filter == null ? null : HttpsConfiguration.Address(filter),
                        count,
                        query["before"].FirstOrDefault()));
            }
            else if (request.Path == "/api/domains" && request.Method == "GET")
            {
                await Reply(manager.List());
            }
            else if (request.Path.StartsWithSegments("/api/domains", out var tail) &&
                tail.Value?.Split('/', StringSplitOptions.RemoveEmptyEntries) is { Length: 1 or 2 } parts &&
                (parts.Length == 1 || parts[1] == "check"))
            {
                var name = HttpsConfiguration.Address(parts[0]);

                if (parts.Length == 2 && request.Method == "POST")
                    manager.Check(name);

                else if (parts.Length == 1 && request.Method == "DELETE")
                {
                    manager.Change(name, null);
                    response.StatusCode = 204;
                    return true;
                }
                else if (parts.Length == 1 && request.Method == "PUT")
                {
                    manager.Change(name, await Body<DomainPolicy>());
                    response.Headers.Location = "/api/domains/" + Uri.EscapeDataString(name);
                }
                else if (parts.Length != 1 || request.Method != "GET")
                {
                    response.StatusCode = 405;
                    return true;
                }

                if (manager.Status(name) is { } result)
                    await Reply(result, request.Method != "GET" && result.State is not ("active" or "off") ? 202 : 200);

                else
                    await Reply(new { error = "Unknown address." }, 404);
            }
            else
                response.StatusCode = 404;
        }
        catch (ArgumentException e)
        {
            await Reply(new { error = e.Message }, 400);
        }
        catch (JsonException)
        {
            await Reply(new { error = "Invalid JSON or unrecognized setting." }, 400);
        }
        catch (Exception e) when (!response.HasStarted && e is IOException or UnauthorizedAccessException)
        {
            manager.Log.Write("admin.error", "Storage operation failed (" + e.GetType().Name + ").");
            await Reply(new { error = "Unable to read or write HTTPS storage." }, 500);
        }

        return true;
    }
}

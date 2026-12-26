using Pine.Core.Functional;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Net.Http;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.Elm.Platform;

internal sealed class OutgoingHttpClient : IDisposable
{
    private const int MaxResponseContentBufferSize = 16 * 1024 * 1024;

    private readonly CancellationTokenSource _shutdown = new();

    private readonly CancellationToken _stopping;

    private int _disposed;

    private readonly HttpClient _client =
        new(
            new SocketsHttpHandler
            {
                AllowAutoRedirect = false,
                UseCookies = false,
                PooledConnectionLifetime = TimeSpan.FromMinutes(5)
            })
        {
            Timeout = Timeout.InfiniteTimeSpan
        };

    public OutgoingHttpClient() => _stopping = _shutdown.Token;

    public async Task<Result<string, WebServiceInterface.OutgoingHttpResponse>> SendAsync(
        WebServiceInterface.HttpRequestProperties properties)
    {
        if (!Uri.TryCreate(properties.Uri, UriKind.Absolute, out var uri) ||
            uri.Scheme is not ("http" or "https") ||
            uri.UserInfo.Length is not 0)
        {
            return "Expected an absolute HTTP or HTTPS URI without user information.";
        }

        if (properties.Method.Length is 0)
        {
            return "Invalid HTTP method.";
        }

        HttpMethod method;

        try
        {
            method = new HttpMethod(properties.Method);
        }
        catch (FormatException)
        {
            return "Invalid HTTP method.";
        }

        using var request = new HttpRequestMessage(method, uri);

        if (properties.Body is { } body)
        {
            request.Content = new ReadOnlyMemoryContent(body);
        }

        foreach (var header in properties.Headers)
        {
            if (!TryAddHeader(request, header.Name, header.Values))
            {
                return "Invalid or unsupported outgoing HTTP header.";
            }
        }

        using var deadline = CancellationTokenSource.CreateLinkedTokenSource(_stopping);
        deadline.CancelAfter(TimeSpan.FromSeconds(30));

        try
        {
            using var response =
                await _client.SendAsync(request, HttpCompletionOption.ResponseHeadersRead, deadline.Token);

            var statusCode = (int)response.StatusCode;
            ReadOnlyMemory<byte>? responseBody = null;

            // Read only HTTP content, not bytes from an upgrade or a CONNECT tunnel.
            if (method != HttpMethod.Head &&
                statusCode is not (>= 100 and < 200 or 204 or 205 or 304) &&
                !(method == HttpMethod.Connect && statusCode is >= 200 and < 300))
            {
                await response.Content.LoadIntoBufferAsync(MaxResponseContentBufferSize, deadline.Token);

                responseBody = await response.Content.ReadAsByteArrayAsync(deadline.Token);
            }

            var headers =
                response.Headers.NonValidated.Concat(response.Content.Headers.NonValidated)
                .Select(header => new WebServiceInterface.HttpHeader(header.Key, header.Value.ToArray()));

            return new WebServiceInterface.OutgoingHttpResponse(statusCode, responseBody, [.. headers]);
        }
        catch (OperationCanceledException) when (deadline.IsCancellationRequested && !_stopping.IsCancellationRequested)
        {
            return "Outgoing HTTP request timed out.";
        }
        catch (OperationCanceledException)
        {
            return "Outgoing HTTP request was canceled.";
        }
        catch (ObjectDisposedException) when (_stopping.IsCancellationRequested)
        {
            return "Outgoing HTTP request was canceled.";
        }
        catch (HttpRequestException ex)
        {
            // Exception messages can include credentials or other sensitive request data.
            return "Outgoing HTTP request failed: " + ex.HttpRequestError;
        }
    }

    private static bool TryAddHeader(HttpRequestMessage request, string name, IReadOnlyList<string> values)
    {
        if (name.Equals("Content-Length", StringComparison.OrdinalIgnoreCase) ||
            name.Equals("Transfer-Encoding", StringComparison.OrdinalIgnoreCase) ||
            values.Any(value => value.Any(c => char.IsControl(c) && c is not '\t')))
        {
            return false;
        }

        if (request.Headers.TryAddWithoutValidation(name, values))
        {
            return true;
        }

        if (request.Content is { } content)
        {
            return content.Headers.TryAddWithoutValidation(name, values);
        }

        var emptyContent = new ReadOnlyMemoryContent(ReadOnlyMemory<byte>.Empty);

        if (emptyContent.Headers.TryAddWithoutValidation(name, values))
        {
            request.Content = emptyContent;
            return true;
        }

        emptyContent.Dispose();
        return false;
    }

    public void Dispose()
    {
        if (Interlocked.Exchange(ref _disposed, 1) is not 0)
        {
            return;
        }

        _shutdown.Cancel();
        _client.Dispose();
        _shutdown.Dispose();
    }
}

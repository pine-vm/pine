using Microsoft.AspNetCore.Builder;
using Microsoft.AspNetCore.Connections.Features;
using Microsoft.AspNetCore.Hosting;
using Microsoft.AspNetCore.Http;
using Microsoft.AspNetCore.Server.Kestrel.Core;
using Microsoft.AspNetCore.Server.Kestrel.Https;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Net;
using System.Net.Security;
using System.Security.Authentication;
using System.Threading.Tasks;

namespace Pine.Platform.WebService.Https;

internal static class HttpsListener
{
    private static readonly object Selected = new();

    private static readonly object Established = new();

    public static void Configure(WebApplicationBuilder builder, IReadOnlyList<string> urls, HttpsManager manager)
    {
        builder.WebHost.ConfigureKestrel(
            options =>
            {
                foreach (var url in urls)
                {
                    var binding = BindingAddress.Parse(url);

                    if (binding.PathBase.Length != 0 || binding.Scheme is not ("http" or "https"))
                        throw new ArgumentException("Expected HTTP or HTTPS public listener without a path.");

                    void ConfigureEndpoint(ListenOptions endpoint)
                    {
                        if (binding.Scheme == "https")
                        {
                            endpoint.Use(
                                next => async connection =>
                                {
                                    try
                                    {
                                        await next(connection);
                                    }
                                    finally
                                    {
                                        if (!connection.Items.ContainsKey(Established) &&
                                            connection.Items.TryGetValue(Selected, out var address))
                                        {
                                            manager.Log.Traffic(
                                                "tls.failed",
                                                address as string,
                                                "Handshake did not complete.");
                                        }
                                    }
                                });

                            endpoint.UseHttps(
                                new TlsHandshakeCallbackOptions
                                {
                                    OnConnection =
                                    connection =>
                                    {
                                        var sni = connection.ClientHelloInfo.ServerName;
                                        var ip = (connection.Connection.LocalEndPoint as IPEndPoint)?.Address;

                                        try
                                        {
                                            if (manager.Select(sni, ip) is { } selected)
                                            {
                                                connection.Connection.Items[Selected] = selected.Address;

                                                manager.Log.Traffic(
                                                    "tls.selected",
                                                    selected.Address,
                                                    $"Serial {selected.Certificate.Status.Serial}, SNI {sni.Length > 0}.");

                                                return
                                                    ValueTask.FromResult(
                                                        new SslServerAuthenticationOptions
                                                        {
                                                            ServerCertificateContext = selected.Certificate.Context,
                                                            ApplicationProtocols =
                                                            [
                                                            SslApplicationProtocol.Http2,
                                                            SslApplicationProtocol.Http11
                                                            ],
                                                            AllowTlsResume = false
                                                        });
                                            }
                                        }
                                        catch (ArgumentException)
                                        {
                                            // Invalid SNI. Never fall back to a different address.
                                        }

                                        manager.Log.Traffic(
                                            "tls.rejected",
                                            sni.Length <= 253 ? sni : null,
                                            "No active certificate.");

                                        throw new AuthenticationException(
                                            "No certificate configured for this address.");
                                    }
                                });

                            endpoint.Use(
                                next => connection =>
                                {
                                    connection.Items[Established] = true;
                                    var tls = connection.Features.Get<ITlsHandshakeFeature>();

                                    manager.Log.Traffic(
                                        "tls.established",
                                        connection.Items[Selected] as string,
                                        $"{tls?.Protocol} {tls?.NegotiatedCipherSuite}");

                                    return next(connection);
                                });
                        }
                    }

                    if (IPAddress.TryParse(binding.Host, out var ip))
                        options.Listen(ip, binding.Port, ConfigureEndpoint);

                    else if (string.Equals(binding.Host, "localhost", StringComparison.OrdinalIgnoreCase))
                        options.ListenLocalhost(binding.Port, ConfigureEndpoint);

                    else
                        options.ListenAnyIP(binding.Port, ConfigureEndpoint);
                }
            });
    }

    public static void Started(WebApplication app, HttpsManager manager)
    {
        int Port(string scheme) =>
            app.Urls.Select(BindingAddress.Parse).FirstOrDefault(b => b.Scheme == scheme)?.Port ?? 0;

        manager.Listeners(Port("http"), Port("https"));
    }

    public static async Task Handle(HttpContext context, HttpsManager manager, RequestDelegate next)
    {
        var request = context.Request;
        var response = context.Response;
        string? name = null;

        try
        {
            name = HttpsConfiguration.Address(request.Host.Host);
        }
        catch (ArgumentException)
        {
            // Plain HTTP also serves local names such as localhost.
        }

        if (request.Path.StartsWithSegments("/.well-known/acme-challenge", out var rest))
        {
            if (name != null && HttpMethods.IsGet(request.Method) && rest.Value is { Length: > 1 } path &&
                manager.Challenges.TryGetValue((name, path[1..]), out var proof))
            {
                manager.Log.Traffic("http01.served", name, "Returned challenge response.");
                response.ContentType = "application/octet-stream";
                response.Headers.CacheControl = "no-store";
                await response.WriteAsync(proof);
            }
            else
            {
                manager.Log.Traffic("http01.missing", name, "Unknown host or challenge.");
                response.StatusCode = 404;
            }

            return;
        }

        var route = name == null ? default : manager.Route(name);
        var items = context.Features.Get<IConnectionItemsFeature>()?.Items;

        if (route.Removed ||
            (request.IsHttps &&
            (!route.Active || (items?.TryGetValue(Selected, out var selected) == true && (string?)selected != name))))
        {
            manager.Log.Traffic("request.rejected", name, "Address inactive.");
            response.StatusCode = 421;
            return;
        }

        if (!request.IsHttps && name != null && route.Active && route.Redirect && manager.HttpsPort != 0)
        {
            var host = manager.HttpsPort == 443 ? new HostString(name) : new HostString(name, manager.HttpsPort);

            var url =
                Microsoft.AspNetCore.Http.Extensions.UriHelper.BuildAbsolute(
                    "https",
                    host,
                    request.PathBase,
                    request.Path,
                    request.QueryString);

            manager.Log.Traffic("http.redirect", name, "Redirecting to HTTPS.");
            response.Redirect(url, permanent: false, preserveMethod: true);
            return;
        }

        if (request.IsHttps)
        {
            response.OnCompleted(
                () =>
                {
                    var protocol = context.Features.Get<ITlsHandshakeFeature>()?.Protocol;

                    manager.Log.Traffic(
                        "https.response",
                        name,
                        $"{protocol} {request.Protocol} {request.Method} {response.StatusCode}");

                    return Task.CompletedTask;
                });
        }

        await next(context);
    }
}

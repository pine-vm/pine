using AwesomeAssertions;
using ElmTime;
using ElmTime.Platform.WebService;
using Microsoft.Extensions.DependencyInjection;
using Pine.Platform.WebService.Https;
using System;
using System.IO;
using System.Linq;
using System.Net;
using System.Net.Http;
using System.Net.Http.Headers;
using System.Net.Http.Json;
using System.Security.Cryptography;
using System.Security.Cryptography.X509Certificates;
using System.Text;
using System.Text.Json;
using System.Threading;
using System.Threading.Tasks;
using Xunit;

namespace Pine.IntegrationTests;

public sealed class ManagedHttpsTests : IDisposable
{
    private readonly DirectoryInfo root = Directory.CreateTempSubdirectory();

    private const string DirectoryUrl = "https://ca.invalid/directory";

    public void Dispose() => root.Delete(true);

    [Theory]
    [InlineData("GAME.Example.org.", "game.example.org")]
    [InlineData("127.0.0.1", "127.0.0.1")]
    [InlineData("[2001:0db8::3]", "2001:db8::3")]
    [InlineData("::ffff:192.0.2.1", "192.0.2.1")]
    public void Canonical_addresses(string input, string expected) =>
        HttpsConfiguration.Address(input).Should().Be(expected);

    [Theory]
    [InlineData("*.example.org")]
    [InlineData("https://example.org")]
    [InlineData("127.1")]
    [InlineData("bad/name.test")]
    [InlineData("host.test:443")]
    [InlineData("fe80::1%25eth0")]
    public void Reject_ambiguous_addresses(string input)
    {
        Action parse = () => HttpsConfiguration.Address(input);
        parse.Should().Throw<ArgumentException>();
    }

    private sealed class RateLimited(RetryConditionHeaderValue retry) : HttpMessageHandler
    {
        public int Requests { get; private set; }

        protected override Task<HttpResponseMessage> SendAsync(
            HttpRequestMessage request, CancellationToken cancellationToken)
        {
            ++Requests;

            var response =
                new HttpResponseMessage(HttpStatusCode.TooManyRequests)
                {
                    Content = new StringContent("Retry later")
                };

            response.Headers.RetryAfter = retry;
            return Task.FromResult(response);
        }
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public async Task Certes_stops_on_first_429_even_without_an_ACME_error_body(bool absolute)
    {
        var storage = HttpsStorage.Under(root.FullName);
        using var manager = new HttpsManager(storage);

        var issuer =
            new CertesIssuer(
                storage,
                manager.Log,
                manager.Challenges,
                "play.test",
                new Authority("test", DirectoryUrl, AcceptTerms: true));

        var delay = TimeSpan.FromHours(8);
        var deadline = DateTimeOffset.FromUnixTimeSeconds((DateTimeOffset.UtcNow + delay).ToUnixTimeSeconds());

        using var handler =
            new RateLimited(
                absolute
                ?
                new RetryConditionHeaderValue(deadline)
                :
                new RetryConditionHeaderValue(delay));

        Func<Task> placeOrder = () => issuer.Issue(null, CancellationToken.None, handler);
        await placeOrder.Should().ThrowAsync<HttpRequestException>();
        handler.Requests.Should().Be(1);
        issuer.Limited.Should().BeTrue();
        issuer.RetryAt.Should().NotBeNull();
        (issuer.RetryAt >= deadline).Should().BeTrue();
    }

    [Fact]
    public void Reservations_cooldowns_and_issuer_budget_survive_restart()
    {
        var now = DateTimeOffset.UtcNow;
        var path = Path.Combine(root.FullName, "limits.json");
        var limits = new IssuanceLimits();
        limits.Reserve(DirectoryUrl, "one.test", now);
        HttpsStorage.Save(path, limits);
        limits = HttpsStorage.Read<IssuanceLimits>(path)!;
        limits.Get(DirectoryUrl, "one.test", now.AddMinutes(1)).Should().NotBeNull();

        var retry = now.AddDays(2);
        limits.Failed(DirectoryUrl, "one.test", now, "rateLimited", true, retry);
        HttpsStorage.Save(path, limits);
        limits = HttpsStorage.Read<IssuanceLimits>(path)!;
        limits.Get(DirectoryUrl, "two.test", now)!.Until.Should().Be(retry);
        limits.Get("https://other.invalid", "one.test", now).Should().BeNull();

        for (var i = 0; i < 10; ++i)
            limits.Reserve(DirectoryUrl, i + ".test", retry);

        limits.Get(DirectoryUrl, "new.test", retry)!.Until.Should().Be(retry.AddHours(1));
        limits.Get(DirectoryUrl, "new.test", retry.AddHours(1)).Should().BeNull();
    }

    [Fact]
    public void Secret_is_write_only_and_cannot_follow_an_authority_URL_change()
    {
        var storage = HttpsStorage.Under(root.FullName);
        using var manager = new HttpsManager(storage);
        var ca = new Authority("private", DirectoryUrl, EabKeyId: "account", EabKey: "secret-value");
        manager.Configure(new([ca]));
        var json = JsonSerializer.Serialize(manager.Configuration(), HttpsConfiguration.Json);
        json.Should().Contain("\"configuration\"").And.Contain("letsencrypt-staging").And.NotContain("secret-value");
        manager.Configure(new([ca with { EabKey = null, Email = "admin@example.org" }]));

        Action changeUrl =
            () => manager.Configure(new([ca with { Directory = "https://other.invalid/", EabKey = null }]));

        changeUrl.Should().Throw<ArgumentException>();
        manager.Change("play.test", new());
        manager.Status("play.test")!.State.Should().Be("blocked");
        var page = JsonSerializer.Serialize(manager.Log.Page(null, 1, null), HttpsConfiguration.Json);
        page.Should().Contain("domain.added").And.Contain("\"before\":\"").And.NotContain("secret-value");
        var cursor = JsonDocument.Parse(page).RootElement.GetProperty("before").GetString();
        var older = JsonSerializer.Serialize(manager.Log.Page(null, 10, cursor), HttpsConfiguration.Json);
        older.Should().Contain("configuration.changed").And.NotContain("domain.added").And.NotContain("secret-value");
    }

    [Fact]
    public void Rotation_only_removes_old_Pine_log_files()
    {
        var other = Path.Combine(root.FullName, "application.jsonl");
        File.WriteAllText(other, "Unrelated");

        for (var index = 0; index < 3; ++index)
        {
            using var log = new HttpsLog(root.FullName, 2);
            log.Write("test", index.ToString());
        }

        Directory.GetFiles(root.FullName, "pine-https-*.jsonl").Length.Should().Be(2);
        File.ReadAllText(other).Should().Be("Unrelated");
    }

    [Fact]
    public void Reject_overlapping_process_storage_before_deletion()
    {
        var storage = HttpsStorage.Under(root.FullName);
        Action overlap = () => storage.CheckPaths(root.FullName);
        overlap.Should().Throw<ArgumentException>();
        Action nested = () => storage.CheckPaths(Path.Combine(storage.Accounts, "process"));
        nested.Should().Throw<ArgumentException>();
    }

    private static CertificateFiles MakeCertificate(string address, bool useRsa = false)
    {
        using AsymmetricAlgorithm key = useRsa ? RSA.Create(2048) : ECDsa.Create(ECCurve.NamedCurves.nistP256);

        var request =
            key is RSA rsa
            ?
            new CertificateRequest("CN=Test", rsa, HashAlgorithmName.SHA256, RSASignaturePadding.Pkcs1)
            :
            new CertificateRequest("CN=Test", (ECDsa)key, HashAlgorithmName.SHA256);

        var names = new SubjectAlternativeNameBuilder();

        if (IPAddress.TryParse(address, out var ip))
            names.AddIpAddress(ip);

        else
            names.AddDnsName(address);

        request.CertificateExtensions.Add(names.Build());

        using var cert =
            request.CreateSelfSigned(DateTimeOffset.UtcNow.AddMinutes(-5), DateTimeOffset.UtcNow.AddDays(6));

        return new(cert.ExportCertificatePem(), key.ExportPkcs8PrivateKeyPem(), null, null);
    }

    [Fact]
    public void Removing_and_restoring_DNS_and_IP_addresses_does_not_require_an_order()
    {
        var storage = HttpsStorage.Under(root.FullName);
        var ca = new Authority("test", DirectoryUrl, AcceptTerms: true);
        string serial;

        using (var manager = new HttpsManager(storage))
        {
            manager.Configure(new([ca]));

            foreach (var name in new[] { "game.test", "192.0.2.1", "2001:db8::1" })
            {
                HttpsStorage.Save(storage.CertificatePath(DirectoryUrl, name), MakeCertificate(name));
                manager.Change(name, new());
            }

            manager.Select(null, IPAddress.Loopback).Should().BeNull();
            manager.Select(null, IPAddress.Parse("2001:db8::1"))!.Value.Address.Should().Be("2001:db8::1");
            manager.Change("192.0.2.1", new(DefaultForIp: true));
            manager.Select(null, IPAddress.Loopback)!.Value.Address.Should().Be("192.0.2.1");
            manager.Select("unknown.test", null).Should().BeNull();
            var status = manager.Select("GAME.test", null)!.Value.Certificate.Status;
            status.RenewAt.Should().Be(status.ValidFrom + (status.Expires - status.ValidFrom) * 0.5);
            serial = status.Serial;
            manager.Change("game.test", null);
            manager.Select("game.test", null).Should().BeNull();
            manager.Change("game.test", new(RedirectHttp: false));
            manager.Route("game.test").Redirect.Should().BeFalse();
        }

        using var restored = new HttpsManager(storage);
        restored.Select("game.test", null)!.Value.Certificate.Status.Serial.Should().Be(serial);
        restored.Change("game.test", new(Https: "off"));
        restored.Select("game.test", null).Should().BeNull();
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public async Task Authenticated_admin_controls_live_listener_without_deployed_app(bool useRsa)
    {
        var storage = HttpsStorage.Under(root.FullName);

        await using var server =
            RunServer.BuildWebHostToRunServer(
                null,
                null,
                "http://127.0.0.1:0",
                "test",
                ["http://127.0.0.1:0", "https://127.0.0.1:0"],
                false,
                null,
                null,
                httpsStorage: storage);

        await server.StartAsync();
        using var admin = new HttpClient { BaseAddress = new Uri(server.Urls.Single()) };

        foreach (var path in new[] { "/api/domains", "/api/https/logs", "/api/https/configuration" })
            (await admin.GetAsync(path)).StatusCode.Should().Be(HttpStatusCode.Unauthorized);

        admin.DefaultRequestHeaders.Authorization =
            new AuthenticationHeaderValue("Basic", Convert.ToBase64String(Encoding.UTF8.GetBytes(":test")));

        var settings = await admin.GetFromJsonAsync<JsonElement>("/api/https/configuration");

        settings.GetProperty("configuration").GetProperty("authorities")[0]
            .GetProperty("acceptTerms").GetBoolean().Should().BeFalse();

        settings.GetProperty("presets").EnumerateArray().Select(a => a.GetProperty("id").GetString())
            .Should().Contain("letsencrypt-staging");

        (await admin.GetFromJsonAsync<JsonElement>("/api/domains")).GetArrayLength().Should().Be(0);

        var manager = server.Services.GetRequiredService<HttpsManager>();
        var urls = server.Services.GetRequiredService<StartupAdminInterface>().PublicAppUrls!;

        using var http =
            new HttpClient(new HttpClientHandler { AllowAutoRedirect = false })
            {
                BaseAddress = new Uri(urls.Single(u => u.StartsWith("http:", StringComparison.Ordinal)))
            };

        const string challenge = "/.well-known/acme-challenge/test";
        manager.Challenges[("127.0.0.1", "test")] = "response";
        (await http.GetStringAsync(challenge)).Should().Be("response");
        manager.Challenges.Clear();
        (await http.GetAsync(challenge)).StatusCode.Should().Be(HttpStatusCode.NotFound);

        var files = MakeCertificate("127.0.0.1", useRsa);
        HttpsStorage.Save(storage.CertificatePath(DirectoryUrl, "127.0.0.1"), files);

        (await admin.PutAsJsonAsync(
            "/api/https/configuration",
            new HttpsConfiguration(
                [new("test", DirectoryUrl, AcceptTerms: true)]))).EnsureSuccessStatusCode();

        const string address = "/api/domains/127.0.0.1";

        (await admin.PutAsJsonAsync(address, new { unknownSetting = true })).StatusCode.Should().Be(
            HttpStatusCode.BadRequest);

        (await admin.PutAsJsonAsync(address, new { })).EnsureSuccessStatusCode();
        (await http.GetAsync("/play")).Headers.Location!.Port.Should().Be(manager.HttpsPort);

        using var tls =
            new HttpClient(
                new HttpClientHandler
                {
                    ServerCertificateCustomValidationCallback =
                    (_, leaf, _, _) => leaf?.ExportCertificatePem() == files.Chain
                });

        var url = urls.Single(u => u.StartsWith("https:", StringComparison.Ordinal));
        (await tls.GetAsync(url)).StatusCode.Should().Be(HttpStatusCode.ServiceUnavailable);
        (await admin.DeleteAsync(address)).StatusCode.Should().Be(HttpStatusCode.NoContent);
        (await tls.GetAsync(url)).StatusCode.Should().Be(HttpStatusCode.MisdirectedRequest);
        manager.Select(null, IPAddress.Loopback).Should().BeNull();
        (await admin.GetStringAsync("/api/https/logs?address=127.0.0.1")).Should().Contain("domain.removed");
        await server.StopAsync();
    }
}

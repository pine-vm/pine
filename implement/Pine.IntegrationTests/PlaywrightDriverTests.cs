using AwesomeAssertions;
using Pine.WebBrowserTesting;
using System;
using System.IO;
using System.IO.Compression;
using System.Linq;
using System.Net;
using System.Net.Http;
using System.Security.Cryptography;
using System.Threading;
using System.Threading.Tasks;
using Xunit;

namespace Pine.IntegrationTests;

/// <summary>Exercise installation without a network, browser or container.</summary>
public sealed class PlaywrightDriverTests : IDisposable
{
    private readonly DirectoryInfo _cache = Directory.CreateTempSubdirectory();

    public void Dispose() => _cache.Delete(recursive: true);

    [Fact]
    public void Driver_and_managed_client_versions_match()
    {
        typeof(Microsoft.Playwright.IPlaywright).Assembly.GetName().Version!.ToString(3)
            .Should().Be(PlaywrightDriver.Version);

        WebBrowserProcessOptions.DefaultContainerImage.Should().Contain(":v" + PlaywrightDriver.Version + "-");
    }

    [Fact]
    public async Task Concurrent_first_use_downloads_once_and_publishes_only_the_current_platform()
    {
        var archive = Package();
        var handler = new Download(archive);
        using var client = new HttpClient(handler);
        var roots = await Task.WhenAll(Enumerable.Range(0, 4).Select(_ => Install(client, archive)));
        var root = roots[0];

        roots.Should().OnlyContain(path => path == root);
        handler.Calls.Should().Be(1);
        handler.Uri!.Host.Should().Be("api.nuget.org");
        handler.Uri.AbsolutePath.Should().EndWith($"microsoft.playwright.{PlaywrightDriver.Version}.nupkg");

        var node = Path.Combine(root, PlaywrightDriver.NodePath);
        File.ReadAllText(node).Should().Be("node");
        File.ReadAllText(Path.Combine(root, ".playwright/package/lib/coreBundle.js")).Should().Be("driver");
        File.Exists(Path.Combine(root, ".playwright/node/LICENSE")).Should().BeTrue();
        File.Exists(Path.Combine(root, ".playwright/node/other/node")).Should().BeFalse();
        File.Exists(Path.Combine(root, "unrelated")).Should().BeFalse();
        Directory.GetFiles(root, "*.nupkg", SearchOption.AllDirectories).Should().BeEmpty();

        if (!OperatingSystem.IsWindows())
            File.GetUnixFileMode(node).HasFlag(UnixFileMode.UserExecute).Should().BeTrue();

        // A new process with no working network may reuse the driver.
        using var offline = new HttpClient(new Download(null));
        (await Install(offline, archive)).Should().Be(root);

        File.Delete(node);
        (await Install(client, archive)).Should().Be(root);
        File.Exists(node).Should().BeTrue();
        handler.Calls.Should().Be(2);
    }

    [Theory]
    [InlineData("bad-hash")]
    [InlineData("missing-driver")]
    [InlineData("traversal")]
    [InlineData("network")]
    public async Task Failed_installation_leaves_no_partial_driver_and_can_retry(string failure)
    {
        var archive = Package(failure);

        using var client = new HttpClient(new Download(failure == "network" ? null : archive));

        Func<Task> install = () => Install(client, failure == "bad-hash" ? [1, 2] : archive);
        var exception = await install.Should().ThrowAsync<InvalidOperationException>();
        exception.Which.Message.Should().Contain("PLAYWRIGHT_DRIVER_SEARCH_PATH");
        _cache.GetDirectories("*", SearchOption.AllDirectories).Should().HaveCount(1);
        _cache.GetFiles("*", SearchOption.AllDirectories).Should().OnlyContain(file => file.Extension == ".lock");

        var valid = Package();
        using var retry = new HttpClient(new Download(valid));
        Directory.Exists(await Install(retry, valid)).Should().BeTrue();
    }

    [Fact]
    public async Task Cancellation_during_first_use_releases_the_install_lock()
    {
        var archive = Package();
        using var stop = new CancellationTokenSource();
        using var client = new HttpClient(new Download(archive, stop.Cancel));
        Func<Task> install = () => Install(client, archive, stop.Token);

        await install.Should().ThrowAsync<OperationCanceledException>();

        using var retry = new HttpClient(new Download(archive));
        Directory.Exists(await Install(retry, archive)).Should().BeTrue();
    }

    private Task<string> Install(HttpClient client, byte[] archive, CancellationToken token = default) =>
        PlaywrightDriver.InstallAsync(
            _cache.FullName,
            client,
            Convert.ToBase64String(SHA512.HashData(archive)),
            log: null,
            token);

    private static byte[] Package(string? failure = null)
    {
        using var buffer = new MemoryStream();

        using (var zip = new ZipArchive(buffer, ZipArchiveMode.Create, leaveOpen: true))
        {
            void Add(string name, string value)
            {
                using var writer = new StreamWriter(zip.CreateEntry(name).Open());
                writer.Write(value);
            }

            Add(".playwright/package/cli.js", "entry");
            Add(".playwright/package/package.json", "{}");
            Add(".playwright/package/lib/coreBundle.js", "driver");
            Add(".playwright/node/LICENSE", "license");
            Add(".playwright/node/other/node", "unwanted");
            Add("unrelated", "unwanted");

            if (failure != "missing-driver")
                Add(PlaywrightDriver.NodePath, "node");

            if (failure == "traversal")
                Add(".playwright/package/../../../escape", "unwanted");
        }

        return buffer.ToArray();
    }

    private sealed class Download(byte[]? bytes, Action? onRequest = null) : HttpMessageHandler
    {
        public int Calls;

        public Uri? Uri;

        protected override async Task<HttpResponseMessage> SendAsync(
            HttpRequestMessage request,
            CancellationToken cancellationToken)
        {
            Interlocked.Increment(ref Calls);
            Uri = request.RequestUri;
            onRequest?.Invoke();
            await Task.Delay(20, cancellationToken);

            return
                bytes is null
                ?
                throw new HttpRequestException("offline")
                :
                new HttpResponseMessage(HttpStatusCode.OK) { Content = new ByteArrayContent(bytes) };
        }
    }
}

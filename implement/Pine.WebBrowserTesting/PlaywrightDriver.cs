using Microsoft.Playwright;
using System;
using System.IO;
using System.IO.Compression;
using System.Net.Http;
using System.Runtime.InteropServices;
using System.Security.Cryptography;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.WebBrowserTesting;

/// <summary>Resolve the same driver for the .NET client and the Chromium container.</summary>
internal static class PlaywrightDriver
{
    // Update together with Microsoft.Playwright. The digest is the SHA-512 of the signed NuGet archive.
    internal const string Version = "1.66.1";

    private const string PackageHash =
        "0Ytjd0DtKoGBlAT5CmOQjGDCyeWIKUqdAuV4qxBP4BkmJJC/9HrTpe8nGkIyuXoZP7RDaSQmoL64fyiIjS4wyQ==";

    private const string PackageUrl =
        $"https://api.nuget.org/v3-flatcontainer/microsoft.playwright/{Version}/microsoft.playwright.{Version}.nupkg";

    private const string SearchPath = "PLAYWRIGHT_DRIVER_SEARCH_PATH";

    private static readonly Lock s_startLock = new();

    private static readonly HttpClient s_client = new();

    internal static string Platform =>
        RuntimeInformation.ProcessArchitecture switch
        {
            Architecture.X64 or Architecture.Arm64 when OperatingSystem.IsWindows() => "win32_x64",
            Architecture.X64 when OperatingSystem.IsLinux() => "linux-x64",
            Architecture.Arm64 when OperatingSystem.IsLinux() => "linux-arm64",
            Architecture.X64 when OperatingSystem.IsMacOS() => "darwin-x64",
            Architecture.Arm64 when OperatingSystem.IsMacOS() => "darwin-arm64",

            _ =>
            throw new PlatformNotSupportedException($"No Playwright driver for {RuntimeInformation.RuntimeIdentifier}.")
        };

    internal static string NodePath =>
        $".playwright/node/{Platform}/" + (OperatingSystem.IsWindows() ? "node.exe" : "node");

    internal static async Task<(IPlaywright Client, string Package)> StartAsync(
        WebBrowserProcessOptions options,
        CancellationToken cancellationToken)
    {
        string? configured;

        lock (s_startLock)
        {
            configured = Environment.GetEnvironmentVariable(SearchPath);
        }

        var root = string.IsNullOrEmpty(configured) ? AppContext.BaseDirectory : Path.GetFullPath(configured);

        if (string.IsNullOrEmpty(configured) && options.DriverCacheDirectory is { } cache &&
            !IsInstalled(root, allowExternalNode: true))
        {
            root =
                await InstallAsync(
                    cache,
                    s_client,
                    PackageHash,
                    options.DriverLog,
                    cancellationToken)
                .ConfigureAwait(false);
        }

        cancellationToken.ThrowIfCancellationRequested();

        var client =
            await StartClient(root)
            .WaitAsync(options.StartupTimeout, cancellationToken)
            .ConfigureAwait(false);

        return (client, Path.Combine(root, ".playwright", "package"));
    }

    private static Task<IPlaywright> StartClient(string root)
    {
        // Playwright resolves the driver and starts its child synchronously, before
        // the first await in CreateAsync. Never hold the override during a browser session.
        lock (s_startLock)
        {
            var previous = Environment.GetEnvironmentVariable(SearchPath);

            if (!string.IsNullOrEmpty(previous) || root == AppContext.BaseDirectory)
                return Playwright.CreateAsync();

            try
            {
                Environment.SetEnvironmentVariable(SearchPath, root);
                return Playwright.CreateAsync();
            }
            finally
            {
                Environment.SetEnvironmentVariable(SearchPath, previous);
            }
        }
    }

    private static bool IsInstalled(string root, bool allowExternalNode = false)
    {
        bool Present(string path) => new FileInfo(Path.Combine(root, path)) is { Exists: true, Length: > 0 };

        var externalNode =
            allowExternalNode && !string.IsNullOrEmpty(Environment.GetEnvironmentVariable("PLAYWRIGHT_NODEJS_PATH"));

        return
            Present(".playwright/package/cli.js") &&
            Present(".playwright/package/package.json") &&
            Present(".playwright/package/lib/coreBundle.js") &&
            (externalNode || Present(NodePath));
    }

    internal static async Task<string> InstallAsync(
        string cache,
        HttpClient client,
        string expectedHash,
        Action<string>? log,
        CancellationToken cancellationToken)
    {
        var parent = Path.Combine(Path.GetFullPath(cache), Version);
        var root = Path.Combine(parent, Platform);

        cancellationToken.ThrowIfCancellationRequested();

        if (IsInstalled(root))
            return root;

        using var timeout = CancellationTokenSource.CreateLinkedTokenSource(cancellationToken);
        timeout.CancelAfter(TimeSpan.FromMinutes(5));
        var token = timeout.Token;

        try
        {
            Directory.CreateDirectory(parent);

            // Different CLI processes may run their first screenshot at the same time.
            using var installLock = await AcquireLockAsync(root + ".lock", token).ConfigureAwait(false);

            if (IsInstalled(root))
                return root;

            log?.Invoke($"Downloading Playwright {Version} driver from NuGet (231 MiB) ...");

            var staging = Path.Combine(parent, Path.GetRandomFileName());
            Directory.CreateDirectory(staging);

            try
            {
                await DownloadAsync(client, staging, expectedHash, token).ConfigureAwait(false);
                token.ThrowIfCancellationRequested();

                if (!IsInstalled(staging))
                    throw new InvalidDataException("Required Playwright files are missing from the package.");

                if (!OperatingSystem.IsWindows())
                {
                    File.SetUnixFileMode(
                        Path.Combine(staging, NodePath),
                        UnixFileMode.UserRead | UnixFileMode.UserExecute);
                }

                if (Directory.Exists(root))
                    Directory.Delete(root, recursive: true);

                Directory.Move(staging, root);
            }
            finally
            {
                if (Directory.Exists(staging))
                    Directory.Delete(staging, recursive: true);
            }

            return root;
        }
        catch (OperationCanceledException ex) when (!cancellationToken.IsCancellationRequested)
        {
            throw new TimeoutException($"Timed out installing the Playwright driver at '{root}'.", ex);
        }
        catch (Exception ex) when (ex is IOException or HttpRequestException or InvalidDataException or UnauthorizedAccessException)
        {
            throw new InvalidOperationException(
                $"Cannot install Playwright {Version} at '{root}'. {ex.Message} " +
                $"For offline use, set {SearchPath} to a directory containing the matching .playwright folder.",
                ex);
        }
    }

    private static async Task<FileStream> AcquireLockAsync(string path, CancellationToken token)
    {
        while (true)
        {
            token.ThrowIfCancellationRequested();

            try
            {
                return new FileStream(path, FileMode.OpenOrCreate, FileAccess.Write, FileShare.None);
            }
            catch (IOException) when (File.Exists(path))
            {
                await Task.Delay(200, token).ConfigureAwait(false);
            }
        }
    }

    private static async Task DownloadAsync(
        HttpClient client,
        string staging,
        string expectedHash,
        CancellationToken token)
    {
        using var response =
            await client.GetAsync(PackageUrl, HttpCompletionOption.ResponseHeadersRead, token).ConfigureAwait(false);

        response.EnsureSuccessStatusCode();

        await using var file =
            new FileStream(
                Path.Combine(staging, "driver.nupkg"),
                FileMode.CreateNew,
                FileAccess.ReadWrite,
                FileShare.None,
                81920,
                FileOptions.Asynchronous | FileOptions.DeleteOnClose);

        // Bound disk use even if the server does not send a Content-Length header.
        await using var source = await response.Content.ReadAsStreamAsync(token).ConfigureAwait(false);
        var buffer = new byte[81920];
        int count;

        while ((count = await source.ReadAsync(buffer, token).ConfigureAwait(false)) > 0)
        {
            if (file.Position + count > 256L * 1024 * 1024)
                throw new InvalidDataException("The Playwright package exceeds the download limit.");

            await file.WriteAsync(buffer.AsMemory(0, count), token).ConfigureAwait(false);
        }

        file.Position = 0;
        var digest = await SHA512.HashDataAsync(file, token).ConfigureAwait(false);

        if (!digest.AsSpan().SequenceEqual(Convert.FromBase64String(expectedHash)))
            throw new InvalidDataException("Playwright package SHA-512 verification failed.");

        file.Position = 0;
        using var package = new ZipArchive(file, ZipArchiveMode.Read);

        foreach (var entry in package.Entries)
        {
            if (entry.Name.Length == 0 ||
                !(entry.FullName.StartsWith(".playwright/package/", StringComparison.Ordinal) ||
                entry.FullName == ".playwright/node/LICENSE" || entry.FullName == NodePath))
            {
                continue;
            }

            var destination = Path.GetFullPath(Path.Combine(staging, entry.FullName));

            if (!destination.StartsWith(staging + Path.DirectorySeparatorChar, StringComparison.Ordinal))
                throw new InvalidDataException("Invalid path in Playwright package.");

            Directory.CreateDirectory(Path.GetDirectoryName(destination)!);
            await entry.ExtractToFileAsync(destination, token).ConfigureAwait(false);
        }
    }
}

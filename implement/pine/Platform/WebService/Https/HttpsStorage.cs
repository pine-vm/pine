using System;
using System.Collections.Generic;
using System.Globalization;
using System.IO;
using System.Linq;
using System.Security.Cryptography;
using System.Text;
using System.Text.Json;
using System.Threading;
using System.Threading.Channels;
using System.Threading.Tasks;

namespace Pine.Platform.WebService.Https;

public sealed record HttpsStorage(string State, string Accounts, string Certificates, string Logs)
{
    public int LogFileLimit { get; init; } = 128;

    public static HttpsStorage Under(
        string root,
        string? state = null,
        string? accounts = null,
        string? certificates = null,
        string? logs = null) =>
        new(
            Path.GetFullPath(state ?? Path.Combine(root, "state")),
            Path.GetFullPath(accounts ?? Path.Combine(root, "accounts")),
            Path.GetFullPath(certificates ?? Path.Combine(root, "certificates")),
            Path.GetFullPath(logs ?? Path.Combine(root, "logs")));

    internal void CheckPaths(params string?[] processPaths)
    {
        static bool ContainsPath(string parent, string child)
        {
            var relative = Path.GetRelativePath(parent, child);

            return
                !Path.IsPathRooted(relative) && relative != ".." &&
                !relative.StartsWith(".." + Path.DirectorySeparatorChar, StringComparison.Ordinal);
        }

        foreach (var folder in new[] { State, Accounts, Certificates, Logs })
        {
            foreach (var path in processPaths)
            {
                if (path is not null && (ContainsPath(path, folder) || ContainsPath(folder, path)))
                {
                    throw new ArgumentException(
                        "Keep HTTPS storage and the Pine process store in separate directories.");
                }
            }
        }
    }

    internal FileStream Open()
    {
        foreach (var folder in new[] { State, Accounts, Certificates, Logs })
        {
            if (OperatingSystem.IsWindows())
                Directory.CreateDirectory(folder);

            else
            {
                Directory.CreateDirectory(
                    folder,
                    UnixFileMode.UserRead | UnixFileMode.UserWrite | UnixFileMode.UserExecute);
            }
        }

        // Keep this handle for the entire lifetime of the scheduler.
        return OpenFile(Path.Combine(State, "writer.lock"), FileMode.OpenOrCreate, FileShare.None);
    }

    internal static FileStream OpenFile(string file, FileMode mode, FileShare share)
    {
        var options = new FileStreamOptions { Mode = mode, Access = FileAccess.Write, Share = share };

        if (!OperatingSystem.IsWindows())
            options.UnixCreateMode = UnixFileMode.UserRead | UnixFileMode.UserWrite;

        return new FileStream(file, options);
    }

    internal static string Key(string directory, string address = "") =>
        Convert.ToHexStringLower(SHA256.HashData(Encoding.UTF8.GetBytes(directory + "\n" + address)));

    internal string CertificatePath(string directory, string address) =>
        Path.Combine(Certificates, Key(directory, address) + ".json");

    internal static T? Read<T>(string path) where T : class
    {
        try
        {
            using var stream = File.OpenRead(path);

            return
                JsonSerializer.Deserialize<T>(stream, HttpsConfiguration.Json) ??
                throw new InvalidDataException("Empty HTTPS data file.");
        }
        catch (FileNotFoundException)
        {
            return null;
        }
    }

    internal static void Save<T>(string path, T value)
    {
        var temp = path + "." + Guid.NewGuid().ToString("N") + ".tmp";

        try
        {
            using (var stream = OpenFile(temp, FileMode.CreateNew, FileShare.None))
            {
                JsonSerializer.Serialize(stream, value, HttpsConfiguration.Json);
                stream.Flush(flushToDisk: true);
            }

            File.Move(temp, path, overwrite: true);
        }
        finally
        {
            File.Delete(temp);
        }
    }
}

internal sealed record HttpsEvent(DateTimeOffset Time, string Event, string? Address, string? Authority, string Detail);

/// <summary>Keep traffic off the certificate worker and the TLS handshake path.</summary>
internal sealed class HttpsLog : IDisposable
{
    private readonly string directory;

    private readonly object gate = new();

    private readonly Channel<HttpsEvent> traffic = Channel.CreateBounded<HttpsEvent>(4096);

    private readonly Task writer;

    private long dropped;

    private FileStream? file;

    private DateOnly day;

    private readonly int fileLimit;

    private const string LogTime = "yyyyMMdd-HHmmss-fffffff";

    private IEnumerable<string> Files() =>
        Directory.EnumerateFiles(directory, "pine-https-*.jsonl")
        .Where(
            path => DateTime.TryParseExact(
                Path.GetFileNameWithoutExtension(path)["pine-https-".Length..],
                LogTime,
                CultureInfo.InvariantCulture,
                DateTimeStyles.None,
                out _))
        .OrderDescending(StringComparer.Ordinal);

    public HttpsLog(string directory, int fileLimit)
    {
        this.directory = directory;
        this.fileLimit = fileLimit;

        writer =
            Task.Run(
                async () =>
                {
                    await foreach (var entry in traffic.Reader.ReadAllAsync())
                    {
                        var lost = Interlocked.Exchange(ref dropped, 0);

                        if (lost > 0)
                            Write("log.overflow", $"Dropped {lost} traffic events.");

                        Append(entry);
                    }
                });
    }

    public void Traffic(string name, string? address, string detail)
    {
        if (!traffic.Writer.TryWrite(new(DateTimeOffset.UtcNow, name, address, null, detail)))
            Interlocked.Increment(ref dropped);
    }

    public void Write(string name, string detail, string? address = null, string? authority = null) =>
        Append(new(DateTimeOffset.UtcNow, name, address, authority, detail));

    private void Append(HttpsEvent entry)
    {
        lock (gate)
        {
            try
            {
                var today = DateOnly.FromDateTime(DateTime.UtcNow);

                if (file is null || today != day || file.Length >= 2_000_000)
                {
                    file?.Dispose();
                    file = null;
                    day = today;

                    var name =
                        "pine-https-" + DateTime.UtcNow.ToString(LogTime, CultureInfo.InvariantCulture) + ".jsonl";

                    file =
                        HttpsStorage.OpenFile(
                            Path.Combine(directory, name),
                            FileMode.CreateNew,
                            FileShare.Read | FileShare.Delete);

                    if (fileLimit > 0)
                    {
                        foreach (var old in Files().Where(path => path != file.Name).Skip(fileLimit - 1))
                            File.Delete(old);
                    }
                }

                file.Write(JsonSerializer.SerializeToUtf8Bytes(entry, HttpsConfiguration.Json));
                file.WriteByte(10);
                file.Flush();
            }
            catch (Exception e) when (e is IOException or UnauthorizedAccessException)
            {
                Console.Error.WriteLine($"HTTPS event {entry.Event} could not be written ({e.GetType().Name}).");
            }
        }
    }

    // Only follow names from directory enumeration. A cursor is never used as a file path.
    public object Page(string? address, int limit, string? before)
    {
        var parts = before?.Split(':');
        var start = int.MaxValue;

        if (limit is < 1 or > 500 ||
            (parts != null && (parts.Length != 2 || !int.TryParse(parts[1], out start) || start < 0)))
        {
            throw new ArgumentException("Invalid log cursor or limit (1 to 500).");
        }

        var entries = new List<HttpsEvent>();
        var scanned = 0;

        foreach (var path in Files())
        {
            var name = Path.GetFileName(path);
            var comparison = parts is null ? -1 : string.CompareOrdinal(name, parts[0]);

            if (comparison > 0)
                continue;

            using var stream =
                new FileStream(path, FileMode.Open, FileAccess.Read, FileShare.ReadWrite | FileShare.Delete);

            using var reader = new StreamReader(stream);
            var lines = new List<string>();

            while (reader.ReadLine() is { } line)
                lines.Add(line);

            for (var i = (comparison == 0 ? Math.Min(start, lines.Count) : lines.Count) - 1; i >= 0; i--)
            {
                if (entries.Count == limit || scanned++ >= 10000)
                    return new { entries, before = name + ":" + (i + 1) };

                try
                {
                    var item = JsonSerializer.Deserialize<HttpsEvent>(lines[i], HttpsConfiguration.Json);

                    if (item != null && (address is null || item.Address == address))
                        entries.Add(item);
                }
                catch (JsonException)
                {
                    // A crash or concurrent write may leave an incomplete last line.
                }
            }
        }

        return new { entries, before = (string?)null };
    }

    public void Dispose()
    {
        traffic.Writer.TryComplete();
        writer.GetAwaiter().GetResult();
        file?.Dispose();
    }
}

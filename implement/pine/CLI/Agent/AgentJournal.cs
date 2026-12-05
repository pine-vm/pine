using Pine.Core.IO;
using System;
using System.Collections.Generic;
using System.Globalization;
using System.IO;
using System.Linq;
using System.Text;
using System.Text.Json;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.CLI.Agent;

internal sealed class AgentJournal
{
    private readonly Guid _sessionId;

    internal string FilePath { get; }

    public AgentJournal(string directory, Guid sessionId)
        : this(sessionId, Path.Combine(directory, sessionId.ToString("N") + ".jsonl"))
    {
    }

    private AgentJournal(Guid sessionId, string path)
    {
        _sessionId = sessionId;
        FilePath = path;
    }

    public static AgentJournal Create(string root, Guid id, DateTimeOffset timestamp) =>
        new(
            id,
            Path.Combine(
                root,
                timestamp.UtcDateTime.ToString("yyyy-MM-dd'T'HH-mm-ss.fffffff'Z'", CultureInfo.InvariantCulture)
                + "-" + id.ToString("N"),
                "journal.jsonl"));

    public static AgentJournal? Find(string root, Guid id)
    {
        if (!Directory.Exists(root))
            return null;

        var legacy = new AgentJournal(root, id);

        if (File.Exists(legacy.FilePath))
            return legacy;

        foreach (var directory in Directory.EnumerateDirectories(root, "*-" + id.ToString("N")))
        {
            var path = Path.Combine(directory, "journal.jsonl");

            if (File.Exists(path))
                return new(id, path);
        }

        return null;
    }

    public static Guid[] List(string root)
    {
        if (!Directory.Exists(root))
            return [];

        var entries = new List<(Guid Id, DateTime Time)>();

        foreach (var directory in Directory.EnumerateDirectories(root))
        {
            var name = Path.GetFileName(directory);
            var path = Path.Combine(directory, "journal.jsonl");

            if (name.Length > 33 && name[^33] == '-' && Guid.TryParseExact(name[^32..], "N", out var id) &&
                DateTime.TryParseExact(
                    name[..^33],
                    "yyyy-MM-dd'T'HH-mm-ss.fffffff'Z'",
                    CultureInfo.InvariantCulture,
                    DateTimeStyles.AssumeUniversal | DateTimeStyles.AdjustToUniversal,
                    out var time) &&
                File.Exists(path))
            {
                entries.Add((id, time));
            }
        }

        foreach (var path in Directory.EnumerateFiles(root, "*.jsonl"))
        {
            if (Guid.TryParseExact(Path.GetFileNameWithoutExtension(path), "N", out var id))
                entries.Add((id, File.GetLastWriteTimeUtc(path)));
        }

        entries.Sort((left, right) => right.Time.CompareTo(left.Time));
        return [.. entries.Select(entry => entry.Id).Distinct()];
    }

    internal static readonly JsonSerializerOptions Json = new(JsonSerializerDefaults.Web);

    private readonly Lock _gate = new();

    private readonly AgentChangeSignal _changed = new();

    public Task ObserveChange() => _changed.Observe();

    private long _sequence;

    public void Add(string type, object data, int? turn = null, string? toolCall = null, Guid? attempt = null)
    {
        lock (_gate)
        {
            Directory.CreateDirectory(Path.GetDirectoryName(FilePath)!);

            var line =
                JsonSerializer.Serialize(
                    new
                    {
                        Schema = 1,
                        SessionId = _sessionId,
                        Seq = ++_sequence,
                        Timestamp = DateTimeOffset.UtcNow,
                        Type = type,
                        Turn = turn,
                        ToolCall = toolCall,
                        Attempt = attempt,
                        Data = data
                    },
                    Json);

            using var file = new FileStream(FilePath, FileMode.Append, FileAccess.Write, FileShare.Read);
            file.Write(Encoding.UTF8.GetBytes(line + "\n"));
            file.Flush(flushToDisk: true);
            _changed.Notify();
        }
    }

    public bool TryCompletePreparation(string type, object data)
    {
        lock (_gate)
        {
            var events = Read();

            if (events is not { Count: > 0 } ||
                events[^1].GetProperty("type").GetString() is not ("session.start_attempt" or "workspace.uploaded"))
            {
                return false;
            }

            _sequence = events[^1].GetProperty("seq").GetInt64();
            Add(type, data);
            return true;
        }
    }

    public IReadOnlyList<JsonElement>? Read()
    {
        lock (_gate)
        {
            var events = new List<JsonElement>();

            try
            {
                using var file =
                    new StreamReader(new FileStream(FilePath, FileMode.Open, FileAccess.Read, FileShare.ReadWrite));

                while (file.ReadLine() is { } line)
                    events.Add(JsonSerializer.Deserialize<JsonElement>(line, Json));

                return events;
            }
            catch (FileNotFoundException)
            {
                return null;
            }
            catch (DirectoryNotFoundException)
            {
                return null;
            }
        }
    }

    public PineObjectStore.StoredObject? FindArtifact(string hash)
    {
        foreach (var item in Read() ?? [])
        {
            if (item.GetProperty("type").GetString() is "artifact")
            {
                var data = item.GetProperty("data");
                var blob = data.GetProperty("object").Deserialize<PineObjectStore.StoredObject>(Json);

                if (blob?.Hash == hash)
                    return blob;
            }
        }

        return null;
    }
}

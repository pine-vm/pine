using Pine.Elm.Platform;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Threading;

namespace ElmTime.Platform.WebService;

public sealed class WebServiceEventLog
{
    public const int DefaultCountLimit = 10;

    public const string Update = "update";

    public const string Command = "command";

    public const string Process = "process";

    private readonly Func<DateTimeOffset> _clock;

    private readonly IWebServiceEventLogStore _store;

    private readonly Lock _recordLock = new();

    private long _lastEventId;

    public Guid ProcessId { get; } = Guid.NewGuid();

    public int HostProcessId { get; } = Environment.ProcessId;

    public WebServiceEventLog(Func<DateTimeOffset> clock, int countLimit = DefaultCountLimit)
        : this(clock, new InMemoryWebServiceEventLogStore(countLimit))
    {
    }

    internal WebServiceEventLog(Func<DateTimeOffset> clock, IWebServiceEventLogStore store)
    {
        _clock = clock;
        _store = store;
    }

    public record EventReference(
        Guid ProcessId,
        long Id,
        DateTimeOffset Time,
        string Kind,
        string Name,
        long? CauseId,
        long? StateIndex,
        long? ResultingStateIndex,
        double? DurationMilliseconds,
        string? Outcome,
        string? HttpRequestId);

    internal record Entry(EventReference Reference, Lazy<object> Contents);

    public record QueueStatus(int Capacity, int Count);

    public IReadOnlyDictionary<string, QueueStatus> Queues() => _store.Queues();

    internal void SetCapacities(IReadOnlyDictionary<string, int> capacities) => _store.SetCapacities(capacities);

    internal IReadOnlyList<Entry> Read(string? kind, long after) => _store.Read(kind, after);

    internal Entry? Find(long id) => _store.Find(id);

    internal long Record(
        string kind,
        string name,
        Func<object> contents,
        long? causeId = null,
        long? stateIndex = null,
        long? resultingStateIndex = null,
        DateTimeOffset? time = null,
        double? durationMilliseconds = null,
        string? outcome = null,
        string? httpRequestId = null)
    {
        lock (_recordLock)
        {
            var id = ++_lastEventId;

            var reference =
                new EventReference(
                    ProcessId,
                    id,
                    time ?? _clock(),
                    kind,
                    name,
                    causeId,
                    stateIndex,
                    resultingStateIndex,
                    durationMilliseconds,
                    outcome,
                    httpRequestId);

            _store.Append(new Entry(reference, new Lazy<object>(contents)));

            return id;
        }
    }

    internal DateTimeOffset Now() => _clock();

    internal long RecordCommand(
        WebServiceInterface.Command command,
        long? causeId,
        long stateIndex,
        string? httpRequestId) =>
        Record(
            Command,
            command.GetType().Name,
            CaptureCommandContents(command),
            causeId: causeId,
            stateIndex: stateIndex,
            httpRequestId:
            command is WebServiceInterface.Command.RespondToHttpRequest respond
            ?
            respond.Respond.HttpRequestId
            :
            httpRequestId);

    private static Func<object> CaptureCommandContents(WebServiceInterface.Command command) =>
        command switch
        {
            WebServiceInterface.Command.SendHttpRequest send => CaptureHttpPreview(send),

            WebServiceInterface.Command.RespondToHttpRequest respond => () => respond.Respond,
            WebServiceInterface.Command.CreateVolatileProcess create => () => new { create.Create.ProgramCode },
            WebServiceInterface.Command.ReadRuntimeInformationCommand => () => new { },
            WebServiceInterface.Command.CreateVolatileProcessNativeCommand create => () => create.Create.Request,

            WebServiceInterface.Command.RequestToVolatileProcess request =>
            () => new { request.Request.ProcessId, request.Request.Request },

            WebServiceInterface.Command.TerminateVolatileProcess terminate => () => new { terminate.ProcessId },

            WebServiceInterface.Command.WriteToVolatileProcessNativeStdInCommand write =>
            () => new { write.Write.ProcessId, write.Write.StdIn },

            WebServiceInterface.Command.ReadAllFromVolatileProcessNativeCommand read =>
            () => new { read.Read.ProcessId },

            _ =>
            throw new NotImplementedException(
                "CaptureCommandContents does not handle command variant: " + command.GetType().Name)
        };

    private static Func<object> CaptureHttpPreview(WebServiceInterface.Command.SendHttpRequest command)
    {
        var preview = WebServiceInterface.CaptureOutgoingHttpRequestPreview(command.Request);

        return
            () =>
            preview().Unpack<object>(
                fromErr: error => new { environmentRedacted = true, previewError = error },
                fromOk: request => new { environmentRedacted = true, request });
    }
}

internal interface IWebServiceEventLogStore
{
    void Append(WebServiceEventLog.Entry entry);

    IReadOnlyDictionary<string, WebServiceEventLog.QueueStatus> Queues();

    void SetCapacities(IReadOnlyDictionary<string, int> capacities);

    IReadOnlyList<WebServiceEventLog.Entry> Read(string? kind, long after);

    WebServiceEventLog.Entry? Find(long id);
}

internal sealed class InMemoryWebServiceEventLogStore : IWebServiceEventLogStore
{
    private readonly Lock _lock = new();

    private readonly Dictionary<string, LogQueue> _queues;

    private sealed class LogQueue(int capacity)
    {
        public int Capacity { get; set; } = capacity;

        public Queue<WebServiceEventLog.Entry> Entries { get; } = new();

        public void Trim()
        {
            while (Entries.Count > Capacity)
            {
                Entries.Dequeue();
            }
        }
    }

    public InMemoryWebServiceEventLogStore(int countLimit)
    {
        ArgumentOutOfRangeException.ThrowIfNegative(countLimit);

        _queues =
            new(StringComparer.Ordinal)
            {
                [WebServiceEventLog.Update] = new(countLimit),
                [WebServiceEventLog.Command] = new(countLimit),
                [WebServiceEventLog.Process] = new(countLimit)
            };
    }

    public void Append(WebServiceEventLog.Entry entry)
    {
        lock (_lock)
        {
            var queue = _queues[entry.Reference.Kind];

            if (queue.Capacity > 0)
            {
                queue.Entries.Enqueue(entry);
                queue.Trim();
            }
        }
    }

    public IReadOnlyDictionary<string, WebServiceEventLog.QueueStatus> Queues()
    {
        lock (_lock)
        {
            return
                _queues.ToDictionary(
                    pair => pair.Key,
                    pair => new WebServiceEventLog.QueueStatus(pair.Value.Capacity, pair.Value.Entries.Count));
        }
    }

    public void SetCapacities(IReadOnlyDictionary<string, int> capacities)
    {
        lock (_lock)
        {
            foreach (var (kind, capacity) in capacities)
            {
                var queue = _queues[kind];
                queue.Capacity = capacity;
                queue.Trim();
            }
        }
    }

    public IReadOnlyList<WebServiceEventLog.Entry> Read(string? kind, long after)
    {
        lock (_lock)
        {
            var entries = kind is null ? _queues.Values.SelectMany(queue => queue.Entries) : _queues[kind].Entries;

            return [.. entries.Where(entry => entry.Reference.Id > after).OrderBy(entry => entry.Reference.Id)];
        }
    }

    public WebServiceEventLog.Entry? Find(long id)
    {
        lock (_lock)
        {
            return _queues.Values.SelectMany(queue => queue.Entries).FirstOrDefault(entry => entry.Reference.Id == id);
        }
    }
}

using ElmTime.Platform.WebService;
using Pine.Core;
using Pine.Core.Elm;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.PineVM;
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Diagnostics;
using System.Linq;

namespace Pine.Elm.Platform;

/// <summary>
/// Mutating container for a web service app.
/// </summary>
public class MutatingWebServiceApp
{
    private readonly System.Threading.Lock _stateLock = new();

    private readonly PineVMResettingCache _pineVM =
        PineVMResettingCache.Create(resetCacheEntriesThresholdDefault: null);

    private readonly WebServiceInterface.WebServiceConfig _appConfig;

    private readonly WebServiceEventLog? _eventLog;

    private long _stateIndex;

    private (PineValue appState, WebServiceInterface.Subscriptions subscriptions) _appStateAndSubscriptions;

    public PineValue AppState => _appStateAndSubscriptions.appState;

    private readonly ConcurrentQueue<ApplyUpdateReport<WebServiceInterface.Command>> _applyFunctionReports = new();

    public IReadOnlyList<ApplyUpdateReport<WebServiceInterface.Command>> DequeueApplyFunctionReports() =>
        [.. _applyFunctionReports.DequeueAllEnumerable()];

    public IPineVM PineVM => _pineVM;

    public long? PosixTimeSubscriptionMinimumTime =>
        _appStateAndSubscriptions.subscriptions?.PosixTimeIsPast?.MinimumPosixTimeMilli;

    public ElmTime.ElmTimeJsonAdapter.Parsed JsonAdapter => _appConfig.JsonAdapter;

    private readonly ConcurrentDictionary<string, WebServiceInterface.Command.RespondToHttpRequest> _httpResponses =
        new();

    internal record QueuedCommand(WebServiceInterface.Command Command, long? EventId, string? HttpRequestId);

    private readonly ConcurrentQueue<QueuedCommand> _commands = new();

    public IReadOnlyList<WebServiceInterface.Command.RespondToHttpRequest> CopyHttpResponses() =>
        [.. _httpResponses.Values];

    public IReadOnlyList<WebServiceInterface.Command> DequeueCommands() =>
        [.. DequeueCommandsWithReferences().Select(command => command.Command)];

    internal IReadOnlyList<QueuedCommand> DequeueCommandsWithReferences() => [.. _commands.DequeueAllEnumerable()];

    public void ResetAppState(PineValue appState, string eventName = "stateReset", object? input = null)
    {
        lock (_stateLock)
        {
            var before = AppState;
            var indexBefore = _stateIndex;

            SetAppState(appState);

            _eventLog?.Record(
                WebServiceEventLog.Update,
                eventName,
                () => new { input, stateBefore = before, stateAfter = appState },
                stateIndex: indexBefore,
                resultingStateIndex: _stateIndex,
                outcome: "applied");
        }
    }

    private void SetAppState(PineValue appState)
    {
        var subscriptions =
            WebServiceInterface.WebServiceConfig.ParseSubscriptions(_appConfig, appState, _pineVM);

        if (_appStateAndSubscriptions.appState is { } previous && previous != appState)
        {
            ++_stateIndex;
        }

        _appStateAndSubscriptions = (appState, subscriptions);
    }

    public MutatingWebServiceApp(
        WebServiceInterface.WebServiceConfig appConfig,
        WebServiceEventLog? eventLog = null,
        PineValue? lastAppState = null)
    {
        _appConfig = appConfig;
        _eventLog = eventLog;

        var initialState = lastAppState ?? appConfig.Init.State;
        SetAppState(initialState);

        var startId =
            _eventLog?.Record(
                WebServiceEventLog.Process,
                "started",
                () => new { state = initialState, restored = lastAppState is not null },
                stateIndex: _stateIndex);

        foreach (var (_, cmdParsed) in appConfig.Init.Commands)
        {
            var id =
                _eventLog?.RecordCommand(cmdParsed, _appConfig.HttpRequestEnvironmentVariables, startId, _stateIndex, null);

            _commands.Enqueue(new(cmdParsed, id, null));
        }
    }

    public ApplyUpdateReport<WebServiceInterface.Command> EventHttpRequest(
        WebServiceInterface.HttpRequestEventStruct httpRequest)
    {
        lock (_stateLock)
        {
            var eventConfig =
                WebServiceInterface.WebServiceConfig.EventHttpRequest(
                    _appStateAndSubscriptions.subscriptions,
                    httpRequest);

            return
                ApplyUpdate(
                    eventConfig.AppliedFunction,
                    eventConfig.ArgsBeforeState,
                    eventName: "httpRequest",
                    httpRequestId: httpRequest.HttpRequestId,
                    input: httpRequest);
        }
    }

    public ApplyUpdateReport<WebServiceInterface.Command>? UpdateForPosixTime(long posixTimeMilli)
    {
        lock (_stateLock)
        {
            if (_appStateAndSubscriptions.subscriptions.PosixTimeIsPast is not { } posixTimeSub ||
                posixTimeMilli < posixTimeSub.MinimumPosixTimeMilli)
            {
                return null;
            }

            var functionRecord = posixTimeSub.Update;

            if (functionRecord.Parsed.ParameterCount is not 2)
            {
                throw new Exception("Expected posixTimeIsPast function to have two parameters.");
            }

            var inputEncoded =
                ElmValueEncoding.ElmValueAsPineValue(
                    new ElmValue.ElmRecord(
                        [
                        ("currentPosixTimeMilli", ElmValue.Integer(posixTimeMilli))
                        ]));

            return
                ApplyUpdate(
                    functionRecord,
                    [inputEncoded],
                    eventName: "posixTimeIsPast",
                    input: new { posixTimeSub.MinimumPosixTimeMilli, currentPosixTimeMilli = posixTimeMilli });
        }
    }

    public ApplyUpdateReport<WebServiceInterface.Command> ApplyUpdate(
        ApplyFunctionInput applyFunctionInput)
    {
        return
            ApplyUpdate(
                applyFunctionInput.AppliedFunction,
                applyFunctionInput.ArgsBeforeState);
    }

    public ApplyUpdateReport<WebServiceInterface.Command> ApplyUpdate(
        FunctionRecordValueAndParsed updateFunction,
        IReadOnlyList<PineValue> updateArgsBeforeState,
        string eventName = "applyUpdate",
        long? causeId = null,
        string? httpRequestId = null,
        object? input = null)
    {
        lock (_stateLock)
        {
            var stateBefore = AppState;
            var indexBefore = _stateIndex;
            var timestamp = _eventLog?.Now();
            var started = _eventLog is null ? 0 : Stopwatch.GetTimestamp();
            ApplyUpdateReport<WebServiceInterface.Command>? applied = null;
            long? eventId = null;

            try
            {
                var result =
                    WebServiceInterface.WebServiceConfig.ApplyUpdate(
                        updateFunction,
                        updateArgsBeforeState,
                        stateBefore,
                        _pineVM);

                if (result.ResponseState != stateBefore)
                {
                    SetAppState(result.ResponseState);
                    _applyFunctionReports.Enqueue(result);
                }

                applied = result;
            }
            finally
            {
                if (_eventLog is not null)
                {
                    var stateAfter = AppState;

                    eventId =
                        _eventLog.Record(
                            WebServiceEventLog.Update,
                            eventName,
                            () => new { input, arguments = updateArgsBeforeState, stateBefore, stateAfter },
                            causeId: causeId,
                            stateIndex: indexBefore,
                            resultingStateIndex: _stateIndex,
                            time: timestamp,
                            durationMilliseconds: Stopwatch.GetElapsedTime(started).TotalMilliseconds,
                            outcome: applied is null ? "failed" : "applied",
                            httpRequestId: httpRequestId);
                }
            }

            MutateConsolidatingAppResponse(applied, eventId, httpRequestId);
            _pineVM.ResetCacheIfCountExceedsThreshold(10_000);

            return applied;
        }
    }

    private void MutateConsolidatingAppResponse(
        ApplyUpdateReport<WebServiceInterface.Command> eventResponse,
        long? causeId,
        string? httpRequestId)
    {
        foreach (var (_, cmdParsed) in eventResponse.ResponseCommands)
        {
            var commandId =
                _eventLog?.RecordCommand(
                    cmdParsed,
                    _appConfig.HttpRequestEnvironmentVariables,
                    causeId,
                    _stateIndex,
                    httpRequestId);

            if (cmdParsed is WebServiceInterface.Command.RespondToHttpRequest httpResponseCmd)
            {
                _httpResponses[httpResponseCmd.Respond.HttpRequestId] = httpResponseCmd;
            }
            else
            {
                _commands.Enqueue(new(cmdParsed, commandId, httpRequestId));
            }
        }
    }

    public async System.Threading.Tasks.Task<WebServiceInterface.HttpResponse> HttpRequestSendAsync(
        WebServiceInterface.HttpRequestEventStruct httpRequest,
        System.Threading.CancellationToken cancellationToken = default)
    {
        return
            await System.Threading.Tasks.Task.Run(
                async () =>
                {
                    EventHttpRequest(httpRequest);

                    while (true)
                    {
                        cancellationToken.ThrowIfCancellationRequested();

                        if (_httpResponses.TryRemove(
                            httpRequest.HttpRequestId,
                            out var httpResponse))
                        {
                            return httpResponse.Respond.Response;
                        }

                        await System.Threading.Tasks.Task.Delay(TimeSpan.FromMilliseconds(100));
                    }
                });
    }
}

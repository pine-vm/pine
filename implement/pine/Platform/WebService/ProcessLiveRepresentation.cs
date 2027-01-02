using ElmTime.Platform.WebService.ProcessStoreSupportingMigrations;
using Pine.Core.Files;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using Pine.Elm.Platform;
using Pine.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Text.Json;
using System.Threading;
using System.Threading.Tasks;

namespace ElmTime.Platform.WebService;

public interface IProgressWriter
{
    void FunctionApplications(IReadOnlyList<ApplyUpdateReport<WebServiceInterface.Command>> reports);

    void StoreReduction(PineValue appState);
}

public class DiscardingProgressWriter : IProgressWriter
{
    public void FunctionApplications(IReadOnlyList<ApplyUpdateReport<WebServiceInterface.Command>> reports)
    {
    }

    public void StoreReduction(PineValue appState)
    {
    }
}

record DelegatingProgressWriter(
    Action<IReadOnlyList<ApplyUpdateReport<WebServiceInterface.Command>>> DelegateFunctionApplications,
    Action<PineValue> DelegateStoreReduction)
    : IProgressWriter
{
    public void FunctionApplications(IReadOnlyList<ApplyUpdateReport<WebServiceInterface.Command>> reports) =>
        DelegateFunctionApplications(reports);

    public void StoreReduction(PineValue appState) =>
        DelegateStoreReduction(appState);
}

public sealed class ProcessLiveRepresentation : IAsyncDisposable
{
    private readonly Lock _processLock = new();

    private readonly Func<DateTimeOffset> _getDateTimeOffset;

    private readonly WebServiceInterface.WebServiceConfig _appConfigParsed;

    private readonly MutatingWebServiceApp _mutatingWebServiceApp;

    private readonly WebServiceCommandHost _commandHost;

    private readonly IProgressWriter _progressWriter;

    private readonly SemaphoreSlim _persistenceLock = new(1, 1);

    private volatile bool _pausedForCutover;

    private readonly PeriodicTimer _timer;

    private readonly Task _timerLoop;

    public WebServiceEventLog EventLog { get; }

    public record struct CompositionLogRecordWithResolvedDependencies(
        CompositionLogRecordInFile CompositionRecord,
        string CompositionRecordHashBase16,
        ReductionWithResolvedDependencies? Reduction,
        CompositionEventWithResolvedDependencies? Composition);

    public record struct ReductionWithResolvedDependencies(
        PineValue ElmAppState,
        PineValue AppConfig,
        FileTree AppConfigAsTree);

    public record struct CompositionEventWithResolvedDependencies(
        PineValue? SetElmAppState = null,
        FileTree? DeployAppConfigAndInitElmAppState = null,
        FileTree? DeployAppConfigAndMigrateElmAppState = null,
        ApplyFunctionOnLiteralsAndStateEvent? ApplyFunctionOnLiteralsAndState = null);


    public record ApplyFunctionOnLiteralsAndStateEvent(
        PineValue Function,
        PineValue Arguments);

    public static ProcessLiveRepresentation Create(
        WebServiceInterface.WebServiceConfig webServiceConfig,
        PineValue? lastAppState,
        IProgressWriter progressWriter,
        Func<DateTimeOffset> getDateTimeOffset,
        IEnumerable<PineValue> artifactSourceCompositions,
        CancellationToken cancellationToken = default,
        int eventLogCountLimit = WebServiceEventLog.DefaultCountLimit)
    {
        return
            new ProcessLiveRepresentation(
                webServiceConfig,
                lastAppState,
                progressWriter,
                getDateTimeOffset,
                artifactSourceCompositions,
                cancellationToken,
                eventLogCountLimit);
    }

    private ProcessLiveRepresentation(
        WebServiceInterface.WebServiceConfig webServiceConfig,
        PineValue? lastAppState,
        IProgressWriter progressWriter,
        Func<DateTimeOffset> getDateTimeOffset,
        IEnumerable<PineValue> artifactSourceCompositions,
        CancellationToken cancellationToken,
        int eventLogCountLimit)
    {
        _getDateTimeOffset = getDateTimeOffset;
        _progressWriter = progressWriter;

        _appConfigParsed = webServiceConfig;

        EventLog = new WebServiceEventLog(getDateTimeOffset, eventLogCountLimit);

        _mutatingWebServiceApp =
            new MutatingWebServiceApp(_appConfigParsed, EventLog, lastAppState);

        _commandHost = new WebServiceCommandHost([.. artifactSourceCompositions]);

        ProcessEventTimeHasArrived(getDateTimeOffset());

        _timer = new PeriodicTimer(TimeSpan.FromMilliseconds(100));
        _timerLoop = Task.Run(() => RunTimerAsync(cancellationToken));
    }

    private async Task RunTimerAsync(CancellationToken cancellationToken)
    {
        // Coalesce ticks while a write is in progress instead of queuing more writers.
        using (_timer)
        {
            do
            {
                if (cancellationToken.IsCancellationRequested)
                    return;

                await ProcessElmAppCmdsAsync(timerTick: true);
            }
            while (await _timer.WaitForNextTickAsync());
        }
    }

    public async Task<WebServiceInterface.HttpResponse> ProcessHttpRequestAsync(
        WebServiceInterface.HttpRequestEventStruct requestEvent)
    {
        var response = await ApplyHttpRequestAsync(requestEvent);

        return await CompleteHttpRequestAsync(response);
    }

    internal Task<WebServiceInterface.HttpResponse> ApplyHttpRequestAsync(
        WebServiceInterface.HttpRequestEventStruct requestEvent) =>
        _mutatingWebServiceApp.HttpRequestSendAsync(requestEvent);

    internal async Task<WebServiceInterface.HttpResponse> CompleteHttpRequestAsync(
        WebServiceInterface.HttpResponse response)
    {
        await ProcessElmAppCmdsAsync();

        return response;
    }

    public void ProcessEventTimeHasArrived(DateTimeOffset currentTime)
    {
        _mutatingWebServiceApp.UpdateForPosixTime(
            posixTimeMilli: currentTime.ToUnixTimeMilliseconds());
    }

    // Called after public requests have drained. Flush updates from the last
    // timer tick or command response before sealing the current history.
    internal void PauseForCutover(CancellationToken cancellationToken)
    {
        _persistenceLock.Wait(cancellationToken);

        try
        {
            _progressWriter.FunctionApplications(_mutatingWebServiceApp.DequeueApplyFunctionReports());
            _pausedForCutover = true;
        }
        finally
        {
            _persistenceLock.Release();
        }
    }

    internal void ResumeAfterFailedCutover() => _pausedForCutover = false;

    private async Task ProcessElmAppCmdsAsync(bool timerTick = false)
    {
        // The timer and HTTP handlers both drain this queue. A handler must wait for
        // any earlier batch to finish writing even if it finds the queue empty.
        await _persistenceLock.WaitAsync();

        try
        {
            if (_pausedForCutover)
            {
                if (timerTick)
                    return;

                // A handler that already timed out can still complete in the background.
                throw new OperationCanceledException("The app is no longer accepting writes.");
            }

            _progressWriter.FunctionApplications(_mutatingWebServiceApp.DequeueApplyFunctionReports());

            // A completed command or tick can itself enqueue another update.
            await _commandHost.ExchangeAsync(_mutatingWebServiceApp);

            if (timerTick)
                ProcessEventTimeHasArrived(_getDateTimeOffset());
        }
        finally
        {
            _persistenceLock.Release();
        }
    }

    private record struct StoreAppStateResetAndReductionReport(
        DateTimeOffset Time,
        PineValue ElmAppState,
        CompositionLogRecordInFile.CompositionEvent CompositionLogEvent,
        string RecordHashBase16,
        Task TaskStoringReduction);

    public int ResetAppStateIgnoringTypeChecking(
        PineValue appState,
        string eventName = "stateReset",
        object? input = null)
    {
        lock (_processLock)
        {
            _mutatingWebServiceApp.ResetAppState(appState, eventName, input);

            return 0;
        }
    }

    public PineValue GetAppStateOnMainBranch()
    {
        return _mutatingWebServiceApp.AppState;
    }

    public Result<string, JsonElement> GetAppStateOnMainBranchAsJson()
    {
        var pineVMCache = new InvocationCache();

        var pineVM = SetupVM.Create(pineVMCache);

        return
            GetAppStateOnMainBranchAsJson(pineVM)
            .Map(jsonString => JsonSerializer.Deserialize<JsonElement>(jsonString));
    }

    public Result<string, string> GetAppStateOnMainBranchAsJson(
        PineVM pineVM)
    {
        var appState = _mutatingWebServiceApp.AppState;

        var jsonStringResult =
            _appConfigParsed.JsonAdapter.EncodeAppStateAsJsonString(appState, pineVM);

        {
            if (jsonStringResult.IsErrOrNull() is { } err)
            {
                return Result<string, string>.err(err);
            }
        }

        if (jsonStringResult.IsOkOrNull() is not { } jsonString)
        {
            throw new Exception("Unexpected result: " + jsonStringResult);
        }

        return Result<string, string>.ok(jsonString);
    }

    public async ValueTask DisposeAsync()
    {
        _timer.Dispose();

        try
        {
            await _timerLoop;
        }
        finally
        {
            await _commandHost.DisposeAsync();
        }
    }
}

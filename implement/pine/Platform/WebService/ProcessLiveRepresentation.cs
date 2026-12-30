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
    private readonly System.Threading.Lock _processLock = new();

    private readonly Func<DateTimeOffset> _getDateTimeOffset;

    private readonly WebServiceInterface.WebServiceConfig _appConfigParsed;

    private readonly MutatingWebServiceApp _mutatingWebServiceApp;

    private readonly WebServiceCommandHost _commandHost;

    private readonly IProgressWriter _progressWriter;

    private readonly System.Threading.Lock _persistenceLock = new();

    private readonly System.Threading.Timer _notifyTimeHasArrivedTimer;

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
        System.Threading.CancellationToken cancellationToken = default,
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
        System.Threading.CancellationToken cancellationToken,
        int eventLogCountLimit)
    {
        _getDateTimeOffset = getDateTimeOffset;
        _progressWriter = progressWriter;

        _appConfigParsed = webServiceConfig;

        EventLog = new WebServiceEventLog(getDateTimeOffset, eventLogCountLimit);

        _mutatingWebServiceApp =
            new MutatingWebServiceApp(_appConfigParsed, EventLog, lastAppState);

        _commandHost = new WebServiceCommandHost([.. artifactSourceCompositions]);

        _notifyTimeHasArrivedTimer =
            new System.Threading.Timer(
                callback:
                _ =>
                {
                    if (cancellationToken.IsCancellationRequested)
                    {
                        _notifyTimeHasArrivedTimer?.Dispose();
                        return;
                    }

                    ProcessElmAppCmdsAsync().Wait();

                    ProcessEventTimeHasArrived(getDateTimeOffset());
                },
                state: null,
                dueTime: TimeSpan.Zero,
                period: TimeSpan.FromMilliseconds(100));

        ProcessEventTimeHasArrived(getDateTimeOffset());
    }

    public async System.Threading.Tasks.Task<WebServiceInterface.HttpResponse> ProcessHttpRequestAsync(
        WebServiceInterface.HttpRequestEventStruct requestEvent)
    {
        var response =
            await _mutatingWebServiceApp.HttpRequestSendAsync(requestEvent);

        await ProcessElmAppCmdsAsync();

        return response;
    }

    public void ProcessEventTimeHasArrived(DateTimeOffset currentTime)
    {
        _mutatingWebServiceApp.UpdateForPosixTime(
            posixTimeMilli: currentTime.ToUnixTimeMilliseconds());
    }

    private async System.Threading.Tasks.Task ProcessElmAppCmdsAsync()
    {
        EnsurePersisted();

        await _commandHost.ExchangeAsync(_mutatingWebServiceApp);
    }

    private void EnsurePersisted()
    {
        // The timer and HTTP handlers both drain this queue. A handler must wait for
        // any earlier batch to finish writing even if it finds the queue empty.
        lock (_persistenceLock)
        {
            _progressWriter.FunctionApplications(_mutatingWebServiceApp.DequeueApplyFunctionReports());
        }
    }

    private record struct StoreAppStateResetAndReductionReport(
        DateTimeOffset Time,
        PineValue ElmAppState,
        CompositionLogRecordInFile.CompositionEvent CompositionLogEvent,
        string RecordHashBase16,
        System.Threading.Tasks.Task TaskStoringReduction);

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

    public async System.Threading.Tasks.ValueTask DisposeAsync()
    {
        await _notifyTimeHasArrivedTimer.DisposeAsync();

        await _commandHost.DisposeAsync();
    }
}

using Pine;
using Pine.Core;
using Pine.Core.Addressing;
using Pine.Core.CLI;
using Pine.Core.Encodings;
using Pine.Core.Files;
using Pine.Core.Functional;
using Pine.Core.Json;
using Pine.Core.Testing;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Text;

namespace ElmTime.ElmInteractive;

public partial class TestElmInteractive
{

    [System.Text.Json.Serialization.JsonConverter(typeof(JsonConverterForChoiceType))]
    public abstract record TestInteractiveScenariosLogEntry
    {
        public sealed record ScenarioLogEntry(ScenarioLogEntryStruct Struct)
            : TestInteractiveScenariosLogEntry;

        public record ScenarioLogEntryStruct(
            string ScenarioName,
            TestInteractiveScenarioLogEntry Entry);
    }

    [System.Text.Json.Serialization.JsonConverter(typeof(JsonConverterForChoiceType))]
    public abstract record TestInteractiveScenarioLogEntry
    {
        public sealed record SubmissionStart(SubmissionStartStruct Struct)
            : TestInteractiveScenarioLogEntry;

        public sealed record SubmissionStartStruct(
            string StepName,
            string Submission)
            : TestInteractiveScenarioLogEntry;

        public sealed record SubmissionResponse(SubmissionResponseStruct Struct)
            : TestInteractiveScenarioLogEntry;

        public sealed record SubmissionResponseStruct(
            Result<string, IInteractiveSession.SubmissionResponse> Result)
            : TestInteractiveScenarioLogEntry;
    }

    public record ParsedScenarios(
        FileTree ScenariosTree,
        string ScenariosTreeCompositionHash,
        IReadOnlyDictionary<string, Scenario> NamedDistinctScenarios);

    public record Scenario(
        FileTree? AppCodeTree,
        IReadOnlyList<(string stepName, ScenarioStep step)> Steps);

    public record ScenarioStep(
        string Submission,
        string? ExpectedResponse,
        string? ExpectedErrorContains);

    public record InteractiveScenarioTestReport(
        Scenario Scenario,
        ImmutableList<(string name, Result<InteractiveScenarioTestStepFailure, InteractiveScenarioTestStepSuccess> result)> StepsReports,
        TimeSpan ElapsedTime)
    {
        public bool Passed => StepsReports.All(s => s.result.IsOk());
    }

    public record InteractiveScenarioTestStepFailure(
        string submission,
        string errorAsText);

    public abstract record InteractiveScenarioTestStepSuccess
    {
        public record ErrorAsExpected(string ErrorAsText)
            : InteractiveScenarioTestStepSuccess;

        public record SubmissionResponseOk(IInteractiveSession.SubmissionResponse SubmissionResponse)
            : InteractiveScenarioTestStepSuccess;
    }

    public static ParsedScenarios ParseElmInteractiveScenarios(
        FileTree scenariosTree,
        IConsole console)
    {
        var scenariosTreeComposition =
            FileTreeEncoding.Encode(scenariosTree);

        var scenariosTreeCompositionHash =
            Convert.ToHexStringLower(
                PineValueHashTree.ComputeHash(scenariosTreeComposition).Span);

        var namedDistinctScenarios =
            scenariosTree switch
            {
                FileTree.DirectoryNode treeNode =>
                treeNode.Items
                .ToImmutableDictionary(
                    keySelector:
                    treeNode => treeNode.name,
                    elementSelector:
                    treeNode =>
                    ParseScenario(treeNode.component)
                    .Extract(err => throw new Exception("Failed parsing scenario '" + treeNode.name + "': " + err))),

                _ =>
                throw new InvalidOperationException("Unexpected scenarios tree type: " + scenariosTree.GetType().FullName),
            };

        console.WriteLine(
            "Successfully loaded " + namedDistinctScenarios.Count +
            " distinct scenario(s) from composition " + scenariosTreeCompositionHash + ".");

        return
            new ParsedScenarios(
                ScenariosTree: scenariosTree,
                ScenariosTreeCompositionHash: scenariosTreeCompositionHash,
                NamedDistinctScenarios: namedDistinctScenarios);
    }

    public static ImmutableDictionary<string, InteractiveScenarioTestReport> TestElmInteractiveScenarios(
        ParsedScenarios scenarios,
        IInteractiveSessionConfig interactiveConfig,
        IConsole console,
        Action<TestInteractiveScenariosLogEntry>? asyncLogDelegate)
    {
        var exceptLoadingStopwatch = System.Diagnostics.Stopwatch.StartNew();

        var scenariosResults =
            TestElmInteractiveScenarios(
                scenarios.NamedDistinctScenarios,
                namedScenario => (namedScenario.Key, namedScenario.Value),
                interactiveConfig.InteractiveSessionFromAppCode,
                asyncLogDelegate: asyncLogDelegate);

        var allSteps =
            scenariosResults
            .SelectMany(scenario => scenario.Value.StepsReports.Select(step => (scenario, step)))
            .ToImmutableList();

        console.WriteLine(scenariosResults.Count + " scenario(s) resulted in " + allSteps.Count + " steps.");

        var passedSteps =
            allSteps.Where(step => step.step.result.IsOk()).ToImmutableList();

        var failedSteps =
            allSteps.Where(step => !step.step.result.IsOk()).ToImmutableList();

        var aggregateDuration =
            scenariosResults
            .Select(scenario => scenario.Value.ElapsedTime)
            .Aggregate(seed: TimeSpan.Zero, func: (aggregate, scenarioTime) => aggregate + scenarioTime);

        var overallStats =
            new[]
            {
                (label : "Failed", value : failedSteps.Count.ToString()),
                (label : "Passed", value : passedSteps.Count.ToString()),
                (label : "Total", value : allSteps.Count.ToString()),
                (label : "Duration",
                value : CommandLineInterface.FormatIntegerForDisplay((long)aggregateDuration.TotalMilliseconds) + " ms"),
            };

        console.WriteLine(
            string.Join(
                " - ",
                (!failedSteps.IsEmpty ? "Failed" : "Passed") + "!",
                string.Join(", ", overallStats.Select(stat => stat.label + ": " + stat.value)),
                scenarios.ScenariosTreeCompositionHash[..10] +
                " (Pine " +
                Pine.CLI.PineCliCommand.AppVersionId +
                " with Elm compiler " +
                interactiveConfig.CompilerId +
                ")"),
            color: !failedSteps.IsEmpty ? IConsole.TextColor.Red : IConsole.TextColor.Green);

        var failedScenarios =
            failedSteps
            .GroupBy(failedStep => failedStep.scenario.Key.Key)
            .ToImmutableSortedDictionary(
                keySelector: failedScenario => failedScenario.Key,
                elementSelector: failedScenario => failedScenario);

        foreach (var failedScenario in failedScenarios)
        {
            var scenarioId = failedScenario.Value.Key;

            var scenario = scenarios.NamedDistinctScenarios[scenarioId];

            console.WriteLine(
                "Failed " + failedScenario.Value.Count() +
                " of " + scenario.Steps.Count +
                " step(s) in scenario " + scenarioId + ":",
                color: IConsole.TextColor.Red);

            foreach (var failedStep in failedScenario.Value)
            {
                console.WriteLine(
                    "Failed step '" + failedStep.step.name + "':\n" +
                    failedStep.step.result.Unpack(fromErr: error => error, fromOk: _ => throw new Exception())
                    .errorAsText,
                    color: IConsole.TextColor.Red);
            }
        }

        return
            scenariosResults
            .ToImmutableDictionary(
                i => i.Key.Key,
                i => i.Value);
    }

    public static ImmutableDictionary<TContainer, InteractiveScenarioTestReport> TestElmInteractiveScenarios<TContainer>(
        IReadOnlyCollection<TContainer> scenarioContainers,
        Func<TContainer, (string, Scenario)> getScenario,
        Func<FileTree?, IInteractiveSession> interactiveSessionFromAppCode,
        Action<TestInteractiveScenariosLogEntry>? asyncLogDelegate)
        where TContainer : notnull =>
        scenarioContainers
        .AsParallel()
        .WithDegreeOfParallelism(3)
        .Select(
            scenarioContainer =>
            {
                var (scenarioName, scenario) = getScenario(scenarioContainer);

                return
                    (scenarioContainer,
                    testReport: TestElmInteractiveScenario(
                        scenario,
                        interactiveSessionFromAppCode,
                        asyncLogDelegate:
                        scenarioEntry =>
                        asyncLogDelegate?.Invoke(new TestInteractiveScenariosLogEntry.ScenarioLogEntry(
                    new TestInteractiveScenariosLogEntry.ScenarioLogEntryStruct(
                        ScenarioName: scenarioName,
                        scenarioEntry)))));
            })
        .ToImmutableDictionary(
            s => s.scenarioContainer,
            elementSelector: s => s.testReport);

    public static InteractiveScenarioTestReport TestElmInteractiveScenario(
        Scenario parsedScenario,
        Func<FileTree?, IInteractiveSession> interactiveSessionFromAppCode,
        Action<TestInteractiveScenarioLogEntry>? asyncLogDelegate)
    {
        var totalStopwatch = System.Diagnostics.Stopwatch.StartNew();

        using var interactiveSession = interactiveSessionFromAppCode(parsedScenario.AppCodeTree);

        var stepsReports =
            parsedScenario.Steps
            .Select(
                sessionStep =>
                {
                    Result<InteractiveScenarioTestStepFailure, InteractiveScenarioTestStepSuccess> ContinueWithErrorMessage(
                        string errorMessage)
                    {
                        if (sessionStep.step.ExpectedErrorContains is { } expectedErrorContains)
                        {
                            if (!errorMessage.Contains(
                                expectedErrorContains,
                                StringComparison.InvariantCultureIgnoreCase))
                            {
                                var errorText =
                                    "Error from interactive does not contain expected value. Expected:\n" +
                                    expectedErrorContains +
                                    "\nBut got this error:\n" +
                                    errorMessage;

                                return
                                    (Result<InteractiveScenarioTestStepFailure, InteractiveScenarioTestStepSuccess>)
                                    new InteractiveScenarioTestStepFailure(
                                        submission: sessionStep.step.Submission,
                                        errorAsText: errorText);
                            }

                            return
                                (Result<InteractiveScenarioTestStepFailure, InteractiveScenarioTestStepSuccess>)
                                new InteractiveScenarioTestStepSuccess.ErrorAsExpected(errorMessage);
                        }

                        return
                            new InteractiveScenarioTestStepFailure(
                                submission: sessionStep.step.Submission,
                                errorAsText: errorMessage);
                    }

                    Result<InteractiveScenarioTestStepFailure, InteractiveScenarioTestStepSuccess> GetResult()
                    {
                        try
                        {
                            asyncLogDelegate?.Invoke(
                            new TestInteractiveScenarioLogEntry.SubmissionStart(
                                new TestInteractiveScenarioLogEntry.SubmissionStartStruct(
                                    StepName: sessionStep.stepName,
                                    Submission: sessionStep.step.Submission)));

                            var submissionResult = interactiveSession.Submit(sessionStep.step.Submission);

                            asyncLogDelegate?.Invoke(
                            new TestInteractiveScenarioLogEntry.SubmissionResponse(
                                new TestInteractiveScenarioLogEntry.SubmissionResponseStruct(
                                    Result: submissionResult)));

                            return
                                submissionResult
                                .Unpack(
                                    fromErr: err => ContinueWithErrorMessage("Submission result has error: " + err),
                                    fromOk:
                                    submissionResultOk =>
                                    {
                                        if (sessionStep.step.ExpectedResponse is { } expectedResponse)
                                        {
                                            if (submissionResultOk.InteractiveResponse?.DisplayText is
                                                not { } responseDisplayText)
                                            {
                                                return
                                                    ContinueWithErrorMessage(
                                                        "Expected response but got null as display text");
                                            }

                                            if (StringDiff.CompareStringsChunkwiseAndReportFirstDifference(
                                                [expectedResponse],
                                                responseDisplayText) is { } firstDifference)
                                            {
                                                var errorText =
                                                    string.Join(
                                                        "\n",
                                                        [
                                                            "Response from interactive does not match expected value:",
                                                            firstDifference,
                                                            "The complete response is " +
                                                            CommandLineInterface.FormatIntegerForDisplay(
                                                                responseDisplayText.Length) +
                                                            " characters in length as follows:",
                                                            responseDisplayText
                                                        ]);

                                                return
                                                    new InteractiveScenarioTestStepFailure(
                                                        submission: sessionStep.step.Submission,
                                                        errorAsText: errorText);
                                            }
                                        }

                                        if (sessionStep.step.ExpectedErrorContains is { } expectedErrorContains)
                                        {
                                            var errorText =
                                                "Assertion failed: Expected error containing '" +
                                                expectedErrorContains +
                                                "', but submission succeeded";

                                            return
                                                new InteractiveScenarioTestStepFailure(
                                                    submission: sessionStep.step.Submission,
                                                    errorAsText: errorText);
                                        }

                                        return
                                            new InteractiveScenarioTestStepSuccess.SubmissionResponseOk(
                                                submissionResultOk);
                                    });
                        }
                        catch (Exception e)
                        {
                            return ContinueWithErrorMessage("Runtime exception:\n" + e);
                        }
                    }

                    return (sessionStep.stepName, GetResult());
                })
            .ToImmutableList();

        return
            new InteractiveScenarioTestReport(
                Scenario: parsedScenario,
                StepsReports: stepsReports,
                ElapsedTime: totalStopwatch.Elapsed);
    }

    public static Result<string, Scenario> ParseScenario(FileTree scenarioTree)
    {
        var appCodeTree =
            scenarioTree.GetNodeAtPath(["context-app"]);

        if (appCodeTree is FileTree.FileNode)
            return "Expected context-app to be a directory.";

        var stepsDirectory =
            scenarioTree.GetNodeAtPath(["steps"]);

        if (stepsDirectory is not FileTree.DirectoryNode { Items.Count: > 0 } directory)
            return "Expected a nonempty steps directory.";

        if (directory.Items.Any(item => item.component is not FileTree.DirectoryNode))
            return "Expected every item in steps to be a step directory.";

        var testScenarioSteps = directory.Items.OrderBy(item => item.name, StringComparer.Ordinal).ToImmutableArray();
        var stepsNames = testScenarioSteps.Select(s => s.name).ToImmutableList();

        if (!stepsNames.Order().SequenceEqual(stepsNames.OrderByNatural()))
        {
            return
                Result<string, Scenario>.err(
                    "Ambiguous sort order of steps (" + string.Join(", ", stepsNames) +
                    "). Rename these steps to make the ordering obvious");
        }

        return
            testScenarioSteps
            .Select(
                sessionStep =>
                {
                    var stepName = sessionStep.name;

                    return
                        ParseScenarioStep(sessionStep.component)
                        .MapError(err => "Failed to parse step " + stepName + ": " + err)
                        .Map(parsedStep => (stepName, parsedStep));
                })
            .ListCombine()
            .Map(steps => new Scenario(AppCodeTree: appCodeTree, Steps: steps));
    }

    public static Result<string, ScenarioStep> ParseScenarioStep(FileTree sessionStep)
    {
        var expectedResponse =
            sessionStep.GetNodeAtPath(["expected-value.txt"]) is FileTree.FileNode expectedValueBlob
            ?
            Encoding.UTF8.GetString(expectedValueBlob.Bytes.Span)
            :
            null;

        var expectedErrorContains =
            sessionStep.GetNodeAtPath(["expected-error-contains.txt"]) is FileTree.FileNode expectedErrorContainsBlob
            ?
            Encoding.UTF8.GetString(expectedErrorContainsBlob.Bytes.Span)
            :
            null;

        if (expectedResponse is not null && expectedErrorContains is not null)
            return "A step cannot expect both a value and an error.";

        return
            (sessionStep.GetNodeAtPath(["submission.txt"]) switch
            {
                FileTree.FileNode submissionBlob =>
                Result<string, string>.ok(Encoding.UTF8.GetString(submissionBlob.Bytes.Span)),

                _ =>
                Result<string, string>.err("Missing submission"),
            })
            .Map(
                submission => new ScenarioStep(
                    submission,
                    ExpectedResponse: expectedResponse,
                    ExpectedErrorContains: expectedErrorContains));
    }
}

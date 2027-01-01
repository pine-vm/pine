using ElmTime.ElmInteractive;
using Pine.Core;
using Pine.Core.Addressing;
using Pine.Core.CLI;
using Pine.Core.Elm.Syntax;
using Pine.Core.Encodings;
using Pine.Core.Files;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.CommandLine;
using System.Linq;

namespace Pine.CLI;

public static class InteractiveCommand
{
    public static Command Create()
    {
        var command =
            new Command(
                "interactive",
                "Enter environment for interactive exploration and composition of Elm programs.")
            {
                Aliases = { "repl" }
            };

        // Options
        var contextAppOption =
            new Option<string[]>("--context-app")
            {
                Description =
                "Path to an app to use as context. The Elm modules from this app will be available in the interactive environment.",
                AllowMultipleArgumentsPerToken = true,
                Arity = ArgumentArity.ZeroOrMore
            };

        var contextAppModuleNameFilterOption =
            new Option<string?>("--context-app-module-name-filter")
            {
                Description = "Filter on module names to apply on modules loaded via the '--context-app' option."
            };

        var initStepsOption =
            new Option<string?>("--init-steps")
            {
                Description = "Path to a list of submissions to start the session with."
            };

        var enableInspectionOption =
            new Option<bool>("--enable-inspection")
            {
                Description = "Display elapsed time for each submission."
            };

        var submitOption =
            new Option<string[]>("--submit")
            {
                Description = "Option to submit a string as if entered during the interactive session.",
                AllowMultipleArgumentsPerToken = true,
                Arity = ArgumentArity.ZeroOrMore
            };

        command.Add(contextAppOption);
        command.Add(contextAppModuleNameFilterOption);
        command.Add(initStepsOption);
        command.Add(enableInspectionOption);
        command.Add(submitOption);

        // Test subcommand
        var testCommand =
            new Command("test", "Test the interactive automatically with given scenarios and reports timings.");

        var scenarioOption =
            new Option<string[]>("--scenario")
            {
                Description =
                "Test an interactive scenario from the given path. The scenario specifies the submissions and can also specify expectations.",
                AllowMultipleArgumentsPerToken = true,
                Arity = ArgumentArity.ZeroOrMore
            };

        var scenariosOption =
            new Option<string[]>("--scenarios")
            {
                Description =
                "Test a list of interactive scenarios from the given directory. Each scenario specifies the submissions and can also specify expectations.",
                AllowMultipleArgumentsPerToken = true,
                Arity = ArgumentArity.ZeroOrMore
            };

        PineCliCommand.RejectUnrecognizedOptions(contextAppOption, submitOption, scenarioOption, scenariosOption);

        testCommand.Add(scenarioOption);
        testCommand.Add(scenariosOption);

        testCommand.SetAction(
            (parseResult) =>
            {
                var scenarioSources = parseResult.GetValue(scenarioOption) ?? [];
                var scenariosSources = parseResult.GetValue(scenariosOption) ?? [];

                var console = (IConsole)StaticConsole.Instance;

                console.WriteLine("Got " + scenarioSources.Length + " source(s) for an individual scenario to load...");

                console.WriteLine(
                    "Got " + scenariosSources.Length + " source(s) for a directory of scenarios to load...");

                var scenarioLoadResults =
                    scenarioSources
                    .ToImmutableDictionary(
                        scenarioSource => scenarioSource!,
                        scenarioSource =>
                        LoadComposition.LoadFromPathResolvingNetworkDependencies(scenarioSource!).LogToList());

                var scenariosLoadResults =
                    scenariosSources
                    .ToImmutableDictionary(
                        scenariosSource => scenariosSource!,
                        scenariosSource =>
                        LoadComposition.LoadFromPathResolvingNetworkDependencies(scenariosSource!).LogToList());

                var failedLoads =
                    scenarioLoadResults.Concat(scenariosLoadResults)
                    .Where(r => !r.Value.result.IsOk())
                    .ToImmutableList();

                if (!failedLoads.IsEmpty)
                {
                    var failedLoad = failedLoads.First();

                    console.WriteLine(
                        string.Join(
                            "\n",
                            "Failed to load from " + failedLoad.Key + ":",
                            string.Join("\n", failedLoad.Value.log),
                            failedLoad.Value.result.Unpack(
                                fromErr: error => error,
                                fromOk: _ => throw new NotImplementedException())),
                        color: IConsole.TextColor.Red);

                    return 1;
                }

                var namedDistinctScenarios =
                    scenarioLoadResults
                    .Select(
                        scenarioLoadResult =>
                        (name: scenarioLoadResult.Key.Split('/', '\\').Last(),
                        component: scenarioLoadResult.Value.result.Extract(error => throw new Exception(error)).tree))
                    .Concat(
                        scenariosLoadResults.SelectMany(
                            scenariosComposition =>
                            {
                                var asTree =
                                    scenariosComposition.Value.result.Extract(error => throw new Exception(error)).tree switch
                                    {
                                        FileTree.DirectoryNode tree => tree,

                                        _ =>
                                        null
                                    };

                                if (asTree is null)
                                    return ImmutableList<(string, FileTree)>.Empty;

                                return
                                    asTree.Items
                                    .Where(entry => entry.component is FileTree.DirectoryNode scenarioTree);
                            }))
                    .Select(
                        loadedScenario =>
                        {
                            var asComposition = FileTreeEncoding.Encode(loadedScenario.component);

                            var hashBase16 =
                                Convert.ToHexStringLower(PineValueHashTree.ComputeHash(asComposition).Span);

                            return
                                new
                                {
                                    loadedScenario,
                                    asComposition,
                                    hashBase16
                                };
                        })
                    .DistinctBy(loadedScenario => loadedScenario.hashBase16)
                    .ToImmutableDictionary(
                        keySelector: scenario => scenario.loadedScenario.name + "-" + scenario.hashBase16[..10],
                        elementSelector: scenario => scenario);

                var aggregateCompositionTree =
                    FileTree.SortedDirectory(
                        [
                        .. namedDistinctScenarios.Select(
                            scenario => (scenario.Key, scenario.Value.loadedScenario.component))
                        ]);

                var parsedScenarios =
                    TestElmInteractive.ParseElmInteractiveScenarios(
                        aggregateCompositionTree,
                        console);

                {
                    var warmupStopwatch = System.Diagnostics.Stopwatch.StartNew();

                    using var session = IInteractiveSession.Create(null);

                    session.Submit("1 + 3");

                    console.WriteLine(
                        "Warmup completed in " +
                        warmupStopwatch.Elapsed.TotalSeconds.ToString("0.##") + " seconds.");
                }

                var scenariosResults =
                    TestElmInteractive.TestElmInteractiveScenarios(
                        parsedScenarios,
                        console: console,
                        asyncLogDelegate: null);

                return scenariosResults.Values.All(r => r.Passed) ? 0 : 1;
            });

        command.Add(testCommand);

        // Main interactive command handler
        command.SetAction(
            (parseResult) =>
            {
                var contextAppPaths = parseResult.GetValue(contextAppOption) ?? [];
                var contextAppModuleNameFilterPattern = parseResult.GetValue(contextAppModuleNameFilterOption);
                var initStepsPath = parseResult.GetValue(initStepsOption);
                var enableInspection = parseResult.GetValue(enableInspectionOption);
                var submitsFromOption = parseResult.GetValue(submitOption) ?? [];

                var console = (IConsole)StaticConsole.Instance;

                console.WriteLine(
                    "---- Elm Interactive v" + PineCliCommand.AppVersionId + " ----");

                FileTree loadContextAppCodeTreeFromPath(string contextAppPath)
                {
                    return
                        LoadComposition.LoadFromPathResolvingNetworkDependencies(contextAppPath)
                        .LogToActions(console.WriteLine)
                        .Map(loaded => loaded.tree)
                        .Unpack(
                            fromErr:
                            error => throw new Exception("Failed to load from path '" + contextAppPath + "': " + error),
                            fromOk:
                            tree =>
                            {
                                if (!tree.EnumerateFilesTransitive().Take(1).Any())
                                {
                                    throw new Exception(
                                        "Found no files under context app path '" + contextAppPath + "'.");
                                }

                                return tree;
                            });
                }

                var contextAppCodeTreeBeforeFilter =
                    contextAppPaths.Length == 0
                    ?
                    null
                    :
                    FileTreeExtensions.Union(contextAppPaths.Select(loadContextAppCodeTreeFromPath!));

                var contextAppModuleNameFilterIncluded =
                    contextAppModuleNameFilterPattern is null
                    ?
                    []
                    :
                    contextAppModuleNameFilterPattern
                    .Split(',')
                    .Select(moduleName => moduleName.ToLowerInvariant())
                    .ToImmutableHashSet();

                bool contextAppModuleNameFilter(IReadOnlyList<string> moduleName)
                {
                    if (contextAppModuleNameFilterPattern is null)
                        return true;

                    var flatModuleName = string.Join('.', moduleName).ToLowerInvariant();

                    return contextAppModuleNameFilterIncluded.Contains(flatModuleName);
                }

                var contextAppCodeTree =
                    contextAppCodeTreeBeforeFilter is null
                    ?
                    null
                    :
                    ElmModule.FilterAppCodeTreeForRootModulesAndDependencies(
                        contextAppCodeTreeBeforeFilter,
                        moduleNameIsRootModule: contextAppModuleNameFilter);

                var initStepsSubmission =
                    initStepsPath switch
                    {
                        null =>
                        [],

                        not null =>
                        LoadComposition.LoadFromPathResolvingNetworkDependencies(initStepsPath)
                        .LogToActions(console.WriteLine)
                        .Map(loaded => loaded.tree)
                        .Unpack(
                            fromErr:
                            error => throw new Exception("Failed to load from path '" + initStepsPath + "': " + error),
                            fromOk:
                            treeNode =>
                            {
                                if (!treeNode.EnumerateFilesTransitive().Take(1).Any())
                                {
                                    throw new Exception(
                                        "Found no files under context app path '" + initStepsPath + "'.");
                                }

                                return
                                    treeNode
                                    .Map(
                                        fromFile: _ => throw new Exception("Unexpected blob"),
                                        fromDirectory:
                                        tree =>
                                        tree.Select(
                                            stepDirectory =>
                                            TestElmInteractive.ParseScenarioStep(stepDirectory.itemValue)
                                            .Extract(fromErr: error => throw new Exception(error)).Submission))
                                    .ToImmutableList();
                            })
                    };

                using var interactiveSession = IInteractiveSession.Create(contextAppCodeTree);

                void ProcessSubmission(string submission)
                {
                    if (string.IsNullOrWhiteSpace(submission))
                        return;

                    var start = System.Diagnostics.Stopwatch.GetTimestamp();
                    var result = interactiveSession.Submit(submission);

                    if (enableInspection)
                    {
                        var elapsed = System.Diagnostics.Stopwatch.GetElapsedTime(start);

                        console.WriteLine(
                            "Processing this submission took " +
                            CommandLineInterface.FormatIntegerForDisplay((long)elapsed.TotalMilliseconds) + " ms.");
                    }

                    console.WriteLine(
                        result.Unpack(
                            fromErr: error => "Failed to evaluate: " + error,
                            fromOk: response => response.DisplayText));
                }

                var promptPrefix = "> ";

                var allSubmissionsFromArguments =
                    initStepsSubmission
                    .Concat(submitsFromOption.EmptyIfNull()).WhereNotNull()
                    .ToImmutableList();

                if (0 < allSubmissionsFromArguments.Count)
                {
                    console.WriteLine(
                        allSubmissionsFromArguments.Count + " initial submission(s) from arguments in total...");
                }

                foreach (var submission in allSubmissionsFromArguments)
                {
                    console.WriteLine(promptPrefix + submission);

                    ProcessSubmission(submission);
                }

                if (!Console.IsInputRedirected)
                    ReadLine.HistoryEnabled = true;

                while ((Console.IsInputRedirected ? Console.ReadLine() : ReadLine.Read(promptPrefix)) is { } line)
                    ProcessSubmission(line);

                return 0;
            });

        return command;
    }
}

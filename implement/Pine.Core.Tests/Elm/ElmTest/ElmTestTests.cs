using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm;
using Pine.Core.Elm.Testing;
using Pine.Core.Files;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Testing;
using Pine.Core.Tests.Elm.ElmCompilerInDotnet;
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Text;
using System.Text.Json;
using System.Text.Json.Nodes;
using System.Threading;
using Xunit;

namespace Pine.Core.Tests.Elm.ElmTest;

public class ElmTestTests
{
    [Theory]
    [InlineData(false, null)]
    [InlineData(true, null)]
    [InlineData(false, "not a discovered test")]
    public void Preparation_progress_reports_only_entered_phases_before_workers_start(bool listTests, string? filter)
    {
        using var project = new ElmFuzzTests.Project("suite = Test.test \"passes\" (\\_ -> Expect.pass)");
        var events = new List<string>();

        var run =
            ElmTestRunner.DiscoverAndRunTests(
                project.Directory,
                listTests: listTests,
                filter: filter,
                onPreparationPhaseStarting: phase => events.Add(phase.ToString()),
                onDependenciesResolved:
                _ =>
                {
                    events.Should().Equal("SourceResolution");
                    events.Add("resolved");
                },
                onTestsSelected: (_, _) => events.Add("selected"),
                pineVmFactory:
                (_, _) =>
                {
                    events.Should().Equal("SourceResolution", "resolved", "Discovery", "RunnerCompilation", "selected");
                    return ExpressionInterpreter.WithoutEvalCaching(new PineVMParseCache());
                });

        if (listTests || filter is not null)
        {
            events.Should().Equal("SourceResolution", "resolved", "Discovery");
            run.Should().BeOfType(listTests ? typeof(ElmTestRun.Listed) : typeof(ElmTestRun.NoMatchingTests));
        }
        else
        {
            events.Should().Equal("SourceResolution", "resolved", "Discovery", "RunnerCompilation", "selected");

            run.Should().BeOfType<ElmTestRun.Completed>().Which.Tests
                .Should().ContainSingle().Which.Kind.Should().Be(CompletedTestKind.Passed);
        }
    }

    [Theory]
    [InlineData(true, false)]
    [InlineData(false, false)]
    [InlineData(true, true)]
    [InlineData(false, true)]
    public void Debug_todo_is_a_test_failure_and_does_not_abort_other_tests(bool syntaxDiscovery, bool directVm)
    {
        using var project =
            new ElmFuzzTests.Project(
                """
                apply function message = function message

                choose shouldCrash =
                    if shouldCrash then
                        Debug.todo "unreachable"
                    else
                        Expect.pass

                suite =
                    Test.describe "Runtime failures"
                        [ Test.test "direct crash" (\_ -> Debug.todo "unit crash")
                        , Test.test "first-class crash" (\_ -> apply Debug.todo "first-class crash message")
                        , Test.fuzz (Fuzz.constant "property crash") "fuzz crash" (\message -> Debug.todo message)
                        , Test.fuzz (Fuzz.map Debug.todo (Fuzz.constant "generator crash")) "generator crash" (\_ -> Expect.pass)
                        , Test.fuzz (Fuzz.map (\message -> (1, [ Debug.todo message ])) (Fuzz.constant "nested sample crash"))
                            "nested generator crash" (\_ -> Expect.pass)
                        , Test.fuzz (Fuzz.map choose (Fuzz.constant False)) "unreachable generator crash" (\_ -> Expect.pass)
                        , Test.test "unreachable crash" (\_ -> choose False)
                        , Test.test "still runs" (\_ -> Expect.pass)
                        ]
                """);

        IPineVM? vm = directVm ? ExpressionInterpreter.WithoutEvalCaching(new PineVMParseCache()) : null;
        var fuzzOptions = new ElmFuzzOptions { Seed = 42, Runs = 1 };

        var run =
            syntaxDiscovery
            ?
            ElmTestRunner.DiscoverAndRunTests(project.Directory, workers: 2, pineVm: vm, fuzzOptions: fuzzOptions)
            :
            ElmTestRunner.CompileAndRunTests(
                project.Directory,
                workers: 2,
                pineVmFactory:
                (_, _) =>
                directVm
                ?
                ExpressionInterpreter.WithoutEvalCaching(new PineVMParseCache())
                :
                ElmCompilerTestHelper.PineVMForProfiling(_ => { }),
                fuzzOptions: fuzzOptions);

        var completed = run.Should().BeOfType<ElmTestRun.Completed>().Which;
        completed.Tests.Should().HaveCount(8);

        foreach (var (name, message) in new[]
        {
            ("direct crash", "unit crash"),
            ("first-class crash", "first-class crash message"),
            ("fuzz crash", "property crash"),
            ("generator crash", "generator crash"),
            ("nested generator crash", "nested sample crash"),
        })
        {
            var test = completed.Tests.Single(test => test.Path.Last() == name);
            test.Kind.Should().Be(CompletedTestKind.Failed, "{0} crashes", name);

            test.Failure.Should().BeOfType<MessageFailure>().Which.Message
                .Should().Contain("Debug.todo:").And.Contain(message);

            if (test.Fuzz is { } fuzz)
            {
                fuzz.EvaluationError.Should().Contain("Debug.todo:").And.Contain(message);
                fuzz.ShrinkingCompleted.Should().BeFalse();
            }
        }

        completed.Tests
            .Where(
            test => test.Path.Last() is "unreachable crash" or "unreachable generator crash" or "still runs")
            .Should().HaveCount(3).And.OnlyContain(test => test.Kind == CompletedTestKind.Passed);

        ElmTestRunner.RenderTestResults(completed.Tests, includeTestDetails: true).PlainText
            .Should().Contain("TEST RUN FAILED").And.Contain("Debug.todo:").And.Contain("unit crash");

        completed.ToDebugJson().Should().Contain("MessageFailure").And.Contain("unit crash");
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void Json_1_1_4_APIs_work_with_resolved_packages_and_both_discovery_paths(bool syntaxDiscovery)
    {
        using var project =
            new ElmFuzzTests.Project(
                """
                import Array
                import Dict
                import Json.Decode as Decode
                import Json.Encode as Encode
                import Set

                suite =
                    Test.describe "Json APIs"
                        [ Test.test "set encoder" (\_ ->
                            Encode.set Encode.int (Set.fromList [ 3, 1, 2, 1 ])
                                |> Encode.encode 0
                                |> Expect.equal "[1,2,3]"
                          )
                        , Test.test "dict encoder" (\_ ->
                            Encode.dict String.fromInt Encode.int (Dict.fromList [ ( 2, 20 ), ( 1, 10 ) ])
                                |> Encode.encode 0
                                |> Expect.equal "{\"1\":10,\"2\":20}"
                          )
                        , Test.test "array decoder" (\_ ->
                            Decode.decodeString (Decode.array Decode.int) "[3,1,2]"
                                |> Result.map Array.toList
                                |> Expect.equal (Ok [ 3, 1, 2 ])
                          )
                        , Test.test "oneOrMore decoder" (\_ ->
                            Decode.decodeString (Decode.oneOrMore (\first rest -> first :: rest) Decode.int) "[3,1,2]"
                                |> Expect.equal (Ok [ 3, 1, 2 ])
                          )
                        ]
                """);

        var manifestPath = Path.Combine(project.Directory, "elm.json");
        var manifest = JsonNode.Parse(File.ReadAllText(manifestPath))!.AsObject();
        manifest["dependencies"]!["direct"]!["elm/json"] = "1.1.4";
        File.WriteAllText(manifestPath, manifest.ToJsonString());

        var run =
            syntaxDiscovery
            ?
            ElmTestRunner.DiscoverAndRunTests(project.Directory)
            :
            ElmTestRunner.CompileAndRunTests(project.Directory);

        var completed = run.Should().BeOfType<ElmTestRun.Completed>().Subject;
        completed.Tests.Should().HaveCount(4).And.OnlyContain(test => test.Kind == CompletedTestKind.Passed);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void Truncate_works_during_discovery_and_in_compiled_callbacks(bool syntaxDiscovery)
    {
        using var project =
            new ElmFuzzTests.Project(
                """
                suite =
                    Test.describe ("truncate " ++ String.fromInt (truncate (7 / 2)))
                        [ Test.test "direct" (\_ -> Expect.equal -3 (truncate (-7 / 2)))
                        , Test.test "first-class" (\_ ->
                            Expect.equal [ 3, -3, 0 ] (List.map truncate [ 7 / 2, -7 / 2, 1 / 2 ]))
                        , Test.test "integral" (\_ -> Expect.equal 42 (truncate (toFloat 42)))
                        ]
                """);

        var run =
            syntaxDiscovery
            ?
            ElmTestRunner.DiscoverAndRunTests(project.Directory)
            :
            ElmTestRunner.CompileAndRunTests(project.Directory);

        var completed = run.Should().BeOfType<ElmTestRun.Completed>().Which;
        completed.Tests.Should().HaveCount(3).And.OnlyContain(test => test.Kind == CompletedTestKind.Passed);
        completed.Tests.Should().OnlyContain(test => test.Path.Contains("truncate 3"));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void Boolean_core_functions_work_as_values_and_preserve_infix_short_circuiting(bool syntaxDiscovery)
    {
        using var project =
            new ElmFuzzTests.Project(
                """
                apply function value = function value
                suite =
                    Test.describe "Boolean core functions"
                        [ Test.test "and value" (\_ -> Expect.equal [ False, False ] (List.map ((&&) False) [ False, True ]))
                        , Test.test "or value" (\_ -> Expect.equal [ True, True ] (List.map ((||) True) [ False, True ]))
                        , Test.test "xor value" (\_ -> Expect.equal [ True, False ] (List.map (apply xor True) [ False, True ]))
                        , Test.test "record matching pattern" (\_ ->
                            Expect.equal ( 42, False ) (Tuple.mapSecond ((&&) True) ( 42, False )))
                        , Test.test "and short circuit" (\_ -> Expect.equal False (False && Debug.todo "unreachable and"))
                        , Test.test "or short circuit" (\_ -> Expect.equal True (True || Debug.todo "unreachable or"))
                        ]
                """);

        var run =
            syntaxDiscovery
            ?
            ElmTestRunner.DiscoverAndRunTests(project.Directory)
            :
            ElmTestRunner.CompileAndRunTests(project.Directory);

        var completed = run.Should().BeOfType<ElmTestRun.Completed>().Which;
        completed.Tests.Should().HaveCount(6).And.OnlyContain(test => test.Kind == CompletedTestKind.Passed);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void Duration_report_renders_independent_phase_and_VM_timings(bool includeTotal)
    {
        var output =
            ElmTestRunner.RenderTestResults(
                [],
                includeTestDetails: false,
                duration: includeTotal ? TimeSpan.FromMilliseconds(100) : null,
                phaseDurations:
                new()
                {
                    SourceResolution = TimeSpan.FromMilliseconds(2),
                    EnvironmentCompilation = TimeSpan.FromMilliseconds(4),
                    Discovery = TimeSpan.FromMilliseconds(3),
                    DeclarationPreparation = TimeSpan.FromMilliseconds(1),
                    TestConstruction = TimeSpan.FromMilliseconds(1),
                    InventoryProjection = TimeSpan.FromMilliseconds(1),
                    DiscoveryVm = TimeSpan.FromMilliseconds(1),
                    RunnerCompilation = TimeSpan.FromMilliseconds(6),
                    Execution = TimeSpan.FromMilliseconds(5),
                    ExecutionVm = TimeSpan.FromMilliseconds(11)
                })
            .PlainText;

        output.Should().Contain(
            """
              source loading and resolution: 2 ms
              environment compilation: 4 ms
              test discovery and selection: 3 ms
                declaration preparation: 1 ms
                test construction and seeding: 1 ms
                inventory and source mapping: 1 ms
                PineVM calls (sum): 1 ms
              runner compilation: 6 ms
              test execution: 5 ms
                PineVM calls (sum): 11 ms
            """);

        if (includeTotal)
            output.Should().Contain("Duration: 100 ms");

        else
            output.Should().NotContain("Duration:");
    }

    [Fact]
    public void Duration_report_does_not_infer_unmeasured_components()
    {
        var output =
            ElmTestRunner.RenderTestResults(
                [],
                includeTestDetails: false,
                duration: TimeSpan.FromMilliseconds(100),
                phaseDurations: new() { SourceResolution = TimeSpan.FromMilliseconds(2) })
            .PlainText;

        output.Should().Contain("  source loading and resolution: 2 ms")
            .And.NotContain("discovery")
            .And.NotContain("compilation:")
            .And.NotContain("execution:")
            .And.NotContain("VM calls");
    }

    [Fact]
    public void Duration_report_formats_total_phases_subphases_and_parallel_VM_sums_consistently()
    {
        var durations =
            new ElmTestRunDurations
            {
                SourceResolution = TimeSpan.FromMilliseconds(500),
                Discovery = TimeSpan.FromSeconds(1.25),
                DeclarationPreparation = TimeSpan.FromMilliseconds(200),
                TestConstruction = TimeSpan.FromSeconds(1.01),
                InventoryProjection = TimeSpan.FromMilliseconds(40),
                RunnerCompilation = TimeSpan.FromSeconds(1.5),
                Execution = TimeSpan.FromSeconds(2),
                ExecutionVm = TimeSpan.FromSeconds(3.5)
            };

        var output =
            ElmTestRunner.RenderTestResults(
                [],
                includeTestDetails: false,
                duration: durations.Total,
                phaseDurations: durations).PlainText;

        output.Should().Contain(
            """
            Duration: 5.25 s
              source loading and resolution: 500 ms
              test discovery and selection: 1.25 s
                declaration preparation: 200 ms
                test construction and seeding: 1.01 s
                inventory and source mapping: 40 ms
              runner compilation: 1.50 s
              test execution: 2.00 s
                PineVM calls (sum): 3.50 s
            """);

        output.Should().NotContain("environment compilation:");
        output.Split("PineVM calls (sum):").Should().HaveCount(2);
    }

    [Fact]
    public void Syntax_run_reports_actual_phases_without_a_discovery_VM_timer()
    {
        using var project = new ElmFuzzTests.Project("""suite = Test.test "pass" (\_ -> Expect.pass)""");
        var phases = new List<string>();

        using var instrumentation =
            new ElmTestInstrumentation(new(), recordDiagnostics: false)
            {
                OnProgress = summary => phases.Add(summary.Phase)
            };

        var completed =
            ElmTestRunner.DiscoverAndRunTests(project.Directory, instrumentation: instrumentation)
            .Should().BeOfType<ElmTestRun.Completed>().Which;

        var durations = completed.Durations;

        phases.Distinct().Should().Equal("source-resolution", "discovery", "runner-compilation", "execution");
        durations.SourceResolution.Should().BeGreaterThan(TimeSpan.Zero);
        durations.Discovery.Should().BeGreaterThan(TimeSpan.Zero);
        durations.DeclarationPreparation.Should().BeGreaterThan(TimeSpan.Zero);
        durations.TestConstruction.Should().BeGreaterThan(TimeSpan.Zero);
        durations.InventoryProjection.Should().BeGreaterThan(TimeSpan.Zero);

        durations.Discovery.Should().BeGreaterThanOrEqualTo(
            durations.DeclarationPreparation!.Value + durations.TestConstruction!.Value +
            durations.InventoryProjection!.Value);

        durations.RunnerCompilation.Should().BeGreaterThan(TimeSpan.Zero);
        durations.Execution.Should().BeGreaterThan(TimeSpan.Zero);
        durations.ExecutionVm.Should().BeGreaterThan(TimeSpan.Zero);
        durations.DiscoveryVm.Should().BeNull();
        durations.EnvironmentCompilation.Should().BeNull();
        completed.Duration.Should().Be(durations.Total);
    }

    [Fact]
    public void Default_Elm_test_execution_has_no_invocation_or_loop_work_quota()
    {
        ElmTestRunner.DefaultEvaluationConfig.InvocationCountLimit.Should().BeNull();
        ElmTestRunner.DefaultEvaluationConfig.LoopIterationCountLimit.Should().BeNull();
        ElmTestRunner.DefaultEvaluationConfig.StackDepthLimit.Should().Be(100_000);
    }

    [Fact]
    public void No_Elm_test_modules_is_a_test_run_result()
    {
        var projectDirectory =
            Path.Combine(
                Path.GetTempPath(),
                "pine-elm-test-runner-tests",
                Guid.NewGuid().ToString("N"));

        Directory.CreateDirectory(projectDirectory);

        try
        {
            var testRun = ElmTestRunner.CompileAndRunTests(projectDirectory);

            testRun.Should().BeOfType<ElmTestRun.NoTestModules>()
                .Which.AppDirectory.Should().Be(Path.GetFullPath(projectDirectory));
        }
        finally
        {
            Directory.Delete(projectDirectory, recursive: true);
        }
    }


    [Fact]
    public void Listed_test_and_listing_equality_is_structural()
    {
        var first =
            new ListedTest(
                "tests/Tests.elm",
                ["Root", "Group"],
                "test name");

        var second =
            new ListedTest(
                new string("tests/Tests.elm".ToCharArray()),
                [new string("Root".ToCharArray()), new string("Group".ToCharArray())],
                new string("test name".ToCharArray()));

        first.Equals(second).Should().BeTrue();
        (first == second).Should().BeTrue();
        first.GetHashCode().Should().Be(second.GetHashCode());

        var firstListing = new ElmTestRun.Listed([first]);
        var secondListing = new ElmTestRun.Listed([second]);

        firstListing.Equals(secondListing).Should().BeTrue();
        (firstListing == secondListing).Should().BeTrue();
        firstListing.GetHashCode().Should().Be(secondListing.GetHashCode());

        var firstFilteredListing =
            new ElmTestRun.Listed([first], [first with { Name = "excluded test" }]);

        var secondFilteredListing =
            new ElmTestRun.Listed([second], [second with { Name = "excluded test" }]);

        firstFilteredListing.Equals(secondFilteredListing).Should().BeTrue();
        (firstFilteredListing == secondFilteredListing).Should().BeTrue();
        firstFilteredListing.GetHashCode().Should().Be(secondFilteredListing.GetHashCode());
        firstFilteredListing.Equals(firstListing).Should().BeFalse();
    }


    [Theory]
    [InlineData(1, 1)]
    [InlineData(2, 1)]
    [InlineData(3, 1)]
    [InlineData(4, 2)]
    [InlineData(8, 4)]
    public void Default_worker_count_uses_requested_cpu_formula(
        int processorCount,
        int expectedWorkerCount)
    {
        ElmTestRunner.DefaultWorkerCount(processorCount).Should().Be(expectedWorkerCount);
    }


    [Fact]
    public void Package_sources_are_added_under_package_specific_paths()
    {
        var appCodeTree =
            FileTree.FromSetOfFilesWithStringPath(
                [
                (new[] { "tests", "Tests.elm" }, (ReadOnlyMemory<byte>)"app"u8.ToArray()),
                ]);

        var packageFiles =
            FileTree.FromSetOfFilesWithStringPath(
                [
                (new[] { "src", "Result", "Extra.elm" }, (ReadOnlyMemory<byte>)"package"u8.ToArray()),
                (new[] { "tests", "Main.elm" }, (ReadOnlyMemory<byte>)"package test"u8.ToArray()),
                ]);

        var combinedTree =
            ElmTestRunner.AddPackageSources(
                appCodeTree,
                [("elm-community/result-extra", packageFiles)]);

        combinedTree.GetNodeAtPath(["tests", "Tests.elm"])
            .Should().BeOfType<FileTree.FileNode>()
            .Which.Bytes.Span.ToArray().Should().Equal("app"u8.ToArray());

        combinedTree.GetNodeAtPath(
            ["elm-packages", "elm-community", "result-extra", "src", "Result", "Extra.elm"])
            .Should().BeOfType<FileTree.FileNode>()
            .Which.Bytes.Span.ToArray().Should().Equal("package"u8.ToArray());

        combinedTree.GetNodeAtPath(
            ["elm-packages", "elm-community", "result-extra", "tests", "Main.elm"])
            .Should().BeNull();
    }

    [Fact]
    public void Test_compilation_loads_dependencies()
    {
        var appCodeTree =
            FileTree.FromSetOfFilesWithStringPath(
                [
                (new[] { "elm.json" },
                (ReadOnlyMemory<byte>)
                """
                {
                    "type": "application",
                    "source-directories": [ "src" ],
                    "elm-version": "0.19.1",
                    "dependencies": {
                        "direct": {
                            "first-author/first-package": "1.0.0",
                            "second-author/second-package": "2.0.0"
                        },
                        "indirect": {}
                    },
                    "test-dependencies": {
                        "direct": {},
                        "indirect": {}
                    }
                }
                """u8.ToArray())
                ]);

        var loadedPackages = new List<(string packageName, string version)>();

        IReadOnlyDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>> LoadPackage(
            string packageName,
            string version)
        {
            loadedPackages.Add((packageName, version));

            return
                new Dictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>>(
                    EnumerableExtensions.EqualityComparer<IReadOnlyList<string>>())
                {
                    [["elm.json"]] =
                    Encoding.UTF8.GetBytes(
                        $$"""
                        {
                            "type": "package",
                            "name": "{{packageName}}",
                            "summary": "",
                            "license": "BSD-3-Clause",
                            "version": "{{version}}",
                            "exposed-modules": [],
                            "elm-version": "0.19.0 <= v < 0.20.0",
                            "dependencies": {},
                            "test-dependencies": {}
                        }
                        """)
                };
        }

        var packages =
            ElmTestRunner.LoadPackagesForTestCompilation(appCodeTree, LoadPackage);

        loadedPackages.Should().BeEquivalentTo(
            [
            ("first-author/first-package", "1.0.0"),
            ("second-author/second-package", "2.0.0"),
            ]);

        packages.Keys.Should().BeEquivalentTo(
            ["first-author/first-package", "second-author/second-package"]);
    }


    [Theory]
    [InlineData(null, 3)]
    [InlineData("*", 3)]
    [InlineData("Another Test Title", 2)]
    [InlineData("Tests/Group Title/Test Title", 1)]
    public void Each_test_uses_a_separate_vm_and_shared_caches(string? filter, int expectedTestCount)
    {
        var testCasesDirectory =
            TestResultSummary.FindTestDataDirectory(
                Path.Combine("Elm", "CommandElmTest"));

        var appDirectory =
            Path.Combine(
                testCasesDirectory,
                "single-suite-three-equal-all-pass",
                "input-app");

        var factoryCalls = 0;
        var discoveredTestCount = 0;
        var sharedCaches = new ConcurrentBag<object>();
        var workersObservedDiscovery = new ConcurrentBag<bool>();
        var selectedTestCount = 0;
        var filteredOutTestCount = 0;

        var testRun =
            ElmTestRunner.CompileAndRunTests(
                appDirectory: appDirectory,
                workers: 1,
                filter: filter,
                pineVmFactory:
                (_, caches) =>
                {
                    Interlocked.Increment(ref factoryCalls);
                    sharedCaches.Add(caches);

                    workersObservedDiscovery.Add(
                        Volatile.Read(ref discoveredTestCount) == expectedTestCount &&
                        Volatile.Read(ref selectedTestCount) == expectedTestCount &&
                        Volatile.Read(ref filteredOutTestCount) == 3 - expectedTestCount);

                    return ElmCompilerTestHelper.PineVMForProfiling(_ => { });
                },
                onTestsDiscovered:
                testCount =>
                Interlocked.Exchange(ref discoveredTestCount, testCount),
                onTestsSelected:
                (testCount, filteredOutCount) =>
                {
                    Interlocked.Exchange(ref selectedTestCount, testCount);
                    Interlocked.Exchange(ref filteredOutTestCount, filteredOutCount);
                });

        var completed = testRun.Should().BeOfType<ElmTestRun.Completed>().Which;
        var durations = completed.Durations;
        durations.SourceResolution.Should().BeGreaterThan(TimeSpan.Zero);
        durations.EnvironmentCompilation.Should().BeGreaterThan(TimeSpan.Zero);
        durations.RunnerCompilation.Should().BeNull();
        durations.DeclarationPreparation.Should().BeNull();
        durations.TestConstruction.Should().BeNull();
        durations.InventoryProjection.Should().BeNull();
        durations.DiscoveryVm.Should().BeGreaterThan(TimeSpan.Zero);
        durations.Discovery.Should().BeGreaterThanOrEqualTo(durations.DiscoveryVm!.Value);
        durations.ExecutionVm.Should().BeGreaterThan(TimeSpan.Zero);
        durations.Execution.Should().BeGreaterThanOrEqualTo(durations.ExecutionVm!.Value);
        completed.Duration.Should().Be(durations.Total);

        factoryCalls.Should().Be(expectedTestCount);
        sharedCaches.Distinct(ReferenceEqualityComparer.Instance).Should().HaveCount(1);
        workersObservedDiscovery.Should().OnlyContain(observed => observed);
    }

    [Theory]
    [InlineData("module Tests.Elm.TypeInference.Helpers exposing (identity)\nidentity value = value")]
    [InlineData("module Tests.Elm.TypeInference.Helpers exposing (Kind(..))\ntype Kind = Kind")]
    [InlineData("module Tests.Elm.TypeInference.Helpers exposing (identity)\nidentity value = value\nprivateValue = 42")]
    public void Test_helpers_without_exposed_zero_parameter_declarations_need_not_be_compiled(string helperSource)
    {
        using var project =
            new ElmFuzzTests.Project(
                "suite = Test.test \"passes\" (\\_ -> Expect.equal 1 1)");

        File.WriteAllText(Path.Combine(project.Directory, "tests", "Helpers.elm"), helperSource);

        var run = ElmTestRunner.CompileAndRunTests(project.Directory, listTests: true);

        run.Should().BeOfType<ElmTestRun.Listed>().Which.Tests
            .Should().ContainSingle().Which.Name.Should().Be("passes");
    }

    [Fact]
    public void Test_discovery_keeps_helper_dependencies_and_ignores_non_test_values()
    {
        using var project =
            new ElmFuzzTests.Project(
                "suite = Test.test \"passes\" (\\_ -> Expect.equal (Helpers.identity 1) 1)");

        File.WriteAllText(
            Path.Combine(project.Directory, "tests", "Tests.elm"),
            File.ReadAllText(Path.Combine(project.Directory, "tests", "Tests.elm"))
            .Replace("import Test\n", "import Test\nimport Helpers\n"));

        File.WriteAllText(
            Path.Combine(project.Directory, "tests", "Helpers.elm"),
            "module Helpers exposing (identity)\nidentity value = value");

        File.WriteAllText(
            Path.Combine(project.Directory, "tests", "Constants.elm"),
            "module Constants exposing (answer)\nanswer = 42");

        var run = ElmTestRunner.CompileAndRunTests(project.Directory);

        run.Should().BeOfType<ElmTestRun.Completed>().Which.Tests
            .Should().ContainSingle().Which.Kind.Should().Be(CompletedTestKind.Passed);
    }

    [Fact]
    public void Filtered_listing_preserves_excluded_test_metadata()
    {
        var testCasesDirectory =
            TestResultSummary.FindTestDataDirectory(
                Path.Combine("Elm", "CommandElmTest"));

        var appDirectory =
            Path.Combine(
                testCasesDirectory,
                "single-suite-three-equal-all-pass",
                "input-app");

        var testRun =
            ElmTestRunner.CompileAndRunTests(
                appDirectory,
                filter: "Tests/Group Title/Test Title",
                listTests: true);

        var listed = testRun.Should().BeOfType<ElmTestRun.Listed>().Subject;
        listed.Tests.Should().ContainSingle().Which.Name.Should().Be("Test Title");

        listed.FilteredOutTests.Select(test => test.Name).Should().Equal(
            "Another Test Title",
            "Yet Another Test Title");

        listed.FilteredOutTests.Should().OnlyContain(
            test => test.FilePath == "tests/Tests.elm" && test.DescriptionPath.SequenceEqual(new[] { "Group Title" }));
    }


    [Fact]
    public void No_matching_tests_returns_suggestions_without_starting_workers()
    {
        var testCasesDirectory =
            TestResultSummary.FindTestDataDirectory(
                Path.Combine("Elm", "CommandElmTest"));

        var appDirectory =
            Path.Combine(
                testCasesDirectory,
                "single-suite-three-equal-all-pass",
                "input-app");

        var discoveryCallbackCalled = false;
        const string filter = "tests/**/missing test name";

        var testRun =
            ElmTestRunner.CompileAndRunTests(
                appDirectory: appDirectory,
                workers: 2,
                pineVmFactory: (_, _) => throw new InvalidOperationException("No worker should be started."),
                filter: filter,
                onTestsDiscovered: _ => discoveryCallbackCalled = true,
                onTestsSelected: (_, _) => discoveryCallbackCalled = true);

        var noMatches = testRun.Should().BeOfType<ElmTestRun.NoMatchingTests>().Subject;
        noMatches.Filter.Should().Be(filter);
        noMatches.ClosestTests.Should().HaveCount(3);
        noMatches.FilteredOutTests.Should().HaveCount(3);

        noMatches.ClosestTests.Should().OnlyContain(
            test => test.FullPath.StartsWith("tests/", StringComparison.Ordinal));

        discoveryCallbackCalled.Should().BeFalse();
    }


    [Fact]
    public void Evaluation_failure_fails_only_the_individual_test()
    {
        var testCasesDirectory =
            TestResultSummary.FindTestDataDirectory(
                Path.Combine("Elm", "CommandElmTest"));

        var appDirectory =
            Path.Combine(
                testCasesDirectory,
                "single-suite-three-equal-all-pass",
                "input-app");

        var testRun =
            ElmTestRunner.CompileAndRunTests(
                appDirectory,
                new FirstEvaluationFailsPineVm());

        var completed =
            testRun.Should().BeOfType<ElmTestRun.Completed>().Subject;

        completed.Tests.Should().HaveCount(3);
        completed.Tests.Count(test => test.Kind is CompletedTestKind.Failed).Should().Be(1);
        completed.Tests.Count(test => test.Kind is CompletedTestKind.Passed).Should().Be(2);

        completed.Tests
            .Single(test => test.Kind is CompletedTestKind.Failed)
            .Failure.Should().Be(
            new MessageFailure(
                "Failed evaluating test: Invocation count limit exceeded: 10_000_000"));
    }


    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Verify_elm_test_results_for_scenarios_from_files(bool syntaxDiscovery)
    {
        var results =
            TestResultSummary.RunFileBasedTestCases(
                Path.Combine("Elm", "CommandElmTest"),
                directory => RunTestCase(directory, syntaxDiscovery),
                trimWhitespace: true);

        var summary = TestResultSummary.RenderSummary(results);

        results.Where(result => !result.Passed).Should().BeEmpty(summary);
    }

    [Fact]
    public void Verify_elm_test_discovery_for_scenarios_from_files()
    {
        var options = new JsonSerializerOptions { WriteIndented = true };

        var results =
            TestResultSummary.RunFileBasedTestCases(
                Path.Combine("Elm", "CommandElmTest"),
                caseDirectory =>
                {
                    var appDirectory = Path.Combine(caseDirectory, "input-app");
                    var discovery = ElmTestDiscovery.DiscoverTests(appDirectory);
                    var seen = new Dictionary<string, ElmTestDiscoveryItem>(StringComparer.Ordinal);

                    foreach (var item in discovery.Items)
                    {
                        seen.TryAdd(item.Id, item).Should().BeTrue("every discovery ID must be unique");

                        if (item.ParentId is { } parentId)
                        {
                            seen[parentId].Kind.Should().Be(
                                ElmTestDiscoveryItemKind.Group,
                                "parents precede their children");
                        }

                        var source = discovery.GetSourceLocation(item.Id);
                        source.Should().Be(item.SourceLocation);
                        source.Range.Start.Row.Should().BePositive();
                        source.Range.Start.Column.Should().BePositive();

                        (source.Range.End.Row > source.Range.Start.Row ||
                        source.Range.End.Row == source.Range.Start.Row &&
                        source.Range.End.Column > source.Range.Start.Column)
                            .Should().BeTrue("every item must have a nonempty navigation range");

                        File.Exists(Path.Combine(appDirectory, source.FilePath)).Should().BeTrue(
                            "these scenarios navigate to project-owned source files");

                        if (item.ExecutionFilter is { } filter)
                            discovery.GetExecutionFilter(item.Id).Should().Be(filter);
                    }

                    var listed =
                        ElmTestRunner.CompileAndRunTests(appDirectory, listTests: true)
                        .Should().BeOfType<ElmTestRun.Listed>().Which;

                    discovery.Tests.Select(test => test.ListedTest).Should().Equal(listed.Tests);
                    discovery.Tests.Should().OnlyContain(test => test.SourceLocation != null);

                    // Snapshot the complete semantic model; elapsed times are the only nondeterministic fields.
                    var json = JsonSerializer.SerializeToNode(discovery, options)!.AsObject();
                    json.Remove(nameof(ElmTestDiscoveryResult.Duration));
                    json.Remove(nameof(ElmTestDiscoveryResult.SourceResolutionDuration));
                    json.Remove(nameof(ElmTestDiscoveryResult.DeclarationPreparationDuration));
                    json.Remove(nameof(ElmTestDiscoveryResult.TestConstructionDuration));
                    json.Remove(nameof(ElmTestDiscoveryResult.InventoryProjectionDuration));
                    var actual = json.ToJsonString(options);
                    var expectationPath = Path.Combine(caseDirectory, "expected-discovery.json");

                    if (!File.Exists(expectationPath) ||
                        JsonNode.Parse(File.ReadAllText(expectationPath))!.ToJsonString(options) != actual)
                    {
                        var artifacts = Path.Combine("artifacts", "test-logs", "ElmTestDiscovery");
                        Directory.CreateDirectory(artifacts);

                        File.WriteAllText(
                            Path.Combine(artifacts, Path.GetFileName(caseDirectory) + ".json"),
                            actual + "\n");
                    }

                    var expected = JsonNode.Parse(File.ReadAllText(expectationPath))!.ToJsonString(options);
                    return (expected, actual);
                });

        results.Where(result => !result.Passed).Should().BeEmpty(TestResultSummary.RenderSummary(results));
    }


    private static (string expected, string actual) RunTestCase(string caseDirectory, bool syntaxDiscovery)
    {
        var expectationFiles =
            Directory.GetFiles(caseDirectory, "expected-*.txt", SearchOption.TopDirectoryOnly)
            .Order(StringComparer.Ordinal)
            .ToArray();

        if (expectationFiles.Length is 0)
        {
            throw new InvalidOperationException(
                "Expected at least one expectation file in " + caseDirectory);
        }

        var testRun =
            syntaxDiscovery
            ?
            ElmTestRunner.DiscoverAndRunTests(
                Path.Combine(caseDirectory, "input-app"),
                pineVm: ElmCompilerTestHelper.PineVMForProfiling(_ => { }))
            :
            ElmTestRunner.CompileAndRunTests(
                Path.Combine(caseDirectory, "input-app"),
                ElmCompilerTestHelper.PineVMForProfiling(_ => { }));

        if (testRun is not ElmTestRun.Completed completed)
            throw new InvalidOperationException("Expected a completed Elm test run, got " + testRun.GetType());

        var expectedSections = new List<string>();
        var actualSections = new List<string>();

        foreach (var expectationFile in expectationFiles)
        {
            var expectationFileName = Path.GetFileName(expectationFile);

            var includeTestDetails =
                expectationFileName switch
                {
                    "expected-without-details.txt" => false,
                    "expected-with-test-details.txt" => true,

                    _ =>
                    throw new InvalidOperationException(
                        "Unsupported expectation file name: " + expectationFileName)
                };

            expectedSections.Add(
                expectationFileName + "\n" +
                NormalizeExpectedOutput(File.ReadAllText(expectationFile)));

            actualSections.Add(
                expectationFileName + "\n" +
                ElmTestRunner.RenderTestResults(
                    completed.Tests,
                    includeTestDetails)
                .PlainText);
        }

        return
            (expected: string.Join("\n\n", expectedSections),
            actual: string.Join("\n\n", actualSections));
    }


    private static string NormalizeExpectedOutput(string output)
    {
        var lines =
            output
            .Replace("\r\n", "\n", StringComparison.Ordinal)
            .Replace('\r', '\n')
            .Split('\n')
            .Where(line => !line.StartsWith("Duration:", StringComparison.Ordinal));

        return string.Join('\n', lines).Trim();
    }


    private sealed class FirstEvaluationFailsPineVm : IPineVM
    {
        private int evaluationCount;

        public Result<string, PineValue> EvaluateExpression(
            Expression expression,
            PineValue environment)
        {
            if (Interlocked.Increment(ref evaluationCount) is 1)
                return "Invocation count limit exceeded: 10_000_000";

            return
                PineValue.List(
                    [
                    ElmValueEncoding.TagAsPineValue(
                        "Pass",
                        [
                        ElmValueEncoding.ElmRecordAsPineValue(
                            [
                            ("distributionReport", ElmValueEncoding.TagAsPineValue("NoDistribution", [])),
                            ("fuzzDetails", ElmValueEncoding.TagAsPineValue("Nothing", [])),
                            ])
                        ])
                    ]);
        }
    }
}

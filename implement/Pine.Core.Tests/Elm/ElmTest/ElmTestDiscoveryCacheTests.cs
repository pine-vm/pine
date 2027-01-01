using AwesomeAssertions;
using Pine.Core.Caching;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.Elm.ElmCompilerInDotnet.DeclarationUnits;
using Pine.Core.Elm.Syntax;
using Pine.Core.Elm.Syntax.Interpreter;
using Pine.Core.Elm.Testing;
using Pine.Core.Files;
using Pine.Core.IO;
using Pine.Core.PineLanguage;
using Pine.Core.Tests.Elm.LanguageServer;
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;
using System.Linq;
using System.Security.Cryptography;
using System.Text;
using System.Text.Json;
using System.Threading;
using System.Threading.Tasks;
using Xunit;

using Concrete = Pine.Core.Elm.Syntax.Concrete;

namespace Pine.Core.Tests.Elm.ElmTest;

public class ElmTestDiscoveryCacheTests
{
    private sealed class TrackingCache(ICache<PreparedDeclarationInput, PreparedSourceDeclaration> inner)
        : ICache<PreparedDeclarationInput, PreparedSourceDeclaration>
    {
        public ConcurrentQueue<PreparedDeclarationInput> Hits { get; } = new();

        public ConcurrentQueue<PreparedDeclarationInput> Misses { get; } = new();

        public bool TryGetValue(
            PreparedDeclarationInput key,
            [MaybeNullWhen(false)] out PreparedSourceDeclaration value)
        {
            var found = inner.TryGetValue(key, out value);
            (found ? Hits : Misses).Enqueue(key);
            return found;
        }

        public void Set(PreparedDeclarationInput key, PreparedSourceDeclaration value) => inner.Set(key, value);

        public void Reset()
        {
            Hits.Clear();
            Misses.Clear();
        }
    }

    private static Concrete.Declaration Parse(string declaration) =>
        ElmSyntaxParser.ParseModuleText("module Main exposing (..)\n" + declaration)
        .Extract(error => throw new InvalidOperationException(error.ToString())).Declarations.Single().Value;

    private static ElmTestDiscoveryResult Discover(string declarations, ElmTestDiscoveryCaches? caches = null) =>
        ElmTestDiscovery.DiscoverTests(LanguageServerTestingTests.Tree(declarations), caches: caches);

    private static void AssertSameInventory(ElmTestDiscoveryResult actual, ElmTestDiscoveryResult expected) =>
        JsonSerializer.Serialize(actual.Items).Should().Be(JsonSerializer.Serialize(expected.Items));

    private static (PineEvaluation[] Results, long Count) RunTemplates(
        string source, ElmTestDiscoveryCaches caches, params CompletedTestKind[] expected)
    {
        using var session = new ElmTestRunCacheSession(discoveryCaches: caches);
        var discovery = Discover(source, caches);
        using var invocation = session.BeginCompilationInvocation();
        var entries = discovery.PrepareExecution(canonicalizationCache: session.DeclarationCanonicalization);
        var items = discovery.Items.Where(item => entries.ContainsKey(item.Id)).ToArray();

        items.Select(item => ElmTestRunner.ExecuteDiscoveredTest(item, entries[item.Id], session).Kind)
            .Should().Equal(expected);

        return
            ([
            .. items.Select(item => entries[item.Id].Evaluation)
            ],
            caches.CanonicalDeclarations.Semantic.Emission.Count);
    }

    [Fact]
    public void Large_captured_lists_share_the_same_runner_across_sizes_and_edits()
    {
        const string source =
            """
            make name xs =
                Test.test name (\_ -> Expect.equal 5000 (List.length xs))
            suite =
                Test.describe "sizes"
                    [ make "small" [ 1, 2 ], make "large" (List.range 1 5000) ]
            """;

        var caches = ElmTestDiscoveryCaches.CreateInMemory();
        var (initial, count) = RunTemplates(source, caches, CompletedTestKind.Failed, CompletedTestKind.Passed);

        var (edited, after) =
            RunTemplates(
                source.Replace("range 1 5000", "range 2 5000", StringComparison.Ordinal),
                caches,
                CompletedTestKind.Failed,
                CompletedTestKind.Failed);

        initial[0].Expression.Should().BeSameAs(initial[1].Expression);
        edited[1].Expression.Should().Be(initial[1].Expression);
        edited[1].Environment.Should().NotBe(initial[1].Environment);
        after.Should().Be(count);
    }

    [Fact]
    public void Large_data_next_to_a_function_does_not_hide_the_function_or_freeze_its_captures()
    {
        const string source =
            """
            make name n =
                let
                    pair = ( List.range 1 5000, \x -> x + n )
                    check ( data, apply ) = apply (List.length data)
                in
                Test.test name (\_ -> Expect.equal 5003 (check pair))
            suite =
                Test.describe "mixed" [ make "three" 3, make "four" 4 ]
            """;

        var (runners, _) =
            RunTemplates(
                source,
                ElmTestDiscoveryCaches.CreateInMemory(),
                CompletedTestKind.Passed,
                CompletedTestKind.Failed);

        runners[0].Expression.Should().BeSameAs(runners[1].Expression);
        runners[0].Environment.Should().NotBe(runners[1].Environment);
    }

    [Fact]
    public void A_large_list_of_functions_can_still_use_the_original_exporter()
    {
        const string source =
            """
            make n =
                let
                    fs = List.repeat 2100 (\x -> x + n)
                in
                Test.test "many" (\_ -> Expect.equal (Just 8) (Maybe.map (\f -> f 5) (List.head fs)))
            suite = make 3
            """;

        var caches = ElmTestDiscoveryCaches.CreateInMemory();
        var (first, _) = RunTemplates(source, caches, CompletedTestKind.Passed);

        var (edited, _) =
            RunTemplates(
                source.Replace("make 3", "make 4", StringComparison.Ordinal),
                caches,
                CompletedTestKind.Failed);

        // The exporter has no frame argument. Its body is specific to this invocation.
        ((PineValue.ListValue)first[0].Environment).Items.Length.Should().Be(1);
        ((PineValue.ListValue)edited[0].Environment).Items.Length.Should().Be(1);
    }

    [Fact]
    public void Captured_partial_calls_keep_argument_order_and_distinguish_targets()
    {
        const string source =
            """
            diff x y = x - y
            add x y = x + y
            make name op =
                Test.test name (\_ -> Expect.equal 3 (op 2))
            suite =
                Test.describe "operators"
                    [ make "minus" (diff 5), make "plus" (add 5), make "also minus" (diff 4) ]
            """;

        var (runners, _) =
            RunTemplates(
                source,
                ElmTestDiscoveryCaches.CreateInMemory(),
                CompletedTestKind.Passed,
                CompletedTestKind.Failed,
                CompletedTestKind.Failed);

        runners[0].Expression.Should().BeSameAs(runners[2].Expression);
        runners[0].Environment.Should().NotBe(runners[2].Environment);
        runners[0].Expression.Should().NotBe(runners[1].Expression);
        runners[0].Environment.Should().Be(runners[1].Environment);
    }

    [Fact]
    public void Self_recursive_closures_share_code_and_read_fresh_capture_data()
    {
        const string source =
            """
            make n =
                let
                    go k =
                        if k == 0 then n else go (k - 1)
                in
                Test.test (String.fromInt n) (\_ -> Expect.equal 4 (go 6))
            suite = Test.describe "self" (List.map make [ 4, 9 ])
            """;

        var caches = ElmTestDiscoveryCaches.CreateInMemory();
        var (first, count) = RunTemplates(source, caches, CompletedTestKind.Passed, CompletedTestKind.Failed);

        var (edited, after) =
            RunTemplates(
                source.Replace("[ 4, 9 ]", "[ 7, 4 ]", StringComparison.Ordinal),
                caches,
                CompletedTestKind.Failed,
                CompletedTestKind.Passed);

        first[0].Expression.Should().BeSameAs(first[1].Expression);
        first[0].Environment.Should().NotBe(first[1].Environment);
        edited[1].Expression.Should().Be(first[0].Expression);
        edited[1].Environment.Should().Be(first[0].Environment);
        after.Should().Be(count);
    }

    [Fact]
    public void Mutually_recursive_closures_preserve_both_captures_across_edits()
    {
        const string source =
            """
            make label x y =
                let
                    even k =
                        if k == 0 then x else odd (k - 1)
                    odd k =
                        if k == 0 then y else even (k - 1)
                in
                Test.test label (\_ -> Expect.equal ( 3, 7 ) ( even 6, even 5 ))
            suite = Test.describe "cycle" [ make "first" 3 7, make "second" 7 3 ]
            """;

        var caches = ElmTestDiscoveryCaches.CreateInMemory();
        var (first, count) = RunTemplates(source, caches, CompletedTestKind.Passed, CompletedTestKind.Failed);

        var (edited, after) =
            RunTemplates(
                source.Replace("3 7", "8 2", StringComparison.Ordinal),
                caches,
                CompletedTestKind.Failed,
                CompletedTestKind.Failed);

        edited[0].Environment.Should().NotBe(first[0].Environment);
        edited[0].Expression.Should().Be(first[0].Expression);
        after.Should().Be(count);
    }

    [Fact]
    public void Runner_templates_keep_values_in_distinct_environments_and_reuse_code_after_edits()
    {
        const string source =
            """
            make n =
                Test.test (String.fromInt n) (\_ -> Expect.equal 2 n)
            suite = Test.describe "numbers" (List.map make [ 1, 2 ])
            """;

        var caches = ElmTestDiscoveryCaches.CreateInMemory();
        using var session = new ElmTestRunCacheSession(discoveryCaches: caches);

        PineEvaluation[] Compile(string text, params CompletedTestKind[] expected)
        {
            var discovery = Discover(text, caches);
            using var invocation = session.BeginCompilationInvocation();
            var entries = discovery.PrepareExecution(canonicalizationCache: session.DeclarationCanonicalization);
            var items = discovery.Items.Where(item => entries.ContainsKey(item.Id)).ToArray();

            items.Select(item => ElmTestRunner.ExecuteDiscoveredTest(item, entries[item.Id], session).Kind)
                .Should().Equal(expected);

            return [.. items.Select(item => entries[item.Id].Evaluation)];
        }

        var original = Compile(source, CompletedTestKind.Failed, CompletedTestKind.Passed);
        var count = caches.CanonicalDeclarations.Semantic.Emission.Count;
        original[0].Expression.Should().BeSameAs(original[1].Expression);
        original[0].Environment.Should().NotBe(original[1].Environment);

        var edited =
            Compile(
                source.Replace("[ 1, 2 ]", "[ 2, 3 ]", StringComparison.Ordinal),
                CompletedTestKind.Passed,
                CompletedTestKind.Failed);

        caches.CanonicalDeclarations.Semantic.Emission.Count.Should().Be(count);
        edited[0].Expression.Should().Be(original[0].Expression);
        edited[0].Environment.Should().Be(original[1].Environment);
        edited[1].Environment.Should().NotBe(original[1].Environment);
    }

    [Fact]
    public void Runners_with_different_list_lengths_share_code_and_execute_the_selected_closure()
    {
        var caches = ElmTestDiscoveryCaches.CreateInMemory();
        using var session = new ElmTestRunCacheSession(discoveryCaches: caches);

        var discovery =
            Discover(
                """
                make name xs =
                    let
                        check n = Expect.equal n (List.length xs)
                    in
                    Test.test name (\_ -> check 2)

                suite = Test.describe "lists" [ make "empty" [], make "two" [ 10, 20 ] ]
                """,
                caches);

        using var invocation = session.BeginCompilationInvocation();
        var entries = discovery.PrepareExecution(canonicalizationCache: session.DeclarationCanonicalization);
        var items = discovery.Items.Where(item => entries.ContainsKey(item.Id)).ToArray();
        var first = entries[items[0].Id];
        var second = entries[items[1].Id];

        first.Evaluation.Expression.Should().BeSameAs(second.Evaluation.Expression);
        first.Evaluation.Environment.Should().NotBe(second.Evaluation.Environment);
        ElmTestRunner.ExecuteDiscoveredTest(items[0], first, session).Kind.Should().Be(CompletedTestKind.Failed);
        ElmTestRunner.ExecuteDiscoveredTest(items[1], second, session).Kind.Should().Be(CompletedTestKind.Passed);

        var selected =
            discovery.PrepareExecution(
                [items[1].Id],
                canonicalizationCache: session.DeclarationCanonicalization).Single().Value;

        ElmTestRunner.ExecuteDiscoveredTest(items[1], selected, session).Kind.Should().Be(CompletedTestKind.Passed);
    }

    [Fact]
    public async Task Runner_compilation_reuses_unchanged_SCC_results_after_edits_without_retaining_captures()
    {
        const string source =
            """
            stable x = x
            changing _ = 42
            suite =
                let expected = 42
                in Test.test "answer" (\_ -> Expect.equal expected (stable (changing 0)))
            """;

        var caches = ElmTestDiscoveryCaches.CreateInMemory();
        await using var session = new ElmTestRunCacheSession(discoveryCaches: caches);
        var storage = caches.CanonicalDeclarations.Semantic;
        session.DeclarationCanonicalization.Semantic.Should().BeSameAs(storage);

        var stable =
            SccGraph.Create(
                ImmutableDictionary<string, Core.Elm.Syntax.Abstract.Declaration>.Empty.Add(
                    "stable",
                    Core.Elm.Syntax.Abstract.ConvertFromConcrete.FromDeclaration(Parse("stable x = x"))),
                [],
                [],
                []);

        var input = new SccSyntaxInput(stable, true, false, true);

        ElmTestDiscoveryResult Run(string text, CompletedTestKind expected)
        {
            var discovery = Discover(text, caches);
            using var invocation = session.BeginCompilationInvocation();

            var entry =
                discovery.PrepareExecution(
                    canonicalizationCache: session.DeclarationCanonicalization).Single().Value;

            ElmTestRunner.ExecuteDiscoveredTest(discovery.Items.Single(), entry, session, default)
                .Kind.Should().Be(expected);

            return discovery;
        }

        Run(source, CompletedTestKind.Passed);
        storage.SyntaxTransforms.TryGetValue(input, out var transformed).Should().BeTrue();
        storage.CompilerModels.TryGetValue(transformed!["stable"].Unit, out var lowered).Should().BeTrue();
        var passes = storage.SyntaxTransforms.Count;
        var models = storage.CompilerModels.Count;
        var emission = storage.Emission.Count;
        emission.Should().BeGreaterThan(0);

        Run(source, CompletedTestKind.Passed);
        storage.SyntaxTransforms.Count.Should().Be(passes);
        storage.CompilerModels.Count.Should().Be(models);
        storage.Emission.Count.Should().Be(emission);

        var edited = source.Replace("changing _ = 42", "changing _ = 43", StringComparison.Ordinal);
        Run(edited, CompletedTestKind.Failed);
        Run(edited.Replace("expected = 42", "expected = 43", StringComparison.Ordinal), CompletedTestKind.Passed);
        Run(source, CompletedTestKind.Passed);
        storage.SyntaxTransforms.TryGetValue(input, out var reused).Should().BeTrue();
        reused.Should().BeSameAs(transformed);
        storage.CompilerModels.TryGetValue(reused!["stable"].Unit, out var reusedLowering).Should().BeTrue();
        reusedLowering.Should().BeSameAs(lowered);
        await session.WaitForCompilationMaintenanceAsync();
    }

    [Fact]
    public async Task Body_edits_reuse_callers_but_run_current_productive_code()
    {
        const string source =
            """
            answer _ = 42
            suite = Test.test "answer" (\_ -> Expect.equal 42 (answer 0))
            """;

        var memory = ElmTestDiscoveryCaches.CreateInMemory();
        var tracking = new TrackingCache(memory.PreparedDeclarations);
        var caches = memory with { PreparedDeclarations = tracking };
        using var session = new ElmTestRunCacheSession(discoveryCaches: caches);
        var first = Discover(source, caches);
        var count = caches.CanonicalDeclarations.Count;
        tracking.Reset();

        var changed = Discover(source.Replace("= 42", "= 43", StringComparison.Ordinal), caches);
        tracking.Misses.Select(input => input.Name.DeclName).Should().Equal("answer");
        tracking.Hits.Select(input => input.Name.DeclName).Should().Contain("suite");
        caches.CanonicalDeclarations.Count.Should().Be(count + 1);
        AssertSameInventory(changed, Discover(source.Replace("= 42", "= 43", StringComparison.Ordinal)));
        var entry = changed.PrepareExecution().Single().Value;

        ElmTestRunner.ExecuteDiscoveredTest(changed.Items.Single(), entry, session, default)
            .Kind.Should().Be(CompletedTestKind.Failed);

        var originalEntry = first.PrepareExecution().Single().Value;

        ElmTestRunner.ExecuteDiscoveredTest(first.Items.Single(), originalEntry, session, default)
            .Kind.Should().Be(CompletedTestKind.Passed);

        await caches.WaitForMaintenanceAsync();
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public async Task Prepared_values_rebind_navigation_to_shifted_current_sources(bool persistent)
    {
        const string source = """suite = Test.test "shifted" (\_ -> Expect.pass)""";
        var store = new FileStoreFromConcurrentDictionary();
        var initial = ElmTestDiscoveryCaches.CreateInMemory(persistent ? store : null);
        var first = Discover(source, initial);
        var memory = persistent ? ElmTestDiscoveryCaches.CreateInMemory(store) : initial;
        var tracking = new TrackingCache(memory.PreparedDeclarations);
        var caches = memory with { PreparedDeclarations = tracking };
        var changed = Discover("\n\n" + source, caches);
        tracking.Misses.Should().BeEmpty("range-free preparation identity survives source movement");
        tracking.Hits.Should().NotBeEmpty();

        changed.Items.Single().SourceLocation.Range.Start.Row.Should().Be(
            first.Items.Single().SourceLocation.Range.Start.Row + 2);

        AssertSameInventory(changed, Discover("\n\n" + source));
        changed.PrepareExecution().Should().ContainSingle();
        await caches.WaitForMaintenanceAsync();
    }

    [Fact]
    public void Identical_functions_in_different_modules_keep_independent_observer_identities()
    {
        const string source = """suite = Test.test "same" (\_ -> Expect.pass)""";

        var tree =
            FileTree.FromSetOfFilesWithStringPath(
                LanguageServerTestingTests.Tree(source).EnumerateFilesTransitive()
                .Select(file => (file.path, file.fileContent))
                .Append(
                    (["tests", "Other.elm"],
                    Encoding.UTF8.GetBytes(
                        LanguageServerTestingTests.Module(source)
                        .Replace("module Tests ", "module Other ", StringComparison.Ordinal)))));

        var caches = ElmTestDiscoveryCaches.CreateInMemory();
        _ = ElmTestDiscovery.DiscoverTests(tree, caches: caches);
        var repeated = ElmTestDiscovery.DiscoverTests(tree, caches: caches);

        repeated.Items.Select(item => item.SourceLocation.FilePath).Should()
            .BeEquivalentTo(["tests/Tests.elm", "tests/Other.elm"]);

        AssertSameInventory(repeated, ElmTestDiscovery.DiscoverTests(tree));
    }

    [Fact]
    public async Task Cached_preparation_keeps_observers_and_settings_local_to_concurrent_discoveries()
    {
        const string source =
            """
            suite = Test.describe "group"
                [ Test.fuzz Fuzz.int "fuzz" (\n -> Expect.equal n n)
                , Test.skip (Test.test "skip" (\_ -> Expect.pass))
                ]
            """;

        var caches = ElmTestDiscoveryCaches.CreateInMemory();
        var first = Discover(source, caches);

        var results =
            await Task.WhenAll(
                Enumerable.Range(0, 4)
                .Select(
                    index => Task.Run(
                        () => ElmTestDiscovery.DiscoverTests(
                            LanguageServerTestingTests.Tree(source),
                            executionSettings: new((uint)(index + 1), (uint)(index + 1)),
                            caches: caches))));

        for (var index = 0; index < results.Length; ++index)
        {
            var fresh =
                ElmTestDiscovery.DiscoverTests(
                    LanguageServerTestingTests.Tree(source),
                    executionSettings: new((uint)(index + 1), (uint)(index + 1)));

            AssertSameInventory(results[index], fresh);
            results[index].PrepareExecution().Single().Value.Fuzz!.RunsRequested.Should().Be((uint)(index + 1));
        }

        var cancelled =
            () => ElmTestDiscovery.DiscoverTests(
                LanguageServerTestingTests.Tree(source),
                cancellationToken: new CancellationToken(true),
                caches: caches);

        cancelled.Should().Throw<OperationCanceledException>();
        AssertSameInventory(Discover(source, caches), first);
        await caches.WaitForMaintenanceAsync();
    }

    [Fact]
    public void Cached_errors_preserve_current_ranges_and_dependency_diagnostics()
    {
        const string source = """suite = Test.test "missing" (\_ -> Expect.equal 1 absent)""";
        var caches = ElmTestDiscoveryCaches.CreateInMemory();
        var initial = () => Discover(source, caches);
        initial.Should().Throw<ElmCompilationException>();
        var shifted = () => Discover("\n\n" + source, caches);
        var fresh = () => Discover("\n\n" + source);

        shifted.Should().Throw<ElmCompilationException>().Which.Message.Should()
            .Be(fresh.Should().Throw<ElmCompilationException>().Which.Message);
    }

    [Fact]
    public async Task Discovery_tiers_trim_versions_above_three_working_sets_toward_two()
    {
        var caches = ElmTestDiscoveryCaches.CreateInMemory();

        var declarations =
            Enumerable.Range(0, 7).Select(
                index =>
                {
                    var name = DeclQualifiedName.Create(["Main"], "f" + index);
                    var declaration = Parse("f" + index + " = " + index);
                    return PreparedDeclarationInput.FromConcrete(name, declaration);
                }).ToArray();

        foreach (var input in declarations.Take(6))
            caches.PreparedDeclarations.Set(input, PreparedSourceDeclaration.Prepare(input.Syntax));

        using (caches.BeginInvocation())
        {
            foreach (var input in declarations.Take(2))
                caches.PreparedDeclarations.TryGetValue(input, out _).Should().BeTrue();
        }

        await caches.WaitForMaintenanceAsync();
        caches.PreparedLifetime!.Count.Should().Be(6, "cleanup triggers strictly above three working sets");
        caches.PreparedDeclarations.Set(declarations[6], PreparedSourceDeclaration.Prepare(declarations[6].Syntax));

        using (caches.BeginInvocation())
        {
            foreach (var input in declarations.Take(2))
                caches.PreparedDeclarations.TryGetValue(input, out _).Should().BeTrue();
        }

        await caches.WaitForMaintenanceAsync();
        caches.PreparedLifetime.Count.Should().Be(4);

        foreach (var input in declarations.Take(2))
            caches.PreparedDeclarations.TryGetValue(input, out _).Should().BeTrue();
    }

    [Fact]
    public async Task SCC_transformation_tiers_trim_independently_of_canonical_template_counts()
    {
        var caches = ElmTestDiscoveryCaches.CreateInMemory();
        var storage = caches.CanonicalDeclarations.Semantic;

        var models =
            Enumerable.Range(0, 7).Select(
                index => SccGraph.Create(
                    ImmutableDictionary<string, Core.Elm.Syntax.Abstract.Declaration>.Empty.Add(
                        "root",
                        Core.Elm.Syntax.Abstract.ConvertFromConcrete.FromDeclaration(Parse("root = " + index))),
                    [],
                    [],
                    [],
                    storage)).ToArray();

        void Lower(int index)
        {
            var result =
                SccCompiler.Transform(
                    ImmutableDictionary<string, UnitExport>.Empty.Add("root", new(models[index], "root")),
                    false,
                    false,
                    true,
                    storage).Extract(error => throw new InvalidOperationException(error));

            SccCompiler.Lower(result.Values, storage);
        }

        foreach (var index in Enumerable.Range(0, 6))
            Lower(index);

        using (caches.BeginInvocation())
        {
            Lower(0);
            Lower(1);
        }

        await caches.WaitForMaintenanceAsync();
        storage.SyntaxTransforms.Count.Should().Be(6);
        Lower(6);

        using (caches.BeginInvocation())
        {
            Lower(0);
            Lower(1);
        }

        await caches.WaitForMaintenanceAsync();
        storage.SyntaxTransforms.Count.Should().Be(4);
        storage.CompilerModels.Count.Should().Be(4);
        storage.Canonical.Count.Should().Be(0);
    }

    private sealed record FixedUsage(int EntryCount) : ICacheUsage;

    private sealed class BlockingLifetime : IMarkerCacheLifetime<long>
    {
        public int Count => 100;

        public int WorkingSet { get; set; } = 10;

        public long Marker { get; private set; }

        public List<int> Budgets { get; } = [];

        public List<Func<long, CacheRetention>> Policies { get; } = [];

        public TaskCompletionSource Release { get; } = new(TaskCreationOptions.RunContinuationsAsynchronously);

        public ICacheUsage SetMarker(long marker)
        {
            Marker = marker;
            return new FixedUsage(WorkingSet);
        }

        public Task TrimAsync(
            int budget,
            Func<long, CacheRetention> retention,
            CancellationToken cancellationToken = default)
        {
            Budgets.Add(budget);
            Policies.Add(retention);
            return Budgets.Count == 1 ? Release.Task : Task.CompletedTask;
        }
    }

    [Fact]
    public async Task Concurrent_cleanup_coalesces_latest_budget_and_pins_active_invocations()
    {
        var lifetime = new BlockingLifetime();
        var caches = ElmTestDiscoveryCaches.CreateInMemory();

        using (caches.BeginInvocation(lifetime))
        {
        }

        lifetime.Budgets.Should().Equal(20);

        try
        {
            lifetime.WorkingSet = 2;

            using (caches.BeginInvocation(lifetime))
            {
                lifetime.Marker.Should().Be(2);
                lifetime.Policies.Single()(lifetime.Marker).Should().BeOfType<CacheRetention.Retain>();
            }

            lifetime.Budgets.Should().Equal([20], "cleanup remains single-flight");
            lifetime.Policies.Single()(2).Should().Be(new CacheRetention.Ranked(2));
            var completed = caches.WaitForMaintenanceAsync();
            lifetime.Release.SetResult();
            await completed.WaitAsync(TimeSpan.FromSeconds(10));
            lifetime.Budgets.Should().Equal(20, 4);
        }
        finally
        {
            lifetime.Release.TrySetResult();
        }
    }

    [Theory]
    [InlineData("root = [ 1, 2.5, 3 ]")]
    [InlineData("root x = case x of\n    0 -> { answer = 1 }\n    _ -> { answer = 2 }")]
    [InlineData("root = let\n    f x = ( x, \"value\" )\n    in List.map f [ 1, 2 ]")]
    [InlineData("type Item = One Int | Two")]
    [InlineData("type alias Item = { answer : Int }")]
    [InlineData("port output : String -> Cmd msg")]
    [InlineData("infix left 5 (+) = add")]
    public void Prepared_codec_restores_source_literals_case_dispatch_and_expression_path_identities(string source)
    {
        var original = PreparedSourceDeclaration.Prepare(Parse(source));
        var codec = PreparedSourceDeclaration.Codec;
        var bytes = codec.Encode(original);
        var decoded = codec.Decode(bytes);
        codec.Encode(decoded).ToArray().Should().Equal(bytes.ToArray());

        decoded.ExpressionPaths.Select(item => item.Path).Should()
            .Equal(original.ExpressionPaths.Select(item => item.Path));

        if (decoded.Prepared is ElmSyntaxInterpreter.PreparedDeclaration.FunctionDeclaration function)
        {
            var expressions =
                ElmSyntaxInterpreter.EnumerateExpressionPaths(function.Function.Declaration.Expression)
                .Select(item => item.Expression).ToArray();

            foreach (var item in decoded.ExpressionPaths)
                expressions.Should().Contain(expression => ReferenceEquals(expression, item.Expression));
        }
    }

    [Fact]
    public void Prepared_hash_covers_anonymous_syntax_but_not_source_owners()
    {
        var input =
            PreparedDeclarationInput.FromConcrete(DeclQualifiedName.Create(["Main"], "root"), Parse("root = 1"));

        var same = PreparedDeclarationInput.FromConcrete(input.Name, Parse("\nroot = 1"));
        same.Should().Be(input);
        input.ComputeHash().Length.Should().Be(32);
        same.ComputeHash().ToArray().Should().Equal(input.ComputeHash().ToArray());

        PreparedDeclarationInput.FromConcrete(input.Name, Parse("root = 2"))
            .ComputeHash().ToArray().Should().NotEqual(input.ComputeHash().ToArray());

        PreparedDeclarationInput.FromConcrete(DeclQualifiedName.Create(["Other"], "root"), Parse("root = 1"))
            .ComputeHash().ToArray().Should().Equal(input.ComputeHash().ToArray());
    }

    [Fact]
    public void Prepared_binary_cache_isolated_from_JSON_entries_and_reused_by_a_fresh_memory_tier()
    {
        var input =
            PreparedDeclarationInput.FromConcrete(DeclQualifiedName.Create(["Main"], "root"), Parse("root = [ 1, 1 ]"));

        var original = PreparedSourceDeclaration.Prepare(input.Syntax);
        var directory = ImmutableList.Create("migration");
        var store = new FileStoreFromConcurrentDictionary();
        var hex = Convert.ToHexStringLower(input.ComputeHash().Span);

        store.SetFileContent(
            directory.Add("prepared-declarations-v2").Add(hex[..2]).Add(hex[2..]),
            "{}"u8.ToArray());

        var cache = ElmTestDiscoveryCaches.CreateInMemory(store, directory);
        cache.PreparedDeclarations.TryGetValue(input, out _).Should().BeFalse();
        cache.PreparedDeclarations.Set(input, original);

        var fresh = ElmTestDiscoveryCaches.CreateInMemory(store, directory);
        fresh.PreparedDeclarations.TryGetValue(input, out var decoded).Should().BeTrue();
        decoded!.Syntax.Should().Be(input.Syntax);

        PreparedSourceDeclaration.Codec.Encode(decoded).ToArray().Should()
            .Equal(PreparedSourceDeclaration.Codec.Encode(original).ToArray());

        var entry =
            store.GetFileContent(
            directory.Add("prepared-declarations-v3-binary").Add(hex[..2]).Add(hex[2..]))!.Value;

        entry.Span.Slice(64, 4).ToArray().Should().Equal([8, 0, 0, 0], "the cache payload starts with a compact Eval");
    }

    [Fact]
    public void Prepared_hash_is_domain_separated_binary_and_warm_lookup_allocates_no_payload()
    {
        var input =
            PreparedDeclarationInput.FromConcrete(DeclQualifiedName.Create(["Main"], "root"), Parse("root = 42"));

        var syntaxHash = Core.Elm.Syntax.Abstract.ElmSyntaxAbstractBinary.ComputeHash(input.Syntax);

        var expected =
            SHA256.HashData(
                [.. "pine-unreduced-prepared-declaration-v3-binary\0"u8, .. syntaxHash.Span]);

        input.ComputeHash().ToArray().Should().Equal(expected);

        for (var index = 0; index < 100; ++index)
            _ = input.ComputeHash();

        var before = GC.GetAllocatedBytesForCurrentThread();

        for (var index = 0; index < 1000; ++index)
            _ = input.ComputeHash();

        var allocated = GC.GetAllocatedBytesForCurrentThread() - before;
        allocated.Should().BeLessThan(1024);
    }

    private sealed class TrackingNullaryCache(ICache<DiscoveryNullaryValueKey, Pine.Core.Internal.PineValueInProcess> inner)
        : ICache<DiscoveryNullaryValueKey, Pine.Core.Internal.PineValueInProcess>
    {
        public ConcurrentQueue<string> Hits { get; } = new();

        public ConcurrentQueue<string> Stored { get; } = new();

        public bool TryGetValue(
            DiscoveryNullaryValueKey key,
            [MaybeNullWhen(false)] out Pine.Core.Internal.PineValueInProcess value)
        {
            var found = inner.TryGetValue(key, out value);

            if (found)
                Hits.Enqueue(key.Export.Member);

            return found;
        }

        public void Set(DiscoveryNullaryValueKey key, Pine.Core.Internal.PineValueInProcess value)
        {
            Stored.Enqueue(key.Export.Member);
            inner.Set(key, value);
        }

        public void Reset()
        {
            Hits.Clear();
            Stored.Clear();
        }
    }

    [Fact]
    public async Task Repeated_discovery_reuses_pure_nullary_values_and_invalidates_on_dependency_edits()
    {
        const string source =
            """
            sharedData =
                List.range 1 5 |> List.map (\n -> n * 10)

            todoGroup =
                Test.describe "pending" [ Test.todo "later" ]

            suite =
                let
                    expected =
                        sharedData
                in
                Test.describe "all"
                    [ todoGroup
                    , Test.test ("count " ++ String.fromInt (List.length expected))
                        (\_ -> Expect.equal [ 10, 20, 30, 40, 50 ] expected)
                    ]
            """;

        var memory = ElmTestDiscoveryCaches.CreateInMemory();
        var tracking = new TrackingNullaryCache(memory.NullaryValues!);
        var caches = memory with { NullaryValues = tracking };
        using var session = new ElmTestRunCacheSession(discoveryCaches: caches);

        var first = Discover(source, caches);
        tracking.Stored.Should().Contain("sharedData");
        tracking.Stored.Should().NotContain("todoGroup");
        tracking.Stored.Should().NotContain("suite");

        tracking.Reset();

        // Watch-mode rerun after whitespace/comment shift: sharedData hits cache while todoGroup/suite keep shifted ranges.
        var shifted = Discover("\n\n" + source, caches);
        tracking.Hits.Should().Contain("sharedData");

        var firstPending =
            first.Items.Single(
                item => item.Kind == ElmTestDiscoveryItemKind.Group && item.ListedTest.Name == "pending");

        var shiftedPending =
            shifted.Items.Single(
                item => item.Kind == ElmTestDiscoveryItemKind.Group && item.ListedTest.Name == "pending");

        shiftedPending.SourceLocation.Range.Start.Row.Should().Be(firstPending.SourceLocation.Range.Start.Row + 2);

        var shiftedEntry = shifted.PrepareExecution(canonicalizationCache: session.DeclarationCanonicalization);
        var unitItem = shifted.Items.Single(item => item.Kind == ElmTestDiscoveryItemKind.Unit);

        ElmTestRunner.ExecuteDiscoveredTest(unitItem, shiftedEntry[unitItem.Id], session, default)
            .Kind.Should().Be(CompletedTestKind.Passed);

        tracking.Reset();

        // Editing sharedData invalidates its UnitExport key so discovery and execution observe the new value.
        var edited = Discover(source.Replace("n * 10", "n * 11", StringComparison.Ordinal), caches);
        tracking.Hits.Should().NotContain("sharedData");
        tracking.Stored.Should().Contain("sharedData");

        var editedEntry = edited.PrepareExecution(canonicalizationCache: session.DeclarationCanonicalization);
        var editedUnit = edited.Items.Single(item => item.Kind == ElmTestDiscoveryItemKind.Unit);

        ElmTestRunner.ExecuteDiscoveredTest(editedUnit, editedEntry[editedUnit.Id], session, default)
            .Kind.Should().Be(CompletedTestKind.Failed);

        await caches.WaitForMaintenanceAsync();
    }
}

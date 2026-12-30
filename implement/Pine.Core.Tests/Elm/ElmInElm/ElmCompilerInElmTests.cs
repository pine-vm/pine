using AwesomeAssertions;
using Pine.Core.Addressing;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.Elm.ElmInElm;
using Pine.Core.Encodings;
using Pine.Core.Files;
using Pine.Core.Functional;
using Pine.Core.IO;
using Pine.Core.PineLanguage;
using Pine.Core.PineVM;
using Pine.Core.Runtime;
using Pine.Core.Runtime.IntermediateVM;
using Pine.Core.Tests.Elm.ElmCompilerInDotnet;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Text;
using System.Threading;
using System.Threading.Tasks;
using Xunit;

using Retained = Pine.Core.Runtime.InternalExpression;
using VM = Pine.Core.Runtime.IntermediateVM.PineVM;

namespace Pine.Core.Tests.Elm.ElmInElm;

public class ElmCompilerInElmTests
{
    private static readonly DeclQualifiedName s_main = DeclQualifiedName.Create(["Main"], "sample");

    private static readonly VM s_vm = ElmCompilerTestHelper.PineVMForProfiling(_ => { });

    [Fact]
    public void ElmInElm_compiles_nested_eval_functions_and_nullary_exports()
    {
        var source =
            Sources(
                ("Main.elm",
                """
                module Main exposing (sample, answer)

                sample a b c =
                    (a - b * c, "Pine 🍍", 'z')

                answer =
                    sample 44 6 7
                """));

        DeclQualifiedName[] roots = [s_main, DeclQualifiedName.Create(["Main"], "answer")];
        var vm = s_vm;
        var environment = Compile(vm, source, roots);

        var oracle =
            ElmCompiler.CompileInteractiveEnvironment(source, roots)
            .Extract(error => throw new InvalidOperationException(error)).compiledEnvValue;

        var (function, parsed) = Export(environment, "sample");
        parsed.ParameterCount.Should().Be(3);
        parsed.UsesNestedArgFormat.Should().BeFalse();

        var partial = Apply(vm, function, Int(44));

        var remaining =
            FunctionRecord.ParseFunctionRecordTagged(partial, new PineVMParseCache())
            .Extract(error => throw new InvalidOperationException(error));

        remaining.ParameterCount.Should().Be(3);
        remaining.ArgumentsAlreadyCollected.ToArray().Should().Equal(Int(44));

        var finalStep = Apply(vm, partial, Int(6));
        var actual = Apply(vm, finalStep, Int(7));
        var expected = Apply(vm, Export(oracle, "sample").Value, Int(44), Int(6), Int(7));

        actual.Should().Be(expected);
        Apply(vm, Export(environment, "answer").Value, PineValue.EmptyList).Should().Be(expected);
    }

    [Fact]
    public void ElmInElm_compiles_all_integer_comparisons()
    {
        var source =
            Sources(
                ("Main.elm",
                """
                module Main exposing (sample)

                sample a b =
                    [ a < b, a <= b, a > b, a >= b ]
                """));

        var (function, record) = Export(Compile(s_vm, source, [s_main]), "sample");

        CompiledBuiltinTests.AssertSupportedBuiltins([function]);
        var retained = Retained.ExpressionConversion.FromCanonical(record.InnerFunction);

        Retained.Expression.EnumerateSelfAndDescendants(retained)
            .OfType<Retained.Expression.IntegerComparison>()
            .Should().HaveCount(4);

        foreach (var (a, b) in new[] { (-5, 3), (-3, -3), (9, 0) })
        {
            var expected =
                PineValue.List(
                    [
                    BuiltinFunction.ValueFromBool(a < b),
                    BuiltinFunction.ValueFromBool(a <= b),
                    BuiltinFunction.ValueFromBool(a > b),
                    BuiltinFunction.ValueFromBool(a >= b)
                    ]);

            Apply(s_vm, function, Int(a), Int(b)).Should().Be(expected);
        }
    }

    [Fact]
    public void ElmInElm_compiles_recursive_declarations_and_higher_order_closures()
    {
        var source =
            Sources(
                ("Main.elm",
                """
                module Main exposing (sample)
                import Support exposing (Box(..), apply)

                sample input =
                    apply (\offset n -> Box (input + offset + factorial n)) 2 4

                factorial n =
                    if n <= 1 then 1 else n * factorial (n - 1)

                unused =
                    { notCompiled = True }
                """),
                ("Support.elm",
                """
                module Support exposing (Box(..), apply)

                type Box = Box Int

                apply fn x y =
                    fn x y
                """));

        var vm = s_vm;
        var result = Apply(vm, Export(Compile(vm, source, [s_main]), "sample").Value, Int(10));

        result.Should().Be(ElmValueEncoding.TagAsPineValue("Box", [Int(36)]));
    }

    [Fact]
    public async Task ElmInElm_reports_all_missing_packages_and_retries_with_their_sources()
    {
        var math = new ElmPackageIdentity("example/math", new(1, 0, 0));
        var constants = new ElmPackageIdentity("example/constants", new(2, 0, 1));

        var libraries =
            new Dictionary<ElmPackageIdentity, FileTree>
            {
                [math] =
                Sources(
                    ("src/Example/Math.elm",
                    """
                    module Example.Math exposing (apply)
                    import Example.Constants exposing (offset)

                    apply x =
                        x + offset
                    """),
                    ("tests/TestOnly.elm", "This is intentionally not an Elm source module.")),
                [constants] =
                Sources(
                    ("src/Example/Constants.elm",
                    """
                    module Example.Constants exposing (offset)

                    offset = 30
                    """))
            };

        var source =
            Sources(
                ("Main.elm",
                """
                module Main exposing (sample)
                import Example.Math as Math

                sample input =
                    Math.apply input
                """));

        var vm = s_vm;
        var missing = ElmCompilerInElm.Compile(vm, source, [s_main], [math, constants], EmptyPackages());

        missing.IsErrOrNull().Should().BeOfType<ElmCompilerInElm.Error.MissingPackages>()
            .Which.Packages.Should().Equal(constants, math);

        var recordingVm = new RecordingVm(vm);
        var provider = new PackageProvider(libraries, () => recordingVm.EvaluationCount.Should().Be(1));

        var environment =
            (await ElmCompilerInElm.CompileWithPackagesAsync(
                recordingVm,
                source,
                [s_main],
                [math, constants],
                provider,
                cancellationToken: TestContext.Current.CancellationToken))
            .Extract(error => throw new InvalidOperationException(error.ToString()));

        provider.Requests.Should().Equal(constants, math);
        recordingVm.EvaluationCount.Should().Be(2);
        Apply(vm, Export(environment, "sample").Value, Int(12)).Should().Be(Int(42));
    }

    [Fact]
    public void ElmInElm_reuses_a_persisted_compilation_in_a_new_VM()
    {
        var source = Sources(("Main.elm", "module Main exposing (sample)\n\nsample x = -x == 0"));
        var probe = new RecordingVm(s_vm);
        var expected = Compile(probe, source, [s_main]);

        var target =
            probe.LastExpression.Should().BeOfType<Expression.Eval>().Which.Encoded
            .Should().BeOfType<Expression.Litral>().Which.Value;

        var (hash, _) = PineValueHashFlat.ComputeHashForValue(target);

        var optimization =
            new OptimizationParametersSerial(
                [
                    new(
                        Convert.ToHexStringLower(hash.Span),
                        new(OptimizationParametersSerial.InputPredicate.Unconditional, ParallelThreadPredicate: null))
                ]);

        var store = new FileStoreFromConcurrentDictionary();
        var work = 0;

        VM CreateVm() =>
            VM.CreateCustom(
                evalCache: null,
                evaluationConfigDefault: null,
                reportFunctionApplication:
                report =>
                {
                    if (report.ExpressionValue == target)
                        ++work;
                },
                compilationEnvClasses: null,
                disableReductionInCompilation: false,
                selectPrecompiled: null,
                skipInlineForExpression: identity => identity.EncodedValue == target,
                enableTailRecursionOptimization: true,
                parseCache: null,
                precompiledLeaves: null,
                reportEnterPrecompiledLeaf: null,
                reportExitPrecompiledLeaf: null,
                optimizationParametersSerial: null,
                cacheFileStore: null,
                invocationCache: new PersistentInvocationCacheAccess(memoryCache: null, store, optimization),
                invocationCacheConfiguration:
                InvocationCacheConfiguration.Default with { AlwaysCacheExpressions = [target] });

        Compile(CreateVm(), source, [s_main]).Should().Be(expected);
        work.Should().Be(1);
        store.ListFilesInDirectory([]).Should().NotBeEmpty();

        var freshVm = CreateVm();
        var cached = Compile(freshVm, source, [s_main]);
        cached.Should().Be(expected);
        work.Should().Be(1, "the fresh VM should read the persisted result without evaluating the compiler body");
        Apply(freshVm, Export(cached, "sample").Value, Int(0)).Should().Be(PineKernelValues.TrueValue);
    }

    [Theory]
    [InlineData("sample = { field = 1 }", "Main.sample: Record expressions")]
    [InlineData("sample n = Pine_builtin.negate n", "Unknown Pine builtin negate")]
    [InlineData("sample n = Pine_builtin.int_is_sorted_asc [ n, 0 ]", "Unknown Pine builtin int_is_sorted_asc")]
    [InlineData("sample = unknown", "Main.sample: Unknown or unexposed reference unknown")]
    [InlineData("sample = (", "Main.elm:")]
    public void ElmInElm_surfaces_compiler_diagnostics(string declaration, string expected)
    {
        var source = Sources(("Main.elm", "module Main exposing (sample)\n\n" + declaration));
        var result = ElmCompilerInElm.Compile(s_vm, source, [s_main], [], EmptyPackages());

        result.IsErrOrNull().Should().BeOfType<ElmCompilerInElm.Error.Failure>()
            .Which.Message.Should().Contain(expected);
    }

    [Fact]
    public void ElmInElm_decodes_native_blobs_and_shared_values_without_ElmValue()
    {
        var blob = PineValue.Blob([0, 128, 255, 17, 30]);
        var inner = PineLanguageValueEncoding.Encode(PineValue.List([blob]));
        var outer = ElmValueEncoding.TagAsPineValue("ListValue", [PineValue.List([inner, inner])]);

        var decoded =
            PineLanguageValueEncoding.Decode(outer)
            .Extract(error => throw new InvalidOperationException(error));

        var items = decoded.Should().BeOfType<PineValue.ListValue>().Which.Items.ToArray();
        items[0].Should().BeSameAs(items[1]);
        items[0].Should().BeOfType<PineValue.ListValue>().Which.Items.Span[0].Should().BeSameAs(blob);

        var malformedBlob = ElmValueEncoding.TagAsPineValue("BlobValue", [PineValue.List([Int(15)])]);
        PineLanguageValueEncoding.Decode(malformedBlob).IsErrOrNull().Should().Contain("Expected Elm Bytes");
    }

    private static PineValue Compile(IPineVM vm, FileTree sources, IReadOnlyList<DeclQualifiedName> roots) =>
        ElmCompilerInElm.Compile(vm, sources, roots, [], EmptyPackages())
        .Extract(error => throw new InvalidOperationException(error.ToString()));

    private static (PineValue Value, FunctionRecord Function) Export(PineValue environment, string declaration) =>
        ElmInteractiveEnvironment.ParseFunctionFromElmModule(environment, "Main", declaration, new PineVMParseCache())
        .Extract(error => throw new InvalidOperationException(error));

    private static PineValue Apply(IPineVM vm, PineValue function, params PineValue[] args)
    {
        foreach (var arg in args)
        {
            function =
                vm.EvaluateExpression(
                    new Expression.Eval(Expression.LitralInst(function), Expression.EnvironmentInstance),
                    arg)
                .Extract(error => throw new InvalidOperationException(error));
        }

        return function;
    }

    private static PineValue Int(int value) => IntegerEncoding.EncodeSignedInteger(value);

    private static Dictionary<ElmPackageIdentity, FileTree> EmptyPackages() => [];

    private static FileTree Sources(params (string Path, string Source)[] files) =>
        FileTree.FromSetOfFilesWithStringPath(
            files.Select(file => (file.Path.Split('/'), (ReadOnlyMemory<byte>)Encoding.UTF8.GetBytes(file.Source))));

    private sealed class RecordingVm(IPineVM inner) : IPineVM
    {
        public int EvaluationCount { get; private set; }

        public Expression? LastExpression { get; private set; }

        public Result<string, PineValue> EvaluateExpression(Expression expression, PineValue environment)
        {
            ++EvaluationCount;
            LastExpression = expression;
            return inner.EvaluateExpression(expression, environment);
        }
    }

    private sealed class PackageProvider(IReadOnlyDictionary<ElmPackageIdentity, FileTree> packages, Action onRequest)
        : IElmPackageProvider
    {
        public List<ElmPackageIdentity> Requests { get; } = [];

        public Task<FileTree> GetSourcesAsync(ElmPackageIdentity identity, CancellationToken cancellationToken)
        {
            onRequest();
            Requests.Add(identity);
            return Task.FromResult(packages[identity]);
        }

        public Task<ElmPackageVersionListing> GetVersionsAsync(string packageName, CancellationToken cancellationToken) =>
            throw new InvalidOperationException("The selected package versions are already known.");

        public Task<ElmPackageMetadata> GetMetadataAsync(
            ElmPackageIdentity identity,
            CancellationToken cancellationToken) =>
            throw new InvalidOperationException("Only sources should be needed.");
    }
}

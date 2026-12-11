using AwesomeAssertions;
using Pine.Core.Addressing;
using Pine.Core.CodeAnalysis;
using Pine.Core.CodeGen.Pine;
using Pine.Core.DotNet;
using Pine.Core.Elm;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.Elm.ElmInElm;
using Pine.Core.Encodings;
using Pine.Core.Files;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using Pine.Core.Testing;
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Text;
using System.Text.Json;
using System.Threading;
using Xunit;

using InternalExpression = Pine.Core.Runtime.InternalExpression.Expression;
using ExpressionConversion = Pine.Core.Runtime.InternalExpression.ExpressionConversion;
using VM = Pine.Core.Runtime.IntermediateVM.PineVM;

namespace Pine.Core.Tests.DotNet;

public class ElmToCSharpCompilationTests
{
    private const int ScannerInliningBudget = 100_000;

    [Fact]
    public void ScanChunks_PineVM_invocation_count_does_not_scale_with_input()
    {
        var (expression, constraint, _, scenarios, _, _) = s_scannerInvocations.Value;
        var root = ExpressionConversion.FromCanonicalCached(expression);
        var shared = new ConcurrentExpressionCompilationCache();
        var compiled = new List<ExpressionCompilation>();

        var vm =
            CreateScannerVM(
                constraints: new Dictionary<InternalExpression, IReadOnlyList<PineValueClass>> { [root] = [constraint] },
                inlineCallRegionBudget: ScannerInliningBudget,
                shared: shared,
                onCompiled:
                (in ExpressionCompiled entry) =>
                {
                    if (entry.Expression.Equals(expression))
                        compiled.Add(entry.Compilation);
                });

        var call =
            new Expression.Eval(
                ExpressionBuilder.BuildExpressionForPathInExpression([0], Expression.EnvironmentInstance),
                ExpressionBuilder.BuildExpressionForPathInExpression([1], Expression.EnvironmentInstance));

        var code = ExpressionEncoding.EncodeExpressionAsValue(expression);
        var last = scenarios[^1];
        var plain = CreateScannerVM(shared: shared);

        plain.EvaluateExpressionOnCustomStack(
            call,
            PineValue.List([code, last.Environment]),
            VM.EvaluationConfig.Default)
            .Extract(error => throw new InvalidOperationException(error.ToString()))
            .Counters.InvocationCount.Should().BeGreaterThan(
            1,
            "the shared cache is warmed with the ordinary compiler");

        long baselineInstructions = 0;

        foreach (var (name, environment, expected) in scenarios)
        {
            var report =
                vm.EvaluateExpressionOnCustomStack(
                    call,
                    PineValue.List([code, environment]),
                    VM.EvaluationConfig.Default)
                .Extract(error => throw new InvalidOperationException(error.ToString()));

            report.ReturnValue.Evaluate().Should().Be(expected, name);
            report.Counters.InvocationCount.Should().Be(1, "{0} must only enter the scanner frame", name);

            if (name == "baseline")
                baselineInstructions = report.Counters.InstructionCount;

            else
            {
                report.Counters.LoopIterationCount.Should().BeGreaterThan(0, name);
                report.Counters.InstructionCount.Should().BeGreaterThan(baselineInstructions, name);
            }

            var scannerCompilation =
                compiled.Should().ContainSingle("the scanner compiles on its first encounter").Which;

            scannerCompilation.SelectInstructionsForEnvironment(PineValueInProcess.Create(last.Environment))
                .Instructions
                .Should().NotContain(instruction => PineControlFlowGraph.IsInvocation(instruction.Kind));
        }
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ParseFile_uses_single_frame_scanChunks_with_default_VM_settings(bool withNativeLeaves)
    {
        var (scanner, _, _, _, parser, fileInputs) = s_scannerInvocations.Value;
        var scannerIdentity = ExpressionConversion.FromCanonicalCached(scanner);
        var entered = new Dictionary<long, long>();
        var completed = new List<(long Invocations, long Loops)>();

        var vm =
            VM.CreateCustom(
                evalCache: null,
                evaluationConfigDefault: null,
                reportFunctionApplication: null,
                compilationEnvClasses: null,
                disableReductionInCompilation: false,
                selectPrecompiled: null,
                skipInlineForExpression: null,
                enableTailRecursionOptimization: true,
                parseCache: null,
                precompiledLeaves: withNativeLeaves ? Core.IntermediateVM.SetupVM.DefaultPrecompiledLeaves : null,
                reportEnterPrecompiledLeaf: null,
                reportExitPrecompiledLeaf: null,
                optimizationParametersSerial: null,
                cacheFileStore: null,
                reportEvaluationEvent:
                (in EvaluationEvent trace) =>
                {
                    if (trace.Kind is EvaluationEventKind.FrameEntered &&
                        trace.Identity.InternalExpression.Equals(scannerIdentity))
                    {
                        entered.Add(trace.FrameIndex, trace.LoadCounters().InvocationCount);
                    }

                    if (trace.Kind is EvaluationEventKind.FrameExited &&
                        entered.Remove(trace.FrameIndex, out var invocations))
                    {
                        completed.Add(
                            (trace.LoadCounters().InvocationCount - invocations, trace.FrameLoopIterationCount));
                    }
                });

        foreach (var (name, env, expected) in fileInputs)
        {
            completed.Clear();

            var report =
                vm.EvaluateExpressionOnCustomStack(parser, env, VM.EvaluationConfig.Default)
                .Extract(error => throw new InvalidOperationException(error.ToString()));

            report.ReturnValue.Evaluate().Should().Be(expected, name);
            var counters = completed.Should().ContainSingle("the scanner should use one frame for {0}", name).Which;
            counters.Invocations.Should().Be(0, "the scanner should not invoke child frames for {0}", name);
            counters.Loops.Should().BeGreaterThan(0, name);
        }
    }

    [Fact]
    public void ScanChunks_compiles_to_one_CSharp_worker_without_Pine_invocations()
    {
        var (expression, constraint, cache, scenarios, _, _) = s_scannerInvocations.Value;

        var compilation =
            PineCSharpCompiler.Compile(
                expression,
                [
                constraint
                ],
                new(IncludeGenericEntry: false, InlineCallRegionBudget: ScannerInliningBudget),
                cache)
            .Extract(error => throw new InvalidOperationException(error.Describe(includeExpressionHashes: true)));

        compilation.Methods.Should().ContainSingle();

        compilation.Complexity.Should().Be(
            new PineCSharpComplexity(HasLoops: true, HasRecursion: false, HasMutualRecursion: false));

        using var native = Load(compilation);

        foreach (var (name, environment, expected) in scenarios)
        {
            var actual =
                native.Evaluate(PineValueInProcess.Create(environment))
                ?? throw new InvalidOperationException("The generated scanner rejected the input for " + name);

            actual.Evaluate().Should().Be(expected, name);
        }
    }

    private sealed record ScannerInvocations(
        Expression Expression,
        PineValueClass Constraint,
        PineVMParseCache Cache,
        IReadOnlyList<(string Name, PineValue Environment, PineValue Expected)> Scenarios,
        Expression Parser,
        IReadOnlyList<(string Name, PineValue Environment, PineValue Expected)> FileInputs);

    private static readonly Lazy<ScannerInvocations> s_scannerInvocations =
        new(
            () =>
            {
                const string parserModule = "ElmSyntax.Concrete.Parser.FromString";
                var cache = new PineVMParseCache();

                var environment =
                    CompileParserEnvironment(
                        DeclQualifiedName.FromString(parserModule + ".parseFile"),
                        DeclQualifiedName.FromString(parserModule + ".scanChunks"));

                var parser = ReadFunction(environment, parserModule, "parseFile", cache);
                var scanner = ReadFunction(environment, parserModule, "scanChunks", cache);
                var scannerCall = NamesFromCompiledEnv.BuildApplicationFromFunctionRecord(scanner, [], cache);
                PineValue? scannerInput = null;

                var vm =
                    CreateScannerVM(
                        (in EvaluationEvent trace) =>
                        {
                            if (scannerInput is null && trace.Kind == EvaluationEventKind.FrameEntered &&
                                trace.Identity.EncodedValue.Equals(scannerCall.encodedExpr) &&
                                trace.LoadStackTrace().First().Input is { } input &&
                                scannerCall.envValueClass.SatisfiedByConstraint(input.ToValueClass()))
                            {
                                scannerInput = input.CreateMinimalValue();
                            }
                        });

                var reference = CreateScannerVM();

                var scenarios = new List<(string, PineValue, PineValue)>();
                var fileInputs = new List<(string, PineValue, PineValue)>();

                foreach (var (name, declarationCount, commentCount, literalCount) in new[]
                {
                    ("baseline", 1, 0, 0), ("declarations", 16, 0, 0),
                    ("comments", 1, 12, 0), ("strings", 1, 0, 12), ("mixed", 16, 12, 12)
                })
                {
                    var text = new StringBuilder("module Scan exposing (..)\n\n");

                    for (var index = 0; index < declarationCount; index++)
                    {
                        if (name == "mixed" && index == 1)
                            text.AppendLine("import Maybe exposing (Maybe(..))");

                        text.Append($"value{index} =\n");

                        if (index == 0)
                        {
                            for (var comment = 0; comment < commentCount; comment++)
                                text.Append("    {- opening\r\n    {- nested -}\r\n    end -}\n");
                        }

                        if (index == 0 && literalCount > 0)
                        {
                            text.Append("    [ ");

                            for (var literal = 0; literal < literalCount; literal++)
                            {
                                if (literal > 0)
                                    text.Append("\n    , ");

                                text.Append("\"\"\"line 1\nfakeDeclaration = 0\n-- not a comment\nline 4\"\"\"");
                            }

                            text.AppendLine("\n    ]");
                        }
                        else
                            text.AppendLine("    0");
                    }

                    scannerInput = null;
                    var input = ElmValueEncoding.ElmValueAsPineValue(ElmValue.StringInstance(text.ToString()));

                    var (expression, env) =
                        ElmInteractiveEnvironment.ApplyFunctionArgumentsForEvalExpr(parser, [input])
                        .Extract(error => throw new InvalidOperationException(error));

                    var value =
                        vm.EvaluateExpressionOnCustomStack(expression, env, VM.EvaluationConfig.Default)
                        .Extract(error => throw new InvalidOperationException(error.ToString())).ReturnValue.Evaluate();

                    fileInputs.Add((name, env, value));
                    // The scanner must be exercised through the parser, not a reconstruction of its calling convention.
                    value.Should().BeOfType<PineValue.ListValue>().Which.Items.Span[1]
                        .Should().Be(StringEncoding.ValueFromString("Ok"), name);

                    var captured =
                        scannerInput
                        ?? throw new InvalidOperationException("Did not observe scanChunks entering for " + name);

                    var expected =
                        reference.EvaluateExpressionOnCustomStack(
                            scannerCall.expr,
                            captured,
                            VM.EvaluationConfig.Default)
                        .Extract(error => throw new InvalidOperationException(error.ToString())).ReturnValue.Evaluate();

                    scenarios.Add((name, captured, expected));
                }

                return
                    new(
                        scannerCall.expr,
                        scannerCall.envValueClass,
                        cache,
                        scenarios,
                        parser.InnerFunction,
                        fileInputs);
            });

    private static VM CreateScannerVM(
        ReportEvaluationEvent? trace = null,
        IReadOnlyDictionary<InternalExpression, IReadOnlyList<PineValueClass>>? constraints = null,
        int inlineCallRegionBudget = 0,
        ConcurrentExpressionCompilationCache? shared = null,
        ReportExpressionCompiled? onCompiled = null) =>
        VM.CreateCustom(
            new PineVMExpressionTemplatePlanCache(),
            inlineCallRegionBudget,
            evalCache: null,
            evaluationConfigDefault: null,
            reportFunctionApplication: null,
            compilationEnvClasses: constraints,
            disableReductionInCompilation: false,
            selectPrecompiled: null,
            skipInlineForExpression: trace is not null || inlineCallRegionBudget > 0 ? static _ => true : null,
            enableTailRecursionOptimization: true,
            parseCache: null,
            precompiledLeaves: null,
            reportEnterPrecompiledLeaf: null,
            reportExitPrecompiledLeaf: null,
            optimizationParametersSerial: null,
            cacheFileStore: null,
            expressionCompilationCache: shared,
            reportExpressionCompiled: onCompiled,
            reportEvaluationEvent: trace);

    [Fact]
    public void Elm_parseExpression_compiles_to_evaluation_closed_CSharp_and_executes_as_DotNet()
    {
        var (function, compilation) = CompileParser("parseExpression");
        using var assembly = Load(compilation);
        AssertCases(function, assembly, "parse-expression.json");
    }

    [Fact]
    public void Elm_parseFile_compiles_to_evaluation_closed_CSharp_and_executes_as_DotNet()
    {
        var (function, compilation) = CompileParser("parseFile");
        var directory = Path.Combine(TestResultSummary.FindTestDataDirectory("ElmToCSharp"), "parse-file", "expect");

        var mismatches =
            PineCSharpScenarios.CompareSnapshots(
                directory,
                new Dictionary<string, string>
                {
                    ["methods.csharp-snapshot"] = compilation.MethodsSource,
                    ["literals.csharp-snapshot"] = compilation.LiteralsSource
                });

        using var assembly = Load(compilation);
        AssertCases(function, assembly, "parse-file.json");
        mismatches.Should().BeEmpty(string.Join("\n", mismatches));
    }

    /// <summary>
    /// Prepares a complete native parser graph without specializing input text.
    /// Profiling harnesses can load it once, warm the entry, and reuse it for repository modules.
    /// </summary>
    public static (FunctionRecord Function, PineCSharpCompilation Compilation) CompileParser(
        string declaration, Action<PineValue, PineVMParseCache>? inspectEnvironment = null)
    {
        var parseCache = new PineVMParseCache();
        const string parserModule = "ElmSyntax.Concrete.Parser.FromString";

        var compiledEnvironment =
            CompileParserEnvironment(DeclQualifiedName.FromString(parserModule + "." + declaration));

        inspectEnvironment?.Invoke(compiledEnvironment, parseCache);

        var function = ReadFunction(compiledEnvironment, parserModule, declaration, parseCache);

        function.ParameterCount.Should().Be(1);
        function.ArgumentsAlreadyCollected.Length.Should().Be(0);

        var functions = PineValue.List(function.EnvFunctions);

        var constraint =
            PineValueClass.Create(
                [new KeyValuePair<IReadOnlyList<int>, PineValue>([0], functions)]);

        var compilation =
            PineCSharpCompiler.Compile(
                function.InnerFunction,
                [constraint],
                new(IncludeGenericEntry: false, ContainerNamespace: "Pine.Generated.ElmParserRegression"),
                parseCache,
                new ConcurrentPineValueHashCache())
            .Extract(
                error =>
                {
                    var names = NamesFromCompiledEnv.FromCompiledEnvironment(compiledEnvironment, parseCache);
                    var path = new Stack<string>();

                    for (var current = error.Path; current is not null; current = current.Parent)
                    {
                        var encoded = ExpressionEncoding.EncodeExpressionAsValue(current.Function.Expression);

                        var declarations =
                            names.NamesForDecl(encoded, current.Function.EnvironmentConstraint ?? PineValueClass.Empty);

                        path.Push(
                            declarations is { Count: > 0 }
                            ?
                            string.Join(", ", declarations)
                            :
                            "function " + current.Function.Index);
                    }

                    var plan = error.Instruction?.TemplatePlan;

                    var ops =
                        error.Graph!.Blocks[error.Block.Value].Operations.Select(
                            op => StackInstruction.RenderInstructionDisplay(
                                op.Instruction,
                                value => value is PineValue.ListValue { NodesCount: > 30 }
                                ?
                                "<large literal>"
                                :
                                StackInstruction.LiteralDisplayStringDefault(value)));

                    throw new Exception(
                        error.Describe(includeExpressionHashes: true) +
                        "\nSource path: " + string.Join(" -> ", path) +
                        "\nTemplate: " +
                        plan?.EnvironmentCount +
                        ", producer: " +
                        error.Instruction?.TemplateProducer +
                        "\nOffending block:\n" + string.Join("\n", ops));
                });

        return (function, compilation);
    }

    private static FunctionRecord ReadFunction(
        PineValue environment,
        string module,
        string declaration,
        PineVMParseCache cache) =>
        ElmInteractiveEnvironment.ParseFunctionFromElmModule(environment, module, declaration, cache)
        .Extract(error => throw new InvalidOperationException(error)).functionRecord;

    private static PineValue CompileParserEnvironment(params DeclQualifiedName[] roots)
    {
        var source =
            BundledFiles.CompilerSourceContainerFilesDefault.Value.GetNodeAtPath(["pine-elm-syntax", "src"])
            ?? throw new InvalidOperationException("Missing pine-elm-syntax source tree.");

        var modules = BundledFiles.ElmKernelModulesDefault.Value;

        foreach (var (path, file) in source.EnumerateFilesTransitive())
            modules = modules.SetNodeAtPathSorted(path, FileTree.File(file));

        return
            ElmCompiler.CompileInteractiveEnvironment(modules, rootDeclarations: roots)
            .Extract(error => throw new InvalidOperationException("Elm compilation failed: " + error)).compiledEnvValue;
    }

    private static PineCSharpAssembly Load(PineCSharpCompilation compilation) =>
        PineCSharpAssembly.Load(compilation)
        .Extract(
            errors =>
            throw new Exception(
                string.Join(
                    "\n",
                    errors.Where(error => error.Severity == Microsoft.CodeAnalysis.DiagnosticSeverity.Error))));

    private static void AssertCases(FunctionRecord function, PineCSharpAssembly assembly, string fixtureName)
    {
        var fixture = Path.Combine(TestResultSummary.FindTestDataDirectory("ElmToCSharp"), fixtureName);
        using var cases = JsonDocument.Parse(File.ReadAllText(fixture));
        cases.RootElement.GetArrayLength().Should().BeGreaterThan(0);

        foreach (var pair in cases.RootElement.EnumerateArray())
        {
            pair.GetArrayLength().Should().Be(2);
            var input = pair[0].GetString()!;
            var expected = pair[1].GetString()!;
            var argument = ElmValueEncoding.ElmValueAsPineValue(ElmValue.StringInstance(input));

            var environment =
                ElmInteractiveEnvironment.ApplyFunctionArgumentsForEvalExpr(function, [argument])
                .Extract(error => throw new Exception(error)).environment;

            var result = assembly.Evaluate(PineValueInProcess.Create(environment), CancellationToken.None);
            result.Should().NotBeNull("the parser's fixed code environment must select the native specialization");

            var value =
                ElmValueEncoding.PineValueAsElmValue(result!.Evaluate(), null, null)
                .Extract(error => throw new Exception(error));

            ElmValue.RenderAsElmExpression(value).expressionString.Should().Be(expected, "input {0}", input);
        }
    }
}

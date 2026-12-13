using Pine.Core.CodeAnalysis;
using Pine.Core.Encodings;
using Pine.Core.Files;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Text;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.Core.Elm.ElmInElm;

/// <summary>Experimental Elm compiler running on a caller-supplied Pine VM. Not used for production compilation.</summary>
public static class ElmCompilerInElm
{
    private static readonly Lazy<Result<string, Entrypoint>> s_compile = new(Bootstrap);

    private sealed record Entrypoint(FunctionRecord Function, Expression Invocation);

    private sealed record Request(PineValue Sources, PineValue Roots, ElmPackageIdentity[] Requirements, PineValue EncodedRequirements);

    /// <summary>A failure reported by the compiler or its host.</summary>
    public abstract record Error
    {
        /// <summary>Exact package identities needed before compilation can begin.</summary>
        public sealed record MissingPackages(IReadOnlyList<ElmPackageIdentity> Packages) : Error
        {
            /// <inheritdoc/>
            public override string ToString() => "Missing Elm packages: " + string.Join(", ", Packages);
        }

        /// <summary>A diagnostic from Elm compilation, the VM, or package acquisition.</summary>
        public sealed record Failure(string Message) : Error
        {
            /// <inheritdoc/>
            public override string ToString() => Message;
        }
    }

    /// <summary>
    /// Compiles Elm source files and explicit roots using exact package identities selected by the caller.
    /// Package trees use archive-relative paths under <c>src</c>. Returns the native Pine interactive environment.
    /// </summary>
    public static Result<Error, PineValue> Compile(
        IPineVM vm,
        FileTree sources,
        IReadOnlyList<DeclQualifiedName> roots,
        IReadOnlyCollection<ElmPackageIdentity> requiredPackages,
        IReadOnlyDictionary<ElmPackageIdentity, FileTree> packageSources,
        CancellationToken cancellationToken = default) =>
        Compile(
            vm,
            PrepareRequest(sources, roots, requiredPackages, cancellationToken),
            packageSources,
            cancellationToken);

    /// <summary>Fetches a batch of missing package sources, then retries on the same VM with the extended input.</summary>
    public static async Task<Result<Error, PineValue>> CompileWithPackagesAsync(
        IPineVM vm,
        FileTree sources,
        IReadOnlyList<DeclQualifiedName> roots,
        IReadOnlyCollection<ElmPackageIdentity> requiredPackages,
        IElmPackageProvider packageProvider,
        IReadOnlyDictionary<ElmPackageIdentity, FileTree>? initialPackageSources = null,
        CancellationToken cancellationToken = default)
    {
        var request = PrepareRequest(sources, roots, requiredPackages, cancellationToken);

        var packages =
            initialPackageSources is null
            ?
            []
            :
            new Dictionary<ElmPackageIdentity, FileTree>(initialPackageSources);

        while (true)
        {
            var compiled = Compile(vm, request, packages, cancellationToken);

            if (compiled.IsErrOrNull() is not Error.MissingPackages missing)
                return compiled;

            foreach (var package in missing.Packages)
            {
                if (packages.ContainsKey(package))
                    return new Error.Failure($"The Elm compiler requested already supplied package '{package}'.");

                try
                {
                    packages.Add(package, await packageProvider.GetSourcesAsync(package, cancellationToken));
                }
                catch (ElmPackageProviderException exception)
                {
                    return
                        new Error.Failure(
                            $"Failed loading Elm package '{package}' from '{exception.Origin}': {exception.Message}");
                }
            }
        }
    }

    private static Request PrepareRequest(
        FileTree sources,
        IReadOnlyList<DeclQualifiedName> roots,
        IReadOnlyCollection<ElmPackageIdentity> requiredPackages,
        CancellationToken cancellationToken)
    {
        cancellationToken.ThrowIfCancellationRequested();

        var requirements =
            requiredPackages
            .Distinct()
            .OrderBy(package => package.Name, StringComparer.Ordinal)
            .ThenBy(package => package.Version)
            .ToArray();

        return
            new(
                EncodeSources(sources, package: false),
                EncodeList(roots.Order(), name => Tuple(string.Join('.', name.Namespaces), name.DeclName)),
                requirements,
                EncodeList(requirements, EncodePackageIdentity));
    }

    private static Result<Error, PineValue> Compile(
        IPineVM vm,
        Request request,
        IReadOnlyDictionary<ElmPackageIdentity, FileTree> packageSources,
        CancellationToken cancellationToken)
    {
        if (s_compile.Value.IsErrOrNull() is { } bootstrapError)
            return new Error.Failure("Failed bootstrapping the Elm-in-Elm compiler: " + bootstrapError);

        var entrypoint = s_compile.Value.Extract(error => throw new InvalidOperationException(error));

        var application =
            ElmInteractiveEnvironment.ApplyFunctionArgumentsForEvalExpr(
                entrypoint.Function,
                [
                    request.Sources,
                    request.EncodedRequirements,
                    EncodeList(
                        request.Requirements.Where(packageSources.ContainsKey),
                        package =>
                        PineValue.List(
                            [
                            EncodePackageIdentity(package),
                            EncodeSources(packageSources[package], package: true)
                            ])),
                    request.Roots
                ]);

        if (application.IsErrOrNull() is { } applicationError)
            return new Error.Failure("Invalid Elm-in-Elm compiler entry point: " + applicationError);

        var (_, environment) = application.Extract(error => throw new InvalidOperationException(error));

        cancellationToken.ThrowIfCancellationRequested();

        var evaluated =
            vm is ICancellablePineVM cancellable
            ?
            cancellable.EvaluateExpression(entrypoint.Invocation, environment, cancellationToken)
            :
            vm.EvaluateExpression(entrypoint.Invocation, environment);

        cancellationToken.ThrowIfCancellationRequested();

        if (evaluated.IsErrOrNull() is { } evaluationError)
            return new Error.Failure("Elm-in-Elm compiler evaluation failed: " + evaluationError);

        return
            DecodeResult(
                evaluated.Extract(error => throw new InvalidOperationException(error)),
                request.Requirements);
    }

    private static Result<Error, PineValue> DecodeResult(
        PineValue value,
        IReadOnlyList<ElmPackageIdentity> requirements)
    {
        if (!PineLanguageValueEncoding.TryReadUnaryChoice(value, out var tag, out var argument))
            return new Error.Failure("Expected an Elm Result from the compiler.");

        if (tag == ElmValueInterop.String_Ok_Value)
            return PineLanguageValueEncoding.Decode(argument).MapError(error => (Error)new Error.Failure(error));

        if (tag != ElmValueInterop.String_Err_Value ||
            !PineLanguageValueEncoding.TryReadUnaryChoice(argument, out var errorTag, out var errorArgument))
        {
            return new Error.Failure("Invalid compiler error encoding.");
        }

        if (errorTag == StringEncoding.ValueFromString("CompilationError"))
            return new Error.Failure(ReadString(errorArgument) ?? "Invalid compiler diagnostic encoding.");

        if (errorTag != StringEncoding.ValueFromString("MissingPackages") ||
            errorArgument is not PineValue.ListValue missing || missing.Items.Length is 0)
        {
            return new Error.Failure("Invalid missing-package error from the compiler.");
        }

        var byIdentity = requirements.ToDictionary(package => (package.Name, package.Version.ToString()));
        var packages = new ElmPackageIdentity[missing.Items.Length];

        for (var index = 0; index < packages.Length; ++index)
        {
            if (missing.Items.Span[index] is not PineValue.ListValue pair ||
                pair.Items.Span is not [var nameValue, var versionValue] ||
                ReadString(nameValue) is not { } name ||
                ReadString(versionValue) is not { } version ||
                !byIdentity.TryGetValue((name, version), out var package))
            {
                return new Error.Failure("The compiler reported an invalid or unselected missing package.");
            }

            packages[index] = package;
        }

        return new Error.MissingPackages(packages);
    }

    private static string? ReadString(PineValue value) =>
        PineLanguageValueEncoding.TryReadUnaryChoice(value, out var tag, out var argument) &&
        tag == ElmValue.ElmStringTypeTagNameAsValue
        ?
        StringEncoding.StringFromValue(argument).IsOkOrNull()
        :
        null;

    private static PineValue Tuple(string first, string second) =>
        PineValue.List([ElmValueEncoding.StringAsPineValue(first), ElmValueEncoding.StringAsPineValue(second)]);

    private static PineValue EncodePackageIdentity(ElmPackageIdentity package) =>
        Tuple(package.Name, package.Version.ToString());

    private static PineValue EncodeList<T>(IEnumerable<T> items, Func<T, PineValue> encode) =>
        PineValue.List([.. items.Select(encode)]);

    private static PineValue EncodeSources(FileTree sources, bool package) =>
        EncodeList(
            sources.EnumerateFilesTransitive()
            .Where(
                file => file.path.Count > 0 && file.path[^1].EndsWith(".elm", StringComparison.Ordinal) &&
                    (!package || file.path[0] == "src")),
            file => Tuple(string.Join('/', file.path), Encoding.UTF8.GetString(file.fileContent.Span)));

    private static Result<string, Entrypoint> Bootstrap()
    {
        var bundled = BundledFiles.CompilerSourceContainerFilesDefault.Value;

        var sources =
            FileTree.FromSetOfFiles(
                bundled.EnumerateFilesTransitive()
                .Where(
                    file => file.path is ["elm-compiler" or "pine-elm-syntax", "src", ..] ||
                        file.path.SequenceEqual(["src", "PineLanguage.elm"]) ||
                        file.path.SequenceEqual(["src", "PineLanguageStrict.elm"]) ||
                        file.path.SequenceEqual(["other-library-modules", "BigInt.elm"]))
                .Select(file => (file.path, file.fileContent)));

        return
            ElmCompilerInDotnet.ElmCompiler.CompileInteractiveEnvironment(
                sources,
                [DeclQualifiedName.Create(["ElmCompiler"], "compile")])
            .AndThen(
                compiled => ElmInteractiveEnvironment.ParseFunctionFromElmModule(
                    compiled.compiledEnvValue,
                    "ElmCompiler",
                    "compile",
                    new PineVMParseCache()))
            .Map(
                parsed =>
                new Entrypoint(
                    parsed.functionRecord,
                    // Enter through Eval so the compiler body gets an invocation-cache key.
                    new Expression.Eval(
                        Expression.LitralInst(
                            ExpressionEncoding.EncodeExpressionAsValue(parsed.functionRecord.InnerFunction)),
                        Expression.EnvironmentInstance)));
    }
}

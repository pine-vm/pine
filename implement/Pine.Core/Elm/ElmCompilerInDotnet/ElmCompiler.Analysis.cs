using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.ElmCompilerInDotnet.DeclarationUnits;
using Pine.Core.Elm.Syntax;
using Pine.Core.Elm.Syntax.Concrete;
using Pine.Core.Files;
using Pine.Core.Functional;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Text;

using Concrete = Pine.Core.Elm.Syntax.Concrete;
using Abstract = Pine.Core.Elm.Syntax.Abstract;

namespace Pine.Core.Elm.ElmCompilerInDotnet;

/// <summary>A source-located frontend diagnostic, independent of rendering and executable emission.</summary>
public sealed record ElmCompilerDiagnostic(
    string FilePath,
    Concrete.Range Range,
    string Message,
    string Code,
    DeclQualifiedName? Declaration = null)
{
    /// <summary>Source definitions, references, and import locations explaining the diagnostic.</summary>
    public IReadOnlyList<ElmCompilerDiagnosticRelatedLocation> RelatedLocations { get; init; } = [];
}

/// <summary>A source location related to a frontend error, without coupling the compiler to an editor protocol.</summary>
public sealed record ElmCompilerDiagnosticRelatedLocation(string FilePath, Concrete.Range Range, string Message);

/// <summary>Source declaration information; unavailable type information is accompanied by diagnostics.</summary>
public sealed record ElmDeclarationQueryResult(
    string FilePath,
    Node<Declaration> Declaration,
    TypeInference.InferredType? Type,
    IReadOnlyList<ElmCompilerDiagnostic> Diagnostics);

public partial class ElmCompiler
{
    /// <summary>Reports application errors without selecting entry points, emitting code, or evaluating values.</summary>
    public static IReadOnlyList<ElmCompilerDiagnostic> AnalyzeApplication(
        FileTree sources,
        bool includeBundledKernelModules = true,
        IDictionary<string, Result<ParseError, File>>? sourceParseCache = null,
        Canonicalization.DeclarationCache? canonicalizationCache = null) =>
        AnalyzeSources(
            sources,
            sources.EnumerateFilesTransitive()
            .Where(file => file.path[0] is not "elm-packages")
            .Select(file => string.Join("/", file.path)).ToHashSet(StringComparer.Ordinal),
            includeBundledKernelModules,
            sourceParseCache,
            canonicalizationCache);

    /// <summary>Analyzes selected project sources while preserving resolved package visibility.</summary>
    public static IReadOnlyList<ElmCompilerDiagnostic> AnalyzeApplication(
        ElmResolvedBuild build,
        IDictionary<string, Result<ParseError, File>>? sourceParseCache = null,
        Canonicalization.DeclarationCache? canonicalizationCache = null)
    {
        var applicationPaths =
            build.ProjectSources.EnumerateFilesTransitive()
            .Select(file => string.Join("/", file.path)).ToHashSet(StringComparer.Ordinal);

        var diagnostics =
            AnalyzeSources(
                build.Sources,
                applicationPaths,
                false,
                sourceParseCache,
                canonicalizationCache,
                build.CompilerModuleSyntax,
                validateSourceImports: false,
                bundledModuleNames: BundledModuleNames(build),
                moduleTypeInterfaces: build.CompilerModuleTypeInterfaces,
                compilerModuleNamesByPath: build.CompilerModuleNames);

        return
            [
            .. diagnostics,
            .. build.ImportDiagnostics.Where(diagnostic => applicationPaths.Contains(diagnostic.FilePath))
            .Select(
                diagnostic => new ElmCompilerDiagnostic(
                    diagnostic.FilePath,
                    diagnostic.ImportRange,
                    diagnostic.Message,
                    "elm-import"))
            ];
    }

    /// <summary>Queries a declaration without compiling it, retaining its definition even when analysis finds errors.</summary>
    public static Result<string, ElmDeclarationQueryResult> QueryDeclaration(
        FileTree sources,
        DeclQualifiedName name,
        bool includeBundledKernelModules = true,
        IDictionary<string, Result<ParseError, File>>? sourceParseCache = null,
        Canonicalization.DeclarationCache? canonicalizationCache = null,
        IReadOnlyDictionary<string, File>? parsedSources = null,
        IReadOnlySet<string>? bundledModuleNames = null,
        IReadOnlyDictionary<string, ElmModuleTypeInterface>? moduleTypeInterfaces = null)
    {
        moduleTypeInterfaces ??=
            includeBundledKernelModules
            ?
            ElmModuleTypeInterface.Standard
            :
            [];

        var parseDiagnostics = new List<ElmCompilerDiagnostic>();

        var parsed =
            ReadSourceFiles(sources, includeBundledKernelModules, sourceParseCache, parseDiagnostics, parsedSources);

        var candidates =
            parsed.SelectMany(
                source => source.File.Declarations
                .Where(
                    node =>
                    DeclQualifiedName.Create(
                        Module.GetModuleName(source.File.ModuleDefinition.Value).Value,
                        Canonicalization.GetDeclarationName(node.Value)).Equals(name))
                .Select(node => (source.Path, Declaration: node)))
            .ToList();

        if (candidates.Count is 0)
        {
            var errors =
                parseDiagnostics.Where(
                    diagnostic =>
                    diagnostic.FilePath.EndsWith(string.Join("/", name.Namespaces) + ".elm", StringComparison.Ordinal));

            return
                $"Cannot establish the declaration '{name.FullName}'." +
                string.Concat(errors.Select(error => "\n" + error.Message));
        }

        if (candidates.Count is not 1)
            return $"Declaration '{name.FullName}' is ambiguous between multiple definitions.";

        var result =
            Canonicalization.CanonicalizeDeclarations(
                [.. parsed.Select(source => source.File)],
                [name],
                implicitImports: null,
                cache: canonicalizationCache,
                canonicalizedDependencies: null,
                moduleTypeInterfaces: moduleTypeInterfaces,
                includeConcretePresentation: false,
                includeSourceReferences: false);

        if (result.IsErrOrNull() is { } error)
            return error;

        var canonicalized = result.Extract(error => throw new InvalidOperationException(error));
        var sourcePaths = SourcePathsByModule(parsed);
        var diagnostics = DeclarationDiagnostics(parsed, canonicalized, sourcePaths);
        var declarations = AbstractDeclarations(canonicalized);

        diagnostics.AddRange(
            TypeDiagnostics(
                sourcePaths,
                canonicalized,
                DeclarationsWithNamingErrors(canonicalized),
                declarations,
                bundledModuleNames ?? (includeBundledKernelModules ? BundledModuleNames() : null)));

        var type = InferDeclarationType(name, declarations, canonicalized.TypeOnlyFunctionSignatures);

        if (type is null && diagnostics.Count is 0 &&
            candidates[0].Declaration.Value is Declaration.FunctionDeclaration)
        {
            diagnostics.Add(
                new(
                    candidates[0].Path,
                    candidates[0].Declaration.Range,
                    "The current partial inference cannot establish this declaration's type.",
                    "elm-inference",
                    name));
        }

        return
            new ElmDeclarationQueryResult(
                candidates[0].Path,
                candidates[0].Declaration,
                diagnostics.Count is 0 ? type : null,
                diagnostics);
    }

    /// <summary>Queries prepared sources without losing original definition and diagnostic ranges.</summary>
    public static Result<string, ElmDeclarationQueryResult> QueryDeclaration(
        ElmResolvedBuild build,
        DeclQualifiedName name,
        IDictionary<string, Result<ParseError, File>>? sourceParseCache = null,
        Canonicalization.DeclarationCache? canonicalizationCache = null) =>
        QueryDeclaration(
            build.Sources,
            name,
            false,
            sourceParseCache,
            canonicalizationCache,
            build.CompilerModuleSyntax,
            BundledModuleNames(build),
            build.CompilerModuleTypeInterfaces);

    private static IReadOnlyList<ElmCompilerDiagnostic> AnalyzeSources(
        FileTree sources,
        IReadOnlySet<string> applicationPaths,
        bool includeBundledKernelModules,
        IDictionary<string, Result<ParseError, File>>? sourceParseCache,
        Canonicalization.DeclarationCache? canonicalizationCache,
        IReadOnlyDictionary<string, File>? parsedSources = null,
        bool validateSourceImports = true,
        IReadOnlySet<string>? bundledModuleNames = null,
        IReadOnlyDictionary<string, ElmModuleTypeInterface>? moduleTypeInterfaces = null,
        IReadOnlyDictionary<string, string>? compilerModuleNamesByPath = null)
    {
        moduleTypeInterfaces ??=
            includeBundledKernelModules
            ?
            ElmModuleTypeInterface.Standard
            :
            [];

        var diagnostics = new List<ElmCompilerDiagnostic>();

        var parsed =
            ReadSourceFiles(
                sources,
                includeBundledKernelModules,
                sourceParseCache,
                diagnostics,
                parsedSources,
                compilerModuleNamesByPath);

        var files = parsed.Select(source => source.File).ToList();

        var importExports =
            validateSourceImports ? Canonicalization.BuildImportExportsMap(files, moduleTypeInterfaces) : null;

        var duplicateScopes =
            parsed.GroupBy(
                source =>
                string.Join(".", Module.GetModuleName(source.File.ModuleDefinition.Value).Value))
            .Where(group => group.Count() > 1).Select(group => group.Key).ToHashSet(StringComparer.Ordinal);

        var candidates =
            parsed.SelectMany(
                source => source.File.Declarations.Select(
                    node =>
                    (source.Path,
                    Node: node,
                    Name: DeclQualifiedName.Create(
                        Module.GetModuleName(source.File.ModuleDefinition.Value).Value,
                        Canonicalization.GetDeclarationName(node.Value)))))
            .ToList();

        var duplicates =
            candidates.GroupBy(candidate => candidate.Name)
            .Where(group => group.Count() > 1).Select(group => group.Key).ToHashSet();

        foreach (var source in parsed.Where(source => applicationPaths.Contains(source.Path)))
        {
            var namespaceName = string.Join(".", Module.GetModuleName(source.File.ModuleDefinition.Value).Value);

            if (duplicateScopes.Contains(namespaceName))
            {
                diagnostics.Add(
                    new(
                        source.Path,
                        source.File.ModuleDefinition.Range,
                        "Duplicate module namespace '" + namespaceName + "'.",
                        "elm-name"));
            }

            foreach (var error in Canonicalization.ValidateImportsAndExposing(source.File, importExports))
            {
                diagnostics.Add(new(source.Path, error.Range, RenderCanonicalizationError(error), "elm-name"));
            }
        }

        foreach (var candidate in candidates.Where(
            candidate =>
            applicationPaths.Contains(candidate.Path) && duplicates.Contains(candidate.Name)))
        {
            diagnostics.Add(
                new(
                    candidate.Path,
                    candidate.Node.Range,
                    "Duplicate declaration '" + candidate.Name.FullName + "'.",
                    "elm-name",
                    candidate.Name));
        }

        var roots =
            candidates.Where(
                candidate =>
                applicationPaths.Contains(candidate.Path) &&
                !duplicates.Contains(candidate.Name) &&
                !duplicateScopes.Contains(string.Join(".", candidate.Name.Namespaces)))
            .Select(candidate => candidate.Name).Distinct().ToArray();

        var result =
            Canonicalization.CanonicalizeDeclarations(
                files,
                roots,
                implicitImports: null,
                cache: canonicalizationCache,
                canonicalizedDependencies: null,
                moduleTypeInterfaces: moduleTypeInterfaces,
                includeConcretePresentation: false,
                includeSourceReferences: false);

        if (result.IsErrOrNull() is { } failure)
        {
            throw new InvalidOperationException(
                "Application declaration enumeration produced invalid canonicalization roots: " + failure);
        }

        var canonicalized = result.Extract(error => throw new InvalidOperationException(error));
        var sourcePaths = SourcePathsByModule(parsed);
        var declarationsWithNamingErrors = DeclarationsWithNamingErrors(canonicalized);
        diagnostics.AddRange(DeclarationDiagnostics(parsed, canonicalized, sourcePaths));

        foreach (var root in roots.Where(declarationsWithNamingErrors.Contains))
        {
            if (canonicalized.Declarations[root].Errors.Count is not 0 ||
                FindNamingError(root, canonicalized, declarationsWithNamingErrors) is not { } cause)
            {
                continue;
            }

            var definition = candidates.Single(candidate => candidate.Name.Equals(root));

            var causePath = sourcePaths[string.Join(".", cause.Name.Namespaces)];

            diagnostics.Add(
                new(
                    definition.Path,
                    definition.Node.Range,
                    $"Cannot complete analysis of '{root.FullName}': required declaration '{cause.Name.FullName}' " +
                    $"at {causePath}:{cause.Error.Range.Start.Row}:{cause.Error.Range.Start.Column} has naming errors. " +
                    RenderCanonicalizationError(cause.Error),
                    "elm-dependency",
                    root)
                {
                    RelatedLocations =
                    [
                    new(
                        causePath,
                        cause.Error.Range,
                        $"Naming error in required declaration '{cause.Name.FullName}'.")
                    ]
                });
        }

        var declarations = AbstractDeclarations(canonicalized);

        diagnostics.AddRange(
            TypeDiagnostics(
                sourcePaths,
                canonicalized,
                declarationsWithNamingErrors,
                declarations,
                bundledModuleNames ?? (includeBundledKernelModules ? BundledModuleNames() : null),
                applicationPaths));

        return
            [
            .. diagnostics.Where(diagnostic => applicationPaths.Contains(diagnostic.FilePath))
            .Distinct().OrderBy(diagnostic => diagnostic.FilePath, StringComparer.Ordinal)
            .ThenBy(diagnostic => diagnostic.Range.Start.Row)
            .ThenBy(diagnostic => diagnostic.Range.Start.Column)
            ];
    }

    private static IReadOnlyList<ElmCompilerDiagnostic> TypeDiagnostics(
        IReadOnlyDictionary<string, string> sourcePaths,
        DeclarationCanonicalizationResult canonicalized,
        IReadOnlySet<DeclQualifiedName> declarationsWithNamingErrors,
        IReadOnlyDictionary<DeclQualifiedName, Abstract.Declaration> declarations,
        IReadOnlySet<string>? bundledModuleNames,
        IReadOnlySet<string>? applicationPaths = null)
    {
        var diagnostics = new List<ElmCompilerDiagnostic>();

        var aliases =
            declarations.Where(entry => entry.Value is Abstract.Declaration.AliasDeclaration)
            .Select(
                entry =>
                {
                    var alias = (Abstract.Declaration.AliasDeclaration)entry.Value;

                    return
                        KeyValuePair.Create(
                            entry.Key,
                            new TypeInference.TypeAliasDefinition(
                                alias.TypeAlias.Generics,
                                TypeInference.TypeAnnotationToInferredType(alias.TypeAlias.TypeAnnotation)));
                })
            .ToImmutableDictionary();

        // Bundled kernel and compiler modules redeclare the runtime String tag to inspect its representation.
        // These declarations are intrinsic strings, unlike user-defined types with the same name.
        if (bundledModuleNames is not null)
        {
            aliases =
                aliases.SetItems(
                    declarations.Where(
                        entry => entry.Key.DeclName is "String" &&
                            bundledModuleNames.Contains(string.Join(".", entry.Key.Namespaces)) &&
                            entry.Value is
                            Abstract.Declaration.ChoiceTypeDeclaration
                            {
                                TypeDeclaration.Generics.Count: 0,
                                TypeDeclaration.Constructors: [var constructor, ..]
                            } &&
                            constructor.Name is "String" &&
                            constructor.Arguments is [var payload] &&
                            TypeInference.TypeAnnotationToInferredType(payload) is TypeInference.InferredType.IntType)
                    .Select(
                        entry => KeyValuePair.Create(
                            entry.Key,
                            new TypeInference.TypeAliasDefinition([], TypeInference.InferredType.String()))));
        }

        var functionTypes =
            BuildFunctionTypes(declarations, canonicalized.TypeOnlyFunctionSignatures).ToDictionary(
                entry => entry.Key,
                entry => new FunctionTypeInfo(
                    TypeInference.ExpandTypeAliases(entry.Value.ReturnType, aliases, entry.Key.Namespaces),
                    [
                    .. entry.Value.ParameterTypes.Select(
                        parameter => TypeInference.ExpandTypeAliases(parameter, aliases, entry.Key.Namespaces))
                    ]));

        foreach (var (name, canonical) in canonicalized.Declarations)
        {
            if (declarationsWithNamingErrors.Contains(name) ||
                declarations[name] is
                not Abstract.Declaration.FunctionDeclaration { Function.Signature: not null } function)
            {
                continue;
            }

            var moduleName = string.Join(".", name.Namespaces);
            var path = sourcePaths[moduleName];

            if (applicationPaths is not null && !applicationPaths.Contains(path))
                continue;

            var parameters = function.Function.Declaration.Arguments;

            var parameterNames =
                parameters.Select((pattern, index) => (pattern, index))
                .Where(entry => entry.pattern is Abstract.Pattern.VarPattern)
                .ToDictionary(entry => ((Abstract.Pattern.VarPattern)entry.pattern).Name, entry => entry.index);

            var inferred =
                TypeInference.InferExpressionType(
                    function.Function.Declaration.Expression,
                    parameterNames,
                    ExtractParameterTypes(function.Function, null, functionTypes, moduleName)
                    .ToDictionary(
                        entry => entry.Key,
                        entry => TypeInference.ExpandTypeAliases(entry.Value, aliases, name.Namespaces)),
                    null,
                    moduleName,
                    functionTypes);

            if (TypeInference.TryUnify(
                functionTypes[name].ReturnType,
                TypeInference.ExpandTypeAliases(inferred, aliases, name.Namespaces)).IsErrOrNull() is { } typeError)
            {
                // Preserve the concrete range (including source parentheses) only for reported errors.
                var presented =
                    ConcreteProjection.Reify(function, canonicalized.Transformations[name], canonical.Value);

                if (presented.Value is not Declaration.FunctionDeclaration sourceFunction)
                    throw new InvalidOperationException("Type diagnostic is not for a function: " + name.FullName);

                diagnostics.Add(
                    new(
                        path,
                        sourceFunction.Function.Declaration.Value.Expression.Range,
                        typeError,
                        "elm-type",
                        name));
            }
        }

        return diagnostics;
    }

    private static readonly Lazy<HashSet<string>> s_bundledCompilerRuntimeStringModules =
        new(
            () => ElmInElm.BundledFiles.CompilerSourceContainerFilesDefault.Value.EnumerateFilesTransitive()
            .Where(source => source.path[^1].EndsWith(".elm", StringComparison.Ordinal))
            .Select(
                source => ElmSyntaxParser.ParseModuleText(Encoding.UTF8.GetString(source.fileContent.Span)).IsOkOrNull())
            .Where(
                file => file is not null &&
                    file.Declarations.Any(
                        declaration => declaration.Value is
                        Declaration.ChoiceTypeDeclaration
                        {
                            TypeDeclaration.Name.Value: "String"
                        }))
            .Select(file => string.Join(".", Module.GetModuleName(file!.ModuleDefinition.Value).Value))
            .ToHashSet(StringComparer.Ordinal));

    private static HashSet<string> BundledModuleNames() =>
        ElmInElm.BundledFiles.ElmKernelModulesDefault.Value.EnumerateFilesTransitive()
        .Where(source => source.path[^1].EndsWith(".elm", StringComparison.Ordinal))
        .Select(
            source => string.Join(".", source.path.Take(source.path.Count - 1).Append(source.path[^1][..^4])))
        .Concat(s_bundledCompilerRuntimeStringModules.Value)
        .ToHashSet(StringComparer.Ordinal);

    private static HashSet<string> BundledModuleNames(ElmResolvedBuild build) =>
        build.CompilerModuleOrigins
        .Where(
            entry =>
            entry.Value is ElmModuleOrigin.Substitution substitution &&
            substitution.ImplementationId == "pine-bundled:" + substitution.ReplacedPackage.Name ||
            s_bundledCompilerRuntimeStringModules.Value.Contains(entry.Value.ModuleName))
        .Select(entry => entry.Key).ToHashSet(StringComparer.Ordinal);

    private static HashSet<DeclQualifiedName> DeclarationsWithNamingErrors(
        DeclarationCanonicalizationResult canonicalized)
    {
        var affected =
            canonicalized.Declarations
            .Where(item => item.Value.Errors.Count > 0)
            .Select(item => item.Key)
            .ToHashSet();

        if (affected.Count == 0)
            return affected;

        var dependants = new Dictionary<DeclQualifiedName, List<DeclQualifiedName>>();

        foreach (var (name, dependencies) in canonicalized.Dependencies)
        {
            foreach (var dependency in dependencies)
            {
                if (!dependants.TryGetValue(dependency, out var users))
                    dependants.Add(dependency, users = []);

                users.Add(name);
            }
        }

        var pending = new Queue<DeclQualifiedName>(affected);

        while (pending.TryDequeue(out var name))
        {
            if (!dependants.TryGetValue(name, out var users))
                continue;

            foreach (var user in users)
            {
                if (affected.Add(user))
                    pending.Enqueue(user);
            }
        }

        return affected;
    }

    private static (DeclQualifiedName Name, CanonicalizationError Error)? FindNamingError(
        DeclQualifiedName root,
        DeclarationCanonicalizationResult canonicalized,
        IReadOnlySet<DeclQualifiedName> declarationsWithNamingErrors)
    {
        var pending = new Queue<DeclQualifiedName>();
        var visited = new HashSet<DeclQualifiedName> { root };
        pending.Enqueue(root);

        while (pending.TryDequeue(out var name))
        {
            if (canonicalized.Declarations[name].Errors.Count > 0)
                return (name, canonicalized.Declarations[name].Errors[0]);

            // Canonicalization sorts each dependency list, which breaks ties between equally near causes.
            foreach (var dependency in canonicalized.Dependencies[name])
            {
                if (declarationsWithNamingErrors.Contains(dependency) && visited.Add(dependency))
                    pending.Enqueue(dependency);
            }
        }

        return null;
    }

    private static Result<ParseError, File> ParseSource(
        string text,
        IDictionary<string, Result<ParseError, File>>? cache)
    {
        if (cache is not null && cache.TryGetValue(text, out var cached))
            return cached;

        var result = ElmSyntaxParser.ParseModuleText(text);

        cache?[text] = result;

        return result;
    }

    private static List<(string Path, File File)> ReadSourceFiles(
        FileTree sources,
        bool includeBundledKernelModules,
        IDictionary<string, Result<ParseError, File>>? cache,
        List<ElmCompilerDiagnostic> diagnostics,
        IReadOnlyDictionary<string, File>? parsedSources = null,
        IReadOnlyDictionary<string, string>? compilerModuleNamesByPath = null)
    {
        var combined =
            includeBundledKernelModules
            ?
            FileTree.MergeFiles(sources, ElmInElm.BundledFiles.ElmKernelModulesDefault.Value)
            :
            sources;

        var files = new List<(string Path, File File)>();

        foreach (var source in combined.EnumerateFilesTransitive()
            .Where(source => source.path[^1].EndsWith(".elm", StringComparison.OrdinalIgnoreCase)))
        {
            var path = string.Join("/", source.path);
            Result<ParseError, File> result;

            if (parsedSources is not null &&
                compilerModuleNamesByPath?.TryGetValue(path, out var compilerName) is true &&
                parsedSources.TryGetValue(compilerName, out var prepared))
            {
                result = prepared;
            }
            else
            {
                var text = Encoding.UTF8.GetString(source.fileContent.Span);

                result =
                    parsedSources is { Count: > 0 } &&
                    ElmSyntaxParser.ParseModuleHeader(text).IsOkOrNull() is { } header &&
                    parsedSources.TryGetValue(string.Join(".", header.ModuleName), out var supplied)
                    ?
                    supplied
                    :
                    ParseSource(text, cache);
            }

            if (result.IsErrOrNullable() is { } error)
            {
                diagnostics.Add(new(path, error.Region, ElmSyntaxErrorRenderer.RenderConcise(error), "elm-syntax"));
                continue;
            }

            var file = result.Extract(error => throw new InvalidOperationException(error.ToString()));

            foreach (var recoveredError in file.AdditionalParseErrors.Concat(
                file.IncompleteDeclarations.Select(node => node.Value.ParseError)))
            {
                diagnostics.Add(
                    new(
                        path,
                        recoveredError.Region,
                        ElmSyntaxErrorRenderer.RenderConcise(recoveredError),
                        "elm-syntax"));
            }

            files.Add((path, file));
        }

        return files;
    }

    private static Dictionary<string, string> SourcePathsByModule(IReadOnlyList<(string Path, File File)> sources) =>
        sources.GroupBy(
            source =>
            string.Join(".", Module.GetModuleName(source.File.ModuleDefinition.Value).Value))
        .ToDictionary(group => group.Key, group => group.First().Path, StringComparer.Ordinal);

    private static List<ElmCompilerDiagnostic> DeclarationDiagnostics(
        IReadOnlyList<(string Path, File File)> sources,
        DeclarationCanonicalizationResult canonicalized,
        IReadOnlyDictionary<string, string> paths)
    {
        var files = sources.Select(source => source.File).ToArray();
        var diagnostics = new List<ElmCompilerDiagnostic>();

        foreach (var (name, canonical) in canonicalized.Declarations)
        {
            if (canonical.Errors.Count is 0)
                continue;

            var path = paths[string.Join(".", name.Namespaces)];

            var chain =
                BuildSourceDependencyChain(
                    canonicalized.DependencyChains[name],
                    files,
                    paths,
                    canonicalized.References);

            foreach (var error in canonical.Errors)
            {
                var diagnostic =
                    CompleteCanonicalizationDiagnostic(
                        new(name.FullName, path, error, chain),
                        files,
                        paths);

                diagnostics.Add(
                    new(
                        path,
                        error.Range,
                        CompilationError.CanonicalizationErrors.RenderDiagnostic(
                            diagnostic,
                            includeDependencyChain: false),
                        "elm-name",
                        name)
                    {
                        RelatedLocations = DiagnosticRelatedLocations(diagnostic)
                    });
            }
        }

        return diagnostics;
    }

    private static IReadOnlyList<ElmCompilerDiagnosticRelatedLocation> DiagnosticRelatedLocations(
        CompilationError.CanonicalizationDiagnostic diagnostic)
    {
        var related = new List<ElmCompilerDiagnosticRelatedLocation>();

        for (var index = 0; index < diagnostic.DependencyChain.Count; index++)
        {
            var item = diagnostic.DependencyChain[index];

            if (item.FilePath is { } path && item.DeclarationRange is { } declarationRange)
                related.Add(new(path, declarationRange, "Declaration '" + item.DeclarationName + "'."));

            if (index > 0 && diagnostic.DependencyChain[index - 1].FilePath is { } referencePath)
            {
                if (item.ReferenceRange is { } referenceRange)
                {
                    related.Add(
                        new(
                            referencePath,
                            referenceRange,
                            $"'{item.ReferencedBy}' references '{item.ReferencedName ?? item.DeclarationName}'."));
                }

                if (item.Import?.Range is { } importRange)
                {
                    related.Add(
                        new(
                            referencePath,
                            importRange,
                            "Import providing the referenced declaration's scope."));
                }
            }
        }

        if (diagnostic.TargetSourcePath is { } targetPath && diagnostic.TargetSourceRange is { } targetRange)
            related.Add(new(targetPath, targetRange, "Supplied target source searched during name resolution."));

        if (diagnostic.ReferenceImport?.Range is { } failedImport)
            related.Add(new(diagnostic.FilePath, failedImport, "Import relevant to the unresolved reference."));

        return [.. related.Distinct()];
    }

    private static Dictionary<DeclQualifiedName, Abstract.Declaration> AbstractDeclarations(
        DeclarationCanonicalizationResult canonicalized) =>
        canonicalized.Transformations.ToDictionary(
            entry => entry.Key,
            entry =>
            {
                var namespaces = canonicalized.SlotNamespaces[entry.Key];
                return Canonicalization.RebindReferenceSlots(entry.Value.Syntax, slot => namespaces[slot]);
            });

    private static Dictionary<DeclQualifiedName, FunctionTypeInfo> BuildFunctionTypes(
        IReadOnlyDictionary<DeclQualifiedName, Abstract.Declaration> declarations,
        ImmutableDictionary<string, TypeInference.InferredType> typeOnlySignatures)
    {
        var types =
            new TypeInference.FunctionInferenceEnvironment(
                typeOnlySignatures,
                ImmutableDictionary<string, ElmModuleTypeInterface>.Empty).FunctionTypes.ToDictionary();

        foreach (var (name, declaration) in declarations)
        {
            if (declaration is Abstract.Declaration.FunctionDeclaration function)
            {
                types[name] =
                    new(
                        TypeInference.GetFunctionReturnType(function),
                        TypeInference.GetFunctionParameterTypes(function));
            }
        }

        return types;
    }

    private static TypeInference.InferredType? InferDeclarationType(
        DeclQualifiedName name,
        IReadOnlyDictionary<DeclQualifiedName, Abstract.Declaration> declarations,
        ImmutableDictionary<string, TypeInference.InferredType> typeOnlySignatures)
    {
        if (declarations[name] is not Abstract.Declaration.FunctionDeclaration function)
            return null;

        if (function.Function.Signature is { } signature)
            return TypeInference.TypeAnnotationToInferredType(signature.TypeAnnotation);

        var knownTypes = BuildFunctionTypes(declarations, typeOnlySignatures);

        var parameterNames =
            function.Function.Declaration.Arguments
            .Select((pattern, index) => (pattern, index))
            .Where(entry => entry.pattern is Abstract.Pattern.VarPattern)
            .ToDictionary(entry => ((Abstract.Pattern.VarPattern)entry.pattern).Name, entry => entry.index);

        var parameterTypes =
            ExtractParameterTypes(
                function.Function,
                null,
                knownTypes,
                string.Join(".", name.Namespaces));

        if (function.Function.Declaration.Arguments.Any(
            pattern =>
            pattern is not Abstract.Pattern.VarPattern parameter || !parameterTypes.ContainsKey(parameter.Name)))
        {
            return null;
        }

        var returnType =
            TypeInference.InferExpressionType(
                function.Function.Declaration.Expression,
                parameterNames,
                parameterTypes,
                null,
                string.Join(".", name.Namespaces),
                knownTypes);

        return
            returnType is TypeInference.InferredType.UnknownType
            ?
            null
            :
            TypeInference.BuildFunctionType(function.Function.Declaration.Arguments, parameterTypes, returnType);
    }
}

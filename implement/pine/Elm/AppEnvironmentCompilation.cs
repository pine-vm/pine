using ElmTime;
using ElmTime.ElmInteractive;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.Elm.Syntax;
using Pine.Core.Files;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Text;

namespace Pine.Elm;

/// <summary>Compiles named Elm exports to Pine for consumers that require a compiled environment.</summary>
internal static class AppEnvironmentCompilation
{
    public static Result<string, PineValue> Compile(
        AppCompilationUnits app,
        IReadOnlyList<DeclQualifiedName> rootDeclarations) =>
        (app.ResolvedBuild is { } build
        ?
        ElmCompiler.CompileResolvedEnvironment(build, rootDeclarations)
        :
        ElmCompiler.CompileInteractiveEnvironment(
            app.Packages.Aggregate(app.AppFiles, (tree, package) => FileTree.MergeFiles(tree, package.files)),
            rootDeclarations))
        .Map(result => result.compiledEnvValue);

    public static Result<string, PineValue> LoadOrCompileInteractiveEnvironment(
        FileTree appCodeTree,
        IReadOnlyList<IReadOnlyList<string>> rootFilePaths,
        bool skipLowering)
    {
        var sources =
            rootFilePaths.Count is 0
            ?
            appCodeTree
            :
            ElmAppDependencyResolution.FilterTreeForCompilationRoots(appCodeTree, rootFilePaths);

        if (BundledElmEnvironments.BundledElmEnvironmentFromFileTree(sources) is { } fromBundle)
            return fromBundle;

        if (!skipLowering && UsesCompilationInterface(sources))
        {
            var lowered = ElmInterpreterAppPreparation.LowerAppSourceTree(sources, rootFilePaths.FirstOrDefault());

            if (lowered.IsErrOrNull() is { } error)
                return error;

            sources =
                ElmTimeJsonAdapter.CleanUpFromLoweredForJavaScript(
                    lowered.Extract(err => throw new InvalidOperationException(err)));
        }

        // Export every declaration in the selected modules and their dependencies.
        return
            ElmSourceCompilation.CompileInteractiveEnvironmentFromFiles(
                sources,
                [.. sources.EnumerateFilesTransitive().Select(file => file.path)])
            .Map(result => result.compiledEnvValue);
    }

    private static bool UsesCompilationInterface(FileTree sources) =>
        sources.EnumerateFilesTransitive().Any(
            file =>
            file.path[^1].EndsWith(".elm", StringComparison.OrdinalIgnoreCase) &&
            ElmModule.ParseModuleName(Encoding.UTF8.GetString(file.fileContent.Span))
            .IsOkOrNull() is ["CompilationInterface", ..]);
}

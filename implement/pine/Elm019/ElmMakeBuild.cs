using ElmTime.Elm019;
using Pine.Core.Files;
using Pine.Core.Functional;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Text;
using System.Threading;

namespace Pine.Elm019;

/// <summary>Compiles a lowered entry point or a dependency requested by CompilationInterface.ElmMake.</summary>
internal static class ElmMakeBuild
{
    internal static Result<ElmMakeError, ReadOnlyMemory<byte>> Compile(
        IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>> files,
        IReadOnlyList<string> workingDirectoryRelative,
        IReadOnlyList<string> entryPoint,
        ElmMakeOutputType outputType,
        bool debug,
        bool optimize,
        bool useElm019,
        ElmMakeCompilationCache? compilationCache = null,
        CancellationToken cancellationToken = default)
    {
        cancellationToken.ThrowIfCancellationRequested();

        if (debug && optimize)
        {
            return
                new ElmMakeError.Internal(
                    new(ElmMakeInternalProblemKind.InvalidRequest, "Elm make cannot combine --debug and --optimize."));
        }

        if (useElm019)
        {
            var flag = debug ? "--debug" : optimize ? "--optimize" : "";

            var outputName = outputType is ElmMakeOutputType.JavaScript ? "elm-make-output.js" : "elm-make-output.html";

            // The binary wrapper identifies its output by comparing the old and new file lists.
            while (files.ContainsKey([.. workingDirectoryRelative, outputName]))
                outputName = "_" + outputName;

            var result =
                Elm019Binaries.ElmMake(
                    files,
                    workingDirectoryRelative,
                    entryPoint,
                    outputName,
                    flag);

            return
                result
                .MapError<ElmMakeError>(
                    message =>
                    new ElmMakeError.Internal(new(ElmMakeInternalProblemKind.ClassicCompiler, message)))
                .Map(output => ((FileTree.FileNode)output.ProducedFiles).Bytes);
        }

        return
            ElmMakeCompiler.CompileWithPackagesAsync(
                FileTree.FromSetOfFilesWithStringPath(files),
                entryPoint,
                outputType,
                debug ? ElmMakeFlavor.Debug : optimize ? ElmMakeFlavor.Optimize : ElmMakeFlavor.Development,
                cancellationToken: cancellationToken,
                compilationCache: compilationCache,
                workingDirectoryRelative: workingDirectoryRelative)
            .GetAwaiter().GetResult()
            .Map(text => (ReadOnlyMemory<byte>)Encoding.UTF8.GetBytes(text));
    }
}

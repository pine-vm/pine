using ElmTime.Platform.WebService;
using Pine.CLI;
using Pine.Core.DotNet;
using Pine.Core.Files;
using Pine.Core.Functional;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Text;
using System.Threading.Tasks;

namespace ElmTime.Gui;

public class MakeGuiCache
{
    public static readonly Lazy<Task<Result<string, string>>> MakeGuiHtmlTask =
        new(() => Task.Run(() => MakeGuiHtml()));

    internal static readonly Lazy<Task<Result<string, string>>> MakeGuiHtmlWithElm019Task =
        new(() => Task.Run(() => MakeGuiHtml(useElm019: true)));

    public static Result<string, string> MakeGuiHtml(bool useElm019 = false)
    {
        var makeResult =
            LoadGuiElmProgramCodeFiles()
            .AndThen(
                elmProgramCodeFiles =>
                MakeCommand.Make(
                    sourceFiles: elmProgramCodeFiles,
                    workingDirectoryRelative: null,
                    pathToFileWithElmEntryPoint: ["src", "Frontend", "Main.elm"],
                    outputFileName: "index.html",
                    elmMakeCommandAppendix: null,
                    useElm019: useElm019));

        if (makeResult.IsErrOrNull() is { } err)
        {
            return Result<string, string>.err(err);
        }

        if (makeResult.IsOkOrNull() is not { } makeOk)
        {
            throw new NotImplementedException(
                "MakeGuiHtml: Unexpected result type: " + makeResult.GetType());
        }

        var producedFiles = makeOk.ProducedFiles;

        if (producedFiles is not FileTree.FileNode blobNode)
        {
            throw new NotImplementedException(
                "MakeGuiHtml: Unexpected content in files produced by make: " + producedFiles.GetType());
        }

        return
            Result<string, string>.ok(Encoding.UTF8.GetString(blobNode.Bytes.Span));
    }

    public static Result<string, IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>>> LoadGuiElmProgramCodeFiles() =>
        DotNetAssembly.LoadDirectoryFilesFromManifestEmbeddedFileProviderAsDictionary(
            directoryPath: ["Gui", "elm"],
            assembly: typeof(StartupAdminInterface).Assembly);
}

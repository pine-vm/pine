using AwesomeAssertions;
using Pine.Core.Elm.ElmInElm;
using Pine.Core.Files;
using Xunit;

namespace Pine.Core.Tests.Elm.ElmInElm;

public class BundledFilesTests
{
    [Fact]
    public void Compiler_sources_preserve_embedded_relative_paths()
    {
        var files = BundledFiles.CompilerSourceContainerFilesDefault.Value;

        string[][] expectedPaths =
            [
                ["elm.json"],
                ["src", "LanguageService.elm"],
                ["src", "PineLanguageStrict.elm"],
                ["src", "CompileElmApp.elm"],
                ["elm-syntax", "src", "Elm", "Syntax", "Expression.elm"],
                ["pine-elm-syntax", "elm.json"],
                ["pine-elm-syntax", "src", "ElmSyntax", "Concrete", "Parser", "FromString.elm"]
            ];

        foreach (var path in expectedPaths)
        {
            var file = files.GetNodeAtPath(path).Should().BeOfType<FileTree.FileNode>().Which;

            file.Bytes.Length.Should().BeGreaterThan(0);
        }

        files.GetNodeAtPath(["elm-kernel-modules"]).Should().BeNull();
        files.GetNodeAtPath(["src", "ElmCompiler.elm"]).Should().BeNull();

        files.EnumerateFilesTransitive().Should().NotContain(
            file =>
            file.path[file.path.Count - 1].EndsWith("2024.elm") ||
            file.path[file.path.Count - 1].EndsWith("2024Tests.elm"));

        files.GetNodeAtPath(["src", "ElmInteractiveCoreModules.elm"]).Should().BeNull();
        files.GetNodeAtPath(["src", "ElmInteractiveKernelModules.elm"]).Should().BeNull();
    }

    [Fact]
    public void Kernel_sources_preserve_embedded_relative_paths()
    {
        var files = BundledFiles.ElmKernelModulesDefault.Value;

        string[][] expectedPaths =
            [
                ["Basics.elm"],
                ["Bytes", "Decode.elm"],
                ["Elm", "Kernel", "Parser.elm"]
            ];

        foreach (var path in expectedPaths)
        {
            var file = files.GetNodeAtPath(path).Should().BeOfType<FileTree.FileNode>().Which;

            file.Bytes.Length.Should().BeGreaterThan(0);
        }
    }
}

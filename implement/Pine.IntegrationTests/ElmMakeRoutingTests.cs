using AwesomeAssertions;
using ElmTime.Elm019;
using ElmTime.Gui;
using Pine.CLI;
using Pine.Core.Files;
using Pine.Core.Functional;
using Pine.Core.IO;
using Pine.Core.Testing;
using Pine.Elm019;
using System;
using System.IO;
using System.Text;
using System.Threading.Tasks;
using Xunit;

namespace Pine.IntegrationTests;

// The classic compiler cache is process-wide.
[CollectionDefinition(nameof(ElmMakeRoutingTests), DisableParallelization = true)]
public sealed class ElmMakeRoutingCollection
{
}

[Collection(nameof(ElmMakeRoutingTests))]
public class ElmMakeRoutingTests
{
    private static string ScenarioDirectory =>
        Path.Combine(
            TestResultSummary.FindTestDataDirectory("ElmMakeEcmascript"),
            "scenarios",
            "static-html-text-empty");

    private static FileTree Project(string main) =>
        FileTree.EmptyTree
        .SetNodeAtPathSorted(
            [
            "elm.json"
            ],
            FileTree.File(File.ReadAllBytes(Path.Combine(ScenarioDirectory, "input-app", "elm.json"))))
        .SetNodeAtPathSorted(["src", "Main.elm"], FileTree.File(Encoding.UTF8.GetBytes(main)));

    [Theory]
    [InlineData("html", "", "elm", "make")]
    [InlineData("debug.js", "--debug", "elm", "make")]
    [InlineData("optimize.js", "--optimize", "make")]
    public void Make_commands_match_the_reference_output(string suffix, string flag, params string[] command)
    {
        var temp = Directory.CreateTempSubdirectory();

        try
        {
            var output = Path.Combine(temp.FullName, "app." + suffix);
            var project = Path.Combine(ScenarioDirectory, "input-app");
            string[] flags = flag.Length == 0 ? [] : [flag];

            var exitCode =
                PineCliCommand.Invoke(
                    [.. command, "src/Main.elm", "--input-directory", project, "--output", output, .. flags]);

            exitCode.Should().Be(0);
            var expected = Path.Combine(ScenarioDirectory, "expect", "0-19-1", "src", "Main.elm." + suffix);
            File.ReadAllText(output).Should().Be(File.ReadAllText(expected).ReplaceLineEndings("\n"));
        }
        finally
        {
            temp.Delete(recursive: true);
        }
    }

    [Fact]
    public void Hidden_override_switches_both_nested_and_final_builds_without_reusing_Pine_results()
    {
        var temp = Directory.CreateTempSubdirectory();
        var originalCache = Elm019Binaries.ElmMakeResultCacheFileStoreDefault;

        try
        {
            var project = temp.CreateSubdirectory("app").FullName;
            var src = Directory.CreateDirectory(Path.Combine(project, "src")).FullName;
            var compilationInterface = Directory.CreateDirectory(Path.Combine(src, "CompilationInterface")).FullName;
            var output = Path.Combine(temp.FullName, "app.js");

            File.WriteAllText(
                Path.Combine(project, "elm.json"),
                """
                {
                    "type": "application",
                    "source-directories": ["src"],
                    "elm-version": "0.19.1",
                    "dependencies": {
                        "direct": { "elm/bytes": "1.0.8", "elm/core": "1.0.5", "elm/html": "1.0.0" },
                        "indirect": { "elm/json": "1.1.3", "elm/virtual-dom": "1.0.3" }
                    },
                    "test-dependencies": { "direct": {}, "indirect": {} }
                }
                """);

            File.WriteAllText(
                Path.Combine(src, "Main.elm"),
                """
                module Main exposing (main)
                import CompilationInterface.ElmMake as Assets
                import Html
                main = Html.text Assets.elm_make____src_Frontend_elm.optimize.javascript.utf8
                """);

            File.WriteAllText(
                Path.Combine(src, "Frontend.elm"),
                """
                module Frontend exposing (main)
                import Html
                main = Html.text "nested frontend"
                """);

            File.WriteAllText(
                Path.Combine(compilationInterface, "ElmMake.elm"),
                """
                module CompilationInterface.ElmMake exposing (..)
                elm_make____src_Frontend_elm : { optimize : { javascript : { utf8 : String } } }
                elm_make____src_Frontend_elm = { optimize = { javascript = { utf8 = "placeholder" } } }
                """);

            // Serve a recognizable result for every binary request without installing Elm.
            var reads = 0;

            Elm019Binaries.ElmMakeResultCacheFileStoreDefault =
                new FileStoreFromWriterAndReader(
                    new FileStoreFromConcurrentDictionary(),
                    new DelegatingFileStoreReader(
                        _ =>
                        {
                            ++reads;
                            return """{"Ok":[{"producedFileBase64":"Y2xhc3NpYw=="}]}"""u8.ToArray();
                        },
                        _ => []));

            string[] args = ["elm", "make", "src/Main.elm", "--input-directory", project, "--output", output];
            PineCliCommand.Invoke(args).Should().Be(0);
            File.ReadAllText(output).Should().Contain("nested frontend");
            reads.Should().Be(0);

            PineCliCommand.Invoke([.. args, "--use-elm019"]).Should().Be(0);
            File.ReadAllText(output).Should().Be("classic");
            reads.Should().Be(2);
        }
        finally
        {
            Elm019Binaries.ElmMakeResultCacheFileStoreDefault = originalCache;
            temp.Delete(recursive: true);
        }
    }

    [Fact]
    public void Make_returns_Pine_diagnostics_without_retrying_with_the_binary()
    {
        var files =
            Project(
                """
                module Main exposing (main)
                import Html
                main = Html.text unknownName
                """);

        var result =
            MakeCommand.Make(
                FileTreeExtensions.ToFlatDictionaryWithPathComparer(files),
                [],
                ["src", "Main.elm"],
                "app.js",
                null);

        result.IsErrOrNull().Should().Contain("src/Main.elm:3:").And.Contain("UnknownValue").And.Contain("unknownName");
    }

    [Fact]
    public void Make_rejects_conflicting_flags_before_compiling()
    {
        var result =
            MakeCommand.Make(
                FileTreeExtensions.ToFlatDictionaryWithPathComparer(FileTree.EmptyTree),
                [],
                ["src", "Main.elm"],
                "app.js",
                "--debug --optimize");

        result.IsErrOrNull().Should().Contain("cannot combine --debug and --optimize");
    }

    [Theory]
    [InlineData(null, "default view")]
    [InlineData("preview", "preview view")]
    public async Task Browser_build_embeds_the_selected_declaration(string? declarationName, string expectedText)
    {
        var files =
            Project(
                """
                module Main exposing (main, preview)
                import Html
                main = Html.text "default view"
                preview = Html.text "preview view"
                """);

        var document =
            await ElmAppCompilationToHtml.CompileHtmlDocumentAsync(files, ["src", "Main.elm"], declarationName);

        var html = Encoding.UTF8.GetString(document.Span);
        html.Should().Contain("dataset.elmAppReady").And.Contain("elmEntryPoint.init(");
        var encoded = html.Split("atob(\"")[1].Split('"')[0];
        var script = Encoding.UTF8.GetString(Convert.FromBase64String(encoded));
        script.Should().Contain(expectedText).And.Contain("_Platform_export(");
    }

    [Fact]
    public async Task Browser_build_reports_Pine_errors_before_starting_a_browser()
    {
        var files =
            Project(
                """
                module Main exposing (main)
                import Html
                main = Html.text missing
                """);

        Func<Task> build = () => ElmAppCompilationToHtml.CompileHtmlDocumentAsync(files, ["src", "Main.elm"]);
        var exception = await build.Should().ThrowAsync<ElmAppCompilationException>();
        exception.Which.StandardError.Should().Contain("UnknownValue").And.Contain("missing");
    }

    [Fact]
    public async Task Admin_interface_builds_interactive_html()
    {
        var result = await MakeGuiCache.MakeGuiHtmlTask.Value;
        result.Extract(error => throw new Exception(error)).Should().Contain("Elm.Frontend.Main.init");
    }
}

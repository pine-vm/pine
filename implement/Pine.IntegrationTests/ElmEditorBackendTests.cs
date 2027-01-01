using AwesomeAssertions;
using Pine.Core.Elm.Elm019;
using Pine.Core.Testing;
using System;
using System.Collections.Generic;
using System.IO;
using System.Text;
using System.Text.Json;
using Xunit;

namespace Pine.IntegrationTests;

public class ElmEditorBackendTests
{
    private static readonly Lazy<VolatileProcessCSharp> s_backend =
        new(
            () => new VolatileProcessCSharp(
                _ => throw new InvalidOperationException("The editor should not request an executable."),
                File.ReadAllText(
                    Path.Combine(
                        AppContext.BaseDirectory,
                        "../../../../example-apps/elm-editor/src/Backend/VolatileProcess.csx")),
                scriptGlobals: null));

    private static JsonElement Request(object request, string responseTag)
    {
        var result = s_backend.Value.ProcessRequest(JsonSerializer.Serialize(request));

        if (result.Exception is { } error)
            throw new InvalidOperationException("Editor request failed", error);

        return JsonSerializer.Deserialize<JsonElement>((string)result.ReturnValue!).GetProperty(responseTag)[0];
    }

    [Fact]
    public void Format_returns_formatted_source_or_syntax_errors()
    {
        JsonElement Format(string text) =>
            Request(new { FormatElmModuleTextRequest = new[] { text } }, "FormatElmModuleTextResponse");

        var formatted = Format("module Main exposing (..)\n\nx=1+2\n");
        formatted.GetProperty("processOutput").GetProperty("exitCode").GetInt32().Should().Be(0);
        formatted.GetProperty("formattedText").GetProperty("Just")[0].GetString().Should().Contain("1 + 2");

        var invalid = Format("module Main exposing (..)\n\nx =\n");
        invalid.GetProperty("formattedText").GetProperty("Nothing").GetArrayLength().Should().Be(0);
        invalid.GetProperty("processOutput").GetProperty("exitCode").GetInt32().Should().NotBe(0);
        invalid.GetProperty("processOutput").GetProperty("standardError").GetString().Should().NotBeNullOrEmpty();
    }

    private static string Scenario =>
        Path.Combine(
            TestResultSummary.FindTestDataDirectory("ElmMakeEcmascript"),
            "scenarios",
            "static-html-text-empty");

    private static JsonElement Make(
        string moduleText,
        bool javascript = true,
        bool debug = false,
        bool? optimize = null)
    {
        // The working directory is relative to the workspace. The entry point is relative to elm.json.
        var fields =
            new Dictionary<string, object>
            {
                ["files"] =
                new[]
                {
                    new
                    {
                        path = new[] { "app", "elm.json" },
                        contentBase64 =
                        Convert.ToBase64String(File.ReadAllBytes(Path.Combine(Scenario, "input-app", "elm.json")))
                    },
                    new
                    {
                        path = new[] { "app", "src", "Main.elm" },
                        contentBase64 = Convert.ToBase64String(Encoding.UTF8.GetBytes(moduleText))
                    }
                },
                ["workingDirectoryPath"] = new[] { "app" },
                ["entryPointFilePathFromWorkingDirectory"] = new[] { "src", "Main.elm" },
                ["makeOptionDebug"] = debug,
                ["outputType"] =
                new Dictionary<string, object>
                {
                    [javascript ? "ElmMakeOutputTypeJs" : "ElmMakeOutputTypeHtml"] = Array.Empty<object>()
                }
            };

        // Older editor clients omit the optimization flag.
        if (optimize.HasValue)
            fields.Add("makeOptionOptimize", optimize.Value);

        return Request(new { ElmMakeRequest = new[] { fields } }, "ElmMakeResponse");
    }

    [Theory]
    [InlineData(false, false, null, "html")]
    [InlineData(false, true, false, "debug.html")]
    [InlineData(false, false, true, "optimize.html")]
    [InlineData(true, true, false, "debug.js")]
    [InlineData(true, false, true, "optimize.js")]
    public void Compile_returns_reference_output(bool javascript, bool debug, bool? optimize, string suffix)
    {
        var source = File.ReadAllText(Path.Combine(Scenario, "input-app", "src", "Main.elm"));
        var result = Make(source, javascript, debug, optimize);

        foreach (var channel in new[] { "processOutput", "reportJsonProcessOutput" })
        {
            var output = result.GetProperty(channel);
            output.GetProperty("standardError").GetString().Should().BeEmpty();
            output.GetProperty("exitCode").GetInt32().Should().Be(0);
        }

        var bytes = result.GetProperty("outputFileContentBase64").GetProperty("Just")[0].GetBytesFromBase64();
        var expectedPath = Path.Combine(Scenario, "expect", "0-19-1", "src", "Main.elm." + suffix);
        Encoding.UTF8.GetString(bytes).Should().Be(File.ReadAllText(expectedPath).ReplaceLineEndings("\n"));
    }

    private static ElmMakeReport Failure(JsonElement result)
    {
        result.GetProperty("outputFileContentBase64").GetProperty("Nothing").GetArrayLength().Should().Be(0);

        foreach (var channel in new[] { "processOutput", "reportJsonProcessOutput" })
        {
            result.GetProperty(channel).GetProperty("exitCode").GetInt32().Should().NotBe(0);
            result.GetProperty(channel).GetProperty("standardError").GetString().Should().NotBeNullOrEmpty();
        }

        return
            ElmMakeReportConverter.Deserialize(
                result.GetProperty("reportJsonProcessOutput").GetProperty("standardError").GetString()!);
    }

    [Fact]
    public void Compile_resolves_an_import_alias_that_matches_the_owning_module()
    {
        // The editor uses base64-bytes, whose Decode module imports Bytes.Decode as Decode.
        var result =
            Make(
                """
                module Main exposing (main)
                import Html as Main
                text value = Main.text value
                main = Main.div [] [ text "test" ]
                """);

        result.GetProperty("processOutput").GetProperty("standardError").GetString().Should().BeEmpty();
        var bytes = result.GetProperty("outputFileContentBase64").GetProperty("Just")[0].GetBytesFromBase64();
        // Main.text calls the imported function, even in tail position.
        Encoding.UTF8.GetString(bytes).Should().Contain("$elm$html$Html$text").And.NotContain("continue text;");
    }

    [Fact]
    public void Compile_reports_a_missing_manifest_without_throwing()
    {
        var request =
            new
            {
                files = Array.Empty<object>(),
                entryPointFilePathFromWorkingDirectory = new[] { "Main.elm" },
                outputType = new { ElmMakeOutputTypeHtml = Array.Empty<object>() }
            };

        var result = Request(new { ElmMakeRequest = new[] { request } }, "ElmMakeResponse");
        Failure(result).Should().BeOfType<ElmMakeReport.ElmMakeReportError>();
        result.GetProperty("processOutput").GetProperty("standardError").GetString().Should().Contain("NoManifest");
    }

    [Fact]
    public void Compile_keeps_the_source_location_in_the_editor_report()
    {
        var result = Make("module Main exposing (main)\nimport Html\nmain = Html.text missing\n");
        var report = Failure(result).Should().BeOfType<ElmMakeReport.ElmMakeReportCompileErrors>().Subject;
        var error = report.Errors.Should().ContainSingle().Subject;
        error.Path.Should().Be("app/src/Main.elm");
        error.Name.Should().Be("Main");
        var problem = error.Problems.Should().ContainSingle().Subject;
        problem.Title.Should().Be("UnknownValue");
        problem.Region.Start.Line.Should().Be(3);
        problem.Region.Start.Column.Should().Be(18);
        result.GetProperty("processOutput").GetProperty("standardError").GetString().Should().Contain("missing");
    }

    [Fact]
    public void Optimize_rejects_debug_code_and_conflicting_flags()
    {
        const string Source =
            """
            module Main exposing (main)
            import Html
            main = Html.text (Debug.log "input" "message")
            """;

        var optimized = Make(Source, optimize: true);
        Failure(optimized);

        optimized.GetProperty("processOutput").GetProperty("standardError").GetString().Should().Contain(
            "DebugRemnants");

        var conflict = Make(Source, debug: true, optimize: true);
        Failure(conflict).Should().BeOfType<ElmMakeReport.ElmMakeReportError>();

        conflict.GetProperty("processOutput").GetProperty("standardError").GetString().Should().Contain(
            "--debug and --optimize");
    }
}

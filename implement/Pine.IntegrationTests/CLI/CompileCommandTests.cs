using AwesomeAssertions;
using Pine.CLI;
using System;
using System.Diagnostics;
using System.IO;
using System.Text.Json;
using System.Threading;
using System.Threading.Tasks;
using Xunit;

namespace Pine.IntegrationTests.CLI;

public class CompileCommandTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public async Task Compile_exit_status_and_report_match_whether_a_composition_was_built(bool assetExists)
    {
        var workingDirectory = Directory.CreateTempSubdirectory("pine-compile-");

        try
        {
            var source = workingDirectory.CreateSubdirectory("source");
            var src = source.CreateSubdirectory("src");
            var compilationInterface = src.CreateSubdirectory("CompilationInterface");
            File.WriteAllText(Path.Combine(source.FullName, "elm.json"), """{"source-directories":["src"]}""");
            File.WriteAllText(Path.Combine(src.FullName, "Main.elm"), "module Main exposing (main)\nmain = 1");

            File.WriteAllText(
                Path.Combine(compilationInterface.FullName, "SourceFiles.elm"),
                """
                module CompilationInterface.SourceFiles exposing (..)

                file____asset_bin : { base64 : String }
                file____asset_bin =
                    { base64 = "placeholder" }
                """);

            if (assetExists)
            {
                File.WriteAllBytes(Path.Combine(source.FullName, "asset.bin"), [0, 255]);
            }

            var start =
                new ProcessStartInfo("dotnet")
                {
                    ArgumentList = { typeof(CompileCommand).Assembly.Location, "compile", source.FullName },
                    WorkingDirectory = workingDirectory.FullName,
                    UseShellExecute = false
                };

            using var process = Process.Start(start) ?? throw new InvalidOperationException("Failed starting Pine.");
            using var timeout = CancellationTokenSource.CreateLinkedTokenSource(TestContext.Current.CancellationToken);
            timeout.CancelAfter(TimeSpan.FromMinutes(2));

            try
            {
                await process.WaitForExitAsync(timeout.Token);
            }
            finally
            {
                if (!process.HasExited)
                {
                    process.Kill(entireProcessTree: true);
                    await process.WaitForExitAsync();
                }
            }

            var reports = Path.Combine(workingDirectory.FullName, "pine-tool", "report");
            var reportPath = Directory.GetFiles(reports, "*_compile.json").Should().ContainSingle().Which;
            using var report = JsonDocument.Parse(File.ReadAllText(reportPath));
            var compositionId = report.RootElement.GetProperty("compiledCompositionId").GetString();

            process.ExitCode.Should().Be(assetExists ? 0 : 1, report.RootElement.GetRawText());

            if (assetExists)
            {
                compositionId.Should().NotBeNullOrEmpty();

                Directory.GetFiles(reports, "*.zip").Should().ContainSingle().Which.Should().Be(
                    Path.Combine(reports, compositionId + ".zip"));
            }
            else
            {
                compositionId.Should().BeNull();
                report.RootElement.GetProperty("compilationErrors").GetRawText().Should().Contain("asset_bin");
                Directory.GetFiles(reports, "*.zip").Should().BeEmpty();
            }
        }
        finally
        {
            workingDirectory.Delete(recursive: true);
        }
    }
}

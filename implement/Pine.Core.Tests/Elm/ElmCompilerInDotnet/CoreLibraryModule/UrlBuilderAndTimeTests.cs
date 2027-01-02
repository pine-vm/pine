using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.Files;
using System;
using System.Linq;
using System.Threading.Tasks;
using Xunit;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet.CoreLibraryModule;

public class UrlBuilderAndTimeTests
{
    [Fact]
    public async Task Bundled_url_builder_and_time_functions_execute_in_a_resolved_application()
    {
        var tree =
            FileTree.FromSetOfFilesWithStringPath(
                [
                    (new[] { "elm.json" },
                    (ReadOnlyMemory<byte>)
                    """
                    {
                        "type": "application",
                        "source-directories": ["src"],
                        "elm-version": "0.19.1",
                        "dependencies": {
                            "direct": {"elm/core": "1.0.5", "elm/url": "1.0.0", "elm/time": "1.0.0"},
                            "indirect": {}
                        },
                        "test-dependencies": {"direct": {}, "indirect": {}}
                    }
                    """u8.ToArray()),
                    (new[] { "src", "Main.elm" },
                    (ReadOnlyMemory<byte>)
                    """
                    module Main exposing (..)

                    import Time
                    import Url.Builder as Builder

                    url term =
                        Builder.custom (Builder.CrossOrigin "https://example.org")
                            [ "search" ] [ Builder.string "q" term, Builder.int "page" 2 ] (Just "results")

                    login segment =
                        Builder.absolute [ segment ] []

                    parts millis =
                        let
                            t = Time.millisToPosix millis
                        in
                        [ Time.toYear Time.utc t, Time.toDay Time.utc t
                        , Time.toHour Time.utc t, Time.toMinute Time.utc t
                        , Time.toSecond Time.utc t, Time.toMillis Time.utc t
                        ]

                    leapDay millis =
                        let
                            t = Time.millisToPosix millis
                        in
                        Time.toMonth Time.utc t == Time.Feb && Time.toWeekday Time.utc t == Time.Sat

                    localHour millis =
                        Time.toHour (Time.customZone -60 [ { start = 0, offset = 120 } ]) (Time.millisToPosix millis)
                    """u8.ToArray())
                ]);

        var build =
            await ElmResolvedBuildPreparation.PrepareAsync(
                tree,
                ["elm.json"],
                [["src", "Main.elm"]],
                ElmPackageSubstitutions.DefaultBuild.Value with { Offline = true });

        string[] names = ["url", "login", "parts", "leapDay", "localHour"];

        var compiled =
            ElmCompiler.CompileResolvedEnvironment(
                build,
                [.. names.Select(name => DeclQualifiedName.Create(["Main"], name))])
            .Extract(error => throw new InvalidOperationException(error));

        var environment =
            ElmInteractiveEnvironment.ParseInteractiveEnvironment(compiled.compiledEnvValue)
            .Extract(error => throw new InvalidOperationException(error));

        var functions =
            environment.Modules.Single(module => module.moduleName == "Main").moduleContent.FunctionDeclarations;

        var vm = ElmCompilerTestHelper.PineVMForProfiling(_ => { });

        ElmValue Apply(string name, ElmValue argument) =>
            CoreLibraryTestHelper.ApplyUnary(functions[name], argument, vm);

        Apply("url", ElmValue.StringInstance("a & b"))
            .Should().Be(ElmValue.StringInstance("https://example.org/search?q=a%20%26%20b&page=2#results"));

        Apply("login", ElmValue.StringInstance("login")).Should().Be(ElmValue.StringInstance("/login"));

        ElmValue Parts(params int[] fields) =>
            ElmValue.ListInstance([.. fields.Select(n => ElmValue.Integer(n))]);

        Apply("parts", ElmValue.Integer(-1)).Should().Be(Parts(1969, 31, 23, 59, 59, 999));
        Apply("parts", ElmValue.Integer(1_582_934_400_000)).Should().Be(Parts(2020, 29, 0, 0, 0, 0));
        Apply("leapDay", ElmValue.Integer(1_582_934_400_000)).Should().Be(ElmValue.TrueValue);
        Apply("localHour", ElmValue.Integer(59_999)).Should().Be(ElmValue.Integer(23));
        Apply("localHour", ElmValue.Integer(60_000)).Should().Be(ElmValue.Integer(2));
    }
}

using AwesomeAssertions;
using ElmTime;
using Pine.Core.Encodings;
using Pine.Core.Files;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Net;
using System.Text;
using System.Threading.Tasks;
using Xunit;

namespace Pine.IntegrationTests;

public class ElmAppCompilationInterfaceTests
{
    [Fact]
    public async Task Documented_compilation_interfaces_serve_nested_javascript_and_binary_assets()
    {
        var icon = new byte[] { 0, 255, 1, 128 };

        var sourceFiles =
            FileTreeExtensions.ToFlatDictionaryWithPathComparer(
                new (IReadOnlyList<string> path, string content)[]
                {
                    (["elm.json"],
                    """
                    {
                        "type": "application",
                        "source-directories": ["src"],
                        "elm-version": "0.19.1",
                        "dependencies": {
                            "direct": {
                                "danfishgold/base64-bytes": "1.1.0",
                                "elm/bytes": "1.0.8",
                                "elm/core": "1.0.5",
                                "elm/html": "1.0.0",
                                "elm/json": "1.1.3"
                            },
                            "indirect": { "elm/virtual-dom": "1.0.3" }
                        },
                        "test-dependencies": { "direct": {}, "indirect": {} }
                    }
                    """),
                    (["src", "Backend", "Main.elm"],
                    """
                    module Backend.Main exposing (State, webServiceMain)

                    import Base64
                    import Bytes.Encode
                    import CompilationInterface.ElmMake as Assets
                    import CompilationInterface.SourceFiles as Files
                    import Platform.WebService exposing (Command(..), WebServiceConfig)

                    type alias State = {}

                    webServiceMain : WebServiceConfig State
                    webServiceMain =
                        { init = ( {}, [] )
                        , subscriptions = \_ -> { httpRequest = respond, posixTimeIsPast = Nothing }
                        }

                    respond event state =
                        let
                            text = Bytes.Encode.string >> Bytes.Encode.encode >> Just
                            body =
                                if String.endsWith "/elm.js" event.request.uri then
                                    text Assets.elm_make____Frontend_elm.javascript.utf8
                                else if String.endsWith "/favicon.ico" event.request.uri then
                                    Base64.toBytes Files.file____static_favicon_ico.base64
                                else
                                    text "<script src=\"/elm.js\"></script>"
                        in
                        ( state
                        , [ RespondToHttpRequest
                                { httpRequestId = event.httpRequestId
                                , response = { statusCode = 200, body = body, headersToAdd = [] }
                                }
                          ]
                        )
                    """),
                    (["src", "Frontend.elm"],
                    """
                    module Frontend exposing (main)

                    import CompilationInterface.GenerateJsonConverters as Json
                    import CompilationInterface.SourceFiles as Files
                    import Html
                    import Json.Encode

                    main =
                        Html.text (Json.Encode.encode 0 (Json.jsonEncodeIcon { icon = Files.file____static_favicon_ico.base64 }))
                    """),
                    (["src", "CompilationInterface", "SourceFiles.elm"],
                    """
                    module CompilationInterface.SourceFiles exposing (..)

                    {-| Static assets.
                    -}

                    {-| The favicon payload. -}
                    file____static_favicon_ico :
                        { base64 : String }
                    file____static_favicon_ico = { base64 = "placeholder" } -- keep this comment
                    """),
                    (["src", "CompilationInterface", "ElmMake.elm"],
                    """
                    module CompilationInterface.ElmMake exposing (..)

                    {-| Browser output.
                    -}

                    elm_make____Frontend_elm :
                        { javascript : { utf8 : String } }
                    elm_make____Frontend_elm =
                        { javascript = { utf8 = "placeholder" } }
                    """),
                    (["src", "CompilationInterface", "GenerateJsonConverters.elm"],
                    """
                    module CompilationInterface.GenerateJsonConverters exposing (jsonEncodeIcon)

                    import Json.Encode

                    jsonEncodeIcon : { icon : String } -> Json.Encode.Value
                    jsonEncodeIcon =
                        always Json.Encode.null
                    """),
                }
                .Select(file => (file.path, (ReadOnlyMemory<byte>)Encoding.UTF8.GetBytes(file.content))))
            .Add(["static", "favicon.ico"], icon)
            .Add(
                ["src", "Platform", "WebService.elm"],
                TestSetup.GetElmAppFromSubdirectoryName("counter-webapp")[["src", "Platform", "WebService.elm"]]);

        var lowered =
            ElmAppCompilation.AsCompletelyLoweredElmApp(
                sourceFiles,
                workingDirectoryRelative: [],
                ElmAppInterfaceConfig.Default)
            .Extract(
                errors =>
                throw new InvalidOperationException(ElmAppCompilation.CompileCompilationErrorsDisplayText(errors)));

        var sourceInterface =
            Encoding.UTF8.GetString(
                lowered.Result.CompiledFiles
                .Single(file => file.Key.SequenceEqual(["src", "CompilationInterface", "SourceFiles.elm"]))
                .Value.Span);

        sourceInterface.Should()
            .Contain(
            "{-| Static assets.\n-}\nimport CompilerGenerated.EncodeBytes as EncodeBytes\nimport CompilationInterface.SourceFiles.Generated_SourceFiles")
            .And.Contain(
            "{-| The favicon payload. -}\nfile____static_favicon_ico :\n    { base64 : String }\nfile____static_favicon_ico = { base64 =")
            .And.Contain("} -- keep this comment");

        var webAppSource = FileTreeEncoding.Encode(FileTree.FromSetOfFilesWithStringPath(sourceFiles));

        using var testSetup = WebHostAdminInterfaceTestSetup.Setup(deployAppAndInitElmState: webAppSource);
        using var server = testSetup.StartWebHost();
        using var client = testSetup.BuildPublicAppHttpClient();

        var cancellationToken = TestContext.Current.CancellationToken;

        (await client.GetStringAsync("/", cancellationToken)).Should().Be("<script src=\"/elm.js\"></script>");

        (await client.GetStringAsync("/elm.js", cancellationToken)).Should()
            .MatchRegex("""['"]icon['"]""")
            .And.Contain(Convert.ToBase64String(icon));

        (await client.GetByteArrayAsync("/favicon.ico", cancellationToken)).Should().Equal(icon);
    }

    [Fact]
    public void Compilation_interface_with_file_paths_from_multiple_source_directories()
    {
        var defaultAppSourceFiles =
            TestSetup.GetElmAppFromSubdirectoryName("compilation-interface-multiple-source-dir");

        var demoFiles =
            new[]
            {
                new
                {
                    path= ImmutableList.Create("demo-file.mp3"),
                    content=
                    (ReadOnlyMemory<byte>)Enumerable.Range(0, 10_000)
                    .SelectMany(elem => BitConverter.GetBytes((ushort)elem))
                    .Concat(System.Text.Encoding.UTF8.GetBytes("Default static file content from String\nAnother line"))
                    .Concat(Enumerable.Range(0, 100_000).SelectMany(elem => BitConverter.GetBytes((ushort)elem)))
                    .ToImmutableList()
                    .ToArray()
                },
                new
                {
                    path= ImmutableList.Create("alpha", "beta", "demo-file-gamma.text"),
                    content= (ReadOnlyMemory<byte>)System.Text.Encoding.UTF8.GetBytes("Some file content")
                }
            };

        var webAppSourceFiles =
            demoFiles
            .Aggregate(
                seed: defaultAppSourceFiles,
                (prev, demoFile) =>
                {
                    var demoSourceFilePath = ImmutableList.Create("static-content").AddRange(demoFile.path);

                    return prev.SetItem(demoSourceFilePath, demoFile.content);
                });

        var webAppSource =
            FileTreeEncoding.Encode(FileTree.FromSetOfFilesWithStringPath(webAppSourceFiles));

        using var testSetup = WebHostAdminInterfaceTestSetup.Setup(deployAppAndInitElmState: webAppSource);
        using var server = testSetup.StartWebHost();
        using var publicAppClient = testSetup.BuildPublicAppHttpClient();

        foreach (var demoFile in demoFiles)
        {
            var httpResponse = publicAppClient.GetAsync(string.Join("/", demoFile.path)).Result;

            httpResponse.StatusCode.Should().Be(HttpStatusCode.OK);

            var responseContent =
                httpResponse.Content.ReadAsByteArrayAsync().Result;

            var inspectResponseContent = System.Text.Encoding.UTF8.GetString(responseContent);

            responseContent.Should().Equal(demoFile.content.ToArray());
        }

        {
            var httpResponse = publicAppClient.GetAsync("readme-md").Result;

            httpResponse.StatusCode.Should().Be(HttpStatusCode.OK);

            var responseContent = httpResponse.Content.ReadAsStringAsync().Result;

            responseContent.Should().Be(
                "A text file we will integrate using UTF8 encoding ⚓\nNewline and special chars:\"'");
        }

        {
            var httpResponse = publicAppClient.GetAsync("alpha-file-via-other-interface-module").Result;

            httpResponse.StatusCode.Should().Be(HttpStatusCode.OK);

            var responseContent = httpResponse.Content.ReadAsStringAsync().Result;

            responseContent.Should().Be("Text file content");
        }

        {
            var httpResponse = publicAppClient.GetAsync("file-via-other-source-dir-beta").Result;

            httpResponse.StatusCode.Should().Be(HttpStatusCode.OK);

            var responseContent = httpResponse.Content.ReadAsStringAsync().Result;

            responseContent.Should().Be("Another text file content");
        }
    }
}

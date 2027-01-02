using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm;
using Pine.Core.Encodings;
using Pine.Core.Files;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using Pine.Elm.Platform;
using Pine.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Net;
using System.Text.Json;
using System.Threading.Tasks;
using Xunit;

namespace Pine.IntegrationTests;

public class ExampleAppsTests
{
    public static PineValue ExampleAppValueFromExampleName(string exampleName) =>
        TestSetup.AppConfigComponentFromFiles(ExampleAppFilesFromExampleName(exampleName));

    internal static IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>>
        ExampleAppFilesFromExampleName(string exampleName) =>
        TestSetup.GetElmAppFromDirectoryPath([".", "..", "..", "..", "..", "example-apps", exampleName]);

    [Fact(Skip = "Skip temporary while performance optimizations are WIP")]
    public async Task Example_app_minimal_backend_hello_world()
    {
        var webAppSource =
            ExampleAppValueFromExampleName("minimal-backend-hello-world");

        using var testSetup = WebHostAdminInterfaceTestSetup.Setup(deployAppAndInitElmState: webAppSource);
        using var server = testSetup.StartWebHost();
        using var publicAppClient = testSetup.BuildPublicAppHttpClient();

        var httpResponse =
            await publicAppClient.GetAsync("");

        var responseContentAsString =
            await httpResponse.Content.ReadAsStringAsync();

        httpResponse.StatusCode.Should().Be(
            HttpStatusCode.OK,
            "Response status code should be OK.\nresponseContentAsString:\n" + responseContentAsString);

        responseContentAsString.Should().Be(
            "Hello, World!",
            "response content as string");
    }

    [Fact(Skip = "Skip temporary while performance optimizations are WIP")]
    public void Example_app_minimal_webservice_hello_world_sandbox()
    {
        var webAppSource =
            ExampleAppValueFromExampleName("minimal-backend-hello-world");

        var webAppSourceTree =
            FileTreeEncoding.Parse(webAppSource)
            .Extract(err => throw new Exception("Failed parsing app source files as tree: " + err));

        var webServiceConfig =
            WebServiceInterface.ConfigFromSourceFilesAndEntryFileName(
                webAppSourceTree,
                ["src", "Backend", "Main.elm"]);

        var webServiceApp =
            new MutatingWebServiceApp(webServiceConfig);

        var eventResponse =
            webServiceApp.EventHttpRequest(
                new WebServiceInterface.HttpRequestEventStruct(
                    HttpRequestId: "1",
                    PosixTimeMilli: 0,
                    RequestContext:
                    new WebServiceInterface.HttpRequestContext(
                        ClientAddress: null),
                    Request:
                    new WebServiceInterface.HttpRequestProperties(
                        Method: "GET",
                        Uri: "/",
                        Body: null,
                        Headers: [])));

        var responseCommand = eventResponse.ResponseCommands.Single();

        if (responseCommand.cmdParsed is not WebServiceInterface.Command.RespondToHttpRequest httpResponseCommand)
        {
            throw new Exception("Expected a HTTP response command.");
        }

        var responseBody =
            httpResponseCommand.Respond.Response.Body;

        if (responseBody is null)
        {
            throw new Exception("Expected a response body.");
        }

        var responseContentAsString =
            System.Text.Encoding.UTF8.GetString(responseBody.Value.Span);

        httpResponseCommand.Respond.Response.StatusCode.Should().Be(
            200,
            "Response status code should be OK.\nresponseContentAsString:\n" + responseContentAsString);

        responseContentAsString.Should().Be(
            "Hello, World!",
            "response content as string");
    }

    [Fact(Skip = "Skip temporary while performance optimizations are WIP")]
    public async Task Example_app_Elm_editor_webservice_sandbox()
    {
        var elmModuleTextBeforeFormatting =
            """"
            module Common exposing (..)

            a =
                let
                    b =
                        1
                    c =
                        2
                in
                b   +      c
            """";

        var expectedElmModuleTextAfterFormatting =
            """"
            module Common exposing (..)


            a =
                let
                    b =
                        1

                    c =
                        2
                in
                b + c
            """";

        var webAppSource =
            ExampleAppValueFromExampleName("elm-editor");

        var webAppSourceTree =
            FileTreeEncoding.Parse(webAppSource)
            .Extract(err => throw new Exception("Failed parsing app source files as tree: " + err));

        var webServiceConfig =
            WebServiceInterface.ConfigFromSourceFilesAndEntryFileName(
                webAppSourceTree,
                ["src", "Backend", "Main.elm"]);

        var webServiceApp =
            new MutatingWebServiceApp(webServiceConfig);

        await using var commandHost =
            new WebServiceCommandHost([webAppSource]);

        // Send a request for warmup.

        var formatRequestEventResponse =
            webServiceApp.EventHttpRequest(
                new WebServiceInterface.HttpRequestEventStruct(
                    HttpRequestId: "1",
                    PosixTimeMilli: 0,
                    RequestContext:
                    new WebServiceInterface.HttpRequestContext(
                        ClientAddress: null),
                    Request:
                    new WebServiceInterface.HttpRequestProperties(
                        Method: "POST",
                        Uri: "http://demohost/api",
                        Body: null,
                        Headers: [])));

        for (var i = 0; i < 10; i++)
        {
            await Task.Delay(TimeSpan.FromSeconds(1));

            await commandHost.ExchangeAsync(webServiceApp);
        }

        var formatHttpRequestId = "123";

        var formatRequest =
            new ElmEditorApi.ElmEditorApiRequestStructure(
                FormatElmModuleTextRequest: [elmModuleTextBeforeFormatting]);

        webServiceApp.EventHttpRequest(
            new WebServiceInterface.HttpRequestEventStruct(
                HttpRequestId: formatHttpRequestId,
                PosixTimeMilli: 0,
                RequestContext:
                new WebServiceInterface.HttpRequestContext(
                    ClientAddress: null),
                Request:
                new WebServiceInterface.HttpRequestProperties(
                    Method: "POST",
                    Uri: "http://demohost/api",
                    Body:
                    System.Text.Encoding.UTF8.GetBytes(
                        System.Text.Json.JsonSerializer.Serialize(formatRequest)),
                    Headers: [])));

        for (var i = 0; i < 10; i++)
        {
            await Task.Delay(TimeSpan.FromSeconds(1));

            await commandHost.ExchangeAsync(webServiceApp);
        }

        var httpResponses = webServiceApp.CopyHttpResponses();

        var formatResponseCommand =
            httpResponses
            .FirstOrDefault(cmd => cmd.Respond.HttpRequestId == formatHttpRequestId);

        if (formatResponseCommand is null)
        {
            throw new Exception(
                "Did not find expected response to format request among " +
                httpResponses.Count + " HTTP response commands.");
        }

        var formatHttpResponseBody =
            formatResponseCommand.Respond.Response.Body;

        if (formatHttpResponseBody is null)
        {
            throw new Exception("Expected a response body.");
        }

        var formatResponseContentAsString =
            System.Text.Encoding.UTF8.GetString(formatHttpResponseBody.Value.Span);

        formatResponseCommand.Respond.Response.StatusCode.Should().Be(
            200,
            "Response status code should be OK.\nresponseContentAsString:\n" + formatResponseContentAsString);

        var formatResponseStructure =
            System.Text.Json.JsonSerializer.Deserialize
            <ElmEditorApi.ElmEditorApiResponseStructure>(
                formatResponseContentAsString)!;

        formatResponseStructure.ErrorResponse.Should().BeNull(
            "formatResponseStructure.ErrorResponse should be null.\n" + formatResponseStructure.ErrorResponse);

        var formattedText =
            (formatResponseStructure.FormatElmModuleTextResponse?.FirstOrDefault()?.formattedText)
            .Should().BeOfType<Maybe<string>.Just>().Which.Value;

        NormalizeStringTestingElmFormat(formattedText).Should().Be(
            NormalizeStringTestingElmFormat(expectedElmModuleTextAfterFormatting));
    }

    private static string NormalizeStringTestingElmFormat(string originalString) =>
        originalString.Trim().Replace("\n\r", "\n").Replace("\r\n", "\n");


    [Fact]
    public void Compiled_web_service_exports_keep_json_host_names_after_package_isolation()
    {
        var source =
            FileTree.FromSetOfFilesWithStringPath(TestSetup.CounterElmWebApp);

        var compiled =
            WebServiceInterface.CompiledModulesFromSourceFilesAndEntryFileName(
                source,
                ["src", "Backend", "Main.elm"]);

        var exports =
            ElmInteractiveEnvironment.ParseInteractiveEnvironment(compiled)
            .Extract(error => throw new Exception(error));

        var decode = exports.Modules.Should().ContainSingle(module => module.moduleName == "Json.Decode").Which;

        decode.moduleContent.FunctionDeclarations.Keys.Should().BeEquivalentTo(
            ["value", "decodeValue", "decodeString"]);

        var encode = exports.Modules.Should().ContainSingle(module => module.moduleName == "Json.Encode").Which;
        encode.moduleContent.FunctionDeclarations.Keys.Should().Equal("encode");

        exports.Modules.Should().NotContain(
            module => module.moduleName.StartsWith("PinePackage.", StringComparison.Ordinal));

        WebServiceInterface.ConfigFromCompiledModules(compiled, "Backend.Main", "webServiceMain")
            .IsOkOrNull().Should().NotBeNull();
    }

    [Fact]
    public void Counter_webapp_Json_adapter()
    {
        var webAppSourceTree =
            FileTree.FromSetOfFilesWithStringPath(
                TestSetup.CounterElmWebApp);

        var loweringResult =
            ElmTime.ElmAppCompilation.AsCompletelyLoweredElmApp(
                FileTreeExtensions.ToFlatDictionaryWithPathComparer(webAppSourceTree),
                workingDirectoryRelative: [],
                ElmTime.ElmAppInterfaceConfig.Default);

        if (loweringResult.IsErrOrNull() is { } loweringErr)
        {
            throw new Exception("Failed lowering: " + loweringErr);
        }

        if (loweringResult.IsOkOrNull() is not { } loweringOk)
        {
            throw new Exception("Unexpected result type: " + loweringResult);
        }

        var loweredTree =
            FileTree.FromSetOfFilesWithStringPath(loweringOk.Result.CompiledFiles);

        var loweredTreeValue =
            FileTreeEncoding.Encode(loweredTree);

        var webServiceConfig =
            WebServiceInterface.ConfigFromSourceFilesAndEntryFileName(
                loweredTree,
                ["src", "Backend", "Main.elm"]);

        var pineVMCache = new Core.Runtime.IntermediateVM.InvocationCache();

        var pineVM = SetupVM.Create(pineVMCache);

        // The state endpoint already has a parsed document. Check the direct conversion
        // against the app's Json.Decode.value, including raw numeric text and repeated keys.
        foreach (var json in new[]
        {
            """{"z":0,"10":10,"2":2,"z":false,"array":[null,true,{},[]]}""",
            """[-0,9223372036854775808,-99999999999999999999999,1.2500,-0.0,2e-3,1E+10]""",
            """{"a\u03bb":"line\n\t\"\\\uD834\uDD1E","":""}"""
        })
        {
            using var document = JsonDocument.Parse(json);

            var viaString =
                webServiceConfig.JsonAdapter.DecodeElmJsonValueFromString(
                    JsonSerializer.Serialize(document.RootElement),
                    pineVM)
                .Extract(err => throw new Exception(err));

            Pine.Elm.ElmValueJsonValueEncoding.EncodeJsonElement(document.RootElement)
                .Should().Be(viaString);
        }

        var initStateToJsonValue =
            webServiceConfig.JsonAdapter.EncodeAppStateAsJsonValue(
                webServiceConfig.Init.State,
                pineVM)
            .Extract(err => throw new Exception("Failed encoding app state as JSON: " + err));

        var initStateFromJsonValueElm =
            ElmValueEncoding.PineValueAsElmValue(initStateToJsonValue, null, null)
            .Extract(err => throw new Exception("Failed encoding app state as Elm value: " + err));

        var initStateJsonValueExpr =
            ElmValue.RenderAsElmExpression(initStateFromJsonValueElm);

        initStateJsonValueExpr.expressionString.Should().Be(
            "IntValue 0");

        {
            var decodedAppState =
                webServiceConfig.JsonAdapter.DecodeAppStateFromJsonValue(
                    initStateToJsonValue,
                    pineVM)
                .Extract(err => throw new Exception("Failed decoding app state from JSON: " + err));

            var decodedAppStateElmValue =
                ElmValueEncoding.PineValueAsElmValue(decodedAppState, null, null)
                .Extract(err => throw new Exception("Failed encoding app state as Elm value: " + err));

            ElmValue.RenderAsElmExpression(decodedAppStateElmValue).expressionString.Should().Be(
                "0");
        }

        {
            var decodedAppState =
                webServiceConfig.JsonAdapter.DecodeAppStateFromJsonString(
                    ElmValueEncoding.StringAsPineValue("123"),
                    pineVM)
                .Extract(err => throw new Exception("Failed decoding app state from JSON: " + err));

            var decodedAppStateElmValue =
                ElmValueEncoding.PineValueAsElmValue(decodedAppState, null, null)
                .Extract(err => throw new Exception("Failed encoding app state as Elm value: " + err));

            ElmValue.RenderAsElmExpression(decodedAppStateElmValue).expressionString.Should().Be(
                "123");
        }

        {
            /*
             * Migration function in this example app is the identity function.
             * */

            webServiceConfig.JsonAdapter.JsonDecodeMigratePreviousState.Should().NotBeNull(
                nameof(webServiceConfig.JsonAdapter.JsonDecodeMigratePreviousState) + " should not be null.");

            var decodedAppState =
                webServiceConfig.JsonAdapter.DecodePreviousAppStateFromJsonValue(
                    initStateToJsonValue,
                    pineVM)
                .Extract(err => throw new Exception("Failed decoding previous app state from JSON: " + err));

            var decodedAppStateElmValue =
                ElmValueEncoding.PineValueAsElmValue(decodedAppState, null, null)
                .Extract(err => throw new Exception("Failed encoding app state as Elm value: " + err));

            ElmValue.RenderAsElmExpression(decodedAppStateElmValue).expressionString.Should().Be(
                "0");

            webServiceConfig.JsonAdapter.Migrate.Should().NotBeNull(
                nameof(webServiceConfig.JsonAdapter.Migrate) + " should not be null.");
        }
    }


    [Fact(Skip = "Skip temporary while performance optimizations are WIP")]
    public void Example_app_demo_backend_state()
    {
        var webAppSource =
            ExampleAppValueFromExampleName("demo-backend-state");

        using var testSetup = WebHostAdminInterfaceTestSetup.Setup(deployAppAndInitElmState: webAppSource);
        using var server = testSetup.StartWebHost();
        using var publicAppClient = testSetup.BuildPublicAppHttpClient();
    }
}

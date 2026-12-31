using AwesomeAssertions;
using Pine.Core.Elm;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using Pine.Elm.Platform;
using System;
using System.Linq;
using System.Net.Http;
using System.Net.Sockets;
using System.Threading.Tasks;
using Xunit;

namespace Pine.IntegrationTests;

public class ElmWebServiceUsingVolatileProcessNativeTest
{
    public static PineValue ElmWebServiceVolatileProcessNative =>
        TestSetup.AppConfigComponentFromFiles(TestSetup.VolatileProcessNativeWebApp);

    [Fact]
    public void Volatile_process_native_stdin_success_encodes_unit()
    {
        var encoded =
            WebServiceInterface.EncodeWriteToVolatileProcessNativeStdInResult(
                Result<WebServiceInterface.RequestToVolatileProcessError, object>.ok(new object()));

        encoded.Should().Be(
            ElmValueEncoding.TagAsPineValue("Ok", [PineValue.EmptyList]));
    }

    [Fact]
    public async Task Volatile_process_native_echo_json()
    {
        using var testSetup =
            WebHostAdminInterfaceTestSetup.Setup(
                deployAppAndInitElmState: ElmWebServiceVolatileProcessNative);

        using (var server = testSetup.StartWebHost())
        {
            using var client = testSetup.BuildPublicAppHttpClient();

            using var httpResponse =
                await client.PostAsync(
                    "/",
                    new StringContent("[ 1,  3, 4 ]\n"));

            var httpResponseContent = await httpResponse.Content.ReadAsStringAsync();

            httpResponseContent.Trim().Should().Be(
                "[1,3,4]",
                "Response content should match the expected JSON format.");
        }

        // Disposing the admin host without calling StopAsync must also stop the public
        // host that owns the native process.
        var publicUrl = new Uri(testSetup.PublicWebHostUrl);
        using var connection = new TcpClient();
        Func<Task> connect = () => connection.ConnectAsync(publicUrl.Host, publicUrl.Port);

        await connect.Should().ThrowAsync<SocketException>();
    }

    [Fact]
    public async Task Volatile_process_native_echo_json_sandbox()
    {
        var webAppSource =
            ElmWebServiceVolatileProcessNative;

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

        var formatHttpRequestId = "123";

        static long posixTimeMilli() =>
            DateTimeOffset.UtcNow.ToUnixTimeMilliseconds();

        webServiceApp.EventHttpRequest(
            new WebServiceInterface.HttpRequestEventStruct(
                HttpRequestId: formatHttpRequestId,
                PosixTimeMilli: posixTimeMilli(),
                RequestContext:
                new WebServiceInterface.HttpRequestContext(
                    ClientAddress: null),
                Request:
                new WebServiceInterface.HttpRequestProperties(
                    Method: "POST",
                    Uri: "http://demohost/api",
                    Body:
                    System.Text.Encoding.UTF8.GetBytes("[ 1,  3, 4 ]\n"),
                    Headers: [])));

        for (var i = 0; i < 15; i++)
        {
            await Task.Delay(TimeSpan.FromSeconds(1));

            webServiceApp.UpdateForPosixTime(posixTimeMilli());

            await commandHost.ExchangeAsync(webServiceApp);
        }

        var httpResponses = webServiceApp.CopyHttpResponses();

        var formatResponseCommand =
            httpResponses
            .FirstOrDefault(cmd => cmd.Respond.HttpRequestId == formatHttpRequestId);

        var appStateElm =
            ElmValueEncoding.PineValueAsElmValue(
                webServiceApp.AppState,
                null,
                null);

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

        Core.Elm.Syntax.ElmModule.ModuleLines(formatResponseContentAsString)
            .First().Should().Be("[1,3,4]", "Response content should match the expected JSON format.");
    }
}

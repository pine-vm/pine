using AwesomeAssertions;
using ElmTime.Platform.WebService;
using ElmTime.Platform.WebService.ProcessStoreSupportingMigrations;
using Pine.CLI;
using Pine.Core.Files;
using Pine.Core.IO;
using System;
using System.CommandLine;
using System.Linq;
using System.Net;
using System.Net.Http;
using System.Threading;
using System.Threading.Tasks;
using Xunit;

namespace Pine.IntegrationTests;

[Collection(nameof(WebServiceTests))]
public class DeploymentTimeoutTests
{
    [Theory]
    [InlineData("0")]
    [InlineData("-1")]
    [InlineData("0.0001")]
    [InlineData("2147483648ms")]
    [InlineData("NaN")]
    [InlineData("infinity")]
    [InlineData("1fortnight")]
    public void Deploy_rejects_invalid_timeout(string value)
    {
        DeployCommand.Create().Parse(["source", "site", "--timeout", value]).Errors.Should().NotBeEmpty();
    }

    [Theory]
    [InlineData("0.5", 0.5)]
    [InlineData("1ms", 0.001)]
    [InlineData("10min", 600)]
    [InlineData("1h", 3600)]
    [InlineData("900", 900)]
    public void Deploy_accepts_duration_units_and_defaults_to_seconds(string value, double expected)
    {
        var command = DeployCommand.Create();
        var result = command.Parse(["source", "site", "--timeout", value]);
        result.Errors.Should().BeEmpty();

        result.GetValue(command.Options.OfType<Option<double?>>().Single(o => o.Name == "--timeout"))
            .Should().Be(expected);
    }

    [Fact]
    public async Task Admin_deploy_accepts_legacy_and_timed_zip_requests_and_preserves_state_on_timeout()
    {
        using var setup = WebHostAdminInterfaceTestSetup.Setup();
        var delayNextRead = 0;

        // Introduce a stall during projection, after accepting and storing the ZIP.
        await using var server =
            setup.StartWebHost(
                store => new FileStoreFromWriterAndReader(
                    store,
                    new DelegatingFileStoreReader(
                        store.GetFileContent,
                        path =>
                        {
                            if (Interlocked.Exchange(ref delayNextRead, 0) == 1)
                                Thread.Sleep(200);

                            return store.ListFilesInDirectory(path);
                        })));

        using var admin = setup.SetDefaultRequestHeaderAuthorizeForAdmin(setup.BuildAdminInterfaceHttpClient());
        using var app = setup.BuildPublicAppHttpClient();

        var zip = ZipArchive.ZipArchiveFromFiles(TestSetup.CounterElmWebApp);
        var init = StartupAdminInterface.PathApiDeployAndInitAppState;
        var migrate = StartupAdminInterface.PathApiDeployAndMigrateAppState;

        async Task Deploy(string path, HttpStatusCode expected)
        {
            using var result = await admin.PostAsync(path, new ByteArrayContent(zip));
            result.StatusCode.Should().Be(expected, await result.Content.ReadAsStringAsync());
        }

        async Task Add(int addition, int expected)
        {
            using var result = await app.PostAsync("/", new StringContent("{\"addition\":" + addition + "}"));
            result.EnsureSuccessStatusCode();
            (await result.Content.ReadAsStringAsync()).Should().Be(expected.ToString());
        }

        await Deploy(init, HttpStatusCode.OK);
        await Add(5, 5);
        await Deploy(migrate, HttpStatusCode.OK);
        await Add(1, 6);

        var reader = setup.BuildProcessStoreReaderInFileDirectory();
        var head = reader.EnumerateSerializedCompositionLogRecordsReverse().First();

        foreach (var badValue in new[] { "", "0", "-1", "2.5", "2147483648", "10&timeoutMs=20" })
            await Deploy(init + "?timeoutMs=" + badValue, HttpStatusCode.BadRequest);

        foreach (var path in new[] { init, migrate })
        {
            Interlocked.Exchange(ref delayNextRead, 1);
            await Deploy(path + "?timeoutMs=50", HttpStatusCode.RequestTimeout);
            Interlocked.Exchange(ref delayNextRead, 0);
            reader.EnumerateSerializedCompositionLogRecordsReverse().First().Should().Equal(head);
        }

        await Add(1, 7);
        await Deploy(migrate + "?timeoutMs=600000", HttpStatusCode.OK);
        await Add(1, 8);
        await Deploy(init + "?timeoutMs=600000", HttpStatusCode.OK);
        await Add(1, 1);
    }

    [Fact]
    public void Cancellation_at_the_end_of_validation_prevents_commit()
    {
        using var setup = WebHostAdminInterfaceTestSetup.Setup();
        var store = new FileStoreFromSystemIOFile(setup.ProcessStoreDirectory);

        var writer =
            new ProcessStoreWriterInFileStore(
                store,
                () => DateTimeOffset.UtcNow,
                store,
                skipWritingComponentSecondTime: true);

        var (_, hash) = writer.StoreComponent(TestSetup.AppConfigComponentFromFiles(TestSetup.CounterElmWebApp));

        var deployment =
            CompositionLogRecordInFile.CompositionEvent
            .EventForDeployAppConfig(new() { HashBase16 = hash }, initElmAppState: true);

        using var disconnected = new CancellationTokenSource();
        using var deadline = new DeploymentDeadline(TimeSpan.FromMinutes(5), disconnected.Token);

        Action deploy =
            () => StartupAdminInterface.AttemptContinueWithCompositionEventAndCommit(
                deployment,
                store,
                deadline,
                testContinueLogger:
                message =>
                {
                    if (message.StartsWith("Restored the process state", StringComparison.Ordinal))
                        disconnected.Cancel();
                });

        deploy.Should().Throw<OperationCanceledException>();
        disconnected.IsCancellationRequested.Should().BeTrue();

        setup.BuildProcessStoreReaderInFileDirectory()
            .EnumerateSerializedCompositionLogRecordsReverse().Should().BeEmpty();
    }
}

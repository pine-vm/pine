using AwesomeAssertions;
using ElmTime.Platform.WebService;
using ElmTime.Platform.WebService.ProcessStoreSupportingMigrations;
using Microsoft.AspNetCore.Http;
using Microsoft.Extensions.DependencyInjection;
using Pine.Core.Files;
using Pine.Core.IO;
using System;
using System.Collections.Immutable;
using System.IO;
using System.Linq;
using System.Net;
using System.Net.Http;
using System.Text;
using System.Text.Json;
using System.Threading;
using System.Threading.Tasks;
using Xunit;

namespace Pine.IntegrationTests;

[Collection(nameof(WebServiceTests))]
public class LiveMigrationTests
{
    [Fact]
    public void Projected_history_excludes_later_appends_in_both_existing_and_new_log_files()
    {
        var now = DateTimeOffset.UnixEpoch;
        var store = new FileStoreFromConcurrentDictionary();
        var writer = new ProcessStoreWriterInFileStore(store, () => now, store, skipWritingComponentSecondTime: true);

        var initial =
            new CompositionLogRecordInFile.CompositionEvent(SetElmAppState: new(LiteralStringUtf8: "initial"));

        var migration =
            new CompositionLogRecordInFile.CompositionEvent(DeployAppConfigAndMigrateElmAppState: new("app"));

        var (_, originalHead) = writer.AppendCompositionLogRecord(initial);
        var (head, projection) = writer.Project(store, migration, deadline: null);
        writer.AppendCompositionLogRecord(initial);
        now = DateTimeOffset.MaxValue;
        writer.AppendCompositionLogRecord(initial);

        head.Should().Be(originalHead);
        writer.HeadHash.Should().NotBe(head);

        new ProcessStoreReaderInFileStore(projection.ProjectedReader)
            .EnumerateSerializedCompositionLogRecordsReverse()
            .Select(bytes => JsonSerializer.Deserialize<CompositionLogRecordInFile>(bytes)!.compositionEvent)
            .Should().Equal(migration, initial);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public async Task Migration_preserves_concurrent_counter_update_and_history_across_restart(bool duringCommit)
    {
        // A future log path keeps the projection and the concurrent append in the same
        // file even if the wall clock rolls over to the next minute during the test.
        using var setup =
            WebHostAdminInterfaceTestSetup.Setup(
                persistentProcessHostDateTime: () => DateTimeOffset.MaxValue,
                deployAppAndInitElmState: TestSetup.AppConfigComponentFromFiles(TestSetup.CounterElmWebApp));

        var zip = ZipArchive.ZipArchiveFromFiles(TestSetup.CounterElmWebApp);
        using var barrier = new MigrationBarrier(duringCommit);
        using var admin = setup.SetDefaultRequestHeaderAuthorizeForAdmin(setup.BuildAdminInterfaceHttpClient());
        using var app = setup.BuildPublicAppHttpClient();

        async Task Add(int addition, int expected)
        {
            using var result = await app.PostAsync("/", new StringContent("{\"addition\":" + addition + "}"));
            result.EnsureSuccessStatusCode();
            (await result.Content.ReadAsStringAsync()).Should().Be(expected.ToString());
        }

        await using (var host = setup.StartWebHost(barrier.Intercept))
        {
            await Add(5, 5);

            barrier.Arm();

            var deploying =
                admin.PostAsync(
                    StartupAdminInterface.PathApiDeployAndMigrateAppState,
                    new ByteArrayContent(zip));

            Task update;

            try
            {
                await barrier.WaitUntilPaused();

                if (duringCommit)
                {
                    // Enter the actual listener delegate synchronously so there is no race
                    // between a socket delivering the request and releasing the log write.
                    var listener = host.Services.GetRequiredService<StartupAdminInterface>();
                    update = AddDuringCutover(listener);
                }
                else
                {
                    // The app should still serve traffic during the first validation.
                    update = Add(7, 12);
                    await update.WaitAsync(TimeSpan.FromSeconds(30));
                }
            }
            finally
            {
                barrier.Release();
            }

            using var response = await deploying;
            response.EnsureSuccessStatusCode();
            await update.WaitAsync(TimeSpan.FromSeconds(30));
            await Add(0, 12);
            await Add(1, 13);
            await host.StopAsync();
        }

        await using var restarted = setup.StartWebHost();
        await Add(0, 13);

        string? parent = null;

        foreach (var bytes in setup.BuildProcessStoreReaderInFileDirectory()
            .EnumerateSerializedCompositionLogRecordsReverse().Reverse())
        {
            var record = JsonSerializer.Deserialize<CompositionLogRecordInFile>(bytes)!;
            record.parentHashBase16.Should().Be(parent);
            parent = CompositionLogRecordInFile.HashBase16FromCompositionRecord(bytes);
        }
    }

    private static async Task AddDuringCutover(StartupAdminInterface listener)
    {
        var context = new DefaultHttpContext();
        context.Request.Method = "POST";
        context.Request.Scheme = "http";
        context.Request.Host = new HostString("localhost");
        context.Request.Path = "/";
        context.Request.Body = new MemoryStream("""{"addition":7}"""u8.ToArray());
        using var response = new MemoryStream();
        context.Response.Body = response;

        var dispatched = listener.DispatchPublicRequestAsync(context);

        context.Request.Body.Position.Should().Be(0, "the old app must not consume the queued request");
        await dispatched;
        context.Response.StatusCode.Should().Be(200);
        Encoding.UTF8.GetString(response.ToArray()).Should().Be("12");
    }

    [Fact]
    public async Task Incompatible_update_during_validation_rejects_migration_and_resumes_original_app()
    {
        // The source accepts a string. The migration expects an integer when maybeString is present.
        var files = TestSetup.GetElmAppFromSubdirectoryName("test-prevent-damage-by-migrate-webapp");

        using var setup =
            WebHostAdminInterfaceTestSetup.Setup(
                deployAppAndInitElmState: TestSetup.AppConfigComponentFromFiles(files));

        using var barrier = new MigrationBarrier(duringCommit: false);
        await using var host = setup.StartWebHost(barrier.Intercept);
        using var admin = setup.SetDefaultRequestHeaderAuthorizeForAdmin(setup.BuildAdminInterfaceHttpClient());
        using var app = setup.BuildPublicAppHttpClient();
        const string incompatible = """{"maybeString":{"Just":["saved"]},"otherState":""}""";

        barrier.Arm();

        var deploying =
            admin.PostAsync(
                StartupAdminInterface.PathApiDeployAndMigrateAppState,
                new ByteArrayContent(ZipArchive.ZipArchiveFromFiles(files)));

        try
        {
            await barrier.WaitUntilPaused();
            using var write = await app.PostAsync("/", new StringContent(incompatible));
            write.EnsureSuccessStatusCode();
        }
        finally
        {
            barrier.Release();
        }

        using var result = await deploying;
        result.StatusCode.Should().Be(HttpStatusCode.BadRequest, await result.Content.ReadAsStringAsync());

        (await app.GetStringAsync("/")).Should().Be(incompatible);
        using var next = await app.PostAsync("/", new StringContent(incompatible.Replace("saved", "next")));
        next.EnsureSuccessStatusCode();
        (await app.GetStringAsync("/")).Should().Be(incompatible.Replace("saved", "next"));

        setup.BuildProcessStoreReaderInFileDirectory().EnumerateSerializedCompositionLogRecordsReverse()
            .Select(bytes => JsonSerializer.Deserialize<CompositionLogRecordInFile>(bytes)!.compositionEvent)
            .Should().OnlyContain(e => e.DeployAppConfigAndMigrateElmAppState == null);
    }

    // Intercept the first lookup after projection, or the final log write. Also
    // intercept replacement so the original lost-write interleaving is covered.
    private sealed class MigrationBarrier(bool duringCommit) : IDisposable
    {
        private readonly TaskCompletionSource paused = new(TaskCreationOptions.RunContinuationsAsynchronously);

        private readonly ManualResetEventSlim release = new();

        private int armed;

        public void Arm() => Interlocked.Exchange(ref armed, 1);

        public Task WaitUntilPaused() => paused.Task.WaitAsync(TimeSpan.FromSeconds(90));

        public void Release() => release.Set();

        public void Dispose() => release.Dispose();

        private void PauseOnce(IImmutableList<string> path, bool writing)
        {
            if (writing != duringCommit ||
                path.FirstOrDefault() != (writing ? "composition-log" : "provisional-reduction") ||
                Interlocked.Exchange(ref armed, 0) != 1)
            {
                return;
            }

            paused.TrySetResult();

            if (!release.Wait(TimeSpan.FromSeconds(60)))
                throw new TimeoutException("Timed out waiting to release migration.");
        }

        public IFileStore Intercept(IFileStore store) =>
            new FileStoreFromWriterAndReader(
                new DelegatingFileStoreWriter(
                    append =>
                    {
                        PauseOnce(append.path, writing: true);
                        store.AppendFileContent(append.path, append.fileContent);
                    },
                    store.DeleteFile,
                    write =>
                    {
                        PauseOnce(write.path, writing: true);
                        store.SetFileContent(write.path, write.fileContent);
                    }),
                new DelegatingFileStoreReader(
                    path =>
                    {
                        PauseOnce(path, writing: false);
                        return store.GetFileContent(path);
                    },
                    store.ListFilesInDirectory));
    }
}

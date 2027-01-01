using AwesomeAssertions;
using GitCore;
using Pine.CLI;
using Pine.Core.CLI;
using Pine.Core.Files;
using Pine.Core.Functional;
using System;
using System.Buffers.Binary;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.IO;
using System.IO.Compression;
using System.Linq;
using System.Net;
using System.Net.Http;
using System.Security.Cryptography;
using System.Text;
using System.Threading;
using System.Threading.Tasks;
using Xunit;

namespace Pine.IntegrationTests;

public sealed class GitSourceLoadingTests : IDisposable
{
    private readonly string _directory =
        Path.Combine(Path.GetTempPath(), "pine-git-loading-tests-" + Guid.NewGuid().ToString("N"));

    private const string Manifest =
        """{"type":"application","source-directories":["src"],"elm-version":"0.19.1","dependencies":{"direct":{"elm/core":"1.0.5"},"indirect":{}},"test-dependencies":{"direct":{},"indirect":{}}}""";

    [Fact]
    public async Task Git_cache_server_reads_committed_files_and_reuses_only_the_new_archive_format()
    {
        var token = TestContext.Current.CancellationToken;
        var fixture = new GitRepositoryFixture(Tree(("src/A.elm", "committed\r\n"), ("other.txt", "text")));
        var root = Directory.CreateDirectory(Path.Combine(_directory, "repo #1")).FullName;
        var git = Directory.CreateDirectory(Path.Combine(root, ".git")).FullName;
        Directory.CreateDirectory(Path.Combine(git, "refs"));
        await File.WriteAllTextAsync(Path.Combine(git, "HEAD"), fixture.Commit + "\n", token);

        foreach (var item in fixture.AllObjects)
        {
            var id = item.Id.Hex;
            var folder = Directory.CreateDirectory(Path.Combine(git, "objects", id[..2]));
            await using var file = File.Create(Path.Combine(folder.FullName, id[2..]));
            await using var compressed = new ZLibStream(file, CompressionLevel.Fastest);
            var header = FormattableString.Invariant($"{item.Type.ToString().ToLowerInvariant()} {item.Size}\0");
            await compressed.WriteAsync(Encoding.ASCII.GetBytes(header), token);
            await compressed.WriteAsync(item.Data, token);
        }

        var oldCache = Directory.CreateDirectory(Path.Combine(_directory, "git", "partial-for-commit", "zip"));
        await File.WriteAllTextAsync(Path.Combine(oldCache.FullName, fixture.Commit), "obsolete", token);
        var uri = new Uri(root).AbsoluteUri;
        await using var app = GitPartialForCommitServer.BuildApp(["http://127.0.0.1:0"], [uri], _directory);
        await app.StartAsync(token);
        using var client = new HttpClient { BaseAddress = new Uri(app.Urls.Single()) };

        using var invalid = await RequestAsync("HEAD");
        invalid.StatusCode.Should().Be(HttpStatusCode.BadRequest);
        using var first = await RequestAsync(fixture.Commit.ToUpperInvariant());
        first.EnsureSuccessStatusCode();
        var bytes = await first.Content.ReadAsByteArrayAsync(token);
        var files = Pine.Core.Files.ZipArchive.FileEntriesFromZipArchive(bytes).ToArray();
        files.Select(file => file.name).Should().BeEquivalentTo("src/A.elm", "other.txt");

        Encoding.UTF8.GetString(files.Single(file => file.name == "src/A.elm").content.Span).Should().Be(
            "committed\r\n");

        Directory.Delete(root, recursive: true);
        using var cached = await RequestAsync(fixture.Commit);
        cached.EnsureSuccessStatusCode();
        (await cached.Content.ReadAsByteArrayAsync(token)).Should().Equal(bytes);

        async Task<HttpResponseMessage> RequestAsync(string id)
        {
            using var request =
                new HttpRequestMessage(HttpMethod.Get, GitPartialForCommitServer.ZipArchivePathFromCommit(id))
                {
                    Content = new StringContent(uri)
                };

            return await client.SendAsync(request, token);
        }
    }

    [Fact]
    public void Git_cached_contents_are_used_without_fetching_blobs_for_provenance()
    {
        var tree = Tree(("src/A.elm", "module A exposing (..)\nvalue = 1\n"), ("unrelated.txt", "unrelated"));
        var fixture = new GitRepositoryFixture(tree);
        var cached = FileTreeExtensions.ToFlatDictionaryWithPathComparer(tree.EnumerateFilesTransitive());
        var result = Load(fixture, "blob", "src/A.elm", cached, blobCacheDirectory: _directory);
        result.IsErrOrNull().Should().BeNull();
        var loaded = result.Extract(error => throw new Exception(error));
        loaded.tree.Should().Be(tree.GetNodeAtPath(["src", "A.elm"]));
        loaded.rootCommit.hash.Should().Be(fixture.Commit);
        loaded.firstParentCommitWithSameTree.hash.Should().Be(fixture.Commit);
        fixture.Open(blobCacheDirectory: _directory).ReadPath(["src", "A.elm"]).Should().Be(loaded.tree);
        fixture.Requests.Should().BeEmpty();
    }

    [Fact]
    public void Git_tree_loading_fetches_only_missing_selected_blobs_and_deduplicates_them()
    {
        var tree =
            Tree(
                ("src/A.elm", "cached"),
                ("src/B.elm", "missing"),
                ("src/Again.elm", "missing"),
                ("unrelated.bin", "not requested"));

        var fixture = new GitRepositoryFixture(tree);

        var cached =
            FileTreeExtensions.ToFlatDictionaryWithPathComparer(
                [
                    ((IReadOnlyList<string>)["src", "A.elm"], (ReadOnlyMemory<byte>)Encoding.UTF8.GetBytes("cached"))
                ]);

        var result = Load(fixture, "tree", "src", cached);
        result.IsErrOrNull().Should().BeNull();
        result.Extract(error => throw new Exception(error)).tree.Should().Be(tree.GetNodeAtPath(["src"]));
        fixture.Requests.Should().ContainSingle().Which.Should().ContainSingle();
        fixture.DownloadedBytes.Should().Be(Encoding.UTF8.GetByteCount("missing"));
    }

    [Fact]
    public void Git_default_cold_loader_does_not_prefetch_the_entire_commit()
    {
        var fixture = new GitRepositoryFixture(Tree(("selected.txt", "selected"), ("unrelated.bin", "unrelated")));

        var result =
            LoadFromGitHubOrGitLab.LoadFromUrl(
                Url(fixture, "selected.txt"),
                getRepositoryFilesPartialForCommit: null,
                openRepository: (_, _, files) => fixture.Open(files));

        result.IsErrOrNull().Should().BeNull();

        result.Extract(error => throw new Exception(error)).tree.Should().Be(
            FileTree.File(Encoding.UTF8.GetBytes("selected")));

        fixture.RequestedPaths.Should().Equal("selected.txt");
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Git_repository_url_uses_advertised_head_and_never_matches_a_branch_prefix(bool symbolic)
    {
        var fixture = new GitRepositoryFixture(Tree(("selected.txt", "selected")));
        var other = new string('a', 40);

        using var http =
            new HttpClient(
                new GitHttpFixture(
                    (request, _) =>
                    {
                        request.RequestUri!.AbsoluteUri.Should().Be(
                            "https://gitlab.com/group/subgroup/project.git/info/refs?service=git-upload-pack");

                        return
                            Advertise(
                                fixture.Commit,
                                symbolic ? "symref=HEAD:refs/heads/release" : "",
                                $"{fixture.Commit} refs/heads/release\n",
                                $"{other} refs/heads/main-more\n");
                    }));

        var client = new GitRemoteClient(http);

        using var scope =
            GitBranchResolutionCache.BeginScope(
                new(
                    _directory,
                    (repo, name) => GitBranchResolutionCache.ResolveReference(client, repo + ".git", name, default)));

        var scheme = symbolic ? "https" : "http";

        var result =
            LoadFromGitHubOrGitLab.LoadFromUrl(
                scheme + "://gitlab.com/group/subgroup/project/",
                getRepositoryFilesPartialForCommit: null,
                openRepository:
                (_, commit, files) =>
                {
                    commit.Should().Be(fixture.Commit);
                    return fixture.Open(files);
                }).Extract(error => throw new Exception(error));

        result.urlInCommit.Should().Be(
            scheme + "://gitlab.com/group/subgroup/project/-/tree/" + fixture.Commit + "/");

        var missing =
            () => GitBranchResolutionCache.ResolveReference(
                client,
                "https://gitlab.com/group/subgroup/project.git",
                "refs/heads/main",
                default);

        missing.Should().Throw<GitRemoteException>().Which.Kind.Should().Be(GitRemoteErrorKind.RefNotFound);
    }

    [Fact]
    public void Git_provenance_walks_all_matching_merge_parents_and_preserves_exact_messages()
    {
        var same = Tree(("selected.txt", "same"));
        var changed = Tree(("selected.txt", "different"));

        var fixture =
            new GitRepositoryFixture(
                (same, [], 1760000000, "Not reachable through unchanged parents"),
                (changed, [0], 1760000100, "This change stops the traversal"),
                (same, [1], 1760000300, "First merge parent"),
                (same, [], 1760000200, "Second merge parent\n\n"),
                (same, [2, 3], 1760000400, "Merge with no final newline"));

        var result =
            Load(
                fixture,
                "blob",
                "selected.txt",
                ImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>>.Empty)
            .Extract(error => throw new Exception(error));

        result.rootCommit.content.message.Should().Be("Merge with no final newline");
        result.firstParentCommitWithSameTree.hash.Should().Be(fixture.CommitIds[3]);
        result.firstParentCommitWithSameTree.content.message.Should().Be("Second merge parent\n\n");
        result.urlInFirstParentCommitWithSameValueAtThisPath.Should().Contain("/blob/" + fixture.CommitIds[3] + "/");
    }

    [Fact]
    public void Git_tree_preserves_empty_directories_and_blob_urls_require_a_file()
    {
        var expected = Tree(("src/a file.txt", "document")).SetNodeAtPathSorted(["src", "empty"], FileTree.EmptyTree);
        var fixture = new GitRepositoryFixture(expected);
        var cache = ImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>>.Empty;

        Load(fixture, "tree", "src", cache).Extract(error => throw new Exception(error)).tree
            .Should().Be(expected.GetNodeAtPath(["src"]));

        Load(fixture, "blob", "src/a%20file.txt", cache).Extract(error => throw new Exception(error)).AsBlob!.Value
            .ToArray()
            .Should().Equal("document"u8.ToArray());

        Load(fixture, "blob", "src", cache).IsErrOrNull().Should().Contain("not a blob");
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Git_fetch_preserves_the_pin_and_a_fresh_loader_reopens_cached_provenance_offline(bool fallback)
    {
        var tree = Tree(("selected.txt", "pinned file"));

        var fixture =
            new GitRepositoryFixture(
                (tree, [], 1760000000, "Original selected file\n"),
                (tree, [0], 1760000100, "Pinned commit\n"),
                (Tree(("selected.txt", "new tip file")), [1], 1760000200, "Advertised tip\n"));

        var pin = fixture.CommitIds[1];
        var tip = fixture.Commit;
        var blob = GitRemoteRepository.BlobHash("pinned file"u8.ToArray());
        var wants = new List<string>();

        using var http =
            new HttpClient(
                new GitHttpFixture(
                    (request, body) =>
                    {
                        if (request.Method == HttpMethod.Get)
                            return Advertise(tip, "filter shallow", $"{tip} refs/heads/main\n");

                        wants.Add(body.Split('\n')[0][4..]);

                        if (fallback)
                        {
                            return
                                wants.Count is 3
                                ?
                                PackResponse(fixture.AllObjects)
                                :
                                Packet("ERR request rejected\n");
                        }

                        return wants.Count switch
                        {
                            1 =>
                            PackResponse(
                                fixture.Metadata.Objects.Values.Where(
                                    obj => obj.Type is PackFile.ObjectType.Tree || obj.SHA1base16 == pin)),

                            2 => PackResponse([fixture.BlobObject(blob)]),
                            3 => PackResponse(fixture.Metadata.Objects.Values),

                            _ =>
                            throw new InvalidOperationException("Unexpected Git fetch."),
                        };
                    }));

        var url = "https://github.com/owner/repo/blob/" + pin + "/selected.txt";

        LoadFromGitHubOrGitLab.LoadFromUrl(
            url,
            getRepositoryFilesPartialForCommit: null,
            openRepository: (clone, commit, cached) =>
                GitRemoteRepository.Open(clone, commit, cachedFiles: cached, cacheDirectory: _directory, httpClient: http))
            .Extract(error => throw new Exception(error)).AsBlob!.Value.ToArray().Should().Equal(
            "pinned file"u8.ToArray());

        wants.Should().Equal(
            "want " + pin + " filter shallow",
            fallback ? "want " + tip + " filter" : "want " + blob,
            fallback ? "want " + tip : "want " + pin + " filter");

        using var offlineHttp =
            new HttpClient(
                new GitHttpFixture(
                    (_, _) => throw new InvalidOperationException("A fully cached pin must not contact the server.")));

        var loaded =
            LoadFromGitHubOrGitLab.LoadFromUrl(
                url,
                getRepositoryFilesPartialForCommit: null,
                openRepository:
                (clone, commit, cached) =>
                GitRemoteRepository.Open(
                    clone,
                    commit,
                    cachedFiles: cached,
                    cacheDirectory: _directory,
                    httpClient: offlineHttp))
            .Extract(error => throw new Exception(error));

        loaded.urlInCommit.Should().Be(url);
        loaded.AsBlob!.Value.ToArray().Should().Equal("pinned file"u8.ToArray());
        loaded.firstParentCommitWithSameTree.hash.Should().Be(fixture.CommitIds[0]);
        loaded.firstParentCommitWithSameTree.content.message.Should().Be("Original selected file\n");
    }

    [Fact]
    public void Git_blob_disk_cache_is_reused_by_a_fresh_repository_session()
    {
        var fixture = new GitRepositoryFixture(Tree(("selected.txt", "selected"), ("unrelated.bin", "unrelated")));
        var first = fixture.Open(blobCacheDirectory: _directory);
        first.ReadPath(["selected.txt"]).Should().Be(FileTree.File(Encoding.UTF8.GetBytes("selected")));
        var second = fixture.Open(blobCacheDirectory: _directory);
        second.ReadPath(["selected.txt"]).Should().Be(FileTree.File(Encoding.UTF8.GetBytes("selected")));
        fixture.RequestedPaths.Should().Equal("selected.txt");
        Directory.GetFiles(_directory).Should().ContainSingle();
    }

    [Fact]
    public void Git_cached_contents_are_still_checked_against_tree_blob_hashes()
    {
        var fixture = new GitRepositoryFixture(Tree(("selected.txt", "correct")));

        var cached =
            FileTreeExtensions.ToFlatDictionaryWithPathComparer(
                [
                    ((IReadOnlyList<string>)["selected.txt"], (ReadOnlyMemory<byte>)Encoding.UTF8.GetBytes("corrupt"))
                ]);

        Load(fixture, "blob", "selected.txt", cached).IsErrOrNull().Should().Contain("integrity check failed");
        fixture.Requests.Should().BeEmpty();
    }

    [Fact]
    public void Git_fetched_blob_integrity_is_checked_before_publishing_to_cache()
    {
        var fixture = new GitRepositoryFixture(Tree(("selected.txt", "correct")));

        var reader =
            new GitRemoteRepository(
                fixture.Metadata,
                fixture.Commit,
                (hashes, _, _) =>
                fixture.Metadata.WithObjects(
                    hashes.ToImmutableDictionary(
                        hash => hash,
                        hash => new PackFile.PackObject(PackFile.ObjectType.Blob, 7, "corrupt"u8.ToArray(), hash))),
                blobCacheDirectory: _directory);

        var read = () => reader.ReadPath(["selected.txt"]);
        read.Should().Throw<InvalidDataException>().WithMessage("*integrity check failed*");
        Directory.Exists(_directory).Should().BeFalse();
    }

    [Fact]
    public void Run_remote_discovery_fetches_only_the_governing_project_sources()
    {
        var tree =
            Tree(
                ("project/elm.json", Manifest),
                ("project/src/Main.elm",
                "module Main exposing (main)\nimport Helper\nmain : String -> Int\nmain text = Helper.size text\n"),
                ("project/src/Helper.elm", "module Helper exposing (size)\nsize text = String.length text\n"),
                ("project/examples/Unrelated.elm", "module Unrelated exposing (value)\nvalue = 42\n"),
                ("project/src/nested/elm.json", Manifest),
                ("project/src/nested/src/Nested.elm", "module Nested exposing (value)\nvalue = 43\n"),
                ("other/Other.elm", "module Other exposing (value)\nvalue = 44\n"));

        tree = tree.SetNodeAtPathSorted(["large.bin"], FileTree.File(new byte[1024 * 1024]));
        var fixture = new GitRepositoryFixture(tree);
        var source = Loader(fixture).Read(Url(fixture, "project/src/Main.elm/main"), null, default);
        source.FilePath.Should().Equal("src", "Main.elm");

        source.Tree.EnumerateFilesTransitive().Select(file => string.Join("/", file.path))
            .Should().BeEquivalentTo("elm.json", "src/Main.elm", "src/Helper.elm");

        fixture.RequestedPaths.Should().BeEquivalentTo(
            "project/elm.json",
            "project/src/Main.elm",
            "project/src/Helper.elm");

        fixture.DownloadedBytes.Should().Be(
            fixture.RequestedPaths.Sum(path => ((FileTree.FileNode)tree.GetNodeAtPath(path.Split('/'))!).Bytes.Length));

        fixture.DownloadedBytes.Should().BeLessThan(1024 * 1024);
        fixture.OpenCount.Should().Be(1);
    }

    [Fact]
    public void Run_remote_standalone_discovery_expands_only_until_imports_are_available()
    {
        var fixture =
            new GitRepositoryFixture(
                Tree(
                    ("sources/nested/Main.elm",
                    "module Main exposing (main)\nimport Helper\nmain text = Helper.size text\n"),
                    ("sources/Helper.elm", "module Helper exposing (size)\nsize text = String.length text\n"),
                    ("unrelated/Unused.elm", "module Unused exposing (value)\nvalue = 42\n"),
                    ("sources/large.bin", "not Elm source")));

        var source = Loader(fixture).Read(Url(fixture, "sources/nested/Main.elm/main"), null, default);
        source.FilePath.Should().Equal("nested", "Main.elm");
        fixture.RequestedPaths.Should().BeEquivalentTo("sources/nested/Main.elm", "sources/Helper.elm");
        fixture.Requests.SelectMany(request => request).Should().OnlyHaveUniqueItems();
    }

    [Fact]
    public void Run_directory_input_is_rejected_without_downloading_its_contents()
    {
        var fixture = new GitRepositoryFixture(Tree(("directory/input.txt", "not needed")));
        var read = () => Loader(fixture).ReadInput(Url(fixture, "directory"), default);
        read.Should().Throw<IOException>().WithMessage("*must select a file*");
        fixture.Requests.Should().BeEmpty();
    }

    [Fact]
    public void Run_remote_discovery_includes_declared_parent_sources_without_other_projects()
    {
        var fixture =
            new GitRepositoryFixture(
                Tree(
                    ("project/elm.json",
                    Manifest.Replace("[\"src\"]", "[\"src\",\"../shared\"]", StringComparison.Ordinal)),
                    ("project/src/Main.elm",
                    "module Main exposing (main)\nimport Helper\nmain : String -> Int\nmain text = Helper.size text\n"),
                    ("shared/Helper.elm",
                    "module Helper exposing (size)\nsize : String -> Int\nsize text = String.length text\n"),
                    ("other/Other.elm", "module Other exposing (value)\nvalue = 42\n")));

        using var output = new StringWriter();
        using var errors = new StringWriter();

        RunCommand.Execute(
            Url(fixture, "project/src/Main.elm/main"),
            inputs: [new("hello")],
            color: CommandLineColorMode.Never,
            output: output,
            error: errors,
            cacheDirectory: _directory,
            sourceLoader: Loader(fixture),
            timeout: TimeSpan.FromSeconds(20)).Should().Be(0, errors.ToString());

        output.ToString().Should().Be("5" + Environment.NewLine);
        fixture.RequestedPaths.Should().BeEquivalentTo("project/elm.json", "project/src/Main.elm", "shared/Helper.elm");
    }

    [Fact]
    public void Git_cancellation_after_fetch_does_not_publish_blob_contents()
    {
        using var cancelled = new CancellationTokenSource();
        var fixture = new GitRepositoryFixture(Tree(("selected.txt", "correct"))) { BeforeFetch = cancelled.Cancel };
        var reader = fixture.Open(blobCacheDirectory: _directory);
        var read = () => reader.ReadPath(["selected.txt"], cancelled.Token);
        read.Should().Throw<OperationCanceledException>();
        Directory.Exists(_directory).Should().BeFalse();
    }

    private RunSource.Loader Loader(GitRepositoryFixture fixture) =>
        new(
            _directory,
            TextWriter.Null,
            openRemote:
            (_, commit, _) =>
            {
                commit.Should().Be(fixture.Commit);
                return fixture.Open();
            });

    private static string Url(GitRepositoryFixture fixture, string path) =>
        "https://github.com/owner/repo/blob/" + fixture.Commit + "/" + path;

    private static FileTree Tree(params (string Path, string Text)[] files) =>
        FileTree.FromSetOfFilesWithStringPath(
            files.Select(
                file =>
                ((IReadOnlyList<string>)file.Path.Split('/'),
                (ReadOnlyMemory<byte>)Encoding.UTF8.GetBytes(file.Text))));

    private static Result<string, LoadFromGitHubOrGitLab.LoadFromUrlSuccess> Load(
        GitRepositoryFixture fixture,
        string kind,
        string path,
        IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>> cached,
        string? blobCacheDirectory = null) =>
        LoadFromGitHubOrGitLab.LoadFromUrl(
            "https://github.com/owner/repo/" + kind + "/" + fixture.Commit + "/" + path,
            _ => Result<string, IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>>>.ok(cached),
            (_, _, files) => fixture.Open(files, blobCacheDirectory));

    private static byte[] Packet(string line)
    {
        var bytes = Encoding.UTF8.GetBytes(line);
        return [.. Encoding.ASCII.GetBytes((bytes.Length + 4).ToString("x4")), .. bytes];
    }

    private static byte[] Advertise(string head, string capabilities, params string[] refs) =>
        [
        .. Packet("# service=git-upload-pack\n"), .. "0000"u8,
        .. Packet($"{head} HEAD\0{capabilities}\n"), .. refs.SelectMany(Packet), .. "0000"u8
        ];

    private static byte[] PackResponse(IEnumerable<PackFile.PackObject> gitObjects)
    {
        var objects = gitObjects.ToArray();
        using var pack = new MemoryStream();
        pack.Write("PACK\0\0\0\u0002"u8);
        Span<byte> count = stackalloc byte[4];
        BinaryPrimitives.WriteInt32BigEndian(count, objects.Length);
        pack.Write(count);

        foreach (var obj in objects)
        {
            var size = obj.Data.Length;
            var header = ((int)obj.Type << 4) | (size & 15);
            size >>= 4;

            while (size is not 0)
            {
                pack.WriteByte((byte)(header | 128));
                header = size & 127;
                size >>= 7;
            }

            pack.WriteByte((byte)header);

            using var contents = new ZLibStream(pack, CompressionLevel.Fastest, leaveOpen: true);
            contents.Write(obj.Data.Span);
        }

        pack.Write(SHA1.HashData(pack.GetBuffer().AsSpan(0, (int)pack.Length)));
        return [.. Packet("NAK\n"), .. pack.ToArray()];
    }

    private sealed class GitHttpFixture(Func<HttpRequestMessage, string, byte[]> respond) : HttpMessageHandler
    {
        protected override async Task<HttpResponseMessage> SendAsync(
            HttpRequestMessage request, CancellationToken cancellationToken)
        {
            var body = request.Content is { } content ? await content.ReadAsStringAsync(cancellationToken) : "";

            return
                new HttpResponseMessage(HttpStatusCode.OK) { Content = new ByteArrayContent(respond(request, body)) };
        }
    }

    public void Dispose()
    {
        if (Directory.Exists(_directory))
            Directory.Delete(_directory, recursive: true);
    }
}

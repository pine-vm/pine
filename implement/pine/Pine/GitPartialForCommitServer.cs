using GitCore;
using Microsoft.AspNetCore.Builder;
using Microsoft.AspNetCore.Http;
using Pine.Core.Files;
using Pine.Core.IO;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.IO;
using System.Linq;
using System.Threading.Tasks;

namespace Pine;

/// <summary>
/// This server packages popular parts of git repositories into zip archives and caches them.
/// 
/// https://github.blog/2020-12-21-get-up-to-speed-with-partial-clone-and-shallow-clone/
/// </summary>
public class GitPartialForCommitServer
{
    public static string ZipArchivePathPrefix => "/git/partial-for-commit/zip/";

    public static string ZipArchivePathFromCommit(string commit) => ZipArchivePathPrefix + commit;

    // Older server caches could contain a clone's .git directory instead of the committed files.
    internal static string CacheDirectory(string root) =>
        Path.Combine(root, ZipArchivePathPrefix.TrimStart('/'), "committed-files-v1");

    public static Task Run(
        IReadOnlyList<string> urls,
        IReadOnlyList<string> gitCloneUrlPrefixes,
        string fileCacheDirectory) =>
        BuildApp(urls, gitCloneUrlPrefixes, fileCacheDirectory).RunAsync();

    internal static WebApplication BuildApp(
        IReadOnlyList<string> urls,
        IReadOnlyList<string> gitCloneUrlPrefixes,
        string fileCacheDirectory)
    {
        var builder = WebApplication.CreateBuilder();
        var app = builder.Build();

        app.Urls.Clear();
        urls.ToList().ForEach(app.Urls.Add);

        var fileCache =
            new CacheByFileName(
                new FileStoreFromSystemIOFile(CacheDirectory(fileCacheDirectory)));

        /*
         * https://docs.microsoft.com/en-us/aspnet/core/fundamentals/minimal-apis?view=aspnetcore-6.0
         * */

        app.MapGet(
            ZipArchivePathPrefix + "{commitId}",
            async (string commitId, HttpRequest httpRequest) =>
            {
                if (!GitObjectId.TryParse(GitObjectFormat.Sha1, commitId, out var id) &&
                    !GitObjectId.TryParse(GitObjectFormat.Sha256, commitId, out id))
                {
                    return Results.BadRequest("Expected a full hexadecimal Git commit ID.");
                }

                commitId = id.Hex;
                using var bodyReader = new StreamReader(httpRequest.Body);

                var bodyString = await bodyReader.ReadToEndAsync(httpRequest.HttpContext.RequestAborted);

                var cloneUrls = bodyString.Split(['\n', '\r'], System.StringSplitOptions.RemoveEmptyEntries);

                var supportedCloneUrls =
                    cloneUrls
                    .Where(
                        c =>
                        gitCloneUrlPrefixes.Any(
                            prefix => c.StartsWith(prefix, System.StringComparison.InvariantCultureIgnoreCase)))
                    .ToImmutableList();

                if (!cloneUrls.Any())
                {
                    return
                        Results.BadRequest("Missing clone URL. Use one line in the request body for each clone URL.");
                }

                if (supportedCloneUrls.IsEmpty)
                {
                    return
                        Results.BadRequest(
                            "None of the given clone URLs is enabled here. Only URLs with the following " +
                            gitCloneUrlPrefixes.Count +
                            " prefixes are supported: " +
                            string.Join(", ", gitCloneUrlPrefixes));
                }

                System.ReadOnlyMemory<byte> LoadCommittedFiles()
                {
                    var files =
                        LoadFromGitHubOrGitLab.GetRepositoryFilesPartialForCommitViaGitCore(
                            cloneUrl: supportedCloneUrls[0],
                            commit: commitId,
                            token: httpRequest.HttpContext.RequestAborted).Extract(
                            error => throw new IOException(error));

                    var zipArchive = ZipArchive.ZipArchiveFromFiles(files);

                    System.Console.WriteLine(
                        "Loaded commit " + commitId + ": Got " + files.Count + " files. Size of zip archive: " +
                        zipArchive.Length +
                        " bytes.");

                    return zipArchive;
                }

                return
                    Results.Bytes(
                        contents: fileCache.GetOrUpdate(commitId, LoadCommittedFiles),
                        contentType: "application/zip",
                        fileDownloadName: "git-partial-for-commit-" + commitId + ".zip");
            });

        return app;
    }
}

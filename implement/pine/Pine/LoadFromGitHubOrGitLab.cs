using GitCore;
using Pine.Core.Files;
using Pine.Core.Functional;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.IO;
using System.Linq;
using System.Net.Http;
using System.Threading;

namespace Pine;

public static class LoadFromGitHubOrGitLab
{
    public static CacheByFileName? RepositoryFilesPartialForCommitCacheDefault = null;

    public record ParsedUrl(
        string repository,
        ParsedUrlInRepository? inRepository);

    public record ParsedUrlInRepository(
        GitObjectType objectType,
        string @ref,
        string path);

    public enum GitObjectType
    {
        blob = 1,
        tree = 2,
    }

    public record GetRepositoryFilesPartialForCommitRequest(
        string commit,
        IReadOnlyList<string> cloneUrlCandidates);

    public static ParsedUrl? ParseUrl(string objectUrl)
    {
        GitSourceRequest request;

        try
        {
            request = GitSourceRequest.ParseBrowseUrl(objectUrl);
        }
        catch (ArgumentException)
        {
            return null;
        }

        var inRepository =
            request.BrowseRevisionAndPath.IsEmpty
            ?
            null
            :
            new ParsedUrlInRepository(
                request.Kind is GitSourceKind.Blob ? GitObjectType.blob : GitObjectType.tree,
                request.BrowseRevisionAndPath[0],
                string.Join("/", request.BrowseRevisionAndPath[1..]));

        return new ParsedUrl(request.RepositoryUri.AbsoluteUri[..^4], inRepository);
    }

    public static string BackToUrl(ParsedUrl parsedUrl) =>
        parsedUrl.repository +
        (parsedUrl.inRepository is null
        ?
        ""
        :
        (new Uri(parsedUrl.repository).Host is "gitlab.com" ? "/-/" : "/") +
        parsedUrl.inRepository.objectType + "/" + parsedUrl.inRepository.@ref + "/" +
        parsedUrl.inRepository.path);

    public static Result<string, LoadFromUrlSuccess> LoadFromUrl(string sourceUrl) =>
        LoadFromUrl(
            sourceUrl: sourceUrl,
            getRepositoryFilesPartialForCommit: GetRepositoryFilesPartialForCommitDefault);

    public static Result<string, LoadFromUrlSuccess> LoadFromUrl(
        string sourceUrl,
        Func<GetRepositoryFilesPartialForCommitRequest, Result<string, IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>>>> getRepositoryFilesPartialForCommit)
        => LoadFromUrl(sourceUrl, getRepositoryFilesPartialForCommit, openRepository: null);

    internal static Result<string, LoadFromUrlSuccess> LoadFromUrl(
        string sourceUrl,
        Func<GetRepositoryFilesPartialForCommitRequest, Result<string, IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>>>>? getRepositoryFilesPartialForCommit,
        Func<string, string, IReadOnlyDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>>, GitRemoteRepository>? openRepository)
    {
        using var branchResolution = GitBranchResolutionCache.BeginScope();
        var parsedUrl = ParseUrl(sourceUrl);

        if (parsedUrl is null)
            return "Failed to parse string '" + sourceUrl + "' as GitHub or GitLab URL.";

        var cloneUrl = parsedUrl.repository + ".git";

        var refName =
            RefCanonicalNameFromPathComponentInGitHubRepository(
                parsedUrl.inRepository is { } location ? Uri.UnescapeDataString(location.@ref) : null);

        getRepositoryFilesPartialForCommit ??= GetRepositoryFilesPartialForCommitDefault;

        return
            GetCommitFromReference(cloneUrl, refName)
            .AndThen(
                commit => getRepositoryFilesPartialForCommit(new(commit, [cloneUrl]))
                .AndThen(cached => LoadPinnedSource(parsedUrl, cloneUrl, commit, cached, openRepository)));
    }

    private static Result<string, LoadFromUrlSuccess> LoadPinnedSource(
        ParsedUrl parsedUrl,
        string cloneUrl,
        string commitSha,
        IReadOnlyDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>> cached,
        Func<string, string, IReadOnlyDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>>, GitRemoteRepository>? openRepository)
    {
        try
        {
            // Older Pine links could use /blob/<commit>/ to select the root tree.
            var location =
                parsedUrl.inRepository is { path.Length: > 0 } inRepository
                ?
                inRepository
                :
                new ParsedUrlInRepository(GitObjectType.tree, commitSha, "");

            string UrlAt(string id) => BackToUrl(parsedUrl with { inRepository = location with { @ref = id } });

            var path = DecodePath(location);

            var remote =
                openRepository is null
                ?
                GitRemoteRepository.Open(cloneUrl, commitSha, cachedFiles: cached)
                :
                openRepository(cloneUrl, commitSha, cached);

            var selected = remote.Find(path);

            if (selected is null)
                return "Git path not found: " + string.Join("/", path);

            if (location.objectType is GitObjectType.blob ? !selected.IsBlob : !selected.IsDirectory)
                return "Git path is not a " + location.objectType + ": " + string.Join("/", path);

            var tree = remote.ReadPath(path);
            var earliest = (Id: commitSha, Commit: remote.Commit);
            var visited = new HashSet<string> { commitSha };
            var pending = new Queue<string>(remote.Commit.ParentHashes);

            while (pending.TryDequeue(out var id))
            {
                if (!visited.Add(id))
                    continue;

                var commit = remote.ReadCommit(id);

                if (remote.Find(path, commit)?.Hash != selected.Hash)
                    continue;

                if (commit.Author.Timestamp < earliest.Commit.Author.Timestamp)
                    earliest = (id, commit);

                foreach (var parent in commit.ParentHashes)
                    pending.Enqueue(parent);
            }

            (string hash, CommitContent content) CommitAt(string id, GitObjects.CommitObject commit) =>
                (id,
                new CommitContent(
                    message: remote.ReadCommitMessage(id),
                    author: new GitParticipantSignature(commit.Author.Name, commit.Author.Email),
                    committer: new GitParticipantSignature(commit.Committer.Name, commit.Committer.Email)));

            var root = CommitAt(commitSha, remote.Commit);

            return
                new LoadFromUrlSuccess(
                    tree,
                    UrlAt(commitSha),
                    UrlAt(earliest.Id),
                    root,
                    earliest.Id == commitSha ? root : CommitAt(earliest.Id, earliest.Commit));
        }
        catch (Exception e) when (IsGitLoadError(e))
        {
            return "Failed to load from Git repository at " + commitSha + ": " + e.Message;
        }
    }

    internal static string[] DecodePath(ParsedUrlInRepository location) =>
        location.path.Split('/', StringSplitOptions.RemoveEmptyEntries).Select(Uri.UnescapeDataString).ToArray();

    private static bool IsGitLoadError(Exception error) =>
        error is
        ArgumentException or IOException or InvalidDataException or UnauthorizedAccessException or
        HttpRequestException or OperationCanceledException or IGitContextException or NotSupportedException;

    private static Result<string, IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>>> GetRepositoryFilesPartialForCommitDefault(
        GetRepositoryFilesPartialForCommitRequest request)
    {
        var cached = RepositoryFilesPartialForCommitCacheDefault?.FileStore.GetFileContent([request.commit]);

        return
            Result<string, IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>>>.ok(
                FileTreeExtensions.ToFlatDictionaryWithPathComparer(
                    cached is { } zip
                    ?
                    FileTree.FromSetOfFilesWithCommonFilePath(ZipArchive.EntriesFromZipArchive(zip))
                    .EnumerateFilesTransitive()
                    :
                    []));
    }

    public static Result<string, IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>>> GetRepositoryFilesPartialForBranchViaGitCore(
        string cloneUrl,
        string? branchName)
    {
        var refName = RefCanonicalNameFromPathComponentInGitHubRepository(branchName);

        return
            GetCommitFromReference(cloneUrl, refName)
            .MapError(err => "Failed to get commit from ref '" + refName + "': " + err)
            .AndThen(commitId => GetRepositoryFilesPartialForCommitViaGitCore(cloneUrl, commitId));
    }

    public static Result<string, IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>>> GetRepositoryFilesPartialForCommitViaGitCore(
        string cloneUrl,
        string commit) =>
        GetRepositoryFilesPartialForCommitViaGitCore(cloneUrl, commit, CancellationToken.None);

    internal static Result<string, IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>>> GetRepositoryFilesPartialForCommitViaGitCore(
        string cloneUrl,
        string commit,
        CancellationToken token)
    {
        try
        {
            if (!Uri.TryCreate(cloneUrl, UriKind.Absolute, out var uri) || uri.IsFile)
            {
                var files =
                    GitCommitTree.ReadLocalAsync(
                        Path.IsPathFullyQualified(cloneUrl) ? cloneUrl : uri?.LocalPath ?? cloneUrl,
                        commit,
                        name => name.Equals(".git", StringComparison.OrdinalIgnoreCase),
                        item => item.Entry.IsBlob,
                        long.MaxValue,
                        token).GetAwaiter().GetResult();

                return
                    Result<string, IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>>>.ok(
                        FileTreeExtensions.ToFlatDictionaryWithPathComparer(files));
            }

            return
                Result<string, IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>>>.ok(
                    GitRemoteRepository.Open(cloneUrl, commit, token)
                    .ReadPath([], token).ToFlatDictionaryWithPathComparer());
        }
        catch (Exception e) when (IsGitLoadError(e))
        {
            token.ThrowIfCancellationRequested();

            return
                "Failed to load from '" + cloneUrl + "' at commit " + commit + ": " + e.Message;
        }
    }

    // This method name is kept for backwards compatibility but now uses GitCore
    public static Result<string, IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>>> GetRepositoryFilesPartialForBranchViaLibGitSharpCheckout(
        string cloneUrl,
        string? branchName) =>
        GetRepositoryFilesPartialForBranchViaGitCore(cloneUrl, branchName);

    public static string RefCanonicalNameFromPathComponentInGitHubRepository(string? refPathComponent)
    {
        if (refPathComponent is null)
            return "HEAD";

        if (RefLooksLikeCommit(refPathComponent))
            return refPathComponent;

        return "refs/heads/" + refPathComponent;
    }

    public static Result<string, string> GetCommitFromReference(
        string cloneUrl,
        string referenceCanonicalName)
    {
        if (RefLooksLikeCommit(referenceCanonicalName))
            return Result<string, string>.ok(referenceCanonicalName.ToLowerInvariant());

        try
        {
            return
                Result<string, string>.ok(
                    referenceCanonicalName is "HEAD"
                    ?
                    GitBranchResolutionCache.Current.PinHead(cloneUrl)
                    :
                    GitBranchResolutionCache.Current.Pin(
                        cloneUrl,
                        referenceCanonicalName.StartsWith("refs/heads/", StringComparison.Ordinal)
                        ?
                        referenceCanonicalName["refs/heads/".Length..]
                        :
                        referenceCanonicalName));
        }
        catch (Exception e) when (IsGitLoadError(e))
        {
            return
                Result<string, string>.err(
                    "Failed to resolve reference '" + referenceCanonicalName + "': " + e.Message);
        }
    }

    public static Result<string, string> GetCommitFromReference(
        IImmutableSet<string> stack,
        IReadOnlyList<(string CanonicalName, string TargetIdentifier)> remoteReferences,
        string referenceCanonicalName)
    {
        if (RefLooksLikeCommit(referenceCanonicalName))
            return Result<string, string>.ok(referenceCanonicalName);

        if (stack.Contains(referenceCanonicalName))
            return Result<string, string>.err("Cyclic reference: '" + referenceCanonicalName + "'");

        var matchingReference =
            remoteReferences.FirstOrDefault(c => c.CanonicalName == referenceCanonicalName);

        if (matchingReference == default)
        {
            return
                Result<string, string>.err(
                    "Found no reference matching '" + referenceCanonicalName + "' (" + remoteReferences.Count +
                    " remote references)");
        }

        return
            GetCommitFromReference(
                stack.Add(referenceCanonicalName),
                remoteReferences,
                matchingReference.TargetIdentifier);
    }

    public static bool RefLooksLikeCommit(string reference) => GitBranchResolutionCache.IsCommit(reference);

    /// <summary>Compatibility entry point. Reads the committed files with GitCore without a checkout.</summary>
    public static IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>> GetRepositoryFilesPartialForCommitViaEnvironmentGitCheckout(
        string cloneUrl,
        string commit) =>
        GetRepositoryFilesPartialForCommitViaGitCore(cloneUrl, commit).Extract(error => throw new IOException(error));

    public record LoadFromUrlSuccess(
        FileTree tree,
        string urlInCommit,
        string urlInFirstParentCommitWithSameValueAtThisPath,
        (string hash, CommitContent content) rootCommit,
        (string hash, CommitContent content) firstParentCommitWithSameTree)
    {
        public ReadOnlyMemory<byte>? AsBlob =>
            tree switch
            {
                FileTree.FileNode blob => blob.Bytes,

                _ =>
                null
            };
    }

    public record CommitContent(
        string message,
        GitParticipantSignature author,
        GitParticipantSignature committer);

    public record GitParticipantSignature(
        string name,
        string email);
}

using GitCore;
using Pine.Core.Elm.LanguageServer;
using Pine.Core.Files;
using System;
using System.Collections.Generic;
using System.IO;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.Elm.LanguageServerAdapters;

/// <summary>Reads exact committed Elm inputs without a checkout, hooks, replacement refs, or network access.</summary>
public sealed class GitElmTestCommitSource : IElmTestCommitSource
{
    /// <inheritdoc/>
    public async Task<ElmTestSourceSnapshot> LoadCommitAsync(
        string projectUri,
        string commit,
        CancellationToken cancellationToken)
    {
        cancellationToken.ThrowIfCancellationRequested();

        if (!Uri.TryCreate(projectUri, UriKind.Absolute, out var uri) || !uri.IsFile)
        {
            throw new PineTestingProtocolException(
                "commitUnavailable",
                "Local Git snapshots require a file project URI.");
        }

        try
        {
            // Discover walks ancestors even when the project only exists in the requested commit.
            var worktree =
                GitWorkingTree.Discover(uri.LocalPath)
                ?? throw new PineTestingProtocolException("commitUnavailable", "No Git worktree for the requested project.");

            var files =
                await GitCommitTree.ReadLocalAsync(
                    worktree.RootDirectory,
                    commit,
                    name => name is ".git" or "elm-stuff" or "node_modules",
                    SelectFile,
                    LanguageServerTestingService.MaximumSnapshotBytes,
                    cancellationToken).ConfigureAwait(false);

            return
                new(
                    new Uri(worktree.RootDirectory.TrimEnd(Path.DirectorySeparatorChar) + Path.DirectorySeparatorChar).AbsoluteUri,
                    FileTree.FromSetOfFilesWithStringPath(files),
                    new Dictionary<string, int>());
        }
        catch (GitRepositoryException error) when (
            error.Context.Operation == nameof(GitObjectReader.ReadRootTreeIdAsync) &&
            error.Context.ObjectType is not (null or PackFile.ObjectType.Commit))
        {
            throw new PineTestingProtocolException("commitUnavailable", "The requested object is not a Git commit.");
        }
        catch (Exception error) when (error is GitObjectSizeLimitException or
            GitResourceLimitException { Context.ConfiguredLimit: LanguageServerTestingService.MaximumSnapshotBytes })
        {
            throw new PineTestingProtocolException("snapshotTooLarge", "Committed Elm input snapshot exceeds 64 MiB.");
        }
        catch (Exception error) when (error is IGitContextException or IOException or InvalidDataException or
            UnauthorizedAccessException or ArgumentException or InvalidOperationException or NotSupportedException or
            FormatException or OverflowException)
        {
            throw new PineTestingProtocolException("commitUnavailable", "Git snapshot lookup failed: " + error.Message);
        }

        static bool SelectFile(GitSnapshotTreeEntry item)
        {
            var name = item.Entry.Name;

            if (name != "elm.json" && !name.EndsWith(".elm", StringComparison.OrdinalIgnoreCase))
                return false;

            if (item.Entry.Mode is not ("100644" or "100755"))
            {
                throw new PineTestingProtocolException(
                    "invalidSource",
                    "Committed Elm input is not a regular file: " + string.Join('/', GitCommitTree.Path(item)));
            }

            return true;
        }
    }
}

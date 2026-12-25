using GitCore;
using Pine.Core.IO;
using System;
using System.IO;
using System.Threading;
using System.Threading.Tasks;

namespace Pine;

internal sealed class GitSnapshotMetadataCache(string directory) : IGitSnapshotCache
{
    private static readonly (PackFile.ObjectType Type, string Name)[] s_types =
        [(PackFile.ObjectType.Commit, "commits"), (PackFile.ObjectType.Tree, "trees")];

    public ValueTask<GitObjectReadResult<GitObject>> LookupAvailableObjectAsync(
        string objectId,
        CancellationToken cancellationToken = default)
    {
        foreach (var (type, name) in s_types)
        {
            cancellationToken.ThrowIfCancellationRequested();

            try
            {
                using var file =
                    new FileStream(
                        Path.Combine(directory, name, objectId),
                        FileMode.Open,
                        FileAccess.Read,
                        FileShare.Read | FileShare.Delete);

                using var buffer = new MemoryStream();
                file.CopyTo(buffer);
                cancellationToken.ThrowIfCancellationRequested();

                var data = buffer.GetBuffer().AsMemory(0, (int)buffer.Length);

                return
                    ValueTask.FromResult(
                        new GitObjectReadResult<GitObject>(
                            objectId,
                            GitObjectLookupStatus.Found,
                            new GitObject(type, data.Length, data, objectId),
                            null));
            }
            catch (FileNotFoundException)
            {
            }
            catch (DirectoryNotFoundException)
            {
            }
        }

        return
            ValueTask.FromResult(
                new GitObjectReadResult<GitObject>(objectId, GitObjectLookupStatus.Missing, null, null));
    }

    public ValueTask StoreAsync(GitObject value, CancellationToken cancellationToken = default)
    {
        foreach (var (type, name) in s_types)
        {
            if (value.Type != type)
                continue;

            cancellationToken.ThrowIfCancellationRequested();
            var target = Path.Combine(directory, name);
            Directory.CreateDirectory(target);
            AtomicFile.WriteAllBytes(Path.Combine(target, value.ObjectId), value.Data, cancellationToken);
            break;
        }

        return ValueTask.CompletedTask;
    }
}

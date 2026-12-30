using Pine.Core.Addressing;
using Pine.Core.Caching;
using Pine.Core.Elm;
using Pine.Core.Files;
using Pine.Core.Functional;
using Pine.Core.IO;
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Text;
using System.Threading;

namespace Pine.Elm019;

internal sealed class ElmMakeOutputCache(string directory, string compilerIdentity)
{
    private const string FormatVersion = "output-v1";

    private readonly FileStoreCache<ReadOnlyMemory<byte>, string> _store =
        new(
            new FileStoreFromSystemIOFile(
                directory,
                FileStoreFromSystemIOFile.FileStoreRetryOptions.NoRetry,
                atomicReplace: true),
            ["elm-make-ecmascript", FormatVersion],
            hash => hash,
            new Utf8Codec());

    internal Result<ElmMakeError, string> GetOrCompile(
        FileTree appFiles,
        IReadOnlyList<string> manifestPath,
        IReadOnlyList<string> entryPoint,
        ElmMakeOutputType outputType,
        ElmMakeFlavor flavor,
        IReadOnlyDictionary<ElmPackageIdentity, FileTree> packages,
        CancellationToken cancellationToken,
        Func<Result<ElmMakeError, string>> compile)
    {
        cancellationToken.ThrowIfCancellationRequested();

        // Keep output-v1 keys identical, even when a hit is the first request in a process.
        // The tree digests themselves are blobs in this key.
        var key =
            PineValueHashTree.ComputeListHash(
                [
                PineValueHashTree.ComputeStringHash(FormatVersion),
                PineValueHashTree.ComputeStringHash(compilerIdentity),
                HashTreeDigest(appFiles),
                HashPath(manifestPath),
                HashPath(entryPoint),
                PineValueHashTree.ComputeStringHash(outputType.ToString()),
                PineValueHashTree.ComputeStringHash(flavor.ToString()),
                PineValueHashTree.ComputeListHash(
                    [
                    .. packages.OrderBy(package => package.Key.Name, StringComparer.Ordinal).Select(
                        package => PineValueHashTree.ComputeListHash(
                            [
                            PineValueHashTree.ComputeStringHash(package.Key.Name),
                            PineValueHashTree.ComputeStringHash(package.Key.Version.ToString()),
                            HashTreeDigest(package.Value),
                            ])),
                    ]),
                ]);

        try
        {
            if (_store.TryGetValue(key, out var cached))
            {
                cancellationToken.ThrowIfCancellationRequested();
                return cached;
            }
        }
        catch (Exception exception) when (
            exception is IOException or UnauthorizedAccessException or InvalidDataException or DecoderFallbackException)
        {
            Console.Error.WriteLine($"Cannot use cached Elm make output: {exception.Message}");
        }

        var result = compile();

        if (result.IsOkOrNull() is { } output)
        {
            cancellationToken.ThrowIfCancellationRequested();

            try
            {
                _store.Set(key, output);
            }
            catch (Exception exception) when (exception is IOException or UnauthorizedAccessException or EncoderFallbackException)
            {
                Console.Error.WriteLine($"Cannot cache Elm make output: {exception.Message}");
            }
        }

        return result;
    }

    private static ReadOnlyMemory<byte> HashTreeDigest(FileTree tree) =>
        PineValueHashTree.ComputeBlobHash(PineValueHashTree.ComputeHashNotSorted(tree));

    private static ReadOnlyMemory<byte> HashPath(IReadOnlyList<string> path) =>
        PineValueHashTree.ComputeListHash([.. path.Select(PineValueHashTree.ComputeStringHash)]);

    private sealed class Utf8Codec : ICacheCodec<string>
    {
        private static readonly UTF8Encoding s_utf8 = new(false, true);

        public ReadOnlyMemory<byte> Encode(string value) => s_utf8.GetBytes(value);

        public string Decode(ReadOnlyMemory<byte> bytes) => s_utf8.GetString(bytes.Span);
    }
}

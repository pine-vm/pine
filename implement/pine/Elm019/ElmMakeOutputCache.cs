using Pine.Core.Addressing;
using Pine.Core.Caching;
using Pine.Core.Elm;
using Pine.Core.Encodings;
using Pine.Core.Files;
using Pine.Core.Functional;
using Pine.Core.IO;
using Pine.Core.PineLanguage;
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

        var key =
            PineValueHashTree.ComputeHash(
                PineValue.List(
                    [
                    StringEncoding.ValueFromString(FormatVersion),
                    StringEncoding.ValueFromString(compilerIdentity),
                    PineValue.Blob(PineValueHashTree.ComputeHashNotSorted(appFiles)),
                    EncodePath(manifestPath),
                    EncodePath(entryPoint),
                    StringEncoding.ValueFromString(outputType.ToString()),
                    StringEncoding.ValueFromString(flavor.ToString()),
                    PineValue.List(
                        [
                        .. packages.OrderBy(package => package.Key.Name, StringComparer.Ordinal).Select(
                            package => PineValue.List(
                                [
                                StringEncoding.ValueFromString(package.Key.Name),
                                StringEncoding.ValueFromString(package.Key.Version.ToString()),
                                PineValue.Blob(PineValueHashTree.ComputeHashNotSorted(package.Value)),
                                ])),
                        ]),
                    ]));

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

    private static PineValue EncodePath(IReadOnlyList<string> path) =>
        PineValue.List([.. path.Select(StringEncoding.ValueFromString)]);

    private sealed class Utf8Codec : ICacheCodec<string>
    {
        private static readonly UTF8Encoding s_utf8 = new(false, true);

        public ReadOnlyMemory<byte> Encode(string value) => s_utf8.GetBytes(value);

        public string Decode(ReadOnlyMemory<byte> bytes) => s_utf8.GetString(bytes.Span);
    }
}

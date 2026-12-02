using Pine.Core;
using Pine.Core.Addressing;
using Pine.Core.Files;
using Pine.Core.Functional;
using Pine.Core.IO;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Net;
using System.Net.Http;
using System.Net.Http.Headers;
using System.Runtime.InteropServices;
using System.Threading.Tasks;

namespace Pine;

public class BlobLibrary
{
    public static Func<Func<ReadOnlyMemory<byte>, ReadOnlyMemory<byte>?>, Func<ReadOnlyMemory<byte>, ReadOnlyMemory<byte>?>>?
        OverrideGetBlobWithSHA256;

    private static readonly string s_cacheDirectory = Path.Combine(Filesystem.PineDataCacheDirectory, "blob-library");

    private static string ContainerUrl => "https://kalmit.blob.core.windows.net/blob-library";

    public static (ReadOnlyMemory<byte> content, string cacheFilePath)?
        LoadFileForCurrentOs(
        IReadOnlyDictionary<OSPlatform, (string hash, string remoteSource)> dict)
    {
        var hashAndRemoteSource =
            dict.FirstOrDefault(c => RuntimeInformation.IsOSPlatform(c.Key)).Value;

        if (hashAndRemoteSource.hash is null)
            throw new Exception("Unknown OS: " + RuntimeInformation.OSDescription);

        var hash = Convert.FromHexString(hashAndRemoteSource.hash);

        return
            GetBlobWithSHA256Cached(
                hash,
                getIfNotCached:
                () => DownloadFromUrlAndExtractBlobWithMatchingHash(hashAndRemoteSource.remoteSource, hash));
    }

    public static ReadOnlyMemory<byte>? GetBlobWithSHA256(ReadOnlyMemory<byte> sha256)
    {
        try
        {
            var blobCandidate =
                OverrideGetBlobWithSHA256?.Invoke(hash => GetBlobWithSHA256Cached(hash)?.content)(sha256)
                ??
                GetBlobWithSHA256Cached(sha256)?.content;

            if (blobCandidate is null)
                return null;

            if (!(PineValueHashTree.ComputeHash(PineValue.Blob(blobCandidate.Value)).Span.SequenceEqual(sha256.Span) ||
                System.Security.Cryptography.SHA256.HashData(blobCandidate.Value.Span).AsSpan().SequenceEqual(
                    sha256.Span)))
            {
                return null;
            }

            return blobCandidate;
        }
        catch (Exception e)
        {
            throw new Exception(
                "Did not find blob with hash " + Convert.ToHexStringLower(sha256.Span),
                innerException: e);
        }
    }

    public static (ReadOnlyMemory<byte> content, string cacheFilePath)?
        GetBlobWithSHA256Cached(ReadOnlyMemory<byte> sha256) =>
        GetBlobWithSHA256Cached(sha256, null);

    public static (ReadOnlyMemory<byte> content, string cacheFilePath)?
        GetBlobWithSHA256Cached(
        ReadOnlyMemory<byte> sha256, Func<ReadOnlyMemory<byte>?>? getIfNotCached)
    {
        var sha256DirectoryName = "by-sha256";

        var fileName = Convert.ToHexStringLower(sha256.ToArray());

        var cacheFilePath = Path.Combine(s_cacheDirectory, sha256DirectoryName, fileName);

        var blobHasExpectedSHA256 = BlobHasSHA256(sha256);

        try
        {
            var fromCache = File.ReadAllBytes(cacheFilePath);

            if (blobHasExpectedSHA256(fromCache))
                return (fromCache, cacheFilePath);
        }
        catch
        { }

        string Url(bool useUppercaseForHash) =>
            ContainerUrl + "/" + sha256DirectoryName + "/" +
            (useUppercaseForHash ? fileName.ToUpperInvariant() : fileName);

        if (getIfNotCached is { } getIfNotCachedDelegate)
        {
            if (getIfNotCachedDelegate() is { } fromExplicitSource &&
                blobHasExpectedSHA256(fromExplicitSource))
            {
                return TryUpdateCacheAndContinueFromBlob(fromExplicitSource);
            }
        }

        (ReadOnlyMemory<byte> content, string cacheFilePath)
            TryUpdateCacheAndContinueFromBlob(ReadOnlyMemory<byte> responseContent)
        {
            if (!blobHasExpectedSHA256(responseContent))
            {
                throw new NotImplementedException("Received unexpected blob for '" + fileName + "'.");
            }

            Directory.CreateDirectory(Path.GetDirectoryName(cacheFilePath)!);

            try
            {
                File.WriteAllBytes(cacheFilePath, responseContent.ToArray());
            }
            catch (IOException)
            {
                // This happens sometimes because another process fetched the same blob and is already writing it to the file.
            }

            return (responseContent, cacheFilePath);
        }

        (ReadOnlyMemory<byte> content, string cacheFilePath)?
            TryUpdateCacheAndContinueFromHttpResponse(HttpResponseMessage httpResponse)
        {
            if (httpResponse.StatusCode is HttpStatusCode.NotFound)
                return null;

            if (!httpResponse.IsSuccessStatusCode)
            {
                throw new Exception(
                    "unexpected HTTP response status code in response from " +
                    httpResponse.RequestMessage?.RequestUri is { } requestUri
                    ?
                    requestUri.ToString()
                    :
                    "unknown" +
                    ": " + (int)httpResponse.StatusCode + " (" +
                    httpResponse.StatusCode + ") ('" + httpResponse.Content.ReadAsStringAsync().Result + "')");
            }

            var responseContent = httpResponse.Content.ReadAsByteArrayAsync().Result;

            return TryUpdateCacheAndContinueFromBlob(responseContent);
        }

        var httpResponse = DownloadViaHttp(Url(false));

        if (httpResponse.StatusCode is HttpStatusCode.NotFound)
        {
            //  2020-05-01 Maintain backward compatibility for now: Try for the file name using uppercase letters.

            try
            {
                return TryUpdateCacheAndContinueFromHttpResponse(DownloadViaHttp(Url(true)));
            }
            catch
            { }
        }

        return TryUpdateCacheAndContinueFromHttpResponse(httpResponse);
    }

    public static Result<string, ReadOnlyMemory<byte>> DownloadBlobViaHttpGetResponseBody(string sourceUrl) =>
        DownloadBlobViaHttpGetResponseBodyAsync(sourceUrl).Result;

    public static async Task<Result<string, ReadOnlyMemory<byte>>> DownloadBlobViaHttpGetResponseBodyAsync(
        string sourceUrl)
    {
        try
        {
            var httpResponse = await DownloadViaHttpAsync(sourceUrl);

            if (!httpResponse.IsSuccessStatusCode)
            {
                return
                    "Unexpected HTTP response status code: " + (int)httpResponse.StatusCode + " (" +
                    httpResponse.StatusCode +
                    ")";
            }

            var responseContent = await httpResponse.Content.ReadAsByteArrayAsync();

            return Result<string, ReadOnlyMemory<byte>>.ok(responseContent);
        }
        catch (Exception e)
        {
            return "Runtime exception: " + e;
        }
    }

    private static int DownloadViaHttpRetryCountDefault =>
        /*
         * Adapt to problem observed 2023-05-21 on environment windows-2022:
         * On that environment, the HTTP request sometimes failed with a runtime exception like the following:
         * 
         * System.Net.Http.HttpRequestException: The SSL connection could not be established, see inner exception.
         * ---> System.Security.Authentication.AuthenticationException: Authentication failed, see inner exception. 
         * ---> System.ComponentModel.Win32Exception: The Local Security Authority cannot be contacted
         * 
         * [...]
         * at System.Net.Http.ConnectHelper.EstablishSslConnectionAsync(SslClientAuthenticationOptions sslOptions, HttpRequestMessage request, Boolean async, Stream stream, CancellationToken cancellationToken)
         * at System.Net.Http.HttpConnectionPool.ConnectAsync(HttpRequestMessage request, Boolean async, CancellationToken cancellationToken)
         * at System.Net.Http.HttpConnectionPool.CreateHttp11ConnectionAsync(HttpRequestMessage request, Boolean async, CancellationToken cancellationToken)
         * at System.Net.Http.HttpConnectionPool.AddHttp11ConnectionAsync(QueueItem queueItem)
         * [...]
         * */
        1;

    public static HttpResponseMessage DownloadViaHttp(string url) =>
        DownloadViaHttpAsync(url).Result;

    public static async Task<HttpResponseMessage> DownloadViaHttpAsync(string url) =>
        await DownloadViaHttpAsync(url, retryCountLimit: DownloadViaHttpRetryCountDefault);

    public static async Task<HttpResponseMessage> DownloadViaHttpAsync(
        string url,
        int retryCountLimit) =>
        await RetryOnExceptionAsync<HttpResponseMessage, Exception>(
            retryCountLimit: retryCountLimit,
            async () => await DownloadViaHttpAsyncWithoutRetry(url),
            retryDelay: TimeSpan.FromSeconds(3));

    public static async Task<HttpResponseMessage> DownloadViaHttpAsyncWithoutRetry(string url)
    {
        /*
         * 2023-05-21 this method was observed to sporadically fail on environment windows-2022:
         * On that environment, the HTTP request sometimes failed with a runtime exception like the following:
         * 
         * System.Net.Http.HttpRequestException: The SSL connection could not be established, see inner exception.
         * ---> System.Security.Authentication.AuthenticationException: Authentication failed, see inner exception. 
         * ---> System.ComponentModel.Win32Exception: The Local Security Authority cannot be contacted
         * 
         * [...]
         * at System.Net.Http.ConnectHelper.EstablishSslConnectionAsync(SslClientAuthenticationOptions sslOptions, HttpRequestMessage request, Boolean async, Stream stream, CancellationToken cancellationToken)
         * at System.Net.Http.HttpConnectionPool.ConnectAsync(HttpRequestMessage request, Boolean async, CancellationToken cancellationToken)
         * at System.Net.Http.HttpConnectionPool.CreateHttp11ConnectionAsync(HttpRequestMessage request, Boolean async, CancellationToken cancellationToken)
         * at System.Net.Http.HttpConnectionPool.AddHttp11ConnectionAsync(QueueItem queueItem)
         * [...]
         * */

        var handler =
            new HttpClientHandler
            {
                AutomaticDecompression = DecompressionMethods.All
            };

        using var httpClient = new HttpClient(handler);

        httpClient.Timeout = TimeSpan.FromMinutes(4);
        httpClient.DefaultRequestHeaders.AcceptEncoding.Add(new StringWithQualityHeaderValue("gzip"));
        httpClient.DefaultRequestHeaders.AcceptEncoding.Add(new StringWithQualityHeaderValue("deflate"));

        return await httpClient.GetAsync(url);
    }

    public static ReadOnlyMemory<byte>? DownloadFromUrlAndExtractBlobWithMatchingHashFromListOfRemoteSources(
        IReadOnlyList<string> sourceUrls,
        ReadOnlyMemory<byte> sha256)
    {
        return
            sourceUrls
            .Select(
                sourceUrl =>
                DownloadFromUrlAndExtractBlobs(sourceUrl)
                .Where(BlobHasSHA256(sha256)).Cast<ReadOnlyMemory<byte>?>()
                .FirstOrDefault())
            .WhereHasValue()
            .FirstOrDefault(defaultValue: null);
    }

    public static ReadOnlyMemory<byte>? DownloadFromUrlAndExtractBlobWithMatchingHash(
        string sourceUrl,
        ReadOnlyMemory<byte> sha256)
    {
        return
            DownloadFromUrlAndExtractBlobs(sourceUrl)
            .Where(BlobHasSHA256(sha256)).Cast<ReadOnlyMemory<byte>?>()
            .FirstOrDefault();
    }

    public static Func<ReadOnlyMemory<byte>, bool> BlobHasSHA256(ReadOnlyMemory<byte> sha256) =>
        blobCandidate =>
        PineValueHashTree.ComputeHash(PineValue.Blob(blobCandidate)).Span.SequenceEqual(sha256.Span) ||
        System.Security.Cryptography.SHA256.HashData(blobCandidate.Span).AsSpan().SequenceEqual(sha256.Span);

    public static IEnumerable<ReadOnlyMemory<byte>> DownloadFromUrlAndExtractBlobs(string sourceUrl) =>
        DownloadFromUrlAndExtractTrees(sourceUrl)
        .SelectMany(tree => tree.EnumerateFilesTransitive().Select(blob => blob.fileContent));

    public static IEnumerable<FileTree> DownloadFromUrlAndExtractTrees(string sourceUrl)
    {
        var httpResponse = DownloadViaHttp(sourceUrl);

        if (!httpResponse.IsSuccessStatusCode)
        {
            yield break;
        }

        var responseContent = httpResponse.Content.ReadAsByteArrayAsync().Result;

        if (responseContent is null)
            yield break;

        yield return FileTree.File((ReadOnlyMemory<byte>)responseContent);

        var blobName = sourceUrl.Split('/', '\\').Last();

        foreach (var extracted in CommonMappings.ExtractTreesFromNamedBlob(blobName, responseContent))
            yield return extracted;
    }

    public static async Task<TResult> RetryOnExceptionAsync<TResult, TException>(
        int retryCountLimit,
        Func<Task<TResult>> operation)
        where TException : Exception =>
        await RetryOnExceptionAsync<TResult, TException>(retryCountLimit, operation, retryDelay: TimeSpan.Zero);

    public static async Task<TResult> RetryOnExceptionAsync<TResult, TException>(
        int retryCountLimit,
        Func<Task<TResult>> operation,
        TimeSpan retryDelay)
        where TException : Exception
    {
        var stopwatch = System.Diagnostics.Stopwatch.StartNew();

        ArgumentOutOfRangeException.ThrowIfNegativeOrZero(retryCountLimit);

        for (var attempts = 1; ; attempts++)
        {
            try
            {
                return await operation();
            }
            catch (TException e)
            {
                if (retryCountLimit < attempts)
                {
                    Console.WriteLine(
                        "Failed " + attempts +
                        " attempts in " + stopwatch.Elapsed.TotalSeconds +
                        " seconds, last exception is " + e.GetType().FullName + "(" + e.Message + ")");

                    throw; // rethrow the last exception if we have reached the limit of attempts
                }

                await Task.Delay(retryDelay); // wait before the next attempt
            }
        }
    }
}

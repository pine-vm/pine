using Pine.Core;
using Pine.Core.Files;
using Pine.Core.IO;
using Pine.Elm.Platform;
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Diagnostics;
using System.IO;
using System.Linq;
using System.Threading;
using System.Threading.Tasks;

namespace Pine;

public class VolatileProcessNative : VolatileProcess, IDisposable
{
    public record ReadAllFromNativeProcess(
        ReadOnlyMemory<byte> StdOut,
        ReadOnlyMemory<byte> StdErr,
        int? ExitCode);

    private static readonly ConcurrentDictionary<string, IEnumerable<FileTree>> loadedTreesFromUrl = new();

    private readonly Process process;

    private readonly string containerDirectory;

    private readonly ConcurrentQueue<ReadOnlyMemory<byte>> stdOutQueue = new();

    private readonly ConcurrentQueue<ReadOnlyMemory<byte>> stdErrQueue = new();

    private readonly CancellationTokenSource disposedCancellationTokenSource = new();

    private int disposed;

    public VolatileProcessNative(
        Func<byte[], byte[]?>? getFileFromHashSHA256,
        WebServiceInterface.CreateVolatileProcessNativeRequestStruct createRequest)
    {
        var executableFile =
            LoadBlob(
                loadedTreesFromUrl: loadedTreesFromUrl,
                getFileFromHashSHA256: getFileFromHashSHA256,
                hashSha256Base16: createRequest.ExecutableFile.HashSha256Base16,
                hintUrls: createRequest.ExecutableFile.HintUrls)
            .Extract(err => throw new Exception("Failed to load executable file: " + err));

        containerDirectory = Filesystem.CreateRandomDirectoryInTempDirectory();

        var executableFileNameAppendix = ExecutableFile.ExecutableFileNameAppendix;

        var mainExecutableFileName = "name-used-to-execute-file" + executableFileNameAppendix;
        var mainExecutableFilePathAbsolute = Path.Combine(containerDirectory, mainExecutableFileName);

        ExecutableFile.CreateAndWriteFileToPath(
            mainExecutableFilePathAbsolute,
            executableFile,
            makeExecutable: true);

        process =
            new Process
            {
                StartInfo =
                new ProcessStartInfo
                {
                    WorkingDirectory = containerDirectory,
                    FileName = mainExecutableFilePathAbsolute,
                    Arguments = createRequest.Arguments,
                    UseShellExecute = false,
                    RedirectStandardOutput = true,
                    RedirectStandardError = true,
                    RedirectStandardInput = true,
                    CreateNoWindow = true,
                },
            };

        foreach (var envString in createRequest.EnvironmentVariables)
            process.StartInfo.Environment[envString.Key] = envString.Value;

        process.Start();

        // Capture the streams before Dispose can release the process handle.
        var stdout = process.StandardOutput.BaseStream;
        var stderr = process.StandardError.BaseStream;
        var cancellation = disposedCancellationTokenSource.Token;

        Task.Run(() => ReadFromStreamToQueueLoopAsync(stdOutQueue, stdout, cancellation));
        Task.Run(() => ReadFromStreamToQueueLoopAsync(stdErrQueue, stderr, cancellation));
    }

    public void WriteToStdIn(ReadOnlyMemory<byte> data)
    {
        process.StandardInput.BaseStream.Write(data.Span);

        process.StandardInput.BaseStream.Flush();
    }

    public ReadAllFromNativeProcess ReadAll()
    {
        var stdOut = BytesConversions.Concat(stdOutQueue.DequeueAllEnumerable().ToList());
        var stdErr = BytesConversions.Concat(stdErrQueue.DequeueAllEnumerable().ToList());

        var exitCode =
            process.HasExited ? (int?)process.ExitCode : null;

        return new ReadAllFromNativeProcess(StdOut: stdOut, StdErr: stdErr, ExitCode: exitCode);
    }

    public static ReadOnlyMemory<byte> ReadAllFromStream(Stream stream)
    {
        var buffers = new List<ReadOnlyMemory<byte>>();

        while (true)
        {
            var buffer = new byte[0x10_000];

            var bytesRead = stream.Read(buffer, offset: 0, buffer.Length);

            if (bytesRead == 0)
                break;

            buffers.Add(buffer);
        }

        return BytesConversions.Concat(buffers);
    }

    public static async Task<long> ReadFromStreamToQueueLoopAsync(
        ConcurrentQueue<ReadOnlyMemory<byte>> queue,
        Stream stream,
        CancellationToken cancellationToken)
    {
        long aggregateBytesRead = 0;

        try
        {
            while (!cancellationToken.IsCancellationRequested)
            {
                var buffer = new byte[0x100_000];

                var bytesRead =
                    await stream.ReadAtLeastAsync(
                        buffer,
                        minimumBytes: 1,
                        throwOnEndOfStream: true,
                        cancellationToken: cancellationToken);

                if (bytesRead == 0)
                    continue;

                Interlocked.Add(ref aggregateBytesRead, bytesRead);

                queue.Enqueue(buffer.AsMemory()[..bytesRead]);
            }
        }
        catch (EndOfStreamException)
        {
        }
        catch (Exception) when (cancellationToken.IsCancellationRequested)
        {
            // The pipe may already be closed by process disposal.
        }

        return aggregateBytesRead;
    }

    public void Dispose()
    {
        if (Interlocked.Exchange(ref disposed, 1) != 0)
            return;

        try
        {
            disposedCancellationTokenSource.Cancel();

            if (!process.HasExited)
                process.Kill();

            // Kill is asynchronous. Wait before releasing handles and deleting the executable.
            process.WaitForExit();
        }
        finally
        {
            process.Dispose();
            disposedCancellationTokenSource.Dispose();

            try
            {
                Directory.Delete(containerDirectory, recursive: true);
            }
            catch (IOException)
            {
            }
            catch (UnauthorizedAccessException)
            {
            }
        }
    }
}

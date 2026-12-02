using Renci.SshNet;
using Renci.SshNet.Common;
using System;
using System.IO;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.Core.IO;

/// <summary>
/// An authenticated SSH connection that can run multiple independent commands on a remote host.
/// </summary>
public sealed class SshConnection : IDisposable
{
    private readonly SshClient _client;

    private SshConnection(SshClient client)
    {
        _client = client;
    }

    /// <summary>
    /// Connects using SSH password authentication and a trusted SHA-256 host key fingerprint.
    /// The fingerprint can include the OpenSSH <c>SHA256:</c> prefix.
    /// </summary>
    public static Task<SshConnection> ConnectAsync(
        string hostname,
        string username,
        string password,
        string hostKeySha256,
        int port = 22,
        TimeSpan? connectionTimeout = null,
        CancellationToken cancellationToken = default)
    {
        var expectedFingerprint = "SHA256:" + ParseFingerprint(hostKeySha256);

        return
            ConnectAsync(
                hostname,
                username,
                password,
                fingerprint => string.Equals(fingerprint, expectedFingerprint, StringComparison.Ordinal),
                port,
                connectionTimeout,
                cancellationToken,
                expectedFingerprint);
    }

    /// <summary>
    /// Connects using password authentication. The verifier must approve the server's
    /// OpenSSH-format SHA-256 fingerprint before authentication and on each rekey.
    /// </summary>
    public static Task<SshConnection> ConnectWithHostKeyVerifierAsync(
        string hostname,
        string username,
        string password,
        Func<string, bool> verifyHostKey,
        int port = 22,
        TimeSpan? connectionTimeout = null,
        CancellationToken cancellationToken = default) =>
        ConnectAsync(hostname, username, password, verifyHostKey, port, connectionTimeout, cancellationToken, null);

    private static async Task<SshConnection> ConnectAsync(
        string hostname,
        string username,
        string password,
        Func<string, bool> verifyHostKey,
        int port,
        TimeSpan? connectionTimeout,
        CancellationToken cancellationToken,
        string? expectedFingerprint)
    {
        ArgumentException.ThrowIfNullOrWhiteSpace(hostname);
        ArgumentException.ThrowIfNullOrWhiteSpace(username);
        ArgumentNullException.ThrowIfNull(password);
        ArgumentNullException.ThrowIfNull(verifyHostKey);
        ArgumentOutOfRangeException.ThrowIfLessThan(port, 1);
        ArgumentOutOfRangeException.ThrowIfGreaterThan(port, 65535);

        var client = new SshClient(hostname, port, username, password);
        string? rejectedFingerprint = null;
        var connected = false;

        try
        {
            if (connectionTimeout is { } timeout)
                client.ConnectionInfo.Timeout = timeout;

            client.HostKeyReceived +=
                (_, key) =>
                {
                    var fingerprint = "SHA256:" + key.FingerPrintSHA256;
                    key.CanTrust = verifyHostKey(fingerprint);

                    if (!key.CanTrust)
                        rejectedFingerprint = fingerprint;
                };

            await client.ConnectAsync(cancellationToken).ConfigureAwait(false);
            connected = true;
            return new SshConnection(client);
        }
        catch (SshConnectionException error) when (rejectedFingerprint is not null)
        {
            throw new HostKeyRejectedException(
                rejectedFingerprint,
                expectedFingerprint is null
                ?
                $"SSH host key rejected for {hostname}:{port}: {rejectedFingerprint}."
                :
                $"SSH host key mismatch for {hostname}:{port}. Expected {expectedFingerprint}, " +
                $"received {rejectedFingerprint}. Verify the host key independently.",
                error);
        }
        finally
        {
            if (!connected)
                client.Dispose();
        }
    }

    /// <summary>The server's host key was rejected before authentication completed.</summary>
    public sealed class HostKeyRejectedException : SshConnectionException
    {
        internal HostKeyRejectedException(string fingerprint, string message, Exception innerException)
            : base(message, innerException)
        {
            Fingerprint = fingerprint;
        }

        /// <summary>The rejected key's SHA-256 fingerprint in OpenSSH format.</summary>
        public string Fingerprint { get; }
    }

    internal static string ParseFingerprint(string hostKeySha256)
    {
        ArgumentException.ThrowIfNullOrWhiteSpace(hostKeySha256);

        const string Prefix = "SHA256:";

        var fingerprint =
            hostKeySha256.StartsWith(Prefix, StringComparison.Ordinal)
            ?
            hostKeySha256[Prefix.Length..]
            :
            hostKeySha256;

        Span<byte> digest = stackalloc byte[32];

        if (fingerprint.Length != 43 ||
            !Convert.TryFromBase64String(fingerprint + "=", digest, out var length) ||
            length != digest.Length ||
            !string.Equals(fingerprint, Convert.ToBase64String(digest).TrimEnd('='), StringComparison.Ordinal))
        {
            throw new ArgumentException("Expected an OpenSSH SHA-256 host key fingerprint.", nameof(hostKeySha256));
        }

        return fingerprint;
    }

    /// <summary>
    /// Starts a command without allocating a terminal. The remote login shell interprets
    /// <paramref name="commandText"/>; do not interpolate untrusted values into it.
    /// Cancellation and timeout attempt to stop the command but do not guarantee that its
    /// processes have terminated.
    /// </summary>
    public CommandExecution StartCommand(
        string commandText,
        TimeSpan? commandTimeout = null,
        CancellationToken cancellationToken = default)
    {
        ArgumentException.ThrowIfNullOrWhiteSpace(commandText);
        cancellationToken.ThrowIfCancellationRequested();

        var command = _client.CreateCommand(commandText);
        var started = false;

        try
        {
            if (commandTimeout is { } timeout)
                command.CommandTimeout = timeout;

            var completion = command.ExecuteAsync(cancellationToken);

            if (completion.IsCanceled)
                cancellationToken.ThrowIfCancellationRequested();

            var execution = new CommandExecution(command, completion);
            started = true;
            return execution;
        }
        finally
        {
            if (!started)
                command.Dispose();
        }
    }

    /// <inheritdoc />
    public void Dispose() => _client.Dispose();

    /// <summary>
    /// A remote command with separate byte streams. Drain both output streams concurrently
    /// to avoid buffering large amounts of output in memory.
    /// </summary>
    public sealed class CommandExecution : IDisposable
    {
        private readonly SshCommand _command;

        private readonly Task _completion;

        internal CommandExecution(SshCommand command, Task completion)
        {
            _command = command;
            _completion = completion;
        }

        /// <summary>Reads the remote command's stdout.</summary>
        public Stream StandardOutput => _command.OutputStream;

        /// <summary>Reads the remote command's stderr.</summary>
        public Stream StandardError => _command.ExtendedOutputStream;

        /// <summary>
        /// Opens stdin once while the command is still running. Dispose the returned stream
        /// to send EOF without closing stdout or stderr.
        /// </summary>
        public Stream OpenStandardInput() => _command.CreateInputStream();

        /// <summary>Waits for the remote command and returns the status reported by the server.</summary>
        public async Task<CommandExit> WaitForExitAsync()
        {
            await _completion.ConfigureAwait(false);
            return new CommandExit(_command.ExitStatus, _command.ExitSignal);
        }

        /// <inheritdoc />
        public void Dispose() => _command.Dispose();
    }

    /// <summary>The exit status and signal reported by the server, if supplied.</summary>
    /// <param name="ExitCode">The remote exit code, or null if not reported.</param>
    /// <param name="Signal">The name of the terminating signal, or null if not reported.</param>
    public readonly record struct CommandExit(int? ExitCode, string? Signal);
}

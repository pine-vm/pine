using Pine.Core.IO;
using System;
using System.IO;
using System.Net.Http;
using System.Text;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.CLI.Agent;

internal sealed class SshDockerAgentTransport(PineObjectStore objects) : IAgentTransport
{
    private const string Image = "pine-profiling:local";

    private const string Docker = "docker --host unix:///var/run/docker.sock";

    private const string Dial = Docker + " system dial-stdio";

    private const string Ready = "PINE_DOCKER_READY";

    private const string PasswordPrompt = "PINE_SUDO_PASSWORD";

    private static readonly TimeSpan s_sshTimeout = TimeSpan.FromSeconds(15);

    public async Task<IAgentEnvironment> StartAsync(
        Guid sessionId,
        WorkspaceSeed seed,
        AgentWorkerRequest worker,
        Func<string, CancellationToken, Task> confirmFingerprint,
        CancellationToken token)
    {
        var ssh = await ConnectWorkerAsync(worker, confirmFingerprint, token);

        HttpClient? http = null;
        using var setupTimeout = CancellationTokenSource.CreateLinkedTokenSource(token);
        setupTimeout.CancelAfter(TimeSpan.FromMinutes(15));
        var setup = setupTimeout.Token;

        try
        {
            var access = await RunAsync(ssh, Docker + " info", password: null, setup);
            string? sudo = null;

            if (access.ExitCode is not 0)
            {
                sudo = worker.Password;

                await RequireAsync(
                    ssh,
                    """
                    set -eu
                    if ! command -v docker >/dev/null 2>&1 || ! systemctl cat docker.service >/dev/null 2>&1; then
                        . /etc/os-release
                        test "$ID" = ubuntu || { echo 'Automatic Docker installation requires Ubuntu.' >&2; exit 1; }
                        export DEBIAN_FRONTEND=noninteractive
                        apt-get -o DPkg::Lock::Timeout=120 update
                        apt-get -o DPkg::Lock::Timeout=120 install -y docker.io
                    fi
                    systemctl start docker.service
                    docker --host unix:///var/run/docker.sock info
                    """,
                    sudo,
                    "Install or start Docker",
                    setup);
            }

            await RequireAsync(
                ssh,
                $$"""
                set -eu
                if ! {{Docker}} image inspect {{Image}} >/dev/null 2>&1; then
                    {{Docker}} build -t {{Image}} - <<'PINE_DOCKERFILE'
                FROM mcr.microsoft.com/dotnet/sdk:10.0
                RUN apt-get update && apt-get install -y --no-install-recommends git \
                    && rm -rf /var/lib/apt/lists/* \
                    && dotnet tool install dotnet-trace --tool-path /opt/tools \
                    && dotnet new console --name Smoke --output /opt/smoke \
                    && dotnet build /opt/smoke/Smoke.csproj -c Release \
                    && useradd --create-home --uid 10001 pine
                ENV PATH="/opt/tools:${PATH}" HOME=/home/pine
                USER pine
                PINE_DOCKERFILE
                fi
                """,
                sudo,
                "Prepare the session image",
                setup);

            http = CreateClient(ct => OpenTunnelAsync(ssh, sudo, ct));
            using var ping = await http.GetAsync("_ping", setup);
            ping.EnsureSuccessStatusCode();

            if (await ping.Content.ReadAsStringAsync(setup) != "OK")
                throw new IOException("Docker did not return OK to /_ping over SSH.");

            var environment = await new DockerAgentTransport(http, objects, Image).StartAsync(sessionId, seed, setup);
            return new OwnedEnvironment(environment, http, ssh);
        }
        catch (OperationCanceledException error) when (setup.IsCancellationRequested && !token.IsCancellationRequested)
        {
            http?.Dispose();
            ssh.Dispose();
            throw new TimeoutException("Worker Docker setup did not finish within 15 minutes.", error);
        }
        catch
        {
            http?.Dispose();
            ssh.Dispose();
            throw;
        }
    }

    internal static async Task<SshConnection> ConnectWorkerAsync(
        AgentWorkerRequest worker, Func<string, CancellationToken, Task> confirmFingerprint, CancellationToken token)
    {
        var known = await SshKnownHosts.FindAsync(worker.Hostname, worker.Port);
        var fingerprint = worker.Fingerprint;

        if (known.HasEntries)
        {
            return
                await SshConnection.ConnectWithHostKeyVerifierAsync(
                    worker.Hostname,
                    worker.Username,
                    worker.Password,
                    key => known.Trusts(key) && (fingerprint is null || key == fingerprint),
                    worker.Port,
                    s_sshTimeout,
                    token);
        }

        if (fingerprint is null)
        {
            fingerprint = await ProbeHostKeyAsync(worker, token);
            await confirmFingerprint(fingerprint, token);
        }

        return
            await SshConnection.ConnectAsync(
                worker.Hostname,
                worker.Username,
                worker.Password,
                fingerprint,
                worker.Port,
                s_sshTimeout,
                token);
    }

    private static async Task<string> ProbeHostKeyAsync(AgentWorkerRequest worker, CancellationToken token)
    {
        try
        {
            using var connection =
                await SshConnection.ConnectWithHostKeyVerifierAsync(
                    worker.Hostname,
                    worker.Username,
                    "",
                    _ => false,
                    port: worker.Port,
                    connectionTimeout: s_sshTimeout,
                    cancellationToken: token);

            throw new InvalidOperationException("The SSH handshake unexpectedly accepted an unknown key.");
        }
        catch (SshConnection.HostKeyRejectedException rejected)
        {
            return rejected.Fingerprint;
        }
    }

    private static async Task RequireAsync(
        SshConnection ssh, string script, string? password, string description, CancellationToken token)
    {
        var result = await RunAsync(ssh, script, password, token);

        if (result.ExitCode is not 0)
        {
            throw new IOException(
                $"{description} failed (exit {result.ExitCode?.ToString() ?? "unknown"}): {result.Error}");
        }
    }

    private static async Task<(int? ExitCode, string Error)> RunAsync(
        SshConnection ssh, string script, string? password, CancellationToken token)
    {
        var shell = "exec </dev/null\n" + script.ReplaceLineEndings("\n");
        using var command = ssh.StartCommand(Shell(shell, password is not null), cancellationToken: token);
        using var stderr = new StreamReader(command.StandardError, leaveOpen: true);
        var output = command.StandardOutput.CopyToAsync(Stream.Null, token);

        if (password is not null)
            await WaitForReadyAsync(command, stderr, password, token);

        var error = ReadErrorAsync(stderr, token);
        var exit = command.WaitForExitAsync();
        await Task.WhenAll(error, output, exit);

        return
            ((await exit).ExitCode,
            password is null ? await error : (await error).Replace(password, "[redacted]", StringComparison.Ordinal));
    }

    private static async Task<string> ReadErrorAsync(StreamReader reader, CancellationToken token)
    {
        var buffer = new char[4096];
        var count = await reader.ReadBlockAsync(buffer, token);
        var message = new string(buffer, 0, count).Trim();

        while (await reader.ReadAsync(buffer, token) > 0)
        {
        }

        return message;
    }

    internal static HttpClient CreateClient(Func<CancellationToken, ValueTask<Stream>> connect) =>
        new(
            new SocketsHttpHandler
            {
                UseProxy = false,
                AllowAutoRedirect = false,
                ConnectTimeout = s_sshTimeout,
                ConnectCallback = (_, ct) => connect(ct)
            })
        {
            BaseAddress = new Uri("http://docker/"),
            Timeout = Timeout.InfiniteTimeSpan
        };

    private static async ValueTask<Stream> OpenTunnelAsync(
        SshConnection ssh,
        string? password,
        CancellationToken token)
    {
        var command = ssh.StartCommand(Shell("exec " + Dial, password is not null), cancellationToken: token);

        try
        {
            using var stderr = new StreamReader(command.StandardError, leaveOpen: true);
            var input = await WaitForReadyAsync(command, stderr, password, token);
            return new TunnelStream(command, input ?? command.OpenStandardInput());
        }
        catch
        {
            command.Dispose();
            throw;
        }
    }

    private static string Shell(string script, bool sudo) =>
        (sudo ? "sudo -S -p " + Quote(PasswordPrompt + "\n") + " -- " : "") +
        "sh -c " + Quote($"printf '%s\\n' {Ready} >&2\n" + script);

    // Send credentials only when sudo asks; passwordless sudo leaves the channel untouched.
    private static async Task<Stream?> WaitForReadyAsync(
        SshConnection.CommandExecution command, StreamReader stderr, string? password, CancellationToken token)
    {
        Stream? stdin = null;
        var diagnostic = new StringBuilder();

        while (await stderr.ReadLineAsync().WaitAsync(token) is { } line)
        {
            if (line == Ready)
                return stdin;

            if (line == PasswordPrompt && password is not null)
            {
                if (stdin is not null)
                    throw new IOException("The worker rejected the sudo password.");

                stdin = command.OpenStandardInput();
                await WritePasswordAsync(stdin, password, token);
            }
            else if (diagnostic.Length < 4096)
            {
                diagnostic.AppendLine(line[..Math.Min(line.Length, 4096 - diagnostic.Length)]);
            }
        }

        var message = diagnostic.ToString().Trim();

        if (password is not null)
            message = message.Replace(password, "[redacted]", StringComparison.Ordinal);

        throw new IOException(
            "Could not start the worker command. Check Docker access and sudo permissions. " + message);
    }

    private static async Task WritePasswordAsync(Stream stdin, string password, CancellationToken token)
    {
        var bytes = Encoding.UTF8.GetBytes(password + "\n");

        try
        {
            await stdin.WriteAsync(bytes, token);
        }
        finally
        {
            System.Security.Cryptography.CryptographicOperations.ZeroMemory(bytes);
        }
    }

    private static string Quote(string text) => "'" + text.Replace("'", "'\\''", StringComparison.Ordinal) + "'";

    private sealed class TunnelStream(SshConnection.CommandExecution command, Stream stdin) : Stream
    {
        private Stream Stdout => command.StandardOutput;

        public override bool CanRead => true;

        public override bool CanWrite => true;

        public override bool CanSeek => false;

        public override long Length => throw new NotSupportedException();

        public override long Position { get => throw new NotSupportedException(); set => throw new NotSupportedException(); }

        public override void Flush() => stdin.Flush();

        public override int Read(byte[] buffer, int offset, int count) => Stdout.Read(buffer, offset, count);

        public override void Write(byte[] buffer, int offset, int count) => stdin.Write(buffer, offset, count);

        public override ValueTask<int> ReadAsync(Memory<byte> buffer, CancellationToken cancellationToken = default) =>
            Stdout.ReadAsync(buffer, cancellationToken);

        public override ValueTask WriteAsync(
            ReadOnlyMemory<byte> buffer,
            CancellationToken cancellationToken = default) =>
            stdin.WriteAsync(buffer, cancellationToken);

        public override long Seek(long offset, SeekOrigin origin) => throw new NotSupportedException();

        public override void SetLength(long value) => throw new NotSupportedException();

        protected override void Dispose(bool disposing)
        {
            if (disposing)
                command.Dispose();

            base.Dispose(disposing);
        }
    }

    private sealed class OwnedEnvironment(IAgentEnvironment environment, HttpClient http, SshConnection ssh) : IAgentEnvironment
    {
        public string Identity => environment.Identity;

        public string ImageIdentity => environment.ImageIdentity;

        public Task<AgentExecResult> ExecAsync(string[] arguments, CancellationToken token) =>
            environment.ExecAsync(arguments, token);

        public Task<PineObjectStore.StoredObject> ReadFileAsync(string path, bool artifact, CancellationToken token) =>
            environment.ReadFileAsync(path, artifact, token);

        public Task WriteFileAsync(string path, ReadOnlyMemory<byte> data, CancellationToken token) =>
            environment.WriteFileAsync(path, data, token);

        public Task<AgentContainerProcesses> ListProcessesAsync(CancellationToken token) =>
            environment.ListProcessesAsync(token);

        public Task<Pine.Core.Files.FileTree> SnapshotAsync(
            string directory,
            bool stopContainer,
            CancellationToken token) =>
            environment.SnapshotAsync(directory, stopContainer, token);

        public async ValueTask DisposeAsync()
        {
            try
            {
                await environment.DisposeAsync();
            }
            finally
            {
                http.Dispose();
                ssh.Dispose();
            }
        }
    }
}

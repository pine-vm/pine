using Pine.Core.IO;
using Renci.SshNet.Common;
using System;
using System.CommandLine;
using System.IO;
using System.Net.Sockets;
using System.Threading.Tasks;

namespace Pine.CLI;

public static class SshInfoCommand
{
    public static Command Create()
    {
        var hostname =
            new Option<string>("--hostname", ["--host"])
            {
                Required = true,
                Description = "SSH server hostname or IP address."
            };

        var port =
            new Option<int>("--port")
            {
                DefaultValueFactory = _ => 22,
                Description = "SSH server port."
            };

        NumericOptionParsing.SetIntegerParser(
            port,
            value => value is < 1 or > 65535 ? "--port must be between 1 and 65535." : null);

        var username =
            new Option<string>("--username")
            {
                Required = true,
                Description = "SSH login username."
            };

        var password =
            new Option<string?>("--password")
            {
                Description = "SSH password. Prefer PINE_SSH_PASSWORD or the hidden prompt to keep it out of arguments."
            };

        var hostKey =
            new Option<string?>("--host-key-sha256")
            {
                Description = "Trusted SSH SHA256 fingerprint. Otherwise use known_hosts or confirm an unknown key."
            };

        var command =
            new Command("info", "Report read-only information about an SSH worker.")
            {
                hostname,
                port,
                username,
                password,
                hostKey
            };

        command.SetAction(
            parseResult =>
            {
                return
                    RunAsync(
                        parseResult.GetRequiredValue(hostname),
                        parseResult.GetValue(port),
                        parseResult.GetRequiredValue(username),
                        parseResult.GetValue(password) ?? Environment.GetEnvironmentVariable("PINE_SSH_PASSWORD"),
                        parseResult.GetValue(hostKey)).GetAwaiter().GetResult();
            });

        return command;
    }

    private static async Task<int> RunAsync(
        string hostname,
        int port,
        string username,
        string? password,
        string? hostKey)
    {
        (string Name, string Command)[] probes =
            [
                ("Hostname", "hostname"),
                ("Operating system", "if [ -r /etc/os-release ]; then cat /etc/os-release; else uname -s; fi"),
                ("Kernel and architecture", "uname -srm"),
                ("Logical CPUs", "getconf _NPROCESSORS_ONLN"),
                ("Memory", "free -h"),
                ("Root filesystem", "df -h /"),
                ("Uptime", "uptime"),
                ("Docker",
                """
                if command -v docker >/dev/null 2>&1; then
                    docker --version && docker version --format 'Docker Engine {{.Server.Version}}'
                else
                    printf '%s\n' 'Docker is not on PATH.'
                fi
                """.ReplaceLineEndings("\n"))
            ];

        try
        {
            var timeout = TimeSpan.FromSeconds(15);
            var canPrompt = !Console.IsInputRedirected && !Console.IsOutputRedirected;
            var knownHosts = hostKey is null ? await SshKnownHosts.FindAsync(hostname, port) : null;

            if (knownHosts is { HasEntries: false })
            {
                if (!canPrompt)
                {
                    Console.Error.WriteLine(
                        $"No known_hosts key for {hostname}:{port}. Supply --host-key-sha256 or run interactively.");

                    return 1;
                }

                // End the handshake before prompting, so no password is sent or held waiting on the network.
                try
                {
                    using var untrusted =
                        await SshConnection.ConnectWithHostKeyVerifierAsync(
                            hostname,
                            username,
                            "",
                            _ => false,
                            port,
                            timeout);

                    throw new InvalidOperationException("SSH unexpectedly connected without a trusted key.");
                }
                catch (SshConnection.HostKeyRejectedException rejected)
                {
                    Console.WriteLine($"Unknown SSH host key for {hostname}:{port}: {rejected.Fingerprint}");
                    Console.Write("Verify the fingerprint independently. Trust this key for this connection? [y/N] ");

                    if (!string.Equals(Console.ReadLine()?.Trim(), "y", StringComparison.OrdinalIgnoreCase))
                    {
                        Console.Error.WriteLine("SSH host key not trusted; connection cancelled.");
                        return 1;
                    }

                    hostKey = rejected.Fingerprint;
                }
            }

            if (password is null)
            {
                if (!canPrompt)
                {
                    Console.Error.WriteLine(
                        "Set PINE_SSH_PASSWORD or supply --password when running non-interactively.");

                    return 1;
                }

                password = ReadLine.ReadPassword("SSH password: ");
            }

            using var connection =
                knownHosts is { HasEntries: true }
                ?
                await SshConnection.ConnectWithHostKeyVerifierAsync(
                    hostname,
                    username,
                    password,
                    knownHosts.Trusts,
                    port,
                    timeout)
                :
                await SshConnection.ConnectAsync(
                    hostname,
                    username,
                    password,
                    hostKey ?? throw new InvalidOperationException("Missing SSH host key."),
                    port,
                    timeout);

            var failed = false;

            foreach (var (name, command) in probes)
            {
                Console.WriteLine($"{name}:");

                using var execution = connection.StartCommand(command, commandTimeout: TimeSpan.FromSeconds(15));
                using var stdout = new StreamReader(execution.StandardOutput, leaveOpen: true);
                using var stderr = new StreamReader(execution.StandardError, leaveOpen: true);

                var output = stdout.ReadToEndAsync();
                var error = stderr.ReadToEndAsync();
                var completion = execution.WaitForExitAsync();
                await Task.WhenAll(output, error, completion);

                Console.Write(await output);
                Console.Error.Write(await error);

                var status = await completion;

                if (status is not { ExitCode: 0, Signal: null })
                {
                    Console.Error.WriteLine(
                        $"{name} probe failed (exit code: {status.ExitCode?.ToString() ?? "not reported"}, " +
                        $"signal: {status.Signal ?? "none"}).");

                    failed = true;
                }
            }

            return failed ? 1 : 0;
        }
        catch (SshConnection.HostKeyRejectedException error) when (hostKey is null)
        {
            Console.Error.WriteLine(
                $"{error.Message} It doesn't match a trusted, non-revoked key in known_hosts. " +
                "Verify the host key independently before updating known_hosts.");

            return 1;
        }
        catch (Exception error) when (
            error is SshException or SocketException or IOException or ArgumentException)
        {
            Console.Error.WriteLine($"SSH info failed: {error.Message}");
            return 1;
        }
    }
}

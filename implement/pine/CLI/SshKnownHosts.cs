using System;
using System.Collections.Generic;
using System.ComponentModel;
using System.Diagnostics;
using System.Globalization;
using System.IO;
using System.Security.Cryptography;
using System.Threading.Tasks;

namespace Pine.CLI;

internal sealed class SshKnownHosts
{
    private readonly HashSet<string> _trusted = new(StringComparer.Ordinal);

    private readonly HashSet<string> _revoked = new(StringComparer.Ordinal);

    private bool _hasCertificateAuthority;

    public bool HasEntries => _trusted.Count > 0 || _revoked.Count > 0 || _hasCertificateAuthority;

    public bool Trusts(string fingerprint) => _trusted.Contains(fingerprint) && !_revoked.Contains(fingerprint);

    public static async Task<SshKnownHosts> FindAsync(string hostname, int port)
    {
        var home = Environment.GetFolderPath(Environment.SpecialFolder.UserProfile);

        if (home.Length is 0)
            throw new IOException("Unable to find the user profile for SSH known_hosts.");

        var path = Path.Combine(home, ".ssh", "known_hosts");

        try
        {
            _ = File.GetAttributes(path);
        }
        catch (FileNotFoundException)
        {
            return new SshKnownHosts();
        }
        catch (DirectoryNotFoundException)
        {
            return new SshKnownHosts();
        }

        var host = hostname.ToLowerInvariant();
        var lookup = port is 22 ? host : $"[{host}]:{port.ToString(CultureInfo.InvariantCulture)}";

        var startInfo =
            new ProcessStartInfo("ssh-keygen")
            {
                UseShellExecute = false,
                RedirectStandardOutput = true,
                RedirectStandardError = true,
                ArgumentList = { "-F", lookup, "-f", path }
            };

        Process? process;

        try
        {
            process = Process.Start(startInfo);
        }
        catch (Win32Exception error)
        {
            throw new IOException(
                "Could not run ssh-keygen to read known_hosts. Install OpenSSH or supply --host-key-sha256.",
                error);
        }

        using var search = process ?? throw new IOException("Could not start ssh-keygen.");
        var output = search.StandardOutput.ReadToEndAsync();
        var errorOutput = search.StandardError.ReadToEndAsync();

        await Task.WhenAll(output, errorOutput, search.WaitForExitAsync());

        var matches = await output;
        var errors = await errorOutput;

        if (search.ExitCode is 1 && string.IsNullOrWhiteSpace(matches) && string.IsNullOrWhiteSpace(errors))
            return new SshKnownHosts();

        if (search.ExitCode is not 0 || !string.IsNullOrWhiteSpace(errors))
        {
            throw new IOException(
                $"Could not read SSH known_hosts (ssh-keygen exit {search.ExitCode}): {errors.TrimEnd()}");
        }

        return ParseMatches(matches);
    }

    internal static SshKnownHosts ParseMatches(string matches)
    {
        var result = new SshKnownHosts();
        using var reader = new StringReader(matches);

        while (reader.ReadLine() is { } line)
        {
            var fields = line.Split([' ', '\t'], StringSplitOptions.RemoveEmptyEntries);

            if (fields.Length is 0 || fields[0].StartsWith('#'))
                continue;

            var marker = fields[0].StartsWith('@') ? fields[0] : null;
            var keyIndex = marker is null ? 2 : 3;

            if (fields.Length <= keyIndex || marker is not (null or "@revoked" or "@cert-authority"))
                throw new IOException("Could not parse a matching SSH known_hosts entry.");

            byte[] key;

            try
            {
                key = Convert.FromBase64String(fields[keyIndex]);
            }
            catch (FormatException error)
            {
                throw new IOException("Could not decode a matching SSH known_hosts key.", error);
            }

            var fingerprint = "SHA256:" + Convert.ToBase64String(SHA256.HashData(key)).TrimEnd('=');

            if (marker is "@cert-authority")
                result._hasCertificateAuthority = true;

            else if (marker is "@revoked")
                result._revoked.Add(fingerprint);

            else
                result._trusted.Add(fingerprint);
        }

        return result;
    }
}

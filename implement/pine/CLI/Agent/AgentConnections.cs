using Pine.Core.IO;
using Renci.SshNet.Common;
using System;
using System.ClientModel;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Net;
using System.Net.Http;
using System.Net.Http.Headers;
using System.Net.Sockets;
using System.Text.Json;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.CLI.Agent;

/// <summary>Connection settings to save or test, optionally with a replacement credential.</summary>
internal sealed record AgentConnectionRequest(
    string Name, string Kind, string Target, string? Username = null, int Port = 22, string? Fingerprint = null,
    string? ModelId = null, string? CredentialEnvironment = null, string? Secret = null)
{
    public override string ToString() => $"Connection profile: {Kind}";
}

/// <summary>Saved connection settings and test metadata, excluding secret values.</summary>
internal sealed record AgentConnectionResponse(
    Guid Id, string Name, string Kind, string Target, string? Username, int Port, string? Fingerprint, string? ModelId,
    string? CredentialEnvironment, bool HasSavedSecret, string TestStatus, AgentConnectionTestResponse? LastTest);

/// <summary>Result of a read-only SSH or model provider test.</summary>
internal sealed record AgentConnectionTestResponse(
    string Status, string Stage, string Message, DateTimeOffset TestedAt,
    string? Fingerprint = null, string[]? ModelIds = null, string? TestedModelId = null);

internal interface IAgentConnections
{
    AgentConnectionResponse[] List();

    AgentConnectionResponse? Find(Guid id);

    AgentConnectionResponse Save(Guid? id, AgentConnectionRequest request);

    Task<AgentConnectionTestResponse> TestAsync(Guid? id, AgentConnectionRequest request, CancellationToken token);

    AgentWorkerRequest Worker(Guid id);

    AgentModelRequest Provider(Guid id, string? modelId);
}

internal sealed class AgentConnections(string directory, IAgentModel model) : IAgentConnections
{
    private readonly object _gate = new();

    public AgentConnectionResponse[] List()
    {
        lock (_gate)
        {
            return
                !Directory.Exists(directory)
                ?
                []
                :
                [
                .. Directory.EnumerateFiles(directory, "*.json")
                .Select(ReadProfile).OrderBy(profile => profile.Name).Select(Describe)
                ];
        }
    }

    public AgentConnectionResponse? Find(Guid id)
    {
        lock (_gate)
        {
            return Load(id) is { } profile ? Describe(profile) : null;
        }
    }

    public AgentConnectionResponse Save(Guid? id, AgentConnectionRequest request)
    {
        lock (_gate)
        {
            var old = id is { } existing ? Require(existing) : null;
            var settings = Prepare(old, request);
            var credentialId = settings.CredentialId;

            if (request.Secret is { Length: > 0 } secret)
                credentialId = ConnectionCredentials.Save(secret);

            var saved = settings with { CredentialId = credentialId };

            if (old?.LastTest is not null && saved with { Name = old.Name } != old)
                saved = saved with { TestStatus = "changed" };

            try
            {
                Write(saved);
            }
            catch
            {
                if (credentialId is { } created && old?.CredentialId != created)
                    ConnectionCredentials.Remove(created);

                throw;
            }

            if (old?.CredentialId is { } previous && previous != credentialId)
                ConnectionCredentials.Remove(previous);

            return Describe(saved);
        }
    }

    public async Task<AgentConnectionTestResponse> TestAsync(
        Guid? id,
        AgentConnectionRequest request,
        CancellationToken token)
    {
        var old = id is { } existing ? Require(existing) : null;
        var candidate = Prepare(old, request);
        var stage = "credential";
        string[]? models = null;
        AgentConnectionTestResponse result;
        using var timeout = CancellationTokenSource.CreateLinkedTokenSource(token);
        timeout.CancelAfter(TimeSpan.FromSeconds(30));
        var ct = timeout.Token;

        try
        {
            var secret = request.Secret is { Length: > 0 } input ? input : ReadSecret(candidate);

            if (candidate.Kind == "ssh")
            {
                var worker = ToWorker(candidate, secret);
                stage = "ssh_connect";

                using var ssh =
                    await SshDockerAgentTransport.ConnectWorkerAsync(
                        worker,
                        (fingerprint, _) => throw new UnknownHostKeyException(fingerprint),
                        ct);

                stage = "ssh_command";
                using var command = ssh.StartCommand("true", cancellationToken: ct);
                var output = command.StandardOutput.CopyToAsync(Stream.Null, ct);
                var errors = command.StandardError.CopyToAsync(Stream.Null, ct);
                var exit = command.WaitForExitAsync();
                await Task.WhenAll(output, errors, exit);

                result =
                    (await exit).ExitCode is 0
                    ?
                    Result("passed", "SSH trust, login, and command execution passed.")
                    :
                    Result("failed", "SSH login succeeded, but the test command failed.");
            }
            else
            {
                var target =
                    AgentModelTarget.Parse(
                        new AgentModelRequest(candidate.Target, candidate.ModelId ?? "test", secret));

                var key = target.ResolveApiKey();
                stage = "model_authentication";
                using var list = new HttpRequestMessage(HttpMethod.Get, new Uri(target.Endpoint, "models"));
                list.Headers.Authorization = new AuthenticationHeaderValue("Bearer", key);

                using var response =
                    await AgentModel.Http.SendAsync(list, HttpCompletionOption.ResponseHeadersRead, ct);

                var listSupported =
                    response.StatusCode is not (HttpStatusCode.NotFound or HttpStatusCode.MethodNotAllowed);

                if (listSupported)
                {
                    response.EnsureSuccessStatusCode();
                    await response.Content.LoadIntoBufferAsync(1024 * 1024, ct);
                    using var document = JsonDocument.Parse(await response.Content.ReadAsByteArrayAsync(ct));

                    models =
                        [
                        .. document.RootElement.GetProperty("data").EnumerateArray()
                        .Select(item => item.GetProperty("id").GetString()).OfType<string>()
                        ];
                }

                if (candidate.ModelId is not null)
                {
                    stage = "model_access";

                    var payload =
                        JsonSerializer.SerializeToUtf8Bytes(
                            new
                            {
                                model = target.Id,
                                input = "Reply with OK.",
                                max_output_tokens = 64,
                                store = false
                            });

                    var reply = await model.RespondAsync(target, payload, ct);

                    result =
                        reply.TryGetProperty("status", out var status) && status.GetString() is "completed"
                        ?
                        Result("passed", "The model completed a synthetic Responses API request.")
                        :
                        Result("failed", "The endpoint responded, but the model did not complete the request.");
                }
                else
                {
                    result =
                        listSupported
                        ?
                        Result("passed", "Endpoint accepted the model-list request. No model was tested.")
                        :
                        Result("not_tested", "Model listing is unsupported. Enter a model ID to test access.");
                }
            }
        }
        catch (UnknownHostKeyException error)
        {
            stage = "ssh_host_key";

            result =
                Result(
                    "confirmation_required",
                    "Verify this fingerprint independently before trusting it.",
                    error.Fingerprint);
        }
        catch (SshConnection.HostKeyRejectedException)
        {
            stage = "ssh_host_key";
            result = Result("failed", "The SSH host key did not match a trusted key.");
        }
        catch (SshAuthenticationException)
        {
            stage = "ssh_authentication";
            result = Result("failed", "The SSH server rejected the credentials.");
        }
        catch (OperationCanceledException) when (!token.IsCancellationRequested)
        {
            result = Result("failed", "Connection test timed out.");
        }
        catch (Exception error) when (error is ClientResultException or HttpRequestException or SocketException or
            SshException or IOException or ArgumentException or JsonException or KeyNotFoundException or InvalidOperationException)
        {
            int? status =
                error switch
                {
                    ClientResultException sdk => sdk.Status,
                    HttpRequestException http when http.StatusCode is { } code => (int)code,

                    _ =>
                    null
                };

            result =
                Result(
                    "failed",
                    status is { } httpStatus
                    ?
                    $"Endpoint returned HTTP {httpStatus}."
                    :
                    $"Connection test failed during {stage} ({error.GetType().Name}).");
        }

        lock (_gate)
        {
            if (old is not null && candidate == old && string.IsNullOrEmpty(request.Secret) && Load(old.Id) == old)
                Write(old with { LastTest = result, TestStatus = result.Status });
        }

        return result;

        AgentConnectionTestResponse Result(string status, string message, string? fingerprint = null) =>
            new(status, stage, message, DateTimeOffset.UtcNow, fingerprint, models, candidate.ModelId);
    }

    public AgentWorkerRequest Worker(Guid id)
    {
        var profile = Require(id);

        if (profile.Kind != "ssh")
            throw new ArgumentException("The selected profile is not an SSH worker.");

        return ToWorker(profile, ReadSecret(profile));
    }

    public AgentModelRequest Provider(Guid id, string? modelId)
    {
        var profile = Require(id);

        if (profile.Kind != "model")
            throw new ArgumentException("The selected profile is not a model provider.");

        return
            new AgentModelRequest(
                profile.Target,
                modelId ??
                profile.ModelId ??
                throw new ArgumentException("Select a model ID for the saved provider."),
                ReadSecret(profile));
    }

    private static AgentWorkerRequest ToWorker(Profile profile, string? secret) =>
        new(
            profile.Target,
            profile.Username!,
            secret ?? throw new ArgumentException("The worker has no SSH credential."),
            profile.Port,
            profile.Fingerprint);

    private static string? ReadSecret(Profile profile)
    {
        try 
        {
            return ConnectionCredentials.Read(profile.CredentialEnvironment, profile.CredentialId);
        }
        catch (IOException error) 
        {
            throw new ArgumentException(error.Message, error);
        }
    }

    private static Profile Prepare(Profile? old, AgentConnectionRequest request)
    {
        ArgumentException.ThrowIfNullOrWhiteSpace(request.Name);
        ArgumentException.ThrowIfNullOrWhiteSpace(request.Target);

        if (request.Kind is not ("ssh" or "model") || (old is not null && old.Kind != request.Kind))
        {
            throw new ArgumentException(
                "Select SSH worker or model provider; the kind of a saved connection cannot change.");
        }

        var target = request.Target.Trim();
        var modelId = string.IsNullOrWhiteSpace(request.ModelId) ? null : request.ModelId.Trim();

        if (request.Kind == "model")
            target = AgentModelTarget.Parse(new AgentModelRequest(target, modelId ?? "test")).Endpoint.AbsoluteUri;

        else if (Uri.CheckHostName(target) == UriHostNameType.Unknown || request.Port is < 1 or > 65535 ||
            string.IsNullOrWhiteSpace(request.Username))
        {
            throw new ArgumentException("Supply an SSH hostname, username, and valid port.");
        }

        var fingerprint = string.IsNullOrWhiteSpace(request.Fingerprint) ? null : request.Fingerprint.Trim();

        if (fingerprint is not null &&
            (!fingerprint.StartsWith("SHA256:", StringComparison.Ordinal) || fingerprint.Length != 50))
        {
            throw new ArgumentException("Supply an OpenSSH SHA256 host fingerprint.");
        }

        var environment =
            string.IsNullOrWhiteSpace(request.CredentialEnvironment) ? null : request.CredentialEnvironment.Trim();

        if (environment is not null &&
            (environment.Any(c => !char.IsAsciiLetterOrDigit(c) && c != '_') ||
            !string.IsNullOrEmpty(request.Secret)))
        {
            throw new ArgumentException("Supply either an environment variable name or a secret.");
        }

        if (string.Equals(environment, "OPENAI_API_KEY", StringComparison.OrdinalIgnoreCase) &&
            (request.Kind != "model" || target != AgentModelTarget.DefaultEndpoint))
        {
            throw new ArgumentException("OPENAI_API_KEY can only be used with the official OpenAI endpoint.");
        }

        var sameIdentity =
            old is not null && old.Target == target && old.Username == request.Username && old.Port == request.Port;

        if (!sameIdentity && (old?.CredentialId is not null || old?.CredentialEnvironment is not null) &&
            string.IsNullOrEmpty(request.Secret) &&
            (environment is null ||
            string.Equals(environment, old.CredentialEnvironment, StringComparison.OrdinalIgnoreCase)))
        {
            throw new ArgumentException(
                "Changing the connection identity requires a different credential reference or a replacement secret.");
        }

        var keep = sameIdentity && string.IsNullOrEmpty(request.Secret) && environment is null;

        return
            new(
                old?.Id ?? Guid.NewGuid(),
                request.Name.Trim(),
                request.Kind,
                target,
                request.Username,
                request.Port,
                fingerprint,
                modelId,
                keep ? old!.CredentialEnvironment : environment,
                keep ? old!.CredentialId : null,
                old?.TestStatus ?? "not_tested",
                old?.LastTest);
    }

    private Profile Require(Guid id) => Load(id) ?? throw new ArgumentException("Connection profile was not found.");

    private string PathFor(Guid id) => Path.Combine(directory, id.ToString("N") + ".json");

    private Profile? Load(Guid id) => File.Exists(PathFor(id)) ? ReadProfile(PathFor(id)) : null;

    private static Profile ReadProfile(string path) =>
        JsonSerializer.Deserialize<Profile>(File.ReadAllBytes(path), AgentJournal.Json)
        ?? throw new InvalidDataException("A saved connection profile is invalid.");

    private void Write(Profile profile)
    {
        Directory.CreateDirectory(directory);
        AtomicFile.WriteAllBytes(PathFor(profile.Id), JsonSerializer.SerializeToUtf8Bytes(profile, AgentJournal.Json));
    }

    private static AgentConnectionResponse Describe(Profile profile) =>
        new(
            profile.Id,
            profile.Name,
            profile.Kind,
            profile.Target,
            profile.Username,
            profile.Port,
            profile.Fingerprint,
            profile.ModelId,
            profile.CredentialEnvironment,
            profile.CredentialId is not null,
            profile.TestStatus,
            profile.LastTest);

    private sealed record Profile(Guid Id, string Name, string Kind, string Target, string? Username, int Port, string? Fingerprint,
        string? ModelId, string? CredentialEnvironment, Guid? CredentialId, string TestStatus, AgentConnectionTestResponse? LastTest);

    private sealed class UnknownHostKeyException(string fingerprint) : Exception
    {
        public string Fingerprint => fingerprint;
    }
}

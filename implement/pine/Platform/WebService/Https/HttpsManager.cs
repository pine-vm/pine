using Microsoft.Extensions.Hosting;
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Net;
using System.Net.Security;
using System.Security.Cryptography;
using System.Security.Cryptography.X509Certificates;
using System.Text.Json;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.Platform.WebService.Https;

internal sealed record CertificateStatus(
    string Authority, string Issuer, string Serial, DateTimeOffset ValidFrom, DateTimeOffset Expires, DateTimeOffset RenewAt);

internal sealed record DomainStatus(
    string Address, DomainPolicy Policy, string State, CertificateStatus? Certificate,
    string? Attempting, DateTimeOffset? NextAttempt, string? Message);

internal sealed record ManagedCertificate(
    string Directory, string? RenewalId, SslStreamCertificateContext Context, CertificateStatus Status)
{
    public bool Valid(DateTimeOffset now) => Status.ValidFrom <= now && Status.Expires > now;

    public static ManagedCertificate Load(string address, Authority authority, CertificateFiles files)
    {
        var leaf = X509Certificate2.CreateFromPem(files.Chain, files.Key);

        if (!leaf.MatchesHostname(address, allowWildcards: false, allowCommonName: false))
        {
            leaf.Dispose();
            throw new InvalidDataException("Certificate SAN does not match the requested address.");
        }

        var chain = new X509Certificate2Collection();
        chain.ImportFromPem(files.Chain);
        chain.Remove(leaf);

        if (OperatingSystem.IsWindows())
        {
            using var pemLeaf = leaf;
            leaf = ImportForSchannel(pemLeaf);
        }

        var context = SslStreamCertificateContext.Create(leaf, chain, offline: true);
        var start = new DateTimeOffset(leaf.NotBefore.ToUniversalTime());
        var end = new DateTimeOffset(leaf.NotAfter.ToUniversalTime());
        var lifetime = end - start;
        var renew = start + lifetime * (lifetime.TotalDays <= 10 ? 0.5 : 2.0 / 3);

        if (files.SuggestedRenewal is { } suggested && suggested > start && suggested < end - lifetime * 0.1)
            renew = suggested;

        return
            new(
                authority.Directory,
                files.RenewalId,
                context,
                new(authority.Id, leaf.Issuer, leaf.SerialNumber, start, end, renew));
    }

    private static X509Certificate2 ImportForSchannel(X509Certificate2 certificate)
    {
        // Schannel cannot use the ephemeral key from CreateFromPem. Like Kestrel's PEM loader,
        // import through PKCS#12 so Windows can reopen the key for the certificate's lifetime.
        var pfx = certificate.ExportPkcs12(Pkcs12ExportPbeParameters.Pbes2Aes256Sha256, string.Empty);

        try
        {
            return X509CertificateLoader.LoadPkcs12(pfx, string.Empty, X509KeyStorageFlags.DefaultKeySet);
        }
        finally
        {
            CryptographicOperations.ZeroMemory(pfx);
        }
    }
}

/// <summary>
/// One worker per server. Admin edits and reservations are committed under the same lock.
/// Network operations run outside it. TLS selection never calls an issuer.
/// </summary>
internal sealed class HttpsManager : BackgroundService
{
    private sealed record Settings(HttpsConfiguration Configuration, Dictionary<string, DomainPolicy?> Domains);

    private sealed record Job(string Address, Authority Authority, string? RenewalId, CancellationTokenSource Cancel);

    private readonly object gate = new();

    private readonly HttpsStorage storage;

    private readonly FileStream lease;

    private readonly string settingsPath;

    private readonly string limitsPath;

    private readonly IssuanceLimits limits;

    private readonly Dictionary<string, ManagedCertificate> certificates = [];

    private readonly HashSet<string> brokenCache = [];

    private readonly SemaphoreSlim wake = new(0, 1);

    private Settings settings;

    private Job? active;

    private bool disposed;

    private string? unavailable = "Public listeners have not started.";

    public readonly ConcurrentDictionary<(string Address, string Token), string> Challenges = new();

    public readonly HttpsLog Log;

    public int HttpsPort { get; private set; }

    public HttpsManager(HttpsStorage storage)
    {
        this.storage = storage;
        settingsPath = Path.Combine(storage.State, "settings.json");
        limitsPath = Path.Combine(storage.State, "limits.json");
        lease = storage.Open();

        try
        {
            settings = HttpsStorage.Read<Settings>(settingsPath) ?? new(new([Authority.Presets[0]]), []);
            limits = HttpsStorage.Read<IssuanceLimits>(limitsPath) ?? new();
            Log = new(storage.Logs, storage.LogFileLimit);
            Log.Write("service.start", "Loading HTTPS policies and existing certificates.");

            foreach (var address in settings.Domains.Keys)
                Restore(address);
        }
        catch
        {
            lease.Dispose();
            throw;
        }
    }

    public void Listeners(int httpPort, int httpsPort)
    {
        lock (gate)
        {
            HttpsPort = httpsPort;
            unavailable = httpPort == 0 || httpsPort == 0 ? "HTTP-01 needs HTTP and HTTPS listeners." : null;
            Log.Write("listener.start", $"HTTP port {httpPort}, HTTPS port {httpsPort}. {unavailable}");
            Signal();
        }
    }

    public object Configuration()
    {
        lock (gate)
        {
            return
                new { configuration = settings.Configuration.PublicView(), presets = Authority.Presets, unavailable };
        }
    }

    public void Configure(HttpsConfiguration config)
    {
        lock (gate)
        {
            var normalized = config.Normalize(settings.Configuration, settings.Domains.Values.OfType<DomainPolicy>());

            if (Same(normalized, settings.Configuration))
                return;

            var changed = settings with { Configuration = normalized };
            HttpsStorage.Save(settingsPath, changed);
            settings = changed;

            Log.Write(
                "configuration.changed",
                "Authority preference: " +
                string.Join(
                    ", ",
                    normalized.Authorities.Select(
                        a => $"{a.Id} ({new Uri(a.Directory).Host}, accepted={a.AcceptTerms})")));

            foreach (var address in settings.Domains.Keys)
                Restore(address);

            CancelIfRemoved();
            Signal();
        }
    }

    private static bool Same<T>(T left, T right) =>
        JsonSerializer.Serialize(left, HttpsConfiguration.Json) ==
        JsonSerializer.Serialize(right, HttpsConfiguration.Json);

    public DomainStatus? Change(string address, DomainPolicy? policy)
    {
        lock (gate)
        {
            if (policy != null)
            {
                settings.Configuration.CheckAuthorities(policy);

                if (policy.DefaultForIp &&
                    (!IPAddress.TryParse(address, out _) ||
                    settings.Domains.Any(p => p.Key != address && p.Value?.DefaultForIp == true)))
                {
                    throw new ArgumentException("Only one IP address may be the default for connections without SNI.");
                }
            }

            var old = settings.Domains.GetValueOrDefault(address);

            if (!Same(old, policy))
            {
                var changed = settings with { Domains = new(settings.Domains) { [address] = policy } };
                HttpsStorage.Save(settingsPath, changed);
                settings = changed;

                Log.Write(
                    policy == null ? "domain.removed" : old == null ? "domain.added" : "domain.changed",
                    JsonSerializer.Serialize(policy, HttpsConfiguration.Json),
                    address);

                Restore(address);
                CancelIfRemoved();
                Signal();
            }

            return Status(address);
        }
    }

    private void CancelIfRemoved()
    {
        if (active is { } job && !Candidates(job.Address).Any(a => a.Directory == job.Authority.Directory))
            job.Cancel.Cancel();
    }

    public void Check(string address)
    {
        lock (gate)
        {
            if (settings.Domains.GetValueOrDefault(address) == null)
                return;

            Log.Write("domain.check", "Rechecking cache and schedule. Cooldowns remain in effect.", address);
            Restore(address);
            Signal();
        }
    }

    private void Signal()
    {
        if (wake.CurrentCount == 0)
            wake.Release();
    }

    private IEnumerable<Authority> Candidates(string address) =>
        settings.Domains.GetValueOrDefault(address) is { Https: "automatic" } policy
        ?
        settings.Configuration.Candidates(address, policy)
        :
        [];

    private void Restore(string address)
    {
        brokenCache.Remove(address);
        certificates.Remove(address, out var previous);

        foreach (var authority in Candidates(address))
        {
            try
            {
                if (HttpsStorage.Read<CertificateFiles>(storage.CertificatePath(authority.Directory, address)) is
                    not { } files)
                {
                    continue;
                }

                var cert = ManagedCertificate.Load(address, authority, files);

                if (!certificates.TryGetValue(address, out var old) || old.Status.ValidFrom < cert.Status.ValidFrom)
                    certificates[address] = cert;
            }
            catch (Exception e)
            {
                brokenCache.Add(address);

                if (previous?.Directory == authority.Directory && previous.Valid(DateTimeOffset.UtcNow))
                    certificates[address] = previous;

                Log.Write(
                    "certificate.unreadable",
                    $"Automatic orders suspended. Check storage ({e.GetType().Name}).",
                    address,
                    authority.Id);
            }
        }

        if (certificates.TryGetValue(address, out var restored))
        {
            Log.Write(
                "certificate.loaded",
                $"Serial {restored.Status.Serial}, expires {restored.Status.Expires:O}, renewal {restored.Status.RenewAt:O}.",
                address,
                restored.Status.Authority);
        }
    }

    public DomainStatus[] List()
    {
        lock (gate)
        {
            return [.. settings.Domains.Keys.Order().Select(Status).OfType<DomainStatus>()];
        }
    }

    public DomainStatus? Status(string address)
    {
        lock (gate)
        {
            if (settings.Domains.GetValueOrDefault(address) is not { } policy)
                return null;

            var cert = certificates.GetValueOrDefault(address);
            var now = DateTimeOffset.UtcNow;
            var candidates = Candidates(address).ToArray();
            var pending = active?.Address == address ? active.Authority.Id : null;

            var blocked =
                policy.Https == "off"
                ?
                "HTTPS disabled."
                :
                unavailable ??
                (candidates.Length == 0
                ?
                "Choose an eligible authority and accept its terms."
                :
                brokenCache.Contains(address) ? "Unreadable certificate cache. Repair storage and recheck." : null);

            var waits = candidates.Select(a => limits.Get(a.Directory, address, now)).ToArray();
            var wait = waits.Length > 0 && waits.All(w => w != null) ? waits.MinBy(w => w!.Until) : null;

            var due = cert?.Status.RenewAt;

            if (wait != null && !(due > wait.Until))
                due = wait.Until;

            var state =
                policy.Https == "off"
                ?
                "off"
                :
                cert?.Valid(now) == true
                ?
                (pending == null ? "active" : "renewing")
                :
                pending != null
                ?
                "issuing"
                :
                blocked != null
                ?
                "blocked"
                :
                wait != null ? "cooldown" : cert?.Status.ValidFrom > now ? "scheduled" : "queued";

            return
                new(
                    address,
                    policy,
                    state,
                    cert?.Status,
                    pending,
                    blocked == null && pending == null ? due : null,
                    blocked ?? (pending != null || cert?.Status.RenewAt > now ? null : wait?.Reason));
        }
    }

    public (string Address, ManagedCertificate Certificate)? Select(string? serverName, IPAddress? local)
    {
        lock (gate)
        {
            var now = DateTimeOffset.UtcNow;

            if (!string.IsNullOrEmpty(serverName))
            {
                var name = HttpsConfiguration.Address(serverName);
                return certificates.TryGetValue(name, out var cert) && cert.Valid(now) ? (name, cert) : null;
            }

            // Literal-IP clients generally omit SNI. Under Docker the local socket can have a private IP.
            var ip = local?.IsIPv4MappedToIPv6 == true ? local.MapToIPv4().ToString() : local?.ToString();

            var ips =
                settings.Domains.Where(p => p.Value?.Https == "automatic" && IPAddress.TryParse(p.Key, out _)).ToArray();

            var match =
                ips.FirstOrDefault(p => p.Key == ip).Key ??
                ips.FirstOrDefault(p => p.Value!.DefaultForIp).Key ?? (ips.Length == 1 ? ips[0].Key : null);

            return
                match != null && certificates.TryGetValue(match, out var selected) && selected.Valid(now)
                ?
                (match, selected)
                :
                null;
        }
    }

    public (bool Removed, bool Active, bool Redirect) Route(string address)
    {
        lock (gate)
        {
            var known = settings.Domains.TryGetValue(address, out var policy);

            return
                (known && policy == null,
                certificates.GetValueOrDefault(address)?.Valid(DateTimeOffset.UtcNow) == true,
                policy?.RedirectHttp == true);
        }
    }

    private Job? Reserve(CancellationToken stop)
    {
        lock (gate)
        {
            if (unavailable != null || stop.IsCancellationRequested)
                return null;

            var now = DateTimeOffset.UtcNow;

            foreach (var address in settings.Domains.Keys)
            {
                var existing = certificates.GetValueOrDefault(address);

                if (brokenCache.Contains(address) || existing?.Status.RenewAt > now)
                    continue;

                foreach (var authority in Candidates(address))
                {
                    if (limits.Get(authority.Directory, address, now) != null)
                        continue;

                    limits.Reserve(authority.Directory, address, now);
                    HttpsStorage.Save(limitsPath, limits);

                    Log.Write(
                        existing == null ? "issuance.start" : "renewal.start",
                        "Attempt reserved.",
                        address,
                        authority.Id);

                    var cancel = CancellationTokenSource.CreateLinkedTokenSource(stop);
                    cancel.CancelAfter(TimeSpan.FromSeconds(authority.TimeoutSeconds));

                    return
                        active =
                            new(
                                address,
                                authority,
                                existing?.Directory == authority.Directory ? existing.RenewalId : null,
                                cancel);
                }
            }

            return null;
        }
    }

    protected override async Task ExecuteAsync(CancellationToken stoppingToken)
    {
        while (!stoppingToken.IsCancellationRequested)
        {
            try
            {
                if (Reserve(stoppingToken) is { } job)
                    await Run(job);

                else
                    await wake.WaitAsync(TimeSpan.FromSeconds(30), stoppingToken);
            }
            catch (OperationCanceledException) when (stoppingToken.IsCancellationRequested)
            {
                break;
            }
            catch (Exception e)
            {
                Log.Write("scheduler.error", $"Worker paused for one minute ({e.GetType().Name}).");
                await Task.Delay(TimeSpan.FromMinutes(1), stoppingToken);
            }
        }
    }

    private async Task Run(Job job)
    {
        var (address, authority, renewalId, cancellation) = job;
        var issuer = new CertesIssuer(storage, Log, Challenges, address, authority);
        var directory = authority.Directory;

        try
        {
            var files = await issuer.Issue(renewalId, cancellation.Token);
            var cert = ManagedCertificate.Load(address, authority, files);

            if (cert.Status.Expires <= DateTimeOffset.UtcNow)
                throw new InvalidDataException("Expired certificate.");

            var path = storage.CertificatePath(directory, address);
            // A future-dated replacement must not displace the current valid certificate.
            if (cert.Status.ValidFrom > DateTimeOffset.UtcNow)
            {
                lock (gate)
                {
                    if (certificates.GetValueOrDefault(address)?.Valid(DateTimeOffset.UtcNow) == true)
                    {
                        limits.Attempts[HttpsStorage.Key(directory, address)] =
                            new(0, cert.Status.ValidFrom, "Waiting for certificate validity");

                        Log.Write(
                            "certificate.future",
                            $"Keeping current certificate until {cert.Status.ValidFrom:O}.",
                            address,
                            authority.Id);

                        return;
                    }
                }
            }

            HttpsStorage.Save(path, files);
            File.Delete(path + ".pending");

            lock (gate)
            {
                limits.Success(directory, address, DateTimeOffset.UtcNow, cert.Status.RenewAt);

                if (issuer.Limited)
                    limits.Paused[directory] = issuer.RetryAt ?? DateTimeOffset.UtcNow.AddHours(1);

                if (Candidates(address).Any(a => a.Directory == directory))
                    certificates[address] = cert;

                Log.Write(
                    "certificate.saved",
                    $"Serial {cert.Status.Serial}, issuer {cert.Status.Issuer}, valid {cert.Status.ValidFrom:O} to {cert.Status.Expires:O}, renew {cert.Status.RenewAt:O}.",
                    address,
                    authority.Id);
            }
        }
        catch (Exception e)
        {
            var detail = issuer.Describe(e);

            lock (gate)
            {
                var until =
                    limits.Failed(directory, address, DateTimeOffset.UtcNow, detail, issuer.Limited, issuer.RetryAt);

                Log.Write(
                    issuer.Limited ? "issuer.limited" : "issuance.failed",
                    $"{detail}. Retry no earlier than {until:O}.",
                    address,
                    authority.Id);
            }
        }
        finally
        {
            lock (gate)
            {
                active = null;
                cancellation.Dispose();
                HttpsStorage.Save(limitsPath, limits);
            }
        }
    }

    public override void Dispose()
    {
        if (disposed)
            return;

        disposed = true;
        base.Dispose();

        // Release the active certificates and their temporary Windows key containers on shutdown.
        lock (gate)
        {
            foreach (var certificate in certificates.Values)
                certificate.Context.TargetCertificate.Dispose();

            certificates.Clear();
        }

        Log.Write("service.stop", "Stopping HTTPS management.");
        Log.Dispose();
        lease.Dispose();
        wake.Dispose();
    }
}

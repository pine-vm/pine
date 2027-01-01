using Certes;
using Certes.Acme;
using Certes.Acme.Resource;
using System;
using System.Collections.Concurrent;
using System.IO;
using System.Linq;
using System.Net;
using System.Net.Http;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.Platform.WebService.Https;

internal sealed record CertificateFiles(string Chain, string Key, string? RenewalId, DateTimeOffset? SuggestedRenewal);

/// <summary>One attempt, including order recovery. Only the scheduler can start one.</summary>
internal sealed class CertesIssuer(
    HttpsStorage storage,
    HttpsLog log,
    ConcurrentDictionary<(string Address, string Token), string> challenges,
    string address,
    Authority authority)
{
    private sealed record AccountFile(string Key, string[]? RegisteredContacts);

    private sealed record PendingOrder(Uri Location, string Key, DateTimeOffset Started);

    public DateTimeOffset? RetryAt { get; private set; }

    public bool Limited { get; private set; }

    public string Stage { get; private set; } = "account";

    private void Report(string stage, string detail)
    {
        Stage = stage;
        log.Write("acme." + stage, detail, address, authority.Id);
    }

    // Certes 4.x doesn't expose Retry-After on error responses or take a cancellation token.
    private sealed class Transport(CertesIssuer attempt, CancellationToken stop, HttpMessageHandler? handler)
        : DelegatingHandler(handler ?? new HttpClientHandler { AllowAutoRedirect = false, UseCookies = false })
    {
        protected override async Task<HttpResponseMessage> SendAsync(
            HttpRequestMessage request,
            CancellationToken cancellationToken)
        {
            if (request.RequestUri?.Scheme != Uri.UriSchemeHttps)
                throw new InvalidOperationException("All ACME endpoints must use HTTPS.");

            using var linked = CancellationTokenSource.CreateLinkedTokenSource(stop, cancellationToken);
            var response = await base.SendAsync(request, linked.Token);
            var retry = response.Headers.RetryAfter;
            var until = retry?.Date ?? DateTimeOffset.UtcNow + retry?.Delta;

            if (!response.IsSuccessStatusCode)
            {
                attempt.Limited |= response.StatusCode == HttpStatusCode.TooManyRequests;

                if (until is not null)
                    attempt.RetryAt = until;
            }

            attempt.Report(
                attempt.Stage,
                $"{request.Method} {request.RequestUri.Host} returned {(int)response.StatusCode}" +
                (until is null ? "" : $", retry after {until:O}"));
            // Certes can retry directory discovery on a non-success response. Stop immediately,
            // even for an HTML rate-limit page that carries no ACME problem document.
            if (attempt.Limited ||
                (!response.IsSuccessStatusCode && (until != null || request.Method == HttpMethod.Get)))
            {
                var status = response.StatusCode;
                response.Dispose();
                throw new HttpRequestException("Issuer refused the request.", null, status);
            }

            return response;
        }
    }

    private static IKey NewKey(string type, int bits) =>
        KeyFactory.NewKey(Enum.Parse<KeyAlgorithm>(type), type == "RS256" ? bits : null);

    public async Task<CertificateFiles> Issue(
        string? renewalId,
        CancellationToken stop,
        HttpMessageHandler? handler = null)
    {
        if (authority.CheckDns && !IPAddress.TryParse(address, out _))
        {
            Report("dns", "Checking local DNS resolution before contacting the issuer.");
            var addresses = await Dns.GetHostAddressesAsync(address + ".", stop);

            if (addresses.Length == 0)
                throw new InvalidOperationException("No DNS address records.");

            Report("dns", "Resolved to " + string.Join(", ", addresses.Take(16)));
        }

        var directory = new Uri(authority.Directory);
        var accountPath = Path.Combine(storage.Accounts, HttpsStorage.Key(authority.Directory) + ".json");
        var account = HttpsStorage.Read<AccountFile>(accountPath);

        if (account is null)
        {
            Report("account", "Creating and persisting " + authority.AccountKey + " account key.");
            account = new(NewKey(authority.AccountKey, authority.AccountRsaBits).ToPem(), null);
            HttpsStorage.Save(accountPath, account);
        }

        using var http =
            new HttpClient(new Transport(this, stop, handler)) { MaxResponseContentBufferSize = 4_194_304 };

        var context =
            new AcmeContext(
                directory,
                KeyFactory.FromPem(account.Key),
                new AcmeHttpClient(directory, http),
                authority.BadNonceRetries);

        Report("directory", "Fetching directory and checking capabilities.");
        var metadata = await context.GetDirectory();
        var profile = IPAddress.TryParse(address, out _) ? authority.IpProfile : authority.DnsProfile;

        if (profile != null && !authority.AllowUnadvertisedProfile &&
            metadata.Meta?.Profiles?.ContainsKey(profile) != true)
        {
            Report("profile", $"Issuer does not advertise profile {profile}.");
            throw new InvalidOperationException("Unknown profile.");
        }

        var contacts = authority.Contacts;

        if (account.RegisteredContacts is null)
        {
            Report("account", "Registering account.");

            await context.NewAccount(
                contacts,
                authority.AcceptTerms,
                authority.EabKeyId,
                authority.EabKey,
                authority.EabAlgorithm);

            HttpsStorage.Save(accountPath, account with { RegisteredContacts = contacts });
        }
        else
        {
            Report("account", "Reusing account.");
            var existing = await context.Account();

            if (!account.RegisteredContacts.SequenceEqual(contacts))
            {
                Report("account", "Updating contacts.");
                await existing.Update(contacts, authority.AcceptTerms);
                HttpsStorage.Save(accountPath, account with { RegisteredContacts = contacts });
            }
        }

        var path = storage.CertificatePath(authority.Directory, address) + ".pending";
        var pending = HttpsStorage.Read<PendingOrder>(path);
        var now = DateTimeOffset.UtcNow;
        var ari = authority.UseRenewalInfo && metadata.RenewalInfo is not null;
        IOrderContext order;

        if (pending is not null && pending.Started > now.AddDays(-1))
        {
            Report("resume", $"Resuming order started {pending.Started:O}.");
            order = context.Order(pending.Location);
        }
        else
        {
            var replacement = ari ? renewalId : null;
            DateTimeOffset? before = authority.NotBeforeOffsetSeconds is int b ? now.AddSeconds(b) : null;
            DateTimeOffset? after = authority.NotAfterOffsetSeconds is int a ? now.AddSeconds(a) : null;

            Report(
                "order",
                $"Requesting profile {profile ?? "(default)"}, key {authority.CertificateKey}, replacement {replacement != null}.");

            var key = NewKey(authority.CertificateKey, authority.CertificateRsaBits);

            order =
                profile != null
                ?
                await context.NewOrderWithProfile(
                    [
                    address
                    ],
                    profile,
                    before,
                    after,
                    replacement,
                    authority.AllowUnadvertisedProfile)
                :
                replacement != null
                ?
                await context.NewReplacementOrder([address], replacement, before, after)
                :
                await context.NewOrder([address], before, after);

            pending = new(order.Location, key.ToPem(), now);
            HttpsStorage.Save(path, pending);
        }

        var current = await order.Resource();

        if (current.Status == OrderStatus.Pending)
        {
            foreach (var authorization in await order.Authorizations())
                await Authorize(authorization, path, stop);

            current = await order.Resource();
        }

        var finalized = false;

        while (current.Status != OrderStatus.Valid)
        {
            Report("status", "Order " + current.Status);

            if (current.Status == OrderStatus.Invalid || current.Expires <= DateTimeOffset.UtcNow)
            {
                File.Delete(path);
                throw new InvalidOperationException("Invalid or expired order.");
            }

            if (current.Status == OrderStatus.Ready && !finalized)
            {
                Report("finalize", "Submitting certificate signing request.");
                var subject = authority.Subject;
                var csr = new CsrInfo();

                if (subject?.CountryName != null)
                    csr.CountryName = subject.CountryName;

                if (subject?.State != null)
                    csr.State = subject.State;

                if (subject?.Locality != null)
                    csr.Locality = subject.Locality;

                if (subject?.Organization != null)
                    csr.Organization = subject.Organization;

                if (subject?.OrganizationUnit != null)
                    csr.OrganizationUnit = subject.OrganizationUnit;

                current = await order.Finalize(csr, KeyFactory.FromPem(pending.Key));
                finalized = true;
                continue;
            }

            await Wait(order.RetryAfter, stop);
            current = await order.Resource();
        }

        Report("download", "Downloading certificate chain.");
        var chain = await order.Download(authority.PreferredChain);
        string? id = null;
        DateTimeOffset? suggested = null;

        if (ari)
        {
            try
            {
                Report("renewal-info", "Checking the issuer's suggested renewal window.");
                id = chain.GetRenewalInfoCertificateId();
                var info = await context.GetRenewalInfo(id);
                var window = info.SuggestedWindow;

                if (window != null && window.End > window.Start)
                    suggested = window.Start + (window.End - window.Start) * Random.Shared.NextDouble();

                Report("renewal-info", $"Suggested renewal {suggested:O}.");
            }
            catch (Exception e)
            {
                // An optional scheduling hint should never discard an issued certificate.
                Report("renewal-info", "Using lifetime schedule. " + Describe(e));
            }
        }

        return new(chain.ToPem(), pending.Key, id, suggested);
    }

    private static Task Wait(int seconds, CancellationToken stop) =>
        Task.Delay(TimeSpan.FromSeconds(Math.Clamp(seconds, 2, 86400)), stop);

    private async Task Authorize(IAuthorizationContext authorization, string path, CancellationToken stop)
    {
        var state = await authorization.Resource();
        Report("authorization", "Authorization " + state.Status);

        if (state.Status == AuthorizationStatus.Valid)
            return;

        var challenge = await authorization.Http() ?? throw new InvalidOperationException("HTTP-01 unavailable.");
        var key = (address, challenge.Token);
        challenges[key] = challenge.KeyAuthz;

        try
        {
            if (state.Status == AuthorizationStatus.Pending)
            {
                var resource = state.Challenges.Single(c => c.Type == "http-01");

                if (resource.Status == ChallengeStatus.Pending)
                {
                    Report("validation", "HTTP-01 response ready. Requesting validation.");
                    await challenge.Validate();
                }
            }

            while (state.Status == AuthorizationStatus.Pending)
            {
                await Wait(authorization.RetryAfter, stop);
                state = await authorization.Resource();
                Report("authorization", "Authorization " + state.Status);
            }

            if (state.Status != AuthorizationStatus.Valid)
            {
                File.Delete(path);

                throw new AcmeRequestException(
                    "HTTP-01 failed.",
                    state.Challenges.FirstOrDefault(c => c.Error != null)?.Error);
            }
        }
        finally
        {
            challenges.TryRemove(key, out _);
            Report("authorization", "Removed HTTP-01 response.");
        }
    }

    public string Describe(Exception e)
    {
        // No response bodies, contact addresses, arbitrary exceptions, private keys or EAB material.
        var problem = (e as AcmeRequestException)?.Error;

        Limited |=
            problem?.Status == HttpStatusCode.TooManyRequests ||
            problem?.Type?.EndsWith(":rateLimited", StringComparison.Ordinal) == true;

        if (Limited)
            return $"{Stage} rate limited by issuer";

        var reason =
            e switch
            {
                OperationCanceledException => "Timed out or canceled",
                HttpRequestException { StatusCode: { } status } => "HTTP " + (int)status,
                HttpRequestException h => "Transport error " + h.HttpRequestError,

                AcmeRequestException when problem?.Type is { } type &&
                    type.StartsWith("urn:ietf:params:acme:error:", StringComparison.Ordinal) =>
                new string(type.Take(90).Where(c => char.IsAsciiLetterOrDigit(c) || c == ':').ToArray()),

                _ =>
                e.GetType().Name
            };

        var hint =
            Stage switch
            {
                "dns" => "Check A and AAAA records. No order was sent.",
                "profile" => "Check the requested profile against the ACME directory.",
                "authorization" or "validation" => "Check public DNS, TCP port 80, and HTTP-01 challenge routing.",
                "account" => "Check terms acceptance, contacts, registration and external account binding.",
                "directory" => "Check the ACME directory URL and TLS trust.",
                "finalize" => "Check key, subject and validity options.",

                _ =>
                "See the HTTPS event log for the last completed step."
            };

        return $"{Stage} failed ({reason}). {hint}";
    }
}

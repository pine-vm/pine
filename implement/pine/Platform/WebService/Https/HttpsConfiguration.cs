using System;
using System.Collections.Generic;
using System.Globalization;
using System.Linq;
using System.Net;
using System.Net.Mail;
using System.Text.Json;
using System.Text.Json.Serialization;

namespace Pine.Platform.WebService.Https;

internal sealed record DomainPolicy(
    string Https = "automatic",
    bool RedirectHttp = true,
    string[]? Authorities = null,
    bool DefaultForIp = false);

internal sealed record CertificateSubject(
    string? CountryName = null,
    string? State = null,
    string? Locality = null,
    string? Organization = null,
    string? OrganizationUnit = null);

internal sealed record Authority(
    string Id,
    string Directory,
    bool AcceptTerms = false,
    string? Email = null,
    string[]? AdditionalContacts = null,
    string? DnsProfile = null,
    string? IpProfile = null,
    bool EnableIp = true,
    bool CheckDns = false,
    bool AllowUnadvertisedProfile = false,
    string? PreferredChain = null,
    string AccountKey = "ES256",
    int AccountRsaBits = 3072,
    string CertificateKey = "ES256",
    int CertificateRsaBits = 3072,
    string? EabKeyId = null,
    string? EabKey = null,
    string EabAlgorithm = "HS256",
    int? NotBeforeOffsetSeconds = null,
    int? NotAfterOffsetSeconds = null,
    CertificateSubject? Subject = null,
    bool UseRenewalInfo = true,
    int BadNonceRetries = 1,
    int TimeoutSeconds = 180)
{
    public static readonly Authority[] Presets =
        [
            new(
                "letsencrypt",
                "https://acme-v02.api.letsencrypt.org/directory",
                IpProfile: "shortlived",
                CheckDns: true),
            new(
                "letsencrypt-staging",
                "https://acme-staging-v02.api.letsencrypt.org/directory",
                IpProfile: "shortlived",
                CheckDns: true),
            new("zerossl", "https://acme.zerossl.com/v2/DV90", EnableIp: false, CheckDns: true)
        ];

    [JsonIgnore]
    public string[] Contacts =>
        [.. (Email is null ? Array.Empty<string>() : new[] { "mailto:" + Email }), .. AdditionalContacts ?? []];

    public Authority Normalize(Authority[] previous)
    {
        if (string.IsNullOrWhiteSpace(Id) || Id.Length > 64 ||
            Id.Any(c => !(char.IsAsciiLetterOrDigit(c) || c is '-' or '_')))
        {
            throw new ArgumentException("Use letters, digits, '-' or '_' for each authority ID.");
        }

        if (!Uri.TryCreate(Directory, UriKind.Absolute, out var uri) ||
            uri.Scheme != Uri.UriSchemeHttps || uri.UserInfo != "" || uri.Fragment != "")
        {
            throw new ArgumentException("Use an absolute HTTPS directory URL without credentials or fragment.");
        }

        if (Email is not null && (!MailAddress.TryCreate(Email, out var email) || email.Address != Email))
            throw new ArgumentException("Invalid contact email address.");

        if (AdditionalContacts?.Any(c => !Uri.TryCreate(c, UriKind.Absolute, out _)) == true)
            throw new ArgumentException("Additional contacts must be absolute URIs.");

        if (TimeoutSeconds is < 30 or > 600 || BadNonceRetries is < 0 or > 5 ||
            Subject?.CountryName is { Length: not 2 } ||
            NotBeforeOffsetSeconds is < -86400 or > 86400 ||
            NotAfterOffsetSeconds is < 3600 or > 34560000 ||
            NotAfterOffsetSeconds <= NotBeforeOffsetSeconds ||
            IpProfile is "" || DnsProfile is "")
        {
            throw new ArgumentException("Invalid timeout, nonce retries, country, validity offsets or profile.");
        }

        foreach (var (key, bits) in new[] { (AccountKey, AccountRsaBits), (CertificateKey, CertificateRsaBits) })
        {
            if (key is not ("ES256" or "ES384" or "ES512" or "RS256") || bits is not (2048 or 3072 or 4096))
                throw new ArgumentException("Use ES256, ES384, ES512 or RS256 with 2048, 3072 or 4096 RSA bits.");
        }

        var secret = EabKey;

        if (EabKeyId is not null)
        {
            secret ??=
                previous.FirstOrDefault(
                    a =>
                    a.Directory == uri.AbsoluteUri && a.EabKeyId == EabKeyId)?.EabKey;

            if (string.IsNullOrWhiteSpace(EabKeyId) || string.IsNullOrWhiteSpace(secret) ||
                secret.Any(c => !char.IsAsciiLetterOrDigit(c) && c is not ('-' or '_')) ||
                EabAlgorithm is not ("HS256" or "HS384" or "HS512"))
            {
                throw new ArgumentException("Provide EAB key ID, unpadded base64url key and HS256, HS384 or HS512.");
            }
        }
        else if (secret is not null)
            throw new ArgumentException("External account binding requires a key ID.");

        return this with { Directory = uri.AbsoluteUri, EabKey = secret };
    }
}

internal sealed record HttpsConfiguration(Authority[] Authorities)
{
    public static readonly JsonSerializerOptions Json =
        new(JsonSerializerDefaults.Web)
        {
            UnmappedMemberHandling = JsonUnmappedMemberHandling.Disallow,
            RespectNullableAnnotations = true,
            AllowDuplicateProperties = false
        };

    public HttpsConfiguration PublicView() =>
        new([.. Authorities.Select(a => a with { EabKey = null })]);

    public HttpsConfiguration Normalize(HttpsConfiguration previous, IEnumerable<DomainPolicy> policies)
    {
        if (Authorities is null || Authorities.Length > 16 || Authorities.Any(a => a is null))
            throw new ArgumentException("Supply an ordered list of up to 16 authorities.");

        var result = new HttpsConfiguration([.. Authorities.Select(a => a.Normalize(previous.Authorities))]);

        if (result.Authorities.DistinctBy(a => a.Id).Count() != Authorities.Length ||
            result.Authorities.DistinctBy(a => a.Directory).Count() != Authorities.Length)
        {
            throw new ArgumentException("Authority IDs and directory URLs must be unique.");
        }

        foreach (var policy in policies)
            result.CheckAuthorities(policy);

        return result;
    }

    public void CheckAuthorities(DomainPolicy policy)
    {
        if (policy.Https is not ("automatic" or "off") ||
            policy.Authorities is { } ids &&
            (ids.Length != ids.Distinct().Count() || ids.Any(id => !Authorities.Any(a => a.Id == id))))
        {
            throw new ArgumentException(
                "Select automatic or off and reference each configured authority at most once.");
        }
    }

    public IEnumerable<Authority> Candidates(string address, DomainPolicy policy)
    {
        var ip = IPAddress.TryParse(address, out _);
        var ordered = policy.Authorities?.Select(id => Authorities.Single(a => a.Id == id)) ?? Authorities;
        return ordered.Where(a => a.AcceptTerms && (!ip || a.EnableIp));
    }

    public static string Address(string value)
    {
        var text = value.Trim();

        if (text.StartsWith('[') && text.EndsWith(']') && text.Contains(':'))
            text = text[1..^1];

        if (!text.Contains('%') && IPAddress.TryParse(text, out var ip) &&
            (text.Contains(':') || ip.ToString() == text))
        {
            return ip.IsIPv4MappedToIPv6 ? ip.MapToIPv4().ToString() : ip.ToString();
        }

        if (text.EndsWith('.'))
            text = text[..^1];

        text = new IdnMapping().GetAscii(text).ToLowerInvariant();

        if (text.Length > 253 || !text.Contains('.') || IPAddress.TryParse(text, out _) ||
            text.Split('.').Any(
                label =>
                label.Length is 0 or > 63 || label.StartsWith('-') || label.EndsWith('-') ||
                label.Any(c => !char.IsAsciiLetterOrDigit(c) && c != '-')))
        {
            throw new ArgumentException(
                "Expected a DNS name, IPv4 or IPv6 address without a port, wildcard or scheme.");
        }

        return text;
    }
}

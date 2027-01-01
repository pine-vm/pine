using System;
using System.Collections.Generic;

namespace Pine.Platform.WebService.Https;

/// <summary>
/// Indexed by canonical directory and identifier, independent of admin-facing IDs and policy changes.
/// Persist a reservation before the first network call, including for orders resumed after a crash.
/// </summary>
internal sealed class IssuanceLimits
{
    public sealed record Attempt(int Failures, DateTimeOffset Until, string? Reason);

    public Dictionary<string, Attempt> Attempts { get; init; } = [];

    public Dictionary<string, DateTimeOffset> Paused { get; init; } = [];

    public Dictionary<string, List<DateTimeOffset>> History { get; init; } = [];

    public Attempt? Get(string directory, string address, DateTimeOffset now)
    {
        var wait = Attempts.GetValueOrDefault(HttpsStorage.Key(directory, address));

        if (Paused.TryGetValue(directory, out var pause) && (wait == null || pause > wait.Until))
            wait = new(0, pause, "Issuer cooldown");

        if (History.TryGetValue(directory, out var recent) && recent.Count >= 10)
        {
            var reset = recent[^10].AddHours(1);

            if (wait == null || reset > wait.Until)
                wait = new(0, reset, "Local limit of ten attempts per hour");
        }

        return wait?.Until > now ? wait : null;
    }

    public void Reserve(string directory, string address, DateTimeOffset now)
    {
        if (Get(directory, address, now) != null)
            throw new InvalidOperationException("Attempt is cooling down.");

        if (!History.TryGetValue(directory, out var recent))
            History[directory] = recent = [];

        recent.RemoveAll(t => t <= now.AddHours(-1));
        recent.Add(now);
        var key = HttpsStorage.Key(directory, address);
        var failures = Attempts.GetValueOrDefault(key)?.Failures ?? 0;
        Attempts[key] = new(failures, now.AddMinutes(30), "Reserved for issuance");
    }

    public void Success(string directory, string address, DateTimeOffset now, DateTimeOffset renewal)
    {
        // Guard against lost certificate files, crashes and unexpectedly short lifetimes.
        var until = now.AddHours(12);

        if (renewal < until)
            until = renewal;

        if (until < now.AddMinutes(15))
            until = now.AddMinutes(15);

        Attempts[HttpsStorage.Key(directory, address)] = new(0, until, "Recently issued");
    }

    public DateTimeOffset Failed(
        string directory,
        string address,
        DateTimeOffset now,
        string reason,
        bool limited,
        DateTimeOffset? retryAt)
    {
        var key = HttpsStorage.Key(directory, address);
        var count = Math.Min(8, (Attempts.GetValueOrDefault(key)?.Failures ?? 0) + 1);
        var until = now.AddMinutes(Math.Min(720, 15 << (count - 1))).AddSeconds(Random.Shared.Next(120));

        if (limited && until < now.AddHours(1))
            until = now.AddHours(1);

        if (retryAt > until)
            until = retryAt.Value;

        if (limited || retryAt > now)
            Paused[directory] = until;

        Attempts[key] = new(count, until, reason);
        return until;
    }
}

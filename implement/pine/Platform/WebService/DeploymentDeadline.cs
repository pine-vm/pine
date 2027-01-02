using System;
using System.Diagnostics;
using System.Threading;

namespace ElmTime.Platform.WebService;

/// <summary>
/// One budget for upload, waiting for the admin lock and validating a deployment.
/// The final check uses a monotonic clock even if a busy thread pool delays the timer.
/// </summary>
internal sealed class DeploymentDeadline : IDisposable
{
    internal const string QueryParameter = "timeoutMs";

    private readonly long _start = Stopwatch.GetTimestamp();

    private readonly CancellationTokenSource _source;

    private readonly TimeSpan _timeout;

    internal CancellationToken Token => _source.Token;

    internal DeploymentDeadline(TimeSpan timeout, CancellationToken requestAborted = default)
    {
        if (timeout.TotalMilliseconds is < 1 or > int.MaxValue)
            throw new ArgumentOutOfRangeException(nameof(timeout));

        _timeout = timeout;
        _source = CancellationTokenSource.CreateLinkedTokenSource(requestAborted);
        _source.CancelAfter(timeout);
    }

    internal int RemainingMilliseconds
    {
        get
        {
            var remaining = _timeout - Stopwatch.GetElapsedTime(_start);

            if (remaining <= TimeSpan.Zero)
                _source.Cancel();

            Token.ThrowIfCancellationRequested();

            return (int)Math.Ceiling(remaining.TotalMilliseconds);
        }
    }

    internal void ThrowIfExpired() => _ = RemainingMilliseconds;

    public void Dispose() => _source.Dispose();
}

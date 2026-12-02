using System;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.CLI.Agent;

internal sealed class AgentChangeSignal
{
    private TaskCompletionSource _next = NewSignal();

    public Task Observe() => Volatile.Read(ref _next).Task;

    public void Notify() => Interlocked.Exchange(ref _next, NewSignal()).SetResult();

    public static async Task WaitAsync(Task changed, CancellationToken token)
    {
        try
        {
            await changed.WaitAsync(TimeSpan.FromSeconds(10), token);
        }
        catch (TimeoutException)
        {
            // Return the current view when the long poll expires.
        }
    }

    private static TaskCompletionSource NewSignal() => new(TaskCreationOptions.RunContinuationsAsynchronously);
}

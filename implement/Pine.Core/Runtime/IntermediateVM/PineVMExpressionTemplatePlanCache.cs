using Pine.Core.PineLanguage;
using System.Collections.Concurrent;

namespace Pine.Core.Runtime.IntermediateVM;

/// <summary>
/// Thread-safe structural template plans shared by short-lived VMs. A plan depends only on its
/// encoded template value; it retains structural expressions and recipes, never mutable VM state
/// or evaluation counters. The integrating application controls the cache lifetime.
/// </summary>
public sealed class PineVMExpressionTemplatePlanCache
{
    internal record Resolution(ExpressionTemplatePlan? Plan);

    // A size rejection can become obsolete after ordinary execution validates the body.
    // Keep the dependency only for these misses, never for ordinary negative entries.
    internal sealed record AwaitingValidation(PineValue Code) : Resolution(Plan: null);

    internal ConcurrentDictionary<PineValue, Resolution> Entries { get; } = [];

    /// <summary>Number of recognized or rejected template values.</summary>
    public int Count => Entries.Count;
}

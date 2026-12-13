using Pine.Core.PineLanguage;
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Runtime.CompilerServices;
using System.Threading;

using Retained = Pine.Core.Runtime.InternalExpression.Expression;

namespace Pine.Core.Runtime.IntermediateVM;

/// <summary>
/// Results retained after compiling an expression for execution in the intermediate VM.
/// </summary>
public readonly record struct ExpressionCompilationCacheEntry(
    ExpressionCompilation Compilation,
    ExpressionIdentity Identity)
{
    internal ExpressionCompilationCacheKey? CacheKey { get; init; }
}

internal readonly struct ExpressionCompilationCacheKey(
    Retained expression,
    ExpressionCompilationConfiguration? configuration,
    ExpressionCompilation? overrideCompilation = null) : IEquatable<ExpressionCompilationCacheKey>
{
    internal Retained Expression { get; } = expression;

    internal ExpressionCompilationConfiguration? Configuration { get; } = configuration;

    internal ExpressionCompilation? Override { get; } = overrideCompilation;

    public bool Equals(ExpressionCompilationCacheKey other) =>
        Expression == other.Expression &&
        Equals(Configuration, other.Configuration) &&
        ReferenceEquals(Override, other.Override);

    public override bool Equals(object? obj) => obj is ExpressionCompilationCacheKey other && Equals(other);

    public override int GetHashCode() =>
        HashCode.Combine(Expression, Configuration, Override is null ? 0 : RuntimeHelpers.GetHashCode(Override));
}

/// <summary>
/// Looks up an expression compilation in a caller-owned cache. PineVM only accepts
/// entries produced for matching compilation inputs.
/// </summary>
public delegate bool TryGetExpressionCompilation(
    InternalExpression.Expression expression,
    out ExpressionCompilationCacheEntry compilation);

/// <summary>
/// Gets an existing expression compilation or builds and inserts one. An incompatible
/// entry is ignored and compiled into PineVM's configuration-aware cache instead.
/// </summary>
public delegate ExpressionCompilationCacheEntry GetOrAddExpressionCompilation(
    InternalExpression.Expression expression,
    Func<ExpressionCompilationCacheEntry> buildCompilation);

/// <summary>
/// Thread-safe cache of compiled bodies and template entry points. VMs with different
/// compilation configurations use separate entries. Invocation results and execution state are not retained.
/// </summary>
public sealed class ConcurrentExpressionCompilationCache
{
    private readonly ConcurrentDictionary<ExpressionCompilationConfiguration,
        (ExpressionCompilationConfiguration Configuration, InternalExpressionCompilation.StaticDispatchCache Dispatch)>
        _staticDispatch = [];

    // Pay structural equality once per VM, not once per expression lookup across VMs.
    internal (ExpressionCompilationConfiguration Configuration, InternalExpressionCompilation.StaticDispatchCache Dispatch)
        GetPartition(ExpressionCompilationConfiguration configuration) =>
        _staticDispatch.GetOrAdd(configuration, static key => (key, new()));

    internal InternalExpressionCompilation.StaticDispatchCache GetStaticDispatch(
        ExpressionCompilationConfiguration configuration) =>
        GetPartition(configuration).Dispatch;

    private readonly ConcurrentDictionary<
        ExpressionCompilationCacheKey,
        Lazy<ExpressionCompilationCacheEntry>>
        _entries = [];

    /// <summary>Number of compiled or currently compiling root expressions.</summary>
    public int Count => _entries.Count;

    /// <summary>
    /// Looks up an entry inserted through the caller-managed, expression-only cache API.
    /// </summary>
    public bool TryGet(
        Expression expression,
        out ExpressionCompilationCacheEntry compilation)
        => TryGet(InternalExpression.ExpressionConversion.FromCanonicalCached(expression), out compilation);

    /// <summary>Looks up entries inserted through the caller-managed, expression-only cache API.</summary>
    public bool TryGet(
        InternalExpression.Expression expression,
        out ExpressionCompilationCacheEntry compilation)
        => TryGet(new ExpressionCompilationCacheKey(expression, null), out compilation);

    internal bool TryGet(ExpressionCompilationCacheKey key, out ExpressionCompilationCacheEntry compilation)
    {
        if (!_entries.TryGetValue(key, out var lazyCompilation))
        {
            compilation = default;
            return false;
        }

        compilation = GetValue(key, lazyCompilation);
        return true;
    }

    /// <summary>
    /// Stores an entry in the caller-managed, expression-only cache namespace, separate from VM-managed entries.
    /// </summary>
    public ExpressionCompilationCacheEntry GetOrAdd(
        Expression expression,
        Func<ExpressionCompilationCacheEntry> buildCompilation)
        => GetOrAdd(InternalExpression.ExpressionConversion.FromCanonicalCached(expression), buildCompilation);

    /// <summary>Stores an entry in the caller-managed, expression-only cache namespace, separate from VM-managed entries.</summary>
    public ExpressionCompilationCacheEntry GetOrAdd(
        InternalExpression.Expression expression,
        Func<ExpressionCompilationCacheEntry> buildCompilation)
        => GetOrAdd(new ExpressionCompilationCacheKey(expression, null), buildCompilation);

    internal ExpressionCompilationCacheEntry GetOrAdd(
        ExpressionCompilationCacheKey key,
        Func<ExpressionCompilationCacheEntry> buildCompilation)
    {
        ArgumentNullException.ThrowIfNull(buildCompilation);

        var lazyCompilation =
            _entries.GetOrAdd(
                key,
                _ =>
                new Lazy<ExpressionCompilationCacheEntry>(
                    buildCompilation,
                    LazyThreadSafetyMode.ExecutionAndPublication));

        return GetValue(key, lazyCompilation);
    }

    private ExpressionCompilationCacheEntry GetValue(
        ExpressionCompilationCacheKey key,
        Lazy<ExpressionCompilationCacheEntry> lazyCompilation)
    {
        try
        {
            return lazyCompilation.Value;
        }
        catch
        {
            ((ICollection<KeyValuePair<ExpressionCompilationCacheKey, Lazy<ExpressionCompilationCacheEntry>>>)_entries)
                .Remove(new(key, lazyCompilation));

            throw;
        }
    }
}

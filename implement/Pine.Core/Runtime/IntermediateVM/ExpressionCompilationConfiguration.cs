using Pine.Core.CodeAnalysis;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Frozen;
using System.Collections.Generic;
using System.Linq;

using Retained = Pine.Core.Runtime.InternalExpression.Expression;

namespace Pine.Core.Runtime.IntermediateVM;

internal sealed class ExpressionCompilationConfiguration : IEquatable<ExpressionCompilationConfiguration>
{
    internal readonly record struct Options(
        bool DisableReduction,
        bool EnableTailRecursionOptimization,
        int PathMaxLowExclusive,
        int PathMaxHighInclusive,
        bool DisableGenericApplicationChainConsolidation,
        bool EnableDirectInvocation,
        int InlineCallRegionBudget);

    internal Options CompilerOptions { get; }

    internal FrozenDictionary<Retained, IReadOnlyList<PineValueClass>> EnvironmentClasses { get; }

    internal FrozenSet<Retained> OverrideTargets { get; }

    internal FrozenSet<PineValue> NativeLeafTargets { get; }

    internal FrozenSet<PineValue> ProtectedNativeLeafTargets { get; }

    internal FrozenSet<PineValue> AlwaysCacheExpressions { get; }

    internal Func<ExpressionIdentity, bool>? SkipInlining { get; }

    private readonly int _hashCode;

    internal ExpressionCompilationConfiguration(
        Options options,
        IReadOnlyDictionary<Retained, IReadOnlyList<PineValueClass>>? environmentClasses,
        IEnumerable<Retained>? overrideTargets,
        IEnumerable<PineValue>? nativeLeafTargets,
        Func<ExpressionIdentity, bool>? skipInlining,
        IEnumerable<PineValue>? protectedNativeLeafTargets = null,
        IEnumerable<PineValue>? alwaysCacheExpressions = null)
    {
        CompilerOptions = options;

        EnvironmentClasses =
            environmentClasses is null
            ?
            FrozenDictionary<Retained, IReadOnlyList<PineValueClass>>.Empty
            :
            environmentClasses.ToFrozenDictionary(
                pair => pair.Key,
                pair => (IReadOnlyList<PineValueClass>)[.. pair.Value]);

        OverrideTargets = overrideTargets?.ToFrozenSet() ?? FrozenSet<Retained>.Empty;
        NativeLeafTargets = nativeLeafTargets?.ToFrozenSet() ?? FrozenSet<PineValue>.Empty;
        ProtectedNativeLeafTargets = protectedNativeLeafTargets?.ToFrozenSet() ?? NativeLeafTargets;
        AlwaysCacheExpressions = alwaysCacheExpressions?.ToFrozenSet() ?? FrozenSet<PineValue>.Empty;
        SkipInlining = skipInlining;

        var environmentsHash = 0;

        foreach (var (expression, classes) in EnvironmentClasses)
        {
            var entry = new HashCode();
            entry.Add(expression);

            foreach (var constraint in classes)
                entry.Add(constraint);

            environmentsHash ^= entry.ToHashCode();
        }

        _hashCode =
            HashCode.Combine(
                CompilerOptions,
                SkipInlining,
                environmentsHash,
                EnvironmentClasses.Count,
                SetHash(OverrideTargets),
                SetHash(NativeLeafTargets),
                SetHash(ProtectedNativeLeafTargets),
                SetHash(AlwaysCacheExpressions));
    }

    private static int SetHash<T>(FrozenSet<T> set) where T : notnull
    {
        var hash = 0;

        foreach (var item in set)
            hash ^= item.GetHashCode();

        return HashCode.Combine(hash, set.Count);
    }

    public bool Equals(ExpressionCompilationConfiguration? other) =>
        ReferenceEquals(this, other) ||
        (other is not null &&
        _hashCode == other._hashCode &&
        CompilerOptions == other.CompilerOptions &&
        SkipInlining == other.SkipInlining &&
        OverrideTargets.SetEquals(other.OverrideTargets) &&
        NativeLeafTargets.SetEquals(other.NativeLeafTargets) &&
        ProtectedNativeLeafTargets.SetEquals(other.ProtectedNativeLeafTargets) &&
        AlwaysCacheExpressions.SetEquals(other.AlwaysCacheExpressions) &&
        EnvironmentClasses.Count == other.EnvironmentClasses.Count &&
        EnvironmentClasses.All(
            pair =>
            other.EnvironmentClasses.TryGetValue(pair.Key, out var classes) &&
            pair.Value.SequenceEqual(classes)));

    public override bool Equals(object? obj) => obj is ExpressionCompilationConfiguration other && Equals(other);

    public override int GetHashCode() => _hashCode;
}

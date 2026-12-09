using Pine.Core.Caching;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.Elm.ElmCompilerInDotnet.DeclarationUnits;
using Pine.Core.Elm.Syntax.Interpreter;
using Pine.Core.Internal;
using Pine.Core.IO;
using System;
using System.Collections.Immutable;
using System.Threading.Tasks;

namespace Pine.Core.Elm.Testing;

/// <summary>
/// Semantic identity of a pure, observation-free nullary declaration value reused across discovery runs.
/// Includes the dependency-closed SCC export and the active <c>Basics</c> module fingerprint.
/// </summary>
public readonly record struct DiscoveryNullaryValueKey(
    UnitExport Export,
    string BasicsFingerprint);

/// <summary>
/// Caller-owned syntax-preserving discovery caches. Canonicalization validates its observed resolution
/// inputs and re-demands dependencies; prepared values contain only pure, unreduced declaration data.
/// Keep memory tiers session-local; a persistent prepared-declaration backing store may be shared.
/// </summary>
public sealed record ElmTestDiscoveryCaches(
    Canonicalization.DeclarationCache CanonicalDeclarations,
    ICache<PreparedDeclarationInput, PreparedSourceDeclaration> PreparedDeclarations)
{
    private readonly CacheInvocationLifetime _lifetime = new();

    /// <summary>Optional control of the prepared cache's memory tier.</summary>
    public IMarkerCacheLifetime<long>? PreparedLifetime { get; init; }

    /// <summary>Optional in-memory cache of pure, observation-free nullary declaration values.</summary>
    public ICache<DiscoveryNullaryValueKey, PineValueInProcess>? NullaryValues { get; init; }

    /// <summary>Optional control of the nullary-values cache's memory tier.</summary>
    public IMarkerCacheLifetime<long>? NullaryValuesLifetime { get; init; }

    /// <summary>Creates bounded, thread-safe memory tiers, optionally backed by a file-store subtree.</summary>
    public static ElmTestDiscoveryCaches CreateInMemory(
        IFileStore? backingStore = null, IImmutableList<string>? directory = null)
    {
        var prepared = new MemoryCache<PreparedDeclarationInput, PreparedSourceDeclaration, long>(0);
        var nullaryValues = new MemoryCache<DiscoveryNullaryValueKey, PineValueInProcess, long>(0);

        return
            new(
                new(),
                backingStore is null
                ?
                prepared
                :
                new LayeredCache<PreparedDeclarationInput, PreparedSourceDeclaration>(
                    prepared,
                    new FileStoreCache<PreparedDeclarationInput, PreparedSourceDeclaration>(
                        backingStore,
                        (directory ?? ImmutableList<string>.Empty).Add("prepared-declarations-v3-binary"),
                        input => input.ComputeHash(),
                        PreparedSourceDeclaration.Codec)))
            {
                PreparedLifetime = prepared,
                NullaryValues = nullaryValues,
                NullaryValuesLifetime = nullaryValues
            };
    }

    /// <summary>Starts per-tier accounting for discovery or compilation, including retries and caller-supplied tiers.</summary>
    public IDisposable BeginInvocation(params IMarkerCacheLifetime<long>?[] additionalLifetimes) =>
        _lifetime.BeginInvocation(
            [
            .. CanonicalDeclarations.Semantic.Lifetimes,
            PreparedLifetime,
            NullaryValuesLifetime,
            .. additionalLifetimes
            ]);

    /// <summary>Waits for all scheduled cleanup without discarding the supplied storage.</summary>
    public Task WaitForMaintenanceAsync() => _lifetime.WaitForMaintenanceAsync();
}

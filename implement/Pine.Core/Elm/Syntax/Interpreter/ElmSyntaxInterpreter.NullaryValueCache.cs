using Pine.Core.CodeAnalysis;
using Pine.Core.Internal;
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Diagnostics.CodeAnalysis;
using System.Runtime.CompilerServices;
using System.Threading;

namespace Pine.Core.Elm.Syntax.Interpreter;

public partial class ElmSyntaxInterpreter
{
    /// <summary>
    /// Optional structured expression observer supporting lazy per-function registration and
    /// expression-kind filtering without allocating per-expression delegates.
    /// </summary>
    internal interface IExpressionObserver
    {
        void OnEnterFunction(PreparedFunctionImplementation function);

        bool ShouldObserve(PreparedExpression expression);

        bool OnResult(PreparedExpression expression, PineValueInProcess value);
    }

    /// <summary>
    /// Optional cross-invocation store for pure, observation-free nullary declaration values.
    /// Keys are declaration names within the current program; implementations map them to
    /// content-addressed semantic identities before consulting shared caches.
    /// </summary>
    internal interface INullaryValueStore
    {
        bool TryGet(DeclQualifiedName name, [MaybeNullWhen(false)] out PineValueInProcess value);

        void Set(DeclQualifiedName name, PineValueInProcess value);
    }

    // Only interpreter-owned resolver compositions carry this capability. An arbitrary delegate
    // (including a composition with custom resolvers) is not assumed to be referentially transparent.
    private sealed class DefaultApplicationResolver(
        Func<Application, ApplicationResolution> resolve,
        Prepared program,
        PreparedDeclarationResolverIndex? resolverIndex = null,
        IReadOnlyDictionary<DeclQualifiedName, Func<IReadOnlyList<PineValueInProcess>, PineValueInProcess?>>? builtinResolvers = null,
        bool enableDefaultBuiltins = true,
        InvocationCounter? pineBuiltinCounter = null)
    {
        public Prepared Program { get; } = program;

        public bool EnableDefaultBuiltins { get; } = enableDefaultBuiltins;

        public bool SupportsDirectResolution => resolverIndex is not null;

        public ApplicationResolution Resolve(Application application) => resolve(application);

        public void ResolveDirect(
            DeclQualifiedName functionName,
            IReadOnlyList<PineValueInProcess> arguments,
            ApplicationContext context,
            out PineValueInProcess? resolvedValue,
            out ApplicationResolution.ContinueWithFunction? continueWithFunction)
        {
            if (builtinResolvers is not null && builtinResolvers.TryGetValue(functionName, out var builtinResolver))
            {
                if (builtinResolver(arguments) is { } builtinResult)
                {
                    resolvedValue = builtinResult;
                    continueWithFunction = null;
                    return;
                }

                if (ResolveNativeFunctionDirect(functionName) is { } nativeContinue)
                {
                    resolvedValue = null;
                    continueWithFunction = nativeContinue;
                    return;
                }
            }

            if (functionName.Namespaces.Count is 1)
            {
                var ns = functionName.Namespaces[0];

                if (ns is "Pine_builtin" or "Pine_kernel")
                {
                    if (arguments.Count is not 1)
                    {
                        throw new ArgumentException(
                            "Unexpected number of arguments for Pine builtin/kernel function application. Function '" +
                            functionName.FullName + "' received " + arguments.Count + " arguments.");
                    }

                    pineBuiltinCounter?.OnPineBuiltinInvocationFast();
                    resolvedValue = ApplyPineBuiltinFunction(functionName.DeclName, arguments[0]);
                    continueWithFunction = null;
                    return;
                }

                if (ns is "Debug")
                {
                    var debugResolution = DebugResolver(new Application(functionName, arguments, context));

                    if (debugResolution is ApplicationResolution.Resolved debugResolved)
                    {
                        resolvedValue = debugResolved.Value;
                        continueWithFunction = null;
                        return;
                    }

                    if (debugResolution is ApplicationResolution.ContinueWithFunction debugContinue)
                    {
                        resolvedValue = null;
                        continueWithFunction = debugContinue;
                        return;
                    }
                }
            }

            var callerNamespaces = context.CurrentTopLevel.Namespaces;

            if (functionName.Namespaces.Count is 0 && callerNamespaces.Count > 0 &&
                resolverIndex!.TryResolveDirect(
                    functionName,
                    arguments,
                    callerNamespaces,
                    out resolvedValue,
                    out continueWithFunction))
            {
                return;
            }

            if (resolverIndex!.TryResolveDirect(
                functionName,
                arguments,
                requiredNamespaces: null,
                out resolvedValue,
                out continueWithFunction))
            {
                return;
            }

            throw new InvalidOperationException(
                "No resolver matched application of '" + functionName.FullName + "'.");
        }
    }

    private readonly record struct NullaryDeclarationKey(
        DeclQualifiedName Name,
        PreparedFunctionImplementation Implementation)
    {
        public bool Equals(NullaryDeclarationKey other) =>
            Name == other.Name && ReferenceEquals(Implementation, other.Implementation);

        public override int GetHashCode() =>
            HashCode.Combine(Name, RuntimeHelpers.GetHashCode(Implementation));
    }

    private sealed record CompletedNullaryValue(
        PineValueInProcess Value,
        NullaryObservation[] Observations,
        bool HadMatchedObservation = false);

    private readonly record struct NullaryObservation(
        object? Observer,
        PreparedExpression? Expression,
        PineValueInProcess? Value,
        CompletedNullaryValue? Replayed);

    private sealed class NullaryValueStores
    {
        public NullaryOperatorStores WithBuiltins { get; } = new();

        public NullaryOperatorStores WithoutBuiltins { get; } = new();
    }

    private sealed class NullaryOperatorStores
    {
        public NullaryObserverStores WithoutOperators { get; } = new();

        public ConditionalWeakTable<IReadOnlyDictionary<string, DeclQualifiedName>, NullaryObserverStores> WithOperators { get; } =
            [];
    }

    private sealed class NullaryObserverStores
    {
        public ConcurrentDictionary<NullaryDeclarationKey, CompletedNullaryValue> WithoutObservers { get; } = new();

        public ConditionalWeakTable<IReadOnlyDictionary<PreparedExpression, Action<PineValueInProcess>>,
            ConcurrentDictionary<NullaryDeclarationKey, CompletedNullaryValue>> WithObservers
        { get; } = [];

        public ConditionalWeakTable<IReadOnlyDictionary<PreparedExpression, Action<PineValueInProcess>>,
            ConcurrentDictionary<NullaryDeclarationKey, CompletedNullaryValue>> WithNonReplayingObservers
        { get; } = [];

        public ConditionalWeakTable<IExpressionObserver,
            ConcurrentDictionary<NullaryDeclarationKey, CompletedNullaryValue>> WithStructuredObservers
        { get; } = [];

        public ConditionalWeakTable<IExpressionObserver,
            ConcurrentDictionary<NullaryDeclarationKey, CompletedNullaryValue>> WithNonReplayingStructuredObservers
        { get; } = [];
    }

    private static readonly ConditionalWeakTable<IReadOnlyDictionary<DeclQualifiedName, PreparedDeclaration>, NullaryValueStores>
        s_nullaryValueStores = [];

    private static NullaryValueCache? CreateNullaryValueCacheExecution(
        Func<Application, ApplicationResolution> resolver,
        IReadOnlyDictionary<string, DeclQualifiedName>? operators,
        EvaluationConfig config)
    {
        if (!config.CacheNullaryValues || config.ApplicationCache is not null ||
            resolver.Target is not DefaultApplicationResolver owner ||
            resolver.GetInvocationList().Length is not 1)
        {
            return null;
        }

        var stores =
            s_nullaryValueStores.GetValue(GetDeclarationSnapshot(owner.Program.Declarations), static _ => new());

        var operatorStores = owner.EnableDefaultBuiltins ? stores.WithBuiltins : stores.WithoutBuiltins;

        var observerStores =
            operators is null
            ?
            operatorStores.WithoutOperators
            :
            operatorStores.WithOperators.GetValue(operators, static _ => new());

        ConcurrentDictionary<NullaryDeclarationKey, CompletedNullaryValue> values;
        bool recordObservations;

        if (config.ExpressionObservers is { } observers)
        {
            recordObservations = config.ReplayNullaryObservations;

            values =
                recordObservations
                ?
                observerStores.WithObservers.GetValue(observers, static _ => new())
                :
                observerStores.WithNonReplayingObservers.GetValue(observers, static _ => new());
        }
        else if (config.ExpressionObserver is { } structuredObserver)
        {
            recordObservations = config.ReplayNullaryObservations;

            values =
                recordObservations
                ?
                observerStores.WithStructuredObservers.GetValue(structuredObserver, static _ => new())
                :
                observerStores.WithNonReplayingStructuredObservers.GetValue(structuredObserver, static _ => new());
        }
        else
        {
            recordObservations = false;
            values = observerStores.WithoutObservers;
        }

        return new(values, config.CancellationToken, recordObservations, config.NullaryValueStore);
    }

    private sealed class NullaryValueCache(
        ConcurrentDictionary<NullaryDeclarationKey, CompletedNullaryValue> completed,
        CancellationToken cancellationToken,
        bool recordObservations,
        INullaryValueStore? externalStore)
    {
        private readonly Dictionary<NullaryDeclarationKey, Entry> _entries = [];

        private readonly List<Entry> _pending = [];

        public sealed class Entry
        {
            public required NullaryDeclarationKey Key { get; init; }

            public CompletedNullaryValue? Completed { get; set; }

            public bool HasMatchedObservation { get; set; }

            public List<NullaryObservation>? Observations { get; private set; }

            public void AddObservation(NullaryObservation observation)
            {
                Observations ??= [];
                Observations.Add(observation);
            }
        }

        public Entry? Find(ApplicationResolution.ContinueWithFunction resolution)
        {
            var key = new NullaryDeclarationKey(resolution.ResolvedName!, resolution.Function);

            if (_entries.TryGetValue(key, out var entry))
                return entry;

            if (!completed.TryGetValue(key, out var value))
            {
                if (externalStore is null || !externalStore.TryGet(key.Name, out var externalValue))
                    return null;

                value = new CompletedNullaryValue(externalValue, [], HadMatchedObservation: false);
                completed.TryAdd(key, value);
            }

            entry = new() { Key = key, Completed = value };
            _entries.Add(key, entry);
            return entry;
        }

        public Entry Begin(ApplicationResolution.ContinueWithFunction resolution)
        {
            var entry = new Entry() { Key = new(resolution.ResolvedName!, resolution.Function) };
            _entries.Add(entry.Key, entry);
            _pending.Add(entry);
            return entry;
        }

        public void Complete(Entry entry, PineValueInProcess value)
        {
            if (!ReferenceEquals(_pending[^1], entry))
                throw new InvalidOperationException("Nullary evaluation completed out of order.");

            _pending.RemoveAt(_pending.Count - 1);

            cancellationToken.ThrowIfCancellationRequested();

            var observations =
                entry.Observations is { Count: > 0 }
                ?
                entry.Observations.ToArray()
                :
                [];

            var completedValue = new CompletedNullaryValue(value, observations, entry.HasMatchedObservation);
            entry.Completed = completedValue;
            entry.Observations?.Clear();

            // Propagate only to the immediate enclosing pending nullary entry so nested evaluations
            // record each observation once (O(1) per observation instead of O(nesting depth)).
            if (_pending.Count > 0)
            {
                var parent = _pending[^1];

                if (entry.HasMatchedObservation)
                    parent.HasMatchedObservation = true;

                if (recordObservations && observations.Length > 0)
                    parent.AddObservation(new(null, null, null, completedValue));
            }

            // Publish only completed immutable snapshots. Concurrent misses may compute independently;
            // sharing pending entries would deadlock mutually recursive declarations across evaluations.
            completed.TryAdd(entry.Key, completedValue);

            if (externalStore is not null &&
                !entry.HasMatchedObservation &&
                !ContainsOpaqueIterative(value))
            {
                externalStore.Set(entry.Key.Name, value);
            }
        }

        public void Observe(Action<PineValueInProcess> observer, PineValueInProcess value)
        {
            if (_pending.Count > 0)
            {
                var current = _pending[^1];
                current.HasMatchedObservation = true;

                if (recordObservations)
                    current.AddObservation(new(observer, null, value, null));
            }

            observer(value);
        }

        public void ObserveExpression(
            IExpressionObserver observer,
            PreparedExpression expression,
            PineValueInProcess value)
        {
            var matched = observer.OnResult(expression, value);

            if (matched && _pending.Count > 0)
            {
                var current = _pending[^1];
                current.HasMatchedObservation = true;

                if (recordObservations)
                    current.AddObservation(new(observer, expression, value, null));
            }
        }

        public void Replay(CompletedNullaryValue value)
        {
            cancellationToken.ThrowIfCancellationRequested();

            if (_pending.Count > 0)
            {
                var parent = _pending[^1];

                if (value.HadMatchedObservation)
                    parent.HasMatchedObservation = true;

                // Retain a shared replay segment in the immediate parent only.
                if (recordObservations && value.Observations.Length > 0)
                    parent.AddObservation(new(null, null, null, value));
            }

            if (!recordObservations || value.Observations.Length is 0)
                return;

            Stack<(NullaryObservation[] Observations, int Index)>? stack = null;
            var observations = value.Observations;
            var next = 0;

            while (true)
            {
                cancellationToken.ThrowIfCancellationRequested();

                if (next == observations.Length)
                {
                    if (stack is null || !stack.TryPop(out var parent))
                        break;

                    (observations, next) = parent;
                    continue;
                }

                var observation = observations[next++];

                if (observation.Replayed is { } replayed)
                {
                    stack ??= new();
                    stack.Push((observations, next));
                    observations = replayed.Observations;
                    next = 0;
                }
                else if (observation.Observer is Action<PineValueInProcess> action)
                {
                    action(observation.Value!);
                }
                else
                {
                    ((IExpressionObserver)observation.Observer!).OnResult(observation.Expression!, observation.Value!);
                }
            }
        }

    }
}

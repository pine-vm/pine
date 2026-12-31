using Pine.Core.DotNet.Builtins;
using Pine.Core.Encodings;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Frozen;
using System.Collections.Generic;
using System.Linq;
using System.Numerics;
using System.Threading;

namespace Pine.Core.Internal;

/// <summary>
/// Representation of a <see cref="PineValue"/> optimizing for runtime efficiency mainly by deferred materialization.
/// <para>
/// While the general implementation of <see cref="PineValue"/> is optimized for cheap equality checks and addressing,
/// this representation is optimized to improve the runtime efficiency of programs that compose and transform values.
/// Some typical optimizations here are caching of popular derivations and deferred materialization of chained applications of builtin functions.
/// </para>
/// <para>
/// While this particular implementation illustrates how basic optimization via specialized representations can look like,
/// we expect the majority of representations to be learned by profiling on training workloads (similar to Maps/Hidden Classes in V8)
/// </para>
/// </summary>
public partial class PineValueInProcess
{
    private const int ShortBlobLengthThreshold = 8;

    private const int ConcatDirectThreshold = 16;

    private static readonly AsyncLocal<Action?> s_templateMaterializationReporter = new();

    internal static IDisposable UseTemplateMaterializationReporter(Action report) =>
        new TemplateMaterializationReportingScope(report);

    private sealed class TemplateMaterializationReportingScope : IDisposable
    {
        private readonly Action? _previous = s_templateMaterializationReporter.Value;

        public TemplateMaterializationReportingScope(Action report) =>
            s_templateMaterializationReporter.Value = report;

        public void Dispose() => s_templateMaterializationReporter.Value = _previous;
    }

    private enum PayloadKind : byte
    {
        EvaluatedOnly = 0,
        List = 1,
        List1 = 2,
        List2 = 3,
        Slice = 4,
        Concat = 5,
        IntegerRelaxed = 6,
        IntegerStrict = 7,
        DeferredTemplate = 8,
    }

    private PineValue? _evaluated;

    private object? _payload;

    private int _length = -1;

    private byte _kind;

    // A conservative summary on the transient representation. Lists may
    // retain deferred children. Slice/concat builders store canonical values.
    private bool _containsDeferred;

    internal bool MayContainDeferred => _containsDeferred && _evaluated is null;

    internal Runtime.ConstructorInterpreter.DeferredList? DeferredConstructor =>
        _payload as Runtime.ConstructorInterpreter.DeferredList;

    internal static bool ContainsDeferred(IReadOnlyList<PineValueInProcess> items)
    {
        for (var i = 0; i < items.Count; ++i)
        {
            if (items[i].MayContainDeferred)
                return true;
        }

        return false;
    }

    private sealed class List1Value : PineValueInProcess, IReadOnlyList<PineValueInProcess>
    {
        public List1Value(PineValueInProcess item0)
        {
            _payload = item0;
            _length = 1;
            _kind = (byte)PayloadKind.List1;
            _containsDeferred = item0.MayContainDeferred;
        }

        public PineValueInProcess Item0 => (PineValueInProcess)_payload!;

        public int Count => 1;

        public PineValueInProcess this[int index] =>
            index is 0 ? (PineValueInProcess)_payload! : throw new ArgumentOutOfRangeException(nameof(index));

        public IEnumerator<PineValueInProcess> GetEnumerator()
        {
            yield return (PineValueInProcess)_payload!;
        }

        System.Collections.IEnumerator System.Collections.IEnumerable.GetEnumerator() => GetEnumerator();
    }

    private sealed class List2Value : PineValueInProcess, IReadOnlyList<PineValueInProcess>
    {
        internal readonly PineValueInProcess Item1;

        public List2Value(PineValueInProcess item0, PineValueInProcess item1)
        {
            _payload = item0;
            Item1 = item1;
            _length = 2;
            _kind = (byte)PayloadKind.List2;
            _containsDeferred = item0.MayContainDeferred || item1.MayContainDeferred;
        }

        public PineValueInProcess Item0 => (PineValueInProcess)_payload!;

        public int Count => 2;

        public PineValueInProcess this[int index] =>
            index switch
            {
                0 => (PineValueInProcess)_payload!,
                1 => Item1,
                _ => throw new ArgumentOutOfRangeException(nameof(index))
            };

        public IEnumerator<PineValueInProcess> GetEnumerator()
        {
            yield return (PineValueInProcess)_payload!;
            yield return Item1;
        }

        System.Collections.IEnumerator System.Collections.IEnumerable.GetEnumerator() => GetEnumerator();
    }

    internal bool IsConcreteDataValue =>
        GetType() == typeof(PineValueInProcess) || this is List1Value or List2Value;

    private IReadOnlyList<PineValueInProcess>? DirectListOrNull =>
        (PayloadKind)_kind switch
        {
            PayloadKind.List => (IReadOnlyList<PineValueInProcess>)_payload!,
            PayloadKind.List1 => (List1Value)this,
            PayloadKind.List2 => (List2Value)this,
            PayloadKind.DeferredTemplate => ((DeferredTemplateValue)_payload!).ListItems,

            _ =>
            null
        };

    private ImmutableSliceBuilder? SliceBuilderOrNull =>
        _kind == (byte)PayloadKind.Slice ? (ImmutableSliceBuilder)_payload! : null;

    private ImmutableConcatBuilder? ConcatBuilderOrNull =>
        _kind == (byte)PayloadKind.Concat ? (ImmutableConcatBuilder)_payload! : null;

    private bool HasDirectList =>
        _kind is (byte)PayloadKind.List or (byte)PayloadKind.List1 or (byte)PayloadKind.List2 ||
        (_kind == (byte)PayloadKind.DeferredTemplate && ((DeferredTemplateValue)_payload!).ListItems is not null);

    private bool HasInteger =>
        Volatile.Read(ref _kind) is (byte)PayloadKind.IntegerRelaxed or (byte)PayloadKind.IntegerStrict;

    /// <summary>
    /// Read-only view of a contiguous range of the in-process items in a list: the
    /// counterpart of <see cref="ImmutableSliceBuilder"/> for lists that are not evaluated to a
    /// <see cref="PineValue.ListValue"/>. <see cref="Skip(int, PineValueInProcess)"/> and
    /// <see cref="Take(int, PineValueInProcess)"/> use it so that slicing (for example taking the
    /// tail in an uncons pattern <c>x :: xs</c>) does not copy the items.
    /// </summary>
    /// <remarks>
    /// Slicing a slice composes the offsets, so repeated slicing costs constant time per step and
    /// never nests views.
    /// </remarks>
    private sealed class ListItemsSlice : IReadOnlyList<PineValueInProcess>
    {
        private readonly IReadOnlyList<PineValueInProcess> _source;

        private readonly int _offset;

        public int Count { get; }

        private ListItemsSlice(IReadOnlyList<PineValueInProcess> source, int offset, int count)
        {
            _source = source;
            _offset = offset;
            Count = count;
        }

        /// <summary>
        /// Requires <c>0 &lt;= start</c>, <c>0 &lt; count</c> and <c>start + count &lt;= list.Count</c>.
        /// </summary>
        public static IReadOnlyList<PineValueInProcess> Create(
            IReadOnlyList<PineValueInProcess> list,
            int start,
            int count)
        {
            if (list is ListItemsSlice slice)
            {
                return new ListItemsSlice(slice._source, slice._offset + start, count);
            }

            return new ListItemsSlice(list, start, count);
        }

        public PineValueInProcess this[int index]
        {
            get
            {
                if ((uint)index >= (uint)Count)
                    throw new ArgumentOutOfRangeException(nameof(index));

                return _source[_offset + index];
            }
        }

        public IEnumerator<PineValueInProcess> GetEnumerator()
        {
            for (var i = 0; i < Count; ++i)
            {
                yield return _source[_offset + i];
            }
        }

        System.Collections.IEnumerator System.Collections.IEnumerable.GetEnumerator() =>
            GetEnumerator();
    }

    /// <summary>
    /// Compact intermediate template result whose concrete Pine value is reconstructed only when required.
    /// Defers value construction, not execution of an arbitrary expression.
    /// </summary>
    internal sealed record DeferredTemplateValue(
        ExpressionTemplatePlan TemplatePlan,
        CollectedTemplateEnvironments Environments,
        Func<IReadOnlyList<PineValueInProcess>, PineValue> Materialize,
        Action? ReportMaterialization,
        IReadOnlyList<PineValueInProcess>? ListItems,
        PineValueInProcess? NonListView);

    // Bindings share descendant nodes, never a parent or the root-binding lookup.
    private sealed class BoundTemplateRecipe(
        TemplateValueRecipe recipe,
        PineValueInProcess? environment,
        IReadOnlyList<BoundTemplateRecipe>? items)
    {
        internal bool ContainsDeferredValue { get; } =
            environment?.MayContainDeferred is true ||
            (items is not null && items.Any(static child => child.ContainsDeferredValue));

        private PineValueInProcess? _environment = environment;

        private PineValueInProcess? _value;

        public PineValueInProcess Resolve()
        {
            if (_value is { } cached)
            {
                PineVMWorkProfile.Current?.Count(PineVMWorkProfile.Metric.RecipeResolveCacheHits);
                return cached;
            }

            _value =
                recipe switch
                {
                    TemplateValueRecipe.Constant constant => Create(constant.Value),
                    TemplateValueRecipe.Slot => _environment!,

                    TemplateValueRecipe.ProjectedSlot slot =>
                    ValueFromPathOrNull(_environment!, slot.Path) ?? EmptyList,

                    TemplateValueRecipe.List => CreateList(new TemplateRecipeItems(items!), ContainsDeferredValue),

                    _ =>
                    throw new NotImplementedException(
                        "Resolve does not handle recipe variant: " + recipe.GetType().Name)
                };

            _environment = null;
            return _value;
        }

        public static BoundTemplateRecipe Bind(
            TemplateValueRecipe recipe,
            IReadOnlyList<PineValueInProcess> environments,
            Dictionary<TemplateValueRecipe, BoundTemplateRecipe> bound)
        {
            if (bound.TryGetValue(recipe, out var cached))
            {
                PineVMWorkProfile.Current?.Count(PineVMWorkProfile.Metric.RecipeBindCacheHits);
                return cached;
            }

            PineValueInProcess? environment = null;
            BoundTemplateRecipe[]? items = null;

            switch (recipe)
            {
                case TemplateValueRecipe.Constant:
                    break;

                case TemplateValueRecipe.Slot slot:
                    environment = environments[slot.Index];
                    break;

                case TemplateValueRecipe.ProjectedSlot slot:
                    environment = environments[slot.Index];
                    break;

                case TemplateValueRecipe.List list:
                    items = new BoundTemplateRecipe[list.Items.Count];
                    PineVMWorkProfile.Current?.Count(PineVMWorkProfile.Metric.RecipeChildArrays);

                    for (var index = 0; index < items.Length; ++index)
                        items[index] = Bind(list.Items[index], environments, bound);

                    break;

                default:
                    throw new NotImplementedException(
                        "Bind does not handle recipe variant: " + recipe.GetType().Name);
            }

            var result = new BoundTemplateRecipe(recipe, environment, items);
            PineVMWorkProfile.Current?.Count(PineVMWorkProfile.Metric.RecipeBindings);
            bound[recipe] = result;
            return result;
        }
    }

    private sealed class TemplateRecipeItems(
        IReadOnlyList<BoundTemplateRecipe> items) : IReadOnlyList<PineValueInProcess>
    {
        public int Count => items.Count;

        public PineValueInProcess this[int index] => items[index].Resolve();

        public IEnumerator<PineValueInProcess> GetEnumerator()
        {
            for (var index = 0; index < Count; ++index)
                yield return this[index];
        }

        System.Collections.IEnumerator System.Collections.IEnumerable.GetEnumerator() => GetEnumerator();
    }

    // A partial already owns its continuation history. Bind its observable view only on demand.
    private sealed class DeferredTemplateRecipeItems(
        TemplateValueRecipe.List recipe,
        IReadOnlyList<PineValueInProcess> environments) : IReadOnlyList<PineValueInProcess>
    {
        private IReadOnlyList<PineValueInProcess>? _items;

        public int Count => recipe.Items.Count;

        public PineValueInProcess this[int index] =>
            (_items ??= CreateFromTemplateRecipe(recipe, environments).ListItemsOrNull()!)[index];

        public IEnumerator<PineValueInProcess> GetEnumerator()
        {
            for (var index = 0; index < Count; ++index)
                yield return this[index];
        }

        System.Collections.IEnumerator System.Collections.IEnumerable.GetEnumerator() => GetEnumerator();
    }

    internal static PineValueInProcess CreateFromTemplateRecipe(
        TemplateValueRecipe recipe,
        IReadOnlyList<PineValueInProcess> environments) =>
        recipe is TemplateValueRecipe.List
        ?
        BoundTemplateRecipe.Bind(recipe, environments, new(ReferenceEqualityComparer.Instance)).Resolve()
        :
        recipe.Instantiate(environments);

    private readonly static IReadOnlyList<PineValueInProcess> s_blobSingle =
        [
        .. Enumerable.Range(0, 256).Select(
            i =>
            {
                var v = Create(PineValue.BlobSingleByte((byte)i ));
                v.Evaluate();
                return v;
            })
        ];

    private readonly static IReadOnlyList<PineValueInProcess> s_integersPositive =
        [
        .. Enumerable.Range(0, 60_000).Select(
            i =>
            {
                var v = CreateInteger(i);
                v.Evaluate();

                return v;
            })
        ];

    private readonly static IReadOnlyList<PineValueInProcess> s_integersNegative =
        [
        .. Enumerable.Range(1, 10_000).Select(
            i =>
            {
                var v = CreateInteger(-i);
                v.Evaluate();
                return v;
            })
        ];

    /// <summary>
    /// The value of the empty list, <see cref="PineValue.EmptyList"/>.
    /// </summary>
    public static readonly PineValueInProcess EmptyList =
        new()
        {
            _evaluated = PineValue.EmptyList,
            _payload = Array.Empty<PineValueInProcess>(),
            _length = 0,
            _kind = (byte)PayloadKind.List,
        };

    /// <summary>
    /// The value of the empty blob, <see cref="PineValue.EmptyBlob"/>.
    /// </summary>
    public static readonly PineValueInProcess EmptyBlob = Create(PineValue.EmptyBlob);

    /// <summary>
    /// The kernel boolean true value, <see cref="PineKernelValues.TrueValue"/>.
    /// </summary>
    public static readonly PineValueInProcess KernelTrueValue = Create(PineKernelValues.TrueValue);

    /// <summary>
    /// The kernel boolean false value, <see cref="PineKernelValues.FalseValue"/>.
    /// </summary>
    public static readonly PineValueInProcess KernelFalseValue = Create(PineKernelValues.FalseValue);

    private static readonly FrozenDictionary<PineValue.BlobValue, PineValueInProcess> s_reusedBlobs =
        PineValue.ReusedBlobInstances.ToFrozenDictionary(
            blob => blob,
            blob => Create(blob),
            PineValue.BlobValue.BlobValueEqualityComparer.Instance);

    /// <summary>
    /// Create an in-process representation from an already evaluated <see cref="PineValue"/>.
    /// </summary>
    /// <param name="evaluated">The concrete value that should back this instance.</param>
    /// <returns>An in-process representation, reusing an interned instance when available.</returns>
    public static PineValueInProcess Create(PineValue evaluated)
    {
        var profile = PineVMWorkProfile.Current;
        profile?.Count(PineVMWorkProfile.Metric.CreateCalls);

        {
            if (evaluated == PineValue.EmptyList && EmptyList is { } reusedInst)
            {
                profile?.Count(PineVMWorkProfile.Metric.CreateReuses);
                return reusedInst;
            }
        }

        {
            if (evaluated == PineValue.EmptyBlob && EmptyBlob is { } reusedInst)
            {
                profile?.Count(PineVMWorkProfile.Metric.CreateReuses);
                return reusedInst;
            }
        }

        {
            if (evaluated == PineKernelValues.TrueValue && KernelTrueValue is { } reusedInst)
            {
                profile?.Count(PineVMWorkProfile.Metric.CreateReuses);
                return reusedInst;
            }
        }

        {
            if (evaluated == PineKernelValues.FalseValue && KernelFalseValue is { } reusedInst)
            {
                profile?.Count(PineVMWorkProfile.Metric.CreateReuses);
                return reusedInst;
            }
        }

        if (evaluated is PineValue.BlobValue blob)
        {
            if (blob.Bytes.Length is 1 && s_blobSingle is { } blobSingle)
            {
                profile?.Count(PineVMWorkProfile.Metric.CreateReuses);
                return blobSingle[blob.Bytes.Span[0]];
            }

            if (blob.Bytes.Length >= 2 &&
                blob.Bytes.Span[0] is 2 or 4 &&
                IntegerEncoding.TryParseSignedIntegerStrict(blob.Bytes.Span, out var integer) &&
                ReusedInstanceForInteger(integer) is { } reusedInteger)
            {
                profile?.Count(PineVMWorkProfile.Metric.CreateReuses);
                return reusedInteger;
            }

            if (s_reusedBlobs is { } reusedBlobs && reusedBlobs.TryGetValue(blob, out var reusedBlob))
            {
                profile?.Count(PineVMWorkProfile.Metric.CreateReuses);
                return reusedBlob;
            }
        }

        return
            new PineValueInProcess
            {
                _evaluated = evaluated,
            };
    }

    /// <summary>
    /// Create an in-process representation for a compiled literal, eagerly retaining all
    /// directly derivable representations alongside the evaluated value.
    /// </summary>
    public static PineValueInProcess CreateFullyRepresented(PineValue evaluated)
    {
        if (evaluated is PineValue.ListValue listValue)
        {
            if (listValue.Items.Length is 0)
            {
                return EmptyList;
            }

            var items = new PineValueInProcess[listValue.Items.Length];
            PineVMWorkProfile.Current?.ChildArray(items.Length);
            var sourceItems = listValue.Items.Span;

            for (var i = 0; i < sourceItems.Length; ++i)
            {
                items[i] = CreateWithDerivedRepresentations(sourceItems[i]);
            }

            return
                new PineValueInProcess
                {
                    _evaluated = evaluated,
                    _payload = items,
                    _length = items.Length,
                    _kind = (byte)PayloadKind.List,
                };
        }

        return CreateWithDerivedRepresentations(evaluated);
    }

    /// <summary>Retains a precomputed canonical list and already shared in-process child representations.</summary>
    public static PineValueInProcess CreateFullyRepresented(
        PineValue evaluated, IReadOnlyList<PineValueInProcess> items)
    {
        if (evaluated is not PineValue.ListValue list || list.Items.Length != items.Count)
        {
            throw new ArgumentException(
                "The canonical value and shared children must describe the same list.",
                nameof(items));
        }

        return
            items.Count is 0
            ?
            EmptyList
            :
            new PineValueInProcess
            {
                _evaluated = evaluated,
                _payload = items,
                _length = items.Count,
                _kind = (byte)PayloadKind.List,
            };
    }

    /// <summary>Prepends an item without first constructing a singleton Pine list.</summary>
    public static PineValueInProcess PrependItem(PineValueInProcess item, PineValueInProcess list)
    {
        if (!list.IsList())
            return EmptyList;

        if (list.DirectListOrNull is { } items)
        {
            if (items.Count is 0)
                return CreateList1(item);

            if (items.Count is 1)
                return CreateList2(item, items[0]);

            if (items is PrependListView || items.Count >= PrependMinBackLength)
            {
                return
                    CreateList(
                        PrependListView.Prepend([item], items),
                        item.MayContainDeferred || list.MayContainDeferred);
            }
        }

        var length = list.GetLength();

        if (length is 0)
            return CreateList1(item);

        if (length is 1)
            return CreateList2(item, list.GetElementAt(0));

        if (length >= ConcatDirectThreshold)
            return ConcatBinary(CreateList1(item), list);

        var result = new PineValueInProcess[length + 1];
        result[0] = item;

        for (var index = 0; index < length; index++)
            result[index + 1] = list.GetElementAt(index);

        return CreateList(result);
    }

    /// <summary>Combines a right-associated binary concatenation without intermediate wrappers for uniform blobs.</summary>
    public static PineValueInProcess ConcatManyRight(ReadOnlySpan<PineValueInProcess> parts)
    {
        if (parts.Length is 0)
            return EmptyList;

        if (parts.Length is 1)
            return parts[0];

        var blobs = true;

        for (var index = 0; index < parts.Length; index++)
            blobs &= parts[index].IsBlob();

        if (blobs)
        {
            var values = new PineValue[parts.Length];
            values[^2] = parts[^2].Evaluate();
            values[^1] = parts[^1].Evaluate();

            for (var index = parts.Length - 3; index >= 0; index--)
                values[index] = parts[index].Evaluate();

            return
                new PineValueInProcess
                {
                    _payload = new ImmutableConcatBuilder.Leaf(values),
                    _kind = (byte)PayloadKind.Concat,
                };
        }

        var result = parts[^1];

        for (var index = parts.Length - 2; index >= 0; index--)
            result = ConcatBinary(parts[index], result);

        return result;
    }

    private static PineValueInProcess CreateWithDerivedRepresentations(PineValue evaluated)
    {
        if (BuiltinFunction.SignedIntegerFromValueRelaxed(evaluated) is { } integer)
        {
            var integerValue = CreateInteger(integer);

            if (integerValue.Evaluate() == evaluated)
            {
                integerValue._length =
                    ((PineValue.BlobValue)evaluated).Bytes.Length;

                return integerValue;
            }

            return
                new PineValueInProcess
                {
                    _evaluated = evaluated,
                    _payload = integer,
                    _length = ((PineValue.BlobValue)evaluated).Bytes.Length,
                    _kind = (byte)PayloadKind.IntegerRelaxed,
                };
        }

        var value = Create(evaluated);

        value._length =
            evaluated is PineValue.BlobValue blobValue
            ?
            blobValue.Bytes.Length
            :
            ((PineValue.ListValue)evaluated).Items.Length;

        return value;
    }

    /// <summary>
    /// Creates an in-process representation of a single-item list without allocating a backing array.
    /// </summary>
    public static PineValueInProcess CreateList1(PineValueInProcess item0)
    {
        PineVMWorkProfile.Current?.Count(PineVMWorkProfile.Metric.CreateListCalls);
        return new List1Value(item0);
    }

    /// <summary>
    /// Creates an in-process representation of a two-item list without allocating a backing array.
    /// </summary>
    public static PineValueInProcess CreateList2(PineValueInProcess item0, PineValueInProcess item1)
    {
        PineVMWorkProfile.Current?.Count(PineVMWorkProfile.Metric.CreateListCalls);
        return new List2Value(item0, item1);
    }

    /// <summary>
    /// Create an in-process representation from a list of values without immediately constructing a <see cref="PineValue.ListValue"/> instance.
    /// </summary>
    /// <param name="list">The list items.</param>
    /// <remarks>
    /// This avoids computing aggregate derivations (hash codes, counts, etc.) until they are actually needed via <see cref="Evaluate"/>.
    /// </remarks>
    /// <returns>A new <see cref="PineValueInProcess"/> representing the list.</returns>
    public static PineValueInProcess CreateList(IReadOnlyList<PineValueInProcess> list) =>
        CreateList(
            list,
            list switch
            {
                PineValueInProcess[] or List<PineValueInProcess> => ContainsDeferred(list),

                // Never force a lazy view to classify its contents.
                _ =>
                true
            });

    private static PineValueInProcess CreateList(IReadOnlyList<PineValueInProcess> list, bool containsDeferred)
    {
        var profile = PineVMWorkProfile.Current;
        profile?.Count(PineVMWorkProfile.Metric.CreateListCalls);

        if (list.Count is 0)
        {
            profile?.Count(PineVMWorkProfile.Metric.CreateListReuses);
            return EmptyList;
        }

        return
            new PineValueInProcess
            {
                _payload = list,
                _containsDeferred = containsDeferred,
                _length = list.Count,
                _kind = (byte)PayloadKind.List,
            };
    }

    /// <summary>
    /// Creates a transparent deferred template value retaining a plan and the supplied environments.
    /// </summary>
    internal static PineValueInProcess CreateDeferredTemplateValue(
        ExpressionTemplatePlan templatePlan,
        CollectedTemplateEnvironments environments,
        Func<IReadOnlyList<PineValueInProcess>, PineValue> materialize,
        Action? reportMaterialization = null)
    {
        ArgumentNullException.ThrowIfNull(templatePlan);
        ArgumentNullException.ThrowIfNull(environments);
        ArgumentNullException.ThrowIfNull(materialize);
        PineVMWorkProfile.Current?.Count(PineVMWorkProfile.Metric.DeferredValuesCreated);

        var recipe = templatePlan.IntermediateRecipes[environments.Count - 1];

        var value =
            recipe is TemplateValueRecipe.List list
            ?
            CreateList(new DeferredTemplateRecipeItems(list, environments))
            :
            CreateFromTemplateRecipe(recipe, environments);

        var items = value.DirectListOrNull;

        // The representation is private to this intermediate: never attach a plan to a
        // shared constant or collected slot returned by recipe instantiation.
        var result =
            new PineValueInProcess
            {
                _evaluated = value._evaluated,
                _length = value._length,
                _payload =
                new DeferredTemplateValue(
                    templatePlan,
                    environments,
                    materialize,
                    reportMaterialization,
                    items,
                    items is null && value._evaluated is null ? value : null),
                _kind = (byte)PayloadKind.DeferredTemplate,
                _containsDeferred = true,
            };

        return
            result;
    }

    /// <summary>
    /// Returns the deferred template value without forcing its concrete Pine representation.
    /// </summary>
    internal DeferredTemplateValue? DeferredTemplateValueOrNull =>
        _kind == (byte)PayloadKind.DeferredTemplate ? (DeferredTemplateValue)_payload! : null;

    /// <summary>
    /// Create an in-process representation from an integer without immediately encoding it as a blob.
    /// </summary>
    /// <param name="integer">The integer payload to encode lazily.</param>
    /// <returns>A new <see cref="PineValueInProcess"/> representing the integer.</returns>
    public static PineValueInProcess CreateInteger(BigInteger integer) =>
        ReusedInstanceForInteger(integer) ??
        new PineValueInProcess
        {
            _payload = integer,
            _kind = (byte)PayloadKind.IntegerStrict,
        };

    /// <summary>
    /// Represents a nullable kernel integer result, using the empty list when there is no integer.
    /// </summary>
    public static PineValueInProcess CreateIntegerOrEmpty(BigInteger? integer) =>
        integer is { } value ? CreateInteger(value) : EmptyList;

    private static PineValueInProcess? ReusedInstanceForInteger(BigInteger integer)
    {
        if (0 <= integer)
        {
            if (s_integersPositive is { } positiveCache && integer < positiveCache.Count)
            {
                return positiveCache[(int)integer];
            }
        }
        else
        {
            var abs = -integer - 1;

            if (s_integersNegative is { } negativeCache && abs < negativeCache.Count)
            {
                return negativeCache[(int)abs];
            }
        }

        return null;
    }

    private static PineValueInProcess CreateFromBlob(
        PineValue.BlobValue source,
        int startIndex,
        int takeCount)
    {
        if (takeCount < 1)
            return EmptyBlob;

        var remainingAfterStart = source.Bytes.Length - startIndex;

        if (remainingAfterStart < 1)
            return EmptyBlob;

        var resultLength =
            takeCount < remainingAfterStart
            ?
            takeCount
            :
            remainingAfterStart;

        if (resultLength is 1 && s_blobSingle is { } blobSingle)
        {
            return blobSingle[source.Bytes.Span[startIndex]];
        }

        if (resultLength <= ShortBlobLengthThreshold)
        {
            var firstByte = source.Bytes.Span[startIndex];
            var secondByte = source.Bytes.Span[startIndex + 1];

            if (firstByte is 4)
            {
                if (resultLength is 2)
                {
                    return CreateInteger(secondByte);
                }

                if (resultLength is 3 && secondByte is not 0)
                {
                    var thirdByte = source.Bytes.Span[startIndex + 2];

                    return CreateInteger((secondByte << 8) | thirdByte);
                }
            }

            // Canonical encoding of negative integer?
            if (firstByte is 2 && secondByte is not 0)
            {
                if (resultLength is 2)
                {
                    return CreateInteger(-secondByte);
                }

                if (resultLength is 3)
                {
                    var thirdByte = source.Bytes.Span[startIndex + 2];

                    return CreateInteger(-((secondByte << 8) | thirdByte));
                }
            }

            var blobValue = PineValue.Blob(source.Bytes.Slice(startIndex, resultLength));

            return Create(blobValue);
        }

        return
            new PineValueInProcess
            {
                _payload = new ImmutableSliceBuilder(source, startIndex, takeCount, FinalValue: null),
                _kind = (byte)PayloadKind.Slice,
            };
    }

    /// <summary>
    /// Representation of a boolean, as returned by kernel functions such as <see cref="BuiltinFunction.equal(PineValue)"/>.
    /// </summary>
    /// <param name="boolean">The boolean value to represent.</param>
    public static PineValueInProcess CreateBool(bool boolean)
    {
        return boolean ? KernelTrueValue : KernelFalseValue;
    }

    /// <summary>
    /// Represents a nullable kernel predicate result, using the empty list when there is no Boolean.
    /// </summary>
    public static PineValueInProcess CreateBoolOrEmpty(bool? boolean) =>
        boolean is { } value ? CreateBool(value) : EmptyList;

    /// <summary>
    /// Parameterless constructor. Marked <see langword="protected"/> so that specialized
    /// in-process representations (for example interpreter closures that are not backed by a
    /// concrete <see cref="PineValue"/>) can derive from this type while the standard factory
    /// methods (<see cref="Create(PineValue)"/>, <see cref="CreateList(IReadOnlyList{PineValueInProcess})"/>, …)
    /// remain the only way to construct ordinary values.
    /// </summary>
    protected PineValueInProcess()
    {
        PineVMWorkProfile.Current?.Count(PineVMWorkProfile.Metric.WrapperAllocations);
    }

    /// <summary>
    /// Gets the evaluated <see cref="PineValue"/> if it has already been computed, without triggering evaluation.
    /// </summary>
    /// <remarks>
    /// This property returns null if the value has not yet been evaluated. Use <see cref="Evaluate"/> to force evaluation.
    /// </remarks>
    /// <returns>The cached <see cref="PineValue"/> or null if not yet evaluated.</returns>
    public PineValue? EvaluatedOrNull => _evaluated;

    /// <summary>
    /// Exposes the directly available in-process child items of a list without forcing evaluation.
    /// </summary>
    /// <remarks>
    /// Returns <c>null</c> for values without a direct list representation (blobs, integers,
    /// slice/concat builders, or values created only from an evaluated representation).
    /// </remarks>
    /// <returns>The in-process child items, or <c>null</c> when no direct list representation is available.</returns>
    public IReadOnlyList<PineValueInProcess>? ListItemsOrNull() => DirectListOrNull;

    /// <summary>
    /// Exposes unevaluated in-process child items without forcing evaluation.
    /// </summary>
    public IReadOnlyList<PineValueInProcess>? UnevaluatedStructuralItemsOrNull() =>
        ListItemsOrNull();

    /// <summary>
    /// Gets the cached integer representation without attempting a conversion.
    /// </summary>
    public BigInteger? IntegerOrNull =>
        Volatile.Read(ref _kind) is (byte)PayloadKind.IntegerRelaxed or (byte)PayloadKind.IntegerStrict
        ?
        (BigInteger)_payload!
        :
        null;

    /// <summary>
    /// Gets the cached sequence length without attempting to derive it.
    /// </summary>
    public int? LengthOrNull => _length >= 0 ? _length : null;

    // Probing needs only the structural hash. Publication still materializes the arguments.
    internal int InvocationArgumentHash()
    {
        // A shared subtree can occur exponentially often in the expanded list. Bound the
        // entire walk, then let Evaluate memoize the remaining subtrees as usual.
        var remainingItems = 64;
        return InvocationArgumentHash(ref remainingItems);
    }

    private int InvocationArgumentHash(ref int remainingItems)
    {
        if (_evaluated is { } evaluated)
            return evaluated.GetHashCode();

        if (SliceBuilderOrNull is { } slice)
        {
            if (slice.FinalValue is { } finalValue)
                return finalValue.GetHashCode();

            var length = slice.GetLength();

            // Borrow the range only for this call. An empty range may start beyond the end.
            if (slice.Original is PineValue.BlobValue blob)
            {
                if (length is 0)
                    return PineValue.EmptyBlob.GetHashCode();

                var bytes = blob.Bytes.Slice(slice.SkipCount, length);
                return new PineValue.BlobValue.BlobValueStruct(bytes).GetHashCode();
            }

            if (slice.Original is PineValue.ListValue list)
            {
                if (length is 0)
                    return PineValue.EmptyList.GetHashCode();

                var range = list.Items.Slice(slice.SkipCount, length);
                return new PineValue.ListValue.ListValueStruct(range).GetHashCode();
            }
        }

        if ((PayloadKind)_kind is PayloadKind.List1 or PayloadKind.List2 or PayloadKind.List &&
            DirectListOrNull is { } items && items.Count <= remainingItems)
        {
            remainingItems -= items.Count;

            // Mirror PineValue.ListValue.ComputeDerivations without allocating a child array.
            var hash = new HashCode();

            for (var i = 0; i < items.Count; i++)
                hash.Add(items[i].InvocationArgumentHash(ref remainingItems));

            return hash.ToHashCode();
        }

        return Evaluate().GetHashCode();
    }

    /// <summary>
    /// Materializes this instance into a concrete <see cref="PineValue"/>.
    /// </summary>
    /// <remarks>
    /// If the value was already evaluated earlier, the cached instance is returned. Otherwise the required builder
    /// (slice / concat / integer / list) is evaluated lazily and the result cached for subsequent calls.
    /// </remarks>
    /// <returns>The fully evaluated <see cref="PineValue"/>.</returns>
    public PineValue Evaluate()
    {
        var profile = PineVMWorkProfile.Current;
        profile?.Count(PineVMWorkProfile.Metric.EvaluateCalls);

        if (_evaluated is not null)
        {
            profile?.Count(PineVMWorkProfile.Metric.EvaluateCached);
            return _evaluated;
        }

        profile?.Count(PineVMWorkProfile.Metric.EvaluateUncached);
        profile?.Checkpoint();

        switch ((PayloadKind)Volatile.Read(ref _kind))
        {
            case PayloadKind.Slice:
                _evaluated = ((ImmutableSliceBuilder)_payload!).Evaluate();
                return _evaluated;

            case PayloadKind.Concat:
                _evaluated = ((ImmutableConcatBuilder)_payload!).Evaluate();
                return _evaluated;

            case PayloadKind.IntegerRelaxed:
            case PayloadKind.IntegerStrict:
                {
                    var integer = (BigInteger)_payload!;

                    if (integer < int.MaxValue && integer > int.MinValue)
                    {
                        if (s_integersPositive is { } positiveCache && s_integersNegative is { } negativeCache)
                        {
                            var int32 = (int)integer;

                            if (int32 >= 0 && int32 < positiveCache.Count)
                            {
                                var reused = positiveCache[int32];
                                _evaluated = reused.Evaluate();
                                return _evaluated;
                            }

                            if (int32 < 0)
                            {
                                var index = -int32 - 1;

                                if (index < negativeCache.Count)
                                {
                                    var reused = negativeCache[index];
                                    _evaluated = reused.Evaluate();
                                    return _evaluated;
                                }
                            }
                        }
                    }

                    _evaluated = IntegerEncoding.EncodeSignedInteger(integer);
                    return _evaluated;
                }

            case PayloadKind.DeferredTemplate:
                {
                    var deferredTemplateValue = (DeferredTemplateValue)_payload!;
                    profile?.DeferredMaterialized(deferredTemplateValue.Environments.Count);
                    _evaluated = deferredTemplateValue.Materialize(deferredTemplateValue.Environments);
                    (s_templateMaterializationReporter.Value ?? deferredTemplateValue.ReportMaterialization)?.Invoke();

                    return _evaluated;
                }

            case PayloadKind.List1:
                {
                    profile?.Count(PineVMWorkProfile.Metric.ConcreteChildArrays);
                    profile?.Count(PineVMWorkProfile.Metric.ConcreteChildItems, 1);
                    _evaluated = PineValue.List([((PineValueInProcess)_payload!).Evaluate()]);
                    profile?.MaterializedList();
                    return _evaluated;
                }

            case PayloadKind.List2:
                {
                    profile?.Count(PineVMWorkProfile.Metric.ConcreteChildArrays);
                    profile?.Count(PineVMWorkProfile.Metric.ConcreteChildItems, 2);

                    _evaluated =
                        PineValue.List(
                            [((PineValueInProcess)_payload!).Evaluate(), ((List2Value)this).Item1.Evaluate()]);

                    profile?.MaterializedList();
                    return _evaluated;
                }

            case PayloadKind.List:
                {
                    var list = (IReadOnlyList<PineValueInProcess>)_payload!;
                    var evaluatedItems = new PineValue[list.Count];

                    profile?.Count(PineVMWorkProfile.Metric.ConcreteChildArrays);
                    profile?.Count(PineVMWorkProfile.Metric.ConcreteChildItems, evaluatedItems.Length);

                    for (var i = 0; i < list.Count; i++)
                    {
                        if (profile is not null && (i & 4095) is 0)
                            profile.Checkpoint(force: true);

                        evaluatedItems[i] = list[i].Evaluate();
                    }

                    _evaluated = PineValue.List(evaluatedItems);
                    profile?.MaterializedList();

                    return _evaluated;
                }

            default:
                throw new NotImplementedException(
                    "Missing branch in PineValueInProcess.AsEvaluated (" + GetType().Name + ")");
        }
    }

    /// <summary>
    /// Materializes a blob, or returns null without materializing a value known to be a list.
    /// </summary>
    public PineValue.BlobValue? EvaluateIfBlob()
    {
        if (_evaluated is { } evaluated)
            return evaluated as PineValue.BlobValue;

        return
            _kind == (byte)PayloadKind.DeferredTemplate || IsBlob()
            ?
            Evaluate() as PineValue.BlobValue
            :
            null;
    }

    /// <summary>
    /// Materializes a list, or returns null without materializing a value known to be a blob.
    /// </summary>
    public PineValue.ListValue? EvaluateIfList()
    {
        if (_evaluated is { } evaluated)
            return evaluated as PineValue.ListValue;

        return
            _kind == (byte)PayloadKind.DeferredTemplate || IsList()
            ?
            Evaluate() as PineValue.ListValue
            :
            null;
    }

    /// <summary>
    /// Attempts to obtain the integer interpretation of this value (signed).
    /// </summary>
    /// <remarks>
    /// If the value has not yet been materialized it will be evaluated first. The parsed integer is cached
    /// so repeated calls are cheap. If the value cannot be interpreted as an integer, <c>null</c> is returned.
    /// </remarks>
    /// <returns>The parsed <see cref="BigInteger"/> or <c>null</c>.</returns>
    public BigInteger? AsInteger()
    {
        var kind = (PayloadKind)Volatile.Read(ref _kind);

        if (kind is PayloadKind.IntegerRelaxed or PayloadKind.IntegerStrict)
            return (BigInteger)_payload!;

        if (EvaluateIfBlob() is not { } blob)
            return null;

        var parsed = BuiltinFunction.SignedIntegerFromValueRelaxed(blob);

        if (parsed is { } intVal && kind is PayloadKind.EvaluatedOnly)
        {
            _payload = intVal;
            Volatile.Write(ref _kind, (byte)PayloadKind.IntegerRelaxed);
        }

        return parsed;
    }

    /// <summary>
    /// Predict whether the result from <see cref="Evaluate"/> would be a <see cref="PineValue.ListValue"/> value without fully evaluating.
    /// </summary>
    public bool IsList()
    {
        switch ((PayloadKind)Volatile.Read(ref _kind))
        {
            case PayloadKind.List:
            case PayloadKind.List1:
            case PayloadKind.List2:
                return true;

            case PayloadKind.IntegerRelaxed:
            case PayloadKind.IntegerStrict:
                return false;

            case PayloadKind.DeferredTemplate:
                if (((DeferredTemplateValue)_payload!).ListItems is not null)
                    return true;

                return Evaluate() is PineValue.ListValue;

            case PayloadKind.EvaluatedOnly:
                if (_evaluated is not null)
                    return _evaluated is PineValue.ListValue;

                break;

            case PayloadKind.Slice:
                return ((ImmutableSliceBuilder)_payload!).IsList();

            case PayloadKind.Concat:
                return ((ImmutableConcatBuilder)_payload!).IsList();
        }

        throw new NotImplementedException(
            "Missing branch in " + nameof(IsList));
    }

    /// <summary>
    /// Predict whether the result from <see cref="Evaluate"/> would be a <see cref="PineValue.BlobValue"/> value without fully evaluating.
    /// </summary>
    public bool IsBlob()
    {
        switch ((PayloadKind)Volatile.Read(ref _kind))
        {
            case PayloadKind.List:
            case PayloadKind.List1:
            case PayloadKind.List2:
                return false;

            case PayloadKind.IntegerRelaxed:
            case PayloadKind.IntegerStrict:
                return true;

            case PayloadKind.DeferredTemplate:
                if (((DeferredTemplateValue)_payload!).ListItems is not null)
                    return false;

                return Evaluate() is PineValue.BlobValue;

            case PayloadKind.EvaluatedOnly:
                if (_evaluated is not null)
                    return _evaluated is PineValue.BlobValue;

                break;

            case PayloadKind.Slice:
                return ((ImmutableSliceBuilder)_payload!).IsBlob();

            case PayloadKind.Concat:
                return ((ImmutableConcatBuilder)_payload!).IsBlob();
        }

        throw new NotImplementedException(
            "Missing branch in " + nameof(IsBlob));
    }

    /// <summary>
    /// Predict the length of the value from <see cref="Evaluate"/> without actually evaluating it.
    /// </summary>
    /// <returns></returns>
    /// <exception cref="NotImplementedException"></exception>
    public int GetLength()
    {
        if (_length >= 0)
            return _length;

        switch ((PayloadKind)Volatile.Read(ref _kind))
        {
            case PayloadKind.List1:
                return _length = 1;

            case PayloadKind.List2:
                return _length = 2;

            case PayloadKind.List:
                return _length = ((IReadOnlyList<PineValueInProcess>)_payload!).Count;

            case PayloadKind.DeferredTemplate:
                if (((DeferredTemplateValue)_payload!).ListItems is { } deferredList)
                    return _length = deferredList.Count;

                return _length = BuiltinFunctionSpecialized.length_as_int(Evaluate());

            case PayloadKind.EvaluatedOnly:
                if (_evaluated is not null)
                    return _length = BuiltinFunctionSpecialized.length_as_int(_evaluated);

                break;

            case PayloadKind.IntegerRelaxed:
            case PayloadKind.IntegerStrict:
                {
                    if (_evaluated is not null)
                        return _length = BuiltinFunctionSpecialized.length_as_int(_evaluated);

                    var asEncoded = IntegerEncoding.EncodeSignedInteger((BigInteger)_payload!);
                    return _length = BuiltinFunctionSpecialized.length_as_int(asEncoded);
                }

            case PayloadKind.Slice:
                return _length = ((ImmutableSliceBuilder)_payload!).GetLength();

            case PayloadKind.Concat:
                return _length = ((ImmutableConcatBuilder)_payload!).PredictLength();
        }

        throw new NotImplementedException(
            "Missing branch in " + nameof(GetLength));
    }

    /// <summary>
    /// Tests the sequence length without materializing a list or encoding a native integer.
    /// </summary>
    public bool LengthEqual(long length)
    {
        if (length < 0)
            return false;

        if (_length >= 0)
            return _length == length;

        if (DirectListOrNull is { } list)
            return list.Count == length;

        if (_evaluated is { } evaluated)
        {
            return evaluated switch
            {
                PineValue.BlobValue blob => blob.Bytes.Length == length,
                PineValue.ListValue items => items.Items.Length == length,

                _ =>
                throw new NotImplementedException(
                    nameof(LengthEqual) + " does not handle value variant: " + evaluated.GetType().Name)
            };
        }

        if (IntegerOrNull is { } integer)
            return BigInteger.Abs(integer).GetByteCount(isUnsigned: true) + 1 == length;

        return GetLength() == length;
    }

    /// <summary>
    /// Analog to <see cref="BuiltinFunctionSpecialized.skip(BigInteger, PineValue)"/>
    /// </summary>
    /// <param name="skipCount">Number of elements/bytes to skip.</param>
    /// <param name="source">The source sequence value.</param>
    /// <returns>A new <see cref="PineValueInProcess"/> wrapping the lazily skipped value.</returns>
    public static PineValueInProcess Skip(int skipCount, PineValueInProcess source)
    {
        if (skipCount <= 0)
        {
            return source;
        }

        if (source.SliceBuilderOrNull is { } sliceBuilder)
        {
            return
                new PineValueInProcess
                {
                    _payload = sliceBuilder.Skip(skipCount),
                    _kind = (byte)PayloadKind.Slice,
                };
        }

        if (source.DirectListOrNull is { } list)
        {
            var remaining = list.Count - skipCount;

            if (remaining <= 0)
            {
                return EmptyList;
            }

            if (remaining is 1)
                return CreateList1(list[skipCount]);

            if (remaining is 2)
                return CreateList2(list[skipCount], list[skipCount + 1]);

            return CreateList(ListItemsSlice.Create(list, skipCount, remaining), source.MayContainDeferred);
        }

        var evaluated = source.Evaluate();

        if (evaluated is PineValue.BlobValue blobValue)
        {
            var startIndex = Math.Min(skipCount, blobValue.Bytes.Length);
            var resultLength = blobValue.Bytes.Length - startIndex;

            return CreateFromBlob(blobValue, startIndex, resultLength);
        }

        return
            new PineValueInProcess
            {
                _payload = new ImmutableSliceBuilder(evaluated, skipCount, TakeCount: null, FinalValue: null),
                _kind = (byte)PayloadKind.Slice,
            };
    }

    /// <summary>
    /// Skip elements or bytes, then take up to <paramref name="takeCount"/> from the remainder.
    /// </summary>
    public static PineValueInProcess Slice(int skipCount, int takeCount, PineValueInProcess source)
    {
        if (skipCount <= 0)
            return Take(takeCount, source);

        if (source.SliceBuilderOrNull is { } sliceBuilder)
        {
            var remaining = Math.Max(0, sliceBuilder.GetLength() - skipCount);

            return
                new PineValueInProcess
                {
                    _payload =
                    takeCount >= remaining
                    ?
                    sliceBuilder.Skip(skipCount)
                    :
                    sliceBuilder.Slice(skipCount, takeCount),
                    _kind = (byte)PayloadKind.Slice,
                };
        }

        if (source.DirectListOrNull is { } list)
        {
            var remaining = list.Count - skipCount;

            if (remaining <= 0 || takeCount <= 0)
                return EmptyList;

            var count = Math.Min(remaining, takeCount);

            if (count is 1)
                return CreateList1(list[skipCount]);

            if (count is 2)
                return CreateList2(list[skipCount], list[skipCount + 1]);

            return CreateList(ListItemsSlice.Create(list, skipCount, count), source.MayContainDeferred);
        }

        var evaluated = source.Evaluate();

        if (evaluated is PineValue.BlobValue blobValue)
        {
            var startIndex = Math.Min(skipCount, blobValue.Bytes.Length);
            var remaining = blobValue.Bytes.Length - startIndex;

            if (remaining > ShortBlobLengthThreshold)
            {
                return
                    new PineValueInProcess
                    {
                        _payload =
                        new ImmutableSliceBuilder(
                            blobValue,
                            startIndex,
                            takeCount >= remaining ? remaining : Math.Max(0, takeCount),
                            FinalValue: null),
                        _kind = (byte)PayloadKind.Slice,
                    };
            }

            return CreateFromBlob(blobValue, startIndex, Math.Min(remaining, takeCount));
        }

        var listLength = ((PineValue.ListValue)evaluated).Items.Length;
        var remainingLength = Math.Max(0, listLength - skipCount);

        return
            new PineValueInProcess
            {
                _payload =
                new ImmutableSliceBuilder(
                    evaluated,
                    skipCount,
                    takeCount < remainingLength ? Math.Max(0, takeCount) : null,
                    FinalValue: null),
                _kind = (byte)PayloadKind.Slice,
            };
    }

    /// <summary>
    /// Classifies a slice for a switch over blobs of up to four bytes and the empty list.
    /// For blob sources with available bytes this reads the original memory without creating a slice value.
    /// </summary>
    public static (bool Blob, int Length, uint Word) GetShortSliceSwitchKey(
        PineValueInProcess source, BigInteger? skipCount, int takeCount)
    {
        if (skipCount is not { } skip)
            return (false, 0, 0u);

        var offset = skip < 0 ? 0 : (int)skip;

        if (source._evaluated is PineValue.BlobValue blob)
        {
            var bytes = blob.Bytes.Span;
            var start = Math.Min(offset, bytes.Length);
            var length = Math.Min(takeCount, bytes.Length - start);
            return (true, length, PackShortBlob(bytes.Slice(start, length)));
        }

        var slice = Slice(offset, takeCount, source).Evaluate();

        return slice switch
        {
            PineValue.BlobValue slicedBlob => (true, slicedBlob.Bytes.Length, PackShortBlob(slicedBlob.Bytes.Span)),
            PineValue.ListValue list => (false, list.Items.Length, 0u),

            _ =>
            throw new NotImplementedException("GetShortSliceSwitchKey does not handle: " + slice.GetType().Name)
        };
    }

    internal static uint PackShortBlob(ReadOnlySpan<byte> bytes) =>
        bytes.Length switch
        {
            0 => 0u,
            1 => bytes[0],
            2 => System.Buffers.Binary.BinaryPrimitives.ReadUInt16BigEndian(bytes),
            3 => ((uint)bytes[0] << 16) | System.Buffers.Binary.BinaryPrimitives.ReadUInt16BigEndian(bytes[1..]),
            4 => System.Buffers.Binary.BinaryPrimitives.ReadUInt32BigEndian(bytes),

            _ =>
            throw new ArgumentOutOfRangeException(nameof(bytes), "Expected at most four bytes.")
        };

    /// <summary>
    /// Analog to <see cref="BuiltinFunctionSpecialized.take(BigInteger, PineValue)"/>
    /// </summary>
    /// <param name="takeCount">Maximum number of elements/bytes to take.</param>
    /// <param name="source">The source sequence value.</param>
    /// <returns>A new <see cref="PineValueInProcess"/> representing the sliced value.</returns>
    public static PineValueInProcess Take(int takeCount, PineValueInProcess source)
    {
        if (source.GetLength() <= takeCount)
        {
            return source;
        }

        if (source.SliceBuilderOrNull is { } sliceBuilder)
        {
            return
                new PineValueInProcess
                {
                    _payload = sliceBuilder.Take(takeCount),
                    _kind = (byte)PayloadKind.Slice,
                };
        }

        if (source.DirectListOrNull is { } list)
        {
            if (list.Count <= takeCount)
            {
                return source;
            }

            if (takeCount <= 0)
            {
                return EmptyList;
            }

            if (takeCount is 1)
                return CreateList1(list[0]);

            if (takeCount is 2)
                return CreateList2(list[0], list[1]);

            return CreateList(ListItemsSlice.Create(list, 0, takeCount), source.MayContainDeferred);
        }

        var evaluated = source.Evaluate();

        if (evaluated is PineValue.BlobValue blobValue)
        {
            return CreateFromBlob(blobValue, startIndex: 0, takeCount);
        }

        return
            new PineValueInProcess
            {
                _payload = new ImmutableSliceBuilder(evaluated, SkipCount: 0, takeCount, FinalValue: null),
                _kind = (byte)PayloadKind.Slice,
            };
    }

    /// <summary>
    /// Analog to a combination of kernel functions as follows:
    /// <see cref="BuiltinFunction.reverse(PineValue)"/>,
    /// <see cref="BuiltinFunction.take(PineValue)"/>,
    /// <see cref="BuiltinFunction.reverse(PineValue)"/>
    /// </summary>
    public static PineValueInProcess TakeLast(int takeCount, PineValueInProcess source)
    {
        if (source.SliceBuilderOrNull is { } sliceBuilder)
        {
            var taken = sliceBuilder.TakeLast(takeCount);

            if (ReferenceEquals(taken, sliceBuilder))
            {
                return source;
            }

            return
                new PineValueInProcess
                {
                    _payload = taken,
                    _kind = (byte)PayloadKind.Slice,
                };
        }

        if (source.DirectListOrNull is { } list && list.Count <= takeCount)
        {
            return source;
        }

        if (source.ConcatBuilderOrNull is { } concatBuilder &&
            concatBuilder.PredictLength() <= takeCount)
        {
            return source;
        }

        var evaluated = source.Evaluate();

        if (BuiltinFunctionSpecialized.length_as_int(evaluated) <= takeCount)
        {
            return source;
        }

        if (evaluated is PineValue.BlobValue blobValue)
        {
            var resultLength =
                takeCount <= 0
                ?
                0
                :
                Math.Min(takeCount, blobValue.Bytes.Length);

            var startIndex = Math.Max(0, blobValue.Bytes.Length - resultLength);

            return
                CreateFromBlob(
                    blobValue,
                    startIndex,
                    resultLength);
        }

        return
            new PineValueInProcess
            {
                _payload =
                takeCount <= 0
                ?
                new ImmutableSliceBuilder(evaluated, SkipCount: 0, TakeCount: 0, PineValue.EmptyList)
                :
                new ImmutableSliceBuilder(
                    evaluated,
                    SkipCount: ((PineValue.ListValue)evaluated).Items.Length - takeCount,
                    TakeCount: takeCount,
                    FinalValue: null),
                _kind = (byte)PayloadKind.Slice,
            };
    }

    /// <summary>
    /// Analog to <see cref="BuiltinFunction.reverse(PineValue)"/>.
    /// </summary>
    /// <remarks>
    /// For list values the reversal is built structurally over the in-process child items so that
    /// specialized child instances that lack a concrete <see cref="PineValue"/> encoding (for
    /// example interpreter closures) are preserved rather than being forced through
    /// <see cref="Evaluate"/>. The blob path reuses the concrete kernel implementation.
    /// </remarks>
    public static PineValueInProcess Reverse(PineValueInProcess input)
    {
        if (input.IsList())
        {
            var length = input.GetLength();

            if (length <= 1)
                return input;

            var structuralItems = input.UnevaluatedStructuralItemsOrNull();

            var reversed = new PineValueInProcess[length];
            PineVMWorkProfile.Current?.ChildArray(reversed.Length);

            if (structuralItems is not null)
            {
                for (var i = 0; i < length; ++i)
                {
                    reversed[length - 1 - i] = structuralItems[i];
                }
            }
            else
            {
                for (var i = 0; i < length; ++i)
                {
                    reversed[length - 1 - i] = input.GetElementAt(i);
                }
            }

            return CreateList(reversed);
        }

        if (input.EvaluatedOrNull is PineValue.BlobValue blobValue &&
            blobValue.Bytes.Length <= 1)
        {
            return input;
        }

        // Blob (or other concrete) path: no specialized children can be embedded.
        return Create(BuiltinFunction.reverse(input.Evaluate()));
    }

    /// <summary>Replaces one list item, leaving non-lists and invalid indices unchanged.</summary>
    public static PineValueInProcess ListSetIndex(
        PineValueInProcess source,
        BigInteger? index,
        PineValueInProcess replacement)
    {
        if (index is not { } parsed || parsed < 0 || int.MaxValue < parsed)
            return source;

        var target = (int)parsed;
        var original = source;

        while (source._evaluated is null && source.DeferredTemplateValueOrNull?.NonListView is { } view)
            source = view;

        if (source._evaluated is PineValue.ListValue list)
            return SetConcrete(list.Items.Span);

        if (source.DirectListOrNull is { } items)
        {
            var count = items.Count;

            if (count <= target || ReferenceEquals(items[target], replacement))
                return original;

            if (count is 1)
                return CreateList1(replacement);

            if (count is 2)
                return target is 0 ? CreateList2(replacement, items[1]) : CreateList2(items[0], replacement);

            var updated = new PineValueInProcess[count];

            for (var i = 0; i < updated.Length; ++i)
                updated[i] = i == target ? replacement : items[i];

            return CreateList(updated);
        }

        if (source.TryGetSliceListItems(out var slice))
            return SetConcrete(slice);

        if (source.ConcatBuilderOrNull is { } concat && concat.IsList() && target < concat.PredictLength())
        {
            var updated = new PineValue[concat.PredictLength()];

            for (var offset = 0; offset < updated.Length;)
            {
                var (segment, skip) = FindConcatSegment(concat, offset);
                var itemsInSegment = ((PineValue.ListValue)segment).Items.Span[skip..];
                itemsInSegment.CopyTo(updated.AsSpan(offset));
                offset += itemsInSegment.Length;
            }

            updated[target] = replacement.Evaluate();
            return Create(PineValue.List(updated));
        }

        return original;

        PineValueInProcess SetConcrete(ReadOnlySpan<PineValue> items)
        {
            if (items.Length <= target)
                return original;

            var value = replacement.Evaluate();

            if (ReferenceEquals(items[target], value))
                return original;

            var updated = items.ToArray();
            updated[target] = value;
            return Create(PineValue.List(updated));
        }
    }

    /// <summary>
    /// Analog to <see cref="BuiltinFunction.head(PineValue)"/>.
    /// </summary>
    /// <remarks>
    /// For list values the first in-process child item is returned without forcing evaluation, so
    /// that a specialized child instance that lacks a concrete <see cref="PineValue"/> encoding
    /// (for example an interpreter closure) is preserved.
    /// </remarks>
    public static PineValueInProcess Head(PineValueInProcess input)
    {
        if (input.IsList())
        {
            if (input.GetLength() is 0)
                return EmptyList;

            return input.GetElementAt(0);
        }

        if (input.EvaluatedOrNull is PineValue.BlobValue blobValue &&
            blobValue.Bytes.Length <= 1)
        {
            return input;
        }

        // Blob (or other concrete) path.
        return Create(BuiltinFunction.head(input.Evaluate()));
    }

    /// <summary>
    /// Analog to <see cref="BuiltinFunction.concat(PineValue)"/>
    /// </summary>
    /// <remarks>
    /// When the inputs are lists, the concatenation is built structurally over the in-process
    /// child items so that specialized child instances that lack a concrete
    /// <see cref="PineValue"/> encoding (for example interpreter closures) are preserved rather
    /// than being forced through <see cref="Evaluate"/>. Blob concatenation reads the parts'
    /// bytes without materializing the enclosing list.
    /// </remarks>
    public static PineValueInProcess Concat(PineValueInProcess input)
    {
        if (input.EvaluatedOrNull is { } evaluated)
            return Create(BuiltinFunction.concat(evaluated));

        if (!input.IsList())
            return EmptyList;

        var length = input.GetLength();

        if (length is 0)
            return EmptyList;

        if (length is 1)
            return input.GetElementAt(0);

        if (length is 2 && TryConcatByPrepending(input.GetElementAt(0), input.GetElementAt(1)) is { } prepended)
        {
            return prepended;
        }

        if (length is 2)
        {
            if (input.DirectListOrNull is { } list &&
                list[0]._evaluated is not null &&
                list[1]._evaluated is not null)
            {
                return ConcatBinary(list[0], list[1]);
            }
        }

        // Skip over any leading empty lists, mirroring BuiltinFunctionSpecialized.concat, so that
        // the first remaining part determines whether this is a list or blob concatenation.
        var firstNonEmptyIndex = 0;

        while (firstNonEmptyIndex < length)
        {
            var item = input.GetElementAt(firstNonEmptyIndex);

            if (item.IsList() && item.GetLength() is 0)
            {
                ++firstNonEmptyIndex;
                continue;
            }

            break;
        }

        if (firstNonEmptyIndex >= length)
            return EmptyList;

        var head = input.GetElementAt(firstNonEmptyIndex);

        if (firstNonEmptyIndex == length - 1)
            return head;

        var onlyEmptyListsRemain = true;

        for (var i = firstNonEmptyIndex + 1; i < length; ++i)
        {
            var part = input.GetElementAt(i);

            if (!part.IsList() || part.GetLength() is not 0)
            {
                onlyEmptyListsRemain = false;
                break;
            }
        }

        if (onlyEmptyListsRemain)
            return head;

        if (head.IsList())
        {
            // List concatenation: preserve the in-process child items so embedded specialized
            // instances (such as interpreter closures) are not forced to a concrete PineValue.
            var items = new List<PineValueInProcess>();

            for (var i = firstNonEmptyIndex; i < length; ++i)
            {
                var part = input.GetElementAt(i);

                if (!part.IsList())
                {
                    // Mirror the kernel: a non-list part among lists yields the empty list.
                    return EmptyList;
                }

                AppendListItems(part, items);
            }

            return CreateList(items);
        }

        if (length is 2)
        {
            return ConcatBinary(input.GetElementAt(0), input.GetElementAt(1));
        }

        var blobs = new List<ReadOnlyMemory<byte>>(length - firstNonEmptyIndex);

        for (var i = firstNonEmptyIndex; i < length; ++i)
        {
            var part = input.GetElementAt(i);

            if (part.IsList() && part.GetLength() is 0)
                continue;

            if (part.EvaluateIfBlob() is not { } blob)
                return EmptyList;

            blobs.Add(blob.Bytes);
        }

        return Create(PineValue.Blob(BytesConversions.Concat(blobs)));
    }

    private const int PrependMaxFrontLength = 8;

    private const int PrependMinBackLength = 32;

    /// <summary>
    /// Covers the accumulator pattern <c>concat [ [ item ], acc ]</c> (as in <c>List.map</c>) with a
    /// <see cref="PrependListView"/>, so that building a list of n items this way costs O(n) in total
    /// instead of O(n²). Returns null when the pattern does not apply.
    /// </summary>
    private static PineValueInProcess? TryConcatByPrepending(
        PineValueInProcess front,
        PineValueInProcess back)
    {
        if (back.DirectListOrNull is not { } backList)
            return null;

        if (backList is not PrependListView && backList.Count < PrependMinBackLength)
            return null;

        if (!front.IsList())
            return null;

        var frontLength = front.GetLength();

        if (frontLength is 0 || PrependMaxFrontLength < frontLength)
            return null;

        var frontItems = front.UnevaluatedStructuralItemsOrNull();

        if (frontItems is null)
        {
            var copiedFrontItems = new PineValueInProcess[frontLength];
            PineVMWorkProfile.Current?.ChildArray(copiedFrontItems.Length);

            for (var i = 0; i < frontLength; ++i)
            {
                copiedFrontItems[i] = front.GetElementAt(i);
            }

            frontItems = copiedFrontItems;
        }

        return
            CreateList(
                PrependListView.Prepend(frontItems, backList),
                front.MayContainDeferred || back.MayContainDeferred);
    }

    /// <summary>
    /// Prepends a single item to a list without forcing evaluation of child items (preserving closures),
    /// using <see cref="PrependListView"/> for large lists so repeated cons stays O(n).
    /// </summary>
    internal static PineValueInProcess PrependListItem(
        PineValueInProcess item,
        PineValueInProcess list)
    {
        var length = list.GetLength();

        if (length is 0)
            return CreateList1(item);

        if (length is 1)
            return CreateList2(item, list.GetElementAt(0));

        if (list.DirectListOrNull is { } backList &&
            (backList is PrependListView || backList.Count >= PrependMinBackLength))
        {
            return
                CreateList(
                    PrependListView.Prepend([item], backList),
                    item.MayContainDeferred || list.MayContainDeferred);
        }

        var items = new PineValueInProcess[length + 1];
        PineVMWorkProfile.Current?.ChildArray(items.Length);
        items[0] = item;

        var structuralItems = list.UnevaluatedStructuralItemsOrNull();

        if (structuralItems is not null)
        {
            for (var i = 0; i < length; ++i)
                items[i + 1] = structuralItems[i];
        }
        else
        {
            for (var i = 0; i < length; ++i)
                items[i + 1] = list.GetElementAt(i);
        }

        return CreateList(items);
    }

    /// <summary>
    /// Appends two list values structurally without forcing evaluation of child items (preserving closures).
    /// </summary>
    internal static PineValueInProcess AppendLists(
        PineValueInProcess left,
        PineValueInProcess right)
    {
        var leftLength = left.GetLength();

        if (leftLength is 0)
            return right;

        var rightLength = right.GetLength();

        if (rightLength is 0)
            return left;

        if (leftLength is 1)
            return PrependListItem(left.GetElementAt(0), right);

        var items = new PineValueInProcess[leftLength + rightLength];
        PineVMWorkProfile.Current?.ChildArray(items.Length);

        var leftStructural = left.UnevaluatedStructuralItemsOrNull();

        if (leftStructural is not null)
        {
            for (var i = 0; i < leftLength; ++i)
                items[i] = leftStructural[i];
        }
        else
        {
            for (var i = 0; i < leftLength; ++i)
                items[i] = left.GetElementAt(i);
        }

        var rightStructural = right.UnevaluatedStructuralItemsOrNull();

        if (rightStructural is not null)
        {
            for (var i = 0; i < rightLength; ++i)
                items[leftLength + i] = rightStructural[i];
        }
        else
        {
            for (var i = 0; i < rightLength; ++i)
                items[leftLength + i] = right.GetElementAt(i);
        }

        return CreateList(items);
    }

    /// <summary>
    /// Appends the in-process child items of <paramref name="listValue"/> to <paramref name="destination"/>
    /// without forcing evaluation of child items.
    /// </summary>
    internal static void CopyListItemsTo(
        PineValueInProcess listValue,
        List<PineValueInProcess> destination) =>
        AppendListItems(listValue, destination);

    /// <summary>
    /// Appends the in-process child items of the list value <paramref name="listValue"/> to
    /// <paramref name="destination"/> without forcing evaluation, so that specialized child
    /// instances that lack a concrete <see cref="PineValue"/> encoding are preserved.
    /// </summary>
    private static void AppendListItems(
        PineValueInProcess listValue,
        List<PineValueInProcess> destination)
    {
        var structuralItems = listValue.UnevaluatedStructuralItemsOrNull();

        if (structuralItems is not null)
        {
            for (var i = 0; i < structuralItems.Count; ++i)
            {
                destination.Add(structuralItems[i]);
            }

            return;
        }

        var length = listValue.GetLength();

        for (var i = 0; i < length; ++i)
        {
            destination.Add(listValue.GetElementAt(i));
        }
    }

    private bool HasListItemsWithoutEvaluation() =>
        HasDirectList ||
        _evaluated is PineValue.ListValue ||
        SliceBuilderOrNull?.IsList() is true;

    /// <summary>
    /// Concatenates the binary content of two PineValueInProcess instances into a single value.
    /// </summary>
    /// <remarks>This method preserves any deferred or incremental evaluation present in the input values,
    /// enabling efficient concatenation of large or lazily-evaluated data. The resulting value may not be fully
    /// materialized until evaluated. Short lists with directly accessible items are concatenated via
    /// <see cref="CreateList(IReadOnlyList{PineValueInProcess})"/> without evaluating the operands or their child items.</remarks>
    /// <param name="left">The first value to concatenate. Represents the left operand in the concatenation.</param>
    /// <param name="right">The second value to concatenate. Represents the right operand in the concatenation.</param>
    /// <returns>A new PineValueInProcess instance containing the concatenated binary content of the left and right values.</returns>
    public static PineValueInProcess ConcatBinary(
        PineValueInProcess left,
        PineValueInProcess right)
    {
        if (!left.HasInteger && left.GetLength() is 0 &&
            (left.IsList() || right.IsBlob()))
        {
            return right;
        }

        if (!right.HasInteger && right.GetLength() is 0 &&
            (right.IsList() || left.IsBlob()))
        {
            return left;
        }

        if (left.HasListItemsWithoutEvaluation() &&
            right.HasListItemsWithoutEvaluation())
        {
            var leftLength = left.GetLength();
            var rightLength = right.GetLength();

            if (leftLength is 1 && rightLength is 1)
                return CreateList2(left.GetElementAt(0), right.GetElementAt(0));

            if (leftLength < ConcatDirectThreshold &&
                rightLength < ConcatDirectThreshold - leftLength)
            {
                var items = new PineValueInProcess[leftLength + rightLength];
                PineVMWorkProfile.Current?.ChildArray(items.Length);

                for (var i = 0; i < leftLength; ++i)
                {
                    items[i] = left.GetElementAt(i);
                }

                for (var i = 0; i < rightLength; ++i)
                {
                    items[leftLength + i] = right.GetElementAt(i);
                }

                return CreateList(items);
            }
        }

        if (left.ConcatBuilderOrNull is { } leftConcatBuilder &&
            right.ConcatBuilderOrNull is { } rightConcatBuilder)
        {
            if (leftConcatBuilder.IsList() &&
                leftConcatBuilder.PredictLength() is 0)
            {
                return right;
            }

            if (rightConcatBuilder.IsList() &&
                rightConcatBuilder.PredictLength() is 0)
            {
                return left;
            }

            return
                new PineValueInProcess
                {
                    _payload = new ImmutableConcatBuilder.Node([leftConcatBuilder, rightConcatBuilder]),
                    _kind = (byte)PayloadKind.Concat,
                };
        }

        if (left.ConcatBuilderOrNull is { } leftOnlyConcatBuilder)
        {
            if (right.GetLength() is 0 && right.IsList())
            {
                return left;
            }

            var rightEvaluated = right.Evaluate();

            return
                new PineValueInProcess
                {
                    _payload = leftOnlyConcatBuilder.AppendItems([rightEvaluated]),
                    _kind = (byte)PayloadKind.Concat,
                };
        }

        if (right.ConcatBuilderOrNull is { } rightOnlyConcatBuilder)
        {
            if (left.GetLength() is 0 && left.IsList())
            {
                return right;
            }

            var leftEvaluated = left.Evaluate();

            return
                new PineValueInProcess
                {
                    _payload = rightOnlyConcatBuilder.PrependItems([leftEvaluated]),
                    _kind = (byte)PayloadKind.Concat,
                };
        }

        if (AreEqual(left, PineValue.EmptyList))
        {
            return right;
        }

        if (AreEqual(right, PineValue.EmptyList))
        {
            return left;
        }

        var leftEval = left.Evaluate();
        var rightEval = right.Evaluate();

        if (leftEval is PineValue.ListValue leftList)
        {
            if (leftList.Items.Length is 0)
            {
                return right;
            }

            if (rightEval is PineValue.ListValue rightList)
            {
                if (rightList.Items.Length is 0)
                {
                    return left;
                }

                var length = leftList.Items.Length + rightList.Items.Length;

                if (length < ConcatDirectThreshold)
                {
                    return Create(BuiltinFunctionSpecialized.concat(leftList, rightList));
                }
            }
            else
            {
                return EmptyList;
            }
        }

        if (leftEval is PineValue.BlobValue leftBlob)
        {
            if (rightEval is PineValue.BlobValue rightBlob)
            {
                var length = leftBlob.Bytes.Length + rightBlob.Bytes.Length;

                if (length < ConcatDirectThreshold)
                {
                    return Create(BuiltinFunctionSpecialized.concat(leftBlob, rightBlob));
                }
            }

            if (rightEval is PineValue.ListValue rightList)
            {
                if (rightList.Items.Length is 0)
                {
                    return left;
                }

                return EmptyList;
            }
        }

        return
            new PineValueInProcess
            {
                _payload = new ImmutableConcatBuilder.Leaf(new PineValue[] { leftEval, rightEval }),
                _kind = (byte)PayloadKind.Concat,
            };
    }

    /// <summary>
    /// Fused application of the kernel functions <see cref="BuiltinFunction.skip(PineValue)"/> and
    /// <see cref="BuiltinFunction.head(PineValue)"/> on the value from <see cref="Evaluate"/>
    /// </summary>
    /// <param name="index">The zero-based index of the element to retrieve.</param>
    /// <returns>
    /// For list values: the element at the specified index, or <see cref="EmptyList"/> if index is out of bounds.
    /// For blob values: a single-byte blob containing the byte at the specified index, or <see cref="PineValueInProcess"/> wrapping <see cref="PineValue.EmptyBlob"/> if index is out of bounds.
    /// </returns>
    /// <remarks>
    /// This method is optimized to avoid fully evaluating the value when possible, especially for lists and slice builders.
    /// Returns a <see cref="PineValueInProcess"/> to defer evaluation until needed.
    /// </remarks>
    public PineValueInProcess GetElementAt(int index)
    {
        index =
            index < 0 ? 0 : index;

        switch ((PayloadKind)Volatile.Read(ref _kind))
        {
            case PayloadKind.List1:
                return index is 0 ? (PineValueInProcess)_payload! : EmptyList;

            case PayloadKind.List2:
                return
                    index is 0
                    ?
                    (PineValueInProcess)_payload!
                    :
                    index is 1
                    ?
                    ((List2Value)this).Item1
                    :
                    EmptyList;

            case PayloadKind.List:
                {
                    var list = (IReadOnlyList<PineValueInProcess>)_payload!;
                    return list.Count <= index ? EmptyList : list[index];
                }

            case PayloadKind.Slice:
                return Create(((ImmutableSliceBuilder)_payload!).GetElementAt(index));

            case PayloadKind.DeferredTemplate:
                if (((DeferredTemplateValue)_payload!).ListItems is { } deferredList)
                    return deferredList.Count <= index ? EmptyList : deferredList[index];

                break;
        }

        var evaluated = _evaluated ?? Evaluate();

        if (evaluated is PineValue.ListValue listValue)
        {
            if (listValue.Items.Length <= index)
            {
                return EmptyList;
            }

            return Create(listValue.Items.Span[index]);
        }

        if (evaluated is PineValue.BlobValue blobValue)
        {
            if (blobValue.Bytes.Length <= index)
            {
                return Create(PineValue.EmptyBlob);
            }

            return Create(PineValue.BlobSingleByte(blobValue.Bytes.Span[index]));
        }

        throw new InvalidOperationException(
            "Unsupported value type for GetElementAt: " + evaluated.GetType().FullName);
    }

    /// <summary>
    /// Predicts whether two <see cref="PineValueInProcess"/> instances would evaluate to equal <see cref="PineValue"/> instances.
    /// </summary>
    public static bool AreEqual(PineValueInProcess a, PineValueInProcess b)
    {
        if (ReferenceEquals(a, b))
        {
            return true;
        }

        var kindA = (PayloadKind)Volatile.Read(ref a._kind);
        var kindB = (PayloadKind)Volatile.Read(ref b._kind);

        if (kindA is PayloadKind.IntegerRelaxed or PayloadKind.IntegerStrict &&
            kindB is PayloadKind.IntegerRelaxed or PayloadKind.IntegerStrict)
        {
            var aInt = (BigInteger)a._payload!;
            var bInt = (BigInteger)b._payload!;

            if (aInt != bInt)
                return false;

            if (kindA is PayloadKind.IntegerStrict && kindB is PayloadKind.IntegerStrict)
                return true;
        }

        if (a._evaluated is { } evalA && b._evaluated is { } evalB)
        {
            return evalA.Equals(evalB);
        }

        if (a.IsBlob() != b.IsBlob())
        {
            return false;
        }

        if (kindA is PayloadKind.List1 && kindB is PayloadKind.List1)
            return AreEqual((PineValueInProcess)a._payload!, (PineValueInProcess)b._payload!);

        if (kindA is PayloadKind.List2 && kindB is PayloadKind.List2)
        {
            return
                AreEqual((PineValueInProcess)a._payload!, (PineValueInProcess)b._payload!) &&
                AreEqual(((List2Value)a).Item1, ((List2Value)b).Item1);
        }

        var listA = a.DirectListOrNull;
        var listB = b.DirectListOrNull;

        if (listA is not null && listB is not null)
        {
            return AreListItemsEqual(listA, listB);
        }

        var sliceA = a.SliceBuilderOrNull;
        var sliceB = b.SliceBuilderOrNull;

        if (sliceA is not null && sliceB is not null)
        {
            if (ReferenceEquals(sliceA, sliceB))
            {
                return true;
            }

            if (sliceA.FinalValue is { } finalA && sliceB.FinalValue is { } finalB)
            {
                return finalA.Equals(finalB);
            }

            return AreSlicesEqual(sliceA, sliceB);
        }

        if (sliceA is not null && b._evaluated is { } onlyEvaluatedB)
        {
            return AreSliceAndValueEqual(sliceA, onlyEvaluatedB);
        }

        if (sliceB is not null && a._evaluated is { } onlyEvaluatedA)
        {
            return AreSliceAndValueEqual(sliceB, onlyEvaluatedA);
        }

        if (a.ConcatBuilderOrNull is { } concatA && b.ConcatBuilderOrNull is { } concatB)
        {
            if (ReferenceEquals(concatA, concatB))
            {
                return true;
            }

            if (concatA is ImmutableConcatBuilder.Leaf leafA &&
                concatB is ImmutableConcatBuilder.Leaf leafB &&
                AreListItemsEqual(leafA.Values, leafB.Values))
            {
                return true;
            }
        }

        if (listA is not null)
        {
            if (b._evaluated is { } bEvaluated)
            {
                if (bEvaluated is PineValue.ListValue listValueB)
                {
                    return AreListItemsEqual(listA, listValueB);
                }
                else
                {
                    return false;
                }
            }
        }

        if (listB is not null)
        {
            if (a._evaluated is { } aEvaluated)
            {
                if (aEvaluated is PineValue.ListValue listValueA)
                {
                    return AreListItemsEqual(listB, listValueA);
                }
                else
                {
                    return false;
                }
            }
        }

        var aEval = a.Evaluate();
        var bEval = b.Evaluate();

        return aEval.Equals(bEval);
    }

    private static bool AreSlicesEqual(
        ImmutableSliceBuilder left,
        ImmutableSliceBuilder right)
    {
        var leftLength = left.GetLength();

        if (leftLength != right.GetLength())
        {
            return false;
        }

        if (leftLength is 0)
        {
            return true;
        }

        var leftValue = left.FinalValue ?? left.Original;
        var rightValue = right.FinalValue ?? right.Original;
        var leftOffset = left.FinalValue is null ? left.SkipCount : 0;
        var rightOffset = right.FinalValue is null ? right.SkipCount : 0;

        if (leftValue is PineValue.BlobValue leftBlob &&
            rightValue is PineValue.BlobValue rightBlob)
        {
            return
                leftBlob.Bytes.Span.Slice(leftOffset, leftLength)
                .SequenceEqual(rightBlob.Bytes.Span.Slice(rightOffset, leftLength));
        }

        if (leftValue is PineValue.ListValue leftList &&
            rightValue is PineValue.ListValue rightList)
        {
            return
                AreListItemsEqual(
                    leftList.Items.Slice(leftOffset, leftLength),
                    rightList.Items.Slice(rightOffset, leftLength));
        }

        return false;
    }

    private static bool AreSliceAndValueEqual(
        ImmutableSliceBuilder slice,
        PineValue value)
    {
        var sliceLength = slice.GetLength();
        var sliceValue = slice.FinalValue ?? slice.Original;
        var sliceOffset = slice.FinalValue is null ? slice.SkipCount : 0;

        if (sliceValue is PineValue.BlobValue sliceBlob &&
            value is PineValue.BlobValue valueBlob)
        {
            if (sliceLength != valueBlob.Bytes.Length)
            {
                return false;
            }

            if (sliceLength is 0)
            {
                return true;
            }

            return
                sliceBlob.Bytes.Span.Slice(sliceOffset, sliceLength).SequenceEqual(valueBlob.Bytes.Span);
        }

        if (sliceValue is PineValue.ListValue sliceList &&
            value is PineValue.ListValue valueList)
        {
            if (sliceLength != valueList.Items.Length)
            {
                return false;
            }

            if (sliceLength is 0)
            {
                return true;
            }

            return
                AreListItemsEqual(
                    sliceList.Items.Slice(sliceOffset, sliceLength),
                    valueList.Items);
        }

        return false;
    }

    /// <summary>
    /// Predicts whether a <see cref="PineValueInProcess"/> instance would evaluate to be equal to a given <see cref="PineValue"/>.
    /// </summary>
    public static bool AreEqual(PineValueInProcess inProcess, PineValue pineValue)
    {
        if (inProcess._evaluated is { } evaluated)
        {
            return evaluated.Equals(pineValue);
        }

        if (inProcess.IsBlob() != (pineValue is PineValue.BlobValue))
        {
            return false;
        }

        if (inProcess.DirectListOrNull is { } list)
        {
            if (pineValue is PineValue.ListValue listValue)
            {
                return AreListItemsEqual(list, listValue);
            }
            else
            {
                return false;
            }
        }

        if (inProcess.SliceBuilderOrNull is { } sliceBuilder)
        {
            return AreSliceAndValueEqual(sliceBuilder, pineValue);
        }

        var eval = inProcess.Evaluate();

        return eval.Equals(pineValue);
    }

    private static bool AreListItemsEqual(
        IReadOnlyList<PineValueInProcess> left,
        IReadOnlyList<PineValueInProcess> right)
    {
        if (ReferenceEquals(left, right))
        {
            return true;
        }

        if (left.Count != right.Count)
        {
            return false;
        }

        for (var i = 0; i < left.Count; i++)
        {
            if (!AreEqual(left[i], right[i]))
            {
                return false;
            }
        }

        return true;
    }

    private static bool AreListItemsEqual(ReadOnlyMemory<PineValue> left, ReadOnlyMemory<PineValue> right)
    {
        if (left.Length != right.Length)
        {
            return false;
        }

        for (var i = 0; i < left.Length; i++)
        {
            if (!left.Span[i].Equals(right.Span[i]))
            {
                return false;
            }
        }

        return true;
    }

    private static bool AreListItemsEqual(IReadOnlyList<PineValueInProcess> left, PineValue.ListValue right)
    {
        var rightSpan = right.Items.Span;

        if (left.Count != rightSpan.Length)
        {
            return false;
        }

        for (var i = 0; i < rightSpan.Length; i++)
        {
            if (!AreEqual(left[i], rightSpan[i]))
            {
                return false;
            }
        }

        return true;
    }

    /// <summary>
    /// Resolve a descendant value by following a sequence of indices, evaluating only as needed.
    /// </summary>
    /// <param name="root">The value serving as the traversal root.</param>
    /// <param name="path">The zero-based index path to traverse.</param>
    /// <returns>The materialized value at the given path or <c>null</c> if any step is missing.</returns>
    public static PineValue? ValueFromPathOrNull(
        PineValueInProcess root,
        ReadOnlySpan<int> path) =>
        ValueInProcessFromPathOrNull(root, path)?.Evaluate();

    /// <summary>
    /// Resolve a descendant value by following a sequence of indices while preserving deferred evaluation.
    /// </summary>
    /// <param name="root">The value serving as the traversal root.</param>
    /// <param name="path">The zero-based index path to traverse.</param>
    /// <returns>An in-process value at the given path, or <c>null</c> if any step is missing.</returns>
    public static PineValueInProcess? ValueInProcessFromPathOrNull(
        PineValueInProcess root,
        ReadOnlySpan<int> path)
    {
        var (inProcess, concrete) = ResolvePath(root, path);
        return concrete is null ? inProcess : Create(concrete);
    }

    /// <summary>Tests a path guard without wrapping an already materialized descendant.</summary>
    public static bool ValueAtPathEquals(
        PineValueInProcess root,
        ReadOnlySpan<int> path,
        PineValueInProcess expected)
    {
        var (inProcess, concrete) = ResolvePath(root, path);

        return
            concrete is not null
            ?
            AreEqual(expected, concrete)
            :
            inProcess is not null && AreEqual(inProcess, expected);
    }

    private static (PineValueInProcess? InProcess, PineValue? Concrete) ResolvePath(
        PineValueInProcess root,
        ReadOnlySpan<int> path)
    {
        var current = root;

        for (var i = 0; i < path.Length; i++)
        {
            if (current.DirectListOrNull is { } directItems)
            {
                var index = path[i] < 0 ? 0 : path[i];

                if (directItems.Count <= index)
                {
                    return default;
                }

                current = directItems[index];
                continue;
            }

            if (current._evaluated is { } currentMaterialized)
            {
                return (null, PineValueExtension.ValueFromPathOrNull(currentMaterialized, path[i..]));
            }

            if (!current.IsList())
            {
                return default;
            }

            current = current.GetElementAt(path[i]);
        }

        return (current, null);
    }

    /// <summary>
    /// Resolve a descendant value by following a sequence of indices and interpret it as a signed integer
    /// (relaxed decoding, as in <see cref="BuiltinFunction.SignedIntegerFromValueRelaxed(PineValue)"/>).
    /// </summary>
    /// <remarks>
    /// Reuses an integer representation already present on the in-process descendant and avoids
    /// materializing the containing lists or encoding the integer as a blob.
    /// </remarks>
    /// <param name="root">The value serving as the traversal root.</param>
    /// <param name="path">The zero-based index path to traverse.</param>
    /// <returns>The integer at the given path or <c>null</c> if any step is missing or the value is not an integer.</returns>
    public static BigInteger? IntegerFromPathOrNull(
        PineValueInProcess root,
        ReadOnlySpan<int> path)
    {
        var current = root;

        for (var i = 0; i < path.Length; i++)
        {
            if (current.DirectListOrNull is { } directItems)
            {
                var index = path[i] < 0 ? 0 : path[i];

                if (directItems.Count <= index)
                {
                    return null;
                }

                current = directItems[index];
                continue;
            }

            if (current._evaluated is { } currentMaterialized)
            {
                return
                    PineValueExtension.ValueFromPathOrNull(currentMaterialized, path[i..]) is { } concreteValue
                    ?
                    BuiltinFunction.SignedIntegerFromValueRelaxed(concreteValue)
                    :
                    null;
            }

            if (!current.IsList())
            {
                return null;
            }

            current = current.GetElementAt(path[i]);
        }

        if (current.IntegerOrNull is { } integer)
        {
            return integer;
        }

        if (!current.IsBlob())
        {
            return null;
        }

        return current.AsInteger();
    }

    /// <summary>
    /// Resolve a descendant value by following a sequence of indices, preserving deferred evaluation when possible.
    /// </summary>
    /// <param name="root">The value serving as the traversal root.</param>
    /// <param name="path">The zero-based index path to traverse.</param>
    /// <returns>A <see cref="PineValueInProcess"/> at the given path or <c>null</c> if any step is missing.</returns>
    public static PineValueInProcess? ValueFromPathOrNull(
        PineValueInProcess root,
        IReadOnlyList<int> path)
    {
        var current = root;

        for (var i = 0; i < path.Count; i++)
        {
            if (current.DirectListOrNull is { } directItems)
            {
                var index = path[i] < 0 ? 0 : path[i];

                if (directItems.Count <= index)
                {
                    return null;
                }

                current = directItems[index];
                continue;
            }

            if (current._evaluated is { } currentMaterialized)
            {
                var concreteValue =
                    PineValueExtension.ValueFromPathOrNull(
                        currentMaterialized,
                        path,
                        startOffset: i);

                if (concreteValue is null)
                {
                    return null;
                }

                return Create(concreteValue);
            }

            current = current.GetElementAt(path[i]);

            if (current is null)
            {
                return null;
            }
        }

        return current;
    }

    /// <summary>
    /// The infix equality operators are intentionally disabled to avoid accidental use of expensive comparisons.
    /// Use <see cref="AreEqual(PineValueInProcess, PineValueInProcess)"/> instead.
    /// </summary>
    public static bool operator ==(PineValueInProcess? left, PineValueInProcess? right) =>
        throw new InvalidOperationException("Use PineValueInProcess.AreEqual(...) instead of '=='.");

    /// <summary>
    /// The infix inequality operator is intentionally disabled to avoid accidental use of expensive comparisons.
    /// Use <see cref="AreEqual(PineValueInProcess, PineValueInProcess)"/> instead.
    /// </summary>
    public static bool operator !=(PineValueInProcess? left, PineValueInProcess? right) =>
        throw new InvalidOperationException("Use PineValueInProcess.AreEqual(...) instead of '!='.");

    /// <inheritdoc/>
    public override bool Equals(object? obj)
    {
        throw new InvalidOperationException(
            "Use the static Equal method instead of instance Equals");
    }

    /// <inheritdoc/>
    public override int GetHashCode()
    {
        return base.GetHashCode();
    }

    /// <summary>
    /// Checks whether a slice of this value, skipping a variable count and taking the length
    /// implied by a constant literal, equals that literal.
    /// </summary>
    /// <param name="skipCount">The number of elements for lists, or bytes for blobs, to skip.</param>
    /// <param name="literal">The constant value to compare with the slice.</param>
    /// <returns>
    /// <c>true</c> if the slice equals the literal; otherwise, <c>false</c>.
    /// </returns>
    /// <remarks>
    /// This method is optimized to avoid fully evaluating the value when possible.
    /// </remarks>
    public bool SliceSkipVarEqualConst(int skipCount, PineValue literal)
    {
        ArgumentOutOfRangeException.ThrowIfNegative(skipCount);
        return MatchesConstantWindow(skipCount, literal, whole: false);
    }
}

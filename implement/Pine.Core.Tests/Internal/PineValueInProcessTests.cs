using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Encodings;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Numerics;
using Xunit;

using ElmInterpreter = Pine.Core.Elm.Syntax.Interpreter.ElmSyntaxInterpreter;

namespace Pine.Core.Tests.Internal;

public class PineValueInProcessTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void List_cursor_projects_across_lazy_concat_segments_without_allocating(bool reverse)
    {
        var key = PineValue.Blob([7]);
        var pair = PineValue.List([key, PineValue.EmptyList]);
        var list = PineValueInProcess.Create(PineValue.List([.. Enumerable.Repeat(pair, 20)]));
        var source = PineValueInProcess.ConcatBinary(list, list);

        for (var warmup = 0; warmup < 32; ++warmup)
            Walk(source, reverse);

        var before = GC.GetAllocatedBytesForCurrentThread();
        var (count, indexTotal, found) = Walk(source, reverse);
        var bytes = GC.GetAllocatedBytesForCurrentThread() - before;

        count.Should().Be(40);
        indexTotal.Should().Be(780);
        found!.Evaluate().Should().Be(key);
        bytes.Should().Be(0);
        source.EvaluatedOrNull.Should().BeNull();

        static (int Count, int IndexTotal, PineValueInProcess? Last) Walk(PineValueInProcess source, bool reverse)
        {
            var cursor = new PineValueInProcess.ListCursor(source, reverse);
            var count = 0;
            var indexTotal = 0;
            PineValueInProcess? last = null;

            while (cursor.Next(0) is { } item)
            {
                ++count;
                indexTotal += cursor.CurrentIndex;
                last = item;
            }

            return (count, indexTotal, last);
        }
    }

    [Fact]
    public void List_cursor_index_requires_a_successful_advance_before_exhaustion()
    {
        var source = PineValueInProcess.CreateList1(PineValueInProcess.EmptyBlob);
        var cursor = new PineValueInProcess.ListCursor(source, reverse: true);
        Action read = () => _ = cursor.CurrentIndex;

        read.Should().Throw<InvalidOperationException>().WithMessage("*requires a current item*");
        cursor.Next().Should().BeSameAs(PineValueInProcess.EmptyBlob);
        cursor.CurrentIndex.Should().Be(0);
        cursor.Next().Should().BeNull();
        read.Should().Throw<InvalidOperationException>().WithMessage("*requires a current item*");
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void List_find_projected_equality_scans_lazy_segments_without_allocating_or_materializing(bool reverse)
    {
        var key = PineValue.Blob([4, 7]);
        var differentEncoding = PineValue.Blob([4, 0, 7]);
        var hit = PineValue.List([key, PineValue.EmptyList]);
        var miss = PineValue.List([differentEncoding, PineValue.EmptyBlob]);
        var left = PineValueInProcess.Create(PineValue.List([.. Enumerable.Repeat(miss, 19), hit]));
        var right = PineValueInProcess.Create(PineValue.List([.. Enumerable.Repeat(miss, 20)]));
        var concat = PineValueInProcess.ConcatBinary(left, right);
        var view = new PineValueInProcess.ListTraversalSource(concat);
        var environment = Expression.EnvironmentInstance;
        var item = Expression.BuiltinInst(nameof(BuiltinFunction.head), environment);
        var projected = Expression.BuiltinInst(nameof(BuiltinFunction.head), item);

        var capture =
            Expression.BuiltinInst(
                nameof(BuiltinFunction.head),
                Expression.BuiltinInst(
                    nameof(BuiltinFunction.skip),
                    Expression.ListInst([Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(1)), environment])));

        var predicate =
            Expression.BuiltinInst(nameof(BuiltinFunction.equal), Expression.ListInst([projected, capture]));

        var plan = new PineValueInProcess.ListFindPlan(new(predicate, 1, reverse, IncludeIndex: false), [0, 1]);
        PineValueInProcess[] slots = [concat, PineValueInProcess.Create(PineValue.Blob([9]))];
        var start = reverse ? view.Count - 1 : 0;
        var step = reverse ? -1 : 1;

        for (var index = 0; index < 32; ++index)
            plan.Find(view, start, step, view.Count, slots, out _);

        var before = GC.GetAllocatedBytesForCurrentThread();
        var result = plan.Find(view, start, step, view.Count, slots, out var tested);
        var allocated = GC.GetAllocatedBytesForCurrentThread() - before;

        result.Should().BeNull();
        tested.Should().Be(40);
        allocated.Should().Be(0);

        slots[1] = PineValueInProcess.Create(key);
        plan.Find(view, start, step, view.Count, slots, out tested)!.Evaluate().Should().Be(hit);
        tested.Should().Be(reverse ? 21 : 20);
        concat.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void Slice_scans_match_deferred_list_items_without_materializing_the_list()
    {
        var a = PineValue.Blob([1]);
        var b = PineValue.Blob([2]);
        var nested = PineValueInProcess.CreateList1(PineValueInProcess.Create(b));
        var source = PineValueInProcess.CreateList2(PineValueInProcess.Create(a), nested);
        var keys = PineValue.List([PineValue.List([PineValue.List([b])])]);
        var plan = new PineValueInProcess.SliceScanPlan(keys);

        plan.Scan(source, 0, 1, whileMatching: false, 10, out var advances).Should().Be(1);
        advances.Should().Be(1);
        source.EvaluatedOrNull.Should().BeNull();
        nested.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void List_set_index_preserves_deferred_items_and_does_not_evaluate_the_input()
    {
        var first = PineValueInProcess.CreateList1(PineValueInProcess.EmptyBlob);
        var other = PineValueInProcess.CreateList1(PineValueInProcess.EmptyList);
        var source = PineValueInProcess.CreateList2(first, PineValueInProcess.EmptyBlob);

        var updated = PineValueInProcess.ListSetIndex(source, BigInteger.One, other);

        source.EvaluatedOrNull.Should().BeNull();
        updated.EvaluatedOrNull.Should().BeNull();
        updated.ListItemsOrNull().Should().Equal([first, other], ReferenceEquals);
        PineValueInProcess.ListSetIndex(source, BigInteger.One << 60, other).Should().BeSameAs(source);
        PineValueInProcess.ListSetIndex(source, null, other).Should().BeSameAs(source);
    }

    [Theory]
    [InlineData(0)]
    [InlineData(24)]
    [InlineData(192)]
    public void List_distinct_preserves_lazy_children_and_first_occurrence_order(int paddingCount)
    {
        var integer = new BigInteger(100_000);
        var nestedValue = PineValue.List([IntegerEncoding.EncodeSignedInteger(integer)]);
        var firstChild = PineValueInProcess.CreateInteger(integer);
        var first = PineValueInProcess.CreateList1(firstChild);
        var duplicate = PineValueInProcess.Create(nestedValue);

        var padding =
            Enumerable.Range(0, paddingCount).Select(index => PineValueInProcess.CreateInteger(index)).ToArray();

        var otherEncoding = PineValueInProcess.Create(PineValue.List([PineValue.Blob([4, 0, 1, 134, 160])]));
        var source = PineValueInProcess.CreateList([first, .. padding, duplicate, otherEncoding, first]);

        var result = PineValueInProcess.ListDistinctEqual(source);

        source.EvaluatedOrNull.Should().BeNull();
        result.EvaluatedOrNull.Should().BeNull();
        first.EvaluatedOrNull.Should().BeNull();
        firstChild.EvaluatedOrNull.Should().BeNull();
        result.ListItemsOrNull().Should().Equal([first, .. padding, otherEncoding], ReferenceEquals);
    }

    [Theory]
    [InlineData(false, 8)]
    [InlineData(false, 24)]
    [InlineData(false, 192)]
    [InlineData(true, 8)]
    [InlineData(true, 24)]
    [InlineData(true, 192)]
    public void List_distinct_reuses_unique_input_without_allocating_after_warmup(bool deferred, int count)
    {
        var numbers = Enumerable.Range(100_000, count);

        var source =
            deferred
            ?
            PineValueInProcess.CreateList([.. numbers.Select(index => PineValueInProcess.CreateInteger(index))])
            :
            PineValueInProcess.Create(
                PineValue.List([.. numbers.Select(index => IntegerEncoding.EncodeSignedInteger(index))]));

        for (var index = 0; index < 32; ++index)
            PineValueInProcess.ListDistinctEqual(source);

        var before = GC.GetAllocatedBytesForCurrentThread();
        var result = PineValueInProcess.ListDistinctEqual(source);
        var allocated = GC.GetAllocatedBytesForCurrentThread() - before;

        result.Should().BeSameAs(source);
        allocated.Should().Be(0);

        if (deferred)
        {
            source.EvaluatedOrNull.Should().BeNull();
            source.ListItemsOrNull()!.Should().OnlyContain(item => item.EvaluatedOrNull == null);
        }
    }

    [Fact]
    public void Dynamic_membership_matches_a_concrete_probe_without_encoding_native_list_items()
    {
        var integer = new BigInteger(100_000);
        var item = PineValueInProcess.CreateInteger(integer);
        var probe = PineValueInProcess.Create(IntegerEncoding.EncodeSignedInteger(integer));

        probe.EqualAny(PineValueInProcess.CreateList1(item)).Should().BeTrue();
        item.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void Dynamic_membership_reads_sliced_and_concatenated_lists_without_materializing_them()
    {
        var left =
            PineValueInProcess.Create(
                PineValue.List(
                    [
                    .. Enumerable.Range(0, 20).Select(index => IntegerEncoding.EncodeSignedInteger(index))
                    ]));

        var right =
            PineValueInProcess.Create(
                PineValue.List(
                    [
                    .. Enumerable.Range(20, 20).Select(index => IntegerEncoding.EncodeSignedInteger(index))
                    ]));

        var concat = PineValueInProcess.ConcatBinary(left, right);
        var slice = PineValueInProcess.Slice(2, 10, left);
        var first = PineValueInProcess.CreateInteger(0);
        var last = PineValueInProcess.CreateInteger(39);

        last.EqualAny(concat).Should().BeTrue();
        first.EqualAny(slice).Should().BeFalse();
        PineValueInProcess.CreateInteger(11).EqualAny(slice).Should().BeTrue();
        slice.EvaluatedOrNull.Should().BeNull();
        concat.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void Slice_membership_clamps_negative_products_and_rejects_large_positive_products()
    {
        var source = PineValueInProcess.Create(PineValue.Blob([1, 2, 3]));
        var keys = PineValue.List([PineValue.Blob([1, 2])]);
        var huge = BigInteger.One << 256;

        source.SliceSkipVarEqualAnyConst(-huge, huge, keys).Should().BeTrue();
        source.SliceSkipVarEqualAnyConst(huge, BigInteger.Zero, keys).Should().BeTrue();
        source.SliceSkipVarEqualAnyConst(-huge, -huge, keys).Should().BeFalse();
        source.SliceSkipVarEqualAnyConst(-2, -1, keys).Should().BeFalse();
    }

    [Fact]
    public void Constant_membership_does_not_materialize_deferred_lists_slices_or_concat_values()
    {
        var listKey = PineValue.List([PineValue.Blob([7]), PineValue.Blob([8])]);

        var deferred =
            CreateDeferredTemplateFixture(
                listKey,
                [],
                _ => throw new InvalidOperationException("Membership materialized the template."));

        deferred.EqualAnyConst(PineValue.List([PineValue.EmptyList, listKey])).Should().BeTrue();

        deferred.SliceSkipVarEqualAnyConst(1, 1, PineValue.List([PineValue.List([PineValue.Blob([8])])]))
            .Should().BeTrue();

        deferred.EvaluatedOrNull.Should().BeNull();

        var bytes = Enumerable.Range(0, 60).Select(index => (byte)index).ToArray();
        var blob = PineValueInProcess.Create(PineValue.Blob(bytes));
        var slice = PineValueInProcess.Slice(4, 20, blob);

        slice.EqualAnyConst(PineValue.List([PineValue.Blob(bytes.AsMemory(4, 20))])).Should().BeTrue();
        slice.SliceSkipVarEqualAnyConst(2, 2, PineValue.List([PineValue.Blob([8, 9])])).Should().BeTrue();
        slice.SliceSkipVarEqualAnyConst(19, 1, PineValue.List([PineValue.Blob([23, 24])])).Should().BeFalse();
        slice.EvaluatedOrNull.Should().BeNull();

        var concat = PineValueInProcess.ConcatManyRight([blob, blob]);
        concat.EqualAnyConst(PineValue.List([PineValue.Blob([.. bytes, .. bytes])])).Should().BeTrue();
        concat.SliceSkipVarEqualAnyConst(59, 1, PineValue.List([PineValue.Blob([59, 0, 1])])).Should().BeTrue();
        concat.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void Constant_membership_compares_native_integer_bytes_without_encoding_a_blob()
    {
        var integer = -(BigInteger.One << 256) - 13;
        var native = PineValueInProcess.CreateInteger(integer);
        var encoded = IntegerEncoding.EncodeSignedInteger(integer);

        native.EqualAnyConst(PineValue.List([IntegerEncoding.EncodeSignedInteger(-13), encoded])).Should().BeTrue();
        native.SliceSkipVarEqualAnyConst(1, 1, PineValue.List([PineValue.Blob([1, 0])])).Should().BeTrue();
        native.EvaluatedOrNull.Should().BeNull();

        var positive = PineValueInProcess.CreateInteger(100_000);
        positive.EqualAnyConst(PineValue.List([PineValue.Blob([4, 0, 1, 134, 160])])).Should().BeFalse();
        positive.EvaluatedOrNull.Should().BeNull();
    }

    private static PineValueInProcess CreateDeferredTemplateFixture(
        PineValue.ListValue expected,
        IReadOnlyList<PineValueInProcess> environments,
        Func<IReadOnlyList<PineValueInProcess>, PineValue> materialize,
        Action? reportMaterialization = null)
    {
        var collected = CollectedTemplateEnvironments.Empty;

        foreach (var environment in environments)
            collected = collected.Append(environment);

        if (collected.Count is 0)
            collected = collected.Append(PineValueInProcess.EmptyList);

        var recipe =
            new TemplateValueRecipe.List(
                [
                    .. expected.Items
                    .ToArray().Select(item => (TemplateValueRecipe)new TemplateValueRecipe.Constant(item))
                ]);

        var plan =
            new ExpressionTemplatePlan.Fixed(
                PineValue.EmptyList,
                PineValue.EmptyList,
                Expression.EnvironmentInstance,
                collected.Count + 1,
                [.. Enumerable.Repeat<TemplateValueRecipe>(recipe, collected.Count)],
                TemplateValueRecipe.EmptyList);

        return PineValueInProcess.CreateDeferredTemplateValue(plan, collected, materialize, reportMaterialization);
    }

    [Fact]
    public void Create_initializes_with_evaluated_value()
    {
        var value = PineValue.List([PineValue.Blob([1, 2, 3])]);
        var inProcess = PineValueInProcess.Create(value);

        var result = inProcess.Evaluate();

        result.Should().Be(value);
    }

    [Fact]
    public void Create_reuses_empty_blob()
    {
        var result = PineValueInProcess.Create(PineValue.EmptyBlob);

        result.Should().BeSameAs(PineValueInProcess.EmptyBlob);
    }

    [Fact]
    public void Create_reuses_interned_integers()
    {
        for (var integer = -5_000; integer < 10_000; ++integer)
        {
            var value = IntegerEncoding.EncodeSignedInteger(integer);
            var result = PineValueInProcess.Create(value);

            result.Should().BeSameAs(PineValueInProcess.CreateInteger(integer));
            result.Evaluate().Should().Be(value);
        }
    }

    [Fact]
    public void Create_reuses_all_interned_blobs()
    {
        foreach (var blob in PineValue.ReusedBlobInstances)
        {
            var result = PineValueInProcess.Create(blob);
            var equalBlob = new PineValue.BlobValue(blob.Bytes.ToArray());

            PineValueInProcess.Create(blob).Should().BeSameAs(result);
            PineValueInProcess.Create(equalBlob).Should().BeSameAs(result);
            result.Evaluate().Should().Be(blob);
        }
    }

    [Fact]
    public void Create_reuses_single_byte_instances_used_by_slicing()
    {
        for (var i = 0; i < 256; ++i)
        {
            var source = PineValueInProcess.Create(PineValue.Blob([(byte)i, 17]));
            var sliced = PineValueInProcess.Take(1, source);

            PineValueInProcess.Create(PineValue.BlobSingleByte((byte)i))
                .Should().BeSameAs(sliced);
        }
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Create_reuses_kernel_booleans(bool boolean)
    {
        var expected = PineValueInProcess.CreateBool(boolean);

        PineValueInProcess.Create(expected.Evaluate()).Should().BeSameAs(expected);
    }

    [Theory]
    [InlineData(new byte[] { 2, 0 })]
    [InlineData(new byte[] { 4, 0, 0 })]
    [InlineData(new byte[] { 4, 0, 42 })]
    [InlineData(new byte[] { 2, 0, 42 })]
    public void Create_preserves_noncanonical_integer_blobs(byte[] bytes)
    {
        var value = PineValue.Blob(bytes);
        var result = PineValueInProcess.Create(value);
        var integer = BuiltinFunction.SignedIntegerFromValueRelaxed(value)!.Value;

        result.Should().NotBeSameAs(PineValueInProcess.CreateInteger(integer));
        result.Evaluate().Should().Be(value);
        result.GetLength().Should().Be(bytes.Length);
    }

    [Fact]
    public void Create_preserves_uninterned_values()
    {
        PineValue[] values =
            [
            PineValue.Blob([17, 31, 47, 63, 79]),
            IntegerEncoding.EncodeSignedInteger(BigInteger.One << 100),
            IntegerEncoding.EncodeSignedInteger(-(BigInteger.One << 100)),
            PineValue.List([PineValue.Blob([1, 2, 3])]),
            ];

        foreach (var value in values)
        {
            var result = PineValueInProcess.Create(value);

            result.EvaluatedOrNull.Should().BeSameAs(value);
            result.Should().NotBeSameAs(PineValueInProcess.Create(value));
        }
    }

    [Fact]
    public void CreateFullyRepresented_retains_only_top_level_list_representation()
    {
        var integer = IntegerEncoding.EncodeSignedInteger(42);
        var nestedList = PineValue.List([PineValue.Blob([1, 2, 3])]);
        var value = PineValue.List([integer, nestedList]);

        var inProcess = PineValueInProcess.CreateFullyRepresented(value);

        inProcess.EvaluatedOrNull.Should().BeSameAs(value);
        inProcess.LengthOrNull.Should().Be(2);

        var items = inProcess.ListItemsOrNull();

        items.Should().NotBeNull();
        items![0].EvaluatedOrNull.Should().BeSameAs(integer);
        items[0].IntegerOrNull.Should().Be(new BigInteger(42));
        items[0].LengthOrNull.Should().Be(2);
        items[1].EvaluatedOrNull.Should().BeSameAs(nestedList);
        items[1].ListItemsOrNull().Should().BeNull();
        items[1].LengthOrNull.Should().Be(1);
    }

    [Fact]
    public void ValueInProcessFromPathOrNull_prefers_direct_list_representation()
    {
        var descendant = PineValueInProcess.CreateInteger(20_001);
        var nested = PineValueInProcess.CreateList([descendant]);
        var root = PineValueInProcess.CreateList([nested]);

        var resolved =
            PineValueInProcess.ValueInProcessFromPathOrNull(root, [0, 0]);

        resolved.Should().BeSameAs(descendant);
        root.EvaluatedOrNull.Should().BeNull();
        nested.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void IntegerFromPathOrNull_reuses_integer_representation_without_evaluation()
    {
        var integer = BigInteger.One << 100;
        var descendant = PineValueInProcess.CreateInteger(integer);
        var nested = PineValueInProcess.CreateList([descendant]);
        var root = PineValueInProcess.CreateList([PineValueInProcess.EmptyList, nested]);

        PineValueInProcess.IntegerFromPathOrNull(root, [1, 0]).Should().Be(integer);

        root.EvaluatedOrNull.Should().BeNull();
        nested.EvaluatedOrNull.Should().BeNull();
        descendant.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void IntegerFromPathOrNull_matches_relaxed_parsing_of_evaluated_values()
    {
        var evaluatedRoot =
            PineValueInProcess.Create(
                PineValue.List(
                    [
                    IntegerEncoding.EncodeSignedInteger(-17),
                    PineValue.Blob([4, 0, 3]),
                    PineValue.Blob([1]),
                    PineValue.EmptyList,
                    ]));

        PineValueInProcess.IntegerFromPathOrNull(evaluatedRoot, [0]).Should().Be(new BigInteger(-17));
        PineValueInProcess.IntegerFromPathOrNull(evaluatedRoot, [1]).Should().Be(new BigInteger(3));
        PineValueInProcess.IntegerFromPathOrNull(evaluatedRoot, [2]).Should().BeNull();
        PineValueInProcess.IntegerFromPathOrNull(evaluatedRoot, [3]).Should().BeNull();
        PineValueInProcess.IntegerFromPathOrNull(evaluatedRoot, [4]).Should().BeNull();
        PineValueInProcess.IntegerFromPathOrNull(evaluatedRoot, [0, 0]).Should().BeNull();

        var directRoot =
            PineValueInProcess.CreateList(
                [
                PineValueInProcess.CreateList([PineValueInProcess.CreateInteger(1)]),
                PineValueInProcess.Create(PineValue.Blob([2, 9])),
                ]);

        PineValueInProcess.IntegerFromPathOrNull(directRoot, [0]).Should().BeNull();
        PineValueInProcess.IntegerFromPathOrNull(directRoot, [1]).Should().Be(new BigInteger(-9));
        PineValueInProcess.IntegerFromPathOrNull(directRoot, [2]).Should().BeNull();
        directRoot.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void CreateList_initializes_without_immediate_evaluation()
    {
        var items =
            new List<PineValueInProcess>
            {
                PineValueInProcess.Create(PineValue.Blob([1])),
                PineValueInProcess.Create(PineValue.Blob([2])),
                PineValueInProcess.Create(PineValue.Blob([3]))
            };

        var inProcess = PineValueInProcess.CreateList(items);

        var result = inProcess.Evaluate();

        var expected = PineValue.List([PineValue.Blob([1]), PineValue.Blob([2]), PineValue.Blob([3])]);

        result.Should().Be(expected);
    }

    [Fact]
    public void CreateList_with_empty_list()
    {
        var items = new List<PineValueInProcess>();
        var inProcess = PineValueInProcess.CreateList(items);

        var result = inProcess.Evaluate();

        result.Should().Be(PineValue.EmptyList);
    }

    [Fact]
    public void Evaluate_caches_result()
    {
        var items = new List<PineValueInProcess> { PineValueInProcess.Create(PineValue.Blob([1])) };
        var inProcess = PineValueInProcess.CreateList(items);

        var result1 = inProcess.Evaluate();
        var result2 = inProcess.Evaluate();

        // Same reference indicates caching
        ReferenceEquals(result1, result2).Should().BeTrue();
    }

    [Fact]
    public void Deferred_template_value_materializes_canonical_value_once()
    {
        var expected =
            PineValue.List(
                [
                PineValue.Blob([1]),
                PineValue.List([PineValue.Blob([2]), PineValue.Blob([3])])
                ]);

        var materializationCount = 0;

        var deferredTemplateValue =
            CreateDeferredTemplateFixture(
                expected: expected,
                environments:
                [
                PineValueInProcess.Create(PineValue.Blob([2])),
                PineValueInProcess.Create(PineValue.Blob([3]))
                ],
                materialize:
                environments =>
                {
                    environments.Select(environment => environment.Evaluate()).Should().Equal(
                        PineValue.Blob([2]),
                        PineValue.Blob([3]));

                    return expected;
                },
                reportMaterialization: () => materializationCount++);

        deferredTemplateValue.EvaluatedOrNull.Should().BeNull();
        deferredTemplateValue.DeferredTemplateValueOrNull.Should().NotBeNull();

        deferredTemplateValue.Evaluate().Should().BeSameAs(expected);
        deferredTemplateValue.Evaluate().Should().BeSameAs(expected);

        materializationCount.Should().Be(1);
        deferredTemplateValue.DeferredTemplateValueOrNull.Should().NotBeNull();
    }

    [Fact]
    public void Deferred_template_value_structural_operations_match_canonical_value()
    {
        var expected =
            PineValue.List(
                [
                PineValue.Blob([1]),
                PineValue.List([PineValue.Blob([2]), PineValue.Blob([3])])
                ]);

        PineValueInProcess CreateDeferred() =>
            CreateDeferredTemplateFixture(
                expected: expected,
                environments: [],
                materialize: _ => expected);

        CreateDeferred().IsList().Should().BeTrue();
        CreateDeferred().IsBlob().Should().BeFalse();
        CreateDeferred().GetLength().Should().Be(2);
        CreateDeferred().GetElementAt(0).Evaluate().Should().Be(PineValue.Blob([1]));

        PineValueInProcess.ValueFromPathOrNull(
            CreateDeferred(),
            (IReadOnlyList<int>)[1, 1])!
            .Evaluate()
            .Should().Be(PineValue.Blob([3]));

        PineValueInProcess.AreEqual(
            CreateDeferred(),
            PineValueInProcess.Create(expected))
            .Should().BeTrue();

        PineValueInProcess.AreEqual(CreateDeferred(), expected).Should().BeTrue();
    }

    [Fact]
    public void Lazy_template_recipe_preserves_shared_list_subrecipes()
    {
        var shared =
            TemplateValueRecipe.BuildList(
                [TemplateValueRecipe.EnvironmentSlot(0), TemplateValueRecipe.EnvironmentSlot(1)]);

        var recipe = TemplateValueRecipe.BuildList([shared, shared]);

        var value =
            PineValueInProcess.CreateFromTemplateRecipe(
                recipe,
                [PineValueInProcess.CreateInteger(11), PineValueInProcess.CreateInteger(13)]);

        value.EvaluatedOrNull.Should().BeNull();
        value.GetElementAt(0).Should().BeSameAs(value.GetElementAt(1));
        value.GetElementAt(0).EvaluatedOrNull.Should().BeNull();
        var concrete = (PineValue.ListValue)value.Evaluate();
        concrete.Items.Span[0].Should().BeSameAs(concrete.Items.Span[1]);

        concrete.Should().Be(
            recipe.Instantiate(
                [PineValueInProcess.CreateInteger(11), PineValueInProcess.CreateInteger(13)]).Evaluate());
    }

    [Fact]
    public void Deferred_template_allocation_and_metadata_do_not_traverse_the_recipe_DAG()
    {
        var environment = PineValueInProcess.CreateList([PineValueInProcess.CreateInteger(29)]);
        var environments = CollectedTemplateEnvironments.Empty.Append(environment);
        var observations = new List<ObservedTemplateListItems<TemplateValueRecipe>>();
        TemplateValueRecipe recipe = TemplateValueRecipe.EnvironmentSlot(0);

        for (var depth = 0; depth < 32; ++depth)
        {
            var items = new ObservedTemplateListItems<TemplateValueRecipe>([recipe, recipe]);
            observations.Add(items);
            recipe = new TemplateValueRecipe.List(items);
        }

        var plan =
            new ExpressionTemplatePlan.Fixed(
                PineValue.EmptyList,
                PineValue.EmptyList,
                Expression.EnvironmentInstance,
                EnvironmentCount: 2,
                [recipe],
                TemplateValueRecipe.EmptyList);

        var value =
            PineValueInProcess.CreateDeferredTemplateValue(
                plan,
                environments,
                collected => recipe.Instantiate(collected).Evaluate());

        observations.Should().OnlyContain(items => items.ObservationCount == 0);
        value.IsList().Should().BeTrue();
        value.IsBlob().Should().BeFalse();
        value.GetLength().Should().Be(2);
        value.ListItemsOrNull()!.Count.Should().Be(2);
        value.EvaluatedOrNull.Should().BeNull();
        observations.Should().OnlyContain(items => items.ObservationCount == 0);

        var first = value.GetElementAt(0);
        observations.Should().OnlyContain(items => items.ObservationCount == 2);
        value.GetElementAt(1).Should().BeSameAs(first);
        first.GetLength().Should().Be(2);
        first.EvaluatedOrNull.Should().BeNull();
        observations.Should().OnlyContain(items => items.ObservationCount == 2);
        environment.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void Lazy_template_recipe_binding_does_not_observe_projected_paths_or_expand_shared_lists()
    {
        var selected = PineValueInProcess.CreateInteger(29);
        var environmentItems = new ObservedTemplateListItems<PineValueInProcess>([selected]);
        var environment = PineValueInProcess.CreateList(environmentItems);

        TemplateValueRecipe recipe =
            TemplateValueRecipe.BuildList(
                [TemplateValueRecipe.EnvironmentSlot(0).Project([0])]);

        for (var depth = 0; depth < 18; ++depth)
            recipe = TemplateValueRecipe.BuildList([recipe, recipe]);

        var value = PineValueInProcess.CreateFromTemplateRecipe(recipe, [environment]);
        environmentItems.ObservationCount.Should().Be(0);
        value.IsList().Should().BeTrue();
        value.GetLength().Should().Be(2);
        environmentItems.ObservationCount.Should().Be(0);

        var current = value;

        for (var depth = 0; depth < 18; ++depth)
        {
            current.GetElementAt(0).Should().BeSameAs(current.GetElementAt(1));
            current = current.GetElementAt(0);
        }

        current.GetLength().Should().Be(1);
        environmentItems.ObservationCount.Should().Be(0);
        current.GetElementAt(0).Should().BeSameAs(selected);
        environmentItems.ObservationCount.Should().Be(1);

        var concrete = value.Evaluate();

        for (var depth = 0; depth < 18; ++depth)
        {
            var list = (PineValue.ListValue)concrete;
            list.Items.Span[0].Should().BeSameAs(list.Items.Span[1]);
            concrete = list.Items.Span[0];
        }

        concrete.Should().Be(PineValue.List([IntegerEncoding.EncodeSignedInteger(29)]));
        environmentItems.ObservationCount.Should().Be(1);
        environment.EvaluatedOrNull.Should().BeNull();
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Native_lazy_template_environment_retains_only_referenced_roots(bool materialize)
    {
        var (value, unused, required) = CreatePrunedTemplateView(nestedSubview: false, observeSibling: false);

        if (materialize)
            value.Evaluate();

        CollectTemplateViewGarbage();
        unused.Should().OnlyContain(reference => !reference.IsAlive);
        required.IsAlive.Should().BeTrue();

        value.Evaluate().Should().Be(
            PineValue.List(
                [
                PineValue.List(
                    [PineValue.List([IntegerEncoding.EncodeSignedInteger(73)])])
                ]));

        GC.KeepAlive(value);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void Escaped_nested_template_view_does_not_retain_parent_roots_or_sibling_caches(
        bool deferredParent,
        bool observeSibling)
    {
        var (value, unused, required) =
            CreatePrunedTemplateView(nestedSubview: true, observeSibling, deferredParent);

        CollectTemplateViewGarbage();
        unused.Should().OnlyContain(reference => !reference.IsAlive);
        required.IsAlive.Should().BeTrue();
        value.GetElementAt(0).Should().BeSameAs(value.GetElementAt(1));
        var concrete = (PineValue.ListValue)value.Evaluate();
        concrete.Items.Span[0].Should().BeSameAs(concrete.Items.Span[1]);
        GC.KeepAlive(value);
    }

    [Fact]
    public void Observed_template_projection_releases_its_original_environment_root()
    {
        var (value, unused) = CreateObservedTemplateProjection();

        CollectTemplateViewGarbage();
        unused.Should().OnlyContain(reference => !reference.IsAlive);

        value.Evaluate().Should().Be(
            PineValue.List(
                [
                PineValue.List(
                    [IntegerEncoding.EncodeSignedInteger(79)])
                ]));

        GC.KeepAlive(value);
    }

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
    private static (PineValueInProcess value, WeakReference[] unused, WeakReference required)
        CreatePrunedTemplateView(bool nestedSubview, bool observeSibling, bool deferredParent = false)
    {
        var first = PineValueInProcess.CreateList([PineValueInProcess.CreateInteger(71)]);
        var required = PineValueInProcess.CreateList([PineValueInProcess.CreateInteger(73)]);
        var last = PineValueInProcess.CreateList([PineValueInProcess.CreateInteger(77)]);
        var environments = CollectedTemplateEnvironments.Empty.Append(first).Append(required).Append(last);
        var shared = TemplateValueRecipe.BuildList([TemplateValueRecipe.EnvironmentSlot(1)]);
        var unused = new List<WeakReference> { new(first), new(last), new(environments) };

        if (!nestedSubview)
        {
            return
                (PineValueInProcess.CreateFromTemplateRecipe(
                    TemplateValueRecipe.BuildList([shared]),
                    environments),
                [.. unused],
                new(required));
        }

        var recipe =
            TemplateValueRecipe.BuildList(
                [
                TemplateValueRecipe.BuildList([shared, shared]),
                TemplateValueRecipe.BuildList(
                    [shared, TemplateValueRecipe.EnvironmentSlot(0), TemplateValueRecipe.EnvironmentSlot(2)])
                ]);

        PineValueInProcess parent;

        if (deferredParent)
        {
            var plan =
                new ExpressionTemplatePlan.Fixed(
                    PineValue.EmptyList,
                    PineValue.EmptyList,
                    Expression.EnvironmentInstance,
                    environments.Count + 1,
                    [recipe, recipe, recipe],
                    TemplateValueRecipe.EmptyList);

            parent =
                PineValueInProcess.CreateDeferredTemplateValue(
                    plan,
                    environments,
                    collected => recipe.Instantiate(collected).Evaluate());

            unused.Add(new(plan));
        }
        else
        {
            parent = PineValueInProcess.CreateFromTemplateRecipe(recipe, environments);
        }

        unused.Add(new(parent));

        if (observeSibling)
        {
            var sibling = parent.GetElementAt(1);
            sibling.Evaluate();
            unused.Add(new(sibling));
        }

        return (parent.GetElementAt(0), [.. unused], new(required));
    }

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
    private static (PineValueInProcess value, WeakReference[] unused) CreateObservedTemplateProjection()
    {
        var selected = PineValueInProcess.CreateList([PineValueInProcess.CreateInteger(79)]);
        var sibling = PineValueInProcess.CreateList([PineValueInProcess.CreateInteger(83)]);
        var environment = PineValueInProcess.CreateList([selected, sibling]);
        var history = CollectedTemplateEnvironments.Empty.Append(environment);

        var value =
            PineValueInProcess.CreateFromTemplateRecipe(
                TemplateValueRecipe.BuildList([TemplateValueRecipe.EnvironmentSlot(0).Project([0])]),
                history);

        value.GetElementAt(0).Should().BeSameAs(selected);

        return (value, [new(environment), new(sibling), new(history)]);
    }

    private static void CollectTemplateViewGarbage()
    {
        GC.Collect();
        GC.WaitForPendingFinalizers();
        GC.Collect();
    }

    private sealed class ObservedTemplateListItems<T>(
        IReadOnlyList<T> items) : IReadOnlyList<T>
    {
        public int ObservationCount { get; private set; }

        public int Count => items.Count;

        public T this[int index]
        {
            get
            {
                ++ObservationCount;
                return items[index];
            }
        }

        public IEnumerator<T> GetEnumerator()
        {
            for (var index = 0; index < Count; ++index)
                yield return this[index];
        }

        System.Collections.IEnumerator System.Collections.IEnumerable.GetEnumerator() => GetEnumerator();
    }

    [Fact]
    public void AsInteger_parses_integer_from_blob()
    {
        var integerValue = IntegerEncoding.EncodeSignedInteger(42);
        var inProcess = PineValueInProcess.Create(integerValue);

        var result = inProcess.AsInteger();

        result.Should().Be(new BigInteger(42));
    }

    [Fact]
    public void AsInteger_returns_null_for_non_integer_values()
    {
        var listValue = PineValue.List([PineValue.Blob([1])]);
        var inProcess = PineValueInProcess.Create(listValue);

        var result = inProcess.AsInteger();

        result.Should().BeNull();
    }

    [Fact]
    public void AsInteger_caches_parsed_value()
    {
        var integerValue = IntegerEncoding.EncodeSignedInteger(100);
        var inProcess = PineValueInProcess.Create(integerValue);

        var result1 = inProcess.AsInteger();
        var result2 = inProcess.AsInteger();

        result1.Should().Be(result2);
    }

    [Fact]
    public void IsList_returns_true_for_list_value()
    {
        var listValue = PineValue.List([PineValue.Blob([1])]);
        var inProcess = PineValueInProcess.Create(listValue);

        VerifyConsistencyOfDerivedProperties(inProcess);
    }

    [Fact]
    public void IsList_returns_false_for_blob_value()
    {
        var blobValue = PineValue.Blob([1, 2, 3]);
        var inProcess = PineValueInProcess.Create(blobValue);

        VerifyConsistencyOfDerivedProperties(inProcess);
    }

    [Fact]
    public void IsList_returns_true_for_CreateList()
    {
        var items = new List<PineValueInProcess> { PineValueInProcess.Create(PineValue.Blob([1])) };
        var inProcess = PineValueInProcess.CreateList(items);

        VerifyConsistencyOfDerivedProperties(inProcess);
    }

    [Fact]
    public void IsBlob_returns_true_for_blob_value()
    {
        var blobValue = PineValue.Blob([1, 2, 3]);
        var inProcess = PineValueInProcess.Create(blobValue);

        VerifyConsistencyOfDerivedProperties(inProcess);
    }

    [Fact]
    public void IsBlob_returns_false_for_list_value()
    {
        var listValue = PineValue.List([PineValue.Blob([1])]);
        var inProcess = PineValueInProcess.Create(listValue);

        VerifyConsistencyOfDerivedProperties(inProcess);
    }

    [Fact]
    public void IsBlob_returns_false_for_CreateList()
    {
        var items = new List<PineValueInProcess> { PineValueInProcess.Create(PineValue.Blob([1])) };
        var inProcess = PineValueInProcess.CreateList(items);

        VerifyConsistencyOfDerivedProperties(inProcess);
    }

    [Fact]
    public void IsList_and_IsBlob_are_mutually_exclusive()
    {
        var listValue = PineValue.List([PineValue.Blob([1])]);
        var blobValue = PineValue.Blob([1, 2, 3]);

        var listInProcess = PineValueInProcess.Create(listValue);
        var blobInProcess = PineValueInProcess.Create(blobValue);

        VerifyConsistencyOfDerivedProperties(listInProcess);
        VerifyConsistencyOfDerivedProperties(blobInProcess);
    }

    [Fact]
    public void GetLength_returns_correct_length_for_list()
    {
        var items =
            new List<PineValueInProcess>
            {
                PineValueInProcess.Create(PineValue.Blob([1])),
                PineValueInProcess.Create(PineValue.Blob([2])),
                PineValueInProcess.Create(PineValue.Blob([3]))
            };

        var inProcess = PineValueInProcess.CreateList(items);

        var length = inProcess.GetLength();

        length.Should().Be(3);
        VerifyConsistencyOfDerivedProperties(inProcess);
    }

    [Fact]
    public void GetLength_returns_correct_length_for_blob()
    {
        var blobValue = PineValue.Blob([1, 2, 3, 4, 5]);
        var inProcess = PineValueInProcess.Create(blobValue);

        inProcess.LengthOrNull.Should().BeNull();

        var length = inProcess.GetLength();

        length.Should().Be(5);
        inProcess.LengthOrNull.Should().Be(5);
        VerifyConsistencyOfDerivedProperties(inProcess);
    }

    [Fact]
    public void GetLength_returns_zero_for_empty_list()
    {
        var inProcess = PineValueInProcess.CreateList([]);

        var length = inProcess.GetLength();

        length.Should().Be(0);
    }

    [Fact]
    public void GetLength_returns_zero_for_empty_blob()
    {
        var inProcess = PineValueInProcess.Create(PineValue.EmptyBlob);

        var length = inProcess.GetLength();

        length.Should().Be(0);
    }

    [Fact]
    public void Typed_evaluation_preserves_value_kind_and_cached_identity_across_representations()
    {
        var blob = PineValue.Blob([17, 31, 47, 63, 79, 95, 111, 127, 143, 159]);
        var list = PineValue.List([blob, PineValue.EmptyList]);

        Func<PineValueInProcess>[] factories =
            [
                () => PineValueInProcess.Create(blob),
                () => PineValueInProcess.Create(list),
                () => PineValueInProcess.CreateList([PineValueInProcess.Create(blob), PineValueInProcess.EmptyList]),
                () => PineValueInProcess.CreateInteger(BigInteger.One << 80),
                () => PineValueInProcess.Create(PineValue.Blob([4, 0, 1])),
                () => PineValueInProcess.Slice(1, 8, PineValueInProcess.Create(blob)),
                () => PineValueInProcess.Slice(0, 1, PineValueInProcess.Create(list)),
                () => PineValueInProcess.ConcatBinary(PineValueInProcess.Create(blob), PineValueInProcess.Create(blob)),
                () => CreateDeferredTemplateFixture(list, [], _ => list),
                () => PineValueInProcess.EmptyBlob,
                () => PineValueInProcess.EmptyList
            ];

        foreach (var create in factories)
        {
            var value = create();
            var expected = create().Evaluate();

            if (expected is PineValue.BlobValue)
            {
                var previous = value.EvaluatedOrNull;
                value.EvaluateIfList().Should().BeNull();
                value.EvaluatedOrNull.Should().BeSameAs(previous);
                value.EvaluateIfBlob().Should().Be(expected);
                value.EvaluateIfBlob().Should().BeSameAs(value.Evaluate());
            }
            else
            {
                value.EvaluateIfBlob().Should().BeNull();
                value.EvaluateIfList().Should().Be(expected);
                value.EvaluateIfList().Should().BeSameAs(value.Evaluate());
            }
        }

        var child = PineValueInProcess.CreateInteger(BigInteger.One << 100);
        var lazyList = PineValueInProcess.CreateList([child]);
        lazyList.EvaluateIfBlob().Should().BeNull();
        lazyList.EvaluatedOrNull.Should().BeNull();
        child.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void LengthEqual_preserves_encodings_and_does_not_materialize_native_representations()
    {
        var child = PineValueInProcess.CreateInteger(BigInteger.One << 100);
        var list = PineValueInProcess.CreateList([child, child]);
        list.LengthEqual(2).Should().BeTrue();
        list.LengthEqual(1).Should().BeFalse();
        list.EvaluatedOrNull.Should().BeNull();
        child.EvaluatedOrNull.Should().BeNull();

        foreach (var integer in new BigInteger[] { 0, 255, 256, -256, BigInteger.One << 80, -(BigInteger.One << 512) })
        {
            var value = PineValueInProcess.CreateInteger(integer);
            var expected = ((PineValue.BlobValue)IntegerEncoding.EncodeSignedInteger(integer)).Bytes.Length;
            var previous = value.EvaluatedOrNull;
            value.LengthEqual(expected).Should().BeTrue();
            value.LengthEqual(expected - 1).Should().BeFalse();
            value.LengthEqual(expected + 1).Should().BeFalse();
            value.EvaluatedOrNull.Should().BeSameAs(previous);
        }

        var blob = PineValue.Blob([4, 0, 1]);

        Func<PineValueInProcess>[] factories =
            [
                () => PineValueInProcess.Create(blob),
                () => PineValueInProcess.EmptyBlob,
                () => PineValueInProcess.EmptyList,
                () => PineValueInProcess.Slice(1, 1, PineValueInProcess.Create(blob)),
                () => PineValueInProcess.ConcatBinary(PineValueInProcess.Create(blob), PineValueInProcess.Create(blob)),
                () => CreateDeferredTemplateFixture(PineValue.List([blob]), [], _ => PineValue.List([blob]))
            ];

        foreach (var create in factories)
        {
            var value = create();
            var expected = BuiltinFunctionSpecialized.length_as_int(create().Evaluate());

            foreach (var length in new[] { -1, 0, 1, expected - 1, expected, expected + 1, int.MaxValue })
                value.LengthEqual(length).Should().Be(expected == length);

            value.GetLength();
            value.LengthEqual(expected).Should().BeTrue();
        }
    }

    [Fact]
    public void Skip_with_zero_returns_same_value()
    {
        var original =
            PineValueInProcess.Create(
                PineValue.List([PineValue.Blob([1]), PineValue.Blob([2])]));

        var result = PineValueInProcess.Skip(0, original);

        // Should return the same reference for zero skip
        ReferenceEquals(result, original).Should().BeTrue();
    }

    [Fact]
    public void Skip_with_negative_count_returns_same_value()
    {
        var original =
            PineValueInProcess.Create(
                PineValue.List([PineValue.Blob([1]), PineValue.Blob([2])]));

        var result = PineValueInProcess.Skip(-5, original);

        ReferenceEquals(result, original).Should().BeTrue();
    }

    [Fact]
    public void Skip_on_list_produces_correct_result()
    {
        var originalValue =
            PineValue.List(
                [
                PineValue.Blob([1]),
                PineValue.Blob([2]),
                PineValue.Blob([3]),
                PineValue.Blob([4])
                ]);

        var original = PineValueInProcess.Create(originalValue);

        var result = PineValueInProcess.Skip(2, original);
        var evaluated = result.Evaluate();

        var expected =
            BuiltinFunction.skip(
                PineValue.List([IntegerEncoding.EncodeSignedInteger(2), originalValue]));

        evaluated.Should().Be(expected);
        VerifyConsistencyOfDerivedProperties(result);
    }

    [Fact]
    public void Skip_on_blob_produces_correct_result()
    {
        var originalValue = PineValue.Blob([10, 20, 30, 40, 50]);
        var original = PineValueInProcess.Create(originalValue);

        var result = PineValueInProcess.Skip(2, original);
        var evaluated = result.Evaluate();

        var expected =
            BuiltinFunction.skip(
                PineValue.List([IntegerEncoding.EncodeSignedInteger(2), originalValue]));

        evaluated.Should().Be(expected);
        VerifyConsistencyOfDerivedProperties(result);
    }

    [Theory]
    [InlineData(42, new byte[] { 99, 4, 42 })]
    [InlineData(-42, new byte[] { 99, 2, 42 })]
    public void Skip_on_short_blob_reuses_integer(int integer, byte[] sourceBytes)
    {
        var original = PineValueInProcess.Create(PineValue.Blob(sourceBytes));

        var result = PineValueInProcess.Skip(1, original);

        result.Should().BeSameAs(PineValueInProcess.CreateInteger(integer));
    }

    [Fact]
    public void Skip_on_short_non_integer_blob_creates_evaluated_value()
    {
        var original = PineValueInProcess.Create(PineValue.Blob([10, 20, 30]));

        var result = PineValueInProcess.Skip(1, original);

        result.EvaluatedOrNull.Should().Be(PineValue.Blob([20, 30]));
    }

    [Fact]
    public void Skip_preserves_noncanonical_positive_integer_blob()
    {
        var original = PineValueInProcess.Create(PineValue.Blob([99, 4, 0, 42]));

        var result = PineValueInProcess.Skip(1, original);

        result.Evaluate().Should().Be(PineValue.Blob([4, 0, 42]));
    }

    [Fact]
    public void Skip_chaining_accumulates_correctly()
    {
        var originalValue =
            PineValue.List(
                [
                PineValue.Blob([1]),
                PineValue.Blob([2]),
                PineValue.Blob([3]),
                PineValue.Blob([4]),
                PineValue.Blob([5])
                ]);

        var original = PineValueInProcess.Create(originalValue);

        var result = PineValueInProcess.Skip(1, original);
        result = PineValueInProcess.Skip(2, result);
        var evaluated = result.Evaluate();

        var expected =
            BuiltinFunction.skip(
                PineValue.List([IntegerEncoding.EncodeSignedInteger(3), originalValue]));

        evaluated.Should().Be(expected);
        VerifyConsistencyOfDerivedProperties(result);
    }

    [Fact]
    public void Take_on_list_produces_correct_result()
    {
        var originalValue =
            PineValue.List(
                [
                PineValue.Blob([1]),
                PineValue.Blob([2]),
                PineValue.Blob([3]),
                PineValue.Blob([4])
                ]);

        var original = PineValueInProcess.Create(originalValue);

        var result = PineValueInProcess.Take(2, original);
        var evaluated = result.Evaluate();

        var expected =
            BuiltinFunction.take(
                PineValue.List([IntegerEncoding.EncodeSignedInteger(2), originalValue]));

        evaluated.Should().Be(expected);
        VerifyConsistencyOfDerivedProperties(result);
    }

    [Fact]
    public void Take_on_blob_produces_correct_result()
    {
        var originalValue = PineValue.Blob([10, 20, 30, 40, 50]);
        var original = PineValueInProcess.Create(originalValue);

        var result = PineValueInProcess.Take(3, original);
        var evaluated = result.Evaluate();

        var expected =
            BuiltinFunction.take(
                PineValue.List([IntegerEncoding.EncodeSignedInteger(3), originalValue]));

        evaluated.Should().Be(expected);
        VerifyConsistencyOfDerivedProperties(result);
    }

    [Theory]
    [InlineData(42, new byte[] { 4, 42, 99 })]
    [InlineData(-42, new byte[] { 2, 42, 99 })]
    public void Take_on_short_blob_reuses_integer(int integer, byte[] sourceBytes)
    {
        var original = PineValueInProcess.Create(PineValue.Blob(sourceBytes));

        var result = PineValueInProcess.Take(2, original);

        result.Should().BeSameAs(PineValueInProcess.CreateInteger(integer));
    }

    [Fact]
    public void Take_on_short_non_integer_blob_creates_evaluated_value()
    {
        var original = PineValueInProcess.Create(PineValue.Blob([10, 20, 30]));

        var result = PineValueInProcess.Take(2, original);

        result.EvaluatedOrNull.Should().Be(PineValue.Blob([10, 20]));
    }

    [Theory]
    [InlineData(42, new byte[] { 99, 4, 42 })]
    [InlineData(-42, new byte[] { 99, 2, 42 })]
    public void TakeLast_on_short_blob_reuses_integer(int integer, byte[] sourceBytes)
    {
        var original = PineValueInProcess.Create(PineValue.Blob(sourceBytes));

        var result = PineValueInProcess.TakeLast(2, original);

        result.Should().BeSameAs(PineValueInProcess.CreateInteger(integer));
    }

    [Fact]
    public void TakeLast_on_short_non_integer_blob_creates_evaluated_value()
    {
        var original = PineValueInProcess.Create(PineValue.Blob([10, 20, 30]));

        var result = PineValueInProcess.TakeLast(2, original);

        result.EvaluatedOrNull.Should().Be(PineValue.Blob([20, 30]));
    }

    [Fact]
    public void TakeLast_with_full_blob_length_returns_same_value()
    {
        var original = PineValueInProcess.Create(PineValue.Blob([1, 2, 3, 4, 5, 6, 7, 8, 9]));

        var result = PineValueInProcess.TakeLast(9, original);

        result.Should().BeSameAs(original);
    }

    [Fact]
    public void TakeLast_with_full_structural_list_length_returns_same_value()
    {
        var original =
            PineValueInProcess.CreateList(
                [
                PineValueInProcess.Create(PineValue.Blob([1])),
                PineValueInProcess.Create(PineValue.Blob([2])),
                ]);

        var result = PineValueInProcess.TakeLast(2, original);

        result.Should().BeSameAs(original);
        result.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void Take_with_zero_produces_empty()
    {
        var originalValue = PineValue.List([PineValue.Blob([1]), PineValue.Blob([2])]);
        var original = PineValueInProcess.Create(originalValue);

        var result = PineValueInProcess.Take(0, original);
        var evaluated = result.Evaluate();

        var expected =
            BuiltinFunction.take(
                PineValue.List([IntegerEncoding.EncodeSignedInteger(0), originalValue]));

        evaluated.Should().Be(expected);
    }

    [Fact]
    public void Combined_skip_and_take_produces_correct_slice()
    {
        var originalValue =
            PineValue.List(
                [
                PineValue.Blob([1]),
                PineValue.Blob([2]),
                PineValue.Blob([3]),
                PineValue.Blob([4]),
                PineValue.Blob([5])
                ]);

        var original = PineValueInProcess.Create(originalValue);

        var result = PineValueInProcess.Skip(1, original);
        result = PineValueInProcess.Take(3, result);
        var evaluated = result.Evaluate();

        var afterSkip =
            BuiltinFunction.skip(
                PineValue.List([IntegerEncoding.EncodeSignedInteger(1), originalValue]));

        var expected =
            BuiltinFunction.take(
                PineValue.List([IntegerEncoding.EncodeSignedInteger(3), afterSkip]));

        evaluated.Should().Be(expected);
        VerifyConsistencyOfDerivedProperties(result);
    }

    [Theory]
    [InlineData(-2, 2)]
    [InlineData(0, -1)]
    [InlineData(1, 0)]
    [InlineData(1, 2)]
    [InlineData(2, 20)]
    [InlineData(20, 2)]
    public void Slice_matches_skip_followed_by_take(int skipCount, int takeCount)
    {
        var listValue =
            PineValue.List(
                [.. Enumerable.Range(0, 12).Select(i => PineValue.Blob([(byte)i]))]);

        var blobValue =
            PineValue.Blob([.. Enumerable.Range(0, 20).Select(i => (byte)i)]);

        PineValueInProcess[] sources =
            [
                PineValueInProcess.Create(listValue),
                PineValueInProcess.CreateFullyRepresented(listValue),
                PineValueInProcess.CreateList(
                    [.. Enumerable.Range(0, 12).Select(i => PineValueInProcess.Create(PineValue.Blob([(byte)i])))]),
                PineValueInProcess.Skip(1, PineValueInProcess.Create(listValue)),
                PineValueInProcess.Take(6, PineValueInProcess.Create(listValue)),
                PineValueInProcess.Create(blobValue),
                PineValueInProcess.Skip(1, PineValueInProcess.Create(blobValue)),
                PineValueInProcess.Create(PineValue.Blob([4, 42, 99])),
            ];

        foreach (var source in sources)
        {
            var expected = PineValueInProcess.Take(takeCount, PineValueInProcess.Skip(skipCount, source));
            var actual = PineValueInProcess.Slice(skipCount, takeCount, source);

            actual.GetLength().Should().Be(expected.GetLength());
            actual.Evaluate().Should().Be(expected.Evaluate());
        }
    }

    [Fact]
    public void Slice_of_long_blob_keeps_short_result_deferred()
    {
        var source =
            PineValueInProcess.Create(
                PineValue.Blob([.. Enumerable.Range(0, 20).Select(i => (byte)i)]));

        var result = PineValueInProcess.Slice(2, 2, source);

        result.EvaluatedOrNull.Should().BeNull();
        result.Evaluate().Should().Be(PineValue.Blob([2, 3]));
    }

    [Fact]
    public void ConcatBinary_with_two_evaluated_values()
    {
        var left = PineValueInProcess.Create(PineValue.Blob([1, 2, 3]));
        var right = PineValueInProcess.Create(PineValue.Blob([4, 5]));

        var result = PineValueInProcess.ConcatBinary(left, right);
        var evaluated = result.Evaluate();

        var expected =
            BuiltinFunction.concat(
                PineValue.List([PineValue.Blob([1, 2, 3]), PineValue.Blob([4, 5])]));

        evaluated.Should().Be(expected);
        VerifyConsistencyOfDerivedProperties(result);
    }

    [Fact]
    public void ConcatBinary_with_lists()
    {
        var leftValue = PineValue.List([PineValue.Blob([1])]);
        var rightValue = PineValue.List([PineValue.Blob([2])]);
        var left = PineValueInProcess.Create(leftValue);
        var right = PineValueInProcess.Create(rightValue);

        var result = PineValueInProcess.ConcatBinary(left, right);
        var evaluated = result.Evaluate();

        var expected = BuiltinFunction.concat(PineValue.List([leftValue, rightValue]));

        evaluated.Should().Be(expected);
        VerifyConsistencyOfDerivedProperties(result);
    }

    public static IEnumerable<object[]> ShortListConcatCases()
    {
        string[] representations =
            ["structural", "evaluated", "fully-represented", "structural-slice", "evaluated-slice"];

        (int leftLength, int rightLength)[] lengths = [(1, 1), (7, 8), (8, 7)];

        foreach (var leftRepresentation in representations)
        {
            foreach (var rightRepresentation in representations)
            {
                foreach (var (leftLength, rightLength) in lengths)
                {
                    yield return [leftRepresentation, rightRepresentation, leftLength, rightLength];
                }
            }
        }
    }

    [Theory]
    [MemberData(nameof(ShortListConcatCases))]
    public void ConcatBinary_short_lists_preserve_items_without_materialization(
        string leftRepresentation,
        string rightRepresentation,
        int leftLength,
        int rightLength)
    {
        static PineValueInProcess CreateOperand(string representation, int start, int length)
        {
            var items =
                Enumerable.Range(start, length)
                .Select(i => PineValueInProcess.CreateInteger(i))
                .ToArray();

            return representation switch
            {
                "structural" =>
                PineValueInProcess.CreateList(items),

                "evaluated" =>
                PineValueInProcess.Create(PineValue.List([.. items.Select(item => item.Evaluate())])),

                "fully-represented" =>
                PineValueInProcess.CreateFullyRepresented(PineValue.List([.. items.Select(item => item.Evaluate())])),

                "structural-slice" =>
                PineValueInProcess.Slice(
                    1,
                    length,
                    PineValueInProcess.CreateList(
                        [PineValueInProcess.EmptyList, .. items, PineValueInProcess.EmptyList])),

                "evaluated-slice" =>
                PineValueInProcess.Slice(
                    1,
                    length,
                    PineValueInProcess.Create(
                        PineValue.List(
                            [
                            PineValue.EmptyList,
                            .. items.Select(item => item.Evaluate()),
                            PineValue.EmptyList
                            ]))),

                _ =>
                throw new ArgumentOutOfRangeException(nameof(representation), representation, null),
            };
        }

        const int start = 20_001;

        var left = CreateOperand(leftRepresentation, start, leftLength);
        var right = CreateOperand(rightRepresentation, start + leftLength, rightLength);
        var leftEvaluatedBefore = left.EvaluatedOrNull;
        var rightEvaluatedBefore = right.EvaluatedOrNull;
        var leftItems = Enumerable.Range(0, leftLength).Select(left.GetElementAt).ToArray();
        var rightItems = Enumerable.Range(0, rightLength).Select(right.GetElementAt).ToArray();
        var leftItemsEvaluatedBefore = leftItems.Select(item => item.EvaluatedOrNull).ToArray();
        var rightItemsEvaluatedBefore = rightItems.Select(item => item.EvaluatedOrNull).ToArray();

        var result = PineValueInProcess.ConcatBinary(left, right);

        result.EvaluatedOrNull.Should().BeNull();
        result.ListItemsOrNull().Should().NotBeNull();
        result.IsList().Should().BeTrue();
        result.IsBlob().Should().BeFalse();
        result.LengthOrNull.Should().Be(leftLength + rightLength);

        for (var i = 0; i < leftLength; ++i)
        {
            result.GetElementAt(i).EvaluatedOrNull.Should().BeSameAs(leftItemsEvaluatedBefore[i]);

            if (left.ListItemsOrNull() is not null)
                result.GetElementAt(i).Should().BeSameAs(leftItems[i]);
        }

        for (var i = 0; i < rightLength; ++i)
        {
            result.GetElementAt(leftLength + i).EvaluatedOrNull.Should().BeSameAs(rightItemsEvaluatedBefore[i]);

            if (right.ListItemsOrNull() is not null)
                result.GetElementAt(leftLength + i).Should().BeSameAs(rightItems[i]);
        }

        var expected =
            PineValue.List(
                [
                .. Enumerable.Range(start, leftLength + rightLength).Select(i => IntegerEncoding.EncodeSignedInteger(i))
                ]);

        result.Evaluate().Should().Be(expected);
        left.EvaluatedOrNull.Should().BeSameAs(leftEvaluatedBefore);
        right.EvaluatedOrNull.Should().BeSameAs(rightEvaluatedBefore);
        VerifyConsistencyOfDerivedProperties(result);
    }

    [Theory]
    [InlineData(8, 8)]
    [InlineData(8, 9)]
    [InlineData(16, 1)]
    public void ConcatBinary_lists_at_or_above_direct_threshold_keep_builder_path(int leftLength, int rightLength)
    {
        var left =
            PineValueInProcess.CreateList(
                [.. Enumerable.Range(20_001, leftLength).Select(i => PineValueInProcess.CreateInteger(i))]);

        var right =
            PineValueInProcess.CreateList(
                [
                .. Enumerable.Range(20_001 + leftLength, rightLength).Select(i => PineValueInProcess.CreateInteger(i))
                ]);

        var result = PineValueInProcess.ConcatBinary(left, right);

        result.EvaluatedOrNull.Should().BeNull();
        result.ListItemsOrNull().Should().BeNull();

        result.Evaluate().Should().Be(
            PineValue.List(
                [
                .. Enumerable.Range(20_001, leftLength + rightLength).Select(i => IntegerEncoding.EncodeSignedInteger(i))
                ]));

        VerifyConsistencyOfDerivedProperties(result);
    }

    [Theory]
    [InlineData(true, false)]
    [InlineData(false, false)]
    [InlineData(true, true)]
    [InlineData(false, true)]
    public void ConcatBinary_with_empty_list_reuses_nonempty_list_without_materialization(
        bool emptyOnLeft,
        bool useSlice)
    {
        var empty =
            useSlice
            ?
            PineValueInProcess.Skip(1, PineValueInProcess.Create(PineValue.List([PineValue.EmptyList])))
            :
            PineValueInProcess.EmptyList;

        var nonempty =
            PineValueInProcess.CreateList([PineValueInProcess.CreateInteger(20_001)]);

        var emptyEvaluatedBefore = empty.EvaluatedOrNull;

        var result =
            emptyOnLeft
            ?
            PineValueInProcess.ConcatBinary(empty, nonempty)
            :
            PineValueInProcess.ConcatBinary(nonempty, empty);

        result.Should().BeSameAs(nonempty);
        result.EvaluatedOrNull.Should().BeNull();
        empty.EvaluatedOrNull.Should().BeSameAs(emptyEvaluatedBefore);
    }

    [Theory]
    [InlineData(0, 0, false)]
    [InlineData(0, 1, false)]
    [InlineData(1, 0, false)]
    [InlineData(1, 1, false)]
    [InlineData(0, 0, true)]
    [InlineData(0, 1, true)]
    [InlineData(1, 0, true)]
    [InlineData(1, 1, true)]
    public void ConcatBinary_list_and_blob_preserve_kernel_semantics(int listLength, int blobLength, bool blobOnLeft)
    {
        var listValue = PineValue.List([.. Enumerable.Repeat(PineValue.Blob([1]), listLength)]);
        var blobValue = PineValue.Blob([.. Enumerable.Repeat((byte)2, blobLength)]);

        var list =
            PineValueInProcess.CreateList(
                [.. Enumerable.Repeat(PineValueInProcess.Create(PineValue.Blob([1])), listLength)]);

        var blob = PineValueInProcess.Create(blobValue);

        var result =
            blobOnLeft
            ?
            PineValueInProcess.ConcatBinary(blob, list)
            :
            PineValueInProcess.ConcatBinary(list, blob);

        var expected =
            blobOnLeft
            ?
            BuiltinFunctionSpecialized.concat(blobValue, listValue)
            :
            BuiltinFunctionSpecialized.concat(listValue, blobValue);

        result.Evaluate().Should().Be(expected);
        VerifyConsistencyOfDerivedProperties(result);
    }

    [Fact]
    public void ConcatBinary_short_lists_preserve_deferred_template_values_until_evaluation()
    {
        var materializationCount = 0;
        var childValue = PineValue.List([PineValue.Blob([1])]);

        var child =
            CreateDeferredTemplateFixture(
                expected: childValue,
                environments: [],
                materialize: _ => childValue,
                reportMaterialization: () => ++materializationCount);

        var left = PineValueInProcess.CreateList([child]);
        var right = PineValueInProcess.CreateList([PineValueInProcess.EmptyList]);

        var result = PineValueInProcess.ConcatBinary(left, right);

        result.GetElementAt(0).Should().BeSameAs(child);
        result.EvaluatedOrNull.Should().BeNull();
        left.EvaluatedOrNull.Should().BeNull();
        right.EvaluatedOrNull.Should().BeNull();
        child.EvaluatedOrNull.Should().BeNull();
        materializationCount.Should().Be(0);

        result.Evaluate().Should().Be(PineValue.List([childValue, PineValue.EmptyList]));
        result.Evaluate().Should().Be(PineValue.List([childValue, PineValue.EmptyList]));
        materializationCount.Should().Be(1);
        left.EvaluatedOrNull.Should().BeNull();
        right.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void ConcatBinary_short_list_chaining_preserves_shared_unevaluated_children()
    {
        var child = PineValueInProcess.CreateList([PineValueInProcess.CreateInteger(20_001)]);
        var original = PineValueInProcess.CreateList([child]);

        var doubled = PineValueInProcess.ConcatBinary(original, original);
        var tripled = PineValueInProcess.ConcatBinary(doubled, original);

        doubled.GetLength().Should().Be(2);
        tripled.GetLength().Should().Be(3);
        original.EvaluatedOrNull.Should().BeNull();
        doubled.EvaluatedOrNull.Should().BeNull();
        tripled.EvaluatedOrNull.Should().BeNull();

        for (var i = 0; i < tripled.GetLength(); ++i)
        {
            tripled.GetElementAt(i).Should().BeSameAs(child);
        }

        child.EvaluatedOrNull.Should().BeNull();

        tripled.Evaluate().Should().Be(
            PineValue.List(
                [.. Enumerable.Repeat(PineValue.List([IntegerEncoding.EncodeSignedInteger(20_001)]), 3)]));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Concat_and_ConcatBinary_two_lists_preserve_interpreter_closure(bool useConcatBinary)
    {
        var closure =
            new ElmInterpreter.ElmClosureInProcess(
                new ElmInterpreter.ElmClosureInProcess.SourceRef.Lambda(
                    new ElmInterpreter.PreparedExpression.LambdaExpression(
                        [],
                        new ElmInterpreter.PreparedExpression.ValueLiteral(
                            PineValueInProcess.CreateFullyRepresented(PineValue.EmptyList)))),
                parameterCount: 1,
                argumentsAlreadyCollected: [],
                capturedBindings: ImmutableDictionary<string, PineValueInProcess>.Empty,
                capturedTopLevel: DeclQualifiedName.Create([], "Top"));

        var left = PineValueInProcess.CreateList([closure]);
        var right = PineValueInProcess.CreateList([PineValueInProcess.Create(PineValue.Blob([1]))]);

        var result =
            useConcatBinary
            ?
            PineValueInProcess.ConcatBinary(left, right)
            :
            PineValueInProcess.Concat(PineValueInProcess.CreateList([left, right]));

        result.GetLength().Should().Be(2);
        result.GetElementAt(0).Should().BeSameAs(closure);
        result.GetElementAt(1).Evaluate().Should().Be(PineValue.Blob([1]));
        result.EvaluatedOrNull.Should().BeNull();
        left.EvaluatedOrNull.Should().BeNull();
        right.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void Concat_with_only_trailing_empty_lists_returns_nonempty_part()
    {
        var nonempty =
            PineValueInProcess.CreateList(
                [PineValueInProcess.Create(PineValue.Blob([1]))]);

        var input =
            PineValueInProcess.CreateList(
                [nonempty, PineValueInProcess.EmptyList, PineValueInProcess.EmptyList]);

        var result = PineValueInProcess.Concat(input);

        result.Should().BeSameAs(nonempty);
    }

    [Fact]
    public void ConcatBinary_chaining_multiple_operations()
    {
        var value1 = PineValueInProcess.Create(PineValue.Blob([1, 2]));
        var value2 = PineValueInProcess.Create(PineValue.Blob([3, 4]));
        var value3 = PineValueInProcess.Create(PineValue.Blob([5, 6]));

        var result = PineValueInProcess.ConcatBinary(value1, value2);
        result = PineValueInProcess.ConcatBinary(result, value3);
        var evaluated = result.Evaluate();

        var expected =
            BuiltinFunction.concat(
                PineValue.List(
                    [
                    PineValue.Blob([1, 2]),
                    PineValue.Blob([3, 4]),
                    PineValue.Blob([5, 6])
                    ]));

        evaluated.Should().Be(expected);
        VerifyConsistencyOfDerivedProperties(result);
    }

    [Fact]
    public void ConcatBinary_with_empty_blobs()
    {
        var left = PineValueInProcess.Create(PineValue.EmptyBlob);
        var right = PineValueInProcess.Create(PineValue.Blob([1, 2]));

        var result = PineValueInProcess.ConcatBinary(left, right);
        var evaluated = result.Evaluate();

        var expected =
            BuiltinFunction.concat(
                PineValue.List([PineValue.EmptyBlob, PineValue.Blob([1, 2])]));

        result.Should().BeSameAs(right);
        evaluated.Should().Be(expected);
    }

    [Fact]
    public void ConcatBinary_with_trailing_empty_blob_returns_left()
    {
        var left = PineValueInProcess.Create(PineValue.Blob([1, 2]));

        var result = PineValueInProcess.ConcatBinary(left, PineValueInProcess.EmptyBlob);

        result.Should().BeSameAs(left);
    }

    [Fact]
    public void Reverse_reuses_blobs_with_at_most_one_byte()
    {
        var singleByte = PineValueInProcess.Create(PineValue.BlobSingleByte(1));

        PineValueInProcess.Reverse(PineValueInProcess.EmptyBlob)
            .Should().BeSameAs(PineValueInProcess.EmptyBlob);

        PineValueInProcess.Reverse(singleByte).Should().BeSameAs(singleByte);
    }

    [Fact]
    public void Head_reuses_blobs_with_at_most_one_byte()
    {
        var singleByte = PineValueInProcess.Create(PineValue.BlobSingleByte(1));

        PineValueInProcess.Head(PineValueInProcess.EmptyBlob)
            .Should().BeSameAs(PineValueInProcess.EmptyBlob);

        PineValueInProcess.Head(singleByte).Should().BeSameAs(singleByte);
    }

    [Fact]
    public void Equal_with_same_reference_returns_true()
    {
        var value = PineValueInProcess.Create(PineValue.Blob([1, 2, 3]));

        var result = PineValueInProcess.AreEqual(value, value);

        result.Should().BeTrue();
    }

    [Fact]
    public void Equal_with_same_evaluated_value_returns_true()
    {
        var pineValue = PineValue.Blob([1, 2, 3]);
        var value1 = PineValueInProcess.Create(pineValue);
        var value2 = PineValueInProcess.Create(pineValue);

        var result = PineValueInProcess.AreEqual(value1, value2);

        result.Should().BeTrue();
    }

    [Fact]
    public void Equal_with_different_values_returns_false()
    {
        var value1 = PineValueInProcess.Create(PineValue.Blob([1, 2, 3]));
        var value2 = PineValueInProcess.Create(PineValue.Blob([4, 5, 6]));

        var result = PineValueInProcess.AreEqual(value1, value2);

        result.Should().BeFalse();
    }

    [Fact]
    public void Equal_with_list_and_blob_returns_false()
    {
        var listValue =
            PineValueInProcess.Create(
                PineValue.List([PineValue.Blob([1])]));

        var blobValue = PineValueInProcess.Create(PineValue.Blob([1]));

        var result = PineValueInProcess.AreEqual(listValue, blobValue);

        result.Should().BeFalse();
    }

    [Fact]
    public void Equal_with_same_list_items()
    {
        var items =
            new List<PineValueInProcess>
            {
                PineValueInProcess.Create(PineValue.Blob([1])),
                PineValueInProcess.Create(PineValue.Blob([2]))
            };

        var value1 = PineValueInProcess.CreateList(items);
        var value2 = PineValueInProcess.CreateList(items);

        var result = PineValueInProcess.AreEqual(value1, value2);

        result.Should().BeTrue();
    }

    [Fact]
    public void Equal_with_different_list_items()
    {
        var items1 = new List<PineValueInProcess> { PineValueInProcess.Create(PineValue.Blob([1])) };
        var items2 = new List<PineValueInProcess> { PineValueInProcess.Create(PineValue.Blob([2])) };

        var value1 = PineValueInProcess.CreateList(items1);
        var value2 = PineValueInProcess.CreateList(items2);

        var result = PineValueInProcess.AreEqual(value1, value2);

        result.Should().BeFalse();
    }

    [Fact]
    public void Equal_with_unevaluated_and_evaluated_equivalent_values()
    {
        var items =
            new List<PineValueInProcess>
            {
                PineValueInProcess.Create(PineValue.Blob([1])),
                PineValueInProcess.Create(PineValue.Blob([2]))
            };

        var unevaluated = PineValueInProcess.CreateList(items);
        var evaluated = PineValueInProcess.Create(PineValue.List([PineValue.Blob([1]), PineValue.Blob([2])]));

        var result = PineValueInProcess.AreEqual(unevaluated, evaluated);

        result.Should().BeTrue();
    }

    [Fact]
    public void Equal_with_equal_blob_slice_builders_does_not_materialize()
    {
        var left =
            PineValueInProcess.Skip(
                1,
                PineValueInProcess.Create(
                    PineValue.Blob([.. Enumerable.Range(0, 18).Select(i => (byte)i)])));

        var right =
            PineValueInProcess.Take(
                17,
                PineValueInProcess.Create(
                    PineValue.Blob([.. Enumerable.Range(1, 18).Select(i => (byte)i)])));

        PineValueInProcess.AreEqual(left, right).Should().BeTrue();

        left.EvaluatedOrNull.Should().BeNull();
        right.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void Equal_with_equal_list_slice_builders_does_not_materialize()
    {
        var left =
            PineValueInProcess.Skip(
                1,
                PineValueInProcess.Create(
                    PineValue.List(
                        [PineValue.Blob([0]), PineValue.Blob([1]), PineValue.Blob([2])])));

        var right =
            PineValueInProcess.Take(
                2,
                PineValueInProcess.Create(
                    PineValue.List(
                        [PineValue.Blob([1]), PineValue.Blob([2]), PineValue.Blob([3])])));

        PineValueInProcess.AreEqual(left, right).Should().BeTrue();

        left.EvaluatedOrNull.Should().BeNull();
        right.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void Equal_with_blob_slice_builder_and_evaluated_value_does_not_materialize_slice()
    {
        var slice =
            PineValueInProcess.Skip(
                1,
                PineValueInProcess.Create(
                    PineValue.Blob([.. Enumerable.Range(0, 18).Select(i => (byte)i)])));

        var evaluated =
            PineValueInProcess.Create(
                PineValue.Blob([.. Enumerable.Range(1, 17).Select(i => (byte)i)]));

        PineValueInProcess.AreEqual(slice, evaluated).Should().BeTrue();
        PineValueInProcess.AreEqual(evaluated, slice).Should().BeTrue();

        slice.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void Equal_with_list_slice_builder_and_evaluated_value_does_not_materialize_slice()
    {
        var slice =
            PineValueInProcess.Skip(
                1,
                PineValueInProcess.Create(
                    PineValue.List(
                        [PineValue.Blob([0]), PineValue.Blob([1]), PineValue.Blob([2])])));

        var evaluated =
            PineValueInProcess.Create(
                PineValue.List([PineValue.Blob([1]), PineValue.Blob([2])]));

        PineValueInProcess.AreEqual(slice, evaluated).Should().BeTrue();
        PineValueInProcess.AreEqual(evaluated, slice).Should().BeTrue();

        slice.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void Equal_with_blob_slice_skipped_beyond_end_does_not_materialize_slice()
    {
        var slice =
            PineValueInProcess.Skip(
                100,
                PineValueInProcess.Skip(
                    1,
                    PineValueInProcess.Create(
                        PineValue.Blob([.. Enumerable.Range(0, 19).Select(i => (byte)i)]))));

        PineValueInProcess.AreEqual(slice, PineValueInProcess.EmptyBlob).Should().BeTrue();

        slice.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void Equal_with_list_slices_skipped_beyond_end_does_not_materialize_slices()
    {
        var left =
            PineValueInProcess.Skip(
                4,
                PineValueInProcess.Create(PineValue.List([PineValue.Blob([1])])));

        var right =
            PineValueInProcess.Skip(
                5,
                PineValueInProcess.Create(PineValue.List([PineValue.Blob([2])])));

        PineValueInProcess.AreEqual(left, right).Should().BeTrue();

        left.EvaluatedOrNull.Should().BeNull();
        right.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void Complex_combination_of_operations_produces_correct_result()
    {
        // Create a complex scenario: skip, take, concat
        var originalValue =
            PineValue.List(
                [
                PineValue.Blob([1]),
                PineValue.Blob([2]),
                PineValue.Blob([3]),
                PineValue.Blob([4]),
                PineValue.Blob([5])
                ]);

        var original = PineValueInProcess.Create(originalValue);

        var skipped = PineValueInProcess.Skip(1, original);
        var taken = PineValueInProcess.Take(3, skipped);

        var additionalValue =
            PineValueInProcess.Create(
                PineValue.List([PineValue.Blob([6])]));

        var concatenated =
            PineValueInProcess.ConcatBinary(taken, additionalValue);

        var evaluated = concatenated.Evaluate();

        var afterSkip =
            BuiltinFunction.skip(
                PineValue.List([IntegerEncoding.EncodeSignedInteger(1), originalValue]));

        var afterTake =
            BuiltinFunction.take(
                PineValue.List([IntegerEncoding.EncodeSignedInteger(3), afterSkip]));

        var expected =
            BuiltinFunction.concat(
                PineValue.List([afterTake, PineValue.List([PineValue.Blob([6])])]));

        evaluated.Should().Be(expected);

        VerifyConsistencyOfDerivedProperties(concatenated);
    }

    [Fact]
    public void Large_list_operations()
    {
        var items =
            Enumerable.Range(0, 1000)
            .Select(i => PineValueInProcess.Create(PineValue.Blob([(byte)(i % 256)])))
            .ToList();

        var inProcess = PineValueInProcess.CreateList(items);

        var skipped = PineValueInProcess.Skip(100, inProcess);
        var taken = PineValueInProcess.Take(500, skipped);

        var length = taken.GetLength();
        length.Should().Be(500);

        VerifyConsistencyOfDerivedProperties(taken);

        var evaluated = taken.Evaluate();

        var originalValue =
            PineValue.List(
                [.. Enumerable.Range(0, 1000).Select(i => PineValue.Blob([(byte)(i % 256)]))]);

        var afterSkip =
            BuiltinFunction.skip(
                PineValue.List([IntegerEncoding.EncodeSignedInteger(100), originalValue]));

        var expected =
            BuiltinFunction.take(
                PineValue.List([IntegerEncoding.EncodeSignedInteger(500), afterSkip]));

        evaluated.Should().Be(expected);
    }

    [Fact]
    public void Integer_value_is_blob()
    {
        var integerValue = IntegerEncoding.EncodeSignedInteger(42);
        var inProcess = PineValueInProcess.Create(integerValue);

        VerifyConsistencyOfDerivedProperties(inProcess);
    }

    [Fact]
    public void Empty_list_has_zero_length()
    {
        var inProcess = PineValueInProcess.Create(PineValue.EmptyList);

        var length = inProcess.GetLength();

        length.Should().Be(0);

        VerifyConsistencyOfDerivedProperties(inProcess);
    }

    [Fact]
    public void Skip_beyond_length_produces_empty()
    {
        var originalValue = PineValue.List([PineValue.Blob([1]), PineValue.Blob([2])]);
        var original = PineValueInProcess.Create(originalValue);

        var result = PineValueInProcess.Skip(10, original);
        var evaluated = result.Evaluate();

        var expected =
            BuiltinFunction.skip(
                PineValue.List([IntegerEncoding.EncodeSignedInteger(10), originalValue]));

        evaluated.Should().Be(expected);
    }

    [Fact]
    public void Take_more_than_available_returns_all()
    {
        var originalValue =
            PineValue.List(
                [
                PineValue.Blob([1]),
                PineValue.Blob([2]),
                PineValue.Blob([3])
                ]);

        var original = PineValueInProcess.Create(originalValue);

        var result = PineValueInProcess.Take(100, original);
        var evaluated = result.Evaluate();

        var expected =
            BuiltinFunction.take(
                PineValue.List([IntegerEncoding.EncodeSignedInteger(100), originalValue]));

        evaluated.Should().Be(expected);
    }

    [Fact]
    public void Nested_list_structure()
    {
        var nestedValue =
            PineValue.List(
                [
                PineValue.List([PineValue.Blob([1])]),
                PineValue.List([PineValue.Blob([2])]),
                PineValue.List([PineValue.Blob([3])])
                ]);

        var inProcess = PineValueInProcess.Create(nestedValue);

        VerifyConsistencyOfDerivedProperties(inProcess);

        var length = inProcess.GetLength();
        length.Should().Be(3);
    }

    [Fact]
    public void ConcatBinary_preserves_type_information()
    {
        // Concat of two blobs should result in a blob
        var blob1 = PineValueInProcess.Create(PineValue.Blob([1, 2]));
        var blob2 = PineValueInProcess.Create(PineValue.Blob([3, 4]));

        var result = PineValueInProcess.ConcatBinary(blob1, blob2);

        VerifyConsistencyOfDerivedProperties(result);

        // Concat with at least one list should result in a list
        var list1 = PineValueInProcess.Create(PineValue.List([PineValue.Blob([1])]));
        var blob3 = PineValueInProcess.Create(PineValue.Blob([2]));

        var result2 = PineValueInProcess.ConcatBinary(list1, blob3);

        VerifyConsistencyOfDerivedProperties(result2);
    }

    [Fact]
    public void GetLength_matches_evaluated_length()
    {
        var testCases =
            new[]
            {
                PineValue.EmptyList,
                PineValue.EmptyBlob,
                PineValue.List([PineValue.Blob([1])]),
                PineValue.List([PineValue.Blob([1]), PineValue.Blob([2]), PineValue.Blob([3])]),
                PineValue.Blob([1, 2, 3, 4, 5]),
                IntegerEncoding.EncodeSignedInteger(0),
                IntegerEncoding.EncodeSignedInteger(255),
                IntegerEncoding.EncodeSignedInteger(0x1_00),
                IntegerEncoding.EncodeSignedInteger(0x1_00_00),

                IntegerEncoding.EncodeSignedInteger(-0x100),
                IntegerEncoding.EncodeSignedInteger(-0x1_00_00),
                IntegerEncoding.EncodeSignedInteger(-100),
            };

        foreach (var testCase in testCases)
        {
            var inProcess = PineValueInProcess.Create(testCase);

            VerifyConsistencyOfDerivedProperties(inProcess);

            var length = inProcess.GetLength();
            var evaluated = inProcess.Evaluate();
            var expectedLength = BuiltinFunctionSpecialized.length_as_int(evaluated);

            length.Should().Be(expectedLength);
        }
    }

    [Fact]
    public void Skip_and_take_with_CreateList()
    {
        var items =
            new List<PineValueInProcess>
            {
                PineValueInProcess.Create(PineValue.Blob([1])),
                PineValueInProcess.Create(PineValue.Blob([2])),
                PineValueInProcess.Create(PineValue.Blob([3])),
                PineValueInProcess.Create(PineValue.Blob([4])),
                PineValueInProcess.Create(PineValue.Blob([5]))
            };

        var inProcess = PineValueInProcess.CreateList(items);

        var result = PineValueInProcess.Skip(1, inProcess);

        result = PineValueInProcess.Take(3, result);

        VerifyConsistencyOfDerivedProperties(result);

        var evaluated = result.Evaluate();

        var originalValue =
            PineValue.List(
                [
                PineValue.Blob([1]),
                PineValue.Blob([2]),
                PineValue.Blob([3]),
                PineValue.Blob([4]),
                PineValue.Blob([5])
                ]);

        var afterSkip =
            BuiltinFunction.skip(
                PineValue.List([IntegerEncoding.EncodeSignedInteger(1), originalValue]));

        var expected =
            BuiltinFunction.take(
                PineValue.List([IntegerEncoding.EncodeSignedInteger(3), afterSkip]));

        evaluated.Should().Be(expected);
    }

    [Fact]
    public void Multiple_concat_operations_maintain_consistency()
    {
        var value1 = PineValueInProcess.Create(PineValue.Blob([1]));
        var value2 = PineValueInProcess.Create(PineValue.Blob([2]));
        var value3 = PineValueInProcess.Create(PineValue.Blob([3]));
        var value4 = PineValueInProcess.Create(PineValue.Blob([4]));

        var concat1 = PineValueInProcess.ConcatBinary(value1, value2);
        var concat2 = PineValueInProcess.ConcatBinary(value3, value4);
        var finalConcat = PineValueInProcess.ConcatBinary(concat1, concat2);

        VerifyConsistencyOfDerivedProperties(finalConcat);

        var evaluated = finalConcat.Evaluate();

        var expected =
            BuiltinFunction.concat(
                PineValue.List(
                    [
                    PineValue.Blob([1]),
                    PineValue.Blob([2]),
                    PineValue.Blob([3]),
                    PineValue.Blob([4])
                    ]));

        evaluated.Should().Be(expected);
    }

    [Fact]
    public void AsInteger_works_without_evaluation()
    {
        var items = new List<PineValueInProcess> { PineValueInProcess.Create(IntegerEncoding.EncodeSignedInteger(42)) };
        var inProcess = PineValueInProcess.CreateList(items);

        // This should not be an integer
        var result = inProcess.AsInteger();

        result.Should().BeNull();
    }

    [Fact]
    public void Equal_handles_different_internal_representations()
    {
        // Two ways to create the same value
        var items =
            new List<PineValueInProcess>
            {
                PineValueInProcess.Create(PineValue.Blob([1])),
                PineValueInProcess.Create(PineValue.Blob([2]))
            };

        var fromList = PineValueInProcess.CreateList(items);
        var fromEvaluated = PineValueInProcess.Create(PineValue.List([PineValue.Blob([1]), PineValue.Blob([2])]));

        var result = PineValueInProcess.AreEqual(fromList, fromEvaluated);

        result.Should().BeTrue();
    }

    [Fact]
    public void Skip_on_slice_builder_reuses_builder()
    {
        var originalValue =
            PineValue.List(
                [
                PineValue.Blob([1]),
                PineValue.Blob([2]),
                PineValue.Blob([3])
                ]);

        var original = PineValueInProcess.Create(originalValue);

        var skipped1 = PineValueInProcess.Skip(1, original);
        var skipped2 = PineValueInProcess.Skip(1, skipped1);

        VerifyConsistencyOfDerivedProperties(skipped2);

        var evaluated = skipped2.Evaluate();

        var expected =
            BuiltinFunction.skip(
                PineValue.List([IntegerEncoding.EncodeSignedInteger(2), originalValue]));

        evaluated.Should().Be(expected);
    }

    [Fact]
    public void Take_on_slice_builder_reuses_builder()
    {
        var originalValue =
            PineValue.List(
                [
                PineValue.Blob([1]),
                PineValue.Blob([2]),
                PineValue.Blob([3]),
                PineValue.Blob([4])
                ]);

        var original = PineValueInProcess.Create(originalValue);

        var taken1 = PineValueInProcess.Take(3, original);
        var taken2 = PineValueInProcess.Take(2, taken1);

        VerifyConsistencyOfDerivedProperties(taken2);

        var evaluated = taken2.Evaluate();

        var afterTake1 =
            BuiltinFunction.take(
                PineValue.List([IntegerEncoding.EncodeSignedInteger(3), originalValue]));

        var expected =
            BuiltinFunction.take(
                PineValue.List([IntegerEncoding.EncodeSignedInteger(2), afterTake1]));

        evaluated.Should().Be(expected);
    }

    [Fact]
    public void GetElementAt_on_list_returns_correct_element()
    {
        var originalValue =
            PineValue.List(
                [
                PineValue.Blob([10]),
                PineValue.Blob([20]),
                PineValue.Blob([30]),
                PineValue.Blob([40]),
                PineValue.Blob([50])
                ]);

        var inProcess = PineValueInProcess.Create(originalValue);

        var element0 = inProcess.GetElementAt(0);
        var element2 = inProcess.GetElementAt(2);
        var element4 = inProcess.GetElementAt(4);

        element0.Evaluate().Should().Be(PineValue.Blob([10]));
        element2.Evaluate().Should().Be(PineValue.Blob([30]));
        element4.Evaluate().Should().Be(PineValue.Blob([50]));
    }

    [Fact]
    public void GetElementAt_on_blob_returns_single_byte()
    {
        var originalValue = PineValue.Blob([10, 20, 30, 40, 50]);
        var inProcess = PineValueInProcess.Create(originalValue);

        var element0 = inProcess.GetElementAt(0);
        var element2 = inProcess.GetElementAt(2);
        var element4 = inProcess.GetElementAt(4);

        element0.Evaluate().Should().Be(PineValue.Blob([10]));
        element2.Evaluate().Should().Be(PineValue.Blob([30]));
        element4.Evaluate().Should().Be(PineValue.Blob([50]));
    }

    [Fact]
    public void GetElementAt_with_skip_operation()
    {
        var originalValue =
            PineValue.List(
                [
                PineValue.Blob([10]),
                PineValue.Blob([20]),
                PineValue.Blob([30]),
                PineValue.Blob([40]),
                PineValue.Blob([50])
                ]);

        var inProcess = PineValueInProcess.Create(originalValue);
        var skipped = PineValueInProcess.Skip(2, inProcess);

        // After skip(2), the slice is [30, 40, 50]
        var element0 = skipped.GetElementAt(0);
        var element1 = skipped.GetElementAt(1);
        var element2 = skipped.GetElementAt(2);

        element0.Evaluate().Should().Be(PineValue.Blob([30]));
        element1.Evaluate().Should().Be(PineValue.Blob([40]));
        element2.Evaluate().Should().Be(PineValue.Blob([50]));
    }

    [Fact]
    public void GetElementAt_with_take_operation()
    {
        var originalValue =
            PineValue.List(
                [
                PineValue.Blob([10]),
                PineValue.Blob([20]),
                PineValue.Blob([30]),
                PineValue.Blob([40]),
                PineValue.Blob([50])
                ]);

        var inProcess = PineValueInProcess.Create(originalValue);
        var taken = PineValueInProcess.Take(3, inProcess);

        // After take(3), the slice is [10, 20, 30]
        var element0 = taken.GetElementAt(0);
        var element1 = taken.GetElementAt(1);
        var element2 = taken.GetElementAt(2);

        element0.Evaluate().Should().Be(PineValue.Blob([10]));
        element1.Evaluate().Should().Be(PineValue.Blob([20]));
        element2.Evaluate().Should().Be(PineValue.Blob([30]));
    }

    [Fact]
    public void GetElementAt_with_skip_and_take()
    {
        var originalValue =
            PineValue.List(
                [
                PineValue.Blob([10]),
                PineValue.Blob([20]),
                PineValue.Blob([30]),
                PineValue.Blob([40]),
                PineValue.Blob([50]),
                PineValue.Blob([60])
                ]);

        var inProcess = PineValueInProcess.Create(originalValue);
        var skipped = PineValueInProcess.Skip(1, inProcess);
        var taken = PineValueInProcess.Take(3, skipped);

        // After skip(1).take(3), the slice is [20, 30, 40]
        var element0 = taken.GetElementAt(0);
        var element1 = taken.GetElementAt(1);
        var element2 = taken.GetElementAt(2);

        element0.Evaluate().Should().Be(PineValue.Blob([20]));
        element1.Evaluate().Should().Be(PineValue.Blob([30]));
        element2.Evaluate().Should().Be(PineValue.Blob([40]));
    }

    [Fact]
    public void GetElementAt_with_multiple_chained_skips()
    {
        var originalValue =
            PineValue.List(
                [.. Enumerable.Range(0, 20).Select(i => PineValue.Blob([(byte)i]))]);

        var inProcess = PineValueInProcess.Create(originalValue);
        var skipped = PineValueInProcess.Skip(3, inProcess);
        skipped = PineValueInProcess.Skip(2, skipped);
        skipped = PineValueInProcess.Skip(1, skipped);

        // Total skip is 6, so slice starts at element 6
        var element0 = skipped.GetElementAt(0);
        var element1 = skipped.GetElementAt(1);
        var element2 = skipped.GetElementAt(2);

        element0.Evaluate().Should().Be(PineValue.Blob([6]));
        element1.Evaluate().Should().Be(PineValue.Blob([7]));
        element2.Evaluate().Should().Be(PineValue.Blob([8]));
    }

    [Fact]
    public void GetElementAt_out_of_bounds_returns_empty()
    {
        var originalValue =
            PineValue.List(
                [
                PineValue.Blob([10]),
                PineValue.Blob([20])
                ]);

        var inProcess = PineValueInProcess.Create(originalValue);

        var element10 = inProcess.GetElementAt(10);

        PineValueInProcess.AreEqual(element10, PineValue.EmptyList).Should().BeTrue();
    }

    [Fact]
    public void GetElementAt_out_of_bounds_on_blob_returns_empty_blob()
    {
        var originalValue = PineValue.Blob([10, 20]);
        var inProcess = PineValueInProcess.Create(originalValue);

        var element10 = inProcess.GetElementAt(10);

        element10.Evaluate().Should().Be(PineValue.EmptyBlob);
    }

    [Fact]
    public void GetElementAt_with_negative_index_treats_as_zero()
    {
        var originalValue =
            PineValue.List(
                [
                PineValue.Blob([10]),
                PineValue.Blob([20]),
                PineValue.Blob([30])
                ]);

        var inProcess = PineValueInProcess.Create(originalValue);

        var element = inProcess.GetElementAt(-5);

        element.Evaluate().Should().Be(PineValue.Blob([10]));
    }

    [Fact]
    public void AreEqual_with_PineValue_same_blob_returns_true()
    {
        var pineValue = PineValue.Blob([1, 2, 3]);
        var inProcess = PineValueInProcess.Create(pineValue);

        var result = PineValueInProcess.AreEqual(inProcess, pineValue);

        result.Should().BeTrue();
    }

    [Fact]
    public void AreEqual_with_PineValue_same_list_returns_true()
    {
        var pineValue =
            PineValue.List([PineValue.Blob([1]), PineValue.Blob([2])]);

        var inProcess =
            PineValueInProcess.Create(pineValue);

        var result = PineValueInProcess.AreEqual(inProcess, pineValue);

        result.Should().BeTrue();
    }

    [Fact]
    public void AreEqual_with_PineValue_different_blobs_returns_false()
    {
        var inProcess =
            PineValueInProcess.Create(
                PineValue.Blob([1, 2, 3]));

        var pineValue = PineValue.Blob([4, 5, 6]);

        var result = PineValueInProcess.AreEqual(inProcess, pineValue);

        result.Should().BeFalse();
    }

    [Fact]
    public void AreEqual_with_PineValue_list_vs_blob_returns_false()
    {
        var inProcess =
            PineValueInProcess.Create(
                PineValue.List([PineValue.Blob([1])]));

        var pineValue = PineValue.Blob([1]);

        var result = PineValueInProcess.AreEqual(inProcess, pineValue);

        result.Should().BeFalse();
    }

    [Fact]
    public void AreEqual_with_PineValue_unevaluated_list_matches()
    {
        var items =
            new List<PineValueInProcess>
            {
                PineValueInProcess.Create(PineValue.Blob([1])),
                PineValueInProcess.Create(PineValue.Blob([2]))
            };

        var inProcess = PineValueInProcess.CreateList(items);
        var pineValue = PineValue.List([PineValue.Blob([1]), PineValue.Blob([2])]);

        var result = PineValueInProcess.AreEqual(inProcess, pineValue);

        result.Should().BeTrue();
    }

    [Fact]
    public void AreEqual_with_PineValue_unevaluated_list_different_items()
    {
        var items1 = new List<PineValueInProcess> { PineValueInProcess.Create(PineValue.Blob([1])) };
        var inProcess = PineValueInProcess.CreateList(items1);
        var pineValue = PineValue.List([PineValue.Blob([2])]);

        var result = PineValueInProcess.AreEqual(inProcess, pineValue);

        result.Should().BeFalse();
    }

    [Fact]
    public void AreEqual_with_PineValue_unevaluated_list_different_length()
    {
        var items1 =
            new List<PineValueInProcess>
            {
                PineValueInProcess.Create(PineValue.Blob([1])),
                PineValueInProcess.Create(PineValue.Blob([2]))
            };

        var inProcess = PineValueInProcess.CreateList(items1);
        var pineValue = PineValue.List([PineValue.Blob([1])]);

        var result = PineValueInProcess.AreEqual(inProcess, pineValue);

        result.Should().BeFalse();
    }

    [Fact]
    public void AreEqual_with_PineValue_empty_values()
    {
        var emptyListInProcess = PineValueInProcess.Create(PineValue.EmptyList);
        var emptyBlobInProcess = PineValueInProcess.Create(PineValue.EmptyBlob);

        var result1 = PineValueInProcess.AreEqual(emptyListInProcess, PineValue.EmptyList);
        var result2 = PineValueInProcess.AreEqual(emptyBlobInProcess, PineValue.EmptyBlob);
        var result3 = PineValueInProcess.AreEqual(emptyListInProcess, PineValue.EmptyBlob);

        result1.Should().BeTrue();
        result2.Should().BeTrue();
        result3.Should().BeFalse();
    }

    [Fact]
    public void Equals_infix_operator_throws_exception()
    {
        // To avoid accidental use of (expensive) equality checks, make noise on invocation of default 'Equals'

        var instanceA = PineValueInProcess.Create(PineValue.EmptyList);

        var instanceB = PineValueInProcess.Create(PineValue.EmptyList);

        Func<bool> action = () => instanceA == instanceB;

        action.Should().Throw<InvalidOperationException>();
    }

    [Fact]
    public void Nested_list_construction_without_evaluating_parent()
    {
        // Test that we can build nested lists without computing hash codes for intermediate values
        var innerItem1 = PineValueInProcess.Create(PineValue.Blob([1, 2, 3]));
        var innerItem2 = PineValueInProcess.Create(PineValue.Blob([4, 5, 6]));

        var innerList = PineValueInProcess.CreateList([innerItem1, innerItem2]);

        // Create a list containing the inner list without evaluating it
        var outerList = PineValueInProcess.CreateList([innerList]);

        // Verify that the inner list has not been evaluated yet
        innerList.EvaluatedOrNull.Should().BeNull("Inner list should not be evaluated yet");

        // Now evaluate the outer list
        var evaluated = outerList.Evaluate();

        // Verify the structure is correct
        var expected =
            PineValue.List(
                [
                PineValue.List(
                    [
                    PineValue.Blob([1, 2, 3]),
                    PineValue.Blob([4, 5, 6])
                    ])
                ]);

        evaluated.Should().Be(expected);
    }

    [Fact]
    public void Deeply_nested_list_construction()
    {
        // Test multiple levels of nesting
        var leaf1 = PineValueInProcess.Create(PineValue.Blob([1]));
        var leaf2 = PineValueInProcess.Create(PineValue.Blob([2]));
        var leaf3 = PineValueInProcess.Create(PineValue.Blob([3]));

        var level1a = PineValueInProcess.CreateList([leaf1, leaf2]);
        var level1b = PineValueInProcess.CreateList([leaf3]);

        var level2 = PineValueInProcess.CreateList([level1a, level1b]);

        var level3 = PineValueInProcess.CreateList([level2]);

        // None of the intermediate lists should be evaluated
        level1a.EvaluatedOrNull.Should().BeNull();
        level1b.EvaluatedOrNull.Should().BeNull();
        level2.EvaluatedOrNull.Should().BeNull();

        // Evaluate only the top-level list
        var evaluated = level3.Evaluate();

        var expected =
            PineValue.List(
                [
                PineValue.List(
                    [
                    PineValue.List([PineValue.Blob([1]), PineValue.Blob([2])]),
                    PineValue.List([PineValue.Blob([3])])
                    ])
                ]);

        evaluated.Should().Be(expected);
    }

    [Fact]
    public void Nested_list_with_operations()
    {
        // Test that operations like Skip/Take work with nested lists
        var innerItem1 = PineValueInProcess.Create(PineValue.Blob([1]));
        var innerItem2 = PineValueInProcess.Create(PineValue.Blob([2]));
        var innerItem3 = PineValueInProcess.Create(PineValue.Blob([3]));

        var innerList = PineValueInProcess.CreateList([innerItem1, innerItem2, innerItem3]);

        var outerList = PineValueInProcess.CreateList([innerList]);

        // Get the first element (which is the inner list)
        var firstElement = outerList.GetElementAt(0);

        // The first element should be the evaluated inner list
        var expectedInner =
            PineValue.List(
                [
                PineValue.Blob([1]),
                PineValue.Blob([2]),
                PineValue.Blob([3])
                ]);

        firstElement.Evaluate().Should().Be(expectedInner);
    }

    [Fact]
    public void GetElementAt_returns_PineValueInProcess_without_forcing_evaluation()
    {
        // Test that GetElementAt returns PineValueInProcess without evaluating the element
        var innerItem1 = PineValueInProcess.Create(PineValue.Blob([1, 2, 3]));
        var innerItem2 = PineValueInProcess.Create(PineValue.Blob([4, 5, 6]));

        var list = PineValueInProcess.CreateList([innerItem1, innerItem2]);

        // Get the first element - should not trigger evaluation
        var firstElement = list.GetElementAt(0);

        // Verify the element hasn't been evaluated yet
        firstElement.EvaluatedOrNull.Should().NotBeNull("Item was already evaluated when created");

        // But when we do evaluate it, we get the right value
        firstElement.Evaluate().Should().Be(PineValue.Blob([1, 2, 3]));
    }

    [Fact]
    public void GetElementAt_on_nested_lists_defers_evaluation()
    {
        // Test that getting an element from a nested list doesn't force evaluation of the inner list
        var innerItem1 = PineValueInProcess.Create(PineValue.Blob([1]));
        var innerItem2 = PineValueInProcess.Create(PineValue.Blob([2]));

        var innerList = PineValueInProcess.CreateList([innerItem1, innerItem2]);

        var outerList = PineValueInProcess.CreateList([innerList]);

        // Get the first element (the inner list) - should not trigger evaluation of the inner list
        var retrievedInnerList = outerList.GetElementAt(0);

        // The inner list should not have been evaluated yet
        retrievedInnerList.EvaluatedOrNull.Should().BeNull("Inner list should not be evaluated until needed");

        // Verify the structure is correct when we do evaluate
        var evaluated = retrievedInnerList.Evaluate();
        var expected = PineValue.List([PineValue.Blob([1]), PineValue.Blob([2])]);
        evaluated.Should().Be(expected);
    }

    [Fact]
    public void SliceSkipVarEqualConst_blob_matches_with_zero_skip()
    {
        var value = PineValueInProcess.Create(PineValue.Blob([1, 2, 3, 4, 5]));
        var literal = PineValue.Blob([1, 2, 3]);

        value.SliceSkipVarEqualConst(0, literal).Should().BeTrue();
    }

    [Fact]
    public void SliceSkipVarEqualConst_blob_matches_with_skip_two()
    {
        var value = PineValueInProcess.Create(PineValue.Blob([1, 2, 3, 4, 5]));
        var literal = PineValue.Blob([3, 4]);

        value.SliceSkipVarEqualConst(2, literal).Should().BeTrue();
    }

    [Fact]
    public void SliceSkipVarEqualConst_blob_does_not_match()
    {
        var value = PineValueInProcess.Create(PineValue.Blob([1, 2, 3, 4, 5]));
        var literal = PineValue.Blob([2, 3, 4]);

        value.SliceSkipVarEqualConst(0, literal).Should().BeFalse();
    }

    [Fact]
    public void SliceSkipVarEqualConst_blob_skip_beyond_length()
    {
        var value = PineValueInProcess.Create(PineValue.Blob([1, 2, 3]));
        var literal = PineValue.Blob([4, 5]);

        value.SliceSkipVarEqualConst(10, literal).Should().BeFalse();
    }

    [Fact]
    public void SliceSkipVarEqualConst_blob_literal_longer_than_remaining()
    {
        var value = PineValueInProcess.Create(PineValue.Blob([1, 2, 3, 4, 5]));
        var literal = PineValue.Blob([4, 5, 6]);

        value.SliceSkipVarEqualConst(3, literal).Should().BeFalse();
    }

    [Fact]
    public void SliceSkipVarEqualConst_list_matches_with_zero_skip()
    {
        var value =
            PineValueInProcess.Create(
                PineValue.List(
                    [
                    PineValue.Blob([1]),
                    PineValue.Blob([2]),
                    PineValue.Blob([3]),
                    PineValue.Blob([4])
                    ]));

        var literal = PineValue.List([PineValue.Blob([1]), PineValue.Blob([2])]);

        value.SliceSkipVarEqualConst(0, literal).Should().BeTrue();
    }

    [Fact]
    public void SliceSkipVarEqualConst_list_matches_with_skip_one()
    {
        var value =
            PineValueInProcess.Create(
                PineValue.List(
                    [
                    PineValue.Blob([1]),
                    PineValue.Blob([2]),
                    PineValue.Blob([3]),
                    PineValue.Blob([4])
                    ]));

        var literal = PineValue.List([PineValue.Blob([2]), PineValue.Blob([3])]);

        value.SliceSkipVarEqualConst(1, literal).Should().BeTrue();
    }

    [Fact]
    public void SliceSkipVarEqualConst_list_does_not_match()
    {
        var value =
            PineValueInProcess.Create(
                PineValue.List(
                    [
                    PineValue.Blob([1]),
                    PineValue.Blob([2]),
                    PineValue.Blob([3])
                    ]));

        var literal = PineValue.List([PineValue.Blob([2]), PineValue.Blob([4])]);

        value.SliceSkipVarEqualConst(1, literal).Should().BeFalse();
    }

    [Fact]
    public void SliceSkipVarEqualConst_list_empty_literal_matches_with_valid_skip()
    {
        var value =
            PineValueInProcess.Create(
                PineValue.List(
                    [
                    PineValue.Blob([1]),
                    PineValue.Blob([2])
                    ]));

        var literal = PineValue.EmptyList;

        value.SliceSkipVarEqualConst(0, literal).Should().BeTrue();
        value.SliceSkipVarEqualConst(5, literal).Should().BeFalse();
    }

    [Fact]
    public void SliceSkipVarEqualConst_list_skip_beyond_length()
    {
        var value =
            PineValueInProcess.Create(
                PineValue.List([PineValue.Blob([1]), PineValue.Blob([2])]));

        var literal = PineValue.List([PineValue.Blob([3])]);

        value.SliceSkipVarEqualConst(10, literal).Should().BeFalse();
    }

    [Fact]
    public void SliceSkipVarEqualConst_type_mismatch_blob_vs_list()
    {
        var value = PineValueInProcess.Create(PineValue.Blob([1, 2, 3]));
        var literal = PineValue.List([PineValue.Blob([1])]);

        value.SliceSkipVarEqualConst(0, literal).Should().BeFalse();
    }

    [Fact]
    public void SliceSkipVarEqualConst_type_mismatch_list_vs_blob()
    {
        var value =
            PineValueInProcess.Create(
                PineValue.List(
                    [
                    PineValue.Blob([1]),
                    PineValue.Blob([2])
                    ]));

        var literal = PineValue.Blob([1, 2]);

        value.SliceSkipVarEqualConst(0, literal).Should().BeFalse();
    }

    [Fact]
    public void SliceSkipVarEqualConst_with_skip_operation()
    {
        var originalValue = PineValue.Blob([1, 2, 3, 4, 5, 6, 7, 8]);
        var value = PineValueInProcess.Create(originalValue);
        var skipped = PineValueInProcess.Skip(2, value);

        // After skip(2), the blob is [3, 4, 5, 6, 7, 8]
        // Check if the slice after skipping 2 equals [5, 6]
        var literal = PineValue.Blob([5, 6]);

        skipped.SliceSkipVarEqualConst(2, literal).Should().BeTrue();
    }

    [Fact]
    public void SliceSkipVarEqualConst_with_take_operation()
    {
        var originalValue = PineValue.Blob([1, 2, 3, 4, 5, 6, 7, 8]);
        var value = PineValueInProcess.Create(originalValue);
        var taken = PineValueInProcess.Take(5, value);

        // After take(5), the blob is [1, 2, 3, 4, 5]
        // Check if the slice after skipping 2 equals [3, 4]
        var literal = PineValue.Blob([3, 4]);

        taken.SliceSkipVarEqualConst(2, literal).Should().BeTrue();
    }

    [Fact]
    public void SliceSkipVarEqualConst_with_skip_and_take()
    {
        var originalValue =
            PineValue.List(
                [
                PineValue.Blob([1]),
                PineValue.Blob([2]),
                PineValue.Blob([3]),
                PineValue.Blob([4]),
                PineValue.Blob([5]),
                PineValue.Blob([6])
                ]);

        var value = PineValueInProcess.Create(originalValue);
        var skipped = PineValueInProcess.Skip(1, value);
        var taken = PineValueInProcess.Take(4, skipped);

        // After skip(1).take(4), the list is [2, 3, 4, 5]
        // Check if the slice after skipping 2 equals [4, 5]
        var literal = PineValue.List([PineValue.Blob([4]), PineValue.Blob([5])]);

        taken.SliceSkipVarEqualConst(2, literal).Should().BeTrue();
    }

    [Fact]
    public void SliceSkipVarEqualConst_with_unevaluated_list()
    {
        var items =
            new List<PineValueInProcess>
            {
                PineValueInProcess.Create(PineValue.Blob([10])),
                PineValueInProcess.Create(PineValue.Blob([20])),
                PineValueInProcess.Create(PineValue.Blob([30])),
                PineValueInProcess.Create(PineValue.Blob([40]))
            };

        var value = PineValueInProcess.CreateList(items);

        // Check if the slice after skipping 1 equals [20, 30]
        var literal = PineValue.List([PineValue.Blob([20]), PineValue.Blob([30])]);

        value.SliceSkipVarEqualConst(1, literal).Should().BeTrue();
    }

    [Fact]
    public void SliceSkipVarEqualConst_blob_exact_match_at_end()
    {
        var value = PineValueInProcess.Create(PineValue.Blob([1, 2, 3, 4, 5]));
        var literal = PineValue.Blob([4, 5]);

        value.SliceSkipVarEqualConst(3, literal).Should().BeTrue();
    }

    [Fact]
    public void SliceSkipVarEqualConst_list_exact_match_at_end()
    {
        var value =
            PineValueInProcess.Create(
                PineValue.List(
                    [
                    PineValue.Blob([1]),
                    PineValue.Blob([2]),
                    PineValue.Blob([3])
                    ]));

        var literal = PineValue.List([PineValue.Blob([3])]);

        value.SliceSkipVarEqualConst(2, literal).Should().BeTrue();
    }

    [Fact]
    public void SliceSkipVarEqualConst_single_byte_match()
    {
        var value = PineValueInProcess.Create(PineValue.Blob([10, 20, 30, 40]));
        var literal = PineValue.Blob([30]);

        value.SliceSkipVarEqualConst(2, literal).Should().BeTrue();
    }

    [Fact]
    public void SliceSkipVarEqualConst_single_element_list_match()
    {
        var value =
            PineValueInProcess.Create(
                PineValue.List(
                    [
                    PineValue.Blob([10]),
                    PineValue.Blob([20]),
                    PineValue.Blob([30])
                    ]));

        var literal = PineValue.List([PineValue.Blob([20])]);

        value.SliceSkipVarEqualConst(1, literal).Should().BeTrue();
    }

    private static void VerifyConsistencyOfDerivedProperties(PineValueInProcess inProcess)
    {
        var isList = inProcess.IsList();
        var isBlob = inProcess.IsBlob();
        var length = inProcess.GetLength();

        var evaluated = inProcess.Evaluate();

        // IsList and IsBlob should be mutually exclusive
        (isList ^ isBlob).Should().BeTrue(
            "A PineValueInProcess must be either a list or a blob.");

        // Verify the type checks match the evaluated result
        switch (evaluated)
        {
            case PineValue.ListValue listValue:
                isList.Should().BeTrue(
                    "Evaluated value is a list, so IsList should be true.");

                isBlob.Should().BeFalse(
                    "Evaluated value is a list, so IsBlob should be false.");

                length.Should().Be(
                    listValue.Items.Length,
                    "Length should match the number of items in the list.");

                break;

            case PineValue.BlobValue blobValue:
                isBlob.Should().BeTrue(
                    "Evaluated value is a blob, so IsBlob should be true.");

                isList.Should().BeFalse(
                    "Evaluated value is a blob, so IsList should be false.");

                length.Should().Be(
                    blobValue.Bytes.Length,
                    "Length should match the number of bytes in the blob.");

                break;

            default:
                throw new NotImplementedException(
                    "Unexpected PineValue type: " + evaluated.GetType().FullName);
        }

        // Verify that GetLength matches the kernel function's length
        var expectedLength = BuiltinFunctionSpecialized.length_as_int(evaluated);

        length.Should().Be(
            expectedLength,
            "GetLength should match BuiltinFunctionSpecialized.length_as_int");
    }
}

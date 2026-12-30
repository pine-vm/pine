using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Encodings;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using System;
using Xunit;

namespace Pine.Core.Tests.Runtime.IntermediateVM;

public class StackFrameInputTests
{
    [Fact]
    public void FromEnvironmentValue_defers_argument_evaluation()
    {
        var left = PineValue.Blob(new byte[16]);
        var right = PineValue.Blob(new byte[16]);

        var deferredEnvironment =
            PineValueInProcess.ConcatBinary(
                PineValueInProcess.Create(left),
                PineValueInProcess.Create(right));

        deferredEnvironment.EvaluatedOrNull.Should().BeNull();

        var input =
            StackFrameInput.FromEnvironmentValue(
                deferredEnvironment,
                StaticFunctionInterface.Generic);

        deferredEnvironment.EvaluatedOrNull.Should().BeNull();

        input.EvaluatedArguments[0].Should().Be(
            BuiltinFunction.concat(PineValue.List([left, right])));

        deferredEnvironment.EvaluatedOrNull.Should().NotBeNull();
    }

    [Fact]
    public void Probing_with_an_immutable_list_range_needs_no_materialized_suffix()
    {
        var items =
            new PineValue[] { PineValue.EmptyBlob, PineValue.EmptyList, PineValue.Blob([4]), PineValue.Blob([7]) };

        var source = PineValueInProcess.Create(PineValue.List(items));
        var cache = new ConcurrentInvocationCache();
        var buffered = new BufferedInvocationCacheAccess(cache);
        var expression = PineValue.Blob([10]);
        var stored = StackFrameInput.GenericFromEnvironmentValue(PineValue.List(items[1..3]));
        cache.TryAdd(new(expression, stored), PineValue.EmptyBlob).Should().BeTrue();
        var slice = PineValueInProcess.Take(2, PineValueInProcess.Skip(1, source));
        var probe = StackFrameInput.FromArguments(StaticFunctionInterface.Generic, [slice]);

        buffered.TryGet(new(expression, probe), out var value).Should().BeTrue();
        value.Should().Be(PineValue.EmptyBlob);
        probe.Equals(stored).Should().BeTrue();
        slice.EvaluatedOrNull.Should().BeNull();

        var suffix = PineValueInProcess.Skip(2, source);
        var miss = StackFrameInput.FromArguments(StaticFunctionInterface.Generic, [suffix]);
        buffered.TryGet(new(expression, miss), out _).Should().BeFalse();
        suffix.EvaluatedOrNull.Should().BeNull();
        buffered.TryAdd(new(expression, miss), PineValue.EmptyList).Should().BeTrue();
        suffix.EvaluatedOrNull.Should().Be(PineValue.List(items[2..]));
    }

    [Fact]
    public void Nested_constructor_and_blob_range_probes_allocate_no_concrete_values()
    {
        var bytes = new byte[48];

        for (var i = 0; i < bytes.Length; i++)
            bytes[i] = (byte)i;

        var source = PineValueInProcess.Create(PineValue.Blob(bytes));
        var slice = PineValueInProcess.Take(23, PineValueInProcess.Skip(3, source));
        var singleton = PineValueInProcess.CreateList1(slice);
        var pair = PineValueInProcess.CreateList2(singleton, PineValueInProcess.EmptyList);
        var argument = PineValueInProcess.CreateList([pair, singleton, slice]);

        var concreteSlice = PineValue.Blob(bytes[3..26]);
        var concreteSingleton = PineValue.List([concreteSlice]);
        var concretePair = PineValue.List([concreteSingleton, PineValue.EmptyList]);
        var concrete = PineValue.List([concretePair, concreteSingleton, concreteSlice]);

        var expected = concrete.GetHashCode();
        argument.InvocationArgumentHash().Should().Be(expected);

        var before = GC.GetAllocatedBytesForCurrentThread();
        var actual = argument.InvocationArgumentHash();
        var allocated = GC.GetAllocatedBytesForCurrentThread() - before;

        actual.Should().Be(expected);
        allocated.Should().Be(0);

        var cache = new ConcurrentInvocationCache();
        var expression = PineValue.Blob([10]);
        var stored = StackFrameInput.GenericFromEnvironmentValue(concrete);
        cache.TryAdd(new(expression, stored), PineValue.EmptyBlob).Should().BeTrue();
        var probe = StackFrameInput.FromArguments(StaticFunctionInterface.Generic, [argument]);
        cache.TryGet(new(expression, probe), out var result).Should().BeTrue();
        result.Should().Be(PineValue.EmptyBlob);
        probe.GetHashCode().Should().Be(stored.GetHashCode());
        argument.EvaluatedOrNull.Should().BeNull();
        pair.EvaluatedOrNull.Should().BeNull();
        singleton.EvaluatedOrNull.Should().BeNull();
        slice.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void A_probe_miss_keeps_list_arguments_lazy_until_publication()
    {
        var cache = new ConcurrentInvocationCache();
        var expression = PineValue.Blob([10]);
        var argument = PineValueInProcess.CreateList2(PineValueInProcess.EmptyList, PineValueInProcess.EmptyBlob);
        var input = StackFrameInput.FromArguments(StaticFunctionInterface.Generic, [argument]);

        cache.TryGet(new(expression, input), out _).Should().BeFalse();
        argument.EvaluatedOrNull.Should().BeNull();

        cache.TryAdd(new(expression, input), PineValue.EmptyList).Should().BeTrue();
        var expected = PineValue.List([PineValue.EmptyList, PineValue.EmptyBlob]);
        argument.EvaluatedOrNull.Should().Be(expected);
        var concrete = StackFrameInput.GenericFromEnvironmentValue(expected);
        cache.TryGet(new(expression, concrete), out _).Should().BeTrue();
    }

    [Fact]
    public void Hashing_exhausted_ranges_distinguishes_empty_blobs_and_lists()
    {
        var blob = PineValueInProcess.Create(PineValue.Blob(new byte[48]));
        var list = PineValueInProcess.Create(PineValue.List([PineValue.EmptyBlob, PineValue.EmptyList]));
        var bytes = PineValueInProcess.Skip(int.MaxValue, PineValueInProcess.Skip(2, blob));
        var items = PineValueInProcess.Skip(int.MaxValue, list);
        var pair = PineValueInProcess.CreateList2(bytes, items);
        var expected = PineValue.List([PineValue.EmptyBlob, PineValue.EmptyList]);

        pair.InvocationArgumentHash().Should().Be(expected.GetHashCode());
        PineValueInProcess.AreEqual(pair, expected).Should().BeTrue();
        pair.EvaluatedOrNull.Should().BeNull();
        bytes.EvaluatedOrNull.Should().BeNull();
        items.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void Shared_subtrees_do_not_require_hashing_the_expanded_tree()
    {
        var value = PineValueInProcess.EmptyBlob;

        for (var i = 0; i < 40; i++)
            value = PineValueInProcess.CreateList2(value, value);

        var hash = value.InvocationArgumentHash();
        hash.Should().Be(value.Evaluate().GetHashCode());
    }

    [Fact]
    public void Equivalent_inputs_have_equal_hash_codes_and_values()
    {
        var parameters = StaticFunctionInterface.FromPathsSorted([[0], [1]]);

        var first =
            StackFrameInput.FromEnvironmentValue(
                PineValue.List([PineValue.Blob([1]), PineValue.Blob([2])]),
                parameters);

        var second =
            StackFrameInput.FromArguments(
                parameters,
                [
                PineValueInProcess.Create(PineValue.Blob([1])),
                PineValueInProcess.Create(PineValue.Blob([2])),
                ]);

        first.GetHashCode().Should().Be(second.GetHashCode());
        first.Equals(second).Should().BeTrue();
    }

    [Fact]
    public void Eliminated_environment_inputs_participate_in_memory_and_persistent_cache_keys()
    {
        var parameters = StaticFunctionInterface.FromPathsSorted([[1]]);

        var firstConstraint =
            PineValueClass.Create([new([0], IntegerEncoding.EncodeSignedInteger(7))]);

        var secondConstraint =
            PineValueClass.Create([new([0], IntegerEncoding.EncodeSignedInteger(100))]);

        var argument = PineValueInProcess.Create(IntegerEncoding.EncodeSignedInteger(10));
        var first = StackFrameInput.FromArguments(parameters, [argument], firstConstraint);
        var second = StackFrameInput.FromArguments(parameters, [argument], secondConstraint);

        var equivalent =
            StackFrameInput.FromEnvironmentValue(
                PineValue.List([IntegerEncoding.EncodeSignedInteger(7), argument.Evaluate()]),
                parameters,
                firstConstraint);

        var hashes = new StackFrameInputHash();

        first.Should().NotBe(second);
        first.Should().Be(equivalent);

        Convert.ToHexString(hashes.ComposeHashBytes(first).HashBytes.Span).Should()
            .NotBe(Convert.ToHexString(hashes.ComposeHashBytes(second).HashBytes.Span))
            .And.Be(Convert.ToHexString(hashes.ComposeHashBytes(equivalent).HashBytes.Span));

        first.ToValueClass().TryGetValue([0]).Should().Be(IntegerEncoding.EncodeSignedInteger(7));
    }
}

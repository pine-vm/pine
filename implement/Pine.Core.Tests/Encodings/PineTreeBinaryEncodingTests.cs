using AwesomeAssertions;
using Pine.Core.Addressing;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using System;
using System.Buffers.Binary;
using System.Collections.Frozen;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using Xunit;

using DecodeError = Pine.Core.Encodings.PineTreeBinaryEncoding.DecodeError;

namespace Pine.Core.Tests.Encodings;

/// <summary>
/// Regression tests for <see cref="PineTreeBinaryEncoding"/> intended to lock down
/// the on-the-wire format and observable behaviour, so that future refactors (or migration
/// to a more generalized implementation) can be validated against the existing format.
///
/// The tests cover four aspects:
///   1. The constants of the public API (tag identifiers, tag size).
///   2. The exact byte layout of the encoded form for representative small inputs
///      (header layout, big-endian length encoding, padding bytes, definition indices).
///   3. Round-trip equality across a broad variety of inputs (empty, deeply nested,
///      mixed, large, all byte values, sharing of components, etc.) along with the
///      decode-time interning behaviour.
///   4. Decode-only external references and caller-controlled Eval entries.
/// </summary>
public class PineTreeBinaryEncodingTests
{
    [Fact]
    public void Reuses_components()
    {
        var largeComponent =
            StringEncoding.ValueFromString(
                "building a value of size large enough so that non-duplicate encoding would become obvious");

        var compositionAlfa =
            PineValue.List(
                PineValue.List(
                    IntegerEncoding.EncodeSignedInteger(71),
                    largeComponent),
                PineValue.List(
                    IntegerEncoding.EncodeSignedInteger(91)));

        var compositionBeta =
            PineValue.List(
                PineValue.List(
                    IntegerEncoding.EncodeSignedInteger(71),
                    largeComponent),
                PineValue.List(
                    IntegerEncoding.EncodeSignedInteger(91),
                    largeComponent),
                largeComponent);

        using var compositionAlfaEncodedBytes = new MemoryStream();

        PineTreeBinaryEncoding.Encode(compositionAlfaEncodedBytes, compositionAlfa);

        compositionAlfaEncodedBytes.Seek(
            offset: 0,
            SeekOrigin.Begin);

        var reproducedAlfa =
            DecodeRootExpectingOk(compositionAlfaEncodedBytes.ToArray());

        using var compositionBetaEncodedBytes = new MemoryStream();

        PineTreeBinaryEncoding.Encode(compositionBetaEncodedBytes, compositionBeta);

        compositionBetaEncodedBytes.Seek(
            offset: 0,
            SeekOrigin.Begin);

        var reproducedBeta =
            DecodeRootExpectingOk(compositionBetaEncodedBytes.ToArray());

        reproducedAlfa.Should().Be(compositionAlfa);

        reproducedBeta.Should().Be(compositionBeta);

        compositionBetaEncodedBytes.Length.Should().BeLessThan(compositionAlfaEncodedBytes.Length * 2);
    }

    [Fact]
    public void Roundtrips()
    {
        IReadOnlyList<PineValue> testCases =
            [
            PineValue.EmptyBlob,
            PineValue.EmptyList,

            PineValue.List(PineValue.EmptyList),

            PineValue.List(PineValue.EmptyBlob),

            PineValue.List(
                PineValue.EmptyList,
                PineValue.EmptyList),

            PineValue.List(
                PineValue.EmptyList,
                PineValue.EmptyBlob),

            IntegerEncoding.EncodeSignedInteger(71),
            IntegerEncoding.EncodeSignedInteger(4171),

            PineValue.List(
                IntegerEncoding.EncodeSignedInteger(71),
                IntegerEncoding.EncodeSignedInteger(4171),
                IntegerEncoding.EncodeSignedInteger(134171),
                IntegerEncoding.EncodeSignedInteger(43134171),
                IntegerEncoding.EncodeSignedInteger(8143134171)),

            PineValue.List(
                IntegerEncoding.EncodeSignedInteger(71),
                IntegerEncoding.EncodeSignedInteger(131),
                IntegerEncoding.EncodeSignedInteger(71)),

            PineValue.List(
                IntegerEncoding.EncodeSignedInteger(47),
                IntegerEncoding.EncodeSignedInteger(71),
                IntegerEncoding.EncodeSignedInteger(131),
                IntegerEncoding.EncodeSignedInteger(71),
                IntegerEncoding.EncodeSignedInteger(47)),

            PineValue.List(
                IntegerEncoding.EncodeSignedInteger(47),
                PineValue.List(
                    IntegerEncoding.EncodeSignedInteger(71)),
                IntegerEncoding.EncodeSignedInteger(19),
                PineValue.List(
                    IntegerEncoding.EncodeSignedInteger(71))),

            PineValue.List(
                IntegerEncoding.EncodeSignedInteger(47),
                PineValue.List(
                    IntegerEncoding.EncodeSignedInteger(43)),
                PineValue.List(
                    IntegerEncoding.EncodeSignedInteger(91)),
                IntegerEncoding.EncodeSignedInteger(21),
                PineValue.List(
                    IntegerEncoding.EncodeSignedInteger(91)),
                PineValue.List(
                    IntegerEncoding.EncodeSignedInteger(43))),

            Pine.PineVM.PopularExpression.BuildPopularValueDictionary().Values
            .OfType<PineValue.ListValue>()
            .OrderByDescending(l => l.NodesCount)
            .First()
            ];

        for (var i = 0; i < testCases.Count; i++)
        {
            var testCase = testCases[i];

            try
            {
                using var encodedStream = new MemoryStream();

                PineTreeBinaryEncoding.Encode(encodedStream, testCase);

                var encodedFlat = encodedStream.ToArray();

                var decoded =
                    DecodeRootExpectingOk(encodedFlat);

                decoded.Should().Be(testCase);
            }
            catch (Exception ex)
            {
                throw new Exception(
                    "Failed for test case [" + i + "] (" + testCase + ")",
                    innerException: ex);
            }
        }
    }

    /* ------------------------------------------------------------------ */
    /*  Compact wire format                                                */
    /* ------------------------------------------------------------------ */

    [Fact]
    public void Compact_headers_and_fixed_blobs_have_exact_big_endian_bytes()
    {
        PineTreeBinaryEncoding.TagSize.Should().Be(1);
        PineTreeBinaryEncoding.HeaderSize.Should().Be(4);
        PineTreeBinaryEncoding.ReferenceExternal256Length.Should().Be(32);

        EncodeToBytes(PineValue.EmptyList).Should().Equal([3, 0, 0, 0]);
        EncodeToBytes(PineValue.EmptyBlob).Should().Equal([1, 0, 0, 0]);
        EncodeToBytes(PineValue.Blob([0xff])).Should().Equal([9, 0xff, 0, 0]);
        EncodeToBytes(PineValue.Blob([0xff, 0x80])).Should().Equal([10, 0xff, 0x80, 0]);
        EncodeToBytes(PineValue.Blob([0, 0x80, 0xff])).Should().Equal([11, 0, 0x80, 0xff]);
        EncodeToBytes(PineValue.Blob([1, 2, 3, 4])).Should().Equal([1, 0, 0, 4, 1, 2, 3, 4]);
        EncodeToBytes(PineValue.Blob([1, 2, 3, 4, 5])).Should().Equal([1, 0, 0, 5, 1, 2, 3, 4, 5, 0, 0, 0]);

        EncodeToBytes(PineValue.Blob(new byte[0x010203]))[..4].Should().Equal([1, 1, 2, 3]);

        EncodeToBytes(PineValue.List(Enumerable.Repeat<PineValue>(PineValue.EmptyList, 0x0102).ToArray()))[..4]
            .Should().Equal([3, 0, 1, 2]);
    }

    [Fact]
    public void First_definition_wins_ties_and_references_do_not_consume_slots()
    {
        var first = PineValue.Blob([0x42]);
        var second = PineValue.Blob([1, 2, 3]);

        var value =
            PineValue.List(
                first,
                first,
                PineValue.EmptyList,
                PineValue.EmptyList,
                PineValue.EmptyBlob,
                PineValue.EmptyBlob,
                second,
                second);

        var bytes = EncodeToBytes(value);

        bytes.Should().Equal(
            [
                3, 0, 0, 8,
                9, 0x42, 0, 0, 5, 0, 0, 1,
                3, 0, 0, 0, 5, 0, 0, 2,
                1, 0, 0, 0, 5, 0, 0, 3,
                11, 1, 2, 3, 5, 0, 0, 4
            ]);

        DecodeRootExpectingOk(bytes).Should().Be(value);
    }

    [Fact]
    public void Short_and_extended_headers_meet_at_the_unsigned_24_bit_boundary()
    {
        var payload = PineValue.Blob(new byte[0x0100_0000]);
        var bytes = EncodeToBytes(payload);
        bytes[..8].Should().Equal([2, 0, 0, 0, 1, 0, 0, 0]);
        bytes.Length.Should().Be(0x0100_0008);
        DecodeRootExpectingOk(bytes).Should().Be(payload);

        using var stream = new MemoryStream();
        using var writer = new PineTreeBinaryEncoding.TreeEncoder<object>(stream.Write);
        writer.StartList(0xff_ffff);
        writer.StartList(0x0100_0000);
        writer.StartBlob(0xff_ffff);
        stream.ToArray().Should().Equal([3, 255, 255, 255, 4, 0, 0, 0, 1, 0, 0, 0, 1, 255, 255, 255]);
    }

    [Fact]
    public void Streaming_headers_use_all_seven_argument_bytes_and_reject_overflow()
    {
        using var output = new MemoryStream();
        using var writer = new PineTreeBinaryEncoding.TreeEncoder<object>(output.Write);

        writer.StartList(0x01_0203_0405_0607);
        writer.StartBlob(0xff_ffff_ffff_ffff);
        output.ToArray().Should().Equal([4, 1, 2, 3, 4, 5, 6, 7, 2, 255, 255, 255, 255, 255, 255, 255]);

        const long overflow = 1L << 56;
        Action startList = () => writer.StartList(overflow);
        Action startBlob = () => writer.StartBlob(overflow);
        Action endBlob = () => writer.EndBlob(overflow);
        startList.Should().Throw<ArgumentOutOfRangeException>();
        startBlob.Should().Throw<ArgumentOutOfRangeException>();
        endBlob.Should().Throw<ArgumentOutOfRangeException>();
        output.Length.Should().Be(16);
    }

    [Fact]
    public void Long_references_yield_to_smaller_literals_but_win_eight_byte_ties()
    {
        // Advance the definition counter without allocating millions of objects.
        using var output = new MemoryStream();
        var capture = false;

        using var writer =
            new PineTreeBinaryEncoding.TreeEncoder<PineValue>(
                chunk =>
                {
                    if (capture)
                        output.Write(chunk);
                });

        for (var i = 0; i < 0xff_ffff; ++i)
            writer.StartList(0);

        var first = PineValue.Blob([7]);
        writer.TryBlobReference(first).Should().BeFalse();
        writer.Blob([7]);
        var tiny = PineValue.Blob([8]);
        writer.TryBlobReference(tiny).Should().BeFalse();
        writer.Blob([8]);
        writer.TryReference(PineValue.EmptyList).Should().BeFalse();
        writer.StartList(0);

        var four = PineValue.Blob([1, 2, 3, 4]);
        writer.TryBlobReference(four).Should().BeFalse();
        writer.Blob([1, 2, 3, 4]);

        capture = true;
        writer.TryBlobReference(first).Should().BeTrue();
        writer.TryBlobReference(tiny).Should().BeFalse();
        writer.Blob([8]);
        writer.TryReference(PineValue.EmptyList).Should().BeFalse();
        writer.StartList(0);
        writer.TryBlobReference(four).Should().BeTrue();
        output.ToArray().Should().Equal([5, 255, 255, 255, 9, 8, 0, 0, 3, 0, 0, 0, 6, 0, 0, 0, 1, 0, 0, 2]);
    }

    [Fact]
    public void Invalid_padding_truncated_extensions_and_out_of_range_arguments_are_rejected()
    {
        foreach (var tag in new byte[] { 2, 4, 6 })
        {
            for (var length = 4; length < 8; ++length)
            {
                var truncated = new byte[length];
                truncated[0] = tag;
                DecodeRootExpectingErr(truncated).Should().BeOfType<DecodeError.UnexpectedEndOfInput>();
            }
        }

        foreach (var tag in new byte[] { 2, 4 })
        {
            DecodeRootExpectingErr(new byte[] { tag, 255, 255, 255, 255, 255, 255, 255 })
                .Should().BeOfType<DecodeError.UnsupportedLength>().Which.Length.Should().Be(0x00ff_ffff_ffff_ffff);
        }

        foreach (var input in new byte[][]
        {
            [9, 1, 0, 7], [10, 1, 2, 7], [1, 0, 0, 5, 1, 2, 3, 4, 5, 0, 1, 0],
            [7, 0, 1, 0], [8, 1, 0, 0]
        })
        {
            DecodeRootExpectingErr(input).Should().BeOfType<DecodeError.InvalidPadding>();
        }

        DecodeRootExpectingErr(new byte[] { 6, 1, 0, 0, 0, 0, 0, 0 })
            .Should().Be(new DecodeError.InvalidInternalReference(0, 1L << 48));

        DecodeRootExpectingErr(new byte[] { 3, 0, 0, 1, 5, 0, 0, 0 })
            .Should().Be(new DecodeError.InvalidInternalReference(4, 0));

        DecodeRootExpectingErr(new byte[] { 3, 0, 0, 1, 5, 0, 0, 2 })
            .Should().Be(new DecodeError.InvalidInternalReference(4, 2));

        DecodeRootExpectingErr(new byte[] { 0xff, 0, 0, 0 })
            .Should().Be(new DecodeError.UnknownTag(0, 255));
    }

    [Fact]
    public void Extended_and_unshared_representations_converge_to_the_same_compact_bytes_and_flat_hash()
    {
        byte[] canonical = [3, 0, 0, 2, 9, 0x42, 0, 0, 5, 0, 0, 1];

        byte[] extended =
            [
                4, 0, 0, 0, 0, 0, 0, 2,
                2, 0, 0, 0, 0, 0, 0, 1, 0x42, 0, 0, 0,
                6, 0, 0, 0, 0, 0, 0, 1
            ];

        byte[] unshared = [3, 0, 0, 2, 1, 0, 0, 1, 0x42, 0, 0, 0, 9, 0x42, 0, 0];

        foreach (var input in new[] { canonical, extended, unshared })
        {
            var value = DecodeRootExpectingOk(input);
            EncodeToBytes(value).Should().Equal(canonical);
            var (hash, length) = PineValueHashFlat.ComputeHashForValue(value);
            length.Should().Be(canonical.Length);

            Convert.ToHexStringLower(hash.Span).Should().Be(
                "6034bbf19f17f898c58dcbb859ce0bf965d7397b4882350a16bf778abf3ed338");
        }
    }

    [Fact]
    public void Reads_legacy_relative_references_in_an_independent_scope()
    {
        var old = Int32Sequence(3, 2, 1, 1, 0x42000000, 4, -16);
        var value = DecodeRootExpectingOk(old);
        value.Should().Be(PineValue.List(PineValue.Blob([0x42]), PineValue.Blob([0x42])));
        EncodeToBytes(value).Should().Equal([3, 0, 0, 2, 9, 0x42, 0, 0, 5, 0, 0, 1]);
    }

    [Fact]
    public void Encode_via_stream_and_via_action_delegate_produce_identical_bytes()
    {
        var composition =
            PineValue.List(
                PineValue.Blob([1, 2, 3]),
                PineValue.List(
                    PineValue.EmptyBlob,
                    PineValue.Blob([9, 8, 7, 6, 5])),
                PineValue.EmptyList);

        using var streamEncoded = new MemoryStream();
        PineTreeBinaryEncoding.Encode(streamEncoded, composition);

        var delegateBuffer = new MemoryStream();

        PineTreeBinaryEncoding.Encode(
            bytes => delegateBuffer.Write(bytes),
            composition);

        streamEncoded.ToArray().Should().Equal(delegateBuffer.ToArray());
    }

    [Fact]
    public void Encoding_the_same_value_repeatedly_produces_identical_bytes()
    {
        var composition =
            PineValue.List(
                PineValue.Blob([1, 2, 3, 4, 5]),
                PineValue.Blob([1, 2, 3, 4, 5]),
                PineValue.List(
                    PineValue.Blob([0xFF]),
                    PineValue.Blob([0xFF])));

        var first = EncodeToBytes(composition);
        var second = EncodeToBytes(composition);
        var third = EncodeToBytes(composition);

        second.Should().Equal(first);
        third.Should().Equal(first);
    }

    [Fact]
    public void Decoding_back_reference_returns_a_value_equal_to_the_referenced_value()
    {
        var blob = PineValue.Blob([1, 2, 3, 4, 5, 6, 7]);
        var composition = PineValue.List(blob, blob, blob);

        var encoded = EncodeToBytes(composition);
        var decoded = DecodeRootExpectingOk(encoded);

        decoded.Should().Be(composition);

        var decodedList = decoded.Should().BeOfType<PineValue.ListValue>().Subject;
        decodedList.Items.Length.Should().Be(3);
        decodedList.Items.Span[0].Should().Be(blob);
        decodedList.Items.Span[1].Should().Be(blob);
        decodedList.Items.Span[2].Should().Be(blob);
    }

    [Fact]
    public void Decoding_back_reference_to_a_nested_earlier_list_resolves_correctly()
    {
        var sharedInner =
            PineValue.List(
                PineValue.Blob([0x11, 0x22]),
                PineValue.Blob([0x33, 0x44, 0x55]));

        var composition =
            PineValue.List(
                PineValue.List(sharedInner, PineValue.EmptyBlob),
                sharedInner);

        var encoded = EncodeToBytes(composition);
        var decoded = DecodeRootExpectingOk(encoded);

        decoded.Should().Be(composition);
    }

    [Fact]
    public void Sharing_a_large_component_reduces_the_encoded_size_proportionally()
    {
        // A non-trivial blob, large enough that any duplication would dominate the encoded size.
        var largePayload = Enumerable.Range(0, 1000).Select(i => (byte)(i & 0xFF)).ToArray();
        var largeBlob = PineValue.Blob(largePayload);

        var singleOccurrence = PineValue.List(largeBlob);

        var manyOccurrences =
            PineValue.List(largeBlob, largeBlob, largeBlob, largeBlob, largeBlob);

        var singleEncoded = EncodeToBytes(singleOccurrence);
        var manyEncoded = EncodeToBytes(manyOccurrences);

        var expectedExtraBytes = 4 * PineTreeBinaryEncoding.HeaderSize;
        manyEncoded.Length.Should().Be(singleEncoded.Length + expectedExtraBytes);
    }

    [Fact]
    public void Triple_occurrence_of_a_list_encodes_first_in_full_and_subsequent_as_references()
    {
        var inner =
            PineValue.List(
                PineValue.Blob([1, 2, 3, 4]),
                PineValue.Blob([5, 6, 7, 8]));

        var composition = PineValue.List(inner, inner, inner);

        var encoded = EncodeToBytes(composition);
        var decoded = DecodeRootExpectingOk(encoded);

        decoded.Should().Be(composition);

        // The encoded stream should contain exactly two reference markers
        // (one for the 2nd and one for the 3rd occurrence of "inner").
        CountReferenceMarkers(encoded).Should().Be(2);
    }

    /* ------------------------------------------------------------------ */
    /*  Decode-time interning                                              */
    /* ------------------------------------------------------------------ */

    [Fact]
    public void Decode_returns_the_provided_blob_instance_when_present_in_the_reuse_dictionary()
    {
        var sharedBytes = new byte[] { 9, 8, 7, 6, 5 };
        var reusableBlob = (PineValue.BlobValue)PineValue.Blob(sharedBytes);

        // Encode a fresh, structurally-equal blob (not the exact instance above).
        var encoded = EncodeToBytes(PineValue.Blob([.. sharedBytes]));

        var reuseDict =
            new Dictionary<int, FrozenSet<PineValue.BlobValue>>
            {
                [sharedBytes.Length] = new HashSet<PineValue.BlobValue> { reusableBlob }.ToFrozenSet(),
            };

        var decoded = DecodeRootExpectingOk(encoded, blobInstancesToReuse: reuseDict);

        decoded.Should().BeSameAs(reusableBlob);
    }

    [Fact]
    public void Decode_returns_the_provided_list_instance_when_present_in_the_reuse_dictionary()
    {
        var reusableList =
            PineValue.List(
                PineValue.Blob([1]),
                PineValue.Blob([2]));

        var equivalent =
            PineValue.List(
                PineValue.Blob([1]),
                PineValue.Blob([2]));

        var encoded = EncodeToBytes(equivalent);

        var reuseDict =
            new Dictionary<int, FrozenSet<PineValue.ListValue>>
            {
                [reusableList.Items.Length] =
                new HashSet<PineValue.ListValue> { reusableList }.ToFrozenSet(),
            };

        var decoded =
            DecodeRootExpectingOk(
                encoded,
                listInstancesToReuse: reuseDict);

        decoded.Should().BeSameAs(reusableList);
    }

    [Fact]
    public void Decode_returns_a_structurally_equal_value_when_the_reuse_dictionary_has_no_matching_entry()
    {
        var composition =
            PineValue.List(
                PineValue.Blob([0xAB, 0xCD]),
                PineValue.EmptyList);

        var encoded = EncodeToBytes(composition);

        // Provide reuse dictionaries that do not contain any matching entries
        // (different item-count / blob length buckets, or empty buckets).
        var emptyBlobDict =
            new Dictionary<int, FrozenSet<PineValue.BlobValue>>
            {
                [999] = new HashSet<PineValue.BlobValue>().ToFrozenSet(),
            };

        var emptyListDict =
            new Dictionary<int, FrozenSet<PineValue.ListValue>>
            {
                [999] = new HashSet<PineValue.ListValue>().ToFrozenSet(),
            };

        var decoded =
            DecodeRootExpectingOk(
                encoded,
                blobInstancesToReuse: emptyBlobDict,
                listInstancesToReuse: emptyListDict);

        decoded.Should().Be(composition);
    }

    /* ------------------------------------------------------------------ */
    /*  Broad round-trip coverage                                          */
    /* ------------------------------------------------------------------ */

    [Theory]
    [InlineData(0)]
    [InlineData(1)]
    [InlineData(2)]
    [InlineData(3)]
    [InlineData(4)]
    [InlineData(5)]
    [InlineData(6)]
    [InlineData(7)]
    [InlineData(8)]
    [InlineData(15)]
    [InlineData(16)]
    [InlineData(17)]
    [InlineData(31)]
    [InlineData(32)]
    [InlineData(33)]
    [InlineData(1023)]
    [InlineData(1024)]
    [InlineData(1025)]
    public void Roundtrips_blob_of_every_alignment_case(int blobSize)
    {
        var bytes = Enumerable.Range(0, blobSize).Select(i => (byte)((i * 37) & 0xFF)).ToArray();
        var blob = PineValue.Blob(bytes);

        var encoded = EncodeToBytes(blob);

        // Total encoded length must be a multiple of 4 (alignment invariant).
        (encoded.Length % 4).Should().Be(0);

        var header = blobSize is >= 1 and <= 3 ? 1 : 4;
        var expectedLength = (header + blobSize + 3) & ~3;
        encoded.Length.Should().Be(expectedLength);

        // Any padding bytes (between payload end and encoded end) must be zero.
        for (var i = header + blobSize; i < encoded.Length; i++)
        {
            encoded[i].Should().Be(0, because: "padding bytes must be zero");
        }

        var decoded = DecodeRootExpectingOk(encoded);
        decoded.Should().Be(blob);
    }

    [Fact]
    public void Roundtrips_blob_containing_every_possible_byte_value()
    {
        var bytes = Enumerable.Range(0, 256).Select(i => (byte)i).ToArray();
        var blob = PineValue.Blob(bytes);

        var encoded = EncodeToBytes(blob);
        var decoded = DecodeRootExpectingOk(encoded);

        decoded.Should().Be(blob);
    }

    [Fact]
    public void Roundtrips_a_deeply_nested_list()
    {
        // Build a nested list of depth 32 by repeated wrapping.
        PineValue current = PineValue.EmptyList;

        for (var i = 0; i < 32; i++)
        {
            current = PineValue.List(current);
        }

        var encoded = EncodeToBytes(current);
        var decoded = DecodeRootExpectingOk(encoded);

        decoded.Should().Be(current);
    }

    [Fact]
    public void Roundtrips_a_wide_list_of_many_distinct_blobs()
    {
        var items =
            Enumerable.Range(0, 200)
            .Select(i => PineValue.Blob(BitConverter.GetBytes(i)))
            .ToArray();

        var composition = PineValue.List(items);

        var encoded = EncodeToBytes(composition);
        var decoded = DecodeRootExpectingOk(encoded);

        decoded.Should().Be(composition);
    }

    [Fact]
    public void Roundtrips_a_mixed_tree_of_blobs_and_lists_with_internal_sharing()
    {
        var sharedBlob = PineValue.Blob([0xCA, 0xFE, 0xBA, 0xBE]);

        var sharedList =
            PineValue.List(
                PineValue.Blob([0x01]),
                PineValue.Blob([0x02, 0x03]),
                PineValue.EmptyList);

        var composition =
            PineValue.List(
                sharedBlob,
                sharedList,
                PineValue.List(
                    sharedBlob,
                    sharedList,
                    PineValue.List(sharedBlob, sharedList)),
                PineValue.EmptyBlob,
                PineValue.EmptyList,
                sharedList,
                sharedBlob);

        var encoded = EncodeToBytes(composition);
        var decoded = DecodeRootExpectingOk(encoded);

        decoded.Should().Be(composition);
    }

    [Theory]
    [InlineData(0)]
    [InlineData(1)]
    [InlineData(2)]
    [InlineData(7)]
    [InlineData(64)]
    public void Roundtrips_a_list_of_n_empty_blobs_using_a_single_full_entry_plus_n_minus_one_references(int count)
    {
        var items = Enumerable.Range(0, count).Select(_ => (PineValue)PineValue.EmptyBlob).ToArray();
        var composition = PineValue.List(items);

        var encoded = EncodeToBytes(composition);
        var decoded = DecodeRootExpectingOk(encoded);

        decoded.Should().Be(composition);

        if (count >= 2)
        {
            // Exactly one full encoding of EmptyBlob plus (count - 1) reference entries.
            CountReferenceMarkers(encoded).Should().Be(count - 1);
        }
    }

    /* ------------------------------------------------------------------ */
    /*  Malformed input                                                    */
    /* ------------------------------------------------------------------ */

    [Fact]
    public void Decode_returns_err_for_empty_input()
    {
        DecodeRootExpectingErr(Array.Empty<byte>())
            .Should().Be(new DecodeError.UnexpectedEndOfInput(Offset: 0, Expected: "tag"));
    }

    [Fact]
    public void Decode_returns_err_for_truncated_tag()
    {
        DecodeRootExpectingErr(new byte[] { 0, 0, 0 })
            .Should().Be(new DecodeError.UnexpectedEndOfInput(Offset: 0, Expected: "tag"));
    }

    [Fact]
    public void Legacy_decode_returns_err_for_missing_length()
    {
        DecodeRootExpectingErr(Int32Sequence(PineTreeBinaryEncoding.TagBlob))
            .Should().Be(new DecodeError.UnexpectedEndOfInput(Offset: 4, Expected: "byte count of blob"));

        DecodeRootExpectingErr(Int32Sequence(PineTreeBinaryEncoding.TagList))
            .Should().Be(new DecodeError.UnexpectedEndOfInput(Offset: 4, Expected: "item count of list"));

        DecodeRootExpectingErr(Int32Sequence(4))
            .Should().Be(new DecodeError.UnexpectedEndOfInput(Offset: 4, Expected: "relative address of reference"));
    }

    [Fact]
    public void Decode_returns_err_for_unknown_tag()
    {
        var error = DecodeRootExpectingErr(Int32Sequence(7, 0));

        error.Should().Be(new DecodeError.UnknownTag(Offset: 0, Tag: 7));

        error.ToString().Should().Contain("tag 7");
    }

    [Fact]
    public void Decode_returns_err_for_blob_length_exceeding_input()
    {
        DecodeRootExpectingErr(Int32Sequence(PineTreeBinaryEncoding.TagBlob, 5, 0))
            .Should().Be(
            new DecodeError.LengthExceedsRemainingInput(
                Offset: 0,
                Tag: PineTreeBinaryEncoding.TagBlob,
                Length: 5,
                RemainingBytes: 4));

        DecodeRootExpectingErr(Int32Sequence(PineTreeBinaryEncoding.TagBlob, int.MaxValue))
            .Should().Be(
            new DecodeError.LengthExceedsRemainingInput(
                Offset: 0,
                Tag: PineTreeBinaryEncoding.TagBlob,
                Length: int.MaxValue,
                RemainingBytes: 0));
    }

    [Fact]
    public void Decode_returns_err_for_negative_lengths()
    {
        DecodeRootExpectingErr(Int32Sequence(PineTreeBinaryEncoding.TagBlob, -1))
            .Should().Be(
            new DecodeError.NegativeLength(Offset: 0, Tag: PineTreeBinaryEncoding.TagBlob, Length: -1));

        DecodeRootExpectingErr(Int32Sequence(PineTreeBinaryEncoding.TagList, -1))
            .Should().Be(
            new DecodeError.NegativeLength(Offset: 0, Tag: PineTreeBinaryEncoding.TagList, Length: -1));
    }

    [Fact]
    public void Decode_returns_err_for_list_item_count_exceeding_input()
    {
        DecodeRootExpectingErr(Int32Sequence(PineTreeBinaryEncoding.TagList, int.MaxValue))
            .Should().Be(
            new DecodeError.LengthExceedsRemainingInput(
                Offset: 0,
                Tag: PineTreeBinaryEncoding.TagList,
                Length: int.MaxValue,
                RemainingBytes: 0));

        // Declares two items but contains only one.
        DecodeRootExpectingErr(
            Int32Sequence(
                PineTreeBinaryEncoding.TagList,
                2,
                PineTreeBinaryEncoding.TagBlob,
                0))
            .Should().Be(
            new DecodeError.LengthExceedsRemainingInput(
                Offset: 0,
                Tag: PineTreeBinaryEncoding.TagList,
                Length: 2,
                RemainingBytes: 8));
    }

    [Fact]
    public void Decode_returns_err_for_truncated_nested_list()
    {
        var encoded =
            EncodeToBytes(
                PineValue.List(
                    PineValue.List(PineValue.Blob([1]), PineValue.Blob([2])),
                    PineValue.Blob([3])));

        for (var length = 0; length < encoded.Length; length++)
        {
            PineTreeBinaryEncoding.DecodeRoot(encoded.AsMemory(0, length))
                .IsErr().Should().BeTrue("truncated to " + length + " bytes");
        }
    }

    [Fact]
    public void Legacy_decode_returns_err_for_invalid_reference()
    {
        // Reference pointing to itself (no completed value there).
        DecodeRootExpectingErr(Int32Sequence(4, -4))
            .Should().Be(new DecodeError.InvalidInternalReference(Offset: 0, ReferencedAddress: 0));

        // Reference pointing outside of the input.
        DecodeRootExpectingErr(Int32Sequence(4, int.MinValue))
            .Should().Be(
            new DecodeError.InvalidInternalReference(Offset: 0, ReferencedAddress: 4L + int.MinValue));

        // Reference from inside a list to the enclosing (not yet completed) list.
        DecodeRootExpectingErr(
            Int32Sequence(
                PineTreeBinaryEncoding.TagList,
                1,
                4,
                -12))
            .Should().Be(new DecodeError.InvalidInternalReference(Offset: 8, ReferencedAddress: 0));
    }

    [Fact]
    public void Encode_and_decode_deeply_nested_list_without_stack_overflow()
    {
        PineValue value = PineValue.EmptyList;

        for (var i = 0; i < 200_000; i++)
        {
            value = PineValue.List(value);
        }

        var encoded = EncodeToBytes(value);

        DecodeRootExpectingOk(encoded).Should().Be(value);
    }

    /* ------------------------------------------------------------------ */
    /*  External references                                                */
    /* ------------------------------------------------------------------ */

    [Fact]
    public void Decode_resolves_external_reference_at_root_via_delegate()
    {
        var reference = ExternalReferenceBytes(seed: 17);

        var externalValue = PineValue.List(PineValue.Blob([1, 2, 3]), PineValue.EmptyList);

        var receivedReferences = new List<byte[]>();

        var decoded =
            DecodeRootExpectingOk(
                EncodeExternalReference(reference),
                resolveExternalReference:
                requested =>
                {
                    receivedReferences.Add(requested.ToArray());

                    return externalValue;
                });

        decoded.Should().BeSameAs(externalValue);

        receivedReferences.Should().HaveCount(1);
        receivedReferences[0].Should().Equal(reference);
    }

    [Fact]
    public void Decode_resolves_external_references_nested_in_lists()
    {
        var referenceAlfa = ExternalReferenceBytes(seed: 1);
        var referenceBeta = ExternalReferenceBytes(seed: 2);

        var valueAlfa = PineValue.Blob([0xAA]);
        var valueBeta = PineValue.List(PineValue.Blob([0xBB]));

        var encoded =
            Concat(
                Header(3, 3),
                EncodeExternalReference(referenceAlfa),
                [9, 7, 0, 0],
                EncodeExternalReference(referenceBeta));

        var decoded =
            DecodeRootExpectingOk(
                encoded,
                resolveExternalReference:
                requested =>
                requested.Span.SequenceEqual(referenceAlfa)
                ?
                valueAlfa
                :
                requested.Span.SequenceEqual(referenceBeta)
                ?
                valueBeta
                :
                null);

        decoded.Should().Be(
            PineValue.List(
                valueAlfa,
                PineValue.Blob([0x07]),
                valueBeta));
    }

    [Fact]
    public void Decode_supports_internal_reference_to_external_reference_entry()
    {
        var reference = ExternalReferenceBytes(seed: 3);

        var externalValue = PineValue.Blob([4, 5, 6, 7, 8]);

        // The list reserves slot 0. Its external child occupies slot 1.
        var encoded =
            Concat(
                Header(3, 2),
                EncodeExternalReference(reference),
                Header(5, 1));

        var resolveCount = 0;

        var decoded =
            DecodeRootExpectingOk(
                encoded,
                resolveExternalReference:
                _ =>
                {
                    resolveCount++;
                    return externalValue;
                });

        decoded.Should().Be(PineValue.List(externalValue, externalValue));

        resolveCount.Should().Be(1);
    }

    [Fact]
    public void Decode_returns_err_containing_reference_when_delegate_returns_null()
    {
        var reference = ExternalReferenceBytes(seed: 0x40);

        var encoded =
            Concat(
                Header(3, 1),
                EncodeExternalReference(reference));

        var error =
            PineTreeBinaryEncoding.DecodeRoot(
                encoded,
                resolveExternalReference: _ => null);

        var notFound =
            error.Should().BeOfType<Result<DecodeError, PineValue>.Err>()
            .Which.Value.Should().BeOfType<DecodeError.ExternalReferenceNotFound>()
            .Subject;

        notFound.Offset.Should().Be(4);
        notFound.Reference.ToArray().Should().Equal(reference);

        notFound.Should().Be(new DecodeError.ExternalReferenceNotFound(Offset: 4, Reference: reference.ToArray()));

        notFound.ToString().Should().Contain(Convert.ToHexStringLower(reference));
    }

    [Fact]
    public void Decode_returns_err_for_external_reference_when_no_delegate_given()
    {
        var reference = ExternalReferenceBytes(seed: 9);

        DecodeRootExpectingErr(EncodeExternalReference(reference))
            .Should().Be(new DecodeError.ExternalReferenceNotFound(Offset: 0, Reference: reference));
    }

    [Fact]
    public void Decode_returns_err_for_truncated_external_reference()
    {
        var encoded = EncodeExternalReference(ExternalReferenceBytes(seed: 5));

        var resolveCount = 0;

        for (var length = 4; length < encoded.Length; length++)
        {
            PineTreeBinaryEncoding.DecodeRoot(
                encoded.AsMemory(0, length),
                resolveExternalReference:
                _ =>
                {
                    resolveCount++;
                    return PineValue.EmptyList;
                })
                .Should().Be(
                Result<DecodeError, PineValue>.err(
                    new DecodeError.UnexpectedEndOfInput(Offset: 4, Expected: "reference of external reference")));
        }

        resolveCount.Should().Be(0);
    }

    [Fact]
    public void Encode_does_not_emit_external_references_or_evals()
    {
        var composition =
            PineValue.List(
                PineValue.Blob([1, 2, 3]),
                PineValue.List(PineValue.Blob([1, 2, 3]), PineValue.EmptyList),
                PineValue.EmptyList);

        var encoded = EncodeToBytes(composition);

        // The walk only accepts blob, list, and internal reference entries.
        CountReferenceMarkers(encoded).Should().BeGreaterThan(0);
    }

    /* ------------------------------------------------------------------ */
    /*  Eval entries                                                       */
    /* ------------------------------------------------------------------ */

    [Fact]
    public void Decode_evaluates_literal_arguments_at_root_via_delegate()
    {
        var encodedExpression = PineValue.List(PineValue.Blob([1, 2]), PineValue.EmptyList);
        var environment = PineValue.Blob([3, 4, 5]);
        var evaluatedValue = PineValue.List(PineValue.Blob([6]), PineValue.EmptyBlob);
        var evalCount = 0;

        var decoded =
            DecodeRootExpectingOk(
                EncodeEval(EncodeToBytes(encodedExpression), EncodeToBytes(environment)),
                evaluate:
                (expression, env) =>
                {
                    expression.Should().Be(encodedExpression);
                    env.Should().Be(environment);
                    evalCount++;

                    return evaluatedValue;
                });

        decoded.Should().BeSameAs(evaluatedValue);
        evalCount.Should().Be(1);
    }

    [Theory]
    [InlineData(0, 0)]
    [InlineData(0, 1)]
    [InlineData(0, 2)]
    [InlineData(1, 0)]
    [InlineData(1, 1)]
    [InlineData(1, 2)]
    [InlineData(2, 0)]
    [InlineData(2, 1)]
    [InlineData(2, 2)]
    public void Decode_evaluates_all_combinations_of_literal_and_reference_arguments(
        int expressionKind,
        int environmentKind)
    {
        var encodedExpression = PineValue.List(PineValue.Blob([1]), PineValue.EmptyList);
        var environment = PineValue.Blob([2, 3]);
        var evaluatedValue = PineValue.List(environment, encodedExpression);
        var expressionBytes = EncodeToBytes(encodedExpression);
        var environmentBytes = EncodeToBytes(environment);
        var expressionReference = ExternalReferenceBytes(seed: 1);
        var environmentReference = ExternalReferenceBytes(seed: 2);
        // The root list reserves slot zero. The expression consumes slots 1 through 3.
        var evalExpression = EncodeArgument(expressionKind, expressionBytes, expressionReference, 1);
        var evalEnvironment = EncodeArgument(environmentKind, environmentBytes, environmentReference, 4);

        var encoded =
            Concat(
                Header(3, 3),
                expressionBytes,
                environmentBytes,
                EncodeEval(evalExpression, evalEnvironment));

        var evalCount = 0;
        var resolveCount = 0;

        var decoded =
            DecodeRootExpectingOk(
                encoded,
                resolveExternalReference:
                reference =>
                {
                    resolveCount++;

                    return
                        reference.Span.SequenceEqual(expressionReference)
                        ?
                        encodedExpression
                        :
                        reference.Span.SequenceEqual(environmentReference)
                        ?
                        environment
                        :
                        null;
                },
                evaluate:
                (expression, env) =>
                {
                    expression.Should().Be(encodedExpression);
                    env.Should().Be(environment);
                    evalCount++;

                    return evaluatedValue;
                });

        decoded.Should().Be(PineValue.List(encodedExpression, environment, evaluatedValue));
        evalCount.Should().Be(1);
        resolveCount.Should().Be((expressionKind is 2 ? 1 : 0) + (environmentKind is 2 ? 1 : 0));

        static byte[] EncodeArgument(int kind, byte[] literal, byte[] externalReference, int index) =>
            kind switch
            {
                0 => literal,
                1 => Header(5, index),
                2 => EncodeExternalReference(externalReference),

                _ =>
                throw new ArgumentOutOfRangeException(nameof(kind)),
            };
    }

    [Fact]
    public void Decode_resolves_nested_evals_in_expression_and_environment_before_outer_eval()
    {
        var firstExpression = PineValue.Blob([1]);
        var secondExpression = PineValue.Blob([2]);
        var firstResult = PineValue.Blob([3]);
        var secondResult = PineValue.List(PineValue.Blob([4]));
        var outerResult = PineValue.Blob([5]);

        var encoded =
            EncodeEval(
                Concat(
                    Header(3, 2),
                    EncodeEval(EncodeToBytes(firstExpression), EncodeToBytes(PineValue.EmptyList)),
                    EncodeToBytes(PineValue.EmptyBlob)),
                EncodeEval(EncodeToBytes(secondExpression), EncodeToBytes(PineValue.EmptyBlob)));

        var invocations = new List<(PineValue Expression, PineValue Environment)>();

        var decoded =
            DecodeRootExpectingOk(
                encoded,
                evaluate:
                (expression, environment) =>
                {
                    invocations.Add((expression, environment));

                    return
                        expression == firstExpression
                        ?
                        firstResult
                        :
                        expression == secondExpression
                        ?
                        secondResult
                        :
                        outerResult;
                });

        decoded.Should().BeSameAs(outerResult);

        invocations.Should().Equal(
            (firstExpression, PineValue.EmptyList),
            (secondExpression, PineValue.EmptyBlob),
            (PineValue.List(firstResult, PineValue.EmptyBlob), secondResult));
    }

    [Fact]
    public void Decode_reuses_completed_eval_result_for_references_and_later_eval_arguments()
    {
        var firstResult = PineValue.List(PineValue.Blob([1]));
        var secondResult = PineValue.Blob([2]);
        var firstEval = EncodeEval(EncodeToBytes(PineValue.EmptyBlob), EncodeToBytes(PineValue.EmptyList));

        var encoded =
            Concat(
                Header(3, 3),
                firstEval,
                Header(5, 1),
                EncodeEval(Header(5, 1), Header(5, 1)));

        var invocations = new List<(PineValue Expression, PineValue Environment)>();

        var decoded =
            DecodeRootExpectingOk(
                encoded,
                evaluate:
                (expression, environment) =>
                {
                    invocations.Add((expression, environment));

                    return invocations.Count is 1 ? firstResult : secondResult;
                });

        decoded.Should().Be(PineValue.List(firstResult, firstResult, secondResult));
        ((PineValue.ListValue)decoded).Items.Span[1].Should().BeSameAs(firstResult);

        invocations.Should().Equal(
            (PineValue.EmptyBlob, PineValue.EmptyList),
            (firstResult, firstResult));
    }

    [Fact]
    public void Decode_invokes_delegate_for_each_eval_even_when_arguments_are_identical()
    {
        var eval = EncodeEval(EncodeToBytes(PineValue.EmptyBlob), EncodeToBytes(PineValue.EmptyList));
        var encoded = Concat(Header(3, 2), eval, eval);
        var evalCount = 0;

        var decoded =
            DecodeRootExpectingOk(
                encoded,
                evaluate: (_, _) => IntegerEncoding.EncodeSignedInteger(++evalCount));

        decoded.Should().Be(
            PineValue.List(IntegerEncoding.EncodeSignedInteger(1), IntegerEncoding.EncodeSignedInteger(2)));

        evalCount.Should().Be(2);
    }

    [Fact]
    public void Decode_aborts_on_eval_rejected_by_function_whitelist()
    {
        var allowedExpression = PineValue.Blob([1]);
        var rejectedExpression = PineValue.Blob([2]);
        var environment = PineValue.List(PineValue.Blob([3]));
        var allowedEval = EncodeEval(EncodeToBytes(allowedExpression), EncodeToBytes(environment));
        var rejectedEval = EncodeEval(EncodeToBytes(rejectedExpression), EncodeToBytes(environment));

        var encoded =
            Concat(
                Header(3, 3),
                allowedEval,
                rejectedEval,
                allowedEval);

        var evalCount = 0;

        var result =
            PineTreeBinaryEncoding.DecodeRoot(
                encoded,
                evaluate:
                (expression, env) =>
                {
                    evalCount++;

                    return
                        expression == allowedExpression
                        ?
                        ValueResult<string, PineValue>.ok(env)
                        :
                        ValueResult<string, PineValue>.err("Function is not whitelisted.");
                });

        var rejection =
            new DecodeError.EvalRejected(
                Offset: 4 + allowedEval.Length,
                EncodedExpression: rejectedExpression,
                Environment: environment,
                Reason: "Function is not whitelisted.");

        result.Should().Be(Result<DecodeError, PineValue>.err(rejection));
        evalCount.Should().Be(2);
        rejection.ToString().Should().Contain("offset " + rejection.Offset);
        rejection.ToString().Should().Contain(rejection.Reason);
        rejection.ToString().Should().Contain("Encoded expression: " + rejectedExpression);
        rejection.ToString().Should().Contain("Environment: " + environment);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Decode_eval_rejection_includes_resolved_reference_arguments(bool external)
    {
        var expression = PineValue.List(PineValue.Blob([1]));
        var environment = PineValue.Blob([2]);
        var expressionBytes = EncodeToBytes(expression);
        var environmentBytes = EncodeToBytes(environment);
        var evalAddress = 4 + expressionBytes.Length + environmentBytes.Length;
        var expressionReference = ExternalReferenceBytes(seed: 1);
        var environmentReference = ExternalReferenceBytes(seed: 2);

        var encoded =
            Concat(
                Header(3, 3),
                expressionBytes,
                environmentBytes,
                EncodeEval(
                    external
                    ?
                    EncodeExternalReference(expressionReference)
                    :
                    Header(5, 1),
                    external
                    ?
                    EncodeExternalReference(environmentReference)
                    :
                    Header(5, 3)));

        var result =
            PineTreeBinaryEncoding.DecodeRoot(
                encoded,
                resolveExternalReference:
                reference =>
                reference.Span.SequenceEqual(expressionReference)
                ?
                expression
                :
                reference.Span.SequenceEqual(environmentReference)
                ?
                environment
                :
                null,
                evaluate: (_, _) => ValueResult<string, PineValue>.err("Eval rejected."));

        result.Should().Be(
            Result<DecodeError, PineValue>.err(
                new DecodeError.EvalRejected(evalAddress, expression, environment, "Eval rejected.")));
    }

    [Fact]
    public void Decode_returns_eval_rejection_with_arguments_when_no_delegate_given()
    {
        var expression = PineValue.List(PineValue.Blob([1]));
        var environment = PineValue.Blob([2]);

        var encoded = EncodeEval(EncodeToBytes(expression), EncodeToBytes(environment));

        DecodeRootExpectingErr(encoded).Should().Be(
            new DecodeError.EvalRejected(0, expression, environment, "No evaluation delegate was provided."));
    }

    [Fact]
    public void Decode_rejects_uninitialized_eval_result()
    {
        var encoded = EncodeEval(EncodeToBytes(PineValue.EmptyBlob), EncodeToBytes(PineValue.EmptyList));

        Action decode =
            () => PineTreeBinaryEncoding.DecodeRoot(
                encoded,
                evaluate: (_, _) => default);

        decode.Should().Throw<InvalidOperationException>();
    }

    [Fact]
    public void Decode_returns_err_for_every_truncated_eval_without_invoking_delegate()
    {
        var encoded =
            EncodeEval(
                EncodeToBytes(PineValue.List(PineValue.Blob([1, 2]))),
                EncodeToBytes(PineValue.List(PineValue.Blob([3]))));

        var evalCount = 0;

        for (var length = 0; length < encoded.Length; length++)
        {
            PineTreeBinaryEncoding.DecodeRoot(
                encoded.AsMemory(0, length),
                evaluate:
                (_, _) =>
                {
                    evalCount++;
                    return PineValue.EmptyList;
                })
                .IsErr().Should().BeTrue("truncated to " + length + " bytes");
        }

        evalCount.Should().Be(0);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Decode_rejects_reference_to_incomplete_eval_without_invoking_delegate(bool inEnvironment)
    {
        var encoded =
            inEnvironment
            ?
            EncodeEval(
                EncodeToBytes(PineValue.EmptyList),
                Header(5, 0))
            :
            EncodeEval(
                Header(5, 0),
                EncodeToBytes(PineValue.EmptyList));

        var evalCount = 0;

        var result =
            PineTreeBinaryEncoding.DecodeRoot(
                encoded,
                evaluate:
                (_, _) =>
                {
                    evalCount++;
                    return PineValue.EmptyList;
                });

        result.Should().Be(
            Result<DecodeError, PineValue>.err(
                new DecodeError.InvalidInternalReference(Offset: inEnvironment ? 8 : 4, ReferencedAddress: 0)));

        evalCount.Should().Be(0);
    }

    [Fact]
    public void Decode_aborts_before_eval_when_argument_external_reference_is_not_found()
    {
        var reference = ExternalReferenceBytes(seed: 1);
        var encoded = EncodeEval(EncodeToBytes(PineValue.EmptyList), EncodeExternalReference(reference));
        var evalCount = 0;

        var result =
            PineTreeBinaryEncoding.DecodeRoot(
                encoded,
                resolveExternalReference: _ => null,
                evaluate:
                (_, _) =>
                {
                    evalCount++;
                    return PineValue.EmptyList;
                });

        result.Should().Be(
            Result<DecodeError, PineValue>.err(
                new DecodeError.ExternalReferenceNotFound(Offset: 8, Reference: reference)));

        evalCount.Should().Be(0);
    }

    [Fact]
    public void Decode_deeply_nested_evals_without_stack_overflow()
    {
        const int depth = 100_000;

        using var stream = new MemoryStream();

        var evalTag = Header(8);

        for (var i = 0; i < depth; i++)
        {
            stream.Write(evalTag);
        }

        PineTreeBinaryEncoding.Encode(stream, PineValue.EmptyBlob);

        var environment = EncodeToBytes(PineValue.EmptyList);

        for (var i = 0; i < depth; i++)
        {
            stream.Write(environment);
        }

        var evalCount = 0;

        var decoded =
            DecodeRootExpectingOk(
                stream.ToArray(),
                evaluate:
                (expression, env) =>
                {
                    env.Should().Be(PineValue.EmptyList);
                    evalCount++;
                    return expression;
                });

        decoded.Should().BeSameAs(PineValue.EmptyBlob);
        evalCount.Should().Be(depth);
    }

    /* ------------------------------------------------------------------ */
    /*  Helpers                                                            */
    /* ------------------------------------------------------------------ */

    [Fact]
    public void Definition_table_growth_preserves_aliases_and_ignores_enclosing_trailers()
    {
        var unique =
            Enumerable.Range(0, 64)
            .Select(index => IntegerEncoding.EncodeSignedInteger(100000 + index)).ToArray();

        var value =
            PineValue.List([.. unique, .. unique.Reverse(), .. Enumerable.Repeat(unique[0], 1024)]);

        var encoded = EncodeToBytes(value);
        var withTrailer = new byte[encoded.Length + 8];
        encoded.CopyTo(withTrailer, 0);
        withTrailer.AsSpan(encoded.Length).Fill(0xaa);
        var decoded = (PineValue.ListValue)DecodeRootExpectingOk(withTrailer);
        decoded.Should().Be(value);

        for (var index = 0; index < unique.Length; ++index)
            decoded.Items.Span[unique.Length + index].Should().BeSameAs(decoded.Items.Span[unique.Length - 1 - index]);

        decoded.Items.Span[^1].Should().BeSameAs(decoded.Items.Span[0]);
    }

    [Fact]
    public void Encoding_does_not_invoke_the_writer_for_empty_alignment_padding()
    {
        var chunks = new List<byte[]>();

        PineTreeBinaryEncoding.Encode(
            bytes => chunks.Add(bytes.ToArray()),
            PineValue.Blob([1, 2, 3, 4]));

        chunks.Select(chunk => chunk.Length).Should().Equal(4, 4);
    }

    [Fact]
    public void Streamed_blob_chunks_preserve_payload_alignment_and_following_entries()
    {
        foreach (var length in new[] { 0, 1, 2, 3, 4, 4095, 4096, 4097 })
        {
            var payload = Enumerable.Range(0, length).Select(index => (byte)(index % 256)).ToArray();
            using var stream = new MemoryStream();

            using (var writer = new PineTreeBinaryEncoding.TreeEncoder<object>(stream.Write))
            {
                writer.StartList(2);
                writer.StartBlob(length);

                for (var index = 0; index < length; index += 3)
                    writer.BlobChunk(payload.AsSpan(index, Math.Min(3, length - index)));

                writer.EndBlob(length);
                writer.Integer(42);
                writer.BytesWritten.Should().Be(stream.Length);
            }

            using var expected = new MemoryStream();
            var value = PineValue.List(PineValue.Blob(payload), IntegerEncoding.EncodeSignedInteger(42));
            PineTreeBinaryEncoding.Encode(expected, value);
            stream.ToArray().Should().Equal(expected.ToArray());
            DecodeRootExpectingOk(stream.ToArray()).Should().Be(value);
        }
    }

    [Fact]
    public void Reference_dictionary_reuse_preserves_the_requested_comparer()
    {
        IEqualityComparer<string>?[] comparers =
            [StringComparer.OrdinalIgnoreCase, null, StringComparer.OrdinalIgnoreCase, StringComparer.Ordinal];

        foreach (var comparer in comparers)
        {
            using var stream = new MemoryStream();

            using (var encoder = new PineTreeBinaryEncoding.TreeEncoder<string>(stream.Write, reuseReferences: true, comparer))
            {
                encoder.StartList(2);

                foreach (var text in new[] { "a", "A" })
                {
                    if (!encoder.TryReference(text))
                        encoder.Blob([(byte)text[0]]);
                }
            }

            DecodeRootExpectingOk(stream.ToArray()).Should().Be(
                PineValue.List(
                    PineValue.Blob([97]),
                    PineValue.Blob(comparer == StringComparer.OrdinalIgnoreCase ? [97] : [65])));
        }
    }

    [Fact]
    public void Constructor_hashes_are_shared_by_content_and_both_decoder_paths_preserve_evaluation()
    {
        var firstHash = ExternalReferenceBytes(1);
        var secondHash = ExternalReferenceBytes(2);
        using var stream = new MemoryStream();

        using (var writer = new PineTreeBinaryEncoding.TreeEncoder<object>(stream.Write))
        {
            writer.StartList(3);
            writer.StartExternalEval(firstHash, 1);
            writer.Integer(1);
            writer.StartExternalEval(firstHash.ToArray(), 1);
            writer.Integer(2);
            writer.StartExternalEval(secondHash, 1);
            writer.Integer(3);
        }

        var bytes = stream.ToArray();

        bytes.Should().Equal(
            Concat(
                Header(3, 3),
                Header(8),
                EncodeExternalReference(firstHash),
                Header(3, 1),
                [10, 4, 1, 0],
                Header(8),
                Header(5, 2),
                Header(3, 1),
                [10, 4, 2, 0],
                Header(8),
                EncodeExternalReference(secondHash),
                Header(3, 1),
                [10, 4, 3, 0]));

        var resolved = new List<byte[]>();
        var evaluated = new List<PineValue>();

        var generic =
            DecodeRootExpectingOk(
                bytes,
                resolveExternalReference:
                hash =>
                {
                    resolved.Add(hash.ToArray());
                    return PineValue.Blob(hash);
                },
                evaluate:
                (expression, environment) =>
                {
                    evaluated.Add(expression);
                    return ((PineValue.ListValue)environment).Items.Span[0];
                });

        generic.Should().Be(
            PineValue.List(
                IntegerEncoding.EncodeSignedInteger(1),
                IntegerEncoding.EncodeSignedInteger(2),
                IntegerEncoding.EncodeSignedInteger(3)));

        resolved.Should().HaveCount(2);
        resolved[0].Should().Equal(firstHash);
        resolved[1].Should().Equal(secondHash);
        evaluated.Should().HaveCount(3);
        evaluated[0].Should().BeSameAs(evaluated[1]);

        var state = new ExternalDecodeState();
        using var reader = new PineTreeBinaryEncoding.TreeDecoder<PineValue>(bytes);
        reader.ReadInlineListLength().Should().Be(3);
        var adapter = new ExternalBlobDecoding(state);

        for (var index = 1; index <= 3; index++)
        {
            reader.Read<PineValue, ExternalBlobDecoding>(adapter).Should().Be(
                IntegerEncoding.EncodeSignedInteger(index));
        }

        reader.BytesRead.Should().Be(bytes.Length);
        state.Hashes.Should().HaveCount(3);
        state.Hashes[0].Should().Equal(firstHash);
        state.Hashes[1].Should().Equal(firstHash);
        state.Hashes[2].Should().Equal(secondHash);
    }

    [Fact]
    public void Specialized_constructor_references_share_across_nested_calls_and_growing_definition_tables()
    {
        const int count = 40;
        var hashes = Enumerable.Range(0, count).Select(index => ExternalReferenceBytes((byte)index)).ToArray();
        using var stream = new MemoryStream();

        using (var writer = new PineTreeBinaryEncoding.TreeEncoder<object>(stream.Write))
        {
            for (var repetition = 0; repetition < 2; repetition++)
            {
                for (var index = 0; index < count; index++)
                {
                    writer.StartExternalEval(hashes[index], 1);
                    writer.Integer(index);
                }
            }
        }

        stream.Length.Should().Be(count * (48 + 16));
        var state = new ExternalDecodeState();
        using var reader = new PineTreeBinaryEncoding.TreeDecoder<PineValue>(stream.ToArray());

        for (var repetition = 0; repetition < 2; repetition++)
        {
            for (var index = 0; index < count; index++)
            {
                reader.Read<PineValue, ExternalBlobDecoding>(new(state)).Should().Be(
                    IntegerEncoding.EncodeSignedInteger(index));
            }
        }

        state.Hashes.Should().HaveCount(count * 2);

        for (var index = 0; index < count; index++)
            state.Hashes[count + index].Should().Equal(hashes[index]);

        // The outer constructor hash is complete even while its Eval's result is not.
        var nested =
            Concat(
                Header(8),
                EncodeExternalReference(hashes[0]),
                Header(3, 1),
                Header(8),
                Header(5, 1),
                Header(3, 1),
                [10, 4, 7, 0]);

        var nestedState = new ExternalDecodeState();
        using var nestedReader = new PineTreeBinaryEncoding.TreeDecoder<PineValue>(nested);

        nestedReader.Read<PineValue, NestedExternalDecoding>(new(nestedState)).Should().Be(
            IntegerEncoding.EncodeSignedInteger(7));

        nestedState.Hashes.Should().HaveCount(2);
        nestedState.Hashes[0].Should().Equal(hashes[0]);
        nestedState.Hashes[1].Should().Equal(hashes[0]);
    }

    [Fact]
    public void Specialized_eval_can_reference_an_external_hash_previously_read_by_the_ordinary_adapter()
    {
        var hash = ExternalReferenceBytes(5);
        var bytes = Concat(EncodeExternalReference(hash), Header(8), Header(5, 0), Header(3, 1), [10, 4, 9, 0]);
        var resolves = 0;
        using var reader = new PineTreeBinaryEncoding.TreeDecoder<PineValue>(bytes);

        reader.Read<PineValue, PineTreeBinaryEncoding.PineDecoding<PineValue>>(
            new(
                resolve:
                _ =>
                {
                    resolves++;
                    return PineValue.EmptyList;
                })).Should().BeSameAs(PineValue.EmptyList);

        var state = new ExternalDecodeState();
        reader.Read<PineValue, ExternalBlobDecoding>(new(state)).Should().Be(IntegerEncoding.EncodeSignedInteger(9));
        resolves.Should().Be(1);
        state.Hashes.Should().HaveCount(1);
        state.Hashes[0].Should().Equal(hash);
    }

    [Fact]
    public void Constructor_hash_dictionary_reuse_resets_scope_and_does_not_alias_mutable_hash_input()
    {
        var firstHash = ExternalReferenceBytes(3);
        var secondHash = ExternalReferenceBytes(4);

        byte[] Encode()
        {
            var mutableHash = firstHash.ToArray();
            using var stream = new MemoryStream();

            using var writer =
                new PineTreeBinaryEncoding.TreeEncoder<object>(stream.Write, reuseReferences: true);

            writer.StartExternalEval(mutableHash, 0);
            secondHash.CopyTo(mutableHash, 0);
            writer.StartExternalEval(mutableHash, 0);
            writer.StartExternalEval(firstHash, 0);
            return stream.ToArray();
        }

        var first = Encode();
        Encode().Should().Equal(first);

        first.Should().Equal(
            Concat(
                Header(8),
                EncodeExternalReference(firstHash),
                Header(3, 0),
                Header(8),
                EncodeExternalReference(secondHash),
                Header(3, 0),
                Header(8),
                Header(5, 1),
                Header(3, 0)));
    }

    [Theory]
    [InlineData(0)]
    [InlineData(2)]
    [InlineData(3)]
    [InlineData(4)]
    [InlineData(5)]
    [InlineData(6)]
    public void Specialized_constructor_references_reject_non_hash_incomplete_and_forward_targets(int target)
    {
        var first =
            Concat(Header(8), EncodeExternalReference(ExternalReferenceBytes(1)), Header(3, 1), [10, 4, 1, 0]);

        var bytes = Concat(first, Header(8), Header(5, target), Header(3, 1), [10, 4, 2, 0]);
        var state = new ExternalDecodeState();

        Action decode =
            () =>
            {
                using var reader = new PineTreeBinaryEncoding.TreeDecoder<PineValue>(bytes);
                reader.Read<PineValue, ExternalBlobDecoding>(new(state));
                reader.Read<PineValue, ExternalBlobDecoding>(new(state));
            };

        decode.Should().Throw<PineTreeBinaryEncoding.DecodeException>()
            .Which.Error.Should().Be(new DecodeError.InvalidInternalReference(52, target));

        state.Hashes.Should().HaveCount(1);
    }

    private sealed class ExternalDecodeState
    {
        public List<byte[]> Hashes { get; } = [];
    }

    private readonly struct ExternalBlobDecoding(ExternalDecodeState state) : PineTreeBinaryEncoding.IDecoding<PineValue, PineValue>
    {
        public PineValue Blob(ReadOnlyMemory<byte> bytes) =>
            throw new InvalidOperationException("Unexpected generic blob decoding.");

        public PineValue List(PineValue[] items) =>
            throw new InvalidOperationException("Unexpected generic list decoding.");

        public PineValue? ResolveExternal(ReadOnlyMemory<byte> reference) =>
            throw new InvalidOperationException("Constructor was materialized.");

        public ValueResult<string, PineValue> Evaluate(PineValue expression, PineValue environment) =>
            throw new InvalidOperationException("Generic Eval was used.");

        public DecodeError Rejected(long offset, PineValue expression, PineValue environment, string reason) =>
            throw new InvalidOperationException(reason);

        public bool HasExternalEvaluation => true;

        public int MaximumDepth => 512;

        public PineValue EvaluateExternal(
            ref PineTreeBinaryEncoding.TreeDecoder<PineValue> decoder,
            ReadOnlyMemory<byte> reference)
        {
            state.Hashes.Add(reference.ToArray());

            if (decoder.ReadInlineListLength() != 1)
                throw decoder.Invalid("Expected one field");

            return PineValue.Blob(decoder.ReadInlineBlob());
        }
    }

    private readonly struct NestedExternalDecoding(ExternalDecodeState state) : PineTreeBinaryEncoding.IDecoding<PineValue, PineValue>
    {
        public PineValue Blob(ReadOnlyMemory<byte> bytes) => PineValue.Blob(bytes);

        public PineValue List(PineValue[] items) =>
            throw new InvalidOperationException("Unexpected generic list decoding.");

        public PineValue? ResolveExternal(ReadOnlyMemory<byte> reference) =>
            throw new InvalidOperationException("Constructor was materialized.");

        public ValueResult<string, PineValue> Evaluate(PineValue expression, PineValue environment) =>
            throw new InvalidOperationException("Generic Eval was used.");

        public DecodeError Rejected(long offset, PineValue expression, PineValue environment, string reason) =>
            throw new InvalidOperationException(reason);

        public bool HasExternalEvaluation => true;

        public int MaximumDepth => 512;

        public PineValue EvaluateExternal(
            ref PineTreeBinaryEncoding.TreeDecoder<PineValue> decoder,
            ReadOnlyMemory<byte> reference)
        {
            state.Hashes.Add(reference.ToArray());

            if (decoder.ReadInlineListLength() != 1)
                throw decoder.Invalid("Expected one field");

            return decoder.Read<PineValue, NestedExternalDecoding>(this);
        }
    }

    private static byte[] EncodeToBytes(PineValue value)
    {
        using var stream = new MemoryStream();

        PineTreeBinaryEncoding.Encode(stream, value);

        return stream.ToArray();
    }

    private static PineValue DecodeRootExpectingOk(
        ReadOnlyMemory<byte> sourceBytes,
        IReadOnlyDictionary<int, FrozenSet<PineValue.BlobValue>>? blobInstancesToReuse = null,
        IReadOnlyDictionary<int, FrozenSet<PineValue.ListValue>>? listInstancesToReuse = null,
        Func<ReadOnlyMemory<byte>, PineValue?>? resolveExternalReference = null,
        Func<PineValue, PineValue, ValueResult<string, PineValue>>? evaluate = null)
    {
        var decodeResult =
            PineTreeBinaryEncoding.DecodeRoot(
                sourceBytes,
                blobInstancesToReuse: blobInstancesToReuse,
                listInstancesToReuse: listInstancesToReuse,
                resolveExternalReference: resolveExternalReference,
                evaluate: evaluate);

        if (decodeResult is Result<DecodeError, PineValue>.Ok ok)
        {
            return ok.Value;
        }

        throw new Exception("Expected decoding to succeed, but got: " + decodeResult);
    }

    private static DecodeError DecodeRootExpectingErr(ReadOnlyMemory<byte> sourceBytes)
    {
        var decodeResult = PineTreeBinaryEncoding.DecodeRoot(sourceBytes);

        if (decodeResult is Result<DecodeError, PineValue>.Err err)
        {
            return err.Value;
        }

        throw new Exception("Expected decoding to fail, but got: " + decodeResult);
    }

    private static byte[] ExternalReferenceBytes(byte seed)
    {
        var bytes = new byte[PineTreeBinaryEncoding.ReferenceExternal256Length];

        for (var i = 0; i < bytes.Length; i++)
        {
            bytes[i] = (byte)(seed + i * 7);
        }

        return bytes;
    }

    private static byte[] EncodeExternalReference(byte[] reference) =>
        Concat(Header(7), reference);

    private static byte[] EncodeEval(byte[] encodedExpression, byte[] environment) =>
        Concat(Header(8), encodedExpression, environment);

    private static byte[] Concat(params byte[][] parts) =>
        [.. parts.SelectMany(part => part)];

    private static byte[] Header(int tag, int argument = 0) =>
        Int32Sequence((tag << 24) | argument);

    private static byte[] Int32Sequence(params int[] values)
    {
        var bytes = new byte[values.Length * 4];

        for (var i = 0; i < values.Length; i++)
        {
            BinaryPrimitives.WriteInt32BigEndian(bytes.AsSpan(i * 4, 4), values[i]);
        }

        return bytes;
    }

    // Independent walk over short-form ordinary values in the sharing fixtures.
    private static int CountReferenceMarkers(ReadOnlySpan<byte> encoded)
    {
        var count = 0;
        var offset = 0;

        while (offset < encoded.Length)
        {
            var header = BinaryPrimitives.ReadUInt32BigEndian(encoded[offset..]);
            var tag = header >> 24;
            offset += 4;

            switch (tag)
            {
                case 1:
                    offset += ((int)(header & 0xff_ffff) + 3) & ~3;
                    break;

                case 3 or 9 or 10 or 11:
                    break;

                case 5:
                    ++count;
                    break;

                default:
                    throw new InvalidOperationException("Unexpected ordinary value tag " + tag);
            }
        }

        offset.Should().Be(encoded.Length);
        return count;
    }
}

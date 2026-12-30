using Pine.Core.PineLanguage;
using System;

namespace Pine.Core.Encodings;

public static partial class PineTreeBinaryEncoding
{
    /// <summary>
    /// Errors that can occur when decoding a <see cref="PineValue"/> using <see cref="DecodeRoot"/>.
    /// </summary>
    public abstract record DecodeError
    {
        /// <summary>
        /// The input ended before the complete value was read.
        /// </summary>
        /// <param name="Offset">Offset at which more input was expected.</param>
        /// <param name="Expected">Description of the expected element.</param>
        public sealed record UnexpectedEndOfInput(
            long Offset,
            string Expected)
            : DecodeError
        {
            /// <inheritdoc/>
            public override string ToString() =>
                "Unexpected end of input at offset " + Offset + ": Expected " + Expected + ".";
        }

        /// <summary>
        /// The entry starting at <paramref name="Offset"/> has a tag that is not supported.
        /// </summary>
        public sealed record UnknownTag(
            long Offset,
            int Tag)
            : DecodeError
        {
            /// <inheritdoc/>
            public override string ToString() =>
                "Decoding of this PineValue type is not implemented for tag " + Tag +
                " at offset " + Offset + ".";
        }

        /// <summary>
        /// The entry starting at <paramref name="Offset"/> declares a negative length (item count or byte count).
        /// </summary>
        public sealed record NegativeLength(
            long Offset,
            int Tag,
            int Length)
            : DecodeError
        {
            /// <inheritdoc/>
            public override string ToString() =>
                "Invalid negative length for tag " + Tag + " at offset " + Offset + ": " + Length;
        }

        /// <summary>
        /// The entry starting at <paramref name="Offset"/> declares a length that does not fit in the remaining input.
        /// </summary>
        public sealed record LengthExceedsRemainingInput(
            long Offset,
            int Tag,
            int Length,
            long RemainingBytes)
            : DecodeError
        {
            /// <inheritdoc/>
            public override string ToString() =>
                "Length for tag " + Tag + " at offset " + Offset + " (" + Length +
                ") exceeds the remaining input length (" + RemainingBytes + " bytes).";
        }

        /// <summary>A padding byte was nonzero.</summary>
        public sealed record InvalidPadding(long Offset) : DecodeError;

        /// <summary>The encoded length exceeds the reader's addressable range.</summary>
        public sealed record UnsupportedLength(long Offset, int Tag, long Length) : DecodeError;

        /// <summary>
        /// The target definition index (byte address for legacy data) is unavailable or incomplete.
        /// </summary>
        public sealed record InvalidInternalReference(
            long Offset,
            long ReferencedAddress)
            : DecodeError
        {
            /// <inheritdoc/>
            public override string ToString() =>
                "Invalid reference at offset " + Offset +
                ": No completed definition for target " + ReferencedAddress + ".";
        }

        /// <summary>
        /// The evaluation delegate rejected an Eval, or no evaluation delegate was supplied.
        /// </summary>
        /// <param name="Offset">Offset of the Eval entry.</param>
        /// <param name="EncodedExpression">The already resolved encoded expression value.</param>
        /// <param name="Environment">The already resolved environment value.</param>
        /// <param name="Reason">The delegate's rejection reason, or a description of the missing delegate.</param>
        public sealed record EvalRejected(
            long Offset,
            PineValue EncodedExpression,
            PineValue Environment,
            string Reason)
            : DecodeError
        {
            /// <inheritdoc/>
            public override string ToString() =>
                "Eval at offset " + Offset + " rejected: " + Reason +
                " Encoded expression: " + EncodedExpression + "; Environment: " + Environment + ".";
        }

        /// <summary>
        /// The delegate for resolving external references returned no value for the reference
        /// in the entry starting at <paramref name="Offset"/>.
        /// </summary>
        public sealed record ExternalReferenceNotFound(
            long Offset,
            ReadOnlyMemory<byte> Reference)
            : DecodeError
        {
            /// <inheritdoc/>
            public override string ToString() =>
                "External reference at offset " + Offset + " not found: " +
                Convert.ToHexStringLower(Reference.Span);

            /// <inheritdoc/>
            public bool Equals(ExternalReferenceNotFound? other) =>
                other is not null &&
                Offset == other.Offset &&
                Reference.Span.SequenceEqual(other.Reference.Span);

            /// <inheritdoc/>
            public override int GetHashCode()
            {
                var hash = new HashCode();

                hash.Add(Offset);
                hash.AddBytes(Reference.Span);

                return hash.ToHashCode();
            }
        }
    }
}

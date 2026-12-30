# Allocation-Neutral Binary Tree Encodings via Pine

Use `Pine.Core.Encodings.PineTreeBinaryEncoding` for both the wire
format and reference traversal. Define a canonical mapping from the retained
tree model to Pine values; that mapping need not be materialized by the codec.
The Elm syntax implementation is a complete example.

## Compact wire format

Each entry starts with a one-byte tag. All numeric fields are unsigned and
big-endian. Every complete entry spans a multiple of four bytes, relative to
the start of the encoding. All padding bytes must be zero. The reader checks
padding, lengths and reference targets before using them.

| Tag | Entry | Bytes after the tag |
| --- | --- | --- |
| 1, 2 | Blob | UInt24 or UInt56 byte length, payload, then 0–3 padding bytes |
| 3, 4 | List | UInt24 or UInt56 item count, then that many entries |
| 5, 6 | Internal reference | UInt24 or UInt56 definition index |
| 7 | External reference | Three padding bytes, then a 32-byte hash |
| 8 | Eval | Three padding bytes, then expression and environment entries |
| 9 | Blob1 | One payload byte, two padding bytes |
| 10 | Blob2 | Two payload bytes, one padding byte |
| 11 | Blob3 | Three payload bytes |

The first tag of each pair uses UInt24. The second uses UInt56. The .NET
reader checks the full 56 bits before converting to an in-process length or
index. The input buffer and .NET collection sizes limit what it can materialize.

### Definition numbering

Start at zero for each independent encoder or decoder. Number each definition
when its header begins, before its children, in wire order. Blobs, lists,
external references and Evals all consume one slot. Internal references consume
none. Multiple roots in a shared session continue the same numbering.
A reference must name an earlier completed definition of the required type.
Reserving a list or Eval slot leaves it unavailable until its children have
been read and its value has been constructed. A reference to a completed Eval
reuses its result without invoking the evaluator again.

Specialized readers reserve the same slots as ordinary readers, including for
inline lists, Evals and scalars. They leave unmaterialized inline values
unavailable to references. A constructor hash is complete before the environment
is read and can be reused in a nested constructor position.

### Canonical writing and hashing

Use the shortest applicable encoding at each occurrence. Lengths, counts
and indices through `0xFFFFFF` take three bytes. Use the seven-byte field
above that boundary. An empty blob has tag 1 and length zero. A literal blob
of length one, two or three always uses its fixed tag. Retain the first
definition of each structurally equal value in the reference scope.
For repeated values, prefer a reference on equal encoded size. If the first
index needs a long reference and the literal fits in one word, write the
literal again. This consumes another slot and preserves the first index
for subsequent comparisons. Specialized encoders apply these choices within
the fields their profile allows to be referenced.

For example, a list containing two copies of the blob `42` (hex) encodes as

```text
03 00 00 02   09 42 00 00   05 00 00 01
```

The list reserves index 0. The blob receives index 1. Its second occurrence
uses index 1 because the four-byte reference ties the four-byte literal.
The flat SHA-256 digest for these twelve bytes is
`6034bbf19f17f898c58dcbb859ce0bf965d7397b4882350a16bf778abf3ed338`.

A zero first byte selects the legacy format for the entire scope. Legacy
entries have Int32 tags and byte-relative references. The reader accepts
these for interoperation with earlier writers. It also accepts well-formed
nonminimal compact headers. Applications requiring canonical bytes can
re-encode and compare. Older readers cannot consume compact files.

`PineValueHashFlat` hashes the canonical compact bytes. Regenerate flat
identifiers and persistent entries derived from binary encodings, including
declaration, SCC and prepared-cache identifiers. `PineValueHashTree` uses a
separate serialization, so tree hashes and constructor program hashes are
unchanged. This format does not change Pine evaluation.

## Constructor contract

For each retained constructor, define a real Pine expression `C` that constructs
its canonical value from a shallow environment. Encode:

```text
Eval(External256(hash(ExpressionEncoding.EncodeExpressionAsValue(C))),
     List(field0, field1, ...))
```

Here `hash` is based on the canonical representation as specified in [pine-value-encoding-and-content-addressing.md](pine-value-encoding-and-content-addressing.md).
Store constructor hashes as static compiler data and whitelist them on decoding.
`StartExternalEval` emits each distinct hash once per encoder scope. Later Evals
use an index for that external definition, saving 32 bytes for a short
reference or 28 bytes for a long one. Hash sharing is by all 32 content bytes,
independent of the retained-node comparer and without allocating a key object
per hash. Constructor programs and their hashes do not change.

Frontend-independent encoding specializations live in
`Pine.Core.Encodings.ValueEncodingExpressions`.
`BlobPadBytesTo4` consumes `[blob]` and returns a blob with three zero bytes
prepended to every input byte, preserving all values from 0 through 255. Its
static `BlobPadBytesTo4Hash` identifies that exact program without initializing
it. This is a byte transformation, not a string or frontend constructor.
Encoders using it must require an **output blob of at least 64 bytes** to
amortize Eval overhead. Additional content-only restrictions, such as an ASCII
gate in a string encoder, are permitted; cache-key encodings must use a fixed,
deterministic selection policy.

Flatten according to the **retained model**, not its canonical Pine shape.
An application uses `[function, argument0, argument1, ...]`. A constructor with multiple variable-size components needs explicit counts or retained subobjects:
`[moduleCount, module0, ..., name, pattern0, ...]`, or a separately constructed qualified-name object that is already retained in the model.
Never introduce a record/list wrapper just to mirror the canonical representation.

## Shared codec contract

`TreeEncoder<TItem>` writes list/blob headers, padding, indexed references and
external Evals. Visit fields in fixed order, use structural keys, and call
`TryReference` before emitting a new retained node. Dictionaries must never
determine traversal order. No depth sorting is required.
`StartBlob(length)`, `BlobChunk(bytes)` and `EndBlob(length)` support bounded-buffer
streaming: emit exactly the declared payload length between the header and final
alignment padding. Text conversion belongs in the model-specific codec, not the
shared tree writer.

`TreeDecoder<TItem>.Read<TNode, TAdapter>` uses a struct
`IDecoding<TNode, TItem>` adapter, avoiding interface boxing and captured
delegates. `TItem` may be `object` to share strings, qualified names, native nodes
and Pine payloads in the same reference table. All retained items are reference
types. Read numeric fields from inline blob spans directly into value types;
do not box them into that table.

Set `HasExternalEvaluation` to dispatch the expression hash through
`EvaluateExternal(ref decoder, hash)`. Consume `ReadInlineListLength`, typed child
reads and `ReadInlineBlob` directly. Allocate only the final nodes and their
owned arrays; no encoded expression, environment array, list wrapper, pending
Eval object or success wrapper is needed. Enforce arity, component counts,
field types, scalar validity, constructor whitelist and a suitable `MaximumDepth`.
For an unreferenceable inline field Eval, `ReadInlineExternalEval` reads its
whitelisted external expression hash (including shared hash references); the
adapter then consumes and validates the environment itself. For example, the
AST string adapter recognizes a padded blob inside its own string constructor
without allocating an intermediate blob. See its
[deterministic string policy](elm-abstract-syntax-binary-encoding.md).
Recursive adapters must also check available execution stack: a fixed nesting
limit alone cannot protect smaller OS thread stacks. The shared reader rejects
specialized reads when `RuntimeHelpers.TryEnsureSufficientExecutionStack` fails,
rather than allowing a process-fatal stack overflow.

This is a **restricted profile**: constructor positions admit a direct external
hash or a backward reference to an already-read external-reference entry.
The shared reader tracks those entries separately from materialized retained
nodes, passing an immutable source-backed hash slice to `EvaluateExternal` in
both cases. The external hash is complete before its Eval's environment is
read, so nested Evals may reuse an enclosing constructor immediately.
Inline environments and raw scalar blobs remain unreferenceable. Constructor
hash entries are not retained nodes and cannot substitute for a typed child.
Completed retained nodes remain referenceable. Ordinary Pine
decoding instead materializes every normal argument and preserves arbitrary Eval
callbacks, including their invocation order and rejection details.

Dispose every scope, including on failure. Scratch reference/frame buffers may
be pooled, but must be cleared; arrays retained by results must never be returned
to a pool. Keep input memory immutable while retained blob slices are in use.
The compact reader decodes in one pass. It keeps up to 16 definition slots
inline and rents larger arrays from a pool. A separate list of external
definition indices and source offsets lets specialized readers access hash
bytes without constructing expression objects. The legacy reader also maps
byte offsets to slots. On a cold or concurrent run each pool may need to
allocate backing arrays. Measure those costs separately from retained results.
Constructor-hash lookup has its own bounded reusable dictionary with inline
256-bit keys; its first-use/growth storage is additional scratch, not retained
constructor-program allocation.

Flattening removes temporary objects and their potential reference entries.
Keeping an already-retained subobject can instead amortize its object and index
cost across repeated uses. A deeper constructor boundary can enable reuse of
strings/qualified names/collections, but adds reference bookkeeping and may retain
more scratch capacity. Choose that boundary from measured sharing and allocation
costs, not just canonical tree shape. See the
[Elm AST implementation log](../explore/2026-11-14-reuse-pine-value-binary-encoding-implementation-log.md)
for concrete cold and warmed dictionary/index measurements.

## Required evidence

For concrete examples of every variant and boundary shape, assert equality of:
`specializedDecode(bytes) -> independent model-to-Elm encoding` and
`PineDecode(bytes, hash resolver, ordinary interpreter Eval) -> ElmValueEncoding`.
Also assert native round trips, exact cached payload preservation, sharing,
determinism, embedding and malformed-input rejection.

Compare the original and shared codecs in the same runtime using
`GC.GetAllocatedBytesForCurrentThread`. Prepare inputs and delegates outside the
measurement, warm explicitly, and report exact totals, repetitions and per-call
ranges. Measure first use separately in fresh processes. Include tiny, wide,
deep, shared and large streaming payloads. Pooling can remove steady-state
overhead, not retained-result allocations or all initialization costs; report
wire-size and lifetime tradeoffs rather than claiming an unmeasured universal zero.

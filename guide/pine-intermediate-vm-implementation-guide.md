# Pine Intermediate VM Implementation Guide

## Evaluation termination

The intermediate VM does not attempt to detect infinite recursion or other
infinite cycles. General nontermination cannot be detected completely, and
heuristic cycle detection adds work and allocations to the evaluation hot path.
Instead, callers control termination with explicit quotas and cooperative
cancellation.

### Quotas

`PineVM.EvaluationConfig` supports independent limits for:

- invocations, including eval and direct stack-frame invocations;
- loop iterations, counted when the VM takes a backward jump;
- live stack depth.

A `null` limit disables that quota. `EvaluationConfig.Default`, used by the
ordinary `EvaluateExpression` entry point unless the VM has a custom default,
allows 10,000,000 invocations, 10,000,000 loop iterations, and 100,000 live
stack frames. `EvaluationConfig.Unbounded` explicitly disables all limits.
Evaluation returns an
`EvaluationErrorReason.QuotaExhausted` after the corresponding counter or stack
depth exceeds the configured limit. Counter totals imported from direct
evaluation shortcuts are checked immediately after they are added.

Quota exhaustion means only that a configured budget was consumed. It is not
proof that the evaluated program would never terminate. Callers can inspect the
returned stack frames and inputs to look for repeated states when diagnosing
possible recursion.

### Cooperative cancellation

`EvaluateExpressionOnCustomStack` accepts a `CancellationToken` and returns an
`EvaluationErrorReason.CancellationRequested` when cancellation is observed.
The VM checks the token:

- before evaluation starts;
- before an invocation;
- whenever any jump instruction is executed.

Cancellation is cooperative. Native or precompiled work that does not observe
the token cannot be interrupted while it is running.

## Malformed code

The decoder builds an executable tree in one post-order traversal. It lowers
each malformed node to a literal `[]` that retains the original encoding for
diagnostics, and constructs valid parents normally.
The cache keeps full-tree validation separate: template recognition can reject
an encoding without preventing its execution. The VM never registers a
malformed encoding as the canonical identity of the substituted tree.

Constant callees follow the same rule during compilation. An empty-list
result participates in return layout inference like any other value.

Pass `reportMalformedExpression` to `PineVM.EvaluateExpression` or
`EvaluateExpressionOnCustomStack` to observe malformed code without changing
the substituted value. A notification fires once on each entry to an affected
branch, not once per malformed node. The root of each evaluation (including
each nested `Eval`) is also a branch. A condition belongs to the surrounding
branch; its true and false arms are separate branches. Untaken arms do not fire.

`LoadBranchExpression()` and `LoadEvalExpression()` return the original
`PineValue` encodings of the branch and the enclosing body, before substitution.
The application chooses whether to decode them. To find the malformed nodes for
this notification, pass the branch value to `ExpressionEncoding2026.DecodeExpressionFromValue`
and walk the result with `Expression.EnumerateSelfAndDescendants` and
`skipConditionalBranches: true`. `LoadEnvironment()` materializes the callee's
environment on demand. All three delegates can be retained after the callback returns.

The IR compiler emits one `Report_Malformed_Branch` instruction
at the entry of each affected branch, whether or not a callback is supplied.
The same cached instructions serve both cases. The instruction normally has no inputs.
For a wholly malformed constant `Eval` target it reads the callee environment;
the compiler supplies `[]` instead of opening a frame.
Well-formed branches have no reporting instruction. Reporting does not replay
the evaluation.

## Structured evaluation errors

`EvaluationError` contains a reason, evaluation work counters, and a bounded stack
trace ordered from the innermost frame to the outermost. Each stack-trace entry
retains the expression, frame input, selected instructions, and instruction
pointer. These objects are retained by reference, avoiding expression hashing,
input materialization, or display formatting on the evaluation path.

Consumers that need human-readable output can call
`EvaluationError.RenderDisplayString`. Rendering performs potentially expensive
derivations such as expression encoding and hashing only on demand.

## Instruction semantics and inspection

`StackInstruction.GetArity` describes operand counts on success.
It does not determine placement. Only the compiler's fragment builder uses
implicit operands. No executable opcode reads a stack pointer.

`LowerToFrame` builds explicit value definitions and uses from optimized blocks.
Local writes bind new versions. A read refers to the value at the point of
the read, even if the local is overwritten before the value is consumed.
Only arguments and locals live across blocks need fixed storage. The allocator
prefers the eventual destination, recycles temporaries at last use, and
schedules simultaneous transfers (including swaps) before the control
transfer. For an adjacent single-predecessor continuation and one result,
the allocator keeps the live definitions across the call. This is not
inlining: the call still runs, or hits the invocation cache, and writes its
allocated destination. Other continuations use the normal edge schedule.
Flattened returns borrow any already contiguous range. A successful `Select_Value_Const` defines
its last output on the fall-through edge only.

The engine recognizes three shared conditional programs. The following frames
are frontend conventions. Each call has the form `Eval(code, [code, ...])`,
where both occurrences of `code` produce the same encoded Pine expression.

| Internal body | Environment | Advances when |
| --- | --- | --- |
| `EqualAnyBody.Instance` | `[self, item, sequence]` | The head differs from the item |
| `ScanSliceBody.While` | `[self, sequence, offset, step, keys]` | A prefix matches |
| `ScanSliceBody.Until` | `[self, sequence, offset, step, keys]` | No prefix matches |

Use the body's `CallWith` method to emit a portable call and
`RecognizedCall.TryRecognize` to inspect one. Recognition requires an exact
frame with matching self. The body alone is an open program that may call
different code from slot zero. Scans accept computed keys and strides.
The compiler selects the scan instructions for nonempty literal lists of
nonempty keys and a positive constant Int32 step. Other calls retain ordinary
Pine evaluation.

`Equal_Any_Binary` compares the probe to list items or to individual bytes
as single-byte blobs. `Equal_Any_Const` uses a literal list. The earlier
list-guarded composition returns false for every blob. When a byte match
is possible, the compiler preserves that guard with `Is_List_Value`
before the shared membership instruction.

`Slice_Skip_Var_Equal_Any_Const` uses
each non-empty literal key's width to compare a window without
materializing a slice. The window starts at the slot-supplied skip count
times the literal multiplier, clamped to zero; invalid offsets and short
windows do not match. `List_Distinct_Equal` keeps the first occurrence of
each structurally equal item and returns an empty list for a non-list input.
It scans small lists directly and hashes large lists with stack or pooled
scratch space. It can read an unevaluated list directly, reuses the input
when no items are removed, and keeps deferred children in the result.
`List_Set_Index` replaces one list item without constructing a prefix and suffix.
It returns the input unchanged for a non-list or invalid index.

`Scan_Slice_While_Const` and `Scan_Slice_Until_Const` start at a slot-supplied
byte or list-item offset and advance by an independent positive constant step.
They return the first visited non-match or match, respectively, or the first
visited offset at or beyond the sequence end. The exit test is
`equal(length(skip(offset, sequence)), 0)`. A non-integer offset or an
empty remainder returns the supplied offset unchanged. Negative offsets
inspect the prefix at zero. If advancing, the VM skips repeated tests of
that prefix and resumes at the first nonnegative offset on the same stride.
The older `Scan_Slice_While_Clamped_Const` and `Scan_Slice_Until_Clamped_Const`
variants preserve the explicit clamp and invalid-offset result (`[]`) of the
previous templates. Each key sets its own window width. Shorter remaining
windows do not match. Each advance counts as one loop iteration and one unit
of logical work (the negative-prefix shortcut caps its charge at one above
the largest configurable iteration limit). The VM checks
cancellation between bounded chunks. The VM compiler selects these instructions
from portable Pine scan templates with fixed keys and stride, and uses the
until scan for open-record field names. Parser leaves can use the same scan
implementation directly.

`List_Find` searches a list in the chosen direction and treats only Pine's
true value as a match. Its Eval-free predicate sees `[item, capture0, ...]`,
with captures supplied by caller slots. A match jumps and defines the whole
item and, optionally, its zero-based index in the original list. A miss
(including a non-list source) falls through without writing either slot.
The VM prepares predicates once. A builtin `equal` between a projected
item field and a captured slot uses a direct loop that does not wrap missed
concrete items. Other predicates use a prepared evaluator with short-circuit
conditionals and the ordinary Pine builtins. The VM charges one loop iteration
per tested item and checks cancellation between chunks. The VM compiler can
lower a portable Pine search template to this instruction after the frontend
proves the search starts at the first or last item of the original list.
The portable expression remains executable without this lowering.

`List_Cursor_Init` captures a source list and direction in a frame-local
cursor. `List_Cursor_Next` advances a native index and yields the item or a
constant field projection on fall-through. Exhaustion (including a
non-list source) jumps without writing the output. `List_Cursor_Index`
separately reads the current item's original zero-based index as a Pine
integer, even in reverse. Use it on the path that needs the index, such
as after a search match. An index is unavailable before the first
successful advance or after exhaustion. Reinitializing a cursor restarts it.
Loop bodies use ordinary IR and ordinary back-edge accounting. The cursor
does not materialize list slices or concatenate deferred segments.
These instructions are available to explicitly assembled frames only.

Fixed-width word opcodes address a separate `ulong[]` bank; frames with no
word slots allocate no word array. Slots start at zero. The opcode determines
the bank for each operand and `WordWidth` selects 16, 32, or 64 bits. Narrow
results are zero-extended in storage. `Word_From_Integer` truncates a Pine
integer to its low two's-complement bits; signed and unsigned `Word_To_Integer`
opcodes select the interpretation at the exit. The blob conversions instead
read the low big-endian bytes or write an exact-width blob, including leading
zeros. Shifts use an unsigned count without wrapping it; a count at or above
the width fills the result with zeros, or with the sign bit for signed right
shift. Frontends such as Elm that mask shift counts must do so explicitly.

VM lowering can keep a single-use Pine bitwise chain in the word bank when
`bit_or [bit_and [input, ones], zeros]` establishes a common supported width.
It preserves non-blob inputs' empty-list result and converts the surviving
output back once. Calls and returns still use ordinary Pine value slots.
The Elm frontend combines nested, saturated calls to the verified bundled
`Bitwise` definitions into a 32-bit region. It normalizes the inputs at
entry and chooses signed or unsigned integer interpretation at the exit.
The region remains an ordinary Pine expression for any backend. The expression
inliner compares the estimated cost of a call with the cost of splitting
a fixed-width chain when substituting branch-producing arguments. CFG
inlining can still pass already computed argument slots into the chain.

Record projections track demand per operation result. Two reads in one batch
can therefore select different record layouts or leave one unknown source
untouched. Within an allocation region, indexing a freshly built list can
refer directly to the selected input definition. This removes assignments
for unobserved tags, names and payloads, but not calls or other observable work.

List lowering absorbs literal definitions before slot allocation. A literal-only
prefix uses `Build_List_With_Prefix`; interleaved literals use
`Build_List_With_Literals`, whose inspection listing shows one item per line in
construction order. Literals needed by other operations still get slots. Their
writes can batch across independent operations within an allocation region when
their destination slots are untouched, but not across calls or control transfers.
These contractions reduce physical dispatches and slot traffic without dropping
logical work.

`Merge_Equal` has two inputs: a new value and an earlier candidate. It writes
the candidate on equality, otherwise the new value. `Build_List_Or_Reuse`
accepts a literal prefix, `TakeCount` item slots and one final candidate slot.
It compares kind, length, prefix and items before constructing a result. Both
opcodes can write back into a source slot. They are supported by the runtime
and persistence layer but are not emitted by default. The
[experiment](../explore/elm-test-ir/value-merge.md) supplies the emission patch.

Branches, errors, traces and `pine-ir 2` use the same compact program counters.
The first request for `StackFrameInstructions.Instructions` disassembles the
executable, not a second program. `LogicalCount` preserves the cost represented
by each dispatch, including removed transfers and grouped literals. `SlotCount`
sizes the single reference bank; `LogicalSlotCount` is a diagnostic estimate
of uncoalesced storage, not a second allocation.

`IndexedInstruction` is the physical representation. Its `VmOpcode` contains
only executable operations; compiler-only kinds are consumed during lowering
or rejected at assembly. The transport and inspection format keeps the existing
instruction names. The immediate and side table index are interpreted by
opcode, not by the persistence format. Update
`InstructionOperands.Encode` and `Decode`, the dispatch handler, the value
lowering and `GetArity` together when adding an opcode. Slot operands in
`Input0`, `Input1` and `Destination` are absolute frame indices, independent of the PC.
For wide gathers a negative `Input1` encodes the complemented side-table
offset of the second and following inputs. The three-input slice stores its
third index inline. Ordered `Copy_Slots` schedules can read a scratch slot
written by an earlier pair; do not execute their pairs in parallel.
Only specialize a representation with a proof valid on every incoming path;
otherwise retain the generic operation. For example, the single-use list
tree rule preserves evaluation order, never exposes a partial list, and
retains the logical list counters. A proof of a blob length bound alone does
not permit changing the blob's width or interpreting it as a canonical integer.
The
[elm-in-elm profiling harness](../explore/elm-test-ir/README.md) compares the
stack, indexed and compact versions; the [CFG measurements](../explore/elm-test-ir/cfg-overview.md)
cover the value backend and compiler changes.

## Scoped function expressions

`InternalExpression.Expression.LetFunctions` groups functions with an entry
expression. Each `Call` names a function in the innermost block and supplies one
logical Pine environment. These variants are compiler-only: lower the whole
block with `FunctionBlockLowering.Lower` before binary encoding or execution.
To convert directly to canonical Pine, use `ExpressionConversion.ToCanonical`
with an explicit environment layout. `Packed` puts the logical environment in
one slot after the code table; `FlatArguments` expects a logical argument list
and puts its items directly after the table. Both emit existing `Eval` syntax.

## Lowering Pine values to C# locals

Generated workers take and return `PineValueInProcess`. Within a worker,
canonical integers and kernel predicates can stay in `BigInteger` and `bool`
locals. Nullable scalars represent operations that can return Pine's empty list
instead of a number or predicate. Lowering keeps an operand presence check
separate from its non-null result so Pine materialization can construct the
value directly on the successful path. Already-nullable results, such as
lifted arithmetic, use the same nullable-to-Pine factories without repeating
the empty-list conversion at every call site.

When a loop slot can hold either an input Pine value or a computed integer, it
retains the original reference until the slot is assigned a scalar. Numeric
consumers decode the original only on demand. Structural equality and
pass-through must not replace a noncanonical integer blob with its numeric
interpretation. Values that escape through a Pine consumer, such as a list
constructor, keep shared Pine storage instead of separately wrapping aliases.

Specialized entry guards compare descendants of materialized environments
directly, without allocating in-process wrappers for the comparison.

The C# emitter replaces forward jumps with `if`/`else` when the arms can be
isolated without hiding a label used by another edge or changing local scope.
It keeps the common continuation after the branch.
When a branch either computes a Boolean or supplies a constant and the next
condition is its only reader, a short-circuit expression replaces that local.
It forwards invariant copies only when their first assignment
dominates their reads and every later assignment supplies the same value.
It also forwards a single-use computation into an immediately following
assignment, return, or Boolean test when that preserves its evaluation and type.
It also substitutes a direct literal reference for an unmodified local that is
read only once, including `true` and `false` for plain Boolean locals. Tests of
plain Booleans use the value or its negation directly; nullable Booleans still
compare against the matching literal so that an absent result is neither true nor false.
A leading loop exit that compares invariant integers can then run once before
the loop. Cancellation checks remain at their original entry and backedge
positions.

## Evaluation work counters

`EvalWorkCounters` contains execution work, excluding cached metadata derivations.
`EvalWorkCountersFormatting.FormatCounts` and `FormatAllCounts` both include
all evaluation counters. `DirectInterpreter.Counters` records external entries separately from
recursive expression visits, with per-kind counters except for trivial labels.
Label visits remain included in the aggregate expression count.

`InstructionCount` measures logical work and still drives cache admission.
`PhysicalDispatchCount` counts actual interpreter opcodes, not direct evaluator
work or synthetic continuations. `SlotCopyCount` counts explicit moves and
cycle saves, not argument initialization or call results. `FrameCount` counts
ordinary frames including replacements. `FrameSlotCount`, `LogicalFrameSlotCount`
and `ArgumentSlotCount` are cumulative physical, uncoalesced and input slots,
not peak live state. `PhysicalListBuildCount` counts actual VM list builds;
`ReifiedListBuildCount` counts the subset replacing fixed list trees.
`MergeCheckCount` and `MergeReuseCount` count merge operations and replacements
of distinct references. `ListReuseCheckCount` and `ListReuseCount` count
checked builders and avoided constructions. A reuse hit still counts as a
logical build and its items, but not as a physical construction.
These fields are present in standard text and JSON without a profiler.
Instruction and evaluation-event tracing observes the optimized program directly.

Only application reporting needs full counter snapshots at each frame entry.
Ordinary frames keep the instruction and stack-frame counts used by the
admission policy. Tail replacement inherits the replaced frame's baseline.
Transient cache probes can hash a list range and compare it to an existing key
without allocating a suffix. Publishing a key still materializes its arguments.
`BuildListItemCount` counts immediate list slots, including literal prefixes and
direct evaluation, rather than sizes of referenced subtrees. It is rendered
immediately after `BuildListCount` in both text and JSON. Evaluation-work-counter snapshots use the test
helper `ShouldBeWithDiff` to display bounded, multi-line difference hunks.

VM reports, errors and live evaluation events expose `CountersByOrigin` /
`LoadCountersByOrigin`. `EvalWorkCountersByOrigin.Total` sums only `VirtualMachine`
and `DeferredTemplateValueMaterialization`. Allocating and reconstructing deferred
runtime values is evaluation work, not shared metadata derivation work.
The snapshot's separate `CachedWorkCounters` contains template recognition attempts
(`ExpressionTemplatePlanParseCount`) and their direct-interpreter work
(`ExpressionTemplatePlanParsing`). Reports and errors also expose it directly.
Frame baselines subtract both categories independently.

`CachedWorkCounters` is a reusable value record, independent of the collector:
an evaluation or a cache container can populate and aggregate snapshots.
Only template recognition is currently instrumented here; expression parsing,
encoding, reduction and sequential-IR compilation are not yet counted.
Cached derivation work depends on cache state and is **not deterministic per VM
or request** when workers share caches: attribution depends on who wins a race,
and concurrent cache factories may perform redundant work. Do not equate attempts
with distinct cache entries. `CachedWorkCountersFormatting` renders this work
separately; phase reports and JSON preserve both categories without adding cached
work to evaluation totals or invocation/loop budgets.

`EvaluationConfig.MaterializeResult` defaults to `false`, preserving lazy root
results. Consumers that will materialize the result immediately, such as Elm test
instrumentation, set it to `true` so the final snapshot includes that work.
Evaluation counters exclude compilation and diagnostic serialization. Even execution
work comparisons require a controlled invocation-cache policy and configuration.

## Concurrent compilation and cache ownership

The intermediate VM's default parsing, expression encoding, template-plan,
sequential-IR compilation, and reduction caches support concurrent access.
Different expressions can compile concurrently on the same VM, so a reduction
cache must support simultaneous reads and writes even though compilation of the
same expression is coordinated.

Caller-supplied caches and diagnostic callbacks must also be safe for concurrent
use when sharing a VM. `PineVMSharedCaches` provides thread-safe compilation caches
for reuse across VM instances with identical compilation configuration.

Pass `PineVMSharedCaches.ExpressionCompilations` through the typed
`expressionCompilationCache` argument. That cache owns both root entries and
static-dispatch preparation, recursive instruction bodies, and template entry
resolution. Sharing only the legacy root lookup/build delegates does not share
the auxiliary static-dispatch cache. The typed cache and custom delegates are
mutually exclusive; custom storage remains supported.

Static compilation caches retain immutable code/contracts, not invocation
buffers, counters, arguments, or their originating VM. A fresh per-test VM still
gets its own invocation-cache execution scope. Compilation configuration
(including native/override boundaries and inlining policies) must remain
identical for the lifetime of a shared compilation cache. Structural template
plan caches remain independent and may be shared across compilation policies.

## Optional invocation-cache statistics

`InvocationCacheStatistics` is an explicit observer, not part of invocation
storage. Pass a collector via the `statistics` constructor argument of
`InvocationCacheExecutionContext` to observe VM-facing operations once,
including local-buffer hits. Omitting it installs no observer and performs no
collection work on cache operations. Snapshot requests do not enable collection
retroactively.

Recording threads use independent counter shards, so even a shared observer
does not serialize workers on one statistics lock. A thread registers its shard
on first recording; later records synchronize only with snapshot readers of
that shard. Snapshots freeze all registered shards in a fixed order before
aggregating, preserving a consistent, immutable, cumulative point-in-time view.
Counters from threads that have exited remain included. Snapshots retain only
expression keys and numeric counters, not invocation arguments or return values.

`ElmTestRunCacheSession` defaults to no collector. Callers that need counters
can supply `cacheStatistics: new InvocationCacheStatistics()` and read
`GetCacheStatisticsSnapshot()`. This method and `CacheStatistics` return `null`
when collection was not enabled. Generational storage diagnostics remain
available independently from `GenerationalInvocations.GetStatistics()`.
Policy-learning simulations still collect the operation counts consumed by
their cost model; this opt-out does not remove those algorithmic inputs.

## Compilation Units and Specializations

When compiling Pine expressions to sequential representations, the most common specialization targets a subset of `Environment` values. Under such constraints, expressions that depend on `Environment` can be reduced and simplified at compile time.

In common configurations for a minimal number of specializations, the VM uses separate constraints on `Environment` values only to fix the environment components which encode functions in a mutually recursive group to concrete values.

Perhaps the most important use case for constraints on `Environment` values is recognizing recursive and mutually recursive functions.

Recognizing recursive functions as such at compile time is important for thorough optimization. For this reason, the VM compiles each strongly connected group of expressions as a single unit.

> Note: SCC compilation unit not yet implemented in PineVM, remains TODO. Will probably not arrive before CFG implementation cleanup.

## Performance Optimizations

### Optimized Invocation Interfaces

In canonical representations of programs, we package all arguments into a single value and pass it to the `Eval` environment. Since `Environment` is the only kind of reference in the Pine language, the arguments packed in there must also include program code at least when using recursive functions.

An early implementation of the VM stayed close to the canonical representation for inputs to and outputs from `Eval`: One value in and one value out.

Most of the lists used to package eval inputs and outputs are short-lived because they are immediately deconstructed on the other side.

And since every list creation adds significant runtime overhead, avoiding them is an important lever for improving runtime efficiency.

Known recursive callees use `Invoke_StackFrame_Const` with an interface derived
from the prepared expression, even without an environment constraint. Fixed function-group
references and other eliminated inputs are not runtime parameters. The call
retains the selected constraint and a shared, lazily compiled target, so
recursive back-edges do not require expression lookup or specialization scans.
Body compilation is separate from interface preparation; preparing a recursive
call does not demand completion of the callee's body. The compilation-cache owner
shares these contracts across entry points, template plans, and compatible VMs,
keyed by expression and constraint.
Retaining a lazy target does not keep its originating VM alive.
Automatic code constraints concern direct callee-code projections, not
code-shaped program data or arguments used to compute a function. They do not
freeze whole environments. Template entry specialization fixes function-group
containers rather than individual embedded encoded-expression values, avoiding
a new specialized generic wrapper for each dynamically generated code value.

Argument forwarding projects through constructed nested lists rather than
building an environment envelope first. Computations containing `Eval` are
evaluated before projection and shared through locals, including unused
arguments that can fail. If a known call supplies one of those arguments,
its return slots are bound once in source order. Each subsequent parameter
reads the path it actually needs. A saturated single-environment template can
select this direct-call path; an escaping partial application is still code.
Common-subexpression analysis also spans the projected
arguments so pure producers are not duplicated. The same interface selection
applies to template invocations with statically known function-group components.

`StackFrameInput` retains the environment constraint alongside the runtime
arguments. Equality, in-memory and persistent invocation-cache keys, and
diagnostic value reconstruction include those fixed inputs; identical dynamic
arguments under different constraints must not share a cached result.
Persistent-cache predicates can read fixed inputs from that constraint; when a
removed input is no longer reconstructible, the size-based policy declines
persistence rather than using incomplete input data.

Known calls also carry a `ReturnValueLayout` inferred from the prepared expression
and constraint, including across recursive calls. Varying components occupy
independent return slots in the existing frame; fixed list structure, record
field names, and invariant tags do not occupy slots. Nested alternatives flatten
their payloads, and inactive payload slots are neither read nor serialized.
Repeated alternatives with the same distinguishing field and arity widen
the varying payload rather than losing the outer shape. A two-field and a
three-field alternative can thus share a discriminator and reserve a guarded
third-field slot. No source language or tag names enter the proof. Constant
list arms are deconstructed at compile time. Closed recursive call regions
also infer their return contracts rather than mandating one canonical value.

The default proof budget of 32,768 work units covers the whole inference,
including joins, comparisons and recipe expansion. Fixed-point inference
also bounds depth, iterations, callees, alternatives and the number of return
slots (256). When a proof is incomplete the usual single-value interface
remains valid. See the [choice pipeline measurements](../explore/elm-test-ir/choice-spreading.md).

The compiler projects direct consumers from those slots and constructs the
canonical tree only where it escapes. Finite alternatives use compact keys;
`ReturnValueTaggingPolicy.Default` controls this release-time tradeoff: blobs
shorter than five bytes retain their original values, while larger blobs and
lists can receive compact tags. Set `MinimumBlobSize` to `null` to disable tagging
entirely, or change the byte threshold to tune it. Mixed alternatives use
collision-free keys; each persisted layout records its actual keys, independently
of the current policy.
`Select_Value_Const` maps a key to an arbitrary literal value without a case
count limit. A missing key either supplies the required literal fallback or
takes the specified jump without producing a value. CFG simplification composes
these maps with projections and comparisons.

`InvocationResult` is a borrowed component view: retain it only while the frame
storage is valid, or copy/materialize it. If the target and source layouts
differ, project paths and translate discriminators directly, without creating
the common parent. Buffered, concurrent and generational caches own snapshots
of active components, not the entire frame bank. Policy and statistics
decorators forward the same contract. Representation-aware persistent cache
entries use a versioned layout identity and encode only active components;
reloading feeds compiled callers without constructing canonical envelopes.
Compilation and invocation compare structural contracts without recursively
rehashing embedded program values; the stable persistence hash is computed lazily.
Eligible component entries bypass a legacy canonical memory tier rather than
allocate an intermediate tree merely to populate it. Legacy cache and observer
interfaces continue to receive canonical values when required.

### Expression Templates and Deferred Evaluation Chains

An expression template constructs an encoded Pine expression from an environment.

The optimization described in this section is motivated by the frequented occurrence of these forms, driven by frontend compilers often using it to represent curried functions and partial application.

Frontend compilers use such templates to represent curried functions that escape as values:
incremental application of a function of unknown origin is represented by nesting each
argument in another `Eval` expression. Intermediate results contain earlier environments
as literals in the encoded expression for the next application.

The optimization replaces repeated construction, parsing, and evaluation of these
intermediate encoded expressions with a shared structural plan and collected environments.
It defers **value construction**, not execution of arbitrary computations. Upon reaching
the terminal expression, the VM forwards its arguments directly where possible, rather
than constructing and then deconstructing its canonical environment.

#### Recognition and semantic contract

Initially, intermediate template expressions support only `List`, `Litral`, and
`Environment`. `Environment` may occur in any list item, including multiple times per
level. Recognition uses the current compact 2026 expression encoding only; legacy 2024
constructors use ordinary evaluation instead. The terminal expression may contain arbitrary Pine computations.

Constructor-only syntax is necessary for this initial scope, but is not sufficient to
prove a recognized chain. Recognition tracks each stage's environment symbolically and
establishes a finite sequence of stages, invariant terminal code, and recipes for the
values constructed from collected environments.

For example, in schematic expression notation,
`List([Litral("Litral"), Environment])` constructs an encoded literal whose payload
depends on the supplied environment. A recognizer cannot cache one fixed terminal AST
for all applications of this template, so this case is outside the initial fixed-terminal
scope.
Putting `Environment` in an encoding tag or another code-structural position can make
the expression kind or validity dynamic. Recognition must prove that environment
references preserve the chain's code structure and can be represented by recipes
referencing the collected environments. It falls back at the first stage where this
cannot be established.

For a recognized chain requiring `n` further applications, let `E_1, ..., E_n` be the
successive supplied environments, `B` the invariant terminal code, `R_k` the exact
intermediate-value recipe after `k` applications, and `G` the terminal-environment recipe.
Constants already present in the entry value are part of these recipes. The contract is:

```text
Before saturation (0 <= k < n):
    ordinary application result = instantiate(R_k, E_1, ..., E_k)

At saturation:
    ordinary application result = evaluate(B, instantiate(G, E_1, ..., E_n))

Optimized terminal invocation:
    supply projections of G directly, without constructing G
```

Recipes describe value construction and references to collected environments, not suspended arbitrary
expressions. An underapplication returns the corresponding deferred intermediate value.
With overapplication, the VM executes `B` and then applies remaining environments to
its result. "Terminal" is relative to this plan, not necessarily to the enclosing
application chain.

Failure to recognize a chain is not a program error. In particular, recognition must
not report an error merely because a future stage would construct malformed code:
construction preserves the value exactly. Only a later `Eval` substitutes `[]`
for malformed nodes. Recognition of unfamiliar values has a bounded-work policy
and falls back to ordinary evaluation when its budget is exhausted.

#### Shared plans and immutable intermediate values

The shared structural plan contains terminal code, stage transitions, and recipes for
intermediate values and the terminal environment, including constants already present
in the entry value. A shared-plan dictionary is keyed by that concrete entry value;
factoring different entry values into a common structural identity is not required.

Each intermediate `PineValueInProcess` holds a plan reference and the environments
supplied by successive `Eval`s. These collected environments are not part of the
dictionary key or cached plan, so varying them does not create new dictionary entries.
Continuing a recognized chain reuses the plan reference without materializing the
intermediate value for another cache lookup. The applicable intermediate-value recipe
follows from the chain description and the number of supplied environments.

Every intermediate value is represented as an immutable `PineValueInProcess`, just as
other in-process values. Allocating a small instance for each encountered `Eval` is
acceptable; avoiding these allocations is not a primary goal. Applying a partial value
produces a new value without mutating the original, so the same partial application can
be independently reused with different arguments. Internal memoization must preserve
these immutable value semantics.

When compilation establishes an intermediate template expression's shape, its instructions can
create this representation directly. They need not first construct a concrete encoded
Pine value and then rediscover its structure. Runtime recognition and caching remain
available for externally supplied or otherwise unknown values; this optimization does
not require a new frontend encoding or a new observable Pine value kind.

Recipes share common structure rather than expanding an independent tree for every
nesting level. Intermediate recipes and their derived metadata can be prepared on
demand. Extending a chain must not repeatedly copy the complete prefix of collected
environments. Multiple references to one environment share the value and reusable
derivations rather than duplicating the value. The storage representation is not
prescribed, but chain bookkeeping should be linear in the number of applications,
excluding recognition and work required by consumers.

#### Direct terminal argument and guard projection

For the parameter layout inferred for the terminal expression's unconstrained
compilation, derive an argument recipe for each parameter path `p`:

```text
ArgumentRecipe[p] = project(G, p)
```

Simplify these projections before invocation. Prefer a constant, a collected environment,
or a path within that environment over building enclosing lists. Construct a list only when
the requested argument actually includes that list. Projection must preserve Pine's
path semantics, including missing fields and list/blob distinctions.

For example, if `G = [constantFunctions, E_1, [E_2, E_1]]`, a parameter at `[2, 1]`
receives `E_1` directly: neither the inner pair nor the enclosing environment is built.
This also allows unrelated environment components to remain unmaterialized.

Here, "unconstrained interface" means the inferred `StaticFunctionInterface` of the
generic compilation, not `StaticFunctionInterface.Generic`, which forwards the whole
environment as one parameter. If terminal code genuinely consumes the whole
environment, its recipe remains available as an in-process value.

Specialization selection also uses projections of `G`. Guard paths may descend below
a forwarded parameter or inspect components not independently exposed as parameters.
They must not require canonical environment reconstruction just to select instructions.
Keep structural recipes separate from compilation-specific entry-point adapters, so
recompilation and future parameter layouts do not constrain the value representation.
Native or other consumers that require a concrete environment can use the same `G`
recipe as a fallback.

After projection, an invocation should not retain the entire chain or unnecessary
environment roots merely through its adapter or backing storage. Retain only data
needed by the selected invocation and its resulting values.

#### Demand-driven observation and materialization

Using an intermediate value outside another `Eval` is not inherently a reason to fully
materialize it. Returning it, storing it in a list, or forwarding it to another function
can preserve the same deferred representation. Representation-aware consumers resolve
only what they demand: known kind or length from recipe metadata, an individual field
from its projection, or relevant components for an equality comparison.

Full materialization is a fallback when a consumer requires a concrete Pine value and
has no representation-aware implementation. Reaching `B` is an execution boundary,
not a requirement to materialize intermediate encoded expressions or `G`. Materializing
an intermediate value need not discard its plan and collected environments if later invocations can
still reuse them; their retention must be weighed against memory lifetime.

Materialization reconstructs the exact Pine value, not merely an equivalent executable
expression. This matters when different accepted expression encodings decode to the
same AST. Equality and hashing must agree with concrete value semantics; shortcuts
based on plans and collected environments are valid only when they prove that agreement.

#### Evaluation order, limits, and accounting

Bypassed logical `Eval` invocations are not counted in `InvocationCount`. We introduce a new work counter specifically for the `Eval` operations saved by this consolidation mechanism, and another new work counter for non-terminal materialization of intermediate values.

`TemplateConsolidatedEvalCount` includes bypassed nonterminal applications and any elided
terminal `Eval` wrapper. An invariant constructor terminal has no such wrapper.
Materialization performed during an evaluation is charged to that evaluation, even when
the intermediate value originated in an earlier evaluation.

### Inlining Using the Control Flow Graph

As part of compiling expressions into sequential representations, we inline some invocations based on the control flow graph.

That inlining is not limited to a single level.
For example, Pine code compiled from the frontend code shown below can be inlined so far that the representation of `skipIdentifier` contains no invocations at all (the recursion in `skipToIdentifierEnd` is represented as a loop).

```Elm

skipIdentifier : String -> Int -> Int
skipIdentifier source offset =
    if isIdentifierStart (String.left 1 (String.dropLeft offset source)) then
        skipToIdentifierEnd source (offset + 1)

    else
        offset


skipToIdentifierEnd : String -> Int -> Int
skipToIdentifierEnd source offset =
    if isIdentifierChar (String.left 1 (String.dropLeft offset source)) then
        skipToIdentifierEnd source (offset + 1)

    else
        offset


isIdentifierStart : String -> Bool
isIdentifierStart character =
    case character of
        "_" ->
            True

        "a" ->
            True

        "b" ->
            True

        _ ->
            False


isIdentifierChar : String -> Bool
isIdentifierChar character =
    case character of
        "_" ->
            True

        "0" ->
            True

        "a" ->
            True

        "b" ->
            True

        _ ->
            False

```

While inlining decisions can be predicated on code size, the Pine expression node count is not part of such a gating.

Instead, size-based gates use counts closer to the number of instructions in the final representation, which can differ significantly.

For example, when compiling the Elm function `isIdentifierChar` from the example above, we emit a Pine condition node for each of the case arms.

However, since the patterns are constant values and contain only a literal expression, all these arms end up as a single map instruction in the sequential IR.

Adding more case arms increases the Pine expression size, but the sequential IR size remains constant.

But inlining does not stop there. For example, multiple instances of `skipIdentifier` can be inlined in another function, resulting in multiple local loops.

# 2026-12-06 - Changing Failure Semantics to Support Non-Strict Evaluation

The failure semantics used so far severely limit evaluation. We want to fix this now by changing the language semantics:

A computation that the caller never demands must not cause the requested result to fail or block, even if the runtime starts it speculatively.

We aim to use non-strict evaluation for different purposes:

+ Support modeling using semantically infinite data structures (like e.g. Haskell)
+ Optimize for response times via deferring computations not immediately observed.
  + For example see `2026-11-22-context-and-direction-for-runtime-optimization-in-pine.md`

Note:

+ Where doing work up front can’t make an otherwise successful computation fail or get stuck, deferring that work is a performance choice. Profiling can guide that choice, just as it can guide uptiering a frequently called function.
+ Pine’s default strategy is profile-guided speculative evaluation: The runtime uses profiling to decide which computations to start before they’re demanded. If speculative work exceeds its budget and is still undemanded, the runtime can stop it and leave it for later demand.
+ Implementations may offer more aggressive speculative evaluation to favor throughput over response time, without changing the language’s non-strict semantics.

We see two categories of solutions:

+ Keep returning an error on failure but constrain observation.
+ Remove the error and substitute a default value on failure.

These alternatives put in other words:

+ *Preserve the failure*. Speculation may discover it early, but it becomes an evaluation error only when the requested result needs the failed computation.
+ *Substitute a fallback*. Define a value for the operation to return in that failure case.

We prefer the latter option, since it simplifies or eliminates the need to specify the rules for when an evaluation error becomes visible.

Ordinary evaluation returns `[]` in a fallback case without reporting that a fallback was used. A caller cannot distinguish it from a literal `[]`.
A diagnostic evaluator can report fallback use, but its visibility rules are project-specific.

Pine’s fallback rules apply to Pine operations. A frontend can represent source-language computations, failures, and state transitions as ordinary Pine data. Its runtime then determines when those computations are demanded and how the source program observes their outcomes.

## Switching to Non-Strict Decoding

Together with the failure semantics, we change the decoding of expressions to become non-strict.

`Eval` uses the tags, field order, and arities in the [expression encoding table](../guide/pine-language.md#expression-encoding). What changes is the unit of decoding: `Eval` recognizes one node, not a recursively validated expression tree.

+ A node must be a nonempty list with a canonical tag and the arity specified for that tag. For `Builtin`, the name field must be the canonical string encoding of a known Pine builtin. An unknown name, a noncanonical name encoding, or the wrong number of fields makes the `Builtin` node itself malformed; its input is not needed.
+ `Litral` payloads and `Label` labels are arbitrary Pine values. They are data, not expression children, even when they look like encoded expressions.
+ A malformed node denotes a literal `[]`, whether it occurs at the root or in a child position. A well-formed parent keeps its meaning and uses that `[]` just as it would any other value. For example, a malformed condition selects the false branch, because only Pine's true value selects the true branch.

This rule is for evaluation. A tool whose purpose is to validate a complete canonical encoding can still traverse every child and report precisely which node is malformed. Successful evaluation is not proof that the input was canonically encoded.

## What the Caller Demands

The contract specifies observations, not a traversal order. Constructing a list need not compute its elements; asking for its length, its first element, and its fully materialized value are different demands. Similarly, `Eval` needs its environment only to the extent that the decoded expression uses it.

The following are conformance cases. `bad` stands for a malformed encoding, such as an empty blob, in an expression position. `loop` stands for a valid computation that never returns. The numbers denote Pine integer values.

| Requested observation | Required outcome |
| --- | --- |
| `Eval` with `bad` as its code and `loop` as its environment | `[]`, without waiting for the environment |
| `Eval` with the encoding of literal `7` as its code and `loop` as its environment | `7`, without waiting for the environment |
| A conditional whose selected branch returns `7` and whose other branch is `bad` | `7` |
| Fully materialize a two-item list expression whose first child is `bad` and whose second child is literal `7` | `[[], 7]`, not `[]` |
| `head([7, loop])` | `7` |
| `length([loop])` | `1` |
| Fully materialize `[7, loop]` | No completed value. Divergence does not denote `[]`. |

These cases separate two implementation steps. Local decoding fallback can be implemented and tested first with finite inputs. It does not by itself satisfy non-strict execution: an evaluator that computes the environment before evaluating a literal callee still blocks on the second case.

## When the Host Stops Evaluation

Caller cancellation and exhaustion of a configured evaluation quota mean that the host stopped the request without producing the requested value. Neither is a Pine operation returning `[]`. An invalid VM state is an implementation error and must still be reported as such.

Exhausting a *speculative* budget stops only the undemanded attempt. The runtime must not cache `[]` as its answer or make the caller wait for it. If the computation is later demanded, it must have the same meaning as if it had never been started.

## Compatibility

This is an intentional breaking change for NuGet consumers. We do not need a compatibility mode for the old crash behavior. One repository consumer that does rely on it is the [Elm runtime-failure emitter](../implement/Pine.Core/Elm/ElmCompilerInDotnet/ElmRuntimeFailure.cs): it evaluates a diagnostic string as Pine code so that decoding fails. Under the new rule that expression returns `[]`. If Elm needs to preserve the diagnostic, its frontend and runtime must represent and observe it explicitly; Pine does not special-case diagnostic strings.

## Decision and implementation handoff (2026-12-06)

The phases below supersede the earlier preference for an empty-list fallback. Non-strictness determines **whether an observation needs a node**; it does not require that a malformed node, once needed, produce `[]`.

### 1. Today: node-local decoding, demand, and host stops

Decode one expression node at a time. A malformed child does not invalidate its parent. Keep the existing evaluation failure for a demanded malformed node for now; do not expose that failure to an observation that does not need the node.

Use the [conformance cases above](#what-the-caller-demands) with this distinction: `Eval(bad, loop)` must report the malformed code without waiting for the environment, and `length([bad, 7])` must return `2` even though fully materializing that list encounters the malformed child. The proposed `[]` and `[[], 7]` outcomes are **not** phase-one requirements. Test demand separately from decoding: `Eval` of literal `7` with a looping environment and `head([7, loop])` must both return `7`.

Report caller cancellation and request quota exhaustion as host stops, not Pine values. Exhausting a speculative budget stops only that attempt: later demand must not see a cached stop or substitute value. An invalid VM state remains an implementation error.

### 2. Next increment: demonstrate Elm `Debug.todo` as data

Demonstrate an expanded return type for an Elm computation: either a returned value or a crash carrying the diagnostic, both encoded as ordinary Pine data. Show the distinction at an Elm caller: an ordinary return of `[]` is a success, a selected `Debug.todo "example"` delivers the diagnostic, and the same `Debug.todo` in an unselected branch does not affect the return. The demonstration must not rely on decoding a diagnostic string as Pine code.

### 3. Possible future: freeze the malformed-node fallback

After the Elm demonstration, revisit whether a demanded malformed node should denote literal `[]`. This is an open language decision, not a scheduled migration. Until it is settled, do not promise that a malformed condition selects the false branch or publish the fallback examples above as conformance requirements.

Consider a hypothetical Boolean `or` for which either operand can establish `True`: both `or(True, loop)` and `or(loop, True)` must return `True`, where `loop` never returns. An ordinary short-circuit conditional can guarantee one case or the other, depending on which operand it tests first, but not both. This is a difference in which computations terminate, not just how fast they run.

Suppose a program constructs the encoding of `or(loop, True)` and evaluates it while `or` is an unknown builtin name. Under the proposed fallback it succeeds with `[]` without needing either operand. If Pine later defines `or` as above, the *same encoding* succeeds with `True` instead. Keeping a demanded unknown builtin as a failure would still make the change observable to the host, but this evaluation would have no previously returned Pine value to invalidate.

We prefer a language that people can build on unchanged for decades; this is not a proposal to add `or`. When weighing the fallback, consider what it would commit us to: once an unknown name has a successful result, giving it a new meaning need not preserve that result.

tag:language-design
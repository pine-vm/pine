# 2026-12-31 Explore Higher Order Direct Value Interpreter

Continuing the exploration at <https://chatgpt.com/c/6b3530e9-4f08-83ed-9a37-e4bd31a9d7b5>:

----

My questions:

---

Regarding the example you showed, with the long list of literals. A pure list of literals seems like unlikely to appear in practice.

We are now curious if higher-order value interpreters could simplify the design, deliver better runtime efficiency, or even both.

One question we have is such higher-order value interpreters would make the templating design obsolete in terms of efficiency, at least for lower orders covered with specialized implementations.

The higher-order interpreters would offer a way to combine multiple nested eval:

We could have dedicated specialized program for each eval count.

To ensure mobility of the deferred eval we could add that as a variant of PineValueInProcess if we dont have that yet.
Where we decide admission to the invocation/eval cache, we could simply reject any environment that contains such a deferred eval.

One component of our idea is a new way of enabling a constant time check on a PineValue to check if it has zero eval, condition and builtin nodes when interpreted as a program.

To enable this, we would expand PineValue list construction to derive this information at construction time (when we scan all items anyway to collect statistics)

We would add a four byte field on PineValue.ListValue that stores the derived information.
The constructor would check if this list encodes a valid expression, and if so, aggregate statistics over the items.
In contrast to stats on the Expression model (node count, builtin count) we could use a bitmask only storing for each expression type if more then zero are contained.
If the list does not encode a valid expression, meaning the interpreter would substitute the empty list there, these bits would be set to zero.

Using these bits, the PineVM could check if there are any eval, condition and builtin expressions contained in a PineValue, and use that to branch into using a value interpreter. This way we would save not only compilation to sequential IR, but also allocating memory for a representation of the expression at all. So it would save work we currently spend in expression decoding, and reduce retained memory use.

Where a node encodes a literal expression, we could copy the bits to the next byte.

This would enable the PineVM to check, in constant time, whether it would encounter any eval, condition or builtin, after the first, second, third, or fourth eval.

While having value evaluation implementations for individual orders increases shipped code size, that seems a good investment.
The risk of defects in these would probably reduced by automatic generation mid-term.

Does this design make sense?
Would it work?
How does runtime efficiency compare with the templating we currently have, as a substitute?
Would this design generalize better?
Would this design with the edge case you mentioned with "After exhausting the hybrid admission budget"?
\

----

ChatGPTs answers:

---

**Yes. I think this is a promising direction, particularly for Pine programs that construct other Pine programs.** I implemented experimental versions of the second-, third- and fourth-order interpreters to investigate this.

The measurements suggest that higher-order interpretation could substantially reduce the cost of executing previously unseen programs. However, there is still a significant performance advantage to the existing templating machinery for frequently reused programs.

I also found a complication with the proposed four-byte statistic. I think we can solve it within the same four bytes.

## 1. What a higher-order value interpreter can achieve

Consider the following, in schematic notation:

```text
Eval(
    Eval(
        Eval(program, argumentA),
        argumentB),
    argumentC)
```

An ordinary value interpreter would materialize the programs resulting from the first two evaluations.

A third-order interpreter can instead answer questions about those intermediate programs directly from the original program and the supplied arguments.

For example, when the outer evaluator needs to determine the expression tag of an intermediate program, it can request just its first item.

This enables us to avoid:

- Constructing intermediate Pine values.
- Decoding intermediate programs into expressions.
- Compiling intermediate programs into sequential IR.
- Constructing and retaining template plans.
- Constructing portions of the final environment that the target program never reads.

This also generalizes naturally to programs that construct programs dynamically.

I would define the order as the number of successive applications where the result of one evaluation becomes the **program** of the next evaluation. That distinction matters because multiple independent Eval expressions do not necessarily benefit from this optimization.

## 2. How does performance compare with templating?

I built a benchmark using the actual `FunctionValueBuilder`, the existing `ExpressionTemplatePlan` recognition and caching machinery, and generated higher-order value interpreters.

The programs represent curried function applications, including captured values, as emitted by the existing compiler.

### Previously unseen programs

Each application uses a different captured constant, resulting in a different program value.

| Order | Current templates | Higher-order interpreter | Speedup | Template allocations | Interpreter allocations |
|---:|---:|---:|---:|---:|---:|
| 2 | 10.78 µs | 1.02 µs | 10.6× | 3,225 B | 224 B |
| 3 | 30.30 µs | 2.67 µs | 11.3× | 5,767 B | 232 B |
| 4 | 99.97 µs | 14.90 µs | 6.7× | 11,522 B | 240 B |

This is quite encouraging. In particular, the higher-order interpreter avoids almost all the allocation overhead associated with discovering the template.

### Previously recognized programs

Here the program remains the same across applications, while the supplied arguments change.

| Order | Current templates | Higher-order interpreter | Template advantage | Allocations for either |
|---:|---:|---:|---:|---:|
| 2 | 0.62 µs | 2.02 µs | 3.3× | 224 B |
| 3 | 0.72 µs | 4.83 µs | 6.7× | 232 B |
| 4 | 0.90 µs | 11.66 µs | 13.0× | 240 B |

The advantage of templating becomes even larger when the terminal program only uses one of the supplied arguments.

For fourth-order applications in that scenario, I measured **0.18 µs for templating versus 5.17 µs for interpretation**, with both allocating 96 bytes.

All 5,568 checked applications matched ordinary evaluation using `ValueInterpreter.Reference`.

These are isolated measurements of preparing the terminal invocation on .NET 10, Linux x64. They exclude execution of the terminal program, the surrounding VM loop, and construction of the proposed expression statistics. They are not end-to-end Elm benchmark results.

### Why does templating still perform so well?

We can think of the existing templating implementation as a partial evaluation of the proposed higher-order interpreter.

It already determines which parts of the program represent constants, captured arguments and list construction. It records this information in a reusable recipe. It can also prepare the projection of the terminal program's required arguments.

The higher-order interpreter rediscovers some of this information on every invocation.

Consequently, I would currently retain both approaches.

| Scenario | Preferred implementation |
|---|---|
| Previously unseen, dynamically constructed program | Higher-order interpreter |
| Frequently reused program with prepared template | Template |
| Program outside the recognized template grammar | Higher-order interpreter, where applicable |
| Program containing substantial computation | Existing compilation machinery |

There may be an opportunity to simplify templating considerably by sharing its implementation with higher-order interpretation.

## 3. The four-byte statistic on PineValue

I particularly like this part of the proposal.

An important advantage is that the admission decision for the first-order interpreter could become extremely cheap.

Conceptually:

```csharp
if ((program.ExpressionFlags & ExpensiveExpressions) == 0)
{
    return EvaluateConstructors(program, environment);
}
```

We could eliminate even the syntax traversal currently performed to decide whether interpretation is appropriate.

For the first evaluation, the statistic is relatively straightforward. A list constructor aggregates the statistics of its executable children. A literal ignores its payload. An environment expression contributes no expensive operations. A label forwards the statistics of its executable child.

However, there is a complication for subsequent evaluations.

### Shifting the bits of literals alone is insufficient

Consider this expression, using symbolic names for encoded tags:

```text
List
    [ Literal(EvalTag)
    , Literal(encode(Environment))
    , Literal(encode(Environment))
    ]
```

There is no Eval in this program.

None of the three literal payloads, individually interpreted as programs, contains an Eval either.

Nevertheless, the resulting value is the encoding of:

```text
Eval(Environment, Environment)
```

The second evaluation therefore contains an Eval.

The interesting property here is that **a List expression can assemble a new expression from parts which individually contain no such expression**.

There is a second complication with:

```text
Environment
```

The next program depends entirely on the supplied environment. No statistic on this program alone can determine what that next program contains.

### A variation that works

I implemented a prototype which still uses four bytes, but stores a small classification in each byte instead of only independent presence bits.

Each byte can distinguish at least the following cases:

| Classification | Meaning |
|---|---|
| `Constructor` | Evaluation requires only simple construction and environment access |
| `TerminalEval` | The root is Eval and both operands require only simple construction |
| `General` | More general evaluation is required |
| `Unknown` | Insufficient information to classify the next stage |
| Known expression tag | The resulting value is a particular expression tag |

The last category allows a parent List constructor to recognize that its children collectively construct an expression.

For literals, the proposed shifting operation works directly.

For lists, we additionally inspect the classification of the item that would become the expression tag at each subsequent stage and aggregate the classifications of the corresponding operands.

The resulting classifications for actual programs produced by `FunctionValueBuilder` were:

| Function arity | First evaluation | Second | Third | Fourth |
|---:|---|---|---|---|
| 1 | TerminalEval | Unknown | Unknown | Unknown |
| 2 | Constructor | TerminalEval | Unknown | Unknown |
| 3 | Constructor | Constructor | TerminalEval | Unknown |
| 4 | Constructor | Constructor | Constructor | TerminalEval |
| 5 | Constructor | Constructor | Constructor | Constructor |

This is precisely the information we would like for the higher-order interpreter.

The `TerminalEval` classification is particularly valuable. If we required all stages to contain zero Eval expressions, we would lose an important opportunity to prepare the final invocation directly.

I also checked this classification against 10,000 generated program trees. The admitted stages included 5,848 constructor stages and 453 terminal Eval stages. All passed the independent checks against ordinary interpretation.

This is empirical verification of the prototype, with further proof and testing still needed for production.

### Invalid expressions

I would retain a distinct classification for invalid or unsupported expressions.

Although an invalid expression can evaluate to the empty list, we must be careful with invalid descendants. For example:

```text
List [ invalidExpression, Eval(...) ]
```

The invalid first argument does not prevent evaluation of the second argument. Propagating zero flags for the entire enclosing program could therefore cause incorrect admission.

## 4. What does the additional field cost?

I also tested adding a `uint` field to both `PineValue.ListValue` and `ListValueStruct`.

There is some good news here.

| Representation | Existing size | With additional field |
|---|---:|---:|
| `ListValue` object, excluding child array | 64 bytes | 64 bytes |
| `ListValueStruct` | 48 bytes | 48 bytes |

On the tested .NET runtime, the additional field fits into existing padding.

The construction-time cost deserves more attention, however.

In one isolated measurement, constructing a list containing 64 expression values increased from approximately 0.82 µs to 1.59 µs, even with a simpler classification implementation.

The full four-stage classifier was tested separately for correctness.

Since ordinary Elm application data also consists of Pine lists, I would optimize the construction algorithm to reject uninteresting values as early as possible. In particular, an ordinary list whose first item cannot be a recognized expression tag should require very little additional work.

I would also measure this across Elm compilation, Elm test execution and ordinary data processing before committing to the additional work on every list construction.

## 5. Deferred evaluation in PineValueInProcess

We already have something very close to this in `PineValueInProcess`:

- `PayloadKind.DeferredTemplate`
- `DeferredTemplateValue`

These represent an application of an existing template plan with captured environments and support deferred materialization.

I would generalize that concept to accommodate constructor-only evaluations.

For consecutive applications, the interpreter could use a small stack-resident value view. Only when an intermediate value escapes the interpreter would we need to promote its representation into a persistent deferred value.

I would initially restrict this to evaluations proven to consist entirely of constructors.

Deferring arbitrary Pine evaluations introduces complications around divergence, cancellation, execution limits and diagnostics. Deferring the construction of an already determined result is considerably simpler.

### Interaction with the invocation cache

Your proposed exclusion policy makes sense, with one important addition.

We need to check for deferred evaluations **before cache lookup and argument hashing**, as well as before inserting a cache entry.

The current invocation argument hashing implementation can fall back to calling `Evaluate()`. By the time we decide whether to insert a result, we might already have materialized the deferred arguments.

I would introduce a conservative, transitive `MayContainDeferredEvaluation` property on the in-process representation.

Where possible, I would apply this check to the actual arguments projected into the cache key. A deferred value somewhere in an unused portion of the environment need not prevent caching the invocation.

## 6. Would this solve the hybrid admission budget edge case?

Yes, with a corresponding change to the dispatch policy.

Currently, the hybrid admission mechanism has three relevant limits:

- Four admitted programs.
- 512 syntax occurrences across the admitted prefix.
- A syntax depth limit of 32.

After exhausting the budget, a subsequent simple program can reach expression decoding and compilation, even when it only constructs a small value.

With the proposed statistics, the VM could independently recognize that the next program is a constructor-only program before decoding it.

For instance:

```text
Fourth admitted evaluation
    ↓
Hybrid admission budget exhausted
    ↓
Next program classified as Constructor
    ↓
Constructor-only value interpreter
```

This does not require extending the existing hybrid admission budget.

We can also recover information beyond the fourth evaluation whenever a concrete intermediate program becomes available. That program has its own four-stage classification.

I would retain a separate execution-work limit, however. Knowing that a program contains no Eval, Conditional or Builtin tells us very little about how expensive its construction is. A small shared graph can describe an exponentially large expression tree.

## 7. How well would this generalize?

The earlier Elm type-inference investigation found the following distribution among the previously missed partial application programs:

| Constructor stages before terminal Eval | Distinct programs |
|---:|---:|
| 1 | 9,643 |
| 2 | 3,427 |
| 3 | 471 |
| **Total** | **13,541** |

Those cases are already covered by our recent templating improvements. However, this distribution provides a good justification for specializing the interpreter up to order four.

It also supports your observation about long lists of literals. We have a much more representative motivation for this optimization in the programs generated for ordinary partial application.

## 8. My recommendation

I would pursue the design in the following stages.

1. **Implement the packed expression classification.** Include the conservative handling of unknown future programs and recognition of terminal Eval.
2. **Use the classification for constructor-only interpretation.** Include the paths reached after exhausting the existing hybrid admission budget.
3. **Implement generated second-, third- and fourth-order interpreters.** Share one definition of their evaluation semantics.
4. **Generalize the deferred representation in `PineValueInProcess`.** Preserve mobility of intermediate results without forcing their construction.
5. **Reevaluate the remaining templating machinery.** Retain the performance benefits of prepared templates while investigating how much recognition and execution logic can be shared.

I would avoid introducing another usage-counting cache at this stage.

The most interesting architectural possibility is that we could eventually have a single implementation of higher-order evaluation which can either execute directly against concrete values or specialize itself against symbolic arguments to produce reusable templates.

That could deliver both the simplification you are looking for and the performance benefits demonstrated by the two approaches.

---

I have packaged the experimental implementations, correctness checks and measurements for inspection.

- [Detailed investigation and design notes](sandbox:/workspace/pine-higher-order-evaluation.md)
- [Runnable prototypes, benchmark source and raw measurements](sandbox:/workspace/pine-higher-order-evaluation.zip)

The experiments are based on `f9c866517dbd3dd5cbfc904693899ef9c9891e61`, including the previous native-process shutdown fix. I have left the production implementation unchanged.

---


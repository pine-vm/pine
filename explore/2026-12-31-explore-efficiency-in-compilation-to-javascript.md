# 2026-12-31 Explore Efficiency in Compilation to JavaScript

Exploration of compilation efficiency at <https://chatgpt.com/c/6b3530e9-4f08-83ed-9a37-e4bd31a9d7b5>:

----

My questions:

---

Now we want to investigate the issue of repeated compilations from expression to sequential IR that you reported earlier.
If we compile new expressions on every edit that seems a great opportunity to improve efficiency.

We have a theory here:

First, we can save a lot of that work by admitting programs for parsing and compiling less or later.
With the new value interpreter we could directly evaluate without even  paying for parsing and retaining the expression model on the heap.
We are not yet sure what a good gate or heuristic is for admission.
One possibility is counting usages of a value as expression.
We could configure the value interpreter to bail on recursion or on the first eval and promote those to compilation.

You reported these had no branches, therefore they also cannot have any eval.
This sounds suspiciusly like what frontend compilers emit for incremental/partial application.
Here we see even more potential for improving efficiency:
If the values returned by these simple frames are only used as encoded expression in another eval, we can improve efficiency by batching these evals, so we dont even materialize the intermediate values.
This is what the templating machinery was supposed to help with, but your observations indicate these were not admitted as templates in those cases for some reason.

Besides the templating, we could also improve efficiency of nested eval with a second order value interpreter. This would be an interpreter combining two eval at once, saving intermediate materializations.

Do these ideas make sense?

----

ChatGPTs answers:

---

Yes. **Your theory about partial application is strongly supported by the measurements.** And I found a surprisingly small change to template recognition that eliminates almost all of the repeated compilations in this workload.

I investigated this on top of `4ebb9184`, the last commit in the hashing bundle, using temporary instrumentation and experimental VM changes.

## 1. What are we compiling on every edit?

I traced five consecutive edits to `Sandbox.elm`, retaining the compilation caches between edits.

Every edit produced the following results.

| Observation | Count per edit |
|---|---:|
| New compiled expressions | 426 |
| Pure list constructors | 426 |
| Expressions containing executable `Eval` | 0 |
| Expressions containing builtins | 0 |
| Expressions containing conditionals | 0 |
| Executions of those constructors | 2,322 |
| Results immediately consumed as code by another `Eval` | **2,322** |
| Results escaping that evaluation chain | **0** |

One correction to my earlier reasoning. The absence of branches alone doesn't establish the absence of `Eval`. An unconditional `Eval` is possible. This time I inspected the internal expressions directly.

The most common composition, accounting for 283 of the 426 expressions, looks approximately like this in simplified notation.

```elm
List
    [ Literal "Eval"
    , List [ Literal "Litral", Literal body ]
    , List
        [ Literal "List"
        , capturedArgument0
        , capturedArgument1
        , capturedArgument2
        , List [ Literal "Litral", Environment ]
        , List [ Literal "Environment" ]
        ]
    ]
```

This is exactly the kind of expression we would expect from an implementation of partial application.

Another 138 expressions constructed programs that themselves constructed such programs.

## 2. Why did template recognition fail?

This was the most interesting finding.

**The 426 different expressions referred to only six distinct terminal programs.**

In every case, the terminal program already had a successfully parsed representation in the parse cache.

Nevertheless, template recognition rejected it.

The relevant implementation is in `ExpressionTemplatePlan.cs`, particularly `ParseBounded` and `RecognitionBudget.CheckValue`.

The recognizer has two limits.

```csharp
internal const int MaxNodes = 16_384;
internal const int MaxDepth = 128;
```

The size check traverses the Pine value, including literal payloads and repeated occurrences of shared subtrees.

The terminal programs encountered in this workload had the following structural sizes.

| Statistic | Observed |
|---|---:|
| Smallest terminal | 42,114 nodes |
| Largest terminal | 830,719,156 nodes |
| Minimum depth | 58 |
| Maximum depth | 197 |
| Wrappers exceeding the node budget | 426 |
| Wrappers exceeding the depth budget | 3 |

These are structural occurrence counts. Sharing makes the actual memory representation considerably smaller.

The recognizer successfully understood the constructor stages, then rejected the whole composition because of the size of the terminal program.

There is a second problem. The fallback through `Eval_Multi` creates a continuation frame without instructions. The existing optimization in `PineVM.cs` contains this condition.

```csharp
if (!_disableDirectEvalForSimpleTemplate &&
    currentFrame.Instructions is not null &&
    DirectEvalIfSimpleTemplate(...) is { } directEvalResult)
```

Consequently, these constructors also miss the existing direct evaluation optimization.

They end up being compiled into sequential IR.

## 3. Experimental improvement

I tested a small change to template recognition.

When the terminal exceeds the recognition budget, allow recognition to succeed if the exact terminal already has a successfully validated representation in the parse cache.

The experiment keeps the existing recognition limits for new work.

### Results across 15 edits

| Measurement | Current implementation | Experimental | Reduction |
|---|---:|---:|---:|
| New compiled expressions | 6,396 | **3** | 99.95% |
| New parsed expression entries | 91,633 | **19,044** | 79.2% |
| New expression encoding entries | 33,468 | **1** | >99.99% |
| New template cache entries | 49,074 | **30,191** | 38.5% |
| Total managed allocations | 3.202 GB | **2.659 GB** | 17.0% |
| Median allocation per edit | 187.1 MB | **150.7 MB** | 19.5% |
| Live managed heap growth | 199.6 MB | **126.4 MB** | 36.7% |

Only the first edit required three new compilations. All fourteen subsequent edits required **zero**.

All generated JavaScript matched the original implementation's output, including the unchanged compilation and undo.

There was one adverse effect. The invocation cache admitted 33,906 additional entries compared with 32,799 previously. Despite that increase, overall retained memory improved considerably.

## 4. How does this compare with using ValueInterpreter?

I also tested your proposed approach, along with relaxing the restriction on the existing direct evaluator.

For this experiment I alternated four execution policies in the same process.

| Execution policy | Median new compilations | Median new parse entries | Median allocations | Median elapsed |
|---|---:|---:|---:|---:|
| Current implementation | 426 | 6,106 | 185.9 MB | 951 ms |
| Existing direct evaluator | 0 | 6,106 | 171.7 MB | 1,206 ms |
| ValueInterpreter for small constructors | 0 | 4,974 | 167.0 MB | 1,178 ms |
| Improved template recognition | 0 | 1,264 | **148.7 MB** | **762 ms** |

The timing measurements are preliminary. There were only three edits per policy in this comparison, and the machine experienced varying contention. I would want a larger benchmark before claiming a particular speedup.

The allocation and cache-entry measurements give us a clearer picture.

Both direct interpretation approaches successfully avoid compilation. However, they still construct the intermediate programs, which are subsequently inspected and admitted into other caches.

Improving template recognition avoids substantially more work.

## 5. What would be a good admission heuristic?

I measured the execution frequency of the 426 newly compiled expressions.

| Executions within an edit | Distinct expressions |
|---|---:|
| 1 | 64 |
| 2 | 26 |
| 3 | 284 |
| 4 or more | 52 |

Two expressions were executed 385 and 393 times respectively.

None of the tracked compiled entries was looked up again through `GetExpressionEntry` on a subsequent traced edit.

This illustrates a complication with frequency-based admission. Expressions with a very short lifetime can still have considerable execution frequency.

| Promotion threshold | Expressions that would qualify |
|---|---:|
| First invocation | 426 |
| Second invocation | 362 |
| Third invocation | 336 |
| Fourth invocation | 52 |

I would still introduce admission control, but consider several signals together.

- Whether the expression is a recognized constructor composition.
- Whether it contains computational work that benefits from compilation.
- Whether its result is immediately consumed by another `Eval`.
- Invocation frequency.
- Estimated compilation cost relative to interpretation cost.

I would avoid an unbounded dictionary mapping every encountered expression value to an invocation count. That could reproduce the retention problem we are trying to solve.

A bounded approximate frequency table would be sufficient. Collisions would only affect optimization decisions.

### Bailing on the first Eval

I like this idea, with one refinement.

Give the value interpreter a way to suspend evaluation and return something conceptually equivalent to:

```csharp
NeedsEval(
    PineValueInProcess EncodedExpression,
    PineValueInProcess Environment,
    Continuation Continuation)
```

The PineVM could then decide how to execute the requested evaluation.

This allows us to promote the frequently executed callee while continuing to interpret the surrounding constructor.

It also avoids restarting the interpretation and repeating work already performed.

## 6. A second-order value interpreter

I think this idea is particularly promising.

Consider the following composition.

```text
Eval(
    Eval(constructor, environmentA),
    environmentB)
```

Suppose the constructor produces an encoded expression equivalent to:

```text
Eval(
    Literal(functionBody),
    List(
        Literal(capturedValue),
        Environment))
```

The combined evaluation can proceed directly to:

```text
Eval(
    functionBody,
    [capturedValue, environmentB])
```

We can eliminate the intermediate encoded expression entirely.

This is essentially what the existing template machinery already accomplishes for recognized compositions.

I see an opportunity to generalize it by **allowing a template to terminate at an unresolved Eval**.

Currently, recognition wants to obtain something conceptually like:

```csharp
record ExpressionTemplatePlan(
    Expression TerminalExpression,
    TemplateValueRecipe TerminalEnvironment);
```

We could also admit plans with a terminal operation like:

```csharp
record TerminalEval(
    TemplateValueRecipe EncodedExpression,
    TemplateValueRecipe Environment);
```

Both recipes could depend on the accumulated environments.

The template executor would construct the arguments to that final `Eval` and hand them to the ordinary VM dispatch mechanism. There would be no requirement to parse or compile that terminal during recognition.

This would have several advantages.

- Recognition cost becomes independent of the size of a captured terminal program.
- Variable function bodies become possible.
- The same template could apply to more different closures.
- Admission of the terminal program remains an independent decision.
- Intermediate encoded expressions can still be eliminated.

The main challenges are preserving partially applied results that escape, avoiding duplicated work on shared subexpressions, and maintaining evaluation semantics for malformed programs, cancellation and resource limits.

## 7. What I would implement next

In order of priority:

1. **Reuse successfully parsed terminal expressions during template recognition.** The measurements already justify this. Address the possibility of stale negative template cache entries when a terminal is parsed later.
2. **Decouple constructor recognition from terminal expression parsing.** Introduce a terminal `Eval` representation in the template machinery.
3. **Use ValueInterpreter as a fallback for bounded constructor expressions.** Place the admission decision early enough to avoid unnecessary parsing and cache retention.
4. **Introduce resumable value interpretation and adaptive compilation admission.**
5. **Investigate general second-order interpretation** for compositions that remain unsupported by templates.

I would retain the current recognition budgets. Increasing them globally seems unnecessary given what we have learned.

The particularly encouraging result is that we can probably eliminate almost all repeated sequential IR compilation in this workload while simultaneously **reducing retained memory**, without changing the Elm compiler or the Elm application source.

## Investigation files

- [Detailed measurements and findings](sandbox:/workspace/pine-admission-results.md)
- [Diagnostic harness, experimental changes, raw measurements and reproduction instructions](sandbox:/workspace/pine-admission-probe.zip)

The experiments were performed on isolated copies of Pine.Core. I left the production checkout unchanged. The experimental implementations are diagnostic prototypes and have not undergone the full regression test suite.


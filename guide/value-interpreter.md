# Interpreting a Pine value

Use `Pine.Core.Runtime.ValueInterpreter` when the code and environment are
`PineValueInProcess` values. Its `IPineValueInterpreter` entry point takes an
encoded expression, an environment and an optional cancellation token. The
result can remain in process until the caller needs a concrete value.

```csharp
IPineValueInterpreter interpreter = new ValueInterpreter();
var result = interpreter.Evaluate(code, environment, cancellationToken);
var concrete = result.Evaluate();
```

`ExpressionInterpreter` (formerly `DirectInterpreter`) runs already decoded
`Pine.Core.PineLanguage.Expression` trees. Its parse cache can amortize decoding
for repeated calls. Both interpreters execute Pine without compiling a program
to sequential instructions.

## Execution

The value interpreter borrows each visited node through a read-only `ValueView`.
It reads concrete children directly and can traverse in-process lists, slices
and concatenations. It keeps no parse or result cache. A literal payload, a
builtin argument or a returned value can still require a wrapper or materialization.

An explicit stack holds unfinished work, including partially built lists.
A selected branch, the expression inside a label and a call's target reuse the
current continuation. For an Eval, both operands run in the caller's environment,
environment operand first. An unknown builtin ignores its operand. A malformed
node evaluates to the empty list when reached. An unselected branch is never run.

Cancellation is cooperative. The interpreter checks the token at entry, between
machine steps and during long substituted loops. A single builtin, comparison
or materialization can run to completion before the next check. Cancellation
throws `OperationCanceledException`. It cannot be represented by a Pine result.

## Differential testing

| Construction | Call substitutions | Local fusions |
| --- | --- | --- |
| `ValueInterpreter.Reference` | None | Off |
| `new ValueInterpreter(substituteEval: null)` | None | On |
| `new ValueInterpreter(enableLocalFusions: false)` | Catalog | Off |
| `new ValueInterpreter()` | Catalog | On |

```csharp
var baseline = ValueInterpreter.Reference.Evaluate(code, environment, out var referenceWork);
var actual = new ValueInterpreter().Evaluate(code, environment, out var work);
if (baseline.Evaluate() != actual.Evaluate())
    throw new InvalidOperationException("Interpreter results differ.");
```

Counters are local to one invocation. They count visited nodes, nested Eval
calls, dispatched builtins, maximum pending stack depth, accepted substitutions
and fused applications. A substituted root visits zero nodes. Omitted syntax
and skipped recursive calls do not increase the counts. Compare the results for
semantic equivalence. Use the counters to verify that a particular path ran.

The catalog covers the published membership, scan-while and scan-until
[bodies](internal-pine-runtime-expressions.md). It checks the actual self
argument in slot zero and the frame shape. Eligible scans use a positive
integer stride and concrete nonempty keys. A negative offset retains its stride
alignment. An invalid offset exits with its original value. Unsupported cases
continue with ordinary evaluation, which can diverge.

A custom `TrySubstituteEval` replaces the catalog. The interpreter invokes it
at the root and after both operands of a nested Eval have returned. Return
`null` to decline, or call `ValueInterpreter.SubstituteKnownCalls` to try the
catalog. A returned empty list is a successful substitution. Preserve the Pine
result and termination behavior, observe cancellation and avoid relying on
invocation counts or side effects.

Local fusions inspect the syntax around a builtin. They can avoid constructing a
pair of arguments, recognize head after skip, compare integers, test a length or
match a prefix. A dynamic prefix can evaluate a shared operand once. All these
forms retain their ordinary Pine encodings and remain executable with the
reference configuration. Running the interpreter does not change the language,
the compiler's output or the default execution engine.

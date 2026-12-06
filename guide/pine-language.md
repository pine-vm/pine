# Pine Language

The Pine language is a side‑effect‑free compilation target.

Pine's design lets runtimes automatically distribute work across local threads, heterogeneous hardware, and multiple machines, without requiring developers to code for concurrency, memory management, or network boundaries.

Pine is designed for meta-programming: expressions are encoded as ordinary Pine values, allowing programs to construct, inspect, and transform other programs, then evaluate them using `Eval`. Variable and function bindings do not rely on symbolic references in the core language; instead, expressions access an explicit environment value. Frontends can represent names as data and implement their own name-resolution rules.

## Value Model

The Pine value model consists of two kinds of values:

```Elm
type Value
    = BlobValue Bytes
    | ListValue (List Value)
```

## Expression Model

The Pine expression model consists of seven kinds of expressions:

```Elm
type Expression

    = LitralExpression Value

    | ListExpression (List Expression)

    | EvalExpression
        -- Encoded expression
        Expression
        -- Environment
        Expression

    | BuiltinExpression
        -- Built-in function name
        BuiltinFunctionName
        -- Input value
        Expression

    | ConditionalExpression
        -- Condition
        Expression
        -- False Branch
        Expression
        -- True Branch
        Expression

    | EnvironmentExpression

    | LabelExpression Value Expression
```

### Eval Expression

`Eval` interprets a value as encoded Pine code in a new environment. The
environment operand is demanded only to the extent that the interpreted
expression uses it. For example, `Eval(Encode(LitralExpression 7), badEval)`
returns `7` even if evaluating `badEval` would fail.

Evaluation recognizes one encoded node at a time. A malformed node fails
evaluation if it is demanded; it neither invalidates a well-formed parent nor
denotes `[]`. Only the canonical Pine true value selects the true branch of
a conditional. A malformed condition is an evaluation failure, not false.

#### Expression Encoding

Every expression is encoded as a `ListValue`. The first item is a tag that
identifies the expression variant, and the remaining items contain its
arguments.

In the definitions below:

- `[ a, b, ... ]` denotes a Pine `ListValue` containing the listed Pine
  values in order.
- `String(s)` denotes a Pine `BlobValue` containing the Unicode scalar values
  of `s`, with each scalar encoded as four bytes in big-endian order.
- `Encode(e)` denotes the recursive encoding of expression `e`.

The encoding of each expression variant is:

| Expression | Encoded Pine value |
| --- | --- |
| `LitralExpression value` | `[ String("Litral"), value ]` |
| `ListExpression [ item₀, ..., itemₙ ]` | `[ String("List"), Encode(item₀), ..., Encode(itemₙ) ]` |
| `BuiltinExpression function input` | `[ String("Builtin"), String(function), Encode(input) ]` |
| `ConditionalExpression condition falseBranch trueBranch` | `[ String("Conditional"), Encode(condition), Encode(falseBranch), Encode(trueBranch) ]` |
| `EnvironmentExpression` | `[ String("Environment") ]` |
| `EvalExpression encoded environment` | `[ String("Eval"), Encode(encoded), Encode(environment) ]` |
| `LabelExpression label expression` | `[ String("Label"), label, Encode(expression) ]` |

`value` and `label` are arbitrary Pine values and are embedded directly,
without expression encoding. A list expression can contain any number of
items; therefore, the empty list expression is encoded as
`[ String("List") ]`.

A node is well-formed exactly when:

1. It is a nonempty `ListValue`.
2. Its first item is the canonical string encoding of a tag in the table.
3. It has exactly the shape and number of items specified for that tag. The
   `List` tag is the only variable-length form.
4. For `Builtin`, the function item is the canonical string encoding of a
   known builtin. An incorrect name or arity fails before demanding the input.

The order of items is significant. In particular, `Conditional` stores the
false branch before the true branch, and `Eval` stores the encoded-expression
operand before the environment operand.

Full-tree validators additionally require each item shown as `Encode(...)` to
be a valid encoded expression. Successful evaluation does not imply that
full-tree validation would succeed.

#### Recursive Functions

Frontend compilers can represent recursive functions by placing their encoded bodies in an environment passed to each invocation. The compiler resolves function names to paths within that environment. A recursive call retrieves the appropriate encoded body and uses `Eval` to evaluate it with the function bodies and new arguments.

For example, a compiler can use an environment shaped like `[ functionBodies, argument ]`. A self-call selects its own body from `functionBodies`; mutually recursive functions select one another's bodies. Each call passes that same collection into the next invocation.

This representation requires neither symbolic function references nor cyclic values: the encoded bodies are finite data containing expressions that retrieve code from the environment. The environment layout is a frontend convention, not a Pine language requirement.

### Demand, Divergence, and Host Stops

Failure is non-strict: malformed code in a computation the caller does not need
cannot turn the requested observation into a Pine failure. A list's length
does not demand its elements. Selection, reversal, and slicing can carry list
elements forward without evaluating them; only the elements needed by the
requested observation are demanded. Full materialization demands every
element of the returned list, including nested elements.

Builtins can inspect just the shape of an input where that determines their
result. For example, `equal` can reject unequal list lengths without comparing
their elements, and it can stop after finding a mismatch. Equal list values
must agree all the way down, so `equal([value, value])` demands the entire
value, even when both operands refer to the same computation. A list-valued
condition is not the true value and does not require observing its elements.

In the examples below, `bad` is malformed encoded code and `badEval` is an
expression that invokes `Eval` on such code.

| Requested observation | Outcome |
| --- | --- |
| `Eval(bad, badEval)` | Failure at `bad`, not at the environment operand. |
| `Eval(Encode(LitralExpression 7), badEval)` | `7`. |
| Evaluate an encoded conditional whose selected branch returns `7` and whose other branch is `bad` | `7`. |
| Observe the length of an encoded list expression with children `bad` and `Encode(LitralExpression 7)` | `2`. |
| Materialize that entire list | Malformed-code failure. |
| `head([7, badEval])` | `7`. |
| `length([badEval])` | `1`. |
| Materialize `[7, badEval]` | Malformed-code failure. |

Cancellation and exhaustion of a request quota are host stops, not Pine
values. An invalid runtime state is an implementation error, not a Pine
failure or a host quota stop.

This version does not contain non-termination. An implementation can start
undemanded work eagerly, and an unused computation that never returns can
still block the request or consume a host quota. Divergence does not denote
`[]`. See [failure recovery in the intermediate VM](pine-intermediate-vm-implementation-guide.md#malformed-code-and-demand-recovery).

### Builtin Expression

A `Builtin` expression maps the given input value with one of the 17 built-in functions of the Pine language:

+ `equal`
+ `negate`
+ `length`
+ `head`
+ `skip`
+ `take`
+ `reverse`
+ `concat`
+ `int_add`
+ `int_mul`
+ `int_is_sorted_asc`
+ `bit_and`
+ `bit_or`
+ `bit_xor`
+ `bit_not`
+ `bit_shift_left`
+ `bit_shift_right`

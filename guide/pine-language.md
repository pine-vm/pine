# Pine Language

Pine is a side-effect-free compilation target. A program is a Pine value.
Evaluating it takes one other Pine value, the **environment**. A program can
construct, inspect and run another program using the same operations it uses
on ordinary data.

For example, the following program returns the first item of its environment.

```text
["Builtin", "head", ["Environment"]]
```

Given the environment `[7, 9]`, it returns `7`. Given the very same program as
its environment, it returns the blob `"Builtin"`.

## Values

```Elm
type Value
    = BlobValue Bytes
    | ListValue (List Value)
```

Every Pine value is a tree built from two kinds of nodes.

- A **blob** is a sequence of bytes.
- A **list** is a sequence of values.

`<04 FF>` denotes a blob of two hexadecimal bytes. `[a, b]` denotes a list of
two values. The empty blob `<>` and the empty list `[]` are distinct.

The following notation abbreviates values throughout this specification.

| Notation | Representation |
| --- | --- |
| `"s"` | A blob containing the Unicode scalar values of the text between the quotes, each encoded in four bytes, big-endian, without a byte order mark or normalization. For example, `"A"` is `<00 00 00 41>`. |
| `True`, `False` | The one-byte blobs `<04>` and `<02>`, respectively. |
| Decimal integer | A sign byte followed by the shortest nonempty big-endian encoding of the unsigned magnitude. The sign byte is `04` for zero or positive integers and `02` for negative integers. Thus `0` is `<04 00>` and `-257` is `<02 01 01>`. |

Operations that read an integer accept either sign byte followed by **at
least one** magnitude byte. They accept leading zero bytes and both signs of
zero. Integer results always use the canonical representation above.
Arithmetic is exact and unbounded. The one-byte Booleans are invalid integers.

Equality is structural. Blobs must have identical bytes. Lists must have
equal lengths and recursively equal items in order. Values of different
kinds are unequal. In particular, `<02 00>` and `0` are unequal even though
they decode to the same integer.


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

`Eval` interprets a value as encoded Pine code in a new environment. Both
operands are expressions evaluated in the caller's environment.

**A malformed node denotes the empty list `[]`.** Substitution applies only
to that node. A well-formed parent still operates on its children's values.
For example, only the canonical Pine true value selects the true branch of a
conditional, so a malformed condition selects the false branch. The
unselected branch is not evaluated.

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
   known builtin. An incorrect name arity makes the entire `Builtin` node
   malformed; its fields are not evaluated.

The order of items is significant. In particular, `Conditional` stores the
false branch before the true branch, and `Eval` stores the encoded-expression
operand before the environment operand.

Full-tree validators additionally require each item shown as `Encode(...)` to
be a valid encoded expression. Successful evaluation does not imply that
full-tree validation would succeed. A decoder can retain a malformed node's
original value to re-encode it exactly; substitution affects evaluation, not
the data passed to `Eval`.

#### Recursive Functions

Frontend compilers can represent recursive functions by placing their encoded bodies in an environment passed to each invocation. The compiler resolves function names to paths within that environment. A recursive call retrieves the appropriate encoded body and uses `Eval` to evaluate it with the function bodies and new arguments.

For example, a compiler can use an environment shaped like `[ functionBodies, argument ]`. A self-call selects its own body from `functionBodies`; mutually recursive functions select one another's bodies. Each call passes that same collection into the next invocation.

This representation requires neither symbolic function references nor cyclic values: the encoded bodies are finite data containing expressions that retrieve code from the environment. The environment layout is a frontend convention, not a Pine language requirement.

### Malformed Code, Divergence, and Host Stops

In the examples below, `bad` is malformed encoded code and `badEval` is an
expression that invokes `Eval` on such code.

| Requested observation | Outcome |
| --- | --- |
| `Eval(bad, badEval)` | `[]`. |
| `Eval(Encode(LitralExpression 7), badEval)` | `7`. |
| Evaluate an encoded conditional whose selected branch returns `7` and whose other branch is `bad` | `7`. |
| Observe the length of an encoded list expression with children `bad` and `Encode(LitralExpression 7)` | `2`. |
| Materialize that entire list | `[[], 7]`. |
| Evaluate an encoded conditional with condition `bad`, false branch returning `7` and true branch returning `9` | `7`. |
| Evaluate an encoded `length` builtin with input `bad` | `0`. |
| `head([7, badEval])` | `7`. |
| `length([badEval])` | `1`. |
| Materialize `[7, badEval]` | `[7, []]`. |

Cancellation and exhaustion of a request quota are host stops, not Pine
values. An invalid runtime state is an implementation error, not a Pine
failure or a host quota stop.

An implementation can evaluate list items and `Eval` operands eagerly. A
computation that never returns can still block the request or consume a host
quota. Divergence does not denote `[]`.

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

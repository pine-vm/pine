# Elm Compiler Implementation Guide

For semantics of the Elm programming language, consult [Elm Programming Language Semantics](../../../../guide/elm-programming-language-semantics.md). The public Elm-to-Pine interchange contract is defined by [Elm Value Encoding](../../../../guide/elm-value-encoding.md); this implementation guide is downstream of that specification.

## Entry Point

The entry point for compilation is the declaration in one of the Elm modules in the source code that supports integration with and connection to the outside world. Compiler applications often expose an API that offers selecting a module as an entry point. In these cases, the compiler application applies a default selection to pick a declaration from that module. Traditionally, that was simply the one declaration named main.

### Encoding of Elm Values at Entry Points

To serve its role in connecting to other systems, an entry point must support incoming values and encode outgoing values using predictable, stable, legible encodings.

For parameters and return values of interfaces selected by the integrating application, the encoding of non-function Elm values MUST follow [Elm Value Encoding](../../../../guide/elm-value-encoding.md). `ElmValueEncoding.cs` implements that specification and is not the authority for the contract. Function values use the compiler-specific convention described below and implemented by `FunctionValueBuilder.cs`.

### Choice values

Choice values at selected interfaces follow [the choice-value specification](../../../../guide/elm-value-encoding.md#choice-values), with the separately specified primitive representations for booleans, strings, bytes, and floats. Emission and argument projections derive their physical layout from that contract.

The sequential IR compiler folds a list expression's leading constant items into
the literal prefix of a `Build_List_With_Prefix` instruction.

### Relation to Platforms

When looking at the compilation of Elm programs to Pine, a platform is just a constraint on the type of the entry point. Since the platform is the system that translates between values and effects, it is outside the scope of the Elm app and this specification.

### Type-only module interfaces

`ElmModuleTypeInterface` describes types, public constructor signatures, and value
signatures without supplying any executable bodies or assuming a runtime
representation for opaque types. The shared inference environment uses these
signatures in both compilation and compiler-derived language-server diagnostics.
The standard catalog covers `Platform`, `Platform.Cmd`, `Platform.Sub`, `Task`,
`Process`, and the public `Time` API. Implemented source exports take precedence.

Resolved builds select these interfaces only for the corresponding bundled
package substitutions, preserve direct-dependency visibility, and rewrite nominal
type identities alongside package module identities. Interfaces do not satisfy
strict implementation-closure checks or permit upstream fallback for a replacement.
They do allow pure functions to mention otherwise unimplemented opaque types.

For diagnostics, annotated public functions in effect modules and modules importing
an unavailable `Elm.Kernel` module also provide type-only signatures (for example
`Browser.Events.onAnimationFrame` and `Browser.element`). Their type
dependencies are still resolved and demanded, but their backend-specific bodies
are not needed to analyze callers. Executable compilation instead demands the
actual bodies, so pure helpers in effect modules remain compilable.

These signatures still require their referenced types to resolve. Substituted
modules must preserve public type aliases, not replace them with distinct opaque
types. For example, bundled `Json.Decode.Value` aliases `Json.Encode.Value`, so
`VirtualDom.property` accepts encoded JSON values without demanding its kernel
implementation.

Effect-manager `command` and `subscription` operations are type-only symbols,
not generated Elm declarations or crash-on-invocation stubs. If a demanded value
requires one of these operations or another interface-only value, compilation
fails before emission with an explicit "no executable implementation" error.
Canonicalization caches retain this distinction and the interface's type dependencies.

### Simplified Internal Function Interfaces

For functions not called directly from outside, the compiler may emit a simplified interface to optimize for smaller program size or runtime efficiency.

The following are some examples of such optimized internal representations:

+ For a parameter that has a choice type, we might omit the tag if the source type declaration only contains a single tag anyway.
+ For a parameter that has a record type, we might omit field name labels if the record type is closed, or we can otherwise prove that each field name used by the function always has the same offset.

We use these optimizations for both function parameters and return values.

The compiler tracks the concrete representations of function parameters and return values internally to ensure correct argument packaging and return value consumption.

## Function Applications

To compile a function application from Elm syntax, we use the 'ParseAndEval' expression variant of the Pine language. This expression creates a new environment for evaluating an expression, similar to the 'eval' functions found in other languages, such as Python. Since there are no symbolic references in Pine, we transport any other functions that the called function depends on into this new environment.

Function applications are grouped into full applications and partial applications. Partial applications are all usages of functions in which fewer arguments are supplied than the number of parameters. These partial applications produce function values.

> Note: The approach using function values and a generic application works in any case. The reason we use a different implementation for the full application case is to emit more efficient code.

### Full Function Applications

For function applications where the number of arguments equals the number of parameters of the function (non-partial application), we use the following pattern to compile Elm function applications, as a convention:
The environment is a flat list. The first item in this list contains all the encoded function bodies needed for further applications. This set contains all the transitively referenced functions that have not been inlined. The remaining items in the list are the arguments from the source Elm code, each at its own position in the root list.

The important point here is what **flat** means: The arguments are flat at the
**root env level**. The env-functions payload itself still remains grouped as
the first root item. So for a full application with two Elm arguments, the
shape is:

```txt
[ [envFunctions]
, arg0
, arg1
]
```

and **not**:

```txt
[ [envFunctions]
, [arg0, arg1]
]
```

This distinction matters when reading instruction traces. A trace that shows
one `Build_List` to materialize the env-functions list and a second
`Build_List (arity + 1)` to materialize the root env is still following the
flat-root convention. The former builds the item at root index `0`; the latter
assembles the complete root env list containing the env-functions at index `0`
followed by the flattened arguments.

For example, a recursive function, when calling itself via 'ParseAndEval', composes the new environment so that it also contains a representation of the function itself in encoded form, to enable continuing recursion in the non-terminating branch.

The following example illustrates the pattern using a concrete recursive function:

```Elm
factorial : Int -> Int
factorial n =
    if Pine_builtin.int_is_sorted_asc [ n, 1 ] then
        1

    else
        Pine_builtin.int_mul
            [ factorial (Pine_builtin.int_add [ n, -1 ])
            , n
            ]
```

Here, we have one entry for the encoded function and one entry for the parameter defined in the Elm source code.
Following the pattern established earlier, our expression to create the new environment value looks as follows:

```txt
[ [ value_encoding_factorial ]
, Pine_builtin.int_add [ n, -1 ]
]
```

Because of the direct recursion, the calling function happens to be the called function, so placement of the components in the environment is symmetrical. The parameter named "n" is at index 1 in the flat environment (right after the env functions list):

```txt
[ [ current_env[0][0] ]
, Pine_builtin.int_add [ current_env[1], -1 ]
]
```

Following this pattern ensures that common inspection and profiling tooling can parse and analyze the invocations. We also use these tools to derive symbols for pseudo-functions rendered as part of snapshot tests.

When implementing or reviewing this compiler path, the key property to preserve
is: **Every Elm argument of a full application must become a sibling entry in
the root env list, immediately after the env-functions list.** If a trace shows
the compiler first assembling a separate root-level args list and then pairing
that list with the env-functions list, that would be the older nested shape and
would not satisfy this convention.

### Composition of the Environment Functions List

The following are general rules we use to compose the list of functions in the eval environment introduced above.

> **Post-§7.6b / Approach A1 status (analysis-doc 2026-04-24).** The
> runtime env-functions list is restricted to the **SCC members only**.
> Cross-SCC dependencies are no longer threaded through
> `current_env[0]`; instead they are inlined at the call site as a
> `Literal(callee.EncodedExpression)` (Form A) or
> `Literal(callee.WrapperValue)` (Form B) sourced from the
> caller-side `CompiledFunctionInfo` cache. Approach A1 (committed
> 2026-04-24) further specifies that **every** function — recursive or
> not — is wrapped in the uniform `WithEnvFunctions` shape; non-recursive
> single-member SCCs simply have an **empty** env-functions list at
> `env[0]`. The `WithoutEnvFunctions` specialisation that briefly
> existed under §7.7 has been removed. See the subsection
> *"Storing Compiled Functions and Two Call-Site Forms (Form A and
> Form B)"* below for the details.

#### What to Include in the Environment Functions List

+ All functions in a group of mutually recursive functions (the SCC members) must be included.
+ For non-recursive single-member SCCs the env-functions list is **empty**, but the wrapper still uses the uniform `WithEnvFunctions` shape with `env[0]` holding the empty env-functions list. Parameters live at `env[1+i]` regardless of whether the env-functions list is empty.

#### How to Order Entries in the Environment Functions List

+ All functions in a group of mutually recursive functions ([strongly connected component](https://en.wikipedia.org/wiki/Strongly_connected_component)) use the same order. This makes it easier to model invocations in the recursive set, since we can forward the entire list rather than individual items.
+ The order is the SCC members in stable sorted order (typically alphabetical by qualified name) so that emission is deterministic across compilations.

#### Forwarding the Env-Functions List on Same-SCC Calls

Because every member of an SCC shares the **same** env-functions list — the SCC
member list in stable sorted order, identical for all members — a same-SCC call
site does **not** need to rebuild the env-functions list element by element.
The caller's `current_env[0]` is exactly the value the callee expects to see
at `env[0]`. Saturated same-SCC call sites therefore forward
`current_env[0]` as a single value (one path-read), instead of emitting one
path-read per SCC member followed by a `Build_List`.

For example, for an SCC `{f, g}` of two mutually recursive single-argument
functions, a call from `f` to `g` emits the call environment as

```txt
[ current_env[0]
, arg0
]
```

rather than the previous shape

```txt
[ [ current_env[0][0], current_env[0][1] ]
, arg0
]
```

This applies only to **same-SCC** callees. Cross-SCC callees still inline the
callee's env-functions list as a literal value at the call site (see Form A
under *"Storing Compiled Functions and Two Call-Site Forms"*); their
env-functions list is generally a different list from the caller's.

### Function Values And Generic Function Application

The Elm programming language supports first-class functions and partial application. When a function whose declaration we know (it is not a parameter in the current context) escapes the current context, the Elm compiler emits a representation of this function as a value that can then be freely passed around to other parts of the program and applied sometime later.

A function value encodes a function in a way that enables the incremental addition of further arguments. For each argument, the applying side uses a `ParseAndEval` expression — this is exactly the **Form B** mechanism described in the *"Storing Compiled Functions and Two Call-Site Forms"* subsection below; the same mechanism is used both for a function value of unknown origin and for a known callee that is not saturated at its call site.

This function value contains not only an encoding of the function body, but also a list of the encoded function bodies the wrapped function depends on. For recursive SCC members the list contains the SCC members; for non-recursive functions the list is empty (any cross-SCC callee referenced from the body is inlined at its own call site as a literal — so the dependency does not need to be carried around as an env-functions entry). The wrapper shape is uniform in either case (Approach A1): `env[0]` always holds the env-functions list, even when that list is empty.

For function applications where the function is a value of unknown origin, the compiler emits an expression that adds the given arguments using a form that allows for generic partial application. It emits this partial application as `ParseAndEvalExpression`, where the `Environment` contains the argument value. (If the Elm application expression contains multiple arguments, the compiler nests this pattern recursively)

When emitting a function value, the compiler creates a corresponding wrapper matching the number of parameters. On application of the last argument, the wrapper uses an environment structure as described in the 'Full Function Applications' section.

### Storing Compiled Functions and Two Call-Site Forms (Form A and Form B)

This subsection describes the design that the emitter and all consumers
of compiled Pine values are migrating toward. The full rationale, the
incremental migration plan, and the per-step status notes live in
[`explore/internal-analysis/2026-04-22-analysis-inline-non-recursive-callees.md`](../../../../explore/internal-analysis/2026-04-22-analysis-inline-non-recursive-callees.md).

**Four properties stored per emitted function.** For every top-level
function the compiler records:

1. **`WrapperValue`** — the partial-application wrapper as a `PineValue`,
   produced by `FunctionValueBuilder.EmitFunctionValueWithEnvFunctions`
   for every function (recursive or not — Approach A1). This is the
   value that escapes when the function is used as a first-class value.
2. **`ParameterCount`** — the function's declared arity.
3. **`EnvFunctions`** — the list of captured env-function values used
   by the closure. Empty for non-recursive single-member SCCs;
   otherwise the SCC member list in stable sorted order. The wrapper
   always reserves `env[0]` for this list, even when empty.
4. **`EncodedExpression`** — the function body encoded as a `PineValue`
   in the env-functions-at-index-0 layout (i.e. `env[0]` holds the
   captured env-functions list and `env[1..N]` hold arguments
   `arg0..arg{n-1}`). This is the artifact callers parse-and-eval at
   saturated call sites (Form A).

**Two functionally equivalent call-site forms.** At every call site the
emitter chooses one of:

- **Form A — saturated, compact.** Used when the number of supplied
  arguments equals `callee.ParameterCount`. A single `ParseAndEval`
  whose `encoded` is `Literal(callee.EncodedExpression)` and whose
  `environment` is `List [ Literal(List(callee.EnvFunctions)), arg0, …, arg{n-1} ]`.
  For non-recursive callees the literal env-functions list is empty.
- **Form B — generic, per-argument chain.** Used otherwise (partial
  application, or where the arity is not statically known). A nested
  `ParseAndEval` chain whose innermost `encoded` is
  `Literal(callee.WrapperValue)` and where each level supplies one
  argument as the `environment`.

**Rationale.**

- Form A keeps the saturated common case down to a single
  `ParseAndEval`, reducing both expression-node count and runtime work.
- Form B preserves a uniform partial-application pathway and lets call
  sites pass a callee whose arity is not statically pinned.
- Storing all four properties — instead of just the wrapper value —
  removes the per-call-site cost of re-deriving the encoded body from
  the wrapper.

**Canonicalization requirement.** All consumers of compiled Pine —
most importantly the static-program parser used by snapshot tests —
must recognize **both forms** and canonicalize them to the **same
name** for any saturated application of the same callee. Without this,
a downstream comparison would diff Form A and Form B occurrences of
the same logical call. The canonicalization currently lives in
`StaticProgramParser.ParseCurriedFunctionApplication`; Form A is
detected via the optional `IdentifyEncodedBodyOptional` callback on
`StaticProgramParserConfig<T>`, which maps an encoded-body value back
to the originating callee identifier.

**Uniform wrapper layout (Approach A1).** Every emitted wrapper uses
the same runtime environment shape: `env = [envFunctions, arg0, ...,
arg{n-1}]`. Parameters always live at `env[1 + paramIndex]`. The
env-functions list is empty for non-recursive single-member SCCs, but
the slot at `env[0]` is still present. This uniform layout lets every
consumer — `NamesFromCompiledEnv.BuildApplicationFromFunctionRecord`,
`StaticProgramParser.ParseExpression`, and
`ElmInteractiveEnvironment.ApplyFunctionArgumentsForEvalExpr` —
operate without a layout discriminant. (The earlier two-shape design
is summarised in
[`explore/internal-analysis/2026-04-24-analysis-simplify-function-record-layout-flags.md`](../../../../explore/internal-analysis/2026-04-24-analysis-simplify-function-record-layout-flags.md).)

## Closures

The Elm programming language supports closures that capture the values of bindings in scope. Following is an example:

```Elm
map : (a -> b) -> List a -> List b
map f xs =
    foldr (\x acc -> f x :: acc) [] xs
```

The compiler resolves closures via lambda lifting in an early step in the compilation pipeline. The code below shows the result of the lambda lifting stage for the earlier example of a closure:

```Elm
map : (a -> b) -> List a -> List b
map f xs =
    foldr (map__lifted__lambda1 f) [] xs


map__lifted__lambda1 f x acc =
    f x :: acc
```

## Type Inference

This Elm compiler implements only partial type inference. Since it is not sufficient to detect all type mismatches, users also want to use an additional type checker to verify that a given Elm program is valid.

Source lowering rejects cases whose patterns are provably non-exhaustive and record
reads and updates whose inferred receiver is a known non-record or a closed record
missing the requested field. An unresolved type is not a type error by itself.
An exhaustive case uses its final arm as the default for typed input. Where
coverage is unknown, the unmatched path returns an empty list. The generic
record helpers also return an empty list for invalid raw inputs. Neither
operation evaluates a diagnostic as Pine code.

Case lowering keeps one scrutinee argument when an opaque call can be reused
on the same executed path. An SCC code lookup can be small while invoking an
expensive recursive parser, so the code-size limit is separate from this
sharing decision. CFG inlining can splice the case worker into the caller
while keeping its scrutinee argument in a local. Calls needed by both the
scrutinee and a capture stay together in the caller so CSE can share them.
Other captured calls stay in the arms that use them.

The [2026-10-07 frontend design](../../../../explore/internal-analysis/2026-10-07-frontend-compiler-design.md) retains today's type-checking coverage and existing regression behavior for the planned frontend change. Complete type checking remains a future project. Rootless application analysis must report the naming and type errors supported by that implementation, not claim that an absence of diagnostics proves type correctness.

Another implication of this partial type inference is that adding type annotations can yield more efficient code.

The limited type inference here supports:

+ Type of binding from type annotation, if it does not contain any type variable or open record.
  + This also covers infix operators that constrain to a concrete type, like `//` and `/`.
+ Type of function argument from function type.
  + This function type does not have to come from an annotation, but could also have been inferred.
  + Includes function applications using choice type tags (e.g., `Maybe.Just`, `Result.Ok`)
  + Includes applications of functions implied by record type alias declarations.
  + When a variable is used as an argument, its type is inferred from the function's parameter type at that position.
+ Picking up primitive types from int pattern, hex pattern, string pattern, etc.
+ Type of tuple from tuple expression. (item -> tuple)
+ Type of tuple item from tuple expression. (tuple -> item)
+ Type of tuple item from tuple pattern.
+ Type of list item from list pattern.
+ Type of list item from uncons pattern.
+ Type of list from list expression.
+ Type of argument from 'named' pattern (deconstruction of choice type tag).
  + This also works in expression contexts: when a variable is used as an argument to a choice type constructor, its type is inferred from the constructor's argument type.
+ Type of record from record expression.
+ Type of record field from record access.
+ Type of record field from record update.
+ Distinction between `String` and `List a` to emit specialized code where the `++` operator (`appendable` type class) is applied.
+ Propagation via arithmetic operators like `+` `-` (`number` type class) to distinguish between `Int` and `Float` and emit specialized code for `Int` arithmetic. When one operand has a known type, the type propagates to the other operand in the expression.
+ Type inference through let expressions: Types are propagated from parameters through let bindings. When a let binding's expression has an inferred type, that type is associated with the binding name for use in subsequent expressions.
+ Type unification between branches: In if/case expressions, the types of all branches are unified to determine the most specific common type. For example, if one branch returns `Int` and another returns a `number` literal, the result type is `Int`.

## Arithmetic Operations

The Elm core library offers arithmetic operations that are polymorphic and work on the `number` type class. The core library exposes these only as operator symbols.
For example, it [exposes `Basics.add` as an infix operator `+`](https://github.com/elm/core/blob/84f38891468e8e153fc85a9b63bdafd81b24664e/src/Basics.elm#L82), which also implies the availability as a function named `(+)`.

Implicit operator resolution supports both infix and prefix forms. Floating-point division `/` and `(/)` resolve to the compiler-native `Basics.fdiv`; integer division `//` resolves to `Basics.idiv`.

The native boolean operations also expose curried function values: `(&&)`,
`(||)`, and `xor` can be partially applied, captured, and passed to helpers such
as `List.map` or `Tuple.mapSecond`. Infix `&&` and `||` retain short-circuit
evaluation. Native function values must be registered in `GetFunctionValue`,
`KnownDeclarationNames`, and `IdentifyFunctionValue`, not just in the direct
application/type-information catalog.

`truncate` rounds toward zero in both syntax-interpreter discovery and compiled
Pine execution. Integral Pine numbers retain their value; rational floats divide
their numerator by their denominator. Nonfinite values truncate to zero.

For operations where we prove the type must be `Int`, we emit specialized code accordingly. In cases where the type is `Float` or an unconstrained `number`, we emit a function that works with any `number` values.

Where the type is constrained to `Int`, we lower `Basics.add` and `Basics.mul` from Elm directly to the `int_add` and `int_mul` Pine builtin functions. We also lower `Basics.sub` to a combination of `int_add` and `int_mul` by multiplying the right operand by `-1` and then adding it.

## Records

At selected public interfaces, Elm records follow [the record encoding specification](../../../../guide/elm-value-encoding.md#records), including its field-ordering requirement. Private record representations may differ when the compiler preserves the boundary contract.

### On-the-wire layout

The marker, field-name/value positions, and empty-record representation are defined in [Elm Value Encoding](../../../../guide/elm-value-encoding.md#records), not by this implementation guide or its decoding helpers.

### Record Access and Record Update

How we handle record access and record updates depends on how much we know about the record type at compile time: when we have inferred a closed set of field names, we use the field-name index to perform an index-based lookup or insertion. With the flat layout, the value at sorted field index `N` lives at outer slot `2*N + 2` of the record list, so a static field access lowers to `head (skip (2*N + 2) record)`.

However, due to row polymorphism, that index can vary across call sites if the function we emit has not been narrowed to a closed set of field names. In these cases, we emit a function that recursively scans the record to find the field with the matching name. The recursive helpers in `RecordRuntime.cs` walk the field stream in pairs (`skip 2` per step) after dropping the tag.

### Record Constructors

In Elm, a `type alias` declaration of a record type also implies the creation of a function of the same name. These record constructors can be used like other functions, including partial application.

The order of arguments is the same as the order in which the fields appear in the type alias declaration code. This means that multiple record type alias declarations can produce the same type, but different constructors.

## Composition of Module Values

The compiler interface offers functions that return module values, or a composition comprising multiple named modules, such as `CompileInteractiveEnvironment`

This grouping describes current output packaging, not semantic compilation units. In the planned declaration-demanded interface, only explicitly requested roots are externally callable exports; dependencies and generated helpers remain internal. Inspection names need not expose additional callable values.

Each module value in turn encodes a list of named values. The declarations included here fall into two categories:

1. Declarations the caller selected as entry points to be compiled.
2. Additional entries to support inspection and debugging use cases.

Tooling for inspection and parsing uses these additional names when transforming from Pine program code into a human-readable representation. Some of these names correspond directly to declarations in the source program code. Other names are derived from source declaration names by adding a suffix to uniquely distinguish specialized variants of functions from the source code. That suffix consists of a plus sign, followed by a hexadecimal representation of a hash code. That hash code is derived from a description of all the specializations applied to the source function to arrive at the named variant.

Examples for specializations that can result in varied forms of a function:

+ Fixing a function parameter to a concrete value.
+ Constraining the type of a parameter from an open record to a closed record.
+ Constraining a parameter from a type class like `number` to a concrete type like `Int`.

## Compilation Stages

### Declaration-Demanded Frontend

The [frontend design contract](../../../../explore/internal-analysis/2026-10-07-frontend-compiler-design.md#agreed-implementation-contract) is authoritative. `CompileInteractiveEnvironment`, `CompileResolvedEnvironment`, and the lowering overloads accept explicit declaration roots. `ElmSourceCompilation` provides caller conveniences for enumerating roots from selected files and separately evaluating zero-parameter root code; file selections are not compiler roots.

+ Callers explicitly select declaration roots, including host bridge functions. Dependency discovery and generated helpers do not add implicit roots.
+ A missing root fails the entire request. Empty roots produce no compiled declarations and require no declaration analysis.
+ Canonicalize only demanded top-level declarations and their semantic dependencies, including type and scope dependencies. Canonicalize the complete body of each demanded declaration, including unused local bindings.
+ Resolve demanded names using available, visible declarations. Do not treat hypothetical exports of missing imports as ambiguity candidates. Application analysis still reports those missing imports.
+ Modules supply source-level resolution context. After canonicalization their boundaries are dissolved; source metadata may remain available for diagnostics. Package ownership and import visibility must remain enforced.
+ Share resolution and semantic-analysis logic with rootless application diagnostics and source queries. Analysis returns source-located diagnostics; queries return reliable answers with relevant diagnostics or explain why an answer cannot be established.
+ Compilation does not materialize root values by executing them; callers perform evaluation separately. Ordinary compile-time optimization remains allowed.
+ Reuse unchanged work based on the consulted inputs, including scope changes and failed lookups, while preserving cross-declaration optimization.
+ Do not introduce compiler-level snapshots or program revisions. Editor coordination and Interactive history belong to callers.

`Canonicalization.CanonicalizeDeclarations` indexes source scopes, resolves references in demanded bodies, and demands their owning declarations. Its distinct type/value indexes handle shared spellings without false naming clashes. Caller-owned parse dictionaries reuse unchanged source texts. Semantic processing follows [Elm Dependency-Closed Declaration Units](../../../../guide/elm-dependency-closed-declaration-units.md).

Declaration templates are keyed by range-free abstract syntax, explicit anonymous
resolution answers, and canonicalization options. The boundary supplies current
answers, including missing, private, ambiguous, shadowing, and fresh-name
observations, before every lookup. Dependency bodies, package labels, source
owners, and source locations are not template inputs. Diagnostics and
output-to-input structural paths are rebound to the current caller's concrete
syntax outside semantic caching.

`DeclarationUnits.SccModel` distinguishes `ValueScc` from `TypeScc`. Value members
are functions, ports, and infix definitions; type members are choice types and
aliases. References within a component are unqualified. Direct dependencies
are keyed by qualified symbols in separate value and type collections.
Constructor keys select their owning type member without replacing the
constructor symbol. Several keys, including type and constructor keys, can
share the same retained `TypeSccModel`. Relative dependency qualifiers preserve
distinct binding roles even when their target artifacts are equal.

Immutable SCC values embed shared dependency values, not transitive copies or
semantic SCC identifiers. Internal fingerprints accelerate comparison and
derived compiler naming. Fingerprints now stream the versioned binary SCC
format into SHA-256, with external references to binary declaration hashes and
dependency SCC fingerprints instead of serializing JSON. The compiler-independent
AST codec supports shared expression/annotation references across declaration
batches; see the [binary encoding guide](../../../../guide/elm-abstract-syntax-binary-encoding.md)
for the wire formats, streaming APIs, and persistence/resolver contract.
Construction validates member kinds, namespace-specific
symbol selection, closure, and strong connectivity; concurrent interning returns
one retained representation. `SccGraph.Repartition` rebuilds components after
edge changes, qualifies newly external member references with collision-free
names, and returns a member-to-export map that can select multiple SCCs.

Retain one `Canonicalization.DeclarationCache` for the desired application scope
and pass it via `canonicalizationCache` to compilation, analysis, or query entry
points. `ElmTestRunCacheSession` owns one for repeated test/watch runs; the language
server owns one for repeated diagnostics. The cache supports concurrent callers,
deduplicates equal input versions on insertion, exposes retained-entry `Count`,
and releases entries through `Clear`. In-flight calls may publish results after
a clear. Different historical input combinations remain reusable until cleared
or the cache is discarded. When omitted, this cache and every compiler stage's
storage are created for that invocation, not retained globally.

`DeclarationCache.Semantic` also owns independently keyed caches for SCC
construction, compiler projections and binding-preserving views, builtin/core
operator lowering, debug-log removal, conversion to compiler functions,
owner-local lambda lifting, and SCC emission (including emission failures).
Syntax passes consume and produce SCC graphs. Removing edges can split an SCC;
the pipeline's `UnitExports` and `SourceFunctionIds` describe the resulting
exports. Derived views retain own syntax and direct dependency metadata, not
dependency function bodies. Closure traversal visits each shared component once
through both dependency collections.

Pass the same `canonicalizationCache` to successive `LowerToCompilerModel`,
`CompileInteractiveEnvironment`, or `CompileResolvedEnvironment` calls to reuse
all stages. Operator lowering and compiler-model conversion operate on SCC
inputs and cache only SCC results. Their pass-local inference contexts share
derived binding-preserving views; no per-function anonymous projection,
environment fingerprint, or nested lowering cache is constructed. Fully cached
passes skip inference-context construction entirely. Partial misses prepare only
the missing SCCs' dependency closure, plus native String/Char type metadata,
not unrelated cached roots. Marker/trim controls and
`Clear` cover the graph caches as well as canonicalization.

The uncached declaration helpers are used for execution-local generated closures
and standalone syntax/IR analysis. They share the lowering kernels, not a second
semantic cache architecture. `SourceLoweringProjection`, `SourceCompilationCaches`,
and the `compilationCaches` parameters have been removed. Retain the canonicalization
bundle instead; changing a dependency body intentionally changes dependent SCC keys.

Elm test watch sessions and language-server testing retain this same bundle for
syntax-preserving discovery and runner compilation. Runner compilation lowers
reachable source SCCs through `SccCompiler`, rebinds generated callbacks to their
resulting exports, and caches pure source emission. Runtime captures remain
execution-local and are never inserted into source SCC, lambda-lifting, or
emission storage. Their hosts mark each semantic tier independently so old
transformation versions can be trimmed even when canonical templates stay warm.

`AnalyzeApplication` checks application declarations and import/exposing diagnostics without lowering or emission. `QueryDeclaration` uses the same demand logic for definition and partial type information. These operations return source-located diagnostics, including unavailable dependencies rather than treating incomplete analysis as clean.

Retain the concrete-to-abstract syntax boundary. A future typed representation can follow canonical abstract syntax before binding-changing transformations; complete type checking is outside this migration.

### Overall Pipeline

At a high level, the compiler processes demanded declarations in the following order:

1. Parse Elm source into Elm syntax trees.
2. Canonicalize explicit roots and their semantic dependencies, using source scopes for resolution.
3. Construct the typed, dependency-closed SCC graph.
4. Unless syntax optimization is disabled, lower builtin/core operators and
   optionally remove `Debug.log`, rebuilding the graph after each pass.
5. Convert SCCs to the compiler-owned model, then lambda-lift closures.
6. Emit SCC callable artifacts and package only the requested roots.

SCCs that depend on `Debug.todo` return `DebugOk value []` or `DebugTodo message []`
as ordinary Pine values. A caller propagates `DebugTodo` without using its payload as a
normal Elm value; unselected branches are not evaluated. Higher-order calls carry the
calling convention on the callable, not on the ordinary return value, so an Elm type
with a constructor named `DebugTodo` is still ordinary data. Unrelated exports keep
their ordinary successful return shape. The empty list in both variants is reserved for
future `Debug.log` forwarding. The compilation pipeline result's
`RootFunctionReturnsDebugResult` map reports the return convention for every requested
root by qualified name, so callers do not need to infer it from the returned value.

Source-oriented analysis APIs still accept source syntax. The compilation pipeline does not synthesize module shells after canonicalization. Emission groups the requested exports by namespace for existing environment consumers, but does not export dependency declarations.

Future Elm syntax optimizations, including inlining and monomorphization, operate
on the SCC graph before conversion to the compiler-owned model. They may change
the SCC partition and must preserve dependency binding roles when moving syntax
between scopes; they are not currently enabled by the standard pipeline.

### Canonicalization

#### Input to Canonicalization

Inputs are source syntax with resolved package ownership and an explicit set of declaration names. `PrepareForDeclarationDemandAsync` isolates package namespaces and inaccessible imports, while preserving direct-dependency visibility and authoritative substitutions. Reading import/export metadata does not demand all declaration bodies. Unused missing imports are recorded for application analysis rather than rejected before declaration demand is known.

#### Output from Canonicalization

Demanded declarations retain concrete syntax locations and ranges. `CompilerModuleSyntax` supplies rewritten syntax with original ranges for resolved builds, avoiding diagnostic drift caused by formatting rewritten sources.

The declaration result contains resolved references, diagnostics, and dependency relationships. Source-shaped debug output can retain imports and exposing lists as provenance; abstract lowering does not use them for resolution or compilation boundaries.

Preparation assigns compiler-qualified package identities independently of demanded roots, so adding roots does not change the identity of previously resolved declarations.

Callers selecting host-facing package functions must use these owner-qualified identities as roots. The web-service caller resolves its explicit JSON codec roots through the selected `elm/json` source paths, then labels those exports `Json.Encode` and `Json.Decode` for the existing host adapter. These are output-interface labels only: they do not change source name resolution, expose additional dependencies, or bypass package visibility.

Namespace rewriting preserves explicit import qualifiers even when an alias matches the source module's own name. For example, `module Encode` with `import Bytes.Encode as Encode` must resolve `Encode.encode` through that import, not rewrite it as a private self-reference.

Besides canonicalizing references in module contents, the canonicalization stage also produces errors like ‘Name Error’ and ‘Name Clash’, including the source ranges to render error messages in the right places.

#### Diagnostic presentation

Canonicalization diagnostics identify the owning declaration rather than merely its source module. The terminal displays every declaration in the demand chain, each declaration location, the exact reference in its predecessor, and relevant import/alias/exposing context. Same-module hops are not collapsed. Type and constructor references retain both the referenced symbol and the owning declaration. Backend errors use the same declaration-chain display and report unavailable executable implementations without presenting dependency-layout internals as a user remedy.

`DeclarationReference` records this source provenance in the caller's result,
outside shared semantic cache values. Imports remain source-scope metadata, not
dependency edges. Unresolved-reference details distinguish missing sources or
APIs from export and scope violations, and point to the supplied target source
when available. Resolved compilation failures also list authoritative package
replacement identities.

`AnalyzeApplication` and `QueryDeclaration` reuse the resolution explanations and expose related source locations. Rootless analysis does not label its declarations as compilation roots. The CLI treats `ElmCompilationException` as an expected diagnostic failure, prints the message to the error console and returns a failing exit status; unexpected implementation exceptions are not hidden by a broad catch.

### Specialization

The standalone `ElmSyntaxSpecialization` helper implements specialization over
flat syntax. It is not part of the standard SCC pipeline. A future graph-based
stage must preserve dependency scopes and rebuild the SCC partition.

**Specialization** means creating an additional declaration whose parameter list or return type is specialized for a particular call pattern.

Typical examples are:

+ A higher-order function where one parameter is fixed to a concrete top-level function, inline lambda, or record-access function such as `.fieldName`.
+ A function that destructures a single-constructor choice type, where the specialized variant can receive inner fields directly instead of receiving the wrapped outer value.
+ A recursive or mutually recursive function where the compiler needs a named specialized variant to preserve recursion while removing or reshaping specialized parameters.

The defining properties are:

+ Specialization **adds declarations**.
+ The specialized declaration may have a **different function signature** from the source declaration.
+ Call sites may be rewritten to target the new specialized declaration.

Generated specialized functions are named deterministically. Tooling and inspection code can therefore show both original declarations and their specialized variants in a stable way.

#### Shape of the Specialization Transformation

Specialization uses two main passes:

1. A collection pass walks expressions and records which function specializations are needed.
2. A rewrite pass deduplicates those requests, assigns stable generated names, and updates call sites to use them.

This split is important because recursive and mutually recursive functions often need a named specialized variant instead of direct substitution at the original call site.

#### What the Specialization Stage Produces

The input to the stage is a set of Elm declaration syntax nodes. The output is another set of Elm declaration syntax nodes:

+ Existing declarations may have rewritten bodies.
+ The returned set might contain additional generated declarations representing specialized variants.
+ Generated declarations may have parameter lists that differ from the original source declaration because specialized-away parameters are removed or wrapper parameters are flattened.
+ The transformed syntax remains in Elm form so that later pipeline stages can continue to use the same syntax model and compilation logic.

#### Boundaries and Non-Goals

The current stage also has deliberate limits:

+ Standalone callers configure it independently; the standard compiler does not enable it.
+ It does not try to specialize every call site; its configuration restricts it to opportunities that align with the current function-oriented heuristics.
+ It avoids relying on local let-bound helper references as specialization triggers, because those can interact poorly with lifted dependencies across module boundaries.
+ It preserves recursion by generating specialized recursive variants instead of blindly expanding recursive calls inline.
+ It skips specialization for very large function bodies to avoid excessive work and code growth.

### Inlining

The standalone `ElmSyntaxInlining` helper can follow standalone specialization.
Neither flat-syntax helper runs in the standard SCC pipeline.

#### Definition of Inlining

**Inlining** means rewriting expressions inside existing declarations without introducing additional top-level declarations and without changing the signature of the declaration being rewritten.

This includes the following categories:

+ Inlining direct calls where the supplied arguments make substitution profitable.
+ Beta-reducing lambda applications.
+ Reducing record-access-function applications when the record value is known.
+ Simplifying generated let expressions and related wrapper/unwrapper patterns after substitution.

The defining properties are:

+ Inlining **does not add declarations**.
+ Inlining **does not change function signatures**.
+ Inlining rewrites bodies of existing declarations so later stages receive simpler Elm syntax.

#### What the Inlining Stage Produces

The input to the stage is a set of Elm declaration syntax nodes. The output is another set of Elm declaration syntax nodes:

+ Existing declarations may have rewritten bodies.
+ No additional declarations are introduced by the inlining stage itself.
+ Function names and function signatures of those existing declarations remain unchanged.
+ The transformed syntax remains in Elm form so that later pipeline stages can continue to use the same syntax model and compilation logic.

Because of these limits, there are optimizations that remain outside this stage. For example, simpler let-block substitution is described separately below and is not the same as adding specialized top-level declarations.

### Builtin Operator Lowering

The standard compiler runs builtin/core operator lowering on the canonical SCC
graph, before conversion to the compiler model and lambda lifting.

This stage stays in Elm syntax, but it rewrites certain canonicalized Elm operator applications into explicit builtin-oriented Elm expressions that later compilation stages can map more directly into Pine. In particular, when type inference proves an arithmetic operation is on `Int`, the stage lowers:

+ `Basics.add` / `(+)` to `Pine_builtin.int_add`
+ `Basics.mul` / `(*)` to `Pine_builtin.int_mul`
+ `Basics.sub` / `(-)` to `Pine_builtin.int_add` combined with `Pine_builtin.int_mul [ -1, right ]`
+ Unary `-` on an `Int` to `Pine_builtin.int_mul [ -1, operand ]`. Negated integer literals fold directly to signed literals, and operands that may be floats retain generic negation.

Use the lowered compiler program to inventory remaining generic `Basics` operations. Source syntax alone still contains calls that the compiler specializes, including `++` on known strings and lists.

When type inference proves a comparison is on `Int`, the stage also lowers comparison operators to `Pine_builtin.int_is_sorted_asc`:

+ `Basics.le` / `(<=)` to `Pine_builtin.int_is_sorted_asc [ left, right ]`
+ `Basics.ge` / `(>=)` to `Pine_builtin.int_is_sorted_asc [ right, left ]` (operands swapped)
+ `Basics.lt` / `(<)` to `Pine_builtin.int_is_sorted_asc [ Pine_builtin.int_add [ left, 1 ], right ]` — since `int_is_sorted_asc` checks `<=`, adding 1 to the left operand converts the check to strict `<`. When either operand is a literal, the compiler folds the +1 offset into the literal instead of emitting `int_add`.
+ `Basics.gt` / `(>)` to `Pine_builtin.int_is_sorted_asc [ Pine_builtin.int_add [ right, 1 ], left ]` — operands swapped with the same offset strategy as `<`.

Additionally, when the stage encounters `Basics.and` / `(&&)` combining two `int_is_sorted_asc` applications that share a common middle operand, it merges them into a single call. For example, `a <= b && b <= c` becomes `Pine_builtin.int_is_sorted_asc [ a, b, c ]`. For strict comparisons (`<`), the merged form preserves all operands including the offset elements, resulting in `Pine_builtin.int_is_sorted_asc [ int_add [ a, 1 ], b, int_add [ b, 1 ], c ]`.

When both bounds are literals, strict comparisons can shift the literal instead: `x >= 0 && x < 4294967295` becomes `Pine_builtin.int_is_sorted_asc [ 0, x, 4294967294 ]`. The same fusion applies when later conjuncts follow the range check, without evaluating them if the range check fails. The VM lowers sortedness checks with this shape to one inclusive range instruction.

#### String Append Lowering

A chain of `Basics.append` / `(++)` has one `appendable` type throughout. If its result or any operand is known to be `String`, the compiler reads the character bytes at index 2 of each operand, concatenates them in source order with one `Pine_builtin.concat`, and adds the `String` tag once. An append inside a different operation (such as a `String.join` argument) remains separate.

#### Equality and Constant Membership Lowering

The stage also lowers `Basics.eq` / `(==)` to `Pine_builtin.equal` when type inference proves that the operand type supports *primitive equality* — meaning Pine structural equality is equivalent to Elm equality.

In Elm, only `Dict` and `Set` values can have different Pine representations that must be treated as equal (because the concrete red-black tree structure depends on insertion order). Similarly, `Float` (and the polymorphic `number` constraint) can have different Pine representations for the same value (The current implementation will sometimes reduce to a plain integer if the denominator is `1`). Any type that is guaranteed to never contain a `Dict`, `Set`, or `Float` value can therefore use `Pine_builtin.equal` directly, avoiding the overhead of the generic `Basics.eq` function.

The check is recursive over composite types via a single `TypeSupportsPrimitiveEquality` method:

+ **Primitive types safe for `Pine_builtin.equal`:** `Int`, `String`, `Char`, `Bool`
+ **Primitive types NOT safe:** `Float`, `number` (different Pine representations for the same value)
+ **Tuple types:** safe if every element type is safe (recursive)
+ **List types:** safe if the element type is safe (recursive)
+ **Choice types (Sum types):** safe if every argument type of every constructor tag is safe (recursive), with cycle detection for recursive types
+ **Type aliases:** expanded before checking
+ **Built-in collection types:** `List.List a` is treated as a list; `Dict.Dict` and `Set.Set` are always unsafe
+ **Type variables and unknown types:** not safe (could contain anything)

The same proof enables `List.member` specialization. The target must resolve
to the bundled implementation, and the list must fold to fewer than 32 static
items. Supported forms include literal lists, cons chains, bounded literal
`List.range` calls, and declarations composed from these forms. The compiler
binds the probe once and emits a chain of Pine equalities; the VM recognizes
the constant keys and uses a membership instruction instead of traversing a
list. It can return a Boolean, jump directly to a shared match branch, or
combine membership with a fixed-width slice.

### Current Implementation Deviations From This Conceptual Split

The standalone optimization helpers still deviate from the conceptual split
above in a few ways. They must be adapted to SCC graphs before integration:

+ The main implementation still lives in `Inlining.cs`, which contains both specialization and inlining logic behind the internal `PipelineStage` enum (`Combined`, `SpecializationOnly`, `InliningOnly`). The public wrapper classes `ElmSyntaxSpecialization` and `ElmSyntaxInlining` are currently thin entry points over that shared implementation, rather than fully separate implementations.
+ The shared implementation still exposes a combined entry point, `Inlining.Inline(...)`, which conceptually mixes specialization and inlining. Neither that entry point nor its dedicated wrappers runs in the production compiler pipeline.
+ Configuration and heuristics are still named from the inlining perspective: the shared stage uses `Inlining.Config` and the helper `ShouldInline(...)` to decide not only classic inlining but also several specialization opportunities. The wrapper boundary is cleaner than the naming and control flow inside the optimization engine.
+ `Inlining.cs` still contains logic and comments that treat specialization-generated declarations as part of the broader “inlining” machinery, for example in `InlineModule(...)`, which collects generated declarations and immediately reprocesses them. That behavior is correct for the shared engine, but it means the code structure still blurs the distinction between “specialization adds declarations” and “inlining rewrites existing declarations only”.

## Let Blocks

The most generic way to compile a let block is to treat it analogously to a module: local declarations can be compiled like module-level declarations. However, apply extensive inlining of let blocks (declarations are substituted at their usage sites) to simplify the emitted code.

A local declaration is not suitable for inlining if it contains a function application and is referenced more than once.

There is no need to check for recursive references in the block declarations separately, because a self-referencing declaration has at least one reference from within its own body (the recursive call), plus any references from the let block's body expression or other declarations. Since a recursive function must also be used somewhere (otherwise it is dead code), the total reference count is at least 2, and the declaration is automatically preserved in the block.

## Structural Type Model for Later Compilation Stages

### Scope and Purpose

The structural type model (`StructuralType`) is a type representation for use in the later compilation stages — after canonicalization and type checking have completed. It complements the existing `TypeInference.InferredType` model, which uses nominal typing (types identified by module-qualified names) as appropriate for the earlier stages.

In the structural type model, types are identified entirely by their structure (shape) rather than by their declared name. For example, the Elm types `Maybe Int` and a user-defined `type Option a = Some a | None` with `Option Int` would be represented identically if they have the same tag structure — both resolve to a choice type with tags `Just`/`Some` carrying an `Int` and `Nothing`/`None` carrying nothing.

The structural type model is used in compilation stages where:
- Type names have already been validated by the Elm type checker.
- User-facing error messages about type mismatches have already been produced.
- What remains is structural information needed for optimization and code generation: "this value is a choice type with these tags" or "this is a record with these fields."

### What the Model Represents

The model supports **non-specific types as they appear in source declarations**. It is not limited to fully-monomorphized concrete types. The full set of type variants:

**Primitive types:** `Int`, `Float`, `String`, `Char`, `Bool` — leaf nodes with no children.

**Type variables** (`a`, `b`, etc.) — for polymorphic functions that have not yet been specialized. For example, `List.map : (a -> b) -> List a -> List b` retains its type variables in the structural model.

**Constrained type variables** — Elm's built-in type classes, preserved as constrained variable variants:
- `number` — can be `Int` or `Float`
- `comparable` — can be `Int`, `Float`, `Char`, `String`, `List comparable`, or tuples of comparables
- `appendable` — can be `String` or `List a`

**Composite types:**
- `FunctionType(argumentType, returnType)` — function types, curried as in Elm.
- `ListType(elementType)` — list type with element type.
- `TupleType(elementTypes)` — tuple type with a list of element types.

**Record types:**
- `ClosedRecord(fields)` — a record with a fixed, known set of fields. Fields are stored in a dictionary keyed by field name.
- `OpenRecord(fields, rowVariable)` — an extensible record (`{ a | name : String }`) with known fields plus a row variable representing additional unknown fields.

**Choice (union/sum) types:**
- `ChoiceType(tags)` — identified structurally by its set of tags and their field types. Tags are stored in a dictionary keyed by tag name.

**Self-reference:**
- `Self` — represents "the enclosing type being defined," used to model recursive types without circular references. See *Recursive Types* below.

### Use Cases

**Equality checking:** Two types are equal if and only if their structures are equal. No need to compare module-qualified type names, handle re-exports, or trace type aliases. This is particularly valuable for specialization, where checking "is this the same type?" is a core operation.

**Assignability / subsumption:** The model provides a "fits into" check (`IsAssignableTo`) that determines whether a specific type satisfies the constraints of a more general type. This is used to:
- Select the right specialization when multiple specialized forms of a function exist.
- Determine if a value can be used as a function argument at a given call site.

Examples of assignability:
- `Int` fits into `number` (a number-constrained variable).
- A closed record `{ name : String, age : Int }` fits into an open record `{ a | name : String }`.
- `List Int` fits into `List number`.
- A choice type with a subset of tags fits into one with more tags.

**Type variable substitution:** The model supports substituting type variables with concrete types. This is used when instantiating a polymorphic function for a specific call site — for example, replacing `number` with `Int` to create a specialized version of `add : number -> number -> number` as `add : Int -> Int -> Int`. The `Substitute` operation traverses the type tree, replacing variables according to a substitution dictionary and leaving everything else (including `Self` references) unchanged.

### Limits

The structural type model is designed for later compilation stages only. It does **not** replace the nominal `InferredType` model used in earlier stages (canonicalization, type checking). Specifically:

- **No user-facing error messages.** The structural model does not carry enough provenance information to produce messages like "Expected `Maybe Int` but got `Result String Int`." Diagnostic output would need optional annotations for developer ergonomics.
- **Tag names are significant.** Structural equality compares tag names, field names, and the full structure of field types. Two nominally distinct types with different tag names (e.g., `type Meters = Meters Float` and `type Seconds = Seconds Float`) are structurally **different** — the tag names `Meters` and `Seconds` do not match. Only types with identical tag names, field names, and field type structures are considered equal.
- **Type variables are name-significant.** Two `TypeVariable("a")` nodes are equal, but `TypeVariable("a")` and `TypeVariable("b")` are not. Determining whether they represent "the same type" requires alpha-equivalence reasoning in the calling code.

### Recursive Types

Recursive types pose a fundamental challenge for a structural type model. A naive structural expansion of a recursive type leads to an infinite tree:

```elm
type Tree a
    = Leaf
    | Branch (Tree a) a (Tree a)
```

Expanding `Tree Int` structurally would try to inline the recursive reference infinitely. We cannot construct a finite value to represent this.

**Why circular references are not an option:** In .NET, one could in principle use circular object references and implement equality checks that detect cycles. However, this approach fails in languages without mutation, where reference cycles are impossible to construct. We want a type model with straightforward value-equality semantics that could be directly represented in pure/immutable languages.

**Solution: the `Self` type reference.** The model introduces a `Self` variant that means "the enclosing type being defined." This is analogous to the μ (mu) binder in type theory (recursive types via fixpoints), but simpler — only one level of self-reference is needed because mutual recursion can be reduced to direct recursion.

The structural representation of `Tree Int` becomes:

```
ChoiceType({
    "Leaf"   → [],
    "Branch" → [Self, Int, Self]
})
```

This is a finite tree. `Self` is a leaf node — no cycles, no mutation, no names.

**Mutual recursion** is handled by inlining one type into the other, the same technique used for mutually recursive functions. For example:

```elm
type Forest a = Forest (List (Tree a))
type Tree a   = Node a (Forest a)
```

Inlining `Forest` into `Tree` yields `Tree a = Node a (List (Tree a))`, which is directly recursive and representable with a single `Self` reference. This works for any finite set of mutually recursive types.

**Nested recursive types** (a recursive type containing another recursive type as a field) work naturally because built-in types like `List` are primitives in the model — their own recursion is handled by `ListType` being a dedicated variant. The `Self` always refers to the user-defined type being constructed. User-defined recursive types that contain other user-defined recursive types are handled by inlining one into the other, reducing to a single `Self` reference.

**Equality with `Self`** works naturally: two structural types are equal if their trees are equal, where `Self` at corresponding positions matches `Self`. This is standard structural tree comparison with no cycle detection needed.

**Substitution preserves `Self`:** When substituting type variables in a recursive type (e.g., replacing `a` with `Int` in `List a = Cons a Self | Nil`), the `Self` node is left unchanged — it continues to refer to the enclosing type after substitution.

## Infrastructure for Testing and Verification

### Elm Syntax Interpreter for Verification of Lowering Transformations

Some optimizations in the Elm compiler are implemented as lowering transformations. That means these stages produce new Elm syntax.

Work on lowering stages in the Elm compiler turned out not to be trivial; we repeatedly observed defects introduced by these transformations. While such defects can also be detected by reviewing the generated Elm syntax, these bugs often only surfaced during execution after further compilation to Pine. To better support dynamic verification, we introduced an interpreter that runs on the Elm syntax model.

The Elm syntax interpreter offers:

+ Computing the values resulting from running a program, consistent with the semantics of the execution path for productive use.
+ Reporting applications of named functions or constructors to support inspection of runtime traces.
+ Deterministically bounding evaluation with configurable instruction-count and continuation-depth quotas, returning structured exhaustion details and named Elm call stacks.

`ElmSyntaxInterpreter.EvaluationConfig.Default` permits up to 1,000,000,000 trampoline
instructions and 100,000 live continuations. Callers can provide tighter limits or use
`EvaluationConfig.Unbounded` for trusted workloads that are bounded externally. Quota exhaustion
returns `ElmInterpretationError` with structured quota kind, limit, and observed-count details;
it does not claim that the evaluated program is non-terminating.

When a saturated named or closure call is in tail position, the interpreter replaces the
caller's `Kont.CallFrame` instead of retaining it below the callee. This keeps direct, mutual, and
local-closure tail recursion at bounded continuation depth while preserving non-tail callers in
runtime-error stacks.

#### Using the Interpreter to Diagnose Optimizer Defects

The Elm syntax interpreter is particularly useful for diagnosing defects introduced by the optimization pipeline. When the PineVM exhausts a quota, its structured stack contains Pine expressions and inputs but no source-level names. In contrast, the syntax interpreter raises `ElmInterpretationError` with a named Elm call stack including rendered argument values.

For example, when a specialization bug corrupted `loopUntilHelp__specialized__2` by passing a function closure where a `PState` record was expected, the PineVM could only stop at its configured budget and expose Pine-level frames for further analysis. The syntax interpreter pinpointed the defect as `Cannot bind named pattern 'PState' to value of type ElmValue+ElmFunction` with a call stack showing the exact function (`Elm.Parser.Tokens.loopUntilHelp__specialized__2`) and the offending arguments (`True (Parser <fn>) <fn> "hello world" <fn> <fn>`).

The per-sub-stage snapshots in `CompilationPipelineStageResults.OptimizationIterations` enable bisection: interpret each sub-stage (`AfterSpecialization`, `AfterHigherOrderInlining`) to identify which transform introduced the defect inside the convergence loop. The trailing size-based inlining pass is a single round outside the loop and is captured separately as `CompilationPipelineStageResults.SizeBasedInlined`. This technique was used to fix the bug documented in `explore/internal-analysis/2026-04-25-max-optimization-rounds-2-string-literal-infinite-recursion.md`; see also `OptimizationRoundTwoInfiniteRecursionRegressionTests` in the test suite for a worked example.

#### Using the Interpreter to Investigate Runtime Overheads

Beyond verifying the *correctness* of lowering transformations, the Elm syntax interpreter is a useful tool for investigating *runtime cost* introduced (or left in place) by the optimization pipeline. The intermediate VM is the sole authority on production cost — its `InstructionCount`, `InvocationCount`, and `BuildListCount` evaluation work counters drive the productive metrics — but those numbers describe the post-lowering bytecode and tell us little about *which Elm-source-level constructs* contributed how much.

The Elm syntax interpreter complements this by reporting metrics keyed at Elm-source granularity:

+ `ElmSyntaxInterpreterEvalWorkCounters` exposes counts of trampoline iterations, direct (named) function applications, function-value (closure) applications, and Pine builtin invocations.
+ `IInvocationLogger` (and its `RecordingInvocationLogger` implementation) lets callers append a per-application entry — qualified function name and rendered arguments — to a log they can later search or render. The newer `ParseAndInterpretWithCounters` overload accepts a delegate for the same purpose; the existing `InvocationCounter` constructs from this delegate to forward control flow.

`CompareInterpreterWithIntermediateVM` compiles a source corpus once, then compares
the emitted VM function with an independent interpretation of its canonical source.
The syntax interpreter does not consume optimized compiler expressions and does not
rerun an alternate lowering pipeline. Its counters and application log describe the
source-level reference computation, not the lowered call graph. Structural tests
inspect `CompilationPipelineStageResults.CompilerProgram` and `FunctionsForEmission`
to verify the actual lowered program.

## Compiler-Owned Optimization Model

The standard pipeline converts canonical source declarations to the immutable
model in `CompilerModel`. Functions are indexed by `FunctionId`, not generated
Elm names:

- `Source` identifies a qualified source declaration, independently of its body.
- `Lifted` identifies a local function site within an owning function.
- `Specialized` identifies an original function and normalized assumptions on its
  original parameter slots. Known callable code and complete structural record
  constraints are represented explicitly; creating these identities does not
  itself perform specialization.

Specialization construction combines compatible nested requests, removes repeated
assumptions, and rejects conflicting assumptions. Caller identities and discovery
order are not part of specialization identity. Fixing callable code does not fix
its captured runtime values.

Lexical references use owner-local `BindingId` slots. Record-pattern receivers use
the disjoint `BindingId.Temporary` variant, allocated without strings or name
scanning, including in the source-facing type-lowering prelude. They cannot collide with
source spellings, generated function identities, or bindings in another function.
Lambdas and local functions receive site identities during conversion, before
lambda lifting. Binding spellings are retained separately for diagnostics.
There is no generated-name parser, canonical string identity, global numbering,
or cross-declaration representative selection in this pipeline.

`CompilerModel.LambdaLifting` operates directly on these expressions. It passes
captures explicitly, using a tuple for multiple captures, and computes transitive
capture requirements for mutually recursive local functions. Structural reference
substitution does not rely on string renaming. Source type/constructor metadata
remains separate from function bodies; no module shells are needed for lifting,
SCC planning, or emission.

`CompilerModel.FromCanonicalSyntax` selects numeric/append implementations,
establishes record projections, and resolves lexical references directly while
consulting the existing AST-facing inference routines. It never manufactures an
unresolved IR. Source spellings exist only in the source-scoped conversion context
and the separate diagnostic name table. The final conversion to emission IR copies
resolved references and patterns without resolving or naming them again.

`CompilerModel.Pattern` is the phase-neutral resolved pattern model shared by
optimization and emission. Variable and alias patterns require a `BindingId` in
their constructors; they have no `Name` property or nullable identity annotation.
Record patterns are lowered at conversion and cannot occur in this model.
Record updates have one receiver expression, not a string name plus an optional
binding. Local functions are lambda values in ordinary lexical bindings, rather
than bindings with independently supplied nullable function metadata.

`CompilerModel.Compilation` schedules SCCs with structural identities.
`CompileScc` accepts only member implementations, directly referenced external
callable artifacts, referenced constructor metadata, and emission options. It
returns only that SCC's callable artifacts. Its request has structural equality;
parse/reduction/encoding caches are local implementation details, not semantic
inputs. Recursion is derived from the member bodies rather than supplied as a
second, potentially inconsistent flag. `IdentityComparer` defines deterministic structural layout order without
rendering identities as strings.

The SCC input and its transitive semantic values memoize structural hashes:
functions, expressions, patterns, bindings/branches/fields, structured identities,
specialization constraints and structural types, and compiled callable artifacts.
Immutable `ValueList` sequences and Pine values already retain their hashes.
SCC hashing explicitly includes both member identities and implementations, not
the potentially shallow default hash of a `KeyValuePair`. Map hashing includes
keys and values, independently of enumeration/insertion
order; equality still checks the complete inputs and requires matching map-key
comparers, so hash collisions never establish equality.

Hash memoization is not semantic data: hash history is excluded from equality
and JSON. Record copy constructors reset lazy hash state so a `with` update
cannot retain a hash for old fields. Publication uses the same atomic encoding
as concrete-syntax hashes; concurrent first readers may compute the same pure
hash, while subsequent reads return the stored value without traversing children
or maps. Fieldless variants use their constant type hash.
The invocation's `DeclarationCache.Semantic.Emission` memoizes `CompileScc`,
including source-independent failures. Reusing the cache bundle explicitly
extends its lifetime across compilations; source diagnostic presentation is
always reconstructed from the current invocation.

`ElmCompiler.LowerToCompilerModel` returns `CompilationPipelineStageResults`.
`CompilerProgram` is the actual lowering result; `FunctionsForEmission` projects
those same implementations to emission IR without repeating lowering or resolution.
`CanonicalDeclarations` and the original canonical files remain available for source
analysis and diagnostics. There are no lazy compatibility snapshots, legacy lifter,
or module-reconstruction helpers. Final environment packaging groups selected
source roots in ordinal namespace/declaration order.

`ProgramValidation` checks for residual lambdas/local functions, free lexical
references, repeated definitions of a lexical identity, and missing function
declarations using structural identities. Source metadata cannot contain a
competing executable function implementation.
`DisplayNames.Create` assigns unique output-scoped ASCII names without parsing or
altering identity. `Rendering.Render` uses this separate table for readable compiler
output. Textual backends can choose their own naming policy; output names and
diagnostic spellings are never compilation inputs or cache identities.

`CompilerModelJson` preserves all semantic constructor fields, including binding
and function identities. Immutable sequences have explicit JSON support. Program
maps are encoded as entry sequences so structural keys are not converted to
generated string names. Derived encodings of labels are excluded: a field has one
authoritative name, and its Pine encoding is computed from that name.
Abstract source-declaration metadata is stored as base64 binary syntax, not as
a second JSON representation of the AST. Decoding validates the complete binary
entry and preserves cached Pine payloads. General JSON value converters live in
`Pine.Core.Json`; syntax persistence and preparation cache keys use
`ElmSyntaxAbstractBinary` and `ElmSyntaxInterpreterPreparedBinary`.

## Elm Compiler Intermediate Representation

Pine emission consumes the resolved model in `IntermediateRepresentation`, not
source syntax. Its only identifier variant is `Expression.Identifier(Reference)`;
there is no alternative string-bound identifier or unresolved binding identity.
Literal values have one normalized Pine encoding. Float literals retain their exact
arbitrary-precision numerator and denominator; lowering never rounds them through
`double`. `FunctionStruct` contains only
parameters and a body: function identities belong to program maps, not duplicate
implementation-name fields. Let bindings contain a resolved pattern and value;
unlifted functions and lambdas are absent from emission IR.

`CompilerModel.ToIntermediateRepresentation` is a pure projection of the actual
optimized program. The convenience `LowerToIntermediateRepresentation.Lower`
performs source resolution and lifting before returning that projection; it never
returns source-shaped or partially resolved IR. Source-level opportunity analysis
uses `FromCanonicalSyntax.Lower` and its explicit source type evidence.
Imports, source paths, and root/export selection remain outside the IR program.
Expression compilation, pattern compilation, and dependency analysis operate on IR nodes.
Type inference operates exclusively on `ElmSyntaxAbstract`; it has no IR entry points
or IR-to-AST adapters. Expression and pattern emission have no semantic type contexts.
Only calling-convention and encoding metadata, such as constructor arities and record
constructor field order, remains in the backend. The AST data model is unchanged; source
locations can be mapped by structured AST paths, without source-origin or AST-to-IR
correspondence tables.

`BuiltinOperatorLowering` shares its integer arithmetic and list/string append rules with
the conversion boundary. These implementation choices also run when syntax optimization
is disabled. Unresolved numeric and append operations retain their generic implementations;
Pine emission does not specialize them from parameter or local binding types.

`ProjectItem` reads a non-negative, zero-based physical list index and emits
`head (skip index value)`. Its operand is not restricted to Elm tuples: a record
using the existing tagged and labeled encoding has different physical indices
from a plain tuple. Closed record field reads become `ProjectItem` nodes using
the ordinally sorted record layout. Record-pattern reads in parameters, let
bindings, and case branches become explicit projections or generic reads; direct
applications of `.field` are lowered in the same way. Open-record function bodies
are not closed merely because their callers supply closed records. Escaped
accessor functions remain generic until function specialization handles them.
Named aliases are resolved by their qualified identity, including aliases imported
from modules with multiple aliases and runtime functions. References inside an alias
definition resolve in the defining module, not the module using the alias. Canonical
`List.List` annotations retain their element types through generic lookups and pattern
bindings. Expanding an alias with an open row does not establish a closed layout.

Closed record updates become physical tuple construction: the original tag, labels,
and unchanged values are read with `ProjectItem`, and updated values replace their
sorted slots. Every residual `RecordUpdateExpression` uses the generic runtime helper.
Record patterns are eliminated recursively during conversion; the backend rejects an
unlowered record pattern instead of silently introducing generic reads. Other patterns
retain their type-independent matching and deconstruction behavior.

Every residual `RecordAccess` node emits generic lookup; the emitter no longer
independently chooses a static implementation. `FindGenericRecordAccessOpportunities`
inventories these nodes and escaped accessors in the lowered IR, including reads
inside generated bindings. The source-oriented finder reports both record accesses
and updates from the lowered expressions, after aliases have been expanded. It
retains the AST for its other categories.
Tuple-pattern lowering and record representation changes remain separate work.

The Pine VM's inliners retain a call boundary when substituting its environment would
duplicate argument evaluations. This preserves sharing when several static projections
select fields from a computed record, instead of repeating the record-producing work.

## Future Exploration

### Future Exploration - Monomorphizing Extensible Records

The following is an idea to further optimize programs with row polymorphism for throughput:

```
The Elm language supports records that can be extended with additional fields, often called “extensible records” or “row polymorphism”.
Instead of only using fixed shapes like `{ name : String, age : Int }`, Elm also allows types such as `{ r | name : String }`, which means “any record that has at least a name : String field, plus possibly more fields collected in r.” This feature lets a function say, in its type, “I need these fields, but I do not care what else is in the record.”

The compiler monomorphizes functions that accept extensible records. This monomorphization has the following implications:

+ When emitting a record access or record update, the concrete record fields are known from prior type inference, allowing the compiler to use an index to access the field value.
+ The compiler does not support entry points accepting extensible records. If the application author selects such a function as a compilation entry point, the compiler returns an error message.

```

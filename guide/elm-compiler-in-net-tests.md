# Elm Compiler in .NET Tests

Libraries contributing Elm source code can encode different approaches to list
deconstruction and other equivalent computations, depending on the platforms
and compilers for which the library author optimized. We aim to recognize
these forms and prove their semantic equivalence.

## Elm Emission Symmetry Tests

General rules for symmetry:

+ For the same compilation roots and compiler settings, moving declarations
  between source modules must not change the emitted Pine program for a root.
+ Renaming modules, declarations, and local variables must not change
  transformation eligibility, emitted code, or which bounded instances are
  selected. Decisions are based on normalized structure, not source order or
  names.
+ Record field labels are not alpha-renamed identifiers: they are part of the
  record's structural type. When a closed record is represented as positional
  arguments or results, order its fields by ordinal lexicographic order of
  the field labels, independent of the order in which fields are written or
  accessed.

Namespace `Pine.Core.Tests.Elm.ElmCompilerInDotnet.Symmetry`

Assert that the Elm compiler emits the same code for different but equivalent
Elm source programs, to verify optimizing transformations in the Elm compiler.

More precisely:

+ Compare the Pine program produced for the corresponding compilation root
  declaration in each source program.
+ These are static emission tests. Do not dynamically test or execute the
  compiled programs.
+ When a scenario is intended to test a transformation rather than merely
  equivalence, assert the relevant emitted shape as well. In particular, a
  private-calling-convention test must prove that a separate private instance
  was emitted; equality caused only by inlining is not sufficient.
+ Where practical, generate alpha-renamed, reordered, and module-redistributed
  variants from each fixture in the test harness. Keep explicit hand-written
  variants for changes to semantic structure, such as tuple shape or record
  field set.

### `List.member`

The integer symmetry cases use an `Int` signature on `test`. An unannotated
integer literal can also have type `Float` in Elm; membership must retain Elm
equality when structural equality has not been proved.

#### List Member for Literal

```Elm
test : Int -> Bool
test alfa =
    listMember alfa [ 13, 17, 19, 21, 23 ]


listMember : a -> List a -> Bool
listMember x xs =
    case xs of
        [] ->
            False

        y :: ys ->
            if x == y then
                True

            else
                listMember x ys
```

```Elm
test : Int -> Bool
test alfa =
    listMember alfa [ 13, 17, 19, 21, 23 ]


listMember : a -> List a -> Bool
listMember x xs =
    case xs of
        y :: ys ->
            if x == y then
                True

            else
                listMember x ys

        [] ->
            False
```

```Elm
test : Int -> Bool
test alfa =
    case alfa of
        13 -> True
        17 -> True
        19 -> True
        21 -> True
        23 -> True
        _ -> False
```

#### List Member for Closed

```Elm
test : Int -> Bool
test alfa =
    listMember alfa (List.range 8 11 |> List.map ((*) 2 >> (+) 1))


listMember : a -> List a -> Bool
listMember x xs =
    case xs of
        [] ->
            False

        y :: ys ->
            if x == y then
                True

            else
                listMember x ys

```

```Elm
test : Int -> Bool
test alfa =
    listMember alfa (List.range 8 11 |> List.map ((*) 2 >> (+) 1))


listMember : a -> List a -> Bool
listMember item list =
    listMemberHelp 0 item list

listMemberHelp : Int -> a -> List a -> Bool
listMemberHelp index item list =
    if Pine_builtin.int_is_sorted_asc [ index + 1, Pine_builtin.length list ] then
        if Pine_builtin.head (Pine_builtin.skip [ index, list ]) == item then
            True
        else
            listMemberHelp (index + 1) item list
    else
        False
```

```Elm
test : Int -> Bool
test alfa =
    listMemberHelp 0 alfa (List.range 8 11 |> List.map ((*) 2 >> (+) 1))


listMemberHelp : Int -> a -> List a -> Bool
listMemberHelp index item list =
    if index < List.length list then
        if Pine_builtin.head (Pine_builtin.skip [ index, list ]) == item then
            True
        else
            listMemberHelp (index + 1) item list
    else
        False
```

```Elm
test : Int -> Bool
test alfa =
    case alfa of
        17 -> True
        19 -> True
        21 -> True
        23 -> True
        _ -> False
```

### Private Calling Convention

The **canonical form** of a declaration is its general-purpose Elm calling convention:
it accepts and returns the source-level Elm values and remains available wherever the declaration is a compilation root.
A **private instance** is a compiler-generated form used only for internal calls;
it may pass arguments or return results without packaging them into source-level tuples or records.
"Private" describes this compiler-internal use, not whether the declaration is exposed by its Elm module.

Private calling conventions are one dimension of function specialization.
Each root must retain any canonical form it needs, and adding a declaration to the compilation roots must not evict private instances needed by other roots.
The number of private instances is bounded per source declaration; the canonical form does not consume that budget.

#### Private Calling Convention - Parameter Nested Tuple

```Elm
test a b c =
    decl_0 (a + 7, (b + 11, c))


decl_0 (a, (b, c)) =
    if a * 13 < b * 17 then
        c * 19 - a
    else
        c * 21 - b
```

```Elm
test a b c =
    decl_0 (a + 7, b + 11, c)


decl_0 (a, b, c) =
    if a * 13 < b * 17 then
        c * 19 - a
    else
        c * 21 - b

```

#### Private Calling Convention - Parameter Record Single Use Closed

+ Private declaration is only used once, with the application closing the record type.
+ Ordering is determined by field name.

```Elm
test a b c =
    decl_0 { zeta = a + 7, alpha = c, mid = b + 11 }


decl_0 r =
    if r.zeta * 13 < r.mid * 17 then
        r.alpha * 19 - r.zeta
    else
        r.alpha * 21 - r.mid
```

```Elm
test a b c =
    decl_0 (c, b + 11, a + 7)


decl_0 (alpha, mid, zeta) =
    if zeta * 13 < mid * 17 then
        alpha * 19 - zeta
    else
        alpha * 21 - mid
```

The record fields are intentionally written out of order and do not match the local parameter names.
Its canonical positional order is `alpha`, `mid`, `zeta`; compare it with the tuple program in that order.

#### Private Calling Convention - Parameter Choice Single Tag Three Args

```Elm
type Alfa = Alfa Int Int Int

test a b c =
    decl_0 (Alfa (a + 7) (b + 11) c)


decl_0 p0 =
    case p0 of
        Alfa a b c ->
            if a * 13 < b * 17 then
                c * 19 - a
            else
                c * 21 - b
```

```Elm
test a b c =
    decl_0 (a + 7, b + 11, c)


decl_0 (a, b, c) =
    if a * 13 < b * 17 then
        c * 19 - a
    else
        c * 21 - b

```

#### Private Calling Convention - Parameter Choice Single Tag Three Args With Nested Record

```Elm
type Alfa = Alfa Int { ra: Int, rb:  Int }

test a b c =
    decl_0 (Alfa (a + 7) { ra = b + 11, rb = c })


decl_0 p0 =
    case p0 of
        Alfa a r ->
            if a * 13 < r.ra * 17 then
                r.rb * 19 - a
            else
                r.rb * 21 - r.ra
```

```Elm
test a b c =
    decl_0 (a + 7, b + 11, c)


decl_0 (a, b, c) =
    if a * 13 < b * 17 then
        c * 19 - a
    else
        c * 21 - b

```

#### Private Calling Convention - Return Nested Tuple

```Elm
test : Int -> Int -> Int
test a b =
    let
        ( x, ( y, z ) ) =
            produce a b
    in
    x * 19 + y * 23 - z * 29


produce a b =
    if a < b then
        ( a + 7, ( b - 11, a - b ) )
    else
        ( b + 13, ( a - 17, a + b ) )
```

```Elm
test : Int -> Int -> Int
test a b =
    let
        ( x, y, z ) =
            produce a b
    in
    x * 19 + y * 23 - z * 29


produce a b =
    if a < b then
        ( a + 7, b - 11, a - b )
    else
        ( b + 13, a - 17, a + b )
```

#### Private Calling Convention - Return Closed Record or Single-Tag Choice

```Elm
test : Int -> Int -> Int
test a b =
    let
        result =
            produce a b
    in
    result.zeta * 19 + result.alpha * 23 - result.mid * 29


produce a b =
    { zeta = a + 7, alpha = b - 3, mid = a + b * 5 }
```

```Elm
type Output
    = Parts Int Int Int


test : Int -> Int -> Int
test a b =
    case produce a b of
        Parts x y z ->
            z * 19 + x * 23 - y * 29


produce a b =
    Parts (b - 3) (a + b * 5) (a + 7)
```

```Elm
test : Int -> Int -> Int
test a b =
    let
        ( x, y, z ) =
            produce a b
    in
    z * 19 + x * 23 - y * 29


produce a b =
    ( b - 3, a + b * 5, a + 7 )
```

#### Private Calling Convention - Tail Recursion with Argument and Result

```Elm
test : Int -> Int -> Int -> Int -> Int
test count a b c =
    let
        ( x, ( y, z ) ) =
            step count { zeta = a, alpha = b, mid = c }
    in
    x * 19 + y * 23 - z * 29


step remaining state =
    if remaining <= 0 then
        ( state.zeta, ( state.alpha, state.mid ) )
    else
        step (remaining - 1)
            { zeta = state.mid + 1
            , alpha = state.zeta - 2
            , mid = state.alpha + 3
            }
```

```Elm
test : Int -> Int -> Int -> Int -> Int
test count a b c =
    let
        ( x, y, z ) =
            step count ( b, c, a )
    in
    x * 19 + y * 23 - z * 29


step remaining ( alpha, mid, zeta ) =
    if remaining <= 0 then
        ( zeta, alpha, mid )
    else
        step (remaining - 1) ( zeta - 2, alpha + 3, mid + 1 )
```

#### Private Calling Convention - Non-Tail Recursion with Result

```Elm
test : List Int -> Int
test values =
    let
        ( x, ( y, z ) ) =
            summarize values
    in
    x * 19 + y * 23 - z * 29


summarize values =
    case values of
        [] ->
            ( 2, ( 3, 5 ) )

        value :: rest ->
            let
                ( x, ( y, z ) ) =
                    summarize rest
            in
            ( x + value, ( y - value, z + value * value ) )
```

```Elm
test : List Int -> Int
test values =
    let
        ( x, y, z ) =
            summarize values
    in
    x * 19 + y * 23 - z * 29


summarize values =
    case values of
        [] ->
            ( 2, 3, 5 )

        value :: rest ->
            let
                ( x, y, z ) =
                    summarize rest
            in
            ( x + value, y - value, z + value * value )
```

#### Private Calling Convention - Mutual Recursion with Result

```Elm
test : Int -> Int -> Int -> Int
test count a b =
    let
        result =
            descend count a b
    in
    result.zeta * 19 + result.alpha * 23 - result.mid * 29


descend remaining x y =
    if remaining <= 0 then
        { zeta = x + 1, alpha = y, mid = x - y }
    else
        ascend (remaining - 1) (y + 2) x


ascend remaining x y =
    if remaining <= 0 then
        { mid = x + y, zeta = x, alpha = y - 3 }
    else
        descend (remaining - 1) y (x - 5)
```

```Elm
test : Int -> Int -> Int -> Int
test count a b =
    let
        ( x, y, z ) =
            descend count a b
    in
    z * 19 + x * 23 - y * 29


descend remaining x y =
    if remaining <= 0 then
        ( y, x - y, x + 1 )
    else
        ascend (remaining - 1) (y + 2) x


ascend remaining x y =
    if remaining <= 0 then
        ( y - 3, x + y, x )
    else
        descend (remaining - 1) y (x - 5)
```

### Inlining

#### Inlining Higher-Order Function Lambda Invoked Once

```Elm
type MyResult good bad = Good good | Bad bad

test otherResult =
    andThen
        (\value -> if value < 11 || value > 13 then Good (value + 7) else Bad "test")
        otherResult

andThen callback result =
    case result of
        Good value ->
            callback value

        Bad msg ->
            Bad msg
```

```Elm
type MyResult good bad = Good good | Bad bad

test otherResult =
    case otherResult of
        Good value ->
            if value < 11 || value > 13 then Good (value + 7) else Bad "test"

        Bad msg ->
            Bad msg

```

#### Inlining Fuse Pipeline of Two

```Elm
type MyResult good bad = Good good | Bad bad

test otherResult mapGood mapBad =
    otherResult
        |> map mapGood
        |> mapError mapBad

map func ra =
    case ra of
        Good a ->
            Good (func a)

        Bad e ->
            Bad e

mapError f result =
    case result of
        Good v ->
            Good v

        Bad e ->
            Bad (f e)
```

```Elm
type MyResult good bad = Good good | Bad bad

test otherResult mapGood mapBad =
    case otherResult of
        Good value ->
            Good (mapGood value)

        Bad msg ->
            Bad (mapBad msg)

```

#### Inlining a three-stage Maybe pipeline into case expressions

The [eager dependency check in ElmMake.visit](https://github.com/pine-vm/pine/blob/692338102175bc6a2029e10db1aaf80791953b48/implement/elm-in-elm/elm-make-ecmascript/src/ElmMake.elm#L531-L549)
chains `Maybe.andThen`, `Maybe.map` and `Maybe.withDefault False`.
Here `maybeModule` stands for the result of `Dict.get`, and `lookup` stands
for `Canonicalize.definition`. The first callback captures `name`.

Both roots must emit the same Pine program. Evaluate the module lookup once.
Only look up the definition when the module is present. Both missing cases
return `False`. When the definition is present, branch directly on it,
preserving all four constructor cases. The fused form must not construct
a temporary `Just Bool` or call any of the three Maybe helpers.

```Elm
type Definition
    = Function (List String) String
    | Constructor Int
    | EffectLeaf
    | PortBinding String


test lookup name maybeModule =
    maybeModule
        |> Maybe.andThen (\module_ -> lookup module_ name)
        |> Maybe.map
            (\definition ->
                case definition of
                    Function arguments _ ->
                        List.isEmpty arguments

                    Constructor arity ->
                        arity == 0

                    EffectLeaf ->
                        False

                    PortBinding _ ->
                        True
            )
        |> Maybe.withDefault False
```

```Elm
type Definition
    = Function (List String) String
    | Constructor Int
    | EffectLeaf
    | PortBinding String


test lookup name maybeModule =
    case maybeModule of
        Just module_ ->
            case lookup module_ name of
                Just definition ->
                    case definition of
                        Function arguments _ ->
                            List.isEmpty arguments

                        Constructor arity ->
                            arity == 0

                        EffectLeaf ->
                            False

                        PortBinding _ ->
                            True

                Nothing ->
                    False

        Nothing ->
            False
```

### Compilation Parameters

Some of these transformations are gated by Elm compiler parameters.

When structural equality is proven, the frontend lowers a membership loop
to `EqualAnyBody.Instance.CallWith(item, items)`. A Boolean case with a
common selector, literal equality tests returning true and a false default
can emit the same call. The compiler can replace a small closed expression
for the items with its value. The VM can then select constant membership or
a fused switch. The frontend bounds the work and size of substitution.

+ In the case of membership checks, a bound on the number of list items.
+ In the case of evaluation of closed expressions, a bound for work attempting evaluation.
+ Since substitution of closed expressions with their result at compile time can result in pathological growth of emitted code, the Elm compiler uses a combination of hardcoded and configurable bounds to gate substitution.

`SyntaxOptimizationEnabled.ListMembership` exposes these bounds as
`MaxExpandedListLength`, `MaxClosedEvaluationWork`, and `MaxSubstitutedValueSize`.
The default limit of 64 items fits all 62 ASCII letters and digits used by
`Char.isAlphaNum`. The compiler emits the same call for
`List.member c [ 'a', 'b' ]` and a `case c of` with matching arms for
`'a'` and `'b'` returning `True` and a wildcard returning `False`.

The kernel implements `Char.range low high` by mapping `Char.fromCode` over the
inclusive integer range between the two character codes. A descending range is
empty. For example, the compiler can evaluate the keys in this predicate once
during compilation.

```elm
isAlpha : Char -> Bool
isAlpha char =
    List.member char (Char.range 'A' 'Z' ++ Char.range 'a' 'z')
```

The compiler recognizes the same membership call as for a literal list.
When the probe type alone cannot establish structural equality, the compiler
can prove it from the element types of all concatenated lists. The work and
size limits still apply.

The call uses ordinary Pine `Eval`. Its callee is the literal
`EqualAnyBody.Instance.Encoded`. The environment contains that same value at
index 0, the character at index 1 and the literal list at index 2. For a
predicate that tests its argument and returns the result directly, the VM
executes `Equal_Any_Const` followed by `Return`.

The original expression for an over-budget list remains in the call.
Set `ListMembership` to `null` to disable the frontend lowering.
The static tests inspect the emitted calls with `RecognizedCall.TryRecognize`
before the VM specializes their operands.

## Elm to Sequential IR Tests

Namespace `Pine.Core.Tests.Elm.ElmCompilerInDotnet.SequentialIR`

These tests use dynamic testing executing programs in the form of sequential IR in PineVM.

These tests assert properties on traces of sequential instructions for fixed program inputs.

Asserts can be simple bounds on the general work counters, or regarding occurrence of specific instruction kinds.

The scope of these tests is a larger chain of compilation:

+ They do not verify the transformation of interest happens in Elm compiler. Its possible all necessary proofs and transformation happen in the backend that only sees Pine expressions as input, and the assertions can remain the same when proofs and transformations move between frontend and backend.
+ They do not verify absence of redundant transformation doing work twice in frontend and backend compilation.

### Membership Check Fixed

```Elm
test alfa =
    case alfa of
        (17, "alfa") -> True
        (19, "beta") -> True
        (21, "gamma") -> True
        (23, "delta") -> True
        _ -> False
```

Assert single `Equal_Any_Const` was used with the four items.

### Membership Check Variable


```Elm
type Maybe a = Just a | Nothing

type alias ItemType =
    (String, Maybe Int)

test : ItemType -> List ItemType -> Bool
test alfa beta =
    listMember alfa beta
```

Combined with each of the following `listMember` sources:


```Elm
listMember : a -> List a -> Bool
listMember x xs =
    case xs of
        [] ->
            False

        y :: ys ->
            if x == y then
                True

            else
                listMember x ys
```

```Elm
listMember : a -> List a -> Bool
listMember x xs =
    case xs of
        y :: ys ->
            if x == y then
                True

            else
                listMember x ys

        [] ->
            False
```

```Elm
listMember : a -> List a -> Bool
listMember item list =
    listMemberHelp 0 item list

listMemberHelp : Int -> a -> List a -> Bool
listMemberHelp index item list =
    if Pine_builtin.int_is_sorted_asc [ index + 1, Pine_builtin.length list ] then
        if Pine_builtin.head (Pine_builtin.skip [ index, list ]) == item then
            True
        else
            listMemberHelp (index + 1) item list
    else
        False
```

Type inference proves that no `Dict` or `Set` is contained in the types, therefore Elm equality can be substituted with Pine equality.

Assert single `Equal_Any_Binary` was used with the four items.

### Scan Constant List Windows

The scan and find cases below specify target lowering to [existing VM instructions](./pine-intermediate-vm-implementation-guide.md#instruction-semantics).
For each invocation, assert the expected Elm result as well as the executed instruction and its operands.

```Elm
testWhile : List Int -> Int -> Int
testWhile source start =
    scanWhile source (max 0 start)


testUntil : List Int -> Int -> Int
testUntil source start =
    scanUntil source (max 0 start)


scanWhile source offset =
    if offset < List.length source && matchesAt source offset then
        scanWhile source (offset + 3)
    else
        offset


scanUntil source offset =
    if offset < List.length source && not (matchesAt source offset) then
        scanUntil source (offset + 3)
    else
        offset


matchesAt source offset =
    case List.drop offset source of
        1 :: _ ->
            True

        2 :: 3 :: _ ->
            True

        _ ->
            False
```

| `source` | `start` | `testWhile` result | While advances | `testUntil` result | Until advances |
| --- | ---: | ---: | ---: | ---: | ---: |
| `[ 0, 1, 0, 0, 2, 3, 0, 0 ]` | `1` | `7` | 2 | `1` | 0 |
| `[ 0, 0, 0, 0, 0, 3, 0, 0 ]` | `1` | `1` | 0 | `10` | 3 |
| `[ 0, 1, 0, 0, 2, 3, 0, 0 ]` | `0` | `0` | 0 | `9` | 3 |
| `[ 0, 0, 0, 2, 3 ]` | `0` | `0` | 0 | `3` | 1 |
| `[ 0, 2 ]` | `1` | `1` | 0 | `4` | 1 |
| `[ 1 ]` | `-2` | `3` | 1 | `0` | 0 |
| `[]` | `4` | `4` | 0 | `4` | 0 |

Assert one `Scan_Slice_While_Const` for `testWhile` and one `Scan_Slice_Until_Const` for `testUntil`, with the source and starting offset supplied at runtime, literal keys `[ [ 1 ], [ 2, 3 ] ]`, and step `3` in list items.
The step is independent of both key widths.
The suffix `[ 2 ]` does not match `[ 2, 3 ]`, and a scan that steps past the end returns that offset, not the list length.
The loop iteration count is the number of advances, not the number of executed scan instructions.

For each scan, compare a progressing run with a zero-advance run of the same compiled entry point, with the same starting offset and evaluation-result caching disabled.
Assert that `InstructionCount` increases by exactly one per advance over the baseline, while `PhysicalDispatchCount` is unchanged.
Using the first two rows, the progressing run adds `2` logical instructions for `testWhile` and `3` for `testUntil`, with no extra physical dispatches for either.

### Scan to a String Delimiter

```Elm
test : String -> Int -> Int
test source start =
    scanUntil source (max 0 start)


scanUntil source offset =
    if offset < String.length source then
        case String.left 1 (String.dropLeft offset source) of
            "\t" ->
                offset

            ":" ->
                offset

            _ ->
                scanUntil source (offset + 1)
    else
        offset
```

| `source` (Elm literal) | `start` | Result | Advances |
| --- | ---: | ---: | ---: |
| `"x\u{1F600}y\tz"` | `1` | `3` | 2 |
| `"x:\u{1F600}yz"` | `1` | `1` | 0 |
| `"x\u{1F600}y:z"` | `3` | `3` | 0 |
| `"\u{1F600}y"` | `0` | `2` | 2 |

Assert one `Scan_Slice_Until_Const` over the string's backing blob, with four-byte keys for tab and colon and a step of four bytes.
The Elm input and result offsets count code points; the scan takes and returns byte offsets.
This case must execute the instruction, not go through a precompiled parser leaf.
Compare the first two rows: the tab input adds `2` to `InstructionCount` and leaves `PhysicalDispatchCount` unchanged.

### Scans in the Elm Syntax Parser

Compile the real scanners from `ElmSyntax.Concrete.Parser.StringParsing` and run
them with native leaves and evaluation-result caching disabled.
`skipInlineWhitespace`, `skipToIdentifierEnd`, and the digit scanners stop at
the first character outside a fixed set. `skipOperatorChars` also has an
exclusive, runtime end offset.

`lineCommentEnd`, `isFloatLiteralAt`, and the literal and multiline-comment
scanners stop on a delimiter or on end of input. Some return a Boolean or a
tagged stop reason instead of just an offset. Retain the source priority at the
matching offset, including CRLF before CR and a complete triple quote before a
short suffix at EOF.

Assert one scan instruction with its keys and four-byte stride, the exact
result and advance count, and no executed backward jump in these scanners.
Run the emitted Pine through the direct interpreter as a portability check.
Negative starts must preserve the original result; they need not take the
fast path. Also check that an evaluation-closed VM region can lower a scan.

### Scan Inline Whitespace and Preserve Location

Compile the nested-case form used by `skipWhitespaceAt`, not a source rewrite
that calls `skipInlineWhitespace`. The outer two-character test has priority
over the inner one-character test.

```Elm
skipWhitespaceAt : String -> Int -> Int -> Int -> ( Int, Int, Int )
skipWhitespaceAt source offset row column =
    case String.left 2 (String.dropLeft offset source) of
        "\u{000D}\n" ->
            skipWhitespaceAt source (offset + 2) (row + 1) 1

        _ ->
            case String.left 1 (String.dropLeft offset source) of
                " " ->
                    skipWhitespaceAt source (offset + 1) row (column + 1)

                "\t" ->
                    skipWhitespaceAt source (offset + 1) row (column + 1)

                "\n" ->
                    skipWhitespaceAt source (offset + 1) (row + 1) 1

                "\u{000D}" ->
                    skipWhitespaceAt source (offset + 1) (row + 1) 1

                _ ->
                    ( offset, row, column )
```

Run the compiled function with native leaves and evaluation-result caching disabled.
Compare a short inline run of five spaces or tabs with a longer run of 65,
both starting at a nonzero offset and ending just before a supplementary-plane
character. Each should execute one `Scan_Slice_While_Const` with four-byte
space and tab keys and byte stride four. The longer run adds 60 logical
instructions and no physical dispatches. Check the full tuple using canonical
Elm integers; the longer run crosses a byte-width boundary when converting
the scan result from bytes to code points.

Also assert the full tuple for CRLF, lone CR, LF, mixed runs, trailing
whitespace at EOF, and offsets already beyond the input. Preserve negative
start behavior and compare the emitted Pine with direct interpretation.
An isolated space or tab need not use the scan; avoid scan setup on that path.
If a two-character stop begins with an inline key, the scan may not skip that
stop: keep the scalar path unless the transformation can prove priority.

On a non-whitespace character, assert that both slice tests execute but the
string payload is projected only once. A slot transfer may carry the value
across the branch; do not prescribe a slot number.

### Share a Scanned Location Across a Call Boundary

Shrink `skipTriviaAfterWhitespace` to one comment-marker check. A producer
uses `skipInlineWhitespace` and returns `(offset, 1, offset + 1)`; omit
newline tracking to isolate the sharing problem. Pass the source and tuple
to a function that tests `String.left 2 (String.dropLeft offset source)`.
Return `(offset, column)` on `"--"` and `(offset, row)` otherwise.
Also exercise a scalar consumer that returns `offset + column` or
`offset + row`, so that reuse does not depend on a multi-slot return.

For each consumer, run both branches with a multi-character whitespace
prefix and tail-loop optimization enabled. Assert the result, one executed
whitespace scan, and no invocation or additional frame. Extending a
four-space prefix to 64 spaces before the same marker adds 60 logical
instructions and does not change the number of physical dispatches.

### Find an Item by a Captured Key

```Elm
type alias Item =
    { key : Int, payload : String }


testFirst : Int -> List Item -> Maybe ( Item, Int )
testFirst key items =
    findFirst key 0 items


findFirst key index items =
    case items of
        item :: rest ->
            if item.key == key then
                Just ( item, index )
            else
                findFirst key (index + 1) rest

        [] ->
            Nothing


testLast : Int -> List Item -> Maybe ( Item, Int )
testLast key items =
    findLast key items (List.length items - 1)


findLast key items index =
    if index < 0 then
        Nothing
    else
        case List.drop index items of
            item :: _ ->
                if item.key == key then
                    Just ( item, index )
                else
                    findLast key items (index - 1)

            [] ->
                Nothing
```

Also test these forward variants with the same `Item` type.
Both keep the original list unchanged and use the index parameter to select the next candidate, rather than carrying the remaining tail.

```Elm
testFirstIndexed : Int -> List Item -> Maybe ( Item, Int )
testFirstIndexed key items =
    findFirstIndexed key 0 items


findFirstIndexed : Int -> Int -> List Item -> Maybe ( Item, Int )
findFirstIndexed key index items =
    case List.head (List.drop index items) of
        Just item ->
            if item.key == key then
                Just ( item, index )
            else
                findFirstIndexed key (index + 1) items

        Nothing ->
            Nothing


testFirstIndexedBuiltin : Int -> List Item -> Maybe ( Item, Int )
testFirstIndexedBuiltin key items =
    findFirstIndexedBuiltin key 0 items


findFirstIndexedBuiltin : Int -> Int -> List Item -> Maybe ( Item, Int )
findFirstIndexedBuiltin key index items =
    if Pine_builtin.int_is_sorted_asc [ index + 1, Pine_builtin.length items ] then
        let
            item =
                Pine_builtin.head (Pine_builtin.skip [ index, items ])
        in
        if item.key == key then
            Just ( item, index )
        else
            findFirstIndexedBuiltin key (index + 1) items
    else
        Nothing
```

Use `items = [ before, first, last, after ]`, where `before = { key = 4, payload = "before" }`, `first = { key = 7, payload = "first" }`, `last = { key = 7, payload = "last" }`, and `after = { key = 9, payload = "after" }`.

| `key` | Input list | Forward result | Items tested | `testLast` result | Items tested |
| ---: | --- | --- | ---: | --- | ---: |
| `7` | `items` | `Just ( first, 1 )` | 2 | `Just ( last, 2 )` | 2 |
| `4` | `items` | `Just ( before, 0 )` | 1 | `Just ( before, 0 )` | 4 |
| `5` | `items` | `Nothing` | 4 | `Nothing` | 4 |
| `7` | `[]` | `Nothing` | 0 | `Nothing` | 0 |

Assert one `List_Find` over the original list per invocation, forward for `testFirst`, `testFirstIndexed`, and `testFirstIndexedBuiltin`, and reverse for `testLast`.
Its Eval-free predicate compares the projected `Int` field to the key captured from a caller slot.
On a hit, the instruction jumps with the whole record and its original zero-based index; on a miss, it falls through without defining either output.
The loop iteration count includes every tested item, including the match.

As a correctness guard, call each indexed helper directly with key `7` and starting index `2` on `items`.
Both must return `Just ( last, 2 )`, not `Just ( first, 1 )`.
Do not require a particular instruction for this call: a forward `List_Find` over the whole input would incorrectly start at index `0`.

Also test a forward variant that drops the index argument and returns `Just item` on a hit. With key `7` it returns `Just first`; with key `5` it returns `Nothing`. Assert the same `List_Find` with the index output disabled.

### Access and Update a Field on an Open Record

In the [flat record layout](./elm-value-encoding.md#records), field names occupy slots `1, 3, 5, ...` after the record marker.
When the field name is known but its slot is not, `Scan_Slice_Until_Const` can find the name without visiting the value slots.
The following slot contains the value to read or replace.

```Elm
readM : { r | m : Int } -> Int
readM record =
    record.m


updateM : Int -> { r | m : Int } -> { r | m : Int }
updateM replacement record =
    { record | m = replacement }
```

Compile `readM` and `updateM` as open-record entry points once, then pass records of different shapes and the replacement `99` as runtime arguments.
Do not construct the records at an Elm call site where their layouts can be specialized.
Disable precompiled record leaves and evaluation-result caching so the tests observe the executed IR.

| Input record | `readM` result | `updateM 99` result | Name slot | Scan advances |
| --- | ---: | --- | ---: | ---: |
| `{ m = 11, n = "keep", z = [ 1, 2 ] }` | `11` | `{ m = 99, n = "keep", z = [ 1, 2 ] }` | 1 | 0 |
| `{ a = 'm', m = 22, z = [ 1, 2 ] }` | `22` | `{ a = 'm', m = 99, z = [ 1, 2 ] }` | 3 | 1 |
| `{ a = 'm', b = Just "keep", m = 33 }` | `33` | `{ a = 'm', b = Just "keep", m = 99 }` | 5 | 2 |

For each call, assert one `Scan_Slice_Until_Const` over the original record, starting at slot `1` with step `2` and a single one-item list key containing the encoded field name `m`.
The `Char` value `'m'` has the same Pine encoding as the field name; it must not be accepted as a match in a value slot.
Assert that `readM` returns the item at the scan result plus `1`, and that `updateM` executes one `List_Set_Index` on the original record at that same value slot.
Compare the entire updated record, including all other fields, and verify the original record is unchanged.

For each entry point separately, compare the middle and last cases with the first: `InstructionCount` increases by `1` and `2`, respectively, and `PhysicalDispatchCount` stays unchanged.
These are well-typed Elm calls, so the field exists. If a lowering also handles calls where the record layout or field presence is not proven, it must preserve the existing fallback behavior on a miss rather than treating the scan's end offset as a match.


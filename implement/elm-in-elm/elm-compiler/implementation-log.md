# Elm-in-Elm compiler implementation log

## Pine value boundary

The strict Pine interpreter previously represented blobs as lists of byte
integers. The shared `PineLanguage.Value` now uses `Bytes`. The host unwraps
the compiled data straight from the Elm constructor encoding and reuses the
underlying Pine blob rather than decoding Elm values or copying byte arrays.
The strict interpreter's Elm tests moved to this PineVM-only project so the
classic Elm-to-JavaScript test project no longer pulls in Bytes equality.

The old compiler's `ElmValueInterop` protocol was considered for the new
boundary but not reused: it decodes through `ElmValue` and its byte-list
payload would both allocate and tie the new compiler to the legacy format.

## Initial compiler and host invocation

The compiler parses app and package modules with `pine-elm-syntax`, compiles
the declarations reachable from the requested roots, and emits the same
interactive-environment envelope as `ElmCompilerInDotNet`. Public function
values use the current 2026 expression encoding: each `Eval` supplies one
argument, and the final wrapper calls the body with a flat argument layout.
Recursive declarations refer to the shared body table rather than embedding
copies of one another.

The first body table captured every compiled declaration, including roots
that were never referenced. The emitted table now fills only referenced
slots and trims the trailing holes. Keeping the same slot numbers still
lets mutually recursive declarations use one table.

Unary minus initially used Pine's raw `negate` builtin. That flips the sign
byte even on zero, producing a different Pine value from Elm's `0`. Integer
negation now uses multiplication by `-1` to preserve canonical zero.

The .NET host initially evaluated the parsed compiler body directly via
`ApplyFunction`. PineVM does not assign an invocation-cache key to its root
frame, so the host now enters the body via a stable `Eval`. The host supplies
the existing VM and its caching policy; it neither introduces a separate
compilation cache nor changes production compiler selection.

The persistent-cache test opts the compiler body into the existing cache
policy and replays the request in a fresh VM with no in-memory result cache.
The experimental host does not change default cache admission policy.

The caller supplies the exact package identities from its dependency
selection and optionally any already-loaded archives. The Elm phase
reports all absent identities together. The .NET retry helper loads only
those archives via `IElmPackageProvider` and retries with the expanded set.
Sources in each archive are read from `src/`; the experimental compiler does
not solve package versions or perform package-level module visibility checks.

The initial supported subset includes integer arithmetic/comparisons,
booleans, basic literals, lists and tuples, choices, functions and closures,
and explicit imports. Type inference, general patterns, case and let
expressions, records, floats, and the full implicit core environment are
not implemented. Unsupported forms report errors rather than falling back
to the production compiler. The .NET compiler is used only to bootstrap
the Elm implementation; the application under test runs through that Elm
implementation on PineVM.

## Scalar conversions and bootstrap work

The original UTF-32 encoder went through `String.toList`, per-character
`Bytes.Encode` builders, then a sequence encoder. The Pine-native module now
uses the bundled String and Bytes payload representations directly. `Int` is
already a signed-magnitude blob, and `String` already owns its UTF-32BE blob.
The .NET compiler's existing constructor and projection lowering emits two
flat value constructors around the input (or its payload); no new named
intrinsic or precompiled leaf is needed. The regression checks compile both
the original module and a renamed copy and inspect the resulting Pine shape.
The generic list-to-Bytes helper still uses `Bytes.Encode`.

The integer decoder validates the sign and first magnitude byte and rejects
noncanonical encodings, including negative zero. It returns the original blob
as an `Int`. The strict interpreter's separate arbitrary-precision decoder
retains its more permissive behavior. The string decoder validates Unicode
scalars and returns the original blob as a `String`. The first validation loop
advanced a numeric offset and used separate range comparisons; it exceeded the
48-instruction-per-scalar test budget. Walking suffix slices and checking the
surrogate interval as one Pine sortedness operation met that budget without
building a list of decoded characters.

The first integer decoder regression expected identical counters for all
successful inputs. Small blobs can take different VM specialization paths,
and zero has a different validation path. The test now caps work across all
inputs and compares growth separately across large positive and negative inputs.

### Previous-release CLI tools

The [Pine CLI design](../../../guide/pine-cli-design.md) documents a useful
bootstrap workflow with a pinned earlier `pine` executable (check the
release's `--help` for command availability):

- `pine elm compile src/PineLanguage.elm/valueFromInt --output encode.pine`
  builds an independently callable artifact without a `main`.
- `pine value inspect encode.pine` verifies the compiled arity and records the
  canonical hash; `pine value apply encode.pine --argument-value input.pine --output result.pine`
  replays the same raw input independently of Elm compilation.

Those commands would make it easier to isolate a bootstrap or representation
regression across releases. Inspecting the actual Pine expression and
reporting per-invocation PineVM work counters as machine-readable CLI output
would make it possible to triage the shape and scaling regressions without
building the .NET test harness. At that point the inspect command only
reported metadata.

### CLI diagnostics for the next release

`pine value inspect --expression body` prints the compiler-emitted body in
Pine expression JSON. `--expression entry` instead shows the serialized
entry wrapper, useful for debugging currying and captured arguments.
Inspection shares the apply command's callable recognition rather than
reimplementing wrapper parsing in the CLI.

`pine value apply --report-work - --compact --no-invocation-cache` emits one
JSON record suitable for comparing `work.total.instructionCount` and other
counters across input sizes. A report file can be used instead to keep stdout
empty. The report uses the VM's completed evaluation counters: attributing
work only to individual nested frames would miss fast paths or double-count
nested work. Binary outputs continue to use their existing format.

A direct CLI replay after removing the Elm source files measured 2 VM
instructions for `valueFromString` at 6, 384, and 6,144 Unicode scalars.
`stringFromValue` reported 133, 7,882, and 125,962 instructions for those
same inputs. The replay used both compact stdout reports and report files.
The release smoke check initially compared the result file to a bare integer
payload. Raw CLI artifacts use the tree binary header and padding; the check
now compares the full standalone value.

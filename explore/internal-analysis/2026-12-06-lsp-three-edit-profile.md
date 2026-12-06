# Pine language server: three single-character edits in `isEqualsToken`

**Test discovery dominates this replay.** Across two warm captures, each comment edit
finished document processing and all three discovery requests in **6.45–7.17 s**. With
discovery disabled, the same edits finished in **0.55–1.17 s**. The slowest request was
always discovery for the workspace-root project. The traces show repeated C# parsing,
but also substantial test declaration canonicalization and interpreter work: removing
the parser cost alone would not remove the discovery path.

| Capture | Managed stack profile | Per-edit timings | First edit to last completion | Server CPU across edits |
|---|---|---|---:|---:|
| Discovery 1 | [Speedscope](lsp-three-edit-baseline/discovery-1/edits.speedscope.json.gz) | [JSON](lsp-three-edit-baseline/discovery-1/timings.json) | 20.10 s | 27.18 s |
| Discovery 2 | [Speedscope](lsp-three-edit-baseline/discovery-2/edits.speedscope.json.gz) | [JSON](lsp-three-edit-baseline/discovery-2/timings.json) | 20.43 s | 27.38 s |
| No discovery | [Speedscope](lsp-three-edit-baseline/no-discovery/edits.speedscope.json.gz) | [JSON](lsp-three-edit-baseline/no-discovery/timings.json) | 2.61 s | 4.08 s |

## Workload

The server is Pine 0.5.17 built in Release from `521092278c76ed2b22b9e4a57367d38301024c29`.
The workspace is `implement/elm-in-elm` (171 Elm modules and three manifests). The target is
`pine-elm-syntax/src/ElmSyntax/Concrete/Parser/FromString.elm`. To reproduce the editor state in
the screenshot, the recorder inserts the three comment lines in the `didOpen` buffer only.
It then appends `1`, `1`, and `2` to the ends of the first, second, and third comment lines,
respectively (one-based lines 7108–7110 on this revision). Each edit adds exactly one ASCII
character and changes no Elm code. The buffer is never saved. The server negotiates full text
sync, so each keystroke sends one full-buffer `textDocument/didChange`, at versions 2–4.

The [recorder](lsp-three-edit-baseline/record.py) opens a fresh `pine lsp --stdio` process for
each capture, waits for workspace initialization and the initial document update, and warms
discovery by requesting all three manifests before attaching the profiler. On each measured
edit, it waits 250 ms before sending the same three `pine/tests/discover` requests concurrently,
matching the **original** debounce and project fan-out of the extension's
[`PineTestController`](../../implement/vscode/extension/pine/client/src/testing.ts). It waits
for document processing and all three discovery replies, then allows 100 ms to settle before
the next edit. This intentionally measures three **completed refreshes**, not fast typing
that cancels or collapses pending refreshes. The no-discovery control keeps the document path
and minimum settling interval but does not negotiate the testing capability or request inventories.
There is no editor UI, hover, code lens request, save notification, or test run.

Completion time is elapsed time from sending `didChange` until the server logs the end of
that RPC and, when enabled, the client receives every discovery reply. Discovery RPC time
excludes the debounce; it includes snapshot capture, queueing, discovery and the response.
The update log breaks out time to accept the document in the language service and the
separate diagnostics timer; those timers are not additive with the discovery timers.
Process CPU is the difference in Linux `utime + stime` ticks from just before sending
the edit through the settling window, across all threads of the server (not the recorder
or profiler). This can exceed elapsed time when work runs concurrently. The stack capture
uses EventPipe's managed thread sampler; it is not a hardware CPU counter.

## Where the time went

| Capture / version | Accept (ms) | Compiler diagnostics (ms) | Root discovery RPC (ms) | Edit to completion (ms) | Server CPU (ms) |
|---|---:|---:|---:|---:|---:|
| Discovery 1 / 2 | 311 | 1,072 | 6,210 | 6,462 | 9,570 |
| Discovery 1 / 3 | 241 | 960 | 6,729 | 6,980 | 9,080 |
| Discovery 1 / 4 | 234 | 923 | 6,200 | 6,452 | 8,530 |
| Discovery 2 / 2 | 279 | 1,078 | 6,236 | 6,487 | 9,410 |
| Discovery 2 / 3 | 236 | 946 | 6,914 | 7,166 | 9,260 |
| Discovery 2 / 4 | 225 | 925 | 6,330 | 6,581 | 8,710 |
| No discovery / 2 | 252 | 893 | — | 1,166 | 2,190 |
| No discovery / 3 | 330 | 347 | — | 689 | 1,130 |
| No discovery / 4 | 224 | 318 | — | 553 | 760 |

`pine-elm-syntax` discovery took 1.33–1.53 s per RPC and `elm-make-ecmascript` took
1.57–1.84 s; both finished well before the root project's 6.20–6.91 s replies. Inventory
counts stayed at 1,043 (root), 315 (`pine-elm-syntax`), and 97 (`elm-make-ecmascript`).
The returned document version was checked for every response: each refresh saw the edit,
not the old buffer. For each version all three projects used the same workspace tree hash;
the hash changed on every edit even though the inventory counts did not.

### Managed stacks

The table sums intervals ending in `CPU_TIME` across threads over the whole capture.
The [summarizer](lsp-three-edit-baseline/summarize.py) assigns each interval to one
visible call path; indented rows are inclusive subpaths and are not additive. It does
not count `UNMANAGED_CODE_TIME` or multiply the same interval for recursive calls.
Use these numbers to locate work, not as the amount of OS-accounted CPU consumed by a
method. Async transitions can hide the caller, and the sums include overlapping activity
on different threads. They do not measure keystroke latency.

| Managed stack coverage (sampled thread-seconds) | Discovery 1 | Discovery 2 | No discovery |
|---|---:|---:|---:|
| All `CPU_TIME` intervals | 30.88 | 31.38 | 2.18 |
| `ElmTestDiscovery.DiscoverTests` | 24.29 | 24.73 | — |
| &nbsp;&nbsp;`ElmSyntaxInterpreter.RunTrampoline` | 10.72 | 11.04 | — |
| &nbsp;&nbsp;`Canonicalization.CanonicalizeDeclarations` | 8.63 | 8.70 | — |
| &nbsp;&nbsp;`ElmSyntaxParser.ParseModuleText` | 1.84 | 1.81 | — |
| Compiler diagnostics provider | 2.90 | 2.85 | 1.41 |
| &nbsp;&nbsp;`CanonicalizeDeclarations` | 1.89 | 1.95 | 0.94 |
| Async source preparation with no visible caller | 2.26 | 2.30 | — |
| &nbsp;&nbsp;`ParseModuleText` | 1.58 | 1.59 | — |
| Language-service scheduler `ExecuteAttemptAsync` | 0.79 | 0.74 | 0.73 |
| Testing workspace snapshot capture | 0.22 | 0.27 | — |

- **Discovery repeats work in all three projects.** The client invalidates on text changes;
  [the server](../../implement/Pine.Core/Elm/LanguageServer/LanguageServerTestingService.cs)
  reuses complete discovery within a retained project/version snapshot. A new overlay
  produces a new snapshot, so [test discovery](../../implement/Pine.Core/Elm/Testing/ElmTestDiscovery.cs)
  selects and parses test roots, prepares resolved sources, canonicalizes declarations,
  and interprets test construction to rebuild the inventory. This is not execution of
  selected tests. Discovery frames account for about **79% of labeled intervals** even
  without assigning the detached source-preparation stacks to it. Snapshot capture and
  tree hashing are much smaller (0.22–0.27 and about 0.18 sampled thread-seconds respectively).
- **Parsing is repeated outside the document-update VM.** `ParseModuleText` accounts for
  **3.68–3.76 sampled thread-seconds** across visible discovery, resumed source preparation,
  and diagnostics, versus 0.16 in the control. The async stacks resume through package
  source loading into `PrepareDeclarationSources`, but no request ancestor survives that
  boundary. [`PrepareDeclarationSources`](../../implement/Pine.Core/Elm/ElmResolvedBuildPreparation.cs)
  can accept a source-text-keyed cache; the discovery call uses the overload without it.
  The diagnostics provider also passes its parse cache to `AnalyzeApplication`, not to
  its earlier source-preparation call. The C# parser runs a diagnostics pass and then
  tokenizes and builds a CST; underneath discovery alone, the diagnostics pass is
  0.89–0.92 sampled thread-seconds and `Tokenizer.NextToken` is 0.62–0.63.
  These stacks do not identify the edited Elm `isEqualsToken` function as a hotspot.
- **Runtime poll frames matter when ranking the remaining work.** About 22 sampled
  thread-seconds in each discovery capture have `PollGCWorker` on the stack, including
  below canonicalization and the interpreter. That does not measure GC pause duration,
  allocated bytes, or time actually spent collecting. After setting those intervals
  aside, the discovery trampoline still has 2.42–2.68 sampled thread-seconds,
  discovery canonicalization 0.87–0.88, and C# module parsing across the visible and
  resumed paths about 3.04. A GC/allocation trace would be needed to distinguish
  allocation pressure from waiting at runtime safepoints and sampling effects.
- **Without discovery, compiler diagnostics are the largest variable cost.** The
  scheduled VM path is similar in all three traces (0.73–0.79 sampled thread-seconds).
  Acceptance still costs 0.22–0.33 s per edit, and compiler diagnostics take
  0.32–0.89 s in the control. An optimization confined to testing will not eliminate
  either residual cost.

### Inside discovery

| Nested path across the three paced edits | Sampled thread-seconds | Excluding `PollGCWorker` | What is being repeated |
|---|---:|---:|---|
| Direct parsing of test roots | 0.19–0.20 | 0.15–0.16 | Select tests and find exposed declarations; there are 19 test module files across the three projects. |
| Resolved declaration source preparation under discovery | 2.33 | 1.61–1.66 | Decode and parse project/package sources, index modules, and rewrite imports and names. |
| Resolved declaration source preparation on detached continuations | 2.21–2.24 | 1.57–1.61 | Same code after package reads complete, without the original caller visible. Do not equate this with disk read time. |
| Canonicalization unit preparation | 5.27–5.36 | 0.11–0.13 | Prepare canonical declarations reachable from the test roots and bridge. |
| Canonicalization declaration rewriting (nested in unit preparation) | 4.94–5.10 | 0.02–0.03 | Rewrite names, expression references, and types. The large gap between columns limits CPU attribution to the rewriting code itself. |
| Interpreter resolved calls | 4.44–5.58 | 1.15–1.22 | Apply resolved functions while constructing the test tree. |
| Interpreter cached nullary value replay | 1.19–1.25 | 1.14–1.21 | Replay observations from cached results; a cache hit does not mean no work. |

These are inclusive paths, not a division of end-to-end time. The
[`ElmTestDiscoveryCaches`](../../implement/Pine.Core/Elm/Testing/ElmTestDiscoveryCaches.cs)
share canonical declarations and prepared/interpreted values, but discovery still enters
resolution and parsing, rebuilds test-root context, and returns a fresh versioned inventory
after a changed source hash. The root and nested projects have different source/package
scopes; matching the workspace tree hash is not sufficient to reuse one project's inventory
for another. Conversely, receiving a different workspace hash does not prove that the set
of declarations needed by a project changed.

### Other edit work and the language-service share

Here **language service** means the scheduled Pine VM session that applies document
updates and serves editor language features. The compiler diagnostics provider and Elm
test discovery run in the same server process but are not the scheduled language service.

| Measurement across the three paced edits | Discovery enabled | No discovery |
|---|---:|---:|
| Scheduled language service / all managed sampled intervals | 0.74–0.79 / 30.88–31.38 s (**2.35–2.55%**) | 0.73 / 2.18 s (**33.5%**) |
| VM evaluation within the scheduler | 0.72–0.76 s | 0.71 s |
| Scheduler share excluding `PollGCWorker` in both numerator and denominator | **7.1–7.7%** | **71.6%** |
| Sum of document acceptance latencies (wall, not CPU) | 0.74–0.79 s | 0.81 s |
| Acceptance latency / last-reply latency, per edit | **3.3–4.8%** | **21.6–47.9%** |
| Compiler diagnostics provider / all managed sampled intervals | **9.1–9.4%** | **64.7%** |
| Sum of compiler diagnostics elapsed (wall, not CPU) | 2.95–2.96 s | 1.56 s |

The overall server CPU is measured by `/proc`, but the captures cannot assign each
OS CPU tick to the VM, compiler, or worker pool. The similar scheduler time in both
conditions indicates the VM did not drive the roughly 23 CPU-seconds of extra process
work in the discovery-enabled runs. Comparisons using the word “total” must keep
the denominators above separate.

- [`TextDocument_didChangeAsync`](../../implement/Pine.Core/Elm/LanguageServer/LanguageServer.cs)
  accepts the buffer, records a revision, counts lines for logging, and schedules
  `AddFileAsync`. Each edit transfers roughly 291 KB of source for one inserted character.
  Speculation and ordered commit happen in the language service; after acceptance the
  server runs compiler diagnostics. The traces show 0.72–0.76 thread-seconds of managed VM
  evaluation, not that the whole file was parsed from scratch by the language service.
- [`ElmCompilerDiagnosticsProvider`](../../implement/Pine.Core/Elm/LanguageServer/ElmCompilerDiagnosticsProvider.cs)
  picks the nearest manifest (`pine-elm-syntax` here), enumerates sources, overlays
  unsaved content, prepares resolved sources, then calls `AnalyzeApplication`.
  Application analysis accounts for 2.51–2.54 sampled thread-seconds with discovery
  and 1.23 without; only 0.32 and 0.10 respectively remain after excluding poll frames.
  In the baseline with discovery, diagnostics took roughly 0.92–1.08 seconds on the
  edit's RPC path even after the language service had accepted the buffer.
- File enumeration in testing capture had 0.17–0.21 sampled thread-seconds; hashing
  was about 0.18. Neither is the largest CPU stack, but every manifest request
  materialized the same full workspace revision. JSON serialization/deserialization
  visible outside the workers was about 0.03 sampled thread-seconds in each paced
  capture. No hover, code lens request, save-time compilation, or test run is included.

### Efficiency ideas and expected measurements

The targets below are **hypotheses or exact payload calculations**, not results of
unimplemented optimizations. CPU stack coverage is a budget for prioritizing work,
not a substitute for OS CPU. Heap figures count specific backing payloads, excluding
object headers and other allocations. For total heap and GC effects, collect allocated
bytes per operation, peak live managed heap, collections and pause duration in a
separate allocation/GC capture. The CPU captures cannot supply those numbers.

| Change and implementation boundary | Expected savings and what to measure |
|---|---|
| **Coalesce automatic discovery in `PineTestController` (implemented).** Extend the existing timer to four seconds, keeping cancellation, generation validation, and explicit refresh paths in the client. | For a three-edit burst whose gaps are below four seconds, dispatch one wave of three project requests instead of potentially three waves (up to **6 fewer requests / 67%**). The elapsed time to inventory starts with a longer quiet window: an isolated edit trades up to **3.75 s** of additional waiting for no reduction in discovery work. See the burst measurements below rather than extrapolating from the paced baseline. |
| **Reuse discovery results by project-relevant inputs.** In `LanguageServerTestingService` and `ElmTestDiscovery`, separate the immutable response version and location mapping from the dependency graph and test-construction results. Cache by manifest/resolution and ordered reachable semantic inputs; remap current locations and preserve run snapshot identity. | A comment-only edit that does not alter any demanded declaration may avoid another full construction, including **10.72–11.04 sampled thread-s** of trampoline and **8.63–8.70** of canonicalization across the paced replay (only **2.42–2.68** and **0.87–0.88** respectively outside poll frames). A practical first target is **50% less process CPU in a warm discovery wave** after cache warmup, with unchanged inventories, correct updated locations, and no loss of invalidation on a semantic edit. Treat the observed **23.10–23.30 process CPU-s** discovery/control gap as the ceiling for eliminating all incremental discovery work over the three paced edits, not as the expected gain of this cache. Record cache-hit ratio and allocation bytes per warm wave. |
| **Share exact-content parses between root selection, resolved source preparation, and diagnostics.** Pass a bounded, concurrency-safe parse cache into `PrepareForDeclarationDemandAsync` and reuse its entries from `ElmTestDiscovery.Parse` and the compiler diagnostics path; include syntax mode and cache lifetime in the key policy. | Parser coverage outside poll frames is about **3.04 thread-s** over three edits. A **50–75% reduction** on unchanged project/package inputs is a measurable target (**1.5–2.3 sampled thread-s**), not a process CPU forecast. The 19 test modules total **449,477 UTF-8 bytes**; reusing all unchanged roots can avoid **57 direct parses** across three waves and the decoded text payload for approximately **1.35 MB of UTF-8 input**. Measure CST allocation bytes saved and retained cache size separately, including a changed-file and cold-cache run. |
| **Share current workspace capture and its hash across projects.** In `CaptureTestingWorkspaceAsync` and `ResolveSnapshotAsync`, coalesce same-revision/same-source-root enumerations, UTF-8 encodings and hash computation; keep project-specific resolution separate and keep existing revision checks. | Three requests become one capture per wave for this workspace. Two avoided copies of **3.31 MB** of UTF-8 file content save about **6.62 MB in managed byte-array payload per completed wave**, or **19.85 MB** over the paced replay before array headers and disk-decoded strings. Capture plus hashing covered **0.40–0.45 sampled thread-s**; if both scale with copies, removing two of three captures targets **0.27–0.30 sampled thread-s** over three waves. |
| **Reduce the residual diagnostics work using an incremental project analysis.** In `ElmCompilerDiagnosticsProvider`, reuse the resolved build and module/declaration indexes; invalidate by source and changed exports and republish locations for the edited file. Do not delay or disable document acceptance. | The no-discovery control spent **1.56 s** of elapsed time in diagnostics across three edits; getting diagnostics **25–50% faster** would save **0.39–0.78 s** on that path, assuming it remains on the critical path. Compare allocation bytes per diagnostics pass and the number of declarations reanalyzed; this target does not claim a CPU or GC improvement of the same size. |
| **Reduce full-buffer encoding in the scheduled language-service update.** `ScheduledLanguageServiceSession.AddFileAsync` makes a UTF-8 array and a base64 string. A text/byte-native `AddWorkspaceFile` path would eliminate base64, independently of a later incremental LSP sync protocol. | The three buffers create **2.33 MB of base64 UTF-16 payload**; eliminating both the intermediate UTF-8 arrays and base64 would save **3.21 MB** per replay in payload sizes alone. Validate the additional copies inside Pine separately. This is a heap-churn target, not a comparable CPU target: the whole scheduler accounts for only **0.74–0.79 sampled thread-s** over the discovery-enabled replay. Check document acceptance and hover/definition consistency when changing representation. |

These savings overlap: avoiding a discovery wave also avoids its parsing, capture, and
interpretation. Compare changes on both the burst and paced workloads, and use the
no-discovery control for changes to diagnostics or language-service acceptance.

### Measured effect of the four-second client debounce

The same Release server binary and edit payloads were replayed with a minimum 1.5 s
gap between edits. The harness cancels any unfinished refresh at the next edit; if a
timer has not expired by then, no request is sent. The recorder serializes its
document-update observations, so a slow document update can stretch a gap: the
250 ms capture's second gap was 1.79 s, versus 1.50 s with the new delay. Both are well
below four seconds. This is a headless client-policy comparison; the production
`PineTestController` uses the same four-second interval but still processes editor and
server invalidation notifications.

| Metric | 250 ms client timer | 4 s client timer |
|---|---:|---:|
| Artifacts | [Profile](lsp-three-edit-baseline/burst-250/edits.speedscope.json.gz) · [Timings](lsp-three-edit-baseline/burst-250/timings.json) | [Profile](lsp-three-edit-baseline/burst-4000/edits.speedscope.json.gz) · [Timings](lsp-three-edit-baseline/burst-4000/timings.json) |
| Project discovery RPCs dispatched | 9 (two superseded waves) | 3 (final version only) |
| Server CPU across burst | 19.01 s | 10.47 s |
| Managed stack coverage inside test discovery | 19.38 thread-s | 7.91 thread-s |
| Managed stack coverage in the language-service scheduler | 2.03 thread-s | 0.72 thread-s |
| Document RPC processing per edit | 1.35 / 1.78 / 1.79 s | 0.65 / 0.56 / 0.53 s |
| Final root-project discovery RPC after dispatch | 7.17 s | 5.98 s |
| Last edit to final inventory | 7.42 s | 9.99 s |
| First edit to final inventory | 10.71 s | 12.99 s |

This pair saved **8.54 server CPU-seconds (45%)**, while the final inventory arrived
**2.57 s later after the last edit**. Acceptance latencies dropped from
317/868/846 ms to 259/237/226 ms, consistent with removing discovery contention while
typing, not with less language-service work by construction. The final replies agree
on the version-4 tree hash and all three inventory counts. These are one paired run,
not latency percentiles or a guarantee for other typing patterns. No heap baseline
was collected; avoiding six obsolete captures would avoid up to **19.85 MB** of UTF-8
backing payload if all six would otherwise reach snapshot encoding.

## Reproduce

The capture host was Ubuntu 26.04, Linux x86-64, AMD Ryzen 7 PRO 8700GE, .NET SDK 10.0.115,
.NET runtime 10.0.15, and `dotnet-trace` 10.0.750501. Use Linux with `/proc`, Python 3.11+,
and the .NET SDK and profiler. Build the bundled language service before building Pine:

```sh
(cd implement && dotnet run --project prebuild/prebuild.csproj -c Release)
dotnet build implement/pine/pine.csproj -c Release

recorder=explore/internal-analysis/lsp-three-edit-baseline/record.py
python3 "$recorder" ./lsp-discovery-new
python3 "$recorder" ./lsp-no-discovery-new --no-discovery
python3 "$recorder" --burst-ms 1500 --debounce-ms 250 ./lsp-burst-before
python3 "$recorder" --burst-ms 1500 --debounce-ms 4000 ./lsp-burst-after
python3 explore/internal-analysis/lsp-three-edit-baseline/summarize.py \
    ./lsp-discovery-new/edits.speedscope.json.gz ./lsp-no-discovery-new/edits.speedscope.json.gz
```

Use fresh output directories and run captures serially, not alongside builds or each other.
Each run outputs a gzipped Speedscope capture, `timings.json`, and a local `server.log`; only
the first two are baseline artifacts. The Speedscope export omits the absolute apphost
directory from its process label. Uncompress the profile with `gzip -dc` and open the
resulting JSON in Speedscope. `--workspace`, `--server`, and `--trace` let the same recorder
target another checkout, a different Release apphost, or a separately installed profiler.

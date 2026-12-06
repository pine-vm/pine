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
matching the debounce and project fan-out of the extension's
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

### What to compare next

1. Preserve fresh versioned locations and cancellation, but test reusing discovery
   work across snapshots whose relevant test inputs did not change. Check that edits
   which really do change test dependencies still invalidate the correct inventories.
   The root-project discovery reply and OS process CPU are the primary comparison metrics.
2. Test an exact-content parse cache across snapshots for unchanged project and package
   files. Compare full-parser stack coverage, discovery RPC latency, and retained memory;
   this is separate from changing `isEqualsToken` or introducing an incremental parser.
3. If interpreter or canonicalization costs remain high, record GC/allocation events
   alongside stacks before optimizing the visible poll-heavy branches. Use the
   no-discovery capture to separate regressions in compiler diagnostics or document
   acceptance from discovery improvements.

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
python3 explore/internal-analysis/lsp-three-edit-baseline/summarize.py \
    ./lsp-discovery-new/edits.speedscope.json.gz ./lsp-no-discovery-new/edits.speedscope.json.gz
```

Use fresh output directories and run captures serially, not alongside builds or each other.
Each run outputs a gzipped Speedscope capture, `timings.json`, and a local `server.log`; only
the first two are baseline artifacts. The Speedscope export omits the absolute apphost
directory from its process label. Uncompress the profile with `gzip -dc` and open the
resulting JSON in Speedscope. `--workspace`, `--server`, and `--trace` let the same recorder
target another checkout, a different Release apphost, or a separately installed profiler.

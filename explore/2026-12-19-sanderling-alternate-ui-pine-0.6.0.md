# Sanderling Alternate UI: Pine 0.5.9 vs. 0.6.0

**Pine 0.6.0 needs two small source changes to build the Alternate UI.** On identical migrated inputs it produced the same unpacked files, but took about **3× as long** and used about **4× the peak RSS** in warm builds. The extra work was in compiling the two frontend variants; the rest of the app-lowering pipeline was faster.

## What was built

The workload is Sanderling's [Alternate UI `source` tree at `22f28c3`](https://github.com/Arcitectus/Sanderling/tree/22f28c3687a91d57e87b6d863480f8d4392fba6d/implement/alternate-ui/source), the tip of `main` on December 19, 2026. This is the app in the requested directory, not the older Sanderling commit in its README's sample deployment URL. The build command is `pine compile <source>`: it runs the web-service deployment's source-lowering pipeline, including generated JSON converters, embedded source files, and both the regular and debug Elm frontend builds. It writes a compiled composition and a JSON report, then exits. It does not measure source checkout, server startup, or serving requests.

| Version | Linux x64 artifact | SHA-256 of archive | .NET used |
| --- | --- | --- | --- |
| 0.5.9 | [Separate assemblies, `c7f75a3`](https://github.com/pine-vm/pine/releases/download/v0.5.9/pine-separate-assemblies-c7f75a389ead22868d305c67016c8cf36bc3495e-linux-x64.zip), the Linux counterpart of the Windows archive in Sanderling's README | `7a177872e6ce2cd6ff5d5b23c893cbeed33df198f9983afac8a366341854e7b3` | 10.0.16, system shared framework |
| 0.6.0 | [Release bundle, `b06a640`](https://github.com/pine-vm/pine/releases/download/v0.6.0/pine-bin-v0.6.0-linux-x64.zip) | `36b0fb2e601dfc2aa0463ac12b41596814c230df30074c21f7ef84bfa780c0df` | 10.0.15, bundled |

These are comparisons of the shipped versions, not a compiler-only comparison on a common .NET build. The host was Ubuntu 26.04 x64 with an AMD Ryzen 7 PRO 8700GE (8 cores, 16 logical CPUs) and 61 GiB RAM. Neither process used server GC in the instrumentation check.

### Unmodified checkout

| Pine | Result | Wall | User + system CPU | Peak RSS (MiB) | Pine lowering |
| --- | --- | ---: | ---: | ---: | ---: |
| 0.5.9 | Compiled | 42.49 s | 40.59 s | 2,157.3 | 38.756 s |
| 0.6.0 | Failed with `AmbiguousModule` in both frontend builds | 45.23 s | 42.53 s | 1,647.5 | 42.054 s to error |

These were first runs in separate empty application-cache directories, with downloads included. The 0.6.0 numbers are for a failed build, **not** evidence that the full build uses less memory. In particular, `pine compile` returned exit code **0** for this failure, but the JSON report contained `compilationErrors` and there was no composition ZIP.

## Successful builds on the same migrated source

The two source edits below were applied to a local copy and both releases compiled that exact copy: 18 files, 396,497 bytes. From the source directory, the SHA-256 of `find . -type f -print0 | LC_ALL=C sort -z | xargs -0 sha256sum` was `04fe7725ac5871d084f401a16a522163d55de916fbcd0c1ad7fefee11b91c066`. All **29 unpacked files matched byte-for-byte**, including the regular and debug frontends. The CLI reported different composition IDs (`7367a4bd…` and `c92303a6…`) and wrote different archive bytes, so equality was checked on file paths and contents, not inferred from the reported IDs. Node syntax-checked both emitted scripts and ran the emitted decoder against nested children, missing and null children, and invalid child data.

### Wall time, CPU time, and resident memory

| Warm pair (order) | 0.5.9 wall (s) | 0.6.0 wall (s) | 0.5.9 CPU (s) | 0.6.0 CPU (s) | 0.5.9 peak RSS (MiB) | 0.6.0 peak RSS (MiB) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| 1 (old → new) | 36.85 | 105.63 | 38.06 | 115.27 | 852.2 | 3,470.2 |
| 2 (new → old) | 34.98 | 105.50 | 36.09 | 115.32 | 851.3 | 3,470.0 |
| 3 (old → new) | 34.88 | 105.54 | 36.04 | 115.66 | 856.9 | 3,461.5 |
| **Median** | **34.98** | **105.54** | **36.09** | **115.32** | **852.2** | **3,470.0** |
| **0.6.0 / 0.5.9** | — | **3.02×** | — | **3.20×** | — | **4.07×** |

CPU is user plus system time, summed across the command. Median user/system times were 35.61/0.50 s and 113.36/1.96 s respectively (each metric's median is calculated independently).

| Pine report stage, median of warm runs | 0.5.9 (s) | 0.6.0 (s) |
| --- | ---: | ---: |
| Initial lowering pass | 15.578 | 4.180 |
| Frontend dependency request 1 | 0.021 | 66.805 |
| Frontend dependency request 2 | 0.003 | 28.392 |
| Final lowering pass | 15.621 | 2.936 |
| Overall compile stage | 31.278 | 102.372 |
| Pine's total (includes source load; excludes archive and process overhead) | 34.563 | 104.963 |

The first successful build of these exact inputs, with package downloads already cached but no matching prior frontend result, took **37.06 s / 1,009 MiB** on 0.5.9 and **106.53 s / 3,474 MiB** on 0.6.0. The dependency requests took 2.380 s combined on 0.5.9 versus 96.013 s on 0.6.0. Thus the warm regression is not just the loss of the old final-output cache: it persisted when the 0.5.9 native frontend was actually run.

| One successful cold build per release | Wall (s) | User + system CPU (s) | Peak RSS (MiB) | Pine compile stage (s) | Both frontend requests (s) |
| --- | ---: | ---: | ---: | ---: | ---: |
| 0.5.9 | 41.49 | 39.51 | 2,155.4 | 37.776 | 7.042 |
| 0.6.0 | 115.85 | 115.03 | 3,498.9 | 112.730 | 105.617 |

With empty application caches, 0.6.0 took **2.79×** the wall time and **1.62×** the peak RSS. These are single cold observations; dependency downloads and native compiler startup are included.

### Managed heap and allocation attribution

| Separate warm profile, one per release | 0.5.9 | 0.6.0 |
| --- | ---: | ---: |
| Precise process-lifetime managed allocation | 24,556,364,984 B (22.87 GiB) | 49,345,960,912 B (45.96 GiB) |
| GC collections (gen 0 / 1 / 2) | 2,846 / 279 / 10 | 5,727 / 1,404 / 15 |
| Heap size at last reported GC (includes fragmentation) | 720 MiB | 3,074 MiB |
| Fragmentation at last reported GC | 80 MiB | 150 MiB |
| Committed GC memory at last reported GC | 797 MiB | 3,361 MiB |
| Allocation samples / reported lost events | 223,194 / 0 | 450,621 / 0 |

Allocation weights were assigned to the first matching stack category in this priority order: frontend compiler preparation (`PrepareVmFunction`), app lowering (`CachedElmAppCompilationIteration`), frontend compiler (`ElmMakeCompiler`, or `Elm019Binaries` on 0.5.9), then other. Each sample is counted just once. The sample weights totalled 22.87 and 45.96 GiB, within 0.02% of the respective precise counters.

| Allocation site on stack | 0.5.9 (GiB) | 0.6.0 (GiB) |
| --- | ---: | ---: |
| Prepare bundled frontend compiler | — | 0.89 |
| App lowering | 21.81 | 2.79 |
| Frontend dependency build, excluding preparation | 0.01 | 40.89 |
| Other | 1.05 | 1.40 |

In 0.5.9, the largest sampled types included `PineValueInProcess` (2.88 GiB), interpreter `BuildArgs` continuations (1.95 GiB), and binding-dictionary entry arrays (1.80 GiB); `ElmSyntaxInterpreter.RunTrampoline` alone was the nearest managed frame for 4.09 GiB. In 0.6.0 the largest sampled types were VM `StackFrame` (6.77 GiB), `PineValueInProcess` (6.69 GiB), `PineValueInProcess[]` (6.03 GiB), `PineValue[]` (3.36 GiB), and `ListValue` (2.28 GiB). The largest nearest-managed-frame weights were `InvokeStackFrame` (5.68 GiB), `PineValueInProcess.Create` (4.14 GiB), `PineValue.List` (2.28 GiB), `InvokeTemplateDirectly` (2.27 GiB), and `ReplaceNonEscapingLists`'s `CanReach` helper (1.73 GiB). The type and stack views describe the same allocations, so do not sum them.

A second 0.5.9 profile with packages cached but final frontend results evicted allocated 24,704,119,952 managed bytes in Pine (23.01 GiB), of which 134 MiB sampled to `Elm019Binaries` call stacks. The native Elm child's heap is outside these managed measurements, including in this cache-miss control.

### Why the release uses more resources, and experiments to try

The regression is in producing the embedded frontend HTML, not in lowering the backend or generating its interfaces. [0.5.9 called native Elm 0.19.1, with a persistent successful-result cache](https://github.com/pine-vm/pine/blob/c7f75a389ead22868d305c67016c8cf36bc3495e/implement/pine/Elm019/Elm019Binaries.cs#L80-L132); its warm dependency requests mostly read previously compiled HTML. [0.6.0 routes those requests through `ElmMakeCompiler.CompileWithPackagesAsync`](https://github.com/pine-vm/pine/blob/b06a6404c1685b673123fd9717eeffb828345630/implement/pine/ElmTime/ElmAppCompilation.cs#L242-L293). Its [default execution path runs the bundled Elm compiler in Pine's VM](https://github.com/pine-vm/pine/blob/b06a6404c1685b673123fd9717eeffb828345630/implement/pine/Elm019/ElmMakeCompiler.cs#L173-L260), with [in-memory VM and invocation caches shared between requests](https://github.com/pine-vm/pine/blob/b06a6404c1685b673123fd9717eeffb828345630/implement/pine/Elm019/ElmMakeCompilationCache.cs#L5-L23) but no equivalent disk cache of the final frontend output on this path. Warming the package cache therefore does not avoid the two compilations. The persistent parse cache in the same file is wired to the syntax-interpreter path, not this VM path.

In the 0.6.0 profile, 88.9% of sampled allocation weight had VM evaluation on the stack, and GC ran more often despite less allocation in the common app-lowering stage. This explains the extra allocation traffic and is consistent with the higher RSS. Neither allocation stacks nor the last-GC snapshot identify which objects dominate retained memory; that needs a separate heap snapshot with root and retention analysis.

| Priority | Experiment | How to tell if it helps |
| --- | --- | --- |
| 1 | Cache successful rendered frontend results across invocations. Key by compiler identity, frontend source and resolved package content, entry point, output kind, and flavor. Do not reuse the development artifact as the debug artifact. | Unchanged warm builds should skip the VM frontend work and converge toward the two lowering passes. Check a source edit, package change, and flavor change all invalidate correctly. |
| 2 | Compile both frontend flavors from shared flavor-independent work. Resolve packages once and reuse the parsed modules, interfaces, canonical declarations, and inferred types; retain separate flavor-dependent emission and debugger metadata. Avoid blindly parallelizing both full builds, which could increase peak RSS. | Compare the first and second dependency times and retained memory while confirming both HTML variants work. |
| 3 | Reduce VM frame/list allocation and repeated CFG reachability work. Use the `InvokeStackFrame`, `InvokeTemplateDirectly`, and `CanReach` sites as starting points. Measure frame lifetimes, non-escaping temporary buffers, and how many identical reachability queries occur before choosing reuse or memoization. | Repeat allocation attribution and compare cold wall time and RSS; check output and preserve VM semantics. |
| 4 | Profile the Elm compiler by phase and measure cache retention. For example, [dependency emission computes local reachability repeatedly to find recursive components](https://github.com/pine-vm/pine/blob/b06a6404c1685b673123fd9717eeffb828345630/implement/elm-in-elm/elm-make-ecmascript/src/ElmMake/DependencyGraph.elm#L98-L132); try computing components once if Elm-level profiling confirms it matters. Compare a bounded invocation cache to the release cache and take a heap snapshot after the first flavor to see what the second retains or reuses. | Quantify work by Elm compiler pass, cache hits, and live bytes, rather than inferring a leak from allocation traffic. |
| 5 | Isolate first-call costs: time `PrepareVmFunction`, lazy VM body/CFG compilation, and evaluation separately. Try embedding a precompiled frontend compiler environment if bootstrap is material, without assuming that it accounts for the entire first/second-request gap. | Measure first frontend request time with empty and warm package caches. Check that release startup does not foot the cost for commands that do not compile Elm. |

### Measurement method

- Each invocation was a fresh process, from a fresh output directory and against the same local input directory. Both releases ran serially with their own `HOME`, `XDG_CACHE_HOME`, `XDG_STATE_HOME`, and `ELM_HOME`. Warm runs reused the same version's caches after a successful build of these exact inputs; cold runs used fresh directories. The OS page cache was not cleared. Cold builds include network dependency setup and are not an offline compiler benchmark.
- `/usr/bin/time -v` measured end-to-end wall time, user and system CPU time, and peak RSS. Peak RSS is the high-water mark reported for the command, not managed heap size or a sum of concurrent processes. Pine's `compilationIterationsReports` separately measured initial lowering, the two `ElmMake` dependency requests in report order, and final lowering.
- Heap attribution used separate warm launches with `dotnet-trace` 10.0.750501, `--profile gc-verbose,dotnet-sampled-thread-time --buffersize 512`. A .NET startup hook in Pine recorded `GC.GetTotalAllocatedBytes(precise: true)`, `GC.CollectionCount(0..2)`, and `GC.GetGCMemoryInfo()` at exit. TraceEvent attributed `GCAllocationTick.AllocationAmount64` to the sampled type and resolved stack. These weights are estimates, not exact per-object counts or retained sizes. The exact allocation total is managed allocation traffic over the entire Pine invocation, not peak memory. It excludes any native Elm child, and the timed warm baseline normally bypasses that child with its disk result cache.

To reproduce a warm series on Linux, first build once per release with its own environment, then repeat from separate output directories without clearing those caches. For a cold run, change the cache root to an unused directory:

```bash
# Set these to absolute paths; use a different cache root for each binary.
mkdir -p "$cache_root" "$run_dir"
cd "$run_dir"
export HOME="$cache_root" ELM_HOME="$cache_root/.elm"
export XDG_CACHE_HOME="$cache_root/.cache" XDG_STATE_HOME="$cache_root/.local/state"
LC_ALL=C /usr/bin/time -v -o metrics "$pine" compile "$app" > build.log 2>&1
```

In the timed runs, do not enable tracing or the allocation hook. Collect an attribution trace separately with `dotnet-trace collect --show-child-io --profile gc-verbose,dotnet-sampled-thread-time --buffersize 512 -o compile.nettrace -- "$pine" compile "$app"` under the same cache setup.

## Migration guide

1. In `implement/alternate-ui/source/src/CompilationInterface/GenerateJsonConverters.elm`, give the three handwritten imports distinct qualifiers. Update the type signatures and placeholder bodies in **that module only**, keeping the four converter names and wire types unchanged:

   ```diff
   -import InterfaceToFrontendClient
   -import Json.Decode
   -import Json.Encode
   +import InterfaceToFrontendClient as Client
   +import Json.Decode as Decode
   +import Json.Encode as Encode
   ```

   Change all references in the module from `InterfaceToFrontendClient.` to `Client.`, `Json.Decode.` to `Decode.`, and `Json.Encode.` to `Encode.`. For example, `jsonDecodeRequestFromFrontendClient : Json.Decode.Decoder InterfaceToFrontendClient.RequestFromClient` becomes `jsonDecodeRequestFromFrontendClient : Decode.Decoder Client.RequestFromClient`, and its placeholder becomes `Decode.fail "The compiler replaces this function."`. Pine still replaces the placeholder bodies; do not check in generated modules or edit a generated ZIP.

   The [JSON interface generator](https://github.com/pine-vm/pine/blob/b06a6404c1685b673123fd9717eeffb828345630/implement/elm-in-elm/src/CompileElmApp.elm#L843-L912) adds unaliased imports for `InterfaceToFrontendClient`, `Json.Decode`, and `Json.Encode` even when they're already in this source module. The old native frontend compiler accepted those repeated imports. The [0.6.0 frontend compiler resolves qualified references against the visible import qualifier](https://github.com/pine-vm/pine/blob/b06a6404c1685b673123fd9717eeffb828345630/implement/elm-in-elm/elm-make-ecmascript/src/ElmMake/Canonicalize.elm#L414-L447); the aliases make the handwritten references unambiguous without changing their meaning.

2. In `implement/alternate-ui/source/src/EveOnline/MemoryReading.elm`, keep the public `uiTreeNodeDecoder` value, but move its existing `Json.Decode.map5` body into a unit-taking function:

   ```elm
   uiTreeNodeDecoder : Json.Decode.Decoder UITreeNode
   uiTreeNodeDecoder =
       decodeUITreeNode ()


   decodeUITreeNode : () -> Json.Decode.Decoder UITreeNode
   decodeUITreeNode () =
       -- Move the existing Json.Decode.map5 expression here.
   ```

   In that body, replace `Json.Decode.lazy (\_ -> uiTreeNodeDecoder)` with `Json.Decode.lazy decodeUITreeNode`. Change nothing else in the decoder. Aliasing the imports alone exposes `RecursiveValueInitialization` in both frontend builds. The [0.6.0 dependency graph](https://github.com/pine-vm/pine/blob/b06a6404c1685b673123fd9717eeffb828345630/implement/elm-in-elm/elm-make-ecmascript/src/ElmMake/DependencyGraph.elm#L47-L85) rejects recursive groups containing eager value declarations, even though Elm 0.19.1 permits this value's delayed self-reference. Only the helper function is now recursive, and decoding children is still lazy.

3. Replace the old Pine download in the Sanderling README or CI setup with the appropriate [0.6.0 release asset](https://github.com/pine-vm/pine/releases/tag/v0.6.0) (for Windows x64, `pine-bin-v0.6.0-win-x64.zip`). Extract to a new directory and use the explicit executable path or update `PATH`. `pine --version` should report `pine 0.6.0`. The new bundle includes .NET; the old README's separate .NET 9 installation step does not apply to the bundled release.
4. From `implement/alternate-ui`, build and smoke-test with that executable. Keep the existing backend entry point, both `ElmMake` output declarations, the `elm.json` dependency pins, and the `SourceFiles` interface. On PowerShell:

   ```powershell
   $pine = 'C:\tools\pine-0.6.0\pine.exe'
   & $pine --version
   & $pine compile ./source
   & $pine run-server --admin-urls=http://127.0.0.1:4000 --public-urls=http://127.0.0.1:8080 --deploy=./source
   ```

   Check for a new `pine-tool/report/*_compile.json` with a non-null `compiledCompositionId` and no `compilationErrors` or `compilationException`, and verify that the corresponding ZIP exists. Use a fresh output directory for automated checks so stale ZIPs cannot mask failure. Visit `/` and `/with-inspector`, then try loading a saved reading. Test live-client integration separately on the supported Windows host. `run-alternate-ui.ps1` can keep its existing command if `pine` resolves to the new executable; if documenting GitHub deployment, point `--deploy` at the migrated Sanderling commit instead of the old example URL. The documented setup is non-persistent; if you use a process store of your own, back it up and test against a copy before upgrading.

On Linux, `pine run-server --deploy=<migrated-source>` on 0.6.0 started with both listeners bound to loopback. `/` and `/with-inspector` returned HTTP 200 with distinct HTML/JavaScript payloads (528,458 and 677,720 bytes); both served scripts passed `node --check`. This did not exercise a browser session, a Windows deployment, or a live EVE client.

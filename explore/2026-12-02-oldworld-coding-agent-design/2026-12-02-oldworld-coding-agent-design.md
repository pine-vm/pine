# 2026-12-02 Oldworld Coding Agent Design

## Context

We expect that for the foreseeable future, more than one percent of software development tasks in the Pine project will not fit in [fastworld](./../2026-11-22-context-and-direction-for-runtime-optimization-in-pine.md). We use tools like `dotnet-trace` and `dotnet-counters` to predict runtime performance and approximate performance impact of edits in the implementation.

The closest alternative we immagine at the moment, is using a WASM interpreter that counts operations on a level low enough to sufficiently approximate runtime expenses. For now we expect to continue using dotnet tools for performance profiling for another year.

For software development tasks that do not fit in fastworld yet, we use an oldschool setup where the coding agent uses tools with side-effects and spawns these in new OS-processes. We had been using GitHub Copilot for these tasks for the last 19 months.

For most of that time, it reused GitHub Action VMs to run the side-effecty parts in, and they recently introduced a new "Cloud" environment flavor.
GitHub Cloud agent was a good start. Its missing a lot of functionality, for example around inspection and exports, but it managed to build a lot of useful stuff.
We ran into the limits of the standard machines of GitHub Cloud agent, only 8 GB RAM and 2 CPU cores. We saw frequent OOM crashes causing more turns for retries by GitHub copilot. To fix this bottleneck, we rented a server at Hetzer with more than 4 times the capacity.
GitHub promotes functionality to use a remote machine like this with GitHub cloud agent.
We tested that claim with the Ubuntu 26 compute worker host, using GitHub Copilot CLI 1.0.119-4 there.
However, with this setup GitHub failed to start any session via the standard Web GUI:

> Agent startup did not finish
> Startup recovery expired. Restart startup to try again.
> RPC error -32602: invalid params: sealed value must bind this connection's challenge in ctx.connection ({ challenge, nonce, issuedAt }); read the challenge from the handshake result's _meta and seal again

The Copilot log on the compute worker showed the following new log entries:

```
2026-12-02T08:37:43.231Z [INFO] [rust:copilotd::subscribers] relay lane opened {"spawn_request_id":"9133b24b-ed57-53b6-84a0-f0a376b3a708","client_id":"f5988082-9c18-4b3e-a23b-e3c676dbf10d"}
2026-12-02T08:37:43.951Z [INFO] [rust:copilot_ahp_engine::host::connection] client initialized {"conn_id":3,"client_id":"f5988082-9c18-4b3e-a23b-e3c676dbf10d","protocol_version":"1.0.0","client_name":"<unset>","client_version":"<unset>","client_title":"<unset>","passive":false,"multiplayer":false,"actor_bound":false}
```

## Intuitive Design

### Compute Worker

The compute worker only exists this way because the oldworld process relies on tools with side-effects in the form of executable binaries.
The old tools depend on a file system, and the old process depends on mutating file system state that is then observed as hidden input by future tool calls. It also may depend on other side-effects like time sources or network.

The compute worker:

+ Provides a mutable file system for a coding session.
+ Is disposable and does not own any project state.
+ Does not know anything about Git or repositories.
+ The compute worker and tool-execution container never receives or can retrieve Git, model API, or publishing credentials

We assume a docker container should be a good fit, also because existing tooling to compose images to initialize such containers.

### Controller

The durable state is owned by a node we currently call the 'Controller'. In some projects, it will propagate changes to git repositories, local and remote.

The controller holds credentials and implements calls to external APIs like:

+ Reading or updating remote repositories.
+ Web search that might be exposed to the coding agent as tool.
+ Language model APIs.

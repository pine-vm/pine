Pine is the cross-platform Elm runtime environment.
It's built on .NET and runs on Linux, Windows, and macOS.

## Local storage

| Platform | Rebuildable cache | Local state |
| --- | --- | --- |
| Linux | `$XDG_CACHE_HOME/pine`, default `~/.cache/pine` | `$XDG_STATE_HOME/pine`, default `~/.local/state/pine` |
| macOS | `~/Library/Caches/Pine` | `~/Library/Application Support/Pine` |
| Windows | `%LOCALAPPDATA%\pine\.cache` | `%LOCALAPPDATA%\pine` |

On Linux, empty or relative XDG paths use the defaults.

## Capture a screenshot

```shell
pine screenshot Main.html --output screenshot.png
```

The screenshot command renders HTML, SVG or an Elm entry point in Chromium.
It requires Docker. The Chromium container image is separate from the Playwright driver.

When the driver is missing, Pine downloads the matching Microsoft.Playwright package
from NuGet on the first screenshot (about 231 MiB). Pine checks the SHA-512 digest
before extracting the JavaScript package and the Node executable for this platform.
The driver stays under `playwright/<version>/<platform>` in the cache listed above.
Subsequent screenshots can reuse it offline if Docker already has the browser image.

For an offline installation, set `PLAYWRIGHT_DRIVER_SEARCH_PATH` to the absolute path
of a directory **containing** the matching `.playwright` folder, including its
`node` and `package` subdirectories. This setting takes precedence over a driver
beside the executable and over Pine's cache.

## Inspect an SSH worker

```shell
pine ssh info --hostname worker.example --username oldworld
```

Pine uses OpenSSH's `ssh-keygen` to find keys in the user's `~/.ssh/known_hosts`.
A matching key is accepted silently; mismatched or revoked keys are rejected.
Pine checks individual keys, not `@cert-authority` records. For an unknown host,
Pine shows the fingerprint and asks for confirmation before authenticating.
This trusts the key for the current connection without changing `known_hosts`.
Non-interactive runs need a known key or an explicit `--host-key-sha256` pin.

Verify the fingerprint independently, for example on a trusted Ubuntu console
with `ssh-keygen -lf /etc/ssh/ssh_host_ed25519_key.pub` for an Ed25519 host key.
Use `--host-key-sha256 SHA256:YOUR_VERIFIED_FINGERPRINT` to check only that pin,
or `--port` for a nonstandard port.

The command uses SSH password authentication. Omit `--password` to use the
hidden prompt or set `PINE_SSH_PASSWORD` from a secret store for automation.
Passing `--password` directly may expose it in shell history or process listings.

The probes report OS, CPU, memory, disk, uptime, and Docker client and Engine
versions. Docker not being on `PATH` is reported without failing the command;
an installed client that can't reach its Engine is reported as a failed probe.
The command doesn't install updates or otherwise modify the host.

## Pine Sessions

`pine sessions serve` starts a loopback GUI and HTTP API for starting sessions,
observing them as they run, and reopening past journals and artifacts.
The session list and active timeline long-poll for changes for up to ten seconds
per request; the timeline stops polling when the session finishes.
The first supported session type is a coding task on a Docker worker. The
server starts without contacting any worker. On each session, supply that
worker's hostname, SSH username, and password. Pine uses SSH on port 22.

Use a dedicated Ubuntu worker. The account needs access to a running Docker
daemon or permission to use `sudo` (passwordless or with the SSH password)
for provisioning. On first use, Pine installs Ubuntu's `docker.io` if
necessary, starts `docker.service`, and builds `pine-profiling:local` if the
tag is absent. The worker needs package, image registry, and NuGet access
for first-time setup. Pine doesn't restart a running daemon or open a Docker
port. Container operations still use Docker Engine HTTP (v1.44), through SSH
to the worker's local Docker socket. Session containers have no network or
host mounts.

The server can start without model credentials. To use the default OpenAI
target (`https://api.openai.com/v1/` with `gpt-5-mini`), set `OPENAI_API_KEY` on
the controller. To check an endpoint and model using only a synthetic prompt,
without connecting to a worker, run:

```shell
pine sessions check-model --model gpt-5-mini
```

For a custom target, supply `check-model --model-endpoint <url> --model <id>`;
use `PINE_MODEL_API_KEY` for the custom endpoint's key.

Then start the controller:

```shell
pine sessions serve
```

`serve` has no model or endpoint options. Each LLM call specifies its target.
The coding loop uses the session's endpoint/model pair, or the OpenAI default
if you leave both blank. To select a different OpenAI model, enter its model ID
and leave the endpoint blank. For a custom provider, supply its endpoint URL
and a model ID it offers. If needed, supply that endpoint's API
key in the session request. Pine does not send `OPENAI_API_KEY` to custom
endpoints or store endpoint keys in the journal. Use a provider approved to
receive your code and tool results.

The model fields suggest `gpt-6.2-sol` for OpenAI. You can still type another
model ID.

Use **Manage connections** to save an SSH worker or model provider independently
of a session. New model profiles start with the official OpenAI endpoint. Pick
an endpoint from an existing provider profile or enter a custom URL; selecting
an endpoint does not copy that profile's credentials. **Test** works before
saving: the SSH test verifies the host key
and runs `true`, and the model test lists model IDs when supported and sends a
synthetic Responses API request if you select a model. Neither creates a session
or provisions a worker. For an unknown SSH host, independently verify the
displayed fingerprint before using it. A changed known key is rejected.

Profile metadata lives under `connections` in Pine's local data directory.
Saved passwords and keys use Windows Credential Manager on Windows; use a
credential environment variable reference on other controller platforms or
headless systems. Credentials are never returned by the profile API. Test a
saved profile without edits to record its test status; changing connection
settings or credentials marks the previous result stale. A changed host or
endpoint cannot reuse the prior saved credential. The session form can select
profiles or still accept one-off connections, and the journal records profile
IDs and the effective non-secret settings. See [sessions.http](sessions.http).

Open `http://127.0.0.1:5179`. A worker that isn't in the controller's OpenSSH
`known_hosts` pauses the session until you verify the displayed fingerprint
against the worker console and confirm it. A known host with a mismatched
key is rejected. Confirmation applies only to that session. Worker
connection and setup failures appear in that session's journal; other
sessions remain available. Worker passwords are not stored in journals.
Supply workspace inputs per session in the GUI or over HTTP, not on the
command line:

- Start Pine with one `--workspace-root <directory>` per allowed root. **Git
  commit** is the default workspace source when roots are configured. Select
  a root and a discovered repository. The picker starts at the current
  branch's HEAD, shows ten commits initially with short SHAs and subjects,
  and orders the remaining entries by commit time. Load more on demand or
  enter a full SHA-1 or SHA-256 commit ID. Pine reads Git objects directly, so untracked
  files, local edits, and locked working files do not affect the snapshot.
  Symlinks and submodules are skipped; the snapshot does not contain Git
  history or executable mode bits.
- Choose **Current directory contents** to copy an allowed root or
  subdirectory instead. Pine excludes `.git`, symbolic links, and junctions.
  Use only directories you intend to share with the worker.
- Choose just one tree source: a commit, local directory, stored snapshot,
  or tar upload. Any of them can still be overlaid on a supplied Git bundle.
- `POST /api/workspaces/snapshots` accepts an uncompressed directory-relative
  tar (`application/x-tar`), for example `tar -cf workspace.tar -C checkout .`.
  The snapshot stores regular files and directories, excludes `.git`, rejects
  links, and does not preserve executable mode bits.
- `POST /api/workspaces/git-bundles` accepts a trusted Git bundle
  (`application/octet-stream`) created with `git bundle create path/to/source.bundle HEAD`.
  Pine reads self-contained SHA-1 (v2 or v3) and SHA-256 (v3) bundles in process.
  The controller sends the worker a detached checkout with the history
  reachable from HEAD, a matching index and no remote. It then overlays any
  snapshot. Files contain raw committed bytes without Git filters or automatic
  line-ending conversion. Pine leaves submodules uninitialized.
  The bundle, decoded object data and checkout each have a 512 MiB limit.
  Pine accepts up to one million objects and one million tree entries, with a
  1 MiB header limit. Incremental bundles require a base repository and are
  unsupported for an empty worker.
- Pass the returned hashes as `snapshotHash` and/or `gitBundleHash` to
  `POST /api/sessions`. Omit both to start with an empty workspace.

Pine can initialize and patch a workspace without a Git executable on the
controller or worker. The agent's `apply_patch` tool accepts UTF-8 unified
diffs with exact line positions for regular files. Use `a/` and `b/` path
prefixes and `/dev/null` for additions and deletions. It checks all hunks
before writing. Git binary patches, rename-only diffs and edits through
symbolic links are unsupported.

Attachments are independent of session creation. Send bytes to
`POST /api/attachments` with their `Content-Type`, and optionally pass
`originalFilename`, `source=upload|drop|paste`, and a `sessionId` for a
session-scoped upload. The controller stores the bytes in the shared object
store and records each upload separately, even for identical content. List
uploads with `GET /api/attachments`, filtering by `sessionId`, `globalOnly=true`,
or `source`. Origin describes where the upload happened; it does not prevent
reuse in another session.

Pass the returned IDs as `attachmentIds` alongside the initial `task`, or
send `{ "task": "...", "attachmentIds": [...] }` to
`POST /api/sessions/{id}/tasks`. Follow-up tasks run in submission order after
the current task, in the same workspace and conversation. Once the queue
drains, the session finishes and no longer accepts tasks. Referenced PNG,
JPEG, WebP, and GIF images are sent to the configured model as image inputs;
other files are available through the agent's `read_attachment` tool.
Uploads are limited to 8 MiB each and tasks to eight references, with a
combined 16 MiB limit for inline images. Upload only material you intend
the selected provider to see if you later attach it to a task.

See [sessions.http](sessions.http) for example requests. Raw SSH session execution
is not implemented.

For a profiling smoke test with the auto-built image, start an empty workspace
and ask the agent to run `dotnet-trace collect --output /artifacts/smoke.nettrace
-- dotnet /opt/smoke/bin/Release/net10.0/Smoke.dll` and export `smoke.nettrace`.
Verify that the download still works after the journal reports container removal.

While a session has a live Docker container, `GET /api/sessions/{id}/processes`
returns Docker's full process table, including the container supervisor. Use
`POST /api/sessions/{id}/snapshots` with `{}` for `/workspace`, or supply
`path` for a directory (relative to `/workspace` or absolute inside the
container). The controller pauses the container while checking for workload
processes and copying files. It returns `409` if a tool is active or background
processes remain. The returned `Location` downloads the stored tar even after
the session ends. Final workspace export stops the container before copying it,
so no processes are still writing during capture. Snapshots include regular
files and directories, not Git metadata, links, or special files, and are
limited to 512 MiB of file contents.

The controller stores session journals and their content-addressed objects
under `sessions/v1` in local state, not in the cache. Each new attempt gets a
UTC timestamp-prefixed directory under `sessions/v1/journals` containing
`journal.jsonl`. The terminal prints the session ID and journal path before
validation or worker setup. The session list includes failed attempts, including
input validation and workspace upload failures. The journal captures the submitted
intent and selected file metadata, but not SSH passwords or model API keys.
Objects include snapshots,
output, profiles, and model payloads. Treat both as sensitive; do not put secrets
in tasks, workspaces, or command arguments. The GUI shows recorded events and
output previews and lets you download full outputs and the final workspace.

Before upgrading, stop any older sessions controller. On first startup, Pine
copies journals and objects from the former cache into local state and leaves
the originals untouched. After checking that past sessions and artifacts open,
you can remove the old session files from the cache. Clearing the cache no
longer removes migrated or new sessions.

Sessions have a four-hour limit. If the controller dies, the container's
main process exits on its own deadline; an operator must remove the leftover
stopped container. Object-store garbage collection is not implemented.

## Resources

+ Website: <https://pine.build>
+ Source repository: <https://github.com/pine-vm/pine>
+ Issue tracker: <https://github.com/pine-vm/pine/issues>
+ Community dicsussions: <https://github.com/pine-vm/pine/discussions>

# GitCore follow-up for Pine

[GitCore 0.2.9](https://www.nuget.org/packages/GitCore/0.2.9) handles Pine's
offline SHA-1 and SHA-256 repositories, filtered tree walks, blob size
accounting and bounded pack decoding. Pine uses these APIs in
[GitCommitTree](pine/Pine/GitCommitTree.cs) and
[AgentGitBundle](pine/CLI/Agent/AgentGitBundle.cs). The remaining work below
would let other consumers share parts of the worker implementation.

## Bundle import and history selection

Pine receives a trusted, self-contained bundle and prepares a fresh Linux
worker. A user can upload a bundle with multiple refs. Only the history
reachable from the advertised HEAD belongs on the worker.

* A bundle reader could return a typed header, ref names as bytes, native
  object IDs, prerequisites, capabilities and the exact offset of the pack.
  Enforce a caller-supplied header bound before scanning or allocating. Support
  v2 and v3, reject duplicate or conflicting format declarations, and surface
  unknown mandatory capabilities. Pine requires exactly one HEAD and rejects
  prerequisites. Other consumers may want an explicitly supplied base store.
* Keep object decoding separate from history selection. A valid pack can
  omit a parent or include unrelated refs. A reachable object may even use an
  unrelated object as a delta base. Check type and presence of every required
  commit, tree and blob. Traverse all parents, deduplicate by native ID and
  leave gitlinks to the submodule's own repository. A reader for the tree
  and parent headers alone would avoid decoding messages and converting
  historical timestamps just to walk the graph.
* Pine sets 512 MiB limits on input, cumulative decoded data and checkout
  bytes separately. It caps pack objects and visited checkout entries at one
  million each. These bounds do not cap peak memory. Input, decoded objects,
  the index and output buffers may coexist. For larger imports, support
  seekable caller-owned storage, cancellation during inflation and traversal,
  and cleanup of staged output on failure. A destination authorized to see
  everything could reuse a verified pack and generated index. A destination
  authorized for only one ref needs a self-contained export of that closure.

## Detached checkout in an empty destination

Pine writes loose objects, a detached HEAD, inert configuration, an empty
refs directory, and a stage-zero v2 index. A reusable index writer should
accept raw path bytes, Git modes and format-specific IDs. Sort by unsigned
path bytes, account for the native ID width in padding and checksums, and
allow empty stat data. Derive the index from the commit before overlaying
any caller-supplied edits. Expose file data and modes through a sink. Pine
can own path and symlink policy, tar encoding, Docker upload, ownership
and removal of failed workers. No hooks, filters or remotes are needed.

The [agent tests](Pine.IntegrationTests/CLI/AgentSessionTests.cs) exercise
bundles made by Git in both formats. Acceptance checks include a clean
`git status --porcelain`, `git fsck --full`, readable parent contents,
executable modes, omitted unrelated history and rejection of corrupt packs.
Additional upstream fixtures should cover merge parents, raw non-UTF-8
names, very long paths, missing history and cancellation at each phase.

## Unified text diffs

[AgentPatch](pine/CLI/Agent/AgentPatch.cs) also operates on plain directories.
It parses UTF-8 unified diffs, checks exact hunk locations and returns changes
for prevalidated regular files. A separate optional diff API could expose a
pure edit plan with old and new bytes, modes and per-hunk diagnostics.
Preserve final-newline markers and line endings. Make any context relocation,
renames, quoted paths and binary patches explicit capabilities. The caller
must validate paths against its own filesystem and serialize writes. Docker
archive upload and deletion are separate operations, so validating every hunk
before upload cannot guarantee rollback after a transport failure.

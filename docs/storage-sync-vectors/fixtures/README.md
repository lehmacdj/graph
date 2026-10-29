# Cross-implementation database fixtures

Graph directories (a `graph.sqlite3` and its `blobs/`) that one implementation of [the spec](../../storage-sync.md) wrote, for the other's unit tests to open. The shared vectors in [`vectors.json`](../vectors.json) pin the bytes of operations and segments; these pin the databases: the schema, the rows each implementation writes and how the other reads, uploads, writes and renumbers them. `scripts/sync-e2e.sh` checks the same through running programs; these run in the unit tests of each side, without the other's toolchain.

They are here, next to the shared vectors, because both implementations' tests load them and neither owns them: GraphKit's tests find them from `#filePath`, the CLI's from its directory (`../docs/storage-sync-vectors/fixtures`), as they find `vectors.json`.

## Contents

`ge/`, written by `ge` (with `generate-ge.sh`) and opened by GraphKit's tests (`Nodal/GraphKit/Tests/GraphSyncTests/GeFixtureTests.swift`):

- `local`: a local graph: edges, data, a removed edge (a tombstone), and the labels `café` precomposed and with a combining accent, which are two labels.
- `synced`: a synced graph (switched by `ge sync add`, so graph-syncd wrote its seed operation) whose operations all wait to be uploaded: the switch's seed operation, edges, data set and set again with `vi`, a removed edge, and a node deleted with its data (`rmnf`).
- `uploaded`: a synced graph whose first operations the engine uploaded (`uploaded_seq`, `cut_seq`), keeping the row of the last of them as one it decoded only in part; the operations after them remove tags of an uploaded operation and of their own, and set data.
- `new-identity`: a copy of `uploaded` after `ge` took a new identity in it (a command that may write, `mk c`, on the copy): the operations above `uploaded_seq` renumbered from 1 under a new device id, the tags they created rewritten in `edge`, `node`, `tombstone` and `data`, the kept row left as it was.
- `wants`: a synced graph with `blob_want` rows of each reason: the app keeps every blob downloaded (`meta.pin_all`, bit 2) and pinned one singly (bit 1); `ge` then read data whose blob isn't on the device, which it wanted (bit 4) from an engine that stopped, or recorded an error, before it downloaded anything; and it read data whose blob is there, which it didn't want.

`ge` can't upload, receive or pin, so where a scenario needs that, the script does with `sqlite3` what the engine or the app does (as the CLI's own tests do): it records the upload and deletes the uploaded rows, writes the pins as GraphKit's `setPinAll` and `want(pinned:)` do, moves blob files away (as if they were evicted), and holds the engine lock while `ge` waits for a blob.

`graphkit/`, written by GraphKit (with `generate-graphkit.sh`) and opened by the CLI's tests (`cli/src/DAL/SQLite/FixturesSpec.hs`):

- `synced`: the database of a device A whose engine synced with four other devices through an in-memory remote, with a manual clock. It applied B's edges (the two `café`s), data (one value set by B and later by A, which wins; one node deleted with its data) and a blob that the remote lost after B uploaded it; D's operation, deferred for clock drift (two minutes ahead) and applied once real time caught up; and E's segment, written by hand: an operation with an action kind that version 1 doesn't know (kept in `op` as decoded in part, its known action applied), an invalid one (applied as nothing, counted in `invalid_ops`, with a notice), one of format version 2 and one behind it (both deferred). C's operation, an hour ahead, stays deferred. A uploaded its first operations (`uploaded_seq`, `cut_seq`, `uploaded_key`) and has three more to upload, measured a clock offset of 45 seconds, keeps every blob downloaded (`pin_all`), pinned one singly, and failed to download the lost blob, which a client wants.
- `new-identity`: a copy of `synced` after GraphKit took a new identity in it (opening the copy).

## Using them

A test copies a fixture before it opens it: opening writes (the WAL, the copy marker), and the fixture must stay as it is. The copy's `graph.sqlite3` has another inode than the one the fixture's copy marker records, so the copy is a copy, and takes a new identity before it writes. A test that wants the original rewrites the marker to this machine's and the copy's first (`Fixtures.original` in GraphKit).

Device ids, graph ids, NIDs and timestamps are random or the time of generation, so tests find nodes by the labels of the edges from the origin, and ids by reading them.

## Generating them

Regenerate the fixtures of a side when its format or its writer changes (then run both sides' tests):

```
docs/storage-sync-vectors/fixtures/generate-ge.sh
docs/storage-sync-vectors/fixtures/generate-graphkit.sh
```

`generate-ge.sh` builds `ge` with stack unless `$GE` names a built one (concurrent stack builds deadlock, so run it under the lock other builds take, or give it `$GE`), and `graph-syncd` with xcodebuild unless `$GRAPH_SYNCD` names the executable in a built `graph-syncd.app`: graphs become synced as users make them so, with `ge sync add` (with a configuration file in its working directory, and no service running), so the seed operations of the synced fixtures are graph-syncd's and every operation after them is `ge`'s. It needs `sqlite3`, `lockf` and `notifyutil` (macOS). Both run outside the Claude Code sandbox. `generate-graphkit.sh` runs the Swift test suite `GraphKitFixtureGeneration` (`Nodal/GraphKit/Tests/GraphSyncTests/GraphKitFixtureGeneration.swift`, skipped unless `GRAPHKIT_FIXTURES_OUT` names where to write), building with SwiftPM into `$GRAPHKIT_FIXTURES_BUILD` (by default under `$TMPDIR`). Both work in a new directory under `$TMPDIR`, which they print, and move the previous fixtures there.

Each database is written as one file (`VACUUM INTO`, so no `-wal` or `-shm`), in rollback mode with pages of 512 bytes (`common.sh`), which keeps a fixture near 20 KB; both implementations switch it to WAL when they open it. The rows, the schema and `user_version` are as the program wrote them. Don't edit the fixtures by hand; change the scripts.

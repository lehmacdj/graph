# GraphKit

The Swift implementation of SQLite graphs, shared by the Nodal app (iOS 26, Mac Catalyst) and the macOS sync service `graph-syncd`. Swift 6 language mode; no third-party dependencies.

Nothing syncs now. The modules for [the design to build](../../docs/storage-sync-next.md) are `GraphEncryption`, `GraphLog` and `GraphLogStore`. Nodal opens graphs of `GraphLogStore`'s format, which `ge --new --sqlite` creates too, but creates them only with the launch arguments `-createsLogGraphs YES`. The prototype of syncing (designed in `docs/storage-sync.md`, now only in the history) was removed; commit 809106c0 is the last one with its engine, its operation format, its recovery commands and their tests. What stays of it is the local store that Nodal still creates graphs with, until `GraphLogStore` takes its place, and code that the new engine can build on.

## Modules

- **`CBLAKE3`**: the official BLAKE3 C implementation, vendored unmodified (portable and NEON back ends; see `Sources/CBLAKE3/VENDORED.md`).
- **`GraphStore`**: everything local to a device.
  - `BLAKE3`, `CBOR` (any well-formed item in the deterministic encoding), `HLC`, the identifiers, `ActionTag` and `OperationID`. The new modules use these too, except for `BLAKE3`.
  - `GraphStore`, an actor over one local graph directory (`graph.sqlite3` + `blobs/`) with schema version 1. It is temporary, until Nodal uses `GraphLogStore`. Reads (`node(_:)`, `edges()`, `dataState(of:)`, `maintenance()`, …) and write transactions (`write { tx in … }` and conveniences such as `insertEdge`, `removeEdge`, `createNode`, `deleteNode`, `setData`; `insertEdge` and `addNode` always add with a fresh tag, `ensureEdge` and `ensureNode` only when the fact is missing). Every write transaction checks the schema version and `meta.maintenance` after `BEGIN IMMEDIATE`, and reads the device id again. A graph that the prototype synced is refused (`prototype-synced-graph`).
  - Copies: opening compares `meta.copy_marker` (`MachineIdentity` plus the database's inode), and a copy takes a new device id. While `maintenance` is set the check waits, and the first write after it is clear checks. `GraphStore.open(at:readOnly: true)` never writes at all. The machine identifier is injectable through `GraphStore.Options.machineID`.
  - Text is compared exactly: `GraphEdge` equality, hashing and order use code points, `CBOR` equality uses encodings, and text is bound to SQLite with its byte length.
  - `changes()`: an `AsyncStream<GraphChange>` of commits in this process (with the nodes they touched) and of commits by other processes (`.external`), from the Darwin notification `io.github.lehmacdj.graph.changed` and `PRAGMA data_version`.
  - `BlobStore` (content-addressed files, `F_FULLFSYNC` before the rename; damaged files count as absent), `EngineLock` (the `flock` on `sync.lock` that elects the one sync engine; unused until there is one), `DarwinNotification`.
- **`GraphEncryption`**: the encryption layer of the design to build ([`docs/storage-sync-next/encryption.md`](../../docs/storage-sync-next/encryption.md)), with CryptoKit. Nothing uses it yet.
  - `GraphKey` and its key code, `GraphKeys` (a graph's key with the keys and key id derived from it), `ObjectName` (names under `<prefix>/<graph id hex>/`), `ContentTagger` and `blobTag`.
  - `EnvelopeSealer` and `EnvelopeOpener`, which seal and open an object chunk by chunk, and `GraphKeys.seal` and `open` for small ones. An object that a reader must refuse throws `JunkObject`.
  - It checks that content belongs under its name. The rest of a segment's, status's, directory's or snapshot's checks belong to their own decoders.
- **`GraphLog`**: the operations and segments of the design to build ([`docs/storage-sync-next/operations.md`](../../docs/storage-sync-next/operations.md)). Nothing uses it yet.
  - `LogOperation` and `LogAction` with their encoding, which refuses what a writer must not write, and `LogAction.divided()`, which divides a removal of too many tags.
  - `LogOperation.read`, which says whether an operation is valid, waits for an upgrade, is invalid or has no identity, and `LogSegment.read`. Both read a `ByteSource` (a file, say) one item at a time, holding at most the item cap of 4 MiB − 64 KiB. Actions and operations are handed out before the verdict on the whole is known, so apply them in a second pass.
- **`GraphLogStore`**: the local store of the design to build ([`docs/storage-sync-next/local-database.md`](../../docs/storage-sync-next/local-database.md)). Its schema is version 2 and the prototype's is 1, so each store refuses the other's databases. `rebuildFromLog` makes a local graph's tables again from its log; no program calls it yet.
  - `LogStore`, an actor over one graph directory: `write { change in … }` writes one change as one operation in the log (a large one in rows of at most the item cap, announced through `long-write.lock`), and `receive`, `setHead` and `applyWaitingChanges` store and apply other devices' changes. `LogTables` applies both alike.
  - `edit { graph in … }` makes a change as a user does: `GraphEditor` finds or creates the label for a text, keeps the rules of system nodes and of the label index, and writes tags and lists. `ensureSystemNodes` adds the nodes of [`shared/system-nodes.json`](../../shared/README.md) that a graph lacks (the file is compiled into the program, through a symbolic link).
  - `view(of:)` reads a node with its edges, data and times as of one moment. A `GraphLabel` has the kind and texts of a label, the text to show, its place in a listing, and an `identity` that twins share.
  - `changes()` yields when this store or another program has changed the graph.
  - `NodeData` says whether a node has data or versions in conflict, and `ContentStore` keeps the blob files, named by SHA-256.
  - Not built: taking a new device id while changes are pending (such a copy refuses to write), rebuilding, and blob wants and pins.
- **`GraphSync`**: talking to object storage, kept for the new engine. `ObjectStore` protocol, `InMemoryObjectStore` (tests), `FileSystemObjectStore` (a bucket in a local directory, shared between processes; `file:` endpoints), `S3ObjectStore` (S3/R2, path-style, SigV4 via CryptoKit, clock offset from the `Date` header), `SigV4Signer`. The protocol has only unconditional writes, and the new design needs conditional ones that tell "refused" from "outcome unknown".
- **`SyncService`**: the macOS sync service `graph-syncd`, a stub that says `sync-not-available` (its executable target, a one-line `main.swift` in an app-like bundle `graph-syncd.app` that Nodal embeds at `Contents/Helpers`, is in `Nodal.xcodeproj`). The app doesn't register it with launchd, and unregisters one that an earlier build registered. Kept for the new engine: command-line parsing, the configuration file, credentials in the shared data-protection Keychain item (`KeychainCredentialStore.shared`), the launch agent's property list and the `program` link.

SQLite is the system `SQLite3` library: it is on every Apple platform, needs no dependency, and a thin wrapper gives the exact control the spec asks for (`BEGIN IMMEDIATE`, pragmas, one connection per store on the store's own serial executor, so a write waiting on another process's lock never blocks the cooperative thread pool).

## Testing

```
swift test
```

Inside the Claude Code sandbox, SwiftPM's build fails with "Operation not permitted" (it writes through a system temporary-items directory); run it outside the sandbox. The package also builds for iOS: `xcodebuild -scheme GraphKit-Package -destination 'generic/platform=iOS' build`.

The tests include the shared cross-language vectors in `docs/storage-sync-vectors/` (loaded from the repository by path), the official BLAKE3 vectors, the AWS SigV4 test suite, and randomized convergence tests of `GraphLogStore`.

`CompareWithGeTests` makes the same random edits with `ge` and with `GraphEditor` and compares the graphs, on databases that both programs write. It runs only if `GE` names a `ge`, and outside the sandbox: `GE=$(cd ../../cli && stack exec which ge) swift test --filter CompareWithGe` (`GE_SEEDS=100` for more than the usual 4 sequences).

The test of the built `graph-syncd` is in `Nodal.xcodeproj` (target `graph-syncdTests`). Run it with `xcodebuild -project ../Nodal.xcodeproj -scheme graph-syncd -destination 'platform=macOS' test` (outside the sandbox; add `CODE_SIGNING_ALLOWED=NO` where no provisioning profile is available).

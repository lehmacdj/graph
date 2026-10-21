# GraphKit

The Swift implementation of the SQLite storage and sync backend specified in [`docs/storage-sync.md`](../../docs/storage-sync.md), shared by the Nodal app (iOS 26) and the macOS sync service `graph-syncd`. Swift 6 language mode; no third-party dependencies.

## Modules

- **`CBLAKE3`**: the official BLAKE3 C implementation, vendored unmodified (portable and NEON back ends; see `Sources/CBLAKE3/VENDORED.md`).
- **`GraphStore`**: everything local to a device.
  - `BLAKE3`, `CBOR` (any well-formed item in the deterministic encoding; the format itself writes a small subset), `HLC`, `GraphOperation` / `GraphAction` / `ActionTag` and their two-phase codec (`OperationDecodingError.id` names an invalid operation that is applied as an empty one).
  - `GraphStore`, an actor over one graph directory (`graph.sqlite3` + `blobs/`) with schema version 1. Reads (`node(_:)`, `edges()`, `dataState(of:)`, `maintenance()`, …), write transactions (`write { tx in … }` and conveniences such as `insertEdge`, `removeEdge`, `createNode`, `deleteNode`, `setData`; `insertEdge` and `addNode` always add with a fresh tag, `ensureEdge` and `ensureNode` only when the fact is missing), `enableSync()` (writing seed operations of at most 4 MiB each, as many as the graph needs, as re-seeding and joining do too), applying received operations (`applyRemote`), deferral and `retryDeferred()`, rebuilds (`beginRebuild`, `finishRebuild`), re-seeding (`reseed`, then `joinReseeded` and `finishJoining`), sync state, and blob wants (`want`, `fetchBlob`, `setPinAll`). Every write transaction checks the schema version and `meta.maintenance` after `BEGIN IMMEDIATE`, and reads the device id again.
  - One-off diagnostics (a copy detected, data lost before upload, an upgrade needed, join conflicts, invalid operations received) are kept in `sync_state.notices` (`notices()`) until a user dismisses them (`dismissNotices()`), since `last_error` is cleared after every clean pass.
  - Opening writes nothing but a new identity: re-applying kept operations and retrying deferred ones are the engine's (`applyKeptAndDeferredOperations`). `GraphStore.open(at:readOnly: true)` never writes at all (`graph-syncd status`).
  - Copies: opening compares `meta.copy_marker` (`MachineIdentity` plus the database's inode) and a copy takes a new identity (`takeNewIdentity`), renumbering its unuploaded operations by position. While `maintenance` is set the check waits, and the first write after it is clear checks. The machine identifier is injectable through `GraphStore.Options.machineID`.
  - Text is compared exactly: `GraphEdge` equality, hashing and order use code points, `CBOR` equality uses encodings, and text is bound to SQLite with its byte length.
  - `changes()`: an `AsyncStream<GraphChange>` of commits in this process (with the nodes they touched) and of commits by other processes (`.external`), from the Darwin notification `io.github.lehmacdj.graph.changed` and `PRAGMA data_version`.
  - `BlobStore` (content-addressed files, `F_FULLFSYNC` before the rename; damaged files count as absent), `EngineLock` (the `flock` on `sync.lock` that elects the one sync engine), `DarwinNotification`.
- **`GraphSync`**: talking to object storage.
  - `ObjectStore` protocol, `InMemoryObjectStore` (tests), `FileSystemObjectStore` (a bucket in a local directory, shared between processes; `file:` endpoints), `S3ObjectStore` (S3/R2, path-style, SigV4 via CryptoKit, clock offset from the `Date` header), `SigV4Signer`.
  - `Segment` (including `Segment.validated`) and `RemoteLayout` (object keys `<seq end>-<seq start>-<hash>.seg`, and the `start-after` of cursorless discovery).
  - `SyncEngine`, an actor that reconciles: finishes interrupted rebuilds and joins (retrying with backoff, and waiting for the change notification while another program migrates), re-applies kept operations, checks its own remote segments when it starts and before discovery or upload (a crash after uploading, a copy the marker missed, a remote that lost data; discovery never applies own segments outside a rebuild or join, and one above the last own seq is a copy), validates and uploads own operations (cut after 3 s idle, 45 s age, 4 MiB, or `flush()`; each cut committed durably first), downloads new segments (applying them in transactions of bounded work, and skipping invalid ones with a notice), retries deferred operations (each device's next one) at the time they become applicable, and downloads wanted blobs beside its passes, so that uploads, discovery and `flush()` never wait for them (unpinned wants first, the newest first; failed ones with backoff). Work started under one device id records nothing if another program gives the database a new identity meanwhile. Start it with `SyncEngine.startIfLockAvailable` (the app) or `waitForLockAndStart` (the service). Timing goes through an injectable `SyncClock`; tests drive it with `runDueWork()`.
- **`SyncService`**: the macOS sync service `graph-syncd` (its executable target, a one-line `main.swift`, is in `Nodal.xcodeproj`): command-line parsing, the configuration file, credentials in the Keychain, the launch agent's property list and `launchctl`, `status`, `dismiss` (of a graph's notices), and `run`, which starts an engine per configured graph. Everything outside the arguments goes through a `ServiceContext`, so tests touch no real configuration, Keychain or launchd.

SQLite is the system `SQLite3` library: it is on every Apple platform, needs no dependency, and a thin wrapper gives the exact control the spec asks for (`BEGIN IMMEDIATE`, pragmas, one connection per store on the store's own serial executor, so a write waiting on another process's lock never blocks the cooperative thread pool).

## Testing

```
swift test
```

Inside the Claude Code sandbox, SwiftPM's build fails with "Operation not permitted" (it writes through a system temporary-items directory); run it outside the sandbox. The package also builds for iOS: `xcodebuild -scheme GraphKit-Package -destination 'generic/platform=iOS' build`.

The tests include the shared cross-language vectors in `docs/storage-sync-vectors/` (loaded from the repository by path), the official BLAKE3 vectors, the AWS SigV4 test suite, and randomized convergence tests of the merge semantics at the store level and through the sync engine.

The end-to-end test of `graph-syncd` is in `Nodal.xcodeproj` (target `graph-syncdTests`): it runs the built executable as two "devices" sharing a `file:` bucket and checks that edits and blobs cross in both directions, that SIGTERM flushes and stops it, and that a second instance waits for the engine lock. Run it with `xcodebuild -project ../Nodal.xcodeproj -scheme graph-syncd -destination 'platform=macOS' test` (outside the sandbox).

`scripts/sync-e2e.sh` (in the repository root) tests GraphKit together with the CLI: graphs that `ge` creates, imports and edits, synced by two `graph-syncd` processes through a `file:` bucket, including blob downloads that `ge` asks for, concurrent edits, copied graph directories, and (`--large N`) the time it takes to switch and sync a large graph.

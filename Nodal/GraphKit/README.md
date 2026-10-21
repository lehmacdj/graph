# GraphKit

The Swift implementation of the SQLite storage and sync backend specified in [`docs/storage-sync.md`](../../docs/storage-sync.md), shared by the Nodal app (iOS 26) and the macOS sync service `graph-syncd`. Swift 6 language mode; no third-party dependencies.

## Modules

- **`CBLAKE3`**: the official BLAKE3 C implementation, vendored unmodified (portable and NEON back ends; see `Sources/CBLAKE3/VENDORED.md`).
- **`GraphStore`**: everything local to a device.
  - `BLAKE3`, `CBOR` (the strict deterministic subset), `HLC`, `GraphOperation` / `GraphAction` / `ActionTag` and their codec.
  - `GraphStore`, an actor over one graph directory (`graph.sqlite3` + `blobs/`) with schema version 1. Reads (`node(_:)`, `edges()`, `dataState(of:)`, …), write transactions (`write { tx in … }` and conveniences such as `insertEdge`, `removeEdge`, `createNode`, `deleteNode`, `setData`), `enableSync()`, applying received operations (`applyRemote`), deferral and `retryDeferred()`, rebuild steps, re-seeding (`reseed`, `joinReseeded`), sync state, and blob wants (`want`, `fetchBlob`, `setPinAll`).
  - `changes()`: an `AsyncStream<GraphChange>` of commits in this process (with the nodes they touched) and of commits by other processes (`.external`), from the Darwin notification `io.github.lehmacdj.graph.changed` and `PRAGMA data_version`.
  - `BlobStore` (content-addressed files), `EngineLock` (the `flock` on `sync.lock` that elects the one sync engine), `DarwinNotification`.
- **`GraphSync`**: talking to object storage.
  - `ObjectStore` protocol, `InMemoryObjectStore` (tests), `FileSystemObjectStore` (a bucket in a local directory, shared between processes; `file:` endpoints), `S3ObjectStore` (S3/R2, path-style, SigV4 via CryptoKit), `SigV4Signer`.
  - `Segment` and `RemoteLayout` (object keys).
  - `SyncEngine`, an actor that reconciles: uploads own operations (cut after 3 s idle, 45 s age, 4 MiB, or `flush()`), downloads new segments, retries drift-deferred operations at the time they become applicable, and downloads wanted blobs. Start it with `SyncEngine.startIfLockAvailable` (the app) or `waitForLockAndStart` (the service). Timing goes through an injectable `SyncClock`; tests drive it with `runDueWork()`.
- **`SyncService`**: the macOS sync service `graph-syncd` (its executable target, a one-line `main.swift`, is in `Nodal.xcodeproj`): command-line parsing, the configuration file, credentials in the Keychain, the launch agent's property list and `launchctl`, `status`, and `run`, which starts an engine per configured graph. Everything outside the arguments goes through a `ServiceContext`, so tests touch no real configuration, Keychain or launchd.

SQLite is the system `SQLite3` library: it is on every Apple platform, needs no dependency, and a thin wrapper gives the exact control the spec asks for (`BEGIN IMMEDIATE`, pragmas, one connection per store on the store's own serial executor, so a write waiting on another process's lock never blocks the cooperative thread pool).

## Testing

```
swift test
```

Inside the Claude Code sandbox, SwiftPM's build fails with "Operation not permitted" (it writes through a system temporary-items directory); run it outside the sandbox. The package also builds for iOS: `xcodebuild -scheme GraphKit-Package -destination 'generic/platform=iOS' build`.

The tests include the shared cross-language vectors in `docs/storage-sync-vectors/` (loaded from the repository by path), the official BLAKE3 vectors, the AWS SigV4 test suite, and randomized convergence tests of the merge semantics at the store level and through the sync engine.

The end-to-end test of `graph-syncd` is in `Nodal.xcodeproj` (target `graph-syncdTests`): it runs the built executable as two "devices" sharing a `file:` bucket and checks that edits and blobs cross in both directions, that SIGTERM flushes and stops it, and that a second instance waits for the engine lock. Run it with `xcodebuild -project ../Nodal.xcodeproj -scheme graph-syncd -destination 'platform=macOS' test` (outside the sandbox).

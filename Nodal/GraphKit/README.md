# GraphKit

The Swift implementation of SQLite graphs, shared by the Nodal app (iOS 26, Mac Catalyst) and the macOS sync service `graph-syncd`. Swift 6 language mode; no third-party dependencies.

Nothing syncs now. The modules for [the design to build](../../docs/storage-sync-next.md) are `GraphEncryption`, `GraphLog` and `GraphLogStore`. Every SQLite graph that Nodal creates or opens has `GraphLogStore`'s format, which `ge --new --sqlite` creates too. The prototype that the design replaces was removed; commit 809106c0 is the last one with its sync engine, its recovery commands and their tests.

## Modules

- **`GraphStore`**: what the other modules share.
  - `CBOR` (any well-formed item in the deterministic encoding), `HLC`, the identifiers, `ActionTag` and `OperationID`.
  - `SQLiteConnection`, `DurableFile` (`F_FULLFSYNC` before the rename), `MachineIdentity` (for the marker that tells a copied database apart), `Maintenance` and `DarwinNotification` (`io.github.lehmacdj.graph.changed`, by which programs tell each other of commits).
  - `EngineLock`, the `flock` on `sync.lock` that elects the one sync engine; unused until there is one.
- **`GraphEncryption`**: the encryption layer of the design to build ([`docs/storage-sync-next/encryption.md`](../../docs/storage-sync-next/encryption.md)), with CryptoKit. Nothing uses it yet.
  - `GraphKey` and its key code, `GraphKeys` (a graph's key with the keys and key id derived from it), `ObjectName` (names under `<prefix>/<graph id hex>/`), `ContentTagger` and `blobTag`.
  - `EnvelopeSealer` and `EnvelopeOpener`, which seal and open an object chunk by chunk, and `GraphKeys.seal` and `open` for small ones. An object that a reader must refuse throws `JunkObject`.
  - It checks that content belongs under its name. The rest of a segment's, status's, directory's or snapshot's checks belong to their own decoders.
- **`GraphLog`**: the operations and segments of the design to build ([`docs/storage-sync-next/operations.md`](../../docs/storage-sync-next/operations.md)). Nothing uses it yet.
  - `LogOperation` and `LogAction` with their encoding, which refuses what a writer must not write, and `LogAction.divided()`, which divides a removal of too many tags.
  - `LogOperation.read`, which says whether an operation is valid, waits for an upgrade, is invalid or has no identity, and `LogSegment.read`. Both read a `ByteSource` (a file, say) one item at a time, holding at most the item cap of 4 MiB − 64 KiB. Actions and operations are handed out before the verdict on the whole is known, so apply them in a second pass.
- **`GraphLogStore`**: the local store of the design to build ([`docs/storage-sync-next/local-database.md`](../../docs/storage-sync-next/local-database.md)). Its schema is version 2; databases of the prototype, version 1, are refused (`prototype-database`). `rebuildFromLog` makes a local graph's tables again from its log; no program calls it yet.
  - `LogStore`, an actor over one graph directory: `write { change in … }` writes one change as one operation in the log (a large one in rows of at most the item cap, announced through `long-write.lock`), and `receive`, `setHead` and `applyWaitingChanges` store and apply other devices' changes. `LogTables` applies both alike.
  - `edit { graph in … }` makes a change as a user does: `GraphEditor` finds or creates the label for a text, keeps the rules of system nodes and of the label index, and writes tags and lists. `ensureSystemNodes` adds the nodes of [`shared/system-nodes.json`](../../shared/README.md) that a graph lacks (the file is compiled into the program, through a symbolic link).
  - `view(of:)` reads a node with its edges, data and times as of one moment. A `GraphLabel` has the kind and texts of a label, the text to show, its place in a listing, and an `identity` that twins share.
  - `changes()` yields when this store or another program has changed the graph.
  - `NodeData` says whether a node has data or versions in conflict, and `ContentStore` keeps the blob files, named by SHA-256.
  - A copy of a synced graph takes a new device id before it writes. Changes that weren't announced wait under the old id (`sync_state.waiting_ids`) until `Uploader` sends them. Not built: rebuilding a synced graph, and wants for all versions of pinned nodes.
- **`GraphSync`**: talking to object storage, kept for the new engine. `ObjectStore` protocol, `InMemoryObjectStore` (tests), `FileSystemObjectStore` (a bucket in a local directory, shared between processes; `file:` endpoints), `S3ObjectStore` (S3/R2, path-style, SigV4 via CryptoKit, clock offset from the `Date` header), `SigV4Signer`. A conditional write answers "written" or "refused", and throws when its outcome is unclear (`ObjectStoreError.mayHaveWritten`). Reads can be conditional or of a part of one version, and content can come from a file. `RemoteGraph` reads and writes a graph's device statuses and its directory (`DeviceStatus`, `DeviceDirectory`), sealed with the graph's key, and handles writes whose outcome is unclear. It also lists a device's segments and downloads them, large ones in parts into a file. `Discovery` uses this to find the changes of other devices and apply them to a `LogStore`. `Uploader` compares the bucket's record of this device with the database, and uploads and announces its changes. `BlobTransfers` downloads the blobs that programs want, and uploads those that the bucket lacks. Nothing calls these three yet: there is no engine that runs them.
- **`SyncService`**: the macOS sync service `graph-syncd`, a stub that says `sync-not-available` (its executable target, a one-line `main.swift` in an app-like bundle `graph-syncd.app` that Nodal embeds at `Contents/Helpers`, is in `Nodal.xcodeproj`). The app doesn't register it with launchd, and unregisters one that an earlier build registered. Kept for the new engine: command-line parsing, the configuration file, credentials in the shared data-protection Keychain item (`KeychainCredentialStore.shared`), the launch agent's property list and the `program` link.

SQLite is the system `SQLite3` library: it is on every Apple platform, needs no dependency, and a thin wrapper gives the exact control the spec asks for (`BEGIN IMMEDIATE`, pragmas, one connection per store on the store's own serial executor, so a write waiting on another process's lock never blocks the cooperative thread pool).

## Testing

```
swift test
```

Inside the Claude Code sandbox, SwiftPM's build fails with "Operation not permitted" (it writes through a system temporary-items directory); run it outside the sandbox. The package also builds for iOS: `xcodebuild -scheme GraphKit-Package -destination 'generic/platform=iOS' build`.

With only the Command Line Tools installed (no Xcode), `swift test` doesn't find the macros of Swift Testing: add `-Xswiftc -plugin-path -Xswiftc /Library/Developer/CommandLineTools/usr/lib/swift/host/plugins/testing`.

The tests include the shared cross-language vectors in `docs/storage-sync-vectors/` (loaded from the repository by path), the AWS SigV4 test suite, and randomized convergence tests of `GraphLogStore`.

`S3ObjectStore` is tested over real HTTP against `LocalS3Server`, a small server in the tests. It checks signatures with code of its own, and has conditional writes and reads, ranges, listings in pages, injected errors, lost connections and a clock that is off. It does what its author expects of S3, so these remain to be tested against R2, and S3 if it is to be used:

- whether the service accepts the signatures: names with unusual characters, region `auto`, and temporary credentials with a session token;
- whether conditions are atomic when several devices write one object at once, and what each service then answers: 412, 409, or 429 for more than about one write a second;
- whether `If-Match` on an object that is gone answers 404 or 412 (both are read as refused), and whether a range with `If-Match` answers 412 for a changed object;
- the ETags: that `PUT`, `GET`, `HEAD` and listings write the same one alike, and that none is weak (`W/`);
- listings: pages of 1,000 keys, what a token looks like, whether `LastModified` has fractions of a second, and that an object is listed as soon as its write has ended;
- TLS, HTTP/2 and HTTP/3, proxies, redirects, and how long uploads of large blobs may take before the connection or URLSession gives up;
- the real error documents for wrong credentials, missing rights and a clock that is off, and the requests and costs that a sync really makes.

`CompareWithGeTests` makes the same random edits with `ge` and with `GraphEditor` and compares the graphs, on databases that both programs write. It runs only if `GE` names a `ge`, and outside the sandbox: `GE=$(cd ../../cli && stack exec which ge) swift test --filter CompareWithGe` (`GE_SEEDS=100` for more than the usual 4 sequences).

The test of the built `graph-syncd` is in `Nodal.xcodeproj` (target `graph-syncdTests`). Run it with `xcodebuild -project ../Nodal.xcodeproj -scheme graph-syncd -destination 'platform=macOS' test` (outside the sandbox; add `CODE_SIGNING_ALLOWED=NO` where no provisioning profile is available).

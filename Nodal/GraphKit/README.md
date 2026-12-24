# GraphKit

The Swift implementation of SQLite graphs, shared by the Nodal app (iOS 26, Mac Catalyst) and the macOS sync service `graph-syncd`. Swift 6 language mode; no third-party dependencies.

No program syncs yet: the engine is `SyncEngine`, and the service and the app don't run it. The modules for [the design to build](../../docs/storage-sync-next.md) are `GraphEncryption`, `GraphLog` and `GraphLogStore`. Every SQLite graph that Nodal creates or opens has `GraphLogStore`'s format, which `ge --new --sqlite` creates too. The prototype that the design replaces was removed; commit 809106c0 is the last one with its sync engine, its recovery commands and their tests.

## Modules

- **`GraphStore`**: what the other modules share.
  - `CBOR` (any well-formed item in the deterministic encoding), `HLC`, the identifiers, and `ActionTag`, which names an action by the id of its change and its index.
  - `SQLiteConnection`, `DurableFile` (`F_FULLFSYNC` before the rename), `Maintenance` and `DarwinNotification` (`io.github.lehmacdj.graph.changed`, by which programs tell each other of commits).
  - `EngineLock`, the `flock` on `sync.lock` that elects the one sync engine, and `LocalFile`, a file that is read or written piece by piece, whose errors keep the system's reason.
- **`GraphEncryption`**: the encryption layer of the design ([`docs/storage-sync-next/encryption.md`](../../docs/storage-sync-next/encryption.md)), with CryptoKit.
  - `GraphKey` and its key code, `GraphKeys` (a graph's key with the keys and key id derived from it), `ObjectName` (names under `<prefix>/<graph id hex>/`), `ContentTagger` and `blobTag`.
  - `EnvelopeSealer` and `EnvelopeOpener`, which seal and open an object chunk by chunk, and `GraphKeys.seal` and `open` for small ones. An object that a reader must refuse throws `JunkObject`.
  - It checks that content belongs under its name. The rest of a segment's, status's or directory's checks belong to their own decoders.
- **`GraphLog`**: the changes and segments of the design ([`docs/storage-sync-next/operations.md`](../../docs/storage-sync-next/operations.md)).
  - `LogOperation` and `LogAction` with their encoding, which refuses what a writer must not write, and `LogAction.divided()`, which divides a removal of too many tags.
  - `LogOperation.read`, which gives a change's id and says whether it is valid, waits for an upgrade or is invalid, or that it has no id. The id is a hash of the change's bytes, which `ActionsHasher` computes as the actions go by. `LogSegment.read` does the same for each change of a segment. Both read a `ByteSource` (a file, say) one item at a time, holding at most the item cap of 4 MiB − 64 KiB. Actions and changes are handed out before the verdict on the whole is known, so apply them in a second pass.
- **`GraphLogStore`**: the local store of the design ([`docs/storage-sync-next/local-database.md`](../../docs/storage-sync-next/local-database.md)). Its schema is version 3. Databases of the test versions 1 and 2 are refused (`prototype-database`).
  - `LogStore`, an actor over one graph directory: `write { change in … }` writes one change to the log (a large one in rows of at most the item cap, announced through `long-write.lock`). `receive` stores the changes of a segment, in any order, and applies them. Those from far ahead of the clock wait for `applyDueChanges`, and those of newer programs for `applyChangesThatWaitedForAnUpdate`. `ChangeApplier` applies written and received changes alike.
  - `rebuildFromLog` makes the tables again from the log, and finishes a rebuild that was interrupted. No program calls it yet.
  - For the engine: `syncState` (what it may do now), `nextSegment` (prepares the changes that aren't sent, and says which ones it keeps back and why), `lastIDs` and `recordSent`, `record` (a device's status), and `missingChanges` (what the bucket lacks). `SegmentListing.swift` keeps the listed segments that are still to be read, in a temporary table, since there can be very many.
  - `edit { graph in … }` makes a change as a user does: `GraphEditor` finds or creates the label for a text, keeps the rules of system nodes and of the label index, and writes tags and lists. `ensureSystemNodes` adds the nodes of [`shared/system-nodes.json`](../../shared/README.md) that a graph lacks (the file is compiled into the program, through a symbolic link).
  - `view(of:)` reads a node with its edges, data and times as of one moment. A `GraphLabel` has the kind and texts of a label, the text to show, its place in a listing, and an `identity` that twins share.
  - `changes()` yields when this store or another program has changed the graph.
  - `NodeData` says whether a node has data or versions in conflict, and `ContentStore` keeps the blob files, named by SHA-256.
  - `requestRepair(of:)` asks for a repair of the bucket that the graph's configuration names, without the engine lock. Any program can call it. It refuses for a local graph and a retired device. Whether the graph is paused is for the caller to check. `Repair.swift` also has what the engine records of a repair, and `LogTables.forgetBucket(for:)`, which a merge and a switch to synced can use in their own transaction. `SyncRemote` names a bucket.
  - Not built: wants for all versions of pinned nodes.
- **`GraphSync`**: object storage, and the engine that syncs a graph with it ([`docs/storage-sync-next/discovery-and-upload.md`](../../docs/storage-sync-next/discovery-and-upload.md)).
  - `ObjectStore` protocol, `InMemoryObjectStore` (tests), `FileSystemObjectStore` (a bucket in a local directory, shared between processes; `file:` endpoints), `S3ObjectStore` (S3/R2, path-style, SigV4 via CryptoKit, clock offset from the `Date` header), `SigV4Signer`. A conditional write answers "written" or "refused", and throws when its outcome is unclear (`ObjectStoreError.mayHaveWritten`). Reads can be conditional, limited in size, or of a part of one version, and content can come from a file.
  - `RemoteGraph` reads and writes a graph's device statuses and its directory (`DeviceStatus`, `DeviceDirectory`), sealed with the graph's key, and handles writes whose outcome is unclear. It also lists segments page by page and downloads them, large ones in parts into a file.
  - `SyncEngine` puts the rest together, for one graph and while it holds the engine lock. `KeyFinder` finds the graph's key first, in a `GraphKeyStore` (there is only one in memory; the one for the Keychain isn't built). While the directory is sealed with another key, the engine sends and fetches nothing, says `wrong-graph-key` in every cycle, and looks at the directory again at each discovery. An error of a discovery or an upload stays in `Cycle.error` and `last_error` until the same work succeeds. `Discovery` reads the directory, the statuses and what they announce, and once a day lists everything. `Uploader` uploads the changes that aren't sent and writes this device's status. `FileUploads` uploads the files that they name, beside the cycle, and a change goes into a segment only once its files are settled: they are in the bucket, or missing here too. Each file has a backoff of its own. A flush waits for small files only. `BlobTransfers` downloads the blobs that programs want.
  - `RemoteGraph.fetchesInFlight` says how many segments are fetched at once (`EngineOptions.fetchesInFlight` for one engine), and `Discovery.memoryLimit` how much memory they take together. `EngineOptions.filesInFlight` says how many files are uploaded at once. Each goes through a sealed file in the cache, and of files over 16 MiB only one is uploaded at a time.
  - `SyncEngine` gets the `SyncRemote` that the configuration names. If the database records another one, or none, it makes no request and says `remote-changed`, until a repair of the configured bucket is asked for. Then it forgets the old bucket and moves.
  - **The repair** of a bucket ([`rebuilding-and-recovery.md`](../../docs/storage-sync-next/rebuilding-and-recovery.md#the-repair)): `Discovery` lists and reads everything and marks what the bucket lacks. Until then nothing is sent. `BucketRepair` then lists the bucket's files once, into a temporary table, and gives `FileUploads` those that it lacks, at most about 2,000 at a time. The changes go as any others do. At the end `Cycle.repair` has a `RepairReport`, which isn't stored. What can't be sent doesn't hold up the end, and stays marked as not sent, with a notice.
  - Not built: the first sync of a graph, joining, merging, the look at the old bucket before a graph leaves it, rejoining, retiring another device, wants of pinned graphs, and recording the clock offset. While `sync_state` or `meta` says that one of these is pending, the engine waits.
- **`SyncService`**: the macOS sync service `graph-syncd`, a stub that says `sync-not-available` (its executable target, a one-line `main.swift` in an app-like bundle `graph-syncd.app` that Nodal embeds at `Contents/Helpers`, is in `Nodal.xcodeproj`). The app doesn't register it with launchd, and unregisters one that an earlier build registered. Kept for the new engine: command-line parsing, the configuration file, credentials in the shared data-protection Keychain item (`KeychainCredentialStore.shared`), the launch agent's property list and the `program` link.

SQLite is the system `SQLite3` library: it is on every Apple platform, needs no dependency, and a thin wrapper gives the exact control the spec asks for (`BEGIN IMMEDIATE`, pragmas, one connection per store on the store's own serial executor, so a write waiting on another process's lock never blocks the cooperative thread pool).

## Testing

```
swift test
```

Inside the Claude Code sandbox, SwiftPM's build fails with "Operation not permitted" (it writes through a system temporary-items directory); run it outside the sandbox. The package also builds for iOS: `xcodebuild -scheme GraphKit-Package -destination 'generic/platform=iOS' build`.

With only the Command Line Tools installed (no Xcode), `swift test` doesn't find the macros of Swift Testing: add `-Xswiftc -plugin-path -Xswiftc /Library/Developer/CommandLineTools/usr/lib/swift/host/plugins/testing`.

**Driving the engine step by step.** `run()` is a loop around `cycle(_:)`, `serveFiles()` and `serveWants()`, which a test or harness calls itself. A cycle doesn't upload files (only a flush uploads small ones), so a change with a file needs a cycle, `serveFiles()`, and another cycle; `completeCycle(_:)` repeats these until nothing is left that can be done now. It gives the engine an `ObjectStore` that fails or stops as it likes, a `GraphKeyStore`, and `EngineOptions` with a clock (`now`, which must agree with `LogStore.Options.now`), pauses (`sleep`, `retries`), and `fetchesInFlight = 1` and `filesInFlight = 1` for requests in the same order each time. `cycle(.now)` does everything that can be done without files, `cycle()` only what is due by the clock, and the result says when something is due next. A complete listing is due once the clock is a day further. `SyncEngineTests` does all this; `SYNC_SEEDS=600 swift test --filter anyOrder` runs its random devices with more than the usual 40 seeds, and `--filter anyLoss` does it with repairs and buckets that lose objects.

To repair, call `store.requestRepair(of: remote)` with the `SyncRemote` that the engine has, and then `completeCycle()` until `store.syncState().repair` is nil. Without failures one call is enough. After a failure, let the clock go on before the next one.

The tests include the shared cross-language vectors in `docs/storage-sync-vectors/` (loaded from the repository by path), the AWS SigV4 test suite, and randomized convergence tests of `GraphLogStore`.

`S3ObjectStore` is tested over real HTTP against `LocalS3Server`, a small server in the tests. It checks signatures with code of its own, and has conditional writes and reads, ranges, listings in pages, injected errors, lost connections and a clock that is off. It does what its author expects of S3, so these remain to be tested against R2, and S3 if it is to be used:

- whether the service accepts the signatures: names with unusual characters, region `auto`, and temporary credentials with a session token;
- whether conditions are atomic when several devices write one object at once, and what each service then answers: 412, 409, or 429 for more than about one write a second;
- whether `If-Match` on an object that is gone answers 404 or 412 (both are read as refused), and whether a range with `If-Match` answers 412 for a changed object;
- the ETags: that `PUT`, `GET`, `HEAD` and listings write the same one alike, and that none is weak (`W/`);
- listings: pages of 1,000 keys, what a token looks like, whether `LastModified` has fractions of a second, and that an object is listed as soon as its write has ended;
- TLS, HTTP/2 and HTTP/3, proxies, redirects, and how long uploads of large blobs may take before the connection or URLSession gives up;
- the real error documents for wrong credentials, missing rights and a clock that is off, and the requests and costs that a sync really makes.

With `GRAPHS_TO_KEEP=<directory>`, `ConvergenceTests` and `CompareWithGeTests` leave graphs in that directory, in new directories of their own (delete those of an earlier run first). `ge`'s tests check one such graph if `GRAPH_TO_CHECK` names it.

`CompareWithGeTests` makes the same random edits with `ge` and with `GraphEditor` and compares the graphs, on databases that both programs write. It runs only if `GE` names a `ge`, and outside the sandbox: `GE=$(cd ../../cli && stack exec which ge) swift test --filter CompareWithGe` (`GE_SEEDS=100` for more than the usual 4 sequences).

The test of the built `graph-syncd` is in `Nodal.xcodeproj` (target `graph-syncdTests`). Run it with `xcodebuild -project ../Nodal.xcodeproj -scheme graph-syncd -destination 'platform=macOS' test` (outside the sandbox; add `CODE_SIGNING_ALLOWED=NO` where no provisioning profile is available).

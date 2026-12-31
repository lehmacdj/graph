# Implementation plan

The [formalization tracker](../storage-sync-formalization.md#what-to-decide-before-building) suggests where to start, which design decisions affect several components and which failure cases to use as acceptance tests.

## What is built, and in what order

This document doesn't fix the order of the work. Whoever builds it decides, within these constraints and the [gates](#gates). [AGENT CHOICE: build-order]

- **Format changes are built together:** SHA-256 content hashes (BLAKE3 is gone from both programs), NFC labels, multi-value data, labels as nodes, inline data, times on add-node, the import flag, and changes named by a hash. Each one changes the bytes of the shared vectors and fixtures, so doing them together means changing them once. They are all built, and the format is frozen since 2026-12-26. Until real data syncs, every change is test data, and development buckets are discarded.
- **The prototype is gone.** `DAL.Log` and `GraphLogStore` hold every SQLite graph, and refuse a database of the prototype, or of the numbered changes, with `prototype-database`. No database or bucket of the prototype is migrated. Graphs of node files stay the default in all code that supports them.
- **The CLI** needs the SQLite store in local mode, with changes written from the start, and the import. Its synced mode adds blob wants, reading the `device` table, and the warning on a retired device. It also needs the label index, the conflict commands, and types for new data. It has no object storage code and no encryption code, except for the shared vectors, where it uses `crypton`.
- **GraphKit** needs the same store, the object storage client with its in-memory fake, the encryption layer, and the sync engine. The engine's work includes statuses and the directory, the complete listing and the repair.
- **`graph-syncd`** is a small app bundle with its own provisioning profile in the shared keychain access group. The Mac Catalyst build of Nodal embeds it and registers it. Nodal uses a repository on the SQLite store, with the embedded engine on iOS. Removing a graph from a device in the app isn't built yet.
- **How to name system nodes** in `ge` comes before the label index, because entries are typed by that name.
- **Merging and snapshots** come after version 1, if at all. The first version that syncs real data ignores `merged/` and `snapshots/`, and lists again when a listed segment is gone. [AGENT CHOICE: rollout] What version-1 programs do with these is in Compaction and snapshots: What the format keeps open.
- **Where the code differs from the text.** On graphs of node files, `mg` keeps the first argument's node, or the one that `--keep` names (`mergeTargets` in `cli/src/Graph/Command.hs`). On SQLite graphs it follows the text: the smallest id survives, and `--keep` chooses only the data.
- **Both implementations read one file,** [`shared/system-nodes.json`](../../shared/README.md), which defines the system nodes, their ids and names, the hierarchy, and which system labels are indexed. How each build includes it is up to the implementation.
- **No index on `change.previous`.** Finding the last ids needs the changes that no other names as its previous one. Measured on 2026-12-25 by the implementation session with 1,000,000 changes, that takes about a second with the index and without it, and 70 ms with 100,000.

Choices that concern only the code are not in this document.

## Left for later

[Ideas for later](../ideas-for-later.md) says in a sentence or two each what might be built after version 1. It holds no rules.

## Gates

Questions that must be answered before real data syncs, or before the owner's graph is migrated, are listed under Open questions. Each of these points also needs the following.

- **Before the format was frozen** (done, 2026-12-26): both implementations pass the regenerated vectors and fixtures.
- **Before real data syncs:** version-1 writers follow the writer rule for blobs: a writer refers to a hash only when it holds the blob, or when the hash is current. Two more:
  - With a hash as the name of each change, `formalization/engine/` runs the real Swift engine without a failure: every run ends with the same graph on every device, holding every edit that any device had sent or still held (done at 9fc36a59, disk restores and clones included; repeat it when the engine changes).
  - A version-1 reader passes the tests with segments that hold the same changes, and with objects under `merged/`. [AGENT CHOICE: rollout]
- **Before real data syncs, checked by the owner by hand** with real profiles and the real Keychain:
  - Add an Apple ID in Xcode, and build once with automatic signing. This makes the profile for `io.github.lehmacdj.graph-syncd` and the Keychain Sharing group in Nodal's.
  - No Keychain prompt appears between the app and `graph-syncd`.
  - `SMAppService` runs the service from `Contents/Helpers`.
  - `ge sync set-credentials` works over SSH, or fails readably.
  - On a provisioned build, `graph-syncd.app` can read synchronizable items in the shared group without a prompt, and in the background after the first unlock.
  - Listing the items and reading their attributes, the access key id in `kSecAttrGeneric` included, needs no secret and shows no prompt.
  - A device that was removed from the Apple account no longer receives synchronizable items.
  - Joining a graph in the app, and syncing on an iPhone, work with a signed build and a real bucket.
- **Before the owner's graph is migrated:** the format is frozen and the owner is comfortable with it. The graph's data files must be on the device, because every blob is stored. The trial on a copy succeeded, and `ge fsck` and `check-types` found nothing in the imported graph. The import has changed since then, so the final one runs both again before the old graph is put away.

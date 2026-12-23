# Implementation plan

The [verification guide](../storage-sync-verification.md#what-to-decide-before-building) suggests where to start, which design decisions affect several components and which failure cases to use as acceptance tests.

## What is built, and in what order

This document doesn't fix the order of the work. Whoever builds it decides, within these constraints and the [gates](#gates). [AGENT CHOICE: build-order]

- **Format changes are built together:** SHA-256 content hashes (BLAKE3 is gone from both programs), NFC labels, multi-value data, labels as nodes, inline data, times on add-node, the operation flag, and the open format decisions. Each one changes the bytes of the shared vectors and fixtures, so doing them together means changing them once. Until the freeze, every operation is test data, and development buckets are discarded.
- **The prototype is gone.** `DAL.Log` and `GraphLogStore` hold every SQLite graph, and refuse a database of the prototype with `prototype-database`. No database or bucket of the prototype is migrated. Graphs of node files stay the default in all code that supports them.
- **The CLI** needs the SQLite store in local mode, with operations written from the start, and the import. Its synced mode adds blob wants, reading the `device` table, and the warning on a retired device. It also needs the label index, the conflict commands, and types for new data. It has no object storage code and no encryption code, except for the shared vectors, where it uses `crypton`.
- **GraphKit** needs the same store, the object storage client with its in-memory fake, the encryption layer, and the sync engine. The engine's work includes statuses and the directory, repairing its own operations, restores, unions, backfill, and compaction.
- **`graph-syncd`** is a small app bundle with its own provisioning profile in the shared keychain access group. The Mac Catalyst build of Nodal embeds it and registers it. Nodal uses a repository on the SQLite store, with the embedded engine on iOS.
- **How to name system nodes** in `ge` comes before the label index, because entries are typed by that name.
- **Compaction and snapshots:** the first version that syncs real data can read a compacted remote. That covers 404s with a limited time for listing again, overlapping segments, merged segments that start below the version vector, loading snapshots, and joining as a rebuild. Building snapshots comes next, and then merging and deleting segments, since only deleting removes anything. [AGENT CHOICE: rollout] Merging and deleting stay off until the real passes pass the same cases as [`test_compaction.py`](../../verification/test_compaction.py) on the in-memory store. [AGENT CHOICE: rollout]
- **Where the code differs from the text.** On graphs of node files, `mg` keeps the first argument's node, or the one that `--keep` names (`mergeTargets` in `cli/src/Graph/Command.hs`). On SQLite graphs it follows the text: the smallest id survives, and `--keep` chooses only the data.
- **Both implementations read one file,** [`shared/system-nodes.json`](../../shared/README.md), which defines the system nodes, their ids and names, the hierarchy, and which system labels are indexed. How each build includes it is up to the implementation.

Choices that concern only the code are not in this document. The decided ones are in the decision log, under Label types in the code and, for node times as an effect, under Clocks and times. The rest of the label types design is in its draft.

## Left for later

- Signing operations for each device. A signature can come with a new object version.
- Purging history. Version 1 freezes nothing about it. Any design for it must leave every device with the same state and node times.
- Parity data, with which a damaged file could be repaired. It can be a separate node, marked as parity data by a system node, and needs no format change. Format and upgrade decisions should leave room for it.
- Deduplicating twins during a merge of two graphs, and a smarter merge of copies that diverged long ago. These are built only if they are wanted in practice.
- Other ways to give a device the key, such as entering a key code. The protocol must keep this possible.
- Native support for Azure Blob Storage, if it is used.
- Log exports: the operations of a graph in plain files, written by a command, as a backup that is smaller than a copy of the directory and can be read without the database. They need no format change.
- Finding nodes by date. Dates are ideally parsed from natural language as in the owner's `wiki-lsp` (with Duckling), sharing its code. A copy with a note is fine until the two projects converge. If the app later uses the Haskell path language, it links the CLI's single library, and there is no separate library for the app.
- Naming recent segments in a device's status, as an element added at the end.
- **Devices that don't keep the full history,** to save space on a phone. Version 1 has no such device and no setting for it. The format keeps it possible: the bucket holds the complete history, a snapshot holds state and never operations, `snapshots/` is reserved, and a status can get a trailing element that says what its device keeps. Its design has to settle what deleting a merged segment, repairs, restores and merges may rely on once a device can lack its own old changes.

## Test vectors and tests

The shared vectors in `docs/storage-sync-vectors/` are generated by code that is independent of both implementations. Each implementation must match them byte for byte. A change to a vector means that the format changed, which must not happen for a released format version. The databases that each implementation writes for the other's tests are regenerated when its format or its writer changes. The vectors and fixtures cover at least the following.

**Operations and labels:**

- operations, well-formed and malformed CBOR, invalid operations, unknown versions, unknown kinds and keys, segments and their names, blobs, and clock steps;
- a [clock carry at the drift limit](../storage-sync-verification.md#clock-order-and-drift), both during receipt and on the following local write, and the peer's retry time; [AGENT CHOICE: clock-counter-carry]
- an edge whose label is a node id, and one whose label isn't, which is invalid;
- a set-data whose key 4 agrees with its hash and size, one whose key 4 doesn't and which is invalid, one whose key 4 is longer than 1 KiB and which is valid, and one without key 4;
- two label texts that are canonically equivalent but differ in their bytes;
- the import flag: `6: true`, which is valid; `6: false` and `6: 1`, which are invalid; and a known field holding a negative integer (other than a wall time), a float, a tag or `false`, each invalid;
- the vectors `unknown-key-in-operation`, `unknown-keys` and `unknown-keys-other-types`, which use key 6 of the operation map as an unknown key (`0`, a map and `false`): key 6 is now the import flag, so they need another unknown key;
- an operation whose clock has a negative wall time, which is valid, one with wall time −2^63, and one below that, which is invalid;
- an add-node with a file's modification date at key 6, also a negative one, and one whose value isn't an integer or is below −2^63, which is invalid;
- an add-node with a creation time `[wall, counter]` at key 5, one with a negative wall time, which is valid, one with wall time −2^63 and one below that, which is invalid, one with a later time that readers clamp, and one with a malformed time, which is invalid; the vector `unknown-keys-other-types` uses key 5 of an add-node as an unknown key (`true`), so it needs another key;
- the vector `known-key-other-type-with-unknown-key`, which expects the operation to be invalid; an unknown key now defers it, so the vector must expect deferral;
- a set-data whose replaces list names a version of another node, which kills that tag, stays valid and touches nothing else of the other node;
- [tag membership checked against the log](../storage-sync-verification.md#checking-the-prototypes), including a removal delivered before its add, a concurrent add of the same fact, and a data version that replaces itself;
- labels of the hierarchy with an edited text: `description` renamed to `note`, where old descriptions, `desc`, typing either text, listings and opening the graph again work as [System nodes](labels-and-system-nodes.md#system-nodes) says;
- the types that `ge` finds for small samples of each kind of file, a bookmark, a note that starts with a URL, a number, an empty file and bytes that aren't text; and a text that is reused by an import and one whose label isn't;
- fixtures with twins, a plain label with a long text whose blob is missing, a semantic label with several names and one with none, an edge whose label's creation hasn't arrived, a system label on an edge, and a stub.

**Large operations:**

- an operation larger than the item cap, stored in rows, with the same bytes in both programs;
- an action at the item cap, and one that is a byte longer, whose operation has no identity; also a key and a top-level item that isn't a map, over the cap;
- an operation over the item cap in a segment of its own, and a segment of several operations over 4 MiB;
- the import as one large operation with the import flag;
- two encodings of one operation, small and large, that differ only in inline content, which every comparison reports as different operations;
- a merged segment that holds an operation of an unknown format version, one with an unknown key and an invalid one, each with its bytes unchanged;
- a status with an unknown trailing element, which survives a retirement and the raising of its head by a restore or union;
- a graph with a newer object format directory and a head at 99, where a reader applies through 99 and reports an upgrade, not a gap;
- a large operation of an unknown action kind, where the change and every later operation of the device wait;
- two histories of one device id in a union, which refuses;
- a declared count inside an item larger than the decoding window, which is over the cap; and a valid operation whose action array counts more actions than the window has bytes.

**Encryption.** Its vectors are in `encryption.json`, and are generated with the Python `cryptography` package. Swift checks them with CryptoKit, and Haskell with `crypton`.

- Derivations, for a fixed graph id and key `K`: its key id, encryption key `E`, and name key `N`.
- Padmé for 8, 9, 15, 16, 17, 255, 256, 257, 511, 512, 4,096, 65,535, 65,536, 65,537, 4 MiB, 4 MiB + 1 and 2^31 + 1.
- Names, for every blob and segment vector, a status, a directory and a snapshot. Each envelope has a fixed salt that is given in the vector.
- Whole envelopes: every segment vector sealed with `K`; blobs of 0 and 1 byte; blobs whose padded framed plaintext is exactly one chunk, and one byte more; and a blob of several chunks, about 300 KiB, whose byte `i` is `i mod 251`, given by its length and SHA-256.
- Junk, each with its expected outcome: a flipped authentication tag; a dropped, repeated or swapped chunk; a cut at a chunk boundary; an extra chunk after the last; a last-chunk flag on an earlier chunk; padding that is not zero; a padded length that isn't `padmé(L + 8)`; an `L` that is larger than the body; the wrong kind for a name; envelope version 2; an unknown key id; a segment under the name of another device or range; a blob under another blob's name; and an envelope for another graph id.
- Key codes: that of `K`; the same in upper case, with spaces, without hyphens, and with `o`, `i` and `l`; a wrong check character; and a last character whose spare bits are not zero.

**Tests of large changes** cover:

- a large segment fetched in ranged `GET`s with an interruption, and one that is junk;
- a [later cut](../storage-sync-verification.md#a-later-cut-during-an-upload) recorded during a segment write, and one between a status write and the transaction that records it, checking the head, the segment name, the retained rows and the next upload;
- a crash after part of a cut is uploaded, followed by a restart, where the head rises over what was uploaded and the upload resumes, and by a new identity and a difference in the bucket that renumbers a large operation;
- a reader that is killed while it applies a large change;
- an own-remote check, a restore and a union that compare a fetched large operation with a stored one, and leave the stored rows as they were;
- an upgrade that applies a change that had waited, and then the device's later changes;
- a rebuild from the log that replays a large change, and a backfill that stores one, followed by a replay;
- a [backfill segment](../storage-sync-verification.md#backfill-across-a-waiting-row) that also holds a later operation, with that operation absent, waiting, or applied while the fetch is in flight;
- [interruption at each write](../storage-sync-verification.md#moving-chunked-rows) while moving a deferred operation with chunks into history, including a replacement that fits in the parent row;
- [restarting a snapshot load](../storage-sync-verification.md#restarting-a-snapshot-load) after step 1, the first transaction of step 3, and step 4 onto a newer or older snapshot, checking atomic rollbacks, no mixed snapshot rows, chunked deferred bytes and step 5 fallback behavior.
- a [snapshot rebuild that covers an own operation](../storage-sync-verification.md#checking-the-own-remote-during-a-rebuild) whose status reply was lost, with the own-remote check before and after it, and the segment lost before catch-up;
- [replaying after backfill](../storage-sync-verification.md#which-prefix-can-an-offline-reader-rebuild) with a field understood only by the snapshot builder, and a downgrade between replay transactions;
- an offline rebuild with four known rows after another writer's status goes back to head 2, checking that it refuses before it empties the tables, and that it works once a restore has raised the head; then after a remote rebuild through 2;
- a rebuild from each source that is interrupted during a load, during the comparison and while catching up, with a new identity or a schema migration in between, a head that falls, and a clock that was set back, checking that it ends in the state of a device that was never interrupted;
- the heads that a restore and a union write;
- a restart [after clearing the directory gate](../storage-sync-verification.md#resuming-a-history-upload), after sending shared segments, and before or after a reply is lost on the foreign status.
- a restart of a merge or a switch [after the target's operations were downloaded](../storage-sync-verification.md#which-rows-a-restart-may-upload) and one was lost again, and a source that holds seqs 1 and 3 without 2;
- a restart after the union writes its own status, with a later own cut recorded before the restart.
- a restore from a [backup](rebuilding-and-recovery.md#backups) made before a move to another volume, one with shared history still uploading, and a restore after [an independent concurrent add](../storage-sync-verification.md#can-an-export-restore-a-deleted-edge). The edit must exist once.
- a [restore at head 8](../storage-sync-verification.md#a-restored-head-inside-a-block) while a compactor still uses head 16, including a deletion between listing and fetching, checking that readers report a gap until the head is raised;
- a [remote replacement that must wait for the clock](../storage-sync-verification.md#a-replacement-waiting-for-the-clock), a local replay before it is due and then an offline retry;
- a writer that waits for a long change, and one that fails because no long change is running;
- a change over 512 MiB, which the writer refuses, and one over 64 MiB, which it warns about;
- reads from a second connection during a large change, and the WAL limit after it;

**Tests of devices** cover:

- the race between retiring and announcing, with every interleaving on the in-memory store;
- [conditional retries](../storage-sync-verification.md#retrying-a-conditional-write) after a failure before commit and a lost response after commit, including retirement in either order and simultaneous directory additions. [AGENT CHOICE: conditional-write-failures]
- a copy that is found at its status write;
- [a removal that names a pending add](../storage-sync-verification.md#renumbering-a-pending-add), with and without a second removal in the pending log, before and after the original add arrives, checking that the devices agree once the copy has rebuilt.
- a restored copy that checks for an inherited add while its original is offline, followed by a [late announcement and removal](../storage-sync-verification.md#copy-marker-and-late-announcements), where the edit must stay removed;
- [two uploads with different operations at a shared seq](../storage-sync-verification.md#progress-when-the-original-stays-offline), checking what a reader sees before the second status write;
- a detected local copy after power-loss rollback [merging into the original's live graph at head 0 or into a third graph](../storage-sync-verification.md#same-id-conflicts-with-a-working-marker) after preflight passes on an empty prefix, checking deterministic ascending name order when an early reader applies the later-sorting segment before the other PUT lands, plus retiring A before A's outstanding PUT lands.
- a [compaction between listing pages](../storage-sync-verification.md#a-conflict-split-across-pages) with a conflicting upload as the last name on page one, both at the original head and with a lower restored head;
- [a missing own status](../storage-sync-verification.md#recreating-a-missing-status) with the last recorded segment missing or just an earlier gap, and a concurrent conditional create.
- a retirement that three engines see, and one lost before the target reads it, which then goes on as live;
- a retired device whose status is no longer read at every discovery, whose head a restore then raises, checking that every reader applies the rest at its next daily read;
- a directory with an unknown trailing element, which survives a join and the adding of a missing id;
- a retirement between repairing a gap and announcing the rest of the confirmed prefix.
- a rejoin with the [retired head below, at and above `uploaded_seq`](../storage-sync-verification.md#which-operations-should-keep-their-old-tags), including a later restore that raises it, where every edit must exist once;
- a copy that takes a new id with changes waiting, and another new id before it has sent them, with the original sending the same changes before, between and after its steps;
- two local branches sharing seq 1 racing a merge into a fresh target after both pass preflight, with the original committing locally and passing its startup own-remote check before the copy creates a retired status at head 1, confirming the original stops without reviving the status ([concurrent merges and foreign status creation](../storage-sync-verification.md#concurrent-merges-and-foreign-status-creation)). Check how the committed union job, remaining foreign ids, and seq 2 recover once settled, that a [rejoin](../storage-sync-verification.md#rejoining-with-an-unfinished-merge) doesn't bring back an edge whose removal names seq 1, and that a later union raising the retired head duplicates nothing. The recovery to check is a copy of the directory that finishes the merge under a new id, and that a rejoin is refused before it. [AGENT CHOICE: directory-copies]
- a restore knowing a device live racing a union holding a shorter prefix when that device's status is missing, testing both creation orders to confirm head convergence and preservation of whichever retirement state created the status first ([concurrent merges and foreign status creation](../storage-sync-verification.md#concurrent-merges-and-foreign-status-creation)).
- a crash between uploading a segment and announcing it;
- the conditional writes of the `file:` store.

An end-to-end script runs `ge` and `graph-syncd` together as several devices. The prototype's was `scripts/sync-e2e.sh`, which is at `809106c0`. It uses `file:` endpoints, a key store in a file, never the real Keychain, and a scratch `XDG_DATA_HOME`. With encryption, it covers the following:

- [key delivery](../storage-sync-verification.md#who-created-the-directory) while an active engine still lacks its graph key, with discovery falling due and no foreground event; [AGENT CHOICE: keychain-recheck]
- two copies of a local graph racing `ge sync add` into one empty prefix, serialized by `If-None-Match: *` on `devices/v1/directory`, including a crash before the create, a lost response after the create, and the losing copy restarting; [AGENT CHOICE: first-sync-pending]
- a lost create response followed by a join, and [a copy that lists the original id](../storage-sync-verification.md#who-created-the-directory) as shared history before the original checks the directory, with and without its retired status, where the original stops with `graph-already-exists`, and then merges with `ge sync join --merge` under a new id;
- a graph and its copy, both edited, where the second `ge sync add` refuses and changes nothing, and the merge brings every edit to both, whichever was added first;
- an ambiguous failure before commit with an empty prefix, followed by a retry, both alone and racing a second copy; [AGENT CHOICE: first-sync-pending]
- a timed-out request that wins after a fresh request has been prepared, before the retry reaches the bucket;
- `ge sync add` on a local graph when a Keychain item for that graph id already exists, and on a copy of a synced graph;
- restoring into an emptied remote with the graph's key, and replacing a key by moving to a new graph with `ge sync join --merge` (including checking that an unpaused device still configured for the old graph would otherwise recreate the old prefix);
- a Keychain item whose 32 bytes do not derive its account's key id, refused with `invalid-key-item` rather than repairing valid remote objects; [AGENT CHOICE: local-key-lookup]
- a check that no object in the bucket contains a known label, node id, device name or blob hash in the clear.

## Gates

The questions that must be answered before the format is frozen, before real data syncs, and before the owner's graph is migrated are listed under Open questions, sorted by those three points. Each point also needs the following.

- **Before the format is frozen:** both implementations pass the regenerated vectors and fixtures.
- **Before real data syncs:** version-1 writers follow the writer rule for blobs: a writer refers to a hash only when it holds the blob, or when the hash is current. The first version that syncs real data can read a compacted remote. [AGENT CHOICE: rollout]
- **Before real data syncs, checked by the owner by hand** with real profiles and the real Keychain:
  - Add an Apple ID in Xcode, and build once with automatic signing. This makes the profile for `io.github.lehmacdj.graph-syncd` and the Keychain Sharing group in Nodal's.
  - No Keychain prompt appears between the app and `graph-syncd`.
  - `SMAppService` runs the service from `Contents/Helpers`.
  - `ge sync set-credentials` works over SSH, or fails readably.
  - On a provisioned build, `graph-syncd.app` can read synchronizable items in the shared group without a prompt, and in the background after the first unlock.
  - A device that was removed from the Apple account no longer receives synchronizable items.
- **Before the owner's graph is migrated:** the format is frozen and the owner is comfortable with it. The graph's data files must be on the device, because every blob is stored.
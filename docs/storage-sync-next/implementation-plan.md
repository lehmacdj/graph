# Implementation plan

The [verification guide](../storage-sync-verification.md#what-to-decide-before-building) suggests where to start, which design decisions affect several components and which failure cases to use as acceptance tests.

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

- Signing changes for each device. A signature can come with a new object version.
- Purging history. Version 1 freezes nothing about it. Any design for it must leave every device with the same state and node times.
- Parity data, with which a damaged file could be repaired. It can be a separate node, marked as parity data by a system node, and needs no format change. Format and upgrade decisions should leave room for it.
- Deduplicating twins during a merge of two graphs, and a smarter merge of copies that diverged long ago. These are built only if they are wanted in practice.
- Entering a key code in `ge`.
- Collecting blobs that no version uses any more (`ge blob gc`).
- Dropping downloaded files on a device, which iOS will need.
- Pinning the files of single nodes.
- More than five devices on one Azure container, with an Entra ID service principal for each.
- Log exports: the changes of a graph in plain files, written by a command, as a backup that is smaller than a copy of the directory and can be read without the database. They need no format change.
- **A read-only view of the edits as nodes** (an idea that the owner is interested in, not a decision to build it; not designed in detail). Paths could follow what an edit did, and nothing of that would be stored, since it is worked out from the log. Notes, tags and links about an edit would be ordinary facts on a node whose id is worked out from the change id. It needs no format change. Two other forms are advised against. Edits that write nodes about themselves took 191 to 550 MB instead of 107 in a made-up graph of the owner's size with a year of edits, and a command could make such a description wrong. Edits that can be switched off gave false conflicts when an earlier version of a note was undone. The design of the view has to settle that `*` leaves out these edges, that a rewrite of the history, which gives changes new ids, would cut such notes off, and what happens if a worked-out id is already another node's. Drawing again doesn't help there as it does with random ids, so the owner wants a check for duplicates and a way out. A node id holds about 71 bits of the 128 of a change id, so either the node states the whole change id and a check compares it, or such nodes get longer ids: 22 base62 characters hold a whole change id, can't equal an id of 12, and need no check. Longer ids need a new format version.
- **Several writers on one device, whose edits show at once** (an idea that the owner is interested in for much later, not a decision to build it; not designed in detail). Each program that edits, such as the app and `ge`, would be treated much like a device of its own. It would show its edits immediately, and they would be merged into one database on the device before they are uploaded to the bucket. The programs should not each keep a copy of all changes: they could be like devices without the full history (see below), while the sync service holds all changes for the device. Files of data probably need a rule of their own. It may need no change of the synced format. Its design has to settle where an edit is kept until it is merged so that a crash doesn't lose it, whether other devices see the writers or only the one device, how a program reads what it doesn't hold itself, what happens where no sync service runs, and what the user sees if an edit is refused in the end.
- **Noticing damage without being asked** (an idea for later, not a decision to build it). A damaged database can show a graph that disagrees with its log, or lack a change, and only `ge fsck` finds that. The sync service on a Mac could run the same read-only check now and then while nothing else goes on, and report what it finds as a notice. Its design has to settle how often, what it costs on a large graph, and what an iPhone does. It needs no format change.
- **Short ids on screen** (an idea for later, not a decision to build it). `ge` and the app show the first 8 characters of an id, or more where that is ambiguous, and accept any unambiguous beginning. An ambiguous one is refused with a list of the candidates. What is kept, such as scripts, logs and links, has the whole id, since a beginning that is unique today may not be next year. It needs no format change.
- **Ids of 22 characters for all new nodes** (likewise). They have 131 bits instead of 71, and are one form for all nodes, also for those of changes. Existing nodes keep their ids. It needs a new format version, and is worth deciding with the view of edits as nodes.
- **Tags below tags** (an idea of the owner's for after node files are gone, not designed). `#love-live/aqours/ruby-kurosawa` would count as one tag, and what is tagged with it would count as tagged with its parents too, while a shorter link such as `#love-live/ruby` may lead to the same node. An edge from a new system node to a label marks the label as one for subtags, so an edge with that label leads from a tag to a tag below it. Such labels are semantic ones, since a mark on a plain label would hold for each edge with that text. It needs no format change and no new index. Open is how such a label is found by typing: an entry in the label index would make the same word mean the subtag label on every new edge.
- Finding nodes by date. Dates are ideally parsed from natural language as in the owner's `wiki-lsp` (with Duckling), sharing its code. A copy with a note is fine until the two projects converge. Duckling reads an ambiguous date such as `march` as the next one. Its `resolve` (`Duckling/Time/Types.hs`) computes the past candidates too, so preferring the past would be a small patch to the fork. Duckling adds about 27 MB to the 88 MB of `ge`, or about 12 MB with English only (estimates). If the app later uses the Haskell path language, it links the CLI's single library, and there is no separate library for the app.
- Merging segments, and snapshots (see [Compaction and snapshots](compaction-and-snapshots.md)).
- **Devices that don't keep the full history,** to save space on a phone. Version 1 has no such device and no setting for it. The format keeps it possible: the bucket holds the complete history, `snapshots/` is reserved, and a status can get a trailing element that says what its device keeps. Its design has to settle what repairs and merges may rely on once a device can lack old changes, and that a phone doesn't delete its only copy of a change before the bucket safely has it.

## Test vectors and tests

The shared vectors in `docs/storage-sync-vectors/` are generated by code that is independent of both implementations. Each implementation must match them byte for byte. A change to a vector means that the format changed, which must not happen for a released format version. The databases that each implementation writes for the other's tests are regenerated when its format or its writer changes. A new required field makes every file that holds changes wrong: `operations.json`, `merge.json`, `change-ids.json` and the segments in `encryption.json`. A vector for an unknown key then needs a key that is still unknown, and each invalid change must break only the one rule that it tests. The structured form has a place for every field, and for an edit that is refused. The vectors and fixtures cover at least the following.

**Changes and labels:**

- the ids of `change-ids.json`, and a large change whose id is computed while it is written and again from its stored rows;
- changes, well-formed and malformed CBOR, invalid changes, unknown versions, unknown kinds and keys, segments and their names, blobs, and clock steps;
- lists of tags with tags of the same change, with others, and in the wrong order; and tags of the same change that name the listing action itself, a later one and one past the last, each invalid;
- a previous id of 15 bytes, `null` and a number, and a device id of the wrong length or type, each of which makes the change invalid but leaves it an id;
- changes whose actions are missing or not an array, or whose version is 2^63 or more, which have no id;
- clock steps, each for an edit and for a received time where both make sense:
  - a state, a received time, or both, that are exactly `maxDrift` ahead of the clock, also with a counter above 0 and with a full one, 1 ms more, and ten years;
  - equal walls of the state, the clock and the received time, with the larger counter on either side;
  - a counter that is full and one that is one below, in the state and in the received time;
  - the state `(0, 0)` with a clock before 1970;
  - walls near one end of the range with the clock near the same end, near the other and at an ordinary time, so that a subtraction that overflows is noticed;
  - the state at the very end with a full counter: an edit is refused if the clock is near the end too, and gets `(now, 0)` with an ordinary clock. A received time there, and the state when receiving, are left out;
- whole changes that arrive, with the clock before and after: a valid one, an import, one without actions, an invalid one, one that waits, the same one twice, and two in a row;
- changes whose zones differ, in the vectors on the order of changes and on the times of nodes, so that a use of the zone there is noticed; and changes with equal times that differ only in the program or only in the zone;
- programs and zones that are invalid, each in a change of its own: no program and no zone, both also in an import; a program that is a byte string, `null` or a tagged text; zones of 1,440, −1,440, 66,076, 2^63 − 1, −2^63, 2^64 − 1 and −2^64, of which a check by absolute value takes −2^63 for valid, and the third and the last two of which a cast would bring back into the range; and a zone that is `null`, a text, a tagged number or the float 540.0;
- programs and zones that are valid: an empty program, and ones of 65 and of 300 bytes, with a line end and a NUL, and in decomposed Unicode, whose id is that of the bytes as they are; and zones of 0, −300, 1,439 and −1,439;
- a change of an unknown version, and one with an unknown key, whose program or zone is invalid too, which wait; and an action with the unknown key 8, which waits;
- for writers, in the tests of both programs, the zone for places and dates: Tokyo 540, New York −300 in January and −240 in July, St. John's −210 in January, Kolkata 330, Kiritimati 840, UTC 0, and an offset with seconds, which are dropped. A zone with the wrong sign is still a valid change, so no vector notices it;
- an edge whose label is a node id, and one whose label isn't, which is invalid;
- a set-data whose key 4 agrees with its hash and size, one whose key 4 doesn't and which is invalid, one whose key 4 is longer than 1 KiB and which is valid, and one without key 4;
- two label texts that are canonically equivalent but differ in their bytes;
- the import flag: `6: true`, which is valid; `6: false` and `6: 1`, which are invalid; and a known field that holds a negative integer (other than a wall time or a zone), a float, a tag or `false`, each invalid;
- a change whose clock has a negative wall time, which is valid, one with wall time −2^63, and one below that, which is invalid;
- an add-node with a file's modification date at key 6, also a negative one, and one whose value isn't an integer or is below −2^63, which is invalid;
- an add-node with a creation time `[wall, counter]` at key 5, one with a negative wall time, which is valid, one with wall time −2^63 and one below that, which is invalid, one with a later time that readers clamp, and one with a malformed time, which is invalid;
- a set-data whose replaces list names a version of another node, which kills that tag, stays valid and touches nothing else of the other node;
- [tag membership checked against the log](../storage-sync-verification.md#merge-semantics), including a removal delivered before its add, and a concurrent add of the same fact;
- labels of the hierarchy with an edited text: `description` renamed to `note`, where old descriptions, `desc`, typing either text, listings and opening the graph again work as [System nodes](labels-and-system-nodes.md#system-nodes) says;
- the types that `ge` finds for small samples of each kind of file, a bookmark, a note that starts with a URL, a number, an empty file and bytes that aren't text; and a text that is reused by an import and one whose label isn't;
- fixtures with twins, a plain label with a long text whose blob is missing, a semantic label with several names and one with none, an edge whose label's creation hasn't arrived, a system label on an edge, and a stub.

**Large changes:**

- a change larger than the item cap, stored in rows, with the same bytes in both programs;
- a change of 4,294,967,236 bytes, and one that is a byte longer, which has no id. The files can't hold them, so each program tests this itself, if need be with a smaller limit;
- an action at the item cap, and one that is a byte longer, whose change has no id; also a key and a top-level item that isn't a map, over the cap;
- a change over the item cap in a segment of its own, and a segment of several changes over 4 MiB;
- the import as one large change with the import flag;
- a declared count inside an item larger than the decoding window, which is over the cap; and a valid change whose action array counts more actions than the window has bytes;
- a large segment fetched in ranged `GET`s with an interruption, and one that is junk;
- a reader that is killed while it applies a large change, and a writer that is killed while it writes one;
- a rebuild that refuses before it empties anything: with a change that a newer program applied and this one can't read, with a damaged change, and without enough space;
- a rebuild that replays a large change, and one that is interrupted, also with a clock that was set back;
- a writer that waits for a long change, and one that fails because no long change is running;
- a change over 512 MiB, which the writer refuses, and one over 64 MiB, which it warns about;
- reads from a second connection during a large change, and the WAL limit after it.

**Segments and statuses:**

- a segment without changes, which is valid; one of five and one of seven elements, each invalid; one whose first position is 0 or above its last, which is invalid; and one whose first or last position is `true`, which is invalid also where the name says 1;
- a segment under the name of another device or position, whose envelope opens and which is invalid;
- a name with a position of 2^63 or more;
- a segment that holds a change without an id among others, an invalid one, one with an unknown key and one of an unknown format version, where every other change applies, and the kept ones have their bytes unchanged;
- a segment with more and one with fewer changes than positions; a segment that holds the changes of several others, where a reader fetches all of them and takes each change once, also when the others are deleted before or after it read them; and objects under `merged/`, which a reader ignores without a notice;
- a status with an unknown trailing element, which survives a retirement, and a directory with one, which survives a join;
- a graph with a newer object format directory, where a reader reports an upgrade.

**Encryption.** Its vectors are in `encryption.json`, and are generated with the Python `cryptography` package. Swift checks them with CryptoKit, and Haskell with `crypton`.

- Derivations, for a fixed graph id and key `K`: its key id, encryption key `E`, and name key `N`.
- Padmé for 8, 9, 15, 16, 17, 255, 256, 257, 511, 512, 4,096, 65,535, 65,536, 65,537, 4 MiB, 4 MiB + 1 and 2^31 + 1.
- Names, for every blob and segment vector, a status and a directory. Each envelope has a fixed salt that is given in the vector.
- Whole envelopes: every segment vector sealed with `K`; blobs of 0 and 1 byte; blobs whose framed plaintext before padding is exactly one chunk (65,528 bytes of content), and one byte more; and a blob of several chunks, about 300 KiB, whose byte `i` is `i mod 251`, given by its length and SHA-256.
- Junk, each with its expected outcome: a flipped authentication tag; a dropped, repeated or swapped chunk; a cut at a chunk boundary; an extra chunk after the last; a last-chunk flag on an earlier chunk; padding that is not zero; a padded length that isn't `padmé(L + 8)`; an `L` that is larger than the body; the wrong kind for a name; envelope version 2; an unknown key id; a blob under another blob's name; and an envelope for another graph id.
- Key codes: that of `K`; the same in upper case, with spaces, without hyphens, and with `o`, `i` and `l`; a wrong check character; and a last character whose spare bits are not zero.

**Tests of syncing** run on the in-memory store, and as whole engines in `verification/engine/`. They cover:

- **the acceptance test:** runs with disks that go back unnoticed and with cloned databases. Every run must end with the same graph on every device, holding every edit that any device had sent or still held;
- a crash after each request of an upload, a status write that is refused, and one whose answer is lost;
- [conditional retries](../storage-sync-verification.md#retrying-a-conditional-write), including retirement in either order and simultaneous directory additions; [AGENT CHOICE: conditional-write-failures]
- a segment that is uploaded but never announced, which others find in the next listing of that log, or at the latest in the next complete listing;
- a status whose count falls, after which a new segment takes a position that readers had passed;
- a [missing own status](../storage-sync-verification.md#recreating-a-missing-status);
- a removal that arrives before its add, before an add that waits for an upgrade, and in a rebuild; [a removal that names an unsent add](../storage-sync-verification.md#changes-named-by-their-hashes) of a copy;
- a change dated ten years ahead, which applies at once and leaves the dates of later changes alone, on its own device after its clock is corrected and on others;
- a power failure after each commit, where every edit whose command had returned is there, and no segment is marked as read whose changes are missing;
- last ids: a status never names a change that isn't sent, and names one that came from another device;
- each kind of loss: some segments, statuses, blobs, an older bucket copied back, and an emptied one. Then a repair on each device and backup, also interrupted at each step and while others write, after which the bucket holds every change and file that any of them held;
- a repair that lacks nothing still writes its status;
- a repair with a change that waits for an update and names a file, then the update, the notice, and a second repair;
- a device that joins while segments are missing, and one that is interrupted;
- a merge of two graphs, of a graph with its copy, and of a source whose id is retired;
- a move and a merge that are killed at every step, also between the transaction and the removal of the origin, and whose origin can't be removed. After `ge sync resume` and the next start, the graph is at the new place; [AGENT CHOICE: place-in-the-entry]
- a backup from before a merge or a move, put back at its path before and after the origin is removed, for a graph that was synced, local or retired; [AGENT CHOICE: place-in-the-entry]
- a join that is killed between the entry and the database, also where an older entry was, and then run again; [AGENT CHOICE: place-in-the-entry]
- a merge and a move of a graph that was synced, where another device makes a complete listing at every step, before and after the repair marks what is missing. No device may report a loss that isn't one, apart from a change that waits for its file while a later one is already sent, and an edit made meanwhile is sent afterwards; [AGENT CHOICE: files-beside-changes]
- a move to another bucket with a device that is changed late, and an entry that names another graph or bucket than the database, without an origin, where the engine makes no request; [AGENT CHOICE: remote-changed]
- a change that is held back because of its file or its validation, while later ones are sent. Other devices report it as missing or not sent yet, until it is sent; [AGENT CHOICE: held-back-changes]
- a listed segment of an unknown format version, while which no change is reported as missing;
- a segment and a file that are damaged after some devices read them: the notice names the object, a repair alone changes nothing, and after deleting it a repair on every device brings it back;
- a retirement that races an upload, a rejoin with unsent changes, and a rejoin of a device that isn't retired;
- a sent change that the bucket has lost, whose notice the user dismissed: retiring is refused, and works after a repair. The refusal isn't built yet;
- the conditional writes of the `file:` store.

`Nodal/GraphKit/Tests/EndToEndTests` runs `ge` and `graph-syncd` together as several devices. It uses `file:` endpoints, a key store in a file, never the real Keychain, and a scratch `XDG_DATA_HOME`. With encryption, it covers the following:

- [key delivery](../storage-sync-verification.md#who-created-the-directory) while an active engine still lacks its graph key, with discovery falling due and no foreground event; [AGENT CHOICE: keychain-recheck]
- two copies of a local graph racing `ge sync add` into one empty prefix, with one key and with two, including a crash before the create, a lost response after it, and a restart of the losing copy. One goes on, the other stops with `graph-already-exists`, and `ge sync join --merge` then works on it; [AGENT CHOICE: first-sync-pending]
- a lost response to the create, followed by a look before and after another device joined: the creator goes on in both cases;
- `ge sync add` without a network on a copy whose original was added before, which stops at the first-sync check;
- `ge sync add` a second time on the same directory, and on a backup of a synced graph, which change only the configuration;
- a graph and its copy, both edited, where the second `ge sync add` refuses and changes nothing, and the merge brings every edit to both, whichever was added first;
- repairing an emptied bucket with the graph's key, and replacing a key by moving to a new graph with `ge sync join --merge`;
- a Keychain item whose 32 bytes do not derive its account's key id, refused with `invalid-key-item`; [AGENT CHOICE: local-key-lookup]
- a check that no object in the bucket contains a known label, node id, device name or blob hash in the clear.

## Gates

Questions that must be answered before real data syncs, or before the owner's graph is migrated, are listed under Open questions. Each of these points also needs the following.

- **Before the format was frozen** (done, 2026-12-26): both implementations pass the regenerated vectors and fixtures.
- **Before real data syncs:** version-1 writers follow the writer rule for blobs: a writer refers to a hash only when it holds the blob, or when the hash is current. Two more:
  - With a hash as the name of each change, `verification/engine/` runs the real Swift engine without a failure (done at 9fc36a59, disk restores and clones included; repeat it when the engine changes).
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
- **Before the owner's graph is migrated:** the format is frozen and the owner is comfortable with it. The graph's data files must be on the device, because every blob is stored. The graph is imported only after a trial on a copy. `check-types` has run on the graph imported for the trial, and the owner has looked at its list.

# The operation log as the definitive copy: design draft (Fable)

Written 2026-11-02 for the owner's decision of the same day: the operation log is the definitive copy of a graph, the materialized SQLite tables are derived from it. This draft works out what `docs/storage-sync.md` and the decision log must become under that decision and its nine answers, treating the answers as requirements. Section 1 is the summary, section 2 the numbers, section 3 the spec changes section by section, section 4 the choices with options and recommendations, section 5 the numbered open questions, section 6 what the answers did not anticipate, section 7 the code that helps or hinders. Nothing in the repository was edited.

Terminology used below. The **log** of a graph is the set of its operations; a **complete** copy of the log holds, for every device id that ever wrote, every seq from 1 to that device's last. A device **keeps the log** when it keeps every operation it has applied; every device keeps its **own** operations forever (section 4.B). The **remote** is the bucket prefix; a **log archive** is a plaintext copy of the log in the bucket's layout (section 3.12).

## 1. Summary

The decision removes more than it adds. The spec today has one source of facts in transit (operations) and another at rest (tables), with a family of procedures that regenerate operations from tables whenever the two must be reconciled: seed operations on switching to synced, re-seeding a lost remote, the five-step join of a re-seeded remote, `join --merge`, and the own-remote check's "the remote lost data: stop". Once the log is definitive and every device keeps its own operations, every one of those procedures is replaced by copying operations that already exist:

- **Local mode writes operations.** Every write transaction appends its change to `op` and advances the device's version vector entry, in both modes. The only remaining difference between the modes is whether an engine syncs the graph.
- **Switching to synced writes nothing to the graph.** It sets the flag, creates `blob_want` and makes the key; the engine uploads the log from seq 1. No seed, no re-tagging, no `next_seq` reset. `--import-node-files` is an ordinary (large) change, the first operations of the graph's log.
- **`op` is the log.** Own operations are never deleted; received operations are kept when the device keeps the log (`meta.keep_log`), and otherwise only until applied, as today. Rebuilding replays `op` when the local copy is complete, without the network.
- **A lost remote is restored**, not re-seeded: `ge sync restore` uploads every operation the remote lacks from a complete local log or a log archive, under the same graph id. A device whose own uploads were lost with the remote re-uploads them from its own operations; the own-remote check's "remote behind: stop" becomes "remote behind: re-upload".
- **Joining is a rebuild** of an empty store (from a snapshot, as the compaction proposal already proposed); **merging two graphs is the union of their logs** (`join --merge` uploads the merging graph's operations under their original device ids); nothing re-adds facts from tables anywhere.
- **Snapshots, compaction, groups, encryption, version vectors and the operation format are unchanged**, except: compaction builds snapshots from the local log when it is complete; the status object gains a `keeps_log` element; the blob garbage collector arrives with a safety condition stated now; and one permanent rule is added so that purging can be built later: a reserved **redacted** action kind and a generalized **same operation** rule (section 4.G).
- **The local log stays in the clear**, like the tables; encrypting it would mean giving `ge` a key, a SQLCipher dependency in two build systems, and protection no better than FileVault and iOS data protection already give (section 4.F).

What the owner's answers did not anticipate (section 6, in short): a graph whose devices are all transit-only and whose remote is lost without a backup loses the facts of devices that are gone, not only history; `join --merge`'s matching of plain labels by text is lost under log union (duplicates count as one anyway, `mg` folds them); a lost graph key no longer loses the history, since a device with a complete plaintext log restores under a new key; the blob collector needs a rule for writers that refer to a hash by name (`mg` copies data by hash); the import becomes a 20 to 25 MB change in one transaction; and "local" graphs now take a new identity on copy like synced ones (cheap, but it rewrites the log).

## 2. Numbers

Measured on the owner's `pictures` graph (node files, read-only, 2026-11-02): 30,598 nodes, of which 882 are the date tree's structure (`import-dates`, 8 years, 76 months, 797 days); 180,445 edges, of which 38,612 leave a date-tree node (node files record each edge in both endpoint files, which is where the figure of about 74,000 comes from); 141,833 other edges with 74,942 distinct labels, 5.16 MB of label text in all (median 72 bytes, longest 724, 153 over 256 bytes); 25,456 data values, 49.4 GB in all, of which 1,915 are at most 1 KiB (91 KB together) and 5 more at most 4 KiB.

The import under the decided formats (labels as nodes, set-data with hash, size and inline content of at most 1 KiB, add-node with an optional time), using the decided CBOR shapes (a node id is 13 bytes encoded; an add-edge action about 45 bytes; an add-node with a time about 29; a set-data with hash and size about 60, plus the inline content):

| What | Count | Bytes |
|---|---|---|
| add-edge (content edges) | 141,833 | 6.4 MB |
| plain label nodes: membership edge, add-node, inline set-data with the text | 74,942 each | 3.4 + 2.2 + 4.6 MB + 5.2 MB of text |
| add-node for content nodes (one per date-tree instant, T8) | 38,612 | 1.1 MB |
| set-data for blobs (hash and size) | 25,456 | 1.5 MB |
| inline data values | 1,915 | 0.2 MB |
| **Log after import** | about 357,000 actions | **about 24 MB**, 6 parts of 4 MiB |

So the definitive copy of the whole graph is 24 MB (the node files are 23.6 MB of JSON), and a complete local log costs every device that keeps it about that plus growth. The materialized tables with their indexes will be two to three times the log. Growth: an ordinary command is one operation of 50 to 150 bytes; the compaction proposal's reference workload (124,000 operations a year across three devices) is 20 MB a year; a graph that reached 30,000 nodes over several years is well under that. A snapshot of the imported graph is about the same size as its log (every fact is live). None of this changes the compaction or snapshot numbers, which were computed on a larger reference graph.

Applying the import as one change: the groups proposal measured about 1 s per 2 to 4 MiB of operations on this Mac, so about 6 to 12 s in one transaction, with a WAL of up to about 300 MB (twelve times the change) that `journal_size_limit` gives back.

Encrypting the local log, were it done: ChaCha20-Poly1305 runs at about 1 GB/s, so 24 MB is 25 ms once and a few microseconds per operation; the cost is not CPU time (section 4.F).

## 3. Spec changes, section by section

Each entry says what goes and what replaces it. "Unchanged" sections are listed only where the reader might expect a change.

### 3.1 Introduction and Scope

Goes: "metadata in a SQLite triple store materialized from an operation log" stays true and becomes literal; the "Decided, not yet in this text" list gains this decision. The scope bullet "All structure and metadata replicate to every device" gains: "and so does the log, to every device that keeps it; every device keeps at least its own operations".

New opening statement, replacing the sentence in Local database quoted below: **The operation log is the definitive copy of a graph.** A graph is the set of its operations (complete history, section 3.14); the materialized tables of any device are a function of the operations it has applied and can be rebuilt from them. The log exists in the remote (encrypted) and in the local databases of the devices that keep it (in the clear), and a log archive is a copy of it; any complete copy restores the others.

### 3.2 Identifiers and clocks

Unchanged. One consequence worth stating: the device id rules ("no two databases may ever write under the same device id") now bind local graphs too, since their operations are kept and may be uploaded later (3.6).

### 3.3 Operations

Format: unchanged, except the reserved action kind 0 for purging (section 4.G, R2) and the generalized same-operation rule (R3), both permanent, both small.

"An operation is at most 64 MiB encoded; the writes that re-add a whole graph, which may need more, are split (see Seed operations)" goes with the seed section; the groups proposal's text ("a change is one operation or a group") replaces it, and the import is simply a large change.

### 3.4 Merge semantics

Unchanged. "Tombstones are never pruned in format version 1" goes as the compaction proposal says (local policy; in both modes the pruning statement applies, since in local mode the own version vector entry covers every own operation).

### 3.5 Local database

Goes: **"The materialized tables are the local truth; operations are kept only in transit."** and its paragraph. Replaced by:

**The log is the truth; the tables are derived.** The `op` table holds the device's log: every operation the device ever wrote (own operations are never deleted, in either mode, and survive upload, a new identity and a rebuild), and every operation it has applied from other devices when `meta.keep_log` is 1 (received operations are then kept after they are applied; when it is 0 they are discarded once applied, as today, except those not fully decoded, which are kept until an upgrade applies them). `keep_log` is a setting of the device, which clients write; turning it on starts a backfill (3.13); turning it off deletes nothing (deleting the kept history is a separate, explicit action). A fact is stored once in the tables, as a tag row naming the operation that created it, and once in the log, in that operation.

**What is kept where.** The tables hold the current state and are indexed for queries; the log holds history and is indexed by `(device, seq)` only. Readers of history (a view of the graph at an earlier time, finding when a fact was removed) replay the log, or the part of it after a snapshot, into a scratch database; no query of the current state reads the log. Creation and modification times are cached in the tables (decided 2026-11-01), so the one history question asked on every listing needs no log.

Schema: `op` keeps its shape. `meta` gains `keep_log (INTEGER 0/1)`. `sync_state` loses `join_saved_state` and `join_uploading_blobs` and gains `log_complete (INTEGER 0/1: every operation up to the version vector is in op; the engine maintains it)` and `blob_repair (INTEGER 1 while the engine uploads referenced blobs the remote lacks, see 3.10)`. Notice kinds `join conflict` and `join incomplete` go; `remote repaired` (the own-remote check re-uploaded operations) and `log incomplete` (a restore or merge was asked of an incomplete log) come. An index `op_time (hlc_wall, hlc_counter)` is worth adding when the first history reader is built; it is local.

Durability before upload: unchanged (the cut is still recorded with `synchronous = FULL` before upload, for the same reason). "Recording `uploaded_seq` and deleting the uploaded operations from `op` is one transaction" becomes "Recording `uploaded_seq` is one transaction; nothing is deleted."

Transaction length: as the groups proposal says; the import of node files joins the list of transactions that are one change and long.

### 3.6 Copies of a database

"A local graph has no operations: it only takes the fresh device id and the new marker, and keeps its tags" goes. A local graph has operations, none uploaded (`uploaded_seq` is 0), so taking a new identity renumbers all of them by position, which with nothing uploaded is the identity on seq: only the device bytes change, in `meta`, in every own operation's encoding (key 1 and the tags of its removals) and in the tag rows. For the imported graph that is re-encoding 24 MB and updating about 360,000 rows, a few seconds, once, on the rare occasion of a restored or copied database. The alternative, keeping the device id of a never-uploaded copy, would let two copies later both upload seq 1 under one id, which is the one thing the rule exists to prevent; so the cost is accepted.

Own operations at or below `uploaded_seq` keep their old device id and stay in `op` (they are history of the old id, uploaded or not); both implementations already keep them (`renumberOwnOperations` in `cli/src/DAL/SQLite/Database.hs`, `takeNewIdentity` in `Nodal/GraphKit/Sources/GraphStore/GraphStore.swift`).

**The engine double-checks against the remote.** "If the remote's highest own seq is below `uploaded_seq`, the remote has lost data or is the wrong one: the engine stops syncing and reports it, since uploading would leave a gap no device can fill (re-seeding is the recovery)" goes. Replaced by: the engine lists its own segments from the start and compares them with its own operations (which it has, all of them). Operations the remote lacks are uploaded again, exactly as a first upload would write them (the same cut points from seq 1 give the same segments), and a `remote repaired` notice names how many; a segment holding different bytes for an own seq (by the same-operation rule) is a copy, as today. Since a wrong remote (another graph's) fails the graph-id check of every segment and has no key record for this key, "or is the wrong one" is caught before this check. A device whose own operations are complete by construction can always repair its own prefix; what it cannot repair is other devices' prefixes, which is what restore (3.9) and the status object's `keeps_log` (3.15) are for.

### 3.7 Modes

Goes: "local: Commands update the edge, node and data tables directly and write no `op` rows", "synced: every write transaction also appends one `op` row", and the whole paragraph on switching ("writes seed operations that re-add every live edge, node and data value under new tags and remove the local tags … `next_seq` restarts at 1"), and the **Seed operations** paragraph.

Replaced by: `meta.mode` says whether an engine syncs the graph. In both modes every write transaction appends its change to `op` (one operation or a group), advances the clock and `next_seq`, and sets the own version vector entry (the existing rule). In synced mode the writer also posts the change notification, and clients may want blobs. Switching a local graph to synced sets `mode`, creates `blob_want` if missing, and makes the graph's first key (encryption design); the engine then uploads the log from seq 1 like any backlog, as one or more segments cut at the usual boundaries. Every fact in the database was always backed by an operation, so nothing is re-added, no tag changes, and `next_seq` continues. A graph switched on two copies of one database is the copy case (3.6), caught by the marker or by the own-remote check.

Whether `meta.mode` should survive at all is section 4, question 4; this draft keeps it with the smaller meaning.

### 3.8 Applying an operation, rebuilding

Applying: "if it was not fully decoded, keep it in `op`" becomes "keep it in `op` if the device keeps the log or it was not fully decoded". Otherwise unchanged (groups proposal's version).

**Re-applying kept operations after an upgrade**: "Operations that are now fully decoded are then removed from `op`, unless they are own operations not yet uploaded" becomes "… are then removed from `op` unless the device keeps them (own operations, or `keep_log`)"; their `fully_decoded` is set to 1.

**Rebuilding**: "the materialized tables are a function of the operations in object storage plus the own operations not yet uploaded" becomes "a function of the log". A rebuild (in one transaction: `maintenance = 'rebuilding'`, empty the tables, the version vector and `deferred`, keep `op`) then takes the cheapest complete source:

1. **From the local log**, when `sync_state.log_complete` is 1 (and on request, `--from-log`): replay every row of `op` in an order that respects each device's seq order (for example by `(hlc_wall, hlc_counter, device, seq)`), in batches of about a second, with the groups rule (a change applies whole) and the drift rule (an operation ahead of the clock is deferred as when received). No network. The replay is the same code path as applying received operations, with `op` as the source instead of a segment, which is also what `finishRebuild` does today for own operations.
2. **From a snapshot and the segments above it**, as the compaction proposal specifies, when the local log is not complete. A device that keeps the log then also backfills (3.13).
3. **From the whole remote log** on request (`--from-history`), as today.

A rebuild never needs a `join`-style merge afterwards: own operations are in `op` and are replayed with everything else (in case 2 they come back from the remote or, above `uploaded_seq`, from `op`, as today).

**Joining a graph** (a new device): create an empty synced store with the graph id and `maintenance = 'rebuilding'`; its first sync is a rebuild by case 2 (or 3). This is the compaction proposal's rule and needs no change here.

### 3.9 Re-seeding a lost remote and joining it: removed

The whole section goes (re-seeding, join steps 1 to 5, `join_saved_state`, `join_uploading_blobs`, the 10-minute drift wait, `join incomplete`, `join conflict`, "History before the re-seed is lost"), together with decision 4.5 and the re-seed parts of the encryption design ("a re-seed always makes a new key", "a surviving device can re-seed under a new key, losing history") and of Running a recovery. Replaced by two procedures that copy operations:

**Restoring a remote** (`ge sync restore <dir> [remote options]`, and the app's Recovery section). When the remote is lost, damaged, or being moved to another bucket or provider, one device with a complete local log (or a log archive given on the command line) uploads to the given prefix, under the same graph id, every operation that prefix lacks: for every device id in its log, the segments cut from seq 1 by the usual rule (so a device whose own uploads are already there meets identical segments), every blob it holds that a live data version references (3.10), the key record of each key it holds (encryption design, Keys in the bucket), and a status object for every device id that has none, with `head` at that id's last seq in the log, and `retired` as its local `device` table records. Then it builds a snapshot. The restoring device's own `uploaded_seq` is set to its last seq. It is a deliberate command, never automatic, because writing under other devices' prefixes is otherwise evidence of a copy. Other devices need nothing: at their next start the own-remote check finds their segments holding exactly their operations (and uploads any the restorer lacked, 3.6), the status rules of the devices design handle a status written by another device (its head is at or below their `uploaded_seq`, so they write it again), and their version vectors already cover what the restore uploaded. Restoring under a **new key** (every key lost): the same command with a fresh first key; since the local log is plaintext, nothing is lost but the old key records; this replaces the encryption design's "re-seed under a new key, losing history".

Blobs the restorer lacks: every engine runs **blob repair** when asked (`sync_state.blob_repair`, set by `ge sync repair-blobs`, by the app, and by the engine itself after its own-remote check repaired anything or after a restore): it lists `blobs/v1/` once and uploads the referenced live blobs it holds that are missing, beside its other work, with its own backoff. This is join step 5 made a standing duty, and it is also what makes the collector's invariant hold (3.10).

**Merging graphs** (`ge sync join --merge <dir> <graph id>`, allowed for a local graph by setup answer 3). The merging device's graph takes the target graph id and uploads its complete log to the target prefix as restore does: every operation of every device id in its log, under those ids (a device id is random, so ids of two graphs never collide, and tags stay unique), with statuses for the ids that have none. From then on it syncs the target as an ordinary device: its own id continues its own seq, `uploaded_seq` is its last seq, its version vector stays (entries for the source graph's other devices are correct, since their operations are in the target now), and it downloads the target's other devices as any device does. Other devices of the source graph that should follow point at the target the same way and find their operations already there. Facts of both graphs coexist by union; system nodes with fixed ids become one node with several tags; plain label nodes with the same text are twins, counted as one by hash (labels decision 1) and folded by `mg`. Merging needs a complete log: a local graph always has one; a synced graph that does not keep the log first completes it from its old remote (3.13) or refuses with `log incomplete`.

### 3.10 Blobs

Goes: "Garbage collection of blobs no longer referenced by any `data` row is not part of version 1; a later version will add it together with compaction, since an old operation may still refer to a blob" and the compaction proposal's "every blob an operation ever referred to is part of the history while data is kept forever".

Replaced by: **The log is definitive for metadata only.** A blob is **live** while some live data version of some node (batch 2's register) refers to it; a blob that is not live may be deleted, locally and remotely, and the history then keeps only its hash and size (and inline content, which is in the operations and never collected). Readers that meet a data version in the history whose blob is gone get a readable "content no longer kept" with the hash.

**Collecting remotely** (an engine with delete rights, in a pass like compaction): a blob may be deleted from `blobs/v1/` when it is not live in the collector's state, and every non-retired device's status object publishes a version vector that covers the operation that made it unreferenced (the same condition as trimming), and the collector's version vector covers every head it knows. The condition is what makes concurrent references safe: a device that could still write a set-data referring to the blob by hash without holding the blob (`mg` copies data by hash, decided 2026-11-01; `cp`; resolving a conflict by choosing a version) has, by then, applied the operation that removed the last live reference, so the value is no longer live on that device either and such a command finds nothing to copy. What remains possible is a **reference to a hash from history** (restoring a deleted version, a later feature): writers refer to a hash only when they hold the blob or the hash is live, else they refuse with a readable error; and the upload rule (a referenced blob is uploaded before the segment) stays, so a resurrected blob the writer holds is put back.

**Collecting locally**: a blob file that is not live and not referenced by an own operation not yet uploaded may be deleted at any time (local policy, like eviction). Pinned wants (`pin_all`) pin only live blobs.

Restore uploads live blobs only; the history's dead blobs are not restored, which is what requirement 4 says.

### 3.11 Encryption

The bucket side is unchanged (every object an envelope). The local log is stored in the clear, like the tables: no change to the design, one sentence added to Scope ("The local database, including its log, and blob files are not encrypted by the protocol"). The encryption design's re-seed paragraphs go (3.9); "A lost key" becomes: a device with a complete local log restores the remote under a new key, keeping the history; without one, the history is readable only as far as the devices' tables and own operations go. What encrypting the local log would cost is section 4.F.

### 3.12 Object storage, discovery, upload

Layout, segments, discovery and upload: unchanged. Upload generalizes in one place: the engine can write segments for any device id in its log (restore, merge), and the own-remote check tolerates finding its own operations under its prefix whoever wrote them (it already does: "holds exactly the local operations").

**Log archive** (new paragraph). A log archive is a directory with the bucket's layout under `ops/v1/`, holding plaintext segments (the segment plaintext format, named `<seq end>-<seq start>-<BLAKE3 prefix of the plaintext>.seg`), and optionally `snapshots/` and `blobs/` (plaintext, named by content hash). `ge log export <dir> <archive>` writes one from a complete local log (refusing an incomplete one unless `--partial`); `ge sync restore <dir> --from <archive>` and `ge sync rebuild --from <archive>` read one; a copy of the bucket (rclone, as compaction question 10 recommended) is the same layout encrypted, and the restore reads it too when the device holds the keys. So requirement 5's two forms of backup are one format in two states, and one reader covers both. Time Machine copies of a graph directory also work as backups, through the copy rules (a restored database takes a new identity and its log is complete if it was).

### 3.13 Compaction and snapshots

The combined proposal stands with these amendments:

- **History is complete (permanent)**: unchanged in substance; it is the reason restore can exist. Its "as the same operation" now refers to the generalized rule (section 4.G).
- **Building a snapshot**: "A builder computes a snapshot from object storage only, never from the tables" becomes "from the log, never from the tables: from the local log when it is complete (`log_complete`), else from object storage". The scratch database stays (the reasons stand: a snapshot must be what a fresh replay gives); with a complete local log it costs no download.
- **Trimming**: unchanged conditions. A device that keeps the log and trims (or applies a trimmed segment) replaces the bytes of its local row; two encodings are the same operation.
- **Backfill** (new): a device with `keep_log = 1` whose log is not complete (it started from a snapshot, or turned the setting on later) fills `op` in the background: for each device in its version vector it lists the prefix from the start, fetches the segments whose range is not wholly in `op` (a `(device, seq)` count over the range), and inserts the rows without applying them (they are covered by the version vector), setting `fully_decoded` by decoding; it sets `log_complete` when every device's count matches its entry. It runs beside discovery at low priority and never blocks uploads or wants. Merged segments make it cheap (one 4 MiB object per 4,096 operations at the top level).
- **Compacting from the local log**: a compactor with a complete local log can build merged segments from `op` instead of fetching inputs, but the deletion rule stays as written (it justifies deletions only by segments it wrote or opened in the pass), so this is an optimization of fetches only.
- **Tombstones**: unchanged; the pruning statement runs in both modes.
- **Starting from a snapshot**, step 4 ("deletes from `op` every kept operation of another device that `V` covers"): becomes "marks them fully decoded if the builder could decode them; a device that keeps the log keeps the rows".

### 3.14 Atomic groups

The combined proposal stands. Its section "Writes that re-add a whole graph" (switching, re-seeding, the merge of a join as one change each) goes: none of them writes operations any more. The import of node files is one change written as a group, which the proposal already covers for any large change. Its amendments to taking a new identity, joining and the own-remote check apply as written, minus the join. Decision 3.4 reads "one command is one change" unchanged.

### 3.15 Devices (status objects, retirement)

The devices design stands. Two additions:

- Element 8 of the status, `keeps_log` (uint 0/1), appended (readers ignore elements after 7, so it is compatible with the design as drafted and must be decided before the freeze only because the design is not built). The sync page shows which devices keep the log and warns when none does; restore and merge read it to tell the user whether a complete log exists anywhere; later, purging uses the same position for acknowledgements.
- Retiring a device whose status says it kept the log may remove the last complete copy; the sync page says so.

Rejoining after retirement stays "take a new identity" (devices design), which keeps the old id's operations in `op` as history and renumbers the unannounced ones; nothing changes.

### 3.16 Version vectors

Unchanged. The own entry is maintained in both modes (it already is in synced mode; `advanceOwnVersion` in the CLI and `WriteTransaction.commit` in GraphKit just lose their mode condition). `log_complete` is defined against it.

### 3.17 Timestamps (requirement 9)

Decided: times travel in an optional field on add-node; a time later than its operation is clamped. Open: a flag on the operation meaning "this operation's clock counts for no node's times", or a per-node rule.

What the new decision changes: the writers that needed "my clock counts for nothing" in bulk were the three seed writers (switching, re-seeding, a join's re-adds), which re-added every node of the graph under a fresh clock. They no longer exist: a switch uploads the original operations with their original clocks, a merge uploads the source graph's operations, and there is no re-seed. The remaining writers of times other than the clock are the node-file import (every add-node it writes carries a date-tree instant, one action per instant per T8) and `mg` under T10 (the survivor takes the merged node's earlier creation time: one add-node on the survivor with the field). Neither wants the whole operation's clock ignored: `mg`'s other actions are real modifications made now, and the import's data and edges are what T6 calls "unknown", which is a value, not an absence of the operation.

Recommendation: **the per-node rule, with the field also allowed on set-data**, and `null` as its "unknown" value. Reader rule: an add-node or set-data with the field sets the node's time from the field (a `null` counts for nothing); without it, the operation's clock counts. The import writes the field on every add-node (the instant) and `null` on every set-data; `mg` writes the field on the survivor's add-node. No operation-level flag, no second concept, and nothing in the format that exists only for a writer that no longer exists. The flag's one remaining merit, that an import could mark its single operation once instead of 30,000 times, costs about 4 bytes per action, 150 KB in the import. If the owner prefers the flag, the decision above is unaffected; the log being definitive only removes the flag's main constituency.

### 3.18 Processes on one device, sync configuration, command-line behavior

Commands on a Mac: `ge sync set-credentials`, `add`, `remove`, `join` (with `--merge`), `status`, `dismiss`, `rebuild` (`--from-log`, `--from-history`, `--from <archive>`), `restore` (replacing `reseed`), `repair-blobs`, `keep-log on|off`, `rotate-key`, `snapshot`, `retire`; and `ge log export <dir> <archive>`, which needs no engine (it reads the database). `ge sync status` shows whether this device keeps the log and whether its copy is complete, and which other devices keep it. Recovery entry points: rebuild and restore (and merge) pause the graph's engine as today.

`ge --new --sqlite` creates a local graph that writes operations from its first command; `ge --import-node-files` writes the import as the graph's first change. A local graph gains a `sync.lock` only when first synced, as now.

### 3.19 Decision log entries affected

"Already decided": "Data and blobs are kept forever for now; this may be relaxed later" becomes "metadata forever, blobs while live"; "The complete operation history is kept forever (it may move to colder storage later)" gains "and is the definitive copy; purging on purpose is a later, explicit action". 4.4's "seed operations carry original creation times" narrows to the import and `mg`. 4.5 (joins and drift) is moot. 5.2's "re-seeding stays a deliberate command" becomes "restore stays a deliberate command". 6.6, 6.8 and 6.9 stand. Encryption answers 4 and the lost-key text change as in 3.11. Compaction questions 4 and 7 (rebuild from a snapshot by default; snapshots from the log) stand with the local log as the first source. Groups question 6 stands; its join wait is moot. Labels v2's "join --merge matches plain labels by text" changes to twins folded by `mg`. The labels v3 trimming rule is subsumed by the same-operation rule of 4.G. T1 ("every operation is kept in cold storage") is satisfied by the remote and by any full-log device.

## 4. The choices, with options and recommendations

For each: the options, lasting complexity (concepts, exceptions, maintenance) separately from implementation effort and runtime cost, and a recommendation.

### 4.A Where the local log lives

**(a) The `op` table** (recommended). The row is written in the transaction of the change, as today; backups go through an export (3.12) or the remote. Lasting: no new concept, one table with one lifetime rule ("own forever, others when keeping the log"); SQL over history when wanted; the same code path reads the log for replay, export, restore and snapshots. Effort: a few deleted lines (3.5, section 7). Runtime: the database grows by the log (24 MB now, a few MB a year); SQLite is indifferent to 500,000 rows.

**(b) Plaintext segment files under `<graph>/log/`**, mirroring the bucket, with `op` kept for operations in transit. The owner's phrase "a copy of the log files" suggests this, and it makes a backup a `cp -r`. Lasting: two representations of one log, and every reader of history (replay, export, restore, time views) must read both; a second writer path (something must fold `op` rows into files, atomically with respect to a crash, in local mode too, where no engine runs, so the CLI must do it); file counts need local compaction (a segment per cut: tens of thousands of files a year, as the compaction simulation showed for the bucket); an open question of who merges them. Effort: a second store with its own fsync and recovery rules. Runtime: the same bytes.

**(c) Both**: the table as the log and the files as a cache for backup. Lasting: (b)'s two writers without (b)'s reason.

(a), with `ge log export` producing exactly the files (b) would keep, when a backup is wanted. A Time Machine copy of the directory is a backup too, through the copy rules.

### 4.B What a device keeps

**(a) Own operations forever; others by `keep_log`** (recommended). Lasting: one rule that makes every device able to repair its own prefix and makes the union of the devices' logs complete for every living device, which is what lets the own-remote check repair instead of stop, lets restore exist without a seed, and makes the writer of a fact the definitive holder of its creation. Runtime: the writer of the import holds 24 MB; any other device holds what it wrote.

**(b) Everything by `keep_log`, own operations deleted on upload as today.** A transit-only device whose uploads were lost with the remote has nothing to re-upload, so the old "remote behind: stop" and a re-add from tables would have to stay for that case. Saves a few MB on a phone.

**(c) Own operations until a full-log device acknowledges them** (through status version vectors), then deletable. The trimming condition's shape; principled, but it makes "can I repair my prefix" depend on the fleet's state at the time of the loss, and it needs a notion of "a full-log device exists" that (a) does without.

(a). The owner asked that each device choose whether to keep the full log; under (a) the choice is about other devices' operations, which is where the bulk is.

### 4.C A lost remote when no complete copy exists

If every device is transit-only, no archive exists and the remote is lost, the union of own operations restores every fact of every living device, and loses the operations of devices that are gone (lost phone, retired Mac), including facts that were live and that every device still has in its tables.

**(a) Accept and warn** (recommended): the sync page and `ge sync status` warn when no device keeps the log, `keep_log` defaults to 1 on Macs (and could default to 1 on iOS, at 24 MB), and restore reports what it could not restore (devices whose last head in the restorer's `device` table exceeds its log). Lasting: nothing.

**(b) Keep a seed as an escape hatch** (`ge sync restore --from-state`: re-add from the tables what the restored log does not reproduce, as the old join step 3 did). Lasting: the seed concept stays in the spec (operations that re-add existing facts under new tags with carried times), with its interactions with groups, times and twins; a second way to make a fact, kept for a configuration the warning can prevent. Effort: the code exists today (`reAddEverything`, `seedFromCurrentState`).

(a). The configuration is avoidable, the default avoids it, and the hatch is the concept the decision removes.

### 4.D Merging graphs

**(a) Union of logs** (recommended; 3.9). Lasting: merge is restore to another graph id; no seed; history of both graphs survives; same-text plain labels become twins, counted as one, folded by `mg` on demand (a `mg` per text, or a later bulk fold command that writes the same merges). Runtime: uploading the source log once.

**(b) Re-add from tables under the merging device's id** (today's `join --merge`), matching plain labels by text while re-adding. Lasting: keeps the seed concept and the five-step join for this one command; loses the source graph's history and times (except through the carried-time field on every add); the matching rule is one more special case.

(a). Twins are the decided answer for the same situation arising from concurrent creation, so merge adds no new case.

### 4.E Blob collection safety

**(a) Collect when not live and acknowledged by every non-retired device** (recommended; 3.10), plus the writer rule (refer to a hash only when holding the blob or the hash is live). Lasting: one condition shared with trimming, one writer rule. Runtime: a listing of `blobs/v1/` per pass and HEADs or a local index of what is remote.

**(b) Collect when not live for a grace period** (say 30 days). Lasting: a clock-based rule that is wrong for a device offline longer than the period (it may still copy by hash). Simpler to compute, weaker.

**(c) Never collect automatically; `ge blob gc` on request** with (a)'s condition. Same lasting cost as (a) plus a command; it defers the delete-rights worry to a human. Reasonable as a first step; (a) can be turned on later without a format change, since collection is policy.

(a) as the rule, (c) as the first implementation if the owner wants to watch it work.

### 4.F Encrypting the local log: what it would cost

Not recommended, as the owner decided; the costs, since they were asked for:

- **Key custody.** `ge` writes operations and must read them to replay and export, so `ge` would hold the key, which the encryption design keeps from it on purpose (unsigned, no data-protection keychain). A separate local key in a file under the home directory lies on the same FileVault volume as the database and protects nothing it does not already protect.
- **Mechanism.** Either SQLCipher (whole database: a fork of SQLite built into `direct-sqlite` for the CLI and into GraphKit; two custom builds to maintain, and the tables would be encrypted too, which the decision does not ask for) or column-level encryption of `op.bytes` (every history reader decrypts; SQL over the log is impossible; the row's `device`, `seq`, `hlc_*` stay in the clear).
- **What it protects.** The tables hold the current state in the clear, so an encrypted log hides only what the state no longer shows: deleted facts, old data versions' hashes and inline content, who wrote what when. That is exactly the set purging (4.G) removes on purpose; encryption of the log would protect against a device in the wrong hands with its passcode, which already has the state.
- **What the OS gives.** FileVault on the Mac; on iOS, files in Application Support are protected at rest (`NSFileProtectionCompleteUntilFirstUserAuthentication` by default), which is the class a background engine can live with.
- **Runtime.** Negligible (25 ms for the whole log).

So the cost is a key in the CLI, a dependency in two builds, lost SQL, and no added protection in the threat model the encryption design states. Purging covers the one case where history is more sensitive than state.

### 4.G Purging history: what the frozen format must allow, and a sketch

Per the owner's clarification, a purge covers the remote and the devices; backups are the owner's to update by hand.

**What purging means.** Removing, from every copy of the log that the protocol manages, the content of chosen actions (a deleted private file: its blob, its hash and size, inline content, the edges that named the node, the node's creation), while every reader keeps agreeing on the state and on the identity of every operation. A purged fact must already be absent from the current state (deleted), since readers replaying a redacted log must reach the state they have.

**What must hold in the format frozen now** (permanent; small):

- **R1. Identity and slots are untouchable.** A purge never removes a `(device, seq)`, never changes keys 0 to 4 and 6 of an operation, and never changes the length of its action array. So version vectors, the no-gap rule, groups, clocks, time cuts and tags of other actions are unaffected, and "History is complete" stays true as worded.
- **R2. Action kind 0 is reserved: redacted.** A map `{0: 0}` (nothing else) at any position of an action array. Every version-1 reader applies it as nothing, counts it as a known kind (the operation stays fully decoded), and keeps its position so tags `(device, seq, index)` of later actions are unchanged. A tag that names a redacted action is a tag whose add never happened: a removal that lists it tombstones it, harmlessly, and a reader never sees the fact.
- **R3. The same operation (generalizing the compaction proposal's trimmed-form rule).** Two encodings of one `(device, seq)` are the same operation when keys 0 to 4 and 6 are equal and their action arrays have equal length, and at each index the actions are equal after trimming (key 4 removed from a set-data when consistent) or at least one of them is redacted. Every comparison in the protocol (the own-remote check, compaction's copy detection, readers meeting two segments for one seq) uses it, after decrypting. The compaction deletion order gains, for equal range and key: "the set of positions `Y` holds redacted is a strict superset of those `X` holds redacted (with trimming as before)". Both are one rule each in two implementations, and both are needed now because old readers would otherwise take a redacted segment for a copy.
- **R4. Nothing else.** Snapshots are disposable (a purge deletes those that may hold the content and builds a new one); status objects are extensible after element 7 (acknowledgements go there); a purge record is a new object kind under a new prefix, which readers that do not know it ignore; encryption re-seals rewritten segments as compaction does.

Without R2 and R3, a purge built later could not rewrite a segment without every older reader treating it as a copy or an invalid operation; with them, the whole mechanism is later work.

**How it would work (not frozen).**

1. The user names what to purge (a node id, a data hash) on a device with a complete log. The device computes the redaction set: every action in the log whose node fields name the node, whose hash is the hash, or whose inline content is the content; and the blobs to delete. It refuses if any of them is live.
2. It writes a **purge record** (`purges/v1/<random id>`, encrypted, random salt) listing the `(device, seq, index)` triples and blob hashes, so that a device that was offline cannot later reintroduce the content: compactors and restore consult the purge records and write every listed action redacted, whatever their local bytes say; backfill redacts as it inserts.
3. It rewrites every segment holding a listed operation with the actions redacted (a merged segment of the same range, outranking by R3), deletes the old segments by the deletion rule, deletes the blobs, deletes every snapshot whose manifest's `V` covers a listed operation (all of them in practice) and builds a fresh one.
4. Every other device, at discovery, lists `purges/v1/` (one listing, cheap, ETags), applies new records to its own `op` rows (replacing bytes with the redacted encoding), deletes the local blob files, and acknowledges by writing the record ids it has applied into its status (element 8 or later). The purging device shows "applied on 3 of 4 devices".
5. The local tables need nothing: they hold no history. Creation-time caches of other nodes are unaffected (R1 keeps timestamps).

What a purge cannot do: remove the fact that an operation existed at a time (its slot and clock stay), or reach a copy the protocol does not manage (backups, by the owner's clarification). What it costs for good: two permanent rules now; later, a record kind, a status element, a listing per discovery and the rewrite code, which is compaction's.

**Why not the alternatives.** Deleting whole operations and recording the gaps breaks R1 everywhere (version vectors, groups, the no-gap rule, every reader's "wait behind a gap"). A "purge operation" that readers apply retroactively leaves the content in the bytes, which is the thing to remove. Redaction in place is the only shape that keeps every reader's rules.

## 5. Open questions for the owner, each with a recommendation

1. **Where the local log lives** (4.A): the `op` table with an export command, or plaintext segment files beside the database. *Recommendation: the table.*
2. **Own operations kept forever on every device** (4.B), making every device able to repair its own prefix and removing the last reason for a re-add from tables. *Recommendation: yes.*
3. **Default of `keep_log`**: on for Macs and off for iOS, or on everywhere (about 24 MB plus growth per device). *Recommendation: on everywhere; a phone that keeps the log is a complete copy in a pocket, and the setting is per device.*
4. **Keep `meta.mode`?** Its old reason (keeping a CLI from writing changes the service would never upload) is gone, since every change is in the log. What remains is whether clients may want blobs and whether `ge` warns that no engine runs. *Recommendation: keep the key with the smaller meaning; replacing it by "has a sync configuration" would make the CLI depend on the service's configuration file, which the spec keeps out of the CLI.*
5. **No seed escape hatch for a lost remote without a complete copy** (4.C): warn and default `keep_log` on, or keep `restore --from-state`. *Recommendation: no hatch.*
6. **Merging graphs by union of logs** (4.D), with same-text plain labels as twins to fold by `mg`. *Recommendation: yes.*
7. **Blob collection** (4.E): the acknowledgement condition, run automatically or only by command at first. *Recommendation: the condition as stated; by command first.*
8. **Reserve action kind 0 and the generalized same-operation rule now** (4.G, R2 and R3), so purging can be added later. *Recommendation: yes; both are permanent and tiny.*
9. **Timestamps** (3.17): the per-node field, also on set-data, with `null` for unknown; no operation flag. *Recommendation: per-node.*
10. **`keeps_log` in the status object** (element 8) so the fleet can see whether a complete copy exists. *Recommendation: yes.*
11. **Blob repair as a standing engine duty** (3.9), replacing join step 5, triggered by restore, by command and after the own-remote check repaired anything. *Recommendation: yes.*
12. **Rebuild from the local log by default when complete** (3.8), with the snapshot path for incomplete logs. *Recommendation: yes; it is the same apply code with another source, and it works offline.*
13. **Restore keeps the graph id** (3.9); a new graph id is only for a restore under a new key when every key is lost, or never (the key records can be rewritten under the same graph id). *Recommendation: same graph id always; new keys never need a new graph id, since key records are per key.*

## 6. What the owner's answers did not anticipate

- **Loss of facts, not only history**, in the configuration "all devices transit-only, no archive, remote lost, some writer gone" (4.C). The old re-seed covered it; the recommendation is a default and a warning rather than keeping the seed.
- **`join --merge` loses its text matching of plain labels**; union leaves twins. Decided behaviour already counts them as one, so listings do not double; folding is by hand (or a later bulk fold that writes ordinary merges).
- **A lost graph key no longer loses the history** when any device has a complete plaintext log: restore under a new key. This improves the encryption design's "lost key" story and removes one of the two reasons for showing the key code (the other, a device without iCloud Keychain, stays).
- **The blob collector needs a writer rule** ("refer to a hash only when holding the blob or the hash is live") because `mg` copies data by hash without reading the blob (decided), and a later "restore a version from history" would otherwise reference a collected blob.
- **The import becomes one 24 MB change** applied in one transaction on every device that joins without a snapshot (6 to 12 s on a Mac; the snapshot path avoids it, and a snapshot should be built right after the import).
- **Local graphs take a new identity on copy by rewriting their whole log** (3.6): a few seconds once, where today a local graph only changes a `meta` row. Acceptable, and the only correct option.
- **The local log is a plaintext history on every device that keeps it**, so a device in the wrong hands exposes deleted facts as well as the state. Purging is the remedy for specific items; the owner accepted the rest by deciding against encrypting the log.
- **Plain label nodes dominate the import's log** (about 15 MB of the 24 MB: 74,942 texts, 5.2 MB of them text, the rest structure). A design that interned texts by hash-derived ids (raised in labels question 1) would save the 74,942 random ids' add-node actions but not the text; it is not a reason to reopen that decision, only a number worth knowing.
- **Backfill is new engine work** for a device that joins from a snapshot and keeps the log; it is low priority and cheap after compaction, but it is a state (`log_complete`) and a loop that did not exist.
- **The write that re-adds nothing is the common case now**, so the groups proposal's rule that cuts every change at 4 MiB has exactly one large writer left in practice (the import, and whatever bulk commands a user runs); nothing changes in the rule.

## 7. Code: what helps and what hinders

Both implementations already route every change through one recorder, and gate the operation row on the mode in one place, so "local mode writes operations" is a one-line change each:

- CLI: `cli/src/DAL/SQLite/Database.hs`, `finishOperation` (lines 678 to 702): `when (started.mode == Synced)` wraps `insertOperation` and `advanceOwnVersion`; `next_seq` and the clock are advanced in both modes already, and tags come from `next_seq` in both modes. Remove the condition.
- GraphKit: `Nodal/GraphKit/Sources/GraphStore/GraphStore.swift`, `WriteTransaction.commit` (about line 860): `if mode == .synced { … }` around the op insert and version vector advance. Remove the condition.
- The import (`cli/src/DAL/SQLite/Import.hs`) writes through `DAL.SQLite.Store`, whose every edit calls `recordAction` (`Store.hs` lines 194, 213, 229, 254, 377), so it writes operations as soon as local mode does, in one transaction, which the groups work turns into one change.

The seed machinery to delete: CLI `Pending.seedSize`, `startNextIfFull` and `writeSeedOperations` (`Database.hs` 476 to 486, 627 to 644, 669 to 671), `reAddEverything` (`cli/src/DAL/SQLite/Store.hs` 403), and `enableSync`'s seed lines (`cli/src/DAL/SQLite/Sync.hs` 62 to 74; it becomes the flag, `blob_want` and nothing else); GraphKit `WriteTransaction`'s `seed` parameter and cut (`GraphStore.swift` 783 to 835), `seedFromCurrentState` (689), the seed half of `enableSync` (672 to 681), all of `GraphStore+Reseed.swift` (201 lines: `reseed`, `joinReseeded`, `finishJoining`, `JoinReport`, the blob-upload flags), the `reseed` and `join` cases of `Nodal/GraphKit/Sources/SyncService/Recovery.swift` and `Service.swift` (476 to 490), the `joinDriftWait` policy, and `SyncEngineError.remoteBehind` (`SyncEngine.swift` 95, 796) with its stop. The groups proposal planned to remove the seed cut anyway (its section 10), so the two changes compose.

What changes lifetime: GraphKit `markUploaded` (`GraphStore+Sync.swift` 381 to 391) deletes own rows on upload; the delete goes. `applyOne` (238) keeps a row only when `!fullyDecoded`; it keeps it also when `keep_log`. `beginRebuild` (271) already keeps `op`, and `finishRebuild` (285 to 299) already replays own rows from `op` through `applyOne`, which is the replay a local-log rebuild generalizes to every device (with batching and the groups rule). The CLI's `renumberOwnOperations` (`Database.hs` 793 onward) already keeps uploaded rows and only renumbers those above `uploaded_seq`; its `Local -> pure ()` branch in `takeNewIdentity` (780) must renumber too.

What helps restore and merge: `GraphStore.operations(device:after:through:)` (`GraphStore+Sync.swift` 338) already reads any device's rows, so segment cutting for other device ids reuses the upload path; the own-remote check already accepts segments "holding exactly the local operations" whoever wrote them (`SyncEngine.swift` around 780 to 810). `hasAppliedOrDeferred` (252) decides whether to fetch a segment; backfill needs a sibling that asks whether the range is in `op`.

What hinders nothing but is worth knowing: `Schema.swift` is "verbatim" from the spec, with `SyncStateKey.joinSavedState` and `joinUploadingBlobs` and `NoticeKind.joinConflict`/`joinIncomplete` to remove and `keep_log`, `log_complete`, `blob_repair` to add; the CLI mirrors the schema in `Database.hs` (143 to 205). The fixtures and vectors (`cli/src/DAL/SQLite/FixturesSpec.hs`, `docs/storage-sync-vectors/`) regenerate with the other format changes, as planned. `ObjectStore` lacks a batch delete (noted by compaction), which collection and purging also need.

# The operation log as the definitive copy, version 2

This draft consolidates [oplog-opus.md](oplog-opus.md) and [oplog-fable.md](oplog-fable.md) (both 2026-11-02) with the owner's answers of 2026-11-02 to 2026-11-04. The answers are recorded in [storage-sync-decisions.md](../storage-sync-decisions.md): the entry "the operation log is the definitive copy of a graph" with all its sub-bullets, the device answers D1 to D10 with retire and pause, and the providers entry. Neither old draft matches the answers, so this one replaces both for the log, modes, copies, restores, unions, rebuilding, new devices, blobs and the commands involved.

It builds on [compaction-v2.md](compaction-v2.md), [groups-v2.md](groups-v2.md), [encryption-v2.md](encryption-v2.md) and [devices.md](devices.md), all reconciled on 2026-11-04, and refers to them instead of repeating them. It covers the rows of [spec-audit.md](spec-audit.md) that said "no up-to-date draft" (items 3 and 4 of its "Decisions with no home", and rows SC2, SC14, CP3, CP4, MO1 to MO4, A6 to A9, SY2, SY5 and SY7).

Part 1 is specification text for [storage-sync.md](../storage-sync.md), normative. Each subsection names the spec section it belongs to. Where a text depends on an open question, it states the recommended option and names the question. Parts 2 to 5 are not spec text: what was taken from which draft, the answers mapped to sections, the open questions, and the problems found.

## Summary (not spec text)

Every graph keeps its operations in the `op` table, local graphs included. Every write produces operations in both modes, and `meta.mode` only says whether an engine syncs the graph. Each device chooses whether it keeps the full log: Macs do by default, iOS devices do not. A device that does not keep it holds only operations in transit, as today. Statuses say who keeps the full log, and `ge sync status` and the app warn when no device does.

What replaces the seed procedures:

- **Switching to synced** uploads the log the graph already has. Nothing is rewritten.
- **Copies of a local graph** renumber nothing. The copy keeps the original's operations as shared history and writes under a new device id.
- **A remote that lost operations** is repaired two ways. An engine re-uploads its own operations by itself, with a `remote repaired` notice. Other devices' operations are uploaded only by `ge sync restore`, which reads this device's log or a log export (`--from`). A copy of the remote is copied back with any object-copying tool. The graph id never changes. Nothing re-adds facts from tables.
- **Merging two graphs** (`join --merge`) is the union of their logs. Operations go up under their original device ids. Same-text plain labels become twins, folded with `mg`.
- **Rebuilding** on a device with a complete full log replays its own `op` rows. Other devices load a snapshot.
- **A new device that keeps the full log** loads a snapshot, then backfills the history below it.

Blobs are kept forever for now, and `ge blob gc` comes later. The purge rules are frozen as compaction-v2 states them. The node-file import is the only writer of the import flag.

Eleven questions remain open (Part 4). Twenty problems were found (Part 5). Two are contradictions in the answers as worded: "operations of other devices are uploaded only by `ge sync restore`", while unions and switching upload them too; and "keeps the first", which does not say whose first and leaves the merging device diverged.

## Part 1: specification text

### 1.1 Opening paragraphs and Scope

**Opening paragraphs.** The description "metadata in a SQLite triple store materialized from an operation log" stays. The following paragraph is added after it:

> **The operation log is the definitive copy of a graph.** A graph is the set of its operations. Each device materializes the operations it has applied into SQLite tables for reading. The tables are a function of those operations and can be rebuilt from them. Every graph keeps its log, local graphs included. Object storage holds the complete log of a synced graph. A device that keeps the full log holds a complete copy, and a log export is a plaintext copy. The log is the definitive copy of metadata only. It names each blob by hash and size, and carries inline content of at most 1 KiB itself, but blob contents are not part of it (see Blobs).

The "Decided, not yet in this text" list loses "seed operations carry original creation times (batch 4)" (spec-audit I3).

**Scope.** The bullet "All structure and metadata replicate to every device. Only blob payloads are partial" becomes:

> - All structure and metadata replicate to every device, as state. The history replicates to object storage and to the devices that keep the full log, which is a setting of each device (see The log). Blob payloads are partial.

The encryption bullet is encryption-v2's (Part 2, Scope): the local database with its log, the blob files and log exports are not encrypted by the protocol.

### 1.2 Identifiers and clocks

**Device id** gains a sentence: "This binds local graphs too, since their operations are kept and may be uploaded later."

**Graph id** is replaced by:

> **Graph id** (permanent): 16 random bytes generated when the graph is created. It names the graph's prefix in object storage. Together with the key records (see Encryption), it guards against syncing a database with another graph's remote. **No operation names its graph (permanent):** no field of an operation or of an action holds a graph id, so the logs of two graphs can be unioned (see Merging graphs). Segments, snapshots and statuses do name it, and an upload writes them for the remote it uploads to. A graph keeps its id for good: a restore keeps it, a new key is a new key record under the same id, and no command changes the id a synced graph uses. A database takes another id in only one case: when it merges into another graph, it takes that graph's id.

A copy of a database keeps the graph id; only the device id changes (see Copies of a database).

### 1.3 Operations

**Encoding, operation table.** A new optional key:

| Key | Name | Value |
|---|---|---|
| 7 (number open, question 11) | imported | `true`, or absent |

> An operation with `imported` set counts for no node's times. A node's times from it come only from the explicit time fields of its add-node actions; a node it touches without one gets no time from it. Only importing (see Importing) sets it. `mg` does not: it writes one add-node on the survivor with the merged node's creation time, and its own clock counts.

The add-node time field and its shape belong to the times design (spec-audit E4). The 64 MiB paragraph and its pointer to Seed operations are replaced by groups-v2 (Encoding, sizes). The forms of an operation (the redacted action, the trimmed form, the same-operation rule, never un-redact, bytes are not identity) are compaction-v2 Part 1, "Operations: forms of an operation". This draft relies on them and does not restate them.

**Merge semantics.** After "The state of a graph is a function of the set of operations":

> **Unions.** The operations of two graphs may be put together. The union of two logs is a log, and its state is what the two histories give as concurrent edits. A fact both had is one fact with several tags, and a system node each had is one node. A node whose data differs on the two sides has two current versions, which is an ordinary conflict. A removal acts only on what its writer saw, so a fact added on the other side survives it. A node's creation time is the earliest either side recorded. Plain label nodes of the same text from the two sides are twins, which count as one label and are folded with `mg`.

### 1.4 The log (Local database: replaces "The materialized tables are the local truth; operations are kept only in transit" and its paragraph)

> **The log.** The `op` table is this device's copy of the log. A fact is stored twice locally: as a tag row in the tables, which are indexed for queries, and in the operation that created it, in `op`, which is indexed by `(device, seq)` only. No query of the current state reads `op`. Node times are cached in the tables, so listings need no history. What `op` holds depends on the mode and on a setting of the device:
>
> - **A device that keeps the full log** keeps every operation it writes and every operation it applies, from every device, invalid ones included, in their most reduced form (see Forms of an operation). It deletes none of them. A purge, when one exists, reduces rows; it never removes a row.
> - **A device that does not keep the full log** keeps only operations in transit. These are its own operations until they are announced (see Writing the status), and received operations pending re-application after an upgrade. Received operations that cannot apply yet, the parts of an incomplete change among them, wait in `deferred` (see Applying a change). Its own operations are deleted once announced.
> - **A local graph keeps every operation**, whatever the setting, since its log has no other copy.
>
> **The setting.** `meta.full_log` (INTEGER 0/1; name, controls and confirmation are open question 1) is a setting of this device, which clients write, like `pin_all`. A database is created with 1 on macOS (the CLI, `graph-syncd` and the Mac app) and 0 on iOS. These defaults are easy to change later, since the setting belongs to each device. The engine acts on a change of the setting:
>
> - **Turned on**, the device backfills (see Backfill in Compaction and snapshots). Its log is **complete** once `op` holds every operation its version vector covers. Until then it counts as not keeping the full log for restores, unions and rebuilds.
> - **Turned off**, the engine deletes, outside maintenance, every row that the device would not keep in transit.
>
> **Who keeps it is visible.** Each device's status says whether it keeps the full log and whether that log is complete (see Devices). `ge sync status` and the sync page show this for every device. When no device that is not retired publishes a complete full log, they warn: "no device keeps the full history of this graph; if the remote is lost, its history and the changes of devices that are gone cannot be restored". The confirmation of `ge sync retire` and of turning the setting off says so too, when the device is the last one with a complete full log.
>
> The log is stored unencrypted, like the tables (see Scope).

### 1.5 Schema (amendments)

The `meta` comment:

```sql
-- mode ('local' | 'synced': whether an engine syncs the graph; every
--   write produces operations in both modes),
-- full_log (INTEGER 0/1: this device keeps the full log; a setting of
--   this device, which clients write; a local graph keeps every
--   operation whatever it says),
```

The `op` table:

```sql
CREATE TABLE op (                   -- the log (see The log)
  device BLOB NOT NULL, seq INTEGER NOT NULL,
  hlc_wall INTEGER NOT NULL, hlc_counter INTEGER NOT NULL,
  bytes BLOB NOT NULL,              -- as written or received, or a more
                                    --   reduced form (Forms of an operation)
  fully_decoded INTEGER NOT NULL,   -- 0: pending re-application after an
                                    --   upgrade (compaction-v2, Schema)
  grp_first INTEGER, grp_last INTEGER,   -- groups-v2, Schema
  PRIMARY KEY (device, seq)) STRICT, WITHOUT ROWID;
```

The table keeps its name, as decided on 2026-11-04.

`sync_state` loses `join_saved_state` and `join_uploading_blobs`. It gains `history_upload` (TEXT: `restore`, `restore <export directory>` or `union` while the engine uploads a restore's or a union's operations; written by the local step of the recovery, cleared by the engine when the upload ends; see Running a recovery). The notice kinds lose `join conflict`, `join incomplete` and `copy detected`. They gain `copy diverged` (the case compaction called `copy detected`, and a union meeting two different operations under one `(device, seq)`) and `remote repaired`. The notices from the other drafts (`deleted node kept`, the encryption notices, `invalid device status`) are listed by those drafts.

The `device` table (devices.md section 7) gains `full_log INTEGER` (NULL when unknown, else status element 8).

**Durability before upload.** "Recording `uploaded_seq` and deleting the uploaded operations from `op` is one transaction" becomes "Recording `uploaded_seq` follows the status write that announces the cut (see Writing the status). On a device that does not keep the full log, the same transaction deletes the announced operations from `op`. A device that keeps it deletes nothing."

### 1.6 Modes (replaces Modes and Seed operations)

> `meta.mode` says whether an engine syncs the graph (`synced`) or none does (`local`). It belongs to the database, not to a command-line flag, so that every program agrees on it. In both modes, every write transaction appends the `op` rows of its change, advances the clock and `next_seq`, and sets the own device's `version_vector` entry (see groups-v2, Modes). In synced mode the writer then posts the change notification, and clients may want blobs.
>
> **Switching a local graph to synced** sets `mode`, and makes the graph's first key (see encryption-v2, Modes). The engine writes the key record, its directory entry and its status, then uploads the log from seq 1, in uploads of history (see Upload). Nothing is rewritten: no tag changes, `next_seq` continues, and every fact keeps the operation that created it. The switch commits in one short transaction; the upload is background work. A log may hold operations of other device ids, for instance a copy of a local graph holds its original's operations as shared history. The engine uploads those too, with statuses, as a union into an empty remote does (see Merging graphs). If the remote already holds a graph with this id, see open question 10.
>
> **Importing** (replaces Seed operations). Importing a node-file graph is one change, the first of the new graph's log, written as a group with the import flag on every part (groups-v2, Importing). No other write re-adds a graph's worth of facts. What the import writes (labels, times, the URL index, types) is the import's own design (spec-audit CL2).
>
> **Older SQLite graphs.** Databases written before local mode wrote operations are development data. Nothing migrates them: they are discarded or imported again from node files. The code that re-adds a graph's facts from its tables (seeding) is removed.

### 1.7 Copies of a database, and the remote's own operations

**Copy marker.** "a copy taken during a rebuild or join" becomes "a copy taken during a rebuild".

**Taking a new identity.** The bullets for operations above `uploaded_seq` and the old id's version vector entry are groups-v2's (Copies of a database). Its last paragraph replaces "A local graph has no operations …":

> A local graph re-numbers nothing. The copy keeps the old device id's operations as shared history, sets the old id's version vector entry to the last seq it holds, and writes new operations under the new id from seq 1. Groups are untouched.

The following paragraph is added after it:

> The two databases are then two branches of one graph with a shared history, under one graph id. If they are later put together (see Merging graphs), the shared operations are one set, and later edits on each side are concurrent. One case breaks this. A power loss can roll back the original's newest operations after the copy was made, and the original then writes different ones under the same seqs. A union then meets two different operations under one `(device, seq)` and reports `copy diverged` (see Merging graphs).

**The engine double-checks against the remote.** The sentence "If the remote's highest own seq is below `uploaded_seq` … (re-seeding, `ge sync reseed`, is the recovery)" is replaced by:

> **When the remote lacks own operations.** The remote has lost own operations in two cases. Either no valid segment of this device ends at or above `uploaded_seq` (the remote is behind), or this device's listing of its own prefix finds seqs at or below `uploaded_seq` that no segment holds. A remote of another graph never gets this far, since its key records and segments fail the graph-id and key checks. The engine then:
>
> 1. uploads again every lost own operation it holds, as uploads of history (see Upload), with the blobs it holds that they refer to and the remote lacks;
> 2. adds its directory entry if the directory lacks it, and writes its status, creating it if missing, with the head at `uploaded_seq`;
> 3. adds a `remote repaired` notice: "the remote had lost 312 of this device's changes (seqs 1,201 to 1,512); they were uploaded again from this device".
>
> A device that keeps the full log holds every own operation, so it can always repair its own prefix. A device that does not keep it no longer holds its own announced operations, so it cannot. What it does then is open question 2. The recommendation: it goes on syncing, and adds a notice naming `ge sync restore` on a device that keeps the full log.
>
> If the remote has lost its key records too, the engine has no usable key and uploads nothing. It reports `remote lost its keys` (see encryption-v2, Schema), and only a restore makes a new key. The engine never uploads another device's operations on its own: that is what `ge sync restore` is for (see Restoring a remote).
>
> When the checks run: at start, as before. A device that keeps the full log also lists its whole own prefix then (one request per 1,000 keys), so it finds lost segments below `uploaded_seq` too; that is policy. The checks also run when a status write fails its precondition and the status read back has a head at or below `uploaded_seq` (see Devices). The comparisons use the same-operation rule after decrypting (encryption-v2, Copies of a database; compaction-v2, Amendments).

### 1.8 Applying an operation (amendments)

The first paragraph is groups-v2's (Applying a change). Its step 1 already reads "keep it in `op` if the device keeps the full log or it was not fully decoded". A row kept as an invalid operation keeps its bytes: the log keeps bytes, not interpretations.

**Re-applying kept operations after an upgrade.** "Operations that are now fully decoded are then removed from `op`, unless they are own operations not yet uploaded; one that the newer reader finds invalid … is removed too" becomes:

> Operations that are now fully decoded, or that the newer reader finds invalid (then applied as nothing), stop being pending: their `fully_decoded` is set to 1. A device that does not keep the full log then deletes them, unless they are own operations not yet announced.

### 1.9 Rebuilding, new devices and backfill (replaces Rebuilding)

> **Rebuilding** recomputes the materialized tables from a log, after a bug has damaged them. After an upgrade, re-applying the kept operations is enough. A rebuild is asked for with `ge sync rebuild <dir>` or the Recovery section of the app, and takes its log from one of three sources:
>
> - **A device whose full log is complete replays its own `op` rows.** It downloads nothing and needs no key. In one transaction it sets `meta.maintenance = 'rebuilding'`, and empties the materialized tables (`edge`, `node`, `tombstone`, `data`, node times) and the version vector. It keeps `op` and `deferred`. Then it applies every `op` row by the rules of Applying a change, in an order that keeps each device's seq order, each change whole (groups-v2, Rebuilding: replaying the local log). Then it retries `deferred` and clears `maintenance`. It does not start from a snapshot, since a snapshot built by the code being fixed could carry the damage back.
> - **Any other device starts from a snapshot** and applies the operations above it, then its kept rows (compaction-v2, Starting from a snapshot).
> - **On request, any device rebuilds from the remote's segments alone** (`ge sync rebuild <dir> --from-remote`): the same procedure with no snapshot.
>
> While `maintenance` is set, clients refuse to write and readers say the graph is incomplete, as before. An engine that finds `maintenance = 'rebuilding'` when it starts begins again. "Rebuilding needs the network" holds only for the second and third sources.
>
> **A new device** (`ge sync join <dir> <graph id>`, or the app) is created as an empty synced store with `maintenance = 'rebuilding'`, so its first sync is a rebuild from a snapshot (compaction-v2, Starting from a snapshot). It is created with the platform's default for `full_log`. A new device that keeps the full log loads the snapshot first, so it is usable quickly. Then it downloads the history below the snapshot in the background and stores it in `op` without applying it (compaction-v2, Backfill). Snapshots hold state only, never operations, so devices that do not keep the full log use the same ones. When no snapshot exists, the device applies every segment, and its log is complete once it has caught up.

The old compaction question "does a repair rebuild start from a snapshot" is settled by the first source.

### 1.10 Restoring a remote (replaces "Re-seeding a lost remote", the join of a re-seeded remote and its five steps)

> A remote can lose objects. A provider can fail, a bug or a stolen credential can delete them, or a backup older than the remote can be copied back over it. A lost remote is restored from a log. Nothing re-adds facts from the tables: a graph whose history no device, export or copy holds cannot be made whole, and the warning in The log exists to prevent that. The engine repairs its own operations by itself (see Copies of a database). Everything else is a **restore**, which runs only when the user asks for it.
>
> **`ge sync restore <dir>`**, or "Restore the remote" in the Recovery section, uploads to the graph's remote, under the graph's own id, every operation this device's log holds that the remote lacks. It needs a complete log (open question 3), and it runs through the recovery procedure (see Running a recovery):
>
> 1. **Keys.** It finds or makes the key it seals with, as encryption-v2 says (Restoring a remote), including a restore under a new key when every key is lost.
> 2. **Operations.** For every device id in the log, in seq order, it uploads each operation that no valid listed segment holds, in its most reduced form, as uploads of history (see Upload). For each device it uploads through the end of a change before it writes that device's status (groups-v2, Restores and unions). Where the remote holds an operation in a form that is not the same operation as this device's, the remote's stands, and the restore adds `copy diverged`.
> 3. **Blobs.** It uploads every blob it holds that an operation it uploaded refers to and that the remote lacks. It lists `blobs/v1/` once rather than checking each blob (open question 4).
> 4. **Directory and statuses.** It writes the directory entries and the statuses that decision D10 calls for: for each device id whose status was lost, the status from this device's `device` table, with names and retirements, and with a head at the end of the last whole change it holds without a gap (groups-v2, Restores and unions). Whether a restore also raises heads that are too low, and how statuses of devices that are gone are shown, are compaction-v2 questions 1 and 12.
> 5. **Report.** It reports, per device, what it uploaded and which ranges stay missing because neither the remote nor this log holds them. Readers wait behind such a gap, as for any gap, until another restore fills it.
>
> Several devices may restore at once. They upload the same operations, so overlapping segments are harmless, as after compaction, and status writes are conditional. Other devices need nothing. At their next status write, or next start, they handle a status a restore wrote as D10 says (see Devices), and they repair their own operations if any are still missing.
>
> **From a log export: `ge sync restore <dir> --from <export directory>`.** The source is the export (see Log exports) instead of this device's log. Each segment file is checked as a reader checks a segment, except the envelope, and its graph id must be the graph's. Operations are sealed on upload. For each `(device, seq)`, the remote's operation stands if it has one, else this database's, else the export's. Where this database and the export differ, it adds `copy diverged`. The restore does not write into the database. The engine downloads what it lacks afterwards by discovery, as from any device. Statuses for ids that this device's `device` table does not know need information the export does not hold today (open question 5).
>
> **From a copy of the remote.** The owner copies the objects back into the prefix with any tool that copies objects unchanged and never mirrors deletions (for example `rclone copy`, not `rclone sync`). The copy needs the keys it was sealed with (encryption-v2, Restoring a remote). Devices then repair their own operations that the copy lacks. A restore from a device with a complete full log fills in the rest. Snapshots in the copy are used or skipped by compaction-v2's checks.
>
> **Moving a graph** to another bucket or provider (R2, or Azure Blob Storage through its native backend) uses the same steps. The owner changes the object storage settings of the graph's configuration entry on one device and restores into the empty remote. The graph id stays. Each other device's entry is then changed the same way. Their own-remote checks find their operations there, or upload them again. Until its entry is changed, a device keeps syncing the old remote.
>
> **Accepted:** a graph all of whose devices keep only operations in transit, with no export and no copy of the remote, loses on a lost remote the history and the changes of every device that is gone, even where every device still has those facts in its tables.

### 1.11 Merging graphs (new subsection after Restoring a remote; replaces `--merge` in Sync configuration)

> **`ge sync join --merge <dir> <graph id>`**, or the Recovery section of the app, merges the graph at `<dir>` (the source) into the target graph `<graph id>`. The source may be local, or synced with another remote. Merging is the union of the two logs (see Merge semantics). The source's operations are uploaded under their original device ids, and the source database becomes a device of the target graph. Nothing is re-added, nothing is re-issued "by intent", nothing waits for clock drift, and no data difference is reported, since differing data is an ordinary conflict. The join's `join incomplete` notice is gone. It runs through the recovery procedure (see Running a recovery):
>
> 1. **Checks.** The target's keys are checked as encryption-v2 says (Joining and unions: `graph-not-found`, `key-not-here`). The source's log must be complete. A local graph's always is. A synced source that does not keep the full log is first switched to keeping it, after a prompt ("merging needs this device's full history of <graph>; it keeps it from now on and downloads about <size> first; proceed (y/n): "; end of input counts as no; `--yes` skips the prompt; the app shows the same text in an alert). The merge then waits for the backfill from the source's remote, which needs that remote's keys (encryption-v2 Part 9 item 14). The setting stays on afterwards. A source whose log cannot be completed is refused, with a readable error that keeps the code.
> 2. **Local step.** In one short transaction with `maintenance = 'new-identity'`, it records the target's graph id in `meta`, sets `mode = 'synced'` and `sync_state.history_upload = 'union'`, and changes the configuration entry to the target's remote. If the target already knows the source's own device id, the device first takes a new identity (open question 8).
> 3. **Upload.** The engine uploads, for every device id in the source's log, the operations the target lacks, as uploads of history, with the blobs it holds that they refer to (sealed with the target's current key). For its own id it uploads through `uploaded_seq`, then writes its own status and goes on uploading as usual. For an id the target already knows, it uploads only operations at or below that id's head in the target. Operations above that head belong to another history of the id (open questions 8 and 9).
> 4. **Overlaps.** Where the target holds an operation of a `(device, seq)` that the source also holds, the two are compared by the same-operation rule after decrypting. If they differ, the target's operation stands, since other devices have applied it, and the union adds `copy diverged` with the device and seq. What happens to that id's later operations on the source's side is groups-v2 question 8. The source applied the other form, so once the upload ends it replays its log with the target's forms in their place (see Rebuilding).
> 5. **Statuses.** For each id the target lacks, it writes a directory entry and a status, retired, with the head at the end of the last whole change it uploaded for that id (D10, groups-v2). For ids the target knows, see open question 8.
> 6. From then on the device syncs the target as an ordinary device and downloads the target's other devices' operations.
>
> **What the merged graph looks like.** As Merge semantics says: facts of both graphs, history of both kept, node times kept (operations keep their own clocks and import flags). Same-text plain labels from the two graphs are twins, folded with `mg` when wanted. Deduplicating twins during a merge, and a smarter merge of a copy that diverged long ago, are left until after version 1 of the protocol, and are built only if wanted in practice. The newest snapshot of the target covers none of the added ids, so compaction-v2's size rule makes the next build due.
>
> What a merge does to the source's old remote is open question 9.

### 1.12 Running a recovery (replaces the paragraph)

> Rebuilding, restoring and merging change what an engine works on: its tables, what its remote holds, or its graph id and remote. So the program that runs one holds the graph's engine lock for its local step, as an engine would. The engine that runs afterwards finishes the work, as it finishes interrupted maintenance. A host first lets go of the graph. On a Mac, the program running the recovery pauses that graph's configuration entry, and `graph-syncd` stops syncing it while other graphs keep syncing. The iOS app stops its embedded engine. The local step refuses while other maintenance is in progress.
>
> The entry points are `ge sync rebuild <dir> [--from-remote]`, `ge sync restore <dir> [--from <export directory>]` and `ge sync join --merge <dir> <graph id>` on a Mac, and the Recovery section of a graph's sync settings in the app on iOS and on a Mac. Each checks first that the remote can be listed, and waits for the outcome, showing progress. A restore waits until its uploads end, and a merge until the source's log is uploaded.
>
> A rebuild holds writes through `maintenance` until it ends. A restore changes no table, and a merge changes tables only in its short local step. So clients go on writing while their uploads run, and an interrupted upload is resumed from `sync_state.history_upload` (open question 3). Afterwards the entry is unpaused. An entry left paused by a recovery that did not finish is resumed with `ge sync add <dir>` (open question 3).

### 1.13 Blobs (amendments)

- "The re-seed operations are the other exception (see Re-seeding a lost remote)" goes.
- The rule "a blob referenced by an operation must be uploaded before the segment containing that operation" stays for a device's own new operations. A sentence is added: "Uploads of history (a restore, a union, re-uploading own operations the remote lacks) upload first every referenced blob the uploader holds and the remote lacks. A blob the uploader lacks does not hold the segment back, since it was uploaded when its operation first was, or lost before upload then."
- The garbage collection paragraph is compaction-v2's (Blobs): blobs are kept forever for now, and a later `ge blob gc` deletes a blob only when three things hold. No current data version uses it. Every device that is not retired has acknowledged the change that stopped using it. And writers refer to a hash only when they hold the blob or the hash is current. One sentence is added: "Version-1 writers follow the last condition already, so that `ge blob gc` can come later without waiting for every older writer to be replaced." After a collection, history keeps the blob's hash and size, and inline content stays in the operations. Reading a version whose blob was collected gives a readable error that keeps the code ("the content of this version is no longer kept (blob-not-kept)").
- Local eviction stays as compaction-v2 says: safe at any time, except for a blob that an own operation not yet uploaded refers to.

### 1.14 Object storage (amendments): uploads of history, and log exports (new subsection after Upload)

**Upload.** An **upload of history** uploads operations that are already part of the log: a restore, a union, re-uploading own operations the remote lacks, and switching a graph to synced. It cuts segments at the boundaries of the largest blocks the 4 MiB cap allows (compaction-v2, Uploads of history). It uploads each device's operations in seq order, and writes a device's status only after the end of a change (groups-v2, Restores and unions). Operations travel as their bytes, in their most reduced forms, key 6 included.

**Log exports** (new):

> A **log export** is a directory of plaintext segment files, the backup form of the log that needs no key. `ge log export <dir> <export directory>` writes one (the graph argument is added the way every `ge sync` command names its graph). `ge sync restore <dir> --from <export directory>` reads it back. The CLI writes it without an engine, in one read transaction of the database.
>
> ```
> <export directory>/<graph id hex>/ops/v1/<device hex>/<seq end>-<seq start>-<hash prefix>.seg
> ```
>
> A file holds a segment's plaintext (see Object storage): `[1, graph id, device, seq start, seq end, [op bytes …]]`, deterministically encoded, each operation in its most reduced form. `<seq end>` and `<seq start>` are padded as in segment keys. `<hash prefix>` is the first 16 bytes (32 hex digits) of the BLAKE3 hash of the file's content. Files are cut at the block boundaries of uploads of history. Each is written through a temporary file, flushed and renamed into place, as blob files are. A file never changes once written. A later export adds files for new operations. Once a larger block is complete, the export writes that block's file and then deletes the smaller files it covers. So a backup tool that copies new files (Time Machine, `rsync`) copies each operation a few times at most. An export holds no blobs, since the log is definitive for metadata only.
>
> An export writes every operation in `op`. On a device whose log is not complete it refuses (open question 5). A file already present under the same name is left as it is, since a name holds one content. The owner keeps exports and copies of the remote, and knows where each one is. A purge, when one exists, reaches only object storage and the devices.

### 1.15 Devices (amendments to the devices design)

- **Status element 8, the full log** (appended; readers of elements 0 to 7 ignore it): uint, `0` when the device does not keep the full log, `1` when it keeps it but its log is not complete (backfilling), and `2` when its log is complete. Absent means unknown. Statuses a restore or a union writes for another device omit it. The engine fills `device.full_log` from it.
- **Statuses written by restores and unions** follow D10, with the requirements of groups-v2 (Restores and unions: heads at change ends) and compaction-v2 (Devices: a union writes only for ids the remote does not know, open question 8 here). Whether restores raise heads is compaction-v2 question 1. Restore-written statuses of gone devices are compaction-v2 question 12.
- **A 412 with a lower head.** In devices.md section 4, the case "it opens to a status that is not retired and whose head is at or below `uploaded_seq`: … the engine writes again" becomes "… the engine first runs the checks for lost own operations (see Copies of a database: When the remote lacks own operations), then writes again". After a restore or a copied-back backup, such a status means the remote may lack own operations. Writing the head back without checking would announce operations no segment holds.
- **The directory** must list every device that writes. An engine whose own entry is missing from the directory (a copied-back backup older than its join) adds it before its next status write.
- Retiring the device itself (`ge sync retire <dir>`) uploads everything first (D5). On a device that keeps the full log, `--force` leaves its log in the database too. Rejoining (D2) takes a new identity by the rules of Copies of a database.

### 1.16 Processes on one device (amendments)

- "edits are `op` rows (or direct table writes in local mode)" becomes "edits are `op` rows, in both modes".
- **The engine reconciles state** keeps three facts true instead of two: every own operation is announced (`uploaded_seq` reaches `next_seq − 1`), every wanted blob is in `blobs/`, and the remote holds every own operation this device holds (see Copies of a database). It also keeps `op` matching `meta.full_log` (backfill, or deleting rows), and finishes a `history_upload`.

### 1.17 Sync configuration (amendments)

The commands on a Mac become `set-credentials`, `add`, `join` (with `--merge`), `status`, `dismiss`, `rebuild` (with `--from-remote`), `restore` (with `--from`), `retire` (with `--force`), `rejoin`, `pause`, `resume` and `snapshot`, together with what encryption-v2 adds (`rotate-key`, still open there) and the control for `full_log` (open question 1). `remove` and `reseed` go. `ge log export` is a `ge` command, not a `ge sync` one, since it needs no engine.

- `ge sync add <dir>` switches a local graph to synced (see Modes).
- `ge sync join <dir> <graph id>` creates the directory as a new device of an existing graph (see Rebuilding, new devices and backfill).
- `ge sync join --merge <dir> <graph id>` merges a graph already there into it, local or synced (see Merging graphs).
- `ge sync status` gains, besides what devices.md and the other drafts add, a line for this device's log ("log: full, complete (412,118 changes, 27 MB)", "log: full, backfilling (31% of 412,118)" or "log: changes in transit only"), the full-log state of each device in the device list, and the warning of The log.

### 1.18 Command-line behavior (amendments)

- `ge --new --sqlite <dir>` creates a local graph, with its graph id and device id, which writes operations from its first command.
- `ge --import-node-files <src.g> <dir>` writes the import as the first change of the new graph's log (see Importing).
- "Each command is one transaction and, in synced mode, one operation" becomes "Each command is one transaction and one change, in both modes" (groups-v2, Command-line behavior).
- `ge log export <dir> <export directory>` writes or updates a log export (see Log exports).

### 1.19 Implementation plan (amendments)

Step 2 (local mode) includes writing operations. Step 3 shrinks to what only synced mode adds: the notification and blob wants. The engine work gains own-operation repair, restore, union, backfill, the `full_log` setting and the status element. The CLI gains `ge log export`. Removed: seeding in both writers (`writeSeedOperations`, `reAddEverything`, `seedFromCurrentState`), `GraphStore+Reseed.swift`, the reseed and join cases of `Recovery.swift`, the join waits in `SyncEngine.swift`, and the stop on `remoteBehind`, whose detection stays and leads to the repair. Code pointers are in oplog-opus Part 6 and oplog-fable section 7. One of them is reversed: the CLI's `takeNewIdentity` must keep renumbering nothing in local mode (`Database.hs`, its `Local -> pure ()` branch), and must set the old id's version vector entry to the last seq it holds.

## Part 2: what was taken from which draft (not spec text)

| Topic | Taken from | Not taken, because of an answer |
|---|---|---|
| The log in the `op` table, no files | both drafts recommended the table | Opus's rename to `log`: the table keeps its name (2026-11-04) |
| Who keeps what | Opus's `full`/`recent` split, as a 0/1 setting | Fable's "own operations forever on every device": transit-only devices do not keep their own (2026-11-04); Opus's "`full` everywhere": Macs yes, iOS no |
| Local graphs keep everything | Opus | none |
| Status element for the full log | Fable (element 8), with Opus's sync-page use | none |
| Switching to synced uploads the log | both | none |
| Copies of a local graph renumber nothing | Opus (choice G1) | Fable's "renumber the whole log" (decision: renumber nothing) |
| Own-remote check repairs own operations | Fable ("remote behind: re-upload") | Opus's "stop and report" |
| Restore on request only, same graph id | Opus (choice D1) and Fable (same id) | Opus's `repoint` and move to a new graph id (no `repoint`, one graph id for good) |
| Restore's keys | encryption-v2 | both drafts' "write the records of held keys" (encryption-v2 Part 9 item 4) |
| No seed escape hatch | Fable (4.C (a)) | Fable's `restore --from-state` alternative |
| Unions of logs | both | Fable's matching of plain labels by text: twins instead (O4) |
| `join --merge` switches to full first, with a prompt | Opus question 13 | none |
| Rebuild from the local log | both | Fable's `log_complete` key and `--from-log`, `--from-history`, `--from <archive>` options: kept to compaction-v2's `--from-remote` |
| New full-log device: snapshot then backfill | Opus question 4 | Fable's "join replays everything" |
| Backups: export and copy of the remote | Opus (C1, C2) and Fable's layout | Fable's archive with `snapshots/` and `blobs/` (the answer names segment files only) |
| Blobs | Fable's gc condition, as `ge blob gc` later | Opus's 30-day grace period and `blob_unused` table; both drafts' "collect at once" |
| Purge rules | Opus Part 4, as compaction-v2 states them | Fable's R1 to R4 wording (same content) |
| Times | Opus choice E1 (the flag) | Fable's per-node rule with a time on set-data |
| Local log plaintext | both | none |
| Legacy graphs | none needed | Opus's one-time migration (no legacy graphs exist) |
| Notices | `remote repaired` (Fable), `copy diverged` (Opus) | Opus's `history gap`, Fable's `log incomplete` and `blob_repair` (open questions 2 and 4) |

**Numbers** (from the drafts, not re-measured). The owner's graph imports as about 24 MB of operations in 6 parts of 4 MiB, measured before `@file-hashes` was dropped, so the real figure is somewhat smaller. History grows by about 15 to 20 MB a year in compaction-opus's simulated workload. Ten years of full log is about 225 MB, against about 49 GB of blobs. Replaying runs at about 1 s per 2 to 4 MiB on this Mac: the import replays in 6 to 12 s, and ten years in one to two minutes.

## Part 3: the owner's answers and where each is implemented (not spec text)

| Answer (date) | Section |
|---|---|
| The log is the definitive copy; every graph keeps its operations, local graphs included (2026-11-02) | 1.1, 1.4 |
| Each device chooses whether it keeps the full log (2026-11-02) | 1.4, 1.5 |
| The log is definitive for metadata only; inline values survive (2026-11-02) | 1.1, 1.4, 1.13 |
| A backup is a copy of the log files or a copy of the remote (2026-11-02) | 1.10, 1.14 |
| Snapshots stay (2026-11-02) | 1.9 (compaction-v2) |
| Dropping history on purpose may be deferred if the format allows it; a purge reaches only the remote and devices (2026-11-02) | 1.3 (compaction-v2, Forms of an operation), 1.14 |
| The local log is stored unencrypted (2026-11-02) | 1.1, 1.4 (encryption-v2 Scope) |
| Times travel in an optional field on add-node (2026-11-02) | 1.3 (times design) |
| A flag on the operation: its clock counts for no node's times; only the import sets it; `mg` sets none (2026-11-03) | 1.3, 1.6 |
| No escape hatch that re-adds facts from the tables (2026-11-04) | 1.10 |
| Each status says whether the device keeps the full log; `ge sync status` and the app warn when none does (2026-11-04) | 1.4, 1.15, 1.17 |
| Merging is the union of logs; original device ids; twins folded with `mg`; the join's re-adds, re-issued removals, drift wait and `join incomplete` go (2026-11-04) | 1.3, 1.11 |
| The graph id is never part of an operation (permanent) (2026-11-04) | 1.2 |
| No legacy local SQLite graphs; nothing migrates; the seed code goes (2026-11-04) | 1.6, 1.19 |
| `join --merge` from a device that does not keep the full log first switches it, with a prompt (2026-11-04) | 1.11 |
| Blobs kept forever for now; `ge blob gc` later with Fable's condition (2026-11-04) | 1.13 |
| One graph id for good; a restore keeps it; a new key is a new record under the same id; no `repoint` (2026-11-04) | 1.2, 1.10 |
| Macs keep the full log, iOS does not, by default; per-device setting (2026-11-04) | 1.4 |
| The log is the `op` table, no log files (2026-11-04) | 1.4, 1.5 |
| `ge log export <dir>` writes immutable plaintext segment files, read back by `ge sync restore --from <dir>` (2026-11-04) | 1.10, 1.14, 1.18 |
| `meta.mode` stays and only says whether an engine syncs; every write produces operations in both modes (2026-11-04) | 1.5, 1.6 |
| A device without the full log keeps only operations in transit; own operations not kept forever (2026-11-04) | 1.4 (Part 5 item 1) |
| The engine re-uploads own operations the remote lacks, with `remote repaired`; another graph's remote is refused by the graph-id and key checks (2026-11-04) | 1.7 |
| Operations of other devices are uploaded only by `ge sync restore` (2026-11-04) | 1.7, 1.10 (Part 5 item 2) |
| Copying a local graph renumbers nothing; a union meeting two operations under one `(device, seq)` keeps the first and reports `copy diverged` (2026-11-04) | 1.7, 1.11 (Part 5 item 3) |
| O4: twins accepted; deduplication and smarter merges after version 1 (2026-11-04) | 1.11 |
| Rebuilding: full-log devices replay their own `op` rows; a rebuild from the remote stays possible; others use a snapshot (2026-11-04) | 1.9 |
| A new full-log device loads a snapshot, then backfills below it into `op` without applying (2026-11-04) | 1.9 (compaction-v2 Backfill) |
| Snapshots hold state only, never the log (2026-11-04) | 1.9 (compaction-v2 Snapshots) |
| Purge rules frozen in version 1 (2026-11-04) | 1.3 (compaction-v2) |
| 4.5 dropped: no join drift wait, no `join incomplete` (2026-11-04) | 1.5, 1.11 |
| Conflicts question 7 settled by `join --merge` becoming a union (2026-11-03) | 1.3, 1.11 |
| Setup answer 3: `join --merge` of a local graph is allowed (2026-10-25) | 1.11 |
| D1: directory object, statuses with heads | 1.7, 1.15 |
| D2: rejoin only on request | 1.15 (devices.md section 6) |
| D3, D6, D7, D9: program text, iOS names, status salt, "(this device)" | not affected (devices.md, encryption-v2) |
| D4: changes not yet uploaded shown per device | 1.17 (devices.md section 8) |
| D5 and retire/pause: `retire [--force]`, `pause`, `resume`; `remove` goes | 1.15, 1.17 |
| D8: segments above a retired head deleted later | not affected; revisited by compaction-v2 question 1 |
| D10: restores and unions write statuses; the 412 rules | 1.10, 1.11, 1.15 (open question 8; Part 5 items 4, 5, 6) |
| Providers: R2 default; Azure as a native backend | 1.10 (moving a graph); nothing else is provider-specific |

## Part 4: open questions for the owner (not spec text)

"Lasting" is the complexity the finished system keeps, "effort" the work to build it, and "runtime" the cost when it runs.

### 1. The full-log setting: its name, its controls, and turning it off

**Background.** The answers make keeping the full log a per-device setting, on for Macs and off for iOS by default. They name no storage key, command or app control, and do not say what turning it off does. The old drafts proposed `meta.log` = `full`/`recent` with `ge sync log full|recent <dir>` (Opus) and `meta.keep_log` 0/1 with `ge sync keep-log on|off` (Fable). Fable deleted nothing when turned off; Opus deleted the history rows.

**Example.** The owner turns the setting off on a Mac to save 200 MB. It is the only device with a complete log. Afterwards no device can restore other devices' operations if the remote is lost.

**Options.**

- (a) `meta.full_log` 0/1; `ge sync full-log <dir> on|off` and a switch "Keep the full history on this device" on the sync page. Turning it off asks for confirmation, warns when this is the last complete full log, then deletes the rows. Lasting: one key, one command word. Effort: small.
- (b) As (a), but turning it off deletes nothing, and a separate `ge sync forget-history` deletes. Lasting: two words for one choice, and a state (off, history still held) that the status element cannot express.
- (c) As (a), with the setting as an option of `ge sync status` or `add`. Lasting: none new, but harder to find.

**Recommendation: (a).** Off means "keeps only operations in transit" (the 2026-11-04 answer), so deleting is what the setting says. The confirmation covers the risk.

### 2. A device that cannot re-upload its own lost operations

**Background.** The engine re-uploads its own operations the remote lacks (`remote repaired`). A device that does not keep the full log deletes its own operations once announced, so after a loss it holds none of them. The old spec stopped syncing in this case, because uploading "would leave a gap no device can fill". Now a device with the full log, or an export, can fill the gap with `ge sync restore`, and the decision notes that another graph's remote is already refused by the graph-id and key checks.

**Example.** The iPhone announced its seqs 1 to 900. A bug deletes its segments 600 to 900. The Mac, which keeps the full log, applied all of them. At its next start the iPhone finds the remote behind and holds nothing to upload.

**Options.**

- (a) Stop syncing this graph, with a notice: "the remote lost 301 of this device's changes, which this device no longer holds; run `ge sync restore` on a device that keeps the full history". Lasting: one stop state. Runtime: the iPhone's new edits wait in `op` until a restore.
- (b) Go on syncing, with the same notice. New operations are uploaded above the gap. Devices that already applied 600 to 900 see the new ones at once. New devices wait behind the gap until a restore fills it. Lasting: nothing new.
- (c) As (b), and the notice also goes to every device's sync page, through a field in the device's status. Lasting: one more status element.

**Recommendation: (b).** Nothing is lost by uploading, since the next operations are this device's own and the gap only holds back readers that lack it. The answer's reasoning (a wrong remote is caught elsewhere) removes the reason to stop.

### 3. What a restore needs, and how it runs

**Background.** Compaction-v2 says a backfilling log "cannot restore … as a full log". The answers do not say whether a restore needs a complete log. Spec-audit A8 found that the answers do not say how a restore is locked: oplog-opus needed no maintenance, while encryption-v2 runs a restore through the recovery procedure (pause, a local step that may make a key, resume, wait). Spec-audit A9 asks whether an entry left paused by an interrupted recovery is resumed with `ge sync add` or with the new `ge sync resume`, and whether the recovery's pause and the user's pause share the `paused` flag.

**Example.** An iPad that keeps only operations in transit runs `ge sync restore` after the bucket is emptied. It holds only its own unannounced operations, so the restore uploads almost nothing, and it writes statuses for every device it knows, with heads at 0.

**Options.**

- (a) A restore needs a complete log, or `--from`. It refuses otherwise, naming the devices whose statuses say they hold a complete one. It runs through the recovery procedure without setting `maintenance`, and resumes from `sync_state.history_upload`. A recovery pause and a user pause are different flags. An interrupted recovery is resumed by `ge sync resume`, and `add` keeps its one meaning.
- (b) A restore uploads whatever the log holds, and reports what is still missing.
- (c) As (a), but a restore sets `maintenance` and holds writes. Lasting: no concurrent writes during a restore. Runtime: writes wait for the whole upload.

**Recommendation: (a).** Restoring from part of a log writes heads that are too low, which is compaction-v2 question 1's hard case. The upload changes no table, so holding writes buys nothing.

### 4. Uploading blobs the remote lacks: during restores only, or as a standing duty

**Background.** The old join had a step 5: upload referenced blobs held locally that the re-seeded remote lacks. Fable's question 11 proposed making it a standing duty of every engine (`sync_state.blob_repair`, a command `ge sync repair-blobs`, and running after a `remote repaired`). The decision log lists this as unanswered. In this draft, restores, unions and own repairs upload the blobs they hold that their operations refer to. Blobs referred to by other devices' operations that this device happens to hold are uploaded only by a restore that uploads those operations.

**Example.** A restore from a Mac uploads all operations, but the Mac never downloaded 3,000 of the iPhone's photos. The iPhone holds them. After the restore, nothing uploads them, and other devices get "lost before upload" when they want them.

**Options.**

- (a) No standing duty. A restore or union uploads the blobs it holds. The user runs `ge sync restore` on each device that may hold blobs, which uploads no operations there, only blobs. Lasting: nothing new.
- (b) A standing duty, as Fable proposed: set by a restore's report, by `remote repaired` and by a command. Every engine lists `blobs/v1/` once and uploads referenced blobs it holds that the remote lacks, beside its other work. Lasting: one state key, one command, one background task. Runtime: one listing per repair.
- (c) As (b), with the restore writing a request into each device's status. Lasting: a status element and a cross-device request.

**Recommendation: (b).** After a loss, the blobs are spread over devices, and only each holder can put its own back. Asking the user to run a restore on every device is easy to forget.

### 5. Exports of an incomplete log, and what an export holds besides segments

**Background.** The answer defines an export as immutable plaintext segment files. It does not say whether a device whose log is incomplete may export. It also does not say how a restore from an export alone writes the statuses D10 calls for (names, retirements, heads) when no surviving database knows the devices. Compaction-v2 question 1 (b) notes that "a restore from an export would need the export to record heads".

**Example.** The bucket and every Mac are lost. The owner has an export from last week and an iPhone. The restore from the export can upload every operation, but the iPhone's `device` table may not know a device retired after the iPhone last synced. So it cannot write that device's status as retired, nor name the devices it never saw.

**Options.**

- (a) Refuse an incomplete log unless `--partial`; export segment files only; a restore from an export writes statuses only for ids its own `device` table knows, and reports the others. Lasting: nothing new. Runtime: a dead device may show as live (compaction-v2 question 12).
- (b) As (a), and the export also writes one small plaintext file per device, `devices/v1/<device hex>`, holding its name, retirement and head as the export's database last knew them. These files are overwritten at each export. A restore from the export uses them where its own table has nothing. Lasting: one more file kind, and the only files in an export that change.
- (c) Exports always write what `op` holds, complete or not, and say which.

**Recommendation: (b).** It makes an export enough on its own, which is what a backup is for, at the cost of one small file per device. It does depart from "immutable files" for those files only, so it needs the owner's consent.

### 6. Checking a backup, and reading a copy of the remote with `--from`

**Background.** Oplog-opus question 3 proposed `ge sync verify-backup <dir>`, which checks that a backup covers every device's seqs through its head. The decision log lists this as unanswered. The answers read only exports with `--from`. Fable proposed one reader for both forms, and encryption-v2 says a copy of the remote is "copied back".

**Example.** The owner keeps an `rclone copy` of the bucket on a disk. A compaction pass ran during the copy, and one segment was deleted between listing and fetching. The copy then lacks seqs 4,097 to 8,192 of one device, which nobody notices until it is needed.

**Options.**

- (a) No verification; `--from` reads exports only.
- (b) `ge sync verify-backup <dir> <backup>`, which checks an export or a copy of the remote against the statuses (heads) and reports missing ranges. A copy of the remote is checked only with the keys. `--from` reads exports only.
- (c) As (b), and `--from` also reads a copy of the remote, opening its envelopes, so that restoring needs no other tool.

**Recommendation: (b).** A copy of the remote has a known failure mode (copying during compaction), and a check that costs one listing catches it. Copying back with the tool that made the copy is already simple.

### 7. Graphs without a remote: rebuilding and restoring a local graph

**Background.** Every graph keeps its log, local graphs included, but `ge sync rebuild` and `ge sync restore` are defined for synced graphs. A local graph has no remote to restore and no engine to rebuild it. Its owner can back it up by `ge log export` or by copying the directory.

**Example.** A local graph's tables are damaged by a bug. Its log is intact. Or its disk dies, and an export survives.

**Options.**

- (a) `ge sync rebuild <dir>` also works on a local graph: `graph-syncd` runs the local replay with no engine left behind. `ge sync restore --from <export> <new dir>` on a directory without a database creates a local graph whose log is the export (a new device id, the export's graph id) and replays it. Lasting: two existing words gain the no-remote case.
- (b) A separate `ge log` family: `ge log rebuild <dir>`, `ge log import <export> <dir>`. Lasting: a second family of recovery words.
- (c) None in version 1: a damaged local graph is switched to synced and rebuilt, or copied from a backup of the directory.

**Recommendation: (a).** One word per recovery, whatever the mode. The replay code is the engine's in either case.

### 8. A union's statuses for device ids the target already knows, including the merging device's own

**Background.** D10 says a union publishes the other graph's device ids as retired, at the head it uploaded. Compaction-v2 (Devices) and groups-v2 (Restores and unions) read this as "only ids the target does not know", since a copy that shares history holds ids that are live in the target. They ask the owner to confirm, but neither lists it as a numbered question. One case is not covered at all: the merging device's own id may already be known to the target, because a copy of it was synced there first.

**Example.** Local graph L (id `l`) is copied to L′ (id `l′`, holding `l`'s seqs 1 to 50). L′ is switched to synced first, which writes `l` as retired at 50. Later L, which has written `l`'s seqs 51 to 80, merges into the same graph. If L kept writing as `l`, its 51 to 80 would sit above a retired head, and no reader would ever apply them.

**Options.**

- (a) D10 as worded: retire every id of the other graph. This retires live devices of a shared history.
- (b) Write a retired status only for ids the target lacks. If the target knows the merging device's own id, the device first takes a new identity for the merge. It keeps the id's operations through the target's head as shared history, after checking that they are the same operations. It re-numbers the rest under a new id, exactly as a retired device does when it rejoins. Lasting: the rejoin rule, reused. Effort: small.
- (c) Refuse a merge when the target knows the merging device's own id.

**Recommendation: (b).** It is the only option under which every applied operation reaches every device, and it adds no rule of its own.

### 9. What a merge does to the remote the graph leaves

**Background.** A synced graph that merges into another graph stops syncing its old remote. The answers do not say whether it says goodbye there. Its old status stays live, holding back `ge blob gc` and trimming in the old graph for good. Its operations not yet announced there never reach the old graph's other devices.

**Example.** A Mac syncs graph A with an iPad and merges into graph B. Its last 20 changes before the merge were not yet announced in A. The iPad, still on A, never sees them, and A's device list shows the Mac as live forever.

**Options.**

- (a) Nothing: the device just stops syncing A.
- (b) Before the local step, the device uploads everything pending to A and retires itself there, as `ge sync retire <dir>` does (D5). The merge refuses if A cannot be reached, unless `--force`, as for `retire --force`. Lasting: the merge reuses retirement. Runtime: one upload and one status write.
- (c) Ask at the prompt.

**Recommendation: (b).** The old graph stays consistent and its device list stays honest. Devices of A that should follow merge into B the same way, and question 8 (b) handles their ids.

### 10. Switching to synced when the remote already holds a graph of that id

**Background.** A copy of a local graph keeps the graph id. If both copies are switched to synced with `ge sync add`, the second meets a remote that already holds key records, a directory and the first copy's operations. Switching makes "the graph's first key" (encryption-v2), which would then write a second first key.

**Example.** The owner copies a local graph to a second Mac, edits on both, then runs `ge sync add` on each.

**Options.**

- (a) `ge sync add` refuses when the prefix holds a key record or a directory, saying that the graph already exists there and naming `ge sync join --merge <dir> <graph id>`.
- (b) `ge sync add` runs a merge in that case.
- (c) `ge sync add` gives the graph a new graph id first. Two copies then become two graphs, which a later merge can still join.

**Recommendation: (a).** A merge has a prompt and checks of its own. Running it silently from `add` would hide that two histories are being joined. (c) contradicts keeping one graph id.

### 11. The key number of the import flag

**Background.** The import flag is decided (2026-11-03), but no key number is assigned. Groups take key 6. Oplog-opus proposed key 7. The set-data key numbering (conflicts question 9) is also open, but action keys do not collide with operation keys.

**Example.** The shared vectors cannot be regenerated with the flag until it has a number.

**Options.** (a) Key 7. (b) Decide every new operation key together, with the groups marker and any origin field, when the format is frozen.

**Recommendation: (a).** It is free, and nothing else is proposed for it.

## Part 5: problems found (not spec text)

Contradictions in the answers, and between the answers and the v2 drafts:

1. **"Parts of incomplete groups" in `op`.** The 2026-11-04 answer lists them among what a device without the full log keeps. Groups-v2 holds them in `deferred`, and with heads they exist only briefly (groups-v2 Part 8 item 11; spec-audit, decision log item 20). Section 1.4 follows groups-v2.
2. **"Operations of other devices are uploaded only by `ge sync restore`"** contradicts the union answer ("operations uploaded under their original device ids"). It also contradicts switching to synced, which must upload a local copy's shared history. Read as "the engine never uploads them on its own: only a restore, a merge or a switch does, each asked for by the user" (sections 1.6, 1.7, 1.11).
3. **"A union … keeps the first"** does not say whose operation is first. Only the target's can stand, since other devices have applied it and its segments are immutable. The merging device has applied the other form, so it diverges from every other device unless it replays its log with the target's operations in their place. Section 1.11 requires that replay. Groups-v2 question 8 covers what happens to the operations after the divergence, but not the merging device's tables.
4. **D10's "a union publishes the other graph's device ids as retired"** retires live devices when the merged graph shares history with the target. It also leaves the merging device's own id unhandled when the target knows it. Compaction-v2 and groups-v2 add an exception "for the owner to confirm", but no numbered question asked it. Open question 8.
5. **D10's restore head** "the highest seq it holds without a gap" must be the end of a whole change (groups-v2 Part 8 item 3), and can be too low (compaction-v2 question 1). Section 1.10 cross-references both and requires a complete log (open question 3), which keeps the head from being lower than the restorer's knowledge.
6. **devices.md section 4's 412 rule** rewrites the status when the head read back is at or below `uploaded_seq`, without checking the segments. After a restore that held less of this device, or a copied-back backup, that announces operations no segment holds, and new devices stall behind the gap. Section 1.15 runs the lost-operation checks first.
7. **Compaction-v2's Starting from a snapshot empties `deferred`.** That is right when the operations are downloaded again. A local replay (groups-v2, Replaying the local log; the rebuilding answer) must keep `deferred`. Operations deferred for an unknown format version, a gap or drift are not in `op` on a full-log device, since they enter `op` when applied. Section 1.9 keeps it. Groups-v2 does not say.
8. **Encryption-v2 (Upload) uploads "every referenced current blob"**, which takes oplog-opus's relaxation for a device's own operations. With blobs kept forever (2026-11-04) and the spec's rule unchanged, a blob whose version was replaced before upload would never reach the remote. It would then be lost from history once the device evicts it. Section 1.13 keeps "every referenced blob" for own operations (spec-audit B1). Encryption-v2 should drop "current", or the owner should decide the relaxation.
9. **Groups-v2 Part 4 ("Taking a new identity on a full log")** still says a copied local imported graph "re-numbers its 24 MB log". Its Part 1 was corrected after the spec audit, but this paragraph was not. The decision is that copies renumber nothing.
10. **devices.md has no element for the full log.** The answer requires each status to say whether the device keeps it, and devices.md's header lists the D1 to D10 changes but not this one. Section 1.15 appends element 8.
11. **`ge blob gc`'s third condition** ("writers refer to a hash only when they hold the blob or the hash is current") constrains writers, so it must hold for every writer still running when gc is first used. Stating it only with gc would make gc wait until no version-1 writer remains. Section 1.13 states it now.
12. **Copies of a local graph share the graph id**, so two copies switched to synced meet in one prefix, and the second would make a second "first key". No answer covers this. Open question 10.
13. **`remote repaired` works only on devices that keep the full log**, and only while the remote's key records survive. A transit-only device has deleted its announced operations (open question 2). Without key records the engine can use no key (encryption-v2 Part 9 item 5). The answer's wording suggests every device repairs its own operations.
14. **The commands as decided name no graph.** `ge log export <dir>` and `ge sync restore --from <dir>` name only the export directory. Sections 1.14 and 1.18 add the graph argument the way `ge sync` commands name it.
15. **A restore from an export alone cannot write complete statuses**, since an export holds no names, retirements or heads (compaction-v2 question 1 (b) noted the heads). Open question 5.
16. **The 2026-11-02 answer** "a blob no current data value uses may be deleted" stands unmarked beside the 2026-11-04 "blobs are kept forever for now" (spec-audit, decision log item 19). Section 1.13 follows the later answer.
17. **The decision log's 5.2** still records re-seeding "as a deliberate command" and rejoining "through the existing join procedure" (spec-audit, decision log item 13). Both are superseded by the answers this draft implements.
18. **Labels v2 and v3 agreements** ("`join --merge` matches plain labels by text", "by hash too") contradict O4 (spec-audit, decision log item 22). Section 1.11 follows O4: twins.
19. **Unanswered draft questions.** The decision log's restructured version notes that oplog-opus question 3 (`verify-backup`) and oplog-fable question 11 (blob repair) have no recorded answer. They are open questions 6 and 4.
20. **Spec text this draft does not replace**, which still needs other drafts. The spec's Discovery says "Outside a rebuild or join" and "Every device id that ever wrote stays in the listing", both replaced by devices.md and compaction-v2. The spec's own-remote check speaks of "the highest seq in object storage", which is stated through heads in compaction-v2. The spec's "A device never compacts an operation it could not fully decode" goes with compaction-v2.

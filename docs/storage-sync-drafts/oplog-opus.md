# The operation log as the definitive copy of a graph

Draft for the owner, 2026-11-02. It works out what [storage-sync.md](../../docs/archive/storage-sync.md) and the decisions in [storage-sync-decisions.md](../../docs/storage-sync-decisions.md) become under the decision of 2026-11-02 ("the operation log is the definitive copy of a graph") and the owner's nine answers. Part 1 is the summary. Part 2 goes through the spec section by section. Part 3 lays out the choices the answers leave open. Part 4 covers purging (requirement 7). Part 5 has the numbers. Part 6 lists what the current code makes easier or harder. Part 7 is the numbered questions, and Part 8 the things the answers did not anticipate.

## Part 1: summary

**One idea replaces five procedures.** A graph is a set of operations, and its state is a function of that set, whatever order they are applied in (spec, Merge semantics). Operations name no graph id, and device ids and node ids are random. So **the operations of two different graphs can simply be put together**: the union of two logs is a valid log, and its state is what add-wins merging of the two histories gives. Once every graph keeps its operations, this one fact replaces:

- **switching a local graph to synced.** The engine uploads the log the graph already has. No seed operations, no new tags, and no device-id or `next_seq` reset.
- **`join --merge`.** The engine unions the local log with the remote's: it uploads its own operations and downloads the rest. It saves no state and re-adds nothing. Removals are not re-issued "by intent", data differences are not reported, and nothing waits for drift. The result is exactly concurrent editing: adds win, and differing data is an ordinary multi-value conflict.
- **re-seeding a lost remote, and joining a re-seeded remote.** Any holder of operations restores the remote by uploading what it holds. A remote under a new graph id or key is the same log under another name, so other devices **re-point** to it and keep their version vectors.
- **a lost graph key.** A device that holds the full log uploads it to a new graph id under a new key, and no history is lost (the encryption design accepted losing it).
- **rebuilding.** A device that keeps the full log rebuilds from it locally, without the network.

What remains of "seed operations" is one writer: **importing** (node files today, perhaps other formats later). It is an ordinary large change, a group.

**Where the log lives.** It lives in the `op` table, renamed `log` in this draft, beside the materialized tables in the same database, and written in the same transaction as them. Each operation is stored once, with its bytes. Local graphs write it too: the writers already build every operation and drop it in local mode. A device setting `meta.log` is `full` or `recent`:

- `full` keeps every operation it writes or applies.
- `recent` keeps what the spec keeps today: own operations until they are uploaded, operations it could not fully decode, and parts of incomplete groups. The remote holds the rest.

A local graph is always `full`, since it is its only copy. Recommended default: `full` on every device, with `recent` as an opt-out (question 1).

**Backups.** There are two forms, with one layout. A copy of the remote (encrypted, so it needs the key code) is restored by copying it back. A log export is the same layout without the envelope: plaintext segment files under `ops/v1/<device>/`, block-aligned so that files never change once written. `ge log export <dir>` writes it incrementally and `ge sync restore --from <dir>` reads it. A copy of `graph.sqlite3` made with `.backup` is also a full log.

**Snapshots** stay remote and derived, as in the compaction proposal. They serve new devices and `recent` devices. A `full` device rebuilds from its own log, and needs no local snapshot, since its tables already are its state.

**Blobs.** The log is definitive for metadata only. The engine deletes a blob, remotely and locally, once no current data version has used it for a grace period (30 days, question 6). After that, history keeps only the blob's hash and size. Uploads no longer require the blobs of superseded versions.

**Purging later.** This needs two permanent rules in version 1:

- a reserved **redacted action** form `{0: 0, 1: digest}` that every reader applies as nothing;
- a "same operation" rule that treats an action as equal to its redaction.

It also needs one storage rule: whoever holds two forms of an operation keeps the more redacted one. A purge then replaces actions whose effects are already dead with their redactions, and never removes an operation. Seqs, tags (action indexes), version vectors and changes stay intact (Part 4).

**Times (requirement 9).** The new decision removes three of the four writers that needed an operation's clock not to count: switching, re-seeding and the join's re-adds. Only importing remains. That makes the **per-operation flag** (key 7, `imported`) the clearly simpler choice. The per-node rule would need an "unknown time" encoding and would force `mg` to state "now" explicitly (Part 3, choice E).

**Encryption of the local log (requirement 8).** Encrypting it would protect nothing that the plaintext tables beside it do not already expose. The costs are concrete:

- the CLI would need graph keys, which it cannot read: `ge` is unsigned and has no data-protection keychain;
- local-only graphs would need keys;
- rebuilds and exports would need the key;
- `sqlite3` could no longer inspect the log.

The CPU cost is negligible. Recommended: keep it plaintext; the encrypted backup is a copy of the remote (Part 3, choice F).

## Part 2: the spec, section by section

Each entry names what is removed and what replaces it. "Groups", "encryption" and "compaction" refer to the combined drafts, which this draft assumes will be adopted.

### Opening paragraphs and Scope

- **Removed:** "metadata in a SQLite triple store materialized from an operation log", in its current reading where the log is remote only.
- **Replacement:** "A graph is its operation log. Every device materializes the log into SQLite tables for reading, and keeps the log itself, in full or in part (see The log). Object storage holds a complete copy of the log for synced graphs. Blob contents are not part of the log: the log names a blob by hash and size, and a blob that no current data version uses may be deleted."
- **Scope:** "All structure and metadata replicate to every device" stays true of the state. A new bullet says that the history replicates to the remote and to devices that keep the full log.
- **The decision log's "Already decided" list:** "Data and blobs are kept forever" becomes "inline data is kept with the history; blobs are kept while a current version uses them". "The complete operation history is kept forever" stays, qualified by purging (Part 4).

### Identifiers and clocks

- **Unchanged:** device id, graph id, operation id, the HLC, `maxDrift` and deferral.
- **Graph id (amended).** It names a remote prefix and its keys. It is **not part of any operation**. Today that is incidental; it becomes a relied-on property, so this text should state it as **permanent**: no operation field may name the graph, so that logs can be unioned and moved. A database records the graph id of the remote it syncs with. Joining with `--merge`, restoring to a new prefix and re-pointing change that id; those are deliberate commands. The guard "against syncing a database with the wrong remote" becomes "a database syncs only with the graph id it records; changing it is a command".
- **Local events in local mode.** The clock already advances in local mode (both writers do it), so nothing changes there.

### Operations

- **Encoding.** Two keys are added:
  - key 7, `imported` (optional `true`), see choice E;
  - the reserved action kind 0, `redacted` `{0: 0, 1: digest bytes(32)}`, see Part 4.
  
  The key numbers are proposals; the conflicts drafts also want keys on set-data, which are action keys and do not collide.
- **The same operation** (from the compaction proposal) is extended to cover redaction (Part 4). It stays permanent.
- **Invalid operations, Unknown data is preserved, Evolving the format:** unchanged. "A device never re-encodes an operation it received" gains "except to trim or redact it (see Purging)".
- **Merge semantics:** unchanged. Two sentences are added. The first: "The operations of two graphs may be unioned; the state of the union is the state of their concurrent histories (see Joining with `--merge`)". The second: "Writers that only make sure a fact exists (system nodes) write nothing when it exists, so a union of two graphs holds one system edge under two tags, which is one edge."

### Local database

- **Transaction length.** The long transactions listed in groups §2 lose switching to synced, re-seeding and a join's merge. They gain importing (already a large change) and a local rebuild's last step.
- **Durability before upload:** unchanged for synced graphs. A local graph uses `synchronous = NORMAL` like its tables do, so a power loss can roll back its newest changes, log and tables together, which is consistent.
- **"Every write transaction checks the database first":** unchanged.
- **The graph directory** gains an optional `log-export/` only if the owner wants the export inside it (question 3, which recommends against).

### Schema

The `op` table becomes the log. Renaming it to `log` is recommended, since "op" was "operations in transit"; this is cheap before the freeze.

```sql
CREATE TABLE log (                  -- the local log (see The log)
  device BLOB NOT NULL, seq INTEGER NOT NULL,
  hlc_wall INTEGER NOT NULL, hlc_counter INTEGER NOT NULL,
  bytes BLOB NOT NULL,              -- as received or written; trimmed or
                                    --   redacted forms replace it in place
  fully_decoded INTEGER NOT NULL,
  grp_first INTEGER, grp_last INTEGER,
  PRIMARY KEY (device, seq)) STRICT, WITHOUT ROWID;
```

`meta` gains `log` (`'full' | 'recent'`), a setting of this device written by clients, like `pin_all`. It is always `full` while `mode = 'local'`.

`sync_state` loses `join_saved_state` and `join_uploading_blobs`, and the notice kinds `join conflict` and `join incomplete`. It gains `restoring` (see Restoring) and the notice kinds `history gap` and `copy diverged`.

`deferred` stays: it holds operations that cannot apply yet. On a `full` device a deferred operation is not yet in `log`; it moves there when it applies. Putting deferred rows into `log` with an "applied" flag would make every reader of `log` filter, so they stay separate.

**The paragraph "The materialized tables are the local truth; operations are kept only in transit" is replaced by:**

> **The log.** The log is the definitive copy of the graph, and the materialized tables are a function of it: of the operations the version vector covers, plus the own operations, all of which are applied. A device keeps operations in `log`.
>
> - **What every device keeps:** its own operations until they are uploaded as whole changes; operations it could not fully decode; and the parts of a group whose last part is not uploaded.
> - **What a `full` device keeps:** every operation it writes or applies, from every device, for good (unless purged).
>
> A local graph is always `full`. A synced device's setting `meta.log` chooses:
>
> - Switching a device to `full` downloads the history it lacks into `log`, without applying it (the version vector already covers it), and sets `log = 'full'` when every operation below the version vector is there. Until then it is `recent` for every purpose.
> - Switching to `recent` deletes the rows that only `full` keeps.
>
> The engine publishes the setting in the device's status object, so that the sync page can show where the full history is.

### Copies of a database

A local graph now has operations, and copies of a log share history. That changes taking a new identity:

- **Synced: unchanged.** The own operations after the end of the last change uploaded whole are renumbered under the new id. The rows up to that point stay, as history under the old id; on a `full` device they were never deleted anyway.
- **Local: renumber nothing.** Take a fresh device id and keep the old id's operations as they are. Set the old id's version vector entry to the last seq the copy holds, and start `next_seq` at 1 for the new id.

The two copies are then two graphs with a common history. If they are ever unioned (joined with `--merge`, or both synced), the shared prefix is one set of operations, and their later edits are concurrent, which is exactly right.

The one failure: the original lost its newest operations to a power loss after the copy was made, then wrote different ones under the same seqs. A union then meets two different operations at one `(device, seq)`. The union keeps the first it had, refuses the other, and adds a `copy diverged` notice naming the range. Compaction's "copy detected" rule handles the same case in the bucket. Part 3, choice G, weighs this against tracking a durable seq.

**The engine double-checks against the remote:**

- "If the remote's highest own seq is below `uploaded_seq` … stops syncing … re-seeding, `ge sync reseed`, is the recovery" becomes "… stops syncing and reports it; the recovery is `ge sync restore` (see Restoring a remote)".
- Stopping, not restoring automatically, stays: an unexplained loss deserves the user's attention, and uploading into a remote that is the wrong one would put operations there.

### Modes

- **local:**
  - **Removed:** "Commands update the edge, node and data tables directly and write no `op` rows."
  - **Replacement:** "Commands write operations exactly as in synced mode (log rows, clock, `next_seq`, the own version vector entry), and no engine uploads them."
  
  The only difference between the modes is whether an engine syncs the graph: the setting `mode` says that an engine is responsible for the graph, so a CLI cannot write changes that the service would never upload (that reason stays).
- **synced:** unchanged.
- **Switching a local graph to synced:**
  - **Removed:** the whole paragraph (seeds, deleting local tags, dropping tombstones, `next_seq` restarting at 1).
  - **Replacement:** "Switching sets `mode = 'synced'` and makes the graph's first key (encryption). The engine then uploads the log: its own operations from seq 1, and the operations of other device ids that the log holds (from a copy, or from a graph unioned in earlier), as in Restoring a remote. Nothing is rewritten."
  
  The switch is no longer one long transaction. It is a one-row change, and the upload is ordinary background work.
- **Seed operations:**
  - **Removed:** the whole paragraph, and the groups draft's "Writes that re-add a whole graph".
  - **Replacement:** "**Importing.** An import (from node files) is one change, written as a group, with the `imported` flag on its operations (see Times). It is the only write that re-adds a graph's worth of facts."
  
  Legacy local SQLite graphs made before local mode wrote operations hold tags with no operations. They are migrated once: the migration writes one imported change that re-adds their state (the existing `reAddEverything` / `seedFromCurrentState` code, used one last time), or the owner re-imports from node files. Development graphs can also simply be discarded (question 9).

### Applying an operation

- **Unchanged:** the rules, with groups' amendments.
- **Added:** "On a `full` device the applying transaction also inserts each applied operation into `log`. One that was invalid is kept too: the log keeps bytes, not interpretations."
- **Re-applying kept operations after an upgrade:** unchanged. On a `full` device, "kept" means the rows with `fully_decoded = 0`, which are no longer deleted once re-applied. The flag is set to 1 instead.

### Rebuilding

**Replaced by:**

> **Rebuilding** empties the materialized tables, the version vector and `deferred` (in one transaction with `maintenance = 'rebuilding'`), then applies a log:
>
> - **A `full` device** replays its own `log` by default. This is local: no network and no key. It applies each device's operations in seq order, merged across devices by timestamp, which is the apply order labels v3 proposed, and changes whole. Then it retries `deferred` and clears maintenance.
> - **A `recent` device**, or one asked with `--from-remote`, starts from the newest remote snapshot and downloads what lies above it (compaction's procedure). Its kept rows are then applied last, as today.
>
> A full replay needs no snapshot. Snapshots exist for devices that lack the log.

The compaction proposal's question 4 ("does a damage repair start from a snapshot") narrows to `recent` devices.

### Re-seeding a lost remote, and joining it

**Removed entirely:** the five steps, the 10-minute drift wait (decision 4.5), `join incomplete`, the data-difference report, and "History before the re-seed is lost". Also removed: `GraphStore.reseed` / `joinReseeded` and `Recovery.reseed` / `.join`.

**Replaced by three sections.**

> **Restoring a remote.** A remote has lost operations when a device's own-remote check finds its own seqs missing, or when the user knows the bucket is gone. Any device restores it, when the user asks (`ge sync restore <dir>`, or the app's Recovery section). It uploads every operation it holds that the remote lacks, device by device in seq order. It uses the ordinary segment format and sizes, and seals with the current key. If the bucket lost its key records too, it first writes the records of the keys it holds (encryption's Starting to use a key, steps 1 and 2, for each held key). Then it uploads the blobs of current data versions that it holds and the remote lacks.
>
> Several devices may restore at once. They upload identical operations (the same bytes, or the same operation under the comparison rule), so overlapping segments are harmless, as after compaction. A device uploads another device id's operations only while restoring (or uploading a unioned log, below). The engine never does it on its own.
>
> Afterwards, the engine reports the **gaps** that remain: device ranges that no listed segment holds and that this device does not hold. Each is shown as a `history gap` notice ("operations 120–480 of <device name> are in no copy reachable from here; a device that keeps the full log or a backup can restore them with `ge sync restore`"). Readers wait behind a gap as they do today. A device whose own operations were all uploaded and then lost, and which keeps only `recent`, cannot fill its own gap. That is the cost of `recent` (choice A).
>
> `ge sync restore --from <dir>` restores from a backup: a copy of the remote, whose objects are copied back as they are, or a log export (sealed on upload).

> **Moving a graph to a new remote, and re-pointing.** Restoring into a new prefix, bucket or provider, or under a new graph id and key (after a lost key), is a restore into an empty remote. Other devices then **re-point**: `ge sync repoint <dir> <graph id> [remote]` changes the recorded graph id and remote, keeping everything else (version vector, log, `uploaded_seq` if the restored remote holds the device's operations through it, else lowered to what it holds). The engine then uploads what the new remote lacks and downloads the rest. It needs no maintenance, no saved state and no merge. The own-remote check is the safety: a device that re-points to a remote holding a different history under its own id takes a new identity, as for any copy.

> **Joining with `--merge`** (a graph already on this device, local or synced, joins another graph's remote). In one short transaction the engine records the new graph id and remote and sets `uploaded_seq` to 0. If the graph was synced elsewhere, its operations stay as history under their device ids. Then it uploads every operation in its log that the remote lacks (its own and those of other device ids it holds) and downloads the remote's. The resulting state is the union. Nothing is re-added and nothing is re-issued:
>
> - facts both graphs have are one fact under two tags;
> - a node with different data on each side shows as a multi-value conflict;
> - removals on either side act only on what that side had seen (add-wins);
> - creation times are the earliest of either side.
>
> A device that keeps only `recent` cannot merge, since it lacks its graph's history: it is asked to switch to `full` first, which downloads that history from its old remote, or the merge is refused.

**Running a recovery.**

- **Entry points:** `ge sync rebuild`, `ge sync restore`, `ge sync repoint` and `ge sync join --merge`. `reseed` is removed.
- **Locking:** a local rebuild holds the engine lock and maintenance as before. Restoring and re-pointing need no maintenance, since clients may go on writing.
- **The decision log:** answer 3 of the setup batch ("`join --merge` of a local graph: allow") stands with the new meaning. Decision 5.2 ("keep re-seeding as a deliberate command") is reversed by this decision.

### Blobs

- **Removed:**
  - "In synced mode a blob referenced by an operation must be uploaded before the segment containing that operation";
  - "Garbage collection … is not part of version 1 … since an old operation may still refer to a blob";
  - "The re-seed operations are the other exception".
- **Replacement:**

> **Which blobs are kept.** A blob is **current** while a live data version uses it, in the state at this device's version vector, conflicted versions included, or while an own operation not yet uploaded refers to it. Only current blobs are guaranteed. History keeps every version's hash and size, and its inline content (1 KiB or less) inside the operation, but the content of a blob version that stopped being current may be gone. Reading such a version (history browsing, a conflict resolved long ago) says so readably ("the content of this version was not kept (blob-not-kept)").
>
> **Upload.** Before uploading a segment, the engine uploads the blobs that the segment's set-data actions name and that are current, and missing remotely. A set-data whose version is no longer current at upload time (replaced before the cut) needs no blob. The "lost before upload" rule now applies only to current blobs.
>
> **Collecting blobs (remote).** An engine may delete a remote blob when:
>
> 1. no data version in the newest complete snapshot it built uses it, and no set-data in the segments above that snapshot names it;
> 2. that has held for the **grace period** (30 days, policy), measured from when the engine first recorded the blob as unused, in a local table `blob_unused (hash, since)`;
> 3. every non-retired device's status object covers the operation that made it unused.
>
> Then the uploader's guard. A writer may write a set-data naming a hash whose blob it does not hold: `mg` copies data by hash, and resolving or restoring an old version names its hash. Its engine re-checks presence (HEAD) for such a segment's current blobs, with no presence cache older than the grace period. If one is missing, it records `data lost before upload` as today, and the version reads as "not kept". The window is a device that wrote such a set-data and stayed offline longer than the grace period.
>
> **Collecting blobs (local).** A device deletes a local blob file once it is not current and not pinned. That is always safe: a blob that is not current is not guaranteed anywhere.

The engine's lifetime blob-presence cache must become bounded (the compaction proposal flagged this).

### Encryption

Amendments to the combined design:

- **A lost key.**
  - **Removed:** "Without a code, any device that still has its database re-seeds (a new graph id and key), keeping the current state and losing the history."
  - **Replacement:** "… a device that keeps the full log moves the graph to a new graph id and key (Moving a graph), keeping the whole history. A device that keeps only `recent` can move only what it holds, and the history before it is gapped."
- **"Starting to use a key: switching, re-seeding, rotating":** re-seeding becomes moving.
- **Rotation (optional):** a full re-encryption of history after a rotation is possible by moving the graph. Compaction's question 11 (re-encrypting old segments in place) still applies to in-place rotation.
- **Local log:** stated as plaintext, like the tables (choice F).

### Atomic groups

- **Removed:** the paragraphs on seeds as groups, and "a device joining during a switch can edit a partial graph" (no switch writes anything any more). The join amendments go: there is no step 1, step 2 bound or step 4.
- **Kept:** everything else. Local mode now writes groups too, so a large local change is cut into parts and `long-write.lock` applies to local graphs.
- **Uploading a unioned or restored log:** it uploads groups as their bytes, and a group is uploaded whole before `uploaded_seq` counts it, as today.

### Compaction and snapshots

- **History is complete (permanent):** unchanged. It is now one of several copies of the log.
- **Merging and the deletion rule:** unchanged, with redaction added beside trimming in "outranks" (Part 4).
- **Snapshots:** unchanged as remote derived objects. "Starting from a snapshot" applies to new devices and `recent` rebuilds. A new `full` device instead downloads every segment into `log` and applies above the snapshot, or replays everything (question 4).
- **Tombstone pruning: a bug under this decision.** The sweep's condition "`NOT EXISTS (SELECT 1 FROM op …)`" was meant as "not a kept operation". On a `full` device every operation has a row, so nothing would ever be pruned. It must read "no row in `log` that is own and not uploaded, or not fully decoded".
- **Snapshots and purging:** a purge prunes every snapshot whose version vector does not cover the removals it redacted (Part 4).

### Devices (batch 5)

- **Status objects** gain `log: full | recent`, so that the sync page shows "full history on: <devices> and the remote".
- **Retirement (5.2):** "rejoins as a new device, re-adding its unuploaded facts through the existing join procedure" becomes "takes a new identity and uploads its unuploaded operations under it", which the decision log already called possibly enough.

### Times (batch 4)

- **Removed:** "Seed operations always set [the time field]; switching to synced, re-seeding and joining keep creation times."
- **Replacement:** "An operation with `imported` set counts for no node's times. Its add-node actions' explicit times are the node's only times from it; a node it touches with none has no time from it, which is the 'unknown' of T6." See choice E.

### Processes on one device; Sync configuration; Command-line behavior

- The process table is unchanged.
- **Commands:** `ge sync reseed` and `join --merge`'s merge step are removed. New commands are `ge sync restore`, `ge sync repoint`, `ge log export <dir>`, and `ge sync log full|recent <dir>` (or an app setting).
- **`ge sync status`** shows `log: full (N operations, M MB)` and the gaps.
- **Command-line behavior:** "in synced mode, one operation" becomes "one change, in every mode".

### Implementation plan

Step 2 ("local mode") includes writing operations. Step 3 shrinks: synced mode only adds the engine.

## Part 3: choices the requirements leave open

Each choice separates **lasting complexity** (concepts, exceptions, maintenance), **implementation effort**, and **runtime cost**.

### A. What `recent` keeps, and the defaults

Requirement 2 lets each device choose. The question is what the cheaper choice keeps, and what each device does by default.

- **A1. `recent` = today's transit set** (own until uploaded, undecoded, incomplete groups). *Lasting:* no new concept beyond the setting. The restore guarantee becomes conditional: "the remote can be restored if the union of `full` devices, backups and transit sets covers it". *Runtime:* minimal storage.
- **A2. `recent` keeps everything above the newest snapshot.** *Lasting:* a second boundary to explain ("the device holds history since <date>"). It adds a little restore power: a `recent` device can fill gaps above a snapshot. But snapshots do not restore history below them, so the guarantee is no stronger in kind. *Effort:* a pruning rule tied to snapshot cadence.
- **A3. Only `full`** (requirement 2 fixed to "everyone keeps everything"). *Lasting:* simplest: every device is a complete copy, and restore always works from any device. *Runtime:* every device stores the whole history (Part 5: about 23 MB at import, then about 15–20 MB a year; much less than blobs) and a new device downloads it (a minute at most).

**Recommendation: A1, defaulting to `full` on every device.** With `full` on, `recent` is an explicit opt-out for a device short of space. Part 5 shows the log is tiny next to the owner's blob data (23 MB at import, about 225 MB after ten years, against 49 GB), so the default costs nothing that matters. The choice survives for the requirement and for some future constrained device. Defaulting iOS to `recent` would save tens of MB, and would make "which devices could restore the remote" depend on settings nobody remembers.

### B. Where the log is stored

- **B1. Rows in the database** (`log` table). *Lasting:* one store, one transaction, so crash consistency between the log and the tables is SQLite's, and there is no second durability protocol. *Effort:* both writers already build every operation and insert the row in synced mode. Local mode only has to stop skipping it (Part 6). *Runtime:* a second write of each operation's bytes (tens of bytes per action), and about 30% more database. Backups by plain file copy of a live WAL database are unsafe (`.backup` or `VACUUM INTO` are needed), and Time Machine copies the whole database file whenever it changes.
- **B2. Segment files in the graph directory**, plaintext, the remote's layout. *Lasting:* a second store, with its own write-ahead discipline: written, fsynced and renamed before the transaction that applies them commits, as blobs are. It needs reconciliation after crashes (files without rows, rows without files) and its own compaction or block rule. The CLI must write it in local mode, where no engine runs, so Haskell grows a file log too. *Runtime:* immutable files make incremental backups (Time Machine, rsync) trivial.
- **B3. Rows as the store, plus an incremental export to files** (choice C). *Lasting:* B1's single store, with the export as a derived, rebuildable artifact. *Effort:* one command, which shares the segment encoder that both implementations have for the vectors.

**Recommendation: B1 for the store, with B3's export as the "copy of the log files".** B2's only advantage is backup ergonomics, and the export provides that without making files part of the database's truth.

### C. The backup format

- **C1. A copy of the remote** (rclone or a second bucket). It is encrypted and holds blobs and snapshots too. Restoring it is copying it back. It needs the key code to be useful.
- **C2. A log export:** plaintext segment files, `ops/v1/<device hex>/<seq end>-<seq start>-<BLAKE3 prefix>.seg`, in the remote's segment plaintext format. Cuts are aligned to compaction's level-3 blocks (4,096 seqs, 4 MiB cap), so a file once written never changes, and an incremental export adds files. It holds no blobs: `ge log export --blobs` would copy the current ones. `ge sync restore --from` reads it. It is readable without any key.
- **C3. `.backup` of `graph.sqlite3`.** A copy of the database is a complete log on a `full` device. Restoring it makes a copy, which takes a new identity, and its log can then be uploaded.

All three work with restore. **Recommendation: support C1 and C2 as the two forms requirement 5 names, with one layout. C3 works without extra code.** One caveat for C1, to state in the docs: a copy made while compaction runs can list a segment that is deleted before it is fetched. The tool must not mirror deletions, and should be re-run on errors. A `ge sync verify-backup <dir>` that checks every device's seqs are covered is cheap and worth having.

### D. Restoring: automatic or on request, and who may upload other devices' operations

- **D1. On request only** (recommended). Restoring is a user command. The engine uploads another device id's operations only while restoring or uploading a unioned log.
- **D2. Automatic:** an engine that finds operations missing remotely that it holds uploads them. *Lasting:* simpler to use, but it turns a wrong-remote configuration, or a malicious deletion, into silent re-uploads. It also makes "who writes which device's segments" a routine path rather than a rare one.

**Recommendation: D1.** It is the same rule the owner set for re-seeding (never automatic). The decision log's 5.2 phrasing carries over.

### E. Times: the `imported` flag or a per-node rule (requirement 9)

The question: how does an operation's own clock not count for node times? Before this decision four writers needed that:

- switching to synced (seeds);
- re-seeding;
- a join's re-adds;
- importing node files.

After it, **only importing remains**, plus the one-time migration of legacy local graphs, which is an import too. `mg` does not need it: its clock should count, since it modifies the survivor, and its explicit time on the survivor's add-node only adds an earlier creation instant.

- **E1. A flag on the operation** (key 7, `imported: true`): this operation's clock counts for no node's times; only explicit times on its add-nodes do. *Lasting:* one optional key, one reading rule, and one writer that sets it. It survives unions, restores and purges, since it is a property of the operation's bytes. Its meaning is easy to state: an import records times from elsewhere, and the moment of importing is not an edit. Nodes the import gives no time have no time, which is T6's "unknown". *Effort:* trivial in both readers.
- **E2. A per-node rule**: an add-node with explicit times in an operation makes that operation's clock not count for that node. *Lasting:* it needs:
  - an explicit "unknown" encoding (an empty time list) for the 7,068 imported nodes with no date-tree time;
  - a reader rule that scans the operation for each touched node;
  - `mg` to state "now" for the survivor explicitly, since giving it its earlier creation time would otherwise suppress the merge's own clock.
  
  Every future writer that copies times must remember that last point. No operation key, but three exceptions.
- **E3. Neither**: the import's clock counts. Every imported node's modification time becomes the import moment, so `ls` shows the import date on every node, with a dot marker. That defeats T3.

**Recommendation: E1.** The new decision is what makes it clearly better: with seeds and joins gone, the flag has one writer and one obvious meaning. Under E2 the cost falls on `mg`, a frequent command, for the sake of a once-per-graph import. Re-seeding as a second writer of untimed re-adds no longer exists.

### F. Encrypting the local log (requirement 8)

What it would cost, concretely:

1. **Keys in every writer.** Every write appends to the log, so whoever writes must encrypt. The CLI never reads graph keys: `ge` is unsigned and cannot use the data-protection keychain (spec, Credentials), so every CLI write would have to go through `graph-syncd`. That reverses the "database is the only channel" design and makes `ge` unable to write while the service is not running. The alternative is a second, local key stored in a file beside the database, which protects nothing from someone who has the directory.
2. **Keys for local graphs.** Today keys are made when a graph first syncs (encryption's Starting to use a key). Local graphs would need keys from creation, and a local key lost means a local log unreadable.
3. **No protection gained.** The tables beside the log hold the current graph in plaintext, and the blobs are plaintext files. Encrypting the log would hide only past states, from someone who already holds the device's files. On iOS, Data Protection already encrypts the files at rest. On macOS, FileVault does.
4. **Lost tooling.** `sqlite3` inspection of the log, the plaintext export, and a rebuild without the key would all go.
5. **CPU:** negligible (ChaCha20-Poly1305 runs at about 1 GB/s; the log is tens of MB).

To protect the whole local graph one would encrypt the database (SQLCipher or similar) and the blob files, which is a separate project. **Recommendation: plaintext. The encrypted backup is a copy of the remote (C1). A plaintext export (C2) is the user's to store on an encrypted volume.**

### G. Copies of a local graph

Taking a new identity in local mode:

- **G1. Renumber nothing** (recommended). The copy keeps all old-id operations as shared history and writes under a new id. A union of the two later is correct, except that a power-loss rollback on the original between copying and writing gives two different operations under one `(device, seq)`. That is caught at union time, reported (`copy diverged`), and the first copy is kept.
- **G2. Track a durable seq.** A periodic `fullfsync` commit records `durable_seq`, and a copy renumbers its operations above it, as synced mode does above `uploaded_seq`. *Lasting:* a second boundary concept in local mode, for a case that needs a copy, a crash and a later union together. *Runtime:* a periodic full sync.

**Recommendation: G1.** It is the less complex of the two; the rare case is detected rather than silently wrong.

### H. Blob collection timing

- **H1. A grace period of 30 days after the last current reference** (recommended).
- **H2. Immediate on unreferencing.** It races with writers that name a hash they do not hold (`mg`, resolving to an old version).
- **H3. Only on request** (`ge sync collect-blobs`). Simplest, but storage grows until the user acts.

**Recommendation: H1, run by the engine with compaction's cadence; local eviction of non-current blobs immediately.** Reverting to an old version of a file after the grace period gives "not kept". That is the owner's requirement 4 as stated.

## Part 4: purging history (requirement 7)

**Scope** (owner's clarification, 2026-11-02): a purge must reach the remote and every device. Backups are updated by hand, since the owner knows where each one is.

### What a purge must remove

The example is a deleted private file. Its information sits in four places:

- the blob, which is already collectable once it is not current (requirement 4);
- set-data actions, through the hash and size and any inline content;
- edges that named it, for instance a plain label with a private name: under labels as nodes, the label text is the inline content of the label node's set-data, and the edge's add and remove actions name the label node;
- snapshots taken before the deletion.

### The mechanism: redaction, never deletion

A purge **replaces actions with redacted actions**. It never removes an operation, and never removes an action from an operation's array. So:

- every `(device, seq)` still exists, and seqs stay gap-free;
- version vectors, groups and changes are untouched;
- tags (which are action positions) keep their meaning;
- the operation's timestamp remains, so history shows "something here was purged at this time".

A **redacted action** is `{0: 0, 1: d}`, where `d` is the BLAKE3 hash of the original action's deterministic encoding. The digest has two jobs: it lets a holder of the original verify that the redaction is of that action, and it lets comparisons treat the two forms as the same operation. The original actions contain random node ids (71 bits each) and tags, so the digest reveals nothing guessable. Everything in the bucket is encrypted anyway.

**What may be redacted together.** A set of actions may be redacted together when replaying the log without them gives the same state at the version vector `P` of the purge and after it, for every possible future. Sufficient conditions, each checkable from the log:

- an add (edge or node) whose tag is tombstoned by a removal that `P` covers;
- a removal, when every tag it lists has its add redacted in the same purge, or is killed by another removal that is not redacted;
- a set-data whose version is replaced in the register, at `P`, by a version that is not redacted;
- an add-node's explicit time, or a whole add-node, at the accepted cost that the node's creation time moves to its next earliest instant, or to none. T1 asks that the original creation of every node stay in the history, and an explicit purge is the owner's exception to that.

A purge of something still live first writes ordinary removals (`rmnf`, deleting the data). It redacts once every non-retired device's status object covers them, the same condition the compaction proposal uses for trimming.

**How it spreads.** A purge is itself an operation: a new action kind, **purge** `{0: K, 1: [[device, seq, index, digest], …]}`, written by the device that runs it. Every device that applies it:

- replaces those actions in its own `log` rows (on `full` devices, and in kept rows) and in `deferred`;
- deletes their blobs locally;
- marks the remote work as due.

The remote work is done by compaction: the purge's writer, and any compactor that has applied the purge, rewrites the affected segments with the redacted forms and deletes the old ones by the outranking rule. Snapshots whose version vector does not cover the purge's removals are pruned. The purge action stays in the log for good. So any later replay, a device that was offline, or a restore from an older backup (which the owner updates by hand, but this still holds) re-applies it and ends up redacted.

A purge waits until every non-retired device reports support (a program version in its status object), since an older device would keep and could re-upload the unredacted bytes.

### What the version-1 format must say now, so that purging can come later

These are all **permanent**:

1. **Action kind 0 is the redacted action** `{0: 0, 1: bytes(32)}`. Every version-1 reader applies it as nothing, counts it as fully decoded (so no operation is kept "partially decoded" waiting for an upgrade because of it), and treats it as valid. An operation whose actions are all redacted is valid. Without this rule, an older reader would keep redacted operations forever as undecodable, and the unknown-kind path would keep it from compacting them.
2. **The same operation** (extending compaction's permanent rule): two encodings of one `(device, seq)` are the same operation when, after both are trimmed, their operation maps agree outside key 5 and their action arrays have equal length, and at each index the two actions are equal, or one is the redaction of the other (its digest is the BLAKE3 hash of the other's deterministic encoding). Every comparison in the spec uses this rule: the own-remote check, compaction's duplicate check, and a union's duplicate check.
3. **Never un-redact.** A device, compactor or restorer that holds two forms of the same operation keeps, uploads and merges the more redacted one: the one whose set of trimmed and redacted actions is a superset. When neither set contains the other, it forms their union, which is a valid form by rule 2. Compaction's "outranks" rule for equal ranges (equal key, strict superset) extends from trimmed sets to redacted sets. This must be frozen now. Otherwise an older compactor merging a block that holds both forms could pick the original, and re-publish what a purge removed.
4. **Operations are never assumed to keep their bytes.** Nothing names or authenticates an operation by a hash of its bytes, except segments and snapshots, which are rewritten. This is already true; the spec should state it as a rule for future formats.
5. **Removals and replaces lists may name tags and versions that never appear.** This is already true: tombstones take effect before or without the add, and batch 2 handles replaces lists of versions that arrive later. The spec should state it as permanent, since redaction makes it routine.
6. **Snapshots are derived and prunable.** Already decided (they are not permanent).

The purge action kind itself (K), its conditions and its UI are not needed now. An older reader treats it as an unknown kind (kept and re-applied after an upgrade), which is correct: the redactions it requests are performed when that device upgrades. Until then rule 3 keeps the device from undoing them elsewhere.

**Trimming becomes a special case.** Trimming (decided 2026-10-30) removes only the inline content of a superseded set-data, keeping its hash. It stays as specified. Redaction removes the whole action, hash included. Both sit under rule 3's single "more trimmed or redacted wins" order.

## Part 5: numbers

**The owner's graph.** These were measured read-only from `~/iCloud Drive/pictures` with the script at `scratchpad/oplog/measure.py`:

| | Count |
|---|---|
| Nodes | 30,598 |
| Distinct edges | 180,445 |
| Date-tree edges | 38,612 (from `import-dates` down: 8 years, 881 year, month and day nodes, 37,731 instants on 23,530 dated nodes) |
| Edges remaining without the tree | 141,833 |
| Distinct label texts on those edges | 74,942, 5.16 MB of text, 69 bytes on average; mostly one-use keys under `file-hashes` (23,746) and `import-urls` (21,888) |
| Data files | 25,464, 49.4 GB in total; 1,915 are 1 KiB or less (91 KB together) |

The brief's "about 74,000 date-tree edges" matches **edge records** in node files, which store each edge twice (77,224 records). The distinct edges number 38,612.

**The import, as a log** (version-1 encodings with labels as nodes, deterministic CBOR; a node id is 13 bytes):

| Actions | Count | Bytes each | Total |
|---|---|---|---|
| add-node, with a time | 23,530 | 29 | 0.68 MB |
| add-node, unknown time | 7,068 | 17 | 0.12 MB |
| extra instants (T8: one time per instant) | 14,201 | 29 | 0.41 MB |
| add-edge | 141,833 | 45 | 6.4 MB |
| plain labels (add-node, membership edge, inline set-data with 69-byte text) | 74,942 | about 190 | 14.3 MB |
| set-data, blob-backed | 25,464 | 58 | 1.5 MB |
| **Total** | | | **about 23 MB** (6 group parts of 4 MiB) |

Plain labels dominate: 62% of the import is one-use hash and URL labels.

**Growth:** about 15–20 MB of history a year, from compaction-opus's simulation (3 devices, 124,243 operations a year).

**Ten years of `full` log:** about 25 + 200 = **about 225 MB** uncompressed, against about 49 GB of blobs, about 0.5%.

**Replaying:** about 1 s per 2–4 MiB (measured in the groups drafts). The import alone replays in 6–12 s; ten years in 1–2 minutes. Fine for a rare local rebuild, and the reason snapshots still matter for new devices on slow links.

**What this decision removes from the code:**

- `GraphStore+Reseed.swift` (201 lines);
- the reseed and join paths of `Recovery.swift` and `SyncEngine.swift` (the join drift wait, the join-incomplete and join-conflict reports, the blob uploads of a join);
- the CLI's `Sync.enableSync` seeding and `writeSeedOperations`;
- the seed-run logic in both writers (kept only for the import, as groups).

The spec loses about 25 lines of procedure (Re-seeding, its five steps, the Seed operations paragraph, the switch paragraph), and gains about 15 (The log, Restoring, Re-pointing, the union rule).

## Part 6: the current code

What makes each change easy or hard:

- **Local mode writing operations is easy.** Both writers build every operation and skip only the `op` insert in local mode:
  - CLI: `finishOperation`, `cli/src/DAL/SQLite/Database.hs:681–701` (`when (started.mode == Synced)`);
  - GraphKit: `WriteTransaction.finishOperation`, `Nodal/GraphKit/Sources/GraphStore/GraphStore.swift` (`if mode == .synced`).
  
  Tags are already allocated from `next_seq` in both modes ("so the tables have one meaning in both modes", spec, Modes). Dropping the guard is the whole change, plus the 64 MiB / 4 MiB size check now applying to local writes.
- **`full` retention touches three deletion points in GraphKit, all small:**
  - `applyOne` discards applied operations (`GraphStore+Sync.swift`, "Received operations are applied and discarded");
  - `markUploaded` deletes uploaded own operations (`GraphStore+Sync.swift:381–390`);
  - `reapplyKeptOperation` deletes rows that now fully decode (`GraphStore.swift`, around line 331).
  
  Each becomes conditional on `meta.log`.
- **Taking a new identity in local mode already matches choice G1:** `takeNewIdentity` in `Database.hs:774–784` does nothing but change the id in local mode. It needs to set the old id's version vector entry to the last held seq. GraphKit's renumbering deletes `op` rows above `uploaded_seq` (`GraphStore.swift`, around line 461), which is correct in synced mode only.
- **Switching to synced shrinks to a mode change:** GraphKit's `enableSync` and `seedFromCurrentState` (`GraphStore.swift`, around lines 672–720) and the CLI's `Sync.enableSync`, which uses `Store.reAddEverything` (`Store.hs:403`). `reAddEverything` / `seedFromCurrentState` survive only for migrating legacy local graphs, or can go if those are discarded.
- **Rebuilding locally is new but small.** `finishRebuild` (`GraphStore+Sync.swift`) already re-applies the own rows of `op` through `applyOne`. A local replay is the same loop over every row, with the cross-device timestamp order.
- **The re-seed and join code is self-contained and deletes cleanly:** `GraphStore+Reseed.swift`, `Recovery.swift`'s `.reseed` / `.join` cases, and `SyncEngine.swift`'s join waits (around lines 46 and 1420–1475). The `remoteBehind` error (`SyncEngine.swift:95–123`) keeps its detection and changes its advice from re-seeding to `ge sync restore`.
- **The import is one operation today** (`cli/src/DAL/SQLite/Import.hs`). It becomes a group with the `imported` flag once groups are built.
- **No tombstone sweep exists yet** in either implementation (the only `DELETE FROM tombstone` is in table clearing), so the pruning condition can be written correctly from the start (Part 2, Compaction).
- **Nothing makes union or redaction harder.** No operation names its graph, and segments carry the graph id only in their envelope and plaintext header, which uploads rewrite anyway.

## Part 7: open questions for the owner

1. **Defaults for the log setting.** *Recommendation: `full` on every device by default; `recent` as an opt-out* (choice A). The full log is about 0.5% of the blobs.
2. **Where the log lives.** *Recommendation: the `log` table in the database (renamed from `op`), not files* (choice B).
3. **Backup forms.** *Recommendation: a copy of the remote, and `ge log export` writing immutable plaintext segment files outside the graph directory, both restorable with `ge sync restore --from`, plus `ge sync verify-backup`* (choice C).
4. **A new `full` device:** download every segment and replay, or load a snapshot and store the history below it without applying it. *Recommendation: snapshot plus stored history.* It is faster to first use, and the history arrives in the same downloads.
5. **Restoring: on request only.** *Recommendation: yes* (choice D). The engine still stops and reports a remote that lost its own operations.
6. **Blob collection:** a 30-day grace period after a blob stops being current, run by the engine; local eviction of non-current blobs at once. *Recommendation: yes* (choice H). The "data and blobs kept forever" entry is reversed for blobs.
7. **Times:** the per-operation `imported` flag (key 7) rather than a per-node rule. *Recommendation: the flag* (choice E). The new decision leaves importing as its only writer, and `mg` needs nothing special.
8. **Local log encryption:** plaintext. *Recommendation: plaintext* (choice F). The costs are keys in the CLI and in local graphs, with no protection gained beside plaintext tables.
9. **Legacy local SQLite graphs** that have tags but no operations: discard them (re-import from node files), or migrate them with one imported change. *Recommendation: discard or re-import*, as development buckets are, so that `reAddEverything` / `seedFromCurrentState` can go.
10. **Copies of a local graph** keep their shared history and renumber nothing, with a `copy diverged` report at union time. *Recommendation: yes* (choice G).
11. **Freeze the purge rules now:** redacted action kind 0, the extended "same operation" rule, never un-redact, and the purge kind deferred. *Recommendation: yes* (Part 4). This costs one reserved kind and one comparison rule; without it, purging needs a new format version that every reader must have before any purge.
12. **The graph id is never part of an operation (permanent).** *Recommendation: yes.* It is what makes unions, moves and restores to a new id work.
13. **`join --merge` from a `recent` device:** refuse, or switch it to `full` first (downloading its history). *Recommendation: switch first, with a prompt.*
14. **Re-pointing as a command** (`ge sync repoint`) after a move. *Recommendation: yes.* It replaces the whole join of a re-seeded remote.

## Part 8: what the answers did not anticipate

- **Unions make `join --merge` exact and trivial.** Ops carry no graph id, so the log of one graph can simply be added to another's. A join no longer approximates concurrency by re-issuing removals "by intent", reporting data differences or waiting for drift: it *is* concurrency. The decisions that existed only for joins go with it: 4.5 (join drift wait), the join-incomplete notice, groups' join amendments, and labels' "join matches plain labels by hash" (still useful as a reading rule, no longer a join step).
- **A lost key no longer loses history**, as long as a `full` device exists. The encryption design's last-resort re-seed becomes a move.
- **Rebuilding no longer needs the network** on a `full` device.
- **"A lost remote is restored from the log" holds only if some full copy exists.** If every device is `recent` and the remote and backups are lost, the history has a gap no one can fill, and with it the state of any new device. The design reports gaps and recommends `full` by default rather than keeping a re-seed. A re-founding procedure (a new graph from one device's state, others uploading their unuploaded operations) is possible, but it brings back the join's problems; it is left out unless the owner wants it.
- **Tombstone pruning as drafted would stop working** on `full` devices (Part 2, Compaction). The fix is a one-line condition change.
- **Copies of local graphs now share history,** which makes forking and later re-merging a graph a natural operation. It also brings one rare divergence case (choice G).
- **Uploads must stop requiring the blobs of superseded versions**, or a merged or restored log of old history would block on long-gone blobs. Requirement 4 implies this, but the spec's upload rule says otherwise today.
- **Purging needs a "never un-redact" rule in version 1.** Without it, an older compactor could re-publish purged content from a stale copy. The owner's "defer, provided the format can support it" therefore needs these rules now, not just room for them.
- **The brief's 74,000 date-tree edges** count both records of each edge. There are 38,612 distinct date-tree edges, leaving 141,833 edges.
- **Most of the import's log is one-use labels** (file hashes and URLs used as plain labels, 14 MB of 23 MB). If those keys were modelled differently (data on the node instead of a label), both the log and the tables would shrink by about half. That is outside this decision, but worth knowing before the freeze.

# Devices: status objects, names and retirement

Design for batch 5 of `docs/storage-sync-decisions.md`. Sections 2 to 8 are written as spec text (normative, one source line per paragraph) and name the section of `docs/storage-sync.md` each belongs to; sections 1 and 9 to 13 are the reasoning, the checks against the other drafts, the costs, the open questions and the problems found, and are not spec text.

**Status (Reconciled 2026-11-04).** This draft is from 2026-10-29. The owner's device answers of 2026-11-04 (D1 to D10 and the retire/pause decision, summarised in the decision log's batch 5) supersede these parts of it. They are not rewritten here:

- **Section 3, discovery:** D1 replaces the listing of `devices/v1/` at every discovery with a directory object, `devices/v1/directory`, that lists device ids and is written with conditional writes when a device joins or is retired, before the device's first status. Statuses are read by conditional GET. `devices/v1/` is listed only to rebuild a missing or junk directory (2026-11-27: widened, the statuses are the truth and the directory is their index; joins, rebuilds, restores and the format check list `devices/v1/` and add missing ids; see the decision log, D1). A device's segment folder is still listed only when its head moved.
- **Section 2, the salt of a status:** D7 keeps the content salt for now, and the owner revisits deterministic encryption as a whole ([encryption-v2.md](encryption-v2.md) question 2). The argument that an unchanged status keeps its ETag holds on R2 and S3 but not on Azure (encryption-v2 Part 3).
- **Section 2, who writes a status, and section 11, permanent:** D10 adds two more writers. A restore writes the statuses of device ids whose statuses were lost, and a union writes the other graph's device ids as retired. See compaction-v2 (Devices) and groups-v2 (Restores and unions) for the requirements found since: such heads stand at change ends, and a union skips ids the remote already knows.
- **Section 6, retiring the device itself, and question 5:** `ge sync remove` is gone. Leaving for good is `ge sync retire [--force]`; `--force` leaves without uploading and keeps the pending changes in this database for a later `rejoin` (D5). Stopping for a while is `ge sync pause` / `ge sync resume`, which keep the device's id and membership. Section 8's command list and the status lines gain `pause`, `resume` and "paused since <date>".
- **Section 6, segments above a retired head, and question 8:** nothing deletes them (owner, 2026-11-29). A restore or a union may raise a retired status's head, and the status stays retired. That is the one exception to "retired is terminal" (sections 2 and 11).
- **Sections 1, 4 and 9, re-seeding and joins:** re-seeding and the join of a re-seeded remote are gone (the operation-log decisions of 2026-11-02 to 2026-11-04). A lost remote is restored with `ge sync restore`, and merging graphs is a union of logs. Devices that keep the full log keep their operations in `op` after announcing them, so section 4's "deletes the uploaded operations from `op`" applies only to devices that do not.
- **Section 5, the macOS name:** it is the hostname, not the computer name (owner, 2026-11-10).
- **Section 5 and question 9:** D9 labels the own device with its name followed by `(this device)`. Question 6 is answered by D6 (user-set names on iOS, the entitlement if granted).
- **Section 12:** questions 1 to 9 are answered by D1 to D9.

One fact in section 4 was wrong whatever the decisions, and is corrected in place: the start-up check could raise the head inside a change (groups-v2 Part 8 item 2).

**Reconciled 2026-11-16** with the refined [compaction-v2.md](compaction-v2.md) and [oplog-v2.md](oplog-v2.md), marked where made: section 3 step 3 gains the re-read of a status when a block ends above the known head; section 6's rejoin paragraph on the join of a re-seeded remote is stale; the cleanup above a retired head (section 6, section 11 and question 8) is now compaction-v2 question 1; and "retired is terminal" (sections 2 and 11) would need an exception if that question is answered (b).

## 0. Summary

Each device keeps one small encrypted object in the bucket, `devices/v1/<device hex>`, overwritten in place: its name, the seq through which its operations are **announced** (its head), its version vector, what program it runs, and whether it is retired. The device is the only writer, with one exception: the device that retires it writes it once more, marking it retired, and nothing is ever written to it again.

The status object is also how readers find changes. A reader applies a device's operations only through the head its status announces, and lists a device's segment prefix only when the head has moved. Discovery becomes one listing of `devices/v1/` (whose ETags say which statuses changed) instead of one listing per device prefix, so its cost no longer grows with the number of device ids, and a retired device costs nothing, since its head never moves again. This is the "discovery without listing" idea the decision log raised, folded into the object batch 5 already decided on.

Status writes are conditional (`If-Match` on the ETag last seen, `If-None-Match: *` for the first), which object storage evaluates atomically. That is what makes retirement race-free: the retirer's write and the retiree's next announcement are two conditional writes to one object, and exactly one succeeds. Operations the retiree uploaded but never managed to announce are invisible to every reader, so no reader can have applied an operation that another ignores; the retiree, when it comes back, re-issues those operations under a new device id exactly as a copy does when it takes a new identity. Taking a new identity is the whole rejoin: the remote is the same, so the full join of a re-seeded remote is not needed.

A retired device that comes back stops syncing and tells the user, and rejoins as a new device when the user asks; nothing it wrote is lost. Device names reach every version label through a local table the engine fills from the statuses, which is also what the sync page's device list reads. The alternative that keeps discovery as it is (a separate retirement record, an upload-side check and a closing delay) is given in open question 1.

## 1. Requirements and facts this design rests on

Decided (decision log, batch 5 and 2.5): one status object per device holding its version vector and last-active time, written by that device and overwritten in place; retirement by hand from the sync page; a retired device that comes back rejoins as a new device without losing its unuploaded edits; re-seeding stays a deliberate command; no automatic retirement; signing deferred; a newer-format own segment means a copy; versions are labelled with the device's name, which lives in the device's record in the bucket, not in operations; everything in object storage is encrypted; one bucket token per device.

Facts from the spec and the code that constrain it:

- A device id identifies one sequence of operations; `uploaded_seq` is the boundary every recovery uses between "other devices may have this" and "only this database has this" (taking a new identity, joining, rebuilding; both groups drafts make the same point and define "the end of the last change uploaded whole" for it).
- Discovery lists `ops/v1/` and then every device prefix, one class A request each, at every discovery; device ids only accumulate (reinstalls, copies, new identities). Both compaction drafts measured this as the dominant request cost and asked retirement for a way to stop listing dead prefixes.
- Objects under `ops/` and `blobs/` are immutable and content-named; the spec reserves overwriting for "objects the protocol keeps for its own bookkeeping, such as a device's status".
- R2 and S3 evaluate `If-Match` and `If-None-Match` on `PutObject` atomically against the committed state (R2's S3 compatibility page; S3 since November 2024 for `If-Match`). The `file:` endpoint can do the same under a lock. The engine already keeps a per-object `ETag` from listings in `ObjectInfo`.
- The CLI never talks to object storage and holds no credentials; everything it knows about other devices must come from the database, which is the only channel between processes.
- The merged encryption design: every object is an envelope with a cleartext header naming its kind, key id and salt; content-salted objects are deterministic; a reader that lacks an object's key treats it as "needs a key", never as junk.

## 2. The status object (new subsection under Object storage)

```
devices/v1/<device hex>          one per device id; the device's status
```

A **status** is an envelope of kind 5 (see Encryption) whose plaintext is a deterministically encoded CBOR array using only the types operations use:

| Index | Field | Type |
|---|---|---|
| 0 | status format version, `1` | uint |
| 1 | graph id | bytes(16) |
| 2 | device | bytes(16) |
| 3 | head: the seq through which this device's operations are announced | uint |
| 4 | version vector: `[device (bytes16), seq (uint)]`, ascending by device bytes, no duplicates, seq ≥ 1 | array |
| 5 | name | text |
| 6 | program: the program and system that wrote it, for display (for example `graph-syncd 0.4, macOS 27.1`) | text |
| 7 | retired: `null`, or `[wall ms (uint), by (bytes16)]`: when it was retired and by which device | array or null |

Elements 0 to 7 are **permanent**. A reader ignores elements after index 7, so later versions may append information a reader can ignore; a change to the meaning of an existing element is a new status format version under a new directory (`devices/v2/`), which readers of version 1 never list. A status whose element 0 is not 1 is treated as a status that needs an upgrade: the device's operations are not applied and the engine reports that an upgrade is needed, as for a segment of an unknown format version.

A reader checks a status before using it: the envelope opens as kind 5, element 1 is the remote's graph id, element 2 is the device its key names, every integer is below 2^63, the version vector is sorted and unique, and the texts contain no U+0000. A status that fails is **junk**: the engine adds an `invalid device status` notice, and the device is treated as having no status (below). A status that needs a key is neither junk nor usable: the device's head is unknown until the key arrives, exactly as its segments would be unreadable.

**What the head means.** A device's operations through `head` exist in its prefix and may be applied; a reader never applies an operation of that device above the head its status announces, whatever segments its prefix lists. Heads never decrease. The version vector is the device's `version_vector` table at the time of the write; its own entry may exceed its head by the operations it has written and not yet announced.

**Who writes it.** The device whose id it names, and no other, except that the device that retires it writes it once more with element 7 set (see Retiring a device), after which nothing writes it again. (Reconciled 2026-11-16: D10 adds restores and unions as writers, see the header; and if compaction-v2 question 1 is answered (b), a restore may also raise the head of a retired status, an exception to "nothing writes it again".) The status is written and overwritten in place; it is the one object of the protocol that is.

**Last-active time** is not a field: it is the object's `LastModified`, which listings return. Readers show it as "last synced".

### Encryption (amendment to the kind table)

Kind 5, device status, uses the **content salt** like segments and snapshots, not a random one. The content is monotonic (the head and the version vector never decrease, `retired` is set once), so deterministic encryption reveals only that a write changed nothing, which is harmless and even useful (the ETag then does not change either). A writer that lacks the graph's current key does not write its status (it is not uploading either); the device that retires another writes the status with the current key.

## 3. Discovery by statuses (replaces the first two paragraphs of Discovery)

There is no manifest on the hot path and no listing cursor. A discovery:

1. lists `devices/v1/` (paginated; one request per 1,000 devices). Each key is a device; the listing gives each status's ETag and `LastModified`;
2. for every status whose ETag differs from the one recorded in the local `device` table (every status, the first time), fetches and opens it and records its fields, ETag and `LastModified` in `device` (see Local database);
3. for every device other than its own whose recorded head is above its version vector entry, lists `ops/v1/<device>/` with `start-after` set to `ops/v1/<device>/<v>.` as before, and fetches and applies the segments whose seq end is at most the head, in key order. A segment whose seq end is above the head is not fetched; the device will announce it or never did. A segment that disappears between listing and fetching means listing the device again, as before. (Reconciled 2026-11-16: with compaction, a compactor that read a newer head may have merged the segment ending at the reader's head into a block that ends above it; the reader then reads that device's status again and goes on, compaction-v2, Discovery after compaction);
4. for its own status, if the listing's ETag differs from the ETag of its own last write or read: fetches it; if it is retired, the device is retired (see A retired device); otherwise another database wrote under this device id, and the engine runs the own-remote check, which takes a new identity for a copy and otherwise rewrites the status.

Outside a rebuild or join, discovery never applies segments of the device's own id. A device prefix under `ops/v1/` that has no status is not listed: its operations are not announced. Operations at or below the version vector are skipped, segments may overlap, and a segment whose operations are all in `deferred` is not fetched again, as before.

Devices write their status before their first segment (see Writing the status), so a new device appears in the `devices/v1/` listing before any of its operations can. A device's head only moves when it writes its status, so a device that has not written is never listed under `ops/v1/`; the cost of a discovery is one listing plus one listing per device that announced something since the last discovery, plus the status and segment fetches (class B).

The occasional format check lists `ops/`, `devices/`, `snapshots/` (if adopted) and `keys/v1/` with delimiter `/`; a directory newer than the engine knows means other devices run a newer version.

The discovery occasions and intervals are unchanged.

## 4. Writing the status (new subsection under Upload)

**Announcing.** Operations become visible to other devices when the head passes them, so the upload of a cut ends by writing the status: for each segment of the cut, the engine uploads the referenced blobs missing remotely, then the segment; after the last segment it writes the status with `head` set to the cut's last seq; then, in one transaction, it records `uploaded_seq` and `uploaded_key` and deletes the uploaded operations from `op`. `uploaded_seq` therefore means **announced**: operations above it are in `op`, whether or not their segments have reached the bucket, and every rule that uses `uploaded_seq` as the boundary between what other devices may have and what only this database has (taking a new identity, joining, rebuilding) is unchanged in wording and now exact. With atomic groups, a cut ends at a change boundary (both groups drafts cut there), so a head never falls inside a change and no reader ever holds part of one; the groups drafts' "end of the last change uploaded whole" and their rule that keeps a group's parts in `op` until its end is uploaded both collapse into "through `uploaded_seq`", since nothing is deleted from `op` before it is announced.

The engine may also write the status after a segment inside a long cut when the segment's last seq is a change boundary, so that a large backlog becomes visible in parts; that is policy.

**When else it is written.** Before the first segment the device ever uploads (a new device, a device that switched to synced, a device that took a new identity: the status is created with `If-None-Match: *`); when the engine starts, if the status it reads differs from what it would write; when the device's name changes; otherwise at most once an hour while the engine runs, if its version vector changed, so that "last synced" and "behind by" stay fresh at a bounded cost; and when the device retires itself. The engine does not write while it lacks the graph's current key, while `maintenance` is set, or while it is retired.

**Conditional writes.** Every status write carries `If-Match` with the ETag of the status as this engine last read or wrote it (`If-None-Match: *` when it has none), and the engine records the ETag of each successful write. A write that fails the precondition (412) means another writer wrote the object since, and the engine fetches the status and decides:

- it is retired: the device is retired (see A retired device);
- it is junk, or it opens to a status that is not retired and whose head is at or below `uploaded_seq`: another database at or behind this one, or an adversary, wrote it; the engine writes again with the ETag just read (a database behind this one finds this write at its next attempt and takes a new identity, see Copies of a database);
- its head is above `uploaded_seq`: this engine's own write whose response was lost (then the own-remote check finds its segments holding exactly the local operations and advances `uploaded_seq`), or a copy's (the check finds other bytes and takes a new identity); the engine runs the own-remote check and then writes again;
- it needs a key this engine does not hold: a newer key was given out; the engine stops uploading with the `key needed` notice, as the encryption design says, and does not write.

**At start**, before its first discovery and first upload, the engine fetches its own status together with the own-remote check: segments above `uploaded_seq` holding exactly the local operations are confirmed as before, and the head is then brought up, by a status write before `uploaded_seq` is recorded, to the end of the last change that the confirmed operations hold whole (Reconciled 2026-11-04: this said "to the confirmed seq", which after a crash in the middle of a cut can fall inside a group, and a head never splits a change; see groups-v2, Upload and announcing); a status whose head is above `uploaded_seq` is handled as a 412 is. A crash between a segment and its announcement, or between the announcement and recording it, thus costs nothing but a repeated request. On iOS the `beginBackgroundTask` and `BGAppRefreshTask` uploads end with the status write like any upload; a segment uploaded without it is invisible until the next one.

## 5. Device names (replaces decision 2.5's "proposed mechanism")

A device's name is element 5 of its status. It is not stored in operations, so a renamed device shows its new name on every version it ever wrote. The program that runs the engine supplies it:

- macOS (`graph-syncd`): the computer name (`SCDynamicStoreCopyComputerName`, what `scutil --get ComputerName` prints; for example "Devin's MacBook Pro"), read when the engine starts and at each discovery, so a rename is announced within a discovery interval. All programs on a Mac share the database and its device id, so they share the name.
- iOS and iPadOS: the user-assigned device name when the app has the entitlement `com.apple.developer.device-information.user-assigned-device-name`; without it, a name the user sets on the sync page, kept in the app's defaults (one per device, not per graph), defaulting to the model name (`UIDevice.current.model`: "iPhone" or "iPad").

Names are shown trimmed; an empty name shows as the device's short id. The **short id** of a device is the first six hex digits of its device id. A device is labelled `<name>` when no other device in the local `device` table (retired ones included) has the same name, and `<name> (<short id>)` otherwise; the device the program runs on may be labelled "this device". A data version (batch 2) is labelled with its device's label and its timestamp; a device with no `device` row (no status read yet) is labelled by its short id alone.

`ge` reads names from the `device` table. It never computes them itself, except that it may call the own device "this device" when it has no row.

## 6. Retiring a device (new subsection after Copies of a database)

Retirement says that a device id will never announce anything more, so that the device list can show it as gone and so that a device that still holds that id stops writing under it. It is a user action on the sync page or `ge sync retire`, never automatic, and it is final: there is no un-retire, because a retired device that is still alive rejoins under a new id as soon as the user asks, and that costs only the new id.

### Retiring another device

The user picks a device on the sync page of any device, or runs `ge sync retire <dir> <device>` on a Mac. The client records the request in the local `device` table (`retire_requested_ms`) and posts the change notification; the engine performs it, as it performs every request a client makes:

1. It fetches the target's status with its ETag. No status: the device never announced anything and is not in any device list; the request fails with `device-has-no-status`. Already retired: the request is complete.
2. It writes the status back unchanged except for element 7, set to `[now, own device]`, with `If-Match` on that ETag. A 412 means the target announced something meanwhile: the engine repeats from step 1. The head the retired status carries is therefore the last head the target ever announced.
3. It records the result in the `device` row (retired, or the error) and posts the notification; the requester, which waits as a client waits for a blob, reports it.

Every other device learns of the retirement at its next discovery (the status's ETag changed), records it in `device`, and shows the device as retired. Nothing else changes for it: its version vector entry for the retired device stays, the retired device's segments stay in the bucket as history, and its prefix is never listed again because its head never moves.

### Retiring the device itself

`ge sync retire <dir>` with no device, or "Retire this device" on its own sync page, is how a device is decommissioned cleanly. The engine first uploads and announces everything pending (it needs the network; the command waits with progress as the recovery commands do, and says how many changes are not yet uploaded if it cannot), then writes its own status with element 7 set to `[now, own device]`, and is then retired as below. A device that cannot upload is not retired; the user may instead `ge sync remove` the graph, which keeps its changes locally, or delete it.

### The race, and why it cannot split the devices

Suppose device A retires device R while R is uploading. R has put a segment with seqs N+1 to M and is about to announce `head = M`; A has read R's status (`head = N`, ETag e) and is about to write it retired. Both writes carry `If-Match: e`, and object storage lets exactly one succeed:

- R's write succeeds: A's fails with 412, A reads again (`head = M`), writes retired with `head = M`. R's next status write fails with 412 and R learns it is retired. Every reader applies R through M.
- A's write succeeds: R's fails with 412, R reads the status and learns it is retired, and its segment N+1 to M is in the bucket **unannounced**. No reader applies it, because readers apply nothing above the announced head, which is and stays N. R's operations N+1 to M are still in `op` (nothing is deleted from `op` before it is announced), and R re-issues them under its new id when it rejoins.

In neither case does one reader apply an operation that another never will: what a reader applies is a function of announced heads, which only go up and are frozen by the retirement. Readers therefore need no grace period and no closing rule, and nothing depends on clocks or on how long an upload takes.

### A retired device

A device learns that its id is retired from its own status: at start, when a status write fails its precondition, or when a discovery lists its status with an ETag it did not write. From then on its engine neither uploads nor downloads for that graph, records `device-retired` in `sync_state.last_error` and the notice `retired: this device was retired from the graph on <date> from <device label>; its <n> changes since then are kept here and are not synced until it rejoins`, and keeps running only to watch for a rejoin request. Clients keep reading and writing the database; `ge` warns as it does when no engine runs, naming the retirement and `ge sync rejoin <dir>`. The operations above `uploaded_seq` are exactly those no other device will ever see under the old id.

**Rejoining** is a user action on the retired device (`ge sync rejoin <dir>`, or "Rejoin as a new device" on its sync page). The client records the request (`sync_state.rejoin_requested`) and the engine takes a new identity exactly as for a copy (Copies of a database, Taking a new identity): the operations above `uploaded_seq` are re-numbered under a fresh device id, the old id's version vector entry is set to `uploaded_seq` (which is the retired head), and the engine, now writing as the new id, creates its status and uploads them. The old id's status stays retired for good; the new device appears in every device list with the same name, told apart by its short id until the name is changed or the old entry is ignored. Nothing is lost and nothing is applied twice, since the re-issued operations were never announced. The user who retired the device by mistake rejoins at once; the user who retired it to stop it leaves it alone or removes the graph.

(Reconciled 2026-11-16: this paragraph is stale. Re-seeding and the join of a re-seeded remote are gone; a lost remote is restored with `ge sync restore` and merging is a union of logs, [oplog-v2.md](oplog-v2.md) sections 1.10 and 1.11. Rejoining is taking a new identity, as above.) Rejoining through the full join of a re-seeded remote (re-adding every fact the remote lacks) is not needed and would be wrong: the remote is the same graph with its history intact, the device has applied everything through every announced head, and the only facts the remote lacks are its unannounced operations, which taking a new identity re-issues verbatim. The join exists for a remote whose history was lost.

Why the rejoin asks rather than happening by itself: retirement is a deliberate act whose usual reasons are that the device was lost (then its bucket token is revoked too, and it cannot read its status at all), or that it is being decommissioned (then a device that silently came back as a new one would undo the decommissioning). A mistaken retirement is the one case where an automatic rejoin would help, and one tap repairs it. See open question 2.

### What readers do with a retired device's prefix

Nothing new. Its segments through the retired head are history: a rebuild, a new device and a compactor read them as any segments. Segments above the head, if any (an upload the retirement cut off), are never fetched or merged by anyone; a later cleanup may delete them, since no reader will ever apply them (policy, with compaction). (Reconciled 2026-11-16: D8 decided on such a cleanup, and whether it stays is now [compaction-v2.md](compaction-v2.md) question 1, since restores can write heads too low.) Operations of the retired device in `deferred` follow their own rules (they apply when real time reaches them or after an upgrade; those behind a hole that no listed segment fills stay, as today); with announcement at change boundaries there are no trailing parts of an incomplete group to drop. Version vector entries and snapshot entries for retired devices stay; they cost 24 bytes each and are what lets a rebuild from history skip what it has.

## 7. Local database (amendments to Schema)

```sql
CREATE TABLE device (                -- what the bucket says about each device
  device BLOB PRIMARY KEY,
  name TEXT, program TEXT,           -- from its status (NULL until one was read)
  head INTEGER NOT NULL,             -- its announced seq
  vector BLOB,                       -- its version vector, as encoded in its status
  seen_ms INTEGER,                   -- LastModified of its status
  etag TEXT,                         -- of the status these columns came from
  retired_ms INTEGER, retired_by BLOB,  -- NULL while not retired
  retire_requested_ms INTEGER,       -- a client asked to retire it (engine clears)
  retire_error TEXT                  -- why the last request failed, readable with the code
) STRICT, WITHOUT ROWID;
```

The engine owns every column but the request columns, and fills the table at each discovery, its own row included (so that clients show the own device's name and head). Clients write `retire_requested_ms` (and read everything). `sync_state` gains `rejoin_requested` (INTEGER 1; a client write) and `status_etag` (TEXT: the ETag of the own status as last written or read, so that a restarted engine need not fetch it to write). `user_version` stays 1 while nothing is frozen; otherwise this is a schema migration.

`ge` labels data versions and names devices from this table (section 5), and `ge sync status <dir>` lists it. A device that has applied no status yet (the table is empty on a fresh database until the first discovery) shows ids.

## 8. The sync page and `ge sync` (amendments to Sync configuration and the setup draft)

**The device list.** The sync page of a synced graph, on iOS and on the Mac, and `ge sync status <dir>`, list every row of `device`: label, "synced <relative LastModified>", and either "up to date", "<n> changes behind" (the sum over the local version vector of the entries the device's vector lacks), or "<n> changes not yet uploaded" when its own entry exceeds its head; retired devices after the live ones, as "retired <date> from <label>", collapsed on the app's page. The own device is first and says "this device". Example of `ge sync status ~/Graphs/main`:

```
devices:
  Devin's MacBook Pro (this device)   synced 1 min ago    up to date
  iPhone (3b9e2c)                     synced 2 h ago      14 changes behind, 2 not yet uploaded
  iPhone (a07f11)                     retired 2026-09-30 from Devin's MacBook Pro
```

**Commands** (through `graph-syncd`, as every `ge sync` command; each waits for the engine's outcome as the recovery commands do, and says `sync-service-not-running` when no engine runs):

- `ge sync retire <dir> <device>`: `<device>` is a short id, a longer prefix of the hex id, or a name; a name or prefix that matches several devices is refused with the candidates. The device's own id is refused with a pointer to the form below. It asks for confirmation on a terminal, naming the consequence: the device stops syncing when it next connects and can rejoin as a new device; its changes since are kept on it.
- `ge sync retire <dir>`: retires this device after uploading everything pending (section 6).
- `ge sync rejoin <dir>`: on a retired device, takes a new identity and resumes syncing.
- `ge sync status [<dir>]`: gains the device list and, on a retired device, the retirement line.

The app's sync page has the same three actions (Retire… on another device's row, Retire this device, Rejoin) with the same confirmations, and on iOS a field for the device's name.

These are new `ge sync` words rather than options on existing ones because each is a distinct action with its own confirmation and waiting; `retire` with and without a device is one word because both mean "this device id will not announce again", and the difference is only who flushes first.

## 9. Checks against the other drafts and sections

**Compaction (both drafts).** A block is complete when the device's segments cover every seq in it *and its last seq is at most the device's announced head*, instead of "at most the highest seq in the listing"; this is the only change to the merge rules, and it keeps a compactor from merging an unannounced upload into a block a reader would then see as straddling the head. A compactor finds devices by listing `devices/v1/` (or `ops/v1/`; a prefix without a status is left alone). Merged segments of a retired device are ordinary and may be made; a pass finds nothing to do for it afterwards. Snapshots need nothing: the builder applies through heads like any reader, so a snapshot's version vector is at or below every head. The fable draft's retirement marker (section 5) and idle-prefix cadence (Q9), and the opus draft's dormant-device cadence (Q8) and listing-cost arithmetic (requirement 4) are superseded: discovery costs one listing however many ids exist. Fable's `LastModified` in `ObjectInfo` is needed here too (for "last synced"), and the opus draft's "a retired device's final seq, once recorded, lets a reader stop listing its prefix" is exactly what the retired head is. The "heads/v1/<device>" idea in the decision log's compaction questions is this object; its open points are answered: a head lags only between a segment and its announcement and the device fixes it at its next start; a compactor deleting keys does not matter since heads name no keys and a reader lists the prefix; new devices are found in the `devices/v1/` listing.

**Encryption (merged design).** The status is kind 5 with a content salt rather than the random salt the opus draft gave it (section 2 says why); it holds the name, which was the reason device records must be encrypted. A rolled-back status (an adversary with the token restoring an old object) is authentic: a live device sees its next write fail and rewrites; a retired device's status rolled back to before its retirement makes it look live and lowers its head, which costs readers nothing (they never lower their version vectors) and costs the list a wrong line until someone retires it again. The retirer writes with the current key; a retiree that lacks that key stops uploading for the key before it can learn it is retired, and learns it when the key arrives. The lost-device procedure in both encryption drafts (revoke the token, rotate, "retire its device id once that exists") now has its third step. Signing stays deferred: anyone with the key and a token can write any status, as any segment.

**Copies of a database.** The own-remote check gains the status read (section 4) and the 412 path is a second detector of copies, often earlier than the first upload: a copy's first status write fails or is overwritten. Taking a new identity is unchanged except that the new id creates its status before its first upload and leaves the old id's status alone (the other copy may be its rightful writer); with batch 2, the re-numbering must also rewrite the references a set-data's "replaces" list makes to versions the re-numbered operations wrote, which the spec's text (written before batch 2) does not mention. The old id's version vector entry drops to `uploaded_seq`, which is now exactly what was announced, so the engine downloads precisely what the other copy announced under the old id. The pre-existing residual stays: two copies that share unuploaded operations, both passing the marker, can both confirm the same segment as their own; the marker is the defence and this design neither widens nor closes that window.

**Joins and rebuilds.** A rebuild and a joining device download through heads, so they see exactly what every other device sees. The re-seeding device's seed operations are visible only once announced, and `ge sync reseed` already waits until `uploaded_seq` reaches the last seed seq, which now includes the announcement, before showing the id. A device joining a re-seeded remote takes a new id (step 1) and creates its status before its first upload (steps 3 to 5); the old prefix's statuses are gone with it. A retired device cannot join a re-seeded remote without rejoining first (it is not syncing); the user does one, then the other. The setup draft's recovery procedure is unchanged; retire and rejoin are engine work on a request row, not recovery steps, since the engine stays the writer throughout.

**Atomic groups (both drafts).** Announcing at change boundaries means no reader ever downloads part of a change: open question 6 of the groups discussion (stranded partial groups) disappears, the "end of the last change uploaded whole" becomes `uploaded_seq`, and the retention rule for `op` becomes the one rule "nothing leaves `op` before it is announced". The draft that records `uploaded_seq` per segment inside a group needs to record it per announcement instead.

**Labels as nodes.** Nothing; label texts travel in operations and blobs. The device list and version labels use names from `device`.

**Processes on one device.** Retire and rejoin requests are rows the engine reconciles, like wants; the requester waits on the database. The Mac app, which has no credentials, needs nothing new to retire a device.

## 10. Costs

**Requests per device per month**, with D discoveries (the Mac service at 30 seconds while active, backing off to 5 minutes: roughly 20,000 to 86,000; the iOS app far fewer), U announcements (one per cut: about 200 a day on the Mac of the compaction drafts' workload, 6,000 a month), N other devices:

| | Today | With statuses |
|---|---|---|
| Class A (listings and PUTs) | D × (1 + number of device ids ever) | D + (listings of prefixes that announced since, at most the other devices' U) + own status writes (U + at most 720 hourly + starts) |
| Class B (GETs) | segments | segments + one status GET per status change seen (at most N × their writes) |

At three live devices and D = 86,000 the class A count falls from about 350,000 to about 100,000 a month per device, and no longer grows with reinstalls or retired ids; at thirty ids it falls by a factor of ten or more. Status GETs are a few thousand a month per device against 10 million free. Each status is about 1 KB (a 30-entry version vector is 750 bytes of it); the listing of `devices/v1/` is one page up to 1,000 ids.

**Latency.** A change becomes visible one request later than today (the status write after the segment), tens of milliseconds. Discovery saves N − 1 round trips when nothing changed.

**Implementation.** GraphKit: the status codec and checks, the `device` table, the announce step in `upload`, the conditional-write handling (`ObjectStore.put` gains `ifMatch`/`ifNoneMatch` and returns the ETag; the in-memory and `file:` stores implement them under their lock), the new discovery loop (shorter than the present one), the retired state and the two requests, the own-remote check reading the status. The CLI: reading `device` for labels, the warning on a retired device, no object-storage code. Tests: the race in section 6 as an interleaving test on the in-memory store; a copy detected by its status write; a retirement seen by three engines; a rejoin re-issuing exactly the unannounced operations; a crash between segment and announcement; the `file:` store's conditional writes.

## 11. What is permanent and what is policy

**Permanent** (stored objects or rules every reader relies on): the key `devices/v1/<device hex>`; envelope kind 5 with the content salt; status format 1, elements 0 to 7 and their meanings; that readers apply a device's operations only through its announced head; that heads never decrease; that a status is written only by its device and once by the device that retires it, with conditional writes, and that `retired` is terminal (Reconciled 2026-11-16: under compaction-v2 question 1 (b) a restore may raise a retired status's head, so this would need that exception); that a device announces only at change boundaries (so that readers may assume a head never splits a change); that a device's status exists before its first segment.

**Policy** (local, changeable without migration): when the status is rewritten between announcements (hourly, at start, on rename); the name sources and the short id; the `device` table and the request rows; what the sync page shows; how `ge` labels versions; whether unannounced segments above a retired head are ever deleted (Reconciled 2026-11-16: decided by D8, revisited by compaction-v2 question 1); the confirmations and messages; whether a rejoin asks (section 6, open question 2).

## 12. Open questions for the owner

1. **Statuses on the hot path (this design) or discovery as it is.** The alternative keeps today's per-prefix listings and makes the status informational: retirement is a separate immutable record `devices/v1/<device>.retired` written by the retirer, naming the highest seq it listed; the retiree fetches its own retirement record before every segment PUT and never uploads after seeing one; every PUT has a bounded duration D (a request timeout the engine enforces, say 10 minutes); readers apply everything in a prefix and stop listing it once the record is older than a closing delay T (a day, by the storage's `LastModified` against its `Date` header) and everything listed is applied or deferred. It is sound because a PUT begun before the record lands within D of it, and D < T. It costs: two bookkeeping objects instead of one; correctness that rests on D and T rather than on an atomic write; today's listing cost until each dead id is retired by hand (reinstalls and new identities leave ids nobody retires); and the groups' stranded-parts problem stays. The design here costs: discovery is rewritten; the status object is load-bearing (a device whose status is missing or junk has no visible history until it writes again, and a retired device never does, so vandalism of a retired status hides its history from new devices until a re-seed or a rebuild from a snapshot; an adversary with the token can delete the segments themselves, so this adds no new power); and `PutObject` must honour `If-Match`, which R2, S3, MinIO and the `file:` store do. Recommendation: statuses on the hot path. It removes the race, the listing growth and the stranded parts by one mechanism, and the finished system has fewer rules.
2. **Rejoin on the user's request (this design) or automatically.** Automatic: a mistaken retirement repairs itself, but a decommissioned device that is switched on comes back as a new device and must be retired again, and a device retired because it was lost rejoins the moment it gets a token. On request: one tap or `ge sync rejoin` after a mistaken retirement. Recommendation: on request.
3. **Program text in the status (element 6).** It costs nothing and lets the device list show what each device runs, which the compaction drafts wanted for deciding when old snapshot formats may go. Alternative: drop it, or make it a structured field (format versions the device reads). Recommendation: keep it as display text; structured upgrade tracking can be appended later as a new element.
4. **The version vector's own entry shows unuploaded counts to other devices** ("2 not yet uploaded" in section 8). It is free information from a field already decided; the alternative is to clamp the own entry to the head. Recommendation: show it.
5. **Self-retirement must upload everything first (this design) or may discard** (`--force`, losing the pending changes). Recommendation: must upload; `ge sync remove` is the way to stop syncing while keeping changes.
6. **iOS names: user-set now, or request the entitlement first.** The entitlement makes the phone's name appear by itself; it needs Apple's approval. Recommendation: user-set name with the model as default now; use the entitlement if granted, keeping the field as an override.
7. **Content salt or random salt for the status.** Content salt: one rule for every kind but blobs, unchanged bytes and ETag when nothing changed. Random salt: hides that a write changed nothing, at the cost of an exception and of a changed ETag (and a GET by every reader) at every write. Recommendation: content salt.
8. **Deleting unannounced segments above a retired head**, later, with compaction's delete rights: never (they cost a few objects), or in a compaction pass. Recommendation: later, in compaction, as a cleanup rule. (Reconciled 2026-11-16: answered by D8, now revisited by compaction-v2 question 1.)
9. **Where `ge` labels the own device.** "this device" (recommended) or its name like any other, which needs the `device` table to have been filled.

## 13. Problems found in the existing specification and drafts

- **Discovery's "Every device id that ever wrote stays in the listing (each reinstall adds one); compaction will be able to fold old devices' segments into snapshots"** is wrong on both counts under both compaction drafts (segments stay forever; folding reduces nothing) and should be replaced by section 3.
- **"At R2 prices a 30-second listing per device costs well inside the free allowance"** assumed one request per discovery; both compaction drafts showed it is one per device id, and section 3 makes it one again.
- **`uploaded_seq` is recorded per segment**, and the copies, join and rebuild sections use it as "what other devices may have". With atomic groups that boundary had to be redefined (both groups drafts); with announcement it is `uploaded_seq` again, provided it is recorded only after the announcement, which section 4 requires. The groups drafts' per-segment recording inside a group must change accordingly.
- **Decision 5.1's "written only by that device"** needs the one exception of the retirer's terminal write, or retirement needs a second object and the closing delay of open question 1.
- **Decision 2.5 says "its device record in the bucket"** without saying the record is encrypted; the encryption drafts caught this, and section 2 makes it an envelope.
- **The encryption opus draft gives kind 5 a random salt** because it is mutable; the content is monotonic, so the content salt serves (open question 7).
- **Taking a new identity rewrites "every reference to a tag"**; after batch 2 a set-data's "replaces" list references data versions, which must be rewritten the same way. Not caused by this design, but every rejoin goes through that code.
- **The own-remote check cannot tell a crash from a copy that shares unuploaded operations** (a restore of a backup taken while operations were pending, which the original later uploaded, on a machine where the marker does not change): both find "a segment holding exactly the local operations" and advance. The marker is the defence; the status write detects such a copy at its first announcement rather than never, but only after it has uploaded. Worth a sentence in the spec.
- **`ObjectStore.put` returns nothing and takes no preconditions**, and `ObjectInfo` lacks `LastModified` (the fable compaction draft noted the latter); both are needed.
- **The setup draft's `join` refuses on an empty `ops/v1/`**; with statuses it should check `devices/v1/` (and, per the encryption drafts, the key record first).
- **iOS background uploads** (`beginBackgroundTask`, `BGAppRefreshTask`) must include the status write, or what they upload stays invisible until the app next runs; the spec's sentence on them should say so.

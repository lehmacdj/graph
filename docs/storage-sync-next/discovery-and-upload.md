# Discovery and upload

Remote changes have no push channel, so engines look for them. Discovery reads the directory and the statuses, and lists a device's segments only when its head shows something new. Uploading a change takes two steps: the engine uploads its segments, then it writes its status to announce them. `uploaded_seq` means **announced**: it stands at the last seq that a status write of this device has announced, as far as this database knows.

## Discovery

There is no manifest of segments and no stored listing position. A discovery:

1. Reads the directory with a conditional `GET`. If it is missing or junk, or the engine has another reason to complete it, see Devices and the directory: The directory.
2. Reads the status of every device it lists with a conditional `GET`, its own included. Retired devices can be read less often (see Retired devices below). For each status that changed, it records the fields and `LastModified` in the `device` table. The engine sends only ETags that it received since it started, so none is stored, and after a start it reads each status whole once. [AGENT CHOICE: old-remote-bookkeeping] If a status is absent, it fetches nothing of that device, whatever head the `device` row has. [AGENT CHOICE: old-remote-bookkeeping]
3. For every other device whose head is above its version vector entry `v`, lists `ops/v1/<device>/`, starting after `ops/v1/<device>/<v>.`, with `v` padded to 20 digits. `.` sorts after `-` and before every digit, and that name never exists. So the listing holds exactly the segments whose last seq is above `v`, whether or not a provider's start position is inclusive.
4. Fetches, checks and applies the listed segments whose seq end is at or below the head, in order of name. A segment that ends above the head is not fetched (but see After compaction). Applying is under Writing and applying changes.
5. Compares the ETag of its own status with that of its own last write or read, before steps 3 and 4. If it differs, the engine reads that status. If it is retired, see Retiring, pausing and rejoining: A retired device. Otherwise the engine handles it as it handles a refused status write (see When a status write is refused). If its own status is absent, it does the same as after finding it missing on a write (see Object storage). [AGENT CHOICE: own-status-after-check]

Details:

- **Retired devices.** Once an engine has applied every operation through a retired device's head, it reads that status again only about once a day. Until then it reads it at every discovery, as for a live device. A restore, a union or the retired device itself can raise a retired head, and a copied-back backup can undo a retirement, and a device that never saw its retirement may go on as live, so other devices may notice these changes up to a day late. Only discovery skips these reads. A compaction pass, building or pruning snapshots, trimming and blob collection first read every status that they depend on. A device that joins or rebuilds from the remote, and a restore, read every status. How often a caught-up retired status is read is policy.
- **Own segments.** Outside a rebuild, discovery never applies segments of the device's own id: its own operations come from its own database. Nor does it list the device's own prefix. It finds a copy that has announced something through its own status (step 5), which it handles before it applies anything, so that a copy takes its new identity first.
- **Prefixes without a status.** A prefix under `ops/v1/` that has no status is never listed, since its operations are not announced.
- **Overlaps and repeats.** Segments may overlap. Operations at or below the version vector are skipped. A segment whose operations are all in `deferred` or `op` already is not fetched again, with two exceptions: a rebuild from the remote compares them, and segments that overlap are fetched once per run of the engine, since they could hold two different operations at one seq.
- **Failures.** The version vector advances only when operations are applied, so a failed download or apply is simply tried again at the next discovery.
- **Pagination.** Listings are paginated with the provider's continuation tokens. If a continuation resumes after the last name, [one scan can miss a conflict](../storage-sync-verification.md#a-conflict-split-across-pages) even when all its fetches succeed. A reader that misses the conflict goes on, like one that saw only one of the two operations. One [alternative](../storage-sync-verification.md#scanning-complete-end-groups) lists again from the start of a truncated page's last group of names with the same end. [OPEN: compaction-design-base] It can stall if a whole truncated page has that end. [OPEN: compaction-design-base] The provider guarantees needed for the scan are unchecked.

### After compaction

A listed segment that answers 404 has been merged and deleted. The engine lists that device again and goes on. It lists at once the first time, and then with a second between tries. It gives up on that device for this discovery only after 30 seconds of listing again, and then records `listingUnstable`.

A version vector entry `v` may fall inside a merged block. Discovery then lists the merged segment, since its seq end is above `v`. The engine downloads it whole and skips the operations through `v`. Blocks of one level are disjoint, so this wastes at most one merged segment per level and device.

A compactor may have read a newer head than the reader, and merged the segment that ended at the reader's head into a block that ends above it. The reader then reads that device's status again and goes on. The block ends at or below the head it now reads, unless the head fell in between (see Devices and the directory: Statuses that restores and unions write).

### Missing operations

Another device's head may be above what the engine has applied, while the listing holds no segment that has the next seq and ends at or below the head. The remote has then lost operations, or the [head stands inside a segment](devices-and-the-directory.md#statuses-that-restores-and-unions-write). Both are reported alike. [AGENT CHOICE: one-head-rule] The engine judges this only after handling compaction as above. Every device that waits at such a gap reports it: "50 changes of iPhone (seqs 851 to 900) are missing from the remote; a restore from a device or backup that holds them brings them back".

The gap is not filled, and the head is not moved back. If new operations took those seqs, a device that had applied the old ones would skip the new ones. Filling a gap with empty operations can be added later without a format change.

### When discovery runs

- when the app comes to the foreground, or the service starts;
- after the device uploads;
- regularly while the app is in the foreground or the service runs. On macOS the interval after a discovery is 30 seconds if the graph changed here or remotely since the previous discovery. Otherwise it doubles, up to 5 minutes.

Before the first discovery, the engine finds the graph's key, clears any `first_sync_pending` gate [AGENT CHOICE: first-sync-pending], and completes the own-remote check. While it lacks the key, it reads its Keychain again when a discovery falls due before testing whether it holds the key (see Encryption: Finding the key). [AGENT CHOICE: keychain-recheck] An engine that lacks the graph's key does not discover. Neither does one whose device is paused or retired. These occasions and intervals are policy.

Requests on R2 stay within the free tier. With three always-on Macs and a phone, the worst case is about 84,000 class A and 1.1 million class B requests a month, against 1 million and 10 million free. Listings no longer grow with the number of device ids. Status reads (class B) do, but a retired device that a reader has caught up with adds only about one a day.

### The occasional format check

When it starts, and then once a day while it runs (the interval is policy), the engine lists the graph root `<prefix>/<graph id hex>/`, as well as `ops/`, `blobs/`, `devices/` and `snapshots/`, each with delimiter `/`. It also lists `devices/v1/` (see Devices and the directory: The directory). If it finds an unknown top-level directory (such as a future `keys/`) or a format directory newer than the engine knows, other devices run a newer version, and the engine reports that an upgrade is needed. For `snapshots/`, it reports that an upgrade is available. An upgrade notice is dropped when a later format check finds no newer format, the engine has skipped no segment of an unknown format version, and no change waits for an upgrade (see Local database: Sync state).

## Upload

Operations are committed locally at once, and only uploads are batched. Uploads wait until any `first_sync_pending` gate [AGENT CHOICE: first-sync-pending] and the own-remote check have passed. They also wait while the engine lacks the graph's key and while `maintenance` is set.

**Cutting.** The engine makes a cut of its own operations above `uploaded_seq` when one of these holds:

- no new operation has come for 3 seconds;
- the oldest operation not yet announced is 45 seconds old;
- the pending operations exceed 4 MiB;
- the app goes to the background, or the service is asked to stop.

`sync_state.cut_seq` records the cut, and that commit also makes the operations durable before any of them is uploaded (see Local database). While the device is offline, cuts go on being recorded. Before uploading, the engine checks each operation (see Writing and applying changes). It uploads only the operations through `cut_seq`. It understands all of its own operations, since an older program refuses the database (see Local database).

At the start of an upload the engine reads `cut_seq` and keeps that end fixed in memory for this upload, even as it records [later cuts](../storage-sync-verification.md#a-later-cut-during-an-upload). [AGENT CHOICE: active-cut] After an interruption it can choose a fresh end once it has checked what was uploaded. [AGENT CHOICE: active-cut]

**Segments.** The operations through the chosen cut are split greedily, starting above `uploaded_seq`, into segments whose plaintext is at most 4 MiB, framing included. An operation that doesn't fit within 4 MiB with its framing goes alone in a segment of its own (see Object storage: Segments).

- An uploaded segment never holds both seq `16·n` and seq `16·n + 1`, so segments line up with compaction's blocks. [AGENT CHOICE: compaction-fan-in]
- Each segment is cut from `op`, and sealed with the graph's key, only when it is uploaded. The status that announces the cut uses the same key.
- A retry normally writes the same names with the same plaintexts, so only the missing segments are new. If it doesn't, for instance because a newer program splits differently, the segments overlap, which readers and compaction tolerate.

**Order.** For each segment, strictly in seq order and each only after the previous one succeeded:

1. Upload every blob that the segment's operations refer to and the remote lacks, checking the blob's name with `HEAD`. This covers every referenced blob, not just those that are still current. A set-data with inline content (key 4) needs no blob. Blobs says what happens when a blob is missing everywhere or cannot be read, and Encryption says what happens when junk is found under a blob's name.
2. Upload the segment.

After the last segment of the cut:

3. Write the status, with the head at the last seq of the last segment of this cut. This announces the whole cut.
4. Record that head as `uploaded_seq` and the corresponding `uploaded_key` (the name of the uploaded segment that ends there) in one transaction, with `uploaded_etag`, the ETag that the segment's upload returned. [AGENT CHOICE: uploaded-segment-etag] On a device that does not keep the full log, this transaction also deletes the announced operations from `op` that its version vector covers. During a rebuild, one that isn't applied yet is deleted when it is applied. A device that keeps the full log deletes nothing. No device deletes an operation before it is announced.

In a long cut, the engine may also write its status after any segment, so that a large backlog becomes visible bit by bit. This is policy. For each such announcement the same steps use the end of that segment. Rereading `cut_seq` for either step could announce or discard operations that have yet to be uploaded.

A crash between a segment and its announcement, or between the announcement and recording it, costs at most repeated requests. At the next start, the own-remote check confirms the segments above `uploaded_seq` that hold exactly the local operations. The engine then records the ones that follow `uploaded_seq` without a gap as announced, first raising the head with a status write where they go beyond it (see Copies and device identity: The own-remote check). For example, say seqs 41 to 46 take six segments, and the engine crashes after three. The head rises to 43, and the upload goes on from 44.

On iOS, a background upload must include the status write too. Otherwise what it uploads stays invisible until the app next runs (see Processes on one device).

### Uploads of history

An **upload of history** uploads operations that are already part of the log: a restore, a union, own operations that the remote lacks, and the log of a graph that switches to synced.

- Operations are uploaded as their bytes. They are never re-encoded.
- Segments are cut at the boundaries of the largest blocks that the 4 MiB cap allows, so they need no merging. [AGENT CHOICE: compaction-fan-in] An operation that doesn't fit within 4 MiB with its framing goes alone in a segment of its own, and the cut falls on each side of it. Log exports cut their files the same way.
- Each device's operations go up in seq order before that device's status is written or raised. The one exception is the uploader's own status when a graph is first switched to synced: it is created before the first segment, at head 0, as for any device's first upload, and announces the log only after the log is up.
- Every blob that they refer to, that the uploader holds and the remote lacks is uploaded first. A blob that the uploader lacks does not hold its segment back. It may still be in the remote, it may have been lost with the remote (then only a device that holds the file can put it back), or it may have been lost before its first upload. Blobs says when an engine puts back blobs that the remote lacks.
- An engine uploads by itself only its own operations and those that wait under its earlier ids (see Copies and device identity). It uploads operations of other device ids only as part of something the user asked for: a restore, a union, or switching a graph to synced.

## Writing the status

Besides announcing, a device writes its status:

- before the first segment it ever uploads (a new device, one that switched to synced, or one that took a new identity), after its directory entry, with `If-None-Match: *`;
- when its engine starts, if the plaintext of the status it reads differs from what it would write;
- when its name changes;
- otherwise at most once an hour while its engine runs, if its version vector changed, so that "last synced" and "changes behind" stay fresh;
- when it retires itself.

A salt is new at every write, so a write that changes nothing would still change the ETag and make every reader fetch the status again. The engine therefore compares plaintexts, and writes nothing when nothing would change.

The engine never writes its status while it lacks the graph's key, while `maintenance` is set, or after it has been retired, except to raise its own retired head (see Retiring, pausing and rejoining). For conditional writes, the engine keeps the ETag of its status, as last read or written, in memory. After a restart it [checks the device's own status](copies-and-device-identity.md#the-own-remote-check) before uploading. When the status is written, apart from announcing, is policy, including the write before the first segment.

### At start

Before its first discovery and first upload, the engine fetches its own status, as part of the own-remote check. It handles what it finds as it does after a refused write.

### When a status write is refused

A 412 means the condition failed. Another writer may have changed the status, or the response to this engine's own write may have been lost. The engine fetches the status. If it is absent, see [missing own status](object-storage.md#conditional-writes). Otherwise the engine takes the first case that applies. After a failure with an unclear outcome the engine also uses these checks if [rereading](object-storage.md#conditional-writes) finds a changed version. [AGENT CHOICE: conditional-write-failures]

1. **It is retired.** The device is retired, and stops syncing (see Retiring, pausing and rejoining: A retired device).
2. **It is junk, or its head is at or below `uploaded_seq`.** A restore that held less of this device, an old copy of the remote that was copied back, another database behind this one, or someone with a credential wrote it. The engine first runs the checks for lost own operations (see Copies and device identity), and uploads again any own operations that the remote lacks. It also does this when the head equals `uploaded_seq`, since the head shows what was announced, not that the segments still exist. Only then does it write its status, with the ETag it just read. It is then its status's only writer again. Writing the head back first could announce operations that no segment holds, and devices that lacked them would stop at the gap for good.
3. **Its head is above `uploaded_seq`.** Either the response to this device's own write was lost, or its crash came before recording it, or a copy wrote the status. The engine runs the own-remote check. If the segments hold exactly its local operations, it records them as announced and writes again, in the order that Copies and device identity gives (The own-remote check). If segments hold different operations, or the head is above the last seq the database has written, the database is a copy and takes a new identity. What it does when valid segments confirm its operations only part of the way to the head is not settled. [OPEN: divergence-over-lost-range]

In case 2, a device that does not keep the full log may no longer hold some of its own announced operations that the remote lost. It then goes on under a new device id. It leaves the old id's status alone, and its pending changes wait under the old id (see Copies and device identity: When the remote lacks own operations). A later restore can still bring the lost operations back, and then raises that head.

If a database behind this one wrote the status, this engine's write makes that database's next write fail. It then takes a new identity. One case stays undetected here. Two copies that share operations not yet announced, and both pass the copy marker, can both take the same segment for their own. The marker guards against that (see Copies and device identity). If each uploads a different operation at the same seq, both segments stay in the bucket, and readers that see both stop there (see Writing and applying changes: Receiving).

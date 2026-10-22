# Changes larger than one operation: design (opus)

This proposes how a change too large for one operation is made atomic on every device. Part 1 is specification text for `docs/storage-sync.md`, written to replace or extend the sections it names. Parts 2 to 7 are the case for it: seed writes, costs with numbers, failure and concurrency analysis, alternatives considered, open questions for the owner, and problems found in the existing specification.

## Summary

A **change** (everything one command or app action changes, made in one local transaction) is one operation when its encoding fits in 4 MiB, and otherwise a **group**: consecutive operations of its device, each at most 4 MiB, each carrying a new key 6, `[first seq, last seq]`. Groups generalize today's seed runs, which already cut one transaction into consecutive operations with their own timestamps and tags. What is new is on the reading side: a reader holds a group's parts until it has all of them and then applies the whole group in one transaction, and the version vector advances only at the end of a change. Since a device's operations are applied in seq order, the version vector therefore always stands between two changes, on every device and in every snapshot; compaction, which copies bytes, needs nothing.

The 64 MiB operation limit stays as the bound on what a reader decodes at once, but writers keep every operation to 4 MiB (unless one action alone is larger), so a reader typically decodes a sixteenth of today's worst case at once. The limit that cannot be kept is the one-second transaction: making a change appear whole needs one commit, and with the current schema that commit does work proportional to the change (measured: about a second per 2 to 4 MiB of operations on this Mac). The design replaces "at most about a second" with "short, or announced": a long transaction holds a lock file, and a process whose busy timeout expires while that file is held waits instead of failing. All three seed writes become ordinary changes (one group each), which also closes an existing gap: the merge of joining a re-seeded remote re-issues unuploaded commands inside a seed run, which other devices can see split today.

## Part 1: specification text

### Operations (replaces the opening paragraph)

A **change** is everything a single CLI command or app action changed, made in one local transaction. A change is written as one **operation** or, when it does not fit in one, as a **group** of consecutive operations of its device (see Groups). Every device applies a change whole, in one transaction, so no device ever sees part of a change or bases an edit on part of one.

### Encoding (additions)

Add to the operation table:

| Key | Field | Type |
|---|---|---|
| 6 | group: `[first seq, last seq]` of the change this operation is part of; absent when the operation is a whole change | array of two uint |

Add after the paragraph on tags:

**Key 6.** An operation that carries key 6 is a part of a group. Its value `[first, last]` must have `first < last` and `first ≤ seq ≤ last`, or the operation is invalid. An operation without key 6 is a whole change. Encoders write key 6 on every operation of a group and on no other operation.

Replace "Actions apply in array order, … (see Seed operations)." with:

Actions apply in array order, so an operation may remove a tag that an earlier action of the same operation added.

**Sizes.** An operation is at most 64 MiB encoded; a larger one is invalid. This bounds what a reader decodes at once. Writers keep operations to the target size of a segment, 4 MiB (4,194,304 bytes): a change whose operation would be larger is written as a group whose operations are at most 4 MiB each, except that an action too large for an empty operation of that size is an operation of its own (a part of the group, valid up to the 64 MiB limit). A removal whose list of removed tags would make it larger than 4 MiB is written as several removals of the same fact, each listing a disjoint run of the tags; together they kill the same tags. So any change can be written, except one containing a single action (an edge with an enormous label) larger than the limit.

In "Invalid operations", replace "Validity depends only on an operation's bytes" with "Validity depends only on bytes: an operation's own, and for a group the bytes of its parts (see Groups)", and replace "the engine decodes and validates every own operation before uploading it" with "the engine decodes and validates every own operation before uploading it, and, before uploading the first part of a group, the whole group".

### Groups (new subsection after Encoding)

A **group** is a run of consecutive operations of one device, seq `first` through `last` (at least two), that together are one change. Each of them is a **part** and carries `[first, last]` under key 6. All parts of a group are written in the change's one local transaction: the change's actions, in the order the change makes them, are cut greedily into parts: each part takes the next actions as long as its encoding, key 6 included, stays within 4 MiB, and an action that does not fit in an empty part goes in a part of its own. Implementations need not cut at the same places, and a reader must not assume where the cuts are.

Each part is a local event of the clock, so the parts' timestamps increase with their seq, and a tag refers to the part that holds its add action, as for an operation that is a whole change. A group's actions apply in order: the parts in seq order, each part's actions in array order. So a part may remove a tag that an earlier part of the same group added, and of two set-data actions of one group on the same node the later one wins.

**Where changes start.** A device's operations divide into changes from seq 1 on, and the division depends only on their bytes: the change that starts at seq `b` is the group `b` through `l` when operation `b` is valid and carries `[b, l]`, and operation `b` alone otherwise; the next change starts after it. Every reader therefore agrees where each change starts. A device's version vector entry only ever stands at the end of a change of that device (see Applying a change), and so does every entry of a snapshot's version vector.

**Invalid groups.** A group `b` through `l` is valid when every operation from `b` to `l` is valid and carries exactly `[b, l]`. An invalid group is applied as if each of its operations had no actions: the version vector advances to `l`, and every one of them counts as an invalid operation. An operation that carries key 6 with a `first` other than its own seq and stands where a change starts (a **stray part**) is a change by itself and is applied as if it had no actions. Applying nothing is invisible, so these rules need no atomicity: they make every reader treat bad bytes alike, and a bad writer can hold back only its own device, by leaving a group incomplete, as it can already by leaving a gap.

**Unknown parts.** A part with an unknown format version holds back its group, and every later operation of its device, until an upgrade, as any operation with an unknown version does. A part that is not fully decoded is kept in `op` like any such operation; its group's known actions are applied whole, and after an upgrade the kept parts of one group are applied again in one transaction.

**History.** In the history, a group is one change at its last part's timestamp: a time cut at `T` includes a group's parts together, exactly when the last part's timestamp is at most `T`. Every operation that could have seen any part of a group saw all of it, its last part included, so its timestamp is larger than every part's, and such cuts never include an effect without its cause.

**Readers that do not know groups.** Key 6 adds information that a reader can ignore without applying any action differently: a reader that ignores it applies the same actions in the same order and reaches the same state, only showing each part as it arrives. So key 6 obeys Evolving the format. It is part of format version 1, so every reader knows it.

### Writes that re-add a whole graph (replaces "Seed operations")

Three writes re-add a whole graph's worth of facts: switching to synced, re-seeding a lost remote, and the merge of joining a re-seeded remote. Each is one change like any other: one local transaction, written as a group when it does not fit in one operation, so every device applies it whole. Nothing else marks these operations.

In "Re-seeding a lost remote", step 4, replace "Steps 3 and 4 are one run of seed operations" with "Steps 3 and 4 are one change".

### Local database (replaces the sentence "Long transactions (applying a large segment, switching to synced, re-seeding) are split …, except the switch and re-seed, which are one transaction by definition.")

**Short and long transactions.** A transaction holds the write lock for at most about a second, with one exception: a transaction that writes or applies one change too large for that, which must be one transaction because the change must appear whole. These are a command's or app action's transaction when its change is large, applying a group or an operation larger than 4 MiB, switching to synced, re-seeding, joining's merge, taking a new identity with many operations to re-number, and the last step of a rebuild. Everything else that takes long is split: many small changes are applied in batches of about a second, and the parts of a group are stored as they arrive in short transactions.

**Long writes are announced.** A process that holds the write lock (after its `BEGIN IMMEDIATE`) takes an exclusive `flock` on `<graph>/long-write.lock` as soon as it knows that its transaction may be long, and keeps it until the transaction ends: before applying a group, when the change it writes starts its second part, and at the start of the other long transactions above. Only the holder of the write lock ever asks for the file exclusively, and no process holds it shared while it waits for the database, so taking it cannot deadlock. A process whose `BEGIN IMMEDIATE` fails after the busy timeout tries a shared lock on the file without blocking. If it gets the lock, no long write is running: it releases it and fails as before. Otherwise it tells the user what it waits for ("waiting for a large change to finish being written"), waits interruptibly for a shared lock, releases it at once, and begins again. Like the engine lock, it is a file so that the kernel releases it when its holder crashes.

**WAL size.** A long transaction grows the WAL file to several times the change's size (about twelve times its operations' bytes when the changed rows are spread over a large graph), and SQLite reuses the file rather than shrinking it, so every connection sets `PRAGMA journal_size_limit = 67108864` (64 MiB), which truncates it after the next checkpoint.

### Schema (amendments)

`op` gains two columns, and `deferred` four:

```sql
CREATE TABLE op (                   -- operations in transit only (see below)
  device BLOB NOT NULL, seq INTEGER NOT NULL,
  hlc_wall INTEGER NOT NULL, hlc_counter INTEGER NOT NULL,
  bytes BLOB NOT NULL,              -- the original encoding, never re-encoded
  fully_decoded INTEGER NOT NULL,
  grp_first INTEGER, grp_last INTEGER,  -- key 6; NULL for a whole change
  PRIMARY KEY (device, seq)) STRICT, WITHOUT ROWID;

CREATE TABLE deferred (             -- received but not yet applicable
  device BLOB NOT NULL, seq INTEGER NOT NULL, bytes BLOB NOT NULL,
  reason TEXT NOT NULL,             -- gap, group, clock drift,
                                    --   unknown format version N
  hlc_wall INTEGER, hlc_counter INTEGER,  -- NULL unless a valid version-1
                                          --   operation
  grp_first INTEGER, grp_last INTEGER,    -- key 6; NULL unless a valid
                                          --   version-1 part
  PRIMARY KEY (device, seq)) STRICT, WITHOUT ROWID;
```

In "The materialized tables are the local truth", after "those that cannot apply yet wait in `deferred`", add: "including the parts of a group until all of them have arrived".

### Modes (synced bullet)

Replace "every write transaction also appends one `op` row with the operation's encoding, advances the clock and `next_seq`, and sets the own device's `version_vector` entry to the new seq if it was the seq before" with "every write transaction also appends the `op` rows of its change (one operation, or the parts of a group), advances the clock and `next_seq` past them, and sets the own device's `version_vector` entry to the change's last seq if it was the seq before the change's first".

### Applying a change (replaces the first paragraph of "Applying an operation", and the section's title)

A device applies each other device's changes in seq order, each whole and in one transaction. For a device whose version vector entry is `v`, only the change that starts at `v + 1` can apply. A received operation of that device:

- at or below `v` is a duplicate: it is skipped, and removed from `deferred`;
- of an unknown format version waits in `deferred`, and so does everything after it;
- above `v + 1` and not a part of a group that starts at `v + 1` waits in `deferred` (reason `gap`);
- that is a part of the group starting at `v + 1` waits in `deferred` (reason `group`) until every part from `first` to `last` is there.

When the change starting at `v + 1` is all there, it is applied as follows. If it is invalid (an invalid operation, an invalid group or a stray part), it is applied as if it had no actions (see Invalid operations and Groups). If any of its operations has a timestamp more than `maxDrift` ahead of the receiver's clock, the whole change waits in `deferred` until its largest timestamp minus `maxDrift`. Otherwise it is applied in one transaction that reads its operations one at a time (from `deferred`, or from the segment just downloaded when the whole change is in it):

1. for each operation in seq order: if it was not fully decoded, keep it in `op`; then apply each known action:
   - add edge or add node: insert the tag unless it is tombstoned;
   - remove edge or remove node: delete each listed tag from `edge`/`node` and insert it into `tombstone`;
   - set data: replace the `data` row for the node if the new `(hlc, device, idx)` is larger (or equal, so that re-applying fills in fields an older version ignored);
2. advance the clock by the receive rule with each operation's timestamp, set the version vector entry to the change's last seq, and delete the change's operations from `deferred`.

After applying, retry deferred changes that may now apply. Changes of one operation may share a transaction, in batches of about a second; a group is applied in a transaction of its own, announced as a long write (see Local database).

In "Re-applying kept operations after an upgrade", after "each kept partially decoded operation is applied again from its bytes", add "(the kept parts of one group in one transaction)".

In "Rebuilding", replace "then it downloads and applies every segment as a new device would" with "then it downloads and applies every segment as a new device would, except that segments of its own device are applied only through the end of the last own change uploaded whole (see Upload), since the rest is in `op`".

### Upload (additions)

After "Segments are uploaded strictly in seq order, each only after the previous one succeeded, so a crash never leaves a gap in the remote.":

A group's parts are uploaded like any operations, in as many segments as their size needs. Until its last part is uploaded, other devices hold the uploaded parts and apply nothing of the change, nor any later change of the device. Recording `uploaded_seq` deletes the uploaded operations from `op`, except the parts of a group whose last part is not yet uploaded: they stay until it is, since taking a new identity and joining a re-seeded remote need every part of such a group. The **end of the last change uploaded whole** is `uploaded_seq`, or, when `uploaded_seq + 1` falls inside a group whose first part is at or below `uploaded_seq`, the seq before that group's first part.

### Discovery (addition)

After "A segment whose operations are all already in `deferred` is not fetched again.": "So the segments of a group that a device holds are listed again at each discovery until the group applies, since the version vector does not advance before then, but not fetched again."

### Copies of a database (amendments to "Taking a new identity")

Replace the second and third bullets with:

- the own operations in `op` after the end of the last change uploaded whole (see Upload) have not been uploaded as whole changes from this copy: re-number them by position, in seq order, as seq 1, 2, … under the new device id (their old seqs need not be contiguous, nor start right after `uploaded_seq`), and rewrite key 6 of each part to its group's new first and last seq; rewrite every reference to a tag one of them created (in their own encodings and in the `edge`, `node` and `tombstone` tables) to the new identity, and no other tag, since tags of the old device id that these operations did not create belong to operations other devices may have; and rewrite the device of the `data` rows they set. Re-encoding is allowed here because no other device has applied these operations. The new device id's version vector entry is the number of re-numbered operations, and `next_seq` follows it;
- set the version vector entry of the old device id to the end of the last change uploaded whole, so the engine downloads whatever the other copy uploaded after that under the old id. If the other copy completes a group that this copy re-numbered, every device applies that change twice, once under each id, as it applies any operation that a copy re-issues: its adds then live under two tags.

### Re-seeding a lost remote (amendments to joining)

- Step 1: replace "its operations above `uploaded_seq`" with "its operations after the end of the last change uploaded whole".
- Step 2: after "those behind a gap that no listed segment fills, such as one left by an invalid segment", add "or by a group whose remaining parts are not uploaded yet"; the `join incomplete` notice names both causes.
- Step 4: "Steps 3 and 4 are one change", as above.

### Compaction and snapshots (requirements on the compaction design)

Compaction copies operations' bytes and needs to know nothing about groups: a merged segment may hold any parts of any groups, and a reader holds parts across segments. A snapshot covers whole changes only: for every device, its version vector stands at the end of a change. A builder that applies the log by these rules gets this without more; a builder that stops a device early (before an operation it cannot fully decode, would defer, or finds held by disagreeing segments) stops it before the change that operation belongs to. Where tombstones are pruned when their operation is applied (the rule of the compaction-fable draft), a group's parts count as applied at the end of the group's transaction.

### Processes on one device (new paragraph after "The database is the only channel between processes")

**Reading during an apply.** A change is applied in one transaction, so a reader sees the state before it until the transaction commits and the state after it from then on, never part of it; the engine posts the change notification after the commit, and `data_version` moves then. A program that both runs the engine and reads (the iOS app) reads through a connection other than the engine's, so that its reads go on, on the committed state, while the engine applies a large change; its writes wait for the engine like any other process's.

### Sync configuration (status)

`graph-syncd status` also shows the changes being received: for each device with a held group, how many of its parts have arrived (key 6 gives the total).

### Command-line behavior

Replace the third bullet with: "Each command is one transaction (the scope the CLI already uses for one command) and, in synced mode, one change: one operation, or a group when it does not fit; `--enable-sync` writes the switch as one change."

## Part 2: seed writes

**Recommendation: all three seed writes are groups.** With groups they are no longer a special case: the rule that cuts a seed write into operations of at most 4 MiB becomes the rule for every change, and "Seed operations" shrinks to one paragraph.

The case for each:

- **The merge of joining a re-seeded remote** must be a group whatever else is decided. Step 4 re-issues the device's unuploaded operations by intent, inside the seed run, and the run is cut wherever 4 MiB falls, so a re-issued command (a merge of two nodes, say) can be split across two seed operations and seen half-applied on every other device. The specification calls seed runs harmless "since each operation only re-adds facts or re-issues whole actions", but re-issuing whole actions is not re-issuing whole commands (Part 7, problem 4). The merge's re-adds are a whole graph only in the worst case; usually they are the few facts the re-seeding device lacked, so the group is small.
- **Switching to synced.** Today a device that joins (`add-graph --join`) while the switching device is still uploading applies the seed as it arrives, without maintenance, so its clients see and can edit a partial graph: a merge or rename made then changes only the facts already there, leaving the rest behind (Part 7, problem 4). As a group, the joiner shows nothing of the seed until all of it has arrived and then all of it. The cost falls on devices that replay the log from the start: they hold the whole seed (5.4 MB for the reference graph of the compaction drafts, about 50 MB for a million edges) and apply it in one transaction (about 3 s and 30 s on this Mac, Part 3). With snapshots, a device joining after the first snapshot starts beyond the seed and never applies it as a group.
- **Re-seeding.** The new graph id is shown only after every seed operation is uploaded, so a joiner always finds the whole re-seed; the joiner holds `maintenance` throughout, so partial visibility is only of an incomplete graph that is labelled as such. Making it a group changes little for joiners (one long transaction instead of many short ones during maintenance) and keeps one rule for every change, so I recommend it for simplicity rather than for correctness (open question 2).

## Part 3: costs

### Format and schema

- **Format.** One optional key on parts only. Key 6 takes at most 8 bytes while seqs are below 65,536, 12 below 2^32, and 20 in all cases: under 0.001% of a 4 MiB part. Operations that are whole changes are unchanged, byte for byte. No new action kind, no new object type, no new key layout.
- **Schema.** Two nullable columns on `op` (`grp_first`, `grp_last`), four on `deferred` (`hlc_wall`, `hlc_counter`, `grp_first`, `grp_last`); the timestamps also let the engine compute when drift-deferred changes become applicable without decoding (it decodes them today). One lock file, `<graph>/long-write.lock`.

### Measured apply rates

To ground the lock-time figures I timed the apply path on a database with the specification's schema (`groups-design/opus/bench/apply_bench.py` in the scratchpad; Python's `sqlite3`, SQLite 3.54, WAL, `synchronous = NORMAL`, one transaction, a statement or two per action as the implementations do). Python adds about a microsecond per statement, so the implementations, with prepared statements, should be somewhat faster. No iOS device was measured.

| Work in one transaction | Graph | Time | Rate | WAL afterwards |
|---|---|---|---|---|
| 300,000 remove-edge (delete the tag, insert its tombstone) | 1.2 M edges | 4.35 s | 69,000 actions/s | 386 MB after both rows |
| 300,000 add-edge (check the tombstone, insert the tag) | 1.2 M edges | 6.28 s | 48,000 actions/s | |
| 100,000 remove-edge | 400 k edges | 1.42 s | 71,000 actions/s | 129 MB after both rows |
| 100,000 add-edge | 400 k edges | 2.29 s | 44,000 actions/s | |
| storing 4 MiB parts in `deferred`, in short transactions | | 0.04 s for four parts (0.28 s for one in another run) | | |

A remove-edge action with one tag encodes to about 65 bytes and an add-edge action to about 41 (both compaction drafts measured these), so a 4 MiB part holds about 65,000 removals or 100,000 adds, and applying it takes about 1 s (removals) to 2 s (adds). The WAL grew to about twelve times the operations' bytes (31.8 MB of actions, 386 MB of WAL), because the changed rows were spread over three indexes of a large table.

### Lock time

| Change | Operations | Parts | Apply on this Mac |
|---|---|---|---|
| a command touching a few facts | under 1 KB | 1 | under 1 ms (unchanged) |
| switching the reference graph (100 k edges, 50 k nodes, 10 k data) | 5.4 MB | 2 | about 3.4 s |
| deleting a node with 300,000 edges | 19.5 MB | 5 | 4.4 s (measured) |
| importing 1 M edges and 500 k nodes | 50 MB | 12 | about 32 s |
| a 1 GiB change | 1 GiB | 256 | about 4 to 8 minutes |

The one-second rule is kept for everything except the transaction that writes or applies one large change; that one is replaced by an announced long write, for the reason in the summary: with tables that readers query directly, a change appears whole only through one commit, and the commit's work is proportional to the change. The existing specification already allows a 64 MiB operation, which takes about 15 to 30 s to apply in one transaction; groups make the length explicit, announce it, and let waiting processes survive it. On the writing device the command's own transaction already takes at least this long, since it computes and applies the same actions.

The 5-second busy timeout is kept: it still bounds waiting for a transaction that should be short, and the lock file extends the wait only while a process declares that its transaction is long.

### Memory

- **Readers.** Applying reads a group's parts one at a time, so a reader decodes at most one part at once: 4 MiB encoded, or up to 64 MiB for a part holding a single enormous action. Today a reader may have to decode one 64 MiB operation (about 1.6 million actions) at once, so the typical peak drops sixteenfold. The 64 MiB limit is kept because a single action can still need it, and readers must accept anything valid; lowering it would make such actions unwritable.
- **Writers.** Unchanged. Both implementations already keep every action of a transaction in memory until it commits (the CLI to finish its operations and for dry-run output, GraphKit to report the changed nodes). Because key 6 holds the last seq, a writer encodes a group's parts at commit, once it knows the last seq, rather than as each part fills, as seed runs do today; peak memory for encoding stays one part.

### Disk

A receiver stores a group's parts in `deferred` until the group is complete (the group's size), and the apply grows the WAL by about twelve times that while the transaction runs; `journal_size_limit` gives the space back after the next checkpoint. For the million-edge import that is 50 MB held, then about 600 MB of WAL at the peak. A device without the space fails the apply (rolled back, retried later, error recorded), and that device's later changes from the same writer wait behind it.

### Latency

A group is invisible elsewhere until its last part has been uploaded, discovered and downloaded, and its apply has committed. For the 300,000-edge deletion (19.5 MB): about 16 s to upload at 10 Mbit/s, up to 30 s until the next discovery, 3 s to download at 50 Mbit/s and 4.4 s to apply, so under a minute. For the million-edge import (50 MB): about 40 s, 30 s, 8 s and 32 s, about two minutes. Today such changes are refused. Changes that fit in one operation have no added latency, and no other device's changes wait for a held group; only the writer's own later changes wait behind it, as they already wait behind its earlier ones.

### Requests and objects

Uploading a group is one PUT per 4 MiB part, as today's segments. While a group is held, each discovery lists its segments again (one listing page per 1,000 segments, that is per 4 GB of group) but fetches nothing. Parts of about 4 MiB are their own segments and are not merged by either compaction draft (both cap merged segments below what a block of such parts would make), so large changes add about one object per 4 MiB to the bucket for good.

### Complexity

The writer side generalizes code that exists: the seed cut in the CLI's `recordAction` and in GraphKit's `WriteTransaction.record` becomes the cut for every change, with parts encoded at commit. The reader side adds one concept, the change that starts at `v + 1`, to the apply and retry loops: holding parts, the completeness and validity check, applying a group in its own transaction, and drift judged over a group. Smaller changes: the retention rule in `markUploaded`, the end of the last change uploaded whole (used by taking a new identity, joining and rebuilding), validating a group before upload, the lock file and the wait in both implementations' transaction code, a reading connection in GraphKit, and test vectors for groups (a valid three-part group; disagreeing key 6 values; `first ≥ last`; a seq outside its range; a stray part). I estimate a few hundred lines in each implementation, most of it in the apply loop and tests.

## Part 4: failure and concurrency analysis

### Writing

- **Crash or kill during the command's transaction**: it rolls back; nothing of the change exists anywhere.
- **Power loss after the commit**: with `synchronous = NORMAL` the commit may be lost, but only whole, together with every later commit; recording a cut with `synchronous = FULL` makes it durable before any part is uploaded, as today.
- **Not enough disk for the change**: the transaction fails and rolls back, with a readable error.

### Uploading

- **Crash in the middle of uploading a group**: `uploaded_seq` stands inside the group; the parts stay in `op` (retention rule); the restarted engine's own-remote check confirms what was uploaded and the upload continues. Other devices hold the uploaded parts meanwhile.
- **Crash between a PUT and recording it**: the own-remote check finds the segment holding exactly the local operations and advances `uploaded_seq`, as today.
- **The writer goes offline in the middle of a group**: other devices hold its parts and apply none of the change, nor any later change of that device, until it uploads the rest. The writer's later changes would have waited for the upload anyway.
- **The writer is lost for good in the middle of a group** (a phone lost while uploading): the uploaded parts stay in the remote as an incomplete group, and every device holds them for good. Nothing of the change appears anywhere. The cost is the disk the held parts take on each device; open question 4.
- **An invalid own group** (parts missing from `op`, disagreeing key 6, an invalid part): the engine refuses to upload it, records the error and stops uploading, as for any invalid own operation; nothing has left the device, so a fixed writer may still replace it.

### Receiving

- **Crash while storing parts**: each storing transaction commits on its own and the version vector has not moved; the next discovery lists from the version vector and skips segments whose operations are all held.
- **Crash, kill or jetsam during the group's transaction**: it rolls back; the parts are still in `deferred`; the next pass applies the group again.
- **Power loss after the group's commit**: the commit may be lost, together with every later commit, so no own operation that saw the group survives without it; the group is applied again.
- **No space for the apply**: rolled back, retried with backoff, error recorded; other devices' changes go on applying.
- **A part missing for good** (an invalid segment, an object lost by the remote): the group never completes and its device's later changes wait, as behind any gap; re-seeding is the recovery, as today.
- **Clock drift**: the whole group waits until its largest timestamp minus `maxDrift`. A group's parts are stamped within one local transaction, milliseconds apart, so a group waits as long as one of its operations would.
- **A part of an unknown format version**: the group waits for an upgrade, and so do its device's later changes, as for any operation of an unknown version.
- **An invalid part, disagreeing key 6 values, or a stray part**: the run is applied as nothing on every device alike, and the version vector moves past it, so one bad writer cannot stop anyone but itself.
- **A part not fully decoded**: the group's known actions are applied whole and the parts kept; after an upgrade they are applied again in one transaction. Before the upgrade, the device shows the change as far as it understands it, as for any partially decoded operation.

### Copies, rebuilds and joins

- **A copy taken while a group was partly uploaded**: the copy re-numbers its own operations from the group's first part (they are all still in `op`) and sets the old id's entry to the seq before it. If the original lives and completes the group, every device, the copy included, applies the change once under each id; its adds live under two tags, and a removal made elsewhere that saw only one id's tags leaves the fact alive through the other. This is what already happens to any operation a copy re-issues, extended back to the group's start. If the original is gone (or the copy was a false alarm, such as a move to another volume), the old id's partial group stays held everywhere, and the copy's re-numbered group carries the whole change.
- **A rebuild while an own group is partly uploaded**: own segments are applied through the end of the last change uploaded whole; the group, still whole in `op`, is applied in the rebuild's last transaction.
- **A rebuild while other devices' groups are held**: the first step empties `deferred`; the parts are downloaded again.
- **Joining a re-seeded remote while another device's group is incomplete**: the join does not wait for it (its end is not at a known time) and leaves it out with a `join incomplete` notice; the group applies whole once its parts are uploaded. The removals the join re-issued do not cover facts that group adds, which survive, on the safe side of add-wins, as the notice already warns for operations that arrive after an upgrade.
- **Re-seeding with an own group partly uploaded to the lost remote**: the re-seed re-adds the device's state, which includes the whole change, since the device applied it when it wrote it.

### Compaction and snapshots

- **A merged segment holding parts**: a reader applies merged segments like any others and holds the parts it lacks. A segment deleted between listing and fetching is a 404 and a new listing, as today; parts already held are not fetched again.
- **A snapshot built while a group is incomplete**: the builder holds the parts and its version vector stands before the group, so a device loading the snapshot downloads the group's segments above it and holds them in turn.
- **A snapshot loaded, then groups**: its version vector stands at the end of a change for every device, so the next operation of every device starts a change.

### Several processes on one device

- **Readers in other processes during a group's apply**: WAL readers see the last committed state, the one before the group, until the commit, then the state after it.
- **Readers in the engine's own process** (the iOS app): GraphKit runs every query of a store on one connection, inside one actor, so today the app's reads would wait for the engine's whole transaction. The design requires a second, reading connection (Part 7, problem 8).
- **Writers during a group's apply**: they wait. A writer whose busy timeout expires finds `long-write.lock` held, waits for it while telling the user why, and begins again; a writer whose timeout expires while the lock is free fails as today, since then something else holds the database.
- **Deadlock**: the exclusive lock on `long-write.lock` is only requested by the process that holds the database's write lock, and a waiter holds its shared lock only after giving up the database and only for an instant, so no cycle can form. (Taking the file before `BEGIN IMMEDIATE` would deadlock for the length of a busy timeout against a writer whose transaction grows into a group.)
- **Two long writers** (the CLI importing while the engine applies a group): SQLite serializes them; the second waits on the file.

### Across devices

- **Groups of different devices**: held and applied independently; a held group of one device never delays another device's changes.
- **Local edits while another device's group is held**: they act on the state without the group, so a local removal does not kill the group's adds, which survive when it applies: the concurrent case of add-wins.
- **A change that saw a group, arriving before the group** (device B saw A's group and then made a change; C receives B's change first): C applies B's change whole; its removals of the group's tags become tombstones, and when the group arrives it applies whole without those tags. Neither change is ever seen in part. Cross-device causal order is not provided, here or in version 1; the history's time cuts stay consistent.

## Part 5: alternatives considered

- **Raising the 64 MiB limit.** Moves the cliff and makes a reader's memory grow with the largest change anyone writes.
- **Unbounded operations decoded as a stream.** No new concept in the operation model, but every layer must stream: segments, objects and SQLite blobs become unbounded (SQLite's default maximum blob is about 1 GB), an upload of a large change is one non-resumable PUT, and compaction meets oversized segments forever. Groups keep every object near 4 MiB and reuse the segment pipeline and the per-part tags that seed runs already have.
- **A closing marker operation** (parts, then a small operation saying "commit `first..last`"). Equivalent, with one more operation per group, and a part alone says neither where its change starts nor whether it is the last.
- **Staged visibility.** Apply a group's parts in short transactions to rows marked as belonging to a pending group, filter such rows out of every read, and make the group visible by inserting one row. This bounds every transaction, but it is a second representation of state that every query of both implementations must respect, removals and data must keep old and new values side by side, tombstones must be pending too (or an add applied in between would be wrongly blocked), and a cleanup pass follows each group. Open question 1.
- **Partial application with an "incomplete" flag** (as during a rebuild). Readers would see part of a change, which the requirement forbids.
- **Key 6 as `[first, more]`** (the first seq and whether more parts follow). A writer could then encode each part as it fills, without knowing the last seq, but a part would not say how large its group is, so readers could not show progress or check space ahead, and validation could not compare one range across parts. Open question 6.

## Part 6: open questions for the owner

1. **Long transactions or staged visibility.** The design applies a group in one transaction proportional to its size (about a second per 2 to 4 MiB of operations on this Mac: 4.4 s for a 300,000-edge node deletion, about 30 s for a million-edge import, minutes for a gigabyte), during which other processes on that device cannot write. They wait, told why, instead of failing. Staged visibility (Part 5) would keep every transaction under a second at the price of a second representation of state that every read of both implementations filters, slower reads, and a cleanup pass. Recommendation: long transactions; large changes are rare, and the specification already accepts long transactions for switching and re-seeding.
2. **Seed writes as groups.** Recommended for all three (Part 2). The join's merge needs it for correctness, since it re-issues whole commands. For switching to synced and re-seeding, the trade-off is atomic seeds (a device joining during a switch never sees or edits half the graph) against holding the whole seed on disk and one long apply on every device that replays the log from the start (about 3 s for the reference graph, 30 s for a million edges); with snapshots most joiners skip it.
3. **Cut every change at 4 MiB.** Recommended: changes between 4 and 64 MiB also become groups, so every operation but one holding a single enormous action is at most 4 MiB, readers decode a sixteenth as much at once, and segments stay near their target. The alternative is to group only changes over 64 MiB, which keeps single operations up to 64 MiB and makes groups rarer, but keeps the large decode and the one-operation segments that compaction cannot merge.
4. **Stranded partial groups.** A device lost while uploading a group, or a copy flagged by mistake, leaves an incomplete group that every device holds for good: no change appears, but each device keeps the uploaded parts on disk. Options: accept it until device retirement (decision 5.2) lets readers drop a retired device's trailing incomplete group; or let a device take the group over and finish uploading it under the old id (safe, since every copy holds the same bytes for a committed group, but it adds an upload queue for a device id other than the database's own). Recommendation: accept it, and have retirement drop it.
5. **A limit on a change's size.** The format needs none (seqs are below 2^63). Every device must store a group whole before applying it and stops writing while it applies, so a 10 GB change costs every device 10 GB plus its WAL and tens of minutes. Options: no limit; a confirmation in the CLI above a size (for example 256 MiB) saying what the change will cost every device; or a hard limit. Recommendation: no limit, with the confirmation.
6. **Shape of key 6.** `[first, last]` (recommended) makes every part self-describing: readers can show progress ("12 of 25 parts"), check space ahead, and validate one range across all parts. `[first, more]` lets a writer encode each part as it fills, which matters only if a writer should ever avoid holding a whole change in memory; neither implementation does that today.
7. **Large changes on iOS in the background.** Applying a large group can take longer than iOS's background windows (about 30 s), and a transaction killed there is redone. Options: apply groups expected to take longer than the remaining time only in the foreground or in a `BGProcessingTask` (the change then appears when the app is next used or overnight), or try anyway and repeat after each kill. Recommendation: the former, judged by the group's size.

## Part 7: problems found in the existing specification

1. **The one-second rule is already broken by single operations.** An operation may be 64 MiB, and applying one takes about 15 to 30 s on this Mac (about a second per 2 to 4 MiB); GraphKit's apply batches take "at least one operation" whatever its size, and the CLI writes a command of that size in one transaction. The specification names only switching and re-seeding as exceptions. This design depends on stating the exception for every transaction that carries one large change.
2. **"Long transactions (applying a large segment, …) are split"** cannot hold for a segment holding one large operation, which cannot be split without showing part of it.
3. **Nothing says what a process does when a legitimate long transaction outlasts its 5-second busy timeout.** Today the CLI fails with "database is locked" while the service switches a graph to synced or applies a large operation, and the engine records the same error and backs off. The lock file in Part 1 answers this for every long transaction, not only for groups.
4. **Seed runs are not harmless.** The merge of joining a re-seeded remote re-issues unuploaded commands inside a seed run, cut wherever 4 MiB falls, so other devices can see half of a re-issued command; and a device that joins while a switch's seed is still being uploaded applies it in pieces without `maintenance`, so its clients can see and edit a partial graph.
5. **Time cuts and seed runs.** Seed operations carry increasing timestamps, and nothing says how a time cut treats a run, so a cut can include part of a switch or re-seed. Part 1's history rule covers every multi-operation change.
6. **No maximum segment size for readers** (decision 6.4 and both compaction drafts note it). With this design every segment is at most 64 MiB plus its envelope (under 1 KiB): a segment of one operation, which may be up to 64 MiB, or of several operations, which together stay within the upload target or compaction's cap.
7. **The WAL never shrinks.** No connection sets `journal_size_limit`, so after any large transaction (switching, re-seeding, a large operation) the `-wal` file keeps its peak size, hundreds of megabytes after a large change, until the database is closed by every process.
8. **Reads in the engine's process wait for the engine's transactions.** GraphKit runs a store's every query on one connection inside one actor, so the iOS app cannot read while the embedded engine is in any transaction. Harmless while transactions are short; with any long transaction the app's interface would freeze. The specification says readers go on under WAL, which needs a separate connection.
9. **Validity "depends only on an operation's bytes."** With groups it depends on the bytes of all parts of a change; every reader still agrees, but the sentence must change.
10. **`uploaded_seq` as "what other devices have."** Taking a new identity, joining a re-seeded remote and rebuilding all treat `uploaded_seq` as the boundary between what other devices may have applied and what only this device has. That holds while every operation is applicable alone; with groups the boundary is the end of the last change uploaded whole, which Part 1 defines and uses in all three places.
11. **Decision 6.4's description of older readers is incomplete.** Under the unknown-key rule, a reader that does not know groups would not only show parts for a moment but keep every part it received in `op`, as partially decoded, until it is upgraded. This is moot if groups are in format version 1 from the start, as proposed; it matters only if groups were postponed.
12. **Decision 3.4** ("one command is one operation, applied atomically everywhere") becomes "one command is one change".

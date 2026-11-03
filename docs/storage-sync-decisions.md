# Storage and sync: format decisions

This is the working list of decisions to settle before the operation format in [storage-sync.md](storage-sync.md) is frozen. Until then every operation written is test data and the format may change freely. Decisions are grouped into batches; later batches build on earlier ones. Each entry records the current behaviour, the options, a recommendation, and the owner's decision once made.

Status: **decided**, **open**, or **deferred** (can be added later without breaking the format, typically as a new action kind). Items marked "made without the owner" were decided during the review rounds while the owner was away; each can be reversed.

The decided format changes (NFC labels, creation times carried through seed operations, multi-value data) are waiting to be built together with the open ones (batch 3, atomic groups, the conflict syntax), because each format change regenerates the shared vectors and the cross-implementation fixtures in `docs/storage-sync-vectors/`, whose bytes all change when regenerated.

## Already decided

- Hashing: BLAKE3, content-addressed blobs.
- Identity: an operation is `(device, seq)`, a tag is `(device, seq, index)`.
- Explicit re-adds always add (decided 2026-10-21): an add the user asks for writes a fresh tag even if the fact already exists, so it survives a concurrent removal that did not see it. Writes that only ensure a fact exists (system nodes, endpoints of an inserted edge) stay quiet.
- Commands change only what changes: rearranging commands (merge, rename, move, dedup) never remove and re-add a fact that stays.
- Conflicting data is shown with every version, never resolved silently by an arbitrary rule such as last-writer-wins (2026-10-21). Mechanism: a multi-value register. Each set-data lists the data versions it replaces, like Automerge's `pred`. Deleting against a concurrent edit is a conflict too. See batch 2.
- Data and blobs are kept forever for now; this may be relaxed later.
- The complete operation history is kept forever (it may move to colder storage later).
- Automerge is not adopted; its `pred` idea and its storage ideas are borrowed. cr-sqlite was ruled out earlier.

## Batch 1: facts, adds and removals

**1.1 What an edge is. Decided:** plain set members `(source, label, sink)`, with no count and no attributes. Data about an edge is modelled with ordinary nodes. The owner is considering node-labelled edges, where a label is itself a node; that would be a separate model change.

**1.2 Label text. Decided: normalized.** Every writer converts labels to Unicode NFC before writing, and comparison is exact after that. Imported node-file labels that are not NFC change on import. The app's view-level merging of equivalent labels then becomes correct. Still to settle: whether NIDs need any rule (they are ASCII base62, so no).

**1.3 When a node exists. Decided: keep the current rule.** A node exists if it is the origin, has a live node tag, is an endpoint of a live edge, or has data. Inserting an edge tags new endpoints, so a node stays after its last edge is removed. A disconnected node may still hold data. Later: possibly garbage collection of fully disconnected nodes. A purely derived rule (a node exists only while it has edges or data) would be more elegant but is hard to manage.

**1.4 Adds and concurrent removals of edges. Decided: add wins.** If one device deletes a node while another adds an edge to it, the edge survives (and with it the node, by 1.3). How node data interacts with a concurrent delete is 2.2.

**1.5 Force removal. Decided: not now.** A removal kills only the tags its device saw. A "remove everything, including adds I did not see" action can be added later as a new action kind.

## Batch 2: node data

Depends on batch 1. The multi-value register is decided; these are its details. Answered 2026-10-22.

**2.1 Deleting data, or the node, while another device edits it. Decided: a conflict.** The delete is one version (no data) and the concurrent edit another, and the user chooses to delete or keep the edit. Edges differ on purpose: they are lightweight, and an edge that survives a removal is easy to remove again, whereas data edited in conflicting ways points to a larger divergence. Mechanism: a delete is a set-data with no value that replaces the versions its device saw. A node whose data versions include an edit stays in existence (rule 1.3) and is conflicted.

**2.2 What a data version carries. Decided: the hash and size only.** Media type and extension will be modelled as edges in the graph later, so that one file can deliberately be reached under several types or extensions. Today data is always accessed with the generic `.data` extension, so nothing is needed for the current work or the migration. Further questions about modelling types as edges go in a later batch.

**2.3 Reading a conflicted node in `ge`. Decided:** commands that access data (`si`, `cat`, `vi`, and so on) fail with an error message that lists the conflicting versions and shows how to refer to one of them. No conflict-marker editing in `vi`. The syntax for referring to a version is for a later batch.

**2.4 Resolving and keeping both. Decided:** a conflict is resolved by choosing a version, or the deletion. To keep both, the user explicitly splits the node into two nodes with different ids. Representing a conflict as such a split may also be the natural way to address a conflicted version; this is explored in the later syntax batch. No command lists every conflicted node. Conflicts show up when a conflicted node is accessed locally, or when an operation involves one.

**2.5 Labelling versions. Decided:** each version is shown with the device's name and the time it was written. The name is the device's hostname, and it is updated when the hostname changes. Proposed mechanism, to be confirmed:
- The name is not stored in operations. Each device keeps its current name in its device record in the bucket (batch 5.1), so a renamed device shows its new name on every version it ever wrote.
- macOS: the computer name (`scutil --get ComputerName`, for example "Devin's MacBook Pro"), checked when the engine starts and on each pass. All programs on a Mac share the database and its device id, so they share the name.
- iOS: since iOS 16 the device name API returns only "iPhone" or "iPad" unless Apple grants an entitlement (`com.apple.developer.device-information.user-assigned-device-name`). Without it, the name defaults to the model and can be changed on the sync page.
- Two device ids with the same name, such as a reinstall or a copy, are told apart by a short id after the name.

**2.6 Saving unchanged data. Decided: write nothing.**

## Batch 3: commands that rearrange facts (open)

Depends on batch 1.

**3.1 Concurrent renames of one label.** Renaming is remove plus add. If two devices rename the same edge's label to different names, both new edges exist (add-wins). *Recommendation: accept; the user sees both and removes one.*

**3.2 Concurrent moves.** These behave the same as renames. *Recommendation: accept.*

**3.3 Merging nodes and forwarding.** `mg a b` today deletes the merged-away node and copies its edges to the survivor. An edge another device concurrently adds to the merged-away node survives on that node (add-wins), so it reappears as a separate node. Option: a "merged into" action that makes readers forward the old id to the survivor, now and for later edits. It needs rules for chains and for concurrent merges in both directions. Old readers would ignore the new kind and show the merged node separately until they upgrade. **Deferred** (new action kind) unless wanted from the start.

**3.3 Decided 2026-10-30 (owner): no forwarding; the merged-away node stays as a stub.** `mg a b` keeps copying, as today: `a`'s edges move to `b`, then `a`'s data and every other edge of `a` are removed, and one edge `a -merged-into-> b` is added in the same operation. `a` keeps existing as that edge's endpoint (1.3), so nothing new is needed in the format: no merge action, no representatives, no lookup table.
- `merged-into` is a system label (fixed id), so an edge a user writes with that text never redirects anything.
- A typed or stored id of a stub resolves to the node its `merged-into` edge points to, with a one-line note.
- Chains need no rule: `mg b c` rewrites every edge touching `b`, so `a -merged-into-> b` becomes `a -merged-into-> c`. Deleting `b` removes the edge, and `a` stops existing.
- A stub with anything besides its `merged-into` edge (an edge or data another device added concurrently with the merge) has reappeared; `ge` and the app report it and offer to finish the merge. A stub with two `merged-into` edges (concurrent merges into different nodes) is reported the same way.
- A plain label merged away loses its membership edge and text, so the stub redirects only uses by id (`*@a`, operations written before the merge arrived). Typed text reaches the survivor only through the survivor's own names.
- Costs: one stub node and one edge per merge; stubs show in the survivor's backlinks and in listings of all nodes (not reachable from the origin), which listings and the app may hide. Old devices see the stub as an ordinary node.
- Considered and rejected: forwarding (a merge action kind, never pruned, putting node identity in the format), and a `merged-ids` system node keying survivors by the old id as plain-label text (the same behaviour with more special logic). Unmerge stays deferred; `split` is the manual undo. This drops batch 3's forwarding questions (union of merges, the representative rule, typed merged ids, fused system nodes).

**3.3 `mg` design-space answers (owner, 2026-11-01).** Drafts: [mg-fable.md](storage-sync-drafts/mg-fable.md), [mg-opus.md](storage-sync-drafts/mg-opus.md), with their convergence models in `storage-sync-drafts/mg-models/`.
- **Copy plus stub stays; a merge moves what the writer saw.** Rejected: forwarding (above), the owner's merge with a `seen` version vector (it diverges when merges are concurrent: 298 of 1,711 such histories in Fable's model, none without concurrent merges; converging needs a permanent routing rule and stored original ids), and `merged-ids`. Either can still be added later as a new action kind; nothing is reserved in the format.
- **Copied edges are explicit adds** (fresh tags) even when the survivor already has the edge, so a concurrent removal of the survivor's copy does not make the connection vanish; the same rule as confirmation 11 for `rn`/`mv`. Copied edges keep their original creation time. `mg` copies data by hash, without reading the blob (replacing `copyRawData`).
- **Finishing a reappeared stub** is `mg a b` again on the stub. It never copies the stub's own `merged-into` edges. It is offered, never automatic.
- **Where stubs show:** a stub with nothing but its `merged-into` edge gets no marker, warning or badge. A stub that has reappeared (edges or data besides its `merged-into` edge) gets an `ls` marker, a warning on `cd` and a badge in the app.
- **`merged-into` edges are not hidden:** they show in backlinks, which are already shown less prominently than forward links (replacing "listings and the app may hide" above).
- **Large merges warn first:** above about 10,000 edges `mg` states the edge count and operation size and asks before going ahead. Decided 2026-11-02: modelled on the dualized-state prompt (`guardDangerousDualizedOperation`): `merging @a into @b copies 48,210 edges (about 6 MB to sync)`, then `proceed (y/n): `, and no cancels with "cancelled!"; the app shows the same text in an alert. End of input counts as no, for this prompt and the existing one (which, from its code, asks again forever at end of input); `--yes` skips the prompt for scripts.
- **Accepted weak spots:** an edge of `a` removed on another device during the merge comes back on `b`; `rmnf a` on another device during `mg a b` is undone the same way. Both keep edges rather than lose them, and both show afterwards.
- No new removal kind for killing tags in bulk.
- **Decided 2026-11-02: no read-through for labels (D5 rejected), twin folds included.** `mg` of a node used as a label moves its uses (removes each and adds it under the survivor, about 120 bytes per use), as it moves endpoint edges. This replaces "uses are not moved" in the plain-label fold decision. Measured on the owner's graph: the largest label a user could merge (`pixiv`) has 402 uses, about 50 KB; every label with more uses is a system label (`""` tag membership 60,294, `description` 939) or a date-tree time. A use added concurrently with the merge stays on the stub, shows as `*@L`, and makes the stub count as reappeared; finishing moves it. Read-through can be added later as a reading rule without a format change if large label merges become common.
- **Decided 2026-11-02: chains, cycles and forks.** The "chains need no rule" bullet above is wrong: opposite concurrent merges leave a cycle, and merges of one node into two leave a fork. Resolving a typed or stored stub id happens at read time only and writes nothing: it follows `merged-into` edges; at a cycle or a fork it refuses, listing the candidates. Both count as reappeared. Finishing is an ordinary `mg` naming the survivor, which also removes the survivor's own `merged-into` edges.
- **Decided 2026-11-02: `rmnf` of a stub id deletes the stub** (the redirect goes; the survivor is untouched), printing `removed stub @a (merged into @b); @b is unchanged`.

**3.4 Command atomicity.** One command is one operation, applied atomically everywhere. *Recommendation: keep.* URL imports (held until the owner understands the op format better; the current behaviour was made without the owner): on SQLite graphs a URL in a command's path is now fetched before the command's transaction and imported inside it, so a failed command undoes the import (one operation). On node files, and for `at`, the import is a change of its own and stays when the command fails. Either way, a later command line downloads the URL again: the node is found again by its content hash, but nothing caches the download across command lines. Within one command line a URL is fetched once.

**Drafts (2026-10-29):** [batch3-fable.md](storage-sync-drafts/batch3-fable.md) and [batch3-opus.md](storage-sync-drafts/batch3-opus.md); both checked convergence with executable models (thousands of random apply orders). They agree closely:
- `rn`, `cl`, `mv`, `cp` and `dd` keep writing removals of the observed tags plus adds; 3.1 and 3.2 stand (concurrent renames can leave two edges). Both found an inconsistency: `cl`/`cp` always add the destination edge with a fresh tag but `rn`/`mv` add it only if missing, so a concurrent removal of the destination can leave no edge; both recommend destination edges the user writes be explicit adds.
- **Forwarding in version 1** (3.3; superseded by the owner's 2026-10-30 decision above): a new action kind 6, merge `{node, into}`, meaning "these ids are one node". Merges combine by union in any direction (chains, both directions, one node into two), and each class is shown under a representative: the smallest id no merge folded away, else the smallest member. Local rows live under representatives, so queries don't change; only typed or stored ids need a lookup, and old ids keep working. `mg` writes the merge (about 40 bytes, however many edges) and at most one resolving set-data for `--keep`, and moves no edges; concurrent edits of the merged-away node land on the survivor, which copying can never get right. Folding duplicate label nodes with `mg` is one such action. Seeds, joins and snapshots must carry the merges as recorded.
- Split (2.4): a new node per other version with copies of the node's edges, and the original resolved; no format change.
- Batch 2 needs: replaces lists that may name versions of other nodes and may arrive before them (tombstones), equal contents counted as one, registers folded on merge.

Open questions (recommendations from both unless noted): destination edges as explicit adds (yes); forwarding in version 1 (yes); one node merged into two makes all three one node (yes); `--keep` as a resolving set-data (yes); split copies every incident edge (yes; Opus: also offer split outside conflicts as the manual undo of a merge); the representative rule (smallest id); creation times carried by `rn`/`mv`/`dd` (Fable: yes); `mg` across label kinds (Opus: refuse semantic into plain and plain nodes of different texts); a typed merged id accepted with a note (Opus); two system nodes fused by concurrent merges, accepted and reported (Opus); unmerge deferred.

## Batch 4: clocks

Depends on batch 2. With data conflicts shown rather than resolved (batch 2), no state depends on the clock. The clock labels and orders data versions, and makes time cuts of the history consistent.

**4.1 The clock. Decided 2026-10-22: keep the HLC and keep deferral.** Deferral is the only way to keep both properties wanted:
- consistent time cuts: if one op could have seen another, its timestamp is larger, so the ops at or before any time T never include an effect without its cause; this matters for history browsing, since history is kept forever;
- a guarantee against catastrophic damage from a misconfigured clock: a device far ahead can pull no one's clock more than `maxDrift` ahead.

Alternatives considered:
- plain wall time: loses consistent cuts;
- HLC without deferral: a bad clock drags every device's timestamps ahead;
- HLC with the receive rule capped at `now + maxDrift`: breaks cuts around ops from bad clocks.

Notes: deferral is receiver policy, not format, so it could change later without a format change. Last-writer-wins can be added for specific fields later without a format change, since "replaces" lists already order causally related versions and timestamps only break ties between concurrent ones. Joins keep waiting for drift deferrals.

**4.2 Clock-skew warnings. Decided:** keep the object-storage `Date` comparison, and show it as a notice explaining that this device's edits will be delayed on other devices by the skew.

**4.3 Format. Decided by 4.1:** keys 3 and 4 (HLC wall and counter) stay as they are.

**4.4 Times stored in the graph. Decided for now:** keep the date tree (creation times as edges under the timestamps system node) as the source of truth, and fix its performance with indexed queries. Eventually timestamps should get special handling: materialized explicitly in a typed, indexed table rather than found by matching weakly typed labels on shared nodes. That table is a materialized representation, so it can be added or changed later.
- Built from the date tree: it can be rebuilt from local state at any time, cheaply.
- Built from op timestamps (the HLC of a fact's earliest add): local edge and node rows don't record that HLC today, and adding it later requires a rebuild from the full history. Edge and node rows get a column for this (below); it is a local schema change, not a format change.
- **Decided 2026-10-22: seed operations carry original creation times.** Design to settle with the format changes:
  - Every edge and node row records the timestamp of the add that created it, in local mode too (stamped from the local clock).
  - Add actions get an optional "originally created at" field: the original add's timestamp. Seed operations always set it; ordinary adds leave it out.
  - Applying an add records the field if it is present, and otherwise the operation's own timestamp. So a fact keeps its creation time through switching to synced, re-seeding and joining.
  - The field is information about the fact, not the operation's clock, so consistent time cuts of operations are unaffected.
  - **Open:** whether importing node files migrates existing timestamps into the rows. Nodes could take their creation time from the date tree, but edges have no recorded time in node files. The owner is not yet sure whether to migrate timestamps at all. Until decided, imported facts get the import time, and the date tree stays as graph content either way.

**4.5 Joins and clock drift. *Made without the owner during the review rounds (2026-10-22); confirm or reverse.*** A join of a re-seeded remote waits for operations deferred for drift, at most 10 minutes per engine run (`SyncPolicy.joinDriftWait`). For anything else that can't apply (a newer format, a gap behind an invalid segment, missing operations, drift beyond the bound) it proceeds and records a `join incomplete` notice. Reason: a joining device refuses writes until the merge, and waiting for an upgrade or a gap could block it for weeks. Cost: a removal it re-issues may miss facts that arrive later, which then come back; this fits the keep-too-many-edges bias. Writes are allowed again once the merge commits, and the blobs the new remote lacks are uploaded afterwards as background work.

## Batch 5: devices (open)

Independent of 2 to 4.

**5.1 Publishing what each device has seen.** Each device periodically writes a small object to the bucket holding its version vector and last-active time. This feeds the device list on the sync page, retirement, and later compaction decisions. *Recommendation: yes; it is a new object type that old devices never read, so it can come with the sync page.* **Decided 2026-10-24: yes, one status object per device, written only by that device and overwritten in place.** It records the device's version vector (one highest applied seq per device id, which says exactly which operations it has, whatever segments they came in). The owner's intent for immutability is that it applies to objects holding the graph's content (segments, blobs), not to objects the sync protocol uses for its own bookkeeping.

**5.2 De-linking a device.** A device can be retired from the sync page by writing a retirement record to the bucket. What happens to edits the retired device makes afterwards, or made but had not uploaded?
- (a) They are ignored by everyone.
- (b) The device notices it is retired and rejoins as a new device, re-adding its unuploaded facts through the existing join procedure, so nothing is lost.

*Recommendation: (b).* **Decided in principle 2026-10-24: (b).** Re-seeding a lost remote (and joining one) must never happen without the user asking for it; **decided 2026-10-24: keep it as a deliberate command** (without it, facts only other devices had would be lost with the bucket). Today it is reachable only through `GraphStore.reseed`/`joinReseeded`, which nothing but tests calls; the recovery entry points are not built. Open: since the device rejoins the same bucket, renumbering its unuploaded operations under a new id (as when it takes a new identity) may be enough instead of the full join of a re-seeded remote; and the edits it uploads around the moment it is retired need a rule, because some devices may already have applied them.

**5.3 Automatic retirement.** Should devices silent for a period (for example 3 months) be retired automatically, or only by hand? Tombstone pruning does not need retirement: both compaction designs prune a tombstone once the local version vector covers its tag. *Recommendation: by hand only; show silent devices as inactive.* **Decided 2026-10-24: by hand only.** Tombstone pruning in both compaction drafts is local and needs no retirement; retirement mainly lets devices stop listing a retired device's prefix.

**5.4 Authenticity.** Anyone with the bucket credentials can write operations as any device. Should operations be signed per device? A signature can come with a new object version, as encryption will. **Deferred (owner, 2026-10-24):** the graph has a single user for now, so signing matters less than encryption.

**5.5 A newer-format segment under the device's own prefix. *Made without the owner during the review rounds (2026-10-22); confirm or reverse.*** It is taken as evidence of a copy: a valid segment of a newer format version above `uploaded_seq` under this device's id can only come from a newer program holding the same id, so the device takes a new identity. The alternative, stopping uploads until an upgrade, would hold back every edit of the device. **Confirmed 2026-10-24**, with the case documented where it arises: in practice, a whole-disk restore or VM clone on the same machine (which keeps the machine id and the inode, so the copy marker misses it) running an older program than the one that had synced.

**Design (2026-10-29):** [devices.md](storage-sync-drafts/devices.md). Each device's status object `devices/v1/<device>` (encrypted, overwritten in place) holds its version vector, name, program and a **head**: the seq through which its operations are announced. Readers apply a device's operations only through its head, and discovery lists `devices/v1/` once and lists a device's prefix only when its head moved, so listing cost no longer grows with device ids (this folds in the deferred `heads/v1` idea). The upload of a cut ends with the status write, and only then is `uploaded_seq` recorded, so it means "announced". Every status write is conditional (If-Match / If-None-Match, which R2 and S3 evaluate atomically). Retirement: the retiring device rewrites the target's status with `retired` set under If-Match, so object storage settles the race: either the retiree's latest upload was announced and the retirement includes it, or it wasn't and no reader ever applies it. A retired device stops syncing with a notice, and rejoins when the user asks by taking a new identity. Names: the macOS computer name; on iOS a user-set name until the entitlement is granted; names reach `ge` and the sync page through an engine-filled local table. Open questions with recommendations: statuses on the hot path as above, rather than per-prefix discovery with a separate retirement record and timing bounds; rejoin on request; keep a free-text program field; self-retirement uploads everything first; iOS names user-set for now; the status's salt from its content; deleting unannounced segments above a retired head later, in compaction; `ge` labels its own device "this device".

## Batch 6: evolution and blobs (open)

**6.1 Hash agility. Decided 2026-10-22: no algorithm prefix.** Data versions refer to a raw 32-byte BLAKE3 hash. Switching algorithms later means a new field or action kind, or a self-describing hash now (an algorithm prefix). *Recommendation: no prefix; a new format version would handle it.*

**6.2 Large blobs.** A blob is one object; today it is read whole into memory, and an R2 single upload is limited to 5 GB. Content-defined chunking (blobs as a manifest of chunks) would change what a data version refers to. *Recommendation: defer as a new kind; stream whole blobs instead of holding them in memory.*

**6.3 Encryption.** Will come as a new object version (`ops/v2`, `blobs/v2`). **Decided earlier.** 2026-10-24: the owner is leaning towards encryption in an early version, because the objects sit with a third-party storage provider. **Decided 2026-10-24: design it for version 1.** Two independent drafts are in progress.

**6.4 Limits (discussed 2026-10-22, open).** The 64 MiB limit means no single change larger than that is atomic across devices (roughly 300,000 to 600,000 edge actions; blobs don't count). Options: raise the limit, or add atomic groups later (a run of consecutive operations of one device marked as one change, applied together once all have arrived; older readers would apply the parts with brief partial visibility, so it can be added later as an optional field). **Decided 2026-10-22: design atomic groups now**, so that a change larger than one operation is atomic on every device. The design is in progress (two independent drafts). An operation is at most 64 MiB, a segment targets 4 MiB, and integers are below 2^63. *Recommendation: keep.* Also: state the largest segment a reader must accept (both compaction designs found this unstated).

**6.5 Unknown and invalid operations (discussed 2026-10-22).** Consequences: before an upgrade, a partly understood operation shows part of a command, and an unknown-version operation holds back its device's later edits; at the upgrade, re-applying kept operations changes the graph without a new edit. Surfacing: a more specific upgrade notice ("N changes from <device> wait for an update; M applied only partly") and a one-time notice after the upgrade naming the devices; open whether to list the affected nodes (held until later). Related: GraphKit records `upgrade needed` when a segment has a newer format, but not when a single operation of an unknown format version is deferred; should it? Unknown kinds or keys are kept and re-applied after an upgrade, an unknown version is deferred, and an invalid operation applies as empty. *Recommendation: keep.*

**6.6 Compacting operations a device cannot decode. Tentatively decided: allow; the owner will revisit after understanding compaction better.** The spec says a device never compacts an operation it could not fully decode, but also that compaction copies unknown data verbatim. Both compaction designs recommend allowing verbatim copies, including of invalid operations, since merging never interprets them. *Recommendation: allow.*

**6.7 A content-hash mismatch. *Made without the owner during the review rounds (2026-10-22); confirm or reverse.*** A segment whose content doesn't match the hash in its name is fetched once more, then treated as invalid for the rest of the engine run. This allows for damage in transit without looping forever on junk.

**6.8 Failed commands may leave unreferenced blob files. *Made without the owner during the review rounds (2026-10-22); confirm or reverse.*** The CLI briefly deleted blobs that a failed command had stored. That was removed: GraphKit doesn't re-check a blob file inside its write transaction, so the deletion could remove a blob the app was about to reference. Orphans cost only space until blob garbage collection exists. `ge` checks whether it may write before reading or fetching anything, which avoids most of them.

**6.9 An unreadable blob of the device's own data. *Made without the owner during the review rounds (2026-10-22); confirm or reverse.*** It blocks the device's uploads with an `upload blocked` notice, instead of being treated as lost. Uploading without it would lose the data on every other device while it still exists here. The notice tells the user that deleting the file lets the operations go without it.

**6.10 Pins and wants. *Made without the owner during the review rounds (2026-10-22); confirm or reverse.*** `pin_all` moved from `sync_state` to `meta`, and `blob_want.pinned` became bits: 1 = pinned singly, 2 = pinned by the rule "all", 4 = a client is waiting. Wants with bit 4 are served first, newest first.

## Atomic groups (designs ready, questions open)

Two independent designs: [groups-fable.md](storage-sync-drafts/groups-fable.md) and [groups-opus.md](storage-sync-drafts/groups-opus.md).

**Where they agree:**
- A change too big for one operation is a group: consecutive operations of one device, each at most 4 MiB, marked in a new operation key 6.
- Every change is cut at 4 MiB. The 64 MiB limit stays as a per-operation bound on decoding memory, no longer a limit on a change.
- Readers hold a group's parts until all have arrived, then apply the whole group in one transaction, so no device sees or edits on part of a change. Other processes keep reading the previous state until it commits, through WAL.
- The 1-second transaction rule cannot hold for a large change. Both make long transactions announced: a writer that outwaits the 5 s busy timeout learns that a large change is being applied, and waits with a message instead of failing. Measured on this Mac: about 1 s per 2 to 4 MiB of operations. Deleting a node with 300k edges took 4.4 s; a 1M-edge import would take about 30 s.
- A partly uploaded group keeps its parts locally until its last part is uploaded. Taking a new identity, joining and rebuilding use "the end of the last change uploaded whole" instead of `uploaded_seq`.
- Compaction is unchanged, since it copies bytes. Snapshots and version vectors always stand between changes.
- Seed writes should be groups. Both found that today's seed runs are not harmless: a join's merge re-issues unuploaded commands inside a seed run, so other devices can see half a command, and a device joining during a switch can edit a partial graph.

**Where they differ:**
- **The marker.** Fable: `continues` on every part but the last (2 bytes). Opus: `[first seq, last seq]` on every part (up to 20 bytes), self-describing and showing progress.
- **Timestamps.** Fable: one timestamp per group, so time cuts never split a change; data rows then record seq too. Opus: a clock step per part, as seed runs do today, and the group waits for drift until its largest timestamp.
- **Announcing a long transaction.** Fable: a `sync_state.applying` row. Opus: a flock on `<graph>/long-write.lock`. Opus also adds `journal_size_limit`, since the WAL grew to about 12 times the change, and a separate read connection in GraphKit, so the app can read while the engine applies.

**Open questions for the owner:**
1. One long transaction per group (both recommend), or staged visibility: shorter transactions, but a second representation of state that every query must filter. **Decided 2026-10-29: one long transaction.**
2. Writers blocked by a long apply: wait indefinitely with a message, or fail readably after a bound.
3. Cut every change at 4 MiB (both recommend), or only group changes over 64 MiB.
4. One timestamp per group, or one per part.
5. Marker: `continues` or `[first, last]`.
6. Partial groups stranded by a writer lost mid-upload: accept them until device retirement drops them, or other handling. Also: a notice for groups incomplete longer than a day; whether a join waits a bounded time for a group still uploading.
7. A size limit on changes: none, with a CLI confirmation above about 256 MiB, or a hard cap. Possibly lower the 64 MiB operation limit, now that only one huge action needs it.
8. iOS: apply big groups only in the foreground or a `BGProcessingTask`, or retry in the background after each kill.

**Combined proposal (2026-10-29):** [groups-combined.md](storage-sync-drafts/groups-combined.md). A change is one operation when it fits in 4 MiB, else a group of consecutive operations each carrying `[first seq, last seq]` (Opus's marker) and all one timestamp (Fable's); readers hold parts until all arrive and apply the change in one transaction (as decided); the version vector advances only by whole changes. Long transactions are announced through a lock file `<graph>/long-write.lock` (Opus), with `journal_size_limit`, a free-space check and a separate reading connection in GraphKit; an invalid group applies as nothing. New: under labels as nodes no action can exceed a few KiB (label text is node data), so the permanent operation limit is proposed as 4 MiB, equal to the cut. Updated for encryption, labels v3, creation times, joins and copies, compaction and retirement. Remaining questions with recommendations: writers blocked by a long write wait with a message; cut every change at 4 MiB; one timestamp per change; `[first, last]`; stranded partial groups accepted until retirement drops them, with a notice after 24 h, and a join waits for an arriving group within its 10-minute bound; no hard cap on changes, a CLI confirmation above about 256 MiB, and the operation limit 4 MiB; iOS applies large groups only in the foreground or a BGProcessingTask; the lock file only, no `sync_state.applying` row.

Problems both found in the existing spec: the 1 s rule is already broken by single 64 MiB operations; "seeing part of a seed is harmless" is false; no maximum segment size for readers; timestamp uniqueness and "validity depends only on an operation's bytes" need rewording; decision 3.4 should read "one command is one change".

## Encryption (designs ready, questions open)

Decided 2026-10-24: encryption is in version 1 (6.3). Two independent designs: [encryption-fable.md](storage-sync-drafts/encryption-fable.md) and [encryption-opus.md](storage-sync-drafts/encryption-opus.md).

**Where they agree:**
- Every object in the bucket is encrypted and authenticated: segments, blobs, snapshots, device records, key records. The provider still sees the graph id, device ids, seq ranges, object sizes, counts and timing, but no label, node id, edge, data, blob hash or device name.
- ChaCha20-Poly1305 (CryptoKit in Swift, `crypton` in Haskell, only for the shared vectors) over fixed-size chunks, with the chunk index and a last-chunk flag in the nonce, so an object can't be cut, reordered or spliced; BLAKE3 keyed and derive modes for everything else. No new Swift dependency.
- Encryption is deterministic (the per-object key comes from a keyed hash of the content), so a retried upload, a second compactor and the own-remote check meet the same bytes, and every protocol rule that relies on names and bytes keeps working.
- Blob names become a keyed hash of the blob's hash, so the provider can no longer test whether it holds a file it can guess.
- One random 32-byte graph key, held only by sync engines in the Keychain (the access group shared by the app and graph-syncd); never in the database, and `ge` never sees it. The user keeps it as a recovery code (base32 with a check), typed or scanned on a new device. No passphrase: the provider holds all the ciphertext and could guess offline, and CryptoKit has no Argon2.
- Objects in the bucket name the key they were written with; a small key object in the bucket lets a device holding the newest key read everything older.
- Rotation is forward-only: new objects use the new key and nothing old is rewritten. A device that learns the key was replaced stops uploading until the user gives it the new key; its edits wait locally.
- Losing the key on every device makes the bucket unreadable; a surviving device can re-seed under a new key, losing history.
- Always encrypted, tests included (with a fixed test key); keep the `v1` path names and discard development buckets.

**Where they differ:**
- **A flaw in the Fable draft:** its per-object key is derived from the plaintext's hash, which a reader of a segment doesn't have until it has decrypted it (blobs work, since their hash is known from the operation). The Opus design stores the salt (the keyed hash) in each object's 53-byte header, which fixes this; the merged design takes that.
- **Blob names after a rotation.** Fable names blobs with a separate name key that never changes, so a rotation renames nothing. Opus derives names from the current key, so after a rotation a blob may be uploaded again under a new name and readers try each key's name. Fable's is simpler; the merged design takes it.
- **Chunk size:** Fable 1 MiB, Opus 64 KiB. Both stream blobs; 64 KiB costs 16 bytes per 64 KiB (0.02%).
- **Padding:** Fable none; Opus pads every object to the Padmé size rule (at most 12%, about 3% from 64 KiB up). Fixed in the format either way, since encryption is deterministic.
- **One key per graph** (Fable) **or one shared key by default** (Opus).
- **Rotation records.** Fable numbers key generations, with one key object per generation; two devices rotating at once race and the loser stops until the user enters the winner's code. Opus names keys by id and writes a "superseded by" record per old key; two simultaneous rotations both stand until the user enters both keys on a device.
- Opus also proposes one bucket token per device, and a join QR code carrying the remote, graph id and key (the bucket token kept separate).

**Answers (2026-10-26):**
1. **The key travels between devices through iCloud Keychain** (a synchronizable item in the shared access group), and that may be the only way for now. The protocol must keep another way possible (a recovery code or a join code typed or scanned), since the owner would want it if the app is ever released to others.
2. **One key per graph: decided.** Rotating or re-seeding one graph never touches another; iCloud Keychain carries the keys, so their number costs the user nothing.
3. **Pad (Padmé): decided.**
4. **Include rotation**, but the owner wants to understand it better before the format is frozen.
5. **The apps may show the key, behind device authentication: decided.**
6. **One bucket token per device: decided.** Tokens are access credentials only, not encryption keys: every device decrypts with the same graph key, so nothing is encrypted more than once.
7. **No join code**; iCloud Keychain is the conveyance.

**Combined design (2026-10-29):** [encryption-combined.md](storage-sync-drafts/encryption-combined.md), with a plain-language [rotation explainer](storage-sync-drafts/encryption-rotation-explainer.md). It takes Opus's envelope (salt in the header, 64 KiB chunks, Padmé, key records, superseded-by records, "needs a key") and Fable's per-graph key and fixed name key, and uses CryptoKit only (HKDF and HMAC with SHA-256). New: one iCloud Keychain item per key (so iCloud never resolves a conflict, and after two concurrent rotations every device takes the larger key id without typing anything); one shared step that makes a key for first sync, re-seed and rotation; a re-seed always makes a new key. Two consequences of iCloud Keychain: a lost device keeps receiving new keys until it is removed from the Apple account, so the lost-device order is revoke its token, remove it from the account (or erase it), then rotate; and deleting a synced item deletes it everywhere, so key items are never deleted automatically. Unverified: removing a device from the account stopping new items reaching it, and graph-syncd reading synced items in the background without a prompt. Settled without the owner: devices re-check their Keychain for a missing key at each discovery; the key code format (`gk1-` and 55 base32 characters) is fixed now. Open questions:
1. Names after a rotation: a name key that never changes (recommended), or names from the current key.
2. Chunk size: 64 KiB (recommended) or 1 MiB.
3. A device that knows of a newer key it doesn't have yet: stop uploading (recommended), or keep using the old key.
4. Refusing old-key objects written after a rotation: no (recommended); revoking the token covers it.
5. Joining before the key has arrived: refuse with `key-not-here` (recommended), or create the store and wait.
6. Prompting once at first sync to save the key code: yes, skippable (recommended).
7. A "forget this graph's keys on every device" action: not in version 1 (recommended).

**Alternative (requested 2026-10-26): encrypt only blobs**, leaving operations, snapshots and device records in the clear: [encryption-blobs-only.md](storage-sync-drafts/encryption-blobs-only.md). **Rejected 2026-10-26: everything is encrypted**, whatever happens to labels as nodes.

**Labels as nodes (raised by the owner 2026-10-26, under consideration for its own sake: multilingual labels, labels with semantic content through the graph; it changes the edge format, so it must be settled before the freeze).** Edges labelled by nodes, whose label text is the data of a name node (`@1 -@2-> @3`, `@2 -<name>-> @4`, `@4` holding the text), so that with blobs-only encryption only structure would leak. Finding: with blobs-only as drafted, set-data actions name each blob's BLAKE3 hash and exact size in the clear, and label texts are short and guessable, so the provider could recover most labels by hashing candidate words. Hiding them needs operations to name blobs by something other than a plain content hash: a random blob id (content hashes kept only locally), or a keyed hash, which `ge` cannot compute since it never holds the key. It also exposes which edges share a label.

Requirements (owner, 2026-10-26), given to two independent design drafts (in progress):
1. A label node is an ordinary node.
2. Where a label is used semantically, many edges share one label node; at the first migration, edges with the same label text get the same label node.
3. Typing a label text in `ge`: none with that name, one is created; exactly one, it is used; several, the command refuses as ambiguous.
4. Two label nodes with one name created concurrently: leaning towards merging by hand, depending on the rest of the design. (Tags today: the app reads same-name tag nodes as one tag, and writers use the first in code point order, as the CLI's `tag` takes the first match.)
5. Multilingual labels are out of scope for the first version; the drafts sketch them only to check the design leaves room.
6. A lighter inline form for label text is acceptable if it doesn't complicate the format more than necessary; the graph behaves as though the name node has data either way.
7. Renaming a label node renames every edge using it, where the label is used semantically.
8. `favorites`, `worse`, the empty label and the date tree's labels are system label nodes whose display text comes from the program (a table from the system node to its localized string), not from a name node with data. Tag names become ordinary label nodes with names.
9. Migration: open.
10. Every label's text is stored on every device; acceptable.
11. Two tiers (later, overriding 2, 3 and 7 where they conflict): plain labels, the default, behave as labels do today (renaming one edge renames only it); semantic labels are label nodes created explicitly, shared by many edges and renamed together. (The owner mused that plain labels might be interned, perhaps already for free through content-addressed blobs; not a requirement.)

First drafts (superseded by the revision below): [labels-fable.md](storage-sync-drafts/labels-fable.md) and [labels-opus.md](storage-sync-drafts/labels-opus.md); they kept text labels as a second kind beside label nodes.

**Owner's feedback on the drafts (2026-10-27), to rethink the questions:**
- Labels of both kinds should be represented as edges somehow; perhaps a `<plain labels>` system node pointing to nodes whose data is just a string, which an edge then uses as a plain label (behaving as plain labels do). A concise way to include node data in the format without a BLAKE3-hashed blob is acceptable if it saves something.
- Naming by an edge from `@labels` (Fable's (B)): the owner wants to understand its reasoning before dismissing it.
- Special labels: the `""` that `tag` adds becomes a special system label, distinct from the text `""`; so do `favorites`, `worse` and the label used for names. The date tree stays plain for now, but gets a redesign batch of its own (much of its data is repeated in the operation history).
- Adopting semantic labels on an existing graph should work with `rn`, renaming a plain label into a semantic one like any other edit, rather than needing a separate `promote`.
- A semantic label is primarily its node id, not its name: several semantic labels may share a name ("author") with different meanings in different contexts, so a name need not pick out one label. Its meaning is defined by the clients that know that label, or by a textual description attached to the label node documenting how it is meant to be used.
- Clients find the labels they know by a table of node ids, as they find system nodes today; such labels are system nodes themselves. System nodes should be arranged in a hierarchy that makes them human-interpretable (today `system-nodes` links to each one directly, a flat list).
- Descriptions work like today's `desc` command, but the edge becomes a system label marking the description instead of the literal text `description`.
- No `""` edge is migrated: existing ones stay as they are, and new tags use the tag system label from then on.
- Answers of 2026-10-28:
  - R1. Plain label nodes created with the same text: leaning towards random ids and merging by hand; ids derived from text are disliked. Migration from node files has a single writer, and a node-file format kept in future would itself need an overhaul for the new kinds of edges.
  - R2. Plain label nodes are ordinary nodes (for example, a plain label could carry a disambiguation pointing to the different semantic labels that might be meant).
  - R3. A semantic label's name is not a plain label node: that would not be enough for multilingual labels, and would couple names to plain labels that may have other things attached.
  - R4. Existing `favorites`, `worse` and `description` edges are migrated onto their system labels (in the owner's data, probably none means anything else); `""` edges are not.
  - R5. A compact inline form applies to any small data, not only label text. Evaluate whether it is needed at all: avoid it if that costs little, but avoiding a large caching layer is reason enough to have it.
  - R6. Semantic labels are shown and matched by their name in ordinary use; where a name is ambiguous, something like `"author"@NID` could point out which; open to other syntax. The operation format should be agnostic to system nodes: they are ordinary nodes with ids that clients know, and their hierarchy is ordinary graph data.

**Revised drafts (2026-10-28):** [labels-fable-v2.md](storage-sync-drafts/labels-fable-v2.md) and [labels-opus-v2.md](storage-sync-drafts/labels-opus-v2.md).

Where they agree:
- One kind of edge: every label is a node, so an edge is three node ids; the operation format has no label kinds and knows nothing of system nodes.
- A plain label node hangs from a `plain-labels` system node and its data is its text, which never changes (setting it is refused); `rn` of an edge moves it to another plain label node, as today. A semantic label is any other node used as a label; it is its id, and is named by name nodes (`L -<name>-> N`, the text in `N`'s data), so a rename is a set-data and concurrent renames are a data conflict. Several names leave room for languages (`N -<language>-> …`).
- Plain label nodes with the same text count as one label everywhere (queries, listings, `rm`/`rn`); writers use the first by code point order or create one with a random id; a `dedup` command merges duplicates by hand; and `ge sync join --merge` matches plain labels by text, so importing one graph on two Macs and joining doesn't double every listing.
- System labels with fixed ids and display text from a table in the program: the tag label (replacing `""`), `name`, `description`, `favorites`, `worse`. The date tree stays plain, adding one plain label node per created node until its own redesign.
- Semantic labels are made explicitly (`label new author`), and adopted with `rn x/author author@L` (or `at … rn` for several).
- Syntax: a bare text matches labels of every kind by text or name; `author@N` picks out one label node (its name must match), `*@N` any node by id; `ls` shows the id only where one listing has two labels with one text.
- Inline data is needed: set-data gains an inline form for content of at most 4 KiB, used for any small data, one form per content. Without it every distinct label text would be its own blob, downloaded before anything could be listed, which is the caching layer to avoid.
- Deleting a label node that edges still use is refused unless asked to delete those edges too.
- Costs (measured): resolving the label texts of 3,000 children adds 0.1 to 10 ms, against about 1.1 s for today's `ls`, which goes to timestamps and tags; no derived label table is needed. Plain label nodes intern texts by construction.
- Migration: one plain label node per distinct text; `favorites`, `worse` and `description` edges move onto their system labels; `""` edges stay; SQLite graphs migrate in place; development buckets are discarded.
- `mg` must also move the edges a merged node labels, and node existence must count being a label, in both implementations.

Where they differ:
- **Typing system labels:** Fable writes them `<member>`, `<name>`, `<description>`, `<favorites>`, `<worse>`, angle brackets so they never collide with user text. Opus asks whether the tag label is typed `tagged` or `""`.
- **The system node hierarchy:** Opus regroups (`system-nodes` → `labels` holding `plain-labels` and `system-labels`, `tags`, `imports` holding the date tree, URLs and file hashes, `file-types`, `historical`). Fable keeps today's nodes under `system-nodes`, adds `labels` and `plain-labels`, and labels each hierarchy edge by its sink, so `ls @system-nodes` reads names with no name nodes.
- **Homonyms by design:** Opus allows several semantic labels with one name. Fable has `label new` refuse a name a semantic label already has, so homonyms arise only from concurrent creation.
- **A bare text in a construction that matches one semantic label and no plain one:** Fable uses the semantic label; Opus leaves open whether a command may create or use one in passing.
- Fable adds: one `<member>` label for every "contains" relation, or one per relation; and batch 2 should not show two concurrent versions with the same content as a conflict.

Open questions for the owner (both drafts list them with trade-offs):
1. Duplicate plain label nodes: count them as one by text (both drafts), or compare by node and merge by hand (the owner's lean). **Decided 2026-10-29: count them as one** (matched by hash), as tags already do: read together, written to one of them, never merged automatically; `mg` folds them by hand (owner: no separate dedup command). (2026-10-30: `mg` merges a plain label only into a same-text twin, reading uses through the stub.) Fable also raises ids derived from the text again: the rename objection doesn't apply to texts that never change.
2. Homonyms: may `label new` create a second semantic label with an existing name?
3. A bare text in a construction that matches only a semantic label: use it, or always mean plain.
4. Deleting a label in use: refuse unless asked (both), cascade, or leave the uses nameless.
5. Inline data: 4 KiB for any small data; must writers refuse longer label texts, and what happens to longer existing labels at import? Long-term costs (2026-10-28): inline content is in the operations, which are history kept forever, so unlike blobs it could not be garbage-collected later; every device stores all current inline data (blobs replicate partially); identical content is not shared. Keeping trimming possible: if a set-data always carries the version's hash and size, with inline content as an optional extra field, a later trimming pass (compaction rewrites segments anyway) could drop the content of superseded versions without changing what the operation means; the format would need to say now that an operation may be stored with that field dropped.
6. Bulk adoption: `rn`/`at` only, or also a `label promote` that converts every use.
7. How system labels are typed (`<member>` or names), and one "contains" label for tags, list nodes, plain labels and labels, or one each.
8. The hierarchy's shape, and whether the old flat edges from `system-nodes` go.
9. Unused plain label nodes (a typo whose edge was renamed): collect them later, or keep them.
10. Node-file graphs: import only, or still editable with plain labels.
11. Merge forwarding (3.3): it matters more now; it goes to batch 3.
12. Batch 2: collapse concurrent data versions with equal content.

Not yet specified by either draft: an edge whose plain label node's text hasn't arrived yet (another device's operation that uses the label can arrive before the creating device's operation that set the text). It should show as `*@N` and match no text until the text arrives, as a nameless label does; a construction typed meanwhile may create a second plain label node with that text, which then counts as one with the first. Label text is otherwise never fetched: writers refuse label texts above the inline limit, so text travels with the structure. **Owner (2026-10-28):** larger label texts must work, and labels must degrade gracefully, a missing text being fetched when needed as node data is; the drafters are exploring this and the gap above in a second revision.

**Second revision (2026-10-29), addenda to v2:** [labels-fable-v3.md](storage-sync-drafts/labels-fable-v3.md) and [labels-opus-v3.md](storage-sync-drafts/labels-opus-v3.md).

Where they agree:
- Every set-data carries the version's BLAKE3 hash and size; content of at most T (4 KiB) rides along inline as an optional field, which compaction may later drop for superseded versions; the format says so now, and the own-remote check ignores that field. About 34 bytes more per set-data.
- Label texts of any length work: longer than T, the text is a blob, encrypted, stored and fetched as node data is.
- A typed text is matched by its hash through the existing `data_hash` index, so a label is found, used and not duplicated even while its long text isn't downloaded; only displaying it needs the content. Plain labels with one text are the plain label nodes whose data has one hash. The join of a merged graph matches by hash too. v2's index on inline text goes.
- Inline data is still worth having: without it every tag name and every created node's date-tree label would be its own object, uploaded before each segment and downloaded one by one before a new device could list anything.
- The gap (a label whose creating operation, or whose text, hasn't arrived) degrades to the label's id: shown as `*@N` in `ge` (with a note) and a short id in the app, matching no typed text, usable by id in every command, and nothing ever waits. A construction typed meanwhile may create a second plain label node with the text, which then counts as one with the first. A label's kind and text are re-read from the current state on every read, so nothing needs repair when the text arrives. Both walk through every reader and writer, joins, rebuilds and snapshots.

Where they differ:
- **Label text blobs:** Opus pins them all automatically, so every device holds every label text once caught up. Fable fetches them when used, with no pin (pin-all covers offline use).
- **Making the gap rare:** Opus has the engine apply each pass's operations from all devices in timestamp order, so a label's creating operation is applied before any operation using it, except in rare cases (a listing race, an operation it can't read yet). Fable leaves arrival order as it is.
- **System labels a program doesn't know** (from a newer program): Opus names them by the plain label on their edge in the system-node hierarchy. Fable gives system labels fixed-id name nodes, which needs batch 2 to not treat equal concurrent versions as a conflict.
- Fable refuses `label rename` when no name node is known yet, unless `--add-name` is given.

New open questions:
13. Pin label text blobs automatically, or fetch them when used.
14. Apply received operations in timestamp order across devices to make the gap rare, or leave arrival order.
15. Queries never wait for label texts (both), or a waiting option (`ls --wait`).
16. Names of unknown system labels: a hierarchy edge, fixed-id name nodes, or ids until an upgrade.
17. `mk` on a node with labels not yet known: go ahead with a note (both), or refuse.
18. `label rename` with no known name node: refuse unless `--add-name`, or write a second name node.
19. The app's display of a label whose text is missing: a short id styled as remote data, or a placeholder.

**Answers of 2026-10-30:**
- **5 (the inline limit): 1 KiB.** Measured on the owner's `pictures` graph (node files, 111,480 distinct labels on 180,445 edges): no label is over 1 KiB; the longest are URLs of 706 to 724 bytes, 37 labels exceed 512 bytes, 153 exceed 256. Of its 25,464 data files, 1,915 are at most 1 KiB and only 5 more are at most 4 KiB.
- **13: fetch label texts on use**, no automatic pin.
- **15: no waiting by default; the opt-in that lets regex steps download missing texts and wait also covers display**, so a listing with it shows every text.
- **17: `mk` next to labels whose text isn't known goes ahead with a note.**
- **Trimming (Fable's F, Opus's N8): stated in the format now**, off in version 1: a stored operation may lack inline content (key 4), and two encodings are the same operation if equal once inline content is removed.
- 16 follows from answer 8 (hierarchy edges with plain labels of fixed ids name an unknown system label). 18 is moot: there is no `label rename`; renaming is editing a name node by hand, and a name added while the first hasn't arrived gives the label two names.
- **14 (apply order): deferred as engine work, a medium-priority concern.** Applying each sync round's downloaded operations merged by timestamp keeps every guarantee (per-device seq order, since a device's timestamps grow with its seq; the same final state, since actions are order-independent, spec line 129) and makes a label's use rarely arrive before the label. It is engine policy, not format, so it needs no decision before the freeze. Conditions when it is built: an operation that can't apply yet is skipped, not waited on (else one device's stall spreads to all); a round downloads before it applies, so a slow device's download must not hold back the rest; atomic groups still apply whole.
- **19 (the app's display of a missing text): the label's full node id** (all 12 characters, owner 2026-10-30), in secondary grey and monospaced, with a cloud symbol where the text can be fetched (a tap fetches it, as for files). (`ge` writes such a label `*@NID`, as both drafts specify.) Not the BLAKE3 hash: the node id is always known, even when only a use of the label has arrived, and it is what `*@N` takes.

Completion (owner, 2026-10-29): it may scan the labels of the node's edges, without an index on label texts; nodes rarely have more than about 1,000 edges, and larger ones may be slower. Long label texts not on the device are left out until fetched. Regex steps (owner, 2026-10-29): by default they don't download missing label texts (they skip them, saying how many); a query can ask to download the missing texts and wait for them, so that its regex steps test every label.

Questions 1 to 12 above stand, except that 5 (inline limit) now only sets where inline ends, since nothing is refused. Question 1 (duplicate plain label nodes) gains a fact: with matching by hash, an id derived from the text would be its hash, and the gap could not produce duplicates at all.

**Answers of 2026-10-29 (questions 2, 3, 4, 6 to 10):**
- **2. Homonyms: nothing blocks creating one on purpose, and there is no `label new` command.** Semantic labels are lightweight and made by hand from ordinary commands; finding and reusing them matters more than making them.
- **3. A bare text in a path that matches a semantic label uses the semantic label**, in constructions too. In queries a bare text matches every label with that text or name, of every kind, not only plain ones.
- **4. `rmnf` of a label node also removes the edges it labels.** `rmnf` is already "remove node, force", meant only when certain; no `--and-uses`, no refusal.
- **6. No `label promote`.**
- **7. No special syntax for system labels.** The member relation is common enough to need a spelling: `.` (a label written literally `.` is then written `"."`). System nodes, system labels among them, are referred to by the names they have in the system node hierarchy: the plain-labelled edges from the hierarchy's root system node, which are there for description.
- **8. Keep today's hierarchy.** Reorganizing it is worthwhile but waits until the semantically load-bearing parts are designed; the exact shape is "syntax". The hierarchy's own edges use plain labels, and the plain label nodes for those particular texts get hard-coded ids, counted as system nodes. The owner is less sure of this answer than of the others and expects to revisit it. (Opus's `system-labels` node was only a grouping node linking each system label, for browsing; it goes with the reorganization.)
- **9. Unused plain label nodes: keep them for now.**
- **10. Node-file graphs: open.** The CLI needs both label models while migrating anyway. The owner wants to see the data types first and make sure they don't duplicate much, using the existing type parameter for labels: labels on edges treated like augmentations, carrying more or less detail depending on the layer. Draft (2026-10-29): [label-types.md](storage-sync-drafts/label-types.md): one `Label a = Label {node :: NID, info :: a}`, `Label ()` at the store and the effect interface, `Label LabelInfo` (plain text by hash, semantic names, system) for matching, construction and display, resolved by a `LabelReading` effect as `getNodeWith` does for augmentations; node-file graphs keep `Text` below the interface behind one adapter with virtual ids from the text (about 150 lines, deleted with node files). Its eight open questions are in its section 4. It was briefed before answers 3 and 7, so its closed `SystemLabel` enum and reading `""` back as the tag label need checking against `.` and names from the hierarchy.

Follow-ups raised by these answers, answered 2026-10-29:
- **What makes a node a semantic label: being used as one.** Any node may label an edge, even one without a name; a label node that is not a plain label (under `plain-labels`) or a system label is semantic.
- **`text@N` is mainly for choosing a plain label explicitly** where the bare text would resolve to a semantic label (answer 3). **A construction whose bare text matches several semantic labels (homonyms) is refused as ambiguous** (2026-10-29), listing each as `text@N` to choose from.
- **Queries mostly use `*`; `.` is for constructions**, creating or naming a child as a member. Both spellings stay for now; the owner wonders whether `*` should later be the construction spelling of member, with no syntax of its own.
- **The hierarchy names are how `ge` refers to system nodes; the table stays**, since `ge` and the app both need it to create the system nodes in the first place (and the app localizes from it).
- **`*@N` is the spelling of a label by id** (2026-10-29): `text@N` with no text to check, since `@N` alone in a step is already a node test; `ls` shows it for a label whose text is missing, and it can be typed back. Its cost is that `*@N` (labelled by `N`) and `*/@N` (any edge to `N`) differ by one character; `[@N]`, `?@N`, `id:N` and `%label(@N)` were considered.
- **A plain label node is a member of `plain-labels` through an edge labelled by itself** (owner, 2026-10-30): `plain-labels -P-> P`, not `plain-labels -.-> P`. `ls @plain-labels` then lists each plain label by its own text, and finding the plain labels for a text is the ordinary path `@plain-labels/foo` (matched by hash), keyed as `import-urls` and `file-hashes` are. Rules: a node is a plain label exactly when the edge `(plain-labels, P, P)` is live (an edge `plain-labels -P-> R` with `R ≠ P` makes nothing a plain label, and writes under `@plain-labels` by path are refused as other writes into system nodes are); `mg` drops a merged plain label's membership edge rather than moving it (moving would make the survivor a plain label, as it would have with `.`); and the membership edge is not a use (an unused plain label labels only its own membership edge, and listings of a label's uses leave it out).
- **Label index (experimental, raised by the owner 2026-10-30):** a system node that finds labels by typed text, which semantic labels can be in, so a semantic label is found by name only while indexed; `plain-labels` then only marks plain labels with ordinary member edges. Drafts: [label-index-fable.md](storage-sync-drafts/label-index-fable.md) (an entry `labels -L-> L` switches on finding `L` by its own texts) and [label-index-opus.md](storage-sync-drafts/label-index-opus.md) (an entry `labels -K-> L` finds `L` by the text of the plain label `K`). **Decided 2026-10-30: Opus's shape**, an entry `labels -K-> L` keyed by a plain label `K`. **Names are for display only** (owner): finding nodes by name is what tags are for, and a name node never makes a text find its node; only an index entry does. A bare text always matches plain labels of that text; it matches a semantic or system label only through an entry. **A plain label's text can be edited** (owner, replacing "its data is its text, which never changes"): `rn`, `mv` and the like never change it (they move the edge to another plain label, as today), but editing the node's data by hand (`vi`) works and changes the text of every edge using that node. Consequences accepted (2026-10-30): editing one plain label node's text renames only the edges using that node, not its same-text twins (manual edits of label texts are for unusual cases); concurrent edits are an ordinary data conflict, and the label is found by either text meanwhile; every index entry keyed by the node follows its new text. **`mg` merges a plain label only into a plain label with the same text** (owner, 2026-10-30, replacing the same day's rules for merging plain labels): any other merge involving a plain label (different texts, or a plain label and a non-plain node) is refused, with a readable error keeping the code. Folding twins changes nothing visible but the duplicate: the survivor already has its membership edge and the same text. The survivor is the smaller id unless `--keep` names one. ~~Uses are not moved~~ (replaced 2026-11-02 under 3.3: a fold moves the twin's uses, and nothing reads through stubs): the merged twin becomes a stub (its membership edge removed, `merged-into` added). Moving uses to a label with another text is `rn`; a command suited to adopting a plain label as a semantic one may come later. Automatic folding when twins are detected: not now; it can be added later without a format change (it writes the same merge, the smaller id surviving, so concurrent detections converge). **Decided 2026-10-30: plain labels have no index entries.** The index (named `labels`) holds only semantic and system labels; a plain label stays marked by the self-labelled `plain-labels -P-> P` (the bullet above stands, not the plain `.` membership of the proposal), and a typed text finds plain labels through that membership by hash, plus whatever the index keys under it. `ls @labels` is the short list of labels made typeable. Confirmed the same day: a semantic label that is not indexed is always written `text@L` in output, so output types back; system labels get index entries, which every program writes (ensure writes) when it opens the graph; regex and `*` test every label's texts (names and keys), indexed or not. Accepted (2026-10-30): indexing with existing path forms and no new command (`mk @labels/*@L/@L`, `rm @labels/*@L` in Fable's shape); `mk` and `tag` print `created 1 plain label` instead of the membership and entry lines, which `--verbose` shows; decided with the rest of the labels work, before it is built.



**Export compliance (researched 2026-10-26).** Apple's table ("Export compliance documentation for encryption"): encryption limited to that within the Apple operating system needs no documentation in App Store Connect; an industry-standard algorithm not provided by the OS needs a French encryption declaration (only when distributed in France); a proprietary algorithm also needs a US CCATS. Both drafts derive keys and object names with the vendored BLAKE3, which is not part of the OS. **Requirement for the merged design: every cryptographic function of the encryption layer comes from CryptoKit** (ChaChaPoly; HKDF and HMAC with SHA-256 instead of BLAKE3's derive and keyed modes), so that the app's encryption is limited to the OS's. BLAKE3 stays as the content hash that names data, which is not encryption.

Problems both found in the existing spec and drafts: the own-remote check must compare decrypted operations, not bytes; compaction needs the key and re-encrypts; device records must be encrypted (they hold device names); join step 5 and the setup draft's join must read the key object first; the spec's "encrypted objects will use `ops/v2`" goes; blobs must be streamed; the lost-device procedure must start with revoking the bucket token.

## Setting up sync from `ge`, credentials, recovery commands (answered; built 2026-10-29)

Built to the answers below: `ge sync`, `--enable-sync` removed, graph-syncd as `graph-syncd.app` in the shared Keychain group, reloading on a notification, pausing one graph, the recovery procedure with progress, the Mac settings screen. Tests and builds pass unsigned; the owner still has to add an Apple ID in Xcode and build once with automatic signing (profile for `io.github.lehmacdj.graph-syncd`, Nodal's Keychain Sharing group), then try by hand: no Keychain prompt between the app and graph-syncd, `SMAppService` running the service from `Contents/Helpers`, `set-credentials` over SSH.

Draft: [setup-and-credentials.md](storage-sync-drafts/setup-and-credentials.md); nothing has been built from it. Its proposal:
- **One namespace in `ge`:** every setup action on a Mac becomes a `ge sync <command>`: install, uninstall, set-credentials, add, remove, join, status, dismiss, rebuild, reseed. `ge` hands the work to the graph-syncd executable, so the logic stays in one Swift implementation shared with the app.
- **Credentials in one shared Keychain item:** a single item in the data-protection keychain, in an access group shared by Nodal (iOS and Mac) and graph-syncd. graph-syncd becomes an app-like bundle with its own provisioning profile so that it can join the group, and `ge` asks graph-syncd to store credentials instead of touching the Keychain itself. Verified from documentation, SDK headers, a Catalyst compile check and an experiment on a temporary keychain. The no-prompt sharing between the app and graph-syncd still needs a test on a provisioned build.
- **One settings screen:** the Mac app gets the iOS settings screen, including a Recovery section.
- **Reloading without a restart:** graph-syncd rereads its configuration and credentials on a Darwin notification instead of being restarted.
- **Recovery:** pause the graph's engine, hold its lock while making the change, and the engine finishes the work when it resumes.

Answers (2026-10-25) to the draft's section 10:
1. **`ge sync <command>`: decided.**
2. **`ge --enable-sync`: decided, remove the flag**; the tests and fixture generators that use it change to another way of writing synced databases.
3. **`join --merge` of a local graph: decided, allow.**
4. **Recovery pauses just that graph: decided** (graph-syncd reloads its configuration on a notification).
5. **The whole settings screen on the Mac: decided.**
6. **Re-enter credentials: decided**; only test credentials exist so far.
7. **Recovery commands wait with progress: decided.**
8. **The service ships only with the app: decided.** This reverses the 2026-10-21 requirement that graph-syncd also install standalone: the owner always has the app installed, and `ge` may sync only while the app's service is installed. So `ge sync install`/`uninstall` and `graph-syncd install`/`uninstall` go away, and the spec's standalone install section with them, when the setup work is built (the current code still has `graph-syncd install`). Later, outside this migration: perhaps a one-shot sync run from the CLI (like rsync) without the service.
9. **graph-syncd becomes a small app bundle with its own provisioning profile: decided.**

Related behaviour already built, made without the owner during the review rounds (2026-10-22); confirm or reverse:
- **Waiting for a blob tolerates a 1-second hand-over.** When the sync service stops while a client (`ge` or the app) waits for a blob, the client waits 1 second for another engine to take over before failing with `sync-service-stopped`.
- **Probes for a running engine take the lock shared** (`LOCK_SH|LOCK_NB`), so that two probes don't make each other report a running engine.

## App (favorite, worse and tag built; answered)

Built 2026-10-22: favorite and worse put a child in a list node that the parent links to with `favorites`/`worse` (an explicit add of list node -""-> child; the list node is created with a random id if there is none); taking it out removes the child from every list node of that list. Tag works like the CLI's `tag #t x`, with the name normalized to NFC. Answered 2026-10-25 (the owner prefers "list node" to "note"):
1. The favorites and worse list nodes show as ordinary child rows. **Decided: keep showing them.**
2. Reading counts a child linked from a list node under any label (the app's behaviour before this work); writing uses `""`. **Decided: any label.**
3. Putting a child in a list requires it to be a child of the parent. **Decided:** callers only do this for a child; debug builds assert it in `SQLiteGraphRepository.set` (another device removing the link at that moment would trip it, which is rare enough for a debug-only check).
4. **Decided: trim** leading and trailing white space from tag names in the app (built).
5. Removing a tag: **decided: no dedicated flow**; deleting the edge from the tag node is enough. (The app has no edge deletion yet; `ge` does.)
6. **Decided: fix** the node-file loading hang (built): a node whose file can't be read now counts as unavailable, so a screen that can do without it is shown, and a missing child has no timestamp instead of one that never loads.

## Later batches (requested, not yet written)

- **Conflict syntax:** how `ge` refers to one version of a conflicted node, and whether a conflict is represented as a split into nodes with their own ids (from 2.3 and 2.4).
  - **Drafts (2026-10-29):** [conflicts-fable.md](storage-sync-drafts/conflicts-fable.md) and [conflicts-opus.md](storage-sync-drafts/conflicts-opus.md); each checked its register with an executable model (hundreds of random histories, every delivery order, no divergence). They agree: a data version is identified by its set-data's tag; a set-data lists the tags it replaces and kills them with the existing tombstones (so order doesn't matter and nothing needs merging); a deletion is a version with no hash; a conflict is two or more distinct contents among the live versions (equal concurrent contents are not a conflict; a reading rule, not format); resolving writes a new version replacing every live one, needing no download; keeping both is an explicit `split` that gives each other content a new random-id node with copies of the node's edges; conflicts are never represented as automatic splits; versions are named by a hash prefix as an argument to data commands (`vi`, `si`, a new `cat`, the resolve command, `split`), not in the path language; commands that touch a conflicted node's data fail listing the versions (device, time, size); `ls` marks conflicted nodes; saving from `vi` on a version resolves; a join writes differing data as concurrent versions instead of a notice; device names come from a local table the engine fills from status objects; `resolve` is taken (the path-debugging command), so the command is `choose` (Opus) or `keep` (Fable).
  - They differ: syntax `^3fa2c1` (Opus) or `p:3fa2c1`, `:3fa2c1` for the current node (Fable); the deletion written `^deleted` or `none`; Opus adds an optional origin field (device and time) so seeds, resolutions and splits keep each version's device and time, and a `deleted node kept` notice for a node deleted on one device and edited on another, which survives with no edges linking to it; key numbers (replaces at 4 and inline at 5, or replaces at 5).
  - Open questions: the syntax and the command's name; `none`/`deleted`; the origin field; what `split` copies (both recommend every incident edge); `mg` and `rmnf` on a conflicted node (refuse); the `deleted node kept` notice; join differences as conflicts (both recommend); key numbering.
- **Date tree redesign** (requested 2026-10-27): the date tree's labels stay plain under labels as nodes, but much of its data repeats what the operation history already records.
  - **Drafts (2026-10-29):** [datetree-fable.md](storage-sync-drafts/datetree-fable.md) and [datetree-opus.md](storage-sync-drafts/datetree-opus.md). Findings about today: `tag` re-dates its target and `ls` shows the latest instant with `[+k]`; `mg` moves the merged node's time edges onto the survivor; the app writes no timestamps at all, so nodes made in the app have none; the app reads whole day nodes to find one child's time; days are divided in UTC without saying so.
  - They agree: a fact's creation time is the timestamp of the add that created it (the operation's clock, or the decided optional creation-time field, set only by seeds, the node-file import and `mg`); local `edge` and `node` rows carry it, with an index; snapshots must carry it (the only other permanent part); a `%created(…)` directive expands like `%targets` (local time, `Z` for UTC, ranges) and replaces browsing the tree by day; the app gets times for every node, including ones made in the app; the node-file import converts the tree into creation times and doesn't import it; `import-dates` moves under the historical system nodes; node files keep the tree while they stay editable. Listing 3,000 children's times takes a few ms instead of tens to hundreds.
  - They differ: **what a node's time means**: Fable shows creation time (earliest), drops `[+k]`, and defines a derived modification time without showing it; Opus keeps today's meaning, where `tag` (and possibly `vi`) "touches" a node by an explicit add-node, `ls` shows the latest stamp and `[+N]` counts them. **Unknown times at import**: the import time (Fable) or `null` (Opus). **The field**: `[wall, counter]` (Fable) or `[wall, counter, device]`, also on set-data so a version keeps its batch 2.5 label through a seed (Opus). **A field later than its operation**: clamped (Fable) or invalid (Opus). **Seeds**: Opus re-adds every live tag so several stamps survive; Fable keeps one creation time per fact.
  - **Decided 2026-11-01 (owner): no date tree in the SQLite format.** Times are recorded in operations, so the graph holds no time edges. It must be possible in principle to find any timestamp from the operations; in practice SQLite caches each node's creation time and last modification time for display. Follow-up questions are being asked (2026-11-01).
  - **Answers 2026-11-02 (owner):**
    - **T1, history:** "found from the operations" need not mean every client can do it quickly at any time: every operation is kept in cold storage (object storage). Local graphs writing operations too is probably fine. Explicitly deleting operations may be acceptable, losing that history, but the original creation of every node must stay in the history so creation times remain part of it.
    - **T6, import:** a node's creation time is its earliest date-tree instant; imported edges and data get an unknown time.
    - **T7, finding by date:** `%created(…)` and `%modified(…)` with ranges, local time (`Z` for UTC), app sort orders by both, times for nodes made in the app. Ideally dates are parsed from natural language like `~/src/wiki-lsp` (`Utils/DateTimeParsing.hs`, Duckling), with shared code; a copy with a note is fine until the projects converge.
    - **T9:** node-file graphs keep writing the date tree while they stay editable.
    - **T10:** the owner leans towards the survivor of `mg` taking the earlier creation time.
    - **T2:** removals count as modifications of both endpoints (not the label). The modification time is a stored column, raised by every applied action touching the node; snapshots and seeds carry it.
    - **T3:** listings show the modification time, with a marker when it differs from the creation time (the node was not just created), replacing `[+N]`; not both times by default. Decided 2026-11-02: the marker is a dot, `2025-03-14•`.
    - **T4:** edges need no times of their own: the operation's clock is enough (owner). This replaces 4.4's edge creation times and the 2026-11-01 "copied edges keep their original creation time". The owner proposes a dedicated action that adds a time to a node, instead of an optional field on add actions, since only seeds and merges (and imports) need it. **T5:** a time later than its operation is clamped (guard accepted).
    - **Decided 2026-11-02 (owner): the operation log is the definitive copy of a graph.** Every graph keeps its operations, local graphs included; the owner keeps backups of the log; re-seeding a lost remote stops being a meaningful operation (the log is restored instead). This reverses the spec's "the materialized tables are the local truth; operations are kept only in transit". Consequences and follow-up questions are being asked (2026-11-02).
      - Answers (owner, 2026-11-02): **each device chooses** whether it keeps the full log; **blobs:** the log is definitive for metadata only, so a blob no current data value uses may be deleted and history then keeps only its hash (inline values of 1 KiB or less survive in the operations); **a backup** is a copy of the log files or a copy of the remote; **snapshots stay**, so that starting a device or rebuilding need not replay the whole history; **dropping history on purpose** (e.g. purging a deleted private file everywhere) is wanted but may be deferred, provided the frozen format can support it later (scope, owner 2026-11-02: the owner knows where every backup is and updates backups by hand, so a purge only has to reach object storage and the devices); **the local log is stored unencrypted** like the tables (no principled reason to encrypt it; the cost was asked about). A design pass rewriting the affected spec sections follows.
    - **Decided 2026-11-02: times travel in an optional field on add-node**, not a dedicated action (no new kind of fact, so no new removal rules). Open: how a seed's own clock is kept from counting (a flag on the operation, or a per-node rule under which `mg` must give "now" explicitly).
    - **Time unit:** the clock's wall time stays in milliseconds (owner, 2026-11-02).
    - **T8:** the `import-dates` node is removed completely, not moved. With the dedicated action, the import writes one time for every instant in the tree, not only the creation time.
    - **T7 update (owner, 2026-11-02):** the app needs no date parsing for now (it has no date search); it keeps the sort orders by time. The owner may later bring path expressions to the app using the Haskell implementation, which would make one shared implementation (Duckling included). Report: [date-parsing-duckling.md](storage-sync-drafts/date-parsing-duckling.md). Duckling resolves ambiguous dates to the future (`march`, `from march`, `since march` all give 2025 for a 2024-06-15 reference); `last march`, `this past march`, `from last march` give the past; a bare `2024` does not parse (`in 2024` does). Its `resolve` (`Duckling/Time/Types.hs:105`) computes past candidates but uses them only when there are no future ones, so a past preference would be a small patch to the fork.
    - **Deferred 2026-11-03 (owner):** `%created`/`%modified` parsing, Duckling and the path language in the app. If the app later uses the Haskell path language, it links the CLI's single library (no separate app library): linking from the archive already drops modules nothing reaches, while `-split-sections` does nothing on macOS (measured with GHC 9.10.3: same sections, same size). Estimated sizes, stripped: `ge` 88 MB; `ge` plus Duckling about 115 MB (about 30 MB of Duckling's packages are already in `ge`); with English-only Duckling about 100 MB.
    - **T7 (original):** exploring whether a Swift parser can share Duckling's rules, and whether a statically compiled Haskell library can be used from Swift on iOS (agent running 2026-11-02).
  - Open questions: what a node's time means (creation, creation plus touches, or also a modification time); whether `vi` touches; unknown times; the field's shape and whether set-data carries it; clamp or invalid; seeds re-adding every tag; one or two directives; an app sort by creation; keeping or dropping the converted tree.
- **Types and extensions as edges:** modelling media types and file extensions as edges, so that one file can be reached under several (from 2.2).

## Compaction and snapshot design questions (open)

**Combined proposal (2026-10-29):** [compaction-combined.md](storage-sync-drafts/compaction-combined.md), merging both drafts and updated for encryption, groups, creation times, multi-value data and retirement. Main choices: Opus's deletion rule, extended so that two compactors under different keys can't delete each other's merged segments (Fable's rule would lose a block under encryption); Opus's blocks of 16, 256 and 4,096 operations capped at 4 MiB; snapshots built from the log into a scratch database, as encrypted parts under `snapshots/v1/`, loaded only by a rebuild (joining becomes a rebuild of an empty store); Opus's single tombstone sweep. A compactor needs every input's key and re-encrypts; a rotated-out device compacts nothing. New problem found: trimming inline content breaks byte-for-byte comparison, so it adds a permanent rule that two encodings are the same operation if equal after removing consistent inline content from set-data actions (key 4 keeps that meaning in every version); trimming is allowed by the format but off in version 1. Permanent: complete history, the "same operation" rule, merged segments are ordinary segments, readers accept segments up to 64 MiB + 1 KiB, the `snapshots/` prefix. Open questions with recommendations: snapshot cadence (when the log since the newest reaches a quarter of its size, checked daily); parts, uncompressed; blocks of 16 per level; repair rebuilds from a snapshot by default; tombstone pruning now; the highest uploaded seq in the status object now, discovery from status objects later, no `heads/`; snapshots from the log; trimming stated now, off; compacting undecodable operations allowed (6.6); engines get delete rights, plus a periodic bucket copy; re-encrypting old segments after rotation as low-priority policy; shipping the reader side before any engine compacts.

There are two independent designs, [compaction-fable.md](storage-sync-drafts/compaction-fable.md) and [compaction-opus.md](storage-sync-drafts/compaction-opus.md); they will be merged into one proposal. These questions are about policy rather than the operation format:

- iOS compacts and builds snapshots in a `BGProcessingTask`, usually overnight while charging. **Decided: yes.**
- Listing cost: R2 `ListObjects` is a Class A request, with 1 million free a month and $4.50 per million after that. Three devices stay inside the free tier; about 30 device ids approach it. Listing long-silent devices less often is optional. **Deferred** until it matters; device retirement (5.2) also solves it.
- Discovery without listing (raised 2026-10-21). Instead of listing each device's folder (Class A), each device keeps a small mutable head object, for example `heads/v1/<device>`. It holds the device's last uploaded seq and the keys of its segments, and the device rewrites it after each upload. Readers fetch the heads with conditional GETs (Class B: 10 million free a month, $0.36 per million after that). A whole op log in one file does not work: objects cannot be appended to, so every upload would rewrite the log, and every reader would download all of it. Open points:
  - A head lags behind if the device crashes between uploading a segment and rewriting the head. The device fixes it at its next upload.
  - Compaction by another device deletes keys a head names. A reader that gets a 404 falls back to one listing.
  - New devices are still found by an occasional listing of `ops/v1/`.
  - The head is the only object rewritten in place, and only its own device writes it.
- Snapshot cadence: weekly, or when the log since the newest snapshot reaches a quarter of its size.
- Snapshot shape: a single object, or an index plus parts of at most 4 MiB. Compression (6.0 MB becomes 3.3 MB for the reference graph) costs a codec dependency.
- Merge block sizes (fan-in 16 or 64).
- Whether a damage-repair rebuild starts from a snapshot.
- Local tombstone pruning now or later.

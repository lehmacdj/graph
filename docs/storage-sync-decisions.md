# Storage and sync: format decisions

This is the working list of decisions to settle before the operation format in [storage-sync.md](storage-sync.md) is frozen. Until then every operation written is test data and the format may change freely. Decisions are grouped into batches; later batches build on earlier ones. Each entry records the current behaviour, the options, a recommendation, and the owner's decision once made.

Status: **decided**, **open**, or **deferred** (can be added later without breaking the format, typically as a new action kind).

## Already decided

- Hashing: BLAKE3, content-addressed blobs.
- Identity: an operation is `(device, seq)`, a tag is `(device, seq, index)`.
- Explicit re-adds always add (decided 2026-10-21): an add the user asks for writes a fresh tag even if the fact already exists, so it survives a concurrent removal that did not see it. Writes that only ensure a fact exists (system nodes, endpoints of an inserted edge) stay quiet.
- Commands change only what changes: rearranging commands (merge, rename, move, dedup) never remove and re-add a fact that stays.
- Conflicting data is shown with every version, never resolved silently by an arbitrary rule such as last-writer-wins (2026-10-21). Mechanism: a multi-value register. Each set-data lists the data versions it replaces, like Automerge's `pred`. See batch 2.
- Data and blobs are kept forever for now; this may be relaxed later.
- The complete operation history is kept forever (it may move to colder storage later).
- Automerge is not adopted; its `pred` idea and its storage ideas are borrowed. cr-sqlite was ruled out earlier.

## Batch 1: facts, adds and removals

**1.1 What an edge is. Decided:** plain set members `(source, label, sink)`, with no count and no attributes. Data about an edge is modelled with ordinary nodes. The owner is considering node-labelled edges, where a label is itself a node; that would be a separate model change.

**1.2 Label text. Decided: normalized.** Every writer converts labels to Unicode NFC before writing, and comparison is exact after that. Imported node-file labels that are not NFC change on import. The app's view-level merging of equivalent labels then becomes correct. Still to settle: whether NIDs need any rule (they are ASCII base62, so no).

**1.3 When a node exists. Decided: keep the current rule.** A node exists if it is the origin, has a live node tag, is an endpoint of a live edge, or has data. Inserting an edge tags new endpoints, so a node stays after its last edge is removed. A disconnected node may still hold data. Later: possibly garbage collection of fully disconnected nodes. A purely derived rule (a node exists only while it has edges or data) would be more elegant but is hard to manage.

**1.4 Adds and concurrent removals of edges. Decided: add wins.** If one device deletes a node while another adds an edge to it, the edge survives (and with it the node, by 1.3). How node data interacts with a concurrent delete is 2.2.

**1.5 Force removal. Decided: not now.** A removal kills only the tags its device saw. A "remove everything, including adds I did not see" action can be added later as a new action kind.

## Batch 2: node data (open)

Depends on batch 1. The multi-value register is decided; these are its details.

**2.1 Delete against a concurrent edit.** With versions that list what they replace, deleting a node's data (or the node) replaces only the versions the deleting device saw. A concurrent edit elsewhere survives as a live version, which keeps the node by 1.3. Today a delete races the edit by last-writer-wins. *Recommendation: the edit survives (add-wins, consistent with edges).*

**2.2 What a data version carries.** Today: the blob hash and its size. Options: also a media type, a file name or extension (the node-file backend and `scripts/data-to-actual-extension.py` suggest extensions matter), or nothing more, with metadata modelled as nodes and edges (consistent with 1.1). Whatever is chosen is permanent for version 1. *Recommendation: open; decide whether the app or CLI needs a type to display data.*

**2.3 How readers show a conflicted node.** The app shows every version and lets the user pick one or merge them. The CLI needs a rule for `cat`, `vi`, piping data out, and any command that reads data. For example, `cat` could print every version with a header for each, and `vi` could open the versions for merging and save a single resolution. This is not part of the format, but it shapes 2.4. *Recommendation: decide the CLI behaviour before building it.*

**2.4 Resolving a conflict.** A resolution is a set-data that replaces every version the user saw, so a version written concurrently with the resolution survives as a new conflict. Should "keep both" be possible as a lasting state, or must conflicts eventually be resolved? *Recommendation: conflicts may stay unresolved indefinitely; the app marks them.*

**2.5 Order and times of versions.** Versions are shown ordered by when they were written, with the time and the device. See batch 4 for which clock provides that.

## Batch 3: commands that rearrange facts (open)

Depends on batch 1.

**3.1 Concurrent renames of one label.** Renaming is remove plus add. If two devices rename the same edge's label to different names, both new edges exist (add-wins). *Recommendation: accept; the user sees both and removes one.*

**3.2 Concurrent moves.** These behave the same as renames. *Recommendation: accept.*

**3.3 Merging nodes and forwarding.** `mg a b` today deletes the merged-away node and copies its edges to the survivor. An edge another device concurrently adds to the merged-away node survives on that node (add-wins), so it reappears as a separate node. Option: a "merged into" action that makes readers forward the old id to the survivor, now and for later edits. It needs rules for chains and for concurrent merges in both directions. Old readers would ignore the new kind and show the merged node separately until they upgrade. **Deferred** (new action kind) unless wanted from the start.

**3.4 Command atomicity.** One command is one operation, applied atomically everywhere. *Recommendation: keep.*

## Batch 4: clocks (open)

Depends on batch 2.

**4.1 Is the HLC still needed?** Today the HLC decides last-writer-wins for data. That is its only effect on state, and it brings the `maxDrift` deferral machinery and clock-skew warnings with it. With data conflicts shown rather than resolved (batch 2), no state depends on the clock any more. Options:
- keep the HLC as an ordering and display time;
- replace it with the plain wall time at writing, used only for display, and drop deferral entirely;
- keep a Lamport counter for causal display order plus wall time.

Dropping deferral removes a large piece of the implementation and spec. *Recommendation: plain wall time for display, no deferral, unless something in batches 3 or 5 needs an order.*

## Batch 5: devices (open)

Independent of 2 to 4.

**5.1 Publishing what each device has seen.** Each device periodically writes a small object to the bucket holding its version vector and last-active time. This feeds the device list on the sync page, retirement, and later compaction decisions. *Recommendation: yes; it is a new object type that old devices never read, so it can come with the sync page.*

**5.2 De-linking a device.** A device can be retired from the sync page by writing a retirement record to the bucket. What happens to edits the retired device makes afterwards, or made but had not uploaded?
- (a) They are ignored by everyone.
- (b) The device notices it is retired and rejoins as a new device, re-adding its unuploaded facts through the existing join procedure, so nothing is lost.

*Recommendation: (b).*

**5.3 Automatic retirement.** Should devices silent for a period (for example 3 months) be retired automatically, or only by hand? Tombstone pruning does not need retirement: both compaction designs prune a tombstone once the local version vector covers its tag. *Recommendation: by hand only; show silent devices as inactive.*

**5.4 Authenticity.** Anyone with the bucket credentials can write operations as any device. Should operations be signed per device? A signature can come with a new object version, as encryption will. **Deferred.**

## Batch 6: evolution and blobs (open)

**6.1 Hash agility.** Data versions refer to a raw 32-byte BLAKE3 hash. Switching algorithms later means a new field or action kind, or a self-describing hash now (an algorithm prefix). *Recommendation: no prefix; a new format version would handle it.*

**6.2 Large blobs.** A blob is one object; today it is read whole into memory, and an R2 single upload is limited to 5 GB. Content-defined chunking (blobs as a manifest of chunks) would change what a data version refers to. *Recommendation: defer as a new kind; stream whole blobs instead of holding them in memory.*

**6.3 Encryption.** Will come as a new object version (`ops/v2`, `blobs/v2`). **Decided earlier.**

**6.4 Limits.** An operation is at most 64 MiB, a segment targets 4 MiB, and integers are below 2^63. *Recommendation: keep.* Also: state the largest segment a reader must accept (both compaction designs found this unstated).

**6.5 Unknown and invalid operations.** Unknown kinds or keys are kept and re-applied after an upgrade, an unknown version is deferred, and an invalid operation applies as empty. *Recommendation: keep.*

**6.6 Compacting operations a device cannot decode.** The spec says a device never compacts an operation it could not fully decode, but also that compaction copies unknown data verbatim. Both compaction designs recommend allowing verbatim copies, including of invalid operations, since merging never interprets them. *Recommendation: allow.*

## Compaction and snapshot design questions (open)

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

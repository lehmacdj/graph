# SQLite storage and sync: the design to build

This is the specification of the storage backend that keeps a graph's metadata in SQLite, its file contents in a content-addressed store, and several devices in step through S3-compatible object storage. It is the one place that says what to build.

None of it is built as described here. [storage-sync.md](storage-sync.md) describes the prototype that both implementations (the Haskell CLI in `cli/` and the Swift package in `Nodal/GraphKit/`) have today. No real data syncs through the prototype. The format is not frozen: until it is, every operation is test data.

## How to read this document

- **Text without a marker** is decided. The reasons are in the [decision log](storage-sync-decisions.md). New rules are written only here. If this document contradicts a decision in Part 1 of the decision log that no later answer has changed, that is a mistake in this document.
- **`[OPEN: name]`** marks text that depends on a question the owner has not answered. The text usually follows the recommended answer so that the document reads as a whole, but nobody has decided it. Each question is listed under Open questions.
- **`[AGENT CHOICE: name]`** marks something an agent chose. **The owner did not decide it** and can come back to it at any time. Only things that can change without a new format version or a migration are chosen this way. Each choice is listed under Choices made by agents, with its alternatives. It stays an agent's choice until the owner decides otherwise.
- **(permanent)** marks a rule that stored data or every reader depends on. Once the format is frozen, changing it takes a new format version. A rule can be both permanent and open.

A marker covers the sentence or bullet it ends.

**What has been checked.** Two independent agents compared this document with its sources, and the differences they found are fixed or listed as open questions:

- Each rule they found in Part 1 of the decision log was compared with this document in writing, by one agent. The drafts' specification text was compared too, some of it less closely. So were the conflicts, `mg`, rename and move, labels, label types and date tree drafts, and the parts of the setup draft that still apply.
- What was still open when this document was written was compared with the lists below, row by row. Each item is an open question or an agent choice here, or was answered or became moot.
- Not done: checking every new open question against its sources. Check a question's sources before asking it.
- Nothing here was checked against provider documentation or SDK headers, and only a few facts were checked against the code.

The design drafts must stay readable, because the open questions and agent choices link to them for their full options.

## Data model

### Scope

- Single user, several devices. There are no permissions for several users, and no sharing.
- All structure and metadata replicate to every device, as state. The history replicates to object storage and to the devices that keep the full log, which is a setting of each device (see Local database).
- Blob contents are partial: a device downloads a blob when it is needed, or on request for offline use (see Blobs).
- Everything in object storage is encrypted and authenticated (see Encryption). The local database with its log, the local blob files and log exports are not encrypted by the protocol.
- There is no embedded graph database and no off-the-shelf sync engine. None has a change feed that fits, and the sync engines assume a canonical server database.
- Signing operations per device is left for later. A signature can come with a new object version.

### The graph and its log

A graph is a set of nodes and a set of edges `(source, label, sink)`. Source, label and sink are all node ids. An edge is a plain set member, with no count and no attributes: data about an edge is modelled with ordinary nodes. A node may have data, which is bytes of any length.

**The operation log is the definitive copy of a graph.** A graph is the set of its operations, and every graph keeps its log, local graphs included. Each device materializes the operations it has applied into SQLite tables for reading. The tables are a function of those operations and can be rebuilt from them (see Rebuilding and recovery).

Object storage holds the complete log of a synced graph. A device with a complete log holds a complete copy, and a log export is a plaintext copy.

The log is the definitive copy of metadata only. It names each content by hash and size, and may carry small content inline, but blob contents are not part of it. The complete history of operations is kept. It may move to colder storage (see Compaction and snapshots). Blobs are kept forever for now (see Blobs).

Each edge is stored locally as one triple, however many tags it has. The incoming edges of a node come from an index on the sink, not from a second copy, so there are no two records of an edge that could disagree.

Schema validation is eventual. For example, a node reached through `tags` may lack the expected shape. Such a violation is reported, and never used to refuse a write that came from another device.

### Labels are nodes

Every label is a node, and any node may label an edge. The operation format has no label kinds and knows nothing of system nodes: plain, semantic and system labels are told apart by ordinary graph data and by the node ids that programs know (see Labels and system nodes). System nodes are ordinary nodes, and their hierarchy is ordinary graph data.

A label's text is ordinary node data, not part of the edge. Every label's text is stored on every device when it travels inline; a longer text is a blob, fetched when it is used.

### Comparing ids and text

Node ids, and texts whose content is present, are compared exactly, as sequences of code points (equivalently, as UTF-8 bytes). Implementations must not use comparisons that apply canonical equivalence. Swift's `String ==` and `Hashable` do, so compare `unicodeScalars` or `utf8` instead. Text must be bound to SQLite with its explicit byte length.

Label text is normalized when it is written, and a typed label text is matched by its hash (see Merge semantics: Label text and twins). Node ids need no normalization rule, since they are ASCII. [OPEN: nid-normalization]

## Identifiers and clocks

### Identifiers

**Node id, or NID:** 12 base62 characters (`0`–`9`, `A`–`Z`, `a`–`z`), compared exactly. The origin is `000000000000`. Every node field of an operation (node, source, label, sink) must be a NID **(permanent)**.

**System nodes** have fixed ids that programs know, in a table in each implementation. They include:

- the nodes of the system hierarchy, and the index nodes `plain-labels` and `labels`;
- the system labels: member (the tag label), `name`, `description`, `favorites`, `worse` and `merged-into`;
- the plain labels that spell the hierarchy's own texts;
- one scheme node of `import-urls` (such as `https`) for each scheme the program knows.

Labels and system nodes says what each one means. These existing ids stay the same:

| System node | NID |
|---|---|
| origin | `000000000000` |
| `system-nodes` | `0daCJjMrQel8` |
| `tags` | `pbYxBO6fzBQV` |
| `import-urls` | `a0fVkm0kR7KE` |
| `historical-special-nodes` | `3JJvxFUHGAA1` |
| `sequence-ids` | `VEfLhuTgZ88Z` |
| `file-extensions` | `zsBuPkn5mh8F` |
| `mime-types` | `927u9Xyky2pC` |

The ids of the other system nodes, including all the system labels, are not assigned yet. They must be assigned once, and be the same in every program. [OPEN: system-node-table]

Every other new node gets a random id, plain label nodes included. No command creates a node with an id that the user chose or that was derived from text.

**Device id (permanent):** 16 random bytes, generated once for each database copy and stored in the database. All programs on one device that open the same database share its device id: on a Mac, the CLI, the sync service and the app. The iOS app has its own.

A device id identifies one sequence of operations, so no two databases may ever write under the same device id (see Copies and device identity). This binds local graphs too, since their operations are kept and may be uploaded later.

**Graph id (permanent):** 16 random bytes, generated when the graph is created. [OPEN: graph-id-size] It names the graph's prefix in object storage. Together with the key records (see Encryption), it guards against syncing a database with another graph's remote.

**No operation names its graph (permanent).** No field of an operation or an action holds a graph id, so the logs of two graphs can be united. Segments, snapshots and statuses do name their graph, and an upload writes them for the remote it uploads to.

A graph keeps its id for good. A restore keeps it, a new key is a new key record under the same id, and no command changes the id that a synced graph uses. A database takes another id in only one case: when it merges into another graph, it takes that graph's id. A copy of a database keeps the graph id; only its device id changes.

**Operation id (permanent):** `(device, seq)`. The seq is a counter for each device that starts at 1 and has no gaps. Operations of one device are applied in seq order, so one integer says what has been applied from it. The set of everything a device has applied is its **version vector**: for each device id, the highest seq applied. An entry always stands at the end of a change (see Changes and groups).

**Tag (permanent):** `(device, seq, index)`, where `index` is the position of an action in its operation's action array, counted from 0. A tag identifies the fact that an add action or a set-data action creates: an add of an edge, an add of a node, or a data version.

### Integers

Every unsigned integer of format version 1 is below 2^63, so that it fits SQLite's signed 64-bit `INTEGER` exactly **(permanent)**. [OPEN: integer-and-segment-limits] This covers seqs, wall times, sizes, action kinds, action indexes and segment ranges. An operation or segment with a larger value is invalid. [OPEN: integer-and-segment-limits]

The seq is in `1 ..< 2^63` in every format version **(permanent)**. [OPEN: integer-and-segment-limits] An operation whose seq is out of this range has no identity (see Operations: Decoding). [OPEN: integer-and-segment-limits]

The clock's counter is below 2^32 **(permanent)**.

### The hybrid logical clock

Every operation carries a timestamp `(wall, counter)` from a hybrid logical clock (HLC) **(permanent)**. `wall` is milliseconds since the Unix epoch, and `counter` is a 32-bit unsigned integer. Timestamps compare by `(wall, counter, device)`, with the device bytes compared lexicographically.

A change is one local event of the clock, however many operations it is written as, and all of them carry its timestamp **(permanent)**. [OPEN: change-timestamps] This makes the order total over changes. A device never gives two changes one timestamp, so two operations of one device with one timestamp are parts of one group, ordered by seq. [OPEN: change-timestamps]

The clock state `(wall, counter)` is stored in the database. It advances in the same transaction that writes the change, so two programs that share a database cannot hand out the same timestamp. This holds in local graphs too.

- **Local event**, with `now` the physical clock: if `now > wall` the new state is `(now, 0)`, otherwise `(wall, counter + 1)`. If the counter would overflow, it is `(wall + 1, 0)` instead. The clock advances once for each change. [OPEN: change-timestamps]
- **Receiving** a remote timestamp `(rw, rc)`: if `rw > now + maxDrift`, the change is deferred. Otherwise the new state is the largest of `(now, 0)`, `(wall, counter + 1)` and `(rw, rc + 1)`, with the same overflow rule for each. A reader applies this rule, and judges drift, once for each change. [OPEN: change-timestamps]

An invalid change is neither judged for drift nor used to advance the clock, since its timestamp cannot be trusted.

### What the clock is for

The clock guarantees that a change that could have seen another has a larger timestamp. It also keeps the timestamps of the changes a device applies within `maxDrift` of that device's real time.

No state of edges, node existence or data depends on the clock. It labels and orders data versions, gives nodes their times, and makes cuts of the history consistent.

**Cuts of the history (permanent).** A cut at a time `T` holds the changes whose timestamp is at or before `T`. It never holds part of a change. [OPEN: change-timestamps] It never holds an effect without its cause, because a change that could have seen another has the larger timestamp. The times that add-node actions carry are information about nodes and don't affect cuts.

### Drift

**`maxDrift`** is 60 seconds. It is the receiver's policy, not part of any stored format, and can change without a migration.

A change too far ahead of the receiver's clock is deferred whole, never dropped. It waits until the known time `wall − maxDrift`, when the device wakes to apply it, with no polling. Later changes of the same device wait behind it.

A device must not apply a change that is too far ahead without advancing its clock. Its next edit could then get a smaller timestamp than a change it had seen, and a cut of the history could hold the edit without its cause. Capping the clock at `now + maxDrift` when receiving would break cuts in the same way.

The bound is small for these reasons:

- Without a bound, one device with a clock set far in the future would pull every device's clock there for good, and the wall time of every later timestamp would mean nothing.
- A larger bound lets one fast device push every device's timestamps ahead by up to the bound. That is recorded for good, and distorts the labels of data versions, node times and cuts by time on every device.
- A smaller bound only delays changes: one stamped `d` ahead of the receiver's clock waits for `d − maxDrift`. The delay grows smoothly with the skew.

The skew that counts is between two devices, so a receiver whose clock is slow defers the changes of correct devices. A device whose clock ran fast keeps stamping ahead after its clock is corrected, because its clock never goes back. Those changes wait until real time reaches them.

Skew also spreads. A correct device that applied a change from a fast device stamps its own next changes at the fast device's time, so receivers with slower clocks defer those too. Once the bad device's own changes are deferred, this delay is at most the bound.

The engine records the offset between its clock and the `Date` header of object-storage responses, in `sync_state.clock_offset_ms`. The engine and the CLI warn when the offset exceeds half of `maxDrift`. The warning is a notice which explains that this device's edits will be delayed on other devices by the skew. The service also reports the number of deferred operations. The offset is only reported. It is never used to stamp or judge operations.

## Operations

An **operation** is one entry of the log. It holds an ordered list of **actions**, each of which adds or removes a fact, or sets a node's data. A **change** is everything that one command or app action changed. It is written as one operation, or as several when it does not fit in one (see Changes and groups).

### Encoding

Operations are CBOR (RFC 8949). Version 1 uses only these types **(permanent)**: [OPEN: operation-encoding]

- unsigned integers, byte strings and text strings;
- arrays, and maps whose keys are unsigned integers;
- `null`;
- `true`, as the value of the import flag and nowhere else. [OPEN: import-flag-value]

Encoders use the deterministic encoding of RFC 8949 section 4.2.1: shortest form, definite lengths, and unique map keys in ascending bytewise order of their encodings. Both implementations therefore produce identical bytes for the same operation, and shared test vectors pin this.

Encoders produce only version-1 types and this encoding. A disagreement between implementations then shows up as an error, not as two encodings of one operation.

### Decoding

Decoding has two phases, so that a future version can use types that version 1 does not **(permanent)**. [OPEN: operation-encoding]

1. **Well-formed CBOR.** The bytes must be one CBOR item in the deterministic encoding of RFC 8949 section 4.2.1, of any CBOR type. That means definite lengths, arguments in shortest form, map keys sorted bytewise and unique, valid UTF-8, no trailing bytes, and nesting within the limit below. Bytes that fail this are invalid.
2. **Version and fields.** The reader reads the permanent keys first, and then, if it knows the format version, the other fields.

**Depth.** An item may be nested at most 16 levels deep. Depth counts arrays, maps and tags. Map keys and values, array elements and tagged items are one level inside their container, and scalars add no level. So 16 nested arrays around an integer are allowed, and 17 nested arrays are not. A version-1 operation nests five levels.

**Floats.** Whether a float has a shorter form is decided without converting a NaN, since hardware conversion quiets a signalling NaN. A NaN has a shorter form when the mantissa bits that the shorter width drops are all zero: 29 bits from float64 to float32, and 13 from float32 to float16. The shorter form keeps its sign and the remaining payload bits. Any other float has a shorter form when it converts to the shorter width and back to the same value.

**The permanent keys.** In every format version, an operation is a map with these three keys: [OPEN: operation-encoding]

| Key | Field | Type |
|---|---|---|
| 0 | format version | uint |
| 1 | device | bytes(16) |
| 2 | seq, in `1 ..< 2^63` | uint |

An operation in which these three cannot be read this way has **no identity**, and the segment that holds it is invalid (see Object storage). This includes bytes that fail phase 1, which have no identity either. An operation of another format version is not read beyond these three keys (see Unknown and invalid operations).

In a version-1 operation, every known field must have the type and meet the conditions stated below, and every field that is not optional must be present. Otherwise the operation is invalid. An action kind must be a uint below 2^63, of any action, known or not. A value under an unknown key may have any type. A map key that is not an unsigned integer, in the operation or in an action, is a key the reader does not know.

### The operation map

Format version 1 **(permanent)**: [OPEN: operation-encoding]

| Key | Field | Type |
|---|---|---|
| 0 | format version: `1` | uint |
| 1 | device | bytes(16) |
| 2 | seq | uint |
| 3 | clock: wall | uint |
| 4 | clock: counter, below 2^32 | uint |
| 5 | actions | array of action |
| 6 | group: `[first seq, last seq]` of the group this operation is part of; absent when the operation is a whole change [OPEN: group-marker] | array of two uints |
| 7 | import flag: `true`, or absent [OPEN: import-flag-key] [OPEN: import-flag-value] | `true` |

- Key 6 is valid only when `first < last` and `first ≤ seq ≤ last`. [OPEN: group-marker] Changes and groups says what it means.
- An operation with no actions is valid. Writers don't write one.
- Actions apply in array order, so an action may remove a tag that an earlier action of the same operation added.
- No field names a graph (see Identifiers and clocks: Identifiers).
- No field holds a device's name, so a renamed device shows its new name on every version it ever wrote. [OPEN: names-not-in-operations]

### The import flag

The import flag says that the operation's clock counts for no node's times. Those times come only from the time fields of the operation's add-node actions. A node that the operation touches without such a field gets no time from it.

Only the import of node files sets it. `mg` does not. The flag is read for each operation on its own. A writer sets it on every part of a change that it marks, but the parts need not agree for a group to be valid: the flag only decides which node times each part gives.

The operation's timestamp still orders the change, defers it and places it in cuts of the history.

### Actions

An action is a map whose key 0 is its kind **(permanent)**: [OPEN: operation-encoding]

| Kind | Action | Fields |
|---|---|---|
| 0 | reserved | never written in version 1 |
| 1 | add edge | 1: source (NID), 2: label (NID), 3: sink (NID) |
| 2 | remove edge | 1: source (NID), 2: label (NID), 3: sink (NID), 4: removed tags (array of tag) |
| 3 | add node | 1: node (NID), and optionally a time (see Add node) |
| 4 | remove node | 1: node (NID), 4: removed tags (array of tag) |
| 5 | set data | 1: node (NID); 2: content hash (bytes(32)), or `null` for a deletion; 3: size in bytes (uint); 4: inline content (bytes), optional; 5: replaces (array of tag); 6: origin, optional [OPEN: set-data-keys] [OPEN: origin-field] |

NIDs are text strings. [OPEN: operation-encoding]

**Kind 0 is reserved (permanent).** No version-1 program writes an action of kind 0, and version 1 gives it no meaning. A version-1 reader treats it as a kind that it doesn't know.

#### Tags and lists of tags

A tag is encoded as `[device (bytes(16)), seq (uint), index (uint)]` **(permanent)**. [OPEN: operation-encoding] A list of tags is sorted ascending by (device bytes, seq, index), with no duplicates **(permanent)**. [OPEN: operation-encoding] It may be empty. A list that is not sorted, or has a duplicate, makes its operation invalid. [OPEN: operation-encoding]

Removed tags and replaces lists may name tags and data versions that have not arrived yet, or that never appear **(permanent)**.

A replaces list may also name data versions of other nodes **(permanent)**. [OPEN: replaces-other-nodes] This is tolerated, but no writer does it. Such a list can kill any tag, and it does not touch the other nodes for node times or for the checks after a deletion. [OPEN: replaces-other-nodes]

#### Add node

An add-node may carry the node's creation time in an optional field. It is for a writer that knows that the node is older than the operation. No other action carries the creation time of its fact.

The key number of this field and its shape are not settled. The shape is `[wall, counter]` or `[wall, counter, device]`, and the rule for a malformed value depends on it. [OPEN: add-node-time-shape]

A time later than its operation's timestamp is valid. Readers clamp it to that timestamp. It never makes the operation invalid, so a wrong time can't erase an operation's other effects.

The writers of this field are the node-file import (see Imports, types and migration) and `mg` (see Commands that rearrange facts).

#### Set data

A set-data writes one **data version** of its node. A **content** is either the bytes named by a hash, or a deletion. A `null` hash is a deletion, which is a version like any other.

- **Hash and size.** The hash is the BLAKE3 hash of the content. It is a raw 32-byte hash with no prefix that names an algorithm **(permanent)**. Changing the algorithm later means a new format version, with a new field or action kind. Key 3 is present exactly when key 2 is a hash **(permanent)**. [OPEN: operation-encoding] A version carries no media type or file extension, which are modelled as edges (see Imports, types and migration).
- **Inline content** is optional. When present, its BLAKE3 hash must be key 2 and its length must be key 3, or the action is invalid and so is its operation **(permanent)**. With a `null` hash it is therefore invalid. It may be of any size, bounded in practice by the operation limit. It is key 4. [OPEN: set-data-keys]
- **Replaces** lists the tags of the versions that this version replaces. It is key 5. [OPEN: set-data-keys] It is always present, and empty when there are none, so that each set-data has one encoding. [OPEN: replaces-always-present]
- **Origin** is `[device (bytes(16)), wall (uint), counter (uint, below 2^32)]`, at key 6. [OPEN: origin-field] [OPEN: set-data-keys] It says that this version restates a version that `device` first wrote at `(wall, counter)`. It only labels the version, and changes nothing about how the action applies. [OPEN: origin-field] A writer sets it when it restates an existing version: when a conflict is resolved by choosing a version, and in `split`. [OPEN: origin-field] The value is the origin of the restated version if it has one, otherwise the device of its tag and the timestamp of its operation. If several current versions have the chosen content, the earliest of these labels is used. [OPEN: origin-field]

**When content travels inline:**

- A set-data with key 4 needs no blob.
- A set-data of a current version without key 4 promises that the version's blob is in the bucket **(permanent)**. A writer that writes a set-data without key 4 uploads the blob first, whatever its size. So does a program that removes key 4 from a stored operation whose version is still current. Blobs says how this works when an upload is pending or a blob is lost.
- Writers include key 4 for content of at most 1 KiB (1,024 bytes). This is a convention of writers, not part of the format. It also holds for copies by hash: `mg`, `sd p`, `swd p` and `split` take the content from the source's `data.inline` column, so they still read no blob.
- A writer refers to a hash only when it holds the blob, or when the hash is current. Version-1 writers must follow this already, so that `ge blob gc` can be added later (see Blobs).

Small values travel inline because every label's text is node data. Without inline content, each short text would be an object of its own, and a new device could list nothing before it had downloaded them one by one.

### Limits

- An operation is at most 4 MiB (4,194,304 bytes) encoded **(permanent)**. [OPEN: operation-limit] A larger version-1 operation is invalid. [OPEN: operation-limit] Writers cut changes at the same size. [OPEN: operation-limit]
- Whether the limit also binds operations of later format versions is not settled. This text applies it to version 1 only, since a reader reads only the permanent keys of other versions. [OPEN: operation-limit-scope]
- A segment targets 4 MiB. [OPEN: integer-and-segment-limits] Object storage states the largest segment a reader must accept, which follows from the operation limit. [OPEN: operation-limit]
- A removal whose list of tags would not fit in one operation is written as several removals of the same fact in the same change, each listing a disjoint run of the tags.
- The one action that can't be divided is a set-data, whose replaces list lists every version current on the writer. A list of more than 4 MiB needs more than about 100,000 concurrent versions of one node. A set-data that cannot fit is refused with a readable error that keeps the code. [OPEN: operation-limit]

No other change is refused for its size.

### Forms of an operation

A stored operation may lack inline content without changing its meaning. The rules below say which forms an operation can have and when two encodings are the same operation.

**Trimmed form (permanent).** The **trimmed form** of a set-data action that carries inline content consistent with it is that action with key 4 removed. Consistent means that the content's BLAKE3 hash is key 2 and its length is key 3, as validity requires. Every other action is its own trimmed form. [OPEN: inconsistent-inline-comparison]

Removing a map entry from a deterministic encoding only removes its bytes and lowers the count in the map's header. So the trimmed form is a function of the bytes.

**More reduced (permanent).** A form `a` of an action is **at least as reduced** as a form `b` when `a = b`, or when `a` is the trimmed form of `b`. So the original comes before the trimmed form. [OPEN: trimmed-is-more-reduced]

**The same operation (permanent).** Two encodings of one `(device, seq)` are **the same operation** when all of these hold:

- their operation maps are equal outside key 5;
- their action arrays have equal length;
- at each index, the two actions are equal, or one is the trimmed form of the other.

Different indexes may differ in different directions. One encoding is **at least as reduced** as the other when its action is at least as reduced at every index. [OPEN: trimmed-is-more-reduced]

Two encodings in which this rule can't be read (key 5 is not an array, or one of its elements is not a map) are the same operation only when their bytes are equal.

Every comparison of operations of one `(device, seq)` uses this rule, after decrypting. This covers the own-remote check, compaction, unions, restores, backfill, and readers that meet two segments holding one seq.

The rule is read in operations of every format version. So these facts are permanent for every version: key 5 is the array of actions, each action is a map whose key 0 is its kind, and key 4 of kind 5 is inline content consistent with keys 2 and 3 **(permanent)**. [OPEN: undecodable-operations] [OPEN: set-data-keys]

**Example.** A set-data of 40 bytes of text has two forms: the original with key 4, and the trimmed form without it. A device that holds the original and receives the trimmed form trims its own copy, finds the two equal, and so knows that they are one action.

**Keep the most reduced form (permanent).** The **most reduced form** of a set of encodings of the same operation has, at each index, the most reduced action among them. It is the same operation as each of them. A device that holds two encodings of the same operation keeps, uploads and merges their most reduced form. This applies to its `op` row, to a merged segment, to a restore and to a union. [OPEN: trimmed-is-more-reduced]

**Received operations are not re-encoded.** A device keeps and passes on a received operation as its bytes, so fields and action kinds that newer programs added survive passing through older devices. The one exception is replacing it with a more reduced form. The only other re-encoding is of a device's own unannounced operations when it takes a new identity, since no other device has seen those bytes (see Copies and device identity).

**Bytes are not identity (permanent).** Nothing authenticates or names an operation by a hash of its bytes, except the segments and snapshots that hold it, which are rewritten.

**Trimming** is stated in the format from version 1 on, but no version-1 program does it, so the policy can change without a new format version. Compaction and snapshots says when it would be allowed. Only a valid operation that the program fully decodes may be trimmed, so trimming never changes an operation's validity. Removing key 4 from a version that is still current is not trimming, and needs the blob in the bucket first (see Set data).

## Changes and groups

### What one change is

A change is everything that a single command or app action changed, made in one local transaction. It is written as one operation or, when it does not fit in one, as a group. Every device applies a change whole, in one transaction, so no device sees part of a change or bases an edit on part of one.

One command is one change. [OPEN: one-command-one-change] Commands that run other commands make one change for each command they run:

- Each command of a `;` sequence is its own change. [OPEN: one-command-one-change]
- `at p cmd` runs `cmd` at each target of `p`, as a change of its own for each target. [OPEN: one-command-one-change]
- A URL import belongs to the change of the command that names the URL. Inside `at`, each target's import belongs to that target's change. So a failed command leaves nothing in the log. The downloaded blob may stay in the local blob store without an operation.

### Groups

A **group** is a run of at least two consecutive operations of one device, seqs `first` through `last`, that together are one change. Each of them is a **part** and carries `[first, last]` in key 6 **(permanent)**. [OPEN: groups-design-base] [OPEN: group-marker] An operation that is a whole change carries no key 6 **(permanent)**. [OPEN: groups-design-base] [OPEN: group-marker]

Every part carries the change's timestamp in keys 3 and 4, the same in every part **(permanent)**. [OPEN: change-timestamps]

A reader holds a group's parts until all of them have arrived, and then applies the whole group in one transaction. [OPEN: groups-design-base] Writing and applying changes says how.

### Writing a group

- All parts of a group are written in the change's one local transaction.
- The change's actions, in the order the change makes them, are cut greedily into parts. Each part takes the next actions for as long as its encoding, key 6 included, stays within 4 MiB. [OPEN: operation-limit]
- A writer cuts before it knows the change's last seq. Key 6 takes 4 to 20 bytes, depending on the two seqs, so the writer counts 20 bytes for it when it measures a part. The parts can be encoded only once the last seq is known, which is at commit. [OPEN: group-marker]
- Implementations need not cut at the same places, and a reader must not assume where the cuts are.

A change's actions apply in order: its operations in seq order, and the actions of each operation in array order. So a part may remove a tag that an earlier part added, and a set-data in a later part may replace a version that an earlier part set. A tag refers to the operation that holds its action, not to the group.

### Where changes start and end

A device's operations divide into changes from seq 1 on. The division depends only on their bytes, so every reader agrees on it **(permanent)**. [OPEN: groups-design-base] The next change starts right after the one before it ends.

The change that starts at seq `b` is found like this **(permanent)**: [OPEN: groups-design-base]

- **Operation `b` is valid and carries `[b, l]`.** Take the run of operations from `b` on that are valid and carry exactly `[b, l]` and the timestamp of operation `b`, up to `l` at most. If the run reaches `l`, it is a **valid group**, and the change ends at `l`. If it stops at some `m < l`, operations `b` through `m` are an **invalid group**, and the change ends at `m`. [OPEN: group-wrong-last] [OPEN: group-marker] [OPEN: change-timestamps]
- **Otherwise**, operation `b` alone is the change. It is an ordinary operation, an invalid operation or a stray part. [OPEN: group-marker]

A **stray part** is an operation that carries key 6 with a `first` other than its own seq and stands where a change starts. It is a change by itself, and it applies as if it had no actions **(permanent)**. [OPEN: group-marker] No part of a group ever applies without the rest, even when parts reach the bucket in some way that the protocol does not allow.

An invalid group applies as if none of its operations had any actions **(permanent)**. [OPEN: groups-design-base] The version vector advances to its end, each of its operations counts as an invalid operation, and the clock does not move. [OPEN: group-wrong-last] Applying nothing is invisible, so these rules need no atomicity. They make every reader treat bad bytes alike.

A run that has not reached `l` is known to have stopped only when the reader has the operation after it. Until then the reader waits, at most until the device's next operation arrives. It also waits while it can't tell whether the next operation continues the run, because that operation is of an unknown format version, is in a segment whose key the reader lacks, or has the run's marker and timestamp but an action kind or map key that the reader doesn't know. [OPEN: group-wrong-last]

**Example.** A device's operations 7 to 12 are these:

| Seq | What it carries |
|---|---|
| 7 | no key 6 |
| 8, 9, 10 | `[8, 10]` each, and one timestamp |
| 11 | `[11, 12]` |
| 12 | damaged: text in key 6 instead of an array of two seqs |

- Operation 7 is a change by itself, and 8 to 10 are a valid group that applies together. [OPEN: group-marker]
- Operation 11 starts a group, but its run stops at 11 because 12 is invalid. So 11 applies as nothing. Then 12 is a change by itself, and applies as nothing because it is invalid. [OPEN: group-wrong-last] [OPEN: group-marker]
- If 11 were the damaged one and 12 carried `[11, 12]` intact, 11 would be a change by itself and apply as nothing. Then 12 would be a stray part and also apply as nothing. [OPEN: group-marker]
- If a buggy writer wrote 8 and 9 with `[8, 12]` and then three ordinary changes at 10, 11 and 12, only 8 and 9 would apply as nothing. The other three would apply normally, whatever the stated last seq was. [OPEN: group-wrong-last]

### Where version vectors and heads stand

A version vector entry only ever stands at the end of a change of its device: in the local database, in a snapshot and in a status. [OPEN: groups-design-base]

**A head never splits a change (permanent).** A device announces only at the end of a change, and every head written for another device, by a restore or a union, stands at the end of a whole change.

A reader that finds that the change it would apply next reaches beyond the device's head holds what it has, applies nothing of it, and waits for the head to move, as for a gap. [OPEN: groups-design-base]

### Forms and unknown parts

- The trimmed form of a part is the same operation as the part. Trimming changes nothing outside key 5, and not the number of actions, so it never moves the end of a change or makes a group valid or invalid. A reader applies a group from whatever form of each part it holds.
- A part that waits for an upgrade holds back its whole change and every later operation of its device. That is a part of an unknown format version, or with an action kind or map key that the reader doesn't know (see Unknown and invalid operations).
- A part in a segment sealed with a key the reader doesn't hold holds back the same operations, until the key arrives.

## Unknown and invalid operations

### How a reader classifies an operation

The first row that fits decides:

| What the reader finds | What happens |
|---|---|
| no identity | the segment that holds it is invalid |
| a format version it doesn't know | it waits for an upgrade |
| version 1, with an action kind or map key it doesn't know, in the operation or in an action | it waits for an upgrade [OPEN: invalid-and-unknown] |
| version 1, and anything else is wrong | it is invalid, and applies as nothing |
| version 1, and nothing is wrong | it is valid |

An operation that has both an unknown kind or key and a known field that breaks a rule waits for an upgrade. The program that knows the kind or key then finds it invalid. [OPEN: invalid-and-unknown]

### Invalid operations

**Validity depends only on bytes:** an operation's own, and for a change written as a group the bytes of all its parts. [OPEN: groups-design-base] It never depends on the graph's state, so every conforming reader that knows everything in the bytes agrees on it.

A reader applies an invalid operation as if it had no actions **(permanent)**. An invalid operation that is part of a group makes the group invalid (see Changes and groups).

- The version vector advances past it.
- Its timestamp is not checked against `maxDrift` and does not move the clock.
- It gives no node any time.
- The reader records the error for display in `sync_state.last_error`, and counts the operation in `sync_state.invalid_ops`.

So one bad writer can't stop every device forever. Uploaded bytes can never be corrected.

**Checks before uploading.** The engine decodes and validates every own operation before uploading it, whichever program wrote it. Before it uploads the first part of a group, it validates the whole group:

- every part from `first` to `last` is in `op`, and each of them is valid;
- all of them carry exactly `[first, last]`; [OPEN: group-marker]
- all of them carry one timestamp. [OPEN: change-timestamps]

An invalid own operation is not uploaded. The engine records the error, and its uploads stop until it is fixed. No other device has seen the operation, so its writer may still replace it under the same seq. An own group that fails is a writer's bug and is treated in the same way. Writing and applying changes says whether writers also check each change when they write it.

### Unknown operations wait

**An operation is never applied in part.** An operation that a reader doesn't fully know is kept as its bytes and deferred whole until an upgrade, with the rest of its change. The device's later operations wait behind it, since they may depend on it.

- **An unknown format version:** the reader reads only the permanent keys, since the other keys may mean something else.
- **An unknown action kind or map key** in a version-1 operation: the reader applies nothing of the operation, not even the actions that it knows. This includes kind 0.

Writing and applying changes says how these operations are stored and retried. After an upgrade, a change that waited applies whole, by the ordinary rules. If the newer program finds it invalid, it applies as nothing, as on every other device. So a device that applied an operation before an upgrade applied it correctly, and otherwise it deferred it whole. It never needs the full history to catch up.

Two consequences are accepted. A deferred operation holds back its device's later edits until the upgrade. And at the upgrade, applying the operations that waited changes the graph without a new edit.

**What the user sees:**

- While changes wait, `ge sync status` and the app show "N changes from <device> wait for an update".
- After the upgrade, they show once which devices' changes then applied. There is no list of affected nodes.
- GraphKit records `upgrade needed` when a single operation is deferred for an upgrade, not only for a segment of a newer format.

**What later readers may change.** Deferring is the conservative rule, and a later program may relax it without a format change:

- It may ignore keys that don't change an operation's meaning. Readers released before it only wait, and reach the same state once they are upgraded. Treating unknown keys as invalid could not be relaxed, since an invalid operation is dropped for good.
- It may apply the known parts of an operation early. An upgraded device that then finds an operation it partly applied invalid must record a notice and rebuild. The reverse is impossible once such readers are released.

Whether compaction may copy operations that a device can't decode is in Compaction and snapshots.

### Changing the format later

Anything permanent can change only with a new format version, which older readers keep but don't apply until they are upgraded. The permanent keys stay the same in every version. New action kinds and new keys can be added to version 1, and older readers defer the operations that use them.

Whether a new field may only add information that a reader could ignore, so that a change to what an action does always needs a new action kind, is not settled. Readers no longer ignore any field. [OPEN: new-field-writer-rule]

These are deliberately left for later:

- **Purging** (dropping history on purpose) is not in version 1, which has no redacted form and freezes nothing about one. No version-1 program redacts or needs to recognize a redaction. A redacted operation can carry a new format version, which version-1 readers defer.
  - The purge command will refuse until every device that isn't retired reports in its status a program that supports purging. This includes paused devices, and devices that are gone but were never retired, until they are upgraded or retired.
  - A redaction must leave every device in the same state and with the same node times, whether it applied the original or meets only the redacted form.
  - A purge needs to reach only object storage and the devices. The owner updates backups by hand.
- **Force removal**, which would also remove adds that the writer has not seen, can be added as a new action kind. There is also no action kind for killing tags in bulk.
- **Last-writer-wins** for specific fields can be added without a format change. Replaces lists already order the versions that saw each other, and timestamps would only break ties between concurrent ones.
- **Chunked data** for large files can be added as a new action kind or key, without migrating existing blobs. Blobs says what this would cost devices that are not upgraded. [OPEN: chunked-data-later]
- **Ordered data** needs a list CRDT if a future feature needs the order of a list. Adds and removes can't express it, so it is out of scope for format version 1.
- **Recovery data** (error-correcting parity for a file) can be ordinary data of another node, which a system node marks as parity data. This needs no format change.

## Merge semantics

### State is a function of the operations

The state of a graph is a function of its set of operations, whatever order they were applied in. Each action's effect is independent of that order, including relative to operations that causally follow it. The order of one device's operations only decides when each can be applied, not the result.

Whether each action must also be idempotent is not settled. The reason for that requirement was applying operations again after an upgrade, which never happens. [OPEN: idempotence-requirement]

**Unions.** The operations of two graphs may be put together. The union of two logs is a log, and its state is what the two histories give as concurrent edits:

- A fact that both had is one fact with several tags, and a system node that each had is one node.
- A node whose data differs on the two sides has both sides' versions, which is an ordinary conflict.
- A removal acts only on what its writer saw, so a fact added on the other side survives it.
- A node's creation time is the earliest that either side recorded.
- Plain labels with the same text are twins (see Label text and twins).

Rebuilding and recovery says how a merge of two graphs builds this union.

### Adds, removals and tombstones

Edges, node tags and data versions follow one rule, over one space of tags **(permanent)**:

- An add-edge, add-node or set-data action creates a fact under the action's own tag.
- A tag is **killed** when any applied action lists it: in a removal's removed tags, or in a set-data's replaces list. It is killed wherever it is, whether it belongs to an edge, a node or a data version, and whatever node or edge the listing action names.
- A fact is **live** while its action has been applied and its tag has not been killed.
- A set-data first kills the tags it lists, then adds its version unless that version's own tag has been killed. The order matters only to an action that lists its own tag, which no correct writer writes. Such a version is never live.

**Removals before adds.** Operations from different devices may arrive in any order, so a tag may be killed before the action that creates it arrives. Every killed tag is recorded as a **tombstone**, and a fact whose tag has a tombstone is not made live when it arrives. The killed tags form a set that only grows, so replaces lists need no merging. Writing and applying changes says when a device may forget a tombstone.

### Edges

Edges are an add-wins observed-remove set. An edge `(source, label, sink)` exists while at least one of its tags is live. A remove-edge lists the tags of the edge that its writer saw, and kills exactly those. An add that the writer had not seen has another tag, so the edge survives: when in doubt, keep the edge. An edge that survives a removal is easy to remove again.

Renaming or moving an edge removes the tags seen and adds a new edge. Concurrent renames of one edge, or concurrent moves, therefore leave both new edges. The user sees both and removes one. [OPEN: concurrent-renames-and-moves]

### Explicit adds and ensure writes

**Explicit adds always add.** An add that the user asks for, such as inserting an edge or adding a node, writes a fresh tag even when the fact already exists. So it survives a concurrent removal that did not see it.

**Ensure writes stay quiet.** A write that only makes sure a fact exists writes nothing when it already exists. These are the system nodes and their edges, and the add-node actions for the endpoints of an inserted edge or for a node whose data is set.

**Commands change only what changes.** A command that rearranges facts (merging, renaming, moving or deduplicating) never removes and re-adds a fact that stays, and never sets a node's data to the value it already has. Such a write would undo concurrent edits on other devices: a concurrent removal of the edge, or a concurrent change of the data. A conflicted node has no single value, so a write that resolves its conflict is always written. Commands that rearrange facts says which edges each command writes as explicit adds, even when they already exist.

### Node existence

A node exists if any of these holds **(permanent)**:

- it is the origin;
- it has a live node tag;
- it is the source or sink of a live edge;
- it is the label of a live edge; [OPEN: label-node-existence]
- it has a current data version with a hash.

Node tags follow the same add-wins rule as edges. A remove-node kills the node tags that its writer saw.

Inserting an edge also writes an add-node for each endpoint that doesn't exist yet, so the endpoints stay when the edge is removed later. Touching a node that doesn't exist, or setting its data, writes an add-node too. A disconnected node may therefore stay, and may still hold data. Collecting fully disconnected nodes may come later.

The fixed system nodes are ordinary nodes. Labels and system nodes says which programs create the missing ones, and when.

### Deleting a node

Deleting a node is one change. It writes:

- a remove-edge for every live incident edge, in both directions;
- a remove-edge for every live edge that the node labels;
- a remove-node for its live node tags;
- a set-data with a `null` hash that replaces the versions the writer saw, always: even when the node has no data, or when its only versions are deletions. [OPEN: deletion-leaves-a-mark]

The last of these means that a concurrent edit of the data always becomes a conflict with the deletion. With the recommended query, it also means that every node which survives its deletion with no edge leading to it can be found. The stored notice misses such a node if none of its current versions has a hash, for example if only a new edge out of it keeps it. [OPEN: deletion-leaves-a-mark]

If another device concurrently adds an edge to or from the node, or one that the node labels, the edge survives, and the node with it. If another device concurrently sets its data, both the edit and the deletion are current versions. The node then still exists, in conflict. The user chooses between the edit and the deletion. Data that was edited in conflicting ways points to a larger divergence than an edge that survives a removal, so it is never resolved silently.

Data conflicts in use says how nodes that survive a deletion are shown, and Labels and system nodes says what deleting a label node does.

### Node data

**Node data is a multi-value register.** A data version is one set-data, identified by its tag **(permanent)**. A version is **current** while it is live. Each set-data lists the versions it replaces, so the current versions are a function of the operations applied. Versions that saw each other are ordered by their replaces lists, and concurrent versions stay side by side. No clock decides between them.

**A deletion is a version.** It stays current until something replaces it. If it only killed the versions it saw, an edit written concurrently would arrive alone and win silently.

**Equal contents are one value.** A content is a hash or the deletion. A node's value is read from the distinct contents of its current versions:

| Distinct contents | The node's value |
|---|---|
| none, or only the deletion | no data |
| exactly one hash | that content |
| two or more (hashes, or a hash and the deletion) | in conflict between those contents |

So two devices that concurrently write the same content, or that both delete, make no conflict. The register still keeps both tags, and the next write replaces both. This is a rule for reading, not part of the format. A replaces list names tags and not contents, because naming contents would also kill a version with that content that the writer never saw.

Conflicting data is shown with every version and never resolved silently.

**What writers write:**

- A set-data replaces exactly the versions of its node that its writer saw. A command that reads and writes in one transaction lists the versions current in that transaction. `vi` lists the versions that it read before the editor started. The app lists the versions it showed when the user acted. A version that arrived meanwhile then stays current and the node is in conflict.
- A writer never lists a version that it did not see, since that would silently drop a concurrent edit.
- A write that would not change the value writes nothing, provided the node is not in conflict. On a conflicted node, choosing a version always writes, even when that version is already one of the current ones. Deleting a node's data writes nothing when it has none. Deleting the node itself follows Deleting a node.
- Resolving a conflict writes one new version with the chosen content, or a deletion, that replaces all the versions the writer saw. It needs no download. It does not only kill the other versions: two devices that resolved one conflict in opposite ways would then kill each other's choice and leave no data. With new versions, their two choices are in conflict again.
- A change may hold several set-data actions for one node, each with its own replaces list.

A conflict is never represented as an automatic split into several nodes. Splitting is an explicit command. Data conflicts in use says how versions are named, shown, resolved and split.

**Lone deletions are kept.** A node whose only current versions are deletions keeps them in the local tables and in snapshots. No device drops them on its own. [AGENT CHOICE: lone-deletion-versions]

### Node times

Every node has a creation time and a modification time. Both are functions of the valid operations applied, so they are the same on every device that has applied the same operations. They don't depend on which facts are still live. The local tables cache them, and snapshots carry them. Edges have no times of their own. Their operation's timestamp is enough. The graph itself holds no date tree.

- **Creation time:** the earliest time given by any add-node of the node. An add-node gives its own time field, clamped to its operation's timestamp, when it has one. Otherwise it gives its operation's timestamp, unless the operation has the import flag, in which case it gives none.
- **Modification time:** the latest of two kinds of time. The first is the timestamp of every operation without the import flag that has an action which touches the node. The second is every time field of the node's add-node actions, clamped in the same way. [OPEN: import-creation-times]
- **What touches a node:** an add-node, remove-node or set-data touches the node it names. A remove-edge touches the edge's source and sink, but not its label. An add-edge does the same. [OPEN: label-touched-by-add] An action touches these nodes whatever happens to the tags it adds or lists, and it touches no other node.
- **Clamping** compares with the change's timestamp, which every part carries. [OPEN: change-timestamps]
- A time that nothing gives is unknown. In particular, imported nodes without a date get no time from the import, and neither do imported edges and data.
- What creation time a node has when no add-node action ever named it is not settled. [OPEN: creation-time-without-add-node]
- Times are kept for every node that any applied operation touched, whether or not the node exists now. If they were dropped with the node, the times of a node that reappears would depend on the order in which operations arrived, and on whether the device started from a snapshot. [OPEN: deleted-node-times]

The original creation of every node must stay in the history, so that creation times remain part of it.

The node-file import gives each node its earliest instant from the date tree as its creation time. Imports, types and migration says which times it writes.

### Label text and twins

**Writers normalize.** A label's text is the data of a node: of the plain label itself, or of a name node. Every writer converts label text to Unicode NFC before writing it. The data is exactly the UTF-8 bytes of that text, with no U+0000. The text may have any length. Beyond the writers' 1 KiB default for inline content, it is a blob like any other data. Tag names are label text, so they are normalized too, in the app as well.

After that, texts are compared exactly, as their bytes. Labels that are not NFC in node files change when they are imported. This rule binds writers and is not checked by the format. A label's text can also be edited as ordinary data, and Labels and system nodes says what happens to text that is not normalized, and which bytes count as a label's text.

**Matching by hash.** A typed text is converted to NFC and matched by its BLAKE3 hash, through the index on the hashes of current versions. So a label is found, used and not duplicated even where its content hasn't been downloaded. Showing the text, or testing it against a pattern, needs the content.

**Twins.** Two plain labels with the same text are **twins**. They arise when two devices create the same plain label concurrently, or when two graphs are put together. The merge knows nothing of twins: they are separate nodes with separate ids, data and edges, and `(s, P1, o)` and `(s, P2, o)` are two edges with their own tags. Nothing merges twins automatically.

Readers compare plain labels by hash, count twins as one label and read them together. A writer uses one of them, the one whose id comes first in code point order. Because this is a rule for reading, it can't affect whether devices converge. `mg` folds twins by hand (see Commands that rearrange facts). Labels and system nodes says how commands treat them.

## Local database

Each device keeps one copy of each graph, as a directory. It can be moved as one thing and given on the command line.

```
<name>/
  graph.sqlite3        the database (plus -wal and -shm while open)
  sync.lock            the engine lock (see Processes on one device)
  long-write.lock      held during long writes (see Processes on one device)
  blobs/<aa>/<hash>    content-addressed blobs; <hash> is 64 lowercase hex digits, <aa> its first two
```

A directory that contains `graph.sqlite3` is a SQLite graph. Any other directory is a node-file graph. The database must not live in iCloud Drive or on a network file system, because WAL needs shared memory on a local disk.

### Connections and transactions

- The database is in WAL mode, with `foreign_keys` off and `synchronous = NORMAL`.
- Every connection sets a busy timeout of 5 seconds and `PRAGMA journal_size_limit = 67108864` (64 MiB). The size limit truncates the WAL after the checkpoint that follows a long transaction, since SQLite otherwise reuses the file without shrinking it. [AGENT CHOICE: long-write-lock]
- Every write transaction starts with `BEGIN IMMEDIATE`. A transaction that only reads starts with a deferred `BEGIN`. Concurrent writers therefore wait, and none fails while upgrading a read lock.
- A writer that outwaits the busy timeout behaves as described under Waiting writers (see Writing and applying changes: Waiting writers).

**Every write transaction checks the database first.** After `BEGIN IMMEDIATE`, a writer reads `user_version`, `meta.mode` and `meta.maintenance`. It refuses to write, with a readable message, if the version is newer than it knows or if maintenance is in progress. Checking only on opening isn't enough, because another process may migrate the database or start a rebuild while a client has it open. The writer also reads the device id, the clock and `next_seq` inside the transaction, since another process may have changed them.

A program refuses to open a database whose `user_version` is newer than it knows. Only the program that creates or migrates a database changes its schema.

**No transaction stays open** across user input, network I/O, waiting for a blob, or writing output that may block (such as a pipe whose reader is slow).

- A command collects what it prints and writes it after its transaction ends.
- It fetches URLs and asks questions before its transaction.
- A command that needs a blob it doesn't have, or that edits data in an editor, does that before its write transaction. Otherwise it rolls back, fetches or edits, and runs again. It then commits in one short transaction.

A transaction holds the write lock for at most about a second, except for the long transactions listed under Long transactions (see Writing and applying changes: Long transactions).

### Durability

With `synchronous = NORMAL`, a committed transaction can roll back after a power loss or a kernel panic. That is harmless for an operation that no other holder has. It is fatal for an operation that was uploaded: the device would reuse its seq for a different operation, and devices that had the first one would skip the second.

- The engine records each cut (`cut_seq`) in a transaction committed with `synchronous = FULL` and `fullfsync = 1`. On Apple platforms, plain `fsync` doesn't reach stable storage. This commit makes itself and every earlier commit durable before any operation of the cut is uploaded.
- The same barrier comes before any other upload of own operations, uploads of history included.
- `uploaded_seq` means **announced**. It is recorded only after the status write that announces the cut (see Discovery and upload). On a device that doesn't keep the full log, the same transaction deletes the announced operations from `op`. A device that keeps the full log deletes nothing.
- An export makes every operation it writes durable before it writes the first file. [OPEN: durable-before-handing-on]
- A file copy of a graph directory has no such barrier (see Copies and device identity: Copies of a local graph).

### Schema

This is schema version 1 (`PRAGMA user_version = 1`). Local tables are not permanent, but both implementations use the same ones, because several programs open one database.

```sql
CREATE TABLE meta (key TEXT PRIMARY KEY, value ANY) STRICT, WITHOUT ROWID;
-- graph_id (blob), device_id (blob),
-- mode ('local' | 'synced': whether an engine syncs the graph; every
--   write produces operations in both modes),
-- hlc_wall, hlc_counter, next_seq (integers),
-- maintenance (NULL | 'rebuilding' | 'migrating' | 'new-identity'),
-- copy_marker (blob; see Copies and device identity),
-- pin_all (INTEGER 0/1: keep every blob downloaded for offline use; a
--   setting of this device, which clients write),
-- full_log (INTEGER 0/1: this device keeps the full log; a setting of
--   this device, which clients write; a local graph keeps every
--   operation whatever it says)

CREATE TABLE op (                   -- the log (see The log)
  device BLOB NOT NULL, seq INTEGER NOT NULL,
  hlc_wall INTEGER NOT NULL, hlc_counter INTEGER NOT NULL,
  bytes BLOB NOT NULL,              -- as written or received, or a more
                                    --   reduced form (see Operations)
  grp_first INTEGER, grp_last INTEGER,  -- the group marker; NULL when
                                        --   there is none
  PRIMARY KEY (device, seq)) STRICT, WITHOUT ROWID;

CREATE TABLE version_vector (
  device BLOB PRIMARY KEY, seq INTEGER NOT NULL) STRICT, WITHOUT ROWID;

CREATE TABLE edge (                 -- live add-edge tags; s, l and o are
                                    --   node ids
  device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
  s TEXT NOT NULL, l TEXT NOT NULL, o TEXT NOT NULL,
  PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;
CREATE INDEX edge_slo ON edge (s, l, o);
CREATE INDEX edge_los ON edge (l, o, s);
CREATE INDEX edge_ols ON edge (o, l, s);

CREATE TABLE node (                 -- live add-node tags
  device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
  n TEXT NOT NULL,
  PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;
CREATE INDEX node_n ON node (n);

CREATE TABLE node_time (            -- cached node times
  n TEXT PRIMARY KEY,
  created_wall INTEGER, created_counter INTEGER,    -- NULL when unknown
  modified_wall INTEGER, modified_counter INTEGER   -- NULL when unknown
) STRICT, WITHOUT ROWID;

CREATE TABLE tombstone (            -- killed edge, node and data tags
  device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
  PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;

CREATE TABLE data (                 -- current data versions (live
                                    --   set-data tags)
  device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
  n TEXT NOT NULL,
  hash BLOB,                        -- NULL: the version is a deletion
  size INTEGER,                     -- NULL exactly when hash is
  inline BLOB,                      -- the content when it came inline
  hlc_wall INTEGER NOT NULL, hlc_counter INTEGER NOT NULL,
                                    -- of the operation
  PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;
CREATE INDEX data_n ON data (n, hash);
CREATE INDEX data_hash ON data (hash);

CREATE TABLE deferred (             -- received but not yet applicable
  device BLOB NOT NULL, seq INTEGER NOT NULL, bytes BLOB NOT NULL,
  reason TEXT NOT NULL,             -- see Writing and applying changes
  hlc_wall INTEGER, hlc_counter INTEGER,  -- these four are NULL unless
  grp_first INTEGER, grp_last INTEGER,    --   this is a valid version-1
                                          --   operation; grp_* also when
                                          --   it has no marker
  PRIMARY KEY (device, seq)) STRICT, WITHOUT ROWID;

CREATE TABLE device (               -- what the bucket says about each device
  device BLOB PRIMARY KEY,
  name TEXT, program TEXT,          -- from its status (NULL until one was
                                    --   read)
  head INTEGER NOT NULL,            -- its announced seq
  vector BLOB,                      -- its version vector, as encoded in
                                    --   its status
  seen_ms INTEGER,                  -- LastModified of its status
  etag TEXT,                        -- of the status these columns came from
  retired_ms INTEGER, retired_by BLOB,  -- NULL while not retired
  full_log INTEGER,                 -- whether it keeps the full log, from
                                    --   its status; NULL when unknown
  retire_requested_ms INTEGER,      -- a client asked to retire it (the
                                    --   engine clears it)
  retire_error TEXT                 -- why the last request failed,
                                    --   readable with the code
) STRICT, WITHOUT ROWID;

CREATE TABLE blob_want (
  hash BLOB PRIMARY KEY,
  wanted_at INTEGER NOT NULL,       -- ms since the Unix epoch
  pinned INTEGER NOT NULL,          -- why the row exists, as bits: 1 pinned
                                    --   singly, 2 by the rule "all", 4 a
                                    --   client is waiting for it, until
                                    --   stored; at least one bit is set
  present_at INTEGER,               -- ms; set when a pinned blob is stored
  error TEXT,                       -- last failure, readable with the code
  attempts INTEGER NOT NULL) STRICT, WITHOUT ROWID;

CREATE TABLE sync_state (key TEXT PRIMARY KEY, value ANY) STRICT, WITHOUT ROWID;
```

Notes on the tables:

- **Edges and nodes.** `edge` and `node` hold live tags. The set of triples is `SELECT DISTINCT s, l, o FROM edge`. The indexes serve a node's outgoing edges, the edges with a label (its uses, or those to one sink), and a node's incoming edges. Whether a node exists also depends on whether it is the label of a live edge and on its data versions (see Merge semantics: Node existence).
- **Data.** `data` has one row per current version, keyed by its tag. Reading a node's versions is one probe of `data_n`. `data_hash` finds nodes by content, including labels by the hash of their text. A deletion that is a node's only current version keeps its row. [AGENT CHOICE: lone-deletion-versions] If set-data gets an origin field, `data` gains columns for it. [OPEN: origin-field]
- **Node times.** The tables cache each node's creation and modification times, so that listings need no history. `node_time` is the shape assumed here. [OPEN: node-times-table] Its values use the shape of the add-node time field, `(wall, counter)`. [OPEN: add-node-time-shape] It keeps a row for every node that an applied action touched, whether or not the node still exists. [OPEN: deleted-node-times]
- **Clock columns of `op`.** They are `NOT NULL`, but a device that keeps the full log also keeps operations with no timestamp that it can read. Which values those rows get is not settled. [OPEN: op-clock-columns]
- **Group columns.** `grp_first` and `grp_last` hold the marker `[first, last]` in both `op` and `deferred`. [OPEN: group-marker] Every row that is inserted fills them, backfilled rows included. They are NULL for an invalid operation, so nobody can take it for a valid part. Together with the clock columns, they let the engine judge whether a change is complete and within `maxDrift` without decoding every held part. Replays and exports find change boundaries from them, by the rules in Changes and groups. `grp_last` is only the last seq that the marker states. It is the end of a valid group, but an invalid group can end before it. [OPEN: group-wrong-last]
- **Devices.** The engine owns every column of `device` except the two request columns. It fills the table at each discovery, including its own row. `full_log` holds the value in the status. [OPEN: status-full-log-element] A client writes `retire_requested_ms`. The engine clears it and records the result, or `retire_error`. Once the row of the device's own id is retired, its retirement is never cleared, whatever the bucket says later (see Devices and the directory). `ge` can't read the bucket, so it takes every device's name from this table. [OPEN: names-not-in-operations]

Engine caches are not part of the schema. Examples are the retry schedules, how far compaction has got in each prefix, downloaded snapshot parts and the scratch database for snapshots. Losing one costs only work. The scratch database uses this schema too (see Compaction and snapshots).

#### Sync state

`sync_state` belongs to the engine. Clients only read it, apart from these writes:

- deleting `notices`, when the user dismisses them;
- setting `rejoin_requested`;
- the resets that taking a new identity makes, when a client takes one.

A recovery's local step also writes `sync_state`, but it runs as the engine does.

| Key | Value |
|---|---|
| `uploaded_seq` | INTEGER: the last announced seq of the own device; 0 when nothing is |
| `cut_seq` | INTEGER: the last seq of the recorded cut; 0 when there is none |
| `uploaded_key` | TEXT: the object name of the segment that the engine uploaded and that ends at `uploaded_seq`, recorded together with it. It names the device id of its time, so after a new identity it matches no name of the new id |
| `last_error` | TEXT: readable, with the raw code |
| `clock_offset_ms` | INTEGER: this clock minus object storage's |
| `invalid_ops` | INTEGER: a count of invalid operations |
| `notices` | TEXT: see below |
| `status_etag` | TEXT: the ETag of the own status as last written or read, so that a restarted engine can write without fetching it |
| `rejoin_requested` | INTEGER 1: a client asked a retired device to rejoin |
| `rebuild_source` | TEXT: `log`, `snapshot` or `remote` (see Rebuilding and recovery) |
| `history_upload` | TEXT: `restore`, `restore <export directory>` or `union`, while the engine uploads a restore's or a union's operations. The recovery's local step writes it, and the engine clears it when the upload ends |
| `key_pending` | TEXT: the key id, in hex, of a key whose records the engine must write before it uploads anything else (see Encryption) |
| `blob_repair` | Set while the engine must upload the blobs that it holds and the remote lacks (see Blobs: Blobs the remote lacks). [OPEN: missing-blob-uploads] |

The engine also remembers the id of the key it last wrote with. Its key name is not assigned. [OPEN: newest-key-record-gone]

**Notices** are one-off diagnostics that `last_error` would lose at the next clean pass. There is one per line: `<kind>: <readable text with the raw code>`.

- The kinds are `data lost before upload`, `upgrade needed`, `invalid operation`, `invalid segment`, `invalid device status`, `upload blocked`, `copy diverged`, `remote repaired`, `retired`, `key needed`, `invalid key record` and `remote lost its keys`. Other chapters describe further notices without naming their kinds.
- `deleted node kept` is a kind too, unless it becomes a query over the state (see Data conflicts in use). [OPEN: deletion-leaves-a-mark]
- Whether a database that takes a new identity because it is a copy tells the user, and with which kind, is not settled. [OPEN: new-identity-notice]
- The engine adds each notice once and keeps the latest 50.
- It drops `upgrade needed` notices when its format check finds no newer format, it skipped no segment of an unknown format version, and no change waits for an upgrade.

### The log

A graph is its set of operations, and the operation log is its definitive copy. Each device materializes the operations it has applied into the other tables, for reading. Those tables are a function of the operations and can be rebuilt from them. The log is definitive for metadata only. It names each blob by hash and size and carries inline content, but the contents of blobs are not part of it.

Every graph keeps a log, and local graphs do too. The `op` table is this device's copy of it, and there are no log files. A fact is stored twice locally: as a row of the tables, which are indexed for queries, and in its operation in `op`, which is indexed only by `(device, seq)`. No query of the current state reads `op`. The log is stored unencrypted, like the tables.

What `op` holds depends on the mode and on a setting of the device:

- **A device that keeps the full log** keeps every operation it writes and every operation it applies, from every device. It keeps each in its most reduced form, invalid operations included, and deletes none. An invalid operation keeps its bytes, because the log keeps bytes and not interpretations.
- **A device that doesn't keep the full log** keeps only operations in transit. These are its own operations until they are announced, and operations of other device ids that a switch to synced or a merge still has to upload. Received operations that can't apply yet are in `deferred`, not in `op`. They include the parts of an incomplete change and changes that wait for an upgrade.
- **A local graph keeps every operation**, whatever the setting, because its log has no other copy.

Replacing a stored operation with a more reduced form, and taking a new identity, are the only cases in which a device stores an operation with other bytes than it first had.

#### The full-log setting

Each device chooses whether it keeps the full log. A database is created with the setting on when `ge`, `graph-syncd` or the Mac app creates it on macOS, and with it off on iOS.

The setting is `meta.full_log`. The command is `ge sync full-log <dir> on|off`, and the sync page has a switch, "Keep the full history on this device". [AGENT CHOICE: full-log-setting] The engine acts on a change of the setting:

- **Turned on**, the device backfills (see Compaction and snapshots: Backfill). Its log is **complete** once `op` holds every operation that its version vector covers. Until then, it counts as not keeping the full log for restores, unions and rebuilds. Before it turns on, the client states the size of the download ("downloads about 180 MB of history"). [AGENT CHOICE: full-log-setting]
- **Turned off**, the engine deletes every row that a device without the full log doesn't keep. It does so outside maintenance. Later writes reuse the space, but the file shrinks only when it is vacuumed. Turning it off asks for confirmation first, with a warning if this is the last complete full log. [AGENT CHOICE: full-log-setting] [OPEN: full-log-off-deletes]
- Turning it off is refused while `sync_state.history_upload` is set, since a restore or a union is reading the log.

Each device's status says whether the device keeps the full log and whether that log is complete (see Devices and the directory). `ge sync status` and the sync page show this for every device, beside its "last synced" date, so that a full log on a device that has long been silent doesn't look safe. They warn when no device keeps a complete full log: "no device keeps the full history of this graph; if the remote is lost, its history and the changes of devices that are gone cannot be restored". Devices and the directory says which full logs count. When this device has the last complete full log, the confirmation of `ge sync retire` gives the same warning.

### Modes

`meta.mode` says whether an engine syncs the graph (`synced`) or not (`local`). It belongs to the database, not to a command-line flag, so that every program agrees on it.

Every write produces operations in both modes (see Writing and applying changes). In synced mode, the writer also posts the change notification, and clients may want blobs.

**Switching a local graph to synced** sets `mode` and makes the graph's first key (see Encryption). It commits in one short transaction, and the upload is background work.

1. The engine writes the key record, its entry in the directory and its status, in that order.
2. It then uploads the log from seq 1, as uploads of history (see Discovery and upload).

- Nothing is rewritten: no tag changes, `next_seq` continues, and every fact keeps the operation that created it.
- The log may hold operations of other device ids. For example, the copy of a local graph holds the original's operations as shared history. The engine uploads these too, and writes statuses for their ids, as a union into an empty remote does (see Rebuilding and recovery: Merging graphs).
- What `ge sync add` does when the remote already holds a graph of this id is not settled. In particular, nothing says what an original can do when its copy synced first. [OPEN: add-existing-graph]

Importing node files makes a new local graph. The whole import is the first change of its log (see Imports, types and migration). Nothing else re-adds a graph's worth of facts.

## Writing and applying changes

A **change** is everything that one command or app action changed (see Changes and groups). It is written, and applied on every other device, whole and in one transaction. A change is one operation or, if it doesn't fit in one, a group. [OPEN: groups-design-base]

### Writing a change

In both modes, one write transaction does all of the following:

1. It makes the checks every write transaction makes (see Local database: Connections and transactions).
2. It advances the clock once, as one local event, however many operations the change takes. Each of them carries the change's timestamp. [OPEN: change-timestamps]
3. It applies the change's actions to the tables in order, by the same rules as for received changes, and updates the node times.
4. It encodes the change as one operation or as a group. A group's parts are encoded at commit, when the change's last seq is known. [OPEN: group-marker]
5. It decodes and validates what it encoded: each operation, and the group as a whole. It uses the same code that validates received operations. If anything fails, it rolls the change back and gives a readable error that keeps the code. This keeps a writer's bug out of the log, where later changes would build on it. [OPEN: check-change-when-written]
6. It appends the change's rows to `op` and moves `next_seq` past the change's last seq.
7. It sets the own device's `version_vector` entry to the change's last seq, but only if the entry was the seq just before the change's first (no entry counts as 0). This always holds outside maintenance. The check keeps a write from hiding own operations that a rebuild has yet to download.

A transaction that changes nothing writes no operation.

After a commit in synced mode, the writer posts the Darwin notification `io.github.lehmacdj.graph.changed`, so that the engine learns of the change without polling. The engine also scans when it starts.

**Before uploading**, the engine also decodes and validates every own operation, including those that `ge` wrote. Before it uploads the first part of a group, it checks the whole group: every part is in `op` and valid, and all the parts carry exactly the same marker and timestamp. [OPEN: group-marker] [OPEN: change-timestamps] A change that fails was written by a buggy program. The engine doesn't upload it, records the error and uploads nothing more until it is fixed. No other device has seen the change, so its writer may still replace it under the same seqs.

After a downgrade, `op` may hold own operations that have a format version, kind or key that the program doesn't know. They are neither valid nor invalid to it. Whether it uploads them, waits for an upgrade or does something else is not settled. Nor is how it renumbers them if it takes a new identity, since it can't rewrite references that it doesn't understand. [OPEN: own-operations-after-downgrade]

### Applying a change

Only the engine applies received changes and retries deferred ones. Clients never do, so opening a graph to read it never writes.

A device applies each other device's changes in seq order, each whole and in one transaction. Changes of different devices may arrive in any order, so a removal may arrive before the add it removes. Let `v` be the version vector entry for a device (0 if there is none) and `h` the head read for it. Only the change that starts at `v + 1` can apply. Only operations at or below `h` are fetched and applied (see Discovery and upload).

#### Receiving

Each received operation of that device is handled as follows:

- **At or below `v`,** it is a duplicate. It is skipped, and removed from `deferred` if it is there.
- **Of an unknown format version,** it waits in `deferred` with reason `unknown format version N`, and so does everything after it. Only its device and seq are read (keys 1 and 2), since its other keys may mean something else.
- **With an action kind or a map key that the reader doesn't know,** in the operation or in an action, it waits in `deferred` with reason `unknown kind or key`. Every other part of its change waits with it, and so does everything after it. An operation is never applied in part. An operation that also breaks a rule for a known field waits too. [OPEN: invalid-and-unknown]
- **Above `v + 1` and not part of a group that starts at `v + 1`,** it waits in `deferred` with reason `gap`.
- **Part of a group that starts at `v + 1`,** it waits in `deferred` with reason `group` until the change is all there. [OPEN: groups-design-base]

These, together with `clock drift` below, are all the values of `deferred.reason`. An operation that is already in `deferred` need not be fetched again, so a segment whose operations are all there isn't fetched again.

Where the change starting at `v + 1` ends is defined in Changes and groups. A group ends where its parts end, so its end is known once its stated last part has arrived, or once the next operation has arrived and doesn't continue the run. [OPEN: group-wrong-last] It never waits for the rest of the stated parts once the run has broken. Then the operations before the break are an invalid group and apply as nothing, and the next change starts at the break. [OPEN: group-wrong-last]

The reader goes on waiting if it can't yet tell whether the next operation continues the run. This is so if that operation has an unknown format version or is in a segment whose key the reader lacks. It is also so if the operation has the run's marker and timestamp but an unknown kind or key, so that its validity can't be judged yet. [OPEN: group-wrong-last]

**Finding the end of a change.** Every rule that needs the end of a change finds it this way, and never from `grp_last` alone. These are the rules for cuts, for the heads that restores and merges write, for the own-remote check, and for replays. If the operations at hand end in a run that hasn't reached its stated last part, with no next operation, the change isn't known to be whole. A head then stands at the end of the change before it, unless the writer's version vector entry for that device already stands at the end of the run, since an entry stands only at the end of a change. [OPEN: group-wrong-last]

A replay can meet such a run at the end of a device's `op` rows, although it was applied before, because the next operation is in `deferred` or no longer on the device. What the replay does then is not settled. The group applies as nothing either way, but the version vector entry may end up lower than before. For the device's own id, that would also stop later writes from advancing the entry. [OPEN: group-wrong-last]

**A head never splits a change (permanent).** Devices announce only at the end of a change, and every head that a restore or a union writes stands at the end of one. If the change at `v + 1` reaches beyond `h`, the reader holds what it has, applies none of it and waits for the head to move, as at a gap.

#### The steps

Once the change is all there and none of its operations waits for an upgrade:

- **If it is invalid** (an invalid operation, an invalid group or a stray part), it is applied as if it had no actions. The version vector advances past it. Each of its operations counts in `sync_state.invalid_ops`, and the engine records the error in `last_error` and adds an `invalid operation` notice. Its timestamp can't be trusted, so it isn't checked against `maxDrift` and doesn't move the clock. A device that keeps the full log keeps its bytes in `op`.
- **If its timestamp is more than `maxDrift` ahead of the receiver's clock,** the whole change waits in `deferred` with reason `clock drift` until the known time `wall − maxDrift`. The engine wakes at that time, so it doesn't poll. The device's later changes wait behind it. Applying the change without advancing the clock is not allowed: the next local edit could get a smaller timestamp than the change it follows.
- **Otherwise,** it is applied in one transaction, which reads its operations one at a time:
  1. For each operation in seq order, keep it in `op` if the device keeps the full log. Then apply its actions in array order.
  2. Update the times of the nodes that the change touched. Advance the version vector entry to the change's last seq. Advance the clock once, by the receive rule, from the change's timestamp. Delete the change's operations from `deferred`.

Applying an action:

- **add edge** or **add node:** insert the tag, unless it is tombstoned.
- **remove edge** or **remove node:** kill each listed tag.
- **set data:** first kill each tag in its replaces list. Then insert the version, with its tag, hash, size, inline content if it has any, and the operation's timestamp, unless its own tag is tombstoned. This order only matters when a set-data lists its own tag, which a correct writer never does. Keeping the order fixed makes every reader agree.

Killing a tag deletes its row wherever it is (`edge`, `node` or `data`) and inserts it into `tombstone`. The tag may be one that hasn't arrived or never will. No step compares timestamps to choose a version.

If `deleted node kept` stays a notice, its check is part of step 2: it runs once per change, over the nodes that any of its operations touched. Running it after each operation could report a state that no reader ever saw. [OPEN: deletion-leaves-a-mark]

After applying, the engine retries deferred changes that may now apply, and posts the change notification after it commits. Changes of one operation may share a transaction, in batches of about a second. Each group gets a transaction of its own, announced as a long write (see Long transactions). Until that transaction commits, other processes read the state before the change. Splitting a group over several transactions was rejected, because every query would have to filter out the part that isn't visible yet.

A later engine may apply each round's downloaded operations merged by timestamp, so that a label's use rarely arrives before the label. This is engine policy, not part of version 1. It must skip an operation that can't apply yet instead of waiting for it, one device's slow download must not hold back the others, and groups must still apply whole.

### After an upgrade

When a change waits for an upgrade, the engine records `upgrade needed`, also when only one operation waits. `ge sync status` and the app say "N changes from <device> wait for an update".

After the upgrade, the engine retries `deferred`. A change that waited for the upgrade now applies whole, by the ordinary rules, and the device's later changes follow it. If the newer reader finds the change invalid, it applies it as nothing, as every device does.

Nothing is ever applied twice. Whatever the version vector covers has already had its whole effect. After the upgrade, the engine says once which devices' waiting changes applied. There is no list of affected nodes.

### Long transactions

These transactions may hold the write lock for longer than about a second, because each writes or applies one change that must appear whole, or replaces the database's identity whole:

- a command or an app action that makes a large change;
- applying another device's group, including one that a union or a restore brought in;
- replaying a group from the local log during a rebuild;
- applying a group that waited for an upgrade;
- taking a new identity when many own operations must be renumbered.

All other long work is split. Changes of one operation are applied in batches of about a second, received parts are stored in short transactions, and snapshot loads and backfill insert in batches. An import of node files writes its graph in a directory that no other process opens until the graph is complete, so it blocks nobody.

**Disk space.** A long transaction can grow the WAL to about twelve times the size of the change's operations, if the changed rows are spread over a large graph. Before the engine applies a group, it checks that the volume has about that much free space. If not, it records a readable error, such as "applying a change of 540 MB from <device> needs about 6.5 GB of free space", and retries with the download backoff. [AGENT CHOICE: long-write-lock]

**No confirmation.** Large changes need no confirmation beyond the one that `mg` asks for (see Commands that rearrange facts), and changes have no size limit. [AGENT CHOICE: large-change-confirmation]

**On iOS,** the embedded engine may apply a group of any size in any session. If the session ends before the transaction commits, the change rolls back, and the engine applies it again from the start in a later session. Nothing is lost but the work. A change that doesn't fit in a background session is applied when the app is in the foreground. [AGENT CHOICE: ios-large-groups]

**Reading in the engine's process.** A program that both runs the engine and reads the graph, such as the iOS app, reads through a connection other than the engine's. Its reads then go on, on the committed state, while the engine applies a large change. [AGENT CHOICE: long-write-lock]

### Waiting writers

**Long writes are announced** through a lock file, `<graph>/long-write.lock`. [AGENT CHOICE: long-write-lock] A process that has begun its write transaction (after `BEGIN IMMEDIATE`) takes an exclusive `flock` on the file as soon as it knows that the transaction may be long. It keeps the lock until the transaction ends. It knows this:

- before it applies a group;
- when a change it writes starts its second part;
- at the start of each of the other long transactions.

Only the holder of the write lock asks for the file exclusively, and no process holds the file shared while it waits for the database. So taking it can't deadlock. [AGENT CHOICE: long-write-lock]

A process whose `BEGIN IMMEDIATE` fails after the busy timeout tries to take the file shared, without blocking: [AGENT CHOICE: blocked-writers-wait]

- **If it gets the lock,** no long write is running. It releases the lock at once and fails with the error "database is locked". Ordinary contention thus still fails quickly, so a transaction that is long by mistake gets noticed.
- **Otherwise,** it says "waiting for a large change to the graph to finish being written; this can take minutes". It waits for a shared lock, and the user can interrupt the wait. When it gets the lock, it releases it at once and begins again.

Readers never wait. The kernel releases the lock if its holder crashes, which is why it is a file. It isn't a channel between processes. `flock` locks belong to an open file description, so every connection that may wait must open the file itself. The iOS app's own connection and its engine are in one process, and wouldn't exclude each other through a shared descriptor. If a command computes for more than 5 seconds before it starts its second part, writers that wait for it still fail with "database is locked". [AGENT CHOICE: long-write-lock]

`ge sync status` and the app show deferred operations by reason, and whether a long write is running.

### Tombstones

A tombstone records that a tag was killed, so that a late add of that tag stays dead. It matters only while the add can still be applied. Once the version vector covers the add's operation, that operation is never applied again. A rebuild empties the tables first, so it needs no old tombstones.

Version 1 doesn't delete tombstones. [AGENT CHOICE: tombstone-pruning] Pruning is local and needs no retirement. Devices that prune and devices that don't can sync with each other, and keeping a covered tombstone is harmless. Whichever program deletes tombstones must do so outside maintenance, and may delete only those whose tag the version vector covers and whose operation is not an own operation that has yet to be announced. This applies to data tags too, and to both modes:

```sql
DELETE FROM tombstone
WHERE seq <= (SELECT v.seq FROM version_vector v
              WHERE v.device = tombstone.device)
  AND NOT (device = :own_device AND seq > :uploaded_seq);
```

The last condition protects operations that a new identity may still renumber. A condition that kept every tombstone whose operation is in `op` would never prune anything on a device that keeps the full log.

Snapshots hold only uncovered tombstones (see Compaction and snapshots), so a device that started from one never had the others. Comparisons of two devices' states, for example in tests, therefore compare only uncovered tombstones.

## Copies and device identity

No two databases may ever write under the same device id. Restoring a backup (iOS backs up Application Support, Time Machine backs up a Mac), moving to a new phone, or copying a graph directory makes a second database with the same id. If both wrote, the same `(device, seq)` would name different operations, every other device would keep whichever it saw first, and the devices would differ for good. So a database checks whether it is a copy, and takes a fresh device id before it writes.

### Copy marker

`meta.copy_marker` is a 24-byte blob: a 16-byte machine identifier (zeros if it can't be read), then the inode number of `graph.sqlite3` as an 8-byte big-endian unsigned integer.

- **On macOS**, the machine identifier is `gethostuuid()`. The Mac Catalyst build of the app uses it too, so every program on a Mac computes the same marker.
- **On iOS**, it is the value of a Keychain item of 16 random bytes, with `kSecAttrAccessibleAfterFirstUnlockThisDeviceOnly`. The item is created on first use, and backups and migration don't carry it. If the Keychain can't be read (before the first unlock), opening the database fails. Otherwise, the device would take a new identity for nothing.

Creating a database records its marker. When a process opens the database, it compares the marker with the current values before its first write. A mismatch means that the database was copied, restored or moved, so it takes a new identity. Moving it to another volume is a false alarm whose usual cost is only a new device id (see Copies made before the first announcement). Moving it within a volume keeps its id.

While `maintenance` is set, the check waits until it is clear. Otherwise, a copy made during a rebuild would get a version vector entry that skips operations that the rebuild has yet to download.

The marker misses a copy that keeps both the machine and the inode, such as a whole-disk restore on the same Mac or a VM clone. The check against the remote (see The own-remote check) catches some of these. It can't tell a crash from a copy that shares operations that weren't announced when the copy was made, if the other copy uploaded exactly those operations. Both then take the segment for their own upload. The marker is the defence against that. The first conditional status write also detects such a copy, but only after it has uploaded.

### Taking a new identity

A device takes a new identity:

- when its copy marker shows a copy, or the own-remote check finds one;
- when it no longer holds its own operations that the remote lost (see When the remote lacks own operations);
- when the user rejoins a retired device (see Retiring, pausing and rejoining), which follows the same rules.

It takes one in a single transaction with `maintenance = 'new-identity'`:

1. **Generate** a fresh device id, and record the current copy marker.
2. **Renumber**, in a synced graph, the own operations in `op` above `uploaded_seq`, which this copy hasn't announced. Number them by position, in seq order, as seq 1, 2, … under the new id. Their old seqs need not be contiguous or start at `uploaded_seq + 1`.
   - Rewrite the group marker of each part to its group's new first and last seq, so that no change is split between the two ids. [OPEN: group-marker]
   - Rewrite every reference to a tag or a data version that one of these operations created, and no other reference. Other tags of the old id belong to operations that other devices may have. References occur in the renumbered operations' own encodings (removal lists and replaces lists) and in `edge`, `node`, `data` and `tombstone`.
   - Keep the timestamps. Re-encoding is allowed here, since no other device has seen these bytes.
   - Set the new id's version vector entry to the number of renumbered operations, and let `next_seq` follow it.
3. **Set the old id's version vector entry** to `uploaded_seq`, so that the engine downloads what another copy announced above it. `uploaded_seq` stands at the end of a change, as heads do.
4. **Reset** `sync_state.uploaded_seq` and `cut_seq` to 0 where they are recorded, since they counted the old id's operations.
5. **Clear** `maintenance`.

The new id has no status yet. Its directory entry and status come before its first segment, and its first status write uses `If-None-Match: *`, whatever `status_etag` was recorded for the old id. Except where a rule below says otherwise, the old id's status is left alone, since the other copy may be its rightful writer. Graph keys aren't part of the database. A copied or restored database finds them in the Keychain if iCloud Keychain or an encrypted backup brought them there. Otherwise, its engine reports `key needed` (see Encryption).

Renumbering is safe only if no other device has seen the old operations. Two cases break this, and what to do about them is not settled:

- A merge resets `uploaded_seq` to 0, although the source's old remote already announced some of its own operations. If the source takes a new identity before its first announcement in the target, it renumbers these too. Other devices' removals and replaces lists that name the old tags don't reach the renumbered ones, so the devices come to differ. [OPEN: renumbering-announced-operations]
- A retired head can differ from the device's `uploaded_seq`. If the response to its last status write was lost, the head is higher, and announced operations would be renumbered. If a restore wrote the status, the head may be lower, and the operations in between reach nobody unless a later restore holds them. [OPEN: retired-head-mismatch]

#### Copies of a local graph

A local graph renumbers nothing. The copy keeps the old id's operations as shared history and sets the old id's version vector entry to the last seq it holds. It writes new operations under the new id from seq 1. Groups stay as they are. The copy keeps the graph id, as every copy does.

The two databases are then branches of one graph with a shared history. If they are put together later (see Rebuilding and recovery: Merging graphs), the shared operations are one set, and later edits on each side are concurrent.

A power loss can break this. It can roll back the original's newest operations after the copy was made, and the original then writes different ones under the same seqs. A file copy can't prevent that. A later merge or restore then meets two operations under one `(device, seq)` and refuses.

#### Copies made before the first announcement

After a local graph switches to synced, `uploaded_seq` stays 0 until its first announcement. A copy or a moved database that is detected in that time renumbers the whole log under its new id. If the other copy announces the log too, every fact gets two tags, and the history is stored twice for good. Removing a fact on the other copy after the two separated kills only one of its tags, so the fact comes back. [OPEN: copy-before-first-announcement]

### The own-remote check

Each time the engine starts, it checks its own id in the remote before its first discovery and its first upload, whether or not anything is pending. First it finds its keys (see Encryption). Discovery and upload wait until the check has succeeded once.

The engine fetches its own status and lists its own segments ending at or above `uploaded_seq`. A device that keeps the full log also lists its whole own prefix, one request per 1,000 names, to find operations lost below `uploaded_seq`. That is policy. The check compares opened segments with `op`, by the same-operation rule, at every seq that both hold. A device that doesn't keep the full log no longer holds its announced operations, so missing them says nothing about a copy.

**The segment at `uploaded_seq`.** The segment named by `sync_state.uploaded_key` ends at `uploaded_seq` and is this engine's own upload, since a name holds only one plaintext. It isn't fetched, so a normal start fetches no segment. [OPEN: random-or-deterministic-sealing] Any other segment ending at `uploaded_seq` is fetched and checked, since junk can have such a name. If compaction has merged the uploaded segment away, the engine fetches the listed segments that end at or above `uploaded_seq` and judges by the operations they hold. If the head is `uploaded_seq`, as it usually is, one of them ends exactly there. After a crash between the status write and the recording of `uploaded_seq`, the head is higher and a merged block may have absorbed that segment.

**Above `uploaded_seq`:**

- **Segments with exactly the local operations.** The engine crashed between an upload and recording it. These operations are confirmed. The engine raises its head only to the end of the last change that the confirmed operations hold whole (see Writing and applying changes: Receiving). It writes the status first and records `uploaded_seq` second. Segments above that point hold the start of a change whose upload was cut short. The engine uploads the cut again from `uploaded_seq`. Because the cut is recorded and is split greedily from `uploaded_seq`, the retry normally uses the same names. [OPEN: random-or-deterministic-sealing] If it splits differently, for example because the program is newer, the segments overlap, which is harmless. [OPEN: group-marker]
- **Segments with a different operation, or with operations that this database doesn't have above `uploaded_seq`.** The database is a copy that the marker missed. The engine takes a new identity before it downloads or uploads anything.
- **A segment that opens but has a plaintext of an unknown format version.** A newer program wrote it while holding this id, so the engine takes a new identity. That is right for a copy, such as a whole-disk restore or a VM clone running an older program than the one that had synced. The other cause is a crash followed by a downgrade. That costs only a new id and the unrecorded operations arriving under both ids, where they add and remove the same facts. Waiting for an upgrade would hold back every edit of the device. After a downgrade, the operations to renumber may be ones that this program doesn't know. [OPEN: own-operations-after-downgrade]
- **A segment that needs a key:** its key's record is listed, but this device doesn't hold the key. Another database wrote it under this id, with a key that this database has never used. The engine takes a new identity.

**Junk.** Any other object that fails the checks on segments can't be one of this device's uploads. The engine skips it and adds an `invalid segment` notice. It looks for a copy, and for lost operations, in the valid segments alone, so junk can't hide a loss. An object that fails as junk is fetched a second time, after the check's backoff, and counts as junk only if that fetch fails too (see Object storage). Without that bound, an object that can never pass would keep the check from ever succeeding. An envelope of an unknown version is junk too, since that byte isn't authenticated.

**The status.** If the own status is retired, the device is retired (see Retiring, pausing and rejoining). If its head is above `uploaded_seq`, the engine handles it as it handles a refused status write.

**When it runs again.** Apart from the start, the engine runs the check in two cases:

- **A refused status write (412).** If the status there isn't retired and its head is above `uploaded_seq`, either this engine wrote it and the response was lost, or a copy wrote it. The check tells which, and takes a new identity only for a copy. If the head is at or below `uploaded_seq`, the engine first checks for lost own operations, as described in the next section. Then it writes its status again. All the cases are in Discovery and upload (see Discovery and upload: When a status write is refused). [OPEN: lost-operations-trigger]
- **An own status that changed, found in discovery.** If it isn't retired, the engine handles it as it handles a refused status write. If that runs the check, a copy takes its new identity before that discovery applies anything. If a segment fails as junk on its first fetch, the discovery fails before it applies anything. Discovery never lists or applies segments of the device's own id outside a rebuild.

### When the remote lacks own operations

The remote has lost own operations in either of these cases:

- no valid segment of this device ends at or above `uploaded_seq`, when `uploaded_seq` is above 0;
- the device's listing of its own prefix finds seqs at or below `uploaded_seq` that no segment holds.

A remote of another graph never gets this far, because its key records and segments fail the checks of the graph id and the keys. If the remote has lost its key records, the engine has no usable key and uploads nothing. It reports `remote lost its keys` (see Encryption), and only a restore makes a new key. [OPEN: newest-key-record-gone]

Before it writes a status, the engine checks whether it still holds every missing own operation.

**If it holds them all**, it repairs the remote:

1. It uploads them again as uploads of history. First it uploads the blobs that they refer to, that it holds and that the remote lacks. It uploads whole changes.
2. It adds its directory entry if it is missing. Then it writes its status, or creates it if it is missing, with the head at `uploaded_seq`.
3. It adds a `remote repaired` notice: "the remote had lost 312 of this device's changes (seqs 1,201 to 1,512); they were uploaded again from this device".

A complete full log holds every own operation, so a device with one can always repair its own prefix.

**If it no longer holds them all**, the device goes on under a new id. This is normally a device that doesn't keep the full log. A head over operations that no log holds would leave new devices waiting at the gap for good, and they would never see its later edits.

1. It writes no status for the old id, so it announces nothing that the remote lacks.
2. It takes a new identity.
3. It retires the old id at the head its status shows, if it has a status. How this still happens after a crash between steps 2 and 3 is not settled. [OPEN: old-id-retirement-after-crash]
4. It adds a notice: "the remote lost 301 of this device's changes (seqs 600 to 900), which this device no longer holds; run `ge sync restore` on a device that keeps the full history".

The lost operations come back only if a restore uploads them from a log that holds them. The restore also raises the old id's head, and the id stays retired.

A device that doesn't keep the full log checks only the end of its history, so it doesn't notice a loss in the middle. Such a loss is rare, and is accepted. A device that waits at any lost range reports it: "50 changes of iPhone (seqs 851 to 900) are missing from the remote; a restore from a device or backup that holds them brings them back". Discovery and upload says how it knows this. A head is never moved back over a gap. Otherwise, the missing seqs would be reused, and devices that applied the old operations would skip the new ones. Filling a gap with empty operations can be added later without a format change.

The engine never uploads another device's operations on its own. It does so only as part of something the user asks for: a restore, a merge, or a switch to synced whose log includes shared history.

## Rebuilding and recovery

### Rebuilding

A rebuild recomputes the materialized tables from a log after a bug has damaged them. After an upgrade, it is enough to retry `deferred`. The user starts a rebuild with `ge sync rebuild <dir>` or from the Recovery section of the app. It uses one of three sources:

| Source | `rebuild_source` | When |
|---|---|---|
| the device's own `op` rows | `log` | its full log is complete |
| a snapshot, then the operations above it | `snapshot` | otherwise |
| the remote's segments alone, with no snapshot | `remote` | any device, with `ge sync rebuild <dir> --from-remote` |

The local step chooses the source and records it in `sync_state.rebuild_source`, in the same transaction that sets `maintenance`. This has to happen at the start. Completeness is judged against the version vector, which a rebuild empties, so an engine that starts in the middle of a rebuild couldn't work it out. An engine that starts and finds `maintenance = 'rebuilding'` begins again from the recorded source. A new device is created with `snapshot`.

**Replaying the own log** downloads nothing and needs no key.

1. In one transaction, set `maintenance = 'rebuilding'`, and empty the materialized tables (`edge`, `node`, `node_time`, `tombstone` and `data`) and the version vector. Keep `op` and `deferred`. Operations that wait in `deferred` aren't in `op`, so nothing else has them.
2. Apply every `op` row by the rules of Applying a change, in any order that keeps each device's seq order, and each change whole. An invalid group ends where its parts end. [OPEN: group-wrong-last] A group gets a transaction of its own. Changes of one operation share transactions of about a second. There is no clock-drift check, since every row was applied here before.
3. Retry `deferred` and clear `maintenance`.

It doesn't start from a snapshot, because one built by the code being fixed could bring the damage back. Whether a replay counts invalid operations again in `invalid_ops` is not settled. [OPEN: invalid-count-after-replay]

**Starting from a snapshot** follows the steps in Compaction and snapshots. The load empties the tables, the version vector and `deferred`, whose operations will be downloaded again, and keeps `op`. After the last rows, on a device that doesn't keep the full log, it deletes the `op` rows that the snapshot covers. Then the engine downloads and applies the segments above the snapshot through the heads, its own device's included. It applies its own operations that aren't announced yet from `op`, and clears `maintenance`. **`--from-remote`** does the same without a snapshot. A rebuild from either source, snapshot or remote, also lists `devices/v1/` to complete the directory (see Devices and the directory).

Only these two sources need the network.

**While `maintenance` is set:**

- Clients refuse to write ("the graph is being rebuilt from the remote; try again shortly").
- Readers go on and say that the graph is incomplete. `ge` doesn't create missing system nodes.
- Clients can't want blobs, since that is a write.
- The engine writes no status and doesn't compact.

If an engine can't finish maintenance, because it is offline or a step fails, it retries with the same backoff as for downloads. While another program migrates the database (`maintenance = 'migrating'`), the engine waits for the change notification instead of retrying.

**On a local graph,** `ge sync rebuild <dir>` replays the log, and `graph-syncd` runs the replay without leaving an engine behind. No engine resumes such a replay, so an interrupted one is finished by running the command again, which begins again from step 1. The graph's own unfinished replay doesn't count as other maintenance. This needs the app's service to be installed, as every `ge sync` command does. [AGENT CHOICE: rebuild-local-graph]

### New devices and backfill

`ge sync join <dir> <graph id>`, or the app, creates a new device in a directory that is missing or empty. If the directory already holds a graph, the command needs `--merge`, since a merge can't be undone (`merge-needed`). Before it changes anything, the command checks the remote and the keys (see Encryption). Those checks include `graph-not-found` and the case where the key hasn't arrived yet.

The new database is an empty synced store with the graph's id, `maintenance = 'rebuilding'`, `rebuild_source = 'snapshot'`, and the platform's default for `full_log`. Its first sync is therefore a rebuild from a snapshot. A joining device lists `devices/v1/` to complete the directory.

A new device that keeps the full log also loads a snapshot first, so that it is usable quickly. Then it downloads the history below the snapshot in the background and stores it in `op` without applying it (see Compaction and snapshots: Backfill). If there is no snapshot, the device applies every segment, and its log is complete once it has caught up.

Backfill may store parts of one group in different batches, because it applies nothing. Until a log is complete, its device doesn't use it to rebuild, restore or merge. So none of these ever reads only part of a change. Backfill never holds up uploads, wants or discovery.

Snapshots hold state, never operations. Devices that keep the full log and devices that don't use the same ones.

### Restoring a remote

A remote can lose objects. A provider can fail, a bug or a stolen credential can delete them, or an old backup can be copied over newer objects. Each engine repairs its own operations by itself (see Copies and device identity). Any other repair is a **restore**, which runs only when the user asks for it.

Nothing re-adds facts from the tables. If no device, export or copy of the remote holds some of the history, it is lost. The warning that no device keeps the full log exists to prevent that.

**`ge sync restore <dir>`**, or "Restore the remote" in the Recovery section, uploads to the graph's remote every operation that this device's log holds and the remote lacks. It keeps the graph id. A new key becomes a new key record under the same id.

It needs a complete log, or `--from`. Otherwise it refuses and names the devices whose statuses say that they hold a complete one. A partial log would write heads that are too low. [OPEN: restore-requirements]

1. **Find the keys.** It finds every key that can open the remote's objects, including unrecorded items (see Encryption). It doesn't make or record any yet.
2. **Compare.** At every seq that the log and the remote both hold, it compares their operations by the same-operation rule. This downloads the remote's segments wherever the two overlap. At the first difference, it refuses before it uploads or writes anything. It names the device id and the seq, and the ways out: restore from another device, or rebuild this one from the remote first. It can't compare segments sealed with keys that it doesn't hold, so if every key is lost, it compares nothing. Keeping the remote's side and reporting `copy diverged` can be added later without a format change.
3. **Choose the key to seal with.** It uses a key it found, or records or makes one, as Encryption says. [OPEN: restore-under-new-key]
4. **Upload.** For every device id in the log, in seq order, it uploads each operation that no valid listed segment holds, as uploads of history, in its most reduced form. For each device, it uploads through the end of a change before it writes that device's status. If the remote already has the same operation, the restore uploads its own form only if it is more reduced. [OPEN: trimmed-is-more-reduced]
5. **Upload missing blobs.** Uploads of history include the blobs they refer to (see Blobs). A restore also starts the repair of other blobs that the remote lacks. [OPEN: missing-blob-uploads]
6. **Write the directory and the statuses.** It lists `devices/v1/` and writes the directory entries and statuses that are lost or behind what its `device` table and log know. That includes retirements it knows of and heads that are too low. A head it writes or raises stands at the end of the last whole change that it holds without a gap. A restore raises a retired device's head too, and the status stays retired. It never lowers a head. Every status it writes for another device has the program text "restored by <restorer's name> on <date>". Devices and the directory covers what statuses contain.
7. **Report.** For each device, it reports what it uploaded and which ranges are still missing from both the remote and the log. It lists the statuses it wrote for other devices, with the command to retire each one.

A new status is written only after its directory entry. Readers wait behind a range that is still missing until another restore fills it, and they report it meanwhile. If no log holds the range, nothing ever fills it.

Raising a head is safe because a restorer holds another device's operations only if it applied them, and it applied them only if they were announced. Operations in the bucket that the restorer itself doesn't hold don't count. They may belong to an interrupted cut, or may have been renumbered by a retired device that has rejoined.

Several devices may restore at once. They upload the same operations, so their segments may overlap without harm, and their status writes are conditional. Other devices need to do nothing. They handle a restored status at their next start or status write, and repair their own operations that are still missing.

**From a log export,** `ge sync restore <dir> --from <export directory>` uses the export as a source in addition to the database:

- It checks each segment file as a reader checks a segment, except for the envelope. The file's graph id must be the graph's. Operations are sealed when they are uploaded.
- For each `(device, seq)`, the remote's operation stands if there is one, otherwise the database's, otherwise the export's. If the database and the export hold the same operation in two forms, it uploads the more reduced one. [OPEN: trimmed-is-more-reduced]
- If any two of the three hold different operations at one seq, it refuses, as above.
- It writes no operations into the database. Afterwards, the engine downloads what the database lacks by ordinary discovery.
- Heads count what the database and the export hold together. The end of an export is a safe head (see Log exports).
- If this device's `device` table doesn't know an id, the restore writes a retired status for it, with its head at the end of the last whole change uploaded for it. The export has neither its name nor whether it was retired, and no reader would apply its operations without a status. If that device is still alive, it can rejoin. [OPEN: exports] It may have announced more than the export holds. [OPEN: retired-head-mismatch]

**From a copy of the remote,** the owner copies the objects back into the prefix, with a tool that copies them unchanged and doesn't mirror deletions (`rclone copy`, not `rclone sync`). This needs the keys that the copy was sealed with. Devices then repair their own operations that are missing. A restore from a device with a complete full log fills in the rest and repairs statuses that have fallen behind. Snapshots in the copy are used only if they pass their checks. Running the copy twice when making a backup picks up merged segments that replaced others while it ran.

**Moving a graph** to another bucket or provider uses the same steps:

1. The owner pauses every other device (`ge sync pause`), or leaves it unused, until its entry has been changed.
2. On one device, the owner changes the object storage settings of the graph's configuration entry and restores into the empty remote. The graph id stays the same.
3. The owner changes each other device's entry in the same way and resumes that device. Its own-remote check finds its operations in the new remote, or uploads them again.

Until its entry changes, a device that isn't paused goes on syncing the old remote. If it keeps the full log, it uploads to the new remote whatever it announced to the old one meanwhile. A device that keeps only operations in transit can't. No log can provide these changes to the new remote, so it goes on under a new device id.

What happens to the bookkeeping recorded for the old remote when an entry's remote changes is not settled. This includes the own status's ETag and the heads and ETags in `device`. A head that is too high for the new remote could let the device apply operations that aren't announced there. [OPEN: remote-change-bookkeeping]

**Accepted loss.** Suppose every device of a graph keeps only operations in transit, and there is no export or copy of the remote. If the remote is lost, the history and the changes of devices that are gone are lost, even if every device still has those facts in its tables.

### Merging graphs

**`ge sync join --merge <dir> <graph id>`**, or the Recovery section of the app, merges the graph at `<dir>` (the source) into the target graph. The source may be local, or synced with another remote. A merge makes a **union** of the two logs. It uploads the source's operations under their original device ids, and the source database becomes a device of the target. Nothing is re-added or reissued, and no facts are compared. Different data for one node is an ordinary conflict.

1. **Check.** Any refusal comes before anything changes or is uploaded.
   - The target and its keys pass the same checks as for a new device. No other maintenance may be in progress.
   - A source that already syncs the target's remote is refused. It is already a device of that graph.
   - A source whose own device id the target knows is refused. Support for this can be added later.
   - What to do when the source's own id is already retired in its old remote is not settled. A merge would write a live status under that id. [OPEN: merge-retired-source]
   - The source's log must be complete. A local graph's always is. A synced source that doesn't keep the full log first turns the setting on, after the prompt "merging needs this device's full history of <graph>; it keeps it from now on and downloads about <size> first; proceed (y/n): ". End of input counts as no. `--yes` skips the prompt, and the app shows the same text in an alert. The merge then waits for the backfill, which needs the keys of the source's remote. The setting stays on afterwards. If the log can't be completed, the merge is refused with a readable error that keeps the code.
   - Once the source's log is complete, the merge compares it with the target by the same-operation rule, at every seq that both hold. At the first difference, it refuses and names the device id and the seq. This also downloads the target's segments where the two overlap.
2. **Local step.** One short transaction with `maintenance = 'new-identity'` records the target's graph id in `meta` and sets `mode = 'synced'` and `history_upload = 'union'`. It sets `uploaded_seq` to 0 and clears `uploaded_key`, because the target has announced nothing for this device. If they were kept, the engine would report a loss that never happened. The transaction then clears `maintenance`. This step also changes the configuration entry to the target's remote. What to do after a crash between the database and the configuration change is not settled. [OPEN: merge-configuration-crash]
3. **Upload the log.** For every device id in the source's log, the engine uploads the operations that the target lacks, as uploads of history, sealed with the target's current key. Blobs that they refer to and that it holds come first. For an id that the target knows, this includes operations above the target's head for that id. The source has applied them, so without them it would differ from every other device for good. It uploads its own operations as history through the last one it held at the local step. Then it writes its directory entry and its own status, and uploads as usual. This order, like the next step's, contradicts the rule that a device's status exists before its first segment. [OPEN: status-before-first-segment]
4. **Write the statuses.** If the target has no status for an id, the engine adds its directory entry and writes a retired status. The head is the end of the last whole change that it uploaded for that id. If the target has a status for an id, live or retired, the engine leaves its state as it is. If it uploaded operations above that status's head, it raises the head to the end of the last whole change that it uploaded. A union never retires a live device.

After that, the device syncs the target as any device does, and downloads the operations of the target's other devices. Both the source and the target's devices apply the other side's operations by the ordinary rules, so an import in the other graph's history is one long transaction. Where both sides held the same operation, nothing is dropped, so the source doesn't replay its log.

- The merged graph has the facts and the history of both graphs. Operations keep their own clocks and import flags, so node times are kept too.
- Plain labels with the same text become twins, which can be folded with `mg`. Deduplicating them during a merge is left for after version 1, and so is a smarter merge of copies that diverged long ago.
- The newest snapshot covers none of the added ids, so the size rule makes a new snapshot due (see Compaction and snapshots).
- What a synced source does in its old remote before the merge is not settled: upload its pending changes there, retire there, or neither. Retiring its own id there and then writing a live status under the same id in the target breaks a rule: a device that has read its own status as retired never does that. Doing nothing leaves its unannounced changes out of the old graph. [OPEN: merge-leaves-old-remote]

#### Resuming uploads of history

`history_upload` lets an engine resume an interrupted restore or union. It doesn't hold everything that a resumed union needs: the last own seq at the local step, and which operations the union uploaded above a known head. Suppose the engine crashes after it uploads such operations but before it raises the head. It then finds them already in the target and can't tell that it must raise the head. The sources also don't say how a switch to synced resumes uploading another device's operations. [OPEN: resuming-history-upload]

### Log exports

A **log export** is a directory of plaintext segment files. It is a backup of the log, and reading it needs no key. Exports hold no blobs, since the log is definitive for metadata only. The owner keeps the exports and copies of the remote, and knows where each one is.

`ge log export <dir> <export directory>` writes an export or updates one. `ge` does this itself, without an engine, in one read transaction. `ge sync restore <dir> --from <export directory>` reads one.

```
<export directory>/<graph id hex>/ops/v1/<device hex>/<seq end>-<seq start>-<hash prefix>.seg
```

- A file holds a segment's plaintext (see Object storage): `[1, graph id, device, seq start, seq end, [op bytes …]]`, deterministically encoded, with each operation in its most reduced form. `<seq end>` and `<seq start>` are padded as in segment names. `<hash prefix>` is the first 16 bytes of the BLAKE3 hash of the file's content, as 32 hex digits.
- Files are cut at the same block boundaries as uploads of history. Each is written to a temporary file, flushed, and renamed into place, as blob files are. After that it never changes. If a file of the same name already exists, it is left as it is, since a name holds only one content.
- A later export adds files for new operations. When a larger block is complete, the export writes its file first, and then deletes the smaller files that it covers. A backup tool that copies new files therefore copies each operation only a few times.
- A range that is already exported isn't written again just because its operations have since been reduced. If a reader finds one seq in two files, it uses the more reduced form. [OPEN: trimmed-is-more-reduced]
- An export writes every operation in `op`, except that on a synced graph it stops at `uploaded_seq` for the device's own id. Otherwise, a new identity could renumber operations after they were exported, and restoring both would apply the same changes twice. So an export of a synced graph holds only announced operations, and its end is a safe head. A local graph exports everything, because nothing in it is renumbered.
- A device whose log isn't complete refuses to export unless the command has `--partial`. [OPEN: exports]
- An export holds segment files only: no device names, retirements or heads. [OPEN: exports]
- The operations of a local graph must be durable before the first file is written. The export needs a durable commit that covers everything its read transaction sees. A commit made before that transaction starts isn't enough if another process can write in between. [OPEN: durable-before-handing-on]

`ge sync verify-backup <dir> <backup>` checks an export or a copy of the remote against the heads of the devices' statuses, and reports each missing range of seqs for each device. It checks a copy of the remote only if it has the copy's keys, and it changes nothing. `--from` reads exports but not copies of the remote, which are copied back with the tool that made them. [AGENT CHOICE: backup-check]

**Into a new directory.** When there is no database at `<dir>`, `ge sync restore <dir> --from <export directory>` makes a local graph. It has the export's graph id and a new device id. Its log is the export, and the command replays it. After a total loss, `ge sync add` can then sync this graph, publishing every other id as retired. [OPEN: export-into-new-directory] This still needs rules for exports with gaps, and for changes that are too far ahead of the clock or wait for an upgrade, since a local graph has no engine to retry them. It also needs a rule for devices that are still alive and had announced more than the export holds. [OPEN: export-into-new-directory]

### Running a recovery

Rebuilding, restoring and merging change what an engine works on: its tables, what its remote holds, or its graph id and remote. So a program that runs one of these holds the graph's engine lock during the local step, as an engine would. Then an engine finishes the work, as it finishes any interrupted maintenance.

The commands on a Mac are `ge sync rebuild <dir> [--from-remote]`, `ge sync restore <dir> [--from <export directory>]` and `ge sync join --merge <dir> <graph id>`. On iOS and the Mac, the Recovery section of a graph's sync settings offers the same recoveries. Rotating a key also runs this way (see Encryption). The procedure is:

1. **Check.** No other maintenance may be in progress (`graph-in-maintenance`). The remote must be listable with the stored credentials, except for a rebuild from the device's own log, which needs no network. A recovery refuses on a paused graph and says to resume it first. [OPEN: restore-requirements]
2. **Let go of the graph.** On a Mac, the program running the recovery sets `paused` on the graph's configuration entry, saves it, and posts the configuration notification. `graph-syncd` then flushes and stops that graph's engine, while other graphs go on syncing. The iOS app stops its embedded engine.
3. **Take the engine lock** exclusively, waiting up to 60 seconds and showing "Waiting for the sync service to stop syncing <dir>…". After a timeout, it resumes the graph as in step 5 and fails with `sync-service-busy`.
4. **Run the local step.** If it makes a key, it stores the Keychain item first, and then records `key_pending` in its transaction (see Encryption).
5. **Resume.** On a Mac, clear `paused`, save, post the notification, and only then release the lock. The service is already waiting for it. On iOS, release the lock, reopen the graph's session (its graph id may have changed), and start its engine.
6. **Wait for the outcome,** with progress, by watching the database as a client waits for a blob. A rebuild waits until `maintenance` is clear, a restore until its uploads end, and a merge until the source's log has been uploaded. A recovery that made a key also waits until `key_pending` is gone. If no engine holds the lock after the hand-over time, the program says that the work finishes when the sync service runs (`sync-service-not-running`). It stops waiting, with exit status 0. Interrupting the program stops only its wait.

The local step refuses if other maintenance is in progress, even if the first check passed. A rebuild holds back writes until it ends. A restore changes no tables, and a merge changes the database only in its short local step. Clients can go on writing during their uploads, and an engine resumes an interrupted upload from `history_upload`. [OPEN: restore-requirements]

A recovery and `ge sync pause` use the same `paused` flag. If a recovery stops before it resumes the graph, the entry stays paused. `ge sync resume <dir>` then clears the flag, and the engine finishes the work if the local step was committed. [OPEN: restore-requirements]

On a local graph, a rebuild needs no configuration entry or remote (see Rebuilding). [AGENT CHOICE: rebuild-local-graph]

## Blobs

A **blob** is the content of a data version, stored outside the operation. Its name is the 32-byte BLAKE3 hash of its content, with no algorithm prefix. Set-data refers to the content by hash and size. The same content on two nodes is thus one blob. Another hash algorithm would need a new format version, with a new field or action kind.

### The local store

A blob file is written in this order, so that a file that a committed operation refers to is complete even after a power loss:

1. Write to a temporary file in `blobs/`.
2. Flush it to stable storage (`F_FULLFSYNC` on Apple platforms).
3. Rename it to `blobs/<aa>/<hash>`.
4. Flush `blobs/<aa>/`, and also `blobs/` if `<aa>` was just created, so that the rename is durable.
5. Only then commit the transaction that refers to the blob.

- Blob files are immutable. To edit data, for example with `vi`, a program edits a copy and stores the result as a new blob.
- A file whose content doesn't match its name counts as absent, for uploads, wants and readers alike, and is replaced.
- Programs stream blobs. They never hold a whole blob in memory.
- A failed command may leave a blob file that nothing refers to, and so may a URL import. The command must not delete it: the engine or the app may be about to refer to it, and GraphKit doesn't check the file again inside its write transaction. These files cost only space until blob collection. `ge` checks whether it may write before it reads a file or fetches anything, which avoids most of them.

### Inline content and references

A set-data may carry its content inline, of any size that the operation limit allows (see Operations). A version with inline content needs no blob. Clients read the content from `data.inline` if it is there, and from the blob otherwise.

- A set-data of a current version without inline content promises that the version's blob is in the bucket. A writer must upload the blob first if it writes such a set-data, or if it removes inline content from a stored operation whose version is still current. This holds whatever the size of the content.
- Writers include inline content by default when the content is at most 1 KiB. This is a writer's convention, not part of the protocol. It covers copies by hash too: `mg`, `sd p`, `swd p` and `split` take the content from the source's `data.inline`, so they don't read a blob. If they didn't, a device that started from a snapshot would have only the copy's hash, and no blob would hold its content.
- Trimming a superseded version needs no blob, although a device may upload one (see Compaction and snapshots). Trimming is off in version 1.
- Writers refer to a hash only if they hold its blob or if the hash is current. Version-1 writers already follow this rule, so that blob collection can be added later without first replacing every old writer.

### Uploading

A blob that an own new operation refers to must be uploaded before the segment that contains that operation, so that a device that gets the operation can fetch its blob. This covers every referenced blob, not only those of current versions. Otherwise, a replaced version's content might never reach the bucket and could be lost when its device evicts it. Inline content is never uploaded as a blob by default. The promise about removed inline content still applies.

For each segment, the engine checks with HEAD which referenced blobs are missing and uploads them first (see Discovery and upload). The name is the blob tag (see Encryption). [OPEN: blob-names]

- **Checking content.** The engine computes the BLAKE3 hash of the bytes as it seals them. If the result isn't the expected hash, it abandons the upload and treats the file as absent.
- **Missing everywhere.** If a blob that an own operation refers to is missing both locally and from the remote, it was lost before it was uploaded. The engine records the error, adds a `data lost before upload` notice and uploads the segment anyway, so that the loss doesn't block every later operation. Readers that want the blob get a readable error saying that its data was lost before it was uploaded.
- **Can't be read.** A file that exists but can't be read, because of permissions or an I/O error, isn't lost. The upload fails and is retried with backoff, and an `upload blocked` notice names the file and the error. Uploading the segment without the blob would lose data on other devices although it still exists here. The notice says that deleting the file lets the operations go without it.
- **Junk in the remote.** If a device holds a blob and finds junk under its name, it uploads the blob again and replaces the junk. Otherwise, HEAD would go on finding the name, and the content would never reach the bucket.

**Uploads of history** also upload first each referenced blob that the uploader holds and the remote lacks. A blob that the uploader doesn't hold doesn't hold back its segment. It may still be in the remote, it may have been lost with it, or it may have been lost before its first upload. If the remote lost it, only a device that still holds the file can upload it again. The rule for files that can't be read covers own operations. Whether one holds back an upload of other devices' operations is not settled. [OPEN: unreadable-blob-in-history]

#### Blobs the remote lacks

Every engine can repair missing blobs. A restore, a `remote repaired` repair and the command `ge sync repair-blobs` set `sync_state.blob_repair` on the device where they run. The engine then lists `blobs/v1/` once, without checking each blob with HEAD, and uploads every blob that the graph refers to, that it holds, and that the remote lacks. This also repairs blobs that were lost while their segments survived. [OPEN: missing-blob-uploads]

The engine does this beside its other work, so discovery, uploads, flushing and stopping never wait for it. Its failures have their own backoff, on the same schedule as uploads, and don't delay uploads of operations. After all the blobs have been uploaded, it clears `blob_repair`. [OPEN: missing-blob-uploads]

A restore on one device doesn't set this on the others, although only they may hold some of the blobs. What starts the repair there, in particular on iOS, is not settled. [OPEN: missing-blob-uploads]

### Large blobs

Version 1 doesn't chunk data. Chunked data can be added later with a new action kind or key, and no existing blobs would have to be migrated. A device that hasn't been upgraded defers a chunked write, and everything that its device writes afterwards, until it is upgraded. Whether that is cheap enough to add chunking later still has to be confirmed. [OPEN: chunked-data-later]

Both writers refuse content above 4 GiB (4,294,967,296 bytes) before they store it, with a readable error that keeps the code `blob-too-large`. This applies to local graphs too, since they may be synced later. Version 1 uploads each blob in one request. With padding and the envelope, the largest blob stays below R2's 5 GiB limit for one request. Otherwise, a larger file could be written locally and would then hold back all later uploads of its device. Readers don't enforce this limit. [AGENT CHOICE: blob-size-limit]

### Wants and pins

On a synced device it is normal for a blob to be missing. The app shows it as available remotely until it arrives. A client asks the engine for it with a row in `blob_want`. On a local graph, a missing blob is damage, and reading it gives a readable error.

A row in `blob_want` holds a client's want, reasons to pin the blob, or both. `pinned` has these bits, which can be combined:

| Bit | Reason |
|---|---|
| 1 | pinned singly |
| 2 | pinned by the rule "all" |
| 4 | wanted by a client until it is stored |

Every row has at least one bit set. A blob that is neither pinned nor wanted has no row. Inline content is never wanted as a blob.

**Wanting a blob:**

1. A client registers for the change notification. It must do this before it commits the want.
2. It upserts the row with `pinned = pinned | 4`, sets `wanted_at`, clears `error`, and sets `attempts` to 0. It then posts the notification. Wanting a blob again this way is also how a client retries after an error.
3. It checks the state once, and then after each notification, until the blob file exists, the row records an error, or 30 seconds have passed. `ge` registers with `notify_register_file_descriptor`, so it can wait in GHC's I/O manager.

- If no engine is running, the client fails at once: "can't download the data: the sync service isn't running" (`sync-service-not-running`).
- If the engine stops while the client waits, the client waits for the hand-over time (see Processes on one device). If the blob still hasn't come and no engine holds the lock, it fails: "the sync service stopped before it downloaded it" (`sync-service-stopped`). If another engine holds the lock, the client goes on waiting for it.
- A timeout or a recorded error fails with a readable message that keeps the underlying error.
- Wanting is a write, so clients can't want blobs while `maintenance` is set.

A reader that displays label texts doesn't wait for missing ones (see Labels and system nodes). Label texts have no pin of their own.

**Serving wants:**

- The engine serves rows with bit 4 first, newest first, whether or not they are pinned. Then it serves the other pinned rows, oldest first. So a client never waits behind thousands of pinned blobs.
- When the blob is stored, the engine deletes a row that has neither bit 1 nor bit 2. On a pinned row it sets `present_at` and clears bit 4.
- If a want fails, the engine records the error. It retries with backoff, doubling from 30 seconds to an hour. It keeps this schedule in memory, so after a restart it tries once at once.

**Pins.** `meta.pin_all` is a setting of the device that clients write. While it is on, the engine adds wants with bit 2 for the blobs of versions that arrive, also when they arrive in a loaded snapshot. Blobs near chosen nodes can also be pinned. Turning a rule off or unpinning a blob clears only that reason. The row is deleted only when no bit is left, so a blob stays pinned while another reason remains, and a client's want survives an unpin. Commands and app controls for pinning are in Commands and configuration.

### Fetching

- The engine looks for a blob under the name that its current key's name key gives. Only if it isn't there does it try the names from any other name keys it knows. It knows more than one only after a restore under a new key. [OPEN: blob-names]
- It opens the object while streaming it, and writes each opened chunk to a temporary file in `blobs/`. Before it renames the file, the last chunk must have opened, the padding must be valid, and the content's hash must match. Then it makes the file and its name durable, as for other blob files.
- The engine fetches an object with one GET, or with ranges that all carry `If-Match` with the first response's ETag. Otherwise, one file could mix bytes from two writes of the object.
- An object that fails as junk is fetched a second time. If that fails too, the want records "the stored copy is damaged or was written with a wrong key". Another key is never tried, because the header names the key to use (see Encryption). If the object needs a key that the device lacks, the want records `key needed`. The engine fetches the object again only after the keys it can read with change.

### Collection and eviction

Version 1 keeps all data and all blobs, so compaction never touches `blobs/`. A later command, `ge blob gc`, can delete a blob from the bucket only if all these conditions hold:

- no current data version uses the blob;
- every device that is not retired, paused devices included, has acknowledged the change that stopped using it;
- writers refer to a hash only if they hold its blob or if the hash is current.

It deletes the object by the name that its current name key gives. [OPEN: blob-names] After that, the history still has the content's hash and size, and any inline content is still in its operation. Reading a version whose blob was deleted gives "the content of this version is no longer kept (blob-not-kept)". The command doesn't need snapshots. A snapshot holds only current versions, whose blobs are never collected.

Devices will later be able to evict downloaded blobs that aren't pinned, which iOS will need. That is safe at any time, except for a blob that an own operation that has yet to be uploaded refers to. A blob that is evicted and needed again is wanted again.

Parity data for repairing damaged files is also left for later. It can be an ordinary node whose data is the parity information, marked by a system node, and that needs no format change.

## Processes on one device

Every program on a device opens the same copy of a graph. On a Mac these are `ge`, the sync service and the Mac Catalyst app.

### The database is the channel

**The database is the only channel between processes.** There are no other message formats, sockets or XPC interfaces. Edits are `op` rows in both modes. Wants, retirement requests and rejoin requests are database state too. Clients can read the engine's progress as state: `uploaded_seq`, blob files, and errors on wants. A client changes the state, commits it and posts the notification. If it needs the result, it watches the database until the state it wants holds.

**Notifications.** The Darwin notification `io.github.lehmacdj.graph.changed` means only "the database changed, look again" and has no data. A process posts it after it commits something that another process may care about.

- On receiving it, a process compares `PRAGMA data_version`, which changes only when another connection commits, and reads again whatever it watches.
- The notification only saves waiting. Every process reads the database when it starts, so missing one loses nothing.
- The engine changes the database whenever it changes something that a client may be waiting for, such as an applied operation, a stored blob or a recorded error. This changes `data_version`, which a blob file on its own wouldn't.
- A client that waits registers for the notification before it commits what it waits on. After it registers, it checks the state once, so it can't miss a notification in between.

`sync.lock` and `long-write.lock` aren't channels either. They are lock files because the kernel releases them if their holder crashes. A row in the database couldn't do that. `sync.lock` only says whether an engine is running. `long-write.lock` is described in Writing and applying changes: Waiting writers. [AGENT CHOICE: long-write-lock]

### One engine per database

The process with an exclusive `flock` on `<graph>/sync.lock` is the engine. It syncs the graph and fetches blobs. All the other processes are clients, which read and write the database directly. Two engines would share one device id and race to update `uploaded_seq`, so the lock allows only one.

- Only the service waits to become the engine when another one exits. Any other process that can't take the lock doesn't wait for it, apart from a recovery, which waits a limited time for its local step (see Rebuilding and recovery: Running a recovery).
- **Is an engine running?** A client tests the lock with `LOCK_SH | LOCK_NB`. The test uses a shared lock so that two clients testing at once don't take each other for an engine. If it gets the lock, no engine is running, and it releases the lock at once. On a synced graph, `ge` then warns that its changes aren't being uploaded, and says how many own operations above `uploaded_seq` are pending. This needs no heartbeat, since the kernel keeps the state of the lock.
- A client that waits for a blob may also wait for a shared lock, to learn when the engine stops. As soon as it has the lock, it releases it. An engine that doesn't wait for the lock retries briefly, because a client may hold it for that instant.
- **Hand-over time.** A client may get the shared lock before a service that is waiting to take over, even when one is there. After the engine stops, a client therefore waits 1 second for another engine before it decides that none is running.

| Process | Role |
|---|---|
| `graph-syncd` on macOS | engine; waits for the lock; reads the credentials and the graph keys, and is the only program on a Mac that reads the credential secret |
| Nodal on iOS and iPadOS | embedded engine while the app runs; reads the credentials and the graph keys |
| Nodal on a Mac (Mac Catalyst) | client only, never an engine. It sets the credentials and the service's configuration, and reports if the service isn't running. It makes keys when it enables sync, rotates a key or restores, and may show a key after the device owner authenticates |
| `ge` | client only; never reads credentials or graph keys. `ge sync` runs `graph-syncd` |

### What the engine reconciles

The engine doesn't answer requests. It makes the database and the remote match the state it wants. When it starts, receives a notification or wakes at one of its own times, it looks for anything that differs and fixes it:

- Every own operation is announced: `uploaded_seq` reaches `next_seq − 1`.
- Every wanted blob is in `blobs/`.
- The remote has every own operation that this device holds (see Copies and device identity: When the remote lacks own operations).
- `op` matches `meta.full_log`, by backfilling or deleting rows.
- Unfinished work goes on: maintenance, `key_pending`, `history_upload`, and requests to retire a device or to rejoin. This includes `blob_repair`. [OPEN: missing-blob-uploads]

Own operations wait while the device is paused, rotated out, retired or lacks a key. The chapters on those states say what the engine may still do. It doesn't start work that they forbid.

### The macOS service

The service comes only with the app, and there is no standalone installation. `graph-syncd` is an app-like bundle, `graph-syncd.app`. It has its own App ID, `io.github.lehmacdj.graph-syncd`, and its own provisioning profile. It uses Hardened Runtime and no App Sandbox. It needs the profile because the data protection keychain only allows access to the access group it shares with the app if a profile authorizes the group.

- The Mac Catalyst app embeds the bundle at `Contents/Helpers/graph-syncd.app`. It also embeds `Contents/Library/LaunchAgents/io.github.lehmacdj.graph-syncd.plist`, whose label is `io.github.lehmacdj.graph-syncd` and whose `BundleProgram` is `Contents/Helpers/graph-syncd.app/Contents/MacOS/graph-syncd`.
- When the app starts, it registers the agent with `SMAppService.agent(plistName:)`. macOS asks the user to allow it under Login Items. The Mac app is a Catalyst build because `SMAppService` is available on macOS and Mac Catalyst but not on iOS. The iOS build doesn't include the agent.
- The app makes the symbolic link `~/Library/Application Support/graph-syncd/program` point to the executable inside its embedded bundle. Turning the service off removes the link if it points into the app. `ge sync` runs that executable, so `ge` can sync only while the app's service is installed (see Commands and configuration).

The user picks a graph's directory in the Mac app once, and the app keeps a security-scoped bookmark. The service is a separate program and doesn't share that bookmark. macOS protects Documents, Desktop, iCloud Drive and some other folders from programs the user hasn't approved. Graphs on a Mac therefore live outside these folders, for example in `~/Graphs`, where `ge`, the service and the app can all reach them.

**Configuration changes.** The service keeps running even if no graphs are configured. Before it first reads its configuration and credentials, it registers for the Darwin notification `io.github.lehmacdj.graph-syncd.configuration-changed`. Programs that change either one post this notification after the change. The service combines bursts of notifications. It reads both again and then:

- flushes and stops the engine of an entry that was removed, paused or changed;
- starts the engine of an entry that is new, changed or no longer paused, which waits for that graph's lock;
- restarts the engines that need credentials, if those changed.

The service stops on request after it flushes its pending operations. The fields of the configuration and the Keychain item for credentials are in Commands and configuration.

### The iOS app

On iOS, each graph directory is in the app's own Application Support directory, never in iCloud Drive. The embedded engine runs while the app runs.

When the app goes to the background, the engine cuts a segment and finishes uploading it under `beginBackgroundTask`. Later, a `BGAppRefreshTask` uploads anything still pending and looks for remote changes. Each such upload must end with the status write. Without it, the uploaded segments are announced only after a later status write. Applying large groups has no separate rule (see Writing and applying changes: Long transactions). [AGENT CHOICE: ios-large-groups]

## Object storage

A synced graph lives in an object storage bucket that all of the owner's devices reach. The bucket holds the complete operation log, the blobs, and the small objects that the protocol uses for its own bookkeeping. Every object is encrypted (see Encryption).

### Layout

Everything for a graph lives under `<prefix>/<graph id hex>/`. The prefix is chosen in the sync configuration, has no leading or trailing `/`, and may be empty (then keys start with the graph id). All hex is lowercase.

The object names below are **(permanent)**. [OPEN: object-names] The names inside `snapshots/v1/` belong to snapshot format 1 (see Compaction and snapshots: What is permanent). "Kind" is the envelope kind (see Encryption: Object kinds).

| Object | Name under `<prefix>/<graph id hex>/` | Kind |
|---|---|---|
| segment | `ops/v1/<device hex>/<seq end>-<seq start>-<tag prefix>.seg` | 1 |
| blob | `blobs/v1/<blob tag hex>` | 2 |
| key record | `keys/v1/<key id hex>.key` | 3 |
| supersession record | `keys/v1/<old key id hex>.next-<new key id hex>` | 4 |
| device status | `devices/v1/<device hex>` | 5 |
| device directory | `devices/v1/directory` | 6 |
| snapshot manifest | `snapshots/v1/<total>-<vv name>/manifest-<tag prefix>.snap` | 7 |
| snapshot part | `snapshots/v1/<total>-<vv name>/<part>-<tag prefix>.part` | 8 |

- `<seq end>` and `<seq start>` are zero-padded to 20 digits. Segment names start with the last seq they contain, so every segment holding operations above some seq sorts after that seq. That is how discovery finds a merged segment whose range starts below what the reader already has, and segments that were uploaded out of order. [OPEN: object-names]
- `<tag prefix>` is the first 16 bytes (32 hex digits) of the object's content tag, a keyed hash of its plaintext (see Encryption: Names). A retried upload therefore writes the same name, and the name reveals nothing about the content to anyone without the key. [OPEN: random-or-deterministic-sealing]
- `<blob tag hex>` is the blob's full tag, 64 hex digits. [OPEN: blob-names]
- `<total>`, `<vv name>` and `<part>` are defined under Compaction and snapshots: Snapshot layout.

The `v1` path component is the object format version, which includes the envelope. [OPEN: object-names] A new envelope version or a new plaintext format uses a new component, such as `ops/v2/`, and readers of version 1 never read it. [OPEN: object-names]

### Content-named objects and bookkeeping objects

**The name of a content-named object or of a key record or supersession record never holds two different plaintexts (permanent).** [OPEN: object-names] The content-named objects are segments, blobs, and snapshot manifests and parts. Their names come from their content, so the rule holds by construction. It holds for key and supersession records because their writers never replace them, except to repair junk (see Encryption: Writing records).

- Retried uploads, `uploaded_key`, compaction and concurrent snapshot builders all rely on this rule.
- The bytes under such a name may change. A retried upload, or a second compactor of the same block, may put different bytes with the same plaintext there, because each write draws a new salt. [OPEN: random-or-deterministic-sealing] Writers that hold different keys may do the same.
- Statuses and the directory are named by role instead. They are overwritten in place, and their plaintext changes. Every write of one is conditional, which is what orders its versions (see Conditional writes).

### What a provider must offer

The default provider is Cloudflare R2, through its S3 API. Any S3-compatible store that offers the following works too:

- `PUT`, `GET`, `HEAD` and `DELETE`. Deleting a key that is already gone succeeds.
- A read or a listing that starts after a write has completed sees that write.
- Listings in ascending order of key, paginated by continuation token (1,000 keys a page on R2 and S3), with a start position and a delimiter. They return each key's ETag, size and `LastModified`.
- Conditional writes: `If-Match` with an ETag and `If-None-Match: *`, checked atomically against the committed object. Each successful write returns the new ETag.
- Conditional reads: a `GET` with `If-None-Match` and an ETag, which answers 304 when the object has not changed. Readers also use the object's `LastModified` from responses.
- Ranged reads that carry `If-Match`.
- A `Date` header on responses, which the engine uses to notice clock skew (see Identifiers and clocks).

Where there is a batch delete (`DeleteObjects` on R2 and S3, up to 1,000 keys), compaction uses it. Nothing in the protocol depends on whether a listing's start position is inclusive.

Every engine's credential must allow reading, listing, writing and deleting objects. Compaction and snapshot pruning need the right to delete.

**Azure Blob Storage** has no S3 endpoint. If it is used, GraphKit gets a native backend for it, not a gateway or a self-hosted S3 server. Its REST API has everything the protocol needs:

- Put Blob takes `If-Match` and `If-None-Match` (`*` fails if the blob exists) and fails with 412. Get Blob and Get Blob Properties take `If-None-Match` and answer 304.
- List Blobs lists in alphabetical order, with each blob's `Etag` and `Last-Modified`, up to 5,000 a page with an opaque `NextMarker`. Since version 2023-05-03 it takes `startFrom`, which is inclusive where S3's `start-after` is exclusive, so the backend skips an exact match.
- The account must not have a hierarchical namespace, which sorts `/` differently.
- It is treated as having no batch delete, so compaction deletes key by key.
- An ETag changes at every write, whatever the bytes. Nothing may rely on equal bytes keeping an ETag.

Each device has its own credential, so that one device can be cut off. On R2 and S3 that is one token per device. Azure has two ways, and the choice limits the number of devices:

- A service SAS bound to a stored access policy can be revoked, but a container holds at most five policies, so this allows at most five devices per container. An ad hoc SAS can only be revoked by rotating the account key, which revokes every device.
- An Entra ID service principal per device has a role on the container and is revoked by deleting it. The backend then fetches OAuth tokens.

Storing the credentials is under Commands and configuration.

**`file:` endpoints.** An endpoint may be a `file:` URL of a local directory that holds buckets, with the same semantics as object storage. It checks and performs each conditional write under a lock. Tests use it to sync processes on one machine without a network. Objects are encrypted there too, with a fixed test key.

### Conditional writes

Every write of a status or of the directory is conditional. It carries `If-Match` with the ETag of the version that the writer last read or wrote, or `If-None-Match: *` when it knows of none. After a successful write the writer records the new ETag. Key and supersession records are written with `If-None-Match: *` (see Encryption: Writing records). Content-named objects need no condition, since a name holds one plaintext.

- **412** means that the condition failed. The writer reads the object again and decides by what it finds. For the device's own status, see Discovery and upload: When a status write is refused. For another device's, see Retiring, pausing and rejoining: Retiring another device. For the directory, see Devices and the directory: The directory.
- **409, 429 and server errors** never count as another writer having won, and never as success. They are retried with backoff after reading the object again. (S3 may answer 409 to concurrent conditional writes, and R2 answers 429 when one key is written more than about once a second.) [OPEN: conditional-write-failures]
- **404 on a write of the device's own status** means that the status was lost. The engine runs the checks for lost own operations (see Copies and device identity) and then creates the status. [OPEN: conditional-write-failures]
- **A directory write whose response was lost** is repeated after reading the directory again. Adding an id that is already there changes nothing, so the repeat is harmless. [OPEN: conditional-write-failures]
- **A status write whose response was lost** shows up as a 412 at the next write, and is handled as one.

### Segments

A **segment** holds consecutive operations of one device. Its plaintext is a deterministically encoded CBOR array **(permanent)**: [OPEN: operation-encoding]

```
[ 1 (format version), graph id (bytes16), device (bytes16),
  seq start, seq end, [ op bytes ... ] ]
```

Each operation is a CBOR byte string that holds its original encoding, or a more reduced form of it (see Operations). Segments need not align with changes: a group's parts may lie in several segments. A merged segment (see Compaction and snapshots) is an ordinary segment **(permanent)**. [OPEN: compaction-permanent-points]

**Size.** A segment's plaintext is at most the operation limit plus 1 KiB, which is 4 MiB plus 1 KiB, and a larger segment is invalid **(permanent)**. [OPEN: operation-limit] [OPEN: operation-limit-scope] [OPEN: segment-cap] [OPEN: compaction-permanent-points] The segment limit holds whatever the format versions of the operations inside. Whether the operation limit also binds later format versions is not settled: a segment within its limit can hold an operation up to about 1 KiB over the operation limit. [OPEN: operation-limit-scope] The extra 1 KiB is room for the framing (about 60 bytes) of a segment that holds one operation of the maximum size. Writers and compactors keep the whole plaintext of every segment with more than one operation within 4 MiB (4,194,304 bytes), framing included. [OPEN: segment-cap] [OPEN: integer-and-segment-limits] The framing counts because each operation has a length prefix of 1 to 5 bytes: 40,000 operations of 100 bytes carry about 80 KiB of prefixes, which would exceed the reader's bound.

#### How readers check a segment

A name whose seq start is 0, or greater than its seq end, is not a segment. The engine skips it, never fetches it, and reports it once with an `invalid segment` notice.

Before applying anything from a segment, a reader opens the envelope (see Encryption: Opening an envelope), which includes checking the name's tag prefix. It then checks the plaintext:

- its graph id is the remote's;
- its device and seq range match the name;
- it holds exactly the operations from seq start to seq end of that device, in order, each with that device and seq (read from the operation's keys 1 and 2, see Operations);
- every integer is below 2^63, and the plaintext is within the size limit above.

The outcomes are:

- **Invalid.** A segment that fails a check is not applied, and the engine adds an `invalid segment` notice. An operation whose keys 0, 1 and 2 cannot be read has no identity, so it makes its whole segment invalid. Any other invalid operation does not (see Operations).
- **Unknown format version.** A segment that opens, but whose plaintext names an unknown format version, is not applied, and the engine reports that an upgrade is needed. An unknown envelope version is junk instead.
- **Needs a key.** A segment sealed with a key the reader does not hold is passed over (see Encryption: Objects that need a key).

A segment's name holds one plaintext, so while it runs an engine fetches an invalid segment, or one of an unknown format version, only once and not at every discovery. Junk is the exception, since it may be damage from transit. An object that opens as junk is fetched once more in the same run, and is invalid only if the second fetch gives junk too. The limit is needed because an object that was never a segment also fails every time, and must not keep the own-remote check from ever passing: discovery and upload wait for that check. Until the second fetch, junk counts as a failed download:

- In discovery, it is retried with the download backoff, after the other devices' segments of that discovery have been applied.
- In the own-remote check, it is retried with that check's backoff.
- When a discovery runs that check because of something under the device's own id, the discovery fails before it applies anything, since a copy must take its new identity first.

## Encryption

Everything in object storage is encrypted and authenticated on the device, with keys the provider never sees. That covers segments, blobs, key records, supersession records, statuses, the directory and snapshots. There is no unencrypted mode: tests use a fixed test key.

The local database with its log, the blob files and log exports are not encrypted by the protocol. The operating system's file protection covers them.

### Primitives

Format version 1 encrypts with ChaCha20-Poly1305 (RFC 8439: 32-byte key, 12-byte nonce, 16-byte tag). [OPEN: cipher-and-kdf] It derives keys and names with HKDF (RFC 5869) and HMAC (RFC 2104), both with SHA-256. **(permanent)** [OPEN: cipher-and-kdf] These, with SHA-256 for the key code's check, are the only cryptographic functions of the encryption layer.

- In Swift they all come from CryptoKit (`ChaChaPoly`, `HKDF<SHA256>`, `HMAC<SHA256>`, `SHA256`), and random bytes come from `SecRandomCopyBytes`. This is a requirement: the app's encryption is then limited to the operating system's, which needs no export documentation in App Store Connect.
- BLAKE3 stays the content hash that names data. It is never used as a cipher, a key derivation or a MAC.
- The Haskell implementation uses `crypton` (`Crypto.Cipher.ChaChaPoly1305`, `Crypto.KDF.HKDF`, `Crypto.MAC.HMAC`) only for the shared test vectors, since the CLI never talks to object storage. The encryption layer adds no Swift dependency.

Below, `‖` is concatenation. `hkdf(ikm, salt, info, n)` is HKDF-SHA256 (extract with `salt`, then expand with `info` to `n` bytes). `hmac(k, x)` is HMAC-SHA256 (32 bytes). Every `info` string is ASCII and part of this specification.

### Graph keys

A **graph key** is 32 bytes from the system's cryptographic random source. It belongs to exactly one graph id and is never used for another graph, so rotating or restoring one graph never touches another. There is no passphrase: the provider holds all the ciphertext and could guess one offline, and CryptoKit has no Argon2.

A graph has one key at first. It gains one with every rotation [OPEN: rotation-confirmation] and with every restore that starts a key. Its graph id never changes.

From a graph key `K` of the graph with id `G` (16 bytes) come **(permanent)**: [OPEN: envelope-and-derivations]

- its **key id**, `hkdf(K, G, "io.github.lehmacdj.graph v1 key id", 16)`, which names the key in headers, object names, the Keychain and messages, and reveals nothing about it;
- its **encryption key**, `E = hkdf(K, G, "io.github.lehmacdj.graph v1 object encryption", 32)`.

### Names

Every graph key has a 32-byte **name key** `N`, which its key record carries. Names are computed with it:

- The **content tag** of an object of kind `k` with plaintext content `C` is `hmac(N, k ‖ C)`, with `k` as one byte. Segments, snapshot manifests and snapshot parts carry its first 16 bytes in their names. **(permanent)** [OPEN: random-or-deterministic-sealing]
- The **blob tag** of the blob whose BLAKE3 content hash is `H` is `hmac(N, 2 ‖ H)`. It depends on the content only through `H`, so a device computes a blob's name from the set-data action alone. It is keyed so that the provider cannot test whether it holds a file it can guess. **(permanent)** [OPEN: blob-names]
- The **vv tag** of a version vector `V` is `hmac(N, 9 ‖ V)`, with `V` encoded as in a snapshot manifest. The domain byte 9 is not an object kind. It only names snapshot directories. **(permanent)** [OPEN: envelope-and-derivations]

Name keys follow the chain of keys **(permanent)**: [OPEN: blob-names] [OPEN: rotation-confirmation]

- The first key `K₁` of a graph has `N = hkdf(K₁, G, "io.github.lehmacdj.graph v1 object names", 32)`. [OPEN: blob-names] [OPEN: envelope-and-derivations]
- A key made by a rotation has the name key of the keys it replaces, so names never change at a rotation. [OPEN: blob-names] [OPEN: rotation-confirmation]
- A key made by a restore has the name key of the restore's current key, if it has one. A restore that holds no key of the graph derives a name key from the new key, as for a first key, because a name key is known only from a key record or from the first key. It holds none when every key is lost, and also when every key record is. [OPEN: blob-names] [OPEN: rotation-confirmation]

A device that holds any key of a chain gets that key's name key from its record. Writers use the name key of their current key. A device knows more than one name key only when it holds keys from both sides of a restore that started a new name key. [OPEN: blob-names]

**Finding a blob.** A reader looks for a blob under the name that its current key's name key gives. Only if nothing is there does it look under the names that the other name keys it knows give. `ge blob gc`, when it is built, deletes a blob by the name that its current name key gives. [OPEN: blob-names]

### Object kinds

Every object is an envelope of one kind, which its name implies. The kind numbers 1 to 8 are **(permanent)**: 1 segment, 2 blob, 3 key record, 4 supersession record, 5 device status, 6 device directory, 7 snapshot manifest, 8 snapshot part. [OPEN: envelope-and-derivations] Objects defined later take the next numbers.

Every envelope has a 32-byte **salt**, taken from the random source and chosen anew for each write, whatever its kind. [OPEN: random-or-deterministic-sealing]

- A fresh salt gives a fresh object key, so no key and nonce ever seal two different chunks, except with negligible probability. That holds whatever the bytes are. [OPEN: random-or-deterministic-sealing]
- The salt reveals nothing about the content. In particular, a holder of a replaced key cannot test guesses of a status or of the directory against it. [OPEN: random-or-deterministic-sealing]

### Envelope

An envelope is a 53-byte header followed by the sealed body. The header, chunk size, nonce layout, associated data, framing and padding are **(permanent)**. [OPEN: envelope-and-derivations] The chunk size is also open. [OPEN: chunk-size]

| Offset | Size | Field |
|---|---|---|
| 0 | 3 | magic: the ASCII bytes `gso` |
| 3 | 1 | envelope version, `1` |
| 4 | 1 | kind |
| 5 | 16 | key id of the graph key used |
| 21 | 32 | salt |

- **Object key.** `hmac(E, kind ‖ salt)`, with the kind as one byte and `E` the encryption key of the graph key that the header names.
- **Framed plaintext.** The content length `L` as an 8-byte big-endian unsigned integer, then the content (`L` bytes), then zero bytes up to the padded length `P = padmé(L + 8)`.
- **Chunks.** The framed plaintext is cut into chunks of 65,536 bytes. The last chunk holds the remaining 1 to 65,536 bytes. [OPEN: chunk-size]
- **Sealing.** Chunk `i` (from 0) is sealed with ChaCha20-Poly1305 under the object key. The nonce is `i` as an 11-byte big-endian integer, followed by the byte `1` for the last chunk and `0` for every other. The associated data is the 53 header bytes.
- **Body.** The sealed chunks in order, each its ciphertext followed by its tag. An envelope is `53 + P + 16·⌈P / 65536⌉` bytes. [OPEN: chunk-size]

**Padding** is Padmé. For `n ≥ 2`, `padmé(n)` rounds `n` up to a multiple of `2^(e − s)`, where `e = ⌊log₂ n⌋` and `s = ⌊log₂ e⌋ + 1`. It adds at most 12% (about 3% from 64 KiB up), and leaves about `log₂ log₂ n` bits of a length visible. The format fixes it, so writers have no choice.

### Opening an envelope

A reader opens an envelope against the kind that its name implies, and checks in this order:

1. The magic is right, and the length is at least `53 + 8 + 16`. Otherwise the object is **junk**.
2. The envelope version is `1`. Otherwise it is junk, not a sign that an upgrade is needed. A newer envelope has its own path component. This byte is not authenticated, so anyone with a credential could otherwise raise that report, or make a device take a new identity through the own-remote check. The format check finds newer formats (see Discovery and upload).
3. The kind is the one the name implies. Otherwise it is junk.
4. The key id names a key the reader can read with (see Finding the keys). If not, the reader lists `keys/v1/` again, once per key id per run. If a key record for that id is listed, the object **needs a key**. Otherwise it is junk.
5. The chunk count and `P` follow from the length. Every chunk opens. The chunk whose nonce ends in `1` is the last, and the object ends right after it. `L + 8 ≤ P`, `P = padmé(L + 8)`, and the padding is zero. Otherwise it is junk.
6. The name agrees with the opened content, using the name key of the key the header names. For a segment, manifest or part, the name's tag prefix is the first 16 bytes of the content tag. [OPEN: random-or-deterministic-sealing] For a blob, the BLAKE3 hash of the content is the wanted `H`, and the name is the blob tag. [OPEN: blob-names] For the other kinds, the plaintext names its object, and the reader compares that with the object's name (see Key records, and Devices and the directory). Otherwise it is junk.

An object that is junk by step 1, 2, 3, 5 or 6 is fetched once more in the same run, since it may have been damaged in transit. It is invalid only if the second fetch fails too, and then stays invalid for the rest of the engine's run. An object that passes every step was written by a holder of the key for this graph, this kind and this content. Nothing in it was cut off, reordered or swapped with another object. Statuses and the directory can still be replaced by an older version of themselves.

**Why these rules are enough.** ChaCha20-Poly1305 does not commit to its key: a ciphertext can be made that opens under two keys. But a reader never tries keys. It takes the one key whose id the header names, that id is a hash of the key, and the header is authenticated with every chunk. Each object key seals one object's chunks, each under its own nonce, and a chunk is 1,024 cipher blocks, far below the cipher's limits. [OPEN: chunk-size] Steps 1 to 4 read bytes that are not authenticated yet, so they may lead only to "junk" or "needs a key".

### Objects that need a key

An object that needs a key is not junk, and it is not used. It never counts as invalid. It is listed or read as usual, but fetched again only when the set of keys the engine can read with changes.

The engine adds a `key needed` notice that names the key id, with one exception. If a key record it can open lists that key id as lost, a restore has given those objects up, and they are passed over silently. Otherwise every device would show the notice for good after such a restore.

- **Segment:** passed over. The reader goes on with the device's other listed segments. The device's operations wait only from the first seq that no readable segment holds, since the version vector cannot pass that seq. So a merged segment under a key the reader lacks costs nothing while the segments it merged still exist.
- **Status or directory:** what the reader recorded from its last readable version stays in force. A device's head stays where the reader last read it, and the reader applies that device's operations through it.
- **Snapshot:** skipped, as one that fails its checks.
- **Blob:** the blob's want records `key needed`.

The own-remote check handles one case differently: an own segment above `uploaded_seq` that needs a key (see Copies and device identity).

### Sealing and opening in pieces

Every envelope can be sealed and opened one chunk at a time. Blobs are always streamed and never held whole in memory. (Version 1 does not split a blob into several objects. See Blobs for that and for the largest blob a writer accepts.)

- **Sealing a blob.** The engine checks the file's hash before it starts, and takes `P` from the file's size and the name from `H`. It hashes the bytes again as it seals them. If the result is not `H`, it abandons the upload and treats the file as one whose content does not match its name. This keeps wrong content out of the bucket if the file is damaged between the two reads.
- **Opening a blob.** Each opened chunk is written to the temporary file in `blobs/` and hashed. The file is renamed into place only after the last chunk has opened, the padding has been checked and the hash has matched.
- **Fetching.** An object is fetched with one `GET`, or with ranged `GET`s that all carry `If-Match` with the first response's ETag, as a resumed download does. An overwrite with equal plaintext between two requests then cannot mix the bytes of two writes.

A blob object that opens, but whose content does not hash to `H`, is junk. After the second fetch, its want records the failure ("the stored copy is damaged or was written with a wrong key"). A device that holds a blob and finds junk under its name uploads the blob again, replacing the junk. Otherwise the `HEAD` before every upload would find the name taken, and the content would never reach the bucket.

### Key records

For every key `K` of a graph, the bucket holds a **key record** at `keys/v1/<key id hex>.key`. [OPEN: rotation-confirmation] It is an envelope of kind 3 sealed with `K` itself. Its content is a deterministically encoded CBOR array **(permanent)**: [OPEN: rotation-confirmation]

| Index | Field | Type |
|---|---|---|
| 0 | format version, `1` | uint |
| 1 | graph id | bytes(16) |
| 2 | key id of `K` | bytes(16) |
| 3 | name key `N` of `K` | bytes(32) |
| 4 | older keys: `[key id, graph key]` for every key of the graph that its writer could read with, ascending by key id | array of `[bytes(16), bytes(32)]` |
| 5 | lost keys: the key ids of keys that this key replaces and its writer could not read with, ascending | array of bytes(16) |

A reader checks that:

- field 2 agrees with the header's key id and with the name;
- field 1 is the remote's graph id;
- each older key's id is the one derived from that key;
- field 3 equals the name key in the record of each older key it lists, when the reader can open that record. [OPEN: blob-names] As written, this makes a correct record junk if its writer can read keys with different name keys, for example after a lost key is found again. [OPEN: name-key-check]

A record that fails is junk, and the engine adds an `invalid key record` notice.

A first key's record lists no older and no lost keys, and its field 3 is derived from the key itself. Field 5 is non-empty only for a key that a restore made. Key records have no field for refusing objects that a replaced key seals after a rotation. [OPEN: refuse-old-key-objects]

A key that a device holds is a key of this graph exactly when its record is listed under the graph's `keys/v1/` and opens.

**Replacing.** A key **replaces** every key that its record lists in field 4 or field 5, and every key that those keys replace. A record lists only keys that existed before its own key was made, so replacement has no cycles. Compaction's deletion rule uses this relation. [OPEN: rotation-confirmation]

### Supersession records

When a key `K'` replaces a key `K` that the maker of `K'` holds, the bucket holds `keys/v1/<K id hex>.next-<K' id hex>`. It is an envelope of kind 4 sealed with the old key `K`. Its content is the deterministically encoded CBOR array `[1, graph id, K id, K' id]` **(permanent)**. [OPEN: rotation-confirmation] A reader checks it against its name and header as it checks a key record. [OPEN: rotation-confirmation]

The record carries no key material. It tells a holder of `K`, authentically, that `K'` has replaced it. Its one reader is a device that holds `K` but not yet `K'`, and so cannot open the record of `K'`. A device that holds `K'` learns the same from the record of `K'`. A supersession record whose new key has no listed key record is ignored. [OPEN: rotation-confirmation]

### Writing records

Only the steps under Starting to use a key write key and supersession records, and these records are never replaced. A writer writes one with `If-None-Match: *`. If that fails because the name exists, the writer fetches the object and overwrites it only if it is junk. So each such name holds one plaintext. [OPEN: rotation-confirmation]

### Finding the keys

An engine works out its graph's keys from two things: the graph's key items in the Keychain (see Keys on devices), and the graph's `keys/v1/` listing. It does so:

- when it starts, before the own-remote check, its first discovery and its first upload;
- at each occasional format check;
- when an object names a key id that the engine cannot read with.

While it lacks a key it needs, it also reads its Keychain again at every discovery and whenever the app comes to the foreground, since iCloud Keychain may have delivered the key. [AGENT CHOICE: keychain-recheck] Reading the Keychain is local and makes no request.

1. **Held keys** are the key items whose key record is listed and opens. An item of this graph whose record is not listed is an **unrecorded item**. An engine never reads or writes with it, and only a restore uses it (see Keys in a restore).
   - An engine with no held key does not sync the graph. It uploads and downloads nothing, and its own operations wait in `op`. It records `key needed` ("this device doesn't have the graph's key yet; it arrives through iCloud Keychain from a device that syncs the graph").
   - Each engine also remembers, in its `sync_state`, the id of the key it last wrote with. If that key is no longer a held key because its record is gone from the bucket, the engine uploads nothing. Instead of `key needed`, it records `remote lost its keys` ("the remote no longer holds this graph's key records; restore it with ge sync restore"). It makes no key itself, and waits until a restore starts a new one. This also covers a remote whose `keys/v1/` lists nothing at all. Otherwise, after the newest record was deleted or an old copy of the remote was copied back, every engine would go back to a replaced key without a notice. [OPEN: newest-key-record-gone]
2. The keys it **can read with** are the held keys and, transitively, the older keys that their records list. It keeps them in memory for the run. [OPEN: rotation-confirmation]
3. A held key is **superseded** in either of two cases: a key record the engine can open says that its key replaces it, or a supersession record for it is listed and opens with it. The first case is needed because anyone with a credential can delete a supersession record. [OPEN: rotation-confirmation]
   - The **current key** is the held key with the largest key id (compared as bytes) among those that are not superseded. The engine seals every object it writes from then on with the current key, and names it with that key's name key. [OPEN: rotation-confirmation]
4. If every held key is superseded, the device is **rotated out** until the newer key reaches its Keychain. [OPEN: rotation-confirmation]
   - It stops uploading and writes no status, and it records `key needed`, naming the newer key id. Its own operations wait in `op`, so nothing is lost. This way nothing new is sealed with a key that may be in the wrong hands. [OPEN: rotated-out-device]
   - It goes on applying the segments sealed with keys it can read with, through the heads it last read. Statuses written after the rotation need the new key, so its view of the graph usually stops moving soon after theirs does.

A record that does not authenticate (junk, or one sealed with a key the reader cannot read with) can neither supersede a key nor change the current key. A status or the directory is sealed with its writer's current key too, and a device without a current key writes neither. A restore and a union seal the statuses they write for other devices with their current key.

### Starting to use a key

Three things make a key: switching a graph to synced (its first key), a rotation [OPEN: rotation-confirmation], and a restore that starts a key. Each makes it in the step that runs while holding the engine lock (see Rebuilding and recovery). That step generates the key and stores its Keychain item. Only then does it record the key id in `sync_state.key_pending`, in the step's transaction. If the item cannot be stored, the step fails and changes nothing.

While `key_pending` is set, the engine uploads nothing else. It first does these steps, each of which is idempotent:

1. It writes the pending key's record, unless it is already there.
   - Its older keys are every key the engine can read with. For a restore, they also include every unrecorded item of the graph. A first key has none.
   - Its lost keys are the ids of the records listed under `keys/v1/` that the engine cannot open. Only a restore can have any.
   - Its name key is that of the engine's current key if it has one, and otherwise the one derived from the pending key (see Names).
2. It writes a supersession record to the pending key from each held key that the pending key's record, as it now stands in the bucket, lists as older. A first key has none, and neither does a restore that holds no key. The list is read back from the record so that the two agree even if a key arrives, or is superseded, between the steps or around a crash. [OPEN: rotation-confirmation]
3. It deletes `key_pending`, in a transaction of its own.

A key record therefore always exists before any object sealed with its key, and an engine that crashes resumes from `key_pending`. If the step's transaction does not commit, its Keychain item never gets a record and stays an unrecorded item. Engines ignore it. A later restore lists it as an older key, which is harmless, since it sealed nothing.

### Rotating the key

A rotation makes everything written from then on unreadable to anyone who holds only the old keys. It goes forward only: nothing is rewritten. Every holder of a newer key can still read what older keys sealed, through the key records. A rotation is a user action on one device: `ge sync rotate-key <dir>`, or "Replace this graph's key" in the app. It runs as a recovery does: the host lets go of the graph, the local step makes the key and sets `key_pending`, and the host resumes. The command waits until `key_pending` is gone. [OPEN: rotation-confirmation]

- Every other device goes on writing with the old key until it finds the rotation. That happens at its next start or format check, or as soon as it fetches an object sealed with the new key, such as the rotating device's next status. [OPEN: rotation-confirmation]
- From then on it writes with the new key if iCloud Keychain has delivered it. Otherwise it is rotated out until it arrives. [OPEN: rotation-confirmation] [OPEN: rotated-out-device]
- Objects written with the old key in the meantime are valid, and every device applies them. No reader refuses an object because a replaced key sealed it: cutting off a lost device is done by revoking its credential. [OPEN: refuse-old-key-objects]
- Segments are cut from plaintext operations and sealed only when they are uploaded, so operations that waited are uploaded under the new key.
- Old segments are never re-encrypted on purpose. [OPEN: re-encrypt-after-rotation] An ordinary merge still seals its output with the compactor's current key. Compaction never touches blobs, so a blob stays under the key that first sealed it.
- Paused devices learn of the rotation when they resume. Retired devices never need to. [OPEN: rotation-confirmation]

**Two keys started at once** (two rotations, two restores, or one of each). Both new keys get records, and both supersede the old keys that their makers held. iCloud Keychain carries both to every device. Every device then takes the one with the larger key id as current, and both stay readable. Until a device holds both, objects sealed with the one it lacks need a key, so their changes are delayed, never lost. The user has nothing to do. [OPEN: rotation-confirmation]

### Keys in a restore

Rebuilding and recovery gives the steps of a restore. This section says which key a restore uses. A restore uploads under the graph's own id and seals everything it uploads with one key. It finds the keys as an engine does, without first requiring the key it last wrote with to be held, and compares the two logs before it makes or records a key. Then:

- **Every item has a record.** If it has a current key, and every key item of this graph in its Keychain has a listed record, it uses the current key.
- **Some item has no record.** The bucket lost records, or a copy of the remote from before a rotation was copied back. The restore starts a new key and never goes back to a key that may have been replaced. The new record lists every key the restore can read with and every unrecorded item as older keys, and every listed record it cannot open as lost. The new key takes the name key of the restore's current key if it has one. Otherwise it has a name key of its own. Blobs still in the bucket under the old names are then not found again, even though their keys are held, and they count as blobs that no device holds. [OPEN: blob-names]
- **No key item at all.** The restore starts a new key with a name key of its own. Its record lists the key ids of any records still under `keys/v1/` as lost keys. This is a **restore under a new key**. It asks first, saying that blobs no device holds stay unreadable, and that this is right only when no device has a key any more.

One case is not specified yet: every item has a listed record, but the device has no current key, for example because it is rotated out. [OPEN: restore-while-rotated-out]

**Objects sealed with lost keys** are kept. [OPEN: restore-under-new-key]

- Readers pass over them silently (see Objects that need a key). If a lost key turns up later, its objects can be read again. [OPEN: restore-under-new-key]
- A compactor never deletes a segment it cannot open, so the unreadable segments stay. A block that such a segment overlaps is never merged. Restores cut their uploads at block boundaries, so this affects only the blocks that were incomplete at the restore. [OPEN: restore-under-new-key]
- The unreadable blobs stay too, because blob collection never computes their names. Unreadable snapshots go: once a usable snapshot has a larger total, they are pruned. [OPEN: restore-under-new-key]

**When another device still has an old key.** A device cannot tell that every copy of a key is lost, only that its own Keychain has none. Suppose another device still holds an old key but not the new one. It cannot open the new key's record, and nothing supersedes its key, so it goes on writing with the old key. The restored side passes over its objects, which need a key. The other device shows `key needed` for the new key, which seals every status written after the restore. Nothing is lost. Once iCloud Keychain brings either key to the other side, the new key's record makes every device follow the new key, and the objects that were passed over are read.

- A log export is plaintext, and a restore seals its operations when it uploads them. A copy of the remote that is copied back is used as it is, and needs the keys it was sealed with.
- The other devices find the new key's supersession records and follow it as after a rotation. After a restore under a new key, they follow its list of lost keys instead.

### Keys when a graph is first synced, joined or merged

**First sync.** Switching a graph to synced makes its first key in the same step. The engine writes the key record, then its directory entry, then its status, and only then uploads the log from seq 1. A second device can join only if iCloud Keychain is on. If the prefix already holds key records, the engine must not write a second first key, which would start a second chain with another name key. Rebuilding and recovery says what adding such a graph does. [OPEN: add-existing-graph]

**Joining and merging.** `ge sync join <dir> <graph id>`, with or without `--merge`, checks the keys before it changes anything:

- `keys/v1/` must list a record. Otherwise it fails with `graph-not-found`.
- A held key must open one. Otherwise the command refuses with `key-not-here`: "this device's Keychain has no key for graph <id> yet; it arrives through iCloud Keychain, so check that iCloud Keychain is on here and on a device that syncs the graph, then try again". [AGENT CHOICE: join-before-key]

A merge uploads the other graph's operations from this device's plaintext log, sealed with the target graph's current key. The upload never reads the other graph's keys or remote. Completing the log before the merge may need both (see Rebuilding and recovery).

**A new device.** iCloud Keychain brings the graph's key items, usually within minutes when both devices are online and unlocked. The device gets a bucket credential of its own and then joins. If it keeps the full log, it backfills history sealed with older keys through the older keys that its current key's record lists. [OPEN: rotation-confirmation]

### Keys on devices

**Key items.** Each graph key is one generic password item in the data protection keychain (`kSecUseDataProtectionKeychain`):

- **Access group:** `YJTZ9H869C.io.github.lehmacdj.graph`, which Nodal (iOS and Mac Catalyst) and `graph-syncd.app` share.
- **Service and account:** service `io.github.lehmacdj.graph.key`, account `<graph id hex>.<key id hex>`.
- **Data:** the 32 key bytes.
- **Attributes:** `kSecAttrSynchronizable` and `kSecAttrAccessibleAfterFirstUnlock` (a synchronizable item cannot be `ThisDeviceOnly`). Engines started at login or in a background refresh can then read it, and iCloud Keychain carries it to the owner's other devices.

With one item per key, an item's data is a function of its account. Two devices never write different data under one account, and iCloud Keychain never has a conflict to resolve. [OPEN: rotation-confirmation] The bucket credential is a separate item on each device and stays `ThisDeviceOnly` (see Commands and configuration).

Two points are not yet verified on a provisioned build. One is that `graph-syncd.app` reads synchronizable items of the shared group without a prompt, and in the background after first unlock. The other is that a device removed from the Apple account stops receiving synchronizable items.

**Nothing deletes a key item automatically.** Deleting a synchronizable item deletes it on every device, and old keys are needed to read the bucket's history and to backfill a new device's log. Retiring (with or without `--force`), pausing, rotating, restoring and taking a new identity all keep every key item. Only an explicit action that says it acts on every device may delete a graph's keys, and version 1 has no such action. [AGENT CHOICE: forget-keys-action]

**Who reads and writes keys.** Engines read them: the app's engine on iOS, and `graph-syncd` on a Mac. The program that makes a key writes it: `graph-syncd` for `ge sync`, or the app. The Mac app makes keys when it enables sync, rotates or restores, but it never runs an engine. The apps may read a key to show it, but only after the device owner authenticates (`LAContext`, `deviceOwnerAuthentication`).

The CLI never reads or writes keys. No key is ever written in the clear to `graph.sqlite3`, `config.json`, logs, `sync_state`, a log export or the bucket. Key ids are not secret and may appear anywhere. Keys are not part of the database. A restored or copied database finds them in the Keychain if iCloud Keychain or an encrypted device backup brought them. Otherwise its engine reports `key needed`.

**The key code (permanent: a code that was once shown must stay valid).** A graph key is shown as `gk1-` followed by 55 characters in groups of 5 separated by hyphens. [OPEN: key-code-format] They are the Crockford base32 encoding (alphabet `0123456789abcdefghjkmnpqrstvwxyz`) of the 32 key bytes followed by the first 2 bytes of their SHA-256 hash. [OPEN: key-code-format] The 34 bytes are 272 bits and 55 characters hold 275, so the last character's three low bits are zero.

- **Reading a code.** A reader accepts either case, ignores spaces and hyphens, and maps `i` and `l` to `1` and `o` to `0`. It refuses a code with a wrong check or with spare bits that are not zero (`invalid-key-code`). [OPEN: key-code-format]
- **In version 1** the code is only shown, so that the owner can keep a copy outside iCloud. Entering a code is not built, but the protocol leaves room for it, so that iCloud Keychain never has to be the only way to carry a key.
- **How entering one would work.** A device given a code finds the graph by trying the code's key against the graph's key records (`wrong-graph-key` if none opens). Through the record's older keys, one code is enough to read everything sealed with that key and with the keys it replaces. It does not open objects sealed with a key that was started at the same time, until a later key replaces both. [OPEN: rotation-confirmation]

**Prompting to save the code.** When the app enables sync for a graph, it offers once to show the key code so that the owner can save it outside iCloud. The owner can skip this, and the code stays available in settings. The prompt says what losing every copy of the key costs: while a Mac keeps the full log, the history survives, but the content of every blob that no device holds is lost. The CLI never sees a key, so `ge sync add` cannot show the code. It says instead that the app can. [AGENT CHOICE: key-code-prompt]

**Status.** `ge sync status` and the sync page show, for each graph, its current key id, how many keys the engine can read with, whether it needs a key, and whether this device is rotated out (see Commands and configuration).

### A lost or stolen device

The order of these steps matters:

1. **Revoke that device's bucket credential at the provider.** On R2 or S3, delete its token. On Azure, delete its service principal or its stored access policy. This alone stops the device from reading, writing or deleting anything in the bucket, including operations that the other devices would accept.
2. **Take it out of iCloud Keychain.** Remove it from the Apple account (Find My, or the account's device list), or erase it remotely. Until then iCloud Keychain delivers every new key to it too, and step 3 protects nothing.
3. **Rotate the key of every graph it synced,** from a remaining device. Each graph has its own key. [OPEN: rotation-confirmation]
4. **Retire its device id** (`ge sync retire <dir> <device>`, or the sync page). Steps 3 and 4 may come in either order.

Rotation protects what is written afterwards from someone who holds only old keys and later gets the bucket's contents another way. It cannot protect what was uploaded before. It cannot protect the graph in the lost device's database, or on a Mac its full history. It protects nothing while the device's credential still works. [OPEN: rotation-confirmation]

### Lost keys

If one device loses its key items (a reset Keychain), iCloud Keychain brings them back. Until then its engine reports `key needed`, and its edits wait in `op`.

Every copy may be lost: iCloud Keychain was reset everywhere, and no code was saved. Then a device that keeps the full log restores under a new key. The graph keeps its id and its whole history, and every device picks up the new key through iCloud Keychain. What is lost is the snapshots and the content of every blob that no device holds: the log keeps only blob hashes, and the bucket's copies are sealed with the lost keys. The app's setup screen says so. A saved code would make those objects readable again, once entering codes is built. [OPEN: restore-under-new-key]

If no device keeps the full log, as in a graph synced only by iOS devices with their default setting, only the operations that those devices still hold can be restored. The state in their tables is not enough, because nothing re-adds facts from tables. History, and the facts of devices that are gone, then have gaps. Whether a restore runs at all from an incomplete log is under Rebuilding and recovery. [OPEN: restore-requirements]

### What encryption protects against

**The design assumes three adversaries:**

- the storage provider, and anyone who obtains the bucket's contents. They see everything stored and every request, and may keep it forever, objects that compaction deleted included;
- anyone who holds a bucket credential. They can also write and delete;
- someone with a lost or stolen device. It holds the keys, its own credential and the graph in plaintext, and on a Mac with its default setting the full log too.

**Without a key of the graph,** nobody can learn a label, node id, edge, data content, blob content hash, device name, version vector, head or retirement from the bucket. Nobody can forge, alter, truncate or splice an object, or move it to another content-derived name, device or graph, without every reader rejecting it. There are two limits. A status or the directory can be replaced by an older version of itself, which is authentic, and any object can be deleted.

**The provider sees:**

- the graph id and the device ids; the seq ranges and upload times of segments, so how many changes each device made and when; the number of operations each snapshot covers (`<total>` in its name); and when each status changes;
- object sizes rounded up by Padmé, which can still identify a known collection of files by its sizes, and the number of blobs;
- which objects are fetched when, from which address and with which credential; and the order of blob and segment uploads, and so which blobs a segment's upload needed;
- when a change reuses a blob that is already in the bucket, because the upload's `HEAD` succeeds. From this it learns which stored object was reused and when it was first uploaded, also across rotations, but not its content, hash or node. [OPEN: blob-names]
- the key id in each header, and so how many rotations there were, when, and which key sealed each object.

Names are keyed for each graph, so the same file in two graphs has unrelated names.

**Not protected:**

- the local database, its log, the blob files and log exports;
- a device in the wrong hands with its passcode. It holds every key and the current graph, and on a Mac with its default setting the full history;
- authenticity between devices: any holder of a key can write as any device id. Signing operations per device is left for later, and a signature can come with a new object version;
- availability: anyone with a credential can delete objects;
- everything uploaded before a rotation, against whoever held the old key;
- content that a later purge removes, against anyone who holds a key and copied the ciphertext before the purge;
- files that a holder of a replaced key can guess. With the bucket's listing they can check whether such a file was uploaded, and when, also after the rotation. [OPEN: blob-names]

**Someone who holds a replaced key** and has the bucket's contents can read everything sealed with the keys up to theirs: what was uploaded before the rotation, what lagging devices seal with the old key before they notice it, and every blob first uploaded before the rotation, even when a later change uses it again. They also hold the name key. They can use it to confirm a guess of any content-named plaintext, such as a file, but not of a status or the directory. [OPEN: blob-names] [OPEN: random-or-deterministic-sealing] With a credential that still works, they can also delete objects, and write segments and statuses under the old key that every device accepts. [OPEN: refuse-old-key-objects]

**Someone with a credential but no key** can do the following, none of which reveals or forges content:

- delete objects, or put back an older status or directory;
- put junk under any name, which costs readers a second fetch and a notice;
- make an object look as if it needs a key, by also placing a file under a key record's name. That raises a false `key needed` notice. Under a device's own prefix it makes that device take a new identity (see Copies and device identity);
- delete the newest key record. Engines that have written with that key then stop and report it. An engine that never wrote with it falls back to the key before it, until a restore starts a new key. [OPEN: newest-key-record-gone]

**Trust in iCloud Keychain.** The keys rest there, end-to-end encrypted by Apple with the passcodes of the account's devices. They are also in encrypted device backups, which include items that are not `ThisDeviceOnly`.

## Devices and the directory

Each device id has one small object in the bucket, its **status**. The status says how far that device's operations may be applied, what the device has applied from others, its name, and whether it is retired. A **directory** lists the device ids. Both are encrypted (see Encryption), and both may be overwritten in place, because they are the protocol's own bookkeeping and hold none of the graph's content.

**The statuses are the truth, and the directory is their index.** Each device is the authority on its own status, except that another device may retire it.

### The status object

A status is an envelope of kind 5 at `devices/v1/<device hex>` **(permanent)**. Its plaintext is a deterministically encoded CBOR array that uses only the types operations use. Elements 0 to 7, with their meanings, are **(permanent)**: [OPEN: status-encoding]

| Index | Field | Type |
|---|---|---|
| 0 | status format version, `1` | uint |
| 1 | graph id | bytes(16) |
| 2 | device | bytes(16) |
| 3 | head: the seq through which this device's operations are announced | uint |
| 4 | version vector: `[device (bytes16), seq (uint)]`, ascending by device bytes, no duplicates, seq ≥ 1 | array |
| 5 | name | text |
| 6 | program: the program and system that wrote it, for display only (for example `graph-syncd 0.4, macOS 27.1`) | text |
| 7 | retired: `null`, or `[wall ms (uint), by (bytes16)]`, when it was retired and by which device | array or null |
| 8 | full log: `0` when the device does not keep the full log, `1` when it keeps it but its log is not complete (it is backfilling), `2` when its log is complete; absent means unknown [OPEN: status-full-log-element] | uint |

A reader ignores the elements after those it knows, so a later version may append information that a reader can ignore. [OPEN: status-encoding] If the meaning of an existing element changes, that is a new status format version under a new directory (`devices/v2/`), which version-1 readers never read. [OPEN: status-encoding] If element 0 is not `1`, the status needs an upgrade: the device's operations are not applied, and the engine reports that an upgrade is needed.

- **Head.** The device's operations through its head are **announced**. They exist in its prefix and may be applied. A reader never applies an operation above the head, whatever segments the prefix lists **(permanent)**.
- **A head never splits a change (permanent).** Every head, and every version vector entry, stands at the end of a change (see Changes and groups). Heads written for other devices do too. A change's end is found by the rules in that chapter, not by reading the last seq that its parts state. When a run of parts stops before that seq, its end is known only once the next operation is there. [OPEN: group-wrong-last]
- **No writer ever lowers a head (permanent).** A head can still fall when an old copy of the remote is copied back, or when someone with a credential puts an old status back.
- **Version vector.** This is the device's `version_vector` table at the time of the write: one highest applied seq for each device id. It says exactly which operations the device has, whatever segments they came in. The device's own entry may be above its head, by the operations it has written but not yet announced. Other devices show that difference as changes not yet uploaded. It feeds the device list, retirement decisions, and the conditions for trimming and later blob collection.
- **Last synced** is not a field. It is the status object's `LastModified`.

**Checks.** A reader uses a status only if all of these hold:

- the envelope opens as kind 5;
- element 1 is the remote's graph id, and element 2 is the device its name gives;
- every integer is below 2^63;
- the version vector is sorted and has no duplicates;
- the texts contain no U+0000.

A status that fails is junk. The engine adds an `invalid device status` notice and treats the device as having no status, so its operations are not announced. A status that needs a key is neither junk nor usable: the values last read stay in force (see Encryption: Objects that need a key). If none were ever read, the device's head is unknown.

**Readers believe the bucket about other devices.** They keep no record that overrides a status they can read. Nothing in the graph's state depends on a status going back. A reader never lowers its own version vector, and retirement only affects the device list, the conditions for trimming and blob collection, and when snapshots are built. So a device wrongly shown as live only errs on the safe side. A device may see an id that it had seen retired shown as live again. It then adds a notice: the remote's record of that device went back, perhaps because an old backup was copied back, and the user should run `ge sync restore` or retire the device again.

### Who writes a status

A status is written only in the ways below, and always with a conditional write (see Object storage: Conditional writes) **(permanent)**:

- **The device itself** writes its own (see Discovery and upload: Writing the status).
- **A device that retires another** writes that device's status once more, with element 7 set (see Retiring, pausing and rejoining).
- **A restore or a union** writes statuses for other devices, as described below.

After a status is retired, nothing writes it again, except that a restore or a union may raise its head. It stays retired **(permanent)**. Once a device has read its own status as retired, it never writes a live status under that id again.

### The directory

The **directory** is an envelope of kind 6 at `devices/v1/directory` **(permanent)**. It lists device ids, and discovery reads it to find devices without listing. Its plaintext format is not specified. Like a status, it should name the graph id, so that a reader can check it. It is also not specified whether the directory marks an id as retired, or what exactly a retirement changes in it. [OPEN: directory-contents]

- It must list every device that writes, and every device id that ever announced operations, retired or not. A new device finds the history of retired devices only through it, and compaction finds the devices to compact in it.
- A device writes its id into the directory when it joins, before its first status. Its status exists before its first segment **(permanent)**. Restores and unions upload operations first and write the status for them afterwards, which contradicts that rule. [OPEN: status-before-first-segment] A retirement writes the directory too. [OPEN: directory-contents]
- An engine that has reason to distrust or complete the directory lists `devices/v1/` and adds every id it finds that is missing. A joining device, a rebuild from the remote, a restore and the occasional format check always do this. So does an engine that finds the directory missing or junk. The listing costs one request per 1,000 ids. The directory's own name in the listing is not a device id.
- An engine also adds any id that its own `device` table knows and the directory lacks. It adds its own id, if it is missing, before its next status write. Copying back a backup that is older than a join is the usual cause.
- A directory that needs a key leaves the ids that the reader already knows in force. A device without a current key writes neither the directory nor a status.

Every directory write is conditional, so when two devices add ids at once, the loser reads the directory again and adds its id to the new version (see Object storage: Conditional writes).

Statuses that went back (a head that fell, or a retirement undone) cannot be repaired from the directory. `ge sync restore` repairs them. It counts a status as lost when it is missing, and also when it is behind what the restorer knows.

### Statuses that restores and unions write

Rebuilding and recovery gives the steps of a restore and of a union. This section says what their statuses contain. In every case, operations are uploaded through the end of a change before the head is written. Every head they write stands at the end of a whole change. If the last operations held for a device are parts that stop before their stated last seq, they don't show by themselves that the change has ended. [OPEN: group-wrong-last]

**A restore:**

- **Lost statuses.** It writes every status that was lost, from its local `device` table, with the name and any retirement. The head is the end of the last whole change of that device that the restorer holds without a gap. From an export, the database and the export count together (see Rebuilding and recovery).
- **Retirements.** It sets the retirements again that its `device` table records and a status no longer shows.
- **Heads that are too low.** It may raise any device's head to the point above, retired devices included (their statuses stay retired), and it never lowers one. Raising is safe because a restorer holds another device's operations only if it applied them, and it applied them only if they were announced. An export of a synced graph also holds only announced operations. Without raising, when a restore that was behind wrote a low head, the operations above it would stay unannounced for good, although some devices had applied them.
- **Program text.** Every status that it writes for another device has the program text (element 6) "restored by <restorer's name> on <date>", until a live device's next write replaces it. The text is for display only. The device may be gone without having been retired, and then the status would look like any live one. At the end, `ge sync restore` lists these statuses, each with the command to retire it. A restore never writes a device as retired just because it might be gone: a live device that found itself retired would stop syncing.
- **Unknown ids.** An id that its `device` table does not know, from an export, gets a retired status, as a union gives an id that its target lacks. The head is the end of the last whole change uploaded for that id. [OPEN: exports]

**A union:**

- **Own id known.** It is refused when the target knows the merging device's own id. Support for this can be added later.
- **Other ids without a status in the target.** It writes the directory entry and a retired status. The head is the end of the last whole change that it uploaded for that id.
- **Other ids with a status in the target,** live or retired. It leaves the status as it is, but raises its head to the end of the last whole change it uploaded above it. So a union never retires a live device. The target may share history with the source, so an id may be live there.

Switching a local graph to synced uploads the operations of other device ids in its log with statuses, as a union into an empty remote does.

A restore or union that finds two different operations under one `(device, seq)` refuses before it uploads or writes anything (see Rebuilding and recovery).

Statuses that a restore or a union writes for another device leave out element 8. [OPEN: status-full-log-element] Not specified yet: which version vector these statuses carry, and where the name, program text and time of retirement come from when the writer has no record of the device. [OPEN: restored-status-fields]

Two further rules:

- A restore or union's statuses take part in discovery, compaction, snapshots and the conditions for trimming like any others.
- A status may be lost while its segments survive, and a merged segment may run past the head that a restore then writes. No reader fetches that segment, and the restore uploads nothing there, since the operations are already in a valid segment. Devices that lack them wait at the last seq they can get from other segments, until the head is raised to the segment's end or above. A copied-back old status has the same effect. There is no rule for this yet. [OPEN: restored-head-inside-segment]

**A live device** whose status another device wrote learns of it when its next conditional write of that status fails, at its next discovery, or when its engine starts. See Discovery and upload: When a status write is refused.

### Device names

A device's name is element 5 of its status. It is not stored in operations, so a renamed device shows its new name on every version it ever wrote. [OPEN: names-not-in-operations] The program that runs the engine supplies the name:

- **macOS:** the hostname, not the computer name. The engine checks it when it starts and at each discovery, so a rename is announced soon. [OPEN: names-not-in-operations] All programs on a Mac share the database and its device id, so they share the name. [OPEN: names-not-in-operations]
- **iOS and iPadOS:** the user-assigned device name, if Apple grants the app the entitlement `com.apple.developer.device-information.user-assigned-device-name`. Otherwise the user sets a name on the sync page, which defaults to the model (`UIDevice.current.model`: "iPhone" or "iPad"). It is kept in the app's defaults, one per device and not per graph. If the entitlement is granted, the field stays as an override.

**Labels.** The **short id** of a device is the first six hex digits of its device id. [OPEN: names-not-in-operations]

- Names are shown trimmed, and an empty name shows as the short id. [OPEN: names-not-in-operations]
- A device is labelled `<name>` when no other device in the local `device` table has the same name, retired devices included. Otherwise it is labelled `<name> (<short id>)`. [OPEN: names-not-in-operations]
- A device with no `device` row, because no status has been read yet, is labelled by its short id alone. [OPEN: names-not-in-operations]
- `ge` labels its own device with its name followed by `(this device)`. If the own device has no row, it may call it "this device".
- A data version is labelled with its device's label and the time it was written (see Data conflicts in use).

**The `device` table.** The engine keeps what the bucket says about each device, its own included, in the local `device` table, and updates it at every discovery. Clients read names, heads, version vectors, retirements and full-log states there. They write only the column that asks for a retirement. `ge` never works out other devices' names itself. [OPEN: names-not-in-operations] (The schema is under Local database, and the device list under Commands and configuration.)

### When no device keeps the full log

Nothing brings back the history of a lost remote if no device, export or copy of the remote holds it. So `ge sync status` and the sync page show each device's full-log state (element 8) beside its "last synced" date, and they warn when no complete full log is known. [OPEN: status-full-log-element]

- **What counts.** A log counts only if its device is not retired and its status says that its log is complete. A backfilling device doesn't count, and neither does a device whose status a restore wrote. [OPEN: status-full-log-element] The log of the device that shows the warning counts by its own state. Another device's log counts only if its status was written within the last 30 days. A device that died without being retired would otherwise hide the warning for good. [AGENT CHOICE: full-log-warning-age]
- **No complete full log at all:** "no device keeps the full history of this graph; if the remote is lost, its history and the changes of devices that are gone cannot be restored".
- **Only silent devices keep one:** "the only full history is on <device>, last synced 94 days ago", naming the device that synced most recently. [AGENT CHOICE: full-log-warning-age]
- The confirmation of `ge sync retire`, and of turning the full-log setting off, says so too when that device is the last one with a complete full log.

## Discovery and upload

Remote changes have no push channel, so engines look for them. Discovery reads the directory and the statuses, and lists a device's segments only when its head shows something new. Uploading a change takes two steps: the engine uploads its segments, then it writes its status to announce them. `uploaded_seq` means **announced**: it stands at the last seq that a status write of this device has announced, as far as this database knows.

### Discovery

There is no manifest of segments and no stored listing position. A discovery:

1. Reads the directory with a conditional `GET`. If it is missing or junk, or the engine has another reason to complete it, see Devices and the directory: The directory.
2. Reads the status of every device it lists with a conditional `GET`, its own and those of retired devices included. For each status that changed, it records the fields, ETag and `LastModified` in the `device` table. A restore can raise a retired device's head, and a copied-back backup can undo a retirement, so retired devices are read too.
3. For every other device whose head is above its version vector entry `v`, lists `ops/v1/<device>/`, starting after `ops/v1/<device>/<v>.`, with `v` padded to 20 digits. `.` sorts after `-` and before every digit, and that name never exists. So the listing holds exactly the segments whose last seq is above `v`, whether or not a provider's start position is inclusive.
4. Fetches, checks and applies the listed segments whose seq end is at or below the head, in order of name. A segment that ends above the head is not fetched (but see After compaction). Applying is under Writing and applying changes.
5. Compares the ETag of its own status with that of its own last write or read, before steps 3 and 4. If it differs, the engine reads that status. If it is retired, see Retiring, pausing and rejoining: A retired device. Otherwise the engine handles it as it handles a refused status write (see When a status write is refused).

Details:

- **Own segments.** Outside a rebuild, discovery never applies segments of the device's own id: its own operations come from its own database. Nor does it list the device's own prefix. It finds a copy that has announced something through its own status (step 5), which it handles before it applies anything, so that a copy takes its new identity first.
- **Prefixes without a status.** A prefix under `ops/v1/` that has no status is never listed, since its operations are not announced.
- **Overlaps and repeats.** Segments may overlap. Operations at or below the version vector are skipped. A segment whose operations are all in `deferred` already is not fetched again.
- **Failures.** The version vector advances only when operations are applied, so a failed download or apply is simply tried again at the next discovery.
- **Needs a key.** A segment, status or directory that needs a key is still listed or read at each discovery, but it is fetched again only after the set of keys the engine can read with has changed (see Encryption).
- **Pagination.** Listings are paginated with the provider's continuation tokens.

#### After compaction

A listed segment that answers 404 has been merged and deleted. The engine lists that device again and goes on. It gives up on that device for this discovery only after 30 seconds of listing again, and then records `listingUnstable`.

A version vector entry `v` may fall inside a merged block. Discovery then lists the merged segment, since its seq end is above `v`. The engine downloads it whole and skips the operations through `v`. Blocks of one level are disjoint, so this wastes at most one merged segment per level and device.

A compactor may have read a newer head than the reader, and merged the segment that ended at the reader's head into a block that ends above it. The reader then reads that device's status again and goes on. The block ends at or below the head it now reads, unless the head fell in between (see Devices and the directory: Statuses that restores and unions write). [OPEN: restored-head-inside-segment]

#### Missing operations

Another device's head may be above what the engine has applied, while the listing holds no segment with the next seq. The remote has then lost operations. The engine judges this only after handling compaction as above. Every device that waits at such a gap reports it: "50 changes of iPhone (seqs 851 to 900) are missing from the remote; a restore from a device or backup that holds them brings them back".

The gap is not filled, and the head is not moved back. If new operations took those seqs, a device that had applied the old ones would skip the new ones. Filling a gap with empty operations can be added later without a format change.

#### When discovery runs

- when the app comes to the foreground, or the service starts;
- after the device uploads;
- regularly while the app is in the foreground or the service runs. On macOS the interval after a discovery is 30 seconds if the graph changed here or remotely since the previous discovery. Otherwise it doubles, up to 5 minutes.

Before the first discovery, the engine finds its keys and completes the own-remote check. An engine that has no held key does not discover. Neither does one whose device is paused or retired. These occasions and intervals are policy.

Requests on R2 stay within the free tier. With three always-on Macs and a phone, the worst case is about 84,000 class A and 1.1 million class B requests a month, against 1 million and 10 million free. Listings no longer grow with the number of device ids. Status reads (class B) do, retired ids included.

#### The occasional format check

Occasionally (the interval is policy), the engine lists `ops/`, `devices/`, `keys/` and `snapshots/` with delimiter `/`. It also lists `keys/v1/` (see Encryption: Finding the keys) and `devices/v1/` (see Devices and the directory: The directory). If a format directory is newer than the engine knows, other devices run a newer version, and the engine reports that an upgrade is needed. For `snapshots/`, it reports that an upgrade is available. An upgrade notice is dropped when a later format check finds no newer format and the engine has skipped no segment of an unknown format version.

### Upload

Operations are committed locally at once, and only uploads are batched. Uploads wait until the own-remote check has passed once. They also wait while the engine has no current key, while `key_pending` is set, while the key it last wrote with is missing from the bucket [OPEN: newest-key-record-gone], and while `maintenance` is set.

**Cutting.** The engine makes a cut of its own operations above `uploaded_seq` when one of these holds:

- no new operation has come for 3 seconds;
- the oldest operation not yet announced is 45 seconds old;
- the pending operations exceed 4 MiB;
- the app goes to the background, or the service is asked to stop.

A cut always ends at the end of a change. `sync_state.cut_seq` records it, and that commit also makes the operations durable before any of them is uploaded (see Local database). While the device is offline, cuts go on being recorded. Before uploading, the engine checks each operation and each group (see Changes and groups, and Writing and applying changes). It uploads only the operations through `cut_seq`. A group that fails its check is never uploaded, so every own change that is announced ends where its parts say. What the engine does with its own operations that it no longer understands, for example after a downgrade, is not specified. [OPEN: own-operations-after-downgrade]

**Segments.** The operations through `cut_seq` are split greedily, starting above `uploaded_seq`, into segments whose plaintext is at most 4 MiB, framing included. [OPEN: segment-cap] [OPEN: integer-and-segment-limits]

- An uploaded segment never holds both seq `16·n` and seq `16·n + 1`, so segments line up with compaction's blocks. [AGENT CHOICE: compaction-fan-in]
- Each segment is cut from `op`, and sealed with the current key, only when it is uploaded. The status that announces the cut is sealed with the same key.
- A retry normally writes the same names with the same plaintexts, so only the missing segments are new. If it doesn't, for instance because a newer program splits differently, the segments overlap, which readers and compaction tolerate.

**Order.** For each segment, strictly in seq order and each only after the previous one succeeded:

1. Upload every blob that the segment's operations refer to and the remote lacks, checking the blob's name with `HEAD`. This covers every referenced blob, not just those that are still current. A set-data with inline content (key 4) needs no blob. Blobs says what happens when a blob is missing everywhere or cannot be read, and Encryption says what happens when junk is found under a blob's name.
2. Upload the segment.

After the last segment of the cut:

3. Write the status, with the head at the cut's last seq. This announces the whole cut.
4. Record `uploaded_seq` and `uploaded_key` (the name of the uploaded segment that ends there) in one transaction. On a device that does not keep the full log, this transaction also deletes the announced operations from `op`. A device that keeps the full log deletes nothing. No device deletes an operation before it is announced.

In a long cut, the engine may also write its status after a segment whose last seq ends a change, so that a large backlog becomes visible in parts. This is policy.

A crash between a segment and its announcement, or between the announcement and recording it, costs at most repeated requests. At the next start, the own-remote check confirms the segments above `uploaded_seq` that hold exactly the local operations. The engine then raises the head, and records `uploaded_seq` after that, but only to the end of the last change that those operations hold whole. For example, say a group with seqs 41 to 46 takes six segments, and the engine crashes after three. The head stays at 40, because raising it to 43 would split the change, and the upload starts again from 41.

On iOS, a background upload must include the status write too. Otherwise what it uploads stays invisible until the app next runs (see Processes on one device).

#### Uploads of history

An **upload of history** uploads operations that are already part of the log: a restore, a union, own operations that the remote lacks, and the log of a graph that switches to synced.

- Operations are uploaded as their bytes, in their most reduced form [OPEN: trimmed-is-more-reduced], with key 6 included. They are never re-encoded otherwise.
- Segments are cut at the boundaries of the largest blocks that the 4 MiB cap allows, so they need no merging. [AGENT CHOICE: compaction-fan-in] [OPEN: segment-cap]
- Each device's operations go up in seq order, through the end of a change, before that device's status is written.
- Every blob that they refer to, that the uploader holds and the remote lacks is uploaded first. A blob that the uploader lacks does not hold its segment back. It may still be in the remote, it may have been lost with the remote (then only a device that holds the file can put it back), or it may have been lost before its first upload. Which engines go on putting back blobs that the remote lacks is under Blobs. [OPEN: missing-blob-uploads]
- An engine uploads only its own operations by itself. It uploads operations of other device ids only as part of something the user asked for: a restore, a union, or switching a graph to synced.

### Writing the status

Besides announcing, a device writes its status:

- before the first segment it ever uploads (a new device, one that switched to synced, or one that took a new identity), after its directory entry, with `If-None-Match: *`;
- when its engine starts, if the plaintext of the status it reads differs from what it would write;
- when its name changes;
- otherwise at most once an hour while its engine runs, if its version vector changed, so that "last synced" and "changes behind" stay fresh;
- when it retires itself.

A salt is new at every write, so a write that changes nothing would still change the ETag and make every reader fetch the status again. The engine therefore compares plaintexts, and writes nothing when nothing would change. [OPEN: random-or-deterministic-sealing]

The engine never writes its status while it has no current key, while `maintenance` is set, or after it has been retired. The ETag of its status, as last read or written, is in `sync_state.status_etag`, so a restarted engine can write without fetching it first. When the status is written, apart from announcing and before the first segment, is policy.

#### At start

Before its first discovery and first upload, the engine fetches its own status, as part of the own-remote check. It handles what it finds as it does after a refused write.

#### When a status write is refused

A 412 means that someone else has written the status since this engine last did, or that the response to this engine's own write was lost. The engine fetches the status and takes the first case that applies:

1. **It needs a key this device lacks.** There is a newer key. The engine stops uploading, records `key needed`, and does not write. It cannot read whether the status is retired until the key arrives.
2. **It is retired.** The device is retired, and stops syncing (see Retiring, pausing and rejoining: A retired device).
3. **It is junk, or its head is at or below `uploaded_seq`.** A restore that held less of this device, an old copy of the remote that was copied back, another database behind this one, or someone with a credential wrote it. The engine first runs the checks for lost own operations (see Copies and device identity), and uploads again any own operations that the remote lacks. It also does this when the head equals `uploaded_seq`. [OPEN: lost-operations-trigger] Only then does it write its status, with the ETag it just read. It is then its status's only writer again. Writing the head back first could announce operations that no segment holds, and devices that lacked them would stop at the gap for good.
4. **Its head is above `uploaded_seq`.** Either the response to this device's own write was lost, or its crash came before recording it, or a copy wrote the status. The engine runs the own-remote check. If the segments hold exactly its local operations, it advances `uploaded_seq` and writes again. If they don't, the database is a copy and takes a new identity.

In case 3, a device that does not keep the full log may no longer hold some of its own announced operations that the remote lost. It then goes on under a new device id. It writes no live status for its old id. If the old id has a status, the device retires it at the head that the status shows. How that still happens after a crash is not specified. [OPEN: old-id-retirement-after-crash] A later restore can still bring the lost operations back, and then raises that head (see Copies and device identity).

If a database behind this one wrote the status, this engine's write makes that database's next write fail. It then takes a new identity. One case stays undetected here. Two copies that share operations not yet announced, and both pass the copy marker, can both take the same segment for their own. The marker guards against that (see Copies and device identity).

## Retiring, pausing and rejoining

Retiring says that a device id will never announce anything more. The device list can then show it as gone, and a device that still holds the id stops writing under it. Retirement is always by hand. Silent devices are shown as inactive and are never retired automatically. A live device that was retired can rejoin under a new id, so nothing is lost and there is no way to undo a retirement.

A device that is neither syncing nor retired holds back trimming, and later blob collection, because its version vector stays old. That includes paused devices. Pruning tombstones doesn't depend on retirement (see Writing and applying changes).

### Retiring another device

The user picks a device on the sync page of any device, or runs `ge sync retire <dir> <device>` on a Mac. The client records the request in the `device` table (`retire_requested_ms`) and posts the change notification. The engine carries the request out:

1. It fetches the target's status and its ETag. If there is no status, the request fails with `device-has-no-status`: the target never announced anything, and is in no device list. If the status is already retired, the request is done.
2. It writes the status back with only element 7 changed, to `[now, own device]`, with `If-Match` on that ETag and sealed with its own current key. A 412 means that the target, or someone else, has written the status meanwhile, and the engine starts again from step 1. So the retired status carries the last head the target announced.
3. It records the result in the `device` row (retired, or a readable error with its code) and posts the notification. The client waits for the result, as it waits for a blob, and reports it.

The directory is also written when a device is retired. What it records then, and whether that write comes before or after the status, is not specified. [OPEN: directory-contents]

Every other device learns of the retirement at its next discovery. Nothing else changes for it. It keeps its version vector entry for the retired id. The retired id's segments stay in the bucket as history, and its prefix is listed only while a device has not yet caught up to its head.

### Retiring this device

`ge sync retire <dir>` without a device, or "Retire this device" on the sync page, takes the device out of the graph for good. First the engine uploads and announces everything pending, which needs the network. The command waits and shows progress. If it cannot upload, it says how many changes are not uploaded yet, and the device is not retired. Otherwise the engine writes its own status with element 7 set to `[now, own device]`, and the device is then retired, as below.

`ge sync retire <dir> --force` skips the upload. The changes not yet uploaded stay only in this database, a device that keeps the full log keeps its whole log, and the directory stays a readable graph. A later rejoin uploads the changes. `--force` still writes the status as retired. If the bucket cannot be reached, or the write fails in any other way, the command refuses and the device is not retired. The message names `ge sync pause` and retiring this device from another one. So "retired" always means that the status says so. [AGENT CHOICE: retire-force-needs-bucket]

### Why the race is safe

Say device A retires device R while R uploads. R has uploaded seqs 101 to 120 and is about to announce head 120. A has read R's status, with head 100, and is about to write it as retired. Both writes carry `If-Match` with the same ETag, so exactly one succeeds:

- **R's write succeeds.** A's fails with 412. A reads the status again and retires it with head 120. At its next status write or discovery, R learns that it is retired. Every reader applies R's operations through 120.
- **A's write succeeds.** R's fails with 412, and R learns that it is retired. Seqs 101 to 120 are in the bucket but not announced, so no reader applies them. R still has them in `op`, since nothing leaves `op` before it is announced. If R rejoins, it uploads them under its new id.

In both cases what readers apply depends only on announced heads, so no device applies an operation that another never will. Nothing depends on clocks, or on how long an upload takes.

### A retired device

A device learns that its own id is retired from its own status: at start, when a status write is refused, or at a discovery.

- **Its own retirement is final.** Once it has read its own status as retired, it never writes a live status under that id again, even if the bucket later shows the id as live. So once the `device` row of its own id says that it is retired, that is never cleared (see Local database).
- **Before it stops,** it uploads again any of its own operations, through its retired head, that it holds and the bucket lacks, as the own-remote check does for a live device. It does not write its status.
- **Then it stops syncing.** The engine neither uploads nor downloads, and runs only to watch for a request to rejoin. It records `device-retired` in `sync_state.last_error`, and the notice `retired: this device was retired from the graph on <date> from <device label>; its <n> changes since then are kept here and are not synced until it rejoins`.
- **Programs go on reading and writing the database.** `ge` warns, as when no engine runs, and names the retirement and `ge sync rejoin <dir>`.

**What others do with a retired id.** Its segments through its head stay as history. Rebuilds, new devices and compaction use them like any others. Its version vector entries stay too, also in snapshots, so that nothing it wrote is applied twice. Its operations that other devices hold in `deferred` follow the usual rules, such as waiting for an upgrade or for a gap to be filled. **Segments above its head stay in the bucket, and nothing deletes them.** No reader applies them unless a restore or union raises the head over them. A cleanup would save at most one interrupted upload's objects per retirement race, and would be the only rule that could delete operations that some device had applied.

### Rejoining

A retired device rejoins only when the user asks: `ge sync rejoin <dir>`, or "Rejoin as a new device" on its sync page. It never rejoins automatically, because that would undo a deliberate retirement, for example of a device that is being given away. The client records the request in `sync_state.rejoin_requested`. The engine then takes a new identity, as a copy does (see Copies and device identity):

- The operations above `uploaded_seq` are renumbered under a new device id. They were never announced, so no device applies them twice. The old id's version vector entry is set to `uploaded_seq`.
- `uploaded_seq` is taken to be the retired head. That fails if the retired head is above it. For example, the response to this device's last status write may have been lost before another device retired it. Those operations would then be renumbered although other devices may have applied them. Not specified yet: how the device first brings `uploaded_seq` up to the retired head. [OPEN: retired-head-mismatch]
- The device writes its new id into the directory, creates the new id's status, and uploads. The old id's status stays retired. Both ids show the same name, so their short ids tell them apart.

A rejoin doesn't join the graph again from nothing. The remote still has its history, and the device has kept everything it applied. The only things the remote lacks are the device's operations that it had not announced.

### Ids a device used to hold

A database that takes a new identity leaves its old id's status alone, since another copy may be using that id. There is one exception. When a device goes on under a new id because it no longer holds its own lost operations, it retires the old id (see Discovery and upload: When a status write is refused). So an old id that nothing uses stays live until the user retires it by hand. Until then it holds back trimming and later blob collection, and every discovery reads its status. A device keeps no list of the ids it used to hold. The device list shows such an id like any other silent device, with its name, short id and "last synced" date. [AGENT CHOICE: former-device-ids]

### Pausing

`ge sync pause <dir>` stops syncing a graph on this device for a while, and `ge sync resume <dir>` starts it again. The device keeps its id, its place in the graph and its keys. Its head stays where it is. Its changes wait in its database, and any segments it has not announced stay invisible. Other devices go on compacting its segments. When it resumes, it catches up like any device that was away.

A paused engine neither uploads, downloads, compacts nor builds snapshots. `ge sync status` and the sync page show "paused since <date>". The status object has no field for pausing, so other devices see a paused device only as one that has not synced for a while. How pausing relates to the pause that a recovery uses is under Rebuilding and recovery. [OPEN: restore-requirements]

## Compaction and snapshots

Compaction merges small segments, so that devices list and fetch fewer objects. A snapshot lets a device start from a state instead of replaying the whole log. Neither adds facts to the graph. The bucket holds the complete log, and a snapshot is only a cached state at a version vector, so deleting one loses nothing. The order in which reading, merging and building snapshots are built is under Implementation plan. [OPEN: rollout]

### History is complete

For every device `D` with announced head `h`, and every seq `s` from 1 to `h`, some segment under `ops/v1/<D>/` holds operation `(D, s)`, as the same operation that was uploaded (see Operations). Nothing ever deletes the last segment that holds an announced operation. **(permanent)** This is what writers must keep true. Objects can still be lost through a failure or a deletion, and the repairs for that are under Copies and device identity, and Rebuilding and recovery.

Some segment of `D` ends exactly at `h`. [OPEN: restored-head-inside-segment] Segments above a head are not history, and no reader applies them.

### Merging segments

The rules for building blocks and deleting segments are the main choices of the compaction design. They are open as a whole. [OPEN: compaction-design-base]

**Blocks.** For each level `k ≥ 1`, a device's seqs are divided into blocks of `16^k` seqs: 16, 256, 4,096 and so on. Block `j` of level `k` (`j ≥ 0`) holds seqs `j·16^k + 1` through `(j + 1)·16^k`. [AGENT CHOICE: compaction-fan-in]

- The **merged segment** of a block is the segment of that device whose range is the block's. It holds the block's operations in seq order. It is sealed with the compactor's current key, and named as every segment is.
- The **span** of a segment is `seq end − seq start + 1`.
- Compactors with different fan-ins can work beside each other, because the rule for deleting goes by spans and forms, not by levels.

#### Building a block

A compactor may write the merged segment of a level-`k` block of device `D` only when all of these hold: [OPEN: compaction-design-base]

1. **Announced.** The block's last seq is at or below `D`'s head, as the compactor last read it. No writer lowers a head, so a head read earlier is normally not above the true one.
2. **Covered by small enough segments.** The listed segments of `D` that overlap the block together hold every seq of the block, and each has a span of at most `16^k`. A segment with the block's own range is an earlier merged segment of it, and is an input like the others. A larger segment that overlaps the block stops the merge, so no block is built underneath a larger one.
3. **Opened.** In this pass, it has fetched and opened each of them, and each passed the checks that a reader makes before it applies a segment (see Object storage: Segments).
4. **The same operations.** Wherever two of them hold the same seq, they hold the same operation (see Operations). Inline content is left out of the comparison only when it agrees with its action's hash and size. [OPEN: inconsistent-inline-comparison] If they hold different operations, two databases wrote under one device id. The compactor then writes nothing for the block, deletes none of those segments, and adds a `copy diverged` notice that names the device and the seq.
5. **Small enough.** The merged segment's plaintext, framing included, is at most 4 MiB. [OPEN: segment-cap] A block that would be larger is never merged, and neither is any block that contains it. A compactor may skip a block before fetching only when the plaintext sizes implied by the listed envelope sizes already exceed the limit.
6. **Something new.** The merged segment differs from every input. Either it holds more operations than each input, or it holds some operation in a strictly more reduced form than an input of the block's own range does. [OPEN: trimmed-is-more-reduced] A change of key alone is never a reason to write a block again. [OPEN: re-encrypt-after-rotation]

A compactor may build a block of any level straight from smaller segments, without building the levels between.

For each seq, the merged segment holds the most reduced form among the inputs that hold it. A compactor that keeps the full log uses its own `op` row instead when that row is more reduced than every input. [OPEN: trimmed-is-more-reduced] Apart from that, operations are copied byte for byte. Building from the local log would save no fetches, because deleting an input requires it to have been opened.

**Keys.** A compactor needs the key of every input, and finds it as any reader does (see Encryption). [OPEN: compaction-design-base]

- If it lacks the key of an input, it leaves that block alone.
- It writes only while it has a current key. A device that is rotated out compacts nothing. [OPEN: rotated-out-device]
- When an object names a key it cannot read with, it finds the keys again before it goes on. So it never opens an object sealed with a key newer than its current key without first making that key current, and a merge never moves operations back under a replaced key. [OPEN: rotation-confirmation]
- Two compactors with the same block and inputs write the same name and plaintext, even if their keys differ, as long as both keys have the same name key. The bytes may differ, and nothing needs cleaning up. [OPEN: blob-names] [OPEN: random-or-deterministic-sealing]

**Operations the compactor cannot decode.** Merging needs only an operation's device and seq (keys 1 and 2), and the same-operation rule. So a compactor merges every operation whose device and seq it can read, invalid ones included, and ones of unknown kinds or unknown format versions. [OPEN: undecodable-operations]

- This makes the structure that the same-operation rule reads permanent in every later format version: key 5 is the action array, each action is a map whose key 0 is its kind, and key 4 of kind 5 is inline content that agrees with keys 2 and 3. **(permanent)** [OPEN: undecodable-operations]
- If that structure cannot be read, two encodings are the same operation only if their bytes are equal (see Operations: Forms of an operation).
- A compactor never trims an operation that it cannot decode fully. A snapshot never covers one.

**Groups.** A merged segment may hold any parts of any changes. Heads stand at change boundaries, and a block ends at or below the head. So compaction never makes part of a change visible, and needs to know nothing about groups. This holds wherever an invalid group ends, since merging copies operations and never works out where changes end.

#### Deleting segments

A compactor may delete a segment `X` of device `D` only when, for every operation of `X`, there is a segment `Y` of `D` that the compactor wrote, or fetched, opened and checked, in this pass, and that meets all three conditions below. Different operations of `X` may have different `Y`s. [OPEN: compaction-design-base]

- `Y` holds the operation in a form at least as reduced as `X`'s.
- `Y`'s object name differs from `X`'s. Otherwise the deletion could remove `Y` itself.
- `Y` **outranks** `X`, in one of these ways:
  - `Y`'s span is larger than `X`'s;
  - `Y` has the same seq range, and holds some operation in a strictly more reduced form; [OPEN: trimmed-is-more-reduced]
  - `Y` has the same seq range and the same forms, and is sealed with a key that replaces `X`'s key, directly or through other keys (see Encryption: Key records). [OPEN: rotation-confirmation]

A compactor never deletes a segment that it cannot open. It also never deletes one just because an object exists under a name it expects: it must have written or opened the `Y`. Under `ops/`, compaction deletes only the segments it has justified this way, and writes only merged segments.

**Why deleting is safe.** [OPEN: compaction-design-base] Outranking is a strict order: spans are bounded, an operation has finitely many forms, and replacement of keys has no cycles. So there are no endless chains. If a `Y` that justified a deletion is deleted later, something that outranked it still exists. At every moment, then, some segment holds each announced operation, in a form at least as reduced as any form that has been deleted. That holds even if another compactor deletes `Y` between this pass's fetch of `Y` and its deletion of `X`. Whatever justified deleting `Y` also outranks `X`, so it isn't `X`, and it holds `X`'s operations in forms at least as reduced. So compactors need no coordination. A crash in the middle of a pass is also safe, since a `PUT` is atomic and a segment is deleted only after the segments that outrank it exist.

**Why the form matters.** [OPEN: trimmed-is-more-reduced] Suppose a later program with trimming on replaces segment `A` (seqs 33 to 48) with a trimmed segment `A'` of the same range, and deletes `A`. An older compactor had already fetched `A`, and writes its merged segment for seqs 1 to 256 with the untrimmed operation. If only spans counted, it could then delete `A'`, the only trimmed copy, and undo the trim. Instead `A'` stays. A later pass that opens both writes the block for seqs 1 to 256 again, with the trimmed operation, and then deletes both. Until then, readers may fetch the untrimmed form, which costs only space.

**When the replaced-key case matters.** While one name key serves a whole chain of keys, segments with the same range and the same plaintext have the same name, so the name condition already excludes them. The case matters only after a restore that started a new name key, if a compactor later holds a lost key that has been found again and can open segments from both sides of the restore. [OPEN: blob-names] [OPEN: restore-under-new-key]

**Example.** Seqs 1 to 16 are in segments 1 to 5, 6 to 12 and 13 to 16. A pass fetches the three, writes the merged segment for seqs 1 to 16, and deletes them, since the new segment holds every operation and has a larger span. A second compactor, which had fetched the three a moment earlier, writes the same name and plaintext. It finds the three already gone, which counts as success.

#### When compaction runs

Only engines compact. Any engine may compact any device's segments: its own, and those of other devices, retired and paused ones included. The rules in this section are policy, except that a prefix without a status is never compacted. [OPEN: compaction-design-base]

A **pass** reads the directory and the statuses, as discovery does. Then it goes through the devices whose head has moved since this engine last finished their prefix, meaning that nothing was left there that it could merge or delete. (It keeps that head locally, as a cache.) For each device, it:

1. lists every name under the device's prefix, from the start of the prefix, and ignores names that are not segment names;
2. builds the blocks that the conditions allow;
3. after those merges, deletes every segment of that device that the rule allows. Where the provider has a batch delete, it uses it, so that readers see the names disappear close together. Elsewhere it deletes them one at a time.

- **Budget.** A pass has a time budget. When it runs out, the pass stops between steps, and first deletes what it has already justified.
- **Uploads of history.** An engine that uploads history into a prefix (a restore, a union or a repair) forgets the head it recorded for that prefix, so its next pass lists it.
- **Leftovers.** Other engines find segments added below an unchanged head only when that head next moves. For a retired device that may be never. Such segments come from uploads of history, or from a compactor that worked from an old listing. They cost a few objects, and once trimming is enabled they can also delay a trim.

An engine does not compact:

- while `meta.maintenance` is set;
- while it is paused or retired;
- while it lacks the graph's current key;
- on a constrained network (iOS Low Data Mode, or an expensive network).

The Mac service runs a pass at most once an hour, after a discovery that applied operations or after an upload of its own. Without the second case, a graph with only one device would never be compacted. The iOS app runs a pass only in a `BGProcessingTask` that requires network connectivity, usually overnight while charging. Compaction never touches `blobs/`. No compaction rule deletes blobs. (Blobs covers later blob collection, and Writing and applying changes covers tombstone pruning.)

### Trimming

**Trimming** removes inline content (key 4) that agrees with the rest of a set-data action from a stored operation. The trimmed form is the same operation (see Operations). The format allows trimming in every version **(permanent)**, so a later program can enable it without a new format version. **It is off in version 1.** Data is kept forever for now, and the inline content of past versions is part of the history.

A compactor may trim when it writes a merged segment, and a device may trim its own `op` row. Either may trim only the content of a version that no device will need again, which means that all of these hold:

- The operation is valid, its format version is one the trimmer knows, and the trimmer has decoded it fully. Trimming an invalid operation could make it valid: for example, one that is invalid only because it is over the operation limit. Devices would then disagree on what it does. [OPEN: operation-limit]
- A valid operation in object storage that the trimmer has opened replaces that version.
- Every device in the directory that is not retired publishes a version vector that covers the replacing operation. Paused devices count, since they are not retired.

Trimming needs no blob: the trimmer doesn't need to hold or upload the version's blob, though it may upload one. Removing key 4 from a version that is still current is not trimming. It is allowed only once that version's blob is in the bucket, because a current set-data without key 4 promises that (see Blobs).

Purging history on purpose is left for later. Version 1 has no redacted form, and fixes nothing about one except that action kind 0 is reserved (see Unknown and invalid operations). A purge must leave every device with the same state and the same node times. It can run only once every device that is not retired reports, in its status, a program that supports it.

### Snapshots

A **snapshot** is the state at a version vector `V`. It is what an empty database holds after exactly the operations that `V` covers have been applied, with invalid operations applied as empty. For every device, `V` stands at the end of a change and at or below the device's announced head. The builder's own entry is also at or below its `uploaded_seq`. Capping it there keeps out operations that are not announced and may still be renumbered.

A snapshot holds only state, never operations, so a device can use one whether or not it keeps the full log. It holds:

- the live node tags and edge tags;
- the live data versions of every node. Each has its tag, its hash and size, its inline content if the version came with it, and the timestamp of its operation;
- the node times that the local tables cache (creation and modification time), for every node that a covered operation touched, whether or not the node still exists; [OPEN: deleted-node-times]
- only the **uncovered tombstones**: those of tags whose operation `V` does not cover. This includes the tags of data versions that were replaced before they arrived.

If `V` covers a tag and the tag is not live, the tag was removed or never added. A device that starts from the snapshot never applies that tag's operation again, so the snapshot doesn't need the tombstone.

**What a format-1 snapshot may cover.** A device that loads a snapshot treats every operation that `V` covers as fully applied. So a snapshot must hold the whole effect of the operations it covers:

- A builder never covers an operation that it cannot decode fully.
- A later program may know action kinds or fields whose effect format 1 cannot hold. It builds a format-1 snapshot only at a `V` that covers no operation that uses them. Above that, it builds its own format. Otherwise a device with an older program would load the snapshot, and would never learn the effect of those operations, even after an upgrade.

Snapshots are built from a log, and only by devices whose log is complete. [OPEN: snapshot-builders]

#### Snapshot layout

The `snapshots/` prefix is **(permanent)**, and so is the rule that readers ignore snapshot format directories they don't know. [OPEN: compaction-permanent-points] Snapshot formats themselves are not permanent, format 1 included. A format that holds more state goes under `snapshots/v<N>/`, which readers that don't know it never list.

```
snapshots/v1/<total>-<vv name>/manifest-<tag prefix>.snap
snapshots/v1/<total>-<vv name>/<part>-<tag prefix>.part
```

- `<total>` is the sum of `V`'s entries, zero-padded to 20 digits.
- `<vv name>` is the first 16 bytes (32 hex digits) of the vv tag of `V` (see Encryption: Names).
- `<part>` is the part's index, starting at 0, zero-padded to 6 digits.
- `<tag prefix>` is the first 16 bytes (32 hex digits) of the object's content tag. [OPEN: random-or-deterministic-sealing]

Manifests and parts are envelopes of kinds 7 and 8. A part's plaintext names its snapshot's version vector, so no part is shared between snapshots at different version vectors. Builders of the same `V` that hold the same forms of the operations, or one build that is retried, make the same parts (see Snapshot format 1). A snapshot is split into parts of at most 4 MiB, without compression. [AGENT CHOICE: snapshot-shape]

A snapshot is **complete** when its directory holds a manifest whose parts are all present. An engine can **use** a snapshot when:

- the snapshot is complete, and the engine can open its manifest;
- the manifest passes the checks that need no part: its graph id, its `V` against the directory name, and its `V` against the heads.

Building and pruning go by whether the engine can use a snapshot, not only by whether it is complete. A complete snapshot that no engine can use would otherwise stop every later build and push usable ones out. One whose `V` is above heads that a restore wrote too low is an example, and so is one sealed with a lost key. If two builders disagree about the state at `V`, the directory may hold two manifests, or two objects for one part index. A reader then tries each manifest, and for each index uses the object with the hash that the manifest lists.

#### Snapshot format 1

Each object is one deterministically encoded CBOR item that uses only version-1 types, and its integers are below 2^63. `V` is an array of `[device (bytes16), seq (uint ≥ 1)]`, ascending by device bytes. It is encoded the same way when its vv tag is computed.

The **manifest** is this array:

```
[ 1 (format version), graph id (bytes16), V,
  largest timestamp of the valid covered operations as [wall, counter]
    ([0, 0] if there are none),
  device table (every device a row refers to, ascending),
  parts ([BLAKE3 hash of the part's plaintext (bytes32),
    plaintext size, row count] each, in order),
  row counts ([tombstones, node tags, edge tags, data versions,
    node times]) ]
```

A **part** is the array `[1, graph id, vv name (bytes16), part index, rows]`. In rows, a device is its index in the manifest's device table. Each row is an array whose first element is its kind:

| Kind | Row |
|---|---|
| 0 | uncovered tombstone: `[0, device, seq, index]` |
| 1 | node tag: `[1, device, seq, index, node]` |
| 2 | edge tag: `[2, device, seq, index, source, label, sink]` |
| 3 | data version: `[3, node, device, seq, index, hash (bytes32) or null, size or null, inline content (bytes) or null, wall, counter]` |
| 4 | node times: `[4, node, created, modified]`, each time in the same shape as an add-node time (see Operations), or null when unknown [OPEN: add-node-time-shape] |

- `node`, `source`, `label` and `sink` are node ids. A deletion is a data version with a null hash.
- The rows of all parts together are in strictly ascending order: by kind, then by the remaining fields from left to right. Device indexes compare as numbers, and text compares by its UTF-8 bytes.
- Tag rows are unique by `(device, seq, index)`, and so are data-version rows. Node-times rows are unique by node.
- Parts are cut greedily. Each takes the next rows for as long as its encoding stays within 4 MiB. Builders that hold the same forms of the operations therefore make the same plaintexts for a given `V`.

#### Checking a snapshot

A reader makes these checks before it loads anything from a snapshot:

- Every object opens.
- The manifest's graph id is the remote's, and its `V` gives the directory's total and vv name.
- Every listed part exists, opens, and has the listed hash and size. It names the same graph and vv name, and its own index.
- Rows are of known kinds, well typed and strictly ordered. Device indexes are in range, and node fields are node ids.
- `V` does not cover any tombstone row, and covers every tag row and data-version row.
- A row has a size exactly when it has a hash. Inline content appears only with a hash, and must match its hash and size. It may have any size that fits.
- The row counts match.
- For every device, `V`'s entry is at or below the head the reader has read. If an entry is above, the reader reads that device's status again before it decides.

If a snapshot fails a check, the reader records the error and tries the next one. A reader also doesn't use a snapshot whose largest timestamp is more than `maxDrift` ahead of its clock.

#### Building a snapshot

A builder never copies the tables of the database that it syncs. Any damage there would spread to every new device. Instead, it replays its log into a **scratch database**, which has the same schema and is outside every graph directory, in the engine's caches. No client opens it, and nothing syncs it. The builder may keep it between builds, and discards it when its program changes, so that a fixed bug in the materialization doesn't live on in it. [OPEN: compaction-design-base]

Only a device whose log is complete builds snapshots (see Backfill). It needs no download and no earlier snapshot. [OPEN: snapshot-builders]

1. **Base.** The scratch database starts from what it held after this builder's last build, or else empty. It never starts from another builder's snapshot, so it can't take over that builder's mistakes. [OPEN: snapshot-builders]
2. **Catch up.** It applies the `op` rows above its version vector by the ordinary rules, up to each device's announced head (and up to `uploaded_seq` for its own device). For each device, it stops before the first change that it cannot apply whole. That may be because the change holds an operation it can't decode fully, or one that the drift rule would defer, or because a gap or a missing part of the change leaves it unapplied. It also stops before a run of parts that stops short of its stated last seq until it can read the next operation, which must be at or below the head too. [OPEN: group-wrong-last] `V` is the scratch database's version vector when it stops. If it meets a seq in two forms that are not the same operation, it stops before that change too.
3. **Export.** In one read transaction, it encodes the rows, the largest covered timestamp and the manifest.
4. **Upload.** If the directory for `V` already holds a snapshot the builder can use, the build is done. Otherwise it uploads every part that isn't there yet, checking each with `HEAD`, and then lists `snapshots/v1/`. If it can use a snapshot there with a larger total, it abandons the build. Otherwise it uploads the manifest last.

Engines that build the same snapshot at the same time write the same names.

**When to build.** An engine whose log is complete [OPEN: snapshot-builders] checks whether a snapshot is due, at most once a day, after a successful discovery and outside maintenance. An engine that isn't paused or retired, and that can upload, builds one when either holds: [AGENT CHOICE: snapshot-cadence]

- there is no snapshot it can use, and the log holds at least 1 MiB;
- the operations above the `V` of the newest snapshot it can use amount to at least 1 MiB, and at least a quarter of that snapshot's size. [AGENT CHOICE: snapshot-cadence]

It measures from its `op` rows. [OPEN: snapshot-builders] The user can also ask for one with `ge sync snapshot`. On a device whose log is not complete, that fails with a readable error that keeps its code and names the devices whose logs are complete. [OPEN: snapshot-builders] iOS builds only in a `BGProcessingTask`, usually overnight while charging. It builds only if its log is complete, so not with its default setting. [OPEN: snapshot-builders] Otherwise when and how often to build is policy.

A union can make a snapshot due at once, because the newest snapshot covers none of the device ids it added. Until a new one exists, a new device loads the old snapshot and then applies the whole log that the union brought in. Until a graph's first snapshot exists, a new device applies the whole log, including an import as one change.

#### Pruning snapshots

For each snapshot format version it knows, an engine keeps the two snapshots it can use that have the largest totals. Ties are broken by directory name. It deletes every other directory whose total is smaller than the larger of those two totals, with the manifest first and then its parts.

- That removes older snapshots, abandoned builds, and snapshots it cannot use that a usable one has passed. A directory with a larger total stays, since it may be a build in progress.
- A builder prunes after it uploads, and a compaction pass may prune too.
- Keeping two makes it rare that a snapshot is deleted while a device loads it, because the newest is pruned only after two more builds. A device whose snapshot is deleted starts its load again.
- How many are kept, and when pruning runs, is policy.

#### Starting from a snapshot

These devices start from a snapshot:

- a new device, whether or not it will keep the full log. A joining device's store is created empty, as a synced store with `meta.maintenance = 'rebuilding'`, so its first sync is this procedure;
- a device that does not keep the full log, when it rebuilds;
- a device that keeps the full log, when it rebuilds before its log is complete.

A device with a complete log rebuilds by replaying its own `op` rows. With `ge sync rebuild --from-remote`, any device can rebuild from the remote's segments, without a snapshot. Rebuilding and recovery says how the source is chosen and recorded. The steps are:

1. **Empty the tables.** In one transaction, set `maintenance = 'rebuilding'`. Empty the materialized tables (the node times included), the version vector and `deferred`. Keep `op`.
2. **Choose a snapshot.** Read the directory and the statuses, and complete the directory from a listing of `devices/v1/` (see Devices and the directory: The directory). List `snapshots/v1/`. Of the snapshots the engine can use, take the one with the largest total that passes every check. If none does, replay the log from the segments.
3. **Load the parts** in order, in transactions of about a second each.
   - For a tombstone row, insert it and delete its tag from the tag tables.
   - Insert each tag row and each data-version row, unless it is tombstoned. Insert each node-times row.
   - If `meta.pin_all` is set, add pinned wants for the versions that need a blob.
4. **Finish the load.** The transaction that loads the last rows also sets the version vector to `V`, and advances the clock by the receive rule from the snapshot's largest timestamp. On a device that does not keep the full log, it also deletes the `op` rows that `V` covers. The snapshot holds their whole effect, and they are never applied again. A device that keeps the full log keeps those rows as history.
5. **Catch up.** Download and apply the segments above `V` through the heads, including those of its own device. Then apply from `op` the device's own operations that are not announced yet, and clear `maintenance`.

An engine that finds `maintenance = 'rebuilding'` with a snapshot as the source when it starts begins again at step 1. So does an engine that finds a part gone in the middle of a load. Rows from two snapshots must never be combined. An engine may keep downloaded parts in its caches, by name.

**Example for step 4.** Device A adds an edge in its operation 7 and removes it in operation 9. A phone with an older program didn't know one of operation 7's fields, so it deferred 7 and everything that A wrote after it. Then the phone loads a snapshot that covers both operations. The snapshot holds neither the edge nor a tombstone for it. The phone's version vector now covers both, so its next upgrade applies neither of them, and the edge stays gone.

After the load, a device that keeps the full log backfills the history below the snapshot (see Backfill).

### Backfill

A device that keeps the full log is **backfilling** while its `op` table lacks operations that its version vector covers. This happens to a new device that started from a snapshot, and to a device that has just been switched to keeping the full log. Its log is **complete** once `op` holds every operation that the version vector covers.

- Backfill runs beside discovery, at low priority. It lists each device's prefix from the start and fetches the segments that hold covered operations that `op` lacks. It checks them as any reader does.
- It inserts each operation's most reduced form into `op`, in short transactions, and never applies it. [OPEN: trimmed-is-more-reduced] The operation's effect is already in the tables, through the snapshot or because it was applied before. The version vector covers the operation, so no later upgrade applies it either.
- It fills `grp_first` and `grp_last` too. One batch may hold only some of a group's parts, since nothing is applied.
- If a segment disappears during backfill, the engine lists that prefix again.
- Backfill never blocks uploads, wants or discovery.
- Until its log is complete, the device rebuilds from a snapshot, doesn't build snapshots [OPEN: snapshot-builders], and doesn't count as having the full log for restores and unions (see Rebuilding and recovery).

### Cold storage

The history stays under `ops/v1/` and never moves to other names. It may be moved in place to a colder storage class, but never to one that needs a restore or rehydration before a `GET`, such as Azure's Archive tier. At the size expected, this isn't worth configuring.

### What is permanent

This list adds nothing new. It collects the rules of the chapters on the remote that all readers rely on.

- **Object storage:** the object names, except for the parts of the names inside a snapshot format; that a name of a content-named object or record never holds two different plaintexts; the segment's plaintext, its size limit and the rule that merged segments are ordinary segments. [OPEN: random-or-deterministic-sealing] [OPEN: blob-names] [OPEN: operation-limit] [OPEN: segment-cap] [OPEN: compaction-permanent-points] [OPEN: object-names] [OPEN: operation-encoding] [OPEN: graph-id-size]
- **Encryption:** the primitives; every `info` string and derivation, including the tags and domain byte 9; the rule for where name keys and salts come from; the envelope with its header, chunks, nonces, associated data, framing and padding; kinds 1 to 8; the key record and supersession record formats; and the key code. [OPEN: random-or-deterministic-sealing] [OPEN: blob-names] [OPEN: chunk-size] [OPEN: rotation-confirmation] [OPEN: cipher-and-kdf] [OPEN: envelope-and-derivations] [OPEN: key-code-format]
- **Devices:** the status and directory names and kinds; status elements 0 to 7 and their meanings; [OPEN: status-encoding] the directory's contents [OPEN: directory-contents]; that readers apply a device's operations only through its head; that writers never lower a head, and a head never splits a change; who may write a status, always with a conditional write; that a retired status stays retired, although its head may still be raised; and that a device's status exists before its first segment. [OPEN: status-before-first-segment]
- **Compaction and snapshots:** complete history through every announced head; what trimming may do (see Trimming); the `snapshots/` prefix, and that readers ignore snapshot formats they don't know. [OPEN: compaction-permanent-points] If undecodable operations may be merged, also the structure that the same-operation rule reads. [OPEN: undecodable-operations] The same-operation rule and the most reduced form themselves are under Operations.

These can change without a new format version, but every engine follows them, so changing them needs care:

- which key is current, when an engine looks for keys, when a rotated-out device stops uploading, and when a restore starts a key;
- which name a reader tries first when it knows several name keys;
- the rules for building blocks and deleting segments.

The following are policy, so each device can change them without a migration:

- snapshot formats; fan-in, levels and block-aligned cuts; the 4 MiB merge cap, which can be lowered freely but raised only as far as the segment limit allows; [OPEN: segment-cap]
- when passes run, their budgets, and which engines compact; when snapshots are built, by whom, and how many are kept; the scratch database; whether trimming runs; the 30 seconds of listing again; the storage class;
- the intervals of discovery, cutting and status writes; names, labels and notices; the Keychain item's layout, although changing it needs a migration on every device.

## Labels and system nodes

Every edge label is a node (see Data model). This chapter says what kinds of label nodes there are, how a program finds, shows and creates them, and which system nodes every graph has. None of it is in the operation format: kinds, names and index entries are ordinary nodes, edges and data.

**Notation.** In this document, `@tags`, `@labels`, `@plain-labels`, `@import-urls`, `@mime-types` and `@file-extensions` stand for the system node of that name. They are not `ge` syntax (see Naming system nodes in `ge`). `P` is a plain label node, `S` a semantic label node, `L` any label node and `N` any node. Ids are shortened in examples.

### Kinds of labels

The kind and texts of a label are worked out from the current state at every read. Nothing records them on an edge, so nothing needs repair when an operation or a text arrives late, or when a text is edited.

- **Plain labels** are the default. Each edge can be renamed on its own. Plain labels with the same text count as one label.
- **Semantic labels** are shared by many edges and are renamed together. What makes a node a semantic label is being used as a label without being a plain label or a system label. Any node may label an edge, even one without a name.
- **System labels** have fixed ids that programs know.

Label nodes are ordinary nodes. They may have edges and data of their own, be walked to, and be linked to. For example, a plain label may carry a disambiguation that points to semantic labels it might mean. A node also exists by being the label of a live edge (see Merge semantics).

### Plain labels

A node `P` is a plain label exactly when the edge `(plain-labels, P, P)` is live. This is its **membership edge**, written `plain-labels -P-> P`. An edge `plain-labels -P-> R` with `R ≠ P` makes nothing a plain label.

- The text of a plain label is its node's data. `ls @plain-labels` lists each plain label by its own text, and `@plain-labels/foo` is the ordinary path that finds the plain labels with the text `foo`.
- The membership edge is not a use of the label. An unused plain label labels only its own membership edge, and listings of a label's uses leave that edge out.
- Writes under `@plain-labels` by path are refused, as other writes into system nodes are (`plain-labels-by-path`).
- Unused plain labels, such as a typing mistake whose edge was renamed, are kept.

**Same-text plain labels count as one label.** They are called **twins**. They arise when two devices first use a text at the same time, while a text has not arrived, or from a union. Twins have the same data hash, and they are matched by it, without needing their content.

- A query for the text matches edges labelled by any of them, and a listing shows one label.
- A command that takes away an edge takes away every edge with the same source and sink whose label is a twin. It lists every live tag of each. A path that names one twin by its id acts only on that one.
- A writer uses the one with the smallest node id, in code point order.
- They are never merged automatically. `mg` folds them by hand (see Commands that rearrange facts: `mg` on labels). There is no separate command for it. Folding them automatically can be added later without a format change.

**The plain label for a text.** A writer that needs a plain label for a text does the following:

1. It converts the text to NFC (see Merge semantics). A text that contains U+0000 is refused (`label-with-nul`).
2. It finds the plain labels with the text's hash. If there are any, it uses the one with the smallest id. If the text is one of the hierarchy's texts, it uses the hierarchy's own plain label instead (see The hierarchy). [OPEN: hierarchy-label-edits]
3. If there is none, it creates a node with a random id. In the same change it writes the membership edge and a set-data with the text.

The membership edge and the text are written only for a new node: they only make sure that the plain label exists. No id is derived from a text. A plain label is created only when the command is certain to write its edge, so a refused or ambiguous construction creates nothing.

**Editing a text.** `rn`, `mv` and similar commands never change a plain label's text. They move the edge to another plain label. But a user may edit the data of a plain label node with `vi`, which changes the text of every edge that uses that node. It does not change its twins. Every index entry keyed by the node follows its new text. Concurrent edits are an ordinary data conflict, and until it is resolved the label is found by either text.

### Semantic labels

A semantic label is primarily its node id, not its name. Several semantic labels may share a name, such as "author", with different meanings. The meaning comes from the programs that know the label, or from a description attached to it.

- **Names** are nodes: `S -name-> N`, where `name` is the system label and `N`'s data is the text. A name is never a plain label node. That would not be enough for names in several languages, and it would tie the name to whatever else is attached to the plain label.
- A label may have several names. The one shown is the first known name in code point order. This leaves room for languages later (`N -language-> …`). Multilingual labels are not part of version 1.
- Renaming a label means editing the data of its name node. Every edge that uses the label then shows the new name. Concurrent renames are a data conflict on the name node.
- **Names are only for display.** A name never makes a text find its node. Only an index entry does (see The label index). Finding nodes by name is what tags are for.
- Nothing stops a user from creating a second semantic label with an existing name.
- Semantic labels are made by hand with ordinary commands: create a node, give it a name node, index it if it should be found by typing, and use it. There is no `label new`, `label rename` or `label promote`.
- An edge adopts a semantic label through `rn`, like any other rename, for example `rn x/author author@S`. Use `at … rn` for several edges. A command that adopts a plain label as a semantic one may come later.
- If a user adds a name before the label's first name has arrived, the label has two names.

### The label index

The system node `labels` holds **index entries**. An entry `labels -K-> L` says that typing the text of the plain label `K` finds the label `L`. `K` is the entry's **key**.

- The index holds only semantic and system labels. Plain labels have no entries, since they are found by their own text. `ls @labels` is therefore a short list of the labels that can be typed by a text of their own.
- A reader counts an entry only when its key is a plain label whose data it knows (the hash is enough) and its sink is not a plain label. Keys that are twins count as one key.
- An index entry is not a use of its key. Listings of a label's uses leave it out.
- If the sink is a stub, readers resolve it to its survivor with the rules for stub ids. They refuse at cycles and forks. The stub still counts as reappeared (see Commands that rearrange facts: Stubs).
- Any node may be indexed. It becomes a semantic label the first time it is used as a label.

**Writing entries.** Indexing needs no new command. `mk @labels/author/@S` indexes `S` under `author`, and `rm @labels/author/@S` removes the entry, from every twin of the key. Adding an entry is an explicit add.

A construction step out of `labels` resolves a bare text only to the plain label for that text, never to an indexed label. This is needed because an entry must be keyed by a plain label, and once `S` is indexed, a bare `author` would mean `S` itself. Any other write under `labels` is refused with a readable error: an entry whose key is not a plain label (`index-key-not-plain`), or whose sink is a plain label (`index-plain-sink`).

Concurrent changes to the index need no rules of their own. Indexing a label while another device un-indexes it leaves it indexed. If two devices index two labels under one text, a construction with that text is refused as ambiguous until the user removes an entry or merges the labels. An entry whose key was deleted concurrently has no effect.

### System nodes

System nodes are ordinary nodes with fixed ids. Each program has a table of them, which it needs in order to create them.

| System node | Id | Purpose |
|---|---|---|
| origin | `000000000000` | the graph's first node |
| `system-nodes` | `0daCJjMrQel8` | the root of the hierarchy |
| `tags` | `pbYxBO6fzBQV` | the tag nodes |
| `import-urls` | `a0fVkm0kR7KE` | URLs that were imported |
| `historical-special-nodes` | `3JJvxFUHGAA1` | nodes kept from earlier versions |
| `sequence-ids` | `VEfLhuTgZ88Z` | under `historical-special-nodes` |
| `mime-types` | `927u9Xyky2pC` | the media types |
| `file-extensions` | `zsBuPkn5mh8F` | the file extensions |
| `labels` | not assigned | the label index |
| `plain-labels` | not assigned | the membership edges of plain labels |
| the system labels (below) | not assigned | |
| the scheme node `https` | not assigned | one per URL scheme the program knows, under `import-urls` |
| the plain labels of the hierarchy | not assigned | one per text in it |

The ids of the new system nodes are not assigned yet. It is also not specified what the member label's canonical name is, or whether the scheme node's `https` label is one of the hierarchy's plain labels. All programs must use the same ids and texts. [OPEN: system-node-table]

A SQLite graph has no `import-dates` node and no `file-hashes` node. Node-file graphs keep both for as long as they can be edited.

**Creating them.** Every program makes sure that the system nodes, the hierarchy and the index entries of the system labels exist: when it creates or opens a graph that it may write. These writes only make sure that something exists, so they write nothing that is already there. Opening a graph only to read it, or during maintenance, writes nothing. `ge` looks for missing parts in a transaction that only reads, and adds them in a transaction of its own. A system node that was deleted is therefore repaired the next time a program opens the graph to write it. `ge` never deletes a system node with `rmnf`, and never merges one away.

**Data of hard-coded system nodes.** `ge` and the app refuse data writes to system nodes with fixed ids, the hierarchy's plain labels among them. [OPEN: hierarchy-label-edits] When a program ensures a hierarchy label, it creates the node and its membership, and it sets the text only if the node has no current version. It never overwrites a version. [OPEN: hierarchy-label-edits] The text of a fixed id never changes between versions of a program: a new text gets a new id. [OPEN: hierarchy-label-edits] If another writer changes such a text anyway, the result is an ordinary conflict. [OPEN: hierarchy-label-edits]

#### System labels

| System label | Written by | Meaning |
|---|---|---|
| member, written `.` | `tag`, and the app's tag, favorite and list writers | is in: from a tag node, list node, type node or extension node to a member |
| `name` | the user, by hand | from a node to its name node |
| `description` | `desc` | from a node to its description |
| `favorites` | the app | from a parent to its favorites list node |
| `worse` | the app | from a parent to its worse list node |
| `merged-into` | `mg` | from a stub to its survivor |

- A system label has no name node. The text it is shown by comes from the program's table, which maps its id to a string. `ge` uses the canonical name, and the app uses a localized one.
- Because `merged-into` is a system label, an edge that a user writes with the text `merged-into` never redirects anything.
- Every program ensures an index entry for each system label it knows, keyed by the hierarchy's plain label for its canonical name. A user who removes such an entry therefore finds it again later.
- A program that doesn't know a system label, because a newer program added it, reads it like any other label that is not plain. It shows it by its index key, and the user can type that key. Nothing names an unknown system label by its edge in the hierarchy.
- System labels have no syntax of their own, apart from `.` for the member label. A label whose text is `.` is written `"."`. Both `.` and `*` stay for now: queries mostly use `*`, and `.` is for creating or naming a child as a member. Whether `*` should become the spelling that constructs a member has no answer yet. [OPEN: star-for-member]
- As in any step, a bare text in a label position finds a system label only through its index entry. The names in the hierarchy play no part in it. [AGENT CHOICE: typing-system-labels]

#### The hierarchy

`system-nodes` links directly to each other system node, the system labels included, with an edge labelled by its name. There are three exceptions: `historical-special-nodes` links to `sequence-ids`, `import-urls` links to the scheme nodes, and the hierarchy's own plain labels have only their membership edges. A reorganization into a hierarchy that people can read more easily waits until the parts that carry meaning are designed. Its shape is for the owner to decide. [OPEN: hierarchy-shape]

The labels of these edges are plain labels with hard-coded ids. They count as system nodes, and each has its membership edge and its text. Their texts include `mime-types` and `file-extensions`.

The import and every later construction use the hard-coded plain label for its text, so that the text does not have a twin from the first day. [OPEN: hierarchy-label-edits]

Searches that walk backwards from a node, such as the one that finds its tags, do not go through `plain-labels`, `labels` or the other large system nodes.

#### Naming system nodes in `ge`

`ge` has one token for `system-nodes`, the root of the hierarchy. A system node is written as an ordinary path from that token. If the token were `R`, then `R/labels/author/@S` would be the path for indexing `S`. The names are the edges of the hierarchy itself, so the parser needs no table of names, and the paths follow the hierarchy if it changes. `#t` stays as the shorthand for a tag node. A system node can also always be written by its id. [AGENT CHOICE: system-node-spelling]

The token itself is for the owner to choose. It must not read as the start of an id, as a label or as the current node. Until it is chosen, a system node is written by its id. [OPEN: hierarchy-root-token]

### Membership, tags, descriptions and lists

The **member label** says that a node is in something. Every writer writes it, and readers of SQLite graphs count only the member label as membership, so `x/.` finds every member. Other edges out of a tag node, a list node or a type node say something about that node itself, for example its description. If this is too strict in practice, readers may go back to counting other labels later, since a named edge can also mean containment, as a file name does in a directory.

- **Tags.** `@tags -t-> T` links to the tag node `T`, and `T -.-> x` tags `x`. A tag's name is the label of the first edge, normally a plain label. Tag nodes of one name are read as one tag, and a writer uses the first by node id in code point order. `tag #t x` creates what is missing, then adds the member edge to `T` as `mk` would. The app trims white space from the start and end of tag names, and normalizes them to NFC. The app has no separate flow for removing a tag: deleting the member edge is enough.
- **Descriptions.** `desc` links the current node to a new node that holds the text, with the system label `description`.
- **Favorite and worse.** The app puts a child of a node in a **list node**, which the node links to with `favorites` or `worse`. It adds the member edge from the list node to the child as an explicit add. If there are several list nodes, it uses the first by node id in code point order. If there is none, it creates one with a random id. Taking a child out removes its member edges from every list node of that list. The list nodes are shown as ordinary child rows. A child must be a child of the parent before it is put in a list. Callers do this only for a child, and only debug builds assert it, because another device may remove the link at that moment.

### Typing labels

| Form | Meaning |
|---|---|
| `author`, `"a b"` | the plain labels with this text, and every label indexed under it |
| `author@N`, `"a b"@N` | the label node `N`, which must have this text |
| `*@N` | the label node `N`, whatever its text |
| `.` | the member label |
| `*` | any label |
| `regex:"…"` | any label with a text that matches |

A typed text is converted to NFC and hashed. Through the `data_hash` index (see Local database), its hash finds the plain labels with that text. Their index entries find the labels indexed under it. So a label is found, used and not duplicated even when its text is long and is not on this device. A name alone never matches, and neither does other data with the same hash.

**The texts of a label** are the text of a plain label, or the names and keys of any other label. For a system label that the program knows, they also include its text from the program's table (in `ge`, the canonical name). A plain label or a name whose data is in conflict has the text of each of its current versions.

- **`text@N`** is refused unless the text is one of the texts of `N`. It is mainly for choosing a plain label where the bare text would mean another label. A written id must exist, as anywhere in a path.
- **`*@N`** is written that way because `@N` alone in a step already tests the node. `*@N` (labelled by `N`) and `*/@N` (any edge to `N`) differ by only one character.
- **In a query,** a bare text matches every label found by it, of any kind. `*` and regexes test every label's texts, whether or not it is indexed. A query step `.` matches only the member label.
- **In a construction,** a step that must create an edge chooses its label from what the text finds. One label that is not plain is used, so `mk x/description` uses the system label. Several such labels are refused as ambiguous, with each listed as `text@N`. If there is none, the plain label for the text is used. Where the walk can follow an existing edge, it does, as in any construction.
- **A stub as a label** means the stub itself in a query. Creating an edge labelled by one is refused (see Commands that rearrange facts: Stubs).

**Completion** may scan the labels of the edges at a node, without an index of label texts. Nodes rarely have more than about 1,000 edges, and larger ones may take longer. It leaves out labels whose texts are not on the device. It offers each label as a listing would write it, so one that isn't plain and isn't indexed is offered as `text@L`.

**Output can be typed back.** `ge` writes labels in a listing by these rules:

- The member label is written `.`. A plain label with the text `.` is written `"."`, and any other text that would not be read back is quoted.
- A plain label is shown by its text. If its texts are in conflict, the first in code point order is used. A system label that the program knows is shown by the text in its table. Any other label is shown by its first name in code point order, otherwise by its first key, otherwise by its id.
- A label that is not plain is written bare only when the text it is shown by is one of its keys and no other label in the listing is shown by that text. Otherwise it is written `text@L`. A semantic label that is not indexed is therefore always written `text@L`.
- A plain label is written bare. The exception is when a label in the same listing is indexed under its text. Then the plain label is written `text@P`, where `P` is the first of its twins, since the bare text would mean the indexed label in a construction. `text@P` selects only that twin.
- A label with no text to show is written `*@N`.
- Labels are sorted by the text they are shown by, in code point order, and then by label id and target id. Labels with no text come last. The app uses the same order, after any time it sorts by first. [OPEN: label-listing-details]
- If a label's name is in conflict, `ge` writes the label with its id and adds one note that gives the versions and how to keep one on the name node. [OPEN: label-listing-details]

When `mk` or `tag` creates a plain label, it prints `created 1 plain label` instead of the lines for the membership edge and index entry. `--verbose` shows those lines. `ls @S` shows a label's keys as its incoming edges from `labels`.

### Label texts on a device

Every device stores the text of every label, apart from texts that are long enough to be blobs. A text may have any length, and none is refused for its length. Writers include a text of at most 1 KiB inline in its set-data. A longer text is a blob, and is stored, encrypted and fetched like any node data (see Operations and Blobs). No separate table of label texts is kept.

**Nothing waits for a label text by default.** Long texts are fetched when they are shown, and nothing pins them automatically. Pinning everything makes them available offline. A program that shows a label whose text is a missing blob wants the blob as a client does, shows the label by its id, and goes on. If no engine runs, the want stays for the next one. During maintenance, the program only notes that the text is missing.

Regex steps skip labels whose texts are missing and say how many they skipped. A query can ask to download the missing texts and wait for them, so that its regex steps test every label. This also covers display: a listing with it shows every text. The spelling of this option is not specified. [OPEN: label-text-wait-spelling]

**A label whose text or creation has not arrived.** Because operations of different devices arrive in any order, an edge can arrive before the operation that creates its label. A name node or its data can also arrive late. Until then:

- `ge` shows the label as `*@N`, and adds one note after the command's output on stderr: `the text of 2 labels is not on this device (label-text-missing)`. It adds `; it is being fetched` when an engine is fetching a wanted text, or `; no sync service is running` when a text is wanted and no engine runs. When the operation has not arrived, `ge` can't tell that from a label without a text. [AGENT CHOICE: listing-markers]
- The app shows the label's full node id, all 12 characters, in secondary grey and monospaced. Where the text can be fetched, it adds a cloud symbol, and a tap fetches the text, as for a file. It shows the id and not the hash because the id is always known, even when only a use of the label has arrived, and because `*@N` takes it.
- Without a known hash, the label matches no typed text. If its hash is known and only its content is missing, it matches as usual. `*` matches it, and every command accepts it by id.
- Constructions are never refused for it. `mk` goes ahead with a note when a step's source has labels whose text is unknown. It may create a second plain label with the same text, and the two count as one once the first one's text arrives.
- A merge of a plain label with a label whose kind is not known yet is refused until its operations arrive.

Applying the downloaded operations of all devices in timestamp order would make this rare, and may be added later as engine work. It must keep each device's order, skip an operation that can't apply yet rather than wait for it, download before it applies so that one slow download doesn't hold back the rest, and apply each change whole (see Writing and applying changes).

**Data that is not valid label text.** Label texts are ordinary data, so a label or name node may hold something else, for example after `swd`. Data that is not valid UTF-8, or not in NFC, counts as no text. The label is shown as one whose text is missing (`*@N` in `ge`, the node id in the app), but without the note and without the cloud symbol. No typed text matches it, because the hash of a typed text is always that of its NFC bytes.

Data writes neither refuse such data nor normalize it. `vi` keeps the final newline as it was: it writes the data without the final newline that the editor added, unless the data ended in one before the edit. Otherwise the first edit in an editor such as vim, which adds a final newline, would leave a label that no typed text finds. [OPEN: vi-final-newline]

Two implementations may normalize code points differently if one of their Unicode tables does not assign them yet. This is accepted. [OPEN: nfc-unassigned-code-points]

### Deleting a label node

`rmnf` of a label node also removes every edge it labels. There is no further check, because `rmnf` already means that the user is certain.

- For a plain label, this includes the index entries that it keys. `rmnf` lists them: `un-indexed @S from author`. They are not moved to a twin. Indexing again takes one `mk`.
- Entries that point to the deleted label go with its other edges.
- `rmnf` of a stub deletes only the stub (see Commands that rearrange facts: Stubs).

**A concurrent use.** One device deletes a plain label while another device adds an edge that uses it. The edge survives, and so does the label node, but without its membership edge and its text. The edge shows as `*@P`. The log still holds the text. This is accepted, with no extra writes when a label is used. [OPEN: label-deleted-while-used]

## Commands that rearrange facts

This chapter covers `rn`, `cl`, `mv`, `cp`, `dd`, `mg`, `split`, `sd`, `swd` and `rmnf`, down to the actions they write. `vi` and the reading commands are in Data conflicts in use. None of these commands needs an action kind of its own.

### Rules for every command

Each command is one transaction and one change (see Changes and groups). It reads the state in that transaction and writes the following:

- **For each edge it takes away,** a remove-edge action that lists every live tag of that edge. An edge that was added twice has two. This includes each edge that reads as the same edge because its label is a twin (see Labels and system nodes: Plain labels).
- **For each edge it puts somewhere,** an add-edge action with a fresh tag, as the sections below say.
- **For data,** set-data actions that replace exactly the versions that the writer saw.
- **For a fact that ends where it started,** nothing. A rearranging command never removes and adds again a fact that stays, and never sets data to the value a node already has when its data is not in conflict. Adding it again under a new tag would undo concurrent edits on other devices.

An **explicit add** writes a fresh tag even if the fact exists, so that it survives a concurrent removal that did not see it. An **ensure write** makes sure that a fact exists, and writes nothing if it does (see Merge semantics). Creating a plain label, system nodes and the endpoints of an edge are ensure writes.

An edge is only its three node ids, and edges have no times of their own. Two devices that rearrange the same edge concurrently can therefore leave two edges. No removal kills tags that its writer did not see, and version 1 has no action that removes them in bulk.

### `rn`, `cl`, `mv`, `cp` and `dd`

- **`rn p q`** removes the selected edge and adds the destination edge, or one for each parent with `--all-parents`. A destination that equals the original is left as it is. `cl` writes only the adds.
- **`mv p q`** removes the last edge of every match, and adds it again with `q`'s one node as its source, or as its sink for a reversed step. An edge whose moved form is itself is left as it is. `cp` writes only the adds. The edges keep their label nodes.
- **`dd l`** takes the targets of the `l` edges of the current node, in node id order. If there are at least two, it removes those edges and adds `l1`, `l2` and so on in their place. The new labels are the plain labels of those texts. With fewer targets, it writes nothing.

**Destination edges.** The destination edges that `cl` and `cp` add are explicit adds. So are those of `rn` and `mv`. [OPEN: explicit-destination-edges] Otherwise the connection can be lost. Suppose `x` has the edges `x -a-> o` and `x -b-> o`. One device renames `a` to `b`, while another removes `b`. If the rename does not add `b` again, no edge from `x` to `o` is left. [OPEN: explicit-destination-edges] It is not specified whether the edges that `dd` adds are explicit adds or ensure writes. [OPEN: dd-destination-edges]

**A new label** is resolved as in a construction (see Labels and system nodes: Typing labels). Its plain label node, if it must be created, is created in the same change.

**Concurrent edits.** The results follow from add-wins edges:

| Another device concurrently | Result |
|---|---|
| renames the same edge to another label | both new edges (see Merge semantics) [OPEN: concurrent-renames-and-moves] |
| moves the same edge to another node | both new edges (see Merge semantics) [OPEN: concurrent-renames-and-moves] |
| removes the original edge | the new edge stays |
| removes an existing destination edge of `rn` or `mv` | the destination edge stays [OPEN: explicit-destination-edges] |
| adds the original edge again | both edges |
| deletes an endpoint | the new edge stays, and keeps the node, without the node's deleted data |
| merges an endpoint away | the new edge is on the stub, which has reappeared |

Two devices that run the same `rn` leave one edge with two tags. Two concurrent runs of `dd` that saw the same targets give the same numbering. If they saw different targets, every edge is kept, but a number may lead to two targets, which the user tidies. A target that another device adds concurrently keeps the label `l`.

### `mg`

`mg` is copy plus stub. `mg a b` merges `a` into the **survivor** `b`. It moves what its writer saw, and nothing that arrives for `a` later. It doesn't forward later facts, and it adds no merge action, no representative of a set of nodes and no lookup table. Forwarding would put node identity in the format for good. A merge action with a version vector of what its writer saw does not give every device the same state when merges are concurrent, unless it has a permanent routing rule and stores the original ids. Either can be added later as a new action kind. Nothing is reserved for them.

**Which node survives.** Each argument must reach at least one node, and together they must reach at least two. A node that is reached more than once counts once.

- A system node is never merged away. If one of the nodes is a system node, it survives. Two system nodes are refused, and so is `--keep` on a different node.
- Otherwise `--keep`, on at most one argument that reaches exactly one node, names the survivor.
- Otherwise, if the nodes are plain-label twins, the survivor is the one with the smallest id. Other writers use that twin too. A hard-coded twin survives as a system node.
- Otherwise the first node of the first argument survives.

Afterwards the current location is the survivor.

**What it writes,** all in one change, for each merged-away node `a` and the survivor `b`:

1. **Edges.** It removes every edge that has `a` as source, sink or label, listing all its live tags. For each, it adds the edge with `b` in place of `a`, wherever `a` stood. Edges between merged nodes become loops. The adds are explicit, even when `b` already has the edge. Otherwise, if another device concurrently removes `b`'s edge, the connection disappears from both nodes. These edges are not copied:
   - the `merged-into` edges out of any merged node. Those out of `a`, except to `b`, and those out of `b` are removed. Without this, finishing a merge would leave a loop on the survivor, and the redirect would be lost;
   - the membership edge of a merged plain label, which is only removed.
2. **Uses of a label.** The edges that `a` labels are moved as in step 1. Nothing reads the uses of a stub as uses of its survivor. That can be added later as a reading rule, without a format change. Moving a use costs about 120 bytes. Index entries that a merged plain label keys move in the same way, and mean the same since the survivor is a twin. Index entries that point to `a` are ordinary edges into it, so `b` can then be found by `a`'s keys.
3. **Data.** See Data in `mg`, below.
4. **Node tags.** It removes all of `a`'s node tags.
5. **The stub.** It adds the edge `a -merged-into-> b`. If the edge exists already, it stays.
6. **Times.** The change has no import flag. It writes one add-node of `b` that carries `a`'s creation time, and so the survivor takes the earlier creation time. [OPEN: mg-creation-time] If `a`'s creation time is unknown, it writes none. [OPEN: mg-creation-time] The earlier time then stays on the survivor for good, and a later split cannot take it back. [OPEN: mg-creation-time] Later deletions of the survivor also list the add-node's tag. [OPEN: mg-creation-time]

A later `mg b c` rewrites every edge that touches `b`, so the edge `a -merged-into-> b` becomes `a -merged-into-> c`. So chains of merges made one after another need no rule of their own.

#### Data in `mg`

- **With `--keep`,** the survivor's data is left as it is, even if it has none. This loses the data of both nodes if another device concurrently merges them in the opposite direction with `--keep`: each merge deletes what the other keeps. [OPEN: mg-keep-write] The data of the other nodes is discarded, with a warning that names them.
- **Without `--keep`,** at most one of the nodes may have data. Empty data counts as none here. If the survivor is not that node, `mg` writes a set-data on the survivor with the same hash and size, and with the inline content if the source has it. It replaces the survivor's current versions, such as an old deletion. It reads no blob. If several nodes have data, `mg` changes nothing, names them, and suggests a `--keep`.
- **Twins** have the same data, so merging them needs no `--keep`. Nothing is written to the survivor's data. If two devices merge twins in opposite directions with `--keep`, both twins lose their text and their membership edge. [OPEN: mg-keep-write]
- For each merged-away node with data, it writes a deletion that replaces its current versions.
- If the data of any of the nodes is in conflict, `mg` fails with `data-conflict`, with or without `--keep`. The user first resolves the conflict. [OPEN: mg-on-conflicted-data]
- Edges that give a file its types and extensions move like any other edge. With `--keep`, the warning also says that the types of the discarded data stay on the survivor. [AGENT CHOICE: mg-discarded-types]

#### `mg` on labels

A plain label may be merged only into a twin. `mg` refuses any other merge that involves a plain label, with a readable error and its code. This covers two plain labels with different texts, and a plain label with a node that is not plain. Use `rn` to move uses to a label with another text. Merging twins changes nothing a user sees except that the duplicate is gone. The merged twin becomes a stub, and its uses move.

Two semantic labels can be merged. The survivor then has the names, the description, the index entries and the uses of both.

#### Large merges

Above 10,000 edges, `mg` states the size and asks before it starts, outside any transaction. It counts edges into and out of the merged nodes, as well as uses:

```
merging @a into @b copies 48,210 edges (about 6 MB to sync)
proceed (y/n): 
```

`y`, `Y` and `yes` proceed. `n`, `N`, `no` and the end of input cancel with `cancelled!`. After any other answer it asks again with `please enter (y/n): `. The prompt about a dualized graph also takes the end of input as no. `mg --yes` skips the question, for scripts. The app shows the same text in an alert.

### Stubs

A **stub** is the node `a` that a merge leaves, with its edge `a -merged-into-> b`. It exists as the source of that edge. Each merge leaves one stub node and one edge. A program without this rule would show a stub as an ordinary node.

**Typed and stored ids.** Where a node is expected, the id of a stub resolves to its survivor, at read time only. Nothing is written. This applies to ids that a user types, and to stored ids such as the sinks of index entries. Each reader follows `merged-into` edges transitively. It prints a note of one line: `@a was merged into @b`. A walk that reaches the stub, for example through a backlink, reaches the stub itself.

If it meets a cycle or a fork, it refuses and lists the candidates: `@a was merged into @b and @c; name one`. A cycle comes from concurrent merges in opposite directions, and a fork from merges of one node into two. No rule picks one of them, since that would be a guess that the user can't see.

There are three exceptions:

- **As a label in a query,** `*@a` means the stub itself. Stray uses are listed this way, can be typed back, and can be removed with `rm x/*@a`. Creating an edge whose label is a stub is refused, and the message names the survivor.
- **`rmnf` of a stub's id deletes the stub.** The redirect is gone and the survivor is not changed. It prints `removed stub @a (merged into @b); @b is unchanged`.
- **`mg` with a stub and its survivor** finishes a merge (below). There a stub's id names the stub itself when another argument is its survivor, or one of the candidates at a cycle or a fork. [OPEN: naming-a-stub] How a user names a stub in any other command, for example to look at its data, is not specified, apart from walking to it. [OPEN: naming-a-stub]

**Reappeared stubs.** A stub has **reappeared** when it has anything besides one `merged-into` edge. These can be an edge or data that another device added concurrently, a concurrent use as a label, two `merged-into` edges, or its part in a cycle.

- A stub that has not reappeared gets no marker, warning or badge.
- `ls` marks a reappeared stub with `(merged, has new changes)` at the end of its line, after its tags. [AGENT CHOICE: listing-markers] `cd` to a reappeared stub warns and names the command that finishes the merge, and the app shows a badge.
- **Finishing the merge** is an ordinary `mg` that names the survivor, such as `mg a b` again. It moves everything except the `merged-into` edges, by the rules above, and removes the survivor's own `merged-into` edges. For a fork, the user names one of the targets. For a cycle, the user names the node that should survive. Finishing is offered, and never happens automatically: several devices would do it at once, and each would write its own copies.

**Where stubs show.** `merged-into` edges are not hidden. They show among the backlinks of the survivor, which are less prominent than forward links. Stubs also show in lists of all nodes, though they can't be reached from the origin.

**Concurrent edits.** Apart from the first two rows, the results are visible and can be finished by hand:

| Another device concurrently, during `mg a b` | Result |
|---|---|
| removes an edge of `a` | the edge comes back, on `b` |
| runs `rmnf a` | the edges and data that were copied stay on `b`, so the deletion is undone |
| removes `b`'s copy of an edge that `a` also has | the edge stays on `b` |
| runs `rmnf b` | `b` keeps what came from `a` |
| adds an edge to `a`, or uses it as a label | it stays on `a`, and the stub has reappeared. A use shows as `*@a` |
| renames or moves an edge of `a` | the copied edge and the new edge are both there. If the new edge touches `a`, the stub has reappeared |
| edits `a`'s data | `a` has the edit. If `mg` deleted data on `a`, the edit and the deletion are in conflict. `b` has the version that `mg` saw |
| runs the same `mg a b` | one stub, and one `merged-into` edge with two tags |
| runs `mg b a` | the two nodes' edges are swapped, and each points to the other: a cycle |
| runs `mg b c` | `b` reappears with the edges of `a`, and the stubs form the chain `a`, `b`, `c` |
| runs `mg a c` | the edges of `a` are on both `b` and `c`, and the stub forms a fork |
| runs `mg q a` | the edges of `q` are on `a`, and the stubs form the chain `q`, `a`, `b` |

The first two results are accepted: both keep edges rather than lose them, and both can be seen afterwards. The operations that create a merged label can also arrive after the merge. Then the stub regains its membership edge and text, and has reappeared.

There is no unmerge command. `split` is the way to undo a merge by hand.

### `split`

`split [^v]` gives the other versions of the current node's data nodes of their own. A conflict never causes a split on its own. If each device that saw the conflict split the node, each would create its own new nodes. It needs no change to the format.

On a node whose data is in conflict, in one change:

- The current node keeps the content `v`, or the oldest content if none is given. Its set-data replaces every current version.
- Each other content becomes the data of a new node with a random id: an add-node, and a set-data that replaces nothing. The new node also gets copies of every edge into and out of the current node, as explicit adds, with the new node in its place. A loop becomes a loop on the new node. Edges that the node labels are not copied.
- Inline content is copied from the source, so no blob is read. The origin fields are as Operations says. [OPEN: origin-field]

A deletion is never given a node, and the current node does not keep it by default. `split ^deleted` is refused with `deleted-version`. If only one content is not a deletion, `split` changes nothing and fails with `nothing-to-split`. It suggests `sd ^v` to keep the content and `sd ^deleted` to delete it. [AGENT CHOICE: split-and-deletions]

On a node whose data is not in conflict, `split` creates one new node with a random id, the same data if there is any, and copies of every edge into and out of the node. A version argument is allowed only if it names the node's value. The user then removes the edges from each node that belong to the other. This is how to undo a merge by hand. It does not bring back the merged node's id, which belongs to the stub. [AGENT CHOICE: split-without-conflict]

`split` copies every edge. For some edges that have a special meaning, it is not specified what the copies should be. A copied `merged-into` edge makes a fork of each stub that points to the node. A copied membership edge of a plain label does not make the new node a plain label. A copied index entry makes constructions with its key ambiguous. [OPEN: split-structural-edges]

```
$ ge -e 'cd notes; split'
@1 keeps ^3fa2c1 (Devins-MacBook-Pro (this device), Oct 28 14:03)
@New1 has ^9b07e2 (iPhone, Oct 28 14:05)
+ 0 -notes-> New1
+ New1 -description-> 7
```

**Concurrent edits.** An edge that another device adds to the node stays on that node only. An edge it removes stays on the new node, whose copy has its own tag. An edit of the node's data is in conflict with the version that `split` kept. Two devices that split the same conflict each make their own new nodes. The duplicates are accepted, nothing is lost, and the user can merge them.

### `sd` and `swd`

`sd` (`set-data`) sets the data of the current node. `swd` (`swap-data`) exchanges its data with another node's. To change another node, use `at`.

- **`sd ^3fa2c1`** sets the data to that version of the current node, and **`sd ^deleted`** removes the data.
- **`sd p`** sets the data to that of the one node that `p` reaches. It is refused if that node has no data, so that a mistyped path can't remove data. Removing data is always explicit, with `sd ^deleted`.
- **`swd p`** exchanges the data of the current node with that of the one node that `p` reaches. Either node may have none, and then the other one is left with a deletion.
- Each writes the hash, the size and any inline content, so neither reads a blob nor needs a download. The set-data replaces every version that the writer saw. The argument of `sd` may later accept other sources, such as a file.
- Setting the value that a node already has writes nothing, unless its data is in conflict. Then every write resolves the conflict. `sd` can't know which versions the user saw in an earlier list, so on a conflict it prints each content that it replaces, with its device and time. A version that arrived in between then shows. [OPEN: sd-output]

No command but an import writes types. After `sd`, `swd`, `vi` or a resolved conflict, a node keeps the types it had (see Imports, types and migration: Reading types). [AGENT CHOICE: types-after-data-changes]

### `rmnf`

`rmnf` removes every edge of each target node, its node tags, and every edge it labels, and deletes its data (see Merge semantics). Each removal lists all the live tags it saw. For the edges that a node labels, the index entries it keys, and stubs, see Labels and system nodes: Deleting a label node, and Stubs. If any target is a system node, `rmnf` deletes nothing. With `--dry-run`, it lists what it would delete, including the edges a node labels. `rmnf` of a node whose data is in conflict goes ahead, and its deletion replaces every current version that it saw.

## Data conflicts in use

Merge semantics says what data versions are, and which are current. This chapter says how programs show, read and resolve them.

### What is a conflict

A node's data is **in conflict** when its current versions have two or more different contents. A content is a hash, or the deletion. The same content written concurrently is one value, and two deletions are no conflict. This is how a reader interprets the versions. It is not part of the format: every device stores all the current versions, and the next write replaces them all.

| Contents of the current versions | The node's data |
|---|---|
| none, or only the deletion | no data |
| exactly one hash | that content |
| two or more | in conflict between those contents |

A conflict is always shown with every content. No rule, such as taking the latest, resolves it silently. It stays a state of one node, and is never shown as several nodes. Last-writer-wins can be added later for particular fields without a format change.

### Naming and showing a version

**Names.** `^` and a prefix of the content's BLAKE3 hash in hex name a version, such as `^3fa2c1`. `^deleted` names the deletion. A version is an argument of data commands, not part of the path language: a path names nodes. These names are the same on every device and in every list, and don't change when another version arrives.

`ge` prints 6 hex digits, or as many more as it needs to tell the node's contents apart. It accepts any prefix of at least one digit, in upper or lower case, that matches exactly one of the contents. Otherwise it fails with `no-such-version` or `ambiguous-version`, and lists the contents. On a node whose data is not in conflict, the name of its only content is accepted. [AGENT CHOICE: version-names]

**What is shown with a version:** the device's name, the time it was written, and its size. The name is shown by the rules in Devices and the directory. `ge` adds `(this device)` after its own device's name. The time is that of the version's operation, in local time, or the one in its origin if it has one. [OPEN: origin-field] If a time is ambiguous in the list, seconds are shown too, and the year is shown if it isn't the current one. `ge` reads names from its local table (see Local database), since it has neither credentials nor keys. The name is not in the operation, so a device that was renamed shows its new name on every version it wrote. [OPEN: names-not-in-operations] Listing never downloads anything.

A version from the import has an unknown time. The data rows and the snapshot rows do not say which versions those are, so no reader can tell them apart from the others. [OPEN: imported-version-times]

**Order.** Contents are listed by the earliest version of each content: by its operation's timestamp `(wall, counter, device)`, then by its seq and index. This also decides which content is the oldest. It uses the operation's own timestamp even if the import flag says that its clock counts for no node's times. So every device that has the same versions uses the same order. [AGENT CHOICE: version-order]

### `ge`

**A command that needs the data of a node whose data is in conflict fails** before it changes anything, unless it is given a version. The error lists the contents and says how to name one:

```
$ ge -e 'cd notes; vi'
the data of @1 is in conflict between 2 versions (data-conflict):
  ^3fa2c1  1.2 KB  Devins-MacBook-Pro (this device)  Oct 28 14:03  "Shopping: milk, eggs, …"
  ^9b07e2  1.3 KB  iPhone                            Oct 28 14:05  "Shopping: milk, bread, …"
open one with `vi ^3fa2c1`, keep one with `sd ^3fa2c1`, or give each its own node with `split`
```

The quoted text is the start of the first line, if the content is UTF-8 text on this device. A deletion is listed as `^deleted  no data`. No command lists every node whose data is in conflict.

| Command | On a node whose data is in conflict |
|---|---|
| `cat`, `si`, `vi` | fail |
| `cat ^v`, `si ^v` | print that version, or show it as an image. `^deleted` is refused (`deleted-version`) |
| `vi ^v` | edits that version. `^deleted` starts empty. Saving resolves the conflict |
| `sd ^v`, `sd ^deleted` | resolve it. There is no separate command for this: `resolve` is the command for debugging paths |
| `sd p` | resolves it. It fails if the data of `p`'s node is in conflict |
| `swd p` | fails if the data of either node is in conflict |
| `split [^v]` | gives each other content its own node |
| `mg` | fails [OPEN: mg-on-conflicted-data] |
| `rmnf` | goes ahead. Its deletion replaces every version |
| commands that only use edges and node ids | not affected |

`cat [^v]` prints the data of the current node unchanged. Like all output, it is written after the transaction ends. If a content is not on this device, the command fetches it through the sync engine, as for any data.

**`vi`** reads the data in one transaction, runs the editor, and writes in another. Its set-data replaces exactly the versions that it read before the editor started. A version that arrives meanwhile therefore stays, and `vi` says so after saving: `the data of @1 changed on iPhone while you edited it; it is now in conflict between 2 versions`.

Saving data that has not changed writes nothing. The exception is saving one version of a conflict with `vi ^v`: it resolves the conflict even if the content is the same. Leaving the editor without saving writes nothing and resolves nothing. `ge` must therefore be able to tell whether the editor saved the file, even if its content is the same. If `vi` starts without a version on a node whose data is in conflict, it fails before it starts the editor. It never shows several versions in one file with conflict markers.

**Markers.** `ls` marks each target whose data is in conflict with `(data in conflict)` at the end of its line, after its tags. [AGENT CHOICE: listing-markers] `cd` to such a node warns once: `the data of @1 is in conflict between 2 versions; vi lists them`.

**A dry run** says which versions it would replace: `would set the data of @1 (12 bytes), replacing 2 versions`.

**Resolving** writes a version with the chosen content, or a deletion, that replaces every current version the writer saw. It needs no download. It must not only kill the other versions: if two devices then chose differently, each would kill the other's choice, and no data would be left. With a new version on each device, the two choices are in conflict again. If two devices choose the same content, there is one value. If one device resolves the conflict while another edits a version, the result and the edit are in conflict.

Names and plain label texts in conflict match any of their texts (see Labels and system nodes). Resolve them on the name node or the plain label, as for any other data. Node-file graphs have no versions. `split` and every version name but `^deleted` are refused there (`no-versions-on-node-files`).

### The app

A node screen shows a conflict in place of the data, under the heading "Conflicting versions". Each content has a row with its device, time and size, and a preview: the first lines of a text, or a thumbnail of an image that is on the device. A tap shows the whole version, and downloads it if needed. A deletion's row reads, for example, "Deleted on iPhone, Oct 28 14:05". The actions are: [AGENT CHOICE: app-conflict-screen]

- **Keep this version**, on each row. For a deletion it is called **Delete the data**. [AGENT CHOICE: app-conflict-screen]
- **Keep both**, or **Keep all** if there are more than two, when at least two contents are not deletions. This is `split`, with the oldest content that is not a deletion kept. [AGENT CHOICE: app-conflict-screen]

A child whose data is in conflict has a badge on its row. [AGENT CHOICE: app-conflict-screen] If a label's name is in conflict, it also has a badge, and its screen shows the versions of the name node with the same actions. [AGENT CHOICE: app-conflict-screen]

Keeping a version replaces exactly the versions that the screen showed. If another version arrived after the screen was drawn, it stays, and the screen then shows it. Nothing that the user didn't see is dropped. Deleting a node whose data is in conflict goes ahead, as `rmnf` does. Once the app can edit data, it uses the same rule: a write replaces the versions that the app showed. The node's screen refreshes when a version arrives or is replaced.

### Deleted nodes that are kept

When one device deletes a node or its data while another edits the data, both versions stay, and the node's data is in conflict. The node still exists because one of its current versions has a hash. But the deletion removed the edges that led to it, so a user would never find it. Whether a deletion version is also written for a node without data is covered in Merge semantics. [OPEN: deletion-leaves-a-mark]

A device therefore adds a **`deleted node kept`** notice after it applies a change that leaves a node as below. The recommended answer would replace this notice with a query. [OPEN: deletion-leaves-a-mark]

- the node's current versions include both a deletion and one with a hash;
- no live edge leads to it.

It checks only the nodes that a set-data, remove-node or remove-edge action of the change touches, through indexed lookups. A change written as a group is checked once, over the nodes that all of its operations touch.

```
deleted node kept: @Xy3q… was deleted on iPhone while Devins-MacBook-Pro changed its data; it was kept, in conflict, and nothing links to it (cd @Xy3q… to resolve it)
```

The example shortens the id, but the notice gives it in full. The notice is stored in `sync_state.notices` (see Local database). `ge sync status` shows it, `ge sync dismiss` dismisses it, and the app's sync settings list it with a link to the node. [OPEN: deletion-leaves-a-mark] Each device adds and dismisses its own notice. [OPEN: deletion-leaves-a-mark] Restoring the edges that the deletion removed, from the full log, may come later.

## Imports, types and migration

### URL imports

A URL in a command's path imports what it names, and the path then means the node that holds it. A URL import is part of the change of the command that names it. If the command fails, nothing from the import stays in the log. Inside `at`, each target's import is part of that target's command. The blob that was downloaded may stay in the local blob store without an operation, since it is stored before the transaction. It takes only space until it is collected (see Blobs). On a node-file graph, a URL import is a change of its own and stays if its command fails. It is not specified whether that also changes. [OPEN: node-file-url-imports]

**Order.** `ge` first checks that it may write the graph. It then asks any question it has (for example, about a dualized graph), fetches the URL, and computes the hash of the content and stores it. Only then does it begin the transaction. So a refused command has fetched nothing, and no transaction waits for the network.

**Caching.** Downloads are cached in memory for the session, according to the response's cache headers: until they expire, and with revalidation where the response allows it. Later commands of the session use the cache even if the command that downloaded the URL failed. The cache is never stored in the graph, and is not kept between sessions. Within one command line, each URL is fetched once.

**In a new session,** a URL is downloaded again by default. Reusing the node of an earlier import from `@import-urls` without downloading is opt-in. Its spelling has not been chosen. [OPEN: url-reuse-opt-in]

#### Where imported URLs are stored

```
@import-urls -https-> H -i.pximg.net-> D -img-original/…/123_p0.png-> node
```

- **The scheme** comes first, so that other schemes such as ssh and ftp can be added. `H` is a system node with a fixed id, one for each scheme the program knows. The node labelled `https` holds both http and https URLs. Downloading one again tries https first, then http.
- **The domain** has one node. Its label is the domain in lowercase, with the port if the URL has one. If two devices each import their first URL of a domain, there are twin domain nodes. They are handled like plain-label twins: readers read all of them, writers use the one with the smallest id, and `mg` folds them by hand.
- **The rest of the URL** is one label on the edge from the domain node to the imported node. It keeps its case, and includes the query string and the fragment. There is no node for each part of the path. It is not specified exactly how a URL is split. Examples are an empty path or one that is only `/`, the slash before the path, a user name in the URL, and a URL without a path but with a query. [OPEN: url-splitting]

The labels are plain labels, so they are normalized to NFC. This can change a URL that contains characters outside NFC, though URLs are normally percent-encoded. This is accepted. Such URLs are counted at the migration. [OPEN: nfc-url-labels]

The edges to an imported node are ensure writes. If the content is the same, downloading a URL again writes nothing. If its content changed, the import adds an edge to the node with the new content and keeps the old one, so that the URL leads to everything that it has served.

### Directory imports

`:i dir` imports a directory under the origin. Each directory and file becomes a node, and its name is the label of the edge that leads to it. A file's content is its node's data. The files are read, hashed and stored before the transaction, and the import is one change. Parts of the directory that can't be read are skipped, with a warning that names each one and says why (`unreadable-files`). If the given directory can't be read, the command fails (`unreadable-directory`).

### Reusing a node with the same content

A SQLite graph has no `@file-hashes`. Content is named by its BLAKE3 hash, so the blob store already keeps one copy of it. An import finds nodes that hold the same content through the `data_hash` index (see Local database). It reuses one that has the same hash and the media type that the import detects (below). [OPEN: reuse-by-hash] Label texts, names and descriptions made by hand have no type, so they are never reused. [OPEN: reuse-by-hash] If several nodes are eligible, the one with the smallest id is used. [OPEN: reuse-by-hash] A node whose data is in conflict is never reused. [OPEN: reuse-by-hash] If no node is eligible, the import creates one.

Two devices that import a file at the same time may leave two nodes with the same content. This is accepted. Node-file graphs go on using `@file-hashes` while they can be edited. [OPEN: reuse-by-hash]

### Media types and file extensions

Types and extensions are ordinary edges, so a file can deliberately have several of them. They belong to the node, not to a version of its data, and the operation format knows nothing of them.

```
@mime-types -image-> K -png-> T -.-> file
@file-extensions -png-> E -.-> file
```

- `K`, `T` and `E` stand for the top-level type, the type and the extension. They are ordinary nodes with random ids, created when they are first needed. They can have edges of their own, such as a description. [OPEN: type-tree-shape]
- A file is a member of each of its types and extensions. Their two labels are plain labels, and membership is the member label, exactly as for tags (see Labels and system nodes). [OPEN: type-tree-shape]
- `ls @mime-types/image/png` lists every PNG, and the path `@mime-types/video/*/*` matches every video. `@mime-types/video/*` matches the type nodes. A subtype that contains `+` needs quotes, as in `@mime-types/image/"svg+xml"`. [OPEN: type-tree-shape]
- Only this shape counts. A member of a node directly under `mime-types` has no type. [OPEN: type-tree-shape]
- Ordinary writes by path under `mime-types` and `file-extensions` are allowed, as under `tags`. To set a type by hand, use `tag @mime-types/text/markdown @N`. To remove one, remove its member edge. Both raise the file's modification time. [OPEN: type-tree-shape]
- Two devices that each use a new type for the first time create twin nodes. Reading by path unites them, a writer uses the first by id in code point order, and `mg` folds them. [OPEN: type-tree-shape]
- Deleting a type node removes the type from its files, not the files. If another device gives a file that type at the same time, its member edge keeps the type node, but the node is no longer under `mime-types`, so the file reads as untyped. [OPEN: type-tree-shape]
- A stub has no type edges, so it is not in any list of a type.

**Values.** A type is in lowercase, without parameters: `text/plain; charset=utf-8` is stored as `text/plain`. Text is taken to be UTF-8. [OPEN: normalized-type-values] An extension is in lowercase and without the dot. It is what follows the last dot of a file name, or of the last part of a URL's path, so `a.tar.gz` has the extension `gz`. [OPEN: normalized-type-values]

A node may have several types or extensions, or none. None means that the type is not stated, not that there is a fault.

#### What an import writes

Only programs that bring in data from outside write types, in the same change as the data. `vi`, `sd`, `swd`, `mg`, `split`, `desc` and `text` do not, and neither do sync and writing a label, a name or a description. A program that reads a type by looking at the content never stores it. Imports on node-file graphs write no types before the migration, which types all data. [OPEN: migration-typing]

- **What is written:** always a type. An extension is written only if the source names one that agrees with the type. [OPEN: import-types]
- **Which source decides:** the content decides the type. `ge` uses `file(1)`. If that gives only `text/plain` or `application/octet-stream`, which are the **generic** types, and the response's `Content-Type` is more specific, that is used. Directory imports have no `Content-Type`. [OPEN: import-type-source]
- **The extension** is the one in the URL's path or the file's name. If it contradicts the type, it is not written. [OPEN: import-type-source] For example, an error page saved from a `.png` URL has the type `text/html` and no extension.
- **The app,** once it imports anything, takes the type from the item's `UTType` (`preferredMIMEType`) and the extension from the file name. The app and `ge` share no table of aliases for types. The app imports nothing yet, so this has no effect until it does. The owner must be asked before the app can import. [AGENT CHOICE: type-detection-on-two-platforms]
- **An import that reuses a node** writes a type only if the node has none, and an extension only if it has none. [OPEN: import-types] Otherwise, importing again would undo a type or extension that the user corrected by hand, and would raise the file's modification time. With the rule for reuse above, a reused node always has a type. [OPEN: reuse-by-hash]

Text of labels and names is never given a type, and readers never inspect it to find one.

**Extensions of a type.** Each program has a table of the extensions of each type that it knows, with the usual one first:

| Type | Extensions |
|---|---|
| `image/jpeg` | `jpg`, `jpeg`, `jpe`, `jfif` |
| `image/png` | `png` |
| `image/webp` | `webp` |
| `image/gif` | `gif` |
| `image/tiff` | `tiff`, `tif` |
| `image/avif` | `avif` |
| `video/mp4` | `mp4`, `m4v` |
| `text/plain` | `txt` |
| `text/html` | `html`, `htm` |
| `text/csv` | `csv` |
| `text/xml`, `application/xml` | `xml` |
| `application/json` | `json` |

An extension agrees with a type if the table has it under that type. If the table doesn't have the extension at all, it agrees with the generic types and with any type that isn't in the table. Everything else disagrees, such as `png` for a JPEG, and `php` for a PNG. [OPEN: import-type-source] A program uses the first extension of a type when it needs one and the node has none. Types that are not in the table have no usual extension. The table can change at any time.

#### Reading types

- A node's types are the type nodes that it is a member of, united over twins. Its extensions are found the same way.
- A program that needs one type uses the first that it can show, in its own order of preference, and then the first in code point order. No preferred type is stored. For the extension, it uses one that fits the type, otherwise the first in code point order, otherwise the usual one. [AGENT CHOICE: choosing-among-types]
- If no type is stated and the content is on the device, the program inspects the content. If not, it shows the data as of unknown kind, and downloads it only when asked. Inline content is always on the device.
- If the stated type contradicts the content, and the content is on the device, the program shows what the content is. The stated type is used for what the content can't tell yet, such as data that has not been downloaded. Nothing is corrected automatically, so lists by type show the stored types until the user corrects them.

Types may be wrong after the data changes (see Commands that rearrange facts: `sd` and `swd`). In a data conflict, the node has the types it had. `split` copies them to every new node.

#### What uses types

- `si` refuses data whose chosen type is not an image, with a readable error that names the type. If no type is stated, it inspects the content.
- `vi` names its temporary copy of the data `<nid>.<ext>`, so that the editor knows the kind of file. If it has no extension to use, it names it `<nid>.data`.
- `ls` doesn't show types by default.
- The app reads the types of a set of nodes in one indexed query. It uses them to choose a viewer, thumbnails, and placeholders for data that is not on the device. Sharing and "open in" give out a copy named with the extension, or an item provider with the `UTType`, but not the blob's path.

### Importing node files

`ge --import-node-files <src.g> <dir>` makes a new SQLite graph at `<dir>` from the node-file graph at `<src.g>`. This is also how the owner's graph is migrated. It has one writer. The source graph is not changed. No SQLite graph is migrated: there are only development graphs, which are discarded together with their buckets, or imported again.

**Before it writes:** `<dir>` must not exist, or must be empty (`target-exists`). Its parent must exist (`no-parent-directory`), and so must the source (`no-graph-directory`). A damaged source is refused (`damaged-graph`), with a message that names `fsck` and `fix`. The import does not go with `--dry-run`. The graph is built beside `<dir>`, where no other process opens it, and is moved there when it is complete. A failed import leaves nothing behind. Blobs are stored before the transaction. Afterwards, `ge` says how many nodes, edges and data values it imported, and goes on as `ge <dir>` does.

**The import is one change,** the first in the new graph's log. It is written as a group if it needs several operations, and every operation has the import flag (see Changes and groups). It is the only writer of that flag. No other write adds a whole graph's facts again.

| In the node files | In the SQLite graph |
|---|---|
| nodes | the same ids, each with an add-node |
| data | set-data, with inline content up to 1 KiB, and otherwise blobs. Its time is unknown |
| each distinct label text, after NFC | one plain label, with its membership edge and text. Labels may be of any length. Labels that are the same after NFC become one |
| a text of the hierarchy | the hierarchy's plain label [OPEN: hierarchy-label-edits] |
| `favorites`, `worse` and `description` edges | the same edges with the system labels |
| `""` edges out of tag nodes and out of favorites and worse list nodes | the same edges with the member label |
| other `""` edges | edges with the plain label of the empty text |
| edges under `import-urls` | the new shape (see Where imported URLs are stored). http and https URLs go under `https` |
| `file-hashes` and its edges | not imported |
| the date tree and `import-dates` | times (below), and not imported |
| other edges | the same edges, with plain labels and no times |

It also writes the system nodes, the hierarchy, and the index entries of the system labels. Data that the import creates for labels never gets a type. More `""` edges may be migrated later, as more places get a meaning.

**Times.** In node files, a time of a node `n` is a chain of edges `import-dates -YYYY-> y -MM-> m -DD-> d -HH:MM:SS.ffffffffffff-> n`, in UTC. `import-dates` is `S00KkOYoVpFu`, and the hash index, `file-hashes`, is `AhQufiPzgyRf`. The labels have 4, 2 and 2 digits, then a time of day with 12 digits after the point. A chain counts only if its four labels have these shapes and give a valid date and time. A node's creation time is its earliest time in the date tree. It is carried by the time field of the add-node (see Operations). It is not specified whether the import also writes the other times that the tree has for a node, or what that would do to the node's modification time. It is also not specified how the tree's times, which are finer than a millisecond, are converted. [OPEN: import-creation-times] A node that has no time in the tree gets no time. Its add-node has no time field, and the import flag keeps the operation's clock out of its times. Edges have no times, and imported data has an unknown one. A time that is later than its operation is handled as in Merge semantics.

The import converts the date tree before it creates plain labels, so its time texts become neither labels nor nodes. It is not specified what happens to a year, month or day node that also has other edges or data, or to anything else under `import-dates` or `file-hashes` that these programs did not write. `import-dates` is removed completely, so nothing can stay under it. [OPEN: converted-tree-remnants]

**Types.** The import gives each data node a type, by the rules in What an import writes. It needs `file(1)` and every data file on the device. [OPEN: migration-typing] Text gets a type like any other data, including `text/plain`. [OPEN: import-text-data] Its sources for extensions are the URLs that lead to the node, and labels of its other incoming edges that look like file names. It writes each distinct extension that agrees with the type. [OPEN: import-types] [OPEN: migration-typing] These writes are in the import's own change, so they raise no modification time. Typing the data in a later command would raise all of them. [OPEN: migration-typing] A node whose type is already stated in the shape above keeps it, and gets no other. [OPEN: migration-typing] Its member edges count only if they use the member label, and the import does not convert `""` member edges of types. [OPEN: type-tree-shape]

### Node-file graphs until the migration

Node-file graphs become a source for imports only, once the owner has migrated `~/iCloud Drive/pictures`. That happens after the format is frozen and the owner is comfortable with it. Until then, the CLI goes on editing node-file graphs. They go on writing the date tree and keep `import-dates`. A feature without an answer for node files is refused there, with a readable error and its code.

Labels are text in node files, and all of them read as plain labels, except as below. Above the storage, `ge` gives each text a virtual label id, which is never stored and names no node.

| Label | Written as | Read as |
|---|---|---|
| `favorites`, `worse`, `description` | the same text | the system label |
| member | `""` | the plain label `""` |
| `merged-into` | `"merged-into"` | a plain label, so a stub there is inert |
| `name` | refused | |
| any other label that is not plain | refused (`no-semantic-labels-in-node-files`) | |

Node-file graphs have no edges under `labels` or `plain-labels`, and writes there are refused. A virtual label id used as a node (`cd`, `rmnf`, `mg`, or a search for the edges it labels) is refused, with a note that the graph stores labels as text. Readers of node-file graphs count `""` as membership. In the app, a node whose file can't be read counts as unavailable. A screen that can do without it is shown, and a missing child has no time rather than one that never loads.

## Commands and configuration

### Opening and creating graphs

- A directory that contains `graph.sqlite3` is a SQLite graph. Any other directory is a node-file graph. `ge <dir>` opens either.
- `ge --new --sqlite <dir>` creates an empty local graph, with its graph id and device id, in a missing or empty directory. It writes operations from its first command. `--sqlite` without `--new` is refused.
- `ge --import-node-files <src.g> <dir>` imports a node-file graph (see Imports, types and migration).
- `fsck` and `fix` look for damage between node files. That cannot happen in a SQLite graph, and on one they say so.

### How `ge` behaves

**Changes.** Each command is one transaction and one change, in local and synced graphs alike. Each command in a `;` sequence is a change of its own. `at p cmd` makes one change for each target (see Changes and groups). Making sure that the system nodes exist is a change of its own. A command that changes nothing writes no operation.

**Transactions.** No transaction waits for the user, the network, a blob, an editor or a slow reader of the output (see Local database). `ge` prints a command's output after its transaction ends. It fetches URLs, asks questions, and reads, hashes and stores files before the transaction. `vi` reads and writes in separate transactions. If a command is run again because a blob was missing, only the output of the last run is printed.

**Writing.** Before any work, and at the start of its transaction, a command that may write checks that it may write. This includes dry runs and commands that turn out to change nothing. `ge` checks before it reads files, asks a question, fetches a URL or starts an editor. Writes are refused during maintenance (`graph-in-maintenance`), and when the schema is newer than `ge` knows (`newer-database`). In the second case, opening the graph is refused too, even for reading. For writers that wait for a large change, see Writing and applying changes. A command that only reads never waits for a writer. `ls` and `cd` with a URL in their path may import it, so they count as commands that write.

**Reading during maintenance** goes on. `ge` warns once that what it reads may be incomplete, and adds no missing system nodes.

**`--dry-run`** runs each command in a transaction that is rolled back, and prints what it would have changed. It takes no new identity, and `vi` writes nothing.

**`vi`** gives the editor a temporary copy of the data. It stores what the editor saved, even if the editor fails or is interrupted. Removing the file removes the data. If the data can't be stored, for example because maintenance started meanwhile, `ge` keeps the saved file in `unsaved/` in its data directory (`$XDG_DATA_HOME/ge`, by default `~/.local/share/ge`). The error says where it is (`vi-edit-kept`).

**Missing data** is fetched through the sync engine (see Processes on one device). The error codes are `sync-service-not-running`, `sync-service-stopped`, `blob-download-failed` and `blob-download-timeout`. The message also has the blob's hash.

**Warnings when `ge` opens a synced graph:**

- No engine runs, so changes aren't uploaded. The warning says how many are waiting, and names `ge sync status` (`sync-service-not-running`). If the device is retired, it says so instead, and names `ge sync rejoin <dir>`.
- This device's clock differs from the object storage's by more than half of `maxDrift`. The warning says that other devices will apply this device's changes later by about that much (`clock-offset`).
- The engine recorded an error (`sync-error`).
- There are notices, each with `ge sync dismiss <dir>` as the way to dismiss them (`sync-notice`). A notice of an invalid operation also says how many were skipped (`invalid-operations`).

### What `ge` and the app show

- **Times.** Lists show a node's modification time, with a dot if it differs from the creation time: `2025-03-14•`. They don't show both times by default. A node without a known time shows none. How times come about is in Merge semantics. The app can sort by creation time or by modification time, and reads both with the node. Nodes made in the app have times too.
- **Finding nodes by date** with `%created(…)` and `%modified(…)`, with ranges, in local time and with `Z` for UTC, comes later, as does date parsing. So does the path language in the app, which has no date search.
- **Node-file graphs** go on reading and writing the date tree while they can be edited.
- **Labels, stubs, conflicts and types** are shown as the earlier chapters say. The app shows plain labels with the same text as one group.
- **Data that is not on the device** is shown in the app as available remotely until it arrives.

### `ge sync`

Everything that sets up syncing on a Mac is `ge sync <command>`, or the same action in the app. `ge` runs the `graph-syncd` executable for each command. Its parser defines the commands, and it shares the code that carries them out with the app. Only engines read credentials. The CLI never runs an engine, and never reads a credential or a key.

**Running it.** Before anything else, `ge` replaces itself with the executable, with `ge sync` as `argv[0]`. The working directory, environment, standard streams and exit status are unchanged. The program uses `argv[0]` in its usage and errors, so they say `ge sync`.

`ge` finds the executable in this order:

1. `$GRAPH_SYNCD`, if it is set, for tests and for running a build directly.
2. The target of the symbolic link `~/Library/Application Support/graph-syncd/program`, which the app maintains (see Processes on one device). `ge` resolves the link first, so that the program runs from inside its bundle.

If it finds none, it fails with one of these errors:

```
ge sync: the sync service, graph-syncd, isn't installed on this Mac (sync-service-not-found): open the Nodal app and turn the sync service on in a graph's sync settings
ge sync: the sync service, graph-syncd, isn't at <target>, where <link> leads (sync-service-not-found): open the Nodal app and turn the sync service on in a graph's sync settings
ge sync: there is no graph-syncd at <path>, which GRAPH_SYNCD names (sync-service-not-found)
```

A graph directory named `sync` is written `./sync`. Elsewhere on the command line, a bare `sync` is refused (`graph-named-sync`). `ge --help` has the line `ge sync <command> sets up syncing on this Mac; ge sync help lists the commands.`

The service ships only with the app, so `ge` can sync only while the app's service is installed. A single sync from the CLI without the service may come later.

**Commands.** `--endpoint`, `--bucket`, `--prefix` and optionally `--region` together are the **remote options**.

| Command | What it does |
|---|---|
| `set-credentials [--access-key-id <id>]` | stores the credentials (below) |
| `add <dir> [remote options]` | syncs a SQLite graph, switching a local graph to synced |
| `join <dir> <graph id> [remote options]` | makes a missing or empty directory a new device of that graph (see Rebuilding and recovery) |
| `join --merge <dir> <graph id> [remote options] [--yes]` | merges the graph at `<dir>`, local or synced, into that graph (see Rebuilding and recovery) |
| `status [<dir>]` | shows the state of all graphs, or of one (below) |
| `dismiss <dir>` | dismisses the notices of a graph |
| `rebuild <dir> [--from-remote]` | rebuilds the tables (see Rebuilding and recovery) |
| `restore <dir> [--from <export directory>]` | restores the remote (see Rebuilding and recovery) |
| `retire <dir> [<device>] [--force]` | retires another device, or this one (see Retiring, pausing and rejoining) |
| `rejoin <dir>` | lets this retired device take a new identity, only on request (see Retiring, pausing and rejoining) |
| `pause <dir>`, `resume <dir>` | stop and resume syncing, keeping the device's id and membership (see Retiring, pausing and rejoining) |
| `snapshot <dir>` | builds a snapshot (see Compaction and snapshots) |
| `rotate-key <dir>` | replaces the graph's key (see Encryption) [OPEN: rotation-confirmation] |
| `help` | lists the commands |

Local database and Rebuilding and recovery give the commands for the full-log setting and for checking a backup. Blobs gives `ge sync repair-blobs`. [OPEN: missing-blob-uploads] `run` and `print-plist` are for launchd and tests, and are not in the help. So are the options `--config <file>`, `--credentials-file <file>` (credentials from a file instead of the Keychain) and `--no-launchctl`.

Two commands are `ge` commands, not `ge sync` commands. `ge log export <dir> <export directory>` needs no engine (see Rebuilding and recovery). `ge blob gc` deletes unused blobs (see Blobs). Version-1 writers already follow the rule that it needs.

Errors are readable sentences with their code in parentheses, and Keychain errors also have the raw `OSStatus`. Recovery commands wait for the outcome and show progress. Interrupting one stops only the waiting. If no engine runs, the command says that the work finishes when the sync service runs (`sync-service-not-running`).

**`add`** makes the graph synced (see Local database and Encryption), writes its configuration entry, and posts the configuration notification. It prints the graph id, and how another device joins it. The remote options are required unless the graph is configured already. If the endpoint needs credentials and none are stored, `add` asks for them on a terminal, as `set-credentials` does. Otherwise it warns with `no-credentials`. What it does when the remote already holds a graph of this id is in Rebuilding and recovery. [OPEN: add-existing-graph] It refuses these:

- a node-file graph (`not-a-sqlite-graph`). The error names `ge --import-node-files`.
- a directory that doesn't exist (`no-graph-directory`). The error names `ge --new --sqlite` and `ge sync join`.

It warns about a folder that macOS protects from background programs. On a Mac, graphs belong outside such folders, for example in `~/Graphs` (see Processes on one device).

```
$ ge sync add ~/Graphs/main --endpoint https://0123abcd.r2.cloudflarestorage.com --bucket graphs --prefix main
Switched /Users/devin/Graphs/main from local to synced
No object storage credentials are stored on this Mac yet.
Access key id: 3c1f…
Secret access key:
Stored the credentials for 3c1f… in the Keychain
Syncing /Users/devin/Graphs/main (graph 5e0c1f2a9b3d4c6e8f7a1b2c3d4e5f60) with https://0123abcd.r2.cloudflarestorage.com bucket graphs prefix main
On another device: ge sync join <dir> 5e0c1f2a9b3d4c6e8f7a1b2c3d4e5f60 --endpoint … --bucket graphs --prefix main
```

**`join`** checks the graph's key records before it changes anything, so a mistyped id doesn't create an empty graph. If there are none, it refuses:

```
ge sync: graph 5e0c… has nothing at https://… bucket graphs prefix main (graph-not-found): check the id (ge sync status on a device that syncs it shows it)
```

It refuses a missing key as Encryption says. Remote options are required for a new directory. `--merge` is required if `<dir>` already holds a graph (`merge-needed`), since a merge can't be undone.

**`status`** shows, at the top:

- whether the app's service is installed, and whether launchd has it loaded;
- `stored for <access key id>`, read from the item's attributes only, or `none (ge sync set-credentials stores them)`, and never the secret;
- the configuration file.

For each graph, it shows:

- its graph id, whether its engine runs, and its last error;
- `paused since <date>` for a paused graph, and the retirement and `ge sync rejoin` for a retired one;
- own operations not yet uploaded, deferred operations by reason, invalid operations, and whether a long write is running;
- the number of changes of each device that wait for an update, and once after the upgrade, which devices' changes have then been applied;
- missing operations at a gap (see Discovery and upload);
- the clock offset;
- its notices;
- this device's log, such as `log: full, complete (412,118 changes, 27 MB)`, `log: full, backfilling (31% of 412,118)` or `log: changes in transit only`, and the warning if no device keeps the full history (see Local database);
- its current key id, how many keys the engine can read with, whether a key is needed, and whether this device has been rotated out (see Encryption);
- its devices, and how far behind each is (below).

With a `<dir>`, it shows only that graph, even if it isn't configured.

**The device list,** here and on the sync page, has a row for every device in the `device` table, with its label (see Devices and the directory) and "synced" with how long ago. A row says "<n> changes behind", the sum over the local version vector of what the device's vector lacks, or otherwise "up to date". If the device's own entry is above its head, it also says "<n> not yet uploaded". This device comes first. Devices that have long been silent are shown as inactive. Retired devices come last, as "retired <date> from <label>", and the app's page collapses them.

**`retire` and `rejoin`.** `retire` takes another device as a short id, a longer prefix of its hex id, or a name. If several devices match, it refuses and lists them. It refuses this device's own id, and names the form without a device. Retiring another device asks for confirmation on a terminal: the device stops syncing when it next connects, can rejoin as a new device, and keeps its changes made since. Both commands wait for the engine's outcome, and fail with `sync-service-not-running` if no engine runs. The app's sync page has the same actions and confirmations.

### Credentials

The credentials are an access key id and a secret. Each device has its own bucket token, so each can be revoked on its own. The token gives access only. It isn't an encryption key, and nothing is encrypted more than once for it (see Encryption). It must allow deleting objects. All the graphs of a device whose endpoint needs credentials use the same credentials.

They are stored as one generic password item in the data protection keychain:

| Field | Value |
|---|---|
| `kSecUseDataProtectionKeychain` | `true` |
| `kSecAttrAccessGroup` | `YJTZ9H869C.io.github.lehmacdj.graph` |
| `kSecAttrService` | `io.github.lehmacdj.graph-syncd` |
| `kSecAttrAccount` | the access key id |
| `kSecValueData` | the secret, in UTF-8 |
| `kSecAttrAccessible` | `kSecAttrAccessibleAfterFirstUnlockThisDeviceOnly` |

Nodal, on iOS and as a Mac Catalyst app, and `graph-syncd.app` list the group in `keychain-access-groups`, and their provisioning profiles authorize it. A Mac Catalyst app can use no other keychain, so this group is the only way for them to share the item.

Only engines read the secret: the app's engine on iOS, and `graph-syncd` on a Mac. The Mac app writes the item, but reads only its account, to show it. `ge` is not signed, so it can't use this keychain. It runs `graph-syncd set-credentials` instead.

**`set-credentials`,** on a terminal, asks for the access key id, unless it is given, and then for the secret, without showing it. Otherwise `--access-key-id` is required, and the secret is read from standard input. It stores the item, posts the configuration notification, and prints `Stored the credentials for <id> in the Keychain`. Its errors use the `SecBase.h` constants:

- `errSecMissingEntitlement` (-34018): `this graph-syncd isn't signed with the Keychain group that the sync service uses (keychain-group-missing, OSStatus -34018): use the graph-syncd.app that Xcode builds, with its provisioning profile`
- `errSecInteractionNotAllowed` (-25308) and `errSecNotAvailable` (-25291): `the Keychain of this Mac isn't available (keychain-not-available, OSStatus …): log in at the Mac's screen first`
- any other status: `can't store the credentials in the Keychain: <SecCopyErrorMessageString> (keychain-error, OSStatus <n>)`

### Sync configuration

`graph-syncd` keeps its configuration in `~/Library/Application Support/graph-syncd/config.json`, outside the graphs. It is a list of graph directories, each with:

- an endpoint URL, a bucket, a region (`auto` for R2), and a prefix (see Object storage);
- one `paused` flag, with the date since which the graph is paused. `ge sync pause` sets it.

An endpoint may also be a `file:` URL of a local directory that holds buckets. It behaves like object storage, conditional writes included. Tests use it to sync processes on one machine without a network. On iOS, the app keeps its object storage settings in its user defaults.

A recovery's local step sets the same `paused` flag, and clears it afterwards. [OPEN: restore-requirements] A recovery refuses on a paused graph. `ge sync resume` resumes a graph that an unfinished recovery left paused (see Rebuilding and recovery: Running a recovery). [OPEN: restore-requirements]

**Reloading.** Whoever changes the configuration or the credentials then posts the Darwin notification `io.github.lehmacdj.graph-syncd.configuration-changed`. The service registers for it before it first reads either, then reads both when it starts and after each notification. It handles a burst of notifications together. It loses nothing if it misses one, because it reads both when it starts. Then it makes its engines match:

- If an entry is gone, paused or changed, it stops its engine, after flushing it.
- If an entry is new, changed or no longer paused, it starts an engine, which waits for the graph's lock.
- If the credentials changed, it restarts each engine whose endpoint needs them.

The service keeps running when nothing is configured. No command restarts it through launchd. A program that runs a recovery pauses only that graph, while the others go on syncing.

### Settings in the app

The app has one screen with the sync settings of a graph, on iOS and on the Mac. On the Mac, it carries out its actions with the same code as `ge sync`, through the service's configuration. On iOS, it uses the embedded engine. Its sections are:

- **Graph:** its id and mode, and "Enable sync".
- **Object storage:** the endpoint, bucket, region and prefix. On a Mac, these are the graph's entry in the service's configuration.
- **Credentials:** the access key id and the secret. The screen says "Not set: enter the access key id and secret of your bucket", or "Saved on this device for <id>; leave empty to keep them". After they change, iOS restarts its engine, and the Mac posts the configuration notification.
- **Sync service** (Mac only): whether it is installed and running, with "Turn on" and "Turn off" (see Processes on one device).
- **Status and notices:** what `ge sync status` shows for the graph. Notices can be dismissed, and a `deleted node kept` notice links to its node.
- **Devices:** the devices, with their actions to retire, rejoin, pause and resume. On iOS there is also a field for this device's name (see Devices and the directory, and Retiring, pausing and rejoining).
- **The full-log setting** (see Local database).
- **Keys:** replacing the graph's key, and showing it after device authentication (see Encryption). [OPEN: rotation-confirmation]
- **Recovery** (synced graphs): rebuilding, restoring and merging. Each asks for confirmation and says what it does (see Rebuilding and recovery).

The app's large-merge question and the question before a merge switches a device to the full log have the same text as in `ge`.

**Pinning.** The engine's pins can be set only through calls in GraphKit (`pin`, `unpin` and `setPinAll`). Commands for pinning in `ge` and controls for it in the app have not been designed. [OPEN: pinning-commands]

## Implementation plan

### What is built, and in what order

The order of all the work is not decided. These constraints are known. [OPEN: build-order]

- **Format changes are built together:** NFC labels, multi-value data, labels as nodes, inline data, times on add-node, the operation flag, and the open format decisions. Each one changes the bytes of the shared vectors and fixtures, so doing them together means changing them once. Until the freeze, every operation is test data, and development buckets are discarded.
- **The CLI** needs the SQLite store in local mode, with operations written from the start, and the import. Its synced mode adds the notification, blob wants, reading the `device` table, and the warning on a retired device. It also needs the label index, the conflict commands and `ge log export`. It has no object storage code and no encryption code, except for the shared vectors, where it uses `crypton`.
- **GraphKit** needs the same store, the object storage client with its in-memory fake, the encryption layer, and the sync engine. The engine's work includes statuses and the directory, repairing its own operations, restores, unions, backfill, the full-log setting, and compaction.
- **`graph-syncd`** is a small app bundle with its own provisioning profile in the shared keychain access group. The Mac Catalyst build of Nodal embeds it and registers it. Nodal uses a repository on the SQLite store, with the embedded engine on iOS.
- **How to name system nodes** in `ge` comes before the label index, because entries are typed by that name.
- **Compaction and snapshots:** the first version that syncs real data can read a compacted remote. That covers 404s with a limited time for listing again, overlapping segments, merged segments that start below the version vector, loading snapshots, and joining as a rebuild. Building snapshots comes next, and then merging and deleting segments. [OPEN: rollout]
- **Both implementations share one list** of the system nodes, their ids and texts, the hierarchy, and the index entries of the system labels.

Choices that concern only the code are not in this document. The decided ones are in the decision log, under Label types in the code and, for node times as an effect, under Clocks and times. The rest of the label types design is in its draft.

### Left for later

- Signing operations for each device. A signature can come with a new object version.
- Purging history. Version 1 freezes nothing about it. Any design for it must leave every device with the same state and node times.
- Parity data, with which a damaged file could be repaired. It can be a separate node, marked as parity data by a system node, and needs no format change. Format and upgrade decisions should leave room for it.
- Deduplicating twins during a merge of two graphs, and a smarter merge of copies that diverged long ago. These are built only if they are wanted in practice.
- Other ways to give a device the key, such as entering a key code. The protocol must keep this possible.
- Native support for Azure Blob Storage, if it is used.
- Finding nodes by date. Dates are ideally parsed from natural language as in the owner's `wiki-lsp` (with Duckling), sharing its code. A copy with a note is fine until the two projects converge. If the app later uses the Haskell path language, it links the CLI's single library, and there is no separate library for the app.
- Naming recent segments in a device's status, as an element added at the end.

### Test vectors and tests

The shared vectors in `docs/storage-sync-vectors/` are generated by code that is independent of both implementations. Each implementation must match them byte for byte. A change to a vector means that the format changed, which must not happen for a released format version. The databases that each implementation writes for the other's tests are regenerated when its format or its writer changes. The vectors and fixtures cover at least the following.

**Operations and labels:**

- operations, well-formed and malformed CBOR, invalid operations, unknown versions, unknown kinds and keys, segments and their names, blobs, and clock steps;
- an edge whose label is a node id, and one whose label isn't, which is invalid;
- a set-data whose key 4 agrees with its hash and size, one whose key 4 doesn't and which is invalid, one whose key 4 is longer than 1 KiB and which is valid, and a trimmed one;
- two label texts that are canonically equivalent but differ in their bytes;
- fixtures with twins, a plain label with a long text whose blob is missing, a semantic label with several names and one with none, an edge whose label's creation hasn't arrived, a system label on an edge, and a stub.

**Groups:**

- a valid group of three parts with one timestamp and the same marker, and the same change cut in two other ways; [OPEN: group-marker] [OPEN: change-timestamps]
- a marker whose first seq is not below its last, whose range doesn't contain the operation's seq, or that isn't two unsigned integers, each of which is invalid; [OPEN: group-marker]
- parts that disagree in their marker or timestamp, which apply as nothing; [OPEN: group-marker] [OPEN: change-timestamps]
- a stray part, which applies as nothing; [OPEN: group-marker]
- a part at the operation limit, and one that is a byte longer; [OPEN: operation-limit]
- a group in two segments, with the state after each: nothing, and then everything;
- the import as a group with the import flag on every part; [OPEN: import-flag-key]
- a group with one trimmed part, which applies as if it weren't trimmed;
- a group with a part of an unknown action kind, where the change and every later operation of the device wait;
- two histories of one device id in a union, which refuses;
- a group whose stated last seq is beyond its parts. [OPEN: group-wrong-last]

**Encryption.** Its vectors are generated with the Python `cryptography` package. Swift checks them with CryptoKit, and Haskell with `crypton`.

- Derivations, for a fixed graph id and three fixed keys: `K1`, `K2` from a rotation of `K1`, and `K3` from a restore under a new key. They cover each key's id and encryption key, the name key of `K1`, which `K2` also has, and the name key of `K3`, which is derived from it. [OPEN: blob-names]
- Padmé for 8, 9, 15, 16, 17, 255, 256, 257, 511, 512, 4,096, 65,535, 65,536, 65,537, 4 MiB, 4 MiB + 1 and 2^31 + 1.
- Names, for every blob and segment vector, a status, a directory, a snapshot manifest and part, and a version vector. With random salts, each envelope has a fixed salt that is given in the vector. [OPEN: random-or-deterministic-sealing]
- Whole envelopes: every segment vector sealed with `K1`, and one sealed with `K2` too, with the same name and different bytes; blobs of 0 and 1 byte; blobs whose padded framed plaintext is exactly one chunk, and one byte more; [OPEN: chunk-size] and a blob of several chunks, about 300 KiB, whose byte `i` is `i mod 251`, given by its length and SHA-256.
- Records: the key record of `K1`, the one of `K2` that lists `K1`, the supersession record from `K1` to `K2`, and the key record of `K3` that lists `K1` and `K2` as lost. Each has a fixed salt that is given in the vector.
- Junk, each with its expected outcome: a flipped authentication tag; a dropped, repeated or swapped chunk; a cut at a chunk boundary; an extra chunk after the last; a last-chunk flag on an earlier chunk; padding that is not zero; a padded length that isn't `padmé(L + 8)`; an `L` that is larger than the body; the wrong kind for a name; envelope version 2; an unknown key id, with and without a listed record; a content salt that doesn't match the content, if salts come from the content; [OPEN: random-or-deterministic-sealing] a segment under the name of another device or range; a blob under another blob's name; an envelope for another graph id; and a key record whose key id or name key disagrees.
- Key codes: that of `K1`; the same in upper case, with spaces, without hyphens, and with `o`, `i` and `l`; a wrong check character; and a last character whose spare bits are not zero.

**Tests of groups** cover:

- a group in several segments and discoveries;
- a crash after part of a cut is uploaded, followed by a restart, where the head is rounded down to the end of a change and the upload resumes, and by a new identity;
- a reader that is killed while it applies a group;
- an upgrade that applies a change that had waited, and then the device's later changes;
- a full-log rebuild that replays a group, and a backfill that stores one in several batches, followed by a replay;
- the heads that a restore and a union write;
- a writer that waits for a long change, and one that fails because no long change is running;
- reads from a second connection during a large change, and the WAL limit after it;
- the `deleted node kept` check across two parts of a change.

**Tests of devices** cover:

- the race between retiring and announcing, with every interleaving on the in-memory store;
- a copy that is found at its status write;
- a retirement that three engines see;
- a rejoin that issues again exactly the operations that weren't announced;
- a crash between uploading a segment and announcing it;
- the conditional writes of the `file:` store.

Which key is current is engine behavior, so GraphKit tests it with an in-memory object store and key store. `scripts/sync-e2e.sh` runs `ge` and `graph-syncd` together as several devices. It uses `file:` endpoints, a key store in a file, never the real Keychain, and a scratch `XDG_DATA_HOME`. With encryption, it covers the following:

- a rotation where the second device gets the key late, and one where a device never gets it and keeps its edits;
- two rotations at once, which converge; [OPEN: rotation-confirmation]
- a rotation whose supersession record is then deleted, where every device keeps the new key;
- a rotation that is interrupted between its key record and its supersession records;
- a restore into an emptied remote by a device that holds the keys, which starts a new key that the others follow;
- a restore under a new key by a device with the full log and an empty key store; [OPEN: restore-under-new-key]
- a check that no object in the bucket contains a known label, node id, device name or blob hash in the clear.

### Gates

The questions that must be answered before the format is frozen, before real data syncs, and before the owner's graph is migrated are listed under Open questions, sorted by those three points. Each point also needs the following.

- **Before the format is frozen:** both implementations pass the regenerated vectors and fixtures.
- **Before real data syncs:** version-1 writers follow the rule that `ge blob gc` needs: a writer refers to a hash only when it holds the blob, or when the hash is current. The first version that syncs real data can read a compacted remote. [OPEN: rollout]
- **Before real data syncs, checked by the owner by hand** with real profiles and the real Keychain:
  - Add an Apple ID in Xcode, and build once with automatic signing. This makes the profile for `io.github.lehmacdj.graph-syncd` and the Keychain Sharing group in Nodal's.
  - No Keychain prompt appears between the app and `graph-syncd`.
  - `SMAppService` runs the service from `Contents/Helpers`.
  - `ge sync set-credentials` works over SSH, or fails readably.
  - On a provisioned build, `graph-syncd.app` can read synchronizable items in the shared group without a prompt, and in the background after the first unlock.
  - A device that was removed from the Apple account no longer receives synchronizable items.
- **Before the owner's graph is migrated:** the format is frozen and the owner is comfortable with it. The graph's data files must be on the device, because every blob is stored. [OPEN: migration-typing]

## Open questions

Sorted by when each must be answered, which follows what a wrong answer would cost later. Each group's heading says what that cost is. The independent check of this order is recorded in the [decision log](storage-sync-decisions.md#how-open-questions-are-sorted). Entries marked "New" either came up while this document was written, or are known items that were narrowed, moved or given a place here. Their place is only a suggestion.

### Before the format is frozen

A wrong answer here needs a new format version. Some of these need only a yes, and some are sync rules that go with a format question, such as what a rotated-out device does, which goes with rotation.

#### operation-limit

- **Question:** How large may one operation be: 4 MiB, the size at which writers cut a change, or 64 MiB? The answer also sets the largest segment a reader must accept.
- **The text assumes:** 4 MiB (4,194,304 bytes), and the cut at the same size. A set-data whose replaces list can't fit is refused.
- **Details:** [groups question 1](storage-sync-drafts/groups-v2.md)

#### change-timestamps

- **Question:** When a change is written as several operations, do they all carry one clock timestamp, or does each have its own?
- **The text assumes:** one timestamp for each change, the same in every part. The clock advances once, and drift, cuts of the history and clamping all go by the change.
- **Details:** [groups question 2](storage-sync-drafts/groups-v2.md)

#### group-marker

- **Question:** How does an operation say that it is part of a larger change? Either every part carries `[first seq, last seq]`, or every part but the last carries a "continues" mark.
- **The text assumes:** `[first, last]` in key 6 of every part.
- **Details:** [groups question 3](storage-sync-drafts/groups-v2.md)

#### group-wrong-last

- **Question:** If a group's stated last seq is wrong, does the first part still decide where the change ends (perhaps with a limit on the span), or does the group end where its matching parts end?
- **The text assumes:** the group ends where its parts end. If it stops early, only the parts up to there apply as nothing, and the next change starts after them.
- **Details:** [groups question 9](storage-sync-drafts/groups-v2.md)

#### groups-design-base

- **Question:** Is a change that is too large for one operation written as consecutive operations of one device, marked in key 6, held until all of them have arrived and applied in one transaction? This needs only a yes. One transaction for each group and heads at the ends of changes are already decided.
- **The text assumes:** yes.
- **Details:** [decision log, Atomic groups](storage-sync-decisions.md), [groups Part 1](storage-sync-drafts/groups-v2.md)

#### trimmed-is-more-reduced

- **Question:** When a device holds both the original and the trimmed form of an operation (one without its inline content), must it keep the trimmed form and pass it on? Version 1 never trims, but its compactors must follow the rule if trimming is to last once a later program does it.
- **The text assumes:** yes. The original comes before the trimmed form, and devices keep, upload and merge the most reduced form. Recognizing the two as the same operation is decided, and doesn't depend on this.
- **Details:** [compaction question 9](storage-sync-drafts/compaction-v2.md)

#### import-flag-key

- **Question:** Which key of the operation map holds the import flag, which says that the operation's clock counts for no node's times? `import-flag-value` asks about its value.
- **The text assumes:** key 7.
- **Details:** [operation log question 11](storage-sync-drafts/oplog-v2.md)

#### set-data-keys

- **Question:** Which keys do a set-data's inline content and replaces list use: content 4 and replaces 5, or the other way around? Origin would be key 6 either way.
- **The text assumes:** inline content is key 4, replaces key 5 and origin key 6. The decided rules on trimming and inline content already call inline content key 4.
- **Details:** [conflicts (opus), section 10, question 9](storage-sync-drafts/conflicts-opus.md), [conflicts (fable), section 1.1](storage-sync-drafts/conflicts-fable.md), [decision log, Label text: inline data and blobs](storage-sync-decisions.md#label-text-inline-data-and-blobs)

#### origin-field

- **Question:** Should a set-data that restates an existing version (when a conflict is resolved by choosing a version, or in `split`) carry that version's device and time, so that its label doesn't change? Older readers would defer operations that use the field if it were added later.
- **The text assumes:** yes, as an optional `[device, wall, counter]` in key 6 that only labels the version. This is the draft's recommendation, made when seeding and joining would also have written the field. They are gone, and the decision log gives no recommendation of its own. The field has no rule for a time later than its operation's, such as clamping, and the draft has none either. Nor does anything say whether `mg`, `sd p` and `swd`, which copy another node's data, count as restating a version. The text leaves them out.
- **Details:** [conflicts (opus), sections 1.1 and 1.7, and section 10, question 7](storage-sync-drafts/conflicts-opus.md)

#### add-node-time-shape

- **Question:** What is the shape of the optional creation time on an add-node, `[wall, counter]` or `[wall, counter, device]`, and which key holds it?
- **The text assumes:** nothing about the key, the shape or what makes a value malformed. The decided rules are stated: the field is optional, only add-node has it, and a time later than its operation's is clamped. There is no recommendation. One draft suggests key 5 for `[wall, counter]`, since the removal actions use key 4. The other gives no key. The `null` "unknown" value of the second draft is not needed for imports now that the import flag exists, but no source drops it.
- **Details:** [decision log, Clocks and times](storage-sync-decisions.md#clocks-and-times-batch-4-and-the-date-tree-redesign), [date tree (fable), section 3.1](storage-sync-drafts/datetree-fable.md), [date tree (opus), section 4](storage-sync-drafts/datetree-opus.md)

#### new-field-writer-rule

- **Question:** Does the writer rule stay that a new field may only add information a reader could ignore, and that a change to what an action does is always a new action kind? Readers now defer any operation with an unknown key, so no reader ignores a field.
- **The text assumes:** nothing. There is no recommendation. The text says only that new kinds and keys can be added, and that older readers defer the operations that use them.
- **Details:** [decision log, 6.5 under Blobs and evolution](storage-sync-decisions.md#blobs-and-evolution-batch-6)

#### integer-and-segment-limits

- **Question:** Are all integers below 2^63, and do segments target 4 MiB? This needs only a yes. The limit on operations is a question of its own.
- **The text assumes:** yes to both.
- **Details:** [decision log, entry 6.4](storage-sync-decisions.md)

#### nid-normalization

- **Question:** Do node ids need any normalization rule? They are 12 ASCII characters. This needs only a yes to having no rule.
- **The text assumes:** no rule is needed. Node ids are compared exactly.
- **Details:** [decision log, entry 1.2](storage-sync-decisions.md#edges-nodes-adds-and-removals-batch-1)

#### names-not-in-operations

- **Question:** Is it right that operations never hold a device's name, and that names come from the devices' statuses through a local table, with a short id to tell equal names apart? This needs only a yes.
- **The text assumes:** no operation holds a device's name. Other chapters state the rest: Devices and the directory, Local database, and Data conflicts in use.
- **Details:** [decision log, entry 2.5](storage-sync-decisions.md), [devices](storage-sync-drafts/devices.md)

#### concurrent-renames-and-moves

- **Question:** When two devices concurrently rename or move the same edge, do both new edges stay, so that the user removes one? This needs only a yes.
- **The text assumes:** yes, both stay. This follows from add-wins.
- **Details:** [decision log, entries 3.1 and 3.2](storage-sync-decisions.md#commands-that-rearrange-facts-and-mg-batch-3), [batch 3 (opus)](storage-sync-drafts/batch3-opus.md)

#### replaces-other-nodes

- **Question:** A set-data's replaces list may name versions of other nodes, though no writer needs this. Is it right to tolerate such lists, say that writers never write them, and accept that they don't touch the other nodes for node times or for the checks after a deletion?
- **The text assumes:** yes, as review question 1 recommends. Such a list still kills the tags it names, and the operation is valid.
- **Details:** [review question 1, "Also under this heading"](storage-sync-drafts/review-findings-questions.md), [finding 28](storage-sync-drafts/decided-review-data-model.md)

#### import-flag-value

- **New:** Suggested
- **Question:** Is the import flag's value the CBOR `true`, or a type that version 1 already uses (such as the unsigned integer 1)? The only draft that defines the flag uses `true`, but booleans are not among the types allowed in version-1 operations.
- **The text assumes:** `true`, allowed only as the value of this flag. Any other value makes the operation invalid, `false` included.
- **Details:** [operation log, section 1.3](storage-sync-drafts/oplog-v2.md), [prototype specification, Encoding](storage-sync.md)

#### replaces-always-present

- **New:** Suggested
- **Question:** Does every set-data carry its replaces list even when it is empty, or is an empty list left out? Leaving it out saves 2 bytes, but a missing list and an empty one are then both possible encodings unless one is made invalid.
- **The text assumes:** always present. A set-data without it is invalid. Both conflicts drafts specify and recommend this, but one of them also asks it as a question, and the decision log records no answer.
- **Details:** [conflicts (fable), section 10, question 11](storage-sync-drafts/conflicts-fable.md), [conflicts (opus), section 1.1](storage-sync-drafts/conflicts-opus.md)

#### inconsistent-inline-comparison

- **New:** Suggested
- **Question:** Two encodings of one operation differ only in inline content that doesn't match its hash or size. Are they the same operation? The decision log says that encodings are the same if they are equal once inline content is removed, which says yes if read literally. The compaction design removes only consistent inline content, which says no. One encoding is invalid and applies as nothing, while the other may be valid.
- **The text assumes:** no. Only consistent inline content is ignored when operations are compared, so an invalid operation and a valid one can't be taken for the same operation. The decision that inconsistent inline content makes an action invalid came after the trimming rule in the decision log.
- **Details:** [decision log, Trimming and When a set-data carries its content inline](storage-sync-decisions.md), [compaction, Forms of an operation](storage-sync-drafts/compaction-v2.md)

#### invalid-and-unknown

- **New:** Suggested
- **Question:** An operation of a known format version has an unknown action kind or key and also a known field that breaks a rule. Does it wait for an upgrade, or is it invalid and applied as nothing at once? The sources disagree.
- **The text assumes:** it waits. The groups draft defers operations with unknown kinds or keys first, and judges validity only once nothing in the change waits. The prototype's specification and shared vectors treat it as invalid: "an unknown key does not excuse a known field of the wrong type". The result is the same for every device once upgraded, as long as newer programs don't loosen the rules for known fields.
- **Details:** [groups, Applying a change](storage-sync-drafts/groups-v2.md), [prototype specification, Encoding](storage-sync.md), [vector generator, `known-key-other-type-with-unknown-key`](storage-sync-vectors/generate.py)

#### operation-limit-scope

- **New:** Suggested
- **Question:** Does the limit on an operation's size bind operations of later format versions? Because a segment may be 1 KiB larger than the limit, an operation slightly over the limit can arrive in a valid segment. A version-1 reader could then skip it as invalid, while a newer reader applies it.
- **The text assumes:** it binds only version 1. A version-1 reader defers a larger operation of an unknown version if its segment is valid. The groups draft calls any larger operation invalid, but also says that older readers read only three keys of an operation of another version. Its question 1 says a future action with a larger payload needs a new format version, and that older readers would see such segments as invalid.
- **Details:** [groups, "Encoding, sizes" and question 1](storage-sync-drafts/groups-v2.md), [compaction, "Segment size a reader must accept"](storage-sync-drafts/compaction-v2.md)

#### chunked-data-later

- **Question:** A device that isn't upgraded would defer the first chunked write of another device, and everything that device writes afterwards. Is adding chunked data later still cheap enough to leave chunking out of version 1?
- **The text assumes:** Version 1 has no chunking, and chunking can be added later with a new action kind or key. It says that the cost still has to be confirmed.
- **Details:** [decision log, 6.2 under Blobs and evolution](storage-sync-decisions.md#blobs-and-evolution-batch-6)

#### status-before-first-segment

- **New:** Suggest 1, since one source calls the rule permanent
- **Question:** Must a device's status always exist before its first segment? The devices design says yes, and calls it permanent. The merge uploads its own history before it writes its own status, and uploads other devices' operations before it writes their statuses, so that each head is at a whole change. Restores write statuses after operations too.
- **The text assumes:** The rule holds except in restores and unions, which upload operations first. The merge text points out the contradiction.
- **Details:** [devices, permanent rules](storage-sync-drafts/devices.md) and [operation log, merging graphs, steps 3 to 5](storage-sync-drafts/oplog-v2.md)

#### blob-names

- **Question:** How should the bucket name blobs: by a keyed hash under one name key that survives rotations, under a name key per graph key, or by a random id stored in each set-data? This decides what the provider and a holder of a replaced key can learn, and whether names change at a rotation.
- **The text assumes:** one name key for a chain of keys. A restore that holds no key starts a new one, and readers then try the other name keys they know.
- **Details:** [encryption question 1](storage-sync-drafts/encryption-v2.md)

#### random-or-deterministic-sealing

- **Question:** Should each write be sealed under a fresh random salt, or under a salt computed from the content, so that writing the same content twice gives the same bytes? With random salts, names still come from a keyed hash of the content.
- **The text assumes:** a random salt for every write of every kind. Segments, manifests and parts have a content tag in their names, and blobs have a blob tag. (With content salts, checking a blob's hash while sealing it would also be a rule that keeps the cipher safe. With random salts, it only keeps wrong content out of the bucket.) The draft's third option makes names random too. The recommendation of random salts is firmer because, with content salts, a holder of a replaced key can test guesses of statuses written after a rotation. The owner said they would look at deterministic encryption as a whole with this question.
- **Details:** [encryption question 2](storage-sync-drafts/encryption-v2.md), [encryption, Part 3: where the design relies on deterministic names and bytes](storage-sync-drafts/encryption-v2.md#part-3-deterministic-encryption-where-the-design-relies-on-it-not-spec-text)

#### rotated-out-device

- **Question:** A device knows that its key was replaced, but iCloud Keychain hasn't delivered the new one. Should it stop uploading, or go on with the old key? It is a sync rule, not format, but it goes with rotation, so it is asked before the freeze.
- **The text assumes:** it stops uploading and compacting, and writes no status, until the new key arrives.
- **Details:** [encryption question 4](storage-sync-drafts/encryption-v2.md)

#### refuse-old-key-objects

- **Question:** Should devices refuse objects that were sealed with a replaced key after a rotation? That needs a permanent cutoff field in key records.
- **The text assumes:** no refusal and no such field. Cutting off a lost device is done by revoking its credential.
- **Details:** [encryption question 5](storage-sync-drafts/encryption-v2.md)

#### re-encrypt-after-rotation

- **Note:** Decided together with rotation. Changing it later needs no format change.
- **Question:** After a rotation, are old segments rewritten under the new key? That helps only against someone who holds an old key and gets the bucket's contents later, and it leaves blobs under the old key. It also needs an exception to the rule against writing a block again with nothing new in it.
- **The text assumes:** never, as recommended. An ordinary merge still seals its output with the current key.
- **Details:** [compaction question 10](storage-sync-drafts/compaction-v2.md)

#### chunk-size

- **Question:** How large are the chunks that an object is sealed in, 64 KiB or 1 MiB? The size is permanent.
- **The text assumes:** 64 KiB (65,536 bytes).
- **Details:** [encryption question 8](storage-sync-drafts/encryption-v2.md)

#### rotation-confirmation

- **Question:** Should key records that list older keys, supersession records, rotation that only goes forward, and one iCloud Keychain item per key be part of version 1 as described? After two rotations at once, every device takes the larger key id. The owner asked to understand rotation better before the format is frozen.
- **The text assumes:** yes, all of it.
- **Details:** [encryption, Keys in the bucket](storage-sync-drafts/encryption-v2.md), [rotation explainer](storage-sync-drafts/encryption-rotation-explainer.md) (with the corrections in encryption-v2, Part 10)

#### name-key-check

- **New:** Suggest 1, with rotation, since readers must agree on which key records are valid
- **Question:** What should a reader check about name keys when a key record lists older keys with different name keys? This happens if a lost key is found after a restore under a new key, or if two restores each start a name key. The next rotation then makes a record that the current check calls junk, and no device can use its key.
- **The text assumes:** the check as drafted, with this problem stated. There is no recommendation.
- **Details:** [encryption, Key records and Part 9, item 3](storage-sync-drafts/encryption-v2.md)

#### segment-cap

- **Question:** How large may a merged segment be, 4 MiB or 16 MiB? The size limit that every reader must accept is permanent and follows from the larger of this cap and the operation limit.
- **The text assumes:** 4 MiB for the whole plaintext of any segment with more than one operation, and a limit of 4 MiB plus 1 KiB for readers.
- **Details:** [compaction question 6](storage-sync-drafts/compaction-v2.md), the cap only

#### undecodable-operations

- **Question:** May a compactor merge operations that it cannot decode (unknown kinds, unknown format versions, invalid operations), and may it rely on the parts of an operation that the same-operation rule reads staying the same in every later format version?
- **The text assumes:** yes to both, which makes key 5, each action's key 0, and key 4 of kind 5 permanent in every later format version.
- **Details:** [compaction question 7](storage-sync-drafts/compaction-v2.md)

#### compaction-permanent-points

- **Question:** Are these the right permanent rules for compaction: merged segments are ordinary segments, readers accept segments up to the operation limit plus 1 KiB, and `snapshots/` is the prefix for snapshots, whose unknown formats readers ignore? Each needs only a yes. (Complete history and the same-operation rule are decided, and the operation limit is a question of its own.)
- **The text assumes:** yes.
- **Details:** [compaction, Part 3](storage-sync-drafts/compaction-v2.md)

#### directory-contents

- **Question:** What does the directory object (`devices/v1/directory`) contain, and how does a later version extend it? Does it mark retired ids, and if so, is that written before or after the retired status? Are ids ever removed?
- **The text assumes:** it lists every device id that ever announced, retired ones included, and should name the graph id. A retirement writes it. Its encoding, what a retirement changes, the order of the two writes, and whether ids can be removed are left open. There is no recommendation beyond naming the graph id.
- **Details:** [encryption, Part 9, item 19](storage-sync-drafts/encryption-v2.md)

#### status-full-log-element

- **New:** Suggest 1, since it is stored in every status; it needs only a yes
- **Question:** Should a status say whether the device keeps the full log as a three-valued element 8: 0 no, 1 yes but not complete, 2 complete? What a status carries is decided, but not this encoding. If yes, should a device write its status when only this value changes? The status rules don't make it do so until the engine restarts.
- **The text assumes:** element 8 with these values, left out of statuses written for other devices. Only a complete log counts for the warning. There is no extra status write when only this value changes.
- **Details:** [oplog, section 1.15](storage-sync-drafts/oplog-v2.md), [review question 15](storage-sync-drafts/review-findings-questions.md)

#### operation-encoding

- **New:** Suggest 1. It was settled without the owner, in the first prototype specification, and was never asked. It needs only a yes. Changing it after the freeze takes a new operation format version, and every reader keeps decoding version 1 for good.
- **Question:** Is the byte format of an operation right? Operations are deterministic CBOR (RFC 8949 section 4.2.1) that uses only unsigned integers, byte and text strings, arrays, maps with unsigned keys and `null`. Decoding has two phases, with nesting of at most 16 levels and the NaN rule. Keys 0 (format version), 1 (device) and 2 (seq) are the same in every format version. Keys 3 to 5 hold the clock's wall time, its counter and the actions. An action is a map with its kind in key 0, kinds 1 to 5 and their field keys as tabled. NIDs are text strings, and a tag is `[bytes16, uint, uint]`. A list of tags that isn't sorted or has a duplicate makes its operation invalid. A set-data's key 3 is present exactly when key 2 is a hash. A segment's plaintext is `[1, graph id, device, seq start, seq end, [op bytes]]`.
- **The text assumes:** all of this, as stated under Operations and Object storage: Segments. Set-data's keys 4 to 6, key 6, key 7 and the `true` type are open questions of their own. The HLC with a 64-bit wall time and a 32-bit counter, BLAKE3, `(device, seq)` and kind 0 being reserved are the owner's.
- **Details:** [prototype specification, Encoding](storage-sync.md#encoding), [decision log, Foundations of the format](storage-sync-decisions.md#foundations-of-the-format)

#### graph-id-size

- **New:** Suggest 1. The size was settled without the owner, in the first prototype specification. It needs only a yes. A graph id is in every object name, segment, status and key record, and in the key derivations, so changing its size after the freeze takes a new format version.
- **Question:** Is a graph id 16 random bytes? That the graph keeps one id for good is the owner's decision. Only the size is in question.
- **The text assumes:** 16 random bytes, generated when the graph is created, and written as lowercase hex in object names.
- **Details:** [prototype specification, Identifiers and clocks](storage-sync.md#identifiers-and-clocks), [decision log, Foundations of the format](storage-sync-decisions.md#foundations-of-the-format)

#### object-names

- **New:** Suggest 1. It was settled without the owner, in the encryption, compaction and operation log drafts, and was never asked. It needs only a yes. Changing a name after the freeze takes a new `v…` path component, which version-1 readers never read.
- **Question:** Are the bucket's object names right? Segments are `ops/v1/<device>/<seq end>-<seq start>-<tag prefix>.seg`, with seqs zero-padded to 20 digits so that names sort by their last seq. The other names are `keys/v1/<id>.key` and `.next-<id>`, `devices/v1/<device>`, `devices/v1/directory` and `snapshots/v1/…`. A new envelope or plaintext format takes a new `v…` component. The name of a content-named object or of a key or supersession record never holds two different plaintexts. That rule follows from naming objects by their content and from never replacing records, so it is part of this question and not one of its own.
- **The text assumes:** the names in the table under Object storage: Layout, and the rule under Content-named objects and bookkeeping objects. The status and directory names are the owner's. Blob names are the open question `blob-names`, and the tag prefix depends on `random-or-deterministic-sealing`.
- **Details:** [encryption, Object storage](storage-sync-drafts/encryption-v2.md#object-storage-replaces-the-layout-the-key-paragraph-the-segment-format-paragraph-and-the-first-sentence-of-the-checks), [compaction, Snapshots](storage-sync-drafts/compaction-v2.md#snapshots), [decision log, Encryption](storage-sync-decisions.md#encryption)

#### cipher-and-kdf

- **New:** Suggest 1. An agent offered to make this call unless the owner wanted it, and the owner didn't answer, so it was settled without the owner. It needs only a yes. Changing it after the freeze takes a new envelope version under a new path component.
- **Question:** Should the encryption layer use ChaCha20-Poly1305 as its cipher, rather than AES-GCM (both are in CryptoKit), and HKDF and HMAC with SHA-256 for keys and names? Using only CryptoKit is the owner's requirement.
- **The text assumes:** ChaCha20-Poly1305 (RFC 8439), HKDF (RFC 5869) and HMAC (RFC 2104) with SHA-256, as under Encryption: Primitives.
- **Details:** [decision log, Encryption](storage-sync-decisions.md#encryption), [encryption, Encryption](storage-sync-drafts/encryption-v2.md#encryption-new-section-after-blobs-and-before-object-storage)

#### envelope-and-derivations

- **New:** Suggest 1. It was settled without the owner: both encryption drafts and the combined design chose it, and it was never shown to the owner. It needs only a yes. Changing it after the freeze takes a new envelope version under a new path component.
- **Question:** Is the encryption layer's fixed layout right? It covers the key id, encryption key and first name key derivations with their `info` strings, the vv tag `hmac(N, 9 ‖ V)` that names snapshot directories, and envelope kinds 1 to 8. It also covers the envelope: the 53-byte header (`gso`, envelope version, kind, key id, salt), the object key, the nonce (chunk index and a last-chunk byte), the header as associated data, and the 8-byte length before the content. Padding (Padmé) is the owner's, and the chunk size, the content tag and the blob tag are open questions of their own.
- **The text assumes:** the layout under Encryption: Graph keys, Names, Object kinds and Envelope.
- **Details:** [decision log, Encryption](storage-sync-decisions.md#encryption), [encryption, Encryption](storage-sync-drafts/encryption-v2.md#encryption-new-section-after-blobs-and-before-object-storage), [encryption, Part 5](storage-sync-drafts/encryption-v2.md#part-5-what-is-permanent-not-spec-text)

#### key-code-format

- **New:** Suggest 1. The decision log says it was settled without the owner, in the combined design. It needs only a yes. A code that was shown and saved must stay valid, so after the first code is shown, a change takes a new prefix, and readers keep accepting `gk1-` codes for good.
- **Question:** Is this the format of the key code? A graph key is shown as `gk1-` followed by 55 characters in groups of 5: the Crockford base32 (`0-9a-z` without `i l o u`) of the 32 key bytes and the first 2 bytes of their SHA-256 as a check. Readers accept either case, ignore spaces and hyphens, and read `i` and `l` as `1` and `o` as `0`.
- **The text assumes:** this format, as under Encryption: Keys on devices. That the apps may show the key, behind device authentication, is the owner's.
- **Details:** [decision log, Encryption](storage-sync-decisions.md#encryption), [encryption, Keys on devices](storage-sync-drafts/encryption-v2.md#keys-on-devices-new-paragraphs-in-sync-configuration)

#### status-encoding

- **New:** Suggest 1. What a status holds is the owner's, but its encoding was settled without the owner and was never shown to the owner. It needs only a yes. Changing it after the freeze takes a new status directory, `devices/v2/`.
- **Question:** Is the encoding of a device status right? It is a CBOR array: element 0 is the status format version, then the graph id, device, head, version vector (pairs sorted by device), name, program text, and retired (`null` or `[wall ms, by device]`). Readers ignore elements they don't know, so later versions may append. A changed meaning needs `devices/v2/`.
- **The text assumes:** this encoding, as under Devices and the directory: The status object. Element 8 is the open question `status-full-log-element`.
- **Details:** [devices, The status object](storage-sync-drafts/devices.md#2-the-status-object-new-subsection-under-object-storage), [decision log, Devices and discovery](storage-sync-decisions.md#devices-and-discovery-batch-5)

#### label-node-existence

- **New:** Suggest 1. The labels drafts added it after the owner's answer on node existence, which came before labels were nodes, and it was never asked. It needs only a yes. Every device computes existence from operations, so changing it after the freeze takes a new format version.
- **Question:** Does a node exist while it labels a live edge, even if it has no tag, edge or data of its own? Without the rule, a label whose own creation hasn't arrived, or was removed, could label edges while it doesn't exist.
- **The text assumes:** yes, as under Merge semantics: Node existence. The other cases there are the owner's.
- **Details:** [decision log, Edges, nodes, adds and removals](storage-sync-decisions.md#edges-nodes-adds-and-removals-batch-1), [labels (opus), 1.2](storage-sync-drafts/labels-opus-v2.md#12-label-nodes-are-ordinary-nodes), [labels (fable), 2.1](storage-sync-drafts/labels-fable-v2.md#21-edges-and-label-nodes)

### Before real data syncs

No format change, but devices could disagree, or data could be lost. Some of these need only a yes before such operations enter real history.

#### deleted-node-times

- **Question:** Are creation and modification times kept for every node that any applied operation touched, or dropped when a node no longer exists? If they are dropped, devices can show different times for a node that reappears.
- **The text assumes:** they are kept for every touched node.
- **Details:** [compaction question 2](storage-sync-drafts/compaction-v2.md)

#### deletion-leaves-a-mark

- **Question:** Does deleting a node always write a deletion version of its data, even when the node has no data? Otherwise, an edit made concurrently on another device can leave the node alive but unreachable, with no conflict shown. Nodes that survive a deletion would then be found by a query, and no notice would be stored.
- **The text assumes:** yes, always, even when the only current versions are deletions. The last part was worked out from the case in the review: if the second deletion wrote nothing, a concurrent edit would replace the old deletion and no conflict would show. The text keeps the stored notice, which is decided, and marks where the query would replace it. The recommended query lists every node that exists, has a deletion among its current versions, and has no live edge leading to it, and nothing is stored or dismissed.
- **Details:** [review question 8](storage-sync-drafts/review-findings-questions.md)

#### one-command-one-change

- **Note:** Not new. The decision log lists it as assumed, without a group, so its place here is only a suggestion.
- **Question:** Is each command one change that every device applies whole, with each command of a `;` sequence and each target of `at` as its own change? This is recommended and assumed, and needs only a yes.
- **The text assumes:** yes. That a URL import belongs to its command's change is already decided. The brief listed this as a group 4 item. It is left open because the boundaries between changes, and the one timestamp of each, go into stored operations. A later rule could only affect new history. Nothing would be lost, and devices would not disagree.
- **Details:** [decision log, entry 3.4, under Foundations of the format](storage-sync-decisions.md), [groups Part 1, Operations](storage-sync-drafts/groups-v2.md)

#### label-touched-by-add

- **New:** Suggested
- **Question:** Does adding an edge with a label change the label node's modification time? The decision says that removing an edge counts for both endpoints and not for its label, and otherwise that every action touching a node counts. It doesn't say whether an add-edge touches its label. All devices must use the same rule.
- **The text assumes:** it doesn't, so adding and removing an edge touch the same two nodes.
- **Details:** [decision log, entry T2, under Clocks and times](storage-sync-decisions.md)

#### creation-time-without-add-node

- **New:** Suggested
- **Question:** What creation time does a node have when no add-node action ever named it, for example when only an edge names it? Is it unknown, or does it come from the first operation that named the node? Correct writers add each new node, so this arises only with a faulty writer, for an id that only labels edges, or until a missing operation arrives.
- **The text assumes:** nothing. It says that the rule isn't settled. All devices must use the same rule. The compaction draft mentions both answers in passing, in the example of its question 2.
- **Details:** [compaction question 2](storage-sync-drafts/compaction-v2.md), [decision log, Clocks and times](storage-sync-decisions.md)

#### check-change-when-written

- **Question:** Does a writer decode and validate each change before committing it, or is a change checked only before it is uploaded? What does the engine do if its own check still fails? It is asked before real data syncs because otherwise a local graph can build months of changes on an invalid operation, and then be unable to sync.
- **The text assumes:** Writers validate at commit and roll back on failure. The engine also checks before uploading, and stops uploads if that fails.
- **Details:** [groups question 10](storage-sync-drafts/groups-v2.md)

#### restore-requirements

- **Question:** Does a restore need a complete log or an export? Can clients write while it runs? Do a recovery and the user's pause share one flag, cleared by `ge sync resume`?
- **The text assumes:** It needs a complete log or `--from`. Clients may go on writing. There is one `paused` flag, `resume` clears it, and a recovery refuses on a paused graph.
- **Details:** [operation log question 3](storage-sync-drafts/oplog-v2.md)

#### missing-blob-uploads

- **Question:** Does every engine repair blobs that the remote lacks? What starts that on devices other than the one that ran the restore, and which references count? An iPhone that holds the only copy finds nothing wrong with its own operations, and has no `ge`, so none of the proposed triggers starts the repair there.
- **The text assumes:** A restore, `remote repaired` or `ge sync repair-blobs` starts a repair on the device where it runs. The trigger on other devices is missing. Uploads of history also upload their blobs first, so restores keep this rule although the question says their separate blob step could go.
- **Details:** [operation log question 4](storage-sync-drafts/oplog-v2.md)

#### exports

- **Question:** May a device with an incomplete log export it? What does a restore write for ids that only the export knows? It is asked before real data syncs because it also sets the layout of exports, which are kept as backups.
- **The text assumes:** A device with an incomplete log refuses without `--partial`. Exports hold segment files only. A restore writes a retired status for an unknown id, at the end of its last whole change. The recommendation's claim that a live device retired this way can rejoin without losing anything isn't always true (see `retired-head-mismatch`).
- **Details:** [operation log question 5](storage-sync-drafts/oplog-v2.md)

#### add-existing-graph

- **Question:** What does `ge sync add` do when the remote already holds a graph with this id? In particular, what can the original do if its copy synced first, since neither adding nor merging works then?
- **The text assumes:** nothing
- **Details:** [operation log question 10](storage-sync-drafts/oplog-v2.md)

#### full-log-off-deletes

- **New:** It is in group 4 as part of operation log question 1; suggest 2, since it can lose data
- **Question:** When a device stops keeping the full log, does it delete the history it holds, or does deleting take a separate command? If the remote has lost some of it unnoticed, this may be the only copy.
- **The text assumes:** it deletes the history after a confirmation, as recommended. The warning checks whether another device has a complete log, not whether the remote does.
- **Details:** [operation log question 1](storage-sync-drafts/oplog-v2.md)

#### durable-before-handing-on

- **Question:** Must an export make a local graph's operations durable? A power loss could otherwise roll them back and lead to other operations under the same seqs. The recommended durable commit before reading doesn't cover changes that another process writes between that commit and the start of the read transaction. A commit that changes no row may flush nothing (not tested).
- **The text assumes:** Every operation the export reads is durable before the first file is written. The exact method is missing. Copies of a directory still have no barrier.
- **Details:** [review question 13](storage-sync-drafts/review-findings-questions.md)

#### export-into-new-directory

- **New:** It is in group 4 as half of operation log question 7; suggest 2
- **Question:** Does `ge sync restore <new dir> --from <export>` make a local graph? If so, how does it handle gaps, operations ahead of the clock or waiting for an upgrade, and devices that are alive and had announced more than the export holds? A local graph has no engine to retry deferred changes. Syncing it can leave out operations and publish heads that are too low, so this failed the conditions for an agent choice.
- **The text assumes:** It makes a local graph with a new device id, replays the export, and can be synced with `ge sync add`. The rules for the cases above are missing.
- **Details:** [operation log question 7](storage-sync-drafts/oplog-v2.md)

#### merge-leaves-old-remote

- **New:** Operation log question 9, listed in group 4; suggest 2
- **Question:** Before a synced source merges, does it upload its pending changes to its old remote, retire there, or do neither? The recommendation retires its id there and keeps using the id in the target. That breaks the decided rule that a device that has read its own status as retired never writes a live status under that id again. Doing nothing leaves its unannounced changes out of the old graph, so this failed the conditions for an agent choice.
- **The text assumes:** nothing
- **Details:** [operation log question 9](storage-sync-drafts/oplog-v2.md)

#### merge-retired-source

- **New:** Suggest 2, with merge-leaves-old-remote
- **Question:** What does `join --merge` do if the source's own device id is already retired in its old remote? The merge writes a live status under that id in the target, but a device that has read its own status as retired never does that. The merge could refuse until the device rejoins, or take a new identity first.
- **The text assumes:** nothing
- **Details:** [operation log, merging graphs](storage-sync-drafts/oplog-v2.md), [decision log, Devices and discovery](storage-sync-decisions.md)

#### copy-before-first-announcement

- **New:** Operation log question 13, listed in group 4; suggest 2
- **Question:** If a copy is detected after a graph switches to synced but before its first announcement, is its whole log renumbered, or is that log shared history? Suppose the original deletes an edge after the copy. The deletion kills the old id's tag, but the copy's renumbered tag stays live, so the edge comes back on every device. The duplicated operations can't be removed later. Under the alternative, the copy may publish a retired status for a live original. This failed the conditions for an agent choice.
- **The text assumes:** The ordinary rule, which renumbers everything above `uploaded_seq`, and its consequence that deletions can be undone.
- **Details:** [operation log question 13](storage-sync-drafts/oplog-v2.md)

#### renumbering-announced-operations

- **New:** Suggest 2
- **Question:** What happens if a merging device takes a new identity before its first announcement in the target? The merge resets `uploaded_seq` to 0, so the device also renumbers operations that its old remote announced. Example: an iPad deleted edge E, which the Mac added as `(mac, 10)`. The Mac applied that deletion and then merges. If it becomes a new id, E's add becomes `(new, 10)`. The Mac's tables have E's tag dead. Other devices apply `(new, 10)`, which the iPad's deletion doesn't name, so they show E. The same is true of replaces lists.
- **The text assumes:** The sources' rules, with this problem stated. How to avoid it is missing.
- **Details:** [operation log, merging graphs, step 2](storage-sync-drafts/oplog-v2.md) and [groups, taking a new identity](storage-sync-drafts/groups-v2.md)

#### retired-head-mismatch

- **New:** Suggest 2
- **Question:** What does a retired device do before it rejoins if its retired head differs from `uploaded_seq`? Example 1: a status write raised the head to 600, its response was lost, and another device then retired it. Its `uploaded_seq` is still 500, so rejoining renumbers 501 to 600, which others may already have applied. Example 2: a restore from an old export retires the id at 500, but the device had announced through 600. Rejoining renumbers only operations above 600. Operations 501 to 600 reach nobody unless a complete log restores them.
- **The text assumes:** The old id uses `uploaded_seq` as the boundary, as in the sources, with both cases stated. The answer is missing.
- **Details:** [devices, rejoining](storage-sync-drafts/devices.md) and [operation log question 5](storage-sync-drafts/oplog-v2.md)

#### resuming-history-upload

- **New:** Suggest 2
- **Question:** What must a device record to resume an upload of history after a crash? `history_upload` holds neither the union's last own seq at the local step nor the operations that it uploaded above a known head. If it crashes after uploading them and before raising the head, it finds them already in the target and may never announce them. A switch to synced with shared history doesn't record that upload at all.
- **The text assumes:** `history_upload` only starts a restore or union again. What else is needed is missing.
- **Details:** [operation log, schema and merging graphs](storage-sync-drafts/oplog-v2.md)

#### remote-change-bookkeeping

- **New:** Suggest 2
- **Question:** If a graph moves or merges into another remote, what happens to the state recorded for the old one? This includes `status_etag` and the heads and ETags in `device`. A head kept from the old remote may be above the new remote's, so the device could apply operations that aren't announced there. But a restore or union still needs the names and retirements in `device`.
- **The text assumes:** Only that a merge resets `uploaded_seq` and `uploaded_key`. Otherwise nothing.
- **Details:** [operation log, moving a graph and merging](storage-sync-drafts/oplog-v2.md) and [devices, local database](storage-sync-drafts/devices.md)

#### lost-operations-trigger

- **New:** Suggest 2; needs only a yes
- **Question:** If a status write is refused and the head there equals `uploaded_seq`, does the engine first check for lost own operations? One decision says to check when the head is below `uploaded_seq`. Another includes an equal head.
- **The text assumes:** It also checks when they are equal, before writing its status. This only adds a check.
- **Details:** [decision log, the operation log and who writes statuses](storage-sync-decisions.md)

#### unreadable-blob-in-history

- **New:** Suggest 2
- **Question:** In an upload of history, if a local blob file can't be read and the operation that needs it belongs to another device, does the segment wait, or go without the blob? The decision covers only the device's own data.
- **The text assumes:** Own operations wait with `upload blocked`. Nothing for other devices' operations.
- **Details:** [decision log, unreadable blobs](storage-sync-decisions.md) and [operation log, blobs](storage-sync-drafts/oplog-v2.md)

#### own-operations-after-downgrade

- **New:** Suggest 2
- **Question:** After a downgrade, what does an engine do with its own operations in `op` that have a format version, kind or key it doesn't know? Does it upload them or wait? A check that they are valid can't pass, but they aren't invalid either. The same question arises when it takes a new identity, because it can't find and rewrite all the references in them. The decided rule for a newer own segment takes a new identity, which a downgrade can also cause, so it leads straight to this case. The sources cover only that segment and received operations.
- **The text assumes:** nothing
- **Details:** [decision log, newer-format segments and unknown operations](storage-sync-decisions.md) and [groups, invalid operations and unknown data](storage-sync-drafts/groups-v2.md)

#### restore-under-new-key

- **Question:** When every copy of a graph's keys is lost and a restore starts a new key, should it keep the objects sealed with the lost keys, delete them, or require an empty remote?
- **The text assumes:** it keeps them, readers pass over them, and compaction leaves the blocks they overlap unmerged.
- **Details:** [encryption question 3](storage-sync-drafts/encryption-v2.md)

#### newest-key-record-gone

- **Question:** If the record of the newest key disappears from the bucket, should engines go back to an older key, remember the key they last wrote with and stop when its record is gone, or stop whenever the Keychain has a key without a record? If they remember it, two more things need settling: how an engine recognizes that a restore has ended the stop, since its remembered key's own record stays missing, and what the stored value is called. The first is harder if the restorer never received the remembered key, because the new record then doesn't list it.
- **The text assumes:** engines remember the key they last wrote with, and stop uploading with `remote lost its keys` until a restore starts a new key. The text doesn't say how an engine recognizes that restore.
- **Details:** [encryption question 10](storage-sync-drafts/encryption-v2.md)

#### conditional-write-failures

- **Question:** What should a writer do when a conditional write fails with something other than 412, such as 409, 429, 404 or a lost response?
- **The text assumes:** 409, 429 and server errors are retried with backoff after reading the object again. A 404 on the device's own status means the status was lost, so the engine runs the checks for lost own operations and then creates it. A directory write whose response was lost is repeated after reading the directory.
- **Details:** [review question 17](storage-sync-drafts/review-findings-questions.md)

#### compaction-design-base

- **New:** Suggest 2, before any engine merges or deletes segments; it needs only a yes
- **Question:** Are the main choices of the compaction design right? They are: build blocks only from segments opened in the same pass; delete a segment only when segments that outrank it hold all its operations in forms at least as reduced; require every input's key; build snapshots from a log in a scratch database. The decision log says they are carried into the draft "but not decided", and they are not a numbered question. A wrong deletion rule could lose history.
- **The text assumes:** all of them. (The fan-in, and how and by whom snapshots are built, are separate choices. The 4 MiB cap and the replaced-key case have their own questions.)
- **Details:** [compaction, Part 1 and Part 4](storage-sync-drafts/compaction-v2.md)

#### restored-head-inside-segment

- **New:** Suggest 2: new devices can be held back without end
- **Question:** A restore can write a head that falls inside a merged segment. For example, the bucket lost a status but kept its segments, and the restorer holds less than the bucket. Readers don't fetch a segment that ends above the head, and the restore uploads nothing because the operations are already there. New devices then stop before that segment. Copying an old status back has the same effect. Should a restore upload the operations up to the head again as their own segment, or should readers fetch a segment that spans the head and apply only the operations through it? What about copied-back statuses?
- **The text assumes:** readers never fetch a segment that ends above the head, so these devices wait until the head is raised past the segment's end. There is no other rule. The draft's statement that "some segment ends exactly at the head" does not hold in this case.
- **Details:** [compaction, History is complete and Discovery after compaction](storage-sync-drafts/compaction-v2.md)

#### restored-status-fields

- **New:** Suggest 2
- **Question:** What should the required fields of a status written by a restore or a union contain when the writer lacks the values? This covers the version vector, the name, the program text, and the time and device of the retirement. The vector matters for a live status, because it feeds the conditions for trimming and collection. A union writes retired statuses for ids it may know nothing about, such as a local copy's original.
- **The text assumes:** names and retirements from the writer's `device` table, and the decided program text for a restore. It leaves the version vector unspecified, and for unknown devices the name, the retirement fields and a union's program text.
- **Details:** [devices, section 2](storage-sync-drafts/devices.md), [decision log, Devices and discovery](storage-sync-decisions.md)

#### restore-while-rotated-out

- **New:** Suggest 2, together with restore-under-new-key
- **Question:** Which key should a restore use when every key item of this device has a listed record, but it has no current key? The usual case is a rotated-out device: its keys are replaced, and the new one has not arrived. Should the restore wait, refuse, or start a new key?
- **The text assumes:** nothing. The draft's three cases don't cover this one.
- **Details:** [encryption, Restoring a remote](storage-sync-drafts/encryption-v2.md)

#### rollout

- **Question:** What must the first version that syncs real data be able to do with a compacted remote, and in what order are snapshot building and merging added? It is a question of order, not of design.
- **The text assumes:** The first version can read a compacted remote. Building snapshots comes next, and then merging and deleting segments.
- **Details:** [compaction question 11](storage-sync-drafts/compaction-v2.md)

#### mg-creation-time

- **Question:** When two nodes are merged, does the survivor take the earlier of the two creation times? `mg` would write an add-node with the merged node's time, which stays on the survivor for good. This also settles what is written when that time is unknown. It needs only a yes, before such operations enter real history.
- **The text assumes:** Yes. `mg` writes one add-node with the merged node's creation time, or none if the time is unknown.
- **Details:** [T10 and review finding 26](storage-sync-drafts/review-findings-questions.md)

#### mg-keep-write

- **New:** Suggest 2, since it can lose data
- **Question:** With `--keep`, does `mg` also write the survivor's own value again, so that two opposite merges end in a conflict instead of leaving neither node with data? The `mg` drafts do this, and a recorded item says it was kept, but there is no explicit answer. It needs an exception to the rule that data isn't set to the value it already has. A concurrent edit of the survivor then conflicts with its own unchanged value. For twins, merging in opposite directions with `--keep` also removes both membership edges, so writing the text again is not enough. Refusing `--keep` for twins would be.
- **The text assumes:** it isn't written, with the loss stated. The drafts recommend writing it. Nothing is recommended for twins.
- **Details:** [mg (Opus), sections 3.2 and 5](storage-sync-drafts/mg-opus.md), [mg (Fable), section 3.1](storage-sync-drafts/mg-fable.md), [batch 3 (Opus), section 5.4](storage-sync-drafts/batch3-opus.md), and [the decision log, `mg` on conflicted data](storage-sync-decisions.md#commands-that-rearrange-facts-and-mg-batch-3)

#### mg-on-conflicted-data

- **Note:** Ask with `mg-keep-write`. An agent chose this first, but the decision log assumes another answer until the owner confirms it, so it needs the owner.
- **Question:** What does `mg` do when the data of one of its nodes is in conflict? The decision log assumes that it refuses unless `--keep` settles the conflict, but there is no explicit answer.
- **The text assumes:** `mg` fails with `data-conflict`, with or without `--keep`, and the user resolves the conflict with one `sd` first. It is one rule with no exceptions, can't discard an edit the user hasn't seen, and can be relaxed later without a format change.
- **Other options:** Refuse unless `--keep` settles it (the log's assumption): one step instead of two, but it depends on what `--keep` writes (`mg-keep-write`), `--keep` doesn't choose among a survivor's own versions, and it would discard edits from other devices that the user may not have seen. Copy every version to the survivor: no refusal, but more to resolve afterwards, and another rule for data in `mg`.
- **Details:** [conflicts question 12](storage-sync-drafts/conflicts-opus.md) and [the decision log, `mg` on conflicted data](storage-sync-decisions.md#commands-that-rearrange-facts-and-mg-batch-3)

#### explicit-destination-edges

- **Question:** Do `rn` and `mv` add their destination edge with a fresh tag even if that edge exists? If not, one device's rename and another device's removal of the destination can together leave no edge. It needs only a yes, before such operations enter real history.
- **The text assumes:** Yes, as `cl`, `cp` and `mg` do.
- **Details:** [decision log, Commands that rearrange facts](storage-sync-decisions.md#commands-that-rearrange-facts-and-mg-batch-3)

#### system-node-table

- **New:** Suggested
- **Question:** What are the fixed ids of the new system nodes: the label index, `plain-labels`, the system labels, the scheme node and the hierarchy's plain labels? What is the member label's canonical name, which also keys its index entry? Is the `https` label a hierarchy text? Programs with different tables would write different nodes into one graph.
- **The text assumes:** nothing
- **Details:** [labels (fable) v2, section 3](storage-sync-drafts/labels-fable-v2.md) has ids for seven nodes of a different hierarchy, and says they may be replaced; [decision log, System labels and system nodes](storage-sync-decisions.md)

#### vi-final-newline

- **New:** Suggest 2
- **Question:** Should `vi` drop a final newline that the editor added? Without this, the first edit of a label with vim leaves a label that no typed text finds. With it, a newline that the user meant to add is lost, and so is a final byte 0x0A added to binary data. It is half of review question 10, taken out of group 4 because it can change or lose data.
- **The text assumes:** `vi` drops a final newline unless the data ended in one before the edit.
- **Details:** [review question 10](storage-sync-drafts/review-findings-questions.md)

#### nfc-unassigned-code-points

- **New:** Suggest 2
- **Question:** Is it acceptable that two implementations may normalize a text differently, if one doesn't know some of its code points yet? They would store different labels for one typed text. It is part of review question 10, taken out of group 4 because it affects stored data and devices could differ.
- **The text assumes:** It is accepted.
- **Details:** [review question 10](storage-sync-drafts/review-findings-questions.md)

#### label-deleted-while-used

- **New:** Suggest 2
- **Question:** One device deletes a plain label while another adds an edge with it. Should the surviving edge be allowed to lose its label's text? Only the log would still hold the text. This is review question 9, taken out of group 4 because text is lost from the graph's state.
- **The text assumes:** It is accepted, and using a label writes nothing more.
- **Details:** [review question 9](storage-sync-drafts/review-findings-questions.md)

#### dd-destination-edges

- **New:** Suggest 2
- **Question:** Does `dd` add its numbered edges with fresh tags even if they exist? One source recommends this, and another recommends writing only the missing ones. If it writes only missing ones, a concurrent removal can lose a connection.
- **The text assumes:** nothing beyond removals and adds
- **Details:** [Opus, sections 1.2 and 4](storage-sync-drafts/batch3-opus.md) and [Fable, sections 2.1 and 4](storage-sync-drafts/batch3-fable.md)

#### split-structural-edges

- **New:** Suggest 2
- **Question:** `split` copies every edge of a node. What should it do with `merged-into` edges, a plain label's membership edge, and index entries? Copying them makes a fork of every stub into the node, leaves the new node without a membership of its own, or makes typed names ambiguous.
- **The text assumes:** It copies every edge, as the decision says. Nothing about these edges.
- **Details:** [Node data and conflicts: 2.4](storage-sync-decisions.md)

#### imported-version-times

- **New:** Suggest 2
- **Question:** How does a reader know that a version's time is unknown because it was imported? The import flag is on the operation, but the rows of versions, in the tables and in snapshots, don't have it. Review question 18 wants to show "imported" instead of a time.
- **The text assumes:** The time is unknown, and nothing records that.
- **Details:** [review question 18](storage-sync-drafts/review-findings-questions.md)

### Before the owner's graph is migrated

The migration writes the answer into history.

#### type-tree-shape

- **Question:** How are media types and extensions stored: a node for each type with the files as its members, or the type as a label on an edge that leads to the file? The migration writes the shape into history.
- **The text assumes:** One node for each type and each extension, with its files as members, as for tags.
- **Details:** [types and extensions question 1](storage-sync-drafts/types-extensions.md)

#### normalized-type-values

- **Question:** Are types and extensions normalized before they are stored, or stored as found?
- **The text assumes:** They are in lowercase. Types have no parameters. Extensions have no dot, and are what follows the last dot.
- **Details:** [types and extensions question 2](storage-sync-drafts/types-extensions.md)

#### import-types

- **Question:** What does an import write for a file: a type, an extension, or both? Does it write an extension when the source names none?
- **The text assumes:** Always a type. An extension only if the source names one that agrees. A reused node gets only what it lacks entirely.
- **Details:** [types and extensions question 3](storage-sync-drafts/types-extensions.md)

#### migration-typing

- **Question:** Does the import of the owner's graph inspect every file and write its type? If it doesn't, 25,542 files have no type, and a device without the content can't tell what they are.
- **The text assumes:** Yes, in the import's own change. Until then, imports on node-file graphs write no types.
- **Details:** [types and extensions question 4](storage-sync-drafts/types-extensions.md)

#### import-type-source

- **Question:** If a file's content, its `Content-Type` and the extension in its name disagree, which one decides the type?
- **The text assumes:** The content decides. `Content-Type` is used only when the content gives a generic type. An extension that disagrees is not written.
- **Details:** [types and extensions question 6](storage-sync-drafts/types-extensions.md)

#### import-text-data

- **Question:** Does the migration give plain text a type? Most of it is bookmarks and descriptions, and new ones written by hand get no type.
- **The text assumes:** Yes, like any other data, as `text/plain`.
- **Details:** [types and extensions question 5](storage-sync-drafts/types-extensions.md)

#### reuse-by-hash

- **Question:** Which existing node may an import reuse if it has the same content? The owner's tentative answer is a node with a matching media type. It is to be asked again after the type questions. A type corrected by hand no longer matches, so each later import of that file would make a new node.
- **The text assumes:** Only a node with the same hash and the type that the import detects, and never one in conflict. The smallest id wins. Node-file graphs keep `@file-hashes`.
- **Details:** [review question 7](storage-sync-drafts/review-findings-questions.md)

#### import-creation-times

- **Question:** A node can have several times in the date tree. Does the import write only the earliest as its creation time, or all of them? If it writes all, what do the others do to its modification time, and how are times finer than a millisecond converted?
- **The text assumes:** The creation time is the earliest one, which is decided. The formula in Merge semantics counts every time field for the modification time, so the latest would become it if all were written. Nothing about whether the others are written, or the conversion.
- **Details:** [decision log, T8 under Clocks and times](storage-sync-decisions.md#clocks-and-times-batch-4-and-the-date-tree-redesign)

#### hierarchy-label-edits

- **Question:** May users edit the hard-coded plain labels that spell the names of system nodes? Do the import and constructions use them, rather than a twin, for an edge with the same text?
- **The text assumes:** Data writes to system nodes with fixed ids are refused, and ensure writes never overwrite. A text's id never changes its text. The import and constructions use the hard-coded label.
- **Details:** [review question 11](storage-sync-drafts/review-findings-questions.md)

#### nfc-url-labels

- **New:** Suggest 3
- **Question:** Is it acceptable that the rest of a URL is normalized to NFC, so a URL with other raw characters is stored changed? The migration writes it, and nobody has counted such URLs in the owner's graph. It is part of review question 10.
- **The text assumes:** It is accepted, and such URLs are counted at the migration.
- **Details:** [review question 10](storage-sync-drafts/review-findings-questions.md)

#### url-splitting

- **New:** Suggest 3
- **Question:** How exactly is a URL split into its domain and the rest? Examples are an empty path or one that is only `/`, the slash before the path, a user name, and a query without a path. The migration writes the result as label texts.
- **The text assumes:** The rest starts after the slash, as in the example. Nothing about the other cases.
- **Details:** [URL imports: `@import-urls` shape](storage-sync-decisions.md)

#### converted-tree-remnants

- **New:** Suggest 3
- **Question:** What does the import keep of a year, month or day node that also has other edges or data, or of anything else under `import-dates` or `file-hashes` that `ge` didn't write? The date tree drafts keep it under `import-dates`, which the owner removes completely.
- **The text assumes:** nothing
- **Details:** [date tree drafts: Opus, section 8](storage-sync-drafts/datetree-opus.md) and [Fable, section 6](storage-sync-drafts/datetree-fable.md)

### Can change at any time, but not chosen

These can change at any time, without a format change or a migration, so agents may decide them under the conditions in Choices made by agents. These have no recommendation or design yet, came up while this document was written, or need the owner because they would replace an earlier decision.

#### idempotence-requirement

- **Question:** Must applying an action twice have the same effect as applying it once? The reason was that operations were applied again after an upgrade, which no longer happens. That actions don't depend on their order stays in any case.
- **The text assumes:** nothing. There is no recommendation, and only order independence is required. The list of what was open before this document was written didn't place this question in a group. It affects the text, not the format, so it isn't needed before the freeze.
- **Details:** [decision log, 6.5 under Blobs and evolution](storage-sync-decisions.md#blobs-and-evolution-batch-6)

#### old-id-retirement-after-crash

- **New:** Suggest 4
- **Question:** A device that lost own operations takes a new id and then retires its old id. How does it remember to do this if it crashes between the two? Otherwise the old id stays live and holds back blob collection and trimming.
- **The text assumes:** The order, but no state that survives a crash.
- **Details:** [decision log, the operation log](storage-sync-decisions.md) and [operation log question 2](storage-sync-drafts/oplog-v2.md)

#### merge-configuration-crash

- **New:** Suggest 4
- **Question:** A merge changes the graph id in the database and the remote in the configuration file, which can't be one transaction. What order are they written in, and how does a device recover if it crashes between them? Until then, it may look for the target's graph at the old remote and find no key records.
- **The text assumes:** Both changes belong to the local step. The recovery from a crash between them is missing.
- **Details:** [operation log, merging graphs, step 2](storage-sync-drafts/oplog-v2.md)

#### node-times-table

- **New:** Suggest 4
- **Question:** What is the table that caches node creation and modification times? The design requires it and snapshots carry its values, but no source defines its name, columns or indexes. The date-tree drafts cache times for tags instead, which was decided against. What indexes its later searches by date need is also open.
- **The text assumes:** `node_time`, one row per node, with the wall and counter of both times, all nullable, and no search indexes.
- **Details:** [compaction, what a snapshot holds](storage-sync-drafts/compaction-v2.md)

#### op-clock-columns

- **New:** Suggest 4
- **Question:** What do `op.hlc_wall` and `op.hlc_counter` hold for an invalid operation kept in a full log, or a backfilled operation of an unknown format version, if it has no timestamp that the reader can read? The current schema requires both columns.
- **The text assumes:** The source's `NOT NULL` columns, with the missing case stated. Invalid operations have NULL group columns.
- **Details:** [operation log, schema](storage-sync-drafts/oplog-v2.md)

#### new-identity-notice

- **New:** Suggest 4
- **Question:** When a copy takes a new identity, does the user get a notice, and what kind is it? A review question assumes one exists. The design renamed `copy detected` to `copy diverged`, but that name covers another case, where two operations have one `(device, seq)`. The new-identity case was left without a kind.
- **The text assumes:** `copy diverged` only for different operations under one seq. No notice for a new identity because of a copy.
- **Details:** [operation log, schema](storage-sync-drafts/oplog-v2.md) and [review question 16](storage-sync-drafts/review-findings-questions.md)

#### invalid-count-after-replay

- **New:** Suggest 4
- **Question:** Does a rebuild that applies invalid operations again add them to `invalid_ops` and to the notices again?
- **The text assumes:** nothing
- **Details:** [operation log, rebuilding](storage-sync-drafts/oplog-v2.md)

#### label-text-wait-spelling

- **New:** Suggest 4
- **Question:** How does a user ask a query to download missing label texts and wait for them? The option is decided, but its spelling isn't, and no source recommends one.
- **The text assumes:** nothing
- **Details:** [Typing and matching labels](storage-sync-decisions.md)

#### label-listing-details

- **New:** Suggest 4
- **Question:** In what order are labels listed, and does `ge` mark a label whose name is in conflict? The app shows a badge for it.
- **The text assumes:** Labels are sorted by shown text, then by label id and target id, with labels that have no text last. `ge` writes a label whose name is in conflict with its id, and adds a note.
- **Details:** [labels (Fable) v2, section 4.4](storage-sync-drafts/labels-fable-v2.md), [labels (Fable) v3, section 1.2](storage-sync-drafts/labels-fable-v3.md), [labels (Opus) v2, section 8](storage-sync-drafts/labels-opus-v2.md), and [conflicts (Opus), section 6](storage-sync-drafts/conflicts-opus.md)

#### naming-a-stub

- **New:** Suggest 4
- **Question:** How does a user name a stub itself, when its typed id means its survivor? `mg` must accept it to finish a merge. A user must also be able to reach a stub's data, for example to resolve a conflict, and a typed id in a path that walks to it also means the survivor.
- **The text assumes:** In `mg`, a stub's id means the stub if another argument is its survivor or a candidate. Nothing for other commands.
- **Details:** [Commands that rearrange facts](storage-sync-decisions.md)

#### node-file-url-imports

- **New:** Suggest 4
- **Question:** On node-file graphs, a URL import is a change of its own and stays if its command fails. Does that change too, until the migration? The owner's answers don't say.
- **The text assumes:** nothing
- **Details:** [URL imports: U2](storage-sync-decisions.md)

#### sd-output

- **New:** Suggest 4
- **Question:** When `sd` resolves a conflict, does it print each content that it replaced? It replaces every current version, including one that arrived after the user last listed them.
- **The text assumes:** yes, as both conflict drafts recommended for the command that `sd` replaced. The exact output is not specified.
- **Details:** [conflicts (Opus), section 4.3](storage-sync-drafts/conflicts-opus.md) and [conflicts (Fable), section 4.5](storage-sync-drafts/conflicts-fable.md)

#### url-reuse-opt-in

- **Note:** No recommendation
- **Question:** How does a user ask `ge` to reuse the node of an earlier URL import without downloading it again? Only the spelling is open.
- **The text assumes:** nothing
- **Details:** [URL imports: U3](storage-sync-decisions.md)

#### pinning-commands

- **Note:** No design
- **Question:** What commands does `ge` have for pinning blobs, and what controls does the app have? They still have to be designed. Only calls in GraphKit exist.
- **The text assumes:** nothing
- **Details:** [decision log, 6.10 under Blobs and evolution](storage-sync-decisions.md#blobs-and-evolution-batch-6)

#### build-order

- **New:** Suggest 4
- **Question:** In what order is the work built? The sources give constraints, such as building the format changes together, but no order for all the work.
- **The text assumes:** Only the constraints that the sources give.
- **Details:** [implementation plan rows of the spec audit](storage-sync-drafts/spec-audit.md)

#### snapshot-builders

- **New:** 4, but it needs the owner, since it would replace an earlier decision
- **Question:** Which devices build snapshots? The owner decided that iOS builds them in a background task, before full logs existed, and the decision log now marks that as contested.
- **The text assumes:** Only a device whose full log is complete builds snapshots, iOS included. This is not the recommendation, which also lets other devices build when no device that is neither retired nor paused keeps the full log. A status does not say whether a device is paused. Under the text, a graph where no device has a complete log gets no new snapshots. Under the recommendation, a builder with an incomplete log starts from what it built last, otherwise from the newest usable snapshot that passes its checks, or else empty. It takes the operations above that from listed segments, and measures by their listed sizes.
- **Details:** [compaction question 5](storage-sync-drafts/compaction-v2.md)

### Reserved for the owner

These could change at any time too, but the owner has said they want to think about them.

#### star-for-member

- **Question:** Should `*` become the spelling that creates or names a child as a member? Both `*` and `.` stay for now.
- **The text assumes:** Both spellings stay, and only `.` constructs a member.
- **Details:** [decision log, System labels and system nodes](storage-sync-decisions.md#system-labels-and-system-nodes)

#### hierarchy-shape

- **Question:** What should the hierarchy of system nodes look like once the parts that carry meaning are designed?
- **The text assumes:** Today's shape: `system-nodes` links directly to each system node, apart from two nested cases.
- **Details:** [decision log, System labels and system nodes](storage-sync-decisions.md#system-labels-and-system-nodes)

#### hierarchy-root-token

- **Question:** Which token does `ge` use for the root of the hierarchy of system nodes? It must not read as the start of an id, a label or the current node.
- **The text assumes:** nothing; system nodes are written by their ids until it is chosen
- **Details:** [review question 20](storage-sync-drafts/review-findings-questions.md)

## Choices made by agents

**The owner decided none of these** and can come back to any of them. Agents may choose only what can change at any time (the owner's permission is in the [decision log](storage-sync-decisions.md#agent-choices)). An agent's choice is never recorded as the owner's, and it doesn't become the owner's because time has passed. Anything the owner has said they want to think about, or that has no recommendation, stays open.

An ordinary edge or data version that a command writes does not by itself rule out a choice. A choice is ruled out, and the item goes to the owner, usually in an earlier group, if changing it later would mean rewriting stored data or reading it differently, if devices must agree on it, if it could lose data, if it would be written by the migration, or if it would replace a decision of the owner's. These six choices depend on reading the condition that way: `mg-discarded-types`, `types-after-data-changes`, `split-without-conflict`, `split-and-deletions`, `version-order` and `type-detection-on-two-platforms`.

### lone-deletion-versions

- **Chosen:** A deletion that is a node's only current version stays in the local tables and in snapshots. No device drops it on its own. This choice only covers what is kept. When a deletion version is written is the open question `deletion-leaves-a-mark`.
- **Instead of:**
  - *Let each device drop a lone deletion once every device's published version vector covers it.* This saves one small row for each node whose data was deleted (for each deleted node, if `deletion-leaves-a-mark` is accepted as recommended). It isn't safe as a local step, although the draft calls it one. Devices drop at different times. Suppose B has dropped deletion `d` and A has not. B writes a new version `v`, and can no longer list `d` in its replaces list. A then holds `d` and `v` and shows a conflict, while B holds only `v`, and nothing makes them agree again. Snapshots built at one version vector would differ too. It would also drop the mark that makes a node which survived its deletion findable.
  - *Remove them with ordinary operations.* A change could list the tags of lone deletions, once every device that isn't retired has published a version vector that covers them. Every device would then drop the same rows. But it adds operations to the history for good, to save small local rows, and it still removes the mark.
  - *Let a deletion only kill versions and leave no row.* A concurrent edit would then win silently, against the decided rule that deleting against an edit is a conflict. So this isn't a real alternative.
- **Why:** Keeping them needs no rule at all. Every device that has applied the same operations then has the same current versions. The cost is under 100 bytes a row, so 10,000 deleted nodes take under 1 MB (the draft's estimate).
- **To change it later:** Keeping the rows changes no stored operation, so a later program can still decide to remove them. The method with ordinary operations, above, needs no format change or migration. Version 1 already defines removals that kill data versions, and every device would apply them alike. Dropping rows locally would need a new rule that makes all devices agree first, so it should not be added as a local policy.
- **Details:** [conflicts (opus), section 10, question 13](storage-sync-drafts/conflicts-opus.md), [review question 8](storage-sync-drafts/review-findings-questions.md)

### full-log-setting

- **Chosen:** `meta.full_log` is 0 or 1, set with `ge sync full-log <dir> on|off` or a switch on the sync page. Turning it on first shows the download size. Turning it off asks for confirmation and warns if this is the last complete full log. Whether it then deletes the history is open (`full-log-off-deletes`).
- **Instead of:** (b) the same, except that turning it off deletes nothing and a second command, `ge sync forget-history`, deletes the history. That makes deletion separate, but adds another command and a state, off but still holding history, that a status can't show. (c) The setting as an option of `status` or `add`. That needs no new command, but makes the setting harder to find.
- **Why:** One setting with one command and one switch is the simplest.
- **To change it later:** Change the command, the app or the handling of the local setting, and migrate the local key if its name changes. Neither operations nor objects change. Turning the setting on again downloads the history the remote still holds. Deleted rows don't come back any other way.
- **Details:** [operation log question 1](storage-sync-drafts/oplog-v2.md)

### backup-check

- **Chosen:** `ge sync verify-backup <dir> <backup>` checks exports, and copies of the remote if their keys are held. It compares them with the heads in the devices' statuses and reports missing ranges. `--from` reads exports only.
- **Instead of:** (a) No check, which needs no new command. The documentation tells the owner to run a copy twice, and a hole in it may be found only once the copy is needed. (c) The check, with `--from` reading copies of the remote too. Restores then need no separate copying tool, but need a second input format and another way to read envelopes.
- **Why:** Copying a remote during compaction can miss operations. Found early, such a hole can still be repaired, but after a loss it may not be. This outweighs having one command fewer. A copy of the remote can already be copied back, so a second input format for restores isn't needed.
- **To change it later:** Add, remove or extend a command that only reads. No backup, object, operation or local schema changes. Existing backups can be checked by a later version, and `--from` can read copies of the remote later.
- **Details:** [operation log question 6](storage-sync-drafts/oplog-v2.md)

### rebuild-local-graph

- **Chosen:** `ge sync rebuild <dir>` also works on a local graph. It replays the log and runs no engine afterwards. Running the command again restarts a replay that was interrupted.
- **Instead of:** A separate `ge log rebuild` command, which separates local recovery from sync but adds another set of commands for recovery. Or no rebuild of local graphs in version 1, which needs less code. Their owner would then need a backup, or would have to sync a graph to repair its tables.
- **Why:** Local graphs have a complete log by design, so the existing command and replay apply to them. Restarting the command is enough, so nothing has to run in the background. This choice doesn't cover making a new graph from an export, the other half of the question. That half stays open, because it could lose data.
- **To change it later:** Change where the command is and how the interrupted replay restarts. The log and the tables it produces stay the same, so no migration is needed.
- **Details:** [operation log question 7](storage-sync-drafts/oplog-v2.md)

### large-change-confirmation

- **Chosen:** Version 1 has no general confirmation and no size limit for a change. Only `mg` keeps its own confirmation.
- **Instead of:** A confirmation above a size, for example 256 MiB, with `--yes`. It warns about large changes, but needs a threshold and a way to roll back, ask, and run the command again. Or a hard cap, which limits how much work a device must do for one change but refuses legitimate imports.
- **Why:** The owner's whole graph is about 24 MB of operations, so no ordinary command on it comes near the proposed size. It isn't worth the extra steps and threshold.
- **To change it later:** Add a check in the clients. Stored operations and how readers apply groups stay the same.
- **Details:** [groups question 5](storage-sync-drafts/groups-v2.md)

### ios-large-groups

- **Chosen:** The iOS engine may try a group of any size in any session. If it is interrupted, the transaction rolls back and the engine starts again from the beginning in a later session.
- **Instead of:** The recommendation, which is to apply groups above 16 MiB only in the foreground or in a `BGProcessingTask`. It avoids repeated failures in short sessions, but needs a threshold, checks of the session and a rule for groups that failed before. The threshold is based on a guess, since iOS hasn't been measured.
- **Why:** Repeating the transaction is already safe. The app in the foreground can apply a group that doesn't fit in a background session. Large groups are rare, so the simpler rule's extra work and battery use are acceptable. Meanwhile, the writing device's later changes wait on this device. Under the recommendation they would also wait for a foreground or processing session.
- **To change it later:** Add a local rule to schedule large groups once iOS has been measured. Interrupted attempts leave nothing behind, so there is no state to migrate.
- **Details:** [groups question 6](storage-sync-drafts/groups-v2.md)

### long-write-lock

- **Chosen:** A process holds `<graph>/long-write.lock` exclusively during long writes. Waiting writers use it to tell large changes from ordinary contention. The choice also covers three companions that the combined proposal chose with the lock file: every connection sets `journal_size_limit` to 64 MiB, the engine checks for free space before it applies a group, and a program that runs the engine reads through a second connection.
- **Instead of:** (1) Retrying `BEGIN IMMEDIATE` with no lock file. That is the simplest to build and to maintain. But SQLite's busy handler polls, a writer that waits can't tell a large change from a bug, and the status can't say that a large change is being written. (2) A `sync_state.applying` row with the device and size. It gives details, but covers only the engine's writes and stays after a crash until the engine starts again. (3) For the companions: leaving the WAL at its largest size after a long transaction, letting a group fail partway when the disk fills, and reading through the engine's own connection, which blocks reads while a large change is applied.
- **Why:** The atomic groups design base (`groups-design-base`), although not confirmed, has large writes announced to the writers that wait for them, which rules out the simplest option. The lock file covers writers of all kinds and has no state that needs repair after a crash. Waiters are woken when the lock is released, so they don't poll. The companions are local and cheap, and each removes a way in which a long transaction would hurt the device.
- **To change it later:** Change how programs on a device coordinate, and upgrade these programs together. The companions are settings and checks of one device and can change with any release. The lock file holds no data, and nothing else depends on it, so this needs no database migration or format change.
- **Details:** [groups question 4](storage-sync-drafts/groups-v2.md)

### blocked-writers-wait

- **Chosen:** After the 5-second timeout, writers show one message and wait for a large write, and the user can interrupt the wait. Without a long write, they still fail with "database is locked".
- **Instead of:** (1) Failing with a readable message. This never blocks a script, but a person has to try again and a script may stop partway. (2) Waiting for a limited time and then failing. This limits the wait, but needs another limit and can still fail during a legitimate write. (3) Waiting on the database itself, with no lock file (see `long-write-lock`). (4) Showing the device and the size, which needs extra state.
- **Why:** Large writes end by themselves, and the user can interrupt the wait. A script that must not wait can set its own limit. One message needs no state that can become out of date. Ordinary lock errors still show quickly that a transaction took too long by mistake.
- **To change it later:** Change the clients. Neither stored data nor the other devices are involved.
- **Details:** [groups question 4](storage-sync-drafts/groups-v2.md)

### tombstone-pruning

- **Chosen:** Version 1 doesn't prune tombstones. The text states which ones a later program may safely delete.
- **Instead of:** The recommendation, which is to prune them now with the given SQL. The table then holds only those that still matter, but both implementations need this code and its exception for own operations that aren't announced.
- **Why:** Keeping them is always correct, and it needs no cleanup code. The draft estimates about 11,000 extra rows a year on its reference workload, not measured again here. Devices that start from a snapshot lack covered tombstones under either option, so this choice doesn't affect what version 1 must handle. State comparisons already ignore them.
- **To change it later:** Add the stated SQL as local cleanup outside maintenance. Programs with and without it can be mixed. Operations, snapshots and the local schema don't change.
- **Details:** [compaction question 8](storage-sync-drafts/compaction-v2.md)

### blob-size-limit

- **Chosen:** Both writers refuse content above 4 GiB (4,294,967,296 bytes) before storing it, with the code `blob-too-large`. Readers have no such limit. Each blob is uploaded in one request.
- **Instead of:** Multipart uploads in version 1, which would accept larger files. They need different requests for each provider, a way to handle and delete unfinished parts, and rules for their ETags.
- **Why:** One limit is much simpler, and the review says that none of the owner's files are near it. Local graphs need it too, since they can be synced later. The envelope of the largest blob is about 4.06 GiB: 4 GiB of content, 64 MiB of padding and about 1 MiB of chunk tags. This is below R2's limit of 5 GiB for one request, as given in the review. Azure's limit wasn't checked, and has to be before Azure is used.
- **To change it later:** Add multipart uploads, or chunked data, and raise the writers' limit. With multipart uploads, the finished objects look the same to readers, so no existing blob changes. Chunked data has its own question (see `chunked-data-later`). Lowering the limit for another provider doesn't change existing blobs, but any above its limit can't be uploaded there.
- **Details:** [review question 14](storage-sync-drafts/review-findings-questions.md)

### snapshot-cadence

- **Chosen:** An engine that can build checks at most once a day. A snapshot is due when there is none it can use and the log holds at least 1 MiB, or when the log above the newest usable snapshot is at least 1 MiB and at least a quarter of that snapshot's size.
- **Instead of:** A weekly build. It's easier to explain, but any week with a change uploads the whole snapshot again (an estimated 1.2 GB a year on the owner's graph), and an import or a union waits up to a week. Either option could add a check right after a graph's first upload. A new device would then rarely apply the whole import as one change, at the cost of one more trigger.
- **Why:** One ratio limits both the upload cost and what a new device replays. Builds follow growth, so a large import or union makes one due at the next check. The extra check after the first upload saves work only once per graph, so it is left out.
- **To change it later:** Change the engine's check. Devices can use different schedules, because a snapshot is derived data and readers don't depend on when it was built. No format change or migration.
- **Details:** [compaction question 3](storage-sync-drafts/compaction-v2.md)

### snapshot-shape

- **Chosen:** A manifest and parts of at most 4 MiB each, without compression.
- **Instead of:** One object. It needs no manifest, part names or rule for a missing part, but a reader must hold it all in memory (about 24 MB for the owner's graph, more while decoding, and growing) or decode it as a stream, and an interrupted download starts again. Compression with zlib. It would roughly halve the download (6.0 MB became 3.3 MB on the reference graph) but adds a codec to the format and the shared vectors, and it can be combined with either shape.
- **Why:** One object is the simpler format, but it needs either a lot of memory on iOS or a streaming decoder, which would be the only one in the system. With parts, the decoder that reads whole items is enough, loads fit in short transactions, and a retry reuses the parts already uploaded. Compression only saves download time.
- **To change it later:** Write the new shape under `snapshots/v2/` and keep reading v1 for a while. Older readers never list v2, and they replay more of the log if v1 snapshots stop being built. A different shape can also take new envelope kind numbers. Snapshots can always be built again from the log, so nothing migrates.
- **Details:** [compaction question 4](storage-sync-drafts/compaction-v2.md)

### compaction-fan-in

- **Chosen:** A fan-in of 16: blocks of 16, 256, 4,096 seqs and so on. Uploads are cut at the block boundaries. (The 4 MiB cap is a separate, open question.)
- **Instead of:** A fan-in of 64. In the draft's comparison (64 with a 16 MiB cap), it needs about a quarter as many merge uploads (1,573 against 6,785 a year). But it leaves more objects (322 against 145 after a year), and catching up after a week takes about twice as many requests (104 against 54). 64 with a 4 MiB cap was not measured.
- **Why:** The rules are the same for either number. Compaction exists to make catching up cheap, and 16 does that better. Both fit in the free tier.
- **To change it later:** Change the number. Compactors with different fan-ins work side by side, because deleting depends on spans and forms, not on levels. Log exports may use the same block boundaries, but readers accept any segment files, and later files can use other boundaries. No format change or migration.
- **Details:** [compaction question 6](storage-sync-drafts/compaction-v2.md), the fan-in only

### join-before-key

- **Chosen:** `ge sync join`, with or without `--merge`, refuses with `key-not-here` before it changes anything if this device has no key that opens a key record.
- **Instead of:** Creating the store (or switching the graph, with `--merge`) and waiting with `key needed` until the key arrives. The user wouldn't have to retry. But a mistyped graph id, or iCloud Keychain being off, could leave an empty store that never syncs. A merge could leave a graph switched to a remote that it can't read.
- **Why:** Nothing is left half done, and the command fails with the reason. Only the check is needed.
- **To change it later:** Change the two commands to wait. Waiting for a key is something engines already do, and nothing about the choice is stored. No format change or migration.
- **Details:** [encryption question 6](storage-sync-drafts/encryption-v2.md)

### key-code-prompt

- **Chosen:** When the app enables sync, it offers once to show the key code to save it outside iCloud, and says what losing every copy costs. The owner can skip it, and the code stays in settings. `ge sync add` says that the app can show the code, because the CLI never sees a key.
- **Instead of:** No prompt, only the code in settings. That is one screen and one message less. But the one copy that survives an iCloud Keychain reset depends on the owner finding it, and losing every key loses the content of every blob that no device holds.
- **Why:** The loss can't be undone, the prompt is shown once, and it can be skipped.
- **To change it later:** Change the screen or message. The key code format is permanent either way. No format change or migration.
- **Details:** [encryption question 7](storage-sync-drafts/encryption-v2.md)

### keychain-recheck

- **Chosen:** While an engine lacks a key it needs, it reads its Keychain again at every discovery and whenever the app comes to the foreground. It was settled without the owner in the combined design.
- **Instead of:** Reading the Keychain only at the times it finds the keys anyway: at start, at each occasional format check, and when an object names a key it can't read with. That reads the Keychain less often. But an engine with no held key fetches nothing, so a key that iCloud Keychain delivers could wait until the next start or format check.
- **Why:** Reading the Keychain is local and makes no request, and a device that needs a key starts syncing soon after the key arrives.
- **To change it later:** Change when the engine reads the Keychain. Nothing is stored and devices need not agree, so it needs no format change or migration.
- **Details:** [decision log, Encryption](storage-sync-decisions.md#encryption), [encryption, Keys on devices](storage-sync-drafts/encryption-v2.md#keys-on-devices-new-paragraphs-in-sync-configuration)

### forget-keys-action

- **Chosen:** Version 1 has no action that deletes a graph's keys on every device.
- **Instead of:** A "Forget this graph's keys on every device" action. It could clean up the keys of a graph the owner no longer wants. But it would be the one way to lose every key with a click, and it would need warnings. Version 1 has no command that deletes a graph for good, so nothing else needs it.
- **Why:** Key items cost nothing to keep, and nothing in version 1 needs to delete them.
- **To change it later:** Add the action. It only deletes Keychain items, so it needs no format change or migration.
- **Details:** [encryption question 9](storage-sync-drafts/encryption-v2.md)

### retire-force-needs-bucket

- **Chosen:** `ge sync retire --force` skips uploading, but not the status write. If the status can't be written as retired, the command refuses, and the device is not retired. It names `ge sync pause` and retiring the device from another one.
- **Instead of:**
  - A pending retirement, recorded locally. The engine writes it when it next reaches the bucket, and before any rejoin. That works offline, but adds a stored state and rules for carrying it out later.
  - A local-only retirement. That needs no bucket, but other devices would go on seeing the id as live, perhaps for good, and it would hold back trimming and blob collection.
- **Why:** "Retired" always means that the status says so, on every device, and no new state is needed. `--force` still helps when the upload is blocked or too large but the bucket can be reached. To stop syncing offline, there is `ge sync pause`.
- **To change it later:** Add the pending state, as a local schema change, and the rule that writes it before a rejoin. Statuses stay the same, so there is no format change or migration of stored data.
- **Details:** [review question 12](storage-sync-drafts/review-findings-questions.md)

### full-log-warning-age

- **Chosen:** Another device's complete log stops counting as a safe copy when its status was written more than 30 days ago. If only such devices keep one, the warning names the one that synced most recently and when. This device counts by its own state.
- **Instead of:** No age limit, showing the "last synced" date and letting the owner judge. That is one constant and one message less. But a Mac that died without being retired would stop the warning for good, although the only full history may be gone.
- **Why:** Nothing brings back lost history that no device, export or copy holds, and this warning is the only guard against losing it. Two lines of logic close the likeliest way to miss it. A device that is only switched off gives a correct, if early, reminder.
- **To change it later:** Change the constant or remove the condition. It's checked when the warning is shown, from data that is kept anyway. No format change or migration. (The full-log element in the status is a separate open question.)
- **Details:** [review question 15](storage-sync-drafts/review-findings-questions.md)

### former-device-ids

- **Chosen:** A database keeps no list of the device ids it used to hold. The device list shows an old id like any other silent device, and the user retires it by hand. (The drafts recommend the first alternative.)
- **Instead of:**
  - Keep a local list of former ids, mark them "formerly this device" in the device list, and offer to retire the old id when a new identity is taken. It helps when there is no other copy. But when there is one, the mark and the offer point at the original device's live id, on the copy. Only the user knows which case it is.
  - Retire the old id automatically. That would retire the original device whenever a copy takes a new identity, and the original would have to rejoin under yet another id.
- **Why:** It needs no stored list and no display rule, and it never points the user at a live device's id as though it were this device's old one. An old id shows the device's name, its short id and an old "last synced" date, which are enough to recognize it. An unused id costs one status read per discovery. It also holds back trimming, which is off in version 1, and blob collection, which isn't built yet.
- **To change it later:** Add a local list that records ids from then on, and the mark. Ids from before are still recognizable by name and date. This would be a local schema change; stored objects and other devices don't change.
- **Details:** [review question 16](storage-sync-drafts/review-findings-questions.md)

### typing-system-labels

- **Chosen:** A typed text in a label position finds a system label only through its index entry. The names in the hierarchy play no part.
- **Instead of:** The names in the hierarchy as well, or instead. They would find a system label even without its entry, but with a second lookup rule for the same texts. With both, a removed entry would have no effect.
- **Why:** The decided rule for a bare text already says "only through an index entry". Every program ensures the entries, keyed by the same texts, so a second rule would add nothing. It is the simplest finished rule.
- **To change it later:** Change only the lookup in the CLI. The edges store label ids, and the hierarchy and the entries both stay, so nothing stored needs to change.
- **Details:** [label index, sections 4 and 5](storage-sync-drafts/label-index-opus.md) and [label types, question 4](storage-sync-drafts/label-types-v2.md)

### system-node-spelling

- **Chosen:** One token for the root of the hierarchy, then an ordinary path, such as `R/labels/author/@S`. The token itself is left open (`hierarchy-root-token`).
- **Instead of:** (a) Only ids: nothing in the parser, but a 12-character id in every indexing command. (b) Names after `@`: shorter, but a name can be the start of an id or a whole id, so the parser needs a table and an exception. (c) A separate sign for names: no collision, but the same table and another sign.
- **Why:** It needs one token and no table of names. Names come from the hierarchy's own edges, so the paths follow it if it is reorganized.
- **To change it later:** Change only the parser and completion. No path is stored, so neither the format nor any graph changes. Saved scripts would need the new spelling.
- **Details:** [review question 20](storage-sync-drafts/review-findings-questions.md)

### mg-discarded-types

- **Chosen:** `mg` moves type and extension edges like any other. With `--keep`, its warning says that the types of the discarded data stay on the survivor.
- **Instead of:** Leave the types of the discarded data behind: the survivor doesn't get a wrong type, but `mg` gets a rule for the type tree, the only one of its kind.
- **Why:** It has no special case. Readers already show what the content is when it is on the device, and the user can remove a wrong type.
- **To change it later:** Change only what `mg` writes from then on. These are ordinary edges, so the format stays. Wrong types from earlier merges stay until someone corrects them, as they do now, and need no migration.
- **Details:** [types and extensions question 7](storage-sync-drafts/types-extensions.md)

### types-after-data-changes

- **Chosen:** Only imports write types. `sd`, `swd`, `vi` and resolving a conflict leave a node's types as they are.
- **Instead of:** Let `sd p` and `swd p` carry the types: they stay right after those commands, but both commands need a rule for the type tree, and types set by hand move too. Inspect the data after each write: also covers `vi`, but either replaces types set by hand or leaves the old type in place.
- **Why:** It has no exceptions, and display is right wherever the content is local. A device without the content shows a wrong type until the user corrects it.
- **To change it later:** Change only what these commands write from then on. The types are ordinary edges and need no format change. Wrong types that are there already need no migration: readers handle them, and the user can correct them.
- **Details:** [types and extensions question 9](storage-sync-drafts/types-extensions.md)

### choosing-among-types

- **Chosen:** Each program uses the first type that it can show, in its own order of preference, then in code point order. No preferred type is stored.
- **Instead of:** Store a preferred mark as another edge: every program would make the same choice, but there would be one more thing to set, keep up to date and resolve.
- **Why:** It stores nothing, and programs can show different kinds of data anyway.
- **To change it later:** Change only how programs read types. A mark can be added later as ordinary edges. It needs no format change or migration, since a node without a mark uses this rule.
- **Details:** [types and extensions question 8](storage-sync-drafts/types-extensions.md)

### type-detection-on-two-platforms

- **Chosen:** `ge` and the app share no table of aliases for types. This has no effect until the app can import something.
- **Instead of:** A shared table of aliases that both programs use before they store a type: one name for each kind of file, but a table to keep up to date in two programs.
- **Why:** The app imports nothing, so a table would do nothing yet.
- **To change it later:** Add the table before the app gets imports. Nothing stored differs until then, so there is no format change or migration. Bring this up again before building imports in the app: after that, stored names may differ.
- **Details:** [types and extensions question 10](storage-sync-drafts/types-extensions.md)

### split-without-conflict

- **Chosen:** On a node whose data is not in conflict, `split` makes one new node with the same data, if any, and copies of all the node's edges.
- **Instead of:** Remove this use until unmerging is designed. `split` would need two contents, and there would be no way to undo a merge by hand. The owner decided that `split` works here, so only the owner can remove it. Make a new node without copies of the edges: fewer edges to remove, but the user must add those that belong to it.
- **Why:** The decision says that `split` works without a conflict, as the undo of a merge, but not what it does. This gives it the same meaning as on a conflict, and loses nothing.
- **To change it later:** Change only what the command writes from then on. Its writes are ordinary adds, so nodes that were already split stay valid, and nothing is migrated.
- **Details:** [review question 18](storage-sync-drafts/review-findings-questions.md)

### split-and-deletions

- **Chosen:** `split` never gives a deletion its own node, and never keeps it by default. `split ^deleted` is refused. If only one content is not a deletion, `split` fails with `nothing-to-split`, and suggests `sd`.
- **Instead of:** If there is only one content, treat `split` as keeping it: no error, but it silently chooses the edit over the deletion. Let the node keep the deletion if it is the oldest or is named: this follows "keeps the oldest version" literally, but empties the node the user is at, and moves its content to another.
- **Why:** A node for a deletion would be an empty copy. Refusing leaves the choice to the user and loses nothing.
- **To change it later:** Change only the check in the command. It can be relaxed at any time. Nothing stored depends on it.
- **Details:** [Opus, section 4.4](storage-sync-drafts/conflicts-opus.md) and [Fable, section 4.6](storage-sync-drafts/conflicts-fable.md)

### version-names

- **Chosen:** `ge` prints 6 hex digits, and more if needed to tell the node's contents apart. It accepts any unique prefix of at least one digit, in upper or lower case.
- **Instead of:** Print 8 digits and require at least 4: printed names are less likely to become ambiguous, but they are longer, and there is a minimum to remember. Always print 6: simpler, but it could print a name that can't be typed back.
- **Why:** The decided examples have 6 digits. Contents are compared only within one node, so a longer name or a minimum isn't needed. A prefix that becomes ambiguous fails and changes nothing.
- **To change it later:** Change only what `ge` prints and accepts. Names are never stored. Longer names still work, and a minimum could break saved scripts that use shorter ones.
- **Details:** [Opus, section 3](storage-sync-drafts/conflicts-opus.md) and [Fable, section 4.1](storage-sync-drafts/conflicts-fable.md)

### version-order

- **Chosen:** Contents are in order of their earliest version: by its operation's timestamp, then by its seq and index. This is also used for imported versions, although their times are unknown. How to show such a time is open (`imported-version-times`).
- **Instead of:** Put imported versions first, or last: this treats unknown times alike, but needs the missing mark on their rows. Order by the content's hash if versions have the same time: this needs no seq, but the deletion needs a rule of its own.
- **Why:** Every device has these fields for every version, snapshots included, so the order is total and the same everywhere.
- **To change it later:** Change only the sort, and the content that `split` keeps when none is named. The order isn't stored. Nodes that were already split stay as they are.
- **Details:** [review question 18](storage-sync-drafts/review-findings-questions.md)

### listing-markers

- **Chosen:** `ls` shows `(data in conflict)`, and `(merged, has new changes)` for a reappeared stub. The note for missing label texts is one line on stderr, with their count and a code.
- **Instead of:** Short marks such as `!data` and `!merged`: shorter lines, but users must learn them. A note that lists the ids of the labels: easier to find them, but long for many labels, and the listing already shows the ids.
- **Why:** They are readable without an explanation. The owner decided that there are markers and notes, but not their text.
- **To change it later:** Change only the output text. It is not stored. Scripts that read it would need changes.
- **Details:** [Opus, section 4.5](storage-sync-drafts/conflicts-opus.md), [Fable, section 4.8](storage-sync-drafts/conflicts-fable.md), and [Fable on labels, section 1.2](storage-sync-drafts/labels-fable-v3.md)

### app-conflict-screen

- **Chosen:** The app shows the contents in a section of the node screen, "Conflicting versions", with Keep this version (or Delete the data) and Keep both or all. Nodes in conflict and labels with a name in conflict have badges.
- **Instead of:** A list without previews: less to build, but the user must open each version. Another confirmation before each choice: fewer mistakes, but another step for a choice that is already explicit. A screen that lists every conflict: easier to find them, but the owner decided against such a list.
- **Why:** Both conflict drafts have these rows, actions and badges. This uses the same actions as `ge` and adds no new idea.
- **To change it later:** Change only the app's screens. The actions write the same changes as `ge`.
- **Details:** [Opus, section 5](storage-sync-drafts/conflicts-opus.md) and [Fable, section 5](storage-sync-drafts/conflicts-fable.md)

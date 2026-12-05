# Operations

An **operation** is one entry of the log. It holds an ordered list of **actions**, each of which adds or removes a fact, or sets a node's data. A **change** is a list of actions that every device applies whole (see Changes: The transaction model). Each change is written as one operation (see Changes: One operation per change).

## Encoding

Operations are CBOR (RFC 8949). Version 1 uses only these types **(permanent)**: [OPEN: operation-encoding]

- unsigned integers, byte strings and text strings; [OPEN: operation-encoding]
- arrays, and maps whose keys are unsigned integers; [OPEN: operation-encoding]
- `null`; [OPEN: operation-encoding]
- `true`, as the value of the import flag and nowhere else. [OPEN: import-flag-value]

Encoders use the deterministic encoding of RFC 8949 section 4.2.1: shortest form, definite lengths, and unique map keys in ascending bytewise order of their encodings. Both implementations therefore produce identical bytes for the same operation, and shared test vectors pin this.

Encoders produce only version-1 types and this encoding. A disagreement between implementations then shows up as an error, not as two encodings of one operation.

## Decoding

Decoding has two phases, so that a future version can use types that version 1 does not **(permanent)**. [OPEN: operation-encoding]

1. **Well-formed CBOR.** The bytes must be one CBOR item in the deterministic encoding of RFC 8949 section 4.2.1, of any CBOR type. That means definite lengths, arguments in shortest form, map keys sorted bytewise and unique, valid UTF-8, no trailing bytes, and nesting within the limit below. Bytes that fail this are invalid. [OPEN: operation-encoding] The items that Limits names must also be within the item cap **(permanent for `ops/v1/`)**.
2. **Version and fields.** The reader reads the permanent keys first, and then, if it knows the format version, the other fields. [OPEN: operation-encoding]

**Depth.** An item may be nested at most 16 levels deep. [OPEN: operation-encoding] Depth counts arrays, maps and tags. Map keys and values, array elements and tagged items are one level inside their container, and scalars add no level. So 16 nested arrays around an integer are allowed, and 17 nested arrays are not. A version-1 operation nests five levels.

**Large operations.** A program decodes an operation larger than the item cap one item at a time, each at its depth, from a window of the next bytes, as many as the item cap (see Limits), copied across its stored rows. An item that doesn't end within the window is over the cap. No program reads an item as a stream, and no declared count can reserve more elements than the window has bytes. A large operation is checked in one pass and applied in a second.

**Floats.** Whether a float has a shorter form is decided without converting a NaN, since hardware conversion quiets a signalling NaN. [OPEN: operation-encoding] A NaN has a shorter form when the mantissa bits that the shorter width drops are all zero: 29 bits from float64 to float32, and 13 from float32 to float16. The shorter form keeps its sign and the remaining payload bits. Any other float has a shorter form when it converts to the shorter width and back to the same value.

**The permanent keys.** In every format version, an operation is a map with these three keys: [OPEN: operation-encoding]

| Key | Field | Type |
|---|---|---|
| 0 | format version | uint |
| 1 | device | bytes(16) |
| 2 | seq, in `1 ..< 2^63` | uint |

An operation in which these three cannot be read this way has **no identity**, and the segment that holds it is invalid (see Object storage). This includes bytes that fail phase 1, which have no identity either. An operation of another format version is not read beyond these three keys (see Unknown and invalid operations).

In a version-1 operation, every known field must have the type and meet the conditions stated below, and every field that is not optional must be present. Otherwise the operation is invalid. An action kind must be a uint below 2^63, of any action, known or not. A value under an unknown key may have any type. A map key that is not an unsigned integer, in the operation or in an action, is a key the reader does not know.

## The operation map

Format version 1 **(permanent)**: [OPEN: operation-encoding]

| Key | Field | Type |
|---|---|---|
| 0 | format version: `1` | uint |
| 1 | device | bytes(16) |
| 2 | seq | uint |
| 3 | clock: wall | uint |
| 4 | clock: counter, below 2^32 | uint |
| 5 | actions | array of action |
| 7 | import flag: `true`, or absent [OPEN: import-flag-key] [OPEN: import-flag-value] | `true` |

- An operation with no actions is valid. Writers don't write one.
- Actions apply in array order, so an action may remove a tag that an earlier action of the same operation added.
- No field names a graph (see Identifiers and clocks: Identifiers).
- No field holds a device's name, so a renamed device shows its new name on every version it ever wrote.

## The import flag

The import flag says that the operation's clock counts for no node's times. Those times come only from the time fields of the operation's add-node actions. A node that the operation touches without such a field gets no time from it.

Only the import of node files sets it. `mg` does not.

The operation's timestamp still orders the change, defers it and places it in cuts of the history.

## Actions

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

### Tags and lists of tags

A tag is encoded as `[device (bytes(16)), seq (uint), index (uint)]` **(permanent)**. [OPEN: operation-encoding] A list of tags is sorted ascending by (device bytes, seq, index), with no duplicates **(permanent)**. [OPEN: operation-encoding] It may be empty. A list that is not sorted, or has a duplicate, makes its operation invalid. [OPEN: operation-encoding]

Removed tags and replaces lists may name tags and data versions that have not arrived yet, or that never appear **(permanent)**.

A replaces list may also name data versions of other nodes **(permanent)**. [OPEN: replaces-other-nodes] This is tolerated, but no writer does it. [OPEN: replaces-other-nodes] Such a list can kill any tag, and it does not touch the other nodes for node times or for the checks after a deletion. [OPEN: replaces-other-nodes]

### Add node

An add-node may carry the node's creation time in an optional field. It is for a writer that knows that the node is older than the operation. No other action carries the creation time of its fact.

The key number of this field and its shape are not settled. The shape is `[wall, counter]` or `[wall, counter, device]`, and the rule for a malformed value depends on it. [OPEN: add-node-time-shape]

A time later than its operation's timestamp is valid. Readers clamp it to that timestamp. It never makes the operation invalid, so a wrong time can't erase an operation's other effects.

The writers of this field are the node-file import (see Imports, types and migration) and `mg` (see Commands that rearrange facts).

### Set data

A set-data writes one **data version** of its node. A **content** is either the bytes named by a hash, or a deletion. A `null` hash is a deletion, which is a version like any other.

- **Hash and size.** The hash is the BLAKE3 hash of the content. It is a raw 32-byte hash with no prefix that names an algorithm **(permanent)**. Changing the algorithm later means a new format version, with a new field or action kind. Key 3 is present exactly when key 2 is a hash **(permanent)**. [OPEN: operation-encoding] A version carries no media type or file extension, which are modelled as edges (see Imports, types and migration).
- **Inline content** is optional. When present, its BLAKE3 hash must be key 2 and its length must be key 3, or the action is invalid and so is its operation **(permanent)**. With a `null` hash it is therefore invalid. Its size is bounded by the item cap, since its action must fit within it (see Limits). It is key 4. [OPEN: set-data-keys]
- **Replaces** lists the tags of the versions that this version replaces. It is key 5. [OPEN: set-data-keys] It is always present, and empty when there are none, so that each set-data has one encoding.
- **Origin** is `[device (bytes(16)), wall (uint), counter (uint, below 2^32)]`, at key 6. [OPEN: origin-field] [OPEN: set-data-keys] It says that this version restates a version that `device` first wrote at `(wall, counter)`. It only labels the version, and changes nothing about how the action applies. [OPEN: origin-field] A writer sets it when it restates an existing version: when a conflict is resolved by choosing a version, and in `split`. [OPEN: origin-field] The value is the origin of the restated version if it has one, otherwise the device of its tag and the timestamp of its operation. If several current versions have the chosen content, the earliest of these labels is used. [OPEN: origin-field]

**When content travels inline:**

- A set-data with key 4 needs no blob.
- A set-data of a current version without key 4 promises that the version's blob is in the bucket **(permanent)**. [OPEN: set-data-keys] A writer that writes a set-data without key 4 uploads the blob first, whatever its size. So does a program that removes key 4 from a stored operation whose version is still current. Blobs says how this works when an upload is pending or a blob is lost.
- Writers include key 4 for content of at most 1 KiB (1,024 bytes). This is a convention of writers, not part of the format. It also holds for copies by hash: `mg`, `sd p`, `swd p` and `split` take the content from the source's `data.inline` column, so they still read no blob.
- A writer refers to a hash only when it holds the blob, or when the hash is current. Version-1 writers must follow this already, so that `ge blob gc` can be added later (see Blobs).

Small values travel inline because every label's text is node data. Without inline content, each short text would be an object of its own, and a new device could list nothing before it had downloaded them one by one.

## Limits

- **The item cap (permanent for `ops/v1/`)** is 4 MiB minus 64 KiB (4,128,768 bytes). Each key of the operation map, each value that isn't an array, and each element of a value that is an array, is at most the item cap encoded. So each action is at most `P`. If the top-level item isn't a map, it counts as one item. Bytes with an item over the cap are not well formed (see Decoding), so the operation has no identity and its segment is invalid. Raising the cap needs a new object format (`ops/v2/`), for the reason Object storage: Segments gives.
- An operation is at most the segment limit, 4 GiB (see Object storage: Segments).
- Writers refuse a change whose operation is larger than 512 MiB (536,870,912 bytes). The size is measured on the encoded operation. [AGENT CHOICE: change-size-measure] They refuse it with a readable error that keeps the code. They warn from 64 MiB (see Writing and applying changes: Long transactions). [AGENT CHOICE: large-change-warning] Raising the 512 MiB limit needs only new writers.
- A segment targets 4 MiB. [OPEN: segment-target-size]
- A removal whose list of tags would not fit within the item cap is written as several removals of the same fact in the same change, each listing a disjoint run of the tags.
- The one action that can't be divided is a set-data, whose replaces list lists every version current on the writer. A list over the item cap needs about 100,000 concurrent versions of one node. Writers refuse an action that can't fit, with a readable error that keeps the code. That includes a set-data that a copy by hash writes with near-cap inline content.

No other change is refused for its size.

## Forms of an operation

A stored operation may lack inline content without changing its meaning. The rules below say which forms an operation can have and when two encodings are the same operation.

**Trimmed form (permanent).** The **trimmed form** of a set-data action that carries inline content consistent with it is that action with key 4 removed. [OPEN: set-data-keys] Consistent means that the content's BLAKE3 hash is key 2 and its length is key 3, as validity requires. Every other action is its own trimmed form.

Removing a map entry from a deterministic encoding only removes its bytes and lowers the count in the map's header. So the trimmed form is a function of the bytes.

**More reduced (permanent).** A form `a` of an action is **at least as reduced** as a form `b` when `a = b`, or when `a` is the trimmed form of `b`. [OPEN: trimmed-is-more-reduced] So the original comes before the trimmed form. [OPEN: trimmed-is-more-reduced]

**The same operation (permanent).** Two encodings of one `(device, seq)` are **the same operation** when all of these hold:

- their operation maps are equal outside key 5;
- their action arrays have equal length;
- at each index, the two actions are equal, or one is the trimmed form of the other.

Different indexes may differ in different directions. One encoding is **at least as reduced** as the other when its action is at least as reduced at every index. [OPEN: trimmed-is-more-reduced]

Two encodings in which this rule can't be read (key 5 is not an array, or one of its elements is not a map) are the same operation only when their bytes are equal.

Every comparison of operations of one `(device, seq)` uses this rule, after decrypting. This covers the own-remote check, compaction, unions, restores, backfill, and readers that meet two segments holding one seq.

The rule is read in operations of every format version. So these facts are permanent for every version: key 5 is the array of actions, each action is a map whose key 0 is its kind, and key 4 of kind 5 is inline content consistent with keys 2 and 3 **(permanent)**. [OPEN: undecodable-operations] [OPEN: set-data-keys]

**Example.** A set-data of 40 bytes of text has two forms: the original with key 4, and the trimmed form without it. A device that holds the original and receives the trimmed form trims its own copy, finds the two equal, and so knows that they are one action.

**Keep the most reduced form (permanent).** The **most reduced form** of a set of encodings of the same operation has, at each index, the most reduced action among them. [OPEN: trimmed-is-more-reduced] It is the same operation as each of them. A device that holds two encodings of the same operation keeps, uploads and merges their most reduced form. [OPEN: trimmed-is-more-reduced] This applies to its `op` row, to a merged segment, to a restore and to a union. [OPEN: trimmed-is-more-reduced]

**Large operations.** Version 1 compares two encodings of an operation larger than the item cap by this rule, action by action through two decoding windows in step, since a later program may trim without a new format version. It writes their most reduced form to a temporary file, which then replaces the stored rows in one transaction (see Local database: Schema). [OPEN: trimmed-is-more-reduced]

**Received operations are not re-encoded.** A device keeps and passes on a received operation as its bytes, so fields and action kinds that newer programs added survive passing through older devices. The one exception is replacing it with a more reduced form. The only other re-encoding is of a device's own unannounced operations when it takes a new identity, since no other device has seen those bytes (see Copies and device identity).

**Bytes are not identity (permanent).** Nothing authenticates or names an operation by a hash of its bytes, except the segments and snapshots that hold it, which are rewritten.

**Trimming** is stated in the format from version 1 on, but no version-1 program does it, so the policy can change without a new format version. Compaction and snapshots says when it would be allowed. Only a valid operation that the program fully decodes may be trimmed, so trimming never changes an operation's validity. Removing key 4 from a version that is still current is not trimming, and needs the blob in the bucket first (see Set data).

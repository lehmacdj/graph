# Operations

An **operation** is one entry of the log. It holds an ordered list of **actions**, each of which adds or removes a fact, or sets a node's data. A **change** is a list of actions that every device applies whole (see Changes: The transaction model). Each change is written as one operation (see Changes: One operation per change).

## Encoding

Operations are CBOR (RFC 8949). An operation may hold any CBOR that is well formed in the encoding below. Each field states its own type where it is defined, and a known field of another type makes its operation invalid.

Encoders use the deterministic encoding of RFC 8949 section 4.2.1: shortest form, definite lengths, and unique map keys in ascending bytewise order of their encodings. Both implementations therefore produce identical bytes for the same operation, and shared test vectors pin this.

Encoders produce only this encoding. A disagreement between implementations then shows up as an error, not as two encodings of one operation.

## Decoding

Decoding has two phases, so that a reader can read the permanent keys of any well-formed operation, whatever its other fields hold **(permanent)**.

1. **Well-formed CBOR.** The bytes must be one CBOR item in the deterministic encoding of RFC 8949 section 4.2.1, of any CBOR type. That means definite lengths, arguments in shortest form, map keys sorted bytewise and unique, valid UTF-8, no trailing bytes, and nesting within the limit below. Bytes that fail this are invalid. The items that Limits names must also be within the item cap **(permanent for `ops/v1/`)**.
2. **Version and fields.** The reader reads the permanent keys first, and then, if it knows the format version, the other fields.

**Depth.** An item may be nested at most 16 levels deep. Depth counts arrays, maps and tags. Map keys and values, array elements and tagged items are one level inside their container, and scalars add no level. So 16 nested arrays around an integer are allowed, and 17 nested arrays are not. A version-1 operation nests five levels.

**Large operations.** A program decodes an operation larger than the item cap one item at a time, each at its depth, from a window of the next bytes, as many as the item cap (see Limits), copied across its stored rows. An item that doesn't end within the window is over the cap. No program reads an item as a stream, and no declared count can reserve more elements than the window has bytes. The headers of the operation map and of a top-level value that is an array, such as its action array, are not items: an action array may count more actions than the window has bytes, since its actions are read one at a time, and its count is bounded only by the bytes left in the operation. A large operation is checked in one pass and applied in a second.

**Floats.** Whether a float has a shorter form is decided without converting a NaN, since hardware conversion quiets a signalling NaN. A NaN has a shorter form when the mantissa bits that the shorter width drops are all zero: 29 bits from float64 to float32, and 13 from float32 to float16. The shorter form keeps its sign and the remaining payload bits. Any other float has a shorter form when it converts to the shorter width and back to the same value.

**The permanent keys.** In every format version, an operation is a map with these three keys:

| Key | Field | Type |
|---|---|---|
| 0 | format version | uint |
| 1 | device | bytes(16) |
| 2 | seq, in `1 ..< 2^63` | uint |

An operation in which these three cannot be read this way has **no identity**, and the segment that holds it is invalid (see Object storage). This includes bytes that fail phase 1, which have no identity either. An operation of another format version is not applied or judged beyond these three keys (see Unknown and invalid operations). Two encodings are compared by their bytes, whatever their version (see Comparing operations).

In a version-1 operation, every known field must have the type and meet the conditions stated below, and every field that is not optional must be present. Otherwise the operation is invalid. An action kind must be a uint below 2^63, of any action, known or not. A value under an unknown key may have any type. A map key that is not an unsigned integer, in the operation or in an action, is a key the reader does not know. Which keys of an action are known depends on its kind: key 4 of an add-edge is unknown. If the kind is missing or malformed, only the keys that no version-1 action uses are unknown.

## The operation map

Format version 1 **(permanent)**:

| Key | Field | Type |
|---|---|---|
| 0 | format version: `1` | uint |
| 1 | device | bytes(16) |
| 2 | seq | uint |
| 3 | clock: wall | int |
| 4 | clock: counter, below 2^32 | uint |
| 5 | actions | array of action |
| 6 | import flag: `true`, or absent | `true` |

- The import flag is `true` on an operation of an import and absent otherwise. Any other value, `false` included, makes the operation invalid, since it would be a second encoding of an operation that isn't an import.
- An operation with no actions is valid. Writers don't write one.
- Actions apply in array order, so an action may remove a tag that an earlier action of the same operation added.
- No field names a graph (see Identifiers and clocks: Identifiers).
- No field holds a device's name, so a renamed device shows its new name on every version it ever wrote.

## The import flag

The import flag says that the operation's clock counts for no node's times. Those times come only from the time fields of the operation's add-node actions. A node that the operation touches without such a field gets no time from it.

Only the import of node files sets it. `mg` does not. The import of an ordinary folder doesn't either.

The operation's timestamp still orders the change, defers it and places it in cuts of the history.

## Actions

An action is a map whose key 0 is its kind **(permanent)**:

| Kind | Action | Fields |
|---|---|---|
| 0 | reserved | never written in version 1 |
| 1 | add edge | 1: source (NID), 2: label (NID), 3: sink (NID) |
| 2 | remove edge | 1: source (NID), 2: label (NID), 3: sink (NID), 4: removed tags (array of tag) |
| 3 | add node | 1: node (NID); 5: creation time (`[wall, counter]`), optional; 6: the imported file's modification date (wall, int), optional (see Add node) |
| 4 | remove node | 1: node (NID), 4: removed tags (array of tag) |
| 5 | set data | 1: node (NID); 2: content hash (bytes(32)), or `null` for a deletion; 3: size in bytes (uint); 4: inline content (bytes), optional; 5: replaces (array of tag) |

NIDs are text strings.

**Kind 0 is reserved (permanent).** No version-1 program writes an action of kind 0, and version 1 gives it no meaning. A version-1 reader treats it as a kind that it doesn't know.

### Tags and lists of tags

A tag is encoded as `[device (bytes(16)), seq (uint), index (uint)]` **(permanent)**. A list of tags is sorted ascending by (device bytes, seq, index), with no duplicates **(permanent)**. It may be empty. A list that is not sorted, or has a duplicate, makes its operation invalid.

Removed tags and replaces lists may name tags and data versions that have not arrived yet, or that never appear **(permanent)**. That includes a tag with seq 0, which no operation has.

A replaces list may also name data versions of other nodes **(permanent)**. This is tolerated, but no writer does it. Such a list can kill any tag, the operation stays valid, and it does not touch the other nodes for node times or for the checks after a deletion.

### Add node

An add-node may carry the node's creation time in an optional field. It is for a writer that knows that the node is older than the operation. No other action carries the creation time of its fact.

The field is key 5, and its value is `[wall (int), counter (uint, below 2^32)]`. It has the shape of the clock of a change (see Identifiers and clocks: Integers). Key 4 is not used, since it holds the removed tags in the removals. A value of another shape makes the operation invalid, as for any known field of the wrong type. There is no value for an unknown time: an add-node without a time, or the import flag, says that.

A time later than its operation's timestamp is valid. Readers clamp it to that timestamp. It never makes the operation invalid, so a wrong time can't erase an operation's other effects.

The writers of this field are the two imports (see Imports, types and migration) and `mg` (see Commands that rearrange facts).

Key 6 is the modification date that an imported file or folder had, as a wall time **(permanent)**. Only the import of a folder writes it. It counts for no node's times, and no version-1 program shows it. A value of another type or outside the range of wall times makes the operation invalid.

### Set data

A set-data writes one **data version** of its node. A **content** is either the bytes named by a hash, or a deletion. A `null` hash is a deletion, which is a version like any other.

- **Hash and size.** The hash is the SHA-256 hash of the content. It is a raw 32-byte hash with no prefix that names an algorithm **(permanent)**. Changing the algorithm later means a new format version, with a new field or action kind. Key 3 is present exactly when key 2 is a hash **(permanent)**. A version carries no media type or file extension, which are modelled as edges (see Imports, types and migration).
- **Inline content** is optional. When present, its SHA-256 hash must be key 2 and its length must be key 3, or the action is invalid and so is its operation **(permanent)**. With a `null` hash it is therefore invalid. Its size is bounded by the item cap, since its action must fit within it (see Limits). It is key 4.
- **Replaces** lists the tags of the versions that this version replaces. It is key 5. It is always present, and empty when there are none, so that each set-data has one encoding.

**When content travels inline:**

- A set-data with key 4 needs no blob.
- A set-data of a current version with a hash and without key 4 promises that the version's blob is in the bucket **(permanent)**. A writer that writes such a set-data uploads the blob first, whatever its size. Blobs says how this works when an upload is pending or a blob is lost.
- Writers include key 4 for content of at most 1 KiB (1,024 bytes). This is a convention of writers, not part of the format. It also holds for copies by hash: `mg`, `sd p`, `swd p` and `split` take the content from the source's `data.inline` column, so they still read no blob.
- A writer refers to a hash only when it holds the blob, or when the hash is current. Version-1 writers must follow this already, so that `ge blob gc` can be added later (see Blobs). [OPEN: blob-collection-fence]

Small values travel inline because every label's text is node data. Without inline content, each short text would be an object of its own, and a new device could list nothing before it had downloaded them one by one.

## Limits

- **The item cap (permanent for `ops/v1/`)** is 4 MiB minus 64 KiB (4,128,768 bytes). Each key of the operation map, each value that isn't an array, and each element of a value that is an array, is at most the item cap encoded. So each action is at most the item cap. If the top-level item isn't a map, it counts as one item. Bytes with an item over the cap are not well formed (see Decoding), so the operation has no identity and its segment is invalid. Raising the cap needs a new object format (`ops/v2/`), for the reason Object storage: Segments gives.
- An operation is at most the segment limit, 4 GiB (see Object storage: Segments).
- Writers refuse a change whose operation is larger than 512 MiB (536,870,912 bytes). The size is measured on the encoded operation. [AGENT CHOICE: change-size-measure] They refuse it with a readable error that keeps the code. They warn from 64 MiB (see Writing and applying changes: Long transactions). [AGENT CHOICE: large-change-warning] Raising the 512 MiB limit needs only new writers.
- A segment targets 4 MiB.
- A removal whose list of tags would not fit within the item cap is written as several removals of the same fact in the same change, each listing a disjoint run of the tags.
- The one action that can't be divided is a set-data, whose replaces list lists every version current on the writer. A list over the item cap needs about 100,000 concurrent versions of one node. Writers refuse an action that can't fit, with a readable error that keeps the code. That includes a set-data that a copy by hash writes with near-cap inline content.

No other change is refused for its size.

## Comparing operations

**The same operation (permanent).** Two encodings of one `(device, seq)` are **the same operation** only when their bytes are equal. This holds for every format version, and for unknown and invalid operations too. A later program may relax this without a new format version, but only once every device that isn't retired supports it (see Compaction and snapshots: Trimming). Every comparison uses this rule, after decrypting: the own-remote check, compaction, unions, restores, backfill, and readers that meet two segments holding one seq.

**One encoding (permanent).** No version-1 program writes a second encoding of an operation. It removes no inline content from a stored operation, and a repair never gives different bytes to a seq that is already used.

**When bytes differ,** a program never combines the encodings. Compaction merges and deletes nothing there and reports the difference, and a restore or union refuses. The own-remote check and a rebuild from the remote have rules of their own. The notice says that two databases used one device id, that a power loss rolled back an operation that a copy still holds, or that a newer program shortened the operation (see Compaction and snapshots: Trimming). A reader that sees two differing operations applies neither (see Writing and applying changes: Receiving).

**Large operations.** A program compares two encodings of an operation larger than the item cap as streams of bytes, without decoding them.

**Received operations are not re-encoded.** A device keeps and passes on a received operation as its bytes, so fields and action kinds that newer programs added survive passing through older devices. Only [a difference in the bucket](copies-and-device-identity.md#when-the-bucket-holds-a-different-change) makes a device re-encode its own pending operations under another id and new seqs. [Unchanged removals can name their tags](../storage-sync-verification.md#renumbering-a-pending-add). [OPEN: fixed-removal-before-renumbering]

**Bytes are not identity (permanent).** Nothing authenticates or names an operation by a hash of its bytes, except the segments and snapshots that hold it, which are rewritten.

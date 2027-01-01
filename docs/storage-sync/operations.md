# Operations

A **change** is the graph's unit of atomicity: an ordered list of **actions** that one device makes in one local transaction. Each action adds or removes a fact, or sets a node's data. Every change is one entry of the log. Where its encoding is meant, a change is also called an **operation**.

- Every device applies a change whole, in one transaction, or not at all. No device sees part of a change or bases an edit on part of one.
- A change's actions apply in array order, so an action may remove a tag that an earlier action of the same change added.
- Its size is bounded only by the limits below. Nothing needs to know what made it.
- It is named by a hash of its bytes, its **id**. Its bytes never change, whoever stores or sends them **(permanent)**. A device passes on a received change as its bytes, so fields and action kinds that newer programs added survive passing through older devices.

## Mapping commands to changes

Which edits make up one change is the writer's choice. The format does not depend on it: a different mapping would change only the changes written afterwards.

One command is one change, and so is one user action in the app. Commands that run other commands make one change for each command they run:

- Each command of a `;` sequence is its own change.
- `at p cmd` runs `cmd` at each target of `p`, as a change of its own for each target.
- A URL import belongs to the change of the command that names the URL. Inside `at`, each target's import belongs to that target's change. A URL in the path of `at` itself is imported in a change of its own, before the targets are run. So a failed command leaves nothing in the log. The downloaded blob may stay in the local blob store, with no change that names it.

## Encoding

Changes are CBOR (RFC 8949). A change may hold any CBOR that is well formed in the encoding below. Each field states its own type where it is defined, and a known field of another type makes its change invalid.

Encoders use the deterministic encoding of RFC 8949 section 4.2.1: shortest form, definite lengths, and unique map keys in ascending bytewise order of their encodings. Both implementations therefore produce identical bytes for the same change, and shared test vectors pin this. Encoders produce only this encoding. A disagreement between implementations then shows up as an error, not as two encodings of one change.

## Decoding

Decoding has two phases, so that a reader can name any well-formed change, whatever its other fields hold **(permanent)**.

1. **Well-formed CBOR.** The bytes must be one CBOR item in the deterministic encoding of RFC 8949 section 4.2.1, of any CBOR type. That means definite lengths, arguments in shortest form, map keys sorted bytewise and unique, valid UTF-8, no trailing bytes, and nesting within the limit below. Two map keys are the same only if their encodings are, so 1, 1.0 and `true` are three keys, and 0.0 and −0.0 are two. For a change, the items that Limits names must also be within the item cap **(permanent for `ops/v1/`)**, and the whole change within the size limit there. The other objects in this encoding have size limits of their own (see Object storage).
2. **Version and fields.** The reader reads the permanent keys first, and then, if it knows the format version, the other fields.

**Tags of CBOR.** A tagged item is only an item with a number in front of it. No rule looks at what a tag means, so a tag with any well-formed content is well formed, also a bignum (tags 2 and 3) that would fit a plain integer or has leading zeros **(permanent)**. [AGENT CHOICE: validity-details]

**Depth.** An item may be nested at most 16 levels deep. Depth counts arrays, maps and tags. Map keys and values, array elements and tagged items are one level inside their container, and scalars add no level. So 16 nested arrays around an integer are allowed, and 17 nested arrays are not. A version-1 change nests five levels.

**Large changes.** A program decodes a change larger than the item cap one item at a time, each at its depth, from a window of the next bytes, as many as the item cap (see Limits), copied across its stored rows. An item that doesn't end within the window is over the cap. No program reads an item as a stream, and no declared count can reserve more elements than the window has bytes. The headers of the change's map and of a top-level value that is an array, such as its action array, are not items: an action array may count more actions than the window has bytes, since its actions are read one at a time, and its count is bounded only by the bytes left in the change. A large change is checked in one pass, which also computes its id, and applied in a second.

**Floats.** Whether a float has a shorter form is decided without converting a NaN, since hardware conversion quiets a signalling NaN. A NaN has a shorter form when the mantissa bits that the shorter width drops are all zero: 29 bits from float64 to float32, and 13 from float32 to float16. The shorter form keeps its sign and the remaining payload bits. Any other float has a shorter form when it converts to the shorter width and back to the same value.

**Known fields.** In a version-1 change, every known field must have the type and meet the conditions stated below, and every field that is not optional must be present. Otherwise the change is invalid. An action kind must be a uint below 2^63, of any action, known or not. One of 2^63 or more is malformed, not unknown. A value under an unknown key may have any type. A map key that is not an unsigned integer, in the change or in an action, is a key the reader does not know. Which keys of an action are known depends on its kind: key 4 of an add-edge is unknown. [AGENT CHOICE: validity-details] If the kind is missing or malformed, only the keys that no version-1 action uses are unknown. [AGENT CHOICE: validity-details] Those are all keys but 0 to 6. An action that isn't a map has the wrong type, and nothing in it is unknown. This whole paragraph is **(permanent)**.

## The operation map

Format version 1 **(permanent)**:

| Key | Field | Type |
|---|---|---|
| 0 | format version: `1` | uint |
| 1 | device: the device id of the database that wrote it | bytes(16) |
| 2 | previous: the id of the change that the same database wrote before this one; absent in the first one that a database writes | bytes(16), optional |
| 3 | clock: wall | int |
| 4 | clock: counter, below 2^32 | uint |
| 5 | actions | array of action |
| 6 | import flag: `true`, or absent | `true` |
| 7 | random bytes, drawn anew for each change | bytes(8) |
| 8 | program: the program and version that wrote it | text |
| 9 | zone: local time minus UTC, in minutes | int |

**In every format version,** a change is a map in which key 0 is the format version, a uint below 2^63, key 5 is the array of actions, of any types, and key 7 holds exactly 8 random bytes **(permanent)**. [AGENT CHOICE: details-of-hash-names] The id depends on them.

- **Device** says who wrote the change, for display. It orders nothing and names nothing, and two databases may write under one device id.
- **Program** is a name, a space and a version, such as `ge 1.4.2`. It lets the edits of a faulty version be found later. While the programs have no version numbers that anyone raises, the version is the first 8 digits of the newest commit that the build has in common with `main`, with a `+` after it if the program's source files differed from that commit: `ge 48ab4576+`. The commit that is checked out can be a private one above `main`, which gets a new hash with every commit below it, so nobody could find it later. A build that doesn't know its commit writes its version number, for an app with the build number (`nodal 1.0 (57)`), and one without either writes only the program's name. The apps on iOS and the Mac are called `nodal`, and the service `graph-syncd`, if it ever writes a change. Their versions follow the same rule: `nodal 48ab4576`. [AGENT CHOICE: program-and-zone-details] A number that somebody has to raise would be forgotten in just the case that it is for. How programs word their version can change at any time. [AGENT CHOICE: program-and-zone-details] Readers accept any text and base nothing on it **(permanent)**. [AGENT CHOICE: program-and-zone-details] By convention, programs choose a text of at most 64 bytes. An encoder doesn't enforce that. [AGENT CHOICE: program-and-zone-details]
- **Zone** is what the device's local time was ahead of UTC at the moment when it wrote the change, in whole minutes. Any seconds are dropped, and for a negative offset a writer may round either way, since readers take the number as it is. No zone has had seconds after 1972. It is 540 in Tokyo and −300 in New York in winter. It must be above −1,440 and below 1,440, or the change is invalid **(permanent)**. It serves only to show the change's time as the user's clock showed it **(permanent)**. It never adjusts the clock or the times of nodes. **(permanent)** Like every field, it is part of what the id is computed from, and the id decides between changes with equal times. The name of a zone, such as `Asia/Tokyo`, would take more bytes and need a table of zones to be read. [AGENT CHOICE: program-and-zone-details]
- Every change has both, those of an import included. **(permanent)** Neither can be recovered for a change that lacks it, and neither can safely be taken out later: a rewritten change gets a new id, and merging a rewritten graph with an old copy can bring back removed facts without a notice.
- **Previous** only serves to notice losses (see Discovery and upload: What the bucket lacks) **(permanent)**. [AGENT CHOICE: details-of-hash-names] It never orders or blocks anything. **(permanent)** A malformed one makes the change invalid. **(permanent)** The chain belongs to the database, not to the device id. So it goes on when the database takes a new device id, and a copy goes on from the same change as the original.
- **The random bytes** keep two edits apart whose other bytes are equal. [AGENT CHOICE: details-of-hash-names] That can happen without a copy: a device whose clock state is ahead of the time restores its disk and makes the same edit again. With equal ids, a removal of the first edit would hide the second.
- The import flag is `true` on a change of an import and absent otherwise. Any other value, `false` included, makes the change invalid, since it would be a second encoding of a change that isn't an import.
- A change with no actions is valid. Writers don't write one.
- No field names a graph (see Identifiers and clocks: Identifiers).
- No field holds a device's name, so a renamed device shows its new name on every version it ever wrote.
- No field lists the other changes that the writer had seen. No rule needs it: a set-data names the versions that it replaces, and a removal the tags that it removes.

## The id of a change

The id is 16 bytes, computed in the same way in every format version **(permanent)** [AGENT CHOICE: details-of-hash-names]:

1. `A` is the SHA-256 hash of the encoded actions, one after another, without the header of their array. In an action that is a map with the unsigned integer 5 under key 0 (the encoded byte `05`) and a byte string under key 4, those bytes are first replaced by their SHA-256 hash, a byte string of 32 bytes. A float 5.0 or a tagged 5 there replaces nothing. The rule is the same for a change of any version, and for an action that is invalid.
2. The id is the first 16 bytes of the SHA-256 hash of the change's map, encoded with the byte string `A` (32 bytes) under key 5 in place of the actions.

A writer therefore hashes each action as it makes it, and the small rest at the end, when it knows the number of actions. Two different changes never hash the same bytes: key 5 of a change is never a byte string, encoded items end by themselves, and content is always replaced. Content is replaced so that a later object format could store a change without its inline content, which is otherwise kept for good, and mark it as such. A reader could then still check its id.

**No id.** Bytes that aren't well formed, that aren't a map, or that lack one of the three permanent keys in its type have no id. **(permanent)** A reader skips such an entry alone (see Object storage: How readers check a segment) **(permanent)**. [AGENT CHOICE: details-of-hash-names]

The test vectors are `change-ids.json` (see their [README](../storage-sync-vectors/README.md#change-ids)).

## The import flag

The import flag says that the change's clock counts for no node's times. Those times come only from the time fields of the change's add-node actions. A node that the change touches without such a field gets no time from it.

Only the import of node files sets it. `mg` does not. The import of an ordinary folder doesn't either.

The change's timestamp still orders it.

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

A **tag** names what one action created: the id of its change, and the action's index in it, counted from 0. In a list of tags it is encoded as `[change id (bytes(16)), index (uint)]` **(permanent)**. A tag of the same change is encoded as the index alone, a uint, since a change can't contain its own id **(permanent)**. That index must be below the index of the action whose list it is in, or the change is invalid **(permanent)**. [AGENT CHOICE: validity-details] So no action lists its own tag or that of a later action. Whether the named action creates anything isn't checked.

A list of tags is in ascending bytewise order of the encoded tags, with no duplicates **(permanent)**. So the tags of the same change come first, by index, and then the others, by id and index. The list may be empty. A list that is not sorted, or has a duplicate, makes its change invalid.

Removed tags and replaces lists may name tags and data versions that have not arrived yet, or that never appear **(permanent)**.

A replaces list may also name data versions of other nodes **(permanent)**. This is tolerated, but no writer does it. Such a list can kill any tag, the change stays valid, and it does not touch the other nodes for node times or for the checks after a deletion.
### Add node

An add-node may carry the node's creation time in an optional field. It is for a writer that knows that the node is older than the change. No other action carries the creation time of its fact.

The field is key 5, and its value is `[wall (int), counter (uint, below 2^32)]`. It has the shape of the clock of a change (see Identifiers and clocks: Integers). Key 4 is not used, since it holds the removed tags in the removals. A value of another shape makes the change invalid, as for any known field of the wrong type. There is no value for an unknown time. An add-node without this field gives the time of its change, and in a change with the import flag it gives none (see Merge semantics: Node times).

A time later than its change's timestamp is valid. Readers clamp it to that timestamp. It never makes the change invalid, so a wrong time can't erase a change's other effects.

The writers of this field are the two imports (see Imports, types and migration) and `mg` (see Commands that rearrange facts).

Key 6 is the modification date that an imported file or folder had, as a wall time **(permanent)**. Only the import of a folder writes it. It counts for no node's times, and no version-1 program shows it. A value of another type or outside the range of wall times makes the change invalid.

### Set data

A set-data writes one **data version** of its node. A **content** is either the bytes named by a hash, or a deletion. A `null` hash is a deletion, which is a version like any other.

- **Hash and size.** The hash is the SHA-256 hash of the content. It is a raw 32-byte hash with no prefix that names an algorithm **(permanent)**. Changing the algorithm later means a new format version, with a new field or action kind. Key 3 is present exactly when key 2 is a hash **(permanent)**. A version carries no media type or file extension, which are modelled as edges (see Imports, types and migration).
- **Inline content** is optional. When present, its SHA-256 hash must be key 2 and its length must be key 3, or the action is invalid and so is its change **(permanent)**. With a `null` hash it is therefore invalid. Its size is bounded by the item cap, since its action must fit within it (see Limits). It is key 4.
- **Replaces** lists the tags of the versions that this version replaces. It is key 5. It is always present, and empty when there are none, so that each set-data has one encoding.

**When content travels inline:**

- A set-data with key 4 needs no blob.
- A set-data of a current version with a hash and without key 4 promises that the version's blob is in the bucket **(permanent)**. A writer that writes such a set-data uploads the blob first, whatever its size. Blobs says how this works when an upload is pending or a blob is lost.
- Writers include key 4 for content of at most 1 KiB (1,024 bytes). This is a convention of writers, not part of the format. On the owner's graph no label is longer, and a limit of 4 KiB would take in only 5 more of its 25,464 files. It also holds for copies by hash: `mg`, `sd p`, `swd p` and `split` take the content from the source's `data.inline` column, so they still read no blob.
- A writer refers to a hash only when it holds the blob, or when the hash is current. Blobs gives the reason.

Small values travel inline because every label's text is node data. Without inline content, each short text would be an object of its own, and a new device could list nothing before it had downloaded them one by one.

## Limits

- **The item cap (permanent for `ops/v1/`)** is 4 MiB minus 64 KiB (4,128,768 bytes), so that no program has to read or check an item as a stream. Each key of the change's map, each value that isn't an array, and each element of a value that is an array, is at most the item cap encoded. So each action is at most the item cap. If the top-level item of a change isn't a map, it counts as one item. Bytes with an item over the cap are not well formed (see Decoding), so they have no id. Raising the cap needs a new object format (`ops/v2/`).
- **A change is at most 4 GiB minus 60 bytes** (4,294,967,236 bytes) encoded **(permanent for `ops/v1/`)**, whatever its format version. 60 bytes is the most that a segment adds around a single change. So a change that fits at one position of a log fits at every other, also when a repair sends it again. Longer bytes are not well formed, so they have no id, and a reader would skip them for good. So raising the limit needs a new object format too. [AGENT CHOICE: validity-details]
- Writers refuse a change that is larger than 512 MiB (536,870,912 bytes). The size is measured on the encoded change, which the writer knows at every step, unlike the effect on the database. [AGENT CHOICE: change-size-measure] They refuse it with a readable error that keeps the code `change-too-large`. They warn above 64 MiB (see Writing and applying changes: Long transactions). [AGENT CHOICE: large-change-warning] Raising the 512 MiB limit needs only new writers.
- A removal whose list of tags would not fit within the item cap is written as several removals of the same fact in the same change, each listing a disjoint run of the tags.
- The one action that can't be divided is a set-data, whose replaces list names every version of the node that its writer saw (see Merge semantics: Node data). A list over the item cap needs about 100,000 concurrent versions of one node. Writers refuse an action that can't fit, with a readable error that keeps the code `action-too-large`. That includes a set-data that a copy by hash writes with near-cap inline content.

No other change is refused for its size.

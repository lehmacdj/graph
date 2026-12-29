# Identifiers and clocks

## Identifiers

**Node id, or NID:** 12 base62 characters (`0`–`9`, `A`–`Z`, `a`–`z`), compared exactly. It is text and not a number: 62^12 needs 72 bits, more than an integer of CBOR or SQLite holds. The origin is `000000000000`. Every node field of a change (node, source, label, sink) must be a NID **(permanent)**.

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

The other system nodes, including all the system labels, have random ids that were generated once. [`shared/system-nodes.json`](../../shared/README.md) defines every system node, and all programs use it.

Every other new node gets a random id, plain label nodes included. No command creates a node with an id that the user chose or that was derived from text.

**Change id (permanent):** 16 bytes, computed from the change's bytes (see Operations: The id of a change). [AGENT CHOICE: details-of-hash-names] A change is the same change wherever it is, whoever sends it. A device keeps the ids of the changes that it has applied, and skips a change that is among them.

**Tag (permanent):** `(change id, index)`, where `index` is the position of an action in its change's action array, counted from 0. A tag identifies the fact that an add action or a set-data action creates: an add of an edge, an add of a node, or a data version. So a removal can only name facts that its writer saw. Locally, a small integer stands for the change id (see Local database: Schema).

**Device id (permanent):** 16 random bytes, generated for each new database and stored in it. All programs on one device that open the same database share its device id: on a Mac, the CLI, the sync service and the app. The iOS app has its own. A device id names a log in the bucket and a row in the device list, and nothing depends on only one database using it (see Copies and device identity).

**Graph id (permanent):** 16 random bytes, generated when the graph is created. It names the graph's prefix in object storage. Together with the graph's encryption key (see Encryption), it guards against syncing a database with another graph's bucket.

**No change names its graph (permanent).** No field of a change or an action holds a graph id, so the logs of two graphs can be united. Segments and statuses do name their graph, and an upload writes them for the bucket it uploads to.

A graph keeps its id for good, and no command changes the id that a synced graph uses. A database takes another graph id in only one case: when it merges into another graph, it takes that graph's id (which is also how a graph moves to a new key; see Encryption).

## Integers

Every unsigned integer of format version 1 is below 2^63, so that it fits SQLite's signed 64-bit `INTEGER` exactly **(permanent)**. This covers positions, sizes, action kinds and action indexes. A change whose format version is larger has no id (see Operations: The operation map). A change with a larger value in another known field, or a segment with one in its framing, is invalid. The format version of a segment, a status or the directory is the exception: any value but 1 is an unknown version (see Object storage: How readers check a segment). A value under a key that the reader doesn't know may be any CBOR, so the change waits for an upgrade instead (see Unknown and invalid operations).

**Wall times are signed,** wherever they occur: in the clock of a change, in an add-node's time field and in a status **(permanent)**. A wall time is milliseconds since the Unix epoch, at least −2^63 and below 2^63, and compares as a signed number. So a node can be older than 1970, and there is one kind of time. A change with a wall time outside this range is invalid. Arithmetic on wall times, such as adding `maxDrift`, must not overflow.

The clock's counter is below 2^32 **(permanent)**.

## The hybrid logical clock

Every change carries a timestamp `(wall, counter)` from a hybrid logical clock (HLC) **(permanent)**. `wall` is milliseconds since the Unix epoch, signed (see Integers), and `counter` is a 32-bit unsigned integer. Changes are ordered by `(wall, counter, change id)`, with the ids compared bytewise, so the order is total **(permanent)**. Two data versions of one change are ordered by their index. No order uses a change's local number, which differs between devices.

The clock state `(wall, counter)` is stored in the database. It begins at `(0, 0)` and advances in the same transaction that writes the change, so two programs that share a database never use the same state. The device's time is read once the transaction holds the write lock, since a writer may have waited long for it. This holds in local graphs too. After a wrong clock is corrected, a timestamp can occur twice. That does no harm, since the change ids break ties.

Both steps leave out a time that is **far ahead**, which means more than `maxDrift` ahead of `now`, the device's physical clock.

- **Local event:** if the state is far ahead, or `now > wall`, the new state is `(now, 0)`. Otherwise it is `(wall, counter + 1)`. If the counter would overflow, it is `(wall + 1, 0)` instead. If the wall time can't grow either, the edit is refused (`clock-at-its-end`). The clock advances once for each change, and the change carries the new state.
- **Receiving** a remote timestamp `(rw, rc)`: the new state is the largest of `(now, 0)`, `(wall, counter + 1)` and `(rw, rc + 1)`, with the same overflow rule. The second is left out if the state is far ahead, and the third if the remote timestamp is. One that would leave the range of wall times is left out too. The limit applies to the times that go in, not to the result. So a remote timestamp exactly `maxDrift` ahead with a full counter counts, and leaves the state 1 ms further ahead. A reader applies this rule once for each change.

A change is applied when it arrives, whatever its timestamp. It doesn't wait for that time: an edit dated ten years ahead would stay hidden on the other devices for ten years.

An invalid change doesn't advance the clock, since its timestamp cannot be trusted. Nor does a change that waits for an update, until it is applied, or one that the database already holds.

## What the clock is for

A change that could have seen another has a larger timestamp, as long as no clock is far off. That holds if every device's clock is always within half of `maxDrift` of the real time. More exactly, it holds as long as no clock shows a time more than `maxDrift` before one that any device's clock showed earlier, and no counter is full. See the [proof](../storage-sync-verification.md#clock-order-and-drift).

Which edges, nodes and data exist after a set of changes doesn't depend on the clock. A command may read it, though: where data is in conflict, `split` leaves the oldest content on the node. It labels and orders data versions, gives nodes their times, and dates cuts of the history.

**Cuts of the history.** A cut at a time `T` holds those of the changes that the device has applied whose timestamp is at or before `T`. It never holds part of a change. With clocks as above, it never holds an effect without its cause, unless the cause hasn't arrived. If a clock was further off, it can: for example, a photo in an album that has no name yet. The times that add-node actions carry are information about nodes and don't affect cuts. Version 1 has no command that shows a cut.

## Drift

**`maxDrift`** is 60 seconds. It decides only how a device dates its own changes. It is not part of any stored format, and can change without a migration.

**A clock that was wrong** gives wrong dates only to the changes that its device writes meanwhile. If a Mac's clock is ten years ahead for one edit, that edit shows the wrong year on every device, and all edits arrive. The Mac's next edit has the right time again, since a state that is far ahead doesn't count. Other devices don't take the wrong year over. They follow a clock that is up to a minute ahead. These dates stay wrong:

- If the clock was ahead, the nodes that the edit touched show the wrong year as their modification time, until an edit has a later date than that. New nodes have it as their creation time too.
- If the clock was behind, the creation time of the nodes that the edit added is too early. The modification time is right again after the next edit.
- `mg` can carry a wrong creation time to the node that stays.
- In a data conflict, that edit's version is listed at the wrong place.

**The bound** keeps the order of edits right while clocks are nearly right, since a device passes the times of others up to a minute ahead. Without a bound, one clock far in the future would pull every device's clock there. With none of this, a device whose clock is a second behind would date its answer to an edit before that edit.

**The warning.** The engine records the offset between its clock and the `Date` header of object-storage responses, in `sync_state.clock_offset_ms`. The engine and the CLI warn when the offset exceeds half of `maxDrift`. The warning is computed from that number and goes by itself, so there is nothing to dismiss. It says that this device's edits will show a time that is wrong by about that much. The offset is only reported. It is never used to stamp changes.

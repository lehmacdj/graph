# Identifiers and clocks

## Identifiers

**Node id, or NID:** 12 base62 characters (`0`–`9`, `A`–`Z`, `a`–`z`), compared exactly. The origin is `000000000000`. Every node field of a change (node, source, label, sink) must be a NID **(permanent)**.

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

**Change id (permanent):** 16 bytes, computed from the change's bytes (see Operations: The id of a change). A change is the same change wherever it is, whoever sends it. A device keeps the ids of the changes that it has applied, and skips a change that is among them.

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

The clock state `(wall, counter)` is stored in the database. It advances in the same transaction that writes the change, so two programs that share a database cannot hand out the same timestamp. This holds in local graphs too.

- **Local event**, with `now` the physical clock: if `now > wall` the new state is `(now, 0)`, otherwise `(wall, counter + 1)`. If the counter would overflow, it is `(wall + 1, 0)` instead. The clock advances once for each change.
- **Receiving** a remote timestamp `(rw, rc)`: if `rw > now + maxDrift` and `(rw, rc)` is above the state, the change waits. A timestamp that the state has already reached can't move the clock's wall time, so a rebuild never waits for it, even if the device's time was set back. Otherwise the new state is the largest of `(now, 0)`, `(wall, counter + 1)` and `(rw, rc + 1)`, with the same overflow rule for each. So the clock moves past every change that is applied. A reader applies this rule, and judges drift, once for each change.

An invalid change is neither judged for drift nor used to advance the clock, since its timestamp cannot be trusted.

## What the clock is for

A change that could have seen another has a larger timestamp, assuming valid clock steps and a durable clock history. See the [proof for time cuts](../storage-sync-verification.md#clock-order-and-drift). On ordinary receipt, the incoming wall time can be at most `maxDrift` ahead of the receiver's physical clock. Old changes can be arbitrarily far behind.

No state of edges, node existence or data depends on the clock. It labels and orders data versions, gives nodes their times, and makes cuts of the history consistent.

**Cuts of the history (permanent).** A cut at a time `T` holds the changes whose timestamp is at or before `T`. It never holds part of a change. It never holds an effect without its cause, because a change that could have seen another has the larger timestamp. [OPEN: waiting-for-clocks] The times that add-node actions carry are information about nodes and don't affect cuts.

## Drift

**`maxDrift`** is 60 seconds. It is the receiver's policy, not part of any stored format, and can change without a migration.

A change too far ahead of the receiver's clock is deferred whole, never dropped. It waits until the known time `wall − maxDrift`, when the device wakes to apply it, with no polling. [OPEN: waiting-for-clocks] No other change waits because of it.

A device must not apply a change that is too far ahead without advancing its clock. Its next edit could then get a smaller timestamp than a change it had seen, and a cut of the history could hold the edit without its cause. Capping the clock at `now + maxDrift` when receiving would break cuts in the same way.

The bound is small for these reasons:

- Without a bound, one device with a clock set far in the future would pull every device's clock there for good, and the wall time of every later timestamp would mean nothing.
- A larger bound admits changes from a faster device further into the future. That affects the labels of data versions, node times and cuts by time on every device.
- A smaller bound only delays changes: one stamped `d` ahead of the receiver's clock waits for `d − maxDrift`. The delay grows smoothly with the skew.

The skew that counts is between two devices, so a receiver whose clock is slow defers the changes of correct devices. A device whose clock ran fast keeps stamping ahead after its clock is corrected, because its clock never goes back. Those changes wait until real time reaches them.

Skew also spreads. Applying a fast device's change can move the receiver's next edit into the future, so other devices can defer it too. A clock can also end up 1 ms beyond `maxDrift`, if a counter is full at exactly the limit and the step carries into the next millisecond. This is accepted: other devices take that device's next edit 1 ms later. [AGENT CHOICE: clock-counter-carry]

The engine records the offset between its clock and the `Date` header of object-storage responses, in `sync_state.clock_offset_ms`. The engine and the CLI warn when the offset exceeds half of `maxDrift`. The warning is computed from that number and goes by itself, so there is nothing to dismiss. It explains that this device's edits will be delayed on other devices by the skew. The service also reports the number of waiting changes. The offset is only reported. It is never used to stamp or judge changes.

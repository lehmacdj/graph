# Identifiers and clocks

## Identifiers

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

The other system nodes, including all the system labels, have random ids that were generated once. [`shared/system-nodes.json`](../../shared/README.md) defines every system node, and all programs use it.

Every other new node gets a random id, plain label nodes included. No command creates a node with an id that the user chose or that was derived from text.

**Device id (permanent):** 16 random bytes, generated once for each database copy and stored in the database. All programs on one device that open the same database share its device id: on a Mac, the CLI, the sync service and the app. The iOS app has its own.

A device id identifies one sequence of operations, so no two databases may ever write under the same device id (see Copies and device identity). This binds local graphs too, since their operations are kept and may be uploaded later.

**Graph id (permanent):** 16 random bytes, generated when the graph is created. It names the graph's prefix in object storage. Together with the graph's encryption key (see Encryption), it guards against syncing a database with another graph's remote.

**No operation names its graph (permanent).** No field of an operation or an action holds a graph id, so the logs of two graphs can be united. Segments, snapshots and statuses do name their graph, and an upload writes them for the remote it uploads to.

A graph keeps its id for good. A restore keeps it, and no command changes the id that a synced graph uses. A database takes another id in only one case: when it merges into another graph, it takes that graph's id (which is also how a graph moves to a new key; see Encryption). A copy of a database keeps the graph id; only its device id changes.

**Operation id (permanent):** `(device, seq)`. The seq is a counter for each device that starts at 1 and has no gaps. Operations of one device are applied in seq order, so one integer says what has been applied from it. The set of everything a device has applied is its **version vector**: for each device id, the highest seq applied. Every seq is one change (see Changes), so an entry may stand at any seq.

**Tag (permanent):** `(device, seq, index)`, where `index` is the position of an action in its operation's action array, counted from 0. Since a change is one operation, the index counts over the whole change. A tag identifies the fact that an add action or a set-data action creates: an add of an edge, an add of a node, or a data version.

## Integers

Every unsigned integer of format version 1 is below 2^63, so that it fits SQLite's signed 64-bit `INTEGER` exactly **(permanent)**. This covers seqs, sizes, action kinds, action indexes and segment ranges. An operation with a larger value in a known field, or a segment with one in its framing, is invalid. A value under a key that the reader doesn't know may be any CBOR, so the operation waits for an upgrade instead (see Unknown and invalid operations).

**Wall times are signed,** wherever they occur: in the clock of a change, in an add-node's time field, in a status and in a snapshot **(permanent)**. A wall time is milliseconds since the Unix epoch, at least −2^63 and below 2^63, and compares as a signed number. So a node can be older than 1970, and there is one kind of time. An operation with a wall time outside this range is invalid. Arithmetic on wall times, such as adding `maxDrift`, must not overflow.

The seq is in `1 ..< 2^63` in every format version **(permanent)**. An operation whose seq is out of this range has no identity (see Operations: Decoding).

The clock's counter is below 2^32 **(permanent)**.

## The hybrid logical clock

Every operation carries a timestamp `(wall, counter)` from a hybrid logical clock (HLC) **(permanent)**. `wall` is milliseconds since the Unix epoch, signed (see Integers), and `counter` is a 32-bit unsigned integer. Timestamps compare by `(wall, counter, device)`, with the device bytes compared lexicographically.

A change is one local event of the clock, and its one operation carries the timestamp. This makes the order total over changes, since a device never gives two changes one timestamp.

The clock state `(wall, counter)` is stored in the database. It advances in the same transaction that writes the change, so two programs that share a database cannot hand out the same timestamp. This holds in local graphs too.

- **Local event**, with `now` the physical clock: if `now > wall` the new state is `(now, 0)`, otherwise `(wall, counter + 1)`. If the counter would overflow, it is `(wall + 1, 0)` instead. The clock advances once for each change.
- **Receiving** a remote timestamp `(rw, rc)`: if `rw > now + maxDrift` and `(rw, rc)` is above the state, the change is deferred. A timestamp that the state has already reached can't move the clock's wall time, so a rebuild never waits for it, even if the device's time was set back. Otherwise the new state is the largest of `(now, 0)`, `(wall, counter + 1)` and `(rw, rc + 1)`, with the same overflow rule for each. A reader applies this rule, and judges drift, once for each change.

An invalid change is neither judged for drift nor used to advance the clock, since its timestamp cannot be trusted.

## What the clock is for

A change that could have seen another has a larger timestamp, assuming valid clock steps and a durable clock history. The [proof for time cuts](../storage-sync-verification.md#clock-order-and-drift) includes receiving a snapshot's maximum in place of its covered timestamps. On ordinary receipt, the incoming wall time can be at most `maxDrift` ahead of the receiver's physical clock. Old changes can be arbitrarily far behind.

No state of edges, node existence or data depends on the clock. It labels and orders data versions, gives nodes their times, and makes cuts of the history consistent.

**Cuts of the history (permanent).** A cut at a time `T` holds the changes whose timestamp is at or before `T`. It never holds part of a change, since a change is one operation. It never holds an effect without its cause, because a change that could have seen another has the larger timestamp. The times that add-node actions carry are information about nodes and don't affect cuts.

## Drift

**`maxDrift`** is 60 seconds. It is the receiver's policy, not part of any stored format, and can change without a migration.

A change too far ahead of the receiver's clock is deferred whole, never dropped. It waits until the known time `wall − maxDrift`, when the device wakes to apply it, with no polling. Later changes of the same device wait behind it.

A device must not apply a change that is too far ahead without advancing its clock. Its next edit could then get a smaller timestamp than a change it had seen, and a cut of the history could hold the edit without its cause. Capping the clock at `now + maxDrift` when receiving would break cuts in the same way.

The bound is small for these reasons:

- Without a bound, one device with a clock set far in the future would pull every device's clock there for good, and the wall time of every later timestamp would mean nothing.
- A larger bound admits changes from a faster device further into the future. That affects the labels of data versions, node times and cuts by time on every device.
- A smaller bound only delays changes: one stamped `d` ahead of the receiver's clock waits for `d − maxDrift`. The delay grows smoothly with the skew.

The skew that counts is between two devices, so a receiver whose clock is slow defers the changes of correct devices. A device whose clock ran fast keeps stamping ahead after its clock is corrected, because its clock never goes back. Those changes wait until real time reaches them.

Skew also spreads. Applying a fast device's change can move the receiver's next edit into the future, so other devices can defer it too. At exactly `now + maxDrift`, a counter of 2^32 − 1 makes the receive step carry into the next millisecond. A counter one lower can make the next local edit carry instead. Whether to delay steps to keep the resulting clock within the bound is unsettled. [OPEN: clock-counter-carry]

The engine records the offset between its clock and the `Date` header of object-storage responses, in `sync_state.clock_offset_ms`. The engine and the CLI warn when the offset exceeds half of `maxDrift`. The warning is a notice which explains that this device's edits will be delayed on other devices by the skew. The service also reports the number of deferred operations. The offset is only reported. It is never used to stamp or judge operations.

# Identifiers and clocks

## Identifiers

**Node id, or NID:** 12 base62 characters (`0`–`9`, `A`–`Z`, `a`–`z`), compared exactly. [OPEN: nid-normalization] The origin is `000000000000`. Every node field of an operation (node, source, label, sink) must be a NID **(permanent)**.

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

The ids of the other system nodes, including all the system labels, are not assigned yet. [OPEN: system-node-ids] They must be assigned once, and be the same in every program.

Every other new node gets a random id, plain label nodes included. No command creates a node with an id that the user chose or that was derived from text.

**Device id (permanent):** 16 random bytes, generated once for each database copy and stored in the database. [OPEN: operation-encoding] All programs on one device that open the same database share its device id: on a Mac, the CLI, the sync service and the app. The iOS app has its own.

A device id identifies one sequence of operations, so no two databases may ever write under the same device id (see Copies and device identity). This binds local graphs too, since their operations are kept and may be uploaded later.

**Graph id (permanent):** 16 random bytes, generated when the graph is created. [OPEN: graph-id-size] It names the graph's prefix in object storage. Together with the key records (see Encryption), it guards against syncing a database with another graph's remote.

**No operation names its graph (permanent).** No field of an operation or an action holds a graph id, so the logs of two graphs can be united. Segments, snapshots and statuses do name their graph, and an upload writes them for the remote it uploads to.

A graph keeps its id for good. A restore keeps it, a new key is a new key record under the same id, and no command changes the id that a synced graph uses. A database takes another id in only one case: when it merges into another graph, it takes that graph's id. A copy of a database keeps the graph id; only its device id changes.

**Operation id (permanent):** `(device, seq)`. The seq is a counter for each device that starts at 1 and has no gaps. Operations of one device are applied in seq order, so one integer says what has been applied from it. The set of everything a device has applied is its **version vector**: for each device id, the highest seq applied. An entry always stands at the end of a change (see Changes and groups).

**Tag (permanent):** `(device, seq, index)`, where `index` is the position of an action in its operation's action array, counted from 0. A tag identifies the fact that an add action or a set-data action creates: an add of an edge, an add of a node, or a data version.

## Integers

Every unsigned integer of format version 1 is below 2^63, so that it fits SQLite's signed 64-bit `INTEGER` exactly **(permanent)**. [OPEN: integer-range] This covers seqs, wall times, sizes, action kinds, action indexes and segment ranges. [OPEN: integer-range] An operation or segment with a larger value is invalid. [OPEN: integer-range]

The seq is in `1 ..< 2^63` in every format version **(permanent)**. [OPEN: integer-range] An operation whose seq is out of this range has no identity (see Operations: Decoding). [OPEN: integer-range]

The clock's counter is below 2^32 **(permanent)**.

## The hybrid logical clock

Every operation carries a timestamp `(wall, counter)` from a hybrid logical clock (HLC) **(permanent)**. `wall` is milliseconds since the Unix epoch, and `counter` is a 32-bit unsigned integer. Timestamps compare by `(wall, counter, device)`, with the device bytes compared lexicographically.

A change is one local event of the clock, however many operations it is written as, and all of them carry its timestamp **(permanent)**. [OPEN: change-timestamps] This makes the order total over changes. A device never gives two changes one timestamp, so two operations of one device with one timestamp are parts of one group, ordered by seq. [OPEN: change-timestamps]

The clock state `(wall, counter)` is stored in the database. It advances in the same transaction that writes the change, so two programs that share a database cannot hand out the same timestamp. This holds in local graphs too.

- **Local event**, with `now` the physical clock: if `now > wall` the new state is `(now, 0)`, otherwise `(wall, counter + 1)`. If the counter would overflow, it is `(wall + 1, 0)` instead. The clock advances once for each change. [OPEN: change-timestamps]
- **Receiving** a remote timestamp `(rw, rc)`: if `rw > now + maxDrift`, the change is deferred. Otherwise the new state is the largest of `(now, 0)`, `(wall, counter + 1)` and `(rw, rc + 1)`, with the same overflow rule for each. A reader applies this rule, and judges drift, once for each change. [OPEN: change-timestamps]

An invalid change is neither judged for drift nor used to advance the clock, since its timestamp cannot be trusted.

## What the clock is for

The clock guarantees that a change that could have seen another has a larger timestamp. It also keeps the timestamps of the changes a device applies within `maxDrift` of that device's real time.

No state of edges, node existence or data depends on the clock. It labels and orders data versions, gives nodes their times, and makes cuts of the history consistent.

**Cuts of the history (permanent).** A cut at a time `T` holds the changes whose timestamp is at or before `T`. [OPEN: change-timestamps] It never holds part of a change. [OPEN: change-timestamps] It never holds an effect without its cause, because a change that could have seen another has the larger timestamp. The times that add-node actions carry are information about nodes and don't affect cuts.

## Drift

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

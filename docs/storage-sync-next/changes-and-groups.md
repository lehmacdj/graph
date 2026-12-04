# Changes and groups

## The transaction model

A **change** is the graph's unit of atomicity: an ordered list of actions that one device makes in one local transaction. Changes are what the graph's history is made of, and the rules below say nothing about where a change comes from.

- Every device applies a change whole, in one transaction, or not at all. No device sees part of a change or bases an edit on part of one.
- A change's actions apply in the order the change makes them, and a device's changes apply in the order it made them.
- A change has no size limit. It is written as one operation or, when it does not fit in one, as a group (see Groups).
- Stored operations record only where each change starts and ends. A reader never needs to know what made a change.

## Mapping commands to changes

Which edits make up one change is the writer's choice. The format does not depend on it: a different mapping would change only the changes written afterwards. [OPEN: one-command-one-change]

One command is one change, and so is one user action in the app. [OPEN: one-command-one-change] Commands that run other commands make one change for each command they run:

- Each command of a `;` sequence is its own change. [OPEN: one-command-one-change]
- `at p cmd` runs `cmd` at each target of `p`, as a change of its own for each target. [OPEN: one-command-one-change]
- A URL import belongs to the change of the command that names the URL. Inside `at`, each target's import belongs to that target's change. So a failed command leaves nothing in the log. The downloaded blob may stay in the local blob store without an operation.

## Groups

A **group** is a run of at least two consecutive operations of one device, seqs `first` through `last`, that together are one change. A group is only how a change too large for one operation is encoded: a writer never chooses to make one, and a group means nothing beyond the change it carries. Each of them is a **part** and carries `[first, last]` in key 6 **(permanent)**. [OPEN: groups-design-base] [OPEN: group-marker] An operation that is a whole change carries no key 6 **(permanent)**. [OPEN: groups-design-base] [OPEN: group-marker]

Every part carries the change's timestamp in keys 3 and 4, the same in every part **(permanent)**. [OPEN: change-timestamps]

A reader holds a group's parts until all of them have arrived, and then applies the whole group in one transaction. [OPEN: groups-design-base] Writing and applying changes says how.

## Writing a group

- All parts of a group are written in the change's one local transaction.
- The change's actions, in the order the change makes them, are cut greedily into parts. Each part takes the next actions for as long as its encoding, key 6 included, stays within 4 MiB. [OPEN: operation-limit]
- A writer cuts before it knows the change's last seq. Key 6 takes 4 to 20 bytes, depending on the two seqs, so the writer counts 20 bytes for it when it measures a part. The parts can be encoded only once the last seq is known, which is at commit. [OPEN: group-marker]
- Implementations need not cut at the same places, and a reader must not assume where the cuts are.

A change's actions apply in order: its operations in seq order, and the actions of each operation in array order. So a part may remove a tag that an earlier part added, and a set-data in a later part may replace a version that an earlier part set. A tag refers to the operation that holds its action, not to the group.

## Where changes start and end

A device's operations divide into changes from seq 1 on. The division depends only on their bytes, so every reader agrees on it **(permanent)**. [OPEN: groups-design-base] The next change starts right after the one before it ends.

The change that starts at seq `b` is found like this **(permanent)**: [OPEN: groups-design-base]

- **Operation `b` is valid and carries `[b, l]`.** Take the run of operations from `b` on that are valid and carry exactly `[b, l]` and the timestamp of operation `b`, up to `l` at most. If the run reaches `l`, it is a **valid group**, and the change ends at `l`. If it stops at some `m < l`, operations `b` through `m` are an **invalid group**, and the change ends at `m`. [OPEN: group-wrong-last] [OPEN: group-marker] [OPEN: change-timestamps]
- **Otherwise**, operation `b` alone is the change. It is an ordinary operation, an invalid operation or a stray part. [OPEN: group-marker]

A **stray part** is an operation that carries key 6 with a `first` other than its own seq and stands where a change starts. [OPEN: group-marker] It is a change by itself, and it applies as if it had no actions **(permanent)**. [OPEN: group-marker] No part of a group ever applies without the rest, even when parts reach the bucket in some way that the protocol does not allow.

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

## Where version vectors and heads stand

A version vector entry only ever stands at the end of a change of its device: in the local database, in a snapshot and in a status. [OPEN: groups-design-base]

**A head never splits a change (permanent).** A device announces only at the end of a change, and every head written for another device, by a restore or a union, stands at the end of a whole change.

A reader that finds that the change it would apply next reaches beyond the device's head holds what it has, applies nothing of it, and waits for the head to move, as for a gap. [OPEN: groups-design-base]

## Forms and unknown parts

- The trimmed form of a part is the same operation as the part. Trimming changes nothing outside key 5, and not the number of actions, so it never moves the end of a change or makes a group valid or invalid. A reader applies a group from whatever form of each part it holds.
- A part that waits for an upgrade holds back its whole change and every later operation of its device. That is a part of an unknown format version, or with an action kind or map key that the reader doesn't know (see Unknown and invalid operations).
- A part in a segment sealed with a key the reader doesn't hold holds back the same operations, until the key arrives.

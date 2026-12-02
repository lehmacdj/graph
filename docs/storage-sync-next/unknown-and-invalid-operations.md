# Unknown and invalid operations

## How a reader classifies an operation

The first row that fits decides:

| What the reader finds | What happens |
|---|---|
| no identity | the segment that holds it is invalid |
| a format version it doesn't know | it waits for an upgrade |
| version 1, with an action kind or map key it doesn't know, in the operation or in an action | it waits for an upgrade [OPEN: invalid-and-unknown] |
| version 1, and anything else is wrong | it is invalid, and applies as nothing |
| version 1, and nothing is wrong | it is valid |

An operation that has both an unknown kind or key and a known field that breaks a rule waits for an upgrade. The program that knows the kind or key then finds it invalid. [OPEN: invalid-and-unknown]

## Invalid operations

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

## Unknown operations wait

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

## Changing the format later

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

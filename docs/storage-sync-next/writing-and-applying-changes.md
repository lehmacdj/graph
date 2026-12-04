# Writing and applying changes

A **change** is a list of actions that one device makes in one local transaction (see Changes and groups: The transaction model). It is written, and applied on every other device, whole and in one transaction. A change is one operation or, if it doesn't fit in one, a group. [OPEN: groups-design-base]

## Writing a change

In both modes, one write transaction does all of the following:

1. It makes the checks every write transaction makes (see Local database: Connections and transactions).
2. It advances the clock once, as one local event, however many operations the change takes. Each of them carries the change's timestamp. [OPEN: change-timestamps]
3. It applies the change's actions to the tables in order, by the same rules as for received changes, and updates the node times.
4. It encodes the change as one operation or as a group. A group's parts are encoded at commit, when the change's last seq is known. [OPEN: group-marker]
5. It decodes and validates what it encoded: each operation, and the group as a whole. It uses the same code that validates received operations. If anything fails, it rolls the change back and gives a readable error that keeps the code. This keeps a writer's bug out of the log, where later changes would build on it. [OPEN: check-change-when-written] It can't catch a bug in that validation code itself: the writer's check, the engine's check before uploading and every reader of the same implementation pass it alike, while the other implementation may not. [OPEN: check-change-when-written]
6. It appends the change's rows to `op` and moves `next_seq` past the change's last seq.
7. It sets the own device's `version_vector` entry to the change's last seq, but only if the entry was the seq just before the change's first (no entry counts as 0). This always holds outside maintenance. The check keeps a write from hiding own operations that a rebuild has yet to download.

A transaction that changes nothing writes no operation.

After a commit in synced mode, the writer posts the Darwin notification `io.github.lehmacdj.graph.changed`, so that the engine learns of the change without polling. The engine also scans when it starts.

**Before uploading**, the engine also decodes and validates every own operation, including those that `ge` wrote. Before it uploads the first part of a group, it checks the whole group: every part is in `op` and valid, and all the parts carry exactly the same marker and timestamp. [OPEN: group-marker] [OPEN: change-timestamps] A change that fails was written by a buggy program. The engine doesn't upload it, records the error and uploads nothing more until it is fixed. No other device has seen the change, so its writer may still replace it under the same seqs.

After a downgrade, `op` may hold own operations that have a format version, kind or key that the program doesn't know. They are neither valid nor invalid to it. Whether it uploads them, waits for an upgrade or does something else is not settled. Nor is how it renumbers them if it takes a new identity, since it can't rewrite references that it doesn't understand. [OPEN: own-operations-after-downgrade]

## Applying a change

Only the engine applies received changes and retries deferred ones. Clients never do, so opening a graph to read it never writes.

A device applies each other device's changes in seq order, each whole and in one transaction. Changes of different devices may arrive in any order, so a removal may arrive before the add it removes. Let `v` be the version vector entry for a device (0 if there is none) and `h` the head read for it. Only the change that starts at `v + 1` can apply. Only operations at or below `h` are fetched and applied (see Discovery and upload).

### Receiving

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

A replay can meet such a run at the end of a device's `op` rows, although it was applied before, because the next operation is in `deferred` or no longer on the device. What the replay does then is not settled. The group applies as nothing either way, but the version vector entry may end up lower than before. For the device's own id, that would also stop later writes from advancing the entry. [OPEN: group-wrong-last] If the replay reads only `op` rows and then retries `deferred` alone, the device stays behind the run until a discovery downloads the run again, and a local graph, which never downloads, stays there. [OPEN: replay-run-at-log-end] Whether the replay also reads the next operation from `deferred` is a question of its own. [OPEN: replay-run-at-log-end]

**A head never splits a change (permanent).** Devices announce only at the end of a change, and every head that a restore or a union writes stands at the end of one. If the change at `v + 1` reaches beyond `h`, the reader holds what it has, applies none of it and waits for the head to move, as at a gap.

### The steps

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

## After an upgrade

When a change waits for an upgrade, the engine records `upgrade needed`, also when only one operation waits. `ge sync status` and the app say "N changes from <device> wait for an update".

After the upgrade, the engine retries `deferred`. A change that waited for the upgrade now applies whole, by the ordinary rules, and the device's later changes follow it. If the newer reader finds the change invalid, it applies it as nothing, as every device does.

Nothing is ever applied twice. Whatever the version vector covers has already had its whole effect. After the upgrade, the engine says once which devices' waiting changes applied. There is no list of affected nodes.

## Long transactions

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

## Waiting writers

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

## Tombstones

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

# Writing and applying changes

A **change** is a list of actions that one device makes in one local transaction (see Changes: The transaction model). It is written, and applied on every other device, whole and in one transaction. A change is one operation.

## Writing a change

In both modes, one write transaction does all of the following:

1. It makes the checks every write transaction makes (see Local database: Connections and transactions).
2. It advances the clock once, as one local event. The change's operation carries the timestamp.
3. It applies the change's actions to the tables in order, by the same rules as for received changes, and updates the node times.
4. It encodes the change as one operation, tagging each action `(device, seq, index)` as it makes it. It buffers the encoded actions in rows of the transaction, each at most the item cap (see Local database: Schema). At commit it writes the operation's header, whose action count is known only then, and the import flag after the actions, each as a row of its own, so that no action row is cut again.
5. It decodes and validates what it encoded, with the same code that validates received operations. If anything fails, it rolls the change back and gives a readable error that keeps the code. This keeps a writer's bug out of the log, where later changes would build on it. It is an assertion: a correct writer never fails it. It can't catch a bug in that validation code itself: the writer's check, the engine's check before uploading and every reader of the same implementation pass it alike, while the other implementation may not.
6. It appends the change's operation to `op` and moves `next_seq` past its seq.
7. It sets the own device's `version_vector` entry to the change's seq, but only if the entry was the seq just before it (no entry counts as 0). This always holds outside maintenance. The check keeps a write from hiding own operations that a rebuild has yet to download.

A transaction that changes nothing writes no operation. A change whose operation would be larger than 512 MiB is refused (see Operations: Limits).

After a commit, in both modes, the writer posts the Darwin notification `io.github.lehmacdj.graph.changed`, so that the engine and other programs that have the graph open learn of the change without polling. The engine also scans when it starts.

**Before uploading**, the engine also decodes and validates every own operation, including those that `ge` wrote. A change that fails was written by a buggy program. The engine uploads neither it nor anything after it, and keeps everything (see Unknown and invalid operations: Checks before uploading).

`op` holds no own operation that the program can't read, since a program refuses a database that a newer one has written such an operation to (see Local database).

## Applying a change

Only the engine applies received changes and retries deferred ones. Clients never do, so opening a graph to read it never writes.

A device applies each other device's changes in seq order, each whole and in one transaction. Changes of different devices may arrive in any order, so a removal may arrive before the add it removes. Let `v` be the version vector entry for a device (0 if there is none) and `h` the head read for it. Only the change at `v + 1` can apply. Only operations at or below `h` are fetched and applied (see Discovery and upload).

### Receiving

Each received operation of that device is handled as follows. A fetched segment reaches the database only once it has opened whole and passed its checks (see Object storage: Segments).

- **If the bucket holds two different operations at its seq,** in valid segments through the head and above `v`, the reader applies neither, and nothing later from that device. What it already holds of them stays in `deferred`, since it may be the only copy. It adds a `copy diverged` notice that names the device, the seq and both objects. Changes of other devices go on. This ends only when one of the two histories is deleted from the bucket (see Copies and device identity: Two histories in the bucket). A reader that saw only one of them applies it, and compares no more after that (see Copies and device identity).
- **At or below `v`,** it is a duplicate. It is skipped, and removed from `deferred` if it is there.
- **Of an unknown format version,** it waits in `deferred` with reason `unknown format version N`, and so does everything after it. Deferral reads only the version, device and seq, since other keys may mean something else. [Comparing two encodings](operations.md#comparing-operations) compares their bytes.
- **With an action kind or a map key that the reader doesn't know,** in the operation or in an action, it waits in `deferred` with reason `unknown kind or key`, and so does everything after it. An operation is never applied in part. An operation that also breaks a rule for a known field waits too.
- **Above `v + 1`,** it waits in `deferred` with reason `gap`.

These, together with `clock drift` below, are all the values of `deferred.reason`. An operation that is already in `deferred` need not be fetched again, so a segment whose operations are all there isn't fetched again, apart from the exceptions under Discovery and upload (Discovery).

**Before waiting changes of another device apply,** the engine compares them with the valid segments that hold their seqs, through the head. It does so in every discovery, or again whenever the listed segments change. From the first seq at which a segment holds a different operation, nothing of that device applies, and a `copy diverged` notice names `ge sync rebuild <dir> --from-remote`. If no segment holds the seq, the waiting change applies. A rebuild from the own log stops at the same places. While the device's status is absent, junk or of a newer version, its waiting changes go on waiting. [AGENT CHOICE: hold-differing-waiting-changes]

Only operations at or below `h` apply. The device's own changes, and those that wait under its earlier ids, which a rebuild applies again, and every change in a local graph are exempt, since no head limits them. A reader that has the operation at `v + 1` above `h` holds it, applies nothing and waits for the head to move, as at a gap.

### The steps

Once the change at `v + 1` is there and doesn't wait for an upgrade:

- **If it is invalid,** it is applied as if it had no actions. The version vector advances past it. It counts in `sync_state.invalid_ops`, and the engine records the error in `last_error` and adds an `invalid operation` notice. Its timestamp can't be trusted, so it isn't checked against `maxDrift` and doesn't move the clock. A device that keeps the full log keeps its bytes in `op`.
- **If its timestamp is more than `maxDrift` ahead of the receiver's time, and above its stored clock,** the whole change waits in `deferred` with reason `clock drift` until the known time `wall − maxDrift`. If the change is already in `op`, as it can be after a rebuild, it waits there. The engine wakes at that time, so it doesn't poll. The device's later changes wait behind it. Applying the change without advancing the clock is not allowed: the next local edit could get a smaller timestamp than the change it follows.
- **Otherwise,** it is applied in one transaction:
  1. Keep its operation in `op` if the device keeps the full log. Then apply its actions in array order.
  2. Update the times of the nodes that the change touched. Advance the version vector entry to the change's seq. Advance the clock once, by the receive rule, from the change's timestamp. Delete the change from `deferred`.

Applying an action:

- **add edge** or **add node:** insert the tag, unless it is tombstoned.
- **remove edge** or **remove node:** kill each listed tag.
- **set data:** first kill each tag in its replaces list. Then insert the version, with its tag, hash, size, inline content if it has any, and the operation's timestamp, unless its own tag is tombstoned. This order only matters when a set-data lists its own tag, which a correct writer never does. Keeping the order fixed makes every reader agree.

Killing a tag deletes its row wherever it is (`edge`, `node` or `data`) and inserts it into `tombstone`. The tag may be one that hasn't arrived or never will. No step compares timestamps to choose a version.

After applying, the engine retries waiting changes that may now apply, and posts the change notification after it commits. Changes no larger than the item cap may share a transaction, in batches of about a second. A larger change gets a transaction of its own, announced as a long write (see Long transactions). Until that transaction commits, other processes read the state before the change. Splitting a change over several transactions was rejected, because every query would have to filter out the part that isn't visible yet.

A later engine may apply each round's downloaded operations merged by timestamp, so that a label's use rarely arrives before the label. This is engine policy, not part of version 1. It must skip an operation that can't apply yet instead of waiting for it, one device's slow download must not hold back the others, and changes must still apply whole.

## After an upgrade

When a change waits for an upgrade, the engine records `upgrade needed`. `ge sync status` and the app say "N changes from <device> wait for an update".

After the upgrade, the engine retries the waiting changes, in `deferred` and in `op`. A change that waited for the upgrade now applies whole, by the ordinary rules, and the device's later changes follow it. If the newer reader finds the change invalid, it applies it as nothing, as every device does.

Nothing is ever applied twice. Whatever the version vector covers has already had its whole effect. After the upgrade, the engine says once which devices' waiting changes applied. There is no list of affected nodes.

## Long transactions

These transactions may hold the write lock for longer than about a second, because each writes or applies one change that must appear whole, or replaces the database's identity whole:

- a command or an app action that makes a large change;
- applying another device's large change, including one that a union or a restore brought in;
- replaying a large change from the local log during a rebuild;
- applying a large change that waited for an upgrade;
- renumbering many own operations after a difference in the bucket.

A **large** change is one whose operation is larger than the item cap. [AGENT CHOICE: large-change-threshold] All other long work is split. Small changes are applied in batches of about a second, and snapshot loads and backfill insert in batches. An import of node files writes its graph in a directory that no other process opens until the graph is complete, so it blocks nobody.

**Disk space.** A long transaction can grow the WAL to about twelve times the size of the change's operations, if the changed rows are spread over a large graph. Before the engine applies a large change, it checks that the volume has about that much free space. If not, it records a readable error, such as "applying a change of 540 MB from <device> needs about 6.5 GB of free space", and retries with the download backoff. [AGENT CHOICE: long-write-lock]

**Size limit.** Writers refuse a change whose operation is larger than 512 MiB, with a readable error that keeps the code. A writer warns when a change it writes grows beyond 64 MiB, and the change goes ahead. [AGENT CHOICE: large-change-warning] Large changes need no confirmation beyond the one that `mg` asks for (see Commands that rearrange facts).

**On iOS,** the embedded engine may apply a change of any size in any session. If the session ends before the transaction commits, the change rolls back, and the engine applies it again from the start in a later session. Nothing is lost but the work. A change that doesn't fit in a background session is applied when the app is in the foreground. [AGENT CHOICE: ios-large-changes]

**Reading in the engine's process.** A program that both runs the engine and reads the graph, such as the iOS app, reads through a connection other than the engine's. Its reads then go on, on the committed state, while the engine applies a large change. [AGENT CHOICE: long-write-lock]

## Waiting writers

**Long writes are announced** through a lock file, `<graph>/long-write.lock`. [AGENT CHOICE: long-write-lock] A process that has begun its write transaction (after `BEGIN IMMEDIATE`) takes an exclusive `flock` on the file as soon as it knows that the transaction may be long. It keeps the lock until the transaction ends. It knows this:

- before it applies or replaces a large operation;
- when a change it writes grows beyond the item cap;
- at the start of each of the other long transactions.

Only the holder of the write lock asks for the file exclusively, and no process holds the file shared while it waits for the database. So taking it can't deadlock. [AGENT CHOICE: long-write-lock]

A process whose `BEGIN IMMEDIATE` fails after the busy timeout tries to take the file shared, without blocking: [AGENT CHOICE: blocked-writers-wait]

- **If it gets the lock,** no long write is running. It releases the lock at once and fails with the error "database is locked". Ordinary contention thus still fails quickly, so a transaction that is long by mistake gets noticed.
- **Otherwise,** it says "waiting for a large change to the graph to finish being written; this can take minutes". It waits for a shared lock, and the user can interrupt the wait. When it gets the lock, it releases it at once and begins again.

Readers never wait. The kernel releases the lock if its holder crashes, which is why it is a file. It isn't a channel between processes. `flock` locks belong to an open file description, so every connection that may wait must open the file itself. The iOS app's own connection and its engine are in one process, and wouldn't exclude each other through a shared descriptor. If a command computes for more than 5 seconds before its change grows beyond the item cap, writers that wait for it still fail with "database is locked". [AGENT CHOICE: long-write-lock]

`ge sync status` and the app show deferred operations by reason, and whether a long write is running.

## Tombstones

A tombstone records that a tag was killed, so that a late add of that tag stays dead. It matters only while the add can still be applied. Once the version vector covers the add's operation, that operation is never applied again. A rebuild empties the tables first, so it needs no old tombstones.

Version 1 doesn't delete tombstones. [AGENT CHOICE: tombstone-pruning] Pruning is local and needs no retirement. Devices that prune and devices that don't can sync with each other, and keeping a covered tombstone is harmless. Whichever program deletes tombstones must do so outside maintenance, and may delete only those whose tag the version vector covers and whose operation is not an own operation, or one waiting under an earlier id, that has yet to be announced. This applies to data tags too, and to both modes:

```sql
DELETE FROM tombstone
WHERE seq <= (SELECT v.seq FROM version_vector v
              WHERE v.device = tombstone.device)
  AND NOT (device = :own_device AND seq > :uploaded_seq)
  -- and the same for each id in sync_state.waiting_ids, through its last seq
  ;
```

The last condition protects operations that a difference in the bucket may still renumber. A condition that kept every tombstone whose operation is in `op` would never prune anything on a device that keeps the full log.

Snapshots hold only uncovered tombstones (see Compaction and snapshots), so a device that started from one never had the others. Comparisons of two devices' states, for example in tests, therefore compare only uncovered tombstones.

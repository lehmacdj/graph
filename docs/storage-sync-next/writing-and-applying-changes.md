# Writing and applying changes

A change is written, and applied on every other device, whole and in one transaction (see Operations).

## Writing a change

In both modes, one write transaction does all of the following:

1. It makes the checks every write transaction makes (see Local database: Connections and transactions).
2. It inserts the change's row in `change`, without an id and in state 3, which gives the change its local number. So an action that kills a tag of the same change leaves no tombstone.
3. It advances the clock once, as one local event. The change carries the timestamp.
4. It applies the change's actions to the tables in order, by the same rules as for received changes, and updates the node times. It encodes and hashes each action as it makes it, and buffers the encoded actions in rows of the transaction, each at most the item cap. Before it applies an action with a list of tags, it checks each tag: it refuses the change if a tag belongs to a live row of another fact than the action names, or to a change that isn't applied here. A tag that is no longer live passes, since a user may save over a version that has been replaced meanwhile. So a writer's bug can't delete an unrelated fact by a wrong tag. The check doesn't notice an action that names the wrong fact with that fact's own tags, and doesn't help if the tables are damaged. [AGENT CHOICE: writers-check-tags]
5. At commit it writes the parts that it knows only then: the map's header with the number of actions before the actions, and the import flag, the random bytes, the program and the zone after them, as rows of their own, so that no action row is cut again. It computes the id, and fills in the change's row, with `not_sent = 1`. It records the change in `meta.previous`.
6. It decodes and validates what it encoded, with the same code that validates received changes. If anything fails, it rolls the change back and gives a readable error that keeps the code. This keeps a writer's bug out of the log, where later changes would build on it. It is an assertion: a correct writer never fails it.

A transaction that changes nothing writes no change. A change larger than 512 MiB is refused (see Operations: Limits).

The commit is flushed to disk before the command reports success (see Local database: Durability). After it, in both modes, the writer posts the Darwin notification `io.github.lehmacdj.graph.changed`, so that the engine and other programs that have the graph open learn of the change without polling. The engine also scans when it starts.

## Applying a change

Only the engine applies received changes and retries those that wait. Clients never do.

**Changes apply in any order,** each whole and in one transaction. Nothing waits for an earlier change of the same device, so a removal may arrive before the add it removes, and the tables are the same in the end **(permanent)**. [AGENT CHOICE: details-of-hash-names]

### Receiving

A fetched segment reaches the database only once it has opened whole and passed its checks (see Object storage: Segments). For each change in it, the engine computes the id and looks it up in `change`:

- **It is there** in any state but 0: the device has it already, and it is skipped.
- **It has no id:** it is skipped with a notice.
- **Otherwise** its bytes are stored, and it is classified (see Unknown and invalid operations). If it waits for an upgrade, it gets state 2. If it is invalid, it gets state 4 and has no other effect, except that tombstones of its tags are deleted, since those tags never exist. Otherwise it is applied by the steps below, whatever its timestamp.

**The changes of a segment, the rows of `segment_change` and the row of `segment` are saved together,** in one transaction. So a crash can't leave a segment marked as read whose changes are missing. If a segment is too much for one transaction of about a second, its changes go first, and its row and the last of them in the last transaction.

### The steps

1. Apply the change's actions in array order.
2. Update the times of the nodes that the change touched.
3. Advance the clock once, by the receive rule, from the change's timestamp.
4. Delete the tombstones of the change's own tags, and set its state to 3.

Applying an action:

- **add edge** or **add node:** insert the tag, unless it is tombstoned.
- **remove edge** or **remove node:** kill each listed tag.
- **set data:** kill each tag in its replaces list, and insert the version, with its tag, hash, size and inline content if it has any, unless its own tag is tombstoned.
Killing a tag deletes its row wherever it is (`edge`, `node` or `data`). If the tag's change isn't in state 3 or 4, it also inserts the tag into `tombstone`. For a tag of the change that is being applied, it inserts none, since step 4 would delete it. The tag may be one that hasn't arrived or never will. No step compares timestamps to choose a version.

The engine posts the change notification after it commits. Changes no larger than the item cap may share a transaction, in batches whose size is limited (see Waiting writers). A larger change gets a transaction of its own, announced as a long write (see Long transactions). Until that transaction commits, other processes read the state before the change. Splitting a change over several transactions was rejected, because every query would have to filter out the part that isn't visible yet.

A later engine may apply each round's downloaded changes in the order of their timestamps, so that a label's use rarely arrives before the label. This is engine policy, not part of version 1.

## After an upgrade

After an upgrade, the engine classifies the changes in state 2 again and applies those that the new program knows, by the ordinary rules. It says which devices' waiting changes applied. If `sync_state.repair_unread` is set and no change waits any more, it adds the notice `repair again`, which asks for another repair, since the earlier one couldn't tell which files these changes need (see Rebuilding and recovery: The repair). The engine then clears the key.

## Long transactions

These transactions may hold the write lock for longer than about a second, because each writes or applies one change that must appear whole, or prepares work that must not be seen half done:

- a command or an app action that makes a large change;
- applying another device's large change;
- replaying a large change from the local log during a rebuild;
- applying a large change that waited for an upgrade;
- marking what has to be sent again or looked at, when a repair begins or a graph gets another bucket;
- emptying the tables for a rebuild;
- dropping the records of segments that are gone from the bucket.

A **large** change is one that is larger than the item cap. [AGENT CHOICE: large-change-threshold] That is also the size from which a change is stored in rows and decoded through a window (see Local database: Schema), so one size marks both. [AGENT CHOICE: large-change-threshold] All other long work is split. A large change isn't applied in stages that stay hidden until the last one: that would be a second representation of the state, which every query would have to filter. Small changes are applied in batches, which are limited by the number of changes as well as by their size (see Waiting writers), so that thousands of tiny ones, or entries without an id, don't make one long transaction. An import of node files writes its graph in a directory that no other process opens until the graph is complete, so it blocks nobody.

**Disk space.** A long transaction can grow the WAL to about twelve times the size of the change, if the changed rows are spread over a large graph. Before the engine applies a large change, it checks that the volume has about that much free space. If not, it records a readable error, such as "applying a change of 540 MB from <device> needs about 6.5 GB of free space", and retries with the download backoff. [AGENT CHOICE: long-write-lock] Other changes go on applying meanwhile, since changes apply in any order. The same holds for any change that can't be applied now, for example because its stored bytes are damaged.

**Size limit.** Writers refuse a change that is larger than 512 MiB, with a readable error that keeps the code. A writer warns when a change it writes is larger than 64 MiB, and the change goes ahead. [AGENT CHOICE: large-change-warning] Large changes need no confirmation beyond the one that `mg` asks for (see Commands that rearrange facts).

**On iOS,** the embedded engine may apply a change of any size in any session. If the session ends before the transaction commits, the change rolls back, and the engine applies it again from the start in a later session. Nothing is lost but the work. A change that doesn't fit in a background session is applied when the app is in the foreground. [AGENT CHOICE: ios-large-changes] A rule that keeps large changes for the foreground or a `BGProcessingTask` needs a size, and iOS hasn't been measured for one. [AGENT CHOICE: ios-large-changes]

**Reading in the engine's process.** A program that both runs the engine and reads the graph, such as the iOS app, reads through a connection other than the engine's. Its reads then go on, on the committed state, while the engine applies a large change. [AGENT CHOICE: long-write-lock]

## Waiting writers

**Long writes are announced** through a lock file, `<graph>/long-write.lock`. [AGENT CHOICE: long-write-lock] A process that has begun its write transaction (after `BEGIN IMMEDIATE`) takes an exclusive `flock` on the file as soon as it knows that the transaction may be long. It keeps the lock until the transaction ends. It knows this:

- before it applies a large change;
- before it marks what has to be sent again or looked at, empties the tables for a rebuild, or drops the records of segments that are gone;
- when a change it writes grows beyond the item cap.

**An edit that waits is announced too,** through a second lock file, `<graph>/waiting-edit.lock`. A process whose edit finds the database busy holds it shared until its transaction has begun. SQLite's waiting writers have no queue: they sleep between their tries, and can miss each moment between two transactions of the engine. [AGENT CHOICE: blocked-writers-wait]

**The engine lets a waiting edit go first.** Once its transaction for received changes has begun, and before it writes, it looks whether somebody holds that lock. If so, it rolls back and tries again. After 5 seconds it stops looking, so that neither a stopped program nor edits without end hold up sync for good, and has another 5 seconds to begin. It then gives up until its next round. While others may write, one of its transactions has at most 100 changes or 128 KiB, unless a single change is larger. A join and a rebuild keep transactions of about a second and look for no edit, since nobody else may write then. [AGENT CHOICE: blocked-writers-wait] Letting edits go first makes receiving thousands of small changes three to four and a half times as slow. That is accepted, since an edit of a person is worth more than fast receiving. [AGENT CHOICE: blocked-writers-wait]

**All writers wait in the same way.** They try to begin again and again, and look at the lock files between the tries: [AGENT CHOICE: blocked-writers-wait]

- **An edit** says after 5 seconds that it waits, and fails after about 30 seconds with a readable error. Only the time counts in which it is the next one of its program, since a program's edits keep their order. Other writers fail after 5 seconds. So a transaction that is long by mistake still gets noticed.
- **While a long write is announced,** nobody gives up. The message says that a lot is being written to the graph and that this can take minutes. The app adds that it has to stay open, since the latest edits may otherwise be lost: nothing keeps an edit on disk that isn't written yet. On iOS, the app asks for time in the background until it is.
- **Ending the wait.** In `ge`, the user can interrupt it. In the app, an edit that waits can't be cancelled. The wait is rare and ends by itself. Whoever is cancelled while it waits writes nothing, except a rebuild that has begun, which goes on.

**The locks are only advice.** No process waits for one of the two files, since a stopped program could hold it for good. A program that can't make or lock a file goes on without it. The kernel releases a lock if its holder crashes, which is why they are files. They aren't channels between processes. `flock` locks belong to an open file description, so every connection opens the files itself. The iOS app's own connection and its engine are in one process, and wouldn't see each other through a shared descriptor. Readers never wait. [AGENT CHOICE: long-write-lock]

`ge sync status` and the app show waiting changes by reason, and whether a long write is running.

## Tombstones

A tombstone records that a tag was killed whose change hasn't been applied yet, so that a late add of that tag stays dead. That the change was received isn't enough, since it may wait. Once the change is applied, it never applies again, and its tombstones go. [AGENT CHOICE: tombstone-pruning] So the table holds only what is still needed. A removal can name a change that never arrives. Its tombstone then stays, which is harmless.

# Choices made by agents

**The owner decided none of these** and can come back to any of them. Agents may choose what can change at any time, and settle rules of internal correctness. An agent's choice is never recorded as the owner's, and it doesn't become the owner's because time has passed. Anything the owner has said they want to think about, or that has no recommendation, stays open.

An ordinary edge or data version that a command writes does not by itself rule out a choice. A choice is ruled out, and the item goes to the owner, usually in an earlier group, if changing it later would mean rewriting stored data or reading it differently, if devices must agree on it, if it could lose data, if it would be written by the migration, or if it would replace a decision of the owner's. These six choices depend on reading the condition that way: `mg-discarded-types`, `types-and-extensions-together`, `split-without-conflict`, `split-and-deletions`, `version-order` and `type-detection-on-two-platforms`.

## lone-deletion-versions

- **Chosen:** A deletion that is a node's only current version stays in the local tables. No device drops it on its own. Deleting a node writes one only if the node had data (see Merge semantics: Deleting a node).
- **Instead of:**
  - *Let each device drop a lone deletion once every device has it.* This saves one small row for each node whose data was deleted. It isn't safe as a local step. Devices drop at different times. Suppose B has dropped deletion `d` and A has not. B writes a new version `v`, and can no longer list `d` in its replaces list. A then holds `d` and `v` and shows a conflict, while B holds only `v`, and nothing makes them agree again.
  - *Remove them with ordinary operations.* A change could list the tags of lone deletions, once every device that isn't retired has them. Every device would then drop the same rows. But it adds operations to the history for good, to save small local rows.
  - *Let a deletion only kill versions and leave no row.* A concurrent edit would then win silently, against the decided rule that deleting against an edit is a conflict. So this isn't a real alternative.
- **Why:** Keeping them needs no rule at all. Every device that has applied the same operations then has the same current versions. The cost is under 100 bytes a row, so 10,000 deleted nodes take under 1 MB (an estimate, not measured).
- **To change it later:** Keeping the rows changes no stored operation, so a later program can still decide to remove them. The method with ordinary operations, above, needs no format change or migration. Version 1 already defines removals that kill data versions, and every device would apply them alike. Dropping rows locally would need a new rule that makes all devices agree first, so it should not be added as a local policy.

## rebuild-local-graph

- **Chosen:** `ge sync rebuild <dir>` also works on a local graph. It replays the log and runs no engine afterwards. Running the command again goes on with a rebuild that was interrupted.
- **Instead of:** A separate `ge log rebuild` command, which separates local recovery from sync but adds another set of commands for recovery. Or no rebuild of local graphs in version 1, which needs less code. Their owner would then need a backup, or would have to sync a graph to repair its tables.
- **Why:** A rebuild uses only the log, which every graph has. Running the command again is enough, so nothing has to run in the background.
- **To change it later:** Change where the command is and how an interrupted rebuild goes on. The log and the tables it produces stay the same, so no migration is needed.

## directory-copies

- **Chosen:** Without log exports, a copy of the graph's directory does their work. It is a backup. `ge sync add` on a copy of a synced graph only writes the configuration entry.
- **Instead of:** A format of its own for backups.
- **Why:** A copy can sync and repair beside its original without any rule for copies. The files come along.
- **Checked:** Copies and restored disks, in the models of two agents.
- **To change it later:** Add a format. Nothing in the format of the log changes.
- **Details:** [Backups](rebuilding-and-recovery.md#backups), [Copies and device identity](copies-and-device-identity.md)

## backup-command

- **Chosen:** `ge backup` copies a graph while it is in use, with SQLite's online backup.
- **Instead of:** Copying by hand after `ge sync pause`. For that, `pause` had to promise that nothing would write to the database file afterwards. Three versions of the rules for this failed in a model, and the last needed an id for each pause and special settings for closing the database. One forgotten step by the user, such as an open app, would still damage the copy.
- **Why:** One command replaces those rules, and the user has nothing to close or pause.
- **Checked:** 40 copies of a database of 112 MB, each made in at most 0.2 seconds while another program wrote about 2,700 changes: all intact, and each at one moment. An agent's prototype made 40 backups beside the store and the service, and none of 108,801 files was missing. The command itself was run on 2026-12-25: 74 backups beside writers and an engine with 40,228 files, and 264 stops, all right. Not tested: Time Machine, network disks and power loss.
- **To change it later:** Change or drop the command.
- **Details:** [Backups](rebuilding-and-recovery.md#backups)

## large-change-warning

- **Chosen:** A writer warns when a change it writes grows beyond 64 MiB, and goes on with it. The owner decided that writers refuse a change over 512 MiB, "probably with a warning for a smaller size"; the size of the warning is this choice.
- **Instead of:** No warning, which gives no notice before the limit is reached. A confirmation with `--yes`, which needs a way to roll back, ask, and run the command again. A lower or higher size.
- **Why:** The owner's whole graph is about 24 MB as a log, so no ordinary command comes near 64 MiB, and a change that does is worth knowing about. A warning needs no second run of the command.
- **To change it later:** Change the writers. Stored operations and readers are not involved.

## change-size-measure

- **Chosen:** The owner's 512 MiB limit on a change is measured on its encoded operation.
- **Instead of:** Measuring the effect on the database, or counting actions. Neither is known as the change grows, and neither matches what is uploaded and stored.
- **Why:** The writer buffers encoded actions, so it knows this size at every step, and it is the size of the segment and of every device's copy.
- **To change it later:** Change the writers. Readers accept any change of up to 4 GiB minus 60 bytes.

## large-change-threshold

- **Chosen:** A change is large when its operation is larger than the item cap. A large change is applied in a transaction of its own, announced through `long-write.lock`, after the free-space check. A writer takes the lock when its change grows past the item cap.
- **Instead of:** A lower or higher size, such as 4 MiB, or 16 MiB as in the recommendation of `ios-large-changes`.
- **Why:** An operation larger than the item cap is the one that is stored in chunk rows and decoded through the window, so one size marks both. It is about the size at which a group's second part used to start.
- **To change it later:** Change the programs on a device together. It decides only batching, the lock and the check, never what a change does.

## ios-large-changes

- **Chosen:** The iOS engine may try a large change of any size in any session. If it is interrupted, the transaction rolls back and the engine starts again from the beginning in a later session.
- **Instead of:** The recommendation, which is to apply changes above 16 MiB only in the foreground or in a `BGProcessingTask`. It avoids repeated failures in short sessions, but needs a threshold, checks of the session and a rule for changes that failed before. The threshold is based on a guess, since iOS hasn't been measured.
- **Why:** Repeating the transaction is already safe. The app in the foreground can apply a change that doesn't fit in a background session. Large changes are rare, so the simpler rule's extra work and battery use are acceptable. Meanwhile, other changes go on applying.
- **To change it later:** Add a local rule to schedule large changes once iOS has been measured. Interrupted attempts leave nothing behind, so there is no state to migrate.

## long-write-lock

- **Chosen:** A process holds `<graph>/long-write.lock` exclusively during long writes. Waiting writers use it to tell large changes from ordinary contention. The choice also covers three companions that the combined proposal chose with the lock file: every connection sets `journal_size_limit` to 64 MiB and keeps SQLite's checkpoint threshold, the engine checks for free space before it applies a large change, and a program that runs the engine reads through a second connection.
- **Instead of:** (1) Retrying `BEGIN IMMEDIATE` with no lock file. That is the simplest to build and to maintain. But a writer that waits can't tell a large change from a bug, and the status can't say that a large change is being written. (2) A `sync_state.applying` row with the device and size. It gives details, but covers only the engine's writes and stays after a crash until the engine starts again. (3) For the companions: leaving the WAL at its largest size after a long transaction, letting a large change fail partway when the disk fills, and reading through the engine's own connection, which blocks reads while a large change is applied.
- **Why:** A large change is written and applied in one transaction, and is announced to the writers that wait for it, which rules out the simplest option. The lock file covers writers of all kinds and has no state that needs repair after a crash. The companions are local and cheap, and each removes a way in which a long transaction would hurt the device.
- **To change it later:** Change how programs on a device coordinate, and upgrade these programs together. The companions are settings and checks of one device and can change with any release. The lock file holds no data, and nothing else depends on it, so this needs no database migration or format change.

## blocked-writers-wait

- **Chosen:** An edit that finds the database busy waits for up to 30 seconds, and as long as it takes while a long write is announced. It announces itself through `waiting-edit.lock`, and the engine lets it go first for up to 5 seconds. The engine's transactions have at most 100 received changes while others may write. In the app, an edit that waits can't be cancelled, and it is lost if the app ends.
- **Instead of:** (1) Failing after 5 seconds. Edits then failed while thousands of small changes arrived on a busy disk. (2) Smaller transactions alone. A waiting writer sleeps up to 100 ms between its tries and can miss each moment between two of them. (3) A pause of the engine after each transaction. It has no lock file, but slows down the receiving also when nobody waits. (4) Waiting for the lock files themselves. A program that was stopped can hold them for good, and the wait takes a thread. (5) A button in the app that cancels the wait. It is one more state, for a wait that is rare and ends by itself. The owner agreed to leave it out. (6) Keeping a waiting edit on disk, which needs a second place where edits are stored.
- **Why:** An edit of a person is worth more than fast receiving. Long writes end by themselves, and one message needs no state that can become out of date.
- **Cost:** Receiving 40,000 changes takes three to four and a half times as long: 17 to 20 seconds instead of 4 to 6 with 50,000 nodes.
- **Checked:** On a busy disk with 400,000 nodes, no edit failed in five rounds; the longest waited 14.9 seconds. Not on an iPhone.
- **To change it later:** Change the programs. Neither stored data nor the other devices are involved.
- **Details:** [Waiting writers](writing-and-applying-changes.md#waiting-writers)

## tombstone-pruning

- **Chosen:** A tombstone exists only for a tag whose change isn't applied yet. Applying the change deletes its tombstones.
- **Instead of:** Keeping all tombstones, about 11,000 small rows a year, around 0.5 MB, at 30 removals a day (an estimate). That is correct too.
- **Why:** An applied change never applies again, so its tombstones do nothing. With an applied state on each change, the rule needs one condition and no cleanup job.
- **Checked:** Two agents' models delete them this way, without a failure. In both, the condition is that the change was applied, not only received.
- **To change it later:** Keep them, or prune them in another way. Tombstones are local. A rebuild makes them again.
- **Details:** [Tombstones](writing-and-applying-changes.md#tombstones)

## blob-size-limit

- **Chosen:** Both writers refuse content above 4 GiB (4,294,967,296 bytes) before storing it, with the code `blob-too-large`. Readers have no such limit. Each blob is uploaded in one request.
- **Instead of:** Multipart uploads in version 1, which would accept larger files. They need different requests for each provider, a way to handle and delete unfinished parts, and rules for their ETags.
- **Why:** One limit is much simpler, and the review says that none of the owner's files are near it. Local graphs need it too, since they can be synced later. The envelope of the largest blob is about 4.06 GiB: 4 GiB of content, 64 MiB of padding and about 1 MiB of chunk tags. This is below R2's limit of 5 GiB for one request, as given in the review. It is also below Azure's limit of 5,000 MiB for one Put Blob request (Microsoft's documentation, read on 2026-12-26).
- **To change it later:** Add multipart uploads, or chunked data, and raise the writers' limit. With multipart uploads, the finished objects look the same to readers, so no existing blob changes. Chunked data is left out of version 1, and Blobs says what adding it later costs. Lowering the limit for another provider doesn't change existing blobs, but any above its limit can't be uploaded there.

## join-before-key

- **Chosen:** `ge sync join`, with or without `--merge`, refuses with `key-not-here` before it changes anything if this device has no key that opens `devices/v1/directory`.
- **Instead of:** Creating the store (or switching the graph, with `--merge`) and waiting with `key needed` until the key arrives. The user wouldn't have to retry. But a mistyped graph id, or iCloud Keychain being off, could leave an empty store that never syncs. A merge could leave a graph switched to a remote that it can't read.
- **Why:** Nothing is left half done, and the command fails with the reason. Only the check is needed.
- **To change it later:** Change the two commands to wait. Waiting for a key is something engines already do, and nothing about the choice is stored. No format change or migration.

## key-code-prompt

- **Chosen:** When the app enables sync, it offers once to show the key code to save it outside iCloud, and says what losing every copy costs. The owner can skip it, and the code stays in settings. `ge sync add` says that the app can show the code, because the CLI never sees a key.
- **Instead of:** No prompt, only the code in settings. That is one screen and one message less. But the one copy that survives an iCloud Keychain reset depends on the owner finding it, and losing every key loses the content of every blob that no device holds.
- **Why:** The loss can't be undone, the prompt is shown once, and it can be skipped.
- **To change it later:** Change the screen or message. The key code format is permanent either way. No format change or migration.

## keychain-recheck

- **Chosen:** While an engine lacks the graph's key, it reads its Keychain again whenever the app comes to the foreground and when a discovery falls due, before testing whether it holds the key. It was settled without the owner in the combined design.
- **Instead of:** Reading the Keychain only at start and at each occasional format check. That reads the Keychain less often. But an engine without the graph's key does not run discovery, so a key that iCloud Keychain delivers could wait until the next start or format check.
- **Why:** Reading the Keychain is local and makes no request, and a device that needs a key starts syncing soon after the key arrives.
- **To change it later:** Change when the engine reads the Keychain. Nothing is stored and devices need not agree, so it needs no format change or migration.

## forget-keys-action

- **Chosen:** Version 1 has no action that deletes a graph's key on every device.
- **Instead of:** A "Forget this graph's keys on every device" action. It could clean up the key of a graph the owner no longer wants, including old graphs left behind after moving to a new graph to replace a key or after an aborted `ge sync add`. But it would be the one way to lose a graph's key everywhere with a click, and it would need warnings.
- **Why:** Key items are tiny and cost nothing to keep, and avoiding a one-click irreversible key deletion outweighs tidying up leftover items in version 1.
- **To change it later:** Add the action. It only deletes Keychain items, so it needs no format change or migration.

## conditional-write-failures

- **Chosen:** After an ambiguous status or directory write, back off and reread before retrying. Process a changed version as after a 412. Keep the usual checks on whether a write is still allowed.
- **Instead of:** Retry the original proposal with its original condition, if still permitted. This can save a read if the first attempt never reached the store. If it committed or another writer intervened, it can cost an extra failed PUT before the read. Refreshing the condition alone can undo a retirement or lose a directory entry.
- **Why:** Rereading uses the same handling for changed versions as a 412, and can confirm an addition or retirement without another PUT. The relative frequency of the two outcomes hasn't been measured.
- **To change it later:** Change when the engine reads again. Both policies keep the condition with the proposal it protects, and both passed the checks. They require no new stored state or agreement on a retry schedule. A device whose status was refused sends its changes again at the next positions.
- **Details:** [Checked races and limits](../storage-sync-verification.md#retrying-a-conditional-write), [conditional writes](object-storage.md#conditional-writes), [refused status writes](discovery-and-upload.md#upload).

## retire-force-needs-bucket

- **Chosen:** `ge sync retire --force` skips uploading and still requires the status write. On a definite failure it refuses and names `ge sync pause` and retiring the device from another one. An unconfirmed result is reported as unknown. The status may already say retired.
- **Instead of:**
  - A pending retirement, recorded locally. The engine writes it when it next reaches the bucket, and before any rejoin. That works offline, but adds a stored state and rules for carrying it out later.
  - A local-only retirement. That needs no bucket, but other devices would go on seeing the id as live, perhaps for good, and it would hold back a later blob collection.
- **Why:** "Retired" always means that the status says so, on every device, and no new state is needed. `--force` still helps when the upload is blocked or too large but the bucket can be reached. To stop syncing offline, there is `ge sync pause`.
- **To change it later:** Add the pending state, as a local schema change, and the rule that writes it before a rejoin. Statuses stay the same, so there is no format change or migration of stored data.
- **Details:** [response lost before or after commit](../storage-sync-verification.md#retrying-a-conditional-write)

## former-device-ids

- **Chosen:** A database doesn't remember the device ids that it used to have. The device list shows an old id like any other silent device, and the user retires it by hand.
- **Instead of:** Marking an old id as "formerly this device", and offering to retire it. If a copy still uses the id, the offer would retire the copy. Only the user knows which case it is. Or retiring it automatically, which has the same fault.
- **Why:** It needs no rule. An old id shows the device's name, its short id and an old "last synced" date, which are enough to recognize it. An unused id costs one status read per discovery, and until the user retires it, no blob that went out of use after its last sync is collected (see Blobs: Collection and eviction).
- **To change it later:** Add the mark. Only the display and one local key change.
- **Details:** [Rejoining](retiring-pausing-and-rejoining.md#rejoining)

## typing-system-labels

- **Chosen:** A typed text in a label position finds a system label only through its index entry. The names in the hierarchy play no part.
- **Instead of:** The names in the hierarchy as well, or instead. They would find a system label even without its entry, but with a second lookup rule for the same texts. With both, a removed entry would have no effect.
- **Why:** The decided rule for a bare text already says "only through an index entry". Every program ensures the entries of the system labels that are meant to be typed, keyed by the same texts, so a second rule would add nothing. It is the simplest finished rule.
- **To change it later:** Change only the lookup in the CLI. The edges store label ids, and the hierarchy and the entries both stay, so nothing stored needs to change.

## mg-discarded-types

- **Chosen:** `mg` moves type and extension edges like any other. With `--keep`, its warning says that the types of the discarded data stay on the survivor.
- **Instead of:** Leave the types of the discarded data behind: the survivor doesn't get a wrong type, but `mg` gets a rule for the type tree, the only one of its kind.
- **Why:** It has no special case. Readers already show what the content is when it is on the device, and the user can remove a wrong type.
- **To change it later:** Change only what `mg` writes from then on. These are ordinary edges, so the format stays. Wrong types from earlier merges stay until someone corrects them, as they do now, and need no migration.

## types-and-extensions-together

- **Chosen:** The content says what kind of file it is, and the extension of an imported file picks a more exact type of that kind. `ge` corrects types when the content changes to another kind. Between texts it corrects nothing, apart from bookmarks. The user changes a type by moving the file under another of its names.
- **Instead of:** (a) Only warning, as before. For texts such a warning would often be wrong: `file` took one of two small Python scripts, and a Haskell and a JavaScript one, for plain text. (b) Letting the name on the edge to a file decide also after the import. A file can have several.
- **Why:** The owner asked for corrections where the content is unambiguous, for extensions that go with the type, and for a type that follows a changed extension (2026-12-25). The exact conditions are agents'.
- **Checked:** Two reviewers, one of them Astra, broke an earlier wording with models and 5,458 real files (`tmp/agent-runs/removals/file-types/`). Guesses about text are weak since then, unknown content proves nothing, and the extension comes before the signs of Markdown. The new wording was run on a model with 7,265 files, 30,800 changes and 13,608 merges, which led to small corrections. `ge` hasn't got it yet.
- **Limit:** The app corrects little until it recognizes more than text. `check-types` lists what is then wrong.
- **To change it later:** Change the commands. What they wrote are ordinary edges.
- **Details:** [When a file changes](imports-types-and-migration.md#when-a-file-changes), [How a type is found](imports-types-and-migration.md#how-a-type-is-found)

## type-relationships

- **Chosen:** A type is one node, and its MIME type and its extensions are names that lead to it. The system label `kind-of` links it to more general types. The programs' table gives these edges to new type nodes, and afterwards the graph counts.
- **Instead of:** (a) Separate nodes for types and extensions, with a file in both, as in the owner's script of 2024. They can disagree, and every program that changes one must change the other. (b) One tree of short names, which has no place for MIME types or UTIs. (c) Relationships only in the programs' table, which the user couldn't see or change. (d) Making a file a member of the general types too, with several edges for each file that can go out of date.
- **Why:** The owner likes "the separate paths to the platonic ideal of the file type", and wants several extensions for one type and types that inherit from others (2026-12-25). The label and the table are agents' choices.
- **Gives up:** The graph doesn't say of a file whether it was a `.jpg` or a `.jpeg`, apart from the name on the edge that leads to it, unless the user makes a variant for one of them.
- **Checked:** One agent, by reading. No program has it yet.
- **To change it later:** Before the migration, change the import. Afterwards, edges between a few dozen type nodes change, and those of the files stay.
- **Details:** [Media types and file extensions](imports-types-and-migration.md#media-types-and-file-extensions)

## choosing-among-types

- **Chosen:** Each program uses the first type that it can show, in its own order of preference, then in code point order. No preferred type is stored.
- **Instead of:** Store a preferred mark as another edge: every program would make the same choice, but there would be one more thing to set, keep up to date and resolve.
- **Why:** It stores nothing, and programs can show different kinds of data anyway.
- **To change it later:** Change only how programs read types. A mark can be added later as ordinary edges. It needs no format change or migration, since a node without a mark uses this rule.

## import-edge-cases

- **Chosen:** The import of node files stops if a file's type or data can't be read, or if iCloud has only a placeholder of a file here. It warns about data files without a node file, and leaves them out. For Markdown, any label of an edge into a file counts as its name. The import adds member edges for tags that lead to a node only by named edges, as the owner decided. Agents applied this to favorites and worse lists too, but not to edges with a system label, out of `import-urls` or out of `tags`: the description of a tag isn't tagged by it, and `ge` counted it only because it couldn't tell the labels apart. It names the edges that so stop counting. An added member edge counts as no type, and `sequence-ids` gets none as a tag.
- **Instead of:** (a) Leaving out a type or data that can't be read, which nobody would notice later. (b) Making nodes for data files that have none. They would be reached by nothing, and show up only in `gc`.
- **Why:** The old graph stays as it is, so stopping costs only another run, and nothing that is left out is gone.
- **Checked:** The owner's graph has 8 data files without a node file, and no type nodes (counts of 2026-12-27).
- **To change it later:** Before the owner's graph is migrated, change the import. Afterwards, add what is missing by hand.
- **Details:** [Importing node files](imports-types-and-migration.md#importing-node-files)

## markdown-detection

- **Chosen:** A text without a usable extension is `text/markdown` if it has at least two different signs of Markdown. The extension comes first, since 37 of 104 YAML files have such signs too.
- **Instead of:** (a) The name alone, which finds no notes, since they have none. (b) A single sign, which makes Markdown of shell comments and of plain lists. (c) A library that guesses the kind of a text, which is one more dependency and hard to match in the app.
- **Why:** The owner asked for a best effort on import (2026-12-23). A wrong guess costs little: both types are shown as text.
- **Not checked:** The owner's files. The comparison of old and new detection before the migration also counts these.
- **To change it later:** Change the rule for new files. Types that are stored stay, until the user corrects them.
- **Details:** [How a type is found](imports-types-and-migration.md#how-a-type-is-found)

## type-detection-on-two-platforms

- **Chosen:** `ge` and the app share the rule for text, but no table of names for other types. For files that the app imports one day, it uses the MIME type of the item's `UTType`. If a name changes, nothing stored is rewritten, and the user can merge the two type nodes with `mg`.
- **Instead of:** (a) A shared table with one name for each kind of file, to keep up to date in two programs. (b) A library that finds types in both programs, instead of `file` and `UTType`. (c) Rewriting stored types when a program names them differently, which makes many files look modified.
- **Why:** The app imports no files yet, so a table would do nothing. The migration is done by `ge` alone, so the owner's files all get names from one program. Whether `UTType` and `file` name the owner's kinds alike hasn't been checked.
- **To change it later:** Add a table before the app gets imports, if the names differ. Types that are stored by then can be merged by hand.
- **Details:** [How a type is found](imports-types-and-migration.md#how-a-type-is-found)

## split-without-conflict

- **Chosen:** On a node whose data is not in conflict, `split` makes one new node with the same data, if any, and copies of all the node's edges.
- **Instead of:** Remove this use until unmerging is designed. `split` would need two contents, and there would be no way to undo a merge by hand. The owner decided that `split` works here, so only the owner can remove it. Make a new node without copies of the edges: fewer edges to remove, but the user must add those that belong to it.
- **Why:** The decision says that `split` works without a conflict, as the undo of a merge, but not what it does. This gives it the same meaning as on a conflict, and loses nothing.
- **To change it later:** Change only what the command writes from then on. Its writes are ordinary adds, so nodes that were already split stay valid, and nothing is migrated.

## split-and-deletions

- **Chosen:** `split` never gives a deletion its own node, and never keeps it by default. `split ^deleted` is refused. If only one content is not a deletion, `split` fails with `nothing-to-split`, and suggests `sd`.
- **Instead of:** If there is only one content, treat `split` as keeping it: no error, but it silently chooses the edit over the deletion. Let the node keep the deletion if it is the oldest or is named: this follows "keeps the oldest version" literally, but empties the node the user is at, and moves its content to another.
- **Why:** A node for a deletion would be an empty copy. Refusing leaves the choice to the user and loses nothing.
- **To change it later:** Change only the check in the command. It can be relaxed at any time. Nothing stored depends on it.

## version-names

- **Chosen:** `ge` prints 6 hex digits, and more if needed to tell the node's contents apart. It accepts any unique prefix of at least one digit, in upper or lower case.
- **Instead of:** Print 8 digits and require at least 4: printed names are less likely to become ambiguous, but they are longer, and there is a minimum to remember. Always print 6: simpler, but it could print a name that can't be typed back.
- **Why:** The decided examples have 6 digits. Contents are compared only within one node, so a longer name or a minimum isn't needed. A prefix that becomes ambiguous fails and changes nothing.
- **To change it later:** Change only what `ge` prints and accepts. Names are never stored. Longer names still work, and a minimum could break saved scripts that use shorter ones.

## version-order

- **Chosen:** Contents are in order of their earliest version: by its change's timestamp, then by the change's id and the index. This is also used for imported versions, which show the time of the import.
- **Instead of:** Put imported versions first, or last: this treats unknown times alike, but needs the missing mark on their rows. Order by the content's hash if versions have the same time: the deletion then needs a rule of its own.
- **Why:** Every device has these fields for every version, so the order is total and the same everywhere.
- **To change it later:** Change only the sort, and the content that `split` keeps when none is named. The order isn't stored. Nodes that were already split stay as they are.

## listing-markers

- **Chosen:** `ls` shows `(data in conflict)`, and `(merged, has new changes)` for a reappeared stub. The note for missing label texts is one line on stderr, with their count and a code.
- **Instead of:** Short marks such as `!data` and `!merged`: shorter lines, but users must learn them. A note that lists the ids of the labels: easier to find them, but long for many labels, and the listing already shows the ids.
- **Why:** They are readable without an explanation. The owner decided that there are markers and notes, but not their text.
- **To change it later:** Change only the output text. It is not stored. Scripts that read it would need changes.

## app-conflict-screen

- **Chosen:** The app shows the contents in a section of the node screen, "Conflicting versions", with Keep this version (or Delete the data) and Keep both or all. Nodes in conflict and labels with a name in conflict have badges.
- **Instead of:** A list without previews: less to build, but the user must open each version. Another confirmation before each choice: fewer mistakes, but another step for a choice that is already explicit. A screen that lists every conflict: easier to find them, but the owner decided against such a list.
- **Why:** This uses the same actions as `ge` and adds no new idea.
- **To change it later:** Change only the app's screens. The actions write the same changes as `ge`.

## place-in-the-entry

- **Chosen:** The configuration entry names the graph, besides the bucket. A move and a merge are one write of the entry, which names the new place and its origin. Whoever starts an engine takes the database there first, in one transaction, and then removes the origin. `ge sync join` writes its entry before it creates the database.
- **Instead of:** (a) An entry without the graph. A backup from before a merge into a graph in the same bucket, put back at its path, then syncs with the old graph. Nothing notices, and its edits reach no other device. This was confirmed by running it. (b) The graph in the entry, and the target of a merge in the database until the entry is changed. A kill between the two, followed by a restore, has the same fault, and a backup made at that moment can bring an old target back. (c) A request in the database that names the place, before the entry names it. It works too, but the request is then in two files that change one after the other. (d) The entry first, without an origin. A kill then leaves the graph stopped until the user repeats the merge. (e) Leaving the origin in the entry. Every backup from before the merge would then merge without a question. (f) Letting the running engine take the graph there. Its change of the file would make the service stop it.
- **Why:** One write decides whether the move or the merge happens, and every start of an engine can finish it. No command and no app start has to finish a merge, and no state of its own says that one is unfinished.
- **Limit:** A copy of a merged graph at a path without an entry still syncs with the old graph unnoticed. While the step runs, other commands wait for the configuration file, for seconds on a large graph.
- **Checked:** A model of one directory (`verification/test_places.py`) that visits every state, with kills, power failures and a backup that is put back, for a graph that is synced, local, retired or stopped by `graph-already-exists`. With one move or merge, and an edit or a directory that is moved away, it found no fault, in up to 229,500 states. Without the graph in the entry, without flushing the entry, or with `join` writing it last, it finds one. If the origin didn't name the place that it leads to, a bucket that is mistyped into the entry by hand while the origin waits would get the graph. Not modelled: several commands at once, and what the look at the old bucket finds.
- **To change it later:** Change the programs. Only the configuration file of each device is affected.
- **Details:** [The place of a graph](rebuilding-and-recovery.md#the-place-of-a-graph), [Merging graphs](rebuilding-and-recovery.md#merging-graphs), [Sync configuration](commands-and-configuration.md#sync-configuration)

## node-times-table

- **Chosen:** `node_time (n, created_wall, created_counter, modified_wall, modified_counter)`, keyed by node id, every time column nullable for an unknown time, and no index on the times. Searches by date add their indexes when they are designed.
- **Instead of:** (a) Times as columns of a table per node. There is no such table: a node's existence is derived from tags, edges and data. (b) Times cached per tag, which was decided against. (c) Indexes on the times now, which cost space and writes on every change before any query uses them.
- **Why:** It is the smallest table for them, and it keeps a row for nodes that no longer exist, as the text requires.
- **To change it later:** A local schema migration, or a rebuild, which recomputes the times from the changes.

## local-key-lookup

- **Chosen:** Record the non-secret `sync_state.key_id` locally on `add`, `join` and `join --merge`. When reading any Keychain item `<graph id hex>.<key id hex>`, verify that `hkdf(K, G, "io.github.lehmacdj.graph v1 key id", 16)` equals `<key id hex>` (refusing with `invalid-key-item` if not). If `sync_state.key_id` is recorded and that item is absent, wait with `key needed` instead of switching keys. If `sync_state.key_id` is absent, discover the key id from offset 5 of `devices/v1/directory` (or, if it is missing, of any other object) and open that object before recording `sync_state.key_id`; on an empty remote, use the sole valid `<graph id hex>.*` item if exactly one exists, or refuse with `ambiguous-graph-key`. `ge sync add` takes the valid item with the smallest key id if there are several.
- **Instead of:** (a) Storing the Keychain item under `<graph id hex>` alone. That needs no `sync_state.key_id`, but two copies racing `ge sync add` would write different keys under the same iCloud Keychain account and create a Keychain conflict, and adding rotation later would need a Keychain migration. (b) Falling back to the remote's header whenever the recorded Keychain item is absent. That could silently switch a database to a different key than the one it was initialized with. (c) Refusing `add` if there are several keys. Two copies that each stored a key and then stopped would leave a graph that can't be added anywhere, and no command could help.
- **Why:** Storing `key_id` in `sync_state` keeps raw keys out of SQLite, avoids extra remote fetches on startup, prevents silent key switching, and verifying `hkdf(K, G)` stops a corrupted Keychain item from causing an engine to treat valid objects as junk and overwrite them.
- **To change it later:** Local `sync_state` and Keychain lookup logic only; no bucket format changes.
- **Details:** [Encryption: Finding the key](encryption.md#finding-the-key)

## first-sync-pending

- **Chosen:** `ge sync add` sets `sync_state.first_sync_pending` in its local transaction. The engine clears it only when it has created the directory with `If-None-Match: *`, or finds one that is its own create. Otherwise it stops with `graph-already-exists`. The new directory lists only this device's id. If `add` can't look into the bucket, it goes on, and this check stops the graph later.
- **Instead of:** A flag in memory, which disappears on restart. Creating the directory inside `ge sync add`, which needs the network and still leaves a crash window. Or refusing `add` without a network: the check is needed for races in any case, and the merge accepts a graph that it has stopped.
- **Why:** The owner decided that a graph which is already there is refused, and that an interrupted first sync goes on if the directory lists its device, also among others. The flag makes the engine keep to both after a crash.
- **Checked:** The race for the create, in [a model](../storage-sync-verification.md#who-created-the-directory). A second model visits every state with the new id that `add` draws (`verification/test_first_sync.py`), without a failure.
- **To change it later:** Change local startup. The bucket's format doesn't change.
- **Details:** [First sync](encryption.md#keys-when-a-graph-is-first-synced-joined-or-merged)

## new-id-when-added

- **Chosen:** `ge sync add` on a local graph, and every merge, give the database a new device id.
- **Instead of:** (a) Keeping the id. A local graph and its copy have the same one, so after a lost response a directory with only this id could be the copy's. The engine would then go on where the owner wants a refusal. (b) A random creation id in the directory, which adds a permanent field. (c) A new id only if the target knows the old one, which needs a look and a rule for two copies that merge at once.
- **Why:** One rule covers every case, and two copies show as two devices. Changes keep their names, since the author's id is only a label in them. The cost is that edits made before the graph was synced carry the earlier id, so programs name their device by a short id.
- **Checked:** One agent, by reading. A new id for a database that keeps its changes is what rejoining does too.
- **To change it later:** Change the two local steps. Nothing in the format changes.
- **Details:** [First sync](encryption.md#keys-when-a-graph-is-first-synced-joined-or-merged), [Merging graphs](rebuilding-and-recovery.md#merging-graphs)


## check-before-last-chunk

- **Chosen:** While it seals a large segment, the engine computes its tag again, and abandons the upload if the change's rows changed since the first read. For blobs and large segments, it sends the last chunk only after this check.
- **Instead of:** Checking after the upload and then deleting the object, which leaves a wrong object in the bucket if the program stops in between.
- **Why:** A blob's file already had this check. An object without its last chunk is never complete, so nothing wrong can be read.
- **To change it later:** Change the writer. Readers and stored objects stay the same.
- **Details:** [Sealing and opening in pieces](encryption.md#sealing-and-opening-in-pieces)

## incomplete-downloads

- **Chosen:** A download with the wrong number of bytes counts as a failed download, and is retried like one. It isn't junk.
- **Instead of:** Treating it as junk. Two bad connections in a row would then mark a good object invalid for the rest of the run.
- **Why:** The length shows that the transfer failed, and says nothing about the object.
- **To change it later:** Change the engine. Nothing stored changes.
- **Details:** [Sealing and opening in pieces](encryption.md#sealing-and-opening-in-pieces)

## key-code-spelling

- **Chosen:** A reader of key codes requires the prefix `gk1`, reads `i` and `l` in it as `1`, and drops all white space of Unicode and hyphens, also inside the prefix. Only ASCII letters have two cases.
- **Instead of:** Accepting a code without its prefix, which would leave no way to tell a later kind of code apart. Or refusing line breaks, which would fail for a code pasted from a wrapped note.
- **Why:** The check in the code catches mistakes, so being lenient about spacing is safe.
- **To change it later:** Accepting more spellings is always possible. Accepting fewer could refuse one that used to work.
- **Details:** [Keys on devices](encryption.md#keys-on-devices)

## flush-before-relying

- **Chosen:** A program flushes a commit to stable storage before it does anything outside the database that relies on it, and flushes a configuration file before it commits anything that relies on that file. Edits themselves are always flushed, as the owner decided.
- **Instead of:** Flushing only before uploads. A power failure right after a merge could then bring back the source's database, while the entry's origin, which would repair that, is gone already.
- **Why:** One rule covers every such step. They are rare, so a few milliseconds each don't matter. The gap was found by reading the text. For moves, merges and joins, `verification/test_places.py` covers power failures.
- **To change it later:** Change when the programs flush. Nothing stored changes.
- **Details:** [Durability](local-database.md#durability), [`place-in-the-entry`](#place-in-the-entry)

## gc-options

- **Chosen:** In `ge`, the option that adds the nodes that a tag leads to is `--tagged`. Each group has its own heading.
- **Instead of:** One option with a level from 1 to 3, which needs its numbers explained. Or an option for each group, although the first two are always listed.
- **Why:** The owner decided the groups, and that the first two are listed by default. The name and the headings are the agent's.
- **To change it later:** Change the command. Nothing is stored.
- **Details:** [Garbage collection](data-conflicts-in-use.md#garbage-collection)

## gc-leaves-out

- **Chosen:** Garbage collection never lists system nodes, labels with their names and descriptions, the nodes that make up the trees of tags, types, extensions and import URLs, or stubs that have nothing but their redirect.
- **Instead of:** Listing them too. They aren't reached from the origin, so every label, tag and type would be listed.
- **Why:** The graph needs them, and deleting them would break names, tags, types or old ids.
- **To change it later:** Change the filter. Labels that no edge uses could get an option of their own.
- **Details:** [Garbage collection](data-conflicts-in-use.md#garbage-collection)

## gc-deleted-but-kept

- **Chosen:** Nodes that exist without a node tag are listed separately as deleted or merged but still in use. That includes stubs that have reappeared.
- **Instead of:** One list for all, which mixes them with nodes that were disconnected on purpose. Or a search of the history for changes that two devices made at the same time, which needs the full log, and can only guess, since operations don't record what their writer had seen.
- **Why:** The owner asked for accidental cases to be separate if they can be told apart. This finds most nodes that one device deleted or merged while another used them. It misses one if the other device also wrote a new node tag for it, and it can include a node whose creation hasn't arrived. It doesn't cover folders that were moved into each other, or a node whose last two links were removed on two devices.
- **To change it later:** Change the list. Nothing is stored for it.
- **Details:** [Garbage collection](data-conflicts-in-use.md#garbage-collection)

## import-origin-data

- **Chosen:** An import of a node-file graph refuses if the origin or another system node whose data can't be changed has data, before it writes anything, and asks the user to move the data to another node first.
- **Instead of:** (a) Dropping the data with a warning, which loses it. (b) Moving it to a new node, which needs a rule for where that node goes. (c) Importing it anyway, which leaves data that no program lets the user edit.
- **Why:** The origin can't have data (owner, 2026-12-23), and refusing loses nothing. The owner's graph has none (looked up on 2026-12-23: no data file beside the origin's metadata).
- **To change it later:** Change the import. Nothing in the format changes.
- **Details:** [Data of hard-coded system nodes](labels-and-system-nodes.md#system-nodes)

## removing-conflicted-labels

- **Chosen:** A removal takes away what the user named. In `ge`, a typed text finds a label in conflict by either of its texts, so `rm x/a` also removes an edge whose label is in conflict between `a` and `b`. In the app, the user removes a row, and a label in conflict has a row of its own. So removing the row `a` leaves that edge.
- **Instead of:** (a) Letting the app remove it too, although the user still sees it in another row. (b) Letting `ge` skip it, so that `ls x/a` shows an edge that `rm x/a` leaves.
- **Why:** Each program removes exactly the edges that it showed for what the user named.
- **To change it later:** Change either program. Both write ordinary removals.
- **Details:** [Plain labels](labels-and-system-nodes.md#plain-labels)

## removing-links-in-the-app

- **Chosen:** The app removes a link or a tag at once, and asks only if it is the last way to the node from the origin or a tag. It looks at the node itself, not at what hangs below a type or label node. Removing the last link from a parent also takes the node out of the parent's favorites and worse lists.
- **Instead of:** Asking every time, which people learn to tap away. Or never asking, after which a node can be found only with `ge`. Or leaving the node in the lists, which would name something that the parent doesn't link to any more.
- **Why:** The question comes only where the user would lose sight of something. Nothing is deleted in either case.
- **Checked:** Reviewed by another agent, with tests and screenshots, which the owner has seen.
- **To change it later:** Change the app. It writes ordinary removals.
- **Details:** [Labels and system nodes](labels-and-system-nodes.md)

## tags-among-backlinks

- **Chosen:** The backlinks of an open node leave out exactly the member edges that have a row under Tags. Any other edge from a tag node stays there with its label.
- **Instead of:** Leaving out everything that comes from a tag node, which would hide edges with labels of their own. Or showing each tag twice, once as `#name` and once as a backlink that doesn't say which tag it is.
- **Why:** Nothing is hidden, and nothing appears twice. The owner leaned towards leaving tags out, and hesitated only because an edge from a tag needn't be a member edge.
- **To change it later:** Change the app.
- **Details:** [Labels and system nodes](labels-and-system-nodes.md)

## system-labels-in-the-app

- **Chosen:** The app shows a system label as a symbol and its name, in the secondary color. The member label is shown as "member".
- **Instead of:** Showing `.`, which looks like a name that somebody typed. Or a special look for the member label only, after which the system label `description` looks like an ordinary label with that text.
- **Why:** The owner asked for a special look of the member label, and allowed one for the others. `.` is for paths, where it is read like a pattern.
- **To change it later:** Change the app. Paths in `ge` keep `.`.
- **Details:** [System labels](labels-and-system-nodes.md#system-labels)

## look-before-leaving

- **Chosen:** Before a move or a merge leaves a bucket, the engine runs the repair there and downloads every file that it lacks. It names what is missing, and the user can go on. A merge doesn't retire the device in the old bucket. A move is started with `ge sync repair` and the remote options of the new bucket, and always asks first; `--yes` answers the question. If no engine can look at the old bucket, the command says so at once, and what may stay behind there.
- **Instead of:** (a) Nothing. Unsent and unread changes, and files that the device never downloaded, would be left behind without a word. (b) Refusing if something is missing, or only warning. (c) Retiring in the old bucket, which the user can do from another device. (d) Changing the configuration first and repairing afterwards, as the only way to move. The engine then has the new bucket already, so nothing looks at the old one. (e) Waiting for a look that can't come, as for a backup that is put back after a merge.
- **Why:** The owner wants a warning for uploads to a new bucket, then "at your own risk", and ideally all files downloaded first (2026-12-23). That this covers merges, how the engine does it, and that missing changes are treated like missing files, is the agents' reading.
- **Checked:** Two agents. Of 566 merges of a synced graph, 206 had unsent changes and 99 hadn't read announced ones. With the look, none did, and 53 attempts had to wait or ask. That was with numbered changes. Files weren't modelled. Leaving without a look after `graph-already-exists` was checked in a [model](../storage-sync-verification.md#two-copies-that-sync-for-the-first-time) that visits every state.
- **To change it later:** Change the engine. Nothing in the format changes.
- **Details:** [Moving a graph](rebuilding-and-recovery.md#moving-a-graph), [Merging graphs](rebuilding-and-recovery.md#merging-graphs), [the runs](../storage-sync-verification.md#leaving-a-bucket-exports-and-lost-changes)

## azure-credentials

- **Chosen:** On Azure, each device has a service SAS bound to a stored access policy of its own. The SAS is the secret, and the policy's name is the id. A SAS without a policy is refused.
- **Instead of:** (a) An Entra ID service principal for each device, which has no limit of five devices, but needs a tenant, a client id and a secret that expires, and an engine that fetches tokens. (b) The account key, which gives every device full access to the whole account and can't be revoked for one device.
- **Why:** It fits the credentials that the programs store already, and the owner's devices, at most three Macs and a phone, stay within five.
- **To change it later:** Add service principals beside it. Neither the format nor stored data changes.
- **Details:** [What a provider must offer](object-storage.md#what-a-provider-must-offer)

## removing-a-graph

- **Chosen:** The action is in the sync settings of the open graph, and only for SQLite graphs. Before the app deletes one, it looks again for new changes and marks the database as being removed, in one transaction. Then it moves the directory away with one rename. An interrupted deletion is finished at the next start. Files that don't belong to the graph stay. So do the graph's key and the credentials. It refuses during a merge or a recovery.
- **Instead of:** Deleting the directory in place, which can leave half a graph that looks damaged. Or only looking again, after which `ge` with the database still open could store an edit that is then deleted. Or deleting the key too, which iCloud would then take from every other device.
- **Why:** The owner decided that the action exists and what it asks. These rules keep an edit that arrives during the question, and the other devices' access.
- **Checked:** A second agent, by reading. It isn't built yet.
- **To change it later:** Change the app.
- **Details:** [Settings in the app](commands-and-configuration.md#settings-in-the-app), [Retiring this device](retiring-pausing-and-rejoining.md#retiring-this-device)

## downloads-on-opening

- **Chosen:** Opening a node in the app downloads its data if it has at most 20 MB. Above that, the node shows the kind and the size, and a button downloads it, on every kind of connection.
- **Instead of:** Downloading any size, so that a tap on a video of 2 GB fetches all of it over mobile data. Or a limit only for mobile data, which needs a second rule and depends on what the system calls expensive.
- **Why:** One rule is easy to explain and to test, and most photos and notes are below the limit.
- **Checked:** The code before this rule was read: it looked neither at the size nor at the connection. The limit is an estimate, not a measurement.
- **To change it later:** Change the app.
- **Details:** [Reading types](imports-types-and-migration.md#reading-types)

## join-in-the-app

- **Chosen:** The app offers "Join a synced graph" where it opens and creates graphs, and lists the graphs that it finds under the prefix.
- **Instead of:** Only a field for the graph's id, 32 digits to type on a phone. Or joining only with `ge`, which leaves an iPhone without a way to get a graph that is only in the bucket.
- **Why:** An iPhone has no `ge`. Listing the ids needs no key and nothing new in the bucket.
- **Checked:** Built, and covered by the app's tests. Not yet tried by hand with a signed build and a real bucket.
- **To change it later:** Change the app.
- **Details:** [Settings in the app](commands-and-configuration.md#settings-in-the-app), [New devices](rebuilding-and-recovery.md#new-devices)

## small-status-colors

- **Chosen:** The small status in the app is red for what someone has to do something about, and grey for what passes by itself or what the user chose, such as a pause. No engine for more than a few seconds, and syncing that isn't set up, are red. It says a problem in a few words, without codes.
- **Instead of:** Grey for everything that isn't an error. Edits that reach no other device would then look harmless.
- **Why:** The owner wanted the status so that nobody goes on editing without noticing that nothing syncs.
- **To change it later:** Change the app.
- **Details:** [Settings in the app](commands-and-configuration.md#settings-in-the-app)

## ios-configuration-file

- **Chosen:** The iOS app keeps the same configuration file as the service on a Mac, in its own Application Support directory, and runs the service's code inside the app. Entries name graphs relative to that directory. When the app starts, it removes the marks of interrupted recoveries by itself, since no other program could still be running one.
- **Instead of:** Object storage settings in the app's user defaults. Pausing, marks, locks and new tries after an error would then need a second version for iOS.
- **Why:** One tested version of these rules serves both platforms.
- **To change it later:** Change the app. Only its own file on this device is affected.
- **Checked:** The implementation session proposed it, and the session that keeps the specification agreed. It is built, and tests in the simulator cover it. It hasn't run on a real device.
- **Details:** [Sync configuration](commands-and-configuration.md#sync-configuration)

## recovery-marks

- **Chosen:** The user's pause and a recovery's are kept apart. Each recovery adds a mark of its own to the configuration entry and removes only that one. Whoever gets the engine lock looks again: a start of the engine for a pause and marks, a recovery for the places of the entry and the database. A recovery that was waiting when the user paused the graph still does its step, and the pause stays.
- **Instead of:** (a) One flag for both. A rebuild that was waiting then took the user's pause for its own and ended it. (b) One flag that says who set it, which needs a rule for two recoveries at once. (c) Refusing when a pause has come meanwhile. That matters only to someone who copies the directory by hand, and `ge backup` does that better.
- **Why:** A pause lasts until the user ends it. `ge sync resume` stays the one command that starts syncing again, whatever stopped it.

- **Checked:** Runs of separate processes showed the fault of one flag. A model with up to three commands, the service and a kill at every step found three harmless cases, once these rules had been corrected by what it found: a `resume` that began before a pause can end it, `pause` can say that the flag stays set just after a `resume` cleared it, and `ge sync add` can change the entry between a recovery's look and its step. In this model, a move and a merge still put their request into the database. It hasn't been run with the origin in the entry, which is modelled for one command at a time ([`place-in-the-entry`](#place-in-the-entry)). Not modelled: power loss, a full disk, iOS, `join` and `retire`.
- **To change it later:** Change the programs. The marks are only in this device's configuration.
- **Details:** [Running a recovery](rebuilding-and-recovery.md#running-a-recovery)

## evict-checks-bucket

- **Chosen:** Version 1 evicts nothing. A later version must spare blobs of changes that aren't sent, and ask the bucket about every other blob before it drops it.
- **Instead of:** (a) Calling eviction safe at any time. The bucket may have lost the blob. (b) Leaving the condition to the later design, which would have to find the danger again.
- **Why:** The condition only makes a later version stricter, and nothing has to be built now.
- **Checked:** Two agents read the text and the recorded runs. Without asking, 2,098 of 24,000 ended with a blob that nobody held, and with it none. The runs weren't repeated. That an existing object is intact isn't checked.
- **To change it later:** Change the text. The design of eviction goes to the owner, since it can lose files.
- **Details:** [Collection and eviction](blobs.md#collection-and-eviction), [blobs with whole engines](../storage-sync-verification.md#blobs-with-whole-engines)

## idempotence-requirement

- **Chosen:** Actions needn't be idempotent. Only independence of their order is required.
- **Instead of:** Requiring it, which would hold only while every tombstone is kept. It would forbid pruning them, or need an exception.
- **Why:** Version 1 never applies a change twice. Its state changes in the same transaction, and a rebuild empties the tables first.
- **Checked:** The merge model was run again. Applying 20 operations a second time changed none of 300 histories with tombstones kept, and all 300 after covered ones were pruned. That no path applies an operation twice was only reasoned from the text.
- **To change it later:** Change the text. Nothing stored changes.
- **Details:** [State is a function of the operations](merge-semantics.md#state-is-a-function-of-the-operations)

## label-text-wait-spelling

- **Chosen:** `%override({label-texts = wait}, p)` downloads the missing label texts for `p` and waits for them. The default is `skip`.
- **Instead of:** (a) An option of each command, which is shorter, but needed by every command that takes a path. (b) A directive of its own, which adds a word to the language for what a setting does.
- **Why:** The language already has this form for settings of a part of a path. It will be used rarely: no label of the owner's graph is over 1 KiB, so all of their texts would arrive with the changes.
- **Checked:** Two agents read the parser and the recorded measurement of the owner's labels. `ge` reads a setting name with a hyphen, and refuses this one as unknown. Not built.
- **To change it later:** Change `ge`. Nothing is stored.
- **Details:** [Label texts on a device](labels-and-system-nodes.md#label-texts-on-a-device)

## skipped-label-and-single-target

- **Chosen:** A command that changes the graph and needs a single target refuses if a regex step skipped a label whose text can't be had. `rm`, `mv` and others that take many targets go on with those that match.
- **Instead of:** Taking the one that is left. `rn hub/regex:"^a" new` is refused as ambiguous if two labels match. With the text of one missing, it would rename the other, only because a file hadn't arrived.
- **Why:** Whether a target is the only one can't be known without the texts. Giving the id, or `label-texts = wait`, is easy, and the case is rare.
- **Checked:** An agent saw the rename happen in `ge` with an unreadable text. It wasn't repeated.
- **To change it later:** Change `ge`. Nothing is stored.
- **Details:** [Label texts on a device](labels-and-system-nodes.md#label-texts-on-a-device)

## unreadable-label-texts

- **Chosen:** A label text whose file is there but can't be read is treated as a missing one: the label is shown by its id, with a note that names the file and the reason. Only what asks for the text itself fails.
- **Instead of:** Failing the command (`blob-not-readable`). Then one unreadable file stops every listing that shows the label, although a listing is what the user needs to find and rename it. Which commands fail would also depend on what the program happens to load.
- **Why:** Missing and damaged files are treated this way, and an unreadable one is the mildest of the three. No write or delete rests on a text that wasn't read.
- **Checked:** One agent compared two versions of `ge` in about 170 pairs of runs, without knowing anyone's opinion. Not checked with a running sync service. No label of the owner's graph is long enough to be a file.
- **To change it later:** Change the programs. Nothing is stored.
- **Details:** [Label texts on a device](labels-and-system-nodes.md#label-texts-on-a-device)

## label-listing-details

- **Chosen:** Labels are listed by their text, then by label id and target id, and those without a text last. If a label's name is in conflict, `ge` writes it with its id and adds one note with the versions.
- **Instead of:** (a) Sorting by id, in which nobody finds a label. (b) No note, which would hide the conflict in `ge`, while the app shows a badge. (c) A mark on each line, which repeats for every edge with that label.
- **Why:** The order is the one a reader expects, and is the same on every device. One note is enough, since the conflict is on the label and not on its edges.
- **Checked:** The order and the note are built and tested in `ge`. The app's order wasn't looked at.
- **To change it later:** Change the output.

## naming-a-stub

- **Chosen:** A user reaches a stub by walking to it from its survivor. `mg` gives this path when a stub's data is in conflict. A stub's own id has no meaning of its own outside `mg`, `rmnf` and label positions.
- **Instead of:** (a) Letting an id after a step mean the stub itself. That changes the owner's rule that it means the survivor, and in `mk` the same place must keep that meaning. (b) An option such as `cd --stub`, which can be added later.
- **Why:** The walk works already. The known need is to settle data in conflict on a stub, before `mg` can finish the merge.
- **Gives up:** If several nodes were merged into one, `cd` can't open one of them alone. `at` stops at the first that lacks the named version, so keeping one version may not work there. `sd ^deleted` works at all of them, but removes the data of each.
- **Checked:** Two agents tried it with `ge` on one survivor with two stubs. The second wrote data in conflict into one of them. `mg` refused, and after `sd ^deleted` it finished the merge. The implementation session reports that the refusal now gives the path. The app wasn't tried.
- **To change it later:** Add an option to `ge`. Nothing is stored.
- **Details:** [Stubs](commands-that-rearrange-facts.md#stubs)

## node-file-url-imports

- **Chosen:** On graphs of node files, a URL import stays if its command fails, as today.
- **Instead of:** Undoing it there too, which needs a way to undo changes to several files, in code that SQLite graphs replace.
- **Why:** Nothing is lost, only an extra node stays, and it needs no work.
- **Checked:** The documentation of `ge`.
- **To change it later:** Change `ge`.
- **Details:** [URL imports](imports-types-and-migration.md#url-imports)

## sd-output

- **Chosen:** When `sd` settles a conflict, it prints one line for each content that it replaced, in the form of the list of versions.
- **Instead of:** (a) Printing nothing, which hides a version that arrived after the user last looked. (b) Refusing then, but `ge` can't know what the user saw.
- **Why:** The replaced content stays in the history, and the line gives the start of its hash to find it by.
- **Checked:** Built and tested in `ge`. A second agent saw the line in a run.
- **To change it later:** Change the output.
- **Details:** [`sd` and `swd`](commands-that-rearrange-facts.md#sd-and-swd)

## url-reuse-opt-in

- **Chosen:** The node of an earlier import is named by its ordinary path from `@import-urls`. There is no spelling of its own.
- **Instead of:** (a) A directive around the URL, which can be pasted as it is, but adds a word to the language. (b) An option of each command that takes a path.
- **Why:** The path needs nothing new.
- **Gives up:** The user splits the URL into its scheme, domain and rest by hand.
- **Checked:** `ge` accepts such a path. No import into this hierarchy is built yet. How a URL is split is the choice [url-root-and-user-names](#url-root-and-user-names).
- **To change it later:** Add a directive. Nothing is stored.
- **Details:** [Where imported URLs are stored](imports-types-and-migration.md#where-imported-urls-are-stored)

## pinning-commands

- **Chosen:** One setting per device, `ge sync all-files <dir> on|off` or a switch on the sync page, off by default. Turning it on shows the download size. Single nodes can't be pinned.
- **Instead of:** (a) Also pinning single nodes, which needs a rule for how far to follow edges. Version 1 evicts nothing, so a file that was opened stays anyway. (b) No command, so that no device could be made to hold every file.
- **Why:** It is one switch. It covers working offline, and a full copy of the files on one Mac, replaced versions included, which makes its backups complete.
- **Checked:** Two agents searched the code. Both programs create the setting as off, and nothing turns it on. The download size can be added up from the sizes in `data`. Not built.
- **To change it later:** Change the command or the switch. The setting is local.
- **Details:** [Wants and pins](blobs.md#wants-and-pins)

## build-order

- **Chosen:** The specification gives constraints and gates, and no order for all the work.
- **Instead of:** A complete order, which would soon be out of date.
- **Why:** The gates cover what could cost data or the format. The rest is up to whoever builds it.
- **Checked:** Two agents, only the text.
- **To change it later:** Change the text.
- **Details:** [Gates](implementation-plan.md#gates)

## segment-cap

- **Chosen:** A segment with more than one change is at most 4 MiB, framing included. That also holds for segments that a later program merges.
- **Instead of:** 16 MiB for merged segments, with 64 instead of 16 merged at a time. That saves only merge uploads (an estimated 1,573 a year against 6,785, both free on R2). A device that catches up on a week needs about twice the requests (104 against 54). It is also a second limit, and such segments would have to be streamed.
- **Why:** The owner decided that writers keep a segment of several changes within 4 MiB. One limit for all writers is the simplest.
- **Checked:** Only arithmetic. That the owner's rule covers merged segments is an agent's reading.
- **To change it later:** Change the engine. Readers accept segments of up to 4 GiB.
- **Details:** [Segments](object-storage.md#segments)

## rollout

- **Chosen:** The first version that syncs real data can read a bucket in which a later program has merged segments: it takes each change once, whichever segments hold it, ignores `merged/`, and lists again when a listed segment is gone.
- **Instead of:** Leaving that to the version that merges. Every device would then need an upgrade before the first merge.
- **Why:** A program that can't would fail when segments are deleted, or report an upgrade for a directory that it doesn't need.
- **Checked:** Two agents, by reading.
- **To change it later:** Which directories version 1 ignores can't change once it is in use. The order of work can.
- **Details:** [What the format keeps open](compaction-and-snapshots.md#what-the-format-keeps-open)

## blob-collection-fence

- **Chosen:** Version 1 keeps the writer rule for blobs, and the text says that the known conditions for deleting a blob aren't enough. Stricter ones come with the command.
- **Instead of:** A stricter writer rule now: a device keeps the bytes of every blob it refers to until it has announced the reference. You couldn't copy a photo node offline if the photo isn't on the phone, for a command that doesn't exist yet.
- **Why:** Version 1 deletes no blobs, so nothing can go wrong in it. The owner's conditions stay.
- **Checked:** A model and random runs. With the conditions in the text alone, 58 of 24,000 runs lost the only bytes. A safer collector uses only what version-1 statuses hold. The second agent didn't repeat them.
- **To change it later:** Every device may need an upgrade before the first collection. Nothing in the format changes. The design of the command goes to the owner, since it can lose files.
- **Details:** [Collection and eviction](blobs.md#collection-and-eviction), [collecting blobs later](../storage-sync-verification.md#collecting-blobs-later)

## nfc-unassigned-code-points

- **Chosen:** Two programs may normalize a text differently if one doesn't know some of its characters yet. For characters that both know, they must agree.
- **Instead of:** (a) One frozen Unicode version. Both programs would ship their own tables for good, and newer characters would never be normalized. (b) Refusing unknown characters in labels, new emoji included. (c) Comparing without normalizing, against the owner's rule.
- **Why:** It takes a character with combining marks that is newer than one of the programs, and nothing is lost.
- **Checked:** Two agents compared 703,038 pairs of characters with Python's Unicode 17 tables. The app's transform had none wrong and `ge` 20, all in scripts that it doesn't know yet. That Unicode never changes the normalization of assigned characters is from memory. iOS wasn't tested.
- **To change it later:** Change both programs. A label stored differently keeps its bytes until someone types it again.
- **Details:** [Label texts on a device](labels-and-system-nodes.md#label-texts-on-a-device), [the shared vectors](../storage-sync-vectors/README.md#label-text-vectors)

## left-out-nodes-in-use

- **Chosen:** The import of a node-file graph refuses, before it writes anything, if a node that it leaves out is used for something else: a day of the date tree with a link of the user's, for example. It lists every case at once, and the user tidies up in the old graph. The same goes for a label under `import-urls` that isn't a URL, and for an edge from `system-nodes` that has the name of a system node directly under it and leads to another node. `ge` doesn't refuse to make such an edge in a node-file graph: the check of the import finds it wherever it came from, and that format goes with the migration.
- **Instead of:** (a) Keeping such a day as an ordinary node. It then no longer says which day it was, and links to `import-dates` and `file-hashes` need another rule. (b) Keeping it under `import-dates`, which the owner removes completely. (c) Dropping the links with a printed list, which is easy to miss.
- **Why:** Refusing loses nothing and needs one check. The work is small: in the owner's graph, 30 links at 6 nodes. 25 of them are at 4 day or month nodes, and 5 only lead to `import-dates` or `file-hashes`. Every one of the owner's 22,266 URL links is a URL that can be split.
- **Gives up:** The user has to tidy up before the import. Links from `sequence-ids` to these nodes (564) are dropped without asking, since they only hold the old number of a node that is gone.
- **Checked:** Two agents. The counts are of 2026-12-23. `ge` never makes such links itself: the only one that it adds to these two nodes comes from `system-nodes`. The import is built in `ge`.
- **To change it later:** Change the import. Nothing is stored.
- **Details:** [Importing node files](imports-types-and-migration.md#importing-node-files)

## url-root-and-user-names

- **Chosen:** The rest of a URL starts after the slash that follows the domain, if there is one. So `https://a.com?q=1` and `https://a.com/?q=1` are stored alike. A URL with a user name or password is refused.
- **Instead of:** (a) Keeping the slash in the rest, so that it is never empty. Every label then starts with a slash that needs quotes in a path, and the decided example has none. (b) Storing the user name with the domain, which puts passwords into lists and into the history for good. (c) Dropping the user name silently, so that the stored URL doesn't download again.
- **Why:** The two spellings are one address for http and https, and one rule covers every case.
- **Checked:** The migration writes none of these cases: none of the owner's 22,266 URLs has a user name, no path, or a path of only `/`. An agent rebuilt 14,064 generated URLs from their two labels, up to the scheme, capitals in the domain and that slash. That the two spellings are one address (RFC 3986, section 6.2.3) is from memory.
- **To change it later:** Accepting user names changes only `ge`. Another way to split would leave earlier URLs of these kinds under their old labels.
- **Details:** [Where imported URLs are stored](imports-types-and-migration.md#where-imported-urls-are-stored)

## same-place-first

- **Chosen:** If the edge that an import would write already leads to a node with the same content, the import uses that node and writes nothing. Only otherwise does it look for the content elsewhere.
- **Instead of:** Looking for the content everywhere at once and using the smallest id. If two nodes have the content, a URL that is downloaded again can then get a second edge, to the other node. A file whose type the user replaced by hand would get a new node each time.
- **Why:** Importing the same thing twice must change nothing.
- **Checked:** Two agents. `ge` does this on SQLite graphs already (`importUnder` in `cli/src/Graph/Import/ByteString.hs`).
- **To change it later:** Change the import. Nothing stored changes.
- **Details:** [Reusing a node with the same content](imports-types-and-migration.md#reusing-a-node-with-the-same-content)

## types-as-tags

- **Chosen:** What the user sets by hand is stored as typed. Only a member of a node two steps under `mime-types` has a type. `tag` and other commands may write there.
- **Instead of:** (a) Changing what the user types to lowercase, which `tag` can't do without a rule for types. (b) Counting members one step under `mime-types` too, which would give a file a type such as `image`.
- **Why:** It is the structure of tags again. That files are members of a type in two steps, such as `image/png`, comes with the owner's answer on types, and isn't an agent's choice.
- **Checked:** The owner's graph has no edges under either node. An agent made and listed such a type with today's `ge`, on graphs of both kinds.
- **To change it later:** Change the commands. Types set by hand until then can be moved with `mg`.
- **Details:** [Media types and file extensions](imports-types-and-migration.md#media-types-and-file-extensions)

## type-with-first-data

- **Chosen:** Whatever first gives a node data writes its type: the migration, imports, `text`, `desc`, `vi` and notes in the app. `sd` and `swd` don't.
- **Instead of:** (a) Only the migration and imports, which is what the owner was asked about. Notes written before the migration would then be in the list of texts, and later ones not. (b) `sd` and `swd` too, which would have to download the content or copy the types.
- **Why:** The owner wants all files to have types. One rule, "with the first data", covers every way to make a file, and descriptions need no exception.
- **Checked:** One agent, by reading. Of the owner's 1,917 small texts, 941 were descriptions on 2026-11-04.
- **To change it later:** Change what the commands write. Adding types to older nodes then shows them as modified that day.
- **Details:** [Who writes types](imports-types-and-migration.md#who-writes-types)

## labels-without-types

- **Chosen:** Plain labels, the nodes that hold a label's name, and system nodes get no type edge. Labels and names count as `text/noeol` without one, since programs can see that a node is a label. An import never takes a label for a file, even if the user gave the label a type.
- **Instead of:** Typing them as `text/plain` like other small texts. That is more than 100,000 further edges, and the list of texts would be mostly labels. An import could also take a label for a file with the same text.
- **Why:** The owner said "except perhaps plain labels", and on 2026-12-25 that labels use the type `text/noeol`, which leaves open whether it is stored. Names and system nodes are left out for the same reason.
- **To change it later:** Write the types. The labels that the migration made would then show as modified, which no list of files shows.
- **Details:** [Who writes types](imports-types-and-migration.md#who-writes-types), [Reusing a node with the same content](imports-types-and-migration.md#reusing-a-node-with-the-same-content)

## hierarchy-texts

- **Chosen:** Programs write the text of a hierarchy label only if it has none, and never give an id another text. A writer that needs a label for such a text treats the hierarchy's label like any other plain label, and uses the smallest id. If the user has renamed an indexed system label, it is shown by its first key and not by the program's own text.
- **Instead of:** Always using the hierarchy's own label for its text, which is an exception to the rule for twins. Or always showing the program's text, so that a renamed label is listed as `description@…` although typing `note` finds it. Or setting the program's text again whenever a program opens the graph. That undoes a user's rename, and two programs with different texts for one id would each write theirs, a data conflict that nobody asked for.
- **Why:** The hierarchy is written first, so there is no other label with these texts at that point. One can arise later, if a user edits another label's text or a new version adds a text that is in use. Twins are read as one, also as keys of the index, so nothing goes wrong then.
- **Checked:** Two agents, by reasoning over the rules for twins, the index and repair. One agent, by reading, for a renamed label. The implementation session reports that both programs no longer have the exception.
- **To change it later:** Change the programs. Nothing stored changes.

## schema-version-four

- **Chosen:** The tables of the format to be frozen are schema version 4. Programs for it refuse the versions 1 (the prototype's), 2 (numbered changes) and 3 (changes without their program and zone). Nothing migrates them.
- **Instead of:** A migration from version 2, which would have to compute an id for each change and rewrite every removal. From version 3, it would have to add two fields to each change, which changes every id. Or using an old number again, with which an older program would open a database that it misreads.
- **Why:** When this was chosen, the format wasn't frozen, and the owner makes no SQLite graphs before the switch, as the implementation session reports.
- **To change it later:** Write a migration, as long as nobody has deleted the old databases.
- **Details:** [Schema](local-database.md#schema)

## copies-keep-their-id

- **Chosen:** Nothing notices that a database is a copy. A copy and its original share a device id and a log in the bucket until the user runs `ge sync rejoin` in one of them.
- **Instead of:** A marker that tells a copy by the machine it is on, with a new id for each copy. The device list would then show copies apart by itself. It misses clones and restored disks, and needs the marker, the check and a place for the old ids.
- **Why:** Edits are safe either way, so the marker would only serve the display. The cost is that two copies show as one device, and that retiring it retires both.
- **Checked:** Copies that nothing notices, in the models of two agents, without a failure.
- **To change it later:** Add the marker. Ids of devices are only labels, so nothing stored changes.
- **Details:** [Copies and device identity](copies-and-device-identity.md)

## dismissing-loss-notices

- **Chosen:** The user can dismiss the notice about missing changes. It comes back only when another change is missing. `ge sync status` goes on showing the number.
- **Instead of:** A notice that stays until everything is back. If no device or backup holds a change any more, it would stay for ever. Or a command that declares a change lost, which the owner doesn't want.
- **Why:** The user can't do more than run the repair everywhere. After that, the number in the status is enough.
- **Checked:** One agent, by reading.
- **To change it later:** Change the programs. Nothing in the format changes.
- **Details:** [What the bucket lacks](discovery-and-upload.md#what-the-bucket-lacks)

## listing-age-limit

- **Chosen:** A listing of segments that took more than an hour isn't used, and counts as one that failed. The next discovery lists again.
- **Instead of:** (a) Listing again at once, which needs rules for what the unused listing has already queued or counted, to save the time until the next discovery in a rare case. (b) No limit. Version 1 is complete without one, since nothing is deleted. But a later program that replaces small segments could then not know how long to wait before it deletes the old ones, since a device can sleep in the middle of a listing and go on days later.
- **Why:** With the limit, that program only has to leave the new segment in the bucket for clearly longer than an hour, such as a day. It costs one check. A year of changes takes about 75 requests, so work alone never reaches an hour.
- **Checked:** That a device is complete after a complete listing, as long as no segment goes meanwhile, is proved in Lean (`verification/lean/Join.lean`).
- **To change it later:** The hour can be shortened at any time. Once a later program relies on it, it can't be made longer, or left out.
- **Details:** [Discovery](discovery-and-upload.md), [Compaction and snapshots](compaction-and-snapshots.md)

## parallel-fetches

- **Chosen:** The engine fetches several segments at once when it reads much, 16 to start with, and several files at once, stored in groups. It opens at most 36 connections to a host.
- **Instead of:** (a) One at a time, which would take more than an hour and a half for the simulated year, and got about 5 files a second. (b) 64 segments, which would take 2 minutes instead of 7, but may be too many for a phone or the provider. (c) 20 connections, with which files, segments and uploads together went at a bit more than half the speed.
- **Why:** Changes apply in any order, and files don't depend on each other, so nothing has to wait for an earlier one. A group of files shares its full flushes.
- **Checked:** Segments only computed, at an assumed 85 ms for each request. Files measured on a Mac against a local server at 75 ms: about 180 small files a second. Not with a real bucket or on an iPhone.
- **To change it later:** Change the numbers after measuring.
- **Details:** [New devices](rebuilding-and-recovery.md#new-devices), [Fetching](blobs.md#fetching), [the requests](../storage-sync-verification.md#changes-named-by-their-hashes)

## errors-of-downloads

- **Chosen:** If pinned files don't come, the graph's status says so, also if discovery works. This problem alone stays grey in the app, however long it lasts.
- **Instead of:** (a) Showing it only at the file, which nobody sees who doesn't open it. (b) Red after a day, as for other errors. The app syncs in the background without fetching files, so nothing there would end the problem, and the app would open with a red line that isn't true any more.
- **Why:** The edits are safe and arrive. An error that needs somebody, such as a refused key, is red at once as before.
- **To change it later:** Change the status.
- **Details:** [Wants and pins](blobs.md#wants-and-pins)

## validity-details

- **Chosen:** Some details of what is valid. A CBOR tag may hold any well-formed content, so no rule on bignums is needed. An empty list in the directory is valid. A status or directory object of more than 1 MiB is junk, so that nobody with only the bucket's credential can make every device load gigabytes. For a segment, a status and the directory, every format version other than 1 is an unknown one, also 0 and very large numbers, and the object is never overwritten. A tag of the same change must name an earlier action than the one that lists it. A segment without changes is valid. Which keys of an action are known depends on its kind, and an action whose kind is broken waits for an update if it also has an unknown key.
- **Instead of:** Accepting any index, with which a change could kill a fact that it adds later, or name one that never exists. Refusing empty segments, or not checking the ranges, which leaves programs to differ. Calling a very large version invalid, so that a program could overwrite what a newer one wrote.
- **Sizes:** A change may take 4 GiB minus 60 bytes, not the whole 4 GiB of a segment, since one that fits only at a low position couldn't be sent again by a repair. A writer checks the size of a status and the directory before it uploads them, since a reader treats a longer one as missing. Astra found both on 2026-12-25 and tested the first with a change of that size.
- **Why:** Both programs must agree on what is valid. No writer needs what these rules forbid.
- **Checked:** Two agents, by reading: one found the gaps from the code, another settled them.
- **To change it later:** It needs a new format version, since the format is frozen.
- **Details:** [Tags and lists of tags](operations.md#tags-and-lists-of-tags), [How readers check a segment](object-storage.md#how-readers-check-a-segment)

## directory-of-another-key

- **Chosen:** An engine that finds the graph's directory sealed with another key stops and names both keys.
- **Instead of:** Replacing it as junk. That would hide that two devices use different keys for one graph, and the other device would replace it in turn.
- **Why:** It should never happen, so stopping costs nothing in ordinary use, and a person has to look. Someone with only the bucket's credential could cause the stop, but they could delete everything as well.
- **Checked:** Two agents, by reading.
- **To change it later:** Change the engine. Nothing is stored.
- **Details:** [The directory](devices-and-the-directory.md#the-directory)

## status-id-limit

- **Chosen:** A status names at most 50,000 last ids, first those that its device doesn't hold.
- **Instead of:** No limit, with which a status could grow past 1 MiB and be junk for every reader. Or refusing to write a status, which stops the device's syncing.
- **Why:** There is about one id for each database. More come only from changes that wait for an update. The ids only serve to notice losses.
- **To change it later:** Change the writer.
- **Details:** [The status object](devices-and-the-directory.md#the-status-object)

## interrupted-rebuild

- **Chosen:** If a newer program's rebuild was interrupted and an older one can't read all the changes, the older one doesn't finish it. The graph stays read-only until the newer program does.
- **Instead of:** Finishing without those changes. Their facts would be missing until the update, and edits made meanwhile wouldn't take them into account.
- **Why:** The owner's rule that a rebuild refuses rather than hide facts, applied to the second half of a rebuild. It takes a downgrade in the middle of a rebuild to get there.
- **Checked:** Two agents, by reading.
- **To change it later:** Change the programs. Nothing is stored.
- **Details:** [Rebuilding](rebuilding-and-recovery.md#rebuilding)

## missing-file-notice

- **Chosen:** When a device sends a change whose file neither it nor the bucket has, it says so, whoever wrote the change. The text names the repair on the other devices, and the notice goes when the file turns up. It also covers a wanted file that the bucket turns out to lack.
- **Limit:** If the bucket has lost a file that came from another device, and nobody here has wanted it, nothing says so. If the user happens to store the same content here again, only a repair uploads it, and retiring this device doesn't name it.
- **Instead of:** Only for changes with the device's own id. After `ge sync add`, a merge or a copy, the database has a new id, and its earlier changes would go without a word. Or holding such changes back, which stops edits because of a file that may be gone for good.
- **Why:** A file that is missing everywhere must not go unnoticed. "Lost" would be wrong, since another device may have it.
- **Checked:** A model of every state of one file with up to two faults (`verification/test_files_of_changes.py`). With the rule, no case is left without a notice.
- **To change it later:** Change the engine. Nothing in the format changes.
- **Details:** [Blobs](blobs.md)

## count-after-lost-status

- **Chosen:** A device whose own status is gone lists its own log, reads what is new there, and goes on counting from the last position that it could read there, or from the last count that it knew, if that is higher.
- **Instead of:** (a) Counting from the highest name in the listing. Anyone with a credential for the bucket could then put junk under the highest possible position, and the device could never upload again under its id. (b) Counting from 0. Other devices that had read further would miss new edits until their next complete listing, once the count had grown past what they had read.
- **Why:** One listing in a rare case, against edits that come up to a day late.
- **Limit:** A status that was put back to an older version has the same effect as a lost one, but the rule doesn't cover it. It is rarer, and the complete listing finds what was missed.
- **Checked:** A test of the engine showed that a planted name stops a device for good if names count. In a model (`verification/test_change_sets.py`), this rule broke nothing in 1,000 runs with planted names, failing downloads, copies and restored disks. If every name counted, a device was blocked for good in 886 of them. Without any daily listing, 66 of 1,000 runs with a lost status still ended with a device that missed a change, instead of 953.
- **To change it later:** Change the engine. Nothing in the format changes.
- **Details:** [Writing the status](discovery-and-upload.md#writing-the-status)

## files-beside-changes

- **Chosen:** Files are uploaded beside the engine's other work, and changes that need none of them are sent meanwhile.
- **Instead of:** Sending strictly in the order of writing. One video on a slow connection would then hold up every other edit, and what comes from other devices, for hours.
- **Why:** Changes apply in any order. Another device may see a note before the photo that was added earlier. If it makes its daily listing during a long upload, it can report a change as "missing or not sent yet", until the next listing after it arrives.
- **Limit:** If the disk goes back to an earlier state while a change waits for its file, that edit is lost, as any edit that wasn't sent. If a later change that names it was already sent, the other devices report it as missing until the user dismisses the notice. The report is true. In the strict order, the same loss would go unnoticed there.
- **Checked:** By a simulation with an upload of two hours, for the strict order. The limit was found by reading.
- **To change it later:** Change the engine. Nothing is stored.
- **Details:** [Blobs](blobs.md), [Upload](discovery-and-upload.md#upload)

## failed-uploads

- **Chosen:** A failure that doesn't concern the segment's changes, such as a lost connection or a refused credential, shows as the sync's error. After three in a row, the engine stops trying the other segments and begins again after 30 seconds. Only a refusal for size and local errors give an `upload blocked` notice.
- **Instead of:** A notice for every segment that fails, which would name edits that nothing is wrong with whenever the connection is down.
- **Why:** The notice asks the user to do something about certain changes. Without a connection there is nothing to do about them.
- **To change it later:** Change the engine. Nothing stored changes.
- **Details:** [Upload](discovery-and-upload.md#upload)

## held-back-changes

- **Chosen:** A change that its device holds back alone, because its file can't be read or it fails validation, doesn't hold back the others. Other devices then report it as "missing or not sent yet". The device that holds it shows why.
- **Instead of:** (a) Listing such changes in the status, so that other devices can tell them from a loss. That is a permanent field for a rare case. (b) Holding back every later change too, which stops the device's syncing because of one file.
- **Why:** The words are true in both cases, and the user finds the reason on the device that has the change. The cost is a notice on every other device that no repair ends until the change is sent.
- **Limit:** A device knows its own malformed change by its current device id. One written before `ge sync add`, a merge or a rejoin carries the earlier id, so it is sent, and every reader applies it as nothing. Writers check each change before they commit it, so this needs a bug in that check.
- **Checked:** Two agents found the false notice, one of them in runs of a model. The wording wasn't tried on anyone.
- **To change it later:** Add the ids to a status as a trailing element. Version-1 readers ignore elements that they don't know.
- **Details:** [What the bucket lacks](discovery-and-upload.md#what-the-bucket-lacks), [The status object](devices-and-the-directory.md#the-status-object)

## joining-total

- **Chosen:** A joining device stores the number of listed segments in `sync_state.joining_total`, so that every program can show how far the join is.
- **Instead of:** Showing only how many segments are read, in programs other than the one that runs the engine. On a Mac, that would be all of them, and the user couldn't tell how long it takes.
- **Why:** The wait can take minutes, and nothing can be edited meanwhile.
- **Checked:** By reading only.
- **To change it later:** Change the key. It is local to each device.
- **Details:** [New devices](rebuilding-and-recovery.md#new-devices), [Sync state](local-database.md#sync-state)

## repair-report

- **Chosen:** The engine stores what a repair found in `sync_state.repair_report`, as numbers. Every program makes the text of the report from them.
- **Instead of:** (a) Keeping the report in the engine's memory. `ge sync repair` runs in another process, and couldn't show it. (b) Storing the finished text, which the app couldn't translate. (c) A notice, which would have to be dismissed after each repair.
- **Why:** The command only watches the database. The numbers outlast a crash and an interrupted wait, so `ge sync status` can still show them.
- **Checked:** By reading only.
- **To change it later:** Change the key. It is local to each device.
- **Details:** [The repair](rebuilding-and-recovery.md#the-repair), [Sync state](local-database.md#sync-state)

## remote-changed

- **Chosen:** A database remembers the bucket that it syncs with. If the configuration entry names another graph or bucket, the engine stops and names the ways out: `ge sync repair` if only the bucket differs and the graph can move, and otherwise `ge sync join --merge`, with `ge sync add` for another graph. `ge sync add` without a bucket takes the one that the database remembers, but never changes the bucket of an entry that names the same graph.
- **Instead of:** (a) Moving as soon as the configuration changes. A mistyped setting would then send the graph to another place, unasked. (b) Not noticing. The database would keep the old bucket's records, take changes for sent that the new bucket lacks, and make other devices report losses. (c) A command of its own for moving, which is one more to learn. (d) Naming only one way out if the graphs differ. The program can't know whether the user wants the backup's graph or the one that it was merged into.
- **Why:** The configuration file can be edited by hand and in the app, and a directory can be replaced by a backup, so only a comparison of the two can tell. The owner wants the repair to run only when asked.
- **Checked:** The comparison and the ways out, in the model of [`place-in-the-entry`](#place-in-the-entry). That the engine must wait until the repair has marked what the bucket lacks was run too: without it, 2,426 of 20,000 runs reported losses that weren't any, and with it none.
- **To change it later:** Change the engine. Nothing in the format changes.
- **Details:** [The place of a graph](rebuilding-and-recovery.md#the-place-of-a-graph), [Sync state](local-database.md#sync-state)

## merge-writes-no-statuses

- **Chosen:** A merge writes no status and no directory entry for the source's other device ids. The target's devices label their old versions with short ids.
- **Instead of:** A retired status for each of them, which carries the name. That needs rules for statuses that another device writes, and for ids that both graphs know.
- **Why:** Nothing needs these statuses to find or apply the changes. The names only show on versions of data in conflict.
- **Checked:** One agent, by reading.
- **To change it later:** Let the merging device write retired statuses for ids that have none. The format allows that.
- **Details:** [Merging graphs](rebuilding-and-recovery.md#merging-graphs), [Device names](devices-and-the-directory.md#device-names)

## device-list-behind

- **Chosen:** The device list says when another device last synced, and "behind" if the last ids in its status show that. It never says that a device is up to date.
- **Instead of:** The number of changes that it is behind. Last ids can't give that exactly, since a device can hold a change and lack an earlier one. Or only the time of the last sync.
- **Why:** A device can hold the latest change and still lack an earlier one whose file took long to upload, and its status can't show that. Someone who relied on "up to date" could discard the only complete copy. "Behind" is certain, since it is said only if this device holds all the changes that the other's last ids name, and it needs nothing in the format.
- **Checked:** One agent, by reading.
- **To change it later:** Change the display.
- **Details:** [`ge sync`](commands-and-configuration.md#ge-sync)

## device-name-length

- **Chosen:** A program removes U+0000 from a device's name and cuts it to 255 bytes before it writes the status.
- **Instead of:** No limit, with which a very long name makes the status larger than 1 MiB, and so junk for every reader. Or refusing the name, which would stop syncing if a system supplies it.
- **Why:** The name is only for display, and a hostname is at most 255 bytes long. With 50,000 last ids there is ample room left.
- **To change it later:** Change the writer. Readers accept any length.
- **Details:** [Device names](devices-and-the-directory.md#device-names)

## retiring-while-joining-or-paused

- **Chosen:** Retiring and rejoining refuse on a paused graph and name `ge sync resume`. A device that is still joining can retire itself and rejoin. After retiring this device, the command says how many changes weren't sent, what else may be only here, and which bucket the rest was sent to.
- **Instead of:** Refusing on a joining device, which would leave its id live although nobody uses it.
- **Why:** The repair already refuses on a paused graph. A joining device has written nothing, so nothing of its own can be lost. The user may erase a device right after retiring it, so the count belongs in the command's answer.
- **Checked:** Two agents. A joining device was checked in a [model](../storage-sync-verification.md#retiring-and-rejoining), a paused one only by reading.
- **To change it later:** Change the commands. Nothing in the format changes.
- **Details:** [Retiring this device](retiring-pausing-and-rejoining.md#retiring-this-device), [Rejoining](retiring-pausing-and-rejoining.md#rejoining)

## deleting-before-all-arrived

- **Chosen:** A deletion removes only what its device had applied. If a change that adds the node arrives later, the node is back, even if its device knew that a change was missing.
- **Instead of:**
  - Holding back the later segments of a log while an earlier one can't be fetched. That covers failed downloads, but not changes that wait for their file or are held back. One object that can't be fetched would hide every later edit of that device.
  - Refusing to delete while a change is known to be missing. A change that is lost for good would then forbid it for good.
  - Naming in every change what its writer had seen. That is a permanent field, and grows with the number of databases.
- **Why:** It needs a failed download or a long upload, and a deletion of just that node before the next try. The result can be seen and repeated. The same rule keeps edits that the user hadn't seen, which matters more.
- **Checked:** In 1 of 1,450 random runs with many failed requests, and in a test with two devices and one failed download. Tried for nodes, not for edges.
- **To change it later:** Holding back segments is a change of the engine only. A new field needs a new format version.
- **Details:** [Deleting a node](merge-semantics.md#deleting-a-node)

## requests-expire

- **Chosen:** A request to retire a device or to rejoin holds a time, which the program that asked renews every 10 seconds while it waits. The engine carries out only one that is at most a minute old.
- **Instead of:** A request that stays until an engine sees it, with which a device could retire days after the command was stopped. Or dropping requests whenever a pause ends, which every way of ending a pause has to do, and which doesn't cover a command that was killed.
- **Why:** The user who asked is still there and learns what happened. One rule covers interrupted commands, pauses and requests that are taken back. A repair still outlives its command, since it only adds what is missing.
- **Limit:** If the program is killed within a minute before the engine gets to the request, it is still carried out. So it is if the computer sleeps between the check and the write, or if the program is killed and the clock is then set back by about the time that has passed. If the clock is changed while it waits, it can have to be asked again.
- **Checked:** A second agent, in a model of every state (`verification/test_requests.py`): kills at any step, a computer that sleeps, a write that fails or loses its answer, and one change of the clock. It found that the check belongs before each attempt, and that the engine must note that it begins to write.
- **To change it later:** Change the programs and the engine. Nothing in the format changes.
- **Details:** [Requests end with their command](retiring-pausing-and-rejoining.md#requests-end-with-their-command)

## inactive-after-thirty-days

- **Chosen:** A device that hasn't synced for 30 days is shown as inactive.
- **Instead of:** A shorter time, with which a device that is used rarely would often be marked. Or no mark, so that the user has to read the dates.
- **Why:** The mark only helps the user to find devices that they may want to retire. Nothing else depends on it.
- **To change it later:** Change the number.
- **Details:** [`ge sync`](commands-and-configuration.md#ge-sync), [Retiring, pausing and rejoining](retiring-pausing-and-rejoining.md)

## configuration-watched

- **Chosen:** The service watches its configuration file, besides listening for the notification that programs post after a change.
- **Instead of:** Only the notification. A program that is killed between writing and posting then leaves an engine running on a paused graph, and an edit by hand goes unnoticed until a restart. Or reading the file at intervals, which wakes the Mac for nothing.
- **Why:** The system reports the change, whoever made it. The notification stays for the credentials, which aren't in a file.
- **To change it later:** Change the service.
- **Details:** [Sync configuration](commands-and-configuration.md#sync-configuration)

## last-upload-limit

- **Chosen:** An engine that stops spends at most 15 seconds on its last upload.
- **Instead of:** No limit, with which a bucket that never answers keeps the service from stopping, until launchd kills it. Or no last upload, with which other devices wait for the newest edits until the graph syncs again.
- **Why:** Nothing is lost, since what isn't sent stays marked.
- **To change it later:** Change the number.
- **Details:** [The macOS service](processes-on-one-device.md#the-macos-service)

## writers-check-tags

- **Chosen:** Before a writer applies an action of its own, it refuses it if a listed tag belongs to a live row of another fact, or to a change that isn't applied here.
- **Instead of:** No check. Every reader kills a listed tag whatever the action names, so one wrong tag would silently delete an unrelated edge or a node's data on every device. Or refusing every tag that isn't live, which would refuse correct edits, when a user saves over a version that was replaced meanwhile.
- **Why:** It needs only the tables, in the transaction that is open anyway. A dead tag of another fact does no lasting harm, since a rightful removal killed it. A device that receives the faulty action before that removal lacks the fact until the removal and what came with it arrive.
- **Limit:** It protects only against the writer's own mistakes, and not if its tables are damaged or if another program lacks the check. It doesn't notice an action that names the wrong fact with that fact's own tags.
- **Checked:** By a second agent in a model: in 50,000 random histories with a careless writer, the check always gave the state in which only tags of the named fact die. Without it, 48,633 differed.
- **To change it later:** Change the writers.
- **Details:** [Writing a change](writing-and-applying-changes.md#writing-a-change)

## check-types

- **Chosen:** A command `check-types` without arguments lists the files with a stored type that contradicts their content, with the commands that correct each. Nothing is listed where the content can't tell, as between texts. It counts what it couldn't check, and always exits with 0.
- **Instead of:** (a) Listing every file whose stored types lack the type found, which would list each type set by hand every time. (b) Comparing with the content that the file had when it got its type, which needs old content that may be gone from the device. (c) Correcting types, which could replace what the user set. (d) Failing when it finds something, as `fsck` does, though nothing is damaged.
- **Why:** The owner asked for a command that lists such files (2026-12-25). How it decides, what it is called and what it prints were left open.
- **Limit:** A text whose language changed isn't listed, since the content can't tell it reliably.
- **To change it later:** Change the command. Nothing is stored.
- **Details:** [Types that no longer fit](imports-types-and-migration.md#types-that-no-longer-fit)

## fsck-of-sqlite-graphs

- **Chosen:** `fsck` copies the database in one short read and checks the copy. It reads and hashes every file of data each time. It fails with `check-incomplete` if it found no damage but could not check a main part, for example while the graph is being rebuilt.
- **Instead of:** (a) Checking the database in place, which keeps one long read open while other programs write. (b) Hashing the files only with an option. Nothing else notices a damaged file, and nobody would think of the option. (c) Ending without an error when something could not be checked, which reads like "no damage".
- **Why:** A check that says "no damage" must have looked. The user starts it by hand, and nothing waits for it.
- **Limit:** It takes long with large collections of files, and needs room for a copy of the database. After a crash, SQLite drops what follows a damaged place in its `-wal` file, and `fsck` then sees a sound, older state.
- **To change it later:** Change the command. Nothing is stored.
- **Details:** [Commands and configuration](commands-and-configuration.md)

## credentials-per-bucket

- **Chosen:** A device stores credentials for each bucket. `set-credentials` takes the bucket from the configured graphs if there is only one, and the commands that go to a new bucket ask for its credentials.
- **Instead of:** (a) One set for the whole device. A move to another provider, or with a token that is limited to one bucket, then can't look at the old bucket once the new credentials are stored, so nothing says what would be left behind there. (b) One set for each endpoint, which has the same fault with tokens limited to one bucket. (c) One set for each graph, which has to be entered again for each graph in the same bucket.
- **Why:** It is one rule for one graph, several graphs and a move. With one bucket, as usual, the user notices nothing.
- **Limit:** A token for several buckets is entered once for each. Credentials of a bucket that isn't used any more stay in the Keychain.
- **To change it later:** The programs change, and the user enters the credentials again.
- **Details:** [Credentials](commands-and-configuration.md#credentials)

## import-source-unchanged

- **Chosen:** The import compares name, size, modification date and inode of every file in the source before and after, and stops if anything differs.
- **Instead of:** (a) Only telling the user not to use the graph meanwhile. iCloud can change it too. (b) Reading and hashing everything twice, which doubles the time and finds only changes that keep size, date and inode. (c) Copying the source first, which has the same problem while it copies.
- **Why:** Without it, a swap of two nodes' data during the import lost one of them in the new graph without a message, in 3 of 3 tries.
- **To change it later:** Change the import.
- **Details:** [Importing node files](imports-types-and-migration.md#importing-node-files)

## import-target

- **Chosen:** Nothing may be at the target of an import. A target inside the source or in iCloud Drive is refused.
- **Instead of:** Accepting an empty directory. The import replaces it, so its permissions and attributes are lost, and a private directory became readable for others. Links, `.` and a `.DS_Store` would each need a rule too.
- **Why:** One rule without exceptions. The source must not change, and a database can't be in iCloud Drive.
- **Limit:** A folder that iCloud keeps in sync elsewhere, such as Documents, isn't recognized.
- **To change it later:** Change the import.
- **Details:** [Importing node files](imports-types-and-migration.md#importing-node-files)

## import-report

- **Chosen:** After an import, `ge` says how many member edges it added for edges with labels of their own. It counts links that became one or were left out. Everything that stops the import, unknown fields included, is listed at once.
- **Instead of:** (a) Saying nothing, as the rules are kept. The user would notice a surprise much later. (b) Naming each added edge, although nothing about it needs a decision. (c) Stopping at links that become one, although nothing is lost.
- **Why:** The owner decided that the import adds the edges. The numbers show whether they are as many as expected.
- **To change it later:** Change the import, before the migration.
- **Details:** [Importing node files](imports-types-and-migration.md#importing-node-files)

## program-and-zone-details

- **Chosen:** Both fields are present in every change, those of an import included. The program is a text with a name and a version. The zone is a whole number of minutes, and a day or more makes the change invalid. Neither affects anything but what is shown and, like every field, the id.
- **Instead of:** (a) Making them optional. An absent one would mean nothing, and readers would have one more case. (b) The name of the time zone, such as `Asia/Tokyo`, which takes more bytes and needs a table of zones to be read. (c) Rules for the program's text, which could make a change invalid for something that is only shown. (d) A version number that is raised by hand, which gets forgotten in just the case that it is for. (e) That number together with the commit, 6 bytes more for each change, for a number that never changes.
- **Why:** The owner decided that each change has them (2026-12-25), not their form.
- **Gives up:** From the zone alone, a program can't tell which place it was. A commit that is rebased later is found only in the history that `jj` keeps on the machine. Two builds with different uncommitted changes look the same.
- **To change it later:** What programs write as their version can change at any time. The rest needs a new format version, since the format is frozen.
- **Details:** [The operation map](operations.md#the-operation-map)

## import-future-times

- **Chosen:** An import stops if the source has times later than this device's clock shows. An option imports them cut to the moment of the import.
- **Instead of:** (a) Naming the nodes afterwards. With a clock that is years behind, that would be nearly all of them, in a change that can't be taken back once it is synced. (b) Keeping such times as they are, against the rule that readers cut them, which holds for all changes. (c) Asking a time server, which needs a network.
- **Why:** One wrong clock on the day of the migration would cost the dates of many nodes for good, and running the import again costs minutes.
- **Limit:** A clock that is behind goes unnoticed if the source has no later time. Then nothing is cut either.
- **To change it later:** Change the import, before the migration.
- **Details:** [Importing node files](imports-types-and-migration.md#importing-node-files)

## long-label-texts

- **Chosen:** A label whose text is over 64 KiB is shown by its id, as one whose text is missing, and programs don't read the text to show a node.
- **Instead of:** Reading every label whole, which can take gigabytes of memory if a file was written to a label's node. Or showing the beginning of the text, which needs a rule of its own for text that is cut and not checked to its end.
- **Why:** Nobody types a label that long. It stays usable by id and by typing or pasting its text, and its data can be read like any other.
- **To change it later:** Change the programs. Nothing stored changes.
- **Details:** [Labels and system nodes](labels-and-system-nodes.md)

## moved-directory-check

- **Chosen:** Inside the transaction that refers to a new file, a program checks that the graph's path still leads to the database that it has open, and otherwise refuses the edit.
- **Instead of:** Writing files relative to an open handle of the directory. The edit would then succeed in the moved graph, but every file operation of both programs would need its own version for it.
- **Why:** Astra found on 2026-12-25, with a run, that an edit's only file could go to another graph that had taken the directory's place. The check needs one comparison for each edit with a file.
- **To change it later:** Change the programs. Nothing stored changes.
- **Details:** [The local store](blobs.md#the-local-store)

## room-for-later-writers

- **Chosen:** A later program adds elements of at most 64 KiB to a status or the directory. Readers of version 1 don't enforce it.
- **Instead of:** A limit that readers enforce. It would be permanent, and an object over it would count as junk.
- **Why:** Version 1 adds none. Astra showed on 2026-12-25 that a large unknown element leaves no room for a retirement.
- **To change it later:** Change the text, as long as readers of version 1 can still handle what is written.
- **Details:** [The status object](devices-and-the-directory.md#the-status-object)

## nothing-sent-before-the-mark

- **Chosen:** After a request for a repair, a merge, a move or a switch to synced, the engine uploads nothing, writes no status of its own and reports no losses until it has marked what the bucket lacks. A graph that goes to a new place forgets the old bucket's records, and marks every change as not sent.
- **Instead of:** Going on as usual while the repair reads the bucket.
- **Why:** The device doesn't know yet which changes the bucket holds. Its status could name some that aren't there, and other devices would report losses that aren't any.
- **Checked:** In a model, 2,426 of 20,000 runs reported such losses without the waiting, and none with it.
- **To change it later:** Change the engine. Nothing in the format changes.
- **Details:** [The repair](rebuilding-and-recovery.md#the-repair)

## repair-details

- **Chosen:** The owner decided that one command repairs the bucket. Agents chose its name `ge sync repair`, that it also puts back lost files, that the changes go into the repairing device's own log, that it writes the status even if nothing was missing, and that a merge, a move and a switch to synced use it.
- **Instead of:** Steps of their own for a merge, a move and a switch, which do the same work. A status only if something was missing, with which other devices couldn't notice a later loss.
- **Why:** One procedure sends whatever a bucket lacks, whatever the reason.
- **Checked:** In two models without deleting, 0 of 60,000 and 0 of 20,000 runs lacked an edit that any device held, after one repair on each device and backup.
- **To change it later:** Change the programs. Nothing in the format changes.
- **Details:** [The repair](rebuilding-and-recovery.md#the-repair)

## details-of-hash-names

- **Chosen:** The owner decided that changes are named by a hash of their content. Agents worked out the rest: which bytes the hash covers, and that an id has 16; the 8 random bytes and the previous change's id in each change; the last ids in a status; the elements of a segment; that changes apply in any order; a complete listing once a day; that an upload starts again after a refused status; and that a change without an id is skipped alone.
- **Instead of:** (a) Calling a whole segment invalid because of one change over the item cap. The others in it are sound. (b) No daily listing. In a model, 922 of 20,000 runs failed without it.
- **Why:** The random bytes keep equal edits apart, and the previous and last ids let devices notice a loss. The rest follows from names that don't depend on a place in a log.
- **Checked:** In the models of two agents, 0 of 80,000 and 0 of 100,000 runs failed.
- **To change it later:** What is stored in the bucket is frozen with the format since 2026-12-26, so it needs a new format version. The owner froze it without being asked about each of these points. The daily listing and the new start of an upload are only the engine's.
- **Details:** [The id of a change](operations.md#the-id-of-a-change), [Segments](object-storage.md#segments)

## storing-large-changes

- **Chosen:** A fetched segment larger than 4 MiB opens into a cache file, and nothing of it reaches the database until it is whole and checked. A large change is stored in rows of at most the item cap.
- **Instead of:** Writing to the database while the segment arrives, which an interrupted fetch would leave there. One row for the whole change, which has to fit in memory.
- **Why:** The owner decided that a large change travels alone in one segment of up to 4 GiB, as a stream. These two rules store it in the same way.
- **To change it later:** Change the programs. Readers join rows of any size, and nothing in the bucket changes.
- **Details:** [Segments](object-storage.md#segments), [Schema](local-database.md#schema)

## single-key-details

- **Chosen:** The owner decided that a graph has one key for good. Agents worked out that kinds 3 and 4 stay reserved, that headers and Keychain accounts still name the key by a 16-byte id, that an object with another key id is junk, and that the format check also lists the graph's root.
- **Instead of:** Numbering the kinds anew without the two. Leaving out the key id, so that a later version with several keys would have to wrap every object again.
- **Why:** It leaves room for a later version with several keys. The listing of the root finds a directory such as `keys/` that such a version adds.
- **To change it later:** The kinds and the header are frozen with the format since 2026-12-26, so they need a new format version. The format check is only the engine's.
- **Details:** [Graph keys](encryption.md#graph-keys), [Object kinds](encryption.md#object-kinds)

## key-replacement-steps

- **Chosen:** The order of the steps after a device is lost, and of those that replace a graph's key by moving to a new graph.
- **Instead of:** Leaving the order to the user. Before the lost device is out of the Apple account, it still receives the new graph's key. A device that goes on with the old graph writes more under the old key.
- **Why:** The owner decided that a key is replaced by a merge into a new graph. The order follows from what iCloud Keychain and the merge do.
- **To change it later:** Change the text. No program depends on it.
- **Details:** [A lost or stolen device](encryption.md#a-lost-or-stolen-device)

## editing-during-recoveries

- **Chosen:** The user can go on editing during a repair and a merge.
- **Instead of:** Holding back writes until it is done, which can take long and needs the network.
- **Why:** An edit made meanwhile is one more change that isn't sent yet.
- **To change it later:** Change the programs. Nothing in the format changes.
- **Details:** [Merging graphs](rebuilding-and-recovery.md#merging-graphs)

## rebuild-checks

- **Chosen:** Before a rebuild empties the tables, it also refuses if a change is damaged or if the disk has too little space.
- **Instead of:** Checking only whether the program can read every change, as the owner decided. The rebuild would then stop halfway, with a graph that can't be used.
- **Why:** The same reason as the owner's: after a refusal, the graph stays usable.
- **To change it later:** Change the programs. Nothing is stored.
- **Details:** [Rebuilding](rebuilding-and-recovery.md#rebuilding)

## keep-needs-data

- **Chosen:** `mg` refuses `--keep` on a node that has no data, or only a deletion.
- **Instead of:** Taking it as a wish for no data, which would discard the data of the other nodes.
- **Why:** It is more likely a slip, and a refusal loses nothing.
- **To change it later:** Change the command. Nothing is stored.
- **Details:** [Data in `mg`](commands-that-rearrange-facts.md#data-in-mg)

## domain-in-lowercase

- **Chosen:** The node of a domain has the domain in lowercase as its label. The rest of an imported URL is stored as the user typed it.
- **Instead of:** The domain as typed, so that one domain could get several nodes.
- **Why:** The owner decided that URLs are stored exactly as typed. A domain means the same in any case, so the URL still leads to the same place.
- **To change it later:** Change the import. Domains that are stored already stay in lowercase.
- **Details:** [Where imported URLs are stored](imports-types-and-migration.md#where-imported-urls-are-stored)

## member-label-description

- **Chosen:** The wording of the member label's description, and the fixed id of the node that holds it.
- **Instead of:** Another wording. The owner decided only that the label is named `.` and has a description.
- **Why:** It says what such an edge means, in one line.
- **To change it later:** Change the wording for new graphs, in `shared/system-nodes.json`. The id stays, since graphs hold it.
- **Details:** [System labels](labels-and-system-nodes.md#system-labels)

## directives-in-node-file-graphs

- **Chosen:** `%system-nodes` and `%origin` work in graphs of node files too.
- **Instead of:** Only in SQLite graphs, with an error in the others.
- **Why:** Both kinds of graphs have these two nodes, so the parser needs no exception.
- **To change it later:** Change the parser. Nothing is stored.
- **Details:** [Naming system nodes in `ge`](labels-and-system-nodes.md#naming-system-nodes-in-ge)

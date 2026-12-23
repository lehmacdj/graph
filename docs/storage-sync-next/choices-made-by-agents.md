# Choices made by agents

**The owner decided none of these** and can come back to any of them. Agents may choose what can change at any time, and settle rules of internal correctness (the owner's permission is in the [decision log](../storage-sync-decisions.md#agent-choices)). An agent's choice is never recorded as the owner's, and it doesn't become the owner's because time has passed. Anything the owner has said they want to think about, or that has no recommendation, stays open.

An ordinary edge or data version that a command writes does not by itself rule out a choice. A choice is ruled out, and the item goes to the owner, usually in an earlier group, if changing it later would mean rewriting stored data or reading it differently, if devices must agree on it, if it could lose data, if it would be written by the migration, or if it would replace a decision of the owner's. These six choices depend on reading the condition that way: `mg-discarded-types`, `types-after-data-changes`, `split-without-conflict`, `split-and-deletions`, `version-order` and `type-detection-on-two-platforms`.

## lone-deletion-versions

- **Chosen:** A deletion that is a node's only current version stays in the local tables and in snapshots. No device drops it on its own. Deleting a node writes one only if the node had data (see Merge semantics: Deleting a node).
- **Instead of:**
  - *Let each device drop a lone deletion once every device's published version vector covers it.* This saves one small row for each node whose data was deleted. It isn't safe as a local step, although the draft calls it one. Devices drop at different times. Suppose B has dropped deletion `d` and A has not. B writes a new version `v`, and can no longer list `d` in its replaces list. A then holds `d` and `v` and shows a conflict, while B holds only `v`, and nothing makes them agree again. Snapshots built at one version vector would differ too.
  - *Remove them with ordinary operations.* A change could list the tags of lone deletions, once every device that isn't retired has published a version vector that covers them. Every device would then drop the same rows. But it adds operations to the history for good, to save small local rows.
  - *Let a deletion only kill versions and leave no row.* A concurrent edit would then win silently, against the decided rule that deleting against an edit is a conflict. So this isn't a real alternative.
- **Why:** Keeping them needs no rule at all. Every device that has applied the same operations then has the same current versions. The cost is under 100 bytes a row, so 10,000 deleted nodes take under 1 MB (the draft's estimate).
- **To change it later:** Keeping the rows changes no stored operation, so a later program can still decide to remove them. The method with ordinary operations, above, needs no format change or migration. Version 1 already defines removals that kill data versions, and every device would apply them alike. Dropping rows locally would need a new rule that makes all devices agree first, so it should not be added as a local policy.
- **Details:** [conflicts (opus), section 10, question 13](../storage-sync-drafts/conflicts-opus.md#10-open-questions-for-the-owner), [review question 8](../storage-sync-drafts/review-findings-questions.md#8-finding-nodes-that-survived-a-deletion)

## rebuild-local-graph

- **Chosen:** `ge sync rebuild <dir>` also works on a local graph. It replays the log and runs no engine afterwards. Running the command again goes on with a rebuild that was interrupted.
- **Instead of:** A separate `ge log rebuild` command, which separates local recovery from sync but adds another set of commands for recovery. Or no rebuild of local graphs in version 1, which needs less code. Their owner would then need a backup, or would have to sync a graph to repair its tables.
- **Why:** Local graphs have a complete log by design, so the existing command and replay apply to them. Running the command again is enough, so nothing has to run in the background. 
- **To change it later:** Change where the command is and how an interrupted rebuild goes on. The log and the tables it produces stay the same, so no migration is needed.
- **Details:** [operation log question 7](../storage-sync-drafts/oplog-v2.md#7-graphs-without-a-remote-rebuilding-and-restoring-a-local-graph)

## directory-copies

- **Chosen:** Without log exports, a copy of the graph's directory does their work. It is a backup. It also finishes a merge whose device was retired meanwhile, and lets a retired graph be merged when its old bucket is gone. `ge sync add` on a copy of a synced graph only writes the configuration entry.
- **Instead of:** (a) Letting `ge sync rejoin` take the new id in the middle of a merge and go on. That saves the copy, but the owner decided that rejoining is refused there. (b) No way out, so that the edits stay in the old directory. (c) A command that makes the copy.
- **Why:** A copy already takes a new device id and keeps its unsent changes under their old names, also in the middle of a merge, so no new rule is needed. The files come along. The old directory stays until the copy has uploaded everything, so a failure loses nothing.
- **Checked:** One agent, by reading. No run or model covers a copy made during a merge, a retired one, or a copy of a database in use.
- **To change it later:** Add a command, or let rejoining do it. Nothing in the format changes.
- **Details:** [Backups](rebuilding-and-recovery.md#backups), [Resuming uploads of history](rebuilding-and-recovery.md#resuming-uploads-of-history)

## large-change-warning

- **Chosen:** A writer warns when a change it writes grows beyond 64 MiB, and goes on with it. The owner decided that writers refuse a change over 512 MiB, "probably with a warning for a smaller size"; the size of the warning is this choice.
- **Instead of:** No warning, which gives no notice before the limit is reached. A confirmation with `--yes`, which needs a way to roll back, ask, and run the command again. A lower or higher size.
- **Why:** The owner's whole graph is about 24 MB as a log, so no ordinary command comes near 64 MiB, and a change that does is worth knowing about. A warning needs no second run of the command.
- **To change it later:** Change the writers. Stored operations and readers are not involved.
- **Details:** [change hierarchy note, question 9.4](../storage-sync-drafts/change-hierarchy-2026-12.md#94-the-largest-change-a-writer-makes)

## change-size-measure

- **Chosen:** The owner's 512 MiB limit on a change is measured on its encoded operation.
- **Instead of:** Measuring the effect on the database, or counting actions. Neither is known as the change grows, and neither matches what is uploaded and stored.
- **Why:** The writer buffers encoded actions, so it knows this size at every step, and it is the size of the segment and of every device's copy.
- **To change it later:** Change the writers. Readers accept any operation within the 4 GiB segment limit.
- **Details:** [change hierarchy note, question 9.4](../storage-sync-drafts/change-hierarchy-2026-12.md#94-the-largest-change-a-writer-makes)

## large-change-threshold

- **Chosen:** A change is large when its operation is larger than the item cap. A large change is applied in a transaction of its own, announced through `long-write.lock`, after the free-space check. A writer takes the lock when its change grows past the item cap.
- **Instead of:** A lower or higher size, such as 4 MiB, or 16 MiB as in the recommendation of `ios-large-changes`.
- **Why:** An operation larger than the item cap is the one that is stored in chunk rows and decoded through the window, so one size marks both. It is about the size at which a group's second part used to start.
- **To change it later:** Change the programs on a device together. It decides only batching, the lock and the check, never what a change does.
- **Details:** [change hierarchy note, section 2](../storage-sync-drafts/change-hierarchy-2026-12.md#2-the-design-for-version-1)

## ios-large-changes

- **Chosen:** The iOS engine may try a large change of any size in any session. If it is interrupted, the transaction rolls back and the engine starts again from the beginning in a later session.
- **Instead of:** The recommendation, which is to apply changes above 16 MiB only in the foreground or in a `BGProcessingTask`. It avoids repeated failures in short sessions, but needs a threshold, checks of the session and a rule for changes that failed before. The threshold is based on a guess, since iOS hasn't been measured.
- **Why:** Repeating the transaction is already safe. The app in the foreground can apply a change that doesn't fit in a background session. Large changes are rare, so the simpler rule's extra work and battery use are acceptable. Meanwhile, the writing device's later changes wait on this device. Under the recommendation they would also wait for a foreground or processing session.
- **To change it later:** Add a local rule to schedule large changes once iOS has been measured. Interrupted attempts leave nothing behind, so there is no state to migrate.
- **Details:** [groups question 6](../storage-sync-drafts/groups-v2.md#6-large-groups-on-ios-old-question-8)

## long-write-lock

- **Chosen:** A process holds `<graph>/long-write.lock` exclusively during long writes. Waiting writers use it to tell large changes from ordinary contention. The choice also covers three companions that the combined proposal chose with the lock file: every connection sets `journal_size_limit` to 64 MiB, the engine checks for free space before it applies a large change, and a program that runs the engine reads through a second connection.
- **Instead of:** (1) Retrying `BEGIN IMMEDIATE` with no lock file. That is the simplest to build and to maintain. But SQLite's busy handler polls, a writer that waits can't tell a large change from a bug, and the status can't say that a large change is being written. (2) A `sync_state.applying` row with the device and size. It gives details, but covers only the engine's writes and stays after a crash until the engine starts again. (3) For the companions: leaving the WAL at its largest size after a long transaction, letting a large change fail partway when the disk fills, and reading through the engine's own connection, which blocks reads while a large change is applied.
- **Why:** A large change is written and applied in one transaction, and is announced to the writers that wait for it, which rules out the simplest option. The lock file covers writers of all kinds and has no state that needs repair after a crash. Waiters are woken when the lock is released, so they don't poll. The companions are local and cheap, and each removes a way in which a long transaction would hurt the device.
- **To change it later:** Change how programs on a device coordinate, and upgrade these programs together. The companions are settings and checks of one device and can change with any release. The lock file holds no data, and nothing else depends on it, so this needs no database migration or format change.
- **Details:** [groups question 4](../storage-sync-drafts/groups-v2.md#4-writers-blocked-by-a-long-write-wait-or-fail-old-questions-2-and-9)

## blocked-writers-wait

- **Chosen:** After the 5-second timeout, writers show one message and wait for a large write, and the user can interrupt the wait. Without a long write, they still fail with "database is locked".
- **Instead of:** (1) Failing with a readable message. This never blocks a script, but a person has to try again and a script may stop partway. (2) Waiting for a limited time and then failing. This limits the wait, but needs another limit and can still fail during a legitimate write. (3) Waiting on the database itself, with no lock file (see `long-write-lock`). (4) Showing the device and the size, which needs extra state.
- **Why:** Large writes end by themselves, and the user can interrupt the wait. A script that must not wait can set its own limit. One message needs no state that can become out of date. Ordinary lock errors still show quickly that a transaction took too long by mistake.
- **To change it later:** Change the clients. Neither stored data nor the other devices are involved.
- **Details:** [groups question 4](../storage-sync-drafts/groups-v2.md#4-writers-blocked-by-a-long-write-wait-or-fail-old-questions-2-and-9)

## tombstone-pruning

- **Chosen:** Version 1 doesn't prune tombstones. The text states which ones a later program may safely delete.
- **Instead of:** The recommendation, which is to prune them now with the given SQL. The table then holds only those that still matter, but both implementations need this code and its exception for own operations that aren't announced.
- **Why:** Keeping them is always correct, and it needs no cleanup code. The draft estimates about 11,000 extra rows a year on its reference workload, not measured again here. Devices that start from a snapshot lack covered tombstones under either option, so this choice doesn't affect what version 1 must handle. State comparisons already ignore them.
- **To change it later:** Add the stated SQL as local cleanup outside maintenance. Programs with and without it can be mixed. Operations, snapshots and the local schema don't change.
- **Details:** [compaction question 8](../storage-sync-drafts/compaction-v2.md#8-local-tombstone-pruning-in-version-1-old-question-5)

## blob-size-limit

- **Chosen:** Both writers refuse content above 4 GiB (4,294,967,296 bytes) before storing it, with the code `blob-too-large`. Readers have no such limit. Each blob is uploaded in one request. Snapshot builders give up above the same size, for the same reason.
- **Instead of:** Multipart uploads in version 1, which would accept larger files. They need different requests for each provider, a way to handle and delete unfinished parts, and rules for their ETags.
- **Why:** One limit is much simpler, and the review says that none of the owner's files are near it. Local graphs need it too, since they can be synced later. The envelope of the largest blob is about 4.06 GiB: 4 GiB of content, 64 MiB of padding and about 1 MiB of chunk tags. This is below R2's limit of 5 GiB for one request, as given in the review. Azure's limit wasn't checked, and has to be before Azure is used.
- **To change it later:** Add multipart uploads, or chunked data, and raise the writers' limit. With multipart uploads, the finished objects look the same to readers, so no existing blob changes. Chunked data is left out of version 1, and Blobs says what adding it later costs. Lowering the limit for another provider doesn't change existing blobs, but any above its limit can't be uploaded there.
- **Details:** [review question 14](../storage-sync-drafts/review-findings-questions.md#14-blobs-above-the-providers-single-request-limit)

## snapshot-cadence

- **Chosen:** An engine that can build checks at most once a day. A snapshot is due when there is none it can use and the log holds at least 1 MiB, or when the log above the newest usable snapshot is at least 1 MiB and at least a quarter of that snapshot's size.
- **Instead of:** A weekly build. It's easier to explain, but any week with a change uploads the whole snapshot again (an estimated 1.2 GB a year on the owner's graph), and an import or a union waits up to a week. Either option could add a check right after a graph's first upload. A new device would then rarely apply the whole import as one change, at the cost of one more trigger.
- **Why:** One ratio limits both the upload cost and what a new device replays. Builds follow growth, so a large import or union makes one due at the next check. The extra check after the first upload saves work only once per graph, so it is left out.
- **To change it later:** Change the engine's check. Devices can use different schedules, because a snapshot is derived data and readers don't depend on when it was built. No format change or migration.
- **Details:** [compaction question 3](../storage-sync-drafts/compaction-v2.md#3-snapshot-cadence-old-question-1)

## compaction-fan-in

- **Chosen:** A fan-in of 16: blocks of 16, 256, 4,096 seqs and so on. Uploads are cut at the block boundaries. (The 4 MiB cap is a separate choice, `segment-cap`.)
- **Instead of:** A fan-in of 64. In the draft's comparison (64 with a 16 MiB cap), it needs about a quarter as many merge uploads (1,573 against 6,785 a year). But it leaves more objects (322 against 145 after a year), and catching up after a week takes about twice as many requests (104 against 54). 64 with a 4 MiB cap was not measured.
- **Why:** The rules are the same for either number. Compaction exists to make catching up cheap, and 16 does that better. Both fit in the free tier.
- **To change it later:** Change the number. Compactors with different fan-ins work side by side, because deleting depends on spans, not on levels. No format change or migration.
- **Details:** [compaction question 6](../storage-sync-drafts/compaction-v2.md#6-fan-in-and-cap-old-question-3), the fan-in only

## join-before-key

- **Chosen:** `ge sync join`, with or without `--merge`, refuses with `key-not-here` before it changes anything if this device has no key that opens `devices/v1/directory`.
- **Instead of:** Creating the store (or switching the graph, with `--merge`) and waiting with `key needed` until the key arrives. The user wouldn't have to retry. But a mistyped graph id, or iCloud Keychain being off, could leave an empty store that never syncs. A merge could leave a graph switched to a remote that it can't read.
- **Why:** Nothing is left half done, and the command fails with the reason. Only the check is needed.
- **To change it later:** Change the two commands to wait. Waiting for a key is something engines already do, and nothing about the choice is stored. No format change or migration.
- **Details:** [encryption question 6](../storage-sync-drafts/encryption-v2.md#6-joining-before-the-key-has-arrived-old-question-5)

## key-code-prompt

- **Chosen:** When the app enables sync, it offers once to show the key code to save it outside iCloud, and says what losing every copy costs. The owner can skip it, and the code stays in settings. `ge sync add` says that the app can show the code, because the CLI never sees a key.
- **Instead of:** No prompt, only the code in settings. That is one screen and one message less. But the one copy that survives an iCloud Keychain reset depends on the owner finding it, and losing every key loses the content of every blob that no device holds.
- **Why:** The loss can't be undone, the prompt is shown once, and it can be skipped.
- **To change it later:** Change the screen or message. The key code format is permanent either way. No format change or migration.
- **Details:** [encryption question 7](../storage-sync-drafts/encryption-v2.md#7-prompting-to-save-the-key-code-old-question-6)

## keychain-recheck

- **Chosen:** While an engine lacks the graph's key, it reads its Keychain again whenever the app comes to the foreground and when a discovery falls due, before testing whether it holds the key. It was settled without the owner in the combined design.
- **Instead of:** Reading the Keychain only at start and at each occasional format check. That reads the Keychain less often. But an engine without the graph's key does not run discovery, so a key that iCloud Keychain delivers could wait until the next start or format check.
- **Why:** Reading the Keychain is local and makes no request, and a device that needs a key starts syncing soon after the key arrives.
- **To change it later:** Change when the engine reads the Keychain. Nothing is stored and devices need not agree, so it needs no format change or migration.
- **Details:** [decision log, Encryption](../storage-sync-decisions.md#encryption), [encryption, Keys on devices](../storage-sync-drafts/encryption-v2.md#keys-on-devices-new-paragraphs-in-sync-configuration)

## forget-keys-action

- **Chosen:** Version 1 has no action that deletes a graph's key on every device.
- **Instead of:** A "Forget this graph's keys on every device" action. It could clean up the key of a graph the owner no longer wants, including old graphs left behind after moving to a new graph to replace a key or after an aborted `ge sync add`. But it would be the one way to lose a graph's key everywhere with a click, and it would need warnings.
- **Why:** Key items are tiny and cost nothing to keep, and avoiding a one-click irreversible key deletion outweighs tidying up leftover items in version 1.
- **To change it later:** Add the action. It only deletes Keychain items, so it needs no format change or migration.
- **Details:** [encryption question 9](../storage-sync-drafts/encryption-v2.md#9-a-forget-this-graphs-keys-on-every-device-action-old-question-7)

## conditional-write-failures

- **Chosen:** After an ambiguous status or directory write, back off and reread before retrying. Process a changed version as after a 412. Keep the usual checks on whether a write is still allowed.
- **Instead of:** Retry the original proposal with its original condition, if still permitted. This can save a read if the first attempt never reached the store. If it committed or another writer intervened, it can cost an extra failed PUT before the read. Refreshing the condition alone can undo a retirement, lower a head or lose a directory entry.
- **Why:** Rereading uses the same handling for changed versions as a 412, and can confirm an addition or retirement without another PUT. An unchanged version avoids a needless search for missing operations. The relative frequency of the two outcomes hasn't been measured.
- **To change it later:** Change when the engine reads again. Both policies keep the condition with the proposal it protects, and both passed the checks. They require no new stored state or agreement on a retry schedule. A missing own status is [checked before it is created again](object-storage.md#conditional-writes).
- **Details:** [Checked races and limits](../storage-sync-verification.md#retrying-a-conditional-write), [conditional writes](object-storage.md#conditional-writes), [refused status writes](discovery-and-upload.md#when-a-status-write-is-refused).

## retire-force-needs-bucket

- **Chosen:** `ge sync retire --force` skips uploading and still requires the status write. On a definite failure it refuses and names `ge sync pause` and retiring the device from another one. An unconfirmed result is reported as unknown. The status may already say retired.
- **Instead of:**
  - A pending retirement, recorded locally. The engine writes it when it next reaches the bucket, and before any rejoin. That works offline, but adds a stored state and rules for carrying it out later.
  - A local-only retirement. That needs no bucket, but other devices would go on seeing the id as live, perhaps for good, and it would hold back trimming and blob collection.
- **Why:** "Retired" always means that the status says so, on every device, and no new state is needed. `--force` still helps when the upload is blocked or too large but the bucket can be reached. To stop syncing offline, there is `ge sync pause`.
- **To change it later:** Add the pending state, as a local schema change, and the rule that writes it before a rejoin. Statuses stay the same, so there is no format change or migration of stored data.
- **Details:** [review question 12](../storage-sync-drafts/review-findings-questions.md#12-retire---force-when-the-bucket-cannot-be-reached), [response lost before or after commit](../storage-sync-verification.md#retrying-a-conditional-write)

## former-device-ids

- **Chosen:** A database remembers only two kinds of the device ids it used to hold: those with changes that still wait to be announced, and those under which it had announced changes, for the cleanup of two histories. The device list shows an old id like any other silent device, and the user retires it by hand. (The drafts recommend the first alternative.)
- **Instead of:**
  - Mark the former ids as "formerly this device" in the device list, and offer to retire the old id when a new identity is taken. It helps when there is no other copy. But when there is one, the mark and the offer point at the original device's live id, on the copy. Only the user knows which case it is.
  - Retire the old id automatically. That would retire the original device whenever a copy takes a new identity, and the original would have to rejoin under yet another id.
- **Why:** It needs no rule for the device list, and it never points the user at a live device's id as though it were this device's old one. An old id shows the device's name, its short id and an old "last synced" date, which are enough to recognize it. An unused id costs one status read per discovery. It also holds back trimming, which version 1 doesn't have, and blob collection, which isn't built yet.
- **To change it later:** Add the mark, for the ids that are remembered. Only the display changes.
- **Details:** [review question 16](../storage-sync-drafts/review-findings-questions.md#16-ids-a-device-used-to-hold)

## typing-system-labels

- **Chosen:** A typed text in a label position finds a system label only through its index entry. The names in the hierarchy play no part.
- **Instead of:** The names in the hierarchy as well, or instead. They would find a system label even without its entry, but with a second lookup rule for the same texts. With both, a removed entry would have no effect.
- **Why:** The decided rule for a bare text already says "only through an index entry". Every program ensures the entries of the system labels that are meant to be typed, keyed by the same texts, so a second rule would add nothing. It is the simplest finished rule.
- **To change it later:** Change only the lookup in the CLI. The edges store label ids, and the hierarchy and the entries both stay, so nothing stored needs to change.
- **Details:** [label index, sections 4](../storage-sync-drafts/label-index-opus.md#4-lookup-and-display) and [5](../storage-sync-drafts/label-index-opus.md#5-decisions-this-changes) and [label types, question 4](../storage-sync-drafts/label-types-v2.md#4-open-questions-for-the-owner)

## system-node-spelling

- **Chosen:** One token for the root of the hierarchy, then an ordinary path, such as `R/labels/author/@S`. The token itself is left open (`hierarchy-root-token`).
- **Instead of:** (a) Only ids: nothing in the parser, but a 12-character id in every indexing command. (b) Names after `@`: shorter, but a name can be the start of an id or a whole id, so the parser needs a table and an exception. (c) A separate sign for names: no collision, but the same table and another sign.
- **Why:** It needs one token and no table of names. Names come from the hierarchy's own edges, so the paths follow it if it is reorganized.
- **To change it later:** Change only the parser and completion. No path is stored, so neither the format nor any graph changes. Saved scripts would need the new spelling.
- **Details:** [review question 20](../storage-sync-drafts/review-findings-questions.md#20-how-ge-names-a-system-node)

## mg-discarded-types

- **Chosen:** `mg` moves type and extension edges like any other. With `--keep`, its warning says that the types of the discarded data stay on the survivor.
- **Instead of:** Leave the types of the discarded data behind: the survivor doesn't get a wrong type, but `mg` gets a rule for the type tree, the only one of its kind.
- **Why:** It has no special case. Readers already show what the content is when it is on the device, and the user can remove a wrong type.
- **To change it later:** Change only what `mg` writes from then on. These are ordinary edges, so the format stays. Wrong types from earlier merges stay until someone corrects them, as they do now, and need no migration.
- **Details:** [types and extensions question 7](../storage-sync-drafts/types-extensions.md#4-open-questions-for-the-owner)

## types-after-data-changes

- **Chosen:** `sd`, `swd`, `vi` and resolving a conflict leave a node's types as they are.
- **Instead of:** (a) Let `sd p` and `swd p` carry the types: they stay right after those commands, but both need a rule for the type tree, and types set by hand move too. (b) Find the type again after each write, and replace the old one if it was what the program had found for the old content. Lists by type then stay right, also after `vi`, but every data write needs to read the old content, which may not be on the device.
- **Why:** It has no exceptions, and display is right wherever the content is local. Nearly all data is images, which nobody edits in `vi`, and an edited note stays text. A bookmark that becomes a note stays listed as `text/uri-list` until the user corrects it, and so do two files that `swd` exchanged.
- **To change it later:** Change only what these commands write from then on. The types are ordinary edges and need no format change. Wrong types that are there already need no migration: readers handle them, and the user can correct them.
- **Details:** [types and extensions question 9](../storage-sync-drafts/types-extensions.md#4-open-questions-for-the-owner)

## choosing-among-types

- **Chosen:** Each program uses the first type that it can show, in its own order of preference, then in code point order. No preferred type is stored.
- **Instead of:** Store a preferred mark as another edge: every program would make the same choice, but there would be one more thing to set, keep up to date and resolve.
- **Why:** It stores nothing, and programs can show different kinds of data anyway.
- **To change it later:** Change only how programs read types. A mark can be added later as ordinary edges. It needs no format change or migration, since a node without a mark uses this rule.
- **Details:** [types and extensions question 8](../storage-sync-drafts/types-extensions.md#4-open-questions-for-the-owner)

## markdown-detection

- **Chosen:** A text is `text/markdown` if its name ends in `.md` or `.markdown`, or if it has at least two different signs of Markdown.
- **Instead of:** (a) The name alone, which finds no notes, since they have none. (b) A single sign, which makes Markdown of shell comments and of plain lists. (c) A library that guesses the kind of a text, which is one more dependency and hard to match in the app.
- **Why:** The owner asked for a best effort on import (2026-12-23). A wrong guess costs little: both types are shown as text.
- **Not checked:** The owner's files. The comparison of old and new detection before the migration also counts these.
- **To change it later:** Change the rule for new files. Types that are stored stay, until the user corrects them.
- **Details:** [How a type is found](imports-types-and-migration.md#how-a-type-is-found)

## type-change-warning

- **Chosen:** After a command in `ge` that sets data, a warning if the content is of another kind than before and the node doesn't have the new type. It names the commands that correct the type.
- **Instead of:** (a) Comparing with the stored types only, which would warn at every edit of a file whose type the user has set by hand. (b) Correcting the type without asking, which the owner may want later.
- **Why:** The owner asked for at least a warning at first (2026-12-23), as types that go out of date will need some mitigation.
- **To change it later:** Change the command. Nothing is stored.
- **Details:** [`sd` and `swd`](commands-that-rearrange-facts.md)

## type-detection-on-two-platforms

- **Chosen:** `ge` and the app share the rule for text, but no table of names for other types. For files that the app imports one day, it uses the MIME type of the item's `UTType`. If a name changes, nothing stored is rewritten, and the user can merge the two type nodes with `mg`.
- **Instead of:** (a) A shared table with one name for each kind of file, to keep up to date in two programs. (b) A library that finds types in both programs, instead of `file` and `UTType`. (c) Rewriting stored types when a program names them differently, which makes many files look modified.
- **Why:** The app imports no files yet, so a table would do nothing. The migration is done by `ge` alone, so the owner's files all get names from one program. Whether `UTType` and `file` name the owner's kinds alike hasn't been checked.
- **To change it later:** Add a table before the app gets imports, if the names differ. Types that are stored by then can be merged by hand.
- **Details:** [How a type is found](imports-types-and-migration.md#how-a-type-is-found), [types and extensions question 10](../storage-sync-drafts/types-extensions.md#4-open-questions-for-the-owner)

## split-without-conflict

- **Chosen:** On a node whose data is not in conflict, `split` makes one new node with the same data, if any, and copies of all the node's edges.
- **Instead of:** Remove this use until unmerging is designed. `split` would need two contents, and there would be no way to undo a merge by hand. The owner decided that `split` works here, so only the owner can remove it. Make a new node without copies of the edges: fewer edges to remove, but the user must add those that belong to it.
- **Why:** The decision says that `split` works without a conflict, as the undo of a merge, but not what it does. This gives it the same meaning as on a conflict, and loses nothing.
- **To change it later:** Change only what the command writes from then on. Its writes are ordinary adds, so nodes that were already split stay valid, and nothing is migrated.
- **Details:** [review question 18](../storage-sync-drafts/review-findings-questions.md#18-split-on-a-node-without-a-conflict-and-the-order-of-imported-versions)

## split-and-deletions

- **Chosen:** `split` never gives a deletion its own node, and never keeps it by default. `split ^deleted` is refused. If only one content is not a deletion, `split` fails with `nothing-to-split`, and suggests `sd`.
- **Instead of:** If there is only one content, treat `split` as keeping it: no error, but it silently chooses the edit over the deletion. Let the node keep the deletion if it is the oldest or is named: this follows "keeps the oldest version" literally, but empties the node the user is at, and moves its content to another.
- **Why:** A node for a deletion would be an empty copy. Refusing leaves the choice to the user and loses nothing.
- **To change it later:** Change only the check in the command. It can be relaxed at any time. Nothing stored depends on it.
- **Details:** [Opus, section 4.4](../storage-sync-drafts/conflicts-opus.md#44-split) and [Fable, section 4.6](../storage-sync-drafts/conflicts-fable.md#46-split-pv)

## version-names

- **Chosen:** `ge` prints 6 hex digits, and more if needed to tell the node's contents apart. It accepts any unique prefix of at least one digit, in upper or lower case.
- **Instead of:** Print 8 digits and require at least 4: printed names are less likely to become ambiguous, but they are longer, and there is a minimum to remember. Always print 6: simpler, but it could print a name that can't be typed back.
- **Why:** The decided examples have 6 digits. Contents are compared only within one node, so a longer name or a minimum isn't needed. A prefix that becomes ambiguous fails and changes nothing.
- **To change it later:** Change only what `ge` prints and accepts. Names are never stored. Longer names still work, and a minimum could break saved scripts that use shorter ones.
- **Details:** [Opus, section 3](../storage-sync-drafts/conflicts-opus.md#3-what-readers-see) and [Fable, section 4.1](../storage-sync-drafts/conflicts-fable.md#41-referring-to-a-version-pv)

## version-order

- **Chosen:** Contents are in order of their earliest version: by its operation's timestamp, then by its seq and index. This is also used for imported versions, which show the time of the import.
- **Instead of:** Put imported versions first, or last: this treats unknown times alike, but needs the missing mark on their rows. Order by the content's hash if versions have the same time: this needs no seq, but the deletion needs a rule of its own.
- **Why:** Every device has these fields for every version, snapshots included, so the order is total and the same everywhere.
- **To change it later:** Change only the sort, and the content that `split` keeps when none is named. The order isn't stored. Nodes that were already split stay as they are.
- **Details:** [review question 18](../storage-sync-drafts/review-findings-questions.md#18-split-on-a-node-without-a-conflict-and-the-order-of-imported-versions)

## listing-markers

- **Chosen:** `ls` shows `(data in conflict)`, and `(merged, has new changes)` for a reappeared stub. The note for missing label texts is one line on stderr, with their count and a code.
- **Instead of:** Short marks such as `!data` and `!merged`: shorter lines, but users must learn them. A note that lists the ids of the labels: easier to find them, but long for many labels, and the listing already shows the ids.
- **Why:** They are readable without an explanation. The owner decided that there are markers and notes, but not their text.
- **To change it later:** Change only the output text. It is not stored. Scripts that read it would need changes.
- **Details:** [Opus, section 4.5](../storage-sync-drafts/conflicts-opus.md#45-every-other-command), [Fable, section 4.8](../storage-sync-drafts/conflicts-fable.md#48-ls), and [Fable on labels, section 1.2](../storage-sync-drafts/labels-fable-v3.md#12-one-behaviour-while-the-text-is-unknown)

## app-conflict-screen

- **Chosen:** The app shows the contents in a section of the node screen, "Conflicting versions", with Keep this version (or Delete the data) and Keep both or all. Nodes in conflict and labels with a name in conflict have badges.
- **Instead of:** A list without previews: less to build, but the user must open each version. Another confirmation before each choice: fewer mistakes, but another step for a choice that is already explicit. A screen that lists every conflict: easier to find them, but the owner decided against such a list.
- **Why:** Both conflict drafts have these rows, actions and badges. This uses the same actions as `ge` and adds no new idea.
- **To change it later:** Change only the app's screens. The actions write the same changes as `ge`.
- **Details:** [Opus, section 5](../storage-sync-drafts/conflicts-opus.md#5-the-app) and [Fable, section 5](../storage-sync-drafts/conflicts-fable.md#5-the-app)

## op-clock-columns

- **Chosen:** `op.hlc_wall` and `op.hlc_counter` are nullable, like those of `deferred`. They hold the timestamp of a valid version-1 operation and are NULL for every other operation that `op` keeps: an invalid one, and one that the program can't fully decode, such as an operation of an unknown format version that backfill stored.
- **Instead of:** (a) Keep them `NOT NULL` and store keys 3 and 4 whenever they can be read, or 0 otherwise. A sentinel looks like a real time to any later query, and an invalid operation's timestamp is the one value the rules say not to trust. (b) Drop the columns, since nothing in version 1 reads them. A later engine that merges a round's operations by timestamp, or a query over the full log by time, would then decode every operation again.
- **Why:** One rule for both tables, and no value that looks like a timestamp where the rules say there is none.
- **To change it later:** A local schema migration. No operation, object or other device is affected.
- **Details:** [operation log, schema](../storage-sync-drafts/oplog-v2.md#15-schema-amendments)

## merge-configuration-crash

- **Chosen:** The merge's local transaction records the target's remote in `sync_state.merge_remote`. The configuration entry, still paused, is changed afterwards, and `merge_remote` deleted. An engine doesn't start while `merge_remote` is set. If the program stops in between, `ge sync resume` writes `merge_remote` into the configuration, creating the entry for a source that was a local graph, deletes `merge_remote` once that is saved, and only then clears `paused`. The iOS app does the same before it starts its engine in the foreground or a background task.
- **Instead of:** (a) Change the configuration first. A crash then leaves an entry that names the target's remote with a database that still has the source's graph id; the target's directory fails the graph-id check, and nothing in the database says that a merge was meant. (b) Let the engine detect the mismatch at start from the directory alone. It can tell that something is wrong, but not which remote is right.
- **Why:** The database transaction already decides whether the merge happened, so making it carry the one piece of configuration that must follow it gives one commit point and one repair step in a command that recoveries already use.
- **To change it later:** Only local state and the recovery commands change; no operation or object does.
- **Details:** [operation log, merging graphs, step 2](../storage-sync-drafts/oplog-v2.md#111-merging-graphs-new-subsection-after-restoring-a-remote-replaces---merge-in-sync-configuration)

## retired-repair-after-crash

- **Chosen:** The transaction that records a device's own retirement sets `sync_state.retired_repair`. A pass clears it once every own operation that the device holds through its retired head is in a valid segment ending at or below that head, and the head is as high as the rule for raising it allows. While it is set, the engine retries with the upload backoff, also after a restart. Own operations through the head that neither the device nor the remote holds are reported. A rejoin waits until the flag is cleared.
- **Instead of:** (a) Checking again at every start until a pass finds nothing missing. That needs no key, but a restarted engine can't tell whether a pass is still owed, and a service that runs for weeks retries only at its next start. (b) No retry. A crash or a lost network in the middle then leaves the operations unrepaired, against the owner's rule that a retired device uploads its missing operations before it stops.
- **Why:** One flag, set in the transaction that makes the repair necessary and cleared only by a pass that finished. Clearing it by what the device holds, not by what the remote lacks, lets a device that no longer holds a lost operation finish.
- **To change it later:** Only the engine and a local key change.
- **Details:** [decision log, retirement](../storage-sync-decisions.md#devices-and-discovery-batch-5)

## node-times-table

- **Chosen:** `node_time (n, created_wall, created_counter, modified_wall, modified_counter)`, keyed by node id, every time column nullable for an unknown time, and no index on the times. Searches by date add their indexes when they are designed.
- **Instead of:** (a) Times as columns of a table per node. There is no such table: a node's existence is derived from tags, edges and data. (b) Times cached per tag, as the date-tree drafts did, which was decided against. (c) Indexes on the times now, which cost space and writes on every change before any query uses them.
- **Why:** It is the smallest table that holds what snapshots carry (Snapshot format 1, record 4), and it keeps a row for nodes that no longer exist, as the text requires.
- **To change it later:** A local schema migration, or a rebuild, which recomputes the times from the operations.
- **Details:** [compaction, what a snapshot holds](../storage-sync-drafts/compaction-v2.md#snapshots)

## active-cut

- **Chosen:** At the start of an ordinary upload, remember the current `cut_seq` in memory. Keep that end fixed until the upload finishes or is interrupted. New cuts still commit as usual.
- **Instead of:** Extend the current batch on every new cut. It may save a status write when edits stop, but a steady flow of edits can keep a sender busy sending segments without ever reaching that write. Extending a bounded number of times also works, at the cost of another policy setting or an extra rule for early announcements.
- **Why:** One number gives a bound on work to the next announcement even as edits continue. It can cost one more status write and a second batch for an edit that arrived during the first. Recording only what the status actually announced is required under either policy.
- **To change it later:** Change only the engine's scheduling. No reader needs to know how the batch ended. A restart already checks the remote for completed work.
- **Details:** [Progress and the checks for a later cut](../storage-sync-verification.md#a-later-cut-during-an-upload), [upload](discovery-and-upload.md#upload).

## uploaded-segment-etag

- **Chosen:** The engine records the ETag of the segment that ends at `uploaded_seq` with its name, and the own-remote check skips fetching that segment only while the listing shows the same ETag.
- **Instead of:** (a) Trust the name alone: a name holds one plaintext, but damage or a stray write under that name is not a plaintext, and the check would count the range as present while every reader rejects it. (b) Always fetch the segment at `uploaded_seq`: one `GET` per start, up to 4 MiB, to catch a rare case that the ETag already shows.
- **Why:** The listing the check makes anyway carries ETags (see Object storage), so this costs one stored value and no request. The upload records the ETag that the segment's `PUT` returned.
- **To change it later:** Local state and engine behavior only. An engine without a recorded ETag fetches the segment once.
- **Details:** this specification, Copies and device identity: The own-remote check; raised by an Astra review.

## local-key-lookup

- **Chosen:** Record the non-secret `sync_state.key_id` locally on `add`, `join` and `join --merge`. When reading any Keychain item `<graph id hex>.<key id hex>`, verify that `hkdf(K, G, "io.github.lehmacdj.graph v1 key id", 16)` equals `<key id hex>` (refusing with `invalid-key-item` if not). If `sync_state.key_id` is recorded and that item is absent, wait with `key needed` instead of switching keys. If `sync_state.key_id` is absent, discover the key id from offset 5 of `devices/v1/directory` (or in a restore, any surviving object) and open that object before recording `sync_state.key_id`; on an empty remote, use the sole valid `<graph id hex>.*` item if exactly one exists, or refuse with `ambiguous-graph-key`.
- **Instead of:** (a) Storing the Keychain item under `<graph id hex>` alone. That needs no `sync_state.key_id`, but two copies racing `ge sync add` would write different keys under the same iCloud Keychain account and create a Keychain conflict, and adding rotation later would need a Keychain migration. (b) Falling back to the remote's header whenever the recorded Keychain item is absent. That could silently switch a database to a different key than the one it was initialized with.
- **Why:** Storing `key_id` in `sync_state` keeps raw keys out of SQLite, avoids extra remote fetches on startup, prevents silent key switching, and verifying `hkdf(K, G)` stops a corrupted Keychain item from causing an engine to treat valid objects as junk and overwrite them.
- **To change it later:** Local `sync_state` and Keychain lookup logic only; no bucket format or operation changes.
- **Details:** [Encryption: Finding the key](encryption.md#finding-the-key), [decision log, Encryption](../storage-sync-decisions.md#encryption).

## first-sync-pending

- **Chosen:** Set `sync_state.first_sync_pending = 1` in the local transaction of `ge sync add`. Run the first-sync gate before ordinary work, including directory repair. After an ambiguous create and a read that finds no directory, list the prefix again before retrying with `If-None-Match: *`. Clear the flag only on confirmation of this attempt's create. A losing copy goes on with a [merge](rebuilding-and-recovery.md#merging-graphs).
- **Instead of:** A flag in memory disappears on restart. The engine could enter ordinary directory repair without ever creating the directory. Creating the directory inside `ge sync add` before committing the local mode would require a network connection and still leave a crash window after the remote write.
- **Why:** The local flag makes the engine run the check even after a crash. It cannot tell whether the engine created an existing directory. In particular, the original id can be listed because a copy uploaded shared history. A failed request can also leave the prefix empty, so absence alone doesn't justify reporting an existing graph.
- **To change it later:** The flag and retry order affect only local startup. A random creation id could be added later as a trailing element of the directory.
- **Details:** [First sync](encryption.md#keys-when-a-graph-is-first-synced-joined-or-merged), [model, proof and limits](../storage-sync-verification.md#who-created-the-directory), [decision log, Encryption](../storage-sync-decisions.md#encryption).

## check-before-last-chunk

- **Chosen:** While it seals a large segment, the engine computes its tag again, and abandons the upload if the operation's rows changed since the first read. For blobs and large segments, it sends the last chunk only after this check.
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

- **Chosen:** A reader of key codes requires the prefix `gk1`, reads `i` and `l` in it as `1`, and ignores line breaks and tabs as well as spaces and hyphens.
- **Instead of:** Accepting a code without its prefix, which would leave no way to tell a later kind of code apart. Or refusing line breaks, which would fail for a code pasted from a wrapped note.
- **Why:** The check in the code catches mistakes, so being lenient about spacing is safe.
- **To change it later:** Accepting more spellings is always possible. Accepting fewer could refuse one that used to work. Version 1 has no way to enter a code.
- **Details:** [Keys on devices](encryption.md#keys-on-devices)

## flush-before-relying

- **Chosen:** A program flushes a commit to stable storage before it does anything outside the database that relies on it, and flushes a configuration file before it commits anything that relies on that file. Edits themselves are always flushed, as the owner decided.
- **Instead of:** Flushing only before uploads. A power failure right after a merge's local step could then bring back the source's database, while the configuration already names the target's remote. `merge_remote`, which would repair that, would be gone too.
- **Why:** One rule covers every such step. They are rare, so a few milliseconds each don't matter. The gap was found by reading the text, and no model covers it.
- **To change it later:** Change when the programs flush. Nothing stored changes.
- **Details:** [Durability](local-database.md#durability), [`merge-configuration-crash`](#merge-configuration-crash)

## schema-version-two

- **Chosen:** The database schema of this specification has `user_version` 2. The prototype's databases keep 1.
- **Instead of:** Using 1 for both and telling them apart by a table that only one has. Builds of the prototype programs from before 2026-12-23 check only the number. They would open a new database as their own, and could write operations in the old format into it.
- **Why:** Both databases have the same file name and some of the same tables. Every build of the prototype already refuses a newer version.
- **To change it later:** Raise the number and migrate the local database. Nothing in the bucket depends on it.
- **Details:** [Schema](local-database.md#schema)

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

## rebuild-ready-mark

- **Chosen:** `sync_state.rebuild_ready` says that a rebuild has gone back to its earlier point and is catching up.
- **Instead of:** Starting every interrupted rebuild from the beginning. That needs no mark, but repeats a snapshot load, and a second load can find an older snapshot.
- **Why:** The version vector is set only at the end of a load, so nothing else tells an unfinished load from one that is done.
- **To change it later:** The mark is local and exists only during a rebuild.
- **Details:** [Rebuilding](rebuilding-and-recovery.md#rebuilding), [restarting a snapshot load](../storage-sync-verification.md#restarting-a-snapshot-load)

## replay-waiting-row

- **Chosen:** A row of `op` that must wait stays there. The retry and its wake-up time read `op` as well as `deferred`.
- **Instead of:** Moving it to `deferred`, which is one more write for the same row. Or keeping it in both tables, which then have to agree.
- **Why:** Catching up reads both tables anyway and checks the clock, so one copy is enough.
- **To change it later:** Move the rows. Only the local database is affected.
- **Details:** [A replacement waiting for the clock](../storage-sync-verification.md#a-replacement-waiting-for-the-clock)

## backfill-past-vector

- **Chosen:** Backfill stores only operations that the version vector covers.
- **Instead of:** Storing everything that a fetched segment holds. That can spare a download, but the log would then hold what its writer hasn't announced, and a restore could upload it.
- **Why:** The history then never holds something that its writer hasn't announced. Discovery fetches the rest.
- **To change it later:** Store more. Nothing in the bucket changes.
- **Details:** [Backfill across a waiting row](../storage-sync-verification.md#backfill-across-a-waiting-row)

## own-check-during-rebuild

- **Chosen:** If an engine starts in the middle of a rebuild, the own-remote check runs before the rebuild goes on, and only looks for a copy. Announcing, uploading and repairing wait until the rebuild is finished.
- **Instead of:** Checking after the rebuild. That is safe too, now that a rebuild keeps own rows until they are announced and applied, but a copy would download everything first.
- **Why:** It fits the rule that a copy takes its new identity before it downloads anything.
- **To change it later:** Change the order. Nothing is stored.
- **Details:** [Checking the own remote during a rebuild](../storage-sync-verification.md#checking-the-own-remote-during-a-rebuild)

## waiting-ids-key

- **Chosen:** `sync_state.waiting_ids` lists the earlier ids of this device whose changes wait to be announced, each with the last seq of those changes.
- **Instead of:** (a) A table of its own, for a list that is empty on almost every device and rarely has more than one entry. (b) A mark on each `op` row, which every write and query of the log would carry. (c) Deriving it from `op`, where rows of other ids are also ordinary history.
- **Why:** One key, written in the transaction that takes the new identity, and deleted when the changes are announced.
- **To change it later:** Only a local key changes. No object in the bucket shows it.
- **Details:** [Changes that wait under an earlier id](copies-and-device-identity.md#changes-that-wait-under-an-earlier-id)

## own-status-unknown-version

- **Chosen:** If the device's own status has another format version than 1, the own-remote check doesn't succeed. The engine reports that an upgrade is needed and uploads nothing until then.
- **Instead of:** Taking a new identity, as for an own segment of an unknown version. The changes that wait under the old id then couldn't be announced, since that means writing the status.
- **Why:** It is what the engine does for the statuses of other devices and for the directory. No writer that follows the specification writes such a status, since a new format gets a new directory. Edits stay on the device and are sent after the upgrade.
- **To change it later:** Change what the engine does. Nothing is stored.
- **Details:** [The own-remote check](copies-and-device-identity.md#the-own-remote-check)

## own-listing-by-name

- **Chosen:** Below `uploaded_seq`, a device looks for lost operations by the names in the listing, and fetches none of those segments.
- **Instead of:** Fetching and opening them all, which downloads the device's whole history at every check. Or fetching only those whose ETag changed, which needs an ETag stored for each segment.
- **Why:** The check is for lost objects. Damaged ones are noticed by any reader that needs them, such as a device that joins.
- **To change it later:** Fetch more. No object changes.
- **Details:** [The own-remote check](copies-and-device-identity.md#the-own-remote-check)

## copy-if-both-differ

- **Chosen:** If the bucket holds operations that differ from this database's both at or below `uploaded_seq` and above it, the database is a copy and takes a new identity. It adds the `copy diverged` notice as well.
- **Instead of:** Keeping the id because of the announced difference. Two databases would then go on writing under one id.
- **Why:** Another database has written under this id past what this one announced. `former_ids` keeps the announced seq, so the cleanup by hand still knows whose history the head means.
- **To change it later:** Only what an engine does. No format changes.
- **Details:** [Two histories in the bucket](copies-and-device-identity.md#two-histories-in-the-bucket)

## import-origin-data

- **Chosen:** An import of a node-file graph refuses if the origin has data, before it writes anything, and asks the user to move the data to another node first.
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

## own-status-after-check

- **Chosen:** An engine writes its own status only over a state of it that the own-remote check has passed, also if the status is missing or shows the same head. Then it writes once, and announces everything that the check confirmed.
- **Instead of:** (a) Creating a missing status at once, which can announce changes that the bucket has lost. In a small case, a new reader then got 1 of 4 edits. (b) Announcing in two writes, between which a retirement can keep the lower head.
- **Why:** One rule covers a missing status, an equal head and the head after a repair. For an equal or lower head it is the owner's D10.
- **Checked:** A second agent compared it with three variants in the protocol engines. No run with a restore at the end failed under any of them. The small cases separate them.
- **To change it later:** Change the engine. Nothing in the format changes.
- **Details:** [When the remote lacks own operations](copies-and-device-identity.md#when-the-remote-lacks-own-operations), [the checked cases](../storage-sync-verification.md#recreating-a-missing-status)

## compare-waiting-changes

- **Chosen:** While changes wait under an earlier id, the device compares them with the bucket before every application of changes of that id.
- **Instead of:** Comparing only before the first discovery. The original can announce a different change later, and the device could then hide its own edit.
- **Why:** Without it, a device's own edit can be lost for good. Rebuilding the tables after a renumbering ([rebuild-after-renumbering](#rebuild-after-renumbering)) repairs the cases found so far too, so this rule is a second safeguard. It needs no code of its own, since the comparison exists anyway.
- **Checked:** Two agents. By itself it repaired 2 of 20,000 runs with clones in use. Together with the rebuild it changed none.
- **To change it later:** Change the engine. Nothing in the format changes.
- **Details:** [Changes that wait under an earlier id](copies-and-device-identity.md#changes-that-wait-under-an-earlier-id)

## compaction-at-two-histories

- **Chosen:** A compactor that sees two different operations at one seq deletes nothing under that device id.
- **Instead of:** Leaving only that block alone. A segment of the history to keep could then be deleted because one of the other history holds its operations too, and the cleanup would leave a gap.
- **Why:** The cleanup by hand needs both histories whole. Without the rule, 26 of 1,616 conflicts ended with a missing edit, and 1 with it.
- **To change it later:** Change the compactor. Nothing in the format changes.
- **Details:** [Two histories in the bucket](copies-and-device-identity.md#two-histories-in-the-bucket)

## look-before-leaving

- **Chosen:** Before a move or a merge leaves a bucket, the engine sends its own changes there, reads every status, and downloads every change and file that it lacks. It names what is missing, and the user can go on. A merge doesn't retire the device in the old bucket.
- **Instead of:** (a) Nothing. Unsent and unread changes, and files that the device never downloaded, would be left behind without a word. (b) Refusing if something is missing, or only warning. (c) Retiring in the old bucket. The device would then write a live status under an id that it has read as retired. (d) Restoring the old bucket before a merge too, which writes to a bucket that the user is leaving. A missing status is named instead.
- **Why:** The owner wants a warning for uploads to a new bucket, then "at your own risk", and ideally all files downloaded first (2026-12-23). That this covers merges, how the engine does it, and that missing changes are treated like missing files, is the agents' reading.
- **Checked:** Two agents. Of 566 merges of a synced graph, 206 had unsent changes and 99 hadn't read announced ones. With the look, none did, and 53 attempts had to wait or ask. Files weren't modelled.
- **To change it later:** Change the engine. Nothing in the format changes.
- **Details:** [Restoring a remote](rebuilding-and-recovery.md#restoring-a-remote), [Merging graphs](rebuilding-and-recovery.md#merging-graphs), [the runs](../storage-sync-verification.md#leaving-a-bucket-exports-and-lost-changes)

## rebuild-after-renumbering

- **Chosen:** If a renumbered change created a tag that is dead on this device, the device rebuilds its tables afterwards. A mark in `sync_state` keeps the need across a crash.
- **Instead of:** (a) Moving the tombstone and leaving it there, after which this device differs from the others for good. (b) Letting the renumbered change remove its own new tag, and keeping some tombstones under the old one. It keeps the edit deleted, but fails if both a renumbered and an unchanged removal name it.
- **Why:** The tables are a function of the operations, so a rebuild makes them agree with everyone's. It needs no new kind of write. The price is that a deleted edit can come back, visibly.
- **Checked:** Two agents. In two small cases with the engines, the devices agree with the rebuild. In 20,000 random runs with clones in use, 34 left devices that differed without a notice, and none did with the rebuild. That includes renumberings in the middle of a rebuild. If a crash forgets the mark, 14 of 20,000 differ.
- **To change it later:** Change the engine. The mark is a local key.
- **Details:** [When the bucket holds a different change](copies-and-device-identity.md#when-the-bucket-holds-a-different-change), [the runs](../storage-sync-verification.md#rules-for-restores-merges-and-renumbering)

## tag-generation

- **Chosen:** A counter in `meta` rises with every renumbering and every rebuild that empties the tables. A write that uses tags read before such a change refuses, and keeps the edited text.
- **Instead of:** (a) Writing the tags as read, which can bring a removed edit back. (b) Translating them, which needs a stored table of old and new tags. (c) Checking only the device id, which misses renumbering that comes later.
- **Why:** One number covers every case. After a rebuild from the bucket a tag can name another change, so rebuilds count too. A user is sometimes refused although nothing changed.
- **Checked:** Two agents. With restored disks, 15 of 16,000 runs failed without it and 1 with it, which wasn't traced.
- **To change it later:** Change the programs that write. A missing key counts as 0.
- **Details:** [Connections and transactions](local-database.md#connections-and-transactions), [the runs](../storage-sync-verification.md#rules-for-restores-merges-and-renumbering)

## one-head-rule

- **Chosen:** A union and a switch put a head where a restore would, counting what the log and the bucket hold together. Readers never open a segment that crosses the head. They report a gap, and a restore raises the head.
- **Instead of:** (a) Counting only what the source holds, which can leave the head inside a segment. (b) Letting readers open such a segment and apply part of it. An interrupted, conflicting upload that nobody announced would then stop them. (c) Uploading the operations again as a segment that ends at the head, which a late compactor can delete.
- **Why:** One rule for every writer of heads, and none for readers. That a restore counts everything in the bucket is the owner's decision. That a union does is the agents'.
- **Checked:** Two agents. In 24,000 merges none failed. The older rule for unions left a head stuck inside a segment 4 times in 12,000 runs, this one never. The report of the gap isn't modelled.
- **To change it later:** Change the engine. Nothing in the format changes.
- **Details:** [Statuses that restores and unions write](devices-and-the-directory.md#statuses-that-restores-and-unions-write), [the runs](../storage-sync-verification.md#rules-for-restores-merges-and-renumbering)

## restored-status-content

- **Chosen:** A status created for another id takes its name, vector and retirement from the `device` row, and leaves the name and the vector empty without one. A union retires with the row's retirement, or as of now by the merging device, and names itself in the program text.
- **Instead of:** (a) Refusing to write a status without a row, which hides that id's operations. (b) Making up a vector from the operations, which could claim that the device has applied something that it hasn't.
- **Why:** An empty vector errs on the safe side: it only holds back trimming. An empty name shows as the short id.
- **Checked:** Two agents compared it with the text. The models have no names or vectors.
- **To change it later:** Change the engine. Later writes replace the fields.
- **Details:** [Statuses that restores and unions write](devices-and-the-directory.md#statuses-that-restores-and-unions-write)

## waiting-changes-as-log

- **Chosen:** Restores, merges and switches to synced treat rows in `deferred` like rows in `op`. A restore says how many of them the program can't read, and a merge names a gap.
- **Instead of:** (a) Leaving them out and naming them. The user would have to upgrade and do it again, and until then the bucket lacks them. (b) Refusing a merge while changes wait. If nobody holds the missing change, that graph could never be merged.
- **Why:** They can be the only copy. If one differs from the bucket, the restore or merge refuses as for any difference. A gap harms nobody, since the head stops before it, and a later restore or merge that has the missing change raises the head.
- **Checked:** Two agents. In moves with changes that wait, 2,639 of 12,000 runs failed without it and none with it. In merges, 139 of 6,000 did, and none. The models cover neither files nor switches as such.
- **To change it later:** Change the engine and `ge`. Nothing in the format changes, but edits left out of a merge don't come back by themselves.
- **Details:** [Restoring a remote](rebuilding-and-recovery.md#restoring-a-remote), [Merging graphs](rebuilding-and-recovery.md#merging-graphs), [moves](../storage-sync-verification.md#rules-for-restores-merges-and-renumbering), [merges](../storage-sync-verification.md#leaving-a-bucket-exports-and-lost-changes)

## restore-beside-writes

- **Chosen:** Clients can write while a restore uploads. The restore uploads its own id's operations only through `uploaded_seq`, and ordinary upload sends the rest.
- **Instead of:** (a) Holding back writes until the upload ends, which can take long. (b) Leaving the own id to the own-remote check alone. It repairs the same losses, as long as the database still holds the changes, but the restore could end before that with a gap.
- **Why:** Restores read the log and change no tables, so writes don't disturb them.
- **Checked:** Two agents. Devices write during restores in all runs that lose objects. Without the rule for the own id, 1,766 of 12,000 restores from a log export, which version 1 no longer has, left a gap, on a phone that kept no history. With it, none did. One agent ran that part.
- **To change it later:** Change the engine. Nothing is stored.
- **Details:** [Restoring a remote](rebuilding-and-recovery.md#restoring-a-remote), [the runs](../storage-sync-verification.md#rules-for-restores-merges-and-renumbering)

## one-pause-flag

- **Chosen:** A recovery and `ge sync pause` share one flag, and `ge sync resume` clears it, also after an interrupted recovery.
- **Instead of:** A flag for each, which says who paused the graph but needs a rule for both at once.
- **Why:** One state to show and one command to leave it. If the user pauses during a recovery, its end clears that pause.
- **Checked:** Two agents read the text. Not modelled.
- **To change it later:** Add a second flag to the configuration.
- **Details:** [Running a recovery](rebuilding-and-recovery.md#running-a-recovery)

## old-remote-bookkeeping

- **Chosen:** No ETag of a status is stored. The engine sends only those it received since it started. A move keeps the `device` rows. A merge deletes those of other ids when its upload has ended, and discovery fills them again.
- **Instead of:** (a) Storing the ETags and clearing them with every change of the remote, a rule that is easy to forget. (b) Clearing the rows at once, although a restore or union needs their names and retirements. (c) Keeping them after a merge. Devices of the old graph that never wrote anything would then get into the target's directory, and a later restore would write them live statuses.
- **Why:** An ETag from another bucket can then never be sent. The price is one whole read of each status per start. After a merge, a rebuild from the log has to wait for the next discovery.
- **Checked:** Two agents. Keeping and clearing the rows both pass the runs of merges and moves. Deleting them at the end of a merge passed 12,000 merges, and a small case shows the harm under (c). One agent ran that part. The ETags were only reasoned through.
- **To change it later:** Change the engine. Both are local.
- **Details:** [Discovery](discovery-and-upload.md#discovery), [Merging graphs](rebuilding-and-recovery.md#merging-graphs), [the runs](../storage-sync-verification.md#rules-for-restores-merges-and-renumbering)

## move-one-device-first

- **Chosen:** When a graph moves, the owner changes the other devices after the first restore has finished. Nothing enforces it.
- **Instead of:** (a) Saying that they can be changed at any time, which costs an early device a new id and a notice. (b) Enforcing it, which needs a mark in the bucket.
- **Why:** It is only an instruction, and no edit is lost if it isn't followed.
- **Checked:** Two agents. In 192,000 runs in which the others didn't wait, none failed.
- **To change it later:** Change the instruction.
- **Details:** [Restoring a remote](rebuilding-and-recovery.md#restoring-a-remote), [the runs](../storage-sync-verification.md#moving-a-graph-to-another-bucket)

## merge-under-a-new-id

- **Chosen:** Details of the owner's answer that `ge sync add` refuses a graph that the bucket holds already, and that merging then works. A source whose id the target knows takes its new id in the merge's local step, and its old changes become shared history, not waiting changes. If `add` can't look into the bucket, it goes on, and the first-sync check stops the graph later.
- **Instead of:** (a) Taking the new id before the checks. A refused merge would then have changed the source. (b) Recording the old changes that weren't sent as waiting. The union uploads them anyway, so two mechanisms would do one job. (c) Refusing `add` without a network. The first-sync check is needed for races in any case, and the merge accepts a graph that it has stopped.
- **Why:** A copy of a local graph already has its old changes as shared history, so the merge needs nothing new.
- **Checked:** One agent ran 3,000 merges of a graph and its copy, one after the other, with a new id and the old changes as shared history. None failed. Blobs, keys, the first-sync check, merges at the same time and these details weren't run, and no second agent has checked them.
- **To change it later:** Change the command and the engine. Nothing in the format changes.
- **Details:** [Merging graphs](rebuilding-and-recovery.md#merging-graphs), [Keys when a graph is first synced](encryption.md#keys-when-a-graph-is-first-synced-joined-or-merged)

## retired-source-refused

- **Chosen:** A merge refuses a source whose own id is retired, and names the ways out.
- **Instead of:** (a) Keeping the id, which breaks the rule that a device never writes a live status after it has read its retirement. (b) Taking a new id as part of the merge.
- **Why:** Refusing is the simplest, and can be relaxed later. The user retired the device on purpose, and asks for its return with `ge sync rejoin`.
- **Checked:** Two agents. All three pass the runs that merge graphs. The way out without the old remote or its key is a copy of the directory ([directory-copies](#directory-copies)), which wasn't run.
- **To change it later:** Let the merge take a new id. Nothing in the format changes.
- **Details:** [Merging graphs](rebuilding-and-recovery.md#merging-graphs), [the runs](../storage-sync-verification.md#rules-for-restores-merges-and-renumbering)

## restore-before-move

- **Chosen:** Before a move, the first device restores the old bucket and then reads it once more. If it can't, it says so, and the user can go on.
- **Instead of:** Only reading it. If the old bucket has lost a device's status, that device's changes don't show, and the first device looks up to date.
- **Why:** A restore counts every segment there, also without a status.
- **Checked:** Two agents. With such losses, 149 of 24,000 moves failed without the restore and none with it, nor any of 24,000 with every fault.
- **To change it later:** Change the engine. Nothing in the format changes.
- **Details:** [Restoring a remote](rebuilding-and-recovery.md#restoring-a-remote), [the runs](../storage-sync-verification.md#rules-for-restores-merges-and-renumbering)

## history-upload-order

- **Chosen:** A union or a switch uploads other ids' history and writes their statuses first, and its own operations last. Until every status is confirmed, the engine downloads nothing.
- **Instead of:** (a) Its own operations first, through the last one at the local step, which has to be saved. (b) Downloading meanwhile, which needs a saved list of the rows to upload. (c) Downloading once the other ids are done. A bad own change then holds back nothing, but a device retired at that point could rejoin before its merge is finished.
- **Why:** The rows in `op` then say what is left to do. The device sees nothing new from the target during a long upload, or while a change of its own can't be uploaded. Its own status also comes later, which leaves more time for [another merge to create it as retired](../storage-sync-verification.md#concurrent-merges-and-foreign-status-creation).
- **Checked:** Two agents. 24,000 merges passed. In 12,000 more, some own changes could never go up, and the target still got all the history of others. One agent ran that part. No run covers a switch.
- **To change it later:** Change the engine. Nothing in the format changes.
- **Details:** [Resuming uploads of history](rebuilding-and-recovery.md#resuming-uploads-of-history), [the rows a restart may upload](../storage-sync-verification.md#which-rows-a-restart-may-upload), [the runs](../storage-sync-verification.md#rules-for-restores-merges-and-renumbering)

## switch-as-history-upload

- **Chosen:** The transaction that switches a graph to synced records the upload as `history_upload = 'switch'`. Rejoining is refused until it ends, as in a merge.
- **Instead of:** (a) Recording it once the directory gate has passed, which leaves a moment in which a crash forgets it. (b) Uploading whatever other ids' history the bucket lacks, which would also repair unrelated losses unasked.
- **Why:** The same value and the same rules as for a restore and a union.
- **Checked:** A model of the restarts and a SQLite check. That a merge replaces the value, and that rejoining is refused, were only reasoned through. If the gate stops at `graph-already-exists`, the job stays recorded.
- **To change it later:** Change the engine. The value is local.
- **Details:** [Resuming uploads of history](rebuilding-and-recovery.md#resuming-uploads-of-history), [the checked restarts](../storage-sync-verification.md#resuming-a-history-upload)

## unreadable-blob-holds-history

- **Chosen:** In an upload of history, a file that can't be read holds back its segment, whoever wrote the change. Other ids go on.
- **Instead of:** Uploading the segment without the file. Other devices would then see a version whose content still exists only here.
- **Why:** One rule for own and other changes, with one notice. For the device's own data it is the owner's decision.
- **Checked:** Two agents read the text. Not modelled.
- **To change it later:** Change the engine. Nothing in the format changes.
- **Details:** [Uploading](blobs.md#uploading)

## keep-the-announced-history

- **Chosen:** In the cleanup by hand, the user keeps the history of the database that announced the head, also if it has left the id. Each database shows through which seq it has announced changes, and keeps that number in `sync_state.former_ids` when it leaves an id.
- **Instead of:** (a) Keeping the history of the database that still uses the id. Every database can have left it. In 559 of 2,667 conflicts the one that announced the head had. (b) Keeping the number in a notice, which the user can dismiss, and of which only the latest 50 stay. (c) A column of `device`, whose rows of other ids a merge deletes.
- **Why:** The databases that didn't announce have sent their changes again under new ids, so nothing is lost with their segments.
- **Checked:** One agent ran the conflicts, and a second read the rule and chose the place for the number, which nobody else has checked. An earlier choice, of any history that reaches the head, lost an edit in 2 of 2,667 conflicts, and this one in none. In 334, no such database was left. That the user can read the number is only reasoned.
- **To change it later:** Change the instructions and the local key. Nothing in the format changes.
- **Details:** [Two histories in the bucket](copies-and-device-identity.md#two-histories-in-the-bucket)

## evict-checks-bucket

- **Chosen:** Version 1 evicts nothing. A later version must spare blobs of changes that aren't announced, and ask the bucket about every other blob before it drops it.
- **Instead of:** (a) Calling eviction safe at any time. The bucket may have lost the blob. (b) Leaving the condition to the later design, which would have to find the danger again.
- **Why:** The condition only makes a later version stricter, and nothing has to be built now.
- **Checked:** Two agents read the text and the recorded runs. Without asking, 2,098 of 24,000 ended with a blob that nobody held, and with it none. The runs weren't repeated. That an existing object is intact isn't checked.
- **To change it later:** Change the text. The design of eviction goes to the owner, since it can lose files.
- **Details:** [Collection and eviction](blobs.md#collection-and-eviction), [blobs with whole engines](../storage-sync-verification.md#blobs-with-whole-engines)

## own-check-while-running

- **Chosen:** A running engine repeats the own-remote check once a day, together with the format check, between two rounds. Whenever the check finds a loss, it lists again before it acts.
- **Instead of:** (a) Leaving it to a restart, which needs no rule, but a service runs for weeks, and the user would have to restart it. (b) Checking at every discovery, which costs a listing each time. (c) A message from the device that sees the gap, which needs something new between devices. (d) Acting on one listing. A false loss would repeat uploads and add a wrong notice.
- **Why:** The device that holds the lost changes then repairs them by itself within a day, with a check that it has anyway. It costs one request per 1,000 segment names.
- **Checked:** Two agents. In 6,000 runs with losses, some device showed something wrong before a restore in 496 if engines restarted, in 788 if they went on, and in 513 if they went on and checked again. Repeated checks broke none of 12,000 runs with other faults. The second agent ran a quarter of each again, with the same picture. It also listed a prefix twice beside compactors, page by page, in 480,000 runs. One listing saw a false loss in 13, all with segments that overlap across the blocks of compaction, and two listings in none. These scripts aren't in the repository.
- **To change it later:** Change the engine. Nothing is stored.
- **Details:** [The own-remote check](copies-and-device-identity.md#the-own-remote-check), [before anyone restores](../storage-sync-verification.md#before-anyone-restores)

## idempotence-requirement

- **Chosen:** Actions needn't be idempotent. Only independence of their order is required.
- **Instead of:** Requiring it, which would hold only while every tombstone is kept. It would forbid pruning them, or need an exception.
- **Why:** Version 1 never applies an operation twice. The vector advances in the same transaction, and a rebuild empties the tables first.
- **Checked:** The merge model was run again. Applying 20 operations a second time changed none of 300 histories with tombstones kept, and all 300 after covered ones were pruned. That no path applies an operation twice was only reasoned from the text.
- **To change it later:** Change the text. Nothing stored changes.
- **Details:** [State is a function of the operations](merge-semantics.md#state-is-a-function-of-the-operations), [decision log, 6.5](../storage-sync-decisions.md#blobs-and-evolution-batch-6)

## new-identity-notice

- **Chosen:** A copy that takes a new identity adds no notice. The sync status shows the earlier ids under which it had announced changes.
- **Instead of:** (a) A `copy diverged` notice, which means two different edits under one number and needs a cleanup. (b) A notice of its own kind, which asks for nothing and which the user can only dismiss.
- **Why:** Nothing is lost and nothing has to be done. A new identity because of a loss has its own notice.
- **Gives up:** The user sees a second row with the same name in the device list, and finds the reason only in the sync status.
- **Checked:** One agent, only the text. Another had proposed a notice, to keep the number that the cleanup needs. `ge` takes a new id without a word now.
- **To change it later:** Add a kind of notice, which is local.
- **Details:** [Sync state](local-database.md#sync-state), [`keep-the-announced-history`](#keep-the-announced-history)

## clock-counter-carry

- **Chosen:** The clock steps stay as they are. A clock can be 1 ms beyond `maxDrift` if a counter is full at the limit.
- **Instead of:** (a) Waiting until the resulting clock fits, which also has to guard local writes, and can hold them back for long after the clock was set back. (b) Capping the clock, which can give an edit a smaller timestamp than a change it had seen.
- **Why:** The effect is that others take one edit 1 ms later. A correct device would need 4 billion changes within one millisecond of its clock to cause it. It keeps decision 4.1, the clock and the waiting, and only states its bound exactly.
- **Checked:** A recorded Lean proof of the bound for one step, and a recorded test in the prototype. Neither was run again. That a clock can't gain more was only reasoned.
- **To change it later:** Change the engine. Stored timestamps stay valid.
- **Details:** [Drift](identifiers-and-clocks.md#drift), [the proof](../storage-sync-verification.md#clock-order-and-drift)

## invalid-count-after-replay

- **Chosen:** The step that empties the tables sets the count of invalid changes to 0. Applying them again counts them, and adds their notices as usual.
- **Instead of:** (a) Keeping the count and not counting again, as the code does for a rebuild from the log. With the bucket as the source, a device can't always tell which changes it had counted. (b) Counting without a notice, which needs a rule for rebuilds alone.
- **Why:** One rule for every source. After a rebuild from the log or the remote the count is right. After a start from a snapshot it covers only the changes above it, as on a new device. A notice that the user had dismissed can come back.
- **Checked:** Two agents read the Swift code, which has to change: `goBack` leaves the count alone, and `replay` doesn't count. Not run.
- **To change it later:** Change the engine. Both values are local.
- **Details:** [Rebuilding](rebuilding-and-recovery.md#rebuilding)

## label-text-wait-spelling

- **Chosen:** `%override({label-texts = wait}, p)` downloads the missing label texts for `p` and waits for them. The default is `skip`.
- **Instead of:** (a) An option of each command, which is shorter, but needed by every command that takes a path. (b) A directive of its own, which adds a word to the language for what a setting does.
- **Why:** The language already has this form for settings of a part of a path. It will be used rarely: no label of the owner's graph is over 1 KiB, so all of their texts would arrive with the changes.
- **Checked:** Two agents read the parser and the recorded measurement of the owner's labels. `ge` reads a setting name with a hyphen, and refuses this one as unknown. Not built.
- **To change it later:** Change `ge`. Nothing is stored.
- **Details:** [Label texts on a device](labels-and-system-nodes.md#label-texts-on-a-device)

## label-listing-details

- **Chosen:** Labels are listed by their text, then by label id and target id, and those without a text last. If a label's name is in conflict, `ge` writes it with its id and adds one note with the versions.
- **Instead of:** (a) Sorting by id, in which nobody finds a label. (b) No note, which would hide the conflict in `ge`, while the app shows a badge. (c) A mark on each line, which repeats for every edge with that label.
- **Why:** The order is the one a reader expects, and is the same on every device. One note is enough, since the conflict is on the label and not on its edges.
- **Checked:** The order is built and tested in `ge`. The note isn't built, and the app's order wasn't looked at.
- **To change it later:** Change the output.
- **Details:** [conflicts (Opus), section 6](../storage-sync-drafts/conflicts-opus.md#6-labels)

## naming-a-stub

- **Chosen:** A user reaches a stub by walking to it from its survivor. `mg` gives this path when a stub's data is in conflict. A stub's own id has no meaning of its own outside `mg`, `rmnf` and label positions.
- **Instead of:** (a) Letting an id after a step mean the stub itself. That changes the owner's rule that it means the survivor, and in `mk` the same place must keep that meaning. (b) An option such as `cd --stub`, which can be added later.
- **Why:** The walk works already. The known need is to settle data in conflict on a stub, before `mg` can finish the merge.
- **Gives up:** If several nodes were merged into one, `cd` can't open one of them alone. `at` stops at the first that lacks the named version, so keeping one version may not work there. `sd ^deleted` works at all of them, but removes the data of each.
- **Checked:** Two agents tried it with `ge` on one survivor with two stubs. The second wrote data in conflict into one of them. `mg` refused without giving the path, and after `sd ^deleted` it finished the merge. The app wasn't tried.
- **To change it later:** Add an option to `ge`. Nothing is stored.
- **Details:** [Stubs](commands-that-rearrange-facts.md#stubs)

## node-file-url-imports

- **Chosen:** On graphs of node files, a URL import stays if its command fails, as today.
- **Instead of:** Undoing it there too, which needs a way to undo changes to several files, in code that SQLite graphs replace.
- **Why:** Nothing is lost, only an extra node stays, and it needs no work.
- **Checked:** The documentation of `ge`.
- **To change it later:** Change `ge`.
- **Details:** [URL imports: U2](../storage-sync-decisions.md#url-imports-and-file-hashes-from-34)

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
- **Why:** It is one switch. It covers working offline, and a full copy of the files on one Mac.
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

## damaged-snapshot-part

- **Chosen:** A reader also deletes a snapshot that opens but whose encoding, rows or total fail a check. One of an unknown version or another graph id, or above a head, is skipped and stays.
- **Instead of:** (a) Remembering locally that it is bad, so that every device downloads it once, and the list needs a rule for when it ends. (b) Leaving it, so that new devices start slowly until newer ones are built.
- **Why:** A snapshot is only a cache, so deleting one loses nothing. It is the rule for one that doesn't open.
- **Gives up:** A reader with a bug can delete good snapshots. Only a device that loads one does this, so it doesn't repeat by itself. Until a builder finds the next one due, new devices start from an older one or from the whole log.
- **Checked:** Two agents, only the text. An object that opens holds the bytes its builder wrote, so downloading it again can't help. Not modelled.
- **To change it later:** Change the engine. Nothing in the format changes.
- **Details:** [Checking a snapshot](compaction-and-snapshots.md#checking-a-snapshot)

## segment-cap

- **Chosen:** A merged segment is at most 4 MiB, like an uploaded one.
- **Instead of:** 16 MiB for merged segments. After ten years, a device that reads the whole history would need about 200 requests fewer, or 17 seconds. But it adds a second limit, and such segments would have to be streamed.
- **Why:** The owner decided that writers keep a segment of several operations within 4 MiB. One limit for all writers is the simplest.
- **Checked:** Only arithmetic from the draft's workload. That the owner's rule for writers (9.2) covers merged segments is an agent's reading.
- **To change it later:** Change the engine. Readers accept segments of up to 4 GiB.
- **Details:** [Segments](object-storage.md#segments), [compaction question 6](../storage-sync-drafts/compaction-v2.md#6-fan-in-and-cap-old-question-3)

## divergence-over-lost-range

- **Chosen:** Where the bucket has lost a range, restores, merges and a device's repair upload what they hold, without a check for another history. A device whose announcement is confirmed only in part uploads the rest again.
- **Instead of:** (a) A digest of the history in every status, which the owner rejected for readers. (b) Asking the user, who can't judge it. (c) Refusing, after which no lost range could be repaired. (d) A new id for a device whose announcement is confirmed in part. It shows one more device for the same result in nearly every run.
- **Why:** It follows from the owner's assumption that no `(device, seq)` names two operations (2026-12-22). It takes a reused seq and the loss of exactly its first use.
- **Checked:** Two agents. Restored disks alone and losses alone failed in 0 of 1,200 runs each. Together, 13 of 4,000 failed, and 12 with a new id. In the one that differs, only uploading again loses an announced edit.
- **To change it later:** A digest can be added as a trailing element of the status, and protects only programs that know it. Devices that already differ need `ge sync rebuild --from-remote`.
- **Details:** [Copies and device identity](copies-and-device-identity.md#copies-and-device-identity), [The own-remote check](copies-and-device-identity.md#the-own-remote-check), [the runs](../storage-sync-verification.md#leaving-a-bucket-exports-and-lost-changes)

## compaction-passes

- **Chosen:** A pass builds a block only from segments that it has opened and that agree, below the head. Any engine may merge any device's segments. Snapshots are built from a log in a scratch database.
- **Instead of:** (a) Building blocks from the local log. It saves no downloads, since an input must be opened before it is deleted. (b) Merging only a device's own segments. Those of devices that are gone would never be merged. (c) Copying the synced tables into a snapshot, which spreads any damage in them to new devices.
- **Why:** None of this deletes anything. What may be deleted is the open question [compaction-design-base](open-questions.md#compaction-design-base).
- **Checked:** Two agents read the rules. In 1,500 random runs of each variant, blocks with another history's operations appeared only when one of the building rules was left out.
- **To change it later:** Change the compactor or the builder. Readers accept any segments and snapshots that pass their checks.
- **Details:** [Merging segments](compaction-and-snapshots.md#merging-segments), [Building a snapshot](compaction-and-snapshots.md#building-a-snapshot), [the runs](../storage-sync-verification.md#compaction-with-delayed-writes)

## plain-paged-listings

- **Chosen:** A reader goes on from the last name of a page. If a merge between two pages hides one side of a conflict, it doesn't notice.
- **Instead of:** Listing again from the last group of names with the same end. It needs guarantees that no provider was checked for, a stricter rule for deleting, and a rule for a page that holds only one end.
- **Why:** The owner accepted that a reader may see only the wrong one of two operations (2026-12-22). Changes without a conflict that a page misses look like a gap, and the next discovery finds them.
- **Checked:** Two agents, by reading. The [models](../storage-sync-verification.md#a-conflict-split-across-pages) show the missed conflict.
- **To change it later:** Change the engine. Nothing in the format changes.
- **Details:** [Discovery](discovery-and-upload.md#discovery), [the rejected scan](../storage-sync-verification.md#scanning-complete-end-groups)

## rollout

- **Chosen:** The first version that syncs real data can read a compacted bucket. Building snapshots comes next, then merging and deleting.
- **Instead of:** (a) Everything at once. The first release comes later, and deleting starts with the least experience. (b) Merging before snapshots. It speeds up catching up, but not a new device's replay of the whole log.
- **Why:** A program that can't read a compacted bucket fails once any later one compacts it. Only deleting removes anything, so it comes last.
- **Checked:** Two agents, by reading.
- **To change it later:** Change the order of work. Only reading has to be in the first version.
- **Details:** [What is built, and in what order](implementation-plan.md), [compaction question 11](../storage-sync-drafts/compaction-v2.md#11-rollout-old-question-13)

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

## hold-differing-waiting-changes

- **Chosen:** Before waiting changes of another device apply, they are compared with the bucket. If it holds a different one at the same seq, nothing more of that device applies until the user rebuilds from the remote.
- **Instead of:** (a) Applying them without a comparison. After the [cleanup of two histories](copies-and-device-identity.md#two-histories-in-the-bucket), a device could apply the history that was deleted. (b) Replacing them with the bucket's. If the bucket had lost them, that drops the only copy, and it can mix the two histories. (c) Comparing once per run of the engine, which misses an exchange in the bucket after that.
- **Why:** Holding loses nothing, and the command that solves it exists already. The price is that a device can wait although the bucket's history is whole, and that changes of a gone device whose status is lost wait for a restore.
- **Checked:** Two agents. A small model tried every order of up to seven events with one reader. Only one case stays silent: a change applies while the bucket holds nothing at its seq, and a different one arrives later. No comparison can prevent that. Whole engines didn't reach the case.
- **To change it later:** Change the engine. Nothing in the format changes.
- **Details:** [Writing and applying changes](writing-and-applying-changes.md)

## left-out-nodes-in-use

- **Chosen:** The import of a node-file graph refuses, before it writes anything, if a node that it leaves out is used for something else: a day of the date tree with a link of the user's, for example. It lists every case at once, and the user tidies up in the old graph. The same goes for a label under `import-urls` that isn't a URL.
- **Instead of:** (a) Keeping such a day as an ordinary node. It then no longer says which day it was, and links to `import-dates` and `file-hashes` need another rule. (b) Keeping it under `import-dates`, which the owner removes completely. (c) Dropping the links with a printed list, which is easy to miss.
- **Why:** Refusing loses nothing and needs one check. The work is small: in the owner's graph, 30 links at 6 nodes. 25 of them are at 4 day or month nodes, and 5 only lead to `import-dates` or `file-hashes`. Every one of the owner's 22,266 URL links is a URL that can be split.
- **Gives up:** The user has to tidy up before the import. Links from `sequence-ids` to these nodes (564) are dropped without asking, since they only hold the old number of a node that is gone.
- **Checked:** Two agents. The [counts](../storage-sync-decisions.md#migration-and-node-file-graphs) are of 2026-12-23. `ge` never makes such links itself: the only one that it adds to these two nodes comes from `system-nodes`. The import isn't built.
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
- **Details:** [Media types and file extensions](imports-types-and-migration.md#media-types-and-file-extensions), [types and extensions question 1](../storage-sync-drafts/types-extensions.md#4-open-questions-for-the-owner)

## type-with-first-data

- **Chosen:** Whatever first gives a node data writes its type: the migration, imports, `text`, `desc`, `vi` and notes in the app. `sd` and `swd` don't.
- **Instead of:** (a) Only the migration and imports, which is what the owner was asked about. Notes written before the migration would then be in the list of texts, and later ones not. (b) `sd` and `swd` too, which would have to download the content or copy the types.
- **Why:** The owner wants all files to have types. One rule, "with the first data", covers every way to make a file, and descriptions need no exception.
- **Checked:** One agent, by reading. Of the owner's 1,917 small texts, 941 were descriptions on 2026-11-04.
- **To change it later:** Change what the commands write. Adding types to older nodes then shows them as modified that day.
- **Details:** [Who writes types](imports-types-and-migration.md#who-writes-types)

## labels-without-types

- **Chosen:** Plain labels, the nodes that hold a label's name, and system nodes get no type.
- **Instead of:** Typing them as `text/plain` like other small texts. That is more than 100,000 further edges, and the list of texts would be mostly labels. An import could also take a label for a file with the same text.
- **Why:** The owner said "except perhaps plain labels". Names and system nodes are left out for the same reason.
- **To change it later:** Write the types. The labels that the migration made would then show as modified, which no list of files shows.
- **Details:** [Who writes types](imports-types-and-migration.md#who-writes-types), [Reusing a node with the same content](imports-types-and-migration.md#reusing-a-node-with-the-same-content)

## hierarchy-texts

- **Chosen:** Programs write the text of a hierarchy label only if it has none, and never give an id another text. A writer that needs a label for such a text treats the hierarchy's label like any other plain label, and uses the smallest id. If the user has renamed an indexed system label, it is shown by its first key and not by the program's own text.
- **Instead of:** Always using the hierarchy's own label for its text, which is an exception to the rule for twins. Or always showing the program's text, so that a renamed label is listed as `description@…` although typing `note` finds it.
- **Why:** The hierarchy is written first, so there is no other label with these texts at that point. One can arise later, if a user edits another label's text or a new version adds a text that is in use. Twins are read as one, also as keys of the index, so nothing goes wrong then.
- **Checked:** Two agents, by reasoning over the rules for twins, the index and repair. One agent, by reading, for a renamed label. Both programs still have the exception (`plainLabelFor` in `cli/src/DAL/Log/Labels.hs`, `plainLabel` in `GraphEditor.swift`). It has to go before the texts can be edited: after `description` was renamed to `note`, a new label `description` would become the one that says `note`.
- **To change it later:** Change the programs. Nothing stored changes.
- **Details:** [review question 11](../storage-sync-drafts/review-findings-questions.md#11-editing-the-hard-coded-plain-labels-of-the-hierarchy)

## Choices that no longer apply

The verification tracker still links to these.

### export-into-new-directory

Moot, since version 1 has no log exports. A [copy of the directory](#directory-copies) takes their place.

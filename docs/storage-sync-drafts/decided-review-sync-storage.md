# Review of the decided entries: operation log, devices, providers, blobs, groups, encryption, compaction, setup, app

Reviewed 2026-11-14 to 2026-11-16 against `docs/storage-sync-decisions.md` Part 1. The subject is what Part 1 records as decided, not the drafts' open questions. Where a draft has already seen a problem, the finding says so; it is still listed when the decided entry, taken as written, is wrong.

**Coverage.** Read in full: the decision log, the spec, `devices.md`, `oplog-v2.md`, `compaction-v2.md`. Read in part: `groups-v2.md` (to line 382, through open question 6) and `encryption-v2.md` (to line 366, through Part 6). Provider documentation checked: Cloudflare R2 consistency and limits pages, AWS S3 conditional writes, Azure List Blobs. Code: only `Nodal/GraphKit/Sources/GraphSync/ObjectStore.swift` (its `put` takes no precondition and returns no ETag, as devices.md section 13 says; nothing of heads or statuses is built). **Not reviewed against code:** the App section, the setup section's built items, 6.7, 6.10. Nothing was run. The archive log was not consulted.

## Findings that break convergence or lose data

### 1. D10: a live device "rewrites its own status" over a lower restore-written head, announcing operations no segment holds

**Decision.** D10: "a head at or below its `uploaded_seq` means it rewrites its own status and is again its only writer."

**Problem.** A restore writes a device's head as "the highest seq it holds without a gap". When that is below the device's own `uploaded_seq`, the bucket lacks the device's segments between the two. Rewriting the status raises the head over that range without putting the segments back. Example: the iPhone announced seqs 1 to 900 and, keeping only operations in transit, deleted them. The bucket is lost. A Mac that was offline restores with the iPhone's operations through 600 and writes head 600. The iPhone's next status write gets 412, sees head 600 ≤ 900, and writes head 900 (or higher). Seqs 601 to 900 are now announced and held by no segment and by no log the iPhone has. Every new device, every rebuild from the remote and every snapshot builder stops at 600 for that device for good, while devices that had applied through 900 go on: the "history is complete through every head" rule is broken by the decided step. A device that keeps the full log has the same problem until it re-uploads, and D10 does not order the re-upload before the status write.

**How sure, how checked.** Sure; it follows from the wording of D10 and "A device that does not keep the full log". oplog-v2 Part 5 items 6 and 13 and its question 2 reach the same conclusion, but Part 2 of the decision log lists only "heads that can be too low" under Devices, not this step.

**Severity.** Breaks convergence for new devices.

**To decide.** That the 412 path runs the lost-own-operations check and re-uploads before it raises the head, and what a device does when it no longer holds the operations (oplog-v2 question 2: new identity and leave the old head where the restore put it).

### 2. D10 with D8: a restore-written head below what other devices applied, for a device that is gone

**Decision.** D10 ("as head the highest seq it holds without a gap"; statuses are written only where "lost") together with D8 (segments above a retired head are deleted).

**Problem.** Already laid out in compaction-v2 question 1 and listed as open, so only confirmed here: a first restorer that is behind writes a dead device's head at 450; a second restorer that applied through 500 uploads 451 to 500 but may not rewrite the status, since it is no longer lost. No new device ever applies 451 to 500, and if the id is retired, D8's cleanup deletes operations that some device applied. Nothing the dead device can do repairs it.

**How sure.** Sure, by reading; the scenario needs only two restorers with different knowledge.

**Severity.** Breaks convergence; with D8, loses history. It is recorded as open, but D8 and D10 stand in Part 1 as decided without a mark that they cannot both stand as worded.

**To decide.** compaction-v2 question 1.

### 3. D1: a directory that is valid but out of date hides devices, and the decided backup method produces one

**Decision.** D1: "`devices/v1/` is listed only to rebuild a missing or junk directory." Backups: "a copy of the remote". D10: a restore writes statuses "whose statuses were lost".

**Problem.** The directory and the statuses are the only mutable objects, and a copy of the remote holds old versions of them. Copying a backup back with a tool that overwrites and does not delete (oplog-v2 names `rclone copy`) replaces the directory by an older, authentic one, while newer statuses and segments stay in the bucket. A device id that joined after the backup and is now dead or retired is then in no directory. Its status and segments are intact, so nothing is "lost" in D10's sense and nothing is "missing or junk" in D1's, and no rule re-adds it: existing devices have applied its operations, and every new device and every rebuild from the remote never will. The same copy also puts old statuses back: a retirement made after the backup is undone (the id looks live and holds back `ge blob gc`), and heads fall back, which for dead devices is finding 2 again. A credential holder can do the same on purpose (encryption-v2's threat model accepts an older status or directory put back, but only argues that heads are kept at their larger value by readers that already saw them).

**How sure, how checked.** Fairly sure. Checked D1, D10 and oplog-v2 1.10 and 1.15: the draft adds "an engine whose own entry is missing adds it", which covers live devices only.

**Severity.** Breaks convergence for new devices after a copy-back, for ids whose device is gone.

**To decide.** Whether the directory is grow-only and maintained by every engine (an engine that knows an id the directory lacks adds it; equally a known retirement or a higher known head is written back), or whether a copy-back must always be followed by a restore that does this, and then D10's "lost" becomes "lost or older than what the restorer knows".

### 4. The frozen purge rules: a redacted action is "applied as nothing" with no condition on what may be redacted

**Decision.** "Purging comes later; version 1 freezes the rules that make it possible": a redacted action is "applied as nothing and counted as fully decoded"; two forms are the same operation; never un-redact.

**Problem.** The frozen rules make every device converge on the same bytes, not on the same state. A device that applied the original keeps its effect (nothing is applied twice once the version vector covers it), while a device that first meets the redacted form (a new device before a snapshot, a rebuild by replay, a snapshot builder) applies nothing. Unless the action's whole effect is already dead on every device when it is redacted, the two differ for good. Three places where "dead" is not enough as worded: (a) node times: T2 raises the modification time for every applied action touching a node and T1 requires that "the original creation of every node must stay in the history", but a redacted action names no node, so a replay gives other times than the devices that applied the original, and a redacted add-node drops a creation time; (b) an add whose tag is live anywhere; (c) a set-data whose version is still current on a device that has not yet applied the replacing operation. Since the rules are permanent and version-1 readers are the ones that will apply redacted forms, the condition belongs with the frozen rules, not with the later feature. Separately, the entry says the digest is over "the original action's deterministic encoding" while the same-operation rule compares "after trimming": a holder of a trimmed form cannot check a redaction against it. compaction-v2 Part 8 and question 9 found the digest point; groups-v2 question 7 found the related validity point (a redaction can make an invalid operation valid).

**How sure, how checked.** Sure of the mechanism (spec, Applying an operation: covered operations are skipped; compaction-v2, Starting from a snapshot). Whether it matters depends on what a purge will be allowed to redact, which is not written anywhere in Part 1.

**Severity.** Breaks convergence if a later purge redacts anything but fully dead actions; wrong times in every case.

**To decide.** A frozen writer rule (what may be redacted: only actions whose effect every non-retired device's version vector shows dead, never add-node, or a redacted form that keeps the node id and time), and the digest's input.

## Wrong behaviour in an edge case

### 5. D10: "a head above means … a copy, so it takes a new identity" misreads a crash

**Decision.** D10, the 412 rule's second half.

**Problem.** A device writes its status (head 510), then crashes before recording `uploaded_seq` (still 500). The bucket is lost and restored by a Mac that had read head 510. The device now finds a restore-written head above its `uploaded_seq`; the remote holds exactly its own operations, not a copy's. As worded it takes a new identity and re-issues 501 to 510 under a new id, so every device applies them twice (duplicate tags, removals that miss the first set's adds made later, two data versions of equal content). devices.md section 4 has the right rule (run the own-remote check, which compares operations); D10 as recorded drops it.

**How sure.** Sure by reading; not run.

**Severity.** Edge case, duplicates rather than loss.

**To decide.** Reword D10 to "runs the own-remote check".

### 6. D10 against 5.2 and D2: a union-written status is retired, and a retired status is terminal

**Decision.** D10 ("a union publishes the other graph's device ids as retired"; "a live device whose status was so written … rewrites its own status") against 5.2 ("a retired device stops syncing") and D2 (rejoin only on request, under a new identity).

**Problem.** The two halves of D10 contradict each other for unions: the status a union writes is retired, so the live device that meets it must, by 5.2, stop and wait for `rejoin`, not rewrite it. The merging device's own id is also one of "the other graph's device ids". The drafts narrow D10 to ids the target lacks and treat a known own id as a rejoin (oplog-v2 question 8, compaction-v2 Devices), and Part 1 notes the narrowing as unanswered; the internal contradiction with 5.2 is not noted.

**Severity.** Edge case (shared-history copies), undefined behaviour as decided.

**To decide.** oplog-v2 question 8, and one sentence saying the 412 rule's "rewrites" applies only to statuses that are not retired.

### 7. Heads: conditional writes fail in more ways than 412

**Decision.** Heads: "Every status write is conditional (If-Match / If-None-Match, which R2 and S3 evaluate atomically)"; D10 and 5.2 speak only of 412.

**Problem.** The atomicity holds: R2's consistency page says conditions are checked against committed state and that of concurrent `If-None-Match: *` creates "at most one request succeeds"; S3 documents the same. But the providers answer other codes that an implementer must not treat as "another writer won" or as success. S3: "You can also receive a `409 Conflict` response in the case of concurrent requests" for `If-Match`, and `404 Not Found` when the object is gone (a status deleted from the bucket: the device must create it with `If-None-Match: *`, which is the lost-status case D10 leaves to restores). R2: "Concurrent writes to the same object name (key) at a higher rate" than 1 per second "return HTTP 429". The retirement race and concurrent directory writes at join are exactly the concurrent-writes case. Also undefined: a successful conditional write whose response is lost; devices.md covers it for statuses (head above `uploaded_seq`, own-remote check) but nothing says it for the directory.

**How checked.** developers.cloudflare.com `r2/reference/consistency` and `r2/platform/limits`; docs.aws.amazon.com `conditional-writes`. R2's own page on conditional PutObject headers was not read; the extensions page only refers to "the similarly named conditional headers supported on `PutObject`".

**Severity.** Edge case; wrong only if 409, 404 or 429 are mapped to the 412 path.

**To decide.** Nothing of substance: state that 409 and 429 are retried with the same ETag, and what a device does on 404 for its own status.

### 8. D5: `retire --force` on a device that cannot reach the bucket

**Decision.** "`--force` retires it without uploading."

**Problem.** The usual reason not to upload is no network or no credential, and then the retired status cannot be written either. The entry does not say whether the device is then retired locally only. If so, the bucket shows it live for good; a later `rejoin` takes a new id and leaves the old one live, where it holds back blob collection and trimming ("a device that is neither syncing nor retired holds back …") until someone retires it by hand from another device.

**Severity.** Edge case, underspecified.

**To decide.** Whether `--force` requires the status write, or records a pending retirement the engine (or the later rejoin) writes first.

### 9. "Keeps the first", and local operations become shared history without a durability barrier

**Decision.** "Copying a local graph renumbers nothing … a union that meets two different operations under one `(device, seq)` keeps the first and reports `copy diverged`."

**Problem.** Marked unclear in Part 1 already (whose is first; the merging device has applied the other form and must be repaired, oplog-v2 Part 5 item 3). One cause is not recorded: the spec makes operations durable (`synchronous = FULL`, `fullfsync`) only at a cut before upload, because a rolled-back seq reused for another operation is "fatal" once another device has it. Copying a local graph, and `ge log export`, now hand operations to another holder without that barrier, so a power loss on the original after a copy or an export produces two operations under one seq in ordinary use, not only when the copy marker misses.

**Severity.** Edge case (needs power loss), but it makes `copy diverged` reachable from the two decided backup and copy paths.

**To decide.** Whether an export and the first open of a detected copy force a durable commit of the original's log first (an export can; a copy cannot, so the union rule still has to be defined).

## Underspecified

### 10. 6.2: blobs above the provider's single-request limit

**Decision.** 6.2: "no chunking in version 1; blobs are streamed … an R2 single upload is limited to 5 GB."

**Problem.** Confirmed: R2 allows "5 GiB (single-part)" per request. Streaming removes the memory limit, not this one, and Padmé and the envelope add to the size. The entry does not say whether a larger blob is uploaded by multipart upload (then HEAD-by-name, ETags and an interrupted upload's leftover parts need rules) or refused, and 6.9's `upload blocked` would then block the device's later operations behind a file that can never upload. Azure's Put Blob has its own single-request limit and block-list upload.

**Severity.** Underspecified; no file in the owner's graph is near it.

**To decide.** Multipart in version 1, or a readable refusal at `set-data` time above a stated size.

### 11. "Warn when none does": which statuses count as keeping the full log

**Decision.** "Each device's status says whether it keeps the full log, and `ge sync status` and the app warn when none does."

**Problem.** As worded a status of a device that died without being retired, or of a new device that is still backfilling, suppresses the warning though no usable complete log exists. Statuses written by restores for other devices would carry whatever the restorer last saw. oplog-v2 1.4 and 1.15 propose a three-valued element and showing "last synced"; neither is in Part 1.

**Severity.** Underspecified; the warning is the only guard that "No escape hatch" names.

**To decide.** That only a complete log counts, and how stale a status may be before it stops counting.

### 12. Ids left behind by new identities are never retired

**Decision.** 5.3 (retirement by hand only), 5.5 and the copy rules (a new identity leaves the old id's status alone), Blob collection ("every device not retired has acknowledged").

**Problem.** Every new identity taken for a copy, a newer-format segment or a migration to a new phone leaves an id that is live in the bucket and will never write again when no second copy exists. Each such id holds back `ge blob gc` and trimming for good and costs one status read per discovery on every device until the user notices an "inactive" line and retires it. Nothing tells the user that the line is their own former id. Consistent as decided, but the consequence is not recorded.

**Severity.** Underspecified (operational).

**To decide.** Whether a device that takes a new identity offers to retire its old id, or the device list marks ids this database formerly held.

## Wording only

- **Encryption, first entry:** "Segments, blobs, snapshots, device statuses and key records are all encrypted" omits the directory object of D1 (it lists device ids, which the provider sees anyway from prefixes; encryption-v2 makes it kind 6).
- **Object storage providers:** the cost entry counts Class B at about 1.1M a month; that is roughly one directory read plus one status read per other device per discovery, so it grows with device ids, retired ones included unless readers stop reading retired statuses. D1's "listing cost then no longer grows with device ids" is true of listings only. Thirty ids would be near R2's 10M free reads.
- **Setup entry 1 and the operation log entries:** `ge log export <dir>` and `ge sync restore --from <dir>` name no graph (oplog-v2 Part 5 item 14).

## Examined and found sound

- Every graph keeps its operations; `meta.mode` only says whether an engine syncs: consistent with unions and switching to synced.
- The log is the `op` table: no issue found.
- Macs keep the full log, iOS does not, as a per-device setting: sound given the warning (see finding 11).
- The log is definitive for metadata only; blobs kept forever for now: sound.
- Snapshots stay and hold state only: sound; consistent with rebuilds and backfill.
- The local log is stored unencrypted: sound, same exposure as the tables.
- No escape hatch: a deliberate loss, stated; sound as a decision.
- One graph id for good; no `repoint`: sound (the copy-of-a-local-graph collision is oplog-v2 question 10, open).
- Rebuilding by replaying own `op` rows; a new full-log device loads a snapshot then backfills: sound; actions are order-independent and the drafts handle rows that must not be re-applied.
- 5.1 one status per device, and Heads (announce by a status write after the segments, `uploaded_seq` recorded only then): sound under crashes at each step; the conditional-write guarantee is documented for R2 and S3.
- 5.2 retirement by a conditional rewrite of the target's status: the race argument holds given that guarantee.
- D2, 5.3, pause and resume, D3, D4, D7 (for now), 5.4, 5.5: no problem found.
- R2 as default; listing and read-after-write are documented as strongly consistent for the S3 API.
- Azure entry: `startFrom` exists from version 2023-05-03 and is inclusive, as recorded; the other Azure claims were not re-checked.
- 6.1, 6.5, 6.7, 6.8, 6.9, 6.10, Blob collection's three conditions: no problem found (6.7 and 6.10 not checked against code).
- Atomic groups: one long transaction per group; the design base is internally consistent with heads (restore-written heads aside, findings 1 and 2). Its open points are the drafts' questions.
- Encryption: everything encrypted in version 1; CryptoKit only; the envelope (53 = 3 + 1 + 1 + 16 + 32, chunk index and last flag in the nonce, per-object key from the salt, so no key and nonce seal two plaintexts given the blob-hash recheck encryption-v2 adds); keyed blob names; Padmé; one key per graph in iCloud Keychain; the key code (272 bits in 55 characters); a lost key restored under a new key: no problem found in what is decided. Rotation is assumed, not decided, and was not reviewed.
- Compaction and snapshots: the decided points (trimming stated and off, repair rebuilds, discovery by D1, delete rights still needed) are sound; the rest is assumed or contested and is the drafts' subject.
- Setup: one `ge sync` namespace through graph-syncd, recovery pausing one graph, the service shipping only with the app, credentials through graph-syncd, shared-lock probes, the 1-second hand-over: no problem found by reading; not checked against code.
- App entries 1 to 6: no problem found by reading; concurrent creation of two list nodes is handled by reading and removing across every list node. Not checked against code.

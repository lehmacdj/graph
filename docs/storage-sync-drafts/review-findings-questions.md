# Questions from the reviews of the decided entries

Written 2026-11-16. Three reviews checked Part 1 of [the decision log](../storage-sync-decisions.md): [sync and storage](decided-review-sync-storage.md), [labels and types](decided-review-labels-types.md) and [the data model](decided-review-data-model.md). This file turns every finding of severity "breaks convergence or loses data", "wrong behaviour" or "underspecified" into a question the owner can answer, or says why no new question is needed. Wording-only findings are left to the decision log.

Finding numbers are those of the decision log's section "Findings against decided entries" (1 to 29 and 40 are the findings covered here; 40 was added on 2026-11-17 by the second pass of the labels and types review), with the review's own number in brackets, for example "finding 6 (data model 1)".

How each finding was checked: by working its scenario through the decision log, the v2 drafts as they stand on 2026-11-16 (several were refined on 2026-11-14, after or during the reviews), the spec, and the code where the finding rests on it. Nothing was run or built; the decided model (labels as nodes, the register, inline data, heads) is not in the code yet, so no experiment can exercise it. Where a statement was not checked, the question says so.

Nothing here is decided. "Lasting" is the complexity the finished system keeps (concepts and exceptions), "effort" the work to build it, and "runtime" the cost when it runs, as in the v2 drafts. Each question says whether its answer is **permanent format** (bytes or rules that released readers follow, to settle before the freeze), **written by the migration** (settle before the owner's graph is migrated), **engine rule** (not bytes, but every released engine follows it, so best settled before real data syncs), or **policy** (can change later).

## Summary

| # | Question | Findings | Severity | Permanent or policy | Recommendation |
|---|---|---|---|---|---|
| 1 | **Answered 2026-11-24:** none of the options; version 1 freezes nothing about redaction (kind 0 reserved), a purge needs every live device upgraded and must leave every device in the same state. What may be redacted, and what a redacted action carries | 4, 25, 28 | breaks convergence | permanent format | Keep the bare form `{0: 0, 1: d}`; freeze a writer condition (redacting changes neither state nor times; never an add-node) |
| 2 | **Answered 2026-11-24:** (b) with (i); key 4 optional, but a current version without it has its blob in the bucket; writers include it by default, copies included; trimming of superseded versions needs no blob. Inline content: when a set-data must carry it | 17 | underspecified, can lose readable content | permanent format | Every set-data of at most 1 KiB carries key 4, copies by hash included; the drafts' validity rules |
| 3 | **Answered 2026-11-24:** (c) now, never applying in part; (b) may come later with partial application. An operation applied in part that a newer reader finds invalid | 5 | wrong behaviour | engine rule (one option is permanent) | The upgraded device rebuilds; keep 6.5 |
| 4 | **Answered 2026-11-27:** (b) with (a)'s restore for statuses. A directory and statuses older than the bucket's contents | 3 | breaks convergence for new devices | engine rule | The directory is an index of the statuses, completed from a listing at joins, rebuilds and restores; a restore repairs statuses that are behind |
| 5 | **Answered 2026-11-27:** (d), readers count only the member label; (b) possible later. Membership after the migration: one label or two, and what readers count | 20 | underspecified | written by the migration | Move `""` memberships onto the member label at the import; every writer writes the member label; readers then count only it |
| 6 | **Answered 2026-11-27:** as recommended. `@import-urls`: scheme nodes, twin domain nodes, changed content | 23 | underspecified | written by the migration (scheme ids) and policy | Fixed id for the scheme node; twins as for plain labels; a changed download adds an edge |
| 7 | **Tentative 2026-11-27:** (d), matching media type; revisit after the types-extensions questions. Which nodes an import may reuse by hash | 7 | wrong behaviour | policy (one option needs the migration) | Reuse only for data above the inline limit, the smallest id, never a conflicted node |
| 8 | Finding nodes that survived a deletion | 6, 22 | wrong behaviour | policy | A node deletion always writes a deletion version; the notice becomes a query over state |
| 9 | `rmnf` of a label against a concurrent use | 9 | wrong behaviour (rare) | policy | Accept and record it; question 8 makes it findable |
| 10 | What bytes count as a label's text when it is edited by hand | 8 | wrong behaviour | policy | `vi` keeps the data's final-newline state; one reader rule for data that is not valid label text |
| 11 | Editing the hard-coded plain labels of the hierarchy | 21 | underspecified | policy | Refuse data writes to them; ensure writes never overwrite |
| 12 | `retire --force` when the bucket cannot be reached | 12 | wrong behaviour (edge) | policy | `--force` skips the upload, not the status write |
| 13 | Operations handed on before they are durable | 13 (the new part) | wrong behaviour (needs power loss) | policy | An export commits durably first; copies stay covered by `copy diverged` |
| 14 | Blobs above the provider's single-request limit | 14 | underspecified | policy | Refuse above a stated size (4 GiB) at write time |
| 15 | Which full logs count for the "none keeps it" warning | 15 | underspecified | policy | The draft's three-valued element, plus a staleness bound |
| 16 | Ids a device used to hold | 16 | underspecified | policy | Mark former ids in the device list and offer to retire them |
| 17 | Conditional writes that fail without a 412 | 11 | wrong behaviour only if mis-mapped | policy (spec text) | Confirm the stated mapping |
| 18 | `split` on a node without a conflict, and the order of imported versions | 24, 27 | underspecified | policy | Define it as a copy of the node, or strike it; order versions by operation timestamp |
| 19 | Label types in the code: comparing labels, and the fetcher's contract | 18, 19 | underspecified | policy (code) | Compare `Label a` by id; total maps behind a newtype |
| 20 | How `ge` names a system node | 40 | underspecified (syntax) | policy | One spelling for the hierarchy's root, then an ordinary path; the log's `@labels` is notation until then |

Findings that need no new question: 1, 2, 10, the older half of 13, and 26 are covered by open questions in the drafts (see [Already covered](#already-covered-by-an-open-question)); 29 does not hold against the drafts as they stand (see [Not real](#not-real-as-the-drafts-stand)).

Suggested order of answering: 1 and 2 before the freeze; 3 and 4 before real data syncs; 5 to 7 before the owner's migration; the rest when their feature is built (20 before the label index is built, since indexing is typed through it).

# Before the freeze

## 1. What may be redacted, and what a redacted action carries

**Answered (owner, 2026-11-24).** None of the options as posed: version 1 freezes nothing about redaction. Action kind 0 is reserved and unused; the same-operation rule covers trimming only. A purge is added only once every device that is not retired runs a program that supports it (checked from the statuses), and redacted operations can carry a new format version that version-1 readers defer. Requirement on the later design: every device reaches the same state and node times after a redaction. This also makes compaction-v2 question 9's first part and groups-v2 question 7 moot. The text below is kept as asked.

Findings 4 (sync and storage 4), 25 (data model 8) and 28 (data model 10). Permanent format.

**Background.** Purging comes later, but version 1 freezes its rules (owner, 2026-11-04): action kind 0 is a redacted action `{0: 0, 1: d}`, every reader applies it as nothing and counts it as fully decoded, two encodings of one `(device, seq)` are the same operation when each action is equal or one is the redaction of the other, and whoever holds two forms keeps the more redacted one. Separately, an operation the version vector covers is never applied again. So a device that applied the original keeps its effect, and a device that first meets the redacted form (a new device, a rebuild by replay, a snapshot builder) applies nothing.

**The problem.** The frozen rules make every device hold the same bytes, not reach the same state. Four cases, the first three from the reviews, the fourth found while working them through:

- *An add whose tag is still live.* Device A applied `add-edge x -l-> y`; the action is then redacted; a new device B replays the log and never has the edge. A and B differ for good.
- *Node times.* T2 raises a node's modification time for every applied action that names it. A redacted action names no node, so B's times can differ from A's, and two builders can produce different snapshots at one version vector (compaction-v2 Part 8 says so and leaves it "for the later purge design").
- *A redacted add-node* drops a creation time, against T1 ("the original creation of every node must stay in the history").
- *A redacted action that killed something.* A set-data's replaces list and a removal's tag list are part of the action. Example: version v1, then v2 replacing v1, then v3 replacing v2. Redact v2. A holds only v3. B applies v1, nothing for v2, and v3, which kills only v2's tag: B holds v1 and v3 and shows a conflict that A does not, for good. The same holds for a redacted remove-edge whose edge then stays alive on B.

Two related points already have questions and are not repeated here: what the digest `d` is taken over (compaction-v2 question 9, part 1) and whether a redaction may make an invalid operation valid (groups-v2 question 7). The three should be answered together, since each is a clause of one rule about what a purger may write.

Why this is a freeze question although no version-1 program redacts: the same-operation rule is permanent and is applied by version-1 compactors, restores and unions. If a later purge design wanted a redacted action to carry more than the digest (the node ids, say), a version-1 program comparing it with the original would have to recognise it as "the redaction of" that action. Whether the redacted form is exactly `{0: 0, 1: d}` or may carry further keys must therefore be said now.

**Options.**

- **(a) Freeze nothing more.** The purge design decides later what may be redacted. Lasting: the bare form stays by default, since version-1 readers know no other; the frozen text still reads as if any action may be redacted. Effort: none. Runtime: none. The risk is that the later design finds it needs something version-1 readers cannot give.
- **(b) Keep the bare form and freeze a writer condition.** One sentence beside the frozen rules: a program redacts an action only when the log yields the same state and the same node times with the action replaced by nothing. Spelled out, that is: every tag the action adds is killed by another operation that is not redacted; every tag it kills is also killed by another unredacted operation, or its add is redacted too; some other unredacted action with a later timestamp, whose clock counts, names every node the action names; and an add-node is never redacted. Worked through against the decided shapes, the ordinary purge meets it without extra writes: a remove-edge carries source, label and sink (spec, action table), so the removal that kills an add-edge names the same endpoints at a later time, and the set-data that replaces a version names the same node. Where a kill would be lost (the fourth case above), the purger first writes an operation that kills the same tags again. An add-node holds only a node id and a time, so forbidding its redaction hides nothing a purge is for. Lasting: one condition on purgers, no new form, and "times are a function of the operations" and "the snapshot at `V` is the same whoever builds it" hold without exceptions. Effort: none now; the purge feature checks the condition when it is built. Runtime: none. A buggy purger can still split devices, as a buggy writer can.
- **(c) A redacted action that keeps what times need:** `{0: 0, 1: d, 2: [node ids], 3: creation time}`, which version-1 readers use to raise times. Lasting: two more fields in the permanent form and a clause in T2; it removes only the times clause of (b), since the state clauses are needed under every option; node ids of purged content stay in the history. Effort: small, now, in both implementations and the vectors. Runtime: a few bytes per redacted action.

**Recommendation: (b).** The state conditions are needed whatever the form carries, and once they hold, the times follow without any field, so (c) adds permanent format for nothing. (a) leaves the choice between (b) and (c) to a time when (c) is no longer possible. The exact wording of the condition can be refined with the purge design; what the owner is asked to confirm now is that the form stays bare, that add-node is never redacted, and that the frozen rules say a redaction must not change state or times.

**Also under this heading (finding 28).** "Replaces lists may name versions of other nodes" is decided, and no decided writer does it. Such a list kills tags on nodes the action does not name, so T2 does not raise those nodes' times and the checks of question 8 do not look at them. Convergence is unaffected. Recommendation: say that it is tolerated and that no writer does it, including the re-kill operation of (b), which names the node whose tags it kills. Not checked: whether any later feature would want it.

**Not covered by a rule here:** before an upgrade, an action of an unknown kind (6.5) raises no times, because the reader cannot tell which nodes it names. The difference ends at the upgrade, and it is the same kind as the accepted "a partly understood operation shows part of a command".

## 2. Inline content: when a set-data must carry it

**Answered (owner, 2026-11-24).** (b), narrowed: key 4 stays optional, but a set-data of a current version without key 4 promises that its blob is in the bucket; a writer omitting key 4, or removing it from a stored operation of a current version, uploads the blob first. Writers include key 4 for content of at most 1 KiB by default, copies by hash included (`mg` and the others read `data.inline`). Trimming a superseded version needs no blob, though a device may upload one. Key 4 disagreeing with the hash or size is invalid; the 1 KiB limit is a writer convention, not protocol, so a larger key 4 is valid (owner, 2026-11-24). The text below is kept as asked.

Finding 17 (labels and types 2). Permanent format.

**Background.** Every set-data names its version by BLAKE3 hash and size, and "content of at most 1 KiB rides along inline as an optional field (key 4)". The drafts behind the decision say more than the log: a value that came with key 4 has no blob file and is never uploaded as a blob (labels-opus-v3, labels-fable-v3 2.3), and labels-fable-v3 states the writer rule "a writer includes key 4 exactly when the size is at most T". Both drafts make key 4 invalid when its size is above the limit or its hash or length disagrees with keys 2 and 3. The log kept only "optional". Decided and built since: `mg`, `sd p`, `swd p`, `split` and resolving copy data "by hash, without reading the blob".

**The problem.** If a copy by hash omits key 4 for a small value, the content exists only in the source's row. Example: `mg a b` with a 40-byte text on `a` writes set-data(`b`, hash) and a deletion for `a`. A device that applied `a`'s original set-data could find the content by hash in the dead row. A device that starts from a snapshot cannot: a snapshot holds state only, `b`'s row has a hash and no inline content, and no blob with that hash is in the bucket. `b`'s content is unreadable there for good. Plain-label twins are folded by exactly this `mg`, and label texts are the main small data.

**Options.**

- **(a) The writer rule, in the format text:** every set-data whose content is at most 1 KiB carries key 4, copies by hash included; a set-data without key 4 for such a size is valid only as a trimmed form, and trimming applies only to superseded versions (compaction-v2, Trimming). Validity as both drafts have it: key 4 with a null hash, a size above the limit, or a hash or length that disagrees is invalid. Lasting: one rule, and one representation per size class (small values inline, large ones blobs). Effort: small; a copying command reads the source's `data.inline` column, which every device holds for every current version, so "without reading the blob" stays true. Runtime: up to 1 KiB more per copy of a small value.
- **(b) A set-data without key 4 promises a blob:** a writer that omits key 4 uploads the blob, whatever its size. Lasting: small values then exist in two representations, and every reader of a small value has two paths. Effort: more (blob upload for small data, the very thing inline data was to avoid). Runtime: one object per such copy.
- **(c) A reader fallback:** a version without inline content is read from any other row with that hash. Lasting: a lookup that works only on devices that still hold the source row, so it does not repair the snapshot case.

**Recommendation: (a).** It is what the drafts designed and the log dropped, and it keeps one representation. It must be in version-1 writers, since a reader cannot recover a value that was never sent. The owner is asked to confirm that it binds the copying commands too.

# Before real data syncs

## 3. An operation applied in part that a newer reader finds invalid

**Answered (owner, 2026-11-24).** (c) now: an operation with an unknown kind or key is deferred whole with its change. Applying in part, with (b)'s rebuild, may be added later; that direction needs no format change. Rule 6.5 in the decision log is rewritten. The text below is kept as asked.

Finding 5 (sync and storage 5; groups-v2 Part 8 item 16). Engine rule; option (c) would be permanent reader behaviour.

**Background.** By 6.5 (confirmed owner, 2026-11-04) a reader that meets an action of a kind it does not know applies the actions it does know, keeps the operation, and applies the rest after an upgrade. An invalid operation applies as nothing. The accepted consequences are that part of a command shows early and that the graph changes at the upgrade.

**The problem.** One consequence is not among those accepted. An operation holds known actions and one action of a new kind. The old reader applies the known actions. After its upgrade the new program finds the new action's fields wrongly typed, so the operation is invalid; the spec says it then "applies as nothing and is removed". What the old reader applied stays. A device that first meets the operation with the newer program applies nothing. The two differ for good, and with atomic groups the difference is a whole change. It needs a bug in a newer writer, which is the case the invalid-operation rule exists for. No draft question asks it; groups-v2 names question 10 (a), writers validating at commit, as the guard, which covers a writer that disagrees with itself but not two implementations that disagree.

**Options.**

- **(a) Accept it,** relying on writers validating their own changes (groups-v2 question 10). Lasting: nothing. Effort: none. Runtime: none. A double fault leaves two devices different with no notice.
- **(b) The upgraded device rebuilds.** An upgrade that finds a kept operation invalid, of which it had applied part, records a notice and schedules a rebuild: a replay of its own log on a device that keeps the full log, otherwise from a snapshot. Lasting: one more occasion for an existing procedure. Effort: small (the check is in the re-application step). Runtime: a rebuild, only in the double-fault case.
- **(c) Never apply an operation in part:** an operation with an unknown kind or key is deferred whole until the upgrade, like one of an unknown format version. This reverses the part of 6.5 that the owner confirmed for the sake of showing part of a command early. Lasting: less than today, since the state "partly decoded", re-application after an upgrade, the "M applied only partly" notice, and the exceptions that re-application forces on tombstone pruning and on loading a snapshot (compaction-v2, Tombstones; Starting from a snapshot, step 4) all go. Effort: less than today. Runtime: every new action kind then holds back, on each device not yet upgraded, all later edits of the device that used it, where today only that one action waits. This must be chosen before version-1 readers handle real data, since released readers cannot be made to defer.

**Recommendation: (b).** It repairs the one case without touching 6.5. (c) is listed because it is the simpler finished system, at the price of making every additive change a wait for upgrades; it is worth the owner's look only if 6.5 is open to revisiting.

## 4. A directory and statuses older than the bucket's contents

**Answered (owner, 2026-11-27).** (b), with the restore of (a) for statuses that are behind. The owner's principle: each device is the authority on its own status, except for retirement by another device. Follow-up, answered the same day: readers believe the bucket about other devices and show a notice when a retirement seems undone; a device's knowledge of its own retirement is final; a retired device re-uploads its own segments up to its retired head that the bucket lacks before stopping (decision log, 5.2). The text below is kept as asked.

Finding 3 (sync and storage 3). Engine rule.

**Background.** Discovery reads the directory object `devices/v1/directory` and each listed device's status; `devices/v1/` is listed "only to rebuild a missing or junk directory" (D1). A backup may be "a copy of the remote", and oplog-v2 section 1.10 has it copied back with a tool that overwrites and deletes nothing. The directory and the statuses are the only objects overwritten in place, so such a copy puts their old versions back while newer segments and statuses stay. A restore writes statuses "whose statuses were lost" (D10).

**The problem.** Example: the iPad joined in June and died in September. A backup from May is copied back. The directory is now May's: valid, and without the iPad. The iPad's status and segments are intact, so nothing is "lost" in D10's sense and nothing is "missing or junk" in D1's. Devices that had applied the iPad's operations keep them; every new device and every rebuild from the remote never reads them. The same copy puts older statuses back: a device retired in August looks live again and holds back `ge blob gc`, and heads fall back. Live devices repair their own entries (oplog-v2 section 1.15: an engine whose own directory entry is missing adds it, and a 412 with a lower head runs the lost-operations check). Dead and retired ids have nobody to repair them. A credential holder can do the same on purpose.

What the drafts already cover: a head that fell back is raised by a later restore if compaction-v2 question 1 is answered (b), and that question now names this case. A copy that mirrors deletions is encryption-v2 question 10. Not covered: an id missing from a valid directory, and a retirement undone.

**Options.**

- **(a) As decided, plus documentation:** a copy-back must be followed by `ge sync restore` on a device with a complete log, and D10's "lost" is read as "lost, or behind what the restorer knows": the restore adds directory entries for every id in its `device` table, sets `retired` again where its table records a retirement, and raises heads (compaction-v2 question 1 (b)). Lasting: the restore's rule is wider by one clause; correctness after a copy-back depends on the owner remembering the restore. Effort: small. Runtime: none.
- **(b) The directory is an index of the statuses.** Any engine that has reason to distrust or to complete it lists `devices/v1/` and adds the ids it finds: a joining device, a rebuild from the remote, a restore, and the occasional format check that already lists `devices/`. An engine also adds any id its own `device` table knows and the directory lacks, which generalises the draft's rule for its own entry. Statuses that are behind (heads, retirements) are repaired by a restore as in (a). Lasting: one statement ("the statuses are the truth; the directory is their index") in place of "listed only when missing or junk" and the own-entry special case. Effort: small. Runtime: one listing request per 1,000 device ids on those rare occasions.
- **(c) Every engine also writes back what it knows of other devices' statuses** (a recorded retirement, a higher head). Lasting: every engine becomes a writer of every status. Not safe for heads: an engine that does not hold the operations would announce what the bucket may lack, which is finding 1 again.

**Recommendation: (b), with the restore of (a) for statuses.** A new device then finds every id by itself, even when the copy-back was never followed by a restore, and the rule is shorter than the one it replaces. Heads and retirements still need a device that holds the operations and the records, which is what a restore is. Depends on compaction-v2 question 1 for the heads.

**Not checked:** how a reader that had recorded a device as retired should treat a status that now says it is live. Under the recommendation it keeps its record until a restore sets the status again; the drafts say heads never decrease for a reader (encryption-v2, Encryption), and the same sentence for `retired` would settle it.

# Before the owner's migration

## 5. Membership after the migration: one label or two, and what readers count

**Answered (owner, 2026-11-27).** (d): `""` edges out of tag and list nodes move to the member label at the import; every writer writes it; readers count only it. The description and name defect is accepted for now. More `""` edges may be migrated selectively later; if restricting membership proves annoying, readers may count other labels again (b), since named edges can also mean containment, as file names do in a directory. The text below is kept as asked.

Finding 20 (labels and types 7, narrowed by its second pass of 2026-11-17, which read the code). Written by the migration.

**Background.** Tag membership is today an edge labelled `""`. Under labels as nodes the member relation gets a system label, spelled `.`, "distinct from the text `""`". The migration moves `favorites`, `worse` and `description` edges onto their system labels, but "no `""` edge is migrated: existing ones stay, and new tags use the tag system label" (owner, 2026-10-27). `.` matches only the member label (label-types-v2 2.4 as answered). The owner's graph has 60,294 `""` memberships.

**What the code does today** (from the review's second pass; `fetchTags` and the parser were re-read for this file, the Swift code was not). Every reader counts membership under any label, not under `""`: the CLI's `fetchTags` resolves `~*/…/~*/tags` (`cli/src/Models/Augmentation/Tags.hs`), the app takes every incoming edge from a child of `tags`, and a list's members are every outgoing edge of the list node. The app's removal from a list removes every edge from the list nodes to the child, whatever its label. Both app writers (`addTag`, `set`) write `""`, each as an explicit add.

**The problem.** Reading and the app's removal therefore survive two membership labels unchanged, and the finding is narrower than first written. Three things stay open, and one defect comes with them.

- *Which label the writers use.* The decision moves the CLI's `tag` to the member label. Unless the app's two writers move with it, the app goes on producing `""` memberships for good. The open item "the app's list membership writes" asks this for lists only.
- *The duplicate edge.* `tag #t x`, or the app's tag or favorite action, on an `x` that is already a member through `""` adds a second edge (explicit re-adds always add), so `ls` of the tag lists `x` under two labels.
- *`.` in queries.* `x/.` misses every old membership, so one query gives different answers for old and new tags.
- *Reading any label.* Because readers count every edge out of a tag node, a `description` or name edge on a tag node makes its target read as tagged. That holds today for `description`, and labels as nodes add name edges. types-extensions Q11 asks the same question for type nodes (it recommends reading types as tag membership is read), so the two should get one answer. Readers can be narrowed to the member label only if no old `""` membership is left.

**Options.**

- **(a) Move `""` memberships onto the member label at the import; every writer writes the member label; readers count only it.** This reverses the recorded "no `""` edge is migrated". Lasting: one membership label, one reading rule ("an edge labelled by the member label"), and no edge out of a tag node counts by accident. Effort: one more mapping in the import beside the three that exist; the app's two writers and the readers in both implementations change label. Runtime: none; the import is the one moment that costs no modification times and has a single writer.
- **(b) Keep both labels, move every writer to the member label, and leave readers on any label.** Lasting: two membership labels for as long as the graph lives; `.` either misses old memberships or gets a rule that it also matches `""` out of tag and list nodes; the duplicate edge is accepted or each writer first looks for a `""` membership; the description defect stays. Effort: small in writers, more if `.` is widened.
- **(c) As (b), with readers narrowed to exactly the member label and `""`.** Lasting: as (b) without the defect, with a second label named in every reader.
- **(d) As (a), but only for `""` edges out of tag nodes and list nodes,** leaving any other `""` edge plain. Lasting: as (a), and a plain `""` for whatever else used it. Effort: the import must tell tag nodes and list nodes apart.

**Recommendation: (a),** or (d) if a count shows `""` edges that are not memberships. Only with the old memberships moved can readers stop counting every label, which is what removes the defect; under (b) and (c) the mixed state is permanent and each reader and query carries it. Not measured here: how many `""` edges of the owner's graph leave something other than a tag node or a favorites/worse list node; the log's figure calls all 60,294 tag memberships. Node-file graphs keep writing `""` (Q5), which (a) maps at import like the rest.

## 6. `@import-urls`: scheme nodes, twin domain nodes, changed content

**Answered (owner, 2026-11-27).** As recommended: a fixed id for the scheme node; twin domain nodes handled as plain-label twins; a changed download adds an edge and keeps the old node. The text below is kept as asked.

Finding 23 (data model 6). The scheme node's id is written by the migration; the rest is policy.

**Background.** The decided shape is `@import-urls -https-> H -<domain>-> D -<rest of the URL>-> node`, with "one node per domain" and one node labelled `https` for http and https URLs. New nodes get random ids. By U3 a URL in a new session is downloaded again.

**The problem.** Three things an implementer must guess.

- Two devices that each import the first URL of a domain create two domain nodes. "One node per domain" then does not hold, and a writer needs a rule for which receives the next URL. The same holds for `H` unless its id is fixed.
- A URL downloaded again whose content changed gives a new node (no node has that hash). Whether `D -rest->` then leads to both nodes or moves to the new one is not stated. Today's `importUrl` adds a second edge.
- Folding http into `https` is recorded as accepted; for the 461 http-only URLs, "tries https first" can fetch other content. Noted, not asked again.

**Options and recommendations, part by part.**

- **The scheme node.** (a) A fixed id, counted among the system nodes, one per scheme the program knows. (b) A random id, with twins handled as for domains. Lasting: (a) one table entry per scheme; (b) one more place where twins arise. **Recommendation: (a).** There is one such node, every device needs it, and the migration writes it, so its id should not depend on which device imported first.
- **Twin domain nodes.** (a) Read all of them (a path through `@import-urls/https/<domain>` already does), write to the smallest id, fold by hand with `mg`: the rule plain-label twins have. (b) Derive the domain node's id from the domain. (c) Fold automatically. Lasting: (a) reuses a decided rule; (b) brings in ids derived from text, which the log records as disliked (R1); (c) is a writer of merges nobody asked for. **Recommendation: (a).**
- **A re-download with other content.** (a) Add an edge to the new node and keep the old, as today: the URL names every content it ever served. (b) Move the edge to the new node. (c) Set the old node's data to the new content. Lasting: (a) nothing new, and a page that changes at every download gains a node per session; (b) the old node can be left with no incoming edge; (c) makes a node mean "the resource" where the reuse by hash makes it mean "the content". **Recommendation: (a).**

## 7. Which nodes an import may reuse by hash

**Tentative (owner, 2026-11-27).** (d): reuse only a node with the same hash and a matching media type. To bring back once the types-extensions questions (Q3 to Q5 especially) are answered. The text below is kept as asked.

Finding 7 (labels and types 1, data model 2). Policy; option (d) depends on what the migration writes.

**Background.** An import used to find an earlier import of the same file through `@file-hashes`, which held only imported nodes (`importData`, `cli/src/Graph/Import/ByteString.hs`). With `@file-hashes` gone, "an import reuses an existing node whose current data has the same hash, found through the data table's hash index". Under labels as nodes that index holds every plain label's text, every name node and every hand-written note, and typed label text is matched through the same index. types-extensions 2.2 repeats the rule without an exclusion.

**The problem.** The graph has the plain label `TODO` (node `P`). `:i dir` imports `note.txt` containing exactly `TODO`. The import finds `P` and links `dir -note.txt-> P`. A later `vi` of the note renames every edge labelled `TODO`. The realistic triggers are empty and tiny files: the empty-text label exists after the migration if `""` edges stay (question 5). Also unstated: which node wins when several have the hash, what "current data" means on a conflicted node, and what node-file graphs do, which have no hash index.

**Options.**

- **(a) As decided:** any node with that hash. Lasting: nothing. The fusions above are accepted.
- **(b) Exclude by kind:** not a plain label, a name node, a system node, a stub or a conflicted node. Lasting: a list that grows with every new kind of node whose data is text for the graph's own use (descriptions, tag names). An unrelated small note still fuses.
- **(c) Reuse only data above the inline limit (1 KiB).** Smaller files always get a new node. Lasting: one clause tied to a constant that exists; no list of kinds. Label texts, names and descriptions are at most 1 KiB almost without exception (no label of the owner's graph is longer). Runtime: small files imported twice are two nodes; their content is inline, so nothing is stored twice in the blob store, and 1,915 of the owner's 25,464 data files are that small.
- **(d) Reuse only nodes that carry a media type** (types-extensions: only imports write types, and label texts are never typed). Lasting: one rule, but it ties this decision to open questions of types-extensions (Q3 to Q5) and to the migration typing every data node; a type removed by hand makes the next import a duplicate.
- **(e) No reuse by content:** a URL import reuses the node its own `@import-urls` edge leads to when the hash matches, and every other import makes a new node. Lasting: one concept fewer. Runtime: importing a directory twice doubles its nodes, where today it changes nothing (the test `importing data again leaves the graph unchanged`).

For every option but (a): among several eligible nodes the smallest id wins, as for plain-label twins; a conflicted node is never reused; node-file graphs keep `@file-hashes` while they stay editable, as they keep the date tree (T9).

**Recommendation: (c).** It removes the label and name cases with a rule that needs no knowledge of kinds, and keeps deduplication where it saves anything. A note longer than 1 KiB that equals an imported file byte for byte still fuses with it, which is the old behaviour's intent.

# Policy

## 8. Finding nodes that survived a deletion

Findings 6 (data model 1) and 22 (data model 5). Policy.

**Background.** 2.1: "Deleting data, or the node, while another device edits it is a conflict." The `deleted node kept` notice (item (6), owner 2026-11-03) is added after applying an operation to a node that has a deletion and a content among its current versions and no live incoming edge. It lives in `sync_state.notices`, which keeps the latest 50 and is emptied by one dismiss. Both conflicts drafts write the deletion version only when the node has data (conflicts-opus 1.3, conflicts-fable 1.4).

**The problem.** Three ways an edit ends up hidden.

- *A node without data.* Device 1 runs `rmnf n` on a node made by `mk` and never filled. Device 2 concurrently saves text into it with `vi`. After sync `n` exists (it has data), has no edges, is not conflicted (one content, no deletion), and gets no notice. 2.1 promised a conflict.
- *An edge out of the deleted node.* Device 2 instead adds a child `n -x-> m`. Add wins, `n` survives without an incoming edge, and the new subtree is unreachable, with no notice.
- *The notice itself.* It is made by the act of applying, not from state. A device that starts from a snapshot never applies the operation and never gets it; a replay gets every notice again, dismissed or not; the 51st pushes out the first; each device dismisses separately. Yet it is the only pointer to such a node, since no command lists conflicted nodes.

**Options.**

- **(a) As decided.** Lasting: nothing new. The first two cases stay hidden.
- **(b) A deletion always leaves a mark, and the notice becomes a query.** Deleting a node writes a deletion version even when the node has no data. The set of nodes to show is then a predicate over state: the node exists, a deletion is among its current versions, and it has no live incoming edge. `ge sync status` and the app list those nodes while the predicate holds; nothing is stored and nothing is dismissed. Linking the node, writing its data or deleting it again takes it off the list. It covers the three cases above and the label of question 9, it is the same on every device, snapshots carry it (they hold data versions, deletions included), and replays cannot repeat it. It also makes the first case the conflict 2.1 describes. Lasting: one writer rule and one query, in place of the notice kind, its cap, its dismissal and the "after applying" check (and groups-v2 Part 8 item 5, which asks that the check run per change). Effort: small; the query needs an index it mostly has. Runtime: one set-data action per deleted node without data (about 40 bytes) and one row kept per deleted node, where today only nodes with data keep one.
- **(c) Keep the notice and widen its condition** to "a node an applied removal touched still exists and has no live incoming edge", with rules for snapshot loads and replays. Lasting: the notice, its cap, and two more rules. It still differs between devices.

**Recommendation: (b).** It replaces a per-device record with a property of the graph. It interacts with the open question on lone deletion versions (conflicts-opus question 13: keep them in version 1, drop them later): under (b) the lone deletion is the mark, so dropping it later must wait, as that question already proposes, until no concurrent edit can still arrive.

## 9. `rmnf` of a label against a concurrent use

Finding 9 (labels and types 4, data model 4). Policy.

**Background.** `rmnf` of a label node removes the edges it labels (question 4, 2026-10-29). A use of an existing plain label writes only the edge; writes that make sure a fact exists stay quiet.

**The problem.** Device A runs `rmnf` on plain label `P` ("foo"). Device B concurrently runs `mk x/foo`, which writes only `x -P-> y`. After sync the edge survives, `P` exists as its label, and `P` has neither its membership edge nor its text: the edge shows as `x -*@P-> y`, a nameless semantic label. The text B typed is only in history. `mg` has a trail for this (`merged-into`); `rmnf` has none. The v2 drafts described the outcome without a ruling; the accepted weak spots (owner, 2026-11-01) cover edges of a removed node, not edges it labels. It needs a deliberate `rmnf` of a label that another device is using at that moment.

**Options.**

- **(a) Accept it and record it** among the accepted weak spots. Lasting: nothing. Under question 8 (b), `P` has a deletion version and still exists, so a variant of that query (a deletion among its versions and still used as a label) points to it, and the text is in the log on full-log devices.
- **(b) Every use of a plain label is an explicit add of its membership edge and a write of its text.** Lasting: the "ensure writes stay quiet" rule gains an exception. Runtime: two more actions for each construction, on a graph with 180,445 labelled edges.
- **(c) `rmnf` of a plain label removes its uses and leaves the label,** its text and membership intact. Lasting: plain label nodes can then never be deleted, which fits "unused plain label nodes: keep them for now" but makes it permanent. It does not help a semantic label's name.

**Recommendation: (a).** It is rare and visible, and both repairs cost every ordinary write or a deletion that no longer deletes.

## 10. What bytes count as a label's text when it is edited by hand

Finding 8 (labels and types 3, data model 3). Policy.

**Background.** A plain label's text is its node's data, a typed text is matched by the BLAKE3 hash of its NFC bytes, and 1.2 has every writer convert label text to NFC. "A plain label's text can be edited by hand" (owner, 2026-10-30) with `vi`, which is also the only way to rename a semantic label (editing its name node).

**The problem.** Data commands know nothing of labels. `vi` on a SQLite graph writes the file the editor left, byte for byte (`editingCopyOfData`, `cli/src/Graph/Command.hs`), and vim adds a final newline to a file that lacks one (the data-model review ran it: `foo` becomes `foo\n`). So the first hand edit of a label's text, with the default editor, gives a label that no typed text finds, and the next typed use of the intended text makes a twin. Other routes to the same state: text saved in NFD; `swd` with an image; data from another writer; a node whose data was written before it became a label. labels-fable-v3 2.4 says of the newline that it "is another text".

**Options.**

- **(a) A rule in `vi`, with no knowledge of labels:** `vi` writes back without the editor's final newline unless the data had one before the edit. Plus one reader rule for label data that is not valid label text (not UTF-8, or not NFC): it is shown escaped and by id (`*@N`), and matches no typed text, as the labels v2 drafts had it. Lasting: one command rule that is right for every node, and one reader rule that is needed under every option. Effort: small. Runtime: none.
- **(b) Normalise in the data layer:** a data write to a node that is a label at that moment is converted to NFC and loses one final newline. Lasting: every writer in both implementations asks "is this node a label" on every data write; a node that becomes a label afterwards is not covered, so the reader rule is still needed.
- **(c) Refuse** data writes to a label node that are not valid label text. Lasting: the same check as (b); with vim every save is refused unless (a)'s rule is added too.
- **(d) A dedicated command for label text,** with `vi` refused on label nodes. This reverses the 2026-10-30 answer and the decision that there is no `label rename`.

**Recommendation: (a).** The newline is an artefact of the editor, not of labels, and removing it where it arises needs no new concept. The owner is asked to confirm the reader rule either way, since the log dropped it.

**Two smaller points of the same finding,** each needing only a yes. NFC of text holding code points that one implementation's Unicode tables do not yet assign can differ between the Swift and Haskell libraries: recommended to accept, since such text is typed on a system that knows it. And the rest of a URL is a label text under `@import-urls`, so a URL with raw non-NFC characters would be stored changed: recommended to accept after a count at the migration (not measured here), since such URLs are normally percent-encoded.

## 11. Editing the hard-coded plain labels of the hierarchy

Finding 21 (labels and types 8). Policy.

**Background.** The system node hierarchy uses plain labels with hard-coded ids. System labels are typed through index entries keyed by such plain labels, which every program ensures when it opens a graph. A plain label's text can be edited by hand.

**The problem.** `vi` on the plain label that spells `description` renames how the system label is typed on every device, and every hierarchy edge using it. The log does not say whether the ensure write ensures the node, or the node with the table's text; two program versions whose tables differ would then each write their text, a data conflict nobody asked for. And once the table's text and the key differ, `ge` prints a spelling (`text@N`) that it refuses to read back.

**Options.**

- **(a) Refuse data writes to hard-coded system nodes** in `ge` and the app, as writes under `@plain-labels` are refused; an ensure write creates the node, its membership and its text only where the node has no current version, and never overwrites; the text of a hard-coded id never changes between program versions (a new text is a new id). Lasting: one refusal and one convention. Effort: small.
- **(b) Allow edits; the ensure write restores the table's text.** Lasting: a write on open that can conflict across program versions.
- **(c) Allow edits and restore nothing.** Lasting: nothing; a user can make a system label untypeable.

**Recommendation: (a).** Data from another writer that breaks the convention shows as an ordinary conflict.

**A related gap, from the review's wording items (second pass).** "Migration" creates one plain label node per distinct text with random ids, and "The hierarchy" gives the plain labels of the hierarchy's texts hard-coded ids. Neither says that an imported edge whose text is a hierarchy text (`tags`, `origin`) uses the hard-coded node. If it does not, each such text has a twin from the first day, and "the first in code point order" then chooses between a system node and a random one. Recommended, as part of (a): the import and every later construction use the hard-coded node for its text. This is written by the migration.

## 12. `retire --force` when the bucket cannot be reached

Finding 12 (sync and storage 8). Policy.

**Background.** D5 (owner, 2026-11-04): retiring the device itself uploads everything first; "`--force` retires it without uploading", its unsent changes staying in its database for a later `rejoin`. A device that is neither syncing nor retired holds back blob collection and trimming.

**The problem.** The usual reason an upload cannot run is no network or no credential, and then the retired status cannot be written either. If the device is then retired only locally, the bucket shows its id live for good; a later `rejoin` takes a new id and leaves the old one live.

**Options.**

- **(a) `--force` skips the upload, never the status write.** Without the bucket it refuses, naming `ge sync pause` and retiring the device from another device (5.2). Lasting: "retired" always means the status says so. Effort: none beyond the message.
- **(b) A pending retirement:** recorded locally, written by the engine when it next reaches the bucket, and before anything else by a `rejoin`. Lasting: one more local state and its recovery.
- **(c) Local only.** Lasting: an id that is retired on one device and live everywhere else.

**Recommendation: (a).** `--force` then serves the case it suits, an upload that is blocked or too large while the bucket is reachable.

## 13. Operations handed on before they are durable

Finding 13 (sync and storage 9), the part no draft covers. Policy.

**Background.** The database runs with `synchronous = NORMAL`, so a commit can roll back after a power loss. The spec makes operations durable (`synchronous = FULL`, `fullfsync`) at each cut before upload, because a seq reused for another operation is fatal once another device has the first. Since 2026-11-04 two more paths hand operations to another holder: a copy of a local graph, which keeps the old id's operations as shared history, and `ge log export`.

**The problem.** A copy or an export is made; the original then loses power and rolls back its newest operations; it writes other operations under those seqs. A later union or restore meets two operations under one `(device, seq)`: `copy diverged`. oplog-v2 section 1.7 names the copy case. An export of a synced graph is safe as drafted, since it stops at `uploaded_seq`; an export of a local graph is not.

**Options.**

- **(a) Accept both;** `copy diverged` and groups-v2 question 8 handle the outcome. Lasting: nothing.
- **(b) An export commits durably before it reads** (one small transaction with `FULL` and `fullfsync`). A file copy cannot do this, so the copy case stays with `copy diverged`. Lasting: one line in the export. Runtime: one flush per export.
- **(c) Local graphs commit every write durably.** Lasting: one setting. Runtime: a full flush on every `ge` command that writes.

**Recommendation: (b).** It closes the path the program controls at no lasting cost. The rest of finding 13 is already asked: whose operation is "the first" (groups-v2 question 8, oplog-v2 question 8) and the copy detected before a switched graph's log is announced (oplog-v2 question 13).

## 14. Blobs above the provider's single-request limit

Finding 14 (sync and storage 10). Policy.

**Background.** 6.2 (owner, 2026-11-04): no chunking in version 1, blobs are streamed, "an R2 single upload is limited to 5 GB". Streaming removes the memory limit, not the request limit, and padding and the envelope add about 3% at that size. 6.9 blocks a device's uploads behind an own blob it cannot upload.

**The problem.** The entry does not say what happens to a larger file. As decided it could be written locally and would then block every later upload of its device.

**Options.**

- **(a) Refuse at write time above a stated size,** with a readable error that keeps the code. 4 GiB of content fits under R2's 5 GiB with padding and envelope. Lasting: one constant in both writers. It can be lifted later without a format change, by (b) or by the chunked data 6.2 already leaves room for.
- **(b) Multipart upload in version 1.** Lasting: three or four more calls in each object-store backend (S3 multipart, Azure block lists), rules for leftover parts of an interrupted upload, and a different ETag shape. Effort: real. The stored object is the same, so older readers are unaffected.

**Recommendation: (a).** No file of the owner's graph is near the limit. Not re-checked here: Azure's single-request limit for Put Blob, which the review mentions without a figure.

## 15. Which full logs count for the "none keeps it" warning

Finding 15 (sync and storage 11). Policy.

**Background.** "Each device's status says whether it keeps the full log, and `ge sync status` and the app warn when none does." This warning is the only guard that "No escape hatch" names.

**Mostly covered by the draft.** oplog-v2 sections 1.4 and 1.15 make the status element three-valued (not kept, kept and backfilling, complete), have statuses written by restores omit it, warn when no device that is not retired publishes a complete log, and show each device's "last synced" date beside it. That answers the backfilling and restore-written cases. It is spec text awaiting adoption, not a numbered question, and the decision log's entry does not carry it.

**What remains.** A Mac with a complete log that died without being retired suppresses the warning for good. The draft's answer is to show the date and let the reader judge.

**Options.** (a) As drafted: no bound, dates shown. Lasting: nothing. (b) A complete log counts only if its status was written within a bound (say 30 days); otherwise the warning reads "the only full history is on <device>, last synced 94 days ago". Lasting: one constant. Effort: trivial.

**Recommendation: (b),** because the warning is the one guard and a silent device is the likely way to lose the last full log.

## 16. Ids a device used to hold

Finding 16 (sync and storage 12). Policy.

**Background.** A device takes a new identity when it is a copy, when it finds a newer-format segment under its id (5.5), and when it rejoins. Retirement is by hand only (5.3). A device that is neither syncing nor retired holds back `ge blob gc` and trimming.

**The problem.** When no second copy exists (a phone restored from a backup of a phone that is gone, a moved directory), the old id stays live in the bucket and never writes again. It holds back collection for good and costs a status read per discovery, and nothing tells the user that the "inactive" line is their own former id.

**Options.**

- **(a) Accept;** the user retires inactive ids by hand.
- **(b) The database remembers the ids it formerly held;** the device list marks them ("formerly this device") and the notice for a new identity offers to retire the old id. Lasting: one local list and one display rule.
- **(c) Retire the old id automatically** on taking a new identity. Wrong for a real copy: the original is alive, finds itself retired, and must be rejoined by hand under yet another id.

**Recommendation: (b).** Only the user knows whether the other holder of the id still exists. oplog-v2 question 2 (d) already retires the old id in the one case where the program can know it is safe.

## 17. Conditional writes that fail without a 412

Finding 11 (sync and storage 7). Policy; needs only a yes.

**Background.** Every status and directory write is conditional, and D10 and 5.2 speak only of 412. The review checked the providers' documentation: S3 can answer 409 to concurrent conditional writes and 404 when the object is gone; R2 answers 429 to concurrent writes of one key above about one a second.

**The problem.** An implementer who maps 409, 404 or 429 to the 412 path, or to success, gets the retirement race or the lost-status case wrong. The review judges that nothing of substance is to decide.

**Proposed text, to confirm.** 409, 429 and server errors are retried with backoff after reading the object again, and never count as "another writer won". A 404 on the device's own status is the lost-status case: the engine runs the checks for lost own operations and creates the status (oplog-v2 section 1.7 already does this at start). A directory write whose response was lost is repeated after reading the directory, since adding an id that is present changes nothing.

## 18. `split` on a node without a conflict, and the order of imported versions

Findings 24 (data model 7) and 27 (data model 10). Policy; no format impact.

**Background.** The log records, as item (5) confirmed by the owner on 2026-11-03: `split` gives every other version a new node with copies of every incident edge, the original keeps the oldest version unless one is named, and "`split` also works without a conflict, as the manual undo of a merge". The only written design (conflicts-opus 4.4) fails with `nothing-to-split` when there are fewer than two contents.

**The problem.** With one version there is no other version to give a node to, so the sentence has no defined meaning. As an undo of `mg a b` it cannot restore `a`'s id, which the stub holds. Also unstated: "the oldest version" when a version was imported, since T6 gives imported data an unknown time.

**Options.**

- **(a) Define it as a copy:** on a node without a conflict, `split` makes one new node with the same data (by hash, and inline per question 2) and copies of every incident edge. The user then removes from each node the edges that belong to the other, which is the manual undo. Lasting: one special case in `split`.
- **(b) Strike the sentence** until unmerge is designed; `split` needs two contents. Lasting: nothing.

**Recommendation: (a) if the owner still wants the manual undo, otherwise (b);** the log records the wish as the owner's, so it is the owner's to keep or drop. Under either: two devices that split one conflict concurrently leave each other version on two nodes, which is accepted as duplicated, not divergent; and versions are ordered by their operation's timestamp even when the import flag says that clock counts for no node's times, with a listing showing "imported" in place of the time.

## 19. Label types in the code: comparing labels, and the fetcher's contract

Findings 18 and 19 (labels and types 5 and 6). Policy; code only.

**Background.** Q1: the interface's label is `Label ()`. Q2 (owner, 2026-11-04): label details and node augmentations share one machinery; a fetcher is `Set NID -> Eff r (Map NID a)`, an `Applicative`, combined with `#|` into a `Bundled` "as today"; `labelsWith` fills a node's labels; a single-item call compatible with `getNodeWith` stays.

**Part A: a label with details inside an edge.** A label sits in `Set (Connect' n t)`, which needs `Ord` (and `Show` in DEBUG builds; `ValidTransition`, `cli/src/Models/Common.hs`). `Bundled` has `Eq` and `NFData` instances and no `Ord` or `Show` (`cli/src/Models/Augmentation/Bundled.hs`), and existing augmentations are not all `Ord`.

- (a) `Eq` and `Ord` of `Label a` compare the id only. Lasting: an equality that ignores a field, right within one read. Runtime: comparisons never look at details, which matters on the tag node's 60,294 edges.
- (b) Derived instances, with `Ord` and `Show` on `Bundled` and on every label detail. Lasting: node fetchers without `Ord` cannot be reused for labels; every comparison of two edges with one label compares the whole detail first.
- (c) Details beside the node, in a `Map NID a`, with edges keeping `Label ()`. Lasting: no instance question, but `labelsWith` no longer "fills a node's labels" as Q2 words it.

**Recommendation: (a).** It is the smallest change that makes Q1 and Q2 compose as answered.

**Part B: the fetcher's contract.** A bare function type cannot be an `Applicative`; today's `#|` applied to two set-based fetchers typechecks and yields a bundle of maps, not a map of bundles; and a fetcher that leaves out a key would silently drop that node's whole bundle.

- (a) A newtype whose result is total over the set asked for (a fetcher with nothing to say returns its default, or a `Maybe` inside the value); `<*>` combines by key; `#|` and `##` are redefined for it; the single-item call looks its one key up; a per-node fetcher is lifted by traversal and keeps its cost until rewritten.
- (b) Partial maps, where a missing key means no value. Lasting: every combinator and the single-item call must say what a missing key does.

**Recommendation: (a),** which the review reads as the intent, and which `LabelInfos` already promises.

## 20. How `ge` names a system node

Finding 40 (labels and types 10, second pass of 2026-11-17). Policy: syntax only, nothing in the format depends on it.

**Background.** The decided commands name system nodes by their hierarchy names: `mk @labels/author/@S` indexes a label, `ls @labels` lists the index, and finding the plain labels for a text is "the ordinary path `@plain-labels/foo`". "No special syntax for system labels" says system nodes "are referred to by the names they have in the system node hierarchy (the plain-labelled edges from its root), which `ge` uses", and indexing is recorded as "existing path forms and no new command".

**The problem.** No such spelling exists. After `@` the parser takes base62 characters and requires exactly twelve (`pFullNID`, `cli/src/Models/Path/Parse.hs`, read for this file); fewer is an incomplete id, kept for completion and otherwise a parse error; the only shorthand is `#t` for `tags`, and a bare `@` is the current node. So `@labels` is read as a six-character id prefix and refused, and `@plain-labels` stops at the hyphen. The spelling cannot simply be added: a hierarchy name made of letters and digits is a valid id prefix, and one of exactly twelve such characters would be a valid id. The spec audit records the mismatch (its code item 3) and labels-fable raised `@labels` as sugar; no answer took it up. Until it is decided, indexing a label is typed `mk @<12-character id of labels>/author/@S`, and the examples in the log, label-types-v2 and types-extensions cannot be typed.

**Options.**

- **(a) Notation only.** The log's `@name` stands for the node's id, and users type ids. Lasting: nothing in the parser; twelve-character ids in every indexing command and in every example a user copies.
- **(b) Names after `@`, with the name winning over an id prefix.** Lasting: a table of names in the parser, an exception in the id lexer (hyphens, and a rule that no name has exactly twelve base62 characters), and completion that must offer names and ids for one prefix. A hierarchy that is reorganized later, which the owner expects, changes or aliases the names.
- **(c) A separate sigil for system-node names** (some token that cannot start an id or a label). Lasting: one more sigil and the same table of names as (b), without the collision.
- **(d) One spelling for the hierarchy's root, and an ordinary path from it.** The hierarchy's edges are plain-labelled edges from its root to each system node, so with a token for the root, written `R` here, `R/labels/author/@S` is an existing path form and `#t` is the same idea already built for `tags`. Lasting: one token; no table of names in the parser, since the names are the hierarchy's own edges and follow it when it is reorganized. Effort: small. Runtime: one more step per such path. Which token is for the owner; it must not read as an id prefix, a label or the current node.

**Recommendation: (d).** It is the only option that makes the decided sentence true as written (system nodes are referred to by their names in the hierarchy) without teaching the parser any name. The log's `@labels` and `@plain-labels` then read as notation for `R/labels` and `R/plain-labels` until the token is chosen. Not checked: whether a path through the hierarchy can be ambiguous once the hierarchy's plain labels have twins (question 11's related gap), and what the app needs, which has no path language yet.

# Already covered by an open question

Findings 1, 2 and 10, and the question of whose operation is "the first" in finding 13, were answered on 2026-11-29. The answers are in Part 1 of the decision log, under The operation log as the definitive copy and Devices and discovery.

- **Finding 1 (sync and storage 1): D10's 412 rule announces operations no segment holds.** Real against D10 as worded. oplog-v2 section 1.15 now runs the checks for lost own operations before the status is written again, section 1.7 orders the re-upload before the status write, and oplog-v2 question 2 asks what a device does that no longer holds the operations (recommends (d), a new identity), with question 12 for a hole no log can fill. Nothing to add; the fix depends on compaction-v2 question 1 (b).
- **Finding 2 (sync and storage 2): D10 with D8.** compaction-v2 question 1. The finding adds only that D8 and D10 stand in Part 1 unmarked.
- **Finding 4, in part:** the digest's input is compaction-v2 question 9 (part 1), and validity under redaction is groups-v2 question 7. Question 1 above asks the rest and suggests one answer for all three.
- **Finding 5, in part:** groups-v2 question 10 (writers validate at commit) is the guard the draft names; question 3 above asks what happens when it fails.
- **Finding 10 (sync and storage 6): a union-written status is retired, yet D10 has the device rewrite it.** oplog-v2 question 8 covers which ids a union retires and the merging device's own id. devices.md section 4 already orders the 412 cases with "it is retired: the device is retired" first, so "rewrites" applies only to a status that is not retired; the finding adds that D10's sentence in the log should say so.
- **Finding 13, the older parts:** whose operation is "the first" is groups-v2 question 8 and oplog-v2 Part 5 item 3; the whole log renumbered for a copy detected before the first announcement is oplog-v2 question 13. Question 13 above asks only the durability part.
- **Finding 15, mostly:** see question 15.
- **Finding 26 (data model 9): the `mg` add-node rests on T10.** T10 is already listed under "Assumed, awaiting confirmation". The finding adds what a yes implies: the earlier creation time is permanent on the survivor (a `split` or unmerge cannot take it back, since creation is the earliest add-node time); the add-node's tag is one more tag every later `rmnf` of the survivor lists; and when the merged node's creation time is unknown, presumably nothing is written. If T10 is answered no, the add-node entry goes with it.

# Not real as the drafts stand

- **Finding 29 (data model 10, last point): a kept operation's add comes back because its tombstone was pruned.** The decision log's 5.3 says pruning is allowed "once the local version vector covers a tag", and taken alone that would let a pending operation's add return at its re-application. compaction-v2 (Tombstones) states the sweep with the exception: a tombstone is kept while its operation is pending re-application or is an own operation not yet announced, and Starting from a snapshot stops rows the snapshot covers from being pending. Worked through with the review's case (a partly decoded operation's known add, removed later, tombstone covered): the sweep's `NOT EXISTS` clause keeps the tombstone until the row is re-applied. So the hazard exists only in 5.3's short wording, which the log can fix by pointing to the sweep; compaction-v2 question 8 already asks whether pruning is built in version 1.

# Not resolved here

- Nothing was run. The claims about vim's newline and about provider status codes are the reviews'; the code facts cited (`importData`, `editingCopyOfData`, `Bundled`'s instances, `ValidTransition`, the spec's action table and durability paragraph) were read for this file.
- Question 1's writer condition was worked through by hand for add-edge, remove-edge and set-data. It was not modelled, and the import flag's effect on the times clause was only reasoned about.
- Question 4 does not say what a reader does with a status that stops saying `retired`; the drafts state "never decreases" for heads only.
- Question 5 rests on the review's reading of the app's Swift code, which was not re-read here; it also needs a count of `""` edges that are not memberships, and question 10 a count of URL labels that are not NFC; both are on the owner's node-file graph, which this work did not read.
- Azure's single-request limit (question 14) was not checked.

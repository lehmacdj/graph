# Storage and sync verification

The [specification](storage-sync-next.md) owns the rules. This tracker records evidence and outstanding work. The first checks target the design at `7a465e129`. A proof covers only its definitions and assumptions. Neither model checks the Haskell or Swift implementation.

## Snapshot recovery

**Counterexample** to a proposed guarantee. Once a full-log reader has received an announced operation, its bytes should remain recoverable from that reader or the bucket through a snapshot rebuild, even if the bucket loses segments.

[SnapshotRecovery.tla](../verification/tla/SnapshotRecovery.tla) models one writer with four announced operations in separate segments, one full-log reader, and no other surviving copy. The status and a newer snapshot through 4 survive. The reader joined earlier from a snapshot through 1 and still lacks operation 1, so [rebuild source selection](storage-sync-next/rebuilding-and-recovery.md#rebuilding) permits a snapshot rebuild.

TLC found this execution of the [current rule](storage-sync-next/compaction-and-snapshots.md#starting-from-a-snapshot) in five transitions.

1. The bucket loses segment 2.
2. Discovery receives 3 and [defers it behind the gap](storage-sync-next/writing-and-applying-changes.md#receiving).
3. The bucket loses segment 3.
4. The user starts a rebuild before backfill completes. The reader clears the vector and keeps the deferred bytes.
5. Loading the snapshot advances the vector to 4 and discards 3. The state includes its effect. Backfill can never retrieve its bytes.

**Candidate only.** Moving covered deferred rows into history in the final transaction preserved availability and disjointness of the two tables in all 676 distinct states TLC explored. This saves 3. It cannot recover 2. See [the open decision](storage-sync-next/open-questions.md#snapshot-deferred-history).

The model tracks operation IDs as bytes under an assumption of one immutable payload per ID. It allows arbitrary segment loss, ordered discovery across gaps, backfill and rebuild. It collapses the load to clearing and finishing, with a fixed newest snapshot. It omits divergent copies, partial coverage of deferred rows, repairs, key loss, local disk loss and progress guarantees. The gap cannot heal in this model. Deadlock checking is off because losing all segments can leave no work possible.

## Rebuilding twice

**Two counterexamples at `1d4d44aa`.** With no new information, can a [remote rebuild followed by local replay](storage-sync-next/rebuilding-and-recovery.md#rebuilding) change the graph or leave maintenance unable to finish? The specification explicitly uses local rows to fill missing *own* operations. It says to keep other writers' rows but leaves their use unclear. [RebuildReplay.tla](../verification/tla/RebuildReplay.tla) tests both readings.

Take another writer whose head is still 4 after all four segments disappear. Each operation adds a separate fact. The reader keeps a full log. A remote rebuild without fallback applies nothing and clears maintenance. Its new vector covers nothing, so the [completeness test](storage-sync-next/compaction-and-snapshots.md#backfill) allows local replay in both cases below.

| Rows retained before the remote rebuild | Result of the next local rebuild |
|---|---|
| 1–4 | Replay restores all four facts without any new input. |
| 2–4, after joining from a snapshot through 1 before backfill | No legal first step applies 2. Waiting for 1 cannot complete an offline replay of every row. |

The proposed checks are stability on completion (`Stable`) and the existence of a legal next step while replaying (`CanFinish`). The second checks for a stuck state, without promising eventual scheduling. TLC reproduced both failures. Testing [fallback to retained rows](storage-sync-next/open-questions.md#rebuild-retained-operations) alone still leaves the second failure. Testing [stopping at a gap](storage-sync-next/open-questions.md#replay-past-gap) alone still leaves the first.

**Candidate only.** Catch up using both sources through the head, keeping the remote's precedence where applicable. Replay only the contiguous prefix locally and keep rows beyond it. Both checks passed across 950 distinct states from 80 initial states. The model varies the lost segments, the suffix held before backfill and the snapshot base (0 for no snapshot). Each operation has one immutable meaning. It excludes concurrent writes, crashes, changing heads, pre-existing deferred rows, upgrades, invalid operations and clock deferrals.

**Proved in Lean** for arbitrary finite heads under those restrictions. [Prefix.lean](../verification/lean/Prefix.lean) proves that if catch-up stops only at the head or a gap in both sources, and the snapshot prefix is stored, then local replay ends at exactly the same seq. Retrying rows from that fetch cannot advance it. The proof assumes the final log contains the retained and applied rows and both passes use the same head. It establishes prefix equality, leaving byte identity and the correctness of snapshot contents as separate obligations.

## Copy marker and late announcements

**Counterexample at `f86e1935`.** [CopyMarker.tla](../verification/tla/CopyMarker.tla) checks whether a single durable add can reappear after a reader removes it, with no second user edit adding it. TLC reproduced the [marker problem](storage-sync-next/open-questions.md#marker-renumbers-announced), including a backup taken after the original announced the add but before recording success.

The more revealing trace starts with the original offline. The copy checks the bucket before renumbering. To test whether a second check would help, the `check` configuration explores only publications where the original segment is still absent at that instant.

1. Back up A with its add at seq 41 pending and recorded announcement through 40.
2. B opens the backup. No segment holds A:41. B renumbers the add to B:1 and publishes it while A is still offline.
3. A uploads and announces A:41. B left A's status alone, so there is no competing status write.
4. A reader discovers A:41 first, removes the edge, then discovers B:1. Its removal killed only A's tag. The same user edit makes the edge visible again.

This failure needs neither stale reads nor two different operations at the same ID. It is compatible with every reader eventually agreeing on the resurrected edge. Even the [tag pruning proof](#merge-semantics) can hold because B creates a different tag.

The `hold` control never publishes the inherited add under a second ID. It passed the safety check in 23 states but can wait forever if A never uploads. This is a control for the single-add model, not a recovery protocol. The model omits edits after copying, remote loss, renumbering references, mismatched payloads and progress.

## Progress when the original stays offline

**Proved in Lean at `4d60902f` for decisions based only on silence.** [Silence.lean](../verification/lean/Silence.lean) takes any deterministic policy whose input is the history of observations of the original segment, present or absent. If the copy eventually publishes the inherited add under a fresh tag when A never returns, take the first such publication and let A publish one step later. The observations through the decision are identical. Both tags then exist. Removing just one leaves the other live. No choice of timeout avoids this outcome.

This argument assumes the original remains able to publish and publication is permanent. It leaves open preserving the original tag, preventing the original from publishing, or obtaining independent evidence.

**A bounded alternative.** [InheritedPrefix.tla](../verification/tla/InheritedPrefix.tla) tests a hypothetical user-requested recovery. B keeps A's first two operations with their original IDs, writes its own new edits under a fresh ID outside this model, and tries to publish A's prefix as history. A may have a third operation and may return at any point or never. The current [restore rule](storage-sync-next/devices-and-the-directory.md#statuses-that-restores-and-unions-write) assumes another device's operations were already announced. This experiment deliberately relaxes that premise for the inherited prefix.

| Configuration | Result |
|---|---|
| `absent` | Waiting for A fails eventual publication. An execution where A stays offline forever is fair. |
| `inherit` | Across 298 states, inherited bytes eventually become readable, a returning A eventually reaches head 3, every positive head has a segment ending there, and all visible segments agree at seq 2. |
| `reused` | If seq 2 differs, both checks can succeed before either upload. A uploads 1–3 and raises the head to 3. B then uploads 1–2. The conflicting bytes are already visible under head 3 **before B attempts a status write**. |

The positive result assumes identical operations throughout the overlapping prefix. Each uploader gets one possible interruption, including a lost reply. A continuously enabled engine step eventually runs. Only head increases change the status, the directory and status exist from the start, and objects cannot disappear. There is one segment per uploader. No key changes, retirement, out-of-order deliveries to readers or compaction are modeled.

The [durability barrier](storage-sync-next/local-database.md#durability) before A uploads does not establish that an earlier file copy contained only durable operations. If A rolled back a pending change and reused its seq, B has no proof of shared history. The positive model therefore gives no general permission to upload an arbitrary copied suffix.

## A missing operation behind a surviving snapshot

**Proved in Lean at `1a1d13ee`.** A check against the surviving [snapshot](storage-sync-next/compaction-and-snapshots.md#snapshots) can detect some disagreements but cannot authenticate an arbitrary missing part of the history. [LostRange.lean](../verification/lean/LostRange.lean) exhibits two histories for the same existing node. Each write is a separate segment with inline data, the same times and the same tag in both histories.

| Evidence | One possible history | Another possible history |
|---|---|---|
| Missing segment 1 | Writes red | Writes blue |
| Surviving segment 2 | Writes green, replacing tag 1 | Writes green, replacing tag 1 |
| Head and vector | 2 | 2 |
| Snapshot through 2 | Green at tag 2 | Green at tag 2 |
| Offered backup of seq 1 | Red | Red |

The first content is gone from the live versions and its tombstone is covered. All other snapshot fields coincide. The second write names a tag and carries no evidence of the replaced content. A restorer with only the evidence shown must make the same decision in both cases. Authorizing red whenever it reconstructs the snapshot would silently change history in the second case, even though the current graph stays green.

The proof assumes the surviving evidence contains no independent record of the first content and that a reused seq is possible. It does not apply to a source independently known to hold the original history. This is distinct from [a different current state after restoration](storage-sync-next/open-questions.md#divergence-over-lost-range).

## Merge semantics

**Proved in Lean** for [tag membership](../verification/lean/Tags.lean). Incremental replay of any finite list yields exactly the created tags minus all killed tags, with every kill recorded. Permuting changes preserves this result, including kills before adds and self-kills. Each input supplies its sets of created and killed tags. This assumes stable tag identities and leaves payloads and decoding outside the proof.

`snapshot_correct` proves that a prefix with covered tombstones removed followed by incremental replay agrees with interpreting the entire log, comparing live tags and tombstones outside the covered set. The suffix must never create a covered tag. It may kill one. Whether [identity changes](storage-sync-next/copies-and-device-identity.md#taking-a-new-identity) preserve that premise remains unchecked.

**Proved in Lean** for [node time accumulation](../verification/lean/Times.lean). For one node, folding optional contributions gives the earliest known creation and latest known modification in any order. An empty or entirely unknown input gives unknown. Extending a cached prefix agrees with replay. The proof assumes a consistent time ordering and takes clamping, import flags and which actions touch the node as inputs. It works for any choice of those rules that gives each operation fixed contributions.

## Work queue

| Order | Property to check | Next experiment |
|---|---|---|
| 1 | Rebuild and replay give the same graph | Extend the prefix result to clock deferrals, downgrades and changing heads. Check whether retained rows block backfill or restoration. |
| 2 | Readers agree on the operation at each announced ID | Check whether an inherited prefix can be certified before handoff, including rollback after a file copy and a later restore of old statuses. |
| 3 | Compaction preserves readable history | Combine stale heads and restores with the [deletion model](storage-sync-drafts/compaction-model/model.py). |
| 4 | Recovery preserves access to encrypted history | Separate interrupted rotation from loss of key records and test concurrent restorers. |
| 5 | Pending uploads eventually progress | Specify fairness, available keys and eventual network recovery before checking liveness. |
| 6 | Both stores agree with the models | Turn counterexamples into deterministic scenarios for the [implementation tests](storage-sync-next/implementation-plan.md#test-vectors-and-tests). |

When a relevant rule changes, rerun the check and record the revision, assumptions, result and any surviving counterexample here. Keep unresolved decisions in the specification.

## Reproduce

From the repository root, use Lean 4.32.2 and Java 17 with the [TLA+ 1.7.4 release](https://github.com/tlaplus/tlaplus/releases/tag/v1.7.4) jar (TLC 2.19, SHA-256 `936a262061c914694dfd669a543be24573c45d5aa0ff20a8b96b23d01e050e88`).

```sh
lean +v4.32.2 verification/lean/LostRange.lean
lean +v4.32.2 verification/lean/Prefix.lean
lean +v4.32.2 verification/lean/Silence.lean
lean +v4.32.2 verification/lean/Tags.lean
lean +v4.32.2 verification/lean/Times.lean
TLA2TOOLS=/absolute/path/to/tla2tools.jar bash verification/tla/check.sh
```

The runner requires each counterexample configuration to fail its named invariant or expected temporal check and each positive control or combined candidate to finish without violations. A successful run reproduces the defect. After a decision, keep the failing configuration as a regression example and label the adopted rule explicitly.

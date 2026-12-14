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

## Work queue

| Order | Property to check | Next experiment |
|---|---|---|
| 1 | Rebuild and replay give the same graph | Model retained rows above a gap, partial snapshots and a second local rebuild. Track the applied prefix separately from stored bytes. |
| 2 | Readers agree on the operation at each announced ID | Reproduce lost responses and restored copies from the [identity model](storage-sync-drafts/upload-identity-model/model.py). Check when renumbering invalidates the pruning premise. |
| 3 | Compaction preserves readable history | Combine stale heads and restores with the [deletion model](storage-sync-drafts/compaction-model/model.py). |
| 4 | Recovery preserves access to encrypted history | Separate interrupted rotation from loss of key records and test concurrent restorers. |
| 5 | Pending uploads eventually progress | Specify fairness, available keys and eventual network recovery before checking liveness. |
| 6 | Both stores agree with the models | Turn counterexamples into deterministic scenarios for the [implementation tests](storage-sync-next/implementation-plan.md#test-vectors-and-tests). |

When a relevant rule changes, rerun the check and record the revision, assumptions, result and any surviving counterexample here. Keep unresolved decisions in the specification.

## Reproduce

From the repository root, use Java 17 with the [TLA+ 1.7.4 release](https://github.com/tlaplus/tlaplus/releases/tag/v1.7.4) jar (TLC 2.19, SHA-256 `936a262061c914694dfd669a543be24573c45d5aa0ff20a8b96b23d01e050e88`).

```sh
TLA2TOOLS=/absolute/path/to/tla2tools.jar bash verification/tla/check.sh
```

The runner requires the current configuration to violate `HistoryAvailable` and the candidate to finish without violations. A successful run reproduces the defect. After a decision, keep the failing configuration as a regression example and label the adopted rule explicitly.

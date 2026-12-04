# Atomic groups and two histories: analysis behind the questions of 2026-12

This note holds the analysis behind the questions put to the owner on `operation-limit`, `change-timestamps`, `group-marker`, `group-wrong-last`, the replay of a broken run, and two histories of one device id. The specification ([storage-sync-next.md](../storage-sync-next.md)) states the rules; this note only explains the options. Paths are relative to `docs/`. The model is [groups-models/wrong_last.py](groups-models/wrong_last.py), and its output is [groups-models/output.txt](groups-models/output.txt) (the SUMMARY at its end).

An agent drafted the questions and the model, and a second agent checked every cited source and reran the model with the same results.

## A. Whether "continues" can be made safe by timestamps

Suppose `change-timestamps` is answered "one timestamp per change". Then every part of a change carries the same timestamp, and a device's successive changes have strictly increasing timestamps (Identifiers and clocks).

Under a "continues" marker, a reader could then add a rule: an operation that would start a change, and whose timestamp is not above that of the device's previous operation, is the rest of a broken change, and it applies as nothing. The parts after a damaged one carry its timestamp and are caught. A part that wrongly carries the mark is caught too, because the next change has a larger timestamp, so the mark is contradicted.

What this variant costs:

- a second validity rule, which reads across operations;
- trust in the timestamps of the operations around bad bytes;
- a dependence on `change-timestamps`. Under one timestamp per part, the variant doesn't exist.

## B. The model of a wrong last seq

**Setup.**

- One faulty writer, W, writes operations 1 to 13 in segments of 1 to 4 operations.
- Readers receive the segments in every order, interleaved with head raises and, where the scenario has an operation of a new kind, an upgrade. That is 60 to 2,520 orders per scenario.
- Rebuilds from the own log happen at every point of every order, in two variants. "op-only" follows Rebuilding and recovery as written: it replays the `op` rows, then retries `deferred` alone. "op+deferred" also reads `deferred` during the replay.
- Joiners start from the compacted remote (blocks of 4, every merged operation trimmed), with no snapshot and with every reachable reader state as a snapshot.
- The writer is checked as it wrote its changes, and again after it replays its own log.

**Scenarios.**

| | What W wrote |
|---|---|
| S1 | 8 and 9 carry `[8, 12]`, then ordinary changes 10 to 13; 10 removes 8's add |
| S2 | the same with `[8, 5000]` |
| S3 | a valid group (the control) |
| S4 | a damaged middle part, with the last seq right |
| S5 | as S1, but 10 is of a kind that old readers don't know |
| S6 | a part of a new kind inside a valid group |
| S7 | two parts with the same marker and different timestamps |

**Results**, for options a, b, c and d of `group-wrong-last`, and d2, which stops only when the operation that breaks the run is valid. Option d (stop and report) was proposed in conversation with the owner, not in a draft.

- Every reader agrees with every other: one final state per scenario and option, no change applied in part, and every joiner agrees.
- The writer differs from the readers under every option in S1, S2, S4, S5 and S7, because it applied its own change whole.

| | (a) | (b) | (c) | (d) | (d2) |
|---|---|---|---|---|---|
| S1 | 8 to 12 apply as nothing | 8 and 9 as nothing | as (a) | stuck before 8 | stuck before 8 |
| S2 | held at 7 until the head passes 5000 | as S1 | as (b) | stuck before 8 | stuck before 8 |
| S4 | 8 to 10 as nothing, then go on | as (a) | as (a) | stuck before 8 | as (a) |
| S7 | 8 and 9 as nothing, then go on | as (a) | as (a) | stuck before 8 | stuck before 8 |
| Writer after its own rebuild | agrees, except in S2, where its own version vector entry sticks below its last seq | agrees | agrees | refuses to rebuild | refuses to rebuild |
| Rebuild failures, op-only | 0 | 480 of 17,640 points in S5 | 0 | 0 | 0 |
| Rebuild failures, op+deferred | 0 | 0 | 0 | 0 | 0 |

A rebuild point that fails under op-only (b) recovers if a discovery downloads the run again. A local graph never does.

**Not covered by the model:**

- operations of an unknown format version, and segments that need a key, which both make the reader wait;
- a broken run that is a device's last change, with no next operation ever. Under (b) and (d), that device's entry then stays below its head on every device, and under (a) it waits for the stated last seq;
- several faulty writers, real CBOR, and compaction with blocks of 16 and several levels;
- (d) being relaxed while devices still run the old program.

## C. What detecting two histories downloads

**Restore.** It compares every seq that the log and the remote both hold (Rebuilding and recovery), so it downloads every remote segment that holds such a seq. That is nearly the whole remote after a small loss, and nothing after a total loss. Its upload step needs the same segments opened anyway: it uploads what no valid listed segment holds and keeps the more reduced form, and validity is judged only after opening (Object storage). So for a restore the refusal adds no download.

**Merge.** It uploads what the target lacks, which a listing shows. The comparison adds the target's segments of every device id that both logs hold, up to the lower of the two heads.

- Unrelated graphs share no id, so nothing is downloaded.
- A copy merged back (Copies and device identity) shares the whole history up to the copy.
- The owner's log after the import was about 24 MB according to the drafts (oplog-fable, section 2), a figure never re-measured and older than dropping `@file-hashes`, so today's log is smaller.

**Comparing names first.** A segment's name ends with the first 16 bytes of `hmac(N, 1 ‖ plaintext)` (Object storage; Encryption). A device that holds the same operations, in the same forms and under the same name key, computes the same name. A match proves that the operations are equal, and only segments whose names differ are downloaded, including those whose forms differ. This depends on the open `random-or-deterministic-sealing`: one of its options makes names random, and then names prove nothing.

**Keeping a side.** Keeping the remote's side must find the first difference, which costs the same. Keeping the restorer's side is impossible, since heads are never lowered and devices have applied the remote's operations.

**The case that no comparison sees.**

1. A device id has two histories, as after a power-loss rollback of a copied local graph (Copies and device identity).
2. The remote has lost the range where they differ, say 96 to 100, which other devices had applied under head 100.
3. A restore from the other history, or a merge of that copy, compares only the seqs that both sides hold, up to 95, and uploads its own 96 onward.
4. Devices that hold 100 skip the new 96 to 100 as duplicates (Writing and applying changes) and apply 101 onward on top of the old history. A device that joins later gets the new 96 to 100.

So devices come to differ.

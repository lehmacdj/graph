# Spec audit: storage-sync.md against the decisions

Audit of [storage-sync.md](../storage-sync.md) (last edited 2026-11-04, mostly written 2026-10-21 to 10-29) against [storage-sync-decisions.md](../storage-sync-decisions.md) as of 2026-11-04 and the drafts in this directory. It is the worklist for the rewrite once the format is frozen.

How to read it. Each section of the spec gets a table, in spec order. "Spec text" quotes a few words or names the place. "Now" says what the current decision is, with a pointer: `DL` is the decision log (entry and date); a draft is named by file and section. Status:

- **decided**: the rewrite can apply it as stated;
- **open**: depends on a question the owner has not answered (draft and question number given);
- **unclear**: I could not tell; the reason is given.

Where a row mixes a decided core with an open detail, the status is the one that blocks the rewrite of that sentence, and the other part is named in the row.

**Reconciled 2026-11-16** with the drafts refined on 2026-11-14 and the three reviews of decided entries (the decision log's Part 2, Findings against decided entries): rows that the drafts have since resolved or turned into numbered questions are marked "Reconciled 2026-11-16" (the opening paragraph below, CP3, CP6, E2, E11, SC2, SC4, SC11, A7 to A9, B1, SY7, CL2, and items 2 to 5 of Decisions with no home); rows UP4, UP5, SC15, A10 and E18 are new problems the reviews found; Code not matching decisions lists what the reviews found in the code.

Already current, needing no change: the `blob_want` table and its paragraph (DL 6.10, 2026-11-04, applied in efec2a7e); the 1-second hand-over and shared-lock probes (confirmed 2026-11-04); the content-hash refetch rule (6.7, confirmed 2026-11-04, though its wording moves to envelopes); the newer-format own segment taking a new identity (5.5, confirmed 2026-10-24); the unreadable own blob blocking uploads (6.9, confirmed 2026-11-04).

The most up-to-date replacement texts are [groups-v2.md](groups-v2.md) Part 1, [encryption-v2.md](encryption-v2.md) Part 2, [compaction-v2.md](compaction-v2.md) Part 1 and [devices.md](devices.md) sections 2 to 8 (devices.md predates D1 to D10 of 2026-11-04 and needs the directory object and `retire --force`/`pause` folded in). There is no draft consistent with the 2026-11-04 op-log answers for the log itself, restores and unions: [oplog-opus.md](oplog-opus.md) Part 2 and [oplog-fable.md](oplog-fable.md) section 3 predate them and still contain `repoint`, a renamed `log` table, 30-day blob collection and a legacy-graph migration, all of which the answers rejected. (Reconciled 2026-11-16: stale. [oplog-v2.md](oplog-v2.md) Part 1 is now that draft, refined 2026-11-14; it covers items 3 and 4 of Decisions with no home and rows SC2, SC14, CP3, CP4, MO1 to MO4, A6 to A9, SY2, SY5 and SY7. The other v2 drafts were refined on 2026-11-14 too, and devices.md was reconciled on 2026-11-16.)

## Opening paragraphs

| # | Spec text | Now | Status |
|---|---|---|---|
| I1 | "metadata in a SQLite triple store materialized from an operation log" | The log is the definitive copy of a graph; every graph keeps its operations, local graphs included; the tables are a function of the log (DL date tree, T1 follow-up, 2026-11-02; op-log answers 2026-11-04). | decided |
| I2 | "multi-device sync through S3-compatible object storage (Cloudflare R2 is the primary target)" | R2 stays the default; Azure Blob Storage, if used, gets a native GraphKit backend (DL batch 5, Providers, 2026-11-04). | decided |
| I3 | "Decided, not yet in this text": "seed operations carry original creation times (batch 4)" | Seeds are gone (DL op-log answers 2026-11-04). Times travel in an optional field on add-node (2026-11-02); a flag on the operation says its clock counts for no node's times, set only by the node-file import (2026-11-03). | decided |
| I4 | Same list: NFC labels, multi-value data, encryption in v1 | Still decided; the rewrite folds them into the body. Under labels as nodes, NFC applies to label texts as node data (labels v2/v3 agreement). | decided |
| I5 | "Still being designed … labels as nodes … and batch 3 (rename, move, merge)" | Labels as nodes is settled in substance (DL labels answers 2026-10-28 to 2026-11-03, label index 2026-10-30). Batch 3 is settled: `mg` copies plus a `merged-into` stub (3.3, 2026-10-30, 2026-11-01, 2026-11-02); URL imports belong to their command (3.4, 2026-11-04). Node-file graphs stay editable until the owner migrates (label types Q10, 2026-11-03). | decided |
| I6 | Same sentence: "atomic groups for changes larger than one operation" | Designed; one long transaction per group (DL Atomic groups Q1, 2026-10-29). Limit, timestamps, marker, waiting, confirmation, iOS and reduced forms open. | open (groups-v2 Q1 to Q10; Reconciled 2026-11-16: Q8 to Q10 added since) |

## Scope

| # | Spec text | Now | Status |
|---|---|---|---|
| S1 | "No client-side encryption yet in this text; it is decided for version 1" | Everything in object storage is encrypted and authenticated; the local database, log, blobs and log exports are not (DL 6.3, 2026-10-24; blobs-only rejected 2026-10-26; local log plaintext, op-log answers 2026-11-02). Replacement bullet: encryption-v2 Part 2, Scope. | decided |
| S2 | "All structure and metadata replicate to every device. Only blob payloads are partial" | State still replicates everywhere; history replicates to the remote and to devices that keep the full log, a per-device choice (Macs yes, iOS no by default) (DL op-log answers 2026-11-02, 2026-11-04). | decided |

## Data model

| # | Spec text | Now | Status |
|---|---|---|---|
| DM1 | "labeled edges `(source, label, sink)`"; "Every node field in an operation (source, sink, node) must be a NID" | Every label is a node, so an edge is three node ids and the label field must be a NID too; the format has no label kinds and knows nothing of system nodes (DL labels v2 "Where they agree", 2026-10-28; R6). | decided |
| DM2 | "Text is compared exactly. Labels are any Unicode text except U+0000 … never normalized" | Label text is the data of a plain label node (or a name node), UTF-8 NFC (1.2), any length, inline up to 1 KiB, else a blob (labels answer 5, 2026-10-30; labels v3). Typed text is matched by its BLAKE3 hash through `data_hash` (labels v3 agreement). The code-point comparison advice still applies to NIDs and to texts. | decided |
| DM3 | (missing) what makes a node a plain, semantic or system label | Plain label: the live edge `plain-labels -P-> P`; system label: fixed id from the program's table; semantic: any other node used as a label; a bare text finds plain labels, and semantic or system ones only through a `labels -K-> L` index entry (DL labels follow-ups 2026-10-29, 2026-10-30, label index 2026-10-30). Whether this belongs in this spec or in a CLI document is the rewrite's call. | decided |

## Identifiers and clocks

| # | Spec text | Now | Status |
|---|---|---|---|
| C1 | Graph id: "names the graph's prefix … and guards against syncing a database with the wrong remote" | Also **permanent**: the graph id is never part of an operation, so logs can be unioned. One graph id for good: a restore keeps it, a new key is a new key record under the same id, no `repoint` (DL op-log answers 2026-11-04). Key records bind keys to the graph id (encryption-v2, Graph keys). | decided |
| C2 | Operation id: "what a device has applied from another is one integer" | Still true, with two constraints: a version vector entry only stands at the end of a change (groups-v2, Groups, "Where changes start"); readers apply nothing above a device's announced head (D1, 2026-11-04; devices.md section 2). | decided |
| C3 | HLC: "Timestamps compare by `(wall, counter, device)` … which makes the order total" | If every part of a group carries the change's one timestamp, the order is total over changes, not operations, and a change is one clock event (groups-v2, Identifiers and clocks). | open (groups-v2 Q2) |
| C4 | "so last-writer-wins agrees with the wall clock"; maxDrift costs: "last-writer-wins can pick the older of two edits" | No state depends on the clock; it orders and labels data versions, gives node times and consistent time cuts (DL batch 2, 2026-10-21; 4.1, 2026-10-22; T2). The cost of a large bound is distorted version labels, node times and time cuts, not wrong winners. | decided |
| C5 | "The engine and the CLI warn when the offset exceeds half of `maxDrift`" | Shown as a notice explaining that this device's edits will be delayed on other devices by the skew (DL 4.2). | decided |
| C6 | (missing) a time on an add-node later than its operation | Clamped to the operation's (or change's) timestamp (DL T5, 2026-11-02). | decided |

## Operations (opening paragraph)

| # | Spec text | Now | Status |
|---|---|---|---|
| O1 | "An **operation** is one transaction: everything a single CLI command or app action changed" | A **change** is one command's or action's effect, one operation or a group of operations (DL 6.4 "design atomic groups now", 2026-10-22; groups Q1, 2026-10-29; groups-v2, Operations). Each command of `;` and each target of `at` is its own change; a URL import is part of the change of the command that names it (DL 3.4 U1, U2, 2026-11-04). | decided |

## Operations: Encoding

| # | Spec text | Now | Status |
|---|---|---|---|
| E1 | Operation table, keys 0 to 5 | Add key 6, the group marker, `[first, last]` or `continues` (groups-v2, Encoding; DL Atomic groups Q5). | open (groups-v2 Q3) |
| E2 | Same table | Add the import flag: "this operation's clock counts for no node's times" (DL T4 follow-up, 2026-11-03). Its key number is not assigned (oplog-opus proposed 7). (Reconciled 2026-11-16: oplog-v2 Q11.) | decided (number to assign: oplog-v2 Q11) |
| E3 | Action table: "1 add edge … 2: label (text)" | Key 2 is a NID (labels as nodes). | decided |
| E4 | Action table: "3 add node … 1: node (text)" | Gains an optional time field (DL 2026-11-02, "times travel in an optional field on add-node"). Its shape (`[wall, counter]` or with a device) is not settled. | open (DL Date tree redesign, "Open questions": the field's shape) |
| E5 | Action table: "5 set data … 2: blob hash or `null` … 3: size (absent when the hash is null)" | Every set-data carries hash and size, optional inline content of at most 1 KiB, and a "replaces" list of the version tags it supersedes; a deletion is a version with a null hash (DL batch 2; labels v3 agreement; labels answer 5). Key numbers differ between drafts (labels: inline at 4; conflicts-opus 1.1: replaces at 4, inline at 5). | open (DL Conflict syntax, "Open questions": key numbering) |
| E6 | Same | An optional origin field so restating writes keep a version's device and time (conflicts-opus 1.1). With seeds gone its writers would be `split`, `sd ^v` and similar. | open (DL Conflict syntax, "Open questions": the origin field) |
| E7 | (missing) action kind 0 | **Permanent**: kind 0 is a redacted action `{0: 0, 1: d}`, applied as nothing, counted as fully decoded (DL op-log answers, purging, 2026-11-04; compaction-v2, Forms of an operation). | decided |
| E8 | "A **tag** identifies one add action" | Tags also identify data versions (set-data actions); replaces lists hold tags with the same sorting rules (DL batch 2; conflicts drafts agreement, DL Conflict syntax). | decided |
| E9 | "An operation is at most 64 MiB encoded; the writes that re-add a whole graph … are split (see Seed operations)" | Seeds are gone; writers cut every change at 4 MiB; the limit itself is proposed to drop to 4 MiB (groups-v2, Encoding, sizes). | open (groups-v2 Q1) |
| E10 | Invalid operations: "Validity depends only on an operation's bytes" | "… an operation's own, and for a group the bytes of all its parts"; the engine validates a whole own group before uploading its first part (groups-v2, Invalid operations; DL Atomic groups "Problems both found"). | decided (follows from groups) |
| E11 | "uploads stop until it is fixed (no other device has seen it, so its writer may still replace it under the same seq)" | Local graphs now write operations for months before first sync, so replacing a bad one is unrealistic; groups-v2 Part 8 item 9 proposes validating at encode time. No decision. (Reconciled 2026-11-16: now a numbered question, groups-v2 Q10.) | open (groups-v2 Q10) |
| E12 | Unknown data: "A device never re-encodes an operation it received: segments carry each operation's original bytes, and compaction copies them" | A device keeps, uploads and merges the most reduced form of an operation (never un-redact); replacing a row by a more reduced form and taking a new identity are the only re-encodings (DL purging, 2026-11-04; compaction-v2, Forms of an operation). | decided |
| E13 | "**A device never compacts an operation it could not fully decode.**" (also in Compaction) | Tentatively allowed, verbatim, invalid ones included (DL 6.6). | open (DL 6.6, tentative; compaction-v2 Q7) |
| E14 | Unknown format version: kept in `deferred`; upgrade notices only for segments | GraphKit also records `upgrade needed` when a single operation of an unknown version is deferred; no list of affected nodes (DL 6.5, confirmed 2026-11-04). | decided |
| E15 | Evolving the format (missing rules) | **Permanent**: the trimmed form and the "same operation" rule (equal outside key 5, equal action count, each action at least as reduced); trimming stated now, off in v1; nothing authenticates an operation by a hash of its bytes except segments and snapshots; removals and replaces lists may name tags and versions that never appear (DL labels "Trimming" 2026-10-30; purging 2026-11-04; compaction-v2, Forms of an operation). | decided |
| E16 | Evolving the format (missing) | Chunked blobs come later as a new action kind or key that old readers keep and re-apply, with no migration of existing blobs (DL 6.2, 2026-11-04). | decided |
| E17 | (missing) redaction and validity | A redaction can turn an invalid operation valid, splitting devices on a whole group; a rule is needed in the frozen purge rules. | open (groups-v2 Q7) |
| E18 | (missing) what may be redacted | Added 2026-11-16 from the reviews. The frozen purge rules say how a redacted action applies but not what may be redacted; a device that applied the original keeps its effect and node times while one meeting the redacted form does not (DL review findings 4 and 25; compaction-v2 Part 8). | open (DL review findings 4, 25; compaction-v2 Q9 for the digest) |

## Operations: Merge semantics

| # | Spec text | Now | Status |
|---|---|---|---|
| M1 | "The state of a graph is a function of the set of operations" | Add: the operations of two graphs may be unioned, and the union's state is that of their concurrent histories (DL op-log answers 2026-11-04, "Merging two graphs is the union of their logs"). | decided |
| M2 | Node existence: "… is an endpoint of a live edge, or has data (a non-null data value)" | Also "is the label of a live edge" (labels v2 agreement); "has data" becomes "has a current version with a hash" (DL 2.1; conflicts-opus 1.5). | decided |
| M3 | Deleting a node: "the node survives with that data exactly when that set-data wins last-writer-wins against the delete's `null`" | The delete writes a deletion version replacing the versions it saw; a concurrent edit makes a conflict and the node stays (DL 2.1, 2026-10-22). A node with a deletion and a content among its versions and no live incoming edge gets a `deleted node kept` notice, checked per change (DL Conflict syntax answer 6, 2026-11-03; groups-v2 Part 8 item 5). | decided |
| M4 | "The fixed system nodes are ordinary nodes: the CLI creates any that are missing" | Also system labels with fixed ids, their `labels` index entries (ensure writes by every program on open), and plain label nodes with hard-coded ids for the hierarchy's texts (DL labels answer 8, 2026-10-29; label index, 2026-10-30). "the CLI" becomes "every program". | decided |
| M5 | "**Node data is a last-writer-wins register** per node" | Multi-value register: replaces lists kill tags through tombstones; equal contents are one value; two deletions are no conflict (DL batch 2; Conflict syntax answers (1), (2), 2026-11-03). | decided |
| M6 | "A removal kills each listed tag wherever it is (edge or node table)" | And the data table (replaces lists, and removals naming version tags) (conflicts-opus 1.2). | decided |
| M7 | "Tombstones are never pruned in format version 1" | Local pruning sweep, needing no retirement (DL 5.3; compaction-v2, Tombstones, with the full-log correction). | open (compaction-v2 Q8) |
| M8 | "Explicit adds always add" | `mg`'s copied edges are explicit adds (DL 3.3 `mg` answers, 2026-11-01), "the same rule as confirmation 11 for `rn`/`mv`". No confirmation 11 is recorded, and batch 3's open-question list still lists destination edges of `rn`/`mv` as explicit adds. | unclear (the referenced decision is missing) |
| M9 | "Commands change only what changes … (merging nodes …)" | Still true; `mg` is now copy plus a `merged-into` stub, moving label uses too (DL 3.3, 2026-10-30 to 2026-11-02). The stub rules have no home (see New sections). | decided |

## Local database

| # | Spec text | Now | Status |
|---|---|---|---|
| L1 | "Long transactions (applying a large segment, switching to synced, re-seeding) are split … except the switch and re-seed" | Switch and re-seed are gone. A change too large for a second is one long transaction: a large command, applying a group, replaying one, re-applying one after an upgrade, a new identity that renumbers many operations (DL Atomic groups Q1, 2026-10-29; groups-v2, Local database). | decided |
| L2 | (missing) how a blocked writer behaves | `<graph>/long-write.lock` announces long writes; a blocked writer waits with a message or fails (groups-v2, Local database). | open (groups-v2 Q4) |
| L3 | (missing) WAL growth, free space, read connection | `journal_size_limit = 64 MiB`, a free-space check before a group, a separate read connection in GraphKit (groups-v2, Local database). Recommended in the combined proposal; never listed as a question or decided. | unclear (proposed, not asked) |
| L4 | Durability: "Recording `uploaded_seq` and deleting the uploaded operations from `op` is one transaction" | `uploaded_seq` is recorded only after the status write that announces the cut, so it means "announced"; a full-log device deletes nothing (D1, 2026-11-04; devices.md section 4; op-log answers 2026-11-04). | decided |

## Local database: Schema

| # | Spec text | Now | Status |
|---|---|---|---|
| SC1 | `meta`: "mode ('local' \| 'synced')" | Stays, and only says whether an engine syncs the graph; every write produces operations in both modes (DL op-log answers 2026-11-04). | decided |
| SC2 | `meta` (missing) | A per-device setting for keeping the full log, published in the status (DL op-log answers 2026-11-04). Its name and values are not decided (`meta.log` full/recent in oplog-opus, `meta.keep_log` in oplog-fable). (Reconciled 2026-11-16: oplog-v2 Q1 proposes `meta.full_log`.) | decided (name to choose: oplog-v2 Q1) |
| SC3 | `op`: "operations in transit only (see below)" | `op` is the log, kept under that name (DL 2026-11-04, "the log is the `op` table … (no log files)"). | decided |
| SC4 | `op` columns | `grp_first`, `grp_last` (groups-v2, Schema); `fully_decoded` really means "pending re-application", with backfilled rows never pending (compaction-v2 Part 8). Draft detail, not asked. (Reconciled 2026-11-16: rows at or below a loaded snapshot and backfilled rows are not pending for any device, own included; compaction-v2, Amendments; oplog-v2 section 1.5.) | unclear (draft detail) |
| SC5 | `edge`: "`s TEXT, l TEXT, o TEXT`" | `l` is a NID (labels as nodes); indexes unchanged. | decided |
| SC6 | (missing) node times | Each node's creation and modification time are cached locally and carried by snapshots; edges have no times (DL T2, T4, 2026-11-02; "no date tree in the SQLite format", 2026-11-01). Which nodes keep a times row after they stop existing is open. This also replaces DL 4.4's "every edge and node row records the timestamp of the add". | open (compaction-v2 Q2, for nodes that no longer exist; otherwise decided) |
| SC7 | `data`: "last-writer-wins winners; hash NULL = no data", one row per node | One row per current version keyed by tag, with inline content (DL batch 2; conflicts-opus 2.1). The "data row identifies its operation by timestamp" idea goes. | decided |
| SC8 | `deferred` columns and reasons | Reasons `gap`, `group`, `clock drift`, `unknown format version N`, and `hlc_*`/`grp_*` columns (groups-v2, Applying a change, Schema). | unclear (draft detail tied to groups) |
| SC9 | `sync_state`: `join_saved_state`, `join_uploading_blobs`; notice kinds `join conflict`, `join incomplete` | Removed with joins (DL 4.5 dropped 2026-11-04; op-log answers 2026-11-04). | decided |
| SC10 | `sync_state` notice kinds (missing) | `remote repaired`, `copy diverged` (op-log answers 2026-11-04); `deleted node kept` (Conflict syntax answer 6); the clock-skew notice (4.2); `upgrade needed` for a single operation (6.5); a retirement notice (devices.md section 6, D2); a warning when no device keeps the full log (2026-11-04). | decided |
| SC11 | `sync_state` (missing, encryption) | `key_pending`; notices `key needed`, `invalid key record`, `remote lost its keys` (encryption-v2, Schema). When `remote lost its keys` is reported depends on encryption-v2 Q10 (Reconciled 2026-11-16). | open (encryption-v2 Part 8; none of its ten questions answered) |
| SC12 | `sync_state` (missing, devices) | `status_etag`, `rejoin_requested`; notice `invalid device status` (devices.md section 7). | decided (with D1, D2) |
| SC13 | (missing) `device` table | Engine-filled local table of each device's name, program, head, version vector, retirement and request columns; `ge` labels versions and devices from it, its own as "<name> (this device)" (DL 2.5; devices design 2026-10-29; D3, D4, D9, 2026-11-04; devices.md section 7). | decided |
| SC14 | "**The materialized tables are the local truth; operations are kept only in transit.** … The permanent history is the log in object storage" | Reversed: the log is definitive; a full-log device keeps every operation; others keep own operations until announced, undecoded ones, and parts of changes not yet applicable (DL 2026-11-02, 2026-11-04). | decided |
| SC15 | `sync_state` notice kinds: "copy detected, data lost before upload, upgrade needed, …" | Added 2026-11-16 from the reviews. `copy detected` is renamed `copy diverged`, the name the decision log uses for the same case in a union (compaction-v2, Reconciled 2026-11-04; oplog-v2 section 1.5, which also drops `join conflict` and `join incomplete`). SC10 lists the kinds added. | decided |

## Local database: Copies of a database

| # | Spec text | Now | Status |
|---|---|---|---|
| CP1 | Copy marker: "a copy taken during a rebuild or join" | Joins are gone; rebuilds and new identities remain. | decided |
| CP2 | Taking a new identity: "rewrite the device of the `data` rows they set (a `data` row identifies its operation by the operation's timestamp …)" | Data versions are tags, rewritten like edge and node tags, including replaces lists of later own operations; key 6 of group parts is rewritten too (conflicts-opus 2.3; groups-v2, Copies; devices.md section 13). | decided |
| CP3 | "A local graph has no operations: it only takes the fresh device id … and keeps its tags (switching to synced replaces them)" | Copying a local graph renumbers nothing: the copy keeps the old id's operations as shared history and writes under a new id; a union meeting two operations under one `(device, seq)` keeps the first and reports `copy diverged` (DL op-log answers 2026-11-04). Replacement text: oplog-v2 section 1.7. (Reconciled 2026-11-16: the note that groups-v2 (Copies) re-numbers a local graph's whole log is resolved; groups-v2 was corrected on 2026-11-04, Part 1 and Part 4. Whose operation is "the first" is groups-v2 Q8 and oplog-v2 Q8; a copy detected before a switched graph's log is announced is oplog-v2 Q13.) | decided |
| CP4 | "If the remote's highest own seq is below `uploaded_seq` … the engine stops syncing and reports it … (re-seeding, `ge sync reseed`, is the recovery)" | The engine re-uploads its own operations the remote lacks, with a `remote repaired` notice; other devices' operations are uploaded only by `ge sync restore` (DL op-log answers 2026-11-04). | decided |
| CP5 | The own-remote check: "holds exactly the local operations" / "different bytes" | Compared as decrypted operations by the same-operation rule (DL Encryption "Problems both found"; encryption-v2, Copies; compaction-v2). The check runs with the status fetch, and the head is raised only to the end of the last change confirmed whole (devices.md section 4; groups-v2, Upload and announcing). | decided |
| CP6 | (missing) another writer's status under this id | A 412 on a status write, or a status written by a restore (D10): head at or below `uploaded_seq` → rewrite own status; above → run the own-remote check, which takes a new identity only for a copy (DL D10, 2026-11-04). (Reconciled 2026-11-16: the log's D10 wording was corrected, review finding 30. Rewriting over a head a restore wrote too low can announce operations no segment holds: DL review finding 1, oplog-v2 Q2 and section 1.7.) | decided (the rewrite case open: oplog-v2 Q2) |
| CP7 | (missing) retirement and rejoining | A retired device stops syncing with a notice and rejoins only on request (`ge sync rejoin`), which is taking a new identity (DL D2, D5, 2026-11-04; devices.md section 6). | decided |

## Local database: Modes

| # | Spec text | Now | Status |
|---|---|---|---|
| MO1 | "**local**: … Commands update the edge, node and data tables directly and write no `op` rows" | Every write produces operations in both modes (DL T1, 2026-11-02; op-log answers 2026-11-04). | decided |
| MO2 | "**synced**: every write transaction also appends one `op` row …" | In both modes a write appends its change's rows (one operation or a group's parts) and advances the clock once (groups-v2, Modes). | decided (group shape open, groups-v2 Q2, Q3) |
| MO3 | "Switching a local graph to synced writes seed operations … `next_seq` restarts at 1" | Switching sets `mode`, makes the first key, and the engine uploads the existing log; nothing is rewritten; the seed code goes (DL op-log answers 2026-11-04; encryption-v2, Key lifecycle). | decided |
| MO4 | "**Seed operations.** Three writes re-add a whole graph's worth of facts …" | Gone. The node-file import is the only large writer: one change, written as a group, with the import flag on every part (DL 2026-11-03, 2026-11-04; groups-v2, Importing). | decided |

## Local database: Applying an operation

| # | Spec text | Now | Status |
|---|---|---|---|
| A1 | "In one transaction: skip it if … ; check … `seq` is exactly one more …; check the HLC …" | Applied per change, whole, only through the device's head; drift judged once per change; deferred reasons (groups-v2, Applying a change; D1). | decided |
| A2 | "set data: replace the `data` row for the node if the new `(hlc, device, idx)` is larger" | Kill each replaced tag, then insert the version unless tombstoned (conflicts-opus 1.2; DL batch 2). | decided |
| A3 | (missing) | A full-log device keeps each applied operation in `op` (DL op-log answers 2026-11-04). Node times are updated, and the `deleted node kept` check runs, once per change (T2; Conflict syntax answer 6; groups-v2). | decided |
| A4 | (missing) apply order across devices | Applying a round's operations in timestamp order is deferred engine policy (DL labels answer 14, 2026-10-30); nothing to freeze. | decided |
| A5 | Re-applying after an upgrade: "Operations that are now fully decoded are then removed from `op`" | On a full-log device they stay, marked as having nothing to re-apply; a kept group is re-applied whole (oplog-opus Part 2; groups-v2). | decided |
| A6 | **Rebuilding**: "downloads and applies every segment as a new device would … Rebuilding needs the network" | A full-log device replays its own `op` rows, with no download; a device without it rebuilds from a snapshot and the operations after it; a rebuild from the remote's segments stays possible (DL "Rebuilding", 2026-11-04). | decided |
| A7 | **Re-seeding a lost remote** and the five-step join, "History before the re-seed is lost" | Removed. A lost remote is restored from a log (`ge sync restore`, `--from <dir>` for an export); no escape hatch re-adds facts from tables; merging is a union (DL 2026-11-02, op-log answers 2026-11-04; 4.5 dropped). Replacement text must be written fresh, since oplog drafts predate the answers. (Reconciled 2026-11-16: stale; oplog-v2 sections 1.10 to 1.12 are that text.) | decided |
| A8 | **Running a recovery**: entry points `ge sync rebuild`, `reseed`, `join --merge <dir> <graph id>`; "a re-seed shows the new graph id" | Entry points become rebuild, restore, `join --merge` (a union, which first switches a device without the full log to keeping it, with a prompt) (DL 2026-11-04). Whether a restore holds the engine lock and maintenance like a rebuild is not stated in the log (oplog-opus says no maintenance; encryption-v2 runs restore through the recovery procedure). (Reconciled 2026-11-16: now oplog-v2 Q3 part B; oplog-v2 section 1.12 runs every recovery through the recovery procedure.) | open (oplog-v2 Q3) |
| A9 | "an entry left paused by a recovery that did not finish is resumed with `ge sync add <dir>`" | `ge sync pause`/`resume` now exist (DL 2026-11-04). Whether `resume` replaces `add` here, and whether a recovery pause and a user pause share the config `paused` flag, is not said. (Reconciled 2026-11-16: now oplog-v2 Q3 part C, which recommends one flag, cleared by `resume`.) | open (oplog-v2 Q3) |
| A10 | Re-applying after an upgrade: "one that the newer reader finds invalid … is removed too" | Added 2026-11-16 from the reviews. An operation an older reader applied in part (it skipped an action of an unknown kind) and a newer reader finds invalid stays partly applied on the first device and applies as nothing on a device that meets it first with the newer program; re-applying after the upgrade does not undo it, and with groups the difference is a whole change. 6.5 as decided does not list this consequence (DL review finding 5; groups-v2 Part 8 item 16, with Q10 (a) as the guard). | open (DL review finding 5) |

## Blobs

| # | Spec text | Now | Status |
|---|---|---|---|
| B1 | "In synced mode a blob referenced by an operation must be uploaded before the segment" | Kept forever for now, so the rule stands. oplog-opus relaxed it to current blobs only; the 2026-11-04 answer adopts Fable's gc condition ("writers refer to a hash only when they hold the blob or the hash is current") but does not restate the upload rule. (Reconciled 2026-11-16: resolved in the drafts. Oplog-v2 section 1.13 keeps "every referenced blob" and states the gc condition now; encryption-v2 (Upload) dropped "current" on 2026-11-14.) | decided (the rule stands) |
| B2 | "The re-seed operations are the other exception (see Re-seeding a lost remote)" | Re-seeding is gone. | decided |
| B3 | "Garbage collection … is not part of version 1; a later version will add it together with compaction, since an old operation may still refer to a blob" | Blobs are kept forever for now; deleting unused ones is a later command, `ge blob gc`, with Fable's condition; history then keeps only the hash (DL op-log answers 2026-11-04; "Already decided"). | decided |
| B4 | (missing) memory | Blobs are streamed, never held whole; no chunking in version 1 (DL 6.2, 2026-11-04). | decided |
| B5 | "The engine verifies a blob's hash before uploading it and after downloading it" | Blob objects are envelopes named by a keyed hash of the content hash; verified while sealing and opening (encryption-v2, Blobs). Naming (fixed name key, per-key, or random blob ids) is open. | open (encryption-v2 Q1) |
| B6 | (missing) | Inline content (at most 1 KiB) travels in operations and is never a blob; longer label texts are blobs fetched on use, not pinned (DL labels answers 5, 13, 2026-10-30). | decided |
| B7 | (missing) | A failed command may leave an unreferenced blob file (DL 6.8, confirmed 2026-11-04); a URL import's blob may stay without an operation (3.4 U1). | decided |

## Object storage

| # | Spec text | Now | Status |
|---|---|---|---|
| OS1 | Layout: only `ops/v1/…` and `blobs/v1/…` | Adds `devices/v1/<device>` and `devices/v1/directory` (D1, 2026-11-04), `keys/v1/…` (encryption-v2), `snapshots/v1/…` (compaction-v2). | decided (devices); open (keys: encryption-v2 Part 8; snapshots: compaction-v2 Q4) |
| OS2 | "`<content hash>` is the first 16 bytes … of the BLAKE3 hash of the segment" | A prefix of the keyed content salt (encryption-v2, Object storage); whether bytes stay deterministic is being revisited (D7). | open (encryption-v2 Q2) |
| OS3 | "(Objects the protocol keeps for its own bookkeeping, such as a device's status, may be overwritten.)" | Statuses and the directory, with conditional writes (If-Match / If-None-Match) (DL 5.1, 2026-10-24; D1, 2026-11-04). | decided |
| OS4 | "The `v1` path component is the object format version. (Encryption is decided for version 1 itself …)" | `v1` includes the envelope; development buckets are discarded (DL Encryption "Where they agree"; encryption-v2). | decided |
| OS5 | Segment: "each operation is embedded as a CBOR byte string holding its original encoding" | "… or a more reduced form" (compaction-v2, Forms of an operation). | decided |
| OS6 | Segment checks: "its content hash matches its key"; the refetch rule | Envelope opening; junk is fetched once more, then invalid (6.7 confirmed, applied to envelopes in encryption-v2, Opening an envelope). | open (encryption-v2, unanswered as a whole) |
| OS7 | (missing) largest segment a reader accepts | Asked for in DL 6.4; compaction-v2 sets it at the operation limit plus 1 KiB. | open (groups-v2 Q1) |

## Object storage: Discovery

| # | Spec text | Now | Status |
|---|---|---|---|
| DI1 | "A device lists `ops/v1/` with delimiter `/` to find devices, then for each device lists `ops/v1/<device>/`" | Read the directory object and the statuses by GET; list a device's segment folder only when its head moved; list `devices/v1/` only to rebuild a missing or junk directory (DL D1, 2026-11-04). devices.md section 3 still lists `devices/v1/` every time and needs updating. | decided |
| DI2 | (missing) | Readers never apply above a head; heads never decrease (devices.md section 2; D1). | decided |
| DI3 | "Outside a rebuild or join, discovery never applies segments of the device's own id" | "or join" goes; discovery also checks its own status (devices.md section 3, step 4). | decided |
| DI4 | "Every device id that ever wrote stays in the listing (each reinstall adds one); compaction will be able to fold old devices' segments into snapshots" | Wrong on both counts; with heads, listing cost no longer grows with device ids (devices.md section 13; compaction-v2 Part 8). | decided |
| DI5 | "At R2 prices a 30-second listing per device costs well inside the free allowance" | It was one listing per device id; under D1 the worst case is about 84,000 class A and 1.1M class B requests a month (DL Providers, 2026-11-04). | decided |
| DI6 | "The engine also lists `ops/` … occasionally" | Also `devices/`, `snapshots/` and `keys/v1/` (devices.md section 3; encryption-v2, Discovery). | decided (keys part open with encryption-v2) |

## Object storage: Upload

| # | Spec text | Now | Status |
|---|---|---|---|
| UP1 | "For each segment it first uploads every referenced blob … then the segment, then records `uploaded_seq` and deletes the uploaded operations from `op`" | After the cut's last segment the engine writes its status with the head at the cut's end, then records `uploaded_seq`; a full-log device deletes nothing (devices.md section 4; D1; op-log answers 2026-11-04). | decided |
| UP2 | "(a larger single operation is a segment of its own)"; cut rules | A cut always ends at a change boundary (groups-v2, Upload); with a 4 MiB operation limit no operation exceeds a segment. | open (groups-v2 Q1) |
| UP3 | (missing) | Uploads wait while the engine has no current key or `key_pending` is set; segments are sealed at upload (encryption-v2, Upload). | open (encryption-v2 Q4) |
| UP4 | "uploaded as segments of at most 4 MiB each" | Added 2026-11-16 from the reviews. Ambiguous between plaintext and operation bytes: each operation in a segment has a length prefix of 1 to 5 bytes, so 4 MiB of small operations exceeds the reader's bound (the operation limit plus 1 KiB). Compaction-v2 Part 1 (Segment size a reader must accept, refined 2026-11-14) counts the whole plaintext, framing included, for every segment of more than one operation. | unclear (draft detail; the limit itself groups-v2 Q1) |
| UP5 | "first uploads every referenced blob that is missing remotely (checking with HEAD)" | Added 2026-11-16 from the reviews. Junk under a blob's name makes the HEAD succeed, so the content never reaches the bucket. Encryption-v2 (Blobs, refined 2026-11-14) has a holder that finds junk upload the blob again; any rule that uploads blobs the remote lacks (oplog-v2 Q4) should count junk as lacking (encryption-v2 Part 9 item 21). | open (oplog-v2 Q4; encryption-v2 as a whole) |

## Object storage: Compaction

| # | Spec text | Now | Status |
|---|---|---|---|
| K1 | "Compaction (not in version 1 of the implementation)" | Rollout order (reader side first) is open. | open (compaction-v2 Q11) |
| K2 | "deletes only the segments whose content it loaded into the merged one" | Aligned blocks of 16, 256, 4,096 seqs capped at 4 MiB, ending at or below the head; a segment is deleted only when outranked by segments holding every operation at least as reduced (compaction-v2, Merging segments). | open (compaction-v2 Q6) |
| K3 | "Snapshots … to let a new device start without replaying everything" | Snapshots stay (DL 2026-11-02); they hold state only, never the log; new devices load one, and a full-log device then backfills the history below it into `op` (DL 2026-11-04). Cadence, shape and builders are open. | open (compaction-v2 Q3, Q4, Q5) |
| K4 | (missing) | iOS compacts and builds snapshots in a `BGProcessingTask` (DL Compaction, decided). | decided |
| K5 | (missing) | Segments above a retired device's head are deleted later by a cleanup rule (D8), now questioned because restore-written heads can be too low. | open (compaction-v2 Q1) |

## Processes on one device

| # | Spec text | Now | Status |
|---|---|---|---|
| P1 | "edits are `op` rows (or direct table writes in local mode)" | `op` rows in every mode. | decided |
| P2 | "The engine lock below is not a channel either" | A second lock file, `long-write.lock`, would join it (groups-v2). | open (groups-v2 Q4) |
| P3 | Process table roles | Engines read graph keys; the Mac app makes keys and may show one after device authentication; the CLI never reads keys (DL Encryption answers 1, 5, 2026-10-26; encryption-v2, Processes). | decided |
| P4 | **Credentials**: one item with the access key id and secret | One bucket token per device (DL Encryption answer 6, 2026-10-26); on Azure, a per-device credential (stored access policy, at most five per container, or an Entra ID service principal) (DL Providers, 2026-11-04). Graph keys are separate synchronizable items carried by iCloud Keychain (answer 1). | decided |
| P5 | "every own operation is uploaded (`uploaded_seq` reaches `next_seq − 1`)" | "… announced"; the engine also performs retire requests from the `device` table (devices.md sections 4, 6). | decided |
| P6 | **Uploading after the iOS app leaves the foreground** | The background upload must end with the status write, or it stays invisible (devices.md sections 4, 13). | decided |
| P7 | (missing) | iOS applies large groups only in the foreground or a `BGProcessingTask`. | open (groups-v2 Q6) |

## Sync configuration

| # | Spec text | Now | Status |
|---|---|---|---|
| SY1 | "a `paused` flag (set while a recovery runs …)" | Also a user pause: `ge sync pause`/`resume` keep the id and membership; status shows "paused since <date>"; a paused device holds back blob collection and trimming (DL 2026-11-04). | decided |
| SY2 | Commands: "`set-credentials`, `add`, `remove`, `join` (with `--merge`), `status`, `dismiss`, `rebuild` and `reseed`" | `remove` goes (→ `retire [--force]`, `pause`, `resume`); `reseed` goes (→ `restore [--from <dir>]`); `rejoin` added (D2, D5, 2026-11-04); `ge log export <dir>` added (2026-11-04). | decided |
| SY3 | Same list (missing) | `ge sync rotate-key` (encryption-v2); the owner wants to understand rotation before the freeze (DL Encryption answer 4). | open (DL Encryption answer 4; encryption-v2 Q4, Q5) |
| SY4 | "`ge sync join` creates the directory as a new device … an empty synced store with that graph id, which downloads everything" | Created as a rebuild of an empty store from a snapshot; a full-log device backfills below it (DL 2026-11-04; compaction-v2, Starting from a snapshot). Joining before the key arrives: refuse with `key-not-here` is recommended. | open (encryption-v2 Q6, for the key case) |
| SY5 | "with `--merge`, merges a graph already there into it … (as a join of a re-seeded remote)" | A union of logs: operations uploaded under their original device ids; same-text plain labels become twins, folded with `mg`; a device without the full log first switches to keeping it, with a prompt (DL op-log answers 2026-11-04, O4). A union publishes the other graph's ids as retired (D10), only for ids the remote lacks (compaction-v2, Devices; unconfirmed). | decided (the D10 exception unclear) |
| SY6 | "`ge sync status` shows …" | Adds the device list with "(this device)", changes not yet uploaded per device (D4, D9), "paused since", a warning when no device keeps the full log (2026-11-04), deferred counts by reason and long writes (groups-v2), key state (encryption-v2). | decided (groups and key parts open with their drafts) |
| SY7 | (missing) how a device chooses to keep the full log | A per-device setting, Macs on, iOS off by default (2026-11-04); no command or app control is named (oplog-opus proposed `ge sync log full\|recent`). (Reconciled 2026-11-16: now oplog-v2 Q1, recommending `meta.full_log` and `ge sync full-log <dir> on\|off`.) | open (oplog-v2 Q1) |

## Command-line behavior

| # | Spec text | Now | Status |
|---|---|---|---|
| CL1 | "Each command is one transaction and, in synced mode, one operation" | One change in every mode; `at` makes one change per target (groups-v2, Command-line behavior; DL 3.4 U2). | decided |
| CL2 | "`ge --import-node-files <src.g> <dir>` … (its edges, nodes and data)" | Also: one plain label node per distinct text, `favorites`/`worse`/`description` onto system labels, `""` edges stay (labels v2 migration; R4); date-tree instants become add-node times, no `import-dates` node (T6, T8); `@file-hashes` dropped; `@import-urls/https/<domain>/<rest>` (3.4 I1 to I3, 2026-11-04); written as one group with the import flag. Typing at import is open. | open (types-extensions.md, its eleven questions; Reconciled 2026-11-16: Q11 added 2026-11-14) |
| CL3 | (missing) URL imports | Downloads cached in memory for the session honouring cache headers; an import reuses a node whose current data has the same hash (via `data_hash`); reusing an earlier import's node without downloading is opt-in, spelling open (DL 3.4 U3, 2026-11-04). | open (DL 3.4 U3 spelling) |
| CL4 | (missing) a command blocked by a long write | Waits with a message (groups-v2, Command-line behavior). | open (groups-v2 Q4) |
| CL5 | (missing) large-change confirmation | `mg` asks above about 10,000 edges, `--yes` skips, end of input is no (DL 3.3, 2026-11-02); a generic prompt for any large change is open. | open (groups-v2 Q5) |

## Implementation plan

| # | Spec text | Now | Status |
|---|---|---|---|
| IP1 | Step 2 "SQLite interpreter … in local mode"; step 3 "synced mode (operation encoding, clock, op log, notification)" | Local mode writes operations, so step 3 shrinks to the engine (oplog-opus Part 2). | decided |
| IP2 | The six steps | Lack encryption, statuses and heads, groups, the multi-value register, labels as nodes, node times, restore and export, compaction and snapshots, the purge rules; step 5 (graph-syncd as an app bundle) is built (DL Setup, built 2026-10-29). No decided order for the remaining work. | unclear (no plan decided) |

## Decisions with no home in the spec yet

The rewrite needs these as new sections (or, for the CLI-facing ones, a separate document):

1. **Encryption**: envelope, kinds and salts, graph keys and name keys, key and supersession records, finding keys, starting a key, rotation, key items in iCloud Keychain, the key code, the lost-device and lost-key procedures. Source: encryption-v2 Part 2; DL 6.3, Encryption answers 2026-10-26, export compliance (CryptoKit only). Open: encryption-v2 Q1 to Q10 (Reconciled 2026-11-16: Q10 added 2026-11-14).
2. **Devices**: the status object (head, version vector, name, program, retired, full-log flag), the directory object, conditional writes, announcing, names (macOS hostname, owner 2026-11-10, not the computer name as this said before; Reconciled 2026-11-16; iOS user-set, entitlement if granted), retiring another device, retiring itself (`--force`), pause, rejoin, restore-written statuses. Source: devices.md sections 2 to 8 plus D1 to D10 (2026-11-04). Open: compaction-v2 Q1 and Q12 (restore-written heads and gone devices).
3. **The log**: what each device keeps (full or in transit), the defaults, switching a device to full (backfill), warnings when no device keeps it, backups (`ge log export <dir>` as immutable plaintext segment files; a copy of the remote). Source: DL 2026-11-02 and 2026-11-04 answers. No up-to-date draft. (Reconciled 2026-11-16: stale; oplog-v2 Part 1. Open: oplog-v2 Q1, Q5, Q6, Q7, Q12.)
4. **Restoring a remote and unions of logs**: `ge sync restore [--from <dir>]`, `remote repaired`, `copy diverged`, statuses written by restores and unions (D10), merges leaving label twins (O4). Source: DL 2026-11-04. No up-to-date draft; groups-v2 Part 8 item 4 proposes a simpler `copy diverged` rule. (Reconciled 2026-11-16: stale; oplog-v2 sections 1.7, 1.10 and 1.11. Open: oplog-v2 Q2 to Q4, Q8 to Q10, Q13; groups-v2 Q8; compaction-v2 Q1, Q12.)
5. **Changes and atomic groups**: groups-v2 Part 1 in full. Open: groups-v2 Q1 to Q10 (Reconciled 2026-11-16: Q8 to Q10 added since).
6. **Forms of an operation**: redaction, trimming, the same-operation rule, never un-redact. Source: compaction-v2 Part 1; DL 2026-10-30, 2026-11-04. Open: compaction-v2 Q7, Q9; groups-v2 Q7.
7. **Compaction, snapshots, backfill, tombstone pruning, cold storage**: compaction-v2 Part 1. Open: compaction-v2 Q1 to Q12.
8. **Node times**: creation and modification times from operations, the add-node time field, the import flag, clamping, removals counting as modifications of both endpoints, listings showing the modification time with a `•` marker (T1 to T10, 2026-11-02, 2026-11-03). `%created`/`%modified` are deferred (2026-11-03).
9. **Data versions and conflicts**: the register's reading rules (equal contents, deletions, `deleted node kept`), how versions are labelled (device name and time). Source: DL batch 2, Conflict syntax answers 2026-11-03. Open: key numbering, origin field.
10. **Labels as nodes**: plain, semantic and system labels, the `labels` index, inline data, the gap before a label's text arrives (`*@N`, never waiting). Source: DL labels sections 2026-10-28 to 2026-11-03. Mostly CLI-facing; only the format and existence rules belong in this spec.
11. **`mg` and stubs**: copy plus `merged-into` (a system label), read-time resolution refusing at cycles and forks, reappeared stubs, `rmnf` of a stub, plain-label twins only. Source: DL 3.3, 2026-10-30 to 2026-11-02. CLI-facing.
12. **Importing node files**: the migration's content (labels, times, URL index shape, `@file-hashes` dropped, types). Source: see CL2. Open: types-extensions.md.
13. **Storage providers**: R2 default, Azure as a native backend, Azure's conditional headers and `startFrom` being inclusive, per-device credentials. Source: DL Providers, 2026-11-04.
14. **Blob collection later** (`ge blob gc`, Fable's condition) and **parity data** as ordinary nodes later (DL 6.9, 2026-11-04): a sentence each, to leave room.
15. **Data commands on conflicted nodes**: `^hash`/`^deleted`, `sd`/`swd`, `split`, `cat`, the `ls` marker and `cd` warning (DL Conflict syntax answers, 2026-11-03, 2026-11-04). CLI-facing.
16. **Pinning commands and app controls**: still to design (DL 6.10, 2026-11-04).

## Places where the decision log is inconsistent with itself

1. **The opening paragraph** lists "creation times carried through seed operations" as a decided change waiting to be built, and "batch 3" as open. Seeds are gone (2026-11-04) and batch 3 is decided.
2. **Batch headings** still say "(open)" for batches 3, 5 and 6, though most of their entries are decided.
3. **1.1** says "the owner is considering node-labelled edges, … a separate model change"; labels as nodes have since been adopted in substance.
4. **3.3's first entry and the 2026-10-29 batch 3 drafts summary** ("Forwarding in version 1", the open-question list with forwarding, the representative rule, typed merged ids) stand without a superseded mark, while the 2026-10-30 entry drops forwarding. The 2026-10-30 entry's "chains need no rule" is corrected by the 2026-11-02 bullet, and its "listings and the app may hide" by 2026-11-01; both corrections are in the log, but the original bullets still read as current.
5. **"Confirmation 11"** (3.3 `mg` answers, 2026-11-01: "the same rule as confirmation 11 for `rn`/`mv`") is referenced but recorded nowhere, and batch 3's open questions still list "destination edges as explicit adds (yes)" as open.
6. **3.3 `mg` answers (2026-11-01)** say "copied edges keep their original creation time"; T4 (2026-11-02) says edges have no times and that it replaces that sentence, but the 3.3 bullet is unmarked.
7. **Labels question 1 (decided 2026-10-29)** has the parenthetical "(2026-10-30: `mg` merges a plain label only into a same-text twin, reading uses through the stub)"; 2026-11-02 decided "no read-through for labels … uses are moved".
8. **4.1's notes** say "Joins keep waiting for drift deferrals"; 4.5 (dropped 2026-11-04) removes joins and the wait.
9. **4.4** still says every edge and node row records its creation timestamp, every add action gets an optional field, seed operations always set it, and the date tree stays the source of truth; superseded by "no date tree in the SQLite format" (2026-11-01), T4 (no edge times), "times travel in an optional field on add-node" (2026-11-02), the import flag (2026-11-03) and seeds going (2026-11-04). Its open import question is answered by T6 and T8. None of this is marked in 4.4.
10. **T8** says "With the dedicated action, the import writes one time for every instant in the tree", but 2026-11-02 decided against a dedicated action (an optional field on add-node). T6 says a node's creation time is its earliest instant; whether the import writes one add-node per instant (T8) or one time per node (T6) is not reconciled.
11. **The date tree entry's closing "Open questions"** (what a node's time means, `vi` touching, unknown times, the field's shape, clamp or invalid, seeds re-adding tags, one or two directives, app sort, the converted tree) is mostly answered by T1 to T10; only the field's shape seems still open, and the list does not say which.
12. **The conflict syntax entry's closing "Open questions"** still lists the syntax, the command's name, `none`/`deleted`, the `deleted node kept` notice and join differences, all answered on 2026-11-03 and 2026-11-04 (or moot with joins); key numbering and the origin field remain, unmarked. Its drafts summary still says "a join writes differing data as concurrent versions".
13. **5.2** still records "keep [re-seeding] as a deliberate command (decided 2026-10-24)" and option (b) "rejoins … through the existing join procedure"; re-seeding is gone (2026-11-02, 2026-11-04) and rejoining is taking a new identity (devices design, D2).
14. **5.1** says the status is "written only by that device"; the retirer writes it once (devices design) and restores and unions write other devices' statuses (D10).
15. **6.4** says "An operation is at most 64 MiB … *Recommendation: keep*" and describes groups as addable "later as an optional field"; groups were designed now, an old reader would keep every part as partly decoded (groups-v2 Part 8 item 8), and the combined and v2 proposals put the limit at 4 MiB (open).
16. **3.4** still reads "One command is one operation … *Recommendation: keep*"; the groups entries say it should read "one command is one change".
17. **Atomic groups, "Where they agree"** lists "seed writes should be groups" and "taking a new identity, joining and rebuilding use the end of the last change uploaded whole"; the combined proposal's "a join waits for an arriving group within its 10-minute bound". All moot under seeds going and heads (D1).
18. **Encryption, "Where they agree" and the combined design** say a surviving device "can re-seed under a new key, losing history", that one step makes a key "for first sync, re-seed and rotation" and "a re-seed always makes a new key"; answer 2 says "rotating or re-seeding one graph". Under the 2026-11-04 answers a restore keeps the graph id and, from a full log, the history. The "Problems both found" note about "join step 5" is moot too.
19. **Op-log answers, 2026-11-02**: "a blob no current data value uses may be deleted"; 2026-11-04: "Blobs are kept forever for now". The later answer overrides without marking the earlier.
20. **Op-log answers, 2026-11-04** say a device without the full log keeps "parts of incomplete groups" in `op`; groups-v2 holds them in `deferred`, and with heads they exist only briefly (groups-v2 Part 8 item 11).
21. **D10** gives a restore's head as "the highest seq it holds without a gap", which must be the end of a change (groups-v2 Part 8 item 3); and "a union publishes the other graph's device ids as retired" would retire live ids of a shared-history copy (compaction-v2, Devices, asks the owner to confirm the exception). D10's heads can also be too low, which makes D8's cleanup unsafe (compaction-v2 Q1).
22. **Labels v2 agreement** ("`ge sync join --merge` matches plain labels by text") and **v3 agreement** ("the join of a merged graph matches by hash too") contradict O4 (2026-11-04): a union leaves same-text plain labels as twins.
23. **Inline content's key**: labels "Trimming" (2026-10-30) fixes it as key 4 ("a stored operation may lack inline content (key 4)"), and the compaction combined proposal makes "key 4 keeps that meaning in every version" permanent, while the conflict syntax questions leave key numbering open and conflicts-opus puts replaces at 4 and inline at 5.
24. **System labels referred to by name**: answer 7 and the 2026-10-29 follow-up ("the hierarchy names are how `ge` refers to system nodes") against the label index (2026-10-30: a bare text matches a system label only through an index entry; system labels get entries) and label types Q4 (2026-11-03, which retires answer 16's hierarchy naming). Which mechanism `ge` uses to type a system label's name is not stated in one place.
25. **Setup section**: headed "answered; built 2026-10-29", then "Draft …; nothing has been built from it", and its proposal still lists `install`, `uninstall`, `remove` and `reseed`, three of which later answers removed.
26. **Compaction section** still lists "Discovery without listing" (`heads/v1`), "Listing cost: deferred" and "whether a damage-repair rebuild starts from a snapshot" as open; D1 and the rebuilding answer (2026-11-04) settled them. The combined proposal's "readers accept segments up to 64 MiB + 1 KiB" is listed as permanent while the operation limit is open (groups-v2 Q1).
27. **App answer 2** (2026-10-25: list membership "writing uses `""`") predates the labels decisions (new tags use the tag system label; the member relation is spelled `.`); whether the app's favorites and worse writing changes with them is not said.

## Code not matching decisions (2026-11-14 reviews)

Found by the reviews of 2026-11-14 and the refined drafts; nothing here was changed. Each is either a decision not built yet or code that contradicts one.

1. **`inOneOperation`** (`cli/src/Graph/Command.hs`): its comment says that inside `at` the import of a URL is a change of its own, which U2 (2026-11-04) replaced: the import belongs to the target's command (groups-v2 Part 8 item 15).
2. **`fetchFileType`** (`cli/src/Models/Augmentation/FileType.hs`) throws "file type found but no file extension" for a node with a type and no extension, a normal state under types-extensions 2.1; it and `fetchFileExtension` also count an edge with any label from a type node as membership (types-extensions section 5 items 1 and 11, Q11).
3. **The `@name` spellings of system nodes** (`@mime-types`, `@file-extensions`, `@plain-labels`, `@labels`, `@import-urls`) used in the decision log and the drafts do not parse: `ge` accepts only an id after `@` (`cli/src/Models/Path/Parse.hs`, `pFullNID`); only `#t` is a shorthand, for `tags` (types-extensions section 5 item 12).
4. **`Nodal/Nodal/Model/SystemNodes.swift`** lacks `mime-types` and `file-extensions` and spells `system-node`; `SQLiteGraphRepository.systemEdges` copies the CLI's list by hand (types-extensions section 5 item 7).
5. **`Nodal/GraphKit/Sources/SyncService/Arguments.swift`** still has `remove` and `reseed` and lacks `retire`, `pause`, `resume`, `rejoin` and `restore` (decided 2026-11-04, not built; decided-review-sync-storage, Examined and found sound, Setup).
6. **`ObjectStore`** (`Nodal/GraphKit/Sources/GraphSync/ObjectStore.swift`): `put` takes no precondition and returns no ETag, so the conditional status and directory writes of D1 and 5.2 cannot be built on it; there is no batch delete for compaction; `ObjectInfo` lacks `LastModified` (compaction-v2 Part 8; devices.md section 13; decided-review-sync-storage, Coverage).
7. **The 64 MiB operation limit** (`maximumOperationSize` in `cli/src/DAL/SQLite/Operation.hs`) stays until groups-v2 Q1 is answered (4 MiB recommended); it is not a contradiction yet.

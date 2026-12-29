# SQLite storage and sync: the design to build

This is the specification of the storage backend that keeps a graph's metadata in SQLite, its file contents in a content-addressed store, and several devices in step through S3-compatible object storage. It is the one place that states the rules. Where a chapter says so, the exact form of a rule is in the comments of a file in `verification/lean/`.

`ge` and Nodal create and edit SQLite graphs, and graphs of node files stay the default. The sync engine is in `Nodal/GraphKit/`, and the service `graph-syncd` runs it, so far only with test data. [Implementation plan](storage-sync-next/implementation-plan.md) says what is left.

**The format is frozen as version 1** (owner, 2026-12-26). The rules marked (permanent) and the bytes in the shared vectors, except `writer-tags.json`, no longer change without a new format version. The tables of the local database can still change with a migration.

Both programs refuse databases of the prototype that came before this design. Its specification is only in the history (`git show 809106c0:docs/storage-sync.md`), and so are the log of decisions (`git show c19a5389:docs/storage-sync-decisions.md`) and the design drafts (`docs/storage-sync-drafts/` of the same commit).

## How to read this document

- **Text without a marker**: treat it as decided, and change what it says only after asking the owner. The missing marker doesn't prove that the owner said it: look in the history and the transcripts for that. A rule has its reason with it where somebody might otherwise undo it or suggest a rejected alternative again.
- **`[OPEN: name]`** marks text that depends on a question the owner has not answered. The text usually follows the recommended answer so that the document reads as a whole, but nobody has decided it. Each is listed in [Open questions](storage-sync-next/open-questions.md).
- **`[AGENT CHOICE: name]`** marks something an agent chose. **The owner did not decide it** and can come back to it at any time. What agents may choose is in [the instructions for these docs](CLAUDE.md#choices-agents-may-make). One that is also (permanent) was frozen with the format, so it can change only with a new format version. `python3 docs/check-docs.py --choices` lists all choices with their places.
- **(permanent)** marks a rule that stored data or every reader depends on. Changing it takes a new format version. A rule can be both permanent and open.

A marker covers the sentence or bullet it ends. A reference such as "see Encryption: Names" means the section Names in the chapter Encryption.

**What checks each rule.** The files in `verification/rules/` name the proofs, models and tests for the rules of each chapter that states behavior, and `python3 verification/check_rules.py --gaps` lists what nothing checks, or only in part. The [verification tracker](storage-sync-verification.md) has the results, their assumptions and the work still to do.

## Chapters

- [Data model](storage-sync-next/data-model.md)
- [Identifiers and clocks](storage-sync-next/identifiers-and-clocks.md)
- [Operations](storage-sync-next/operations.md)
- [Unknown and invalid operations](storage-sync-next/unknown-and-invalid-operations.md)
- [Merge semantics](storage-sync-next/merge-semantics.md)
- [Local database](storage-sync-next/local-database.md)
- [Writing and applying changes](storage-sync-next/writing-and-applying-changes.md)
- [Copies and device identity](storage-sync-next/copies-and-device-identity.md)
- [Rebuilding and recovery](storage-sync-next/rebuilding-and-recovery.md)
- [Blobs](storage-sync-next/blobs.md)
- [Processes on one device](storage-sync-next/processes-on-one-device.md)
- [Object storage](storage-sync-next/object-storage.md)
- [Encryption](storage-sync-next/encryption.md)
- [Devices and the directory](storage-sync-next/devices-and-the-directory.md)
- [Discovery and upload](storage-sync-next/discovery-and-upload.md)
- [Retiring, pausing and rejoining](storage-sync-next/retiring-pausing-and-rejoining.md)
- [Compaction and snapshots](storage-sync-next/compaction-and-snapshots.md)
- [Labels and system nodes](storage-sync-next/labels-and-system-nodes.md)
- [Commands that rearrange facts](storage-sync-next/commands-that-rearrange-facts.md)
- [Data conflicts in use](storage-sync-next/data-conflicts-in-use.md)
- [Imports, types and migration](storage-sync-next/imports-types-and-migration.md)
- [Commands and configuration](storage-sync-next/commands-and-configuration.md)
- [Implementation plan](storage-sync-next/implementation-plan.md)
- [Open questions](storage-sync-next/open-questions.md)

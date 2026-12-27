# SQLite storage and sync: the design to build

This is the specification of the storage backend that keeps a graph's metadata in SQLite, its file contents in a content-addressed store, and several devices in step through S3-compatible object storage. It is the one place that says what to build.

The local store is built: `ge` and Nodal can create and edit SQLite graphs with it, and graphs of node files stay the default. The sync engine is built in `Nodal/GraphKit/`, and the service `graph-syncd` runs it, so far only with test data. This design replaces a prototype, whose specification is only in the history (`git show 809106c0:docs/storage-sync.md`). The prototype was removed from both implementations (the Haskell CLI in `cli/` and the Swift package in `Nodal/GraphKit/`; commit 809106c0 is the last one with its syncing). They refuse its databases. No real data was synced through the prototype. **The format is frozen as version 1** (owner, 2026-12-26). The rules marked (permanent) and the bytes in the shared vectors, except `writer-tags.json`, no longer change without a new format version. The tables of the local database can still change with a migration.

## How to read this document

- **Text without a marker** is decided. The reasons are in the [decision log](storage-sync-decisions.md). New rules are written only in this specification. If this document contradicts a decision in Part 1 of the decision log that no later answer has changed, that is a mistake in this document.
- **`[OPEN: name]`** marks text that depends on a question the owner has not answered. The text usually follows the recommended answer so that the document reads as a whole, but nobody has decided it. Each question is listed in [Open questions](storage-sync-next/open-questions.md).
- **`[AGENT CHOICE: name]`** marks something an agent chose. **The owner did not decide it** and can come back to it at any time. Only things that can change without a new format version or a migration are chosen this way. A few were chosen before the format was frozen and are frozen with it now; their entries say so. Each choice is listed in [Choices made by agents](storage-sync-next/choices-made-by-agents.md), with its alternatives. It stays an agent's choice until the owner decides otherwise.
- **(permanent)** marks a rule that stored data or every reader depends on. Since the format is frozen, changing it takes a new format version. A rule can be both permanent and open.

A marker covers the sentence or bullet it ends.

The chapters are in `storage-sync-next/`, listed below. A reference such as "see Encryption: Names" means the section Names in the chapter Encryption.

The [verification tracker](storage-sync-verification.md) lists formal checks, counterexamples, assumptions and work still to do. Its [advice before building](storage-sync-verification.md#what-to-decide-before-building) links the most consequential findings to the decisions and tests they affect.

**What has been checked.** Two independent agents compared this document with its sources, and the differences they found are fixed or listed as open questions:

- Each rule they found in Part 1 of the decision log was compared with this document in writing, by one agent. The drafts' specification text was compared too, some of it less closely. So were the conflicts, `mg`, rename and move, labels, label types and date tree drafts, and the parts of the setup draft that still apply.
- What was still open when this document was written was compared with the open questions and agent choices, row by row, and that comparison was checked by a second agent. Each item is an open question or an agent choice here, or was answered or became moot.
- Not done: comparing the text on naming changes by a hash, and on everything that follows from it, with its sources by a second agent. Its rules were checked in two models, not against the real bytes.
- Not done: checking every new open question against its sources. Check a question's sources before asking it.
- Nothing here was checked against provider documentation or SDK headers, and only a few facts were checked against the code.

The design drafts must stay readable, because the open questions and agent choices link to them for their full options.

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
- [Choices made by agents](storage-sync-next/choices-made-by-agents.md)

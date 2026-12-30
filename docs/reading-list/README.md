# The rules and their tests

What storage and sync and the language of paths promise, and what checks it. Each rule is in bold, in its sentence of the document. Below it are the tests of ge and of the app with its sync engine. A shared case is one that the tests of both read. What follows a dash is the test's own comment.

“No test” counts the rules that no test of either program checks. A few of them have a proof or a model.

| Document | Rules | No test |
| --- | ---: | ---: |
| [Data model](data-model.md) | 14 | 2 |
| [Identifiers and clocks](identifiers-and-clocks.md) | 71 | 3 |
| [Operations](operations.md) | 153 | 8 |
| [Unknown and invalid operations](unknown-and-invalid-operations.md) | 40 | 4 |
| [Merge semantics](merge-semantics.md) | 44 | 1 |
| [Local database](local-database.md) | 100 | 2 |
| [Writing and applying changes](writing-and-applying-changes.md) | 109 | 9 |
| [Copies and device identity](copies-and-device-identity.md) | 16 | 3 |
| [Rebuilding and recovery](rebuilding-and-recovery.md) | 344 | 20 |
| [Blobs](blobs.md) | 133 | 15 |
| [Processes on one device](processes-on-one-device.md) | 87 | 17 |
| [Object storage](object-storage.md) | 147 | 16 |
| [Encryption](encryption.md) | 269 | 32 |
| [Devices and the directory](devices-and-the-directory.md) | 107 | 16 |
| [Discovery and upload](discovery-and-upload.md) | 134 | 8 |
| [Retiring, pausing and rejoining](retiring-pausing-and-rejoining.md) | 118 | 3 |
| [Compaction and snapshots](compaction-and-snapshots.md) | 9 | 3 |
| [Labels and system nodes](labels-and-system-nodes.md) | 119 | 8 |
| [Commands that rearrange facts](commands-that-rearrange-facts.md) | 99 | 10 |
| [Data conflicts in use](data-conflicts-in-use.md) | 59 | 6 |
| [Imports, types and migration](imports-types-and-migration.md) | 81 | 4 |
| [Commands and configuration](commands-and-configuration.md) | 101 | 15 |
| [Commands and paths](commands.md) | 366 | 12 |
| [The path language](path-language.md) | 279 | 1 |
| **All** | **2999** | **218** |

[Tests that no rule names](tests-that-no-rule-names.md): 1901.

scripts/merge.sh makes these pages at each landing. Don't edit them.

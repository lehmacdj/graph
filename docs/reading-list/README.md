# The rules and their tests

What storage and sync and the language of paths promise, and what checks it. Each rule is in bold, in its sentence of the document. Below it are the tests of ge and of the app with its sync engine. A shared case is one that the tests of both read. What follows a dash is the test's own comment.

“No test” counts the rules that no test of either program checks. A few of them have a proof or a model.

| Document | Rules | No test |
| --- | ---: | ---: |
| [Data model](data-model.md) | 14 | 2 |
| [Identifiers and clocks](identifiers-and-clocks.md) | 71 | 2 |
| [Operations](operations.md) | 153 | 7 |
| [Unknown and invalid operations](unknown-and-invalid-operations.md) | 40 | 4 |
| [Merge semantics](merge-semantics.md) | 44 | 1 |
| [Local database](local-database.md) | 101 | 2 |
| [Writing and applying changes](writing-and-applying-changes.md) | 108 | 8 |
| [Copies and device identity](copies-and-device-identity.md) | 16 | 2 |
| [Rebuilding and recovery](rebuilding-and-recovery.md) | 344 | 17 |
| [Blobs](blobs.md) | 133 | 7 |
| [Processes on one device](processes-on-one-device.md) | 87 | 16 |
| [Object storage](object-storage.md) | 147 | 10 |
| [Encryption](encryption.md) | 269 | 23 |
| [Devices and the directory](devices-and-the-directory.md) | 107 | 9 |
| [Discovery and upload](discovery-and-upload.md) | 134 | 3 |
| [Retiring, pausing and rejoining](retiring-pausing-and-rejoining.md) | 118 | 3 |
| [Compaction and snapshots](compaction-and-snapshots.md) | 9 | 3 |
| [Labels and system nodes](labels-and-system-nodes.md) | 119 | 5 |
| [Commands that rearrange facts](commands-that-rearrange-facts.md) | 99 | 6 |
| [Data conflicts in use](data-conflicts-in-use.md) | 59 | 4 |
| [Imports, types and migration](imports-types-and-migration.md) | 81 | 4 |
| [Commands and configuration](commands-and-configuration.md) | 101 | 15 |
| [Commands and paths](commands.md) | 366 | 12 |
| [The path language](path-language.md) | 279 | 1 |
| **All** | **2999** | **166** |

[Tests that no rule names](tests-that-no-rule-names.md): 1895.

scripts/merge.sh makes these pages at each landing. Don't edit them.

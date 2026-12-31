# The rules and their tests

What storage and sync and the language of paths promise, and what checks it. Each rule is in bold, in its sentence of the document. Below it are the tests of ge and of the app with its sync engine. A shared case is one that the tests of both read. What follows a dash is the test's own comment.

“No test” counts the rules that no test of either program checks. A few of them have a proof or a model.

| Document | Rules | No test |
| --- | ---: | ---: |
| [Data model](data-model.md) | 13 | 1 |
| [Identifiers and clocks](identifiers-and-clocks.md) | 73 | 2 |
| [Operations](operations.md) | 150 | 5 |
| [Unknown and invalid operations](unknown-and-invalid-operations.md) | 38 | 2 |
| [Merge semantics](merge-semantics.md) | 45 | 1 |
| [Local database](local-database.md) | 102 | 2 |
| [Writing and applying changes](writing-and-applying-changes.md) | 109 | 7 |
| [Copies and device identity](copies-and-device-identity.md) | 16 | 2 |
| [Rebuilding and recovery](rebuilding-and-recovery.md) | 351 | 17 |
| [Blobs](blobs.md) | 152 | 6 |
| [Processes on one device](processes-on-one-device.md) | 93 | 17 |
| [Object storage](object-storage.md) | 147 | 10 |
| [Encryption](encryption.md) | 267 | 21 |
| [Devices and the directory](devices-and-the-directory.md) | 107 | 9 |
| [Discovery and upload](discovery-and-upload.md) | 134 | 3 |
| [Retiring, pausing and rejoining](retiring-pausing-and-rejoining.md) | 117 | 2 |
| [Compaction and snapshots](compaction-and-snapshots.md) | 7 | 1 |
| [Labels and system nodes](labels-and-system-nodes.md) | 124 | 6 |
| [Commands that rearrange facts](commands-that-rearrange-facts.md) | 101 | 6 |
| [Data conflicts in use](data-conflicts-in-use.md) | 59 | 3 |
| [Imports, types and migration](imports-types-and-migration.md) | 87 | 3 |
| [Commands and configuration](commands-and-configuration.md) | 103 | 15 |
| [Commands and paths](commands.md) | 367 | 12 |
| [The path language](path-language.md) | 279 | 1 |
| **All** | **3041** | **154** |

[Tests that no rule names](tests-that-no-rule-names.md): 1936.

scripts/merge.sh makes these pages at each landing. Don't edit them.

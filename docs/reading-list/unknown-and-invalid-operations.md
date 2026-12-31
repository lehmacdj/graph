# Unknown and invalid operations

[The document](../../docs/storage-sync-next/unknown-and-invalid-operations.md) · [All documents](README.md)

<details><summary>4 of 40 rules have no test</summary>

- Version 1 has no repair for one that really is invalid. [↓](#no-test-1)
- There is no list of affected nodes. [↓](#no-test-2)
- Anything permanent can change only with a new format version, which older readers keep but don't apply until they are upgraded. [↓](#no-test-3)
- For now, anything new in a change, a further detail included, comes with a new format version. [↓](#no-test-4)

</details>

<details><summary>Sections</summary>

- [How a reader classifies a change](#how-a-reader-classifies-a-change)
- [Invalid operations](#invalid-operations)
- [Unknown operations wait](#unknown-operations-wait)
- [Changing the format later](#changing-the-format-later)

</details>

## [How a reader classifies a change](../../docs/storage-sync-next/unknown-and-invalid-operations.md#how-a-reader-classifies-a-change)

<b>it has no id · it is skipped, with a notice</b> (see Object storage: How readers check a segment)

- app: [invalid segments and changes without an ID](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1312)
- shared case: [operations without an id](../../docs/storage-sync-vectors/operations.json#L3406) – An array, no bytes and a cut operation between two valid ones, which apply.

<b>a format version it doesn't know · it waits for an upgrade</b>

- shared case: [version 0](../../docs/storage-sync-vectors/operations.json#L1560) – Format version 0, which nothing defines.
- shared case: [version 2 invalid zone](../../docs/storage-sync-vectors/operations.json#L1504) – The same with a zone that is too large.
- shared case: [version largest](../../docs/storage-sync-vectors/operations.json#L1568) – Format version 2^63 - 1.

version 1, with <b>an action kind or map key it doesn't know</b>, in the change or in an action

- shared case: [kind unknown](../../docs/storage-sync-vectors/operations.json#L1584) – Kind 99 between two known actions, which wait too.
- shared case: [key in operation](../../docs/storage-sync-vectors/operations.json#L1608) – Key 10 of the operation.
- shared case: [key in action](../../docs/storage-sync-vectors/operations.json#L1616) – Key 4 of an add-edge. Other kinds have a key 4, but this one doesn't.

<b>version 1, and anything else is wrong · it is invalid, and applies as nothing</b>

- shared case: [invalid after valid](../../docs/storage-sync-vectors/operations.json#L2862) – One invalid action makes the whole operation invalid.
- shared case: [invalid change](../../docs/storage-sync-vectors/merge.json#L3854) – An invalid change applies as nothing: it adds nothing, kills nothing and gives no time. A tag of it needs no tombstone. The last id must be 12 characters long.

<b>version 1, and nothing is wrong · it is valid</b>

- shared case: [add edge](../../docs/storage-sync-vectors/operations.json#L12) – One add-edge. The label is a node.
- shared case: [no actions](../../docs/storage-sync-vectors/operations.json#L1016) – Valid, though no writer writes it.

A change that has <b>both an unknown kind or key and a known field that breaks a rule waits</b> for an upgrade.

- shared case: [unknown key with invalid field](../../docs/storage-sync-vectors/operations.json#L1832) – The wall time is a float, but unknown things are decided first.
- shared case: [unknown kind with invalid action](../../docs/storage-sync-vectors/operations.json#L1864) – The add-node before it has no node.

This also holds when <b>the broken field is the kind of an action that has an unknown key</b>.

- shared case: [unknown key with text kind](../../docs/storage-sync-vectors/operations.json#L1880) – The same with a malformed kind.
- shared case: [unknown key with kind 2^63](../../docs/storage-sync-vectors/operations.json#L1888) – The same with a kind that is too large.

<b>No other change waits for it, those of the same device included.</b>

- app: [changes that wait for an upgrade](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1075)
- app: [any order](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L852) – A change applies whatever is missing before it, and only once.
- Not checked: The older position model blocks later changes of the same device.

## [Invalid operations](../../docs/storage-sync-next/unknown-and-invalid-operations.md#invalid-operations)

<b>Validity depends only on the change's own bytes, never on the graph's state</b>, so every conforming reader that knows everything in the bytes agrees on it.

- shared case: [replaces version of another node](../../docs/storage-sync-vectors/operations.json#L872) – The second set-data replaces the version that the first one writes to another node. This is tolerated.
- shared case: [tag that never arrives](../../docs/storage-sync-vectors/merge.json#L475) – It stays as a tombstone.
- Not checked: Only selected states and arrival orders are compared.

<b>A reader applies an invalid change as if it had no actions</b>.

- proof: [holds finish](../../formalization/lean/Graph.lean#L461) – An invalid change has no effect, except that its tags never exist.
- shared case: [invalid change](../../docs/storage-sync-vectors/merge.json#L3854)

<b>The change counts as applied, and it is stored</b>, sent and merged like any other.

- app: [invalid changes apply as nothing](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1288)
- shared case: [invalid](../../docs/storage-sync-vectors/merge.json#L5878) – The time of an invalid change counts for nothing.

… <b>sent and merged like any other</b>.

- app: [holds back invalid changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2253) – An own change that isn't valid stays here, and the others go. Those of other devices go as they are.
- Not checked: Selection for upload does not check byte preservation after a merge.

<b>Its timestamp does not move the clock</b>, and it gives no node any time.

- shared case: [invalid](../../docs/storage-sync-vectors/merge.json#L5878)
- shared case: [invalid zone](../../docs/storage-sync-vectors/merge.json#L5997) – The time of a change with an invalid zone counts for nothing.
- Not checked: The change-set model updates the clock before testing validity.

… <b>it gives no node any time</b>.

- proof: [holds finish](../../formalization/lean/Graph.lean#L461)
- shared case: [invalid change](../../docs/storage-sync-vectors/merge.json#L3854)

<b>The engine adds an `invalid change` notice.</b>

- app: [invalid changes apply as nothing](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1288)
- Not checked: The count alone does not check the notice kind.

The engine <b>decodes and validates every change that names its current device id before uploading it</b>, whichever program wrote it.

- app: [which invalid changes are sent](../../Nodal/GraphKit/Tests/GraphSyncTests/UnreadableChangesTests.swift#L79) – Of the invalid changes, only those of the device's own id stay behind, until it has another id. Then nothing tells them from those of others.

That includes <b>one which a copy of this database wrote and which a repair or a move sends again</b>.

- app: [which invalid changes are sent](../../Nodal/GraphKit/Tests/GraphSyncTests/UnreadableChangesTests.swift#L79)

<b>Invalid changes of other devices are sent as they are.</b>

- app: [holds back invalid changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2253)
- Not checked: Only the numbers selected for the segment are checked.

So is <b>one that this device wrote under an earlier device id</b>, before `ge sync add`, a merge or a rejoin, since nothing tells it from another device's.

- app: [which invalid changes are sent](../../Nodal/GraphKit/Tests/GraphSyncTests/UnreadableChangesTests.swift#L79)

So is <b>an own change that waits for an update</b>, which this program can't read.

- app: [which invalid changes are sent](../../Nodal/GraphKit/Tests/GraphSyncTests/UnreadableChangesTests.swift#L79)

<b>It keeps back only the one that fails, and sends the others</b>, which can make other devices report it as missing or not sent yet.

- app: [holds back invalid changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2253)
- Not checked: Only what the next segment would hold is checked, not that it is sent.

<b>An `upload blocked` notice names the change, says that this edit isn't syncing, and asks for an update.</b>

- app: [which invalid changes are sent](../../Nodal/GraphKit/Tests/GraphSyncTests/UnreadableChangesTests.swift#L79)
- Not checked: The wording is unchecked.

If the check was wrong, <b>the updated program uploads the change as it is</b>.

- app: [changes held back by mistake](../../Nodal/GraphKit/Tests/GraphSyncTests/UnreadableChangesTests.swift#L125) – A faulty program held back edits that are right, and may have taken them for invalid here too. If the updated one went by what that left behind, nobody else would ever get them.

<a name="no-test-1"></a><b>Version 1 has no repair for one that really is invalid.</b>

- **Nothing checks this.**
- Not checked: Nothing to run: version 1 has no such thing.

## [Unknown operations wait](../../docs/storage-sync-next/unknown-and-invalid-operations.md#unknown-operations-wait)

A change that a reader doesn't fully know is <b>kept as its bytes and applied whole after an upgrade</b>.

- app: [changes that wait for an upgrade](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1075)
- app: [after an upgrade](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1093) – As if an older program had received changes that this one knows.
- Not checked: Storage and replay are checked separately with a simulated upgrade.

Until then the reader <b>doesn't judge its validity or apply any of it, not even the actions that it knows</b>.

- shared case: [change of a newer program](../../docs/storage-sync-vectors/merge.json#L3938) – A change with an unknown action waits and applies as nothing until the program is updated. A tag of it is a tombstone until then.
- shared case: [unknown key with invalid action](../../docs/storage-sync-vectors/operations.json#L1856) – Its action isn't a map.

<b>This includes kind 0.</b> After the upgrade it applies by the ordinary rules, or as nothing if the newer …

- shared case: [kind 0](../../docs/storage-sync-vectors/operations.json#L1576) – The reserved action kind.

After the upgrade it applies by the ordinary rules, <b>or as nothing if the newer program finds it invalid</b>, as on every other device.

- app: [after an upgrade](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1093)

<b>The device never needs the full history to catch up.</b>

- app: [after an upgrade](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1093)
- app: [removal before an add that waits](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1124) – A removal arrives before what it removes, which waits for an update meanwhile.

While changes wait, <b>`ge sync status` and the app show "N changes wait for an update", as one count</b>, since the program can't read which device wrote them, and the engine records …

- ge: [changes that wait](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1776) – By their reasons: an update, or what the error says.
- app: **no test**
- Not checked: Only command output is checked.

… <b>the engine records an `upgrade needed` notice</b>.

- app: [changes that wait for an upgrade](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1075)
- Not checked: Only the number of notices is checked for operations.

After the upgrade, <b>the engine adds an `applied after update` notice, which says which devices' changes then applied</b>.

- app: [update during maintenance](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1121) – Changes that waited for an update apply once the graph can be written.
- app: [after an upgrade](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1093)

<b>It stays until the user dismisses it.</b>

- app: [update during maintenance](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1121)
- Not checked: One additional cycle checks persistence without dismissal.

<a name="no-test-2"></a><b>There is no list of affected nodes.</b>

- **Nothing checks this.**
- Not checked: Nothing to run: version 1 has no such thing.

## [Changing the format later](../../docs/storage-sync-next/unknown-and-invalid-operations.md#changing-the-format-later)

<a name="no-test-3"></a><b>Anything permanent can change only with a new format version</b>, which older readers keep but don't apply until they are upgraded.

- **Nothing checks this.**
- Not checked: Nothing to run: it decides about later versions.

<b>The three permanent keys and the computation of the id stay the same in every version.</b>

- shared case: [version 2 permanent keys](../../docs/storage-sync-vectors/operations.json#L1512) – Format version 2 with the three permanent keys alone. The content of a set-data is replaced by its hash for the id here too.
- shared case: [random missing other version](../../docs/storage-sync-vectors/operations.json#L2973) – The permanent keys are needed in every version.
- shared case: [unknown version with actions of other types](../../docs/storage-sync-vectors/change-ids.json#L179)

<a name="no-test-4"></a>For now, <b>anything new in a change, a further detail included, comes with a new format version</b>.

- **Nothing checks this.**
- Not checked: Nothing to run: it decides about later versions.

<b>Readers keep an unknown action kind or key in a version-1 change until an upgrade</b>, as they do an unknown version, so no edit is lost if a program breaks this rule.

- app: [changes that wait for an upgrade](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1075)
- shared case: [change of a newer program](../../docs/storage-sync-vectors/merge.json#L3938)
- Not checked: No upgrade actually introduces a previously unknown action.

None is needed, because <b>version-1 programs pass on changes byte for byte</b>.

- app: [unknown changes are passed on](../../Nodal/GraphKit/Tests/GraphSyncTests/UnreadableChangesTests.swift#L56) – Only a device with an older program is left when the bucket loses them.

<b>Readers ignore no field.</b>

- shared case: [add node key 4](../../docs/storage-sync-vectors/operations.json#L1696) – Key 4 is of other kinds.
- shared case: [key 8 in action](../../docs/storage-sync-vectors/operations.json#L1624) – Only the operation has a key 8.
- shared case: [key in operation](../../docs/storage-sync-vectors/operations.json#L1608)

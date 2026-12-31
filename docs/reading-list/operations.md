# Operations

[The document](../../docs/storage-sync-next/operations.md) · [All documents](README.md)

<details><summary>5 of 151 rules have no test</summary>

- No program reads an item as a stream, and no declared count can reserve more elements than the window has bytes. [↓](#no-test-1)
- A large change is checked in one pass, which also computes its id, and applied in a second. [↓](#no-test-2)
- … the service `graph-syncd`, if it ever writes a change. [↓](#no-test-3)
- Only the import of a folder writes it. [↓](#no-test-4)
- If the top-level item of a change isn't a map, it counts as one item. [↓](#no-test-5)

</details>

<details><summary>Sections</summary>

- [Mapping commands to changes](#mapping-commands-to-changes)
- [Encoding](#encoding)
- [Decoding](#decoding)
- [The operation map](#the-operation-map)
- [The id of a change](#the-id-of-a-change)
- [The import flag](#the-import-flag)
- [Actions](#actions)
  - [Tags and lists of tags](#tags-and-lists-of-tags)
  - [Add node](#add-node)
  - [Set data](#set-data)
- [Limits](#limits)

</details>

<b>Every change is one entry of the log.</b>

- ge: [read, in formalization/import/result.py](../../formalization/import/result.py#L34)
- ge: [writes a change as one operation](../../cli/src/DAL/Log/StoreSpec.hs#L61)
- app: [one change is one operation](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L436)

<b>Every device applies a change whole, in one transaction, or not at all.</b>

- ge: [writes nothing when nothing changes, or when the change fails](../../cli/src/DAL/Log/StoreSpec.hs#L124)
- app: [undoes only the change that fails](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1210) – A change that fails half-way leaves nothing of itself.
- Not checked: Rollback is exercised on local failure and upgrade, without concurrent observers.

<b>No device sees part of a change or bases an edit on part of one.</b>

- ge: **no test**
- app: [undoes only the change that fails](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1210)
- Not checked: The test covers only a change that fails.

<b>A change's actions apply in array order</b>, so an action may remove a tag that an earlier action of the same change added.

- ge: [names what the same change created by its index, and leaves no tombstone](../../cli/src/DAL/Log/StoreSpec.hs#L105)
- shared case: [own tag removed](../../docs/storage-sync-vectors/merge.json#L312) – A change removes what it added itself, and adds it again.
- Not checked: The final facts alone do not establish the order of every action.

<b>It is named by a hash of its bytes</b>, its id.

- shared case: [two actions](../../docs/storage-sync-vectors/change-ids.json#L137)

<b>Its bytes never change, whoever stores or sends them</b>.

- ge: **no test**
- app: [large changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1363) – A change over the item cap is written in rows, and the same bytes come out of them on both sides.
- app: [changes that wait for an upgrade](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1075)
- app: [unknown changes are passed on](../../Nodal/GraphKit/Tests/GraphSyncTests/UnreadableChangesTests.swift#L56) – Only a device with an older program is left when the bucket loses them.

<b>A device passes on a received change as its bytes</b>, so fields and action kinds that newer programs added survive passing through older devices.

- app: [unknown changes are passed on](../../Nodal/GraphKit/Tests/GraphSyncTests/UnreadableChangesTests.swift#L56)

## [Mapping commands to changes](../../docs/storage-sync-next/operations.md#mapping-commands-to-changes)

<b>One command is one change</b>, and so is one user action in the app.

- ge: [runs tag, mg and a command with a URL in two paths, each as one operation](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1983)
- Not checked: Only selected commands are counted.

… <b>one user action in the app</b>.

- app: [an action is one change](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L550) – Whatever ends the app, and on every other device, an action is there whole or not at all.

<b>Each command of a `;` sequence is its own change.</b>

- ge: [makes a change of each command of a line and each target of at, up to one that fails](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1917)

`at p cmd` runs `cmd` at each target of `p`, <b>as a change of its own for each target</b>.

- ge: [makes a change of each command of a line and each target of at, up to one that fails](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1917)

<b>A URL import belongs to the change of the command that names the URL.</b>

- ge: [imports a URL in the operation of the command that has it](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1788)

<b>Inside `at`, each target's import belongs to that target's change.</b>

- ge: [imports the URL of sd and swd in their one operation](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1998)
- Not checked: Only one target at a time is checked.

<b>A URL in the path of `at` itself is imported in a change of its own, before the targets are run.</b>

- ge: [stores what at imports from a URL before the transaction that imports it](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1288)
- Not checked: That it is a change of its own is unchecked.

So <b>a failed command leaves nothing in the log</b>.

- ge: [imports a URL in the operation of the command that has it](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1788)

## [Encoding](../../docs/storage-sync-next/operations.md#encoding)

Each field states its own type where it is defined, and <b>a known field of another type makes its change invalid</b>.

- shared case: [device false](../../docs/storage-sync-vectors/operations.json#L1980) – No known field can be false.
- shared case: [counter false](../../docs/storage-sync-vectors/operations.json#L2015) – No known field can be false.
- shared case: [set data content false](../../docs/storage-sync-vectors/operations.json#L2246) – No known field can be false.

Encoders use the deterministic encoding of RFC 8949 section 4.2.1: <b>shortest form, definite lengths, and unique map keys in ascending bytewise order of their encodings</b>.

- shared case: [mixed keys](../../docs/storage-sync-vectors/cbor-and-clocks.json#L111)
- shared case: [uint64 max](../../docs/storage-sync-vectors/cbor-and-clocks.json#L106)
- shared case: [large import](../../docs/storage-sync-vectors/operations.json#L1419) – An import of three actions of which two are at the item cap.

<b>Both implementations therefore produce identical bytes for the same change</b>, and shared test vectors pin this.

- shared case: [operations](../../docs/storage-sync-vectors/operations.json#L10)

## [Decoding](../../docs/storage-sync-next/operations.md#decoding)

That means <b>definite lengths</b>, arguments in shortest form, map keys sorted bytewise and unique, valid UTF-8, …

- shared case: [indefinite array](../../docs/storage-sync-vectors/cbor-and-clocks.json#L133)
- shared case: [indefinite bytes](../../docs/storage-sync-vectors/cbor-and-clocks.json#L138)
- shared case: [indefinite map](../../docs/storage-sync-vectors/operations.json#L3009) – A map of indefinite length.

… <b>arguments in shortest form</b> …

- shared case: [non shortest negative](../../docs/storage-sync-vectors/cbor-and-clocks.json#L163)
- shared case: [non shortest tag](../../docs/storage-sync-vectors/cbor-and-clocks.json#L168)
- shared case: [non shortest length](../../docs/storage-sync-vectors/cbor-and-clocks.json#L153)
- shared case: [long form action count](../../docs/storage-sync-vectors/operations.json#L3021) – An action count in more bytes than it needs.

… <b>map keys sorted bytewise and unique</b> …

- shared case: [mixed keys length first](../../docs/storage-sync-vectors/cbor-and-clocks.json#L243)
- shared case: [duplicate keys](../../docs/storage-sync-vectors/cbor-and-clocks.json#L238)
- shared case: [unsorted keys](../../docs/storage-sync-vectors/operations.json#L2997) – Key 1 before key 0.

… <b>valid UTF-8</b> …

- shared case: [surrogate under unknown key](../../docs/storage-sync-vectors/operations.json#L3051) – Text that no field needs is checked too.
- shared case: [utf8 overlong nul](../../docs/storage-sync-vectors/cbor-and-clocks.json#L298)
- shared case: [utf8 above largest](../../docs/storage-sync-vectors/cbor-and-clocks.json#L323)

… <b>no trailing bytes</b> …

- shared case: [trailing byte](../../docs/storage-sync-vectors/operations.json#L2985) – A byte after a valid operation.
- shared case: [truncated](../../docs/storage-sync-vectors/cbor-and-clocks.json#L258)

<b>Two map keys are the same only if their encodings are</b>, so 1, 1.0 and `true` are three keys, and 0.0 and −0.0 are two.

- shared case: [keys both zeros](../../docs/storage-sync-vectors/cbor-and-clocks.json#L116)
- shared case: [keys 1 true 1.0](../../docs/storage-sync-vectors/cbor-and-clocks.json#L121)

<b>The reader reads the permanent keys first</b>, and then, if it knows the format version, the other fields.

- shared case: [random missing other version](../../docs/storage-sync-vectors/operations.json#L2973) – The permanent keys are needed in every version.
- shared case: [version 2 invalid actions](../../docs/storage-sync-vectors/operations.json#L1552) – Format version 2 with actions that version 1 refuses: no node, no kind, a kind that is too large, tags out of order, and content that is another than the hash says or is text.

No rule looks at what a tag means, so <b>a tag with any well-formed content is well formed</b>, also a bignum (tags 2 and 3) that would fit a plain integer or has leading zeros.

- shared case: [tag 2 small](../../docs/storage-sync-vectors/operations.json#L1752) – Tag 2 is for big integers, but no rule looks at what a tag means. The integer would fit a plain one.
- shared case: [tag 3 leading zeros](../../docs/storage-sync-vectors/operations.json#L1776) – Tag 3 is for big integers, but no rule looks at what a tag means. Its bytes have leading zeros.
- shared case: [tag 2 no bytes](../../docs/storage-sync-vectors/operations.json#L1760) – Tag 2 is for big integers, but no rule looks at what a tag means. It has no bytes.

<b>Depth counts arrays, maps and tags.</b>

- shared case: [depth 16](../../docs/storage-sync-vectors/operations.json#L1904) – The deepest nesting allowed, under an unknown key: 15 arrays in the operation's map.
- shared case: [depth 17](../../docs/storage-sync-vectors/operations.json#L3057) – An unknown key nested one level too deep.
- shared case: [depth 17 tags](../../docs/storage-sync-vectors/cbor-and-clocks.json#L348)

A program decodes a change larger than the item cap one item at a time, each at its depth, <b>from a window of the next bytes, as many as the item cap</b> (see Limits), copied across its stored rows.

- ge: [gives the same result wherever a window ends](../../cli/src/DAL/Log/Operation.hs#L640)
- app: [windows give the same result](../../Nodal/GraphKit/Tests/GraphLogTests/OperationTests.swift#L27) – Every place where an item can cross the end of a small window.
- app: [rows of any size](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1388) – A program may divide a change into rows as it likes.
- Not checked: The read bound does not measure peak allocation.

<b>An item that doesn't end within the window is over the cap.</b>

- app: [windows give the same result](../../Nodal/GraphKit/Tests/GraphLogTests/OperationTests.swift#L27)
- shared case: [action over item cap](../../docs/storage-sync-vectors/operations.json#L3075) – An action one byte longer than the item cap.

<a name="no-test-1"></a><b>No program reads an item as a stream</b>, and no declared count can reserve more elements than the window has bytes.

- **Nothing checks this.**
- Not checked: It is about how the readers are written.

… <b>no declared count can reserve more elements than the window has bytes</b>.

- shared case: [count in item too large](../../docs/storage-sync-vectors/operations.json#L3069) – An array inside a value announces 2^40 elements.
- Not checked: Rejection does not measure the allocation.

The headers of the change's map and of a top-level value that is an array, such as its action array, are not items: <b>an action array may count more actions than the window has bytes</b>, since its actions are read one at a time, and its count is bounded only by …

- shared case: [more actions than window bytes](../../docs/storage-sync-vectors/operations.json#L2869) – 4,128,769 actions that are integers. The item cap doesn't limit the count of an action array, so the operation has an id.
- shared case: [action count too large](../../docs/storage-sync-vectors/operations.json#L3063) – 2^40 actions are announced and one follows.

<a name="no-test-2"></a><b>A large change is checked in one pass, which also computes its id, and applied in a second.</b>

- **Nothing checks this.**
- Not checked: It is about how the readers are written. The tests of large changes see only the result.

Whether a float has a shorter form is decided <b>without converting a NaN</b>, since hardware conversion quiets a signalling NaN.

- shared case: [nan signalling float64 high drop](../../docs/storage-sync-vectors/cbor-and-clocks.json#L61)
- shared case: [nan signalling float32](../../docs/storage-sync-vectors/cbor-and-clocks.json#L46)
- Not checked: The resulting bits are checked, not the conversion path.

A NaN has a shorter form when <b>the mantissa bits that the shorter width drops are all zero</b>: 29 bits from float64 to float32, and 13 from float32 to float16.

- shared case: [non shortest nan signalling float64](../../docs/storage-sync-vectors/cbor-and-clocks.json#L198)
- shared case: [non shortest nan quiet float32](../../docs/storage-sync-vectors/cbor-and-clocks.json#L183)
- shared case: [nan quiet float64](../../docs/storage-sync-vectors/cbor-and-clocks.json#L51)

<b>The shorter form keeps its sign and the remaining payload bits.</b>

- shared case: [nan signalling float16](../../docs/storage-sync-vectors/cbor-and-clocks.json#L36)
- Not checked: Round trips check preservation but not shortening on output.

<b>Any other float has a shorter form when it converts to the shorter width and back to the same value.</b>

- shared case: [non shortest float32](../../docs/storage-sync-vectors/cbor-and-clocks.json#L173)
- shared case: [non shortest float64](../../docs/storage-sync-vectors/cbor-and-clocks.json#L178)
- shared case: [float32](../../docs/storage-sync-vectors/cbor-and-clocks.json#L21)

In a version-1 change, every known field must have the type and meet the conditions stated below, and <b>every field that is not optional must be present</b>.

- shared case: [device missing](../../docs/storage-sync-vectors/operations.json#L1973) – No device.
- shared case: [zone missing](../../docs/storage-sync-vectors/operations.json#L2043) – No zone.
- shared case: [remove edge removed missing](../../docs/storage-sync-vectors/operations.json#L2141) – Key 4 is missing.
- shared case: [set data replaces missing](../../docs/storage-sync-vectors/operations.json#L2253) – Key 5 is missing.

<b>An action kind must be a uint below 2^63</b>, of any action, known or not.

- shared case: [kind negative](../../docs/storage-sync-vectors/operations.json#L2512) – A kind that is negative.
- shared case: [kind 2^63](../../docs/storage-sync-vectors/operations.json#L2519) – No kind is 2^63 or more, known or not.
- shared case: [kind largest](../../docs/storage-sync-vectors/operations.json#L1600) – Kind 2^63 - 1.

<b>A value under an unknown key may have any type.</b>

- shared case: [values of other types](../../docs/storage-sync-vectors/operations.json#L1824) – Values of every type under unknown keys.

<b>A map key that is not an unsigned integer</b>, in the change or in an action, is a key the reader does not know.

- shared case: [keys of other types](../../docs/storage-sync-vectors/operations.json#L1800) – Keys that aren't unsigned integers. They sort by the bytes of their encodings.

<b>Which keys of an action are known depends on its kind</b>: key 4 of an add-edge is unknown.

- shared case: [add node key 4](../../docs/storage-sync-vectors/operations.json#L1696) – Key 4 is of other kinds.
- shared case: [remove node key 5](../../docs/storage-sync-vectors/operations.json#L1720) – Key 5 is of other kinds.
- shared case: [add edge key 6](../../docs/storage-sync-vectors/operations.json#L1656) – Key 6 is of other kinds.

<b>If the kind is missing or malformed, only the keys that no version-1 action uses are unknown.</b>

- shared case: [kind missing other keys](../../docs/storage-sync-vectors/operations.json#L2498) – Without a kind, the keys that some action uses aren't unknown.
- shared case: [unknown key with text kind](../../docs/storage-sync-vectors/operations.json#L1880) – The same with a malformed kind.
- shared case: [unknown key without kind](../../docs/storage-sync-vectors/operations.json#L1872) – Without a kind, the keys that no action uses are unknown.

## [The operation map](../../docs/storage-sync-next/operations.md#the-operation-map)

<b>format version: `1`</b>

- shared case: [add edge](../../docs/storage-sync-vectors/operations.json#L12) – One add-edge. The label is a node.
- shared case: [version 0](../../docs/storage-sync-vectors/operations.json#L1560) – Format version 0, which nothing defines.

<b>device: the device id of the database that wrote it</b>

- ge: [writes a change as one operation](../../cli/src/DAL/Log/StoreSpec.hs#L61)
- app: [one change is one operation](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L436)
- shared case: [device short](../../docs/storage-sync-vectors/operations.json#L2267) – A device of 15 bytes.
- shared case: [device long](../../docs/storage-sync-vectors/operations.json#L2274) – A device of 17 bytes.

<b>previous: the id of the change that the same database wrote before this one; absent in the first</b> one that a database writes

- ge: [read, in formalization/import/result.py](../../formalization/import/result.py#L34)
- ge: [writes a change as one operation](../../cli/src/DAL/Log/StoreSpec.hs#L61)
- app: [one change is one operation](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L436)

<b>clock: wall · int</b>

- shared case: [wall before 1970](../../docs/storage-sync-vectors/operations.json#L164) – The clock of a change can be negative.
- shared case: [wall float](../../docs/storage-sync-vectors/operations.json#L2323) – A known field that holds a float.
- shared case: [wall missing](../../docs/storage-sync-vectors/operations.json#L1994) – No wall.

<b>clock: counter, below 2^32</b>

- shared case: [counter 2^32](../../docs/storage-sync-vectors/operations.json#L2344) – The counter is below 2^32.
- shared case: [counter negative](../../docs/storage-sync-vectors/operations.json#L2337) – A known field that holds a negative integer.
- shared case: [counter missing](../../docs/storage-sync-vectors/operations.json#L2008) – No counter.

<b>random bytes, drawn anew for each change</b>

- ge: [gives the changes of two copies different ids](../../cli/src/DAL/Log/StoreSpec.hs#L467)
- app: [equal edits are two changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L500) – Two edits that are the same but for their random bytes.
- model: [the same edit again after a restored disk](../../formalization/test_change_sets.py#L962) – The device's clock state is ahead, so the time of its next edit doesn't depend on when it is made.
- Not checked: Different ids do not prove random generation.

In every format version, a change is a map in which <b>key 0 is the format version, a uint below 2^63</b>, key 5 is the array of actions, of any types, and key 7 holds exactly 8 random bytes.

- shared case: [version 2^63](../../docs/storage-sync-vectors/operations.json#L2919) – Format versions are below 2^63.
- shared case: [version largest](../../docs/storage-sync-vectors/operations.json#L1568) – Format version 2^63 - 1.
- shared case: [version missing](../../docs/storage-sync-vectors/operations.json#L2895) – No format version.

… <b>key 5 is the array of actions, of any types</b> …

- shared case: [version 2 other types](../../docs/storage-sync-vectors/operations.json#L1488) – Format version 2 with values that version 1 refuses under its own keys, and actions that aren't maps.
- shared case: [actions missing](../../docs/storage-sync-vectors/operations.json#L2925) – No actions.
- shared case: [actions tagged](../../docs/storage-sync-vectors/operations.json#L2943) – An array in a tag isn't an array.

… <b>key 7 holds exactly 8 random bytes</b>.

- shared case: [random long](../../docs/storage-sync-vectors/operations.json#L2961) – 9 random bytes.
- shared case: [random short](../../docs/storage-sync-vectors/operations.json#L2955) – 7 random bytes.
- shared case: [random missing other version](../../docs/storage-sync-vectors/operations.json#L2973)

<b>It orders nothing and names nothing, and two databases may write under one device id.</b>

- ge: [gives the changes of two copies different ids](../../cli/src/DAL/Log/StoreSpec.hs#L467)
- app: [equal edits are two changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L500)
- Not checked: Copies are checked, but ordering by device is not isolated.

While the programs have no version numbers that anyone raises, the version is <b>the first 8 digits of the newest commit that the build has in common with `main`</b>, with a `+` after it if the program's source files differed from that commit: `ge 48ab4576+`.

- ge: [names the commit, and says whether sources differ from it](../../cli/src/Utils/ProgramAtBuild.hs#L67)
- app: [write commit](../../Nodal/GraphKit/Tests/GraphLogStoreTests/ProgramTextTests.swift#L36) – The script of the app's build phase, in a repository like this one.

… <b>with a `+` after it if the program's source files differed</b> …

- ge: [names the commit, and says whether sources differ from it](../../cli/src/Utils/ProgramAtBuild.hs#L67)
- app: [write commit](../../Nodal/GraphKit/Tests/GraphLogStoreTests/ProgramTextTests.swift#L36)

<b>A build that doesn't know its commit writes its version number</b>, for an app with the build number (`nodal 1.0 (57)`), and one without either …

- ge: **no test**
- app: [text of a bundle](../../Nodal/GraphKit/Tests/GraphLogStoreTests/ProgramTextTests.swift#L20)

… <b>one without either writes only the program's name</b>.

- ge: [names the commit, and says whether sources differ from it](../../cli/src/Utils/ProgramAtBuild.hs#L67)
- app: [text](../../Nodal/GraphKit/Tests/GraphLogStoreTests/ProgramTextTests.swift#L6)

<b>The apps on iOS and the Mac are called `nodal`</b>, and the service `graph-syncd`, if it ever writes a change.

- ge: **no test**
- app: [changes name the build](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L196) – The app has the commit if it was built in the repository, and its version otherwise.

<a name="no-test-3"></a>… <b>the service `graph-syncd`, if it ever writes a change</b>.

- **Nothing checks this.**
- Not checked: It writes none in version 1.

<b>Readers accept any text and base nothing on it</b>.

- shared case: [program line end and nul](../../docs/storage-sync-vectors/operations.json#L1230) – Control characters are text too.
- shared case: [program empty](../../docs/storage-sync-vectors/operations.json#L1161) – Readers accept any text.
- shared case: [only the programs differ](../../docs/storage-sync-vectors/merge.json#L2786) – The ids decide, and each change counts.

By convention, <b>programs choose a text of at most 64 bytes</b>.

- ge: **no test**
- app: [text](../../Nodal/GraphKit/Tests/GraphLogStoreTests/ProgramTextTests.swift#L6)

<b>An encoder doesn't enforce that.</b>

- shared case: [program 65 bytes](../../docs/storage-sync-vectors/operations.json#L1184) – Programs choose a text of at most 64 bytes, but readers accept a longer one, and encoders write it.
- shared case: [program 300 bytes](../../docs/storage-sync-vectors/operations.json#L1207) – As above, with a length in two bytes.

Zone is what the device's <b>local time was ahead of UTC at the moment when it wrote the change, in whole minutes</b>.

- ge: [writes its version and the time zone into every change](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L178)
- app: [zone of a change](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1043)

<b>Any seconds are dropped</b>, and for a negative offset a writer may round either way, since readers take the number as it is.

- ge: [writes its version and the time zone into every change](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L178)
- app: [zone of a change](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1043)

It must be <b>above −1,440 and below 1,440</b>, or the change is invalid.

- shared case: [zone 1440](../../docs/storage-sync-vectors/operations.json#L2407) – A zone is below 1,440.
- shared case: [zone minus 1440](../../docs/storage-sync-vectors/operations.json#L2414) – A zone is above -1,440.
- shared case: [zone largest](../../docs/storage-sync-vectors/operations.json#L1115) – A zone is below 1,440.
- shared case: [zone smallest](../../docs/storage-sync-vectors/operations.json#L1138) – A zone is above -1,440.

<b>It never adjusts the clock or the times of nodes.</b>

- shared case: [times with zones](../../docs/storage-sync-vectors/merge.json#L3618) – A zone changes no node's times.
- shared case: [given times with zones](../../docs/storage-sync-vectors/merge.json#L3689) – Nor the times that add-nodes give, and how they are clamped.
- Not checked: Node times are compared directly, but the clock is not compared across zones.

<b>Every change has both, those of an import included.</b>

- ge: [names the program in every change, imports included](../../cli/src/DAL/Log/StoreSpec.hs#L735)
- app: [zone of a change](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1043)
- shared case: [import without program](../../docs/storage-sync-vectors/operations.json#L2372) – An import has a program too.
- shared case: [import without zone](../../docs/storage-sync-vectors/operations.json#L2379) – An import has a zone too.

<b>It never orders or blocks anything.</b>

- ge: **no test**
- app: [any order](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L852) – A change applies whatever is missing before it, and only once.

<b>A malformed one makes the change invalid.</b>

- shared case: [previous short](../../docs/storage-sync-vectors/operations.json#L2288) – A previous id of 15 bytes.
- shared case: [previous null](../../docs/storage-sync-vectors/operations.json#L2295) – The first operation of a database leaves it out.

So <b>it goes on when the database takes a new device id</b>, and a copy goes on from the same change as the original.

- ge: **no test**
- app: [goes on under a new ID](../../Nodal/GraphKit/Tests/GraphSyncTests/PreviousChangeTests.swift#L25) – It belongs to the database, and not to the device id. A copy goes on from the same change.

… <b>a copy goes on from the same change as the original</b>.

- ge: [gives the changes of two copies different ids](../../cli/src/DAL/Log/StoreSpec.hs#L467)
- app: **no test**

<b>The import flag is `true` on a change of an import and absent otherwise.</b>

- app: [receive run, in formalization/stores/compare.py](../../formalization/stores/compare.py#L415)
- shared case: [import](../../docs/storage-sync-vectors/operations.json#L1034) – An import, with key 6.
- shared case: [add edge](../../docs/storage-sync-vectors/operations.json#L12)
- Not checked: The generated writes check the supplied flag, not which commands request it.

<b>Any other value, `false` included, makes the change invalid</b>, since it would be a second encoding of a change that isn't an import.

- shared case: [import false](../../docs/storage-sync-vectors/operations.json#L2022) – No known field can be false.
- shared case: [import 1](../../docs/storage-sync-vectors/operations.json#L2351) – The import flag is only ever true.
- shared case: [import null](../../docs/storage-sync-vectors/operations.json#L2358) – As above.

<b>A change with no actions is valid.</b>

- shared case: [no actions](../../docs/storage-sync-vectors/operations.json#L1016) – Valid, though no writer writes it.

<b>Writers don't write one.</b>

- ge: [writes nothing when nothing changes, or when the change fails](../../cli/src/DAL/Log/StoreSpec.hs#L124)
- app: [nothing changed or failed writes nothing](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L522)

<b>No field names a graph</b> (see Identifiers and clocks: Identifiers).

- shared case: [add edge](../../docs/storage-sync-vectors/operations.json#L12)
- shared case: [set data inline](../../docs/storage-sync-vectors/operations.json#L654) – The 5 bytes "hello", carried inline. The id is computed with their hash in their place.
- Not checked: Canonical field sets are pinned for sample changes.

<b>No field holds a device's name</b>, so a renamed device shows its new name on every version it ever wrote.

- shared case: [largest integers](../../docs/storage-sync-vectors/operations.json#L1299) – Every integer at its largest, and indexes at each width of their encoding.
- Not checked: The vectors have every field of a change, and none has a name.

… <b>a renamed device shows its new name on every version it ever wrote</b>.

- ge: [tells devices apart whose names look the same](../../cli/src/DAL/Log/StoreSpec.hs#L565)
- app: **no test**
- Not checked: No test renames a device.

## [The id of a change](../../docs/storage-sync-next/operations.md#the-id-of-a-change)

`A` is <b>the SHA-256 hash of the encoded actions, one after another, without the header of their array</b>.

- shared case: [no actions](../../docs/storage-sync-vectors/change-ids.json#L4)
- shared case: [two actions](../../docs/storage-sync-vectors/change-ids.json#L137)
- shared case: [two actions in the other order](../../docs/storage-sync-vectors/change-ids.json#L144)

In an action that is a map with the unsigned integer 5 under key 0 (the encoded byte `05`) and a byte string under key 4, <b>those bytes are first replaced by their SHA-256 hash</b>, a byte string of 32 bytes.

- shared case: [inline content](../../docs/storage-sync-vectors/change-ids.json#L95)
- shared case: [content that is a hash](../../docs/storage-sync-vectors/change-ids.json#L116)
- shared case: [empty inline content](../../docs/storage-sync-vectors/change-ids.json#L102)

<b>A float 5.0 or a tagged 5 there replaces nothing.</b>

- app: [kinds that are nearly set data](../../Nodal/GraphKit/Tests/GraphLogTests/OperationTests.swift#L133) – Only an unsigned 5 under key 0 has the content count as its hash, in every version.
- shared case: [v2 float kind](../../docs/storage-sync-vectors/operations.json#L1528) – The same with kind 5.0, for which nothing is replaced.
- shared case: [v2 tagged kind](../../docs/storage-sync-vectors/operations.json#L1536) – The same with a 5 in a tag. Nothing is replaced either.

<b>The rule is the same for a change of any version, and for an action that is invalid.</b>

- shared case: [v2 uint kind](../../docs/storage-sync-vectors/operations.json#L1520) – Kind 5 with content and nothing else, neither a node nor a hash. The content is replaced by its hash for the id.
- shared case: [invalid content that differs from its hash](../../docs/storage-sync-vectors/change-ids.json#L123)

The id is <b>the first 16 bytes of the SHA-256 hash of the change's map</b>, encoded with the byte string `A` (32 bytes) under key 5 in place of the actions.

- shared case: [300 actions](../../docs/storage-sync-vectors/change-ids.json#L151)
- shared case: [another zone](../../docs/storage-sync-vectors/change-ids.json#L53)
- shared case: [unknown key in the map](../../docs/storage-sync-vectors/change-ids.json#L165)

<b>A writer therefore hashes each action as it makes it, and the small rest at the end</b>, when it knows the number of actions.

- ge: **no test**
- app: [operation](../../Nodal/GraphKit/Tests/GraphLogTests/OperationVectorTests.swift#L12)
- Not checked: The incremental result is checked outside the actual store write.

<b>Bytes that aren't well formed, that aren't a map, or that lack one of the three permanent keys in its type have no id.</b>

- shared case: [no id](../../docs/storage-sync-vectors/change-ids.json#L186)
- shared case: [random text](../../docs/storage-sync-vectors/operations.json#L2967) – Random bytes that are text.

<b>A reader skips such an entry alone</b> (see Object storage: How readers check a segment).

- app: [invalid segments and changes without an ID](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1312)
- shared case: [operations without an id](../../docs/storage-sync-vectors/operations.json#L3406) – An array, no bytes and a cut operation between two valid ones, which apply.

## [The import flag](../../docs/storage-sync-next/operations.md#the-import-flag)

The import flag says that <b>the change's clock counts for no node's times</b>.

- shared case: [import without times](../../docs/storage-sync-vectors/merge.json#L3145) – An import gives no times of its own.
- shared case: [import with times](../../docs/storage-sync-vectors/merge.json#L3209) – The earliest time given is the creation, the latest the modification. The date of the file counts for nothing.

<b>Only the import of node files sets it.</b>

- ge: [read, in formalization/import/result.py](../../formalization/import/result.py#L34)
- ge: [carries over nodes, edges, data, times, types and URLs](../../cli/src/Graph/Import/NodeFilesSpec.hs#L76)
- Not checked: Node times expose missing import treatment, but other commands could set the flag.

<b>`mg` does not.</b>

- ge: [flags no change of a command as an import of node files, such as one of mg or :import](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1870)

<b>The import of an ordinary folder doesn't either.</b>

- ge: [gives what :import creates the dates of the files, and finds it by any twin](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1028)
- Not checked: The modification time indirectly checks that the folder import uses the change clock.

<b>The change's timestamp still orders it.</b>

- shared case: [conflict with an import](../../docs/storage-sync-vectors/merge.json#L1880) – The time of an import counts for no node's times, but for the order of the contents, like that of any other change.

## [Actions](../../docs/storage-sync-next/operations.md#actions)

<b>An action is a map whose key 0 is its kind</b>:

- shared case: [action not map](../../docs/storage-sync-vectors/operations.json#L2484) – An action that is an array.
- shared case: [kind missing](../../docs/storage-sync-vectors/operations.json#L2491) – An action without a kind.

<b>1 · add edge</b>

- shared case: [add edge](../../docs/storage-sync-vectors/operations.json#L12)
- shared case: [add edge source missing](../../docs/storage-sync-vectors/operations.json#L2057) – Key 1 is missing.
- shared case: [add edge label false](../../docs/storage-sync-vectors/operations.json#L2078) – No known field can be false.
- shared case: [add edge sink missing](../../docs/storage-sync-vectors/operations.json#L2085) – Key 3 is missing.

<b>2 · remove edge</b>

- shared case: [remove edge](../../docs/storage-sync-vectors/operations.json#L340) – Tags of two other changes, ordered by their ids and then by their indexes.
- shared case: [remove edge source false](../../docs/storage-sync-vectors/operations.json#L2106) – No known field can be false.
- shared case: [remove edge label missing](../../docs/storage-sync-vectors/operations.json#L2113) – Key 2 is missing.
- shared case: [remove edge sink false](../../docs/storage-sync-vectors/operations.json#L2134) – No known field can be false.
- shared case: [remove edge removed missing](../../docs/storage-sync-vectors/operations.json#L2141)

<b>3 · add node</b>

- shared case: [add node](../../docs/storage-sync-vectors/operations.json#L87) – One add-node without a time.
- shared case: [add node node missing](../../docs/storage-sync-vectors/operations.json#L2155) – Key 1 is missing.

<b>4 · remove node</b>

- shared case: [delete node](../../docs/storage-sync-vectors/operations.json#L944) – The edges of a node, its data and the node.
- shared case: [remove node node false](../../docs/storage-sync-vectors/operations.json#L2190) – No known field can be false.
- shared case: [remove node removed missing](../../docs/storage-sync-vectors/operations.json#L2197) – Key 4 is missing.

<b>5 · set data</b>

- shared case: [set data inline](../../docs/storage-sync-vectors/operations.json#L654)
- shared case: [set data node missing](../../docs/storage-sync-vectors/operations.json#L2211) – Key 1 is missing.
- shared case: [set data hash missing](../../docs/storage-sync-vectors/operations.json#L2225) – Key 2 is missing.

<b>NIDs are text strings.</b>

- shared case: [edge source bytes](../../docs/storage-sync-vectors/operations.json#L2533) – A node id as a byte string.
- shared case: [node not ascii](../../docs/storage-sync-vectors/operations.json#L2568) – A node id of 12 characters and 13 bytes.

<b>A version-1 reader treats it as a kind that it doesn't know.</b>

- shared case: [kind 0](../../docs/storage-sync-vectors/operations.json#L1576) – The reserved action kind.

### [Tags and lists of tags](../../docs/storage-sync-next/operations.md#tags-and-lists-of-tags)

A tag names what one action created: the id of its change, and <b>the action's index in it, counted from 0</b>. In a list of tags it is encoded as `[change id (bytes(16)), index (uint)]`.

- ge: [names what the same change created by its index, and leaves no tombstone](../../cli/src/DAL/Log/StoreSpec.hs#L105)
- shared case: [two tags of one edge](../../docs/storage-sync-vectors/merge.json#L259) – One change adds an edge twice.

In a list of tags it is <b>encoded as `[change id (bytes(16)), index (uint)]`</b>.

- shared case: [tag short id](../../docs/storage-sync-vectors/operations.json#L2771) – An id of 15 bytes.
- shared case: [tag index 2^63](../../docs/storage-sync-vectors/operations.json#L2785) – The index of a tag is below 2^63.
- shared case: [tag three elements](../../docs/storage-sync-vectors/operations.json#L2757) – A tag with another element.
- shared case: [remove edge](../../docs/storage-sync-vectors/operations.json#L340)

<b>A tag of the same change is encoded as the index alone</b>, a uint, since a change can't contain its own id.

- shared case: [tag own in array](../../docs/storage-sync-vectors/operations.json#L2764) – A tag of the same operation is the index alone.
- shared case: [removes its own add](../../docs/storage-sync-vectors/operations.json#L405) – An action that removes a tag which an earlier action of the same operation added. Such a tag is the index alone.

<b>That index must be below the index of the action</b> whose list it is in, or the change is invalid.

- proof: [Change.checks iff](../../formalization/lean/Graph.lean#L701)
- shared case: [own tag of the action itself](../../docs/storage-sync-vectors/operations.json#L2708) – An action can't list its own tag.
- shared case: [own tag of a later action](../../docs/storage-sync-vectors/operations.json#L2722) – An action can't list the tag of a later one.
- shared case: [replaces the version it writes](../../docs/storage-sync-vectors/operations.json#L2736) – The rule for tags of the same operation holds in a replaces list too.

<b>Whether the named action creates anything isn't checked.</b>

- shared case: [own tag of a removal](../../docs/storage-sync-vectors/operations.json#L623) – Whether the named action creates anything isn't checked.
- shared case: [index that does not exist](../../docs/storage-sync-vectors/merge.json#L519) – A tag of a change that has no such action needs no tombstone once the change is there.

A list of tags is in <b>ascending bytewise order of the encoded tags</b>, with no duplicates.

- shared case: [removed unsorted id](../../docs/storage-sync-vectors/operations.json#L2666) – Tags are ordered by the bytes of the ids.
- shared case: [removed unsorted index](../../docs/storage-sync-vectors/operations.json#L2673) – Then by index.
- shared case: [removed own after other](../../docs/storage-sync-vectors/operations.json#L2680) – A tag of the same operation comes before those of others.
- shared case: [replaces unsorted](../../docs/storage-sync-vectors/operations.json#L2792) – Its order is that of removed tags.

… <b>with no duplicates</b>.

- ge: [writes lists of tags in order, each tag once](../../cli/src/DAL/Log/Operation.hs#L665)
- app: [lists are written in order](../../Nodal/GraphKit/Tests/GraphLogTests/OperationTests.swift#L71)
- shared case: [removed duplicate](../../docs/storage-sync-vectors/operations.json#L2694) – A tag is listed once.
- shared case: [removed own duplicate](../../docs/storage-sync-vectors/operations.json#L2701) – Also a tag of the same operation.

<b>The list may be empty.</b>

- shared case: [remove edge no tags](../../docs/storage-sync-vectors/operations.json#L379) – An empty list of removed tags.

Removed tags and replaces lists <b>may name tags and data versions that have not arrived yet, or that never appear</b>.

- shared case: [tag that never arrives](../../docs/storage-sync-vectors/merge.json#L475) – It stays as a tombstone.
- shared case: [data replaced](../../docs/storage-sync-vectors/merge.json#L1206) – The later version is the only one.

<b>A replaces list may also name data versions of other nodes</b>.

- shared case: [replaces version of another node](../../docs/storage-sync-vectors/operations.json#L872) – The second set-data replaces the version that the first one writes to another node. This is tolerated.
- shared case: [replaces another node](../../docs/storage-sync-vectors/merge.json#L1960) – A replaces list kills the version of another node. No writer does this. The other node isn't touched.

<b>A replaces list may also name data versions of other nodes. This is tolerated, but no writer does it</b>.

- shared case: [data of another node](../../docs/storage-sync-vectors/writer-tags.json#L147) – The version is another node's.
- Not checked: Only live versions are checked.

<b>Such a list can kill any tag</b>, the change stays valid, and it does not touch the other nodes for node times …

- shared case: [replaces an edge](../../docs/storage-sync-vectors/merge.json#L2027) – A replaces list kills the tag of an edge.

… <b>it does not touch the other nodes for node times or for the checks after a deletion</b>.

- shared case: [replaces another node](../../docs/storage-sync-vectors/merge.json#L1960)
- Not checked: Deletion checks are not compared.

### [Add node](../../docs/storage-sync-next/operations.md#add-node)

The field is <b>key 5, and its value is `[wall (int), counter (uint, below 2^32)]`</b>.

- shared case: [add node time](../../docs/storage-sync-vectors/operations.json#L110) – An add-node with the node's creation time.
- shared case: [time three elements](../../docs/storage-sync-vectors/operations.json#L2589) – A creation time with a device.
- shared case: [time counter 2^32](../../docs/storage-sync-vectors/operations.json#L2610) – The counter is below 2^32 here too.
- shared case: [time null](../../docs/storage-sync-vectors/operations.json#L2631) – An unknown time is left out, not null.
- shared case: [time below smallest](../../docs/storage-sync-vectors/operations.json#L2617) – The wall time is below -2^63.

<b>An add-node without this field gives the time of its change, and in a change with the import flag it gives none</b> (see Merge semantics: Node times).

- shared case: [created first](../../docs/storage-sync-vectors/merge.json#L2949) – The creation time is the earliest of all add-nodes, the modification time the latest change.
- shared case: [import without times](../../docs/storage-sync-vectors/merge.json#L3145)

<b>A time later than its change's timestamp is valid.</b>

- shared case: [add node time later](../../docs/storage-sync-vectors/operations.json#L137) – A time later than the operation's timestamp. It is valid, and readers clamp it.

<b>Readers clamp it to that timestamp.</b>

- shared case: [created clamped](../../docs/storage-sync-vectors/merge.json#L3065) – A time after the change's counts as the change's.
- shared case: [created clamped by its counter](../../docs/storage-sync-vectors/merge.json#L3105) – The time is after the change's by its counter alone.

<b>The writers of this field are the two imports</b> (see Imports, types and migration) and `mg` (see Commands that rearrange facts).

- ge: [gives what :import creates the dates of the files, and finds it by any twin](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1028)
- Not checked: Only folder import is checked, on systems with a creation date.

<b>The writers of this field are the two imports (see Imports, types and migration) and `mg`</b> …

- ge: [is as old as the oldest node](../../cli/src/DAL/Log/MergeSpec.hs#L162)

<b>Key 6 is the modification date that an imported file or folder had</b>, as a wall time.

- ge: [gives what :import creates the dates of the files, and finds it by any twin](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1028)
- shared case: [add node file modified](../../docs/storage-sync-vectors/operations.json#L264) – An imported file with its creation and modification dates.
- Not checked: Only the presence of a folder date is checked.

<a name="no-test-4"></a><b>Only the import of a folder writes it.</b>

- **Nothing checks this.**
- Not checked: No test looks for it after other commands.

<b>It counts for no node's times</b>, and no version-1 program shows it.

- shared case: [folder date](../../docs/storage-sync-vectors/merge.json#L3268) – The date of a file counts for nothing in an ordinary change either. The add-node gives the change's time.

<b>A value of another type or outside the range of wall times makes the change invalid.</b>

- shared case: [file modified null](../../docs/storage-sync-vectors/operations.json#L2645) – An unknown date is left out, not null.
- shared case: [file modified too large](../../docs/storage-sync-vectors/operations.json#L2659) – It is below 2^63.
- shared case: [file modified below smallest](../../docs/storage-sync-vectors/operations.json#L2652) – It is a wall time.

### [Set data](../../docs/storage-sync-next/operations.md#set-data)

<b>A `null` hash is a deletion, which is a version like any other.</b>

- shared case: [deletion](../../docs/storage-sync-vectors/merge.json#L1254) – It stays as a version. The node doesn't exist.
- shared case: [set data deletion](../../docs/storage-sync-vectors/operations.json#L761) – A null hash, which replaces a version.

<b>The hash is the SHA-256 hash of the content.</b>

- ge: [blobs, in formalization/import/result.py](../../formalization/import/result.py#L85)
- shared case: [set data inline](../../docs/storage-sync-vectors/operations.json#L654)
- shared case: [inline other hash](../../docs/storage-sync-vectors/operations.json#L2841) – Inline content of the right size whose hash is another.
- Not checked: Non-inline bytes are compared for node-file imports only.

It is <b>a raw 32-byte hash with no prefix</b> that names an algorithm.

- shared case: [hash short](../../docs/storage-sync-vectors/operations.json#L2799) – A hash of 31 bytes.
- shared case: [set data by hash](../../docs/storage-sync-vectors/operations.json#L681) – The operation set-data-inline without its content. It is another operation, with another id.

<b>Key 3 is present exactly when key 2 is a hash</b>.

- shared case: [size missing](../../docs/storage-sync-vectors/operations.json#L2806) – A hash without a size.
- shared case: [deletion with size](../../docs/storage-sync-vectors/operations.json#L2827) – A size without a hash.
- shared case: [size negative](../../docs/storage-sync-vectors/operations.json#L2813) – A size is unsigned.
- shared case: [size 2^63](../../docs/storage-sync-vectors/operations.json#L2820) – The size of a content is below 2^63.

<b>A version carries no media type or file extension</b>, which are modelled as edges (see Imports, types and migration).

- shared case: [set data by hash](../../docs/storage-sync-vectors/operations.json#L681)
- Not checked: Only the encoding is checked.

When present, <b>its SHA-256 hash must be key 2</b> and its length must be key 3, or the action is invalid and so is its change.

- shared case: [inline other hash](../../docs/storage-sync-vectors/operations.json#L2841)

… <b>its length must be key 3</b> …

- shared case: [inline other size](../../docs/storage-sync-vectors/operations.json#L2848) – Inline content with the right hash and another size.

<b>With a `null` hash it is therefore invalid.</b>

- shared case: [deletion with inline](../../docs/storage-sync-vectors/operations.json#L2834) – Inline content without a hash.

<b>It is always present, and empty when there are none</b>, so that each set-data has one encoding.

- shared case: [set data replaces missing](../../docs/storage-sync-vectors/operations.json#L2253)
- shared case: [set data empty](../../docs/storage-sync-vectors/operations.json#L707) – Content of 0 bytes, inline. It isn't a deletion.

<b>A set-data with key 4 needs no blob.</b>

- ge: **no test**
- app: [preparing segments](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1657)

A writer that writes such a set-data <b>uploads the blob first, whatever its size</b>.

- app: [other changes go on](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L79) – Changes that need no file go on in their order, and the others follow once the file is there.
- Not checked: The upload order is exercised with a large value only.

<b>Writers include key 4 for content of at most 1 KiB</b> (1,024 bytes).

- ge: [read, in formalization/import/result.py](../../formalization/import/result.py#L34)
- ge: [keeps content over 1 KiB as a blob, named by SHA-256](../../cli/src/DAL/Log/Blobs.hs#L473)
- app: [blobs](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L743)

It also holds for <b>copies by hash: `mg`, `sd p`, `swd p` and `split` take the content from the source's `data.inline` column</b>, so they still read no blob.

- ge: [copies and swaps data without reading blobs](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L356)
- Not checked: `split` is unchecked.

<b>A writer refers to a hash only when it holds the blob, or when the hash is current.</b>

- ge: [has the blobs stored before the change that refers to them](../../cli/src/DAL/Log/StoreSpec.hs#L445)
- app: [keeps no version that is gone](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L919) – Only a file that is here or that the bucket has may be named.
- Not checked: For ge, new content is checked, but copies by hash and the current-hash exception are not.

## [Limits](../../docs/storage-sync-next/operations.md#limits)

The item cap (permanent for `ops/v1/`) is <b>4 MiB minus 64 KiB (4,128,768 bytes)</b>, so that no program has to read or check an item as a stream.

- shared case: [item cap](../../docs/storage-sync-vectors/operations.json#L2)
- shared case: [action at item cap](../../docs/storage-sync-vectors/operations.json#L1380) – A set-data whose encoding has exactly 4,128,768 bytes.
- shared case: [action over item cap](../../docs/storage-sync-vectors/operations.json#L3075)

<b>Each key of the change's map</b>, each value that isn't an array, and each element of a value that is an array, …

- shared case: [key at item cap](../../docs/storage-sync-vectors/operations.json#L1932) – An unknown key of that size.
- shared case: [key over item cap](../../docs/storage-sync-vectors/operations.json#L3172) – The same for a key.

… <b>each value that isn't an array</b> …

- shared case: [value at item cap](../../docs/storage-sync-vectors/operations.json#L1912) – A byte string under an unknown key whose encoding has exactly 4,128,768 bytes.
- shared case: [map over item cap](../../docs/storage-sync-vectors/operations.json#L3129) – A map is one item, whatever its entries.
- shared case: [tagged array over item cap](../../docs/storage-sync-vectors/operations.json#L3153) – So is an array in a tag.

… <b>each element of a value that is an array</b> …

- shared case: [array over item cap](../../docs/storage-sync-vectors/operations.json#L1952) – An array under an unknown key, with more elements than the item cap has bytes. Only its elements are items.
- shared case: [element over item cap](../../docs/storage-sync-vectors/operations.json#L3111) – The same for an element of an array there.

<a name="no-test-5"></a><b>If the top-level item of a change isn't a map, it counts as one item.</b>

- **Nothing checks this.**
- Not checked: A non-map would lack an id even without the cap.

<b>Bytes with an item over the cap are not well formed</b> (see Decoding), so they have no id.

- shared case: [item over cap other version](../../docs/storage-sync-vectors/operations.json#L3208) – The item cap holds in every format version.

<b>A change is at most 4 GiB minus 60 bytes</b> (4,294,967,236 bytes) encoded (permanent for `ops/v1/`), whatever its format version.

- ge: [names no operation that is larger than 4 GiB minus 60 bytes](../../cli/src/DAL/Log/Operation.hs#L655)
- app: [changes fit at every position](../../Nodal/GraphKit/Tests/GraphLogTests/SegmentSizeTests.swift#L30) – A change of the most bytes that one may have, and of one byte more. It has an unknown version, and its actions are 1,041 byte strings of zeros.

<b>Writers refuse a change that is larger than 512 MiB</b> (536,870,912 bytes).

- ge: [refuses a change over 512 MiB, and writes nothing of it](../../cli/src/DAL/Log/StoreSpec.hs#L269)
- app: [refuses too large changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1605) – By the actions, as soon as they are too large, and by the whole size at the end.

<b>They refuse it with a readable error that keeps the code `change-too-large`.</b>

- ge: [refuses a change over 512 MiB, and writes nothing of it](../../cli/src/DAL/Log/StoreSpec.hs#L269)
- app: [refuses too large changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1605)

<b>They warn above 64 MiB</b> (see Writing and applying changes: Long transactions).

- ge: [says that a change is over 64 MiB once its transaction has ended](../../cli/src/DAL/Log/StoreSpec.hs#L767)
- app: [warns of the whole size](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1585) – What the change has besides its actions counts too.
- Not checked: The tests use configured thresholds.

<b>A segment targets 4 MiB.</b>

- app: [framing counts](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L154) – Two changes whose byte strings take exactly 4 MiB don't fit into one segment with its frame.

A removal whose list of tags would not fit within the item cap is written as <b>several removals of the same fact in the same change, each listing a disjoint run of the tags</b>.

- ge: [divides a removal whose list is too long](../../cli/src/DAL/Log/Operation.hs#L678)
- app: [long removals are divided](../../Nodal/GraphKit/Tests/GraphLogTests/OperationTests.swift#L96)
- app: [divided removals fit with the head of their list](../../Nodal/GraphKit/Tests/GraphLogTests/OperationTests.swift#L88) – The head of a list grows from its 24th tag on, so a run can fit without it and not with it.
- Not checked: The split is checked outside a transaction.

<b>The one action that can't be divided is a set-data</b>, whose replaces list names every version of the node that its writer saw (see …

- ge: [keeps a large change in rows, which hold the operation's bytes](../../cli/src/DAL/Log/StoreSpec.hs#L256)
- app: [too large actions](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1403)
- Not checked: The oversized value case does not exercise a long replaces list.

<b>Writers refuse an action that can't fit, with a readable error that keeps the code `action-too-large`.</b>

- ge: [keeps a large change in rows, which hold the operation's bytes](../../cli/src/DAL/Log/StoreSpec.hs#L256)
- app: [an action that is too large leaves nothing](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L273) – A program that shows the error may go on, and then there is no change.
- Not checked: Only ge checks the code and neither checks the explanation.

<b>No other change is refused for its size.</b>

- app: [large changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1363)
- shared case: [large import](../../docs/storage-sync-vectors/operations.json#L1419)
- Not checked: Only sample sizes are exercised.

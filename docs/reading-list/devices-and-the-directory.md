# Devices and the directory

[The document](../../docs/storage-sync-next/devices-and-the-directory.md) · [All documents](README.md)

<details><summary>9 of 107 rules have no test</summary>

- If the meaning of an existing element changes, that is a new status format version under a new directory (`devices/v2/`), which version-1 readers never read. [↓](#no-test-1)
- A changed meaning goes to `devices/v2/`. [↓](#no-test-2)
- macOS: the hostname, not the computer name. [↓](#no-test-3)
- If two databases share a device id, the name is that of the last one to write the status. [↓](#no-test-4)
- iOS and iPadOS: the user-assigned device name, if Apple grants the app the entitlement `com.apple.developer.device-information.user-assigned-device-name`. [↓](#no-test-5)
- Otherwise the user sets a name on the sync page, which defaults to the model (`UIDevice.current.model`: "iPhone" or "iPad"). [↓](#no-test-6)
- It is kept in the app's defaults, one per device and not per graph. [↓](#no-test-7)
- If the entitlement is granted, the field stays as an override. [↓](#no-test-8)
- They write there only to ask for a retirement. [↓](#no-test-9)

</details>

<details><summary>Sections</summary>

- [The status object](#the-status-object)
- [Who writes a status](#who-writes-a-status)
- [The directory](#the-directory)
- [Device names](#device-names)

</details>

<b>Both are encrypted</b> (see Encryption), and both may be overwritten in place, because they are the …

- shared case: [status](../../docs/storage-sync-vectors/encryption.json#L397) – The status of a live device.
- shared case: [directory one device](../../docs/storage-sync-vectors/encryption.json#L448) – The directory as its creator writes it.

Neither is needed to have the graph: every change is in a segment, and <b>a complete listing finds every segment</b>.

- app: [segments that nobody announced](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L649) – What a refused upload left, and a log without a status.

## [The status object](../../docs/storage-sync-next/devices-and-the-directory.md#the-status-object)

<b>A status is an envelope of kind 5 at `devices/v1/<device hex>`.</b>

- app: [statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L330)
- shared case: [status](../../docs/storage-sync-vectors/encryption.json#L397)

<b>Its plaintext is a deterministically encoded CBOR array.</b>

- shared case: [live](../../docs/storage-sync-vectors/encryption.json#L1140) – The status of a live device.
- shared case: [retired](../../docs/storage-sync-vectors/encryption.json#L1160) – The status of a retired device.

<b>status format version, `1`</b>

- shared case: [live](../../docs/storage-sync-vectors/encryption.json#L1140)

<b>count: the position up to which this device's log is announced</b>

- app: [copies](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L262) – A database and its copy have one device id, and write to one log.

<b>program: the program and system that wrote it, for display only</b> (for example `graph-syncd 0.4, macOS 27.1`)

- app: [records statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L76)
- shared case: [empty texts](../../docs/storage-sync-vectors/encryption.json#L1199) – Texts can be empty.
- Not checked: That nothing depends on it is not tested.

<b>retired: `null`, or `[wall ms (int), by (bytes16)]`</b>, when it was retired and by which device

- shared case: [live](../../docs/storage-sync-vectors/encryption.json#L1140)
- shared case: [retired](../../docs/storage-sync-vectors/encryption.json#L1160)

<b>A reader ignores the elements after those it knows</b>, so a later version may append information that a reader can ignore.

- shared case: [later elements](../../docs/storage-sync-vectors/encryption.json#L1279) – Two elements that version 1 doesn't know. The checks of the known elements don't hold for them.

<a name="no-test-1"></a><b>If the meaning of an existing element changes, that is a new status format version under a new directory (`devices/v2/`), which version-1 readers never read.</b>

- **Nothing checks this.**
- Not checked: Nothing to run: it decides about later versions.

<b>If element 0 is a uint other than `1`, the engine reports that an upgrade is needed and doesn't write that object</b> (see Object storage: How readers check a segment).

- app: [newer versions](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L122) – Even if nothing after the version can be read.
- app: [own status that cannot be used](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L330) – The status is gone or junk: the count goes on after the log. One of a newer version is left alone.
- shared case: [version 2 cut](../../docs/storage-sync-vectors/encryption.json#L1674) – Two of the three elements are missing.

<b>If it isn't a uint, the status is junk.</b>

- shared case: [version text](../../docs/storage-sync-vectors/encryption.json#L1578) – A version that is text.
- shared case: [version negative](../../docs/storage-sync-vectors/encryption.json#L1754) – A version that is negative.

<b>A program that retires another device changes only element 7, and keeps the trailing elements it doesn't know</b>.

- app: [retires another](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L196) – Only element 7 changes, also in a status with elements that nobody knows yet.
- shared case: [later elements retired](../../docs/storage-sync-vectors/encryption.json#L1302) – The status later-elements after device B retired it. Only element 7 differs.

<b>A device writes its own status whole, with only the elements its program knows.</b>

- app: [writes only the elements that it knows](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L312) – A newer program on this device wrote an element that this one doesn't know. It would be wrong beside what this one writes.

<b>Every segment of the log that ends at or below the count is in the bucket</b>.

- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L173) – The one before a change comes first, and a blob before the segment that names it, and the status after everything that it announces.
- Not checked: The test checks one segment before announcement, not the whole prefix.

<b>Readers then read the log again</b> (see Discovery and upload: Discovery).

- app: [count that falls](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L280) – A log whose count is lower than what was read is read again, and what was read already isn't fetched.

<b>So they are the ids of the changes that the device holds, that aren't marked `not_sent`, and that no other such change names as its previous one.</b>

- app: [last IDs](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L639) – The ids of changes that this device lacks stay, and those that it has but others name go.
- app: [updates the status](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L573)

<b>The changes that this very write announces count as sent.</b>

- app: [last IDs](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L639)

<b>A change that the device holds and hasn't sent is never among them, since others would report a loss that isn't one.</b>

- app: [updates the status](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L573)

<b>The writer keeps every id that it doesn't hold from the status that this write replaces, which is the one that the write is conditional on.</b>

- app: [copies](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L262)
- app: [last IDs](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L639)

<b>The previous id of a change that is invalid or waits for an update isn't used, so the list can hold more ids than it needs, which is harmless.</b>

- app: [last IDs with an invalid change](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2266) – What an invalid change names as its previous one doesn't count.
- Not checked: A change waiting for an upgrade is unchecked.

<b>A writer names at most 50,000 ids, so that the status stays below 1 MiB.</b>

- app: [most last IDs](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L653) – A status has room for so many. Those that this device lacks come first, since only they tell others of a loss.

<b>It prefers those that the device doesn't hold.</b>

- app: [most last IDs](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L653)

<b>The list is sorted all the same.</b>

- shared case: [live](../../docs/storage-sync-vectors/encryption.json#L1140)
- shared case: [last ids unsorted](../../docs/storage-sync-vectors/encryption.json#L1458) – The last ids are ascending.

So <b>readers take the list only as a hint about losses, never as proof that a device holds a change or that nothing is missing</b>.

- app: [behind only if all its last IDs are held](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L1016) – A device that names a change which isn't here can be ahead.

<b>Other devices then report it as missing or not sent yet.</b>

- app: [losses](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L972) – A change that this device read and the bucket lost, and one that only a status names.

<b>It is the status object's `LastModified`.</b>

- ge: **no test**
- app: [state, in Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1595) – What the app shows, through the life of a device.

<b>Later elements have to pass only the checks that every CBOR object must pass, such as the depth limit of 16, and a later version must stay within those.</b>

- shared case: [later element depth 16](../../docs/storage-sync-vectors/encryption.json#L1328) – The deepest later element, 15 arrays.
- shared case: [later element depth 17](../../docs/storage-sync-vectors/encryption.json#L1594) – Later elements keep the depth limit.

<b>the envelope opens as kind 5</b>;

- shared case: [wrong kind for a status](../../docs/storage-sync-vectors/encryption.json#L655) – The directory's envelope under a status's name.

<b>the plaintext is in the encoding of Operations (Encoding and Decoding), with nothing after the array</b>, and has at least the eight elements above, each of its type;

- shared case: [trailing byte](../../docs/storage-sync-vectors/encryption.json#L1610) – A byte after the array.
- shared case: [long form version](../../docs/storage-sync-vectors/encryption.json#L1602) – The version in two bytes.

… <b>has at least the eight elements above, each of its type</b>;

- shared case: [seven elements](../../docs/storage-sync-vectors/encryption.json#L1570) – Element 7 is missing.
- shared case: [statuses](../../docs/storage-sync-vectors/encryption.json#L1138)

<b>a retirement has exactly its two elements</b>;

- shared case: [retired without device](../../docs/storage-sync-vectors/encryption.json#L1530) – A retirement has two elements.
- shared case: [retired three elements](../../docs/storage-sync-vectors/encryption.json#L1538) – As above.

<b>element 1 is the bucket's graph id</b>, and element 2 is the device its name gives;

- shared case: [another graph](../../docs/storage-sync-vectors/encryption.json#L679) – Sealed for another graph id with the same key, which gives another key id.

… <b>element 2 is the device its name gives</b>;

- shared case: [another device](../../docs/storage-sync-vectors/encryption.json#L1386) – Element 2 isn't the device of the name.

<b>every other integer is below 2^63, and the wall time of a retirement, which is signed, is at least -2^63;</b>

- shared case: [count 2^63](../../docs/storage-sync-vectors/encryption.json#L1394) – Every integer is below 2^63.
- shared case: [retired time 2^63](../../docs/storage-sync-vectors/encryption.json#L1554) – A wall time is below 2^63.
- shared case: [retired time below smallest](../../docs/storage-sync-vectors/encryption.json#L1562) – A wall time is at least -2^63.
- shared case: [retired at smallest time](../../docs/storage-sync-vectors/encryption.json#L1259) – A retirement at -2^63.

<b>the last ids are sorted, have no duplicates and are 16 bytes each, however many there are;</b>

- shared case: [last ids unsorted](../../docs/storage-sync-vectors/encryption.json#L1458)
- shared case: [last ids duplicate](../../docs/storage-sync-vectors/encryption.json#L1466) – An id is listed once.
- shared case: [last id short](../../docs/storage-sync-vectors/encryption.json#L1474) – An id of 15 bytes.
- shared case: [50001 ids](../../docs/storage-sync-vectors/encryption.json#L1347) – A writer names at most 50,000 last ids, but a reader takes however many there are.

<b>the texts contain no U+0000.</b>

- shared case: [name with nul](../../docs/storage-sync-vectors/encryption.json#L1490) – A name with U+0000.
- shared case: [program with nul](../../docs/storage-sync-vectors/encryption.json#L1506) – A program with U+0000.

<b>A status that fails is read once more, since the download may have been damaged.</b>

- app: [damage from transit](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L383) – One damaged download is no reason to replace an object, or to take a device for one without a status.

<b>If it fails again, it is junk.</b>

- app: [junk statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L109)

<b>The engine adds an `invalid device status` notice and treats the device as having no status.</b>

- app: [junk statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L109)
- Not checked: The notice is checked, not all uses of the absent status.

<b>The last ids that it named before go on counting, since they only show losses.</b>

- app: [known loss](../../Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift#L308) – The bucket has lost a change, and then the status that names it.
- Not checked: Only the device's own lost status is checked.

<b>The notice goes when the status opens again.</b>

- app: [notices go with their cause](../../Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift#L339) – A status that opens again, an invalid segment that is deleted, and names that nothing should have, of which each listing reports five.

<b>The complete listing still finds its log.</b>

- app: [segments that nobody announced](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L649)

## [Who writes a status](../../docs/storage-sync-next/devices-and-the-directory.md#who-writes-a-status)

A status is written only in two ways, and <b>always with a conditional write</b> (see Object storage: Conditional writes):

- app: [statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L330)
- app: [while the target uploads](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L316) – One of the two writes of the status comes first, whichever that is.

<b>A device that retires another writes that device's status once more, with element 7 set</b> (see Retiring, pausing and rejoining).

- app: [retires another](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L196)

<b>Once a device has read its own status as retired, it never writes a live status under that id again.</b>

- app: [is final](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L393) – The database remembers it, also if the bucket has lost the status.
- model: [controls](../../formalization/test_retiring.py#L448)

<b>Readers believe the bucket about other devices. They keep no record that overrides a status they can read.</b>

- app: [retirement that is lost](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L1096) – An old copy of the bucket was copied back, and a device that was stolen can sync again.

<b>It then adds a `retirement lost` notice, which says that the user can retire it again.</b>

- app: [retirement that is lost](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L1096)

<b>If a device's own retired status disappears before it has read it, the device goes on as a live one.</b>

- app: [retirement that it never read](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1378) – Nobody told the device, and nobody else keeps a record of it.

<b>A device that still syncs writes its own again: a discovery that finds it missing or junk makes a status write due at once.</b>

- app: [lost status](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1125) – This device's status is gone or damaged, and is there again after the next discovery, without a new change.

## [The directory](../../docs/storage-sync-next/devices-and-the-directory.md#the-directory)

<b>The directory is an envelope of kind 6 at `devices/v1/directory`.</b>

- shared case: [directory one device](../../docs/storage-sync-vectors/encryption.json#L448)

<b>It lists device ids, and discovery reads it to find devices without listing.</b>

- app: [records statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L76)

<b>Its plaintext is a deterministically encoded CBOR array</b>:

- shared case: [two devices](../../docs/storage-sync-vectors/encryption.json#L1809) – Ordered by their bytes.
- shared case: [long form version](../../docs/storage-sync-vectors/encryption.json#L1602)

<b>An empty list is valid</b>, though no program writes one.

- shared case: [no devices](../../docs/storage-sync-vectors/encryption.json#L1968) – An empty list is valid. No program writes one.

<b>An empty list is valid, though no program writes one.</b>

- app: [directory additions](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L426)

<b>A reader ignores the elements after those it knows</b>, and every program that rewrites the directory keeps them.

- shared case: [later element](../../docs/storage-sync-vectors/encryption.json#L1823) – Two devices and an element that version 1 doesn't know.

… <b>every program that rewrites the directory keeps them</b>.

- app: [directory keeps later elements](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L436)
- shared case: [later element joined](../../docs/storage-sync-vectors/encryption.json#L1839) – The directory later-element after another device joined. It keeps the later element.

<b>A rebuilt directory loses them.</b>

- app: [missing and damaged directories](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L446)

<a name="no-test-2"></a><b>A changed meaning goes to `devices/v2/`.</b>

- **Nothing checks this.**
- Not checked: Nothing to run: it decides about later versions.

<b>If the first element is a uint other than `1`, the engine reports that an upgrade is needed, never writes the object</b>, and goes on with the devices it already knows.

- app: [newer versions](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L122)
- app: [directory of a newer version is left alone](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L462)
- shared case: [version 0](../../docs/storage-sync-vectors/encryption.json#L1634) – Any uint other than 1 is an unknown version.

… <b>goes on with the devices it already knows</b>.

- app: [newer versions](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L122)

<b>A device that hasn't added its own id to the directory before then writes no status and uploads nothing until it is upgraded</b>, and joining and rejoining refuse with the same report.

- app: [new device beside a newer directory](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L330) – A newer program has changed the list of devices. What this one sent would be in a log that nobody looks for.

… <b>joining and rejoining refuse with the same report</b>.

- app: [refusals](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L374) – Nothing is created, and nothing is written to the bucket.
- app: [newer directory](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1327) – The new id couldn't be added to such a list.

<b>Checks. The envelope opens as kind 6.</b> The plaintext is in the encoding of Operations (Encoding and Decoding), with …

- shared case: [status of another key as the directory](../../docs/storage-sync-vectors/encryption.json#L703) – The same under the directory's name, which is junk too, since the kind comes before the key.
- shared case: [directory one device](../../docs/storage-sync-vectors/encryption.json#L448)

<b>The plaintext is in the encoding of Operations (Encoding and Decoding), with nothing after the array, and has at least the three elements above, each of its type.</b>

- shared case: [two elements](../../docs/storage-sync-vectors/encryption.json#L1912) – The devices are missing.
- shared case: [trailing byte](../../docs/storage-sync-vectors/encryption.json#L1610)
- shared case: [directories](../../docs/storage-sync-vectors/encryption.json#L1794)

<b>It names the bucket's graph id.</b>

- shared case: [another graph](../../docs/storage-sync-vectors/encryption.json#L679)

<b>The device ids are 16 bytes each, sorted and without duplicates.</b>

- shared case: [device short](../../docs/storage-sync-vectors/encryption.json#L224) – A device of 15 bytes.
- shared case: [unsorted](../../docs/storage-sync-vectors/encryption.json#L1863) – The devices are ascending.
- shared case: [duplicate](../../docs/storage-sync-vectors/encryption.json#L1870) – A device is listed once.

<b>Later elements have to pass only the checks that every CBOR object must pass.</b>

- shared case: [later element depth 16](../../docs/storage-sync-vectors/encryption.json#L1328)
- shared case: [later element depth 17](../../docs/storage-sync-vectors/encryption.json#L1594)

<b>A directory that fails one of these checks is read once more, as a status is, and is junk if it fails again</b>.

- app: [damage from transit](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L383)
- app: [missing and damaged directories](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L446)

<b>Another key. If the header names another key than the graph's, the engine doesn't replace the directory.</b>

- app: [directory of another key is left alone](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L474) – It shows that something went wrong, so it stays. A status with another key is only junk.
- shared case: [directory of another key](../../docs/storage-sync-vectors/encryption.json#L715) – A directory that was sealed with another key. It isn't junk: the engine stops and leaves it alone.

<b>It stops with `wrong-graph-key`, and names both key ids.</b>

- app: [directory of another key](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L177) – While the directory is sealed with another key, nothing is sent or replaced, whatever makes the engine run. Afterwards it goes on by itself.

<b>The text says that the user can merge into the graph that is there if they have its key, and otherwise delete the object, if no other device syncs with the bucket and nothing in it is needed.</b>

- app: [directory of another key is left alone](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L474)
- app: [names the settings instead of commands](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphActionsTests.swift#L555)

<b>Retirements are not recorded in it</b>.

- shared case: [two devices](../../docs/storage-sync-vectors/encryption.json#L1809)

<b>It must list every device id that has a status, retired or not, and no program removes one</b>: other devices would add it back.

- app: [retires another](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L196)
- app: [simultaneous directory additions](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L535)

<b>A device writes its id into the directory when it joins, before its first status.</b>

- app: [updates the status](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L573)
- app: [begins anew](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1199) – Nothing that the engine knew of the old id is used for the new one, also while it can't look into the bucket at first.

<b>It adds its own id, if it is missing, before any other status write.</b>

- app: [updates the status](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L573)
- Not checked: Only for the first status.

<b>The complete listing lists `devices/v1/` and adds every id it finds that is missing.</b>

- app: [completes the directory](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L927)

<b>So does an engine that finds the directory missing or junk, except while `sync_state.first_sync_pending` is set (then it makes the first-sync check instead, see Encryption).</b>

- app: [missing and damaged directories](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L446)
- Not checked: The first-sync exception is unchecked here.

<b>The directory's own name in the listing is not a device id.</b>

- app: [completes the directory](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L927)

<b>Any other name that isn't 32 lowercase hex digits is skipped, never fetched, and reported once.</b>

- app: [completes the directory](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L927)
- Not checked: That it is never fetched is checked only under `ops/v1/`.

<b>A device without the graph's key writes neither the directory nor a status.</b>

- app: [never uses a wrong key](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L129) – With a wrong key, everything good in the bucket looks like junk.

<b>Every directory write is conditional, so when two devices add ids at once, the loser reads the directory again and adds its id to the new version</b> (see Object storage: Conditional writes).

- app: [simultaneous directory additions](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L535)
- app: [directory that keeps changing](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L514) – A bucket that refuses every write, as if others were faster each time.

## [Device names](../../docs/storage-sync-next/devices-and-the-directory.md#device-names)

<b>A device's name is element 5 of its status.</b>

- shared case: [live](../../docs/storage-sync-vectors/encryption.json#L1140)

<b>It is not stored in changes, so a renamed device shows its new name on every version it ever wrote.</b>

- ge: **no test**
- app: [updates the status](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L573)
- Not checked: The test has the new name in the status and the list. No test looks at a version from before.

<a name="no-test-3"></a><b>macOS: the hostname, not the computer name.</b>

- **Nothing checks this.**
- Not checked: The name comes from gethostname, and the tests set their own.

<b>The engine checks it when it starts and at each discovery, so a rename is announced soon.</b>

- app: [updates the status](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L573)
- Not checked: The uploader sees the new name but the discovery schedule is unchecked.

<a name="no-test-4"></a><b>If two databases share a device id, the name is that of the last one to write the status.</b>

- **Nothing checks this.**
- Not checked: Not tested: the copies in the tests have one name.

<a name="no-test-5"></a><b>iOS and iPadOS: the user-assigned device name, if Apple grants the app the entitlement `com.apple.developer.device-information.user-assigned-device-name`.</b>

- **Nothing checks this.**
- Not checked: It depends on what Apple grants. No test runs with the entitlement.

<a name="no-test-6"></a><b>Otherwise the user sets a name on the sync page, which defaults to the model (`UIDevice.current.model`: "iPhone" or "iPad").</b>

- **Nothing checks this.**
- Not checked: No test opens the field for the name.

<a name="no-test-7"></a><b>It is kept in the app's defaults, one per device and not per graph.</b>

- **Nothing checks this.**
- Not checked: No test opens the field for the name.

<a name="no-test-8"></a><b>If the entitlement is granted, the field stays as an override.</b>

- **Nothing checks this.**
- Not checked: It depends on what Apple grants. No test runs with the entitlement.

Before a program writes a name into a status, <b>it removes every U+0000</b> and cuts the name to at most 255 bytes of UTF-8, after a whole character as a …

- app: [names](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L277)
- app: [in the status](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L290) – The status has the shorter name, and isn't written again for that.

… <b>cuts the name to at most 255 bytes of UTF-8, after a whole character as a reader sees it</b> …

- app: [names](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L277)

The short id of a device is <b>the first six hex digits of its device id</b>.

- ge: [tells devices apart whose names look the same](../../cli/src/DAL/Log/StoreSpec.hs#L548)
- app: [rejoins alive](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1166) – A device that isn't retired, such as a copy that is to be told from its original.

<b>Names are shown trimmed</b>, and an empty name shows as the short id.

- ge: [tells devices apart whose names look the same](../../cli/src/DAL/Log/StoreSpec.hs#L548)
- app: [names of devices](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L365) – Two that look the same get the first digits of their ids, and one without a name is shown by them alone.

… <b>an empty name shows as the short id</b>.

- ge: **no test**
- app: [names of devices](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L365)

<b>A device is labelled `<name>` when no other device in the local `device` table has the same name, retired devices included.</b>

- ge: [tells devices apart whose names look the same](../../cli/src/DAL/Log/StoreSpec.hs#L548)
- app: [names of devices](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L365)
- Not checked: Retired names are unchecked.

<b>Names are compared trimmed and in NFC, so two that look the same count as the same.</b>

- ge: [tells devices apart whose names look the same](../../cli/src/DAL/Log/StoreSpec.hs#L548)
- app: [names of devices](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L365)

<b>Otherwise it is labelled `<name> (<short id>)`.</b>

- ge: [tells devices apart whose names look the same](../../cli/src/DAL/Log/StoreSpec.hs#L548)
- app: [names of devices](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L365)

<b>A device with no `device` row, because no status has been read, is labelled by its short id alone.</b>

- ge: **no test**
- app: [other devices of the source](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L169) – In the target's directory, a device that never syncs there would show for ever, and someone could wait for its edits.

<b>A row stays when the status is gone, so the name stays known there.</b>

- ge: **no test**
- app: [name of a lost status](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L1110)

<b>`ge` labels its own device with its name followed by `(this device)`.</b>

- ge: [shows and keeps a version](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3476)
- app: **no test**

<b>A data version is labelled with its device's label and the time it was written</b> (see Data conflicts in use).

- ge: [shows and keeps a version](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3476)
- app: **no test**

<b>The `device` table. The engine keeps what the bucket says about each device, its own included, in the local `device` table, and updates it at every discovery from the statuses it reads.</b>

- app: [records statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L76)
- app: [updates the status](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L573)

<b>Clients read names, counts and retirements there.</b>

- ge: [tells devices apart whose names look the same](../../cli/src/DAL/Log/StoreSpec.hs#L548)
- app: **no test**
- Not checked: The Haskell assertion checks only names.

<a name="no-test-9"></a><b>They write there only to ask for a retirement.</b>

- **Nothing checks this.**
- Not checked: Nothing compares the table before and after what a client does.

<b>`ge` never works out other devices' names itself.</b>

- ge: [tells devices apart whose names look the same](../../cli/src/DAL/Log/StoreSpec.hs#L548)

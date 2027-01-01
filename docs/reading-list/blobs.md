# Blobs

[The document](../../docs/storage-sync-next/blobs.md) · [All documents](README.md)

<details><summary>5 of 189 rules have no test</summary>

- This applies to local graphs too, since they may be synced later. [↓](#no-test-1)
- It must do this before it commits the want. [↓](#no-test-2)
- `ge` registers with `notify_register_file_descriptor`, so it can wait in GHC's I/O manager. [↓](#no-test-3)
- A running engine doesn't look for such files, since that would mean asking for every file again and again. [↓](#no-test-4)
- Version 1 keeps all data and all blobs. [↓](#no-test-5)

</details>

<details><summary>Sections</summary>

- [The local store](#the-local-store)
- [Inline content and references](#inline-content-and-references)
- [Uploading](#uploading)
  - [Blobs the remote lacks](#blobs-the-remote-lacks)
- [Large blobs](#large-blobs)
- [Wants and pins](#wants-and-pins)
- [Fetching](#fetching)
- [Collection and eviction](#collection-and-eviction)

</details>

<b>Its name is the 32-byte SHA-256 hash of its content, with no algorithm prefix.</b>

- ge: [keeps content over 1 KiB as a blob, named by SHA-256](../../cli/src/DAL/Log/Blobs.hs#L515)
- ge: [blobs, in formalization/import/result.py](../../formalization/import/result.py#L85)
- app: **no test**
- Not checked: Independent filename hashing covers imported graphs.

<b>Set-data refers to the content by hash and size.</b>

- shared case: [set data by hash](../../docs/storage-sync-vectors/operations.json#L681) – The operation set-data-inline without its content. It is another operation, with another id.
- shared case: [size missing](../../docs/storage-sync-vectors/operations.json#L2806) – A hash without a size.

<b>The same content on two nodes is thus one blob.</b>

- ge: [stores several, also the same one twice, or none if one can't be written](../../cli/src/DAL/Log/Blobs.hs#L523)
- app: **no test**

## [The local store](../../docs/storage-sync-next/blobs.md#the-local-store)

<b>Write to a temporary file in `blobs/`.</b>

- ge: **no test**
- app: [no name before the content is flushed](../../Nodal/GraphKit/Tests/GraphLogStoreTests/BlobFlushTests.swift#L12) – The descriptor of the temporary file becomes one that can't be flushed, as on a disk that fails. All of the content is written, and yet no file has its name.

<b>Flush it to stable storage (`F_FULLFSYNC` on Apple platforms).</b>

- ge: [gives no file its name before all of them are flushed](../../cli/src/DAL/Log/Blobs.hs#L566)
- app: [no name before the content is flushed](../../Nodal/GraphKit/Tests/GraphLogStoreTests/BlobFlushTests.swift#L12)
- other check: [check kills, in formalization/engine/swift/Power.swift](../../formalization/engine/swift/Power.swift#L34) – Looks at each of the copies.
- Not checked: For ge, a plain fsync in place of F\_FULLFSYNC isn't noticed.

<b>Rename it to `blobs/<aa>/<hash>`.</b>

- ge: [blobs, in formalization/import/result.py](../../formalization/import/result.py#L85)
- app: [blobs](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L770)
- Not checked: The final path is checked, not atomic rename.

<b>Flush `blobs/<aa>/` and `blobs/`, so that the rename is durable.</b>

- ge: [writes no change that names a blob before the directory of blobs is flushed](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2587)
- app: [files that are there are flushed](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L811) – Whoever stored a file may have been killed before it flushed the folder. A folder that can't be opened for that, but whose files can, shows that it is done.
- other check: [check kills, in formalization/engine/swift/Power.swift](../../formalization/engine/swift/Power.swift#L34)
- Not checked: For ge, not of `blobs/<aa>/`.

<b>`blobs/` is flushed even if `<aa>` was there already, since another program may have just created it without having flushed that yet.</b>

- ge: [writes no change that names a blob before the directory of blobs is flushed](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2587)
- app: [flushes blobs if the folder is there](../../Nodal/GraphKit/Tests/GraphLogStoreTests/BlobFlushTests.swift#L39) – Another program may have just created `<aa>` without having flushed that yet. After a power loss, the whole folder would be gone, and with it the file of a committed change.

<b>Check, inside the transaction that refers to the blob, that the graph's path still leads to the database file that this program has open.</b>

- ge: [writes nothing while another graph is at its path, where a file would go](../../cli/src/DAL/Log/StoreSpec.hs#L640)
- app: [directory moved away](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L230) – Its database goes with the directory, but a file would go to the graph that is at the path now, so nothing is written until the directory is back.
- Not checked: The tests replace the path before the edit, not during the transaction.

<b>Only then commit that transaction.</b>

- ge: [has the blobs stored before the change that refers to them](../../cli/src/DAL/Log/StoreSpec.hs#L450)
- ge: [writes no change that names a blob before the directory of blobs is flushed](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2587)
- app: **no test**
- other check: [check kills, in formalization/engine/swift/Power.swift](../../formalization/engine/swift/Power.swift#L34)

<b>A program that stores several files does each step for a whole group before it goes on to the next, so that one full flush serves them all.</b>

- ge: [stores several, also the same one twice, or none if one can't be written](../../cli/src/DAL/Log/Blobs.hs#L523)
- ge: [gives no file its name before all of them are flushed](../../cli/src/DAL/Log/Blobs.hs#L566)
- app: [no names before the contents are flushed](../../Nodal/GraphKit/Tests/GraphLogStoreTests/BlobFlushTests.swift#L105) – If the contents can't be flushed, none gets its name.

<b>No file gets its name before its content is on stable storage.</b>

- ge: [gives no file its name before all of them are flushed](../../cli/src/DAL/Log/Blobs.hs#L566)
- app: [no name before the content is flushed](../../Nodal/GraphKit/Tests/GraphLogStoreTests/BlobFlushTests.swift#L12)
- other check: [check kills, in formalization/engine/swift/Power.swift](../../formalization/engine/swift/Power.swift#L34)

An import into a new graph, a backup and a rebuild into a new directory are the exception: <b>they build a hidden directory that nothing else opens, and may flush all of it at the end, before it gets its own name</b>.

- ge: **no test**
- app: [flushes the names of the files](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L344) – Else a loss of power could take files of a graph that was called whole, after the user has deleted the old one. Here the folder of a file can't be opened for a flush, while files can be made and found in it.
- other check: [import and backup](../../formalization/flushes/check.py#L175)
- other check: [rebuild into](../../formalization/flushes/check.py#L182)

<b>If the check fails, the program refuses the edit with a readable error (`graph-moved`), and the graph has to be opened again.</b>

- ge: [writes nothing while another graph is at its path, where a file would go](../../cli/src/DAL/Log/StoreSpec.hs#L640)
- app: [directory moved away](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L230)
- Not checked: The error code is checked, not the instruction to reopen.

<b>The engine checks in the same way before it records a downloaded file or change as received</b>.

- app: [directory moved away](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L230)
- Not checked: Receiving a file is unchecked.

<b>Blob files are immutable.</b>

- ge: [leaves the file of the data that vi edits as it was](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1546)
- app: **no test**

<b>To edit data, for example with `vi`, a program edits a copy and stores the result as a new blob.</b>

- ge: [leaves the file of the data that vi edits as it was](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1546)
- app: **no test**

<b>If a version without inline content names a hash with the wrong size, readers accept the file and use its real length once they have it.</b>

- ge: **no test**
- app: [wrong sizes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L454) – The hash alone decides whether a file is right.
- app: [restates the length of the file](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L908) – A new change gives the length of the file, whatever the old one said.

<b>A file whose content doesn't match its name counts as absent, for uploads, wants and readers alike, and is replaced.</b>

- ge: [takes a damaged file for none, and replaces it](../../cli/src/DAL/Log/Blobs.hs#L590)
- app: [blobs](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L770)
- app: [writes no length of a damaged file](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L928) – Other devices would take the wrong length from the log for good.
- app: [replaces a damaged file](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1826)
- app: [changes while it is sealed](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1912) – A file that changes each time between the look at it and its sealing counts as absent, so that it doesn't hold back the changes that name it.

<b>Programs stream blobs.</b>

- ge: **no test**
- app: [large objects are piecewise](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L55) – Neither side holds more than about a chunk, also where the padding alone fills chunks.
- Not checked: Only sealing and opening are measured. That no other part of a program holds a whole blob is not.

<b>They never hold a whole blob of more than 1 MiB in memory.</b>

- ge: [imports files that are larger than its memory, on a graph of …](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1495)
- ge: [tells the contents of data apart without reading blobs](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L321)
- ge: [shows and edits data that is larger than its memory](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1560)
- app: **no test**
- Not checked: Not for every command of ge, and not for the app.

<b>The command must not delete it: the engine or the app may be about to refer to it, and GraphKit doesn't check the file again inside its write transaction.</b>

- ge: [leaves the blobs that an :import refused in its transaction stored](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1294)
- app: **no test**
- Not checked: The failed import is checked, not every command.

<b>`ge` checks whether it may write before it reads a file or fetches anything, which avoids most of them.</b>

- ge: [refuses :import while the graph can't be written, before it reads a file](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1184)
- Not checked: Only local file import is checked.

## [Inline content and references](../../docs/storage-sync-next/blobs.md#inline-content-and-references)

<b>A set-data may carry its content inline, of any size that the item cap allows</b> (see Operations: Limits).

- shared case: [set data inline over 1 KiB](../../docs/storage-sync-vectors/operations.json#L734) – Inline content longer than writers put inline.
- Not checked: The maximum inline size is unchecked here.

<b>A version with inline content needs no blob.</b>

- ge: **no test**
- app: [preparing segments](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1708)

<b>Clients read the content from `data.inline` if it is there, and from the blob otherwise.</b>

- ge: [copies and swaps data without reading blobs](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L310)
- app: [used with ge](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L895) – Two devices that are used with `ge` only. Nothing in the bucket is in the clear.

<b>They use inline content only if its bytes give the hash. If they don't, clients say that the data is damaged in the database and that a rebuild helps (`inline-data-damaged`), and neither show, copy nor keep it.</b>

- ge: [says that a node's data is damaged when the database has other bytes](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L357)
- ge: [takes no text from bytes that aren't what their hash says](../../cli/src/DAL/Log/LabelsSpec.hs#L117)
- app: [damaged data in the database](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DataCopyTests.swift#L57)
- app: [damaged versions are not kept](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L832) – Whoever keeps a version of a conflict hears that it is damaged, and nothing changes.
- app: [data that is damaged in the database](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L247) – It is never shown as the data.
- Not checked: In ge, reading and copying are tried, not keeping.

<b>If several current versions have the same content, clients use one whose inline bytes are intact.</b>

- ge: [reads and copies a good version of a content when another one is damaged](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L365)
- app: [an intact version is used](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L856) – Two devices can have set the same data, and the database can have wrong bytes for one.

<b>If all of them are damaged, a blob file with the hash isn't used instead: it may be missing, and a copy that has only the hash would replace bytes that a rebuild brings back.</b>

- ge: [doesn't take a file for damaged data, since the file may be missing](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L375)
- app: **no test**
- Not checked: In the app, no test has a version without inline bytes beside a damaged one.

<b>A writer must upload the blob first if it writes such a set-data.</b>

- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L173) – The one before a change comes first, and a blob before the segment that names it, and the status after everything that it announces.

<b>Writers include inline content by default when the content is at most 1 KiB.</b>

- ge: [keeps content over 1 KiB as a blob, named by SHA-256](../../cli/src/DAL/Log/Blobs.hs#L515)
- app: [blobs](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L770)

<b>It covers copies by hash too: `mg`, `sd p`, `swd p` and `split` take the content from the source's `data.inline`, so they don't read a blob.</b>

- ge: [copies and swaps data without reading blobs](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L310)
- app: **no test**
- Not checked: The swap preserves small data but the source read path and other commands are unchecked.

<b>Writers refer to a hash only if they hold its blob or if the hash is current.</b>

- ge: **no test**
- app: [keeps no version that is gone](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L953) – Only a file that is here or that the bucket has may be named.

## [Uploading](../../docs/storage-sync-next/blobs.md#uploading)

<b>A blob that a change names must be uploaded before the segment that holds the change, so that a device that gets the change can fetch its blob.</b>

- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L173)
- proof: [missing is said](../../formalization/lean/Files.lean#L101) – No change is in a bucket without its file, unless the device that sent it said that the file is missing.
- proof: [no file left behind](../../formalization/lean/Files.lean#L137) – If no device loses the file, every bucket that has the change has the file, and each device that has the change has the file or finds it in its bucket, also after moves and merges.

<b>This also holds for a segment that is sent again after a refusal, and in a repair, and the check is repeated each time.</b>

- app: [looks for files again after a refusal](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L958) – If the segment isn't sent, its files are looked for again.
- Not checked: A repair's repeated check is unchecked.

<b>It covers every blob named, not only those of current versions.</b>

- app: [keeps all files](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L107) – A device that keeps every file has those of replaced versions too, and of the changes that come later.
- app: [which files](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L521) – Also those that only the log names, of whoever's change, but none that nothing names.

<b>Inline content is never uploaded as a blob by default.</b>

- app: [preparing segments](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1708)
- Not checked: The segment excludes inline blobs but the test does not inspect the bucket.

<b>The engine checks with HEAD which blobs of the changes that aren't sent are missing, and uploads them beside its other work.</b>

- app: [other changes go on](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L79) – Changes that need no file go on in their order, and the others follow once the file is there.
- Not checked: The HEAD requests are unchecked.

<b>A change is taken into a segment only once its blobs are there, and other changes go on without it</b> (see Discovery and upload).

- app: [other changes go on](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L79)
- proof: [missing is said](../../formalization/lean/Files.lean#L101)

<b>So a file that takes hours to upload holds up neither discovery nor other edits.</b>

- app: [beside the cycle](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L1224) – While a large file is uploaded, edits are sent, others' changes and a wanted file arrive, and a flush doesn't wait. Its own change follows by itself, or stays unsent if the engine is stopped before.

<b>The name is the blob tag</b> (see Encryption).

- app: [uploads changes and their blobs](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L99) – The large change goes alone, through a file. The first two follow when their file is uploaded.
- shared case: [blob tags](../../docs/storage-sync-vectors/encryption.json#L272)

<b>The engine computes the SHA-256 hash of the bytes as it seals them</b>.

- app: [changes while it is sealed](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1912)
- Not checked: The test requires detecting a change during sealing, not the exact hash algorithm.

<b>If the result isn't the expected hash, it abandons the upload and treats the file as absent.</b>

- app: [changes while it is sealed](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1912)

<b>A blob that a change names, that this device doesn't hold and that the bucket lacks doesn't stop the segment</b>.

- app: [missing files](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L515) – One notice for all, also for changes of other devices, until the bucket has the files. It is made again after a restart.

<b>Whoever wrote the change, the engine adds a `file missing` notice when it sends it: this device has no intact copy of the file, the bucket lacks it, and running `ge sync repair` on the other devices brings it back if one of them has it.</b>

- app: [missing files](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L515)
- model: [controls](../../formalization/test_files_of_changes.py#L188)
- proof: [missing is said](../../formalization/lean/Files.lean#L101)
- Not checked: The notice's repair advice is unchecked.

<b>The same notice covers a file that this device wants and that the bucket turns out to lack.</b>

- app: [retries later](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L308)

<b>One notice covers all such files, with their number and the first nodes.</b>

- app: [missing files](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L515)
- Not checked: The node display limit is unchecked.

<b>It goes when the bucket has them.</b>

- app: [missing files](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L515)

If one of them turns up here later, for example because the user added the same file again, the engine uploads it: <b>it looks for them here before it sends a segment that names them</b>, at each discovery, and before this device retires.

- app: [missing file returns](../../Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift#L48) – A file was missing here, and is here again before a change that names it is sent. It goes first.

… <b>at each discovery, and before this device retires</b>.

- app: [missing file returns after its change](../../Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift#L80) – The change was sent without it. The next complete listing finds it here, unless it is damaged.
- app: [file that turned up](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L202) – The bucket and this device had lost a file, and the notice says so. The user stores it again, which writes no change, since the node names it already. Without `retires`, the next discovery uploads it. A retirement without --force has to do that too.

<b>Readers that want the blob get a readable error saying that its data is missing</b>.

- ge: **no test**
- app: [retries later](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L308)
- Not checked: Only the recorded error code is checked.

<b>The upload fails and is retried with backoff, and an `upload blocked` notice names the file and the error.</b>

- app: [unreadable files](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L424) – Only the change that needs an unreadable file waits.
- app: [failures](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L142) – Each file has waits of its own. One that the bucket refuses gets a notice, and a connection that fails is an error of the engine.
- Not checked: Permission-specific retry timing is unchecked.

<b>Only the changes that need this file wait, since uploading them without it would lose data on other devices although it still exists here.</b>

- app: [unreadable files](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L424)
- model: [controls](../../formalization/test_files_of_changes.py#L188)

Only the changes that need this file wait, since uploading them without it would lose data on other devices <b>although it still exists here. Other changes go on.</b>

- app: [unreadable files](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L424)

<b>The notice says that the engine tries again by itself, that what keeps the file from being read has to be corrected if that lasts, since this may be the only copy, and that deleting the file lets the changes go without it.</b>

- app: [unreadable files](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L424)

<b>Only a device that wants the blob notices it, after two downloads about a second apart</b> (see Encryption: Sealing and opening in pieces).

- app: [damaged objects](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L334)
- app: [objects that cant be used](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L764) – Junk, objects of a newer version and names of nothing are neither replaced nor deleted, and the repair ends.

The error names the object, and says: <b>if the file still opens on another device, delete the object in the bucket, then run the repair on that device</b>.

- app: [file whose downloads are damaged](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L795) – As if something between one device and the bucket damages what that device downloads. It can't tell, and what it says to do is right also then.
- app: [a failed download names what the app has](../../Nodal/NodalTests/EmbeddedServiceTests.swift#L361)

A repair can only send an intact file, and <b>every program compares a file with its hash before it opens it</b>.

- ge: [says that a node's data is damaged when its blob doesn't hold it](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L348)
- app: [damaged data is not available locally](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L848)

<b>Otherwise delete nothing, since the object may be all that is left of the file, or only the downloads of this device may be damaged.</b>

- app: [file whose downloads are damaged](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L795)

<b>The engine fetches the file again, and puts the copy in its place only once it is checked against its hash.</b>

- app: [replaces a file that cannot be read](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L426) – A whole copy takes its place.
- app: [keeps a file that cannot be read](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L442)

<b>Until then the unreadable file stays untouched</b>, since it may be the only copy, such as one that isn't uploaded yet.

- app: [keeps a file that cannot be read](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L442)

<b>Before the engine asks the bucket for any file, it looks whether the folder for it can be written</b>: otherwise it would download the whole file for nothing at each try.

- app: [asks for no file that cannot be stored](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L486) – Otherwise each try would download it whole for nothing.
- app: [keeps a file that cannot be read](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L442)

<b>If the bucket has only junk for a wanted file, or if a file here can't be read and no copy can take its place, a `file unusable` notice says what is wrong on each side</b>, since nobody may be waiting who would see the want's error.

- app: [notices files that are of no use](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L358) – One notice says it of all files. One that the user has dismissed comes back for another file, and not because the same one fails again.
- app: [keeps a file that cannot be read](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L442)

<b>Such a file isn't missing, so it gets no `file missing` notice.</b>

- app: [keeps a file that cannot be read](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L442)

<b>One notice covers up to 100 of them</b>, with their number, the first nodes and the error of the first file.

- app: [many unusable files](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1670) – After a restore with a wrong owner, for example, thousands can fail. What one more costs doesn't grow with them.

<b>It goes when they are here, when nobody wants them any more, or when the bucket turns out to lack them and nothing of them is here, which `file missing` then says.</b>

- app: [notices files that are of no use](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L358)
- app: [notices no file that is no longer kept](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L406) – Only what somebody still wants is noticed.

<b>Once the user has dismissed it, it comes back only for another file.</b>

- app: [notices files that are of no use](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L358)

### [Blobs the remote lacks](../../docs/storage-sync-next/blobs.md#blobs-the-remote-lacks)

<b>The repair also puts back lost blobs, those whose changes are still in the bucket included</b> (see Rebuilding and recovery: The repair).

- app: [which files](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L521)
- model: [no change is sent without its file in silence](../../formalization/test_files_of_changes.py#L182)

<b>It lists `blobs/v1/` once, without checking each blob with HEAD.</b>

- app: [nothing is missing](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L461) – Then it writes only its status, and looks for no file by itself.
- Not checked: The test bounds page requests without requiring exactly one pass.

<b>A device downloads only the blobs that it wants, so only some devices may hold a lost one.</b>

- app: [keeps all files](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L107)

<b>The repair therefore ends by saying how many blobs of current versions the bucket still lacks.</b>

- app: [what nobody has](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L486) – The report and the notice name what nobody has.
- Not checked: Exclusion of superseded versions is unchecked.

<b>A file that nothing names is never uploaded, since failed commands and URL imports leave such files.</b>

- app: [which files](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L521)

<b>This includes files that only a change names which waits for an update: a repair after the update uploads them.</b>

- app: [changes that wait for an update](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L847) – A change of a newer version may need files that this one can't tell.
- Not checked: Only upload after the update is checked.

<b>Uploading blobs doesn't delay discovery or other changes.</b>

- app: [beside the cycle](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L1224)
- app: [other changes go on](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L79)

<b>Each blob has its own backoff, doubling from 30 seconds to an hour.</b>

- app: [failures](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L142)
- app: [a file that is too large during a pause](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L671) – A file that comes during a pause has a wait of its own, also if it is refused for its size.

<b>The engine uploads up to four blobs at a time, of which at most one is over 16 MiB.</b>

- app: [bounds](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L1020) – Of large files, one at a time, and small ones pass them.
- app: [one large file at a time during a pause](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L623) – A large file goes up when the pause begins, and another comes during it.
- Not checked: The test configures three transfers and uses the implementation's large-file threshold.

<b>When it flushes before it stops, it still sends small blobs, those of up to 1 MiB, at most 200 of them and 8 MiB together, and doesn't wait for larger ones.</b>

- app: [flush sends small files](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L130) – A longer note is a file too, and a flush sends it. It doesn't wait for a large file.
- app: [flush has limits](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L802)

<b>If the connection is lost, a blob of over 16 MiB is sent again only after its backoff, and then only if a HEAD doesn't find it</b>, since each time sends the whole blob.

- app: [large file without an answer](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L940) – If only the answer is lost, a small file is sent again at once, and a large one never.

<b>Once three blobs have failed since the last one got there, for reasons that aren't about one blob, no further blob begins until a pause is over, or a segment was sent.</b>

- app: [failures between files that get there](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L290) – Only failures since the last file that got there count.
- app: [pauses while the bucket takes no files](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L208)

<b>One or two that always fail pause nothing</b>, since the reason can be theirs although it looks like the bucket's, such as a 400 for a large one.

- app: [one always fails](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L268) – Whatever the reason seems to be, one file that fails again and again says nothing of others.

<b>The pause is 30 seconds, and doubles up to an hour. Then up to four blobs are tried, at most one of them over 16 MiB. Smaller ones go first, unless they have failed. Those that began before the pause aren't waited for. Once one gets there, all others may go. One that a listing or a HEAD finds there doesn't count</b>, since that takes only the permission to read.

- app: [files that are there end no pause](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L736) – A credential that only reads finds files there too: by a HEAD, by a listing, or by a HEAD after one if they are no longer here.
- app: [some always fail after an outage](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L600) – Some files always fail, and after a long outage the others don't wait for a pause for each.
- app: [tries a small file first](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L714)
- app: [tries a small file beside a large one](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L644) – If a large file is what is tried after a pause, a smaller one is tried beside it.
- app: [tries one at a time](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L573) – With room for four, four are tried after a pause, and one at a time of those that come during one, and when a person asks twice.
- app: [one hangs during a pause](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L690) – What began before the pause can take any time, a large file hours, and says nothing of the others.
- app: [pauses while the bucket takes no files](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L208)
- app: [pause ends meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L811) – The pause can end while its end is asked for, and whoever calls again then is told so.

<b>If a change that was made during the pause names a new blob, that is tried at once, one at a time, since the pause can come from three that always fail. Once one of them fails, only those of later changes are</b>, so an import of thousands at once tries one, and a first upload none.

- app: [a file that comes during a pause](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L537) – Those that fail can be the only ones that do. If the bucket takes none, not all that come during a pause are tried.
- app: [tries one at a time](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L573)

<b>A discovery that succeeds after one that failed ends the pause too. Any other one doesn't</b>, since a credential may still read and no longer write.

- app: [a discovery after a failure ends the pause](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L464) – The bucket couldn't be reached and can be again, so all may go.
- app: [a person asks](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L372) – A person may have corrected the bucket just before. So one file is tried when they ask, also if it is the only one and only waits for itself, and a failure makes no wait longer. The look of a program makes nothing due.

<b>A blob of over 16 MiB whose sending was cut off keeps its own backoff then.</b>

- app: [a large file after a lost connection](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L485) – That the bucket can be reached again doesn't say that the connection holds for a large file.

That stays so if a HEAD fails later, but <b>one that has failed only at the HEAD doesn't wait.</b>

- app: [a large file after a lost connection](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L485)

<b>When a person asks for a look, who may just have corrected the bucket, one blob is tried at once, although a pause or its own backoff isn't over. If that fails, both go on as they were. Otherwise all may go. The app's own look at a return does none of this</b>, since it comes many times a day, and each try can send a whole blob.

- app: [a person asks](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L372)
- app: [a person asks during a large file](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L433) – Of two large files, the second doesn't go up beside the first, but a small one does.
- app: [a person asks while a file is missing](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L418) – The first one that waits is gone here, so another one tells whether the bucket takes files.
- app: [tries one at a time](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L573)

<b>A flush before the engine stops doesn't wait for the end of a pause</b>, since that would hold up a note for no other reason than an earlier failure.

- app: [flush during a pause](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L777) – A flush tries no more files than it takes to see that the bucket takes none, and the next one begins with others.

<b>It sends no more once three blobs have failed so.</b>

- app: [flush during a pause](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L777)

<b>Blobs that have failed go behind all others</b>, so that some that always fail don't hold up the rest.

- app: [some always fail](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L249) – Files that always fail come first, and the others go nevertheless.

<b>That a blob can't be sealed because of the engine's cache, as on a full disk, counts like a failure of the bucket</b>, since all blobs need the cache.

- app: [pauses while nothing can be sealed](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L835) – No file can be sealed, as on a full disk, so not each of them is tried, and no change is blocked because of its own file.
- Not checked: The test takes the permission away instead of filling the disk.

<b>The status says such a failure of a blob until the blob's own backoff is over, and longer only while the bucket takes no blobs, or once the blob has failed three times.</b>

- app: [errors that are over](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L304) – After a short loss of the connection, the file that failed waits behind all others. One that fails again and again is said without a gap, also if somebody ends its wait.

<b>That somebody comes back to the app changes nothing in it</b>, or a failure of many days would look new each time.

- app: [errors when waits end](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L335) – Whoever only ends the waits, as the app does whenever somebody comes back to it, changes nothing in what is said.

<b>A blob of more than 1 MiB is sealed only after the bucket has answered a HEAD for it.</b>

- app: [large file offline](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L913) – Without a connection, no try seals a large file, which would write it to the disk.

## [Large blobs](../../docs/storage-sync-next/blobs.md#large-blobs)

<b>Both writers refuse content above 4 GiB (4,294,967,296 bytes) before they store it, with a readable error that keeps the code `blob-too-large`.</b>

- ge: [refuses a file above the largest size before it copies any of it](../../cli/src/DAL/Log/Blobs.hs#L580)
- app: [refuses too large content before copying it](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L794) – Not even the folder is made, which comes before the first byte of a copy.
- Not checked: In ge, only the import of node files is tried. No test has a file that grows beyond the limit while it is copied.

<b>`:import` of a folder looks at the size of every file first, and refuses the whole import, naming each such file, before it stores anything.</b>

- ge: [refuses :import of files above 4 GiB, and names them all, before it reads or stores one](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1199)

<a name="no-test-1"></a><b>This applies to local graphs too, since they may be synced later.</b>

- **Nothing checks this.**
- Not checked: The writers have one limit for both kinds of graph, so no test tells them apart.

<b>Version 1 uploads each blob in one request.</b>

- app: [counts what was sent](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L1068) – Until nothing is left that can go up, also if one file goes up after the other.
- Not checked: The largest file there is far below the limit of a request.

<b>Readers don't enforce this limit.</b>

- shared case: [largest integers](../../docs/storage-sync-vectors/operations.json#L1299) – Every integer at its largest, and indexes at each width of their encoding.

## [Wants and pins](../../docs/storage-sync-next/blobs.md#wants-and-pins)

<b>The app shows it as available remotely until it arrives.</b>

- app: [large data waits for the user](../../Nodal/NodalTests/EmbeddedServiceTests.swift#L171) – Above the limit, looking at a node downloads nothing until the user asks, and then goes on also when the user has left the node.
- Not checked: The test checks deferral, not the displayed wording.

<b>A client asks the engine for it with a row in `blob_want`.</b>

- ge: [waits until the engine has stored the blob](../../cli/src/DAL/Log/Wants.hs#L210) – (needs change notifications)
- app: [downloads what is wanted](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L48)
- app: [data that replaces a missing file is asked for](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L968) – The node gets other data that isn't here either, from another device.

<b>On a local graph, a missing blob is damage, and reading it gives a readable error.</b>

- ge: [takes a missing blob of a graph that isn't synced for damage](../../cli/src/DAL/Log/Wants.hs#L293)
- app: [a local graph wants nothing](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L386)
- Not checked: The codes are checked, not the explanations.

<b>`pinned` has these bits, which can be combined</b>:

- ge: [keeps the pins of a blob](../../cli/src/DAL/Log/Wants.hs#L274)
- app: [keeps pins](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L73)
- app: [keeps all files](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L107)

<b>Every row has at least one bit set.</b>

- ge: **no test**
- app: [downloads what is wanted](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L48)
- app: [keeps all files](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L107)

<b>A blob that is neither pinned nor wanted has no row.</b>

- ge: **no test**
- app: [downloads what is wanted](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L48)
- app: [keeps all files](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L107)

<b>Inline content is never wanted as a blob.</b>

- ge: **no test**
- app: [inline content is not pinned](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1877)
- Not checked: Only pinning is tried.

<a name="no-test-2"></a><b>It must do this before it commits the want.</b>

- **Nothing checks this.**
- Not checked: Not tested: a mistake shows only if the engine answers between the two steps.

<b>It upserts the row with `pinned = pinned | 4`, sets `wanted_at`, clears `error`, and sets `attempts` to 0.</b> It then posts the notification.

- ge: [keeps the pins of a blob](../../cli/src/DAL/Log/Wants.hs#L274)
- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L61) – Clients first, the newest of them first, and then pins, oldest first.
- Not checked: The exact wanted\_at value is unchecked.

… <b>sets `attempts` to 0. It then posts the notification.</b>

- ge: [keeps the pins of a blob](../../cli/src/DAL/Log/Wants.hs#L274)
- app: [retries later](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L308)
- Not checked: The notification isn't checked.

<b>Wanting a blob again this way is also how a client retries after an error.</b>

- ge: [fails with what the engine recorded, and asks again](../../cli/src/DAL/Log/Wants.hs#L223) – (needs change notifications)
- app: [retries later](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L308)

<b>It checks the state once, and then after each notification, until the blob file exists, the row records an error, or 30 seconds have passed.</b>

- ge: [waits until the engine has stored the blob](../../cli/src/DAL/Log/Wants.hs#L210)
- ge: [gives up after a while, but leaves the want](../../cli/src/DAL/Log/Wants.hs#L254)
- app: [says what a download waits for](../../Nodal/NodalTests/EmbeddedServiceTests.swift#L314) – The engine is only its lock here, so that the file comes when the test says so.
- Not checked: The initial check isn't isolated, and the tests have times shorter than thirty seconds.

<a name="no-test-3"></a><b>`ge` registers with `notify_register_file_descriptor`, so it can wait in GHC's I/O manager.</b>

- **Nothing checks this.**
- Not checked: It says how, not what. The tests of waiting would fail without it.

<b>If no engine is running, the client fails at once: "can't download the data: the sync service isn't running" (`sync-service-not-running`).</b>

- ge: [fails at once if no engine runs, and leaves the want for the next](../../cli/src/DAL/Log/Wants.hs#L230)
- app: [downloads what the user looks at](../../Nodal/NodalTests/EmbeddedServiceTests.swift#L39) – Data that is only on another device shows when it comes, and until then why it doesn't.
- Not checked: No bound on failure latency is checked.

<b>The want stays, so the next engine that runs downloads the blob.</b>

- ge: [fails at once if no engine runs, and leaves the want for the next](../../cli/src/DAL/Log/Wants.hs#L230)
- app: [downloads what the user looks at](../../Nodal/NodalTests/EmbeddedServiceTests.swift#L39)

<b>If the engine stops while the client waits, the client waits for the hand-over time</b> (see Processes on one device).

- ge: [notices that the engine stops, and goes on with another](../../cli/src/DAL/Log/Wants.hs#L238) – (needs change notifications)
- app: **no test**
- Not checked: The replacement starts after 200 ms, not at the hand-over boundary.

<b>If the blob still hasn't come and no engine holds the lock, it fails: "the sync service stopped before it downloaded it" (`sync-service-stopped`).</b>

- ge: [notices that the engine stops, and goes on with another](../../cli/src/DAL/Log/Wants.hs#L238)
- app: **no test**

<b>If another engine holds the lock, the client goes on waiting for it.</b>

- ge: [notices that the engine stops, and goes on with another](../../cli/src/DAL/Log/Wants.hs#L238)
- app: **no test**

<b>The app waits 2 seconds instead, since its own engine may just be starting</b>, and then says that sync isn't running (`sync-service-not-running`), whether …

- app: [says what a download waits for](../../Nodal/NodalTests/EmbeddedServiceTests.swift#L314)
- Not checked: The test has a shorter time. Nothing checks that it is 2 seconds.

<b>A timeout or a recorded error fails with a readable message that keeps the underlying error.</b>

- ge: [fails with what the engine recorded, and asks again](../../cli/src/DAL/Log/Wants.hs#L223)
- ge: [gives up after a while, but leaves the want](../../cli/src/DAL/Log/Wants.hs#L254)
- app: [says what a download waits for](../../Nodal/NodalTests/EmbeddedServiceTests.swift#L314)
- app: [a failed download names what the app has](../../Nodal/NodalTests/EmbeddedServiceTests.swift#L361)

<b>Wanting is a write, so clients can't want blobs while `maintenance` is set.</b>

- ge: [wants nothing while the graph is maintained](../../cli/src/DAL/Log/Wants.hs#L288)
- app: [expect no writes, in Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L36)
- app: [a download that cannot be asked for says why](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L987) – Nothing can be asked for while the graph is rebuilt, and a tap that did nothing would leave the user waiting.
- Not checked: In ge, only rebuilding is tried.

<b>A reader that displays label texts doesn't wait for missing ones</b> (see Labels and system nodes).

- ge: **no test**
- app: [downloads what the user looks at](../../Nodal/NodalTests/EmbeddedServiceTests.swift#L39)

<b>The engine serves rows with bit 4 first, newest first, whether or not they are pinned</b>.

- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L61)
- app: [clients before all files](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L279) – What a client asks for while many files are fetched comes next.

<b>Then it serves the other pinned rows, oldest first.</b>

- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L61)

<b>When the blob is stored, the engine deletes a row that lacks bit 2.</b> On a pinned row it sets `present_at` and clears bit

- app: [downloads what is wanted](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L48)

<b>On a pinned row it sets `present_at` and clears bit 4.</b>

- app: [keeps pins](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L73)
- Not checked: The timestamp itself is unchecked.

<b>If a want fails, the engine records the error.</b>

- app: [retries later](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L308)

<b>If it has no usable key, or can't reach the bucket to find it, it records that as the error of the clients' wants, so that they don't wait in vain.</b>

- app: [never uses a wrong key](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L129) – With a wrong key, everything good in the bucket looks like junk.
- Not checked: An unreachable bucket during key discovery is unchecked.

If it has no usable key, or can't reach the bucket to find it, it records that as the error of the clients' wants, <b>so that they don't wait in vain. The wants stay.</b>

- app: [retries later](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L308)

<b>A pinned file is tried again with backoff, doubling from 30 seconds to an hour.</b>

- app: [retries later](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L308)
- app: [never comes alone](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1444) – Nothing else is wanted, and discovery works: a file whose third part never comes is asked for less and less often, and the first two are fetched only once.

<b>The engine keeps this schedule in memory, so after a restart it tries once at once.</b>

- app: [tries pinned ones at once after a restart](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1604) – Only the memory of the engine holds the times of the next tries.

If the bucket can't be reached, <b>a client's want records that at once, and the file is tried again after 5 seconds, then after twice as long each time, up to a minute, and at once when the bucket has answered something.</b>

- app: [lost connection of a client](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1169) – Who waits is told at once, and gets the file soon after the connection is back, also while pinned files wait for the next discovery.

<b>After about 20 failures in a row, no more pinned files are requested until the next discovery that succeeds.</b>

- app: [lost connection](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1142) – A lost connection ends the pass. It says nothing about a file, and the next discovery goes on.
- app: [offline for hours](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1202) – A client can be gone for long, so its file is asked for less and less often, but at once if the bucket has answered, or a client asks again.

<b>A request that got no answer counts against its file only if the file's try before got none either and the bucket has answered something in between: a file, a part of one or a whole discovery.</b>

- app: [never comes among others](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1420) – If others come, the connection is there, so a file that never does has a backoff.
- app: [never comes alone](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1444)
- app: [never comes for a client](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1480) – A file that alone doesn't come is asked for less and less often, also for a client.

<b>So a lost connection counts against no file, and one that always fails doesn't use up the connection.</b>

- app: [lost connection](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1142)
- app: [never comes alone](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1444)

<b>While the system calls the connection expensive or constrained, as with mobile data, a personal hotspot or Low Data Mode, the engine requests no file that only a pin wants.</b>

- app: [only what a client asks for comes](../../Nodal/GraphKit/Tests/GraphSyncTests/MeteredConnectionTests.swift#L76)
- app: [stops while it asks](../../Nodal/GraphKit/Tests/GraphSyncTests/MeteredConnectionTests.swift#L166) – The connection changes while the engine makes several requests.
- Not checked: The tests say how the device is connected. What the system says of a real connection is unchecked.

<b>What a client wants, label texts included, and everything else that the engine sends and receives uses any connection.</b>

- app: [only what a client asks for comes](../../Nodal/GraphKit/Tests/GraphSyncTests/MeteredConnectionTests.swift#L76)
- app: [stopped large file is opened](../../Nodal/GraphKit/Tests/GraphSyncTests/MeteredConnectionTests.swift#L141) – Somebody opens it then, or while its first part comes.
- app: [goes on by itself](../../Nodal/GraphKit/Tests/GraphSyncTests/MeteredConnectionTests.swift#L440) – An app that is opened without a connection and then gets mobile data, and then Wi-Fi. That alone wakes the engine, whose next discovery is far away.

<b>A large file stops before its next part then, and goes on later where it stopped.</b>

- app: [large file stops at the next part](../../Nodal/GraphKit/Tests/GraphSyncTests/MeteredConnectionTests.swift#L119) – The first request finds out that the file is large, and two more bring two of its three parts.
- app: [large file begun anew stops too](../../Nodal/GraphKit/Tests/GraphSyncTests/MeteredConnectionTests.swift#L196) – What is here is wrong, which shows only at the end. So the file is begun anew, which takes as many requests, and that doesn't go on without Wi-Fi either.

<b>The engine goes on by itself when the system says that the connection has changed.</b>

- app: [goes on by itself](../../Nodal/GraphKit/Tests/GraphSyncTests/MeteredConnectionTests.swift#L440)

<b>That lasts until this loading is done or the setting is turned off.</b>

- app: [loads anywhere until all is there](../../Nodal/GraphKit/Tests/GraphSyncTests/MeteredConnectionTests.swift#L289) – - Parameter goesOn: whether the next engine knows what the one before it has pinned.
- app: [turning it off or on again ends the permission](../../Nodal/GraphKit/Tests/GraphSyncTests/MeteredConnectionTests.swift#L423)

<b>A client writes it together with `pin_all`, and the engine deletes it once it has asked for every pinned file, none of those left failed in a way that can pass by itself, and the device has read the whole history.</b>

- app: [loads anywhere until all is there](../../Nodal/GraphKit/Tests/GraphSyncTests/MeteredConnectionTests.swift#L289)
- app: [all files on a metered connection](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphActionsTests.swift#L185) – On a metered connection, the user chooses whether the files wait. `ge` only says that they do.

<b>A file that the bucket lacks or refuses, or that doesn't fit on the disk, doesn't keep it, since files that are added later would load over mobile data then.</b>

- app: [ends without a file](../../Nodal/GraphKit/Tests/GraphSyncTests/MeteredConnectionTests.swift#L350) – A file that can't come doesn't keep the permission for all that are added later. One whose error can pass by itself does.

<b>One that gets no answer, a cut-off one or a server error keeps it, for ever if that never ends, since the engine can't tell that from trouble that passes.</b>

- app: [ends without a file](../../Nodal/GraphKit/Tests/GraphSyncTests/MeteredConnectionTests.swift#L350)
- Not checked: A cut-off answer is unchecked.

<b>If the engine stops asking because the disk is full, it deletes it at once.</b>

- app: [ends without a file](../../Nodal/GraphKit/Tests/GraphSyncTests/MeteredConnectionTests.swift#L350)

<b>The engine deletes only the value that it read before it looked for files, so one that the user gives meanwhile stays.</b>

- app: [turning it off or on again ends the permission](../../Nodal/GraphKit/Tests/GraphSyncTests/MeteredConnectionTests.swift#L423)
- app: [allowed again meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/MeteredConnectionTests.swift#L388) – The user gives the permission again during the pass that ends the first one.

<b>The graph's status says how many files wait, and not as an error.</b>

- app: [goes on by itself](../../Nodal/GraphKit/Tests/GraphSyncTests/MeteredConnectionTests.swift#L440)
- app: [asks on mobile data](../../Nodal/NodalTests/SyncSettingsTests.swift#L345) – The files wait for Wi-Fi unless the user lets them load at once.

<b>It doesn't count those of which the bucket is known to have no usable copy, since the permission wouldn't bring them.</b>

- app: [ends without a file](../../Nodal/GraphKit/Tests/GraphSyncTests/MeteredConnectionTests.swift#L350)
- Not checked: The known junk is unchecked.

<b>On a retired device, which loads nothing, none waits.</b>

- app: [nothing waits on a retired device](../../Nodal/GraphKit/Tests/GraphSyncTests/MeteredConnectionTests.swift#L409) – It loads nothing, over any connection.

<b>What failed before is tried at once on the next connection, except a file that the bucket lacks or has only as junk, which keeps its time.</b>

- app: [lost wi fi](../../Nodal/GraphKit/Tests/GraphSyncTests/MeteredConnectionTests.swift#L232) – With Wi-Fi, requests fail that are under way, and none begins. What failed is asked for at once when there is Wi-Fi again. On mobile data it is no problem either.
- app: [failed before a stored file](../../Nodal/GraphKit/Tests/GraphSyncTests/MeteredConnectionTests.swift#L253) – Also one that failed before another was stored, which says that the bucket can be reached.
- app: [a missing file keeps its time](../../Nodal/GraphKit/Tests/GraphSyncTests/MeteredConnectionTests.swift#L274) – That the bucket lacks a file has nothing to do with the connection, so it waits for its time.
- Not checked: Junk is unchecked.

<b>Without a connection, and until the system has said how the device is connected, no pinned file is requested either, since the next connection can be mobile data.</b>

- app: [unknown connection](../../Nodal/GraphKit/Tests/GraphSyncTests/MeteredConnectionTests.swift#L98) – Without a connection, or before the system has said how the device is connected, nobody is told that files wait for Wi-Fi.

<b>A `file:` bucket needs no connection, so nothing waits there.</b>

- app: [a directory needs no connection](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L216) – A Mac that is offline can have its bucket on a drive.
- app: [all files without a connection](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphActionsTests.swift#L210) – Without a connection, the engine waits by itself, and nobody can say for which one. A bucket in a directory needs none.

<b>The graph's status says why pinned files don't come, also if discovery works and only files get no answer.</b>

- app: [says why during a long pass](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1312) – Discovery works, and each file fails so slowly that one succeeds before 20 files have failed, so that the pass goes on. Its end isn't awaited to say why no file comes.
- app: [files that do not come](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1014) – Discovery works, and no request for a file gets an answer. The status says so until one comes, also that of the next engine.
- app: [files that do not come](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1944) – As the engine records it. The code at the end says that it can end by itself.

<b>Pins. `meta.pin_all` is a setting of the device that clients write.</b>

- ge: **no test**
- app: [all files](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1968)

<b>While it is on, the engine adds wants with bit 2 for the blobs of versions that arrive.</b>

- app: [keeps all files](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L107)
- Not checked: The arriving file is fetched but its exact pin bits are unchecked.

<b>When it is turned on, the engine does the same for every version in the log, replaced ones included, so that this device then holds all that the graph ever named.</b>

- app: [keeps all files](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L107)

<b>That holds each time it is turned on, also shortly after it was turned off.</b>

- app: [all files off and on](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L166) – The engine must notice it if the setting was off only for a moment.

<b>The engine only looks whether a file is there, and makes its name durable before it sets `present_at`</b>: a program that was killed may have left a name that a power failure would take away.

- app: [pin arrivals flushes a file that is there](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1855) – Pinning all files sets `present_at` for a file that is here only once its name is durable, and once the folder can be opened again it ends up present without a download.
- app: [pin arrivals flushes nothing when nothing is new](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1891) – A second pass with nothing new flushes nothing, also on a new engine starting over.
- other check: [check kills, in formalization/engine/swift/Power.swift](../../formalization/engine/swift/Power.swift#L34)

<b>It doesn't check the content, since that would mean reading every file at each start.</b>

- app: [pinning checks no content](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1622) – Pinning reads no file, so a damaged one counts as there.

<b>A damaged one is found when a program reads it, and by `ge backup`.</b>

- ge: [leaves out damaged and unreadable files, and copies the rest](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L230)
- app: [blobs](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L770)

Files that have disappeared: <b>when an engine starts, and when a client turns the setting on, also if it is on already, `present_at` is cleared for each file that isn't there any more, so that the engine downloads it again.</b>

- app: [fetches again what disappeared](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L211) – Files that had arrived and disappeared come again when an engine starts, and when the setting is turned on although it is on.

<b>Until then, `present_at` tells `ge fsck` and `ge backup` that this device had the file, so neither takes its absence for a download that hasn't ended.</b>

- ge: [a file that has disappeared from a device that keeps all files](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L462)
- ge: [where a synced graph lacks files](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L214)
- ge: [says what a backup lacks](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L281)

<a name="no-test-4"></a><b>A running engine doesn't look for such files, since that would mean asking for every file again and again.</b>

- **Nothing checks this.**
- Not checked: That it does nothing isn't checked.

<b>Files that only a change waiting for an update names can't be known, so the program says how many such changes there are.</b>

- app: [all files but those of an unknown change](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1999) – Its files may be on no other device, so the user mustn't think that all are here.

<b>Turning the setting off clears only bit 2.</b> The row is deleted only when no bit is left, so a client's want survives.

- app: [keeps all files](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L107)

<b>The row is deleted only when no bit is left, so a client's want survives.</b>

- ge: **no test**
- app: [keeps all files](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L107)

## [Fetching](../../docs/storage-sync-next/blobs.md#fetching)

<b>The engine looks for a blob under `blobs/v1/<blob tag hex>`, computed with the graph's name key.</b>

- shared case: [blob tags](../../docs/storage-sync-vectors/encryption.json#L272)
- shared case: [blob one byte](../../docs/storage-sync-vectors/encryption.json#L332) – A blob of 1 byte, padded by 1.

<b>It opens the object while streaming it, and writes each opened chunk to a temporary file in `blobs/`.</b>

- app: [large objects are piecewise](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L55)
- app: [cancelled in the middle](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1796) – Only the part of a large file stays, and nobody is told of an error.
- Not checked: No test sees where the opened chunks go.

<b>Before it renames the file, every chunk must have been opened and its padding checked, and the content's hash must match.</b>

- app: [damaged objects](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L334)
- app: [content of another name](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L505) – Whole objects with the right key, in one request and in parts, but of other content.
- shared case: [nonzero padding](../../docs/storage-sync-vectors/encryption.json#L1009) – The padding byte is 1.
- shared case: [blob under another name](../../docs/storage-sync-vectors/encryption.json#L1226) – Sealed for this name, which isn't that of the content.
- Not checked: For the padding, the vectors check rejection, not the rename boundary.

<b>Then it makes the file and its name durable, as for other blob files.</b>

- app: [flushes a file that is there](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1838) – A wanted file that is there counts only once its name is durable.
- Not checked: The test covers an existing file's directory only.

<b>The engine fetches an object with one GET, or with ranges that all carry `If-Match` with the first response's ETag.</b>

- app: [replaced during every download](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L566) – An object that changes again and again ends the attempt.
- Not checked: Replacement is detected but every range header is not inspected.

<b>The engine fetches several files at the same time, with up to 52 connections to a host for everything that it does.</b>

- app: [connections for all requests](../../Nodal/GraphKit/Tests/GraphSyncTests/HTTPObjectStoreTests.swift#L220) – None of an engine's requests waits for another to end, which would use up its timeout.
- app: [fetches several at once](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1076) – All of them are stored, with never more requests at once than there may be, and by fewer transactions than files.

<b>Those that have arrived are stored as a group: all their contents are durable before the first name, and all names before the transaction that marks them.</b>

- app: [no names before the contents are flushed](../../Nodal/GraphKit/Tests/GraphLogStoreTests/BlobFlushTests.swift#L105)
- app: [flushes the names last](../../Nodal/GraphKit/Tests/GraphLogStoreTests/BlobFlushTests.swift#L88) – A transaction may refer to a file only once its name is durable, also if another program has made it.
- other check: [check kills, in formalization/engine/swift/Power.swift](../../formalization/engine/swift/Power.swift#L34)

<b>A client's file goes first, and is stored without waiting for a group.</b>

- app: [client takes over](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1121) – A client gets what is under way already, without a request twice, and before all others.
- app: [pinned ones pause for a client](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1506) – While a client's file is under way, no request for a pinned one begins, though there may be more requests.

<b>What has arrived of it stays when the download stops, also when the program is killed, and the next engine fetches only the rest, and the first chunk again.</b>

- app: [next engine goes on](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L666) – Only the first chunk, and the one that the end of the last part cut, come twice.
- app: [many stops](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L685) – Each of them gets one part further.
- app: [goes on after a lost connection](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L699) – The same engine goes on too, once the connection is back.
- app: [goes on after any chunk](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L82) – Another opener goes on after any chunk, also one that holds only padding, and in another envelope too. What comes after the last whole chunk of the file is given again.
- Not checked: No test kills a program during a download. The tests change its file as a kill would leave it.

Its name has the hash of the blob, and <b>its length, with zeros for the padding, tells where to go on</b>.

- app: [goes on within the padding](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L677) – The padding of a file of several GB fills many parts, and they come only once too.
- app: [goes on after any chunk](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L82)

<b>The length grows only when a chunk has been opened and its padding checked</b>, so no later engine has to do that again.

- app: [damaged behind what is here](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L773) – A chunk in the bucket is damaged, in the middle of a part. Both tries are made in one visit, and the second one doesn't fetch what was here before. Otherwise a file that takes several visits could be downloaded for ever, without a word.
- Not checked: No test has a large object whose padding is wrong, or looks at the file between the write and the change of its length.

<b>If the object has another ETag by then, the download goes on all the same</b>: another envelope of the same content has the same chunks, and what is here is opened already.

- app: [replaced meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L801) – What is here goes on in the new envelope, whenever the object is replaced.
- app: [replaced during a download](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L587) – It goes on with the new envelope.

<b>Nothing of the file is read when a download goes on</b>, since reading several GB could take a whole visit.

- app: [reads nothing before the end](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L860) – However much is here, a visit that gets a part brings the download further: nothing of the file is read before it is whole.

When the last chunk is open, <b>the engine cuts the file to the content's length, which the first chunk tells, and hashes all of it from the disk</b>.

- app: [torn file](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L726) – The program was killed while it wrote, or the power failed: the end of the file is missing, or doesn't hold what came. Only what is wrong comes again, or everything, once.
- app: [goes on within the padding](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L677)
- app: [whole object for the first part](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L916) – A bucket that ignores the range, and then has other content.

<b>Nothing writes to it from then until it is renamed, and the engine holds a lock on it.</b>

- app: [second engine](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L881) – The engine's lock prevents two at once. If it fails, neither writes to the other's file.
- app: [another file in its place](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L899) – Another file is where the one was that this engine wrote and checked.
- Not checked: The second engine comes during the download, not between the hash and the rename.

<b>The engine empties the file, notes in its name that it begins anew, and downloads everything again.</b>

- app: [torn file](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L726)
- app: [other content over visits](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L821) – The object opens, and has other content. No visit is long enough for all of it, so only the name of the file here can tell that it was wrong before.

<b>If the hash is wrong again, the object counts as junk.</b>

- app: [other content over visits](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L821)
- app: [torn file and junk](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L752) – A wrong file here doesn't count as a wrong object.

<b>A chunk that doesn't open counts as junk at once, and what was kept stays for the second try.</b>

- app: [damaged behind what is here](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L773)
- app: [damaged once](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L605) – Damage from transit goes with a second download, which goes on before the damaged chunk.

<b>The engine deletes the temporary file of a blob that nobody wants any more, that the bucket lacks or has only as junk, or that can't be written.</b>

- app: [frees what nobody wants](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L948)
- app: [gone from the bucket meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L932) – The bucket lacks it now, so the part is of no use.
- app: [frees what cannot be stored](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1010) – A file is where its folder should be, since its download began.
- app: [torn file and junk](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L752)
- app: [temporary files](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1436) – What a stopped engine left in its cache goes, and what other programs may be writing stays.

<b>It deletes all of them when the graph goes to another bucket or the device is retired.</b>

- app: [frees downloads of the old bucket](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L959) – Perhaps no engine comes any more.
- app: [frees what nobody wants](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L948)

<b>While less than 1 GB of the disk is free, or the rest doesn't fit, it deletes those that no client waits for, since they may be what fills the disk.</b>

- app: [frees parts on a full disk](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L970) – With less free than is left alone, only a client's goes on.
- app: [room for the rest](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1021) – What is here already needs no more room. If the rest doesn't fit, it is freed.
- app: [room for two rests](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L987) – The rests of two fit alone, and not together.

<b>An object that fails as junk is fetched a second time.</b>

- app: [damaged objects](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L334)
- app: [damaged once](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L605)

<b>If that fails too, the want records the error of Encryption: Sealing and opening in pieces, which names the object and says what to do, and is tried again with backoff.</b>

- app: [damaged objects](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L334)
- Not checked: The retry delay after corruption is unchecked.

<b>Another key is never tried, because the header names the key to use</b> (see Encryption).

- shared case: [unknown key id](../../docs/storage-sync-vectors/encryption.json#L669) – Sealed with another key for the same graph id.
- Not checked: The vector shows that the object is refused, not that no other key was tried.

## [Collection and eviction](../../docs/storage-sync-next/blobs.md#collection-and-eviction)

<a name="no-test-5"></a><b>Version 1 keeps all data and all blobs.</b>

- **Nothing checks this.**
- Not checked: No test looks for a deletion. The programs have no code for it.

<b>Version 1 evicts nothing.</b>

- ge: **no test**
- app: [keeps all files](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L107)
- Not checked: Only turning off all-files is checked.

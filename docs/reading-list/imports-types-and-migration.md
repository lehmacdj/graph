# Imports, types and migration

[The document](../../docs/storage-sync-next/imports-types-and-migration.md) · [All documents](README.md)

<details><summary>3 of 93 rules have no test</summary>

- `ge`'s `vi` names the file for the editor by the stated type, also for an image, and by the content if none is stated. [↓](#no-test-1)
- The date tree and `file-hashes` are not imported. [↓](#no-test-2)
- Any label of an edge into a file counts as a name that it came with, since node files don't say which edges came from an import. [↓](#no-test-3)

</details>

<details><summary>Sections</summary>

- [URL imports](#url-imports)
  - [Where imported URLs are stored](#where-imported-urls-are-stored)
- [Directory imports](#directory-imports)
- [Reusing a node with the same content](#reusing-a-node-with-the-same-content)
- [Media types and file extensions](#media-types-and-file-extensions)
  - [Text without a final newline](#text-without-a-final-newline)
  - [Who writes types](#who-writes-types)
  - [How a type is found](#how-a-type-is-found)
  - [Reading types](#reading-types)
  - [When a file changes](#when-a-file-changes)
- [Importing node files](#importing-node-files)
- [Node-file graphs until the migration](#node-file-graphs-until-the-migration)

</details>

## [URL imports](../../docs/storage-sync-next/imports-types-and-migration.md#url-imports)

<b>A URL import is part of the change of the command that names it, so a command that fails leaves nothing of it in the log.</b>

- ge: [imports a URL in the operation of the command that has it](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2278)
- ge: [imports the URL of sd and swd in their one operation](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2488)
- ge: [imports a URL of at in the operation of each target, and nothing for one that fails](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2300)

<b>On a node-file graph it is a change of its own and stays.</b>

- ge: [keeps the import of a URL on node files when its command fails](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2322)

<b>Questions and downloads come before the transaction, so that no transaction waits for the user or the network.</b>

- ge: [fetches a URL before the transaction that imports it](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L991)
- ge: [refuses ls and cd of a path with a URL while the graph is maintained, before it fetches](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1332)
- ge: [asks about a dualized graph before a URL's transaction, holding up no writer](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L897)

<b>A new session downloads a URL again</b>, since reusing the earlier import is opt-in: the user names its node by the …

- ge: [keeps what a URL led to when its content has changed](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2376)

### [Where imported URLs are stored](../../docs/storage-sync-next/imports-types-and-migration.md#where-imported-urls-are-stored)

<b>The node labelled `https` holds both http and https URLs.</b>

- ge: [splits URLs, and refuses labels that aren't URLs](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L516)
- ge: [imports a URL in the operation of the command that has it](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2278)
- other check: [check seeds, in formalization/import/check.py](../../formalization/import/check.py#L558)

<b>The domain is in lowercase, with the port if the URL has one.</b>

- ge: [stores a URL by its domain, and refuses one with a user name](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2446)
- ge: [splits URLs, and refuses labels that aren't URLs](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L516)
- ge: [imports a URL in the operation of the command that has it](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2278)
- other check: [check seeds, in formalization/import/check.py](../../formalization/import/check.py#L558)

<b>Twin domain nodes are handled like plain-label twins.</b>

- ge: [reads all twins of a URL's domain, writes under the first, and merges them with mg](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2337)

The rest of the URL is one label, <b>exactly as the user typed it but for the normalization to NFC, with the query string and the fragment</b>.

- ge: [fetches a URL and labels its edge exactly as it was typed, in both stores](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L947)
- ge: [stores the fragment of a URL, and its text in NFC, but fetches it as typed](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L930)

The split: <b>the domain ends at the first `/`, `?` or `#`, and a slash right after it belongs to neither part</b>.

- ge: [splits URLs, and refuses labels that aren't URLs](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L516)
- other check: [check seeds, in formalization/import/check.py](../../formalization/import/check.py#L558)

<b>A URL with a user name or password is refused.</b> Storing the user name would put passwords into listings and into the history …

- ge: [stores a URL by its domain, and refuses one with a user name](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2446)

If the content of a URL changed, <b>a new import keeps the old edge beside the new one</b>, so that the URL leads to everything that it has served.

- ge: [keeps what a URL led to when its content has changed](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2376)

## [Directory imports](../../docs/storage-sync-next/imports-types-and-migration.md#directory-imports)

<b>The creation time of a new node is the creation date of its file or folder.</b>

- ge: [gives what :import creates the dates of the files, and finds it by any twin](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1057)

<b>The add-node also records the modification date</b>, which nothing shows (see Operations: Add node).

- ge: [gives what :import creates the dates of the files, and finds it by any twin](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1057)

<b>An import never opens a database file of the open graph</b> (see Local database: Only SQLite opens the files of an open database).

- ge: [refuses :import of the open graph's own database, by whatever path, before it opens a file](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1223)

## [Reusing a node with the same content](../../docs/storage-sync-next/imports-types-and-migration.md#reusing-a-node-with-the-same-content)

<b>The same place comes first: the node that the edge leads to already.</b>

- ge: [imports files, each content as one blob, and imports them again](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1038)
- ge: [gives what :import creates the dates of the files, and finds it by any twin](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1057)

<b>Elsewhere, the node must also have the type that the import finds.</b>

- ge: [gives imports their types, and finds a node with the content and the type](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L183)

<b>A label is never taken for a file, nor is a node that holds a label's name or a system node, even if the user gave it a type.</b>

- ge: [gives imports their types, and finds a node with the content and the type](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L183)
- ge: [takes no label and no holder of a label's name for a file, also with a type](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L207)

## [Media types and file extensions](../../docs/storage-sync-next/imports-types-and-migration.md#media-types-and-file-extensions)

<b>A member of a node directly under `mime-types` has no type.</b>

- ge: [takes only the shape of the trees for types](../../cli/src/Graph/TypeTree.hs#L361)
- app: **no test**

<b>A type can be a kind of several others, and the relationship passes on.</b>

- ge: [follows what a type is a kind of as far as it goes, also in a circle](../../cli/src/Graph/TypeTree.hs#L409)
- app: **no test**

<b>So of several nodes there, a writer uses the one that isn't a kind of another.</b>

- ge: [uses a variant for its extension, and the general type for the name](../../cli/src/Graph/TypeTree.hs#L393)
- ge: [counts twins as one type](../../cli/src/Graph/TypeTree.hs#L405)
- ge: [uses a variant that the user made for an extension](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L137)
- app: [uses the type that is no variant](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L207)

<b>Programs look for types in lowercase and without parameters</b>, and for extensions in lowercase and without the dot.

- ge: [has names in lowercase without parameters](../../cli/src/Models/FileTypes.hs#L80)
- ge: [is what follows the last dot of a name, in lowercase](../../cli/src/Models/ContentType.hs#L109)
- app: [has names in lowercase](../../Nodal/GraphKit/Tests/GraphLogStoreTests/FileTypeTests.swift#L11)
- Not checked: Only the table and the extension of a name are looked at.

<b>A program that makes a type node writes its names and relationships in the same change.</b>

- ge: [makes one node for a type, with its names and what it is a kind of](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L104)
- ge: [makes a type with its names and all that it is a kind of](../../cli/src/Graph/TypeTree.hs#L424)
- app: [first data gets its type](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L172)

After that, the graph counts, and <b>no program puts back what the user removed</b>.

- ge: **no test**
- app: [uses the type that is no variant](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L207)

For a type without a node, the table counts for its own edges, so that <b>a type is judged the same just before and just after its node is made</b>.

- ge: [finds the same type before and after its node is made](../../cli/src/Graph/TypeTree.hs#L433)
- app: **no test**

### [Text without a final newline](../../docs/storage-sync-next/imports-types-and-migration.md#text-without-a-final-newline)

<b>Labels and nodes that hold a label's name count as `text/noeol` without an edge.</b>

- ge: [stores what vi's editor saved, but for the newline after a label's text](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1692)

<b>For data of this type, `vi` drops the newline that an editor adds at the end. It never does so if the data ended in one before</b>, or if the content isn't UTF-8 text without U+0000: in UTF-16, say, that byte …

- ge: [drops the newline that an editor adds to text/noeol](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L641)
- ge: [keeps a newline that text/noeol ended in before, and an empty last line](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L651)

It never does so if the data ended in one before, or <b>if the content isn't UTF-8 text without U+0000: in UTF-16, say, that byte can be half of a character</b>.

- ge: [drops the newline that an editor adds to text/noeol](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L641)
- ge: [does so for the name of a label too, unless the new content isn't text](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L657)
- ge: [drops no half of a character of UTF-16, which file(1) calls text](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L665)

<b>All other data is stored exactly as the editor saved it.</b>

- ge: [stores what vi's editor saved, but for the newline after a label's text](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1692)

### [Who writes types](../../docs/storage-sync-next/imports-types-and-migration.md#who-writes-types)

<b>Whoever first gives a node its data also writes its type, in the same change.</b>

- ge: [gives data its type when a node gets its first data](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L77)
- ge: [gives imports their types, and finds a node with the content and the type](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L183)
- app: [first data gets its type](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L172)

<b>A program that finds a type only to show some data never stores it.</b>

- ge: [stores no type that it finds only to show the data](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L545)
- app: **no test**

<b>Labels, nodes that hold a label's name and system nodes get no type edge.</b> The list of texts would be mostly labels.

- ge: [gives none to what holds a label's name, or by sd or swd](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L92)
- ge: [gives data its type when a node gets its first data](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L77)
- app: [labels and typed nodes get no type](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L260)
- Not checked: The app's test has no plain label.

<b>A node that gets its first data from `sd` or `swd` stays without a type</b>, since its content may not be on the device.

- ge: [gives none to what holds a label's name, or by sd or swd](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L92)

### [How a type is found](../../docs/storage-sync-next/imports-types-and-migration.md#how-a-type-is-found)

<b>The content says what kind of file it is, and the extension says which one exactly.</b>

- ge: [type vectors, in cli/src/Graph/TypeTree.hs](../../cli/src/Graph/TypeTree.hs#L499)
- ge: [takes what isn't UTF-8 or has U+0000 for text only if file(1) does](../../cli/src/Models/ContentType.hs#L344)
- app: [types](../../Nodal/GraphKit/Tests/GraphLogStoreTests/MediaTypeTests.swift#L38)
- other check: [check types, in formalization/import/check.py](../../formalization/import/check.py#L574) – The type model against the vectors that every program shares

<b>An extension counts only if its type fits the content.</b>

- ge: [type vectors, in cli/src/Graph/TypeTree.hs](../../cli/src/Graph/TypeTree.hs#L499)
- other check: [check types, in formalization/import/check.py](../../formalization/import/check.py#L574)

<b>For a web page, only kinds of HTML do, since a page about `README.md` isn't Markdown.</b>

- ge: [type vectors, in cli/src/Graph/TypeTree.hs](../../cli/src/Graph/TypeTree.hs#L499)

<b>Text fits every kind of text but a list of URLs</b>, so a guess about text never contradicts another kind of text.

- ge: [corrects a type that fitted the old data and contradicts the new, in one change](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L269)
- app: **no test**
- Not checked: The test covers only a bookmark that becomes a note.

<b>A ZIP fits Word's type, and a Word file fits that of ZIP.</b>

- ge: [knows what contradicts a type](../../cli/src/Graph/TypeTree.hs#L416)
- Not checked: Only the own type and a type that is no kind of it are tried.

<b>Content that `file` doesn't recognize fits every type, so it never corrects anything.</b>

- ge: [knows what contradicts a type](../../cli/src/Graph/TypeTree.hs#L416)
- ge: [corrects nothing that the content leaves in doubt, or that the user set](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L319)

`file` takes notes with a few commas for CSV, and a note that starts with a date for mail, <b>so those two types need the extension</b>.

- ge: [type vectors, in cli/src/Graph/TypeTree.hs](../../cli/src/Graph/TypeTree.hs#L499)
- other check: [check types, in formalization/import/check.py](../../formalization/import/check.py#L574)

One sign of it alone would make Markdown of shell comments and of plain lists, <b>so it takes two different ones</b>.

- ge: [type vectors, in cli/src/Graph/TypeTree.hs](../../cli/src/Graph/TypeTree.hs#L499)
- ge: [takes only a fence that is closed for code](../../cli/src/Models/ContentType.hs#L340)
- app: [types](../../Nodal/GraphKit/Tests/GraphLogStoreTests/MediaTypeTests.swift#L38)
- other check: [check types, in formalization/import/check.py](../../formalization/import/check.py#L574)

### [Reading types](../../docs/storage-sync-next/imports-types-and-migration.md#reading-types)

<b>When the app shows an image or gives it to another program, what the content is counts more than the stated type</b>, since an image can be told by its content.

- app: [names have the extension of the type](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DataCopyTests.swift#L65)
- app: [a row keeps its image](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L1129) – A row that is scrolled away and back doesn't make its image again. The image shows although the graph states another type.

<b>For all else only the stated type counts</b>, since the content of a text doesn't say which kind of text it is.

- app: [names have the extension of the type](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DataCopyTests.swift#L65)

<a name="no-test-1"></a>`ge`'s `vi` <b>names the file for the editor by the stated type, also for an image, and by the content if none is stated</b>.

- **Nothing checks this.**
- Not checked: Only run by hand.

<b>Opening a node in the app downloads its data only up to 20 MB, on every kind of connection.</b>

- app: [large data waits for the user](../../Nodal/NodalTests/EmbeddedServiceTests.swift#L171) – Above the limit, looking at a node downloads nothing until the user asks, and then goes on also when the user has left the node.
- app: [opening a node downloads up to20 MB](../../Nodal/NodalTests/EmbeddedServiceTests.swift#L227)

<b>Other programs never get a blob's path, only a copy, since a program that saves over the file destroys the data.</b>

- app: [copies are not the graphs file](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DataCopyTests.swift#L35)
- app: [data in the database and in a file](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L220)

### [When a file changes](../../docs/storage-sync-next/imports-types-and-migration.md#when-a-file-changes)

<b>A command of `ge` that sets a node's data corrects its types in the same change, but only where the content leaves no doubt.</b>

- ge: [corrects a type that fitted the old data and contradicts the new, in one change](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L269)
- ge: [corrects nothing that the content leaves in doubt, or that the user set](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L319)

<b>A type that contradicted the old content too was set by the user, and stays.</b>

- ge: [corrects nothing that the content leaves in doubt, or that the user set](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L319)

<b>If `ge` can't tell what the old content was, it corrects nothing.</b>

- ge: [warns if the old data was not here, in conflict or none, with commands that correct the types](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L357)

<b>It only lists.</b>

- ge: [lists the files whose types don't fit, with commands that correct them](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L451)

<b>Its exit code is 0 all the same</b>, since a type that doesn't fit is no damage.

- ge: [lists the files whose types don't fit, with commands that correct them](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L451)

## [Importing node files](../../docs/storage-sync-next/imports-types-and-migration.md#importing-node-files)

<b>The source is never changed, down to the modes and dates of its files.</b>

- ge: [carries over nodes, edges, data, times, types and URLs](../../cli/src/Graph/Import/NodeFilesSpec.hs#L81)
- ge: [leaves nothing behind and the source as it is if it is stopped at any question](../../cli/src/Graph/Import/NodeFilesSpec.hs#L672)
- ge: [asks at a terminal what it can't import as it is, also while its messages go through tee](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L333)
- other check: [check seeds, in formalization/import/check.py](../../formalization/import/check.py#L558)
- other check: [check settled, in formalization/import/check.py](../../formalization/import/check.py#L230) – An import at a terminal, compared with a graph that is put right

<b>The new graph appears at `<dir>` only when it is complete.</b>

- ge: [leaves nothing when the disk is full, at any point, and says so](../../cli/src/Graph/Import/NodeFilesSpec.hs#L1085) – (hdiutil makes the disk)
- ge: [cleans up after an import that is ended by signals, however many](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L499)
- ge: [leaves alone what appears at the target during the import](../../cli/src/Graph/Import/NodeFilesSpec.hs#L1077)
- ge: [leaves nothing behind and the source as it is if it is stopped at any question](../../cli/src/Graph/Import/NodeFilesSpec.hs#L672)
- ge: [asks at a terminal what it can't import as it is, also while its messages go through tee](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L333)
- other check: [check cases, in formalization/import/check.py](../../formalization/import/check.py#L589) – Each case prepares a folder. The import then has to refuse with the code, or to succeed if there is none.

<b>Nothing may be at `<dir>` before, not even an empty directory</b>: the import would replace it, and its permissions and attributes would be lost.

- ge: [refuses places that can't be used, without leaving anything](../../cli/src/Graph/Import/NodeFilesSpec.hs#L135)
- other check: [check cases, in formalization/import/check.py](../../formalization/import/check.py#L589)

<b>If the source changes meanwhile, the import stops.</b>

- ge: [stops if the source changes, whenever that is](../../cli/src/Graph/Import/NodeFilesSpec.hs#L1038)
- other check: [check cases, in formalization/import/check.py](../../formalization/import/check.py#L589)

<b>What belongs to a node and can't be read is asked about.</b>

- ge: [lists all that stops an import at once, before it reads data](../../cli/src/Graph/Import/NodeFilesSpec.hs#L169)
- ge: [refuses data that is no file, and takes links to files](../../cli/src/Graph/Import/NodeFilesSpec.hs#L1021)
- other check: [check refusal, in formalization/import/check.py](../../formalization/import/check.py#L182) – What an import without a terminal says: each kind with its number
- Not checked: The random graphs have no socket and no device.

<b>Conflict copies of iCloud and data files without a node stay with the old files, and the import names them at the end.</b>

- ge: [leaves out files that it doesn't know, and says what conflict copies are](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L565)
- ge: [knows what iCloud makes of them](../../cli/src/Graph/Import/NodeFiles/Source.hs#L353)
- ge: [says that a conflict copy is the only one if its original is no file](../../cli/src/Graph/Import/NodeFiles/Source.hs#L361)
- other check: [check report, in formalization/import/check.py](../../formalization/import/check.py#L301)
- other check: [compare copy, in formalization/import/source.py](../../formalization/import/source.py#L84) – Whether it is a conflict copy

<b>So do Finder tags and other attributes that a user sets.</b>

- ge: [names the data files with attributes that a user set](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L542) – (ge reads extended attributes only there)

<b>The import takes the file, and names those with other versions at the end</b>, since the old graph may never be opened again.

- ge: [names the files of which iCloud keeps other versions](../../cli/src/Graph/Import/NodeFilesSpec.hs#L456)
- ge: [finds no other versions of a file that iCloud doesn't have](../../cli/src/System/Directory/ICloud.hs#L195)
- Not checked: Only iCloud can make such a version, so the tests say that there are some.

<b>So the import asks first.</b>

- ge: [refuses times later than now, unless they are to be cut](../../cli/src/Graph/Import/NodeFilesSpec.hs#L968)
- other check: [check refusal, in formalization/import/check.py](../../formalization/import/check.py#L182)

<b>What can't be carried over as it is gets settled only in the new graph, and the user chooses how.</b>

- ge: [repairs damage only in the new graph, and only if told to](../../cli/src/Graph/Import/NodeFilesSpec.hs#L719)
- ge: [has for each question the choices that it shows](../../cli/src/Graph/Import/NodeFilesSpec.hs#L620)
- other check: [check refusal, in formalization/import/check.py](../../formalization/import/check.py#L182)
- other check: [check settled, in formalization/import/check.py](../../formalization/import/check.py#L230)

<b>Enter never drops anything, so that it is safe to press it at every question.</b>

- ge: [settles all at once that loses nothing, with Enter only](../../cli/src/Graph/Import/NodeFilesSpec.hs#L578)
- other check: [check settled, in formalization/import/check.py](../../formalization/import/check.py#L230)

<b>A file whose newest version is only in iCloud is asked about before it is read.</b> That goes for a file whose content the system took off the device, and for one …

- ge: [asks about files whose content is only in iCloud before it reads any](../../cli/src/Graph/Import/NodeFilesSpec.hs#L198)
- ge: [asks for the newest version of a file that iCloud has a newer one of](../../cli/src/Graph/Import/NodeFilesSpec.hs#L240)
- ge: [never goes on without the newest version of a node file, and says how to download many](../../cli/src/Graph/Import/NodeFilesSpec.hs#L266)
- ge: [has the shell find outdated files too, if they are many](../../cli/src/Graph/Import/NodeFiles/Source.hs#L391)
- ge: [names the files of a synced source for which the system doesn't say whether they are the newest](../../cli/src/Graph/Import/NodeFilesSpec.hs#L301)
- ge: [fails if the system can't say whether iCloud has a newer version of a file](../../cli/src/Graph/Import/NodeFilesSpec.hs#L286)
- ge: [takes it for no change if iCloud takes the content of a file away or brings it](../../cli/src/Graph/Import/NodeFilesSpec.hs#L430)
- ge: [reads no conflict copy to compare it if iCloud has its content or that of the original](../../cli/src/Graph/Import/NodeFiles/Source.hs#L400)
- ge: [asks about a file that iCloud takes away while it is imported](../../cli/src/Graph/Import/NodeFilesSpec.hs#L321)
- ge: [says that the disk is full, not that files have to be downloaded, if iCloud took some away for it](../../cli/src/Graph/Import/NodeFilesSpec.hs#L385)
- ge: [asks about a file that iCloud takes away when that makes writing the new graph fail](../../cli/src/Graph/Import/NodeFilesSpec.hs#L399)
- ge: [tells the system to download no files](../../cli/src/Graph/Import/NodeFilesSpec.hs#L416) – what iCloud does then shows only with files that it has
- ge: [asks the system about each file, unless a test says something else](../../cli/src/Graph/Import/NodeFilesSpec.hs#L422)
- ge: [reads the flags of a file](../../cli/src/System/Directory/ICloud.hs#L146)
- ge: [tells a newer version from none, from no answer and from a failure](../../cli/src/System/Directory/ICloud.hs#L165)
- Not checked: Only iCloud can take the content of a file away or have a newer one, so the tests say that it did.

<b>A node without a data file is asked about if `file-hashes` has a hash for it.</b> Its file may still be on its way from the device that added it, which this …

- ge: [asks about nodes whose data file is gone, the newest first](../../cli/src/Graph/Import/NodeFilesSpec.hs#L851)
- ge: [asks once about data that isn't usable, also if the node has a hash](../../cli/src/Graph/Import/NodeFilesSpec.hs#L939)
- other check: [check refusal, in formalization/import/check.py](../../formalization/import/check.py#L182)
- other check: [check settled, in formalization/import/check.py](../../formalization/import/check.py#L230)

<b>The newest nodes come first</b>: if data was removed from many nodes long ago, the ones that may be missing …

- ge: [asks about nodes whose data file is gone, the newest first](../../cli/src/Graph/Import/NodeFilesSpec.hs#L851)
- ge: [shows the ten newest of many nodes whose data file is gone](../../cli/src/Graph/Import/NodeFilesSpec.hs#L900)

<b>If iCloud left only a conflict copy of the data file (`<id> 2.data`), the question names it</b>, since that is probably the data.

- ge: [names the conflict copy of a data file that is gone](../../cli/src/Graph/Import/NodeFilesSpec.hs#L909)

<b>If a node file is missing and a placeholder of iCloud or a conflict copy of it is there, the question names that too</b>, since the repair would remove the edges to a node that the file may still hold.

- ge: [names the placeholders of node files beside damage](../../cli/src/Graph/Import/NodeFilesSpec.hs#L478)
- ge: [names the conflict copies of a missing node file beside damage](../../cli/src/Graph/Import/NodeFilesSpec.hs#L492)
- ge: [names a conflict copy of a missing node file also if iCloud has its content](../../cli/src/Graph/Import/NodeFiles/Source.hs#L381)
- ge: [names few of many conflict copies beside damage, and all in the list](../../cli/src/Graph/Import/NodeFilesSpec.hs#L512)
- other check: [check refusal, in formalization/import/check.py](../../formalization/import/check.py#L182)

<b>If a file with a problem was changed on several devices at once, the question says so</b>, since that likely caused it and the import takes only one version.

- ge: [says beside damage how many of its files have other versions or conflict copies](../../cli/src/Graph/Import/NodeFilesSpec.hs#L530)
- Not checked: Only iCloud can make such a version, so the tests say that there are some.

<b>A conflict copy with the same content doesn't count</b>: nothing that is missing can be in it.

- ge: [says beside damage how many of its files have other versions or conflict copies](../../cli/src/Graph/Import/NodeFilesSpec.hs#L530)
- other check: [check refusal, in formalization/import/check.py](../../formalization/import/check.py#L182)

<b>So the import warns of a source that a cloud service syncs</b>, for which it asks the system and doesn't only look at the path, since iCloud …

- ge: [warns that a graph in a synced folder may not have arrived whole](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L471)
- ge: [warns of a source that iCloud syncs, wherever it is](../../cli/src/Graph/Import/NodeFilesSpec.hs#L438)
- ge: [says that iCloud doesn't sync a directory outside of it](../../cli/src/System/Directory/ICloud.hs#L137)
- Not checked: Only the system knows what iCloud syncs, so the tests say that it does.

<b>And the question about damage says that what is missing may still be coming.</b>

- ge: [says beside damage that changes may still be coming](../../cli/src/Graph/Import/NodeFilesSpec.hs#L447)

<b>An answer holds only for exactly the cases that its question had, also if the graph changed and the import looked at it again</b>: the user hasn't seen any others.

- ge: [asks again if what a question was about differs after a new look](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L365)
- ge: [gives commands that a shell runs as they stand, looks again, and keeps the answers](../../cli/src/Graph/Import/NodeFilesSpec.hs#L681)
- ge: [asks again before it repairs damage that the question didn't have](../../cli/src/Graph/Import/NodeFilesSpec.hs#L736)

<b>Without a terminal the import refuses instead of asking.</b>

- ge: [lists all that stops an import at once, before it reads data](../../cli/src/Graph/Import/NodeFilesSpec.hs#L169)
- other check: [check refusal, in formalization/import/check.py](../../formalization/import/check.py#L182)

<a name="no-test-2"></a><b>The date tree and `file-hashes` are not imported.</b>

- ge: **no test**
- other check: [check seeds, in formalization/import/check.py](../../formalization/import/check.py#L558)

<b>What else hangs on their nodes goes to a new node, unless the user drops it.</b>

- ge: [lists every other use of what it leaves out](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L456)
- ge: [lists all that stops an import at once, before it reads data](../../cli/src/Graph/Import/NodeFilesSpec.hs#L169)
- other check: [check refusal, in formalization/import/check.py](../../formalization/import/check.py#L182)

<b>If the day has a creation time, the new node was created then too, and modified at the import</b>, so that it doesn't look like something new.

- ge: [names every new node, and keeps when a day was created](../../cli/src/Graph/Import/NodeFiles/Fixes.hs#L468)
- other check: [check settled, in formalization/import/check.py](../../formalization/import/check.py#L230)

<b>The new nodes hang from one node, to which the origin leads by `migrated-nodes`</b>, so that they don't clutter the origin.

- ge: [has for each question the choices that it shows](../../cli/src/Graph/Import/NodeFilesSpec.hs#L620)
- other check: [check settled, in formalization/import/check.py](../../formalization/import/check.py#L230)

<b>A node with one of the fixed ids that node files don't use gets a new id, since it would otherwise become a system node.</b>

- ge: [refuses ids that a SQLite graph gives to its own nodes](../../cli/src/Graph/Import/NodeFilesSpec.hs#L813)

<b>It is one operation with the import flag</b>, and the only writer of that flag (see Operations: The import flag).

- ge: [carries over nodes, edges, data, times, types and URLs](../../cli/src/Graph/Import/NodeFilesSpec.hs#L81)
- other check: [check seeds, in formalization/import/check.py](../../formalization/import/check.py#L558)

… <b>and the only writer of that flag</b> …

- ge: [flags no change of a command as an import of node files, such as one of mg or :import](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2360)
- app: **no test**

<b>Nodes keep their ids.</b>

- ge: [carries over nodes, edges, data, times, types and URLs](../../cli/src/Graph/Import/NodeFilesSpec.hs#L81)
- other check: [check seeds, in formalization/import/check.py](../../formalization/import/check.py#L558)

It can have several for a node, and each becomes an add-node, <b>so that the earliest is the creation time, the latest is the modification time</b>, and lists show the same date as before.

- ge: [takes times from the tree of dates, which it leaves out](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L438)
- ge: [carries over nodes, edges, data, times, types and URLs](../../cli/src/Graph/Import/NodeFilesSpec.hs#L81)
- other check: [check seeds, in formalization/import/check.py](../../formalization/import/check.py#L558)

<b>A node without one gets none</b>: the dates of the graph's files often say when a program copied them.

- other check: [check seeds, in formalization/import/check.py](../../formalization/import/check.py#L558)
- shared case: [import without times](../../docs/storage-sync-vectors/merge.json#L3145) – An import gives no times of its own.

So where a tag leads to a node only by edges with labels of their own, <b>the import adds a member edge beside them</b>, also for favorites and worse lists.

- ge: [adds one member edge where a tag or a list has only edges with labels of their own](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L552)
- ge: [keep all but what the import names](../../cli/src/Graph/Import/NodeFilesSpec.hs#L1320)
- other check: [check reading, in formalization/import/check.py](../../formalization/import/check.py#L357) – What ge lists at every node, in both graphs. A node has the tags that it had, and maybe more, and stays in the lists that it was in.

<b>It adds none out of `import-urls`, whose edges are addresses, and none out of `tags` itself</b>, since the new graph would show a tag without a name.

- ge: [adds no member edge for an edge that gets a system label](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L578)
- ge: [adds no member edge out of import-urls, and names those that gave a place in a list](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L607)
- ge: [adds no member edge out of tags, also if that is a tag or a list](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L614)
- other check: [build, in formalization/import/rules.py](../../formalization/import/rules.py#L494)

<b>Where a node loses a tag or its place in a list by an exception, the import names the edge.</b>

- ge: [names no edge if another gives the same tag or place in a list](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L590)
- ge: [keep all but what the import names](../../cli/src/Graph/Import/NodeFilesSpec.hs#L1320)
- other check: [check report, in formalization/import/check.py](../../formalization/import/check.py#L301)

<b>Every data file without a type gets one.</b>

- ge: [carries over nodes, edges, data, times, types and URLs](../../cli/src/Graph/Import/NodeFilesSpec.hs#L81)
- other check: [check seeds, in formalization/import/check.py](../../formalization/import/check.py#L558)

<b>A member edge that the import adds for a tag doesn't count as one</b>, since nobody has said that the file is of that type.

- ge: [takes a member edge that it adds for no type of a file](../../cli/src/Graph/Import/NodeFilesSpec.hs#L1156)
- other check: [types, in formalization/import/rules.py](../../formalization/import/rules.py#L535) – The node of a type, made with all that the table says of it

<a name="no-test-3"></a><b>Any label of an edge into a file counts as a name that it came with</b>, since node files don't say which edges came from an import.

- ge: **no test**
- other check: [check seeds, in formalization/import/check.py](../../formalization/import/check.py#L558)

<b>Empty labels become the member label only where they mean membership</b>: out of tags, types, extensions, and favorites and worse lists.

- ge: [gives edges the labels that they have in a SQLite graph](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L692)
- other check: [check seeds, in formalization/import/check.py](../../formalization/import/check.py#L558)

<b>What the user chose to leave out is under what to look at, and not only said to have changed</b>: the report is the last that the user reads before the old graph is put away.

- ge: [lists what is missing in the new graph under what to look at](../../cli/src/Graph/Import/NodeFilesSpec.hs#L356)

<b>The whole report is in a file beside the new graph, in the same order</b>: among everything else, nobody would find there what the terminal named only in part.

- ge: [writes the file with the details under the same headings as it says them](../../cli/src/Graph/Import/NodeFilesSpec.hs#L761)
- ge: [writes a long list to a file beside the new graph](../../cli/src/Graph/Import/NodeFilesSpec.hs#L752)
- other check: [check report, in formalization/import/check.py](../../formalization/import/check.py#L301)

<b>A file that is there is never replaced</b>, since the graph that it is about may have been moved elsewhere, and the end …

- ge: [writes a long list to a file beside the new graph](../../cli/src/Graph/Import/NodeFilesSpec.hs#L752)
- ge: [says which files with details are from earlier imports](../../cli/src/Graph/Import/NodeFilesSpec.hs#L775)

## [Node-file graphs until the migration](../../docs/storage-sync-next/imports-types-and-migration.md#node-file-graphs-until-the-migration)

<b>`name`, and any other label that is not plain · refused</b>

- ge: [refuses a node as a label](../../cli/src/Graph/TextLabels.hs#L134)

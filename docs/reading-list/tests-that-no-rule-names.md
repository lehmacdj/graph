# Tests that no rule names

[All chapters](README.md)

2316 tests, by their files. “3 of 10” means that rules name the other 7. Many tests of ge get their names only while they run, so that one line here can stand for many of them.

## ge

<details><summary>cli/src/DAL/DTOSpec.hs: 2 of 2</summary>

- [nodeDTO backwardsCompat](../../cli/src/DAL/DTOSpec.hs#L8)
- [connectDTO backwardsCompat](../../cli/src/DAL/DTOSpec.hs#L13)

</details>

<details><summary>cli/src/DAL/FileSystemOperations/WritingSpec.hs: 2 of 2</summary>

- [leaves a node's file and its data as they were](../../cli/src/DAL/FileSystemOperations/WritingSpec.hs#L48)
- [leaves the files of a node that is written whole as they were](../../cli/src/DAL/FileSystemOperations/WritingSpec.hs#L56)

</details>

<details><summary>cli/src/DAL/Interpreters/GraphEditingSpec.hs: 81 of 81</summary>


**run graph editing transactionally**

- [writes metadata and data when the action finishes](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L110)
- [reads its own writes before they are written](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L119)
- [copies data only to a node that is there, as every store does](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L126)
- [swaps data only between nodes that are there, as every store does](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L136)
- [deletes a node's data with the node](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L147)
- [removes a deleted node's edges from its neighbors](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L155)
- [creates a node again after deleting it](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L162)
- [deletes an edge between nodes it hasn't read](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L171)
- [doesn't create a node by deleting one of its edges](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L178)
- [deletes an edge of a node that it read and found missing](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L185)
- [doesn't take a node file that it can't read for a missing node](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L193)
- [doesn't take a symbolic link that leads nowhere for a missing node](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L220)
- [uses a symbolic link to a node file as that node file](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L243)
- [doesn't take a directory named like a node file for a missing node](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L254)
- [are deleted with the node, and no file that is only named like one](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L273)
- [stay if the change is refused](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L291)
- [don't undo the change if one of them can't be removed: it warns](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L299)
- [writes nothing if the action fails](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L341)
- [is refused before anything is written if a file to replace can't be](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L365)
- [is refused before anything is written if a file is to be created or deleted in a directory that can't be written](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L378)
- [writes the files that it can, and says which were written and which not](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L423)
- [says that it wrote nothing when no file could be written](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L452)
- [writes the data of the other nodes, and says whose it couldn't](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L474)
- [is not deleted if the node that it is for could not get it](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L518)
- [is written for all of them before an interrupt ends the change](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L542)
- [is written if an interrupt arrives when the node files are, as by …](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L568)
- [is copied to a node without data, and replaces other data](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L594)
- [isn't written if the file has changed since it was hashed](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L610)
- [isn't written if a sync changes a node file during the copy](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L620)
- [is no longer copied after an interrupt, and then nothing is written](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L640)
- [is refused when a file that it read was changed meanwhile, naming it](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L660)

**transaction on damaged graph**

- [is refused when two nodes it read disagree about an edge](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L746)
- [is refused in the same way in a dry run](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L752)
- [is refused whichever of the two nodes it read first](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L758)
- [is refused when the nodes it writes without reading them disagree](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L764)
- [is refused when a node it read has an edge to a node without a file](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L770)
- [is refused when it removes the record of an edge to a node without a file](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L776)
- [is refused when it would create a node that a node it read refers to](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L782)
- [is refused when a file it read says it is another node](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L788)
- [is refused when it only deletes the data of a node without a file](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L794)
- [is refused when it only writes data next to damage that it read](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L801)
- [is refused naming every file it can't read as a node, in id order](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L807)
- [is refused when it read a file that can't be read as a node](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L823)
- [is refused when its data is about to be edited outside, as vi does](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L835)
- [writes nothing for data that is about to be edited outside](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L840)
- [is written when the other node of a damaged edge was not looked at](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L848)
- [warns of the damage it read and answers by each node's own file](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L859)
- [warns once in a command line, however often the damage is read](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L871)
- [doesn't warn when it read only one of the two nodes](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L878)
- [warns of an edge to a node without a file](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L884)
- [reads a file that says it is another node as the node it is named for](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L890)
- [reads a file that can't be read as a node as a node without edges](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L897)
- [reads on past a file that there is no permission to read, and warns](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L923)
- [warns of the damage it read when it fails for another reason](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L953)
- [warns when the command line is done, and of all the damage at once](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L962)
- [doesn't warn of the damage that the command line is refused for](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L984)
- [warns of the damage it read however the command line ends](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L993)
- [still warns of damage that a refusal doesn't name](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L1016)
- [writes nothing once one of its steps has read past a lone record](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L1047)
- [writes nothing in a dry run either](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L1050)
- [writes nothing once it has read past a node without a file](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L1053)
- [writes nothing once it has read past a file that can't be used](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L1056)
- [takes what runs inside of it for part of its decision](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L1064)
- [decides nothing for the command after it](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L1069)
- [is not bound by what was read outside of every command](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L1078)
- [is over when it fails, and binds no later command](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L1087)
- [and writes nothing once two steps have read the files of a lone record](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L1099)
- [nor if writing is what reads the other file](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L1103)
- [nor if writing is what read the first of them, in a dry run either](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L1108)
- [and warns of it once if it only reads](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L1124)
- [and warns of it if writing read the first of them, in a dry run too](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L1131)
- [and keeps none of them for the command after it](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L1138)
- [nor any that were read outside of every command](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L1146)
- [and is not refused for what its own steps wrote](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L1171)
- [nor in a dry run, which leaves every file as the steps read it](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L1192)
- [takes what another program wrote between two of its steps for damage](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L1209)
- [and takes a file that it reads again and finds changed for newly read](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L1231)
- [says which files are damaged, how, and that the change was not written](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L1251)
- [warns of damage in the same words](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L1264)
- [says which files of a change can't be written, and why](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L1276)
- [says which record contradicts a change that was miscomputed](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L1294)

</details>

<details><summary>cli/src/DAL/Interpreters/GraphMetadataEditingSpec.hs: 4 of 4</summary>

- [generates graphs whose edges both nodes record](../../cli/src/DAL/Interpreters/GraphMetadataEditingSpec.hs#L181)
- [answers and writes as the reconciling one on an undamaged graph](../../cli/src/DAL/Interpreters/GraphMetadataEditingSpec.hs#L184)
- [deletes an edge of a node it read and found missing](../../cli/src/DAL/Interpreters/GraphMetadataEditingSpec.hs#L202)
- [doesn't depend on the order in which it reads a damaged edge](../../cli/src/DAL/Interpreters/GraphMetadataEditingSpec.hs#L208)

</details>

<details><summary>cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs: 17 of 29</summary>


**against in memory**

- [read and leave the same graph, in one transaction](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L234)
- [read and leave the same graph, in several](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L239)

**read edges against in memory**

- [are those with the label, and none in the other direction](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L253)
- [are none of a node that has edges only in the other direction](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L266)
- [are nothing of a node that isn't there](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L274)
- [are what is there after a change](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L276)

**dualized on SQ lite**

- [reads a dualized node's edges in a direction as the reversed graph has them](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L288)

**transactions**

- [deletes a node's edges and data with it](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L320)
- [stores a blob between two runs of the transaction](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L346)
- [says that a node's data is damaged when its blob doesn't hold it](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L394)
- [imports a folder in work that grows linearly](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L432)
- [makes no change in a transaction that only reads](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L453)

**labels on SQ lite**

- [creates a plain label once, and counts those that it created](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L462)
- [asks the database for many labels at once](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L471)
- [knows when a node was created and changed](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L503)

**damaged rows**

- [is refused by a damaged row that it reads, and changes nothing](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L536)
- [isn't stopped by a damaged edge with another label](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L540)

</details>

<details><summary>cli/src/DAL/Interpreters.hs: 8 of 8</summary>

- [when preparing for several files fails](../../cli/src/DAL/Interpreters.hs#L91)
- [when a reader among several files fails](../../cli/src/DAL/Interpreters.hs#L98)
- [when a writer among several files fails](../../cli/src/DAL/Interpreters.hs#L105)
- [gives the error of an effect that the action ran as it is](../../cli/src/DAL/Interpreters.hs#L112)
- [the Ctrl-C of the REPL](../../cli/src/DAL/Interpreters.hs#L122)
- [an interrupt signal](../../cli/src/DAL/Interpreters.hs#L125)
- [the killing of the thread](../../cli/src/DAL/Interpreters.hs#L128)
- [a time-out](../../cli/src/DAL/Interpreters.hs#L131)

</details>

<details><summary>cli/src/DAL/Log/Blobs.hs: 1 of 6</summary>

- [stores the files that can be read, and says why another can't be](../../cli/src/DAL/Log/Blobs.hs#L492)

</details>

<details><summary>cli/src/DAL/Log/ContentHash.hs: 2 of 2</summary>


**read pieces**

- [reads all of a file, in few pieces](../../cli/src/DAL/Log/ContentHash.hs#L129)

**content hash**

- [is the SHA-256 that crypton computes, also in pieces](../../cli/src/DAL/Log/ContentHash.hs#L143)

</details>

<details><summary>cli/src/DAL/Log/EncryptionSpec.hs: 12 of 12</summary>

- [derived keys](../../cli/src/DAL/Log/EncryptionSpec.hs#L373)
- [padded lengths](../../cli/src/DAL/Log/EncryptionSpec.hs#L374)
- [names](../../cli/src/DAL/Log/EncryptionSpec.hs#L377)
- [named only while it runs](../../cli/src/DAL/Log/EncryptionSpec.hs#L378)
- [named only while it runs](../../cli/src/DAL/Log/EncryptionSpec.hs#L436)
- [of another shape](../../cli/src/DAL/Log/EncryptionSpec.hs#L475)
- [only the version of a newer one is read](../../cli/src/DAL/Log/EncryptionSpec.hs#L497)
- [named only while it runs](../../cli/src/DAL/Log/EncryptionSpec.hs#L508)
- [named only while it runs](../../cli/src/DAL/Log/EncryptionSpec.hs#L535)
- [of the key](../../cli/src/DAL/Log/EncryptionSpec.hs#L579)
- [named only while it runs](../../cli/src/DAL/Log/EncryptionSpec.hs#L580)
- [named only while it runs](../../cli/src/DAL/Log/EncryptionSpec.hs#L581)

</details>

<details><summary>cli/src/DAL/Log/LabelsSpec.hs: 8 of 21</summary>

- [knows a label as the transaction has changed it, or a part that failed](../../cli/src/DAL/Log/LabelsSpec.hs#L60)
- [knows many labels as it knows each](../../cli/src/DAL/Log/LabelsSpec.hs#L72)
- [finds the labels of a node that may begin with a text, and few others](../../cli/src/DAL/Log/LabelsSpec.hs#L98)
- [tells a long text from a damaged file that is long](../../cli/src/DAL/Log/LabelsSpec.hs#L253)
- [knows a long text that the transaction has set and that isn't stored yet](../../cli/src/DAL/Log/LabelsSpec.hs#L273)
- [goes by the hash of a file, also if its version gives another size](../../cli/src/DAL/Log/LabelsSpec.hs#L280)
- [says what a dry run would do, with the labels' texts](../../cli/src/DAL/Log/LabelsSpec.hs#L289)
- [counts the contents that a dry run would replace, as lists do](../../cli/src/DAL/Log/LabelsSpec.hs#L294)

</details>

<details><summary>cli/src/DAL/Log/Operation.hs: 3 of 7</summary>

- [gives every cut a verdict](../../cli/src/DAL/Log/Operation.hs#L661)
- [takes a tag of the same change only of an earlier action](../../cli/src/DAL/Log/Operation.hs#L671)
- [refuses an action over the item cap](../../cli/src/DAL/Log/Operation.hs#L688)

</details>

<details><summary>cli/src/DAL/Log/PlacesSpec.hs: 1 of 2</summary>

- [finds what a path is in, through links and also if nothing is there](../../cli/src/DAL/Log/PlacesSpec.hs#L23)

</details>

<details><summary>cli/src/DAL/Log/ServiceConfigurationSpec.hs: 2 of 3</summary>

- [has the shared cases](../../cli/src/DAL/Log/ServiceConfigurationSpec.hs#L26)
- [reads fractions and offsets as the same moments as the service](../../cli/src/DAL/Log/ServiceConfigurationSpec.hs#L31)

</details>

<details><summary>cli/src/DAL/Log/StoreSpec.hs: 10 of 44</summary>

- [doesn't take a damaged edge as proof that a node is there](../../cli/src/DAL/Log/StoreSpec.hs#L151)
- [knows when nodes were created and changed](../../cli/src/DAL/Log/StoreSpec.hs#L232)
- [makes a transaction inside another one a part of it](../../cli/src/DAL/Log/StoreSpec.hs#L376)
- [begins the change again after an inner transaction that began it failed](../../cli/src/DAL/Log/StoreSpec.hs#L390)
- [undoes the rows of a large change that an inner transaction wrote](../../cli/src/DAL/Log/StoreSpec.hs#L400)
- [changes nothing in a transaction that only reads](../../cli/src/DAL/Log/StoreSpec.hs#L412)
- [says what a dry run would change, and changes nothing](../../cli/src/DAL/Log/StoreSpec.hs#L417)
- [stores blobs in batches limited by their number and size](../../cli/src/DAL/Log/StoreSpec.hs#L443)
- [leaves the database first when creating a graph is cut short](../../cli/src/DAL/Log/StoreSpec.hs#L598)
- [keeps one prepared statement for a text, also if it failed or the tables changed](../../cli/src/DAL/Log/StoreSpec.hs#L636)

</details>

<details><summary>cli/src/DAL/Log/SyncWarningsSpec.hs: 1 of 2</summary>

- [has the shared cases](../../cli/src/DAL/Log/SyncWarningsSpec.hs#L56)

</details>

<details><summary>cli/src/DAL/Log/VectorsSpec.hs: 12 of 13</summary>


**log vectors**

- [named only while it runs](../../cli/src/DAL/Log/VectorsSpec.hs#L57)
- [item cap](../../cli/src/DAL/Log/VectorsSpec.hs#L68)

**newer segment**

- [reads only the version of a segment of another version](../../cli/src/DAL/Log/VectorsSpec.hs#L76)
- [takes a version only in its shortest form, in an array of a definite length](../../cli/src/DAL/Log/VectorsSpec.hs#L80)

**changes in a window**

- [copies no window for each change of a segment](../../cli/src/DAL/Log/VectorsSpec.hs#L104)

**change id vectors**

- [changesOfASegment](../../cli/src/DAL/Log/VectorsSpec.hs#L154)

**cbor and clock vectors**

- [named only while it runs](../../cli/src/DAL/Log/VectorsSpec.hs#L171)

**label text vectors**

- [named only while it runs](../../cli/src/DAL/Log/VectorsSpec.hs#L279)

**merge vectors**

- [named only while it runs](../../cli/src/DAL/Log/VectorsSpec.hs#L320)
- [… in order](../../cli/src/DAL/Log/VectorsSpec.hs#L393)

**writer tag vectors**

- [named only while it runs](../../cli/src/DAL/Log/VectorsSpec.hs#L423)

**system node vectors**

- [system nodes of a new graph](../../cli/src/DAL/Log/VectorsSpec.hs#L529)

</details>

<details><summary>cli/src/DAL/Log/Wants.hs: 4 of 11</summary>

- [takes a blob that arrived just before it gives up](../../cli/src/DAL/Log/Wants.hs#L252)
- [says what the engine recorded just before it gives up](../../cli/src/DAL/Log/Wants.hs#L255)
- [says that the engine stopped just before it gives up](../../cli/src/DAL/Log/Wants.hs#L262)
- [wants nothing without waiting while another program writes](../../cli/src/DAL/Log/Wants.hs#L277)

</details>

<details><summary>cli/src/DAL/RawGraph.hs: 9 of 9</summary>

- [counts a file when it has been changed](../../cli/src/DAL/RawGraph.hs#L193)
- [does not count a change that fails](../../cli/src/DAL/RawGraph.hs#L198)
- [has a change on record before an interrupt that arrived in it is delivered](../../cli/src/DAL/RawGraph.hs#L203)
- [lets an interrupt in only when all the files of a change are written](../../cli/src/DAL/RawGraph.hs#L212)
- [tells of each change once, the inner part of a line first](../../cli/src/DAL/RawGraph.hs#L233)
- [tells of nothing when nothing was changed](../../cli/src/DAL/RawGraph.hs#L243)
- [tells of what was changed after an earlier stop](../../cli/src/DAL/RawGraph.hs#L247)
- [lets the program end before the first file of several steps, not between two](../../cli/src/DAL/RawGraph.hs#L257)
- [waits for a change in progress before no more are let in](../../cli/src/DAL/RawGraph.hs#L267)

</details>

<details><summary>cli/src/DAL/SQLite/CBOR.hs: 5 of 5</summary>

- [encodes integers in their shortest form](../../cli/src/DAL/SQLite/CBOR.hs#L273)
- [decodes what it encodes](../../cli/src/DAL/SQLite/CBOR.hs#L285)
- [orders map keys by the bytes of their encodings](../../cli/src/DAL/SQLite/CBOR.hs#L292)
- [nests arrays, maps and tags 16 deep, and no deeper](../../cli/src/DAL/SQLite/CBOR.hs#L295)
- [takes a float only in its shortest form](../../cli/src/DAL/SQLite/CBOR.hs#L300)

</details>

<details><summary>cli/src/DAL/SQLite/Operation.hs: 7 of 7</summary>

- [takes the physical clock when it is ahead](../../cli/src/DAL/SQLite/Operation.hs#L91)
- [counts on when the physical clock is behind or the same](../../cli/src/DAL/SQLite/Operation.hs#L93)
- [moves the wall clock on when the counter would overflow](../../cli/src/DAL/SQLite/Operation.hs#L96)
- [leaves a state that is far ahead, as after the physical clock was set back](../../cli/src/DAL/SQLite/Operation.hs#L98)
- [ends at the largest timestamp instead of starting again in the past](../../cli/src/DAL/SQLite/Operation.hs#L102)
- [always moves the clock on, and never behind the physical clock](../../cli/src/DAL/SQLite/Operation.hs#L111)
- [gives a later timestamp to every later event](../../cli/src/DAL/SQLite/Operation.hs#L115)

</details>

<details><summary>cli/src/DAL/Serialization.hs: 1 of 1</summary>

- [takes only files named after a whole id for nodes](../../cli/src/DAL/Serialization.hs#L112)

</details>

<details><summary>cli/src/Effect/IOWrapper/Editor.hs: 3 of 3</summary>

- [succeeds when the process does](../../cli/src/Effect/IOWrapper/Editor.hs#L130)
- [fails when the process does](../../cli/src/Effect/IOWrapper/Editor.hs#L132)
- [is stopped by an interrupt as by itself, also when stopping the process fails](../../cli/src/Effect/IOWrapper/Editor.hs#L135)

</details>

<details><summary>cli/src/Effect/IOWrapper/FileSystem.hs: 1 of 1</summary>

- [reads a \~ at the start as the home directory](../../cli/src/Effect/IOWrapper/FileSystem.hs#L71)

</details>

<details><summary>cli/src/Effect/IOWrapper/FileTypeOracle.hs: 1 of 1</summary>

- [says of many files what it says of each](../../cli/src/Effect/IOWrapper/FileTypeOracle.hs#L87)

</details>

<details><summary>cli/src/Effect/IOWrapper/Web.hs: 2 of 2</summary>

- [names the URL and reason, with a code](../../cli/src/Effect/IOWrapper/Web.hs#L105)
- [says what the system said, not the values of the libraries](../../cli/src/Effect/IOWrapper/Web.hs#L113)

</details>

<details><summary>cli/src/Error/Catching.hs: 9 of 9</summary>


**exception as user error**

- [says what the codes of SQLite mean, without the statement](../../cli/src/Error/Catching.hs#L82)
- [says what the codes of the system mean](../../cli/src/Error/Catching.hs#L94)
- [says how a program ended and what it said](../../cli/src/Error/Catching.hs#L97)

**embed catching errors**

- [makes a user error of an exception of the action](../../cli/src/Error/Catching.hs#L110)
- [makes a user error of an error call](../../cli/src/Error/Catching.hs#L113)
- [passes on the Ctrl-C of the REPL](../../cli/src/Error/Catching.hs#L116)
- [passes on an interrupt signal](../../cli/src/Error/Catching.hs#L119)
- [passes on the killing of the thread](../../cli/src/Error/Catching.hs#L121)
- [is ended by a time-out](../../cli/src/Error/Catching.hs#L123)

</details>

<details><summary>cli/src/Error/SystemFailure.hs: 4 of 4</summary>

- [says what each code means, and what to do](../../cli/src/Error/SystemFailure.hs#L74)
- [gives the system's text and the number of a code without words](../../cli/src/Error/SystemFailure.hs#L83)
- [gives the kind of an error without a code](../../cli/src/Error/SystemFailure.hs#L90)
- [names no function in any of them](../../cli/src/Error/SystemFailure.hs#L93)

</details>

<details><summary>cli/src/Executable/GraphEditor/BackupSpec.hs: 6 of 17</summary>

- [says that a backup is complete if a signal ends it then](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L142)
- [takes a copy that can't go on for a failure](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L157)
- [says once that the files can't be read if it may only list their directories](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L244)
- [doesn't wait for a pipe that has the name of a file](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L256)
- [reports changes of the log that can't be read, and keeps the copy](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L425)
- [copies one graph if a link to it is changed meanwhile](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L447)

</details>

<details><summary>cli/src/Executable/GraphEditor/Completion.hs: 28 of 29</summary>


**complete with**

- [completes an id with one @](../../cli/src/Executable/GraphEditor/Completion.hs#L143)
- [adds no space after the / that a term needs](../../cli/src/Executable/GraphEditor/Completion.hs#L145)
- [quotes a label that has to be, in a quote typed or not](../../cli/src/Executable/GraphEditor/Completion.hs#L147)
- [completes the path of :import without a space after it](../../cli/src/Executable/GraphEditor/Completion.hs#L157)
- [lists a file path as its last component](../../cli/src/Executable/GraphEditor/Completion.hs#L161)
- [puts no part of an escape in the line for several candidates](../../cli/src/Executable/GraphEditor/Completion.hs#L168)
- [lists the whole candidates whose common part it cuts](../../cli/src/Executable/GraphEditor/Completion.hs#L186)
- [leaves a file path with backslashes whole](../../cli/src/Executable/GraphEditor/Completion.hs#L190)
- [completes the names of commands, the REPL's own too](../../cli/src/Executable/GraphEditor/Completion.hs#L195)

**file paths with prefix**

- [offers the files and directories that begin with the path](../../cli/src/Executable/GraphEditor/Completion.hs#L288)
- [offers hidden files, . and .. once a . is typed](../../cli/src/Executable/GraphEditor/Completion.hs#L295)
- [reads a \~ as the home directory, keeping it as typed](../../cli/src/Executable/GraphEditor/Completion.hs#L300)
- [offers files whose name begins with \~ as well as \~/](../../cli/src/Executable/GraphEditor/Completion.hs#L304)
- [offers \~/ once where a directory is called \~ too](../../cli/src/Executable/GraphEditor/Completion.hs#L309)
- [offers nothing when the home directory can't be found](../../cli/src/Executable/GraphEditor/Completion.hs#L314)

**graph lookups**

- [offers nothing for a path with a directive](../../cli/src/Executable/GraphEditor/Completion.hs#L320)
- [completes past damage without a warning or an error](../../cli/src/Executable/GraphEditor/Completion.hs#L342)
- [offers no node for a file that is not named after one](../../cli/src/Executable/GraphEditor/Completion.hs#L365)
- [offers no node when the graph's directory can't be listed](../../cli/src/Executable/GraphEditor/Completion.hs#L371)
- [finds a composed label of a SQLite graph by decomposed characters](../../cli/src/Executable/GraphEditor/Completion.hs#L376)
- [compares the labels of node files as they are typed](../../cli/src/Executable/GraphEditor/Completion.hs#L412)
- [completes after the id of a merged node as after its survivor](../../cli/src/Executable/GraphEditor/Completion.hs#L422)

**completion function**

- [completes a prefix that compiles at once](../../cli/src/Executable/GraphEditor/Completion.hs#L587)
- [offers nothing after a prefix that does not finish compiling](../../cli/src/Executable/GraphEditor/Completion.hs#L590)
- [gives up on candidates that are not evaluated in time](../../cli/src/Executable/GraphEditor/Completion.hs#L615)
- [runs the work unmasked, so that it can be stopped](../../cli/src/Executable/GraphEditor/Completion.hs#L620)
- [does not wait for work that cannot be stopped where it is](../../cli/src/Executable/GraphEditor/Completion.hs#L653)
- [passes an interrupt on without waiting for such work](../../cli/src/Executable/GraphEditor/Completion.hs#L658)

</details>

<details><summary>cli/src/Executable/GraphEditor/CompletionSpec.hs: 10 of 10</summary>


**completion cases**

- [named only while it runs](../../cli/src/Executable/GraphEditor/CompletionSpec.hs#L87)
- [named only while it runs](../../cli/src/Executable/GraphEditor/CompletionSpec.hs#L89)

**completion in lines**

- [offers only what leaves a whole line whole](../../cli/src/Executable/GraphEditor/CompletionSpec.hs#L155)
- [reads on after what is wrong](../../cli/src/Executable/GraphEditor/CompletionSpec.hs#L163)
- [ends on any text, with work that grows with its length](../../cli/src/Executable/GraphEditor/CompletionSpec.hs#L175)

**completion properties**

- [offers the label that is typed, and only labels that begin with that](../../cli/src/Executable/GraphEditor/CompletionSpec.hs#L210)
- [offers labels that the command reads as themselves](../../cli/src/Executable/GraphEditor/CompletionSpec.hs#L221)
- [keeps the line before what is typed](../../cli/src/Executable/GraphEditor/CompletionSpec.hs#L233)
- [offers the same of the labels that begin as it asks for](../../cli/src/Executable/GraphEditor/CompletionSpec.hs#L240)
- [offers no candidate twice](../../cli/src/Executable/GraphEditor/CompletionSpec.hs#L242)

</details>

<details><summary>cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs: 46 of 54</summary>

- [after edits, and leaves the directory as it is](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L169)
- [in a new graph, to which it adds no system nodes](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L178)
- [after an import of node files](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L183)
- [while another program writes, for which it doesn't wait](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L190)
- [in changes that wait, are only named, or are invalid](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L194)
- [where a synced graph lacks files](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L211)
- [an invalid change that was applied](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L240)
- [an index that lacks a row](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L244)
- [many, of which it names a few](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L274)
- […, which has to go before a rebuild… can go on…](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L316)
- [many indexes, of which it names a few](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L343)
- [an invalid change with a device id that is too short](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L353)
- [no damage in files wanted for each valid reason](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L365)
- [a row of a change after the last](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L375)
- [a change that another one names, and that the log doesn't know, which was never there](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L378)
- [the file of a change that isn't applied yet](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L389)
- [what is no file in the place of one, which it doesn't follow or read](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L398)
- [a file in the place of a directory of files](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L416)
- [a pending change whose row says nothing of it](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L438)
- [an invalid change whose bytes are damaged, which could name files](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L447)
- [that the directory of files is missing](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L452)
- [damaged pages of a WAL that another program uses](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L461)
- [a repair of a graph that syncs](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L602)
- [the same place for the new graph, also if the directory is given with a slash](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L606)
- [what comes before the repair of a graph that doesn't sync here](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L611)
- [no repair of one with a damaged change and a damaged page of the tables](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L631)
- [no repair of one with a damaged index](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L642)
- [no rebuild that can't go on](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L651)
- [no repair of a synced graph whose rebuild can't go on](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L655)
- [what a rebuild does with …](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L675)
- [a rebuild that meets what it applied already, and begins again](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L679)
- [a rebuild that applies what waits needlessly](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L683)
- [a rebuild of a synced graph, which keeps what wasn't sent](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L687)
- [control characters, invalid UTF-8 and a maintenance that there isn't](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L694)
- [values that are too long](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L700)
- [a wrong hash in the tables, for which it asks for no file](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L706)
- [in a line with others, of which it stops none](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L711)
- [a writer that commits during the copy and the check](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L718)
- [says nothing of another graph that took the place, and makes none there](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L747)
- [a full disk](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L756)
- [a temporary directory where the copy can't be](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L760)
- [a signal, after which the copy is gone](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L766)
- [a page of a table](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L787)
- [the beginning of the file](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L792)
- [a file that is cut off](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L795)
- [files behind a link: …](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L842)

</details>

<details><summary>cli/src/Executable/GraphEditor/GoldenSpec.hs: 59 of 60</summary>

- [named only while it runs](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L566)

**regex anchors**

- [… finds …](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L626)

**dry run**

- [says what a change would delete, then what it would write, by file name](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L651)
- [says what opening the graph would add, and adds nothing](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L690)
- [says what mk would create, and creates nothing](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L709)

**one decision**

- [… writes nothing past …, also in a dry run](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L771)
- [… writes nothing once it has read both files of the lone record …, also in a dry run](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L790)
- [a command of several steps is not refused for what its own steps wrote](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L796)
- [… ends in a dry run as it does in the real run](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L836)

**unusable node files**

- [is read as a node without edges, with a warning](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L900)
- [is not written, over or through](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L913)
- [opens a graph whose origin is …, with a warning](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L924)
- [still uses a symbolic link to a node file as that node file](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L936)

**remove dry run**

- [lists the edges that rm would delete, and deletes nothing](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L955)
- [lists an edge once that several walks end in](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L963)
- [lists the nodes that rmnf would delete with their edges, each once](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L969)
- [says rm --dry-run matched nothing as rm does](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L980)
- [refuses rmnf --dry-run of a system node as rmnf does](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L985)

**kept files of deleted node**

- [lists the kept files that a dry run would delete with a node, and deletes them](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L992)

**write failures**

- [refuses a change that can't write a node file, and writes nothing](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1022)
- [refuses a change that can't create a node file, and writes nothing](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1042)
- [says that a node was deleted although its data could not be removed](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1065)

**unreadable data**

- […, ……, no data at 1](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1134)
- [takes a link that leads nowhere for data that can't be read](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1141)
- [swaps no data if one of the two files can't be written](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1150)
- [of a swap](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1171)
- [of a merge](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1179)
- [of a swap, at the signals …](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1240)
- [of a merge, at the signals …](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1246)
- [and ends while nothing is changed yet, at the signals …](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1258)
- [of another program that changes it meanwhile](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1264)
- [imports nothing if data that the import would replace can't be read](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1269)
- [shows the data that it can read, and warns of the rest](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1282)
- [keeps the origin's data when --new makes the origin's lost file again](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1287)

**no graph directory**

- [says readably that there is no graph where the directory is not](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1303)
- [says that a file is not a directory](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1309)
- [says it in the REPL too, before any prompt](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1322)

**import unreadable**

- [fails, saying readably why, when the directory can't be read](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1344)
- [imports what it can read, and says readably what it skipped](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1363)
- [sends no control characters of file names to the terminal](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1396)
- [reads a \~ at the start of the path as the home directory](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1407)

**read ge process**

- [runs a test again if ge was killed in it, but not for good](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1467)
- [ends the run, and what it started, at a timeout around it](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1478)

**editor**

- [runs an EDITOR with arguments and quotes the way a shell does](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1503)
- [passes the file to the editor as one argument, unread by the shell](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1507)
- [says readably that the editor failed, with its exit status](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1511)
- [runs VISUAL rather than EDITOR when both are set](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1520)
- [says when VISUAL and EDITOR are set but empty, and vim runs](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1527)
- [says readably that there is no such editor](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1545)
- [advice is true](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1551)
- [integration](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1579)

**parse golden test**

- [parses every section](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1586)
- [keeps a graph dump without a final newline](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1603)
- [round-trips a rendered golden test](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1607)
- [round-trips output that ends in the middle of a line](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1620)
- [reads the exit code](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1633)
- [leaves out an exit code of 0](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1641)
- [round-trips a one-shot test](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1657)
- [rejects …](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1705)

</details>

<details><summary>cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs: 40 of 156</summary>


**sqlite graph**

- [opens a graph that is there with --new --sqlite, and changes nothing](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L165)
- [writes its version and the time zone into every change](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L177)
- [gives the program the name ge sync](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L260)
- [imports node files with --import-node-files, and goes on with the graph](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L293)
- [names the nodes that a repair rebuilt, and files that it doesn't know](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L356)
- [lists every repair of a damaged graph, and the nodes that nothing leads to after it](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L369)
- [says what looks different after an import, and what a killed one left](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L380)
- [names what a failed import can't remove](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L582)
- [says that an import is complete if a signal ends it then](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L600)
- [puts what is too long for the summary of an import into a file](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L626)
- [writes each line of what it says at once](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L651)
- [refuses --new --sqlite where something is](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L690)
- [refuses a dry run that would create a SQLite graph](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L695)
- [checks a graph with fsck, and says that fix is for node files](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L701)
- [stores no blob in a dry run, of an import or a URL](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L805)
- [fetches a URL once for a command line, also after its node was deleted](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L864)
- [imports what it can read of a directory and names the rest, and fails without the directory](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1001)
- [keeps the creation time of a node that an :import uses again](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1021)
- [edits a node's data with vi, through a copy](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1296)
- [removes the data when vi's editor removes the file](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1312)
- [keeps what the editor saved when vi can't set it, and says where](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1373)
- [says where the edit is also when the editor failed](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1456)
- [says where the edit is also when the editor was interrupted](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1466)
- [stores what the editor saved when it is interrupted](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1475)

**changes of commands**

- [imports a directory in one operation](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1770)
- [writes nothing to look at a URL that was imported](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1834)
- [reads what its paths reach in the transaction that writes](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1878)

**labels in commands**

- [has no labels or plain-labels in node files](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2206)
- [writes no types in node files](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2224)
- [has the sync service bring only the label texts that it can](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2352)
- [fails if too many files are open to read a label text](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2366)
- [finds a label by its id and a text that is too long to be read](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2412)
- [changes and deletes edges only by what it knows of a label without its text](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2422)
- [waits for data that the sync service downloads](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2824)

**versions in commands**

- [keeps and gives away no content that is damaged, and says which one is](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3171)
- [merges nothing into a node whose data is damaged](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3186)

**going to a hub**

- [goes to a node and shows its data without reading its links](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3281)

**memory of matches**

- [keeps of the matches of a path only the walks of its first route](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3311)

**unreached nodes**

- [refuses a graph of node files](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3543)

**goldens on SQ lite**

- [named only while it runs](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3573)

</details>

<details><summary>cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs: 18 of 33</summary>

- [looks for a type under every twin of its top-level type, and makes it under the first](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L128)
- [says so if an extension has several types that fit](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L171)
- [gives the same types while the graph is dualized](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L179)
- [leaves a type that the node has already](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L182)
- [uses the first of several nodes with the content and the type, and gives it no type](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L210)
- [makes no node of one whose data is in conflict](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L232)
- [uses the types of the node that sd or swd copies from, if they fit](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L264)
- [says what it would correct in a dry run, and corrects while the graph is dualized](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L284)
- [knows what a URL has](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L359)
- [knows what the node of a URL that the line has imported holds by then](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L367)
- [warns of files that are damaged or can't be read](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L396)
- [names the copy for vi by the extension, or the type](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L490)
- [takes a file for untyped whose type another device deleted](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L503)
- [makes a type of the table for a path that names it](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L529)
- [makes no type if the command changes nothing](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L549)
- [moves a file to the type of another extension, and warns if it doesn't fit](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L574)
- [tells the types of one extension apart by the content, or refuses](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L589)
- [refuses to show what is no image](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L640)

</details>

<details><summary>cli/src/Executable/GraphEditor.hs: 60 of 60</summary>


**with default quit parser**

- [quits at :q and :quit with spaces around](../../cli/src/Executable/GraphEditor.hs#L161)

**reporting failure**

- [reports nothing for a command that succeeds](../../cli/src/Executable/GraphEditor.hs#L843)
- [reports a UserError](../../cli/src/Executable/GraphEditor.hs#L845)
- [reports an exception](../../cli/src/Executable/GraphEditor.hs#L847)
- [reports an error call](../../cli/src/Executable/GraphEditor.hs#L852)
- [leaves an interrupt to the REPL](../../cli/src/Executable/GraphEditor.hs#L856)
- [reports output that could not be written as what it is](../../cli/src/Executable/GraphEditor.hs#L868)
- [leaves output whose reader has gone to the program, which ends](../../cli/src/Executable/GraphEditor.hs#L876)

**repl**

- [handles a signal at once also while the runtime collects garbage](../../cli/src/Executable/GraphEditor.hs#L1043)
- [has Ctrl-C handled at once while a line is read, also while the runtime collects garbage](../../cli/src/Executable/GraphEditor.hs#L1045)
- [ends by SIGTERM and SIGHUP at once also while the runtime collects garbage](../../cli/src/Executable/GraphEditor.hs#L1047)
- [cleans up and ends at a signal also while the runtime collects garbage](../../cli/src/Executable/GraphEditor.hs#L1057)
- [ends by a signal that arrives as what it stops ends, or after](../../cli/src/Executable/GraphEditor.hs#L1068)
- [ends by a signal that arrives before all of its handlers are installed](../../cli/src/Executable/GraphEditor.hs#L1072)
- [ends at the second Ctrl-C after what cleans up, also when it is stuck](../../cli/src/Executable/GraphEditor.hs#L1076)
- [runs the handler of an interrupt as unmasked as what was interrupted](../../cli/src/Executable/GraphEditor.hs#L1081)
- [keeps its session when an interrupt reaches it between two requests](../../cli/src/Executable/GraphEditor.hs#L1092)
- [passes an interrupt that a request does not handle to whoever asked](../../cli/src/Executable/GraphEditor.hs#L1111)
- [passes what a request throws to whoever asked, and goes on](../../cli/src/Executable/GraphEditor.hs#L1116)
- [tells whoever asks a session that has ended](../../cli/src/Executable/GraphEditor.hs#L1124)
- [tells whoever waits for a session when it ends](../../cli/src/Executable/GraphEditor.hs#L1129)
- [does not run a request that was given up before the session took it](../../cli/src/Executable/GraphEditor.hs#L1140)
- [takes ctrl-c in the thread that asks, not in the session](../../cli/src/Executable/GraphEditor.hs#L1158)
- [has the session stop what it does for someone who is stopped waiting](../../cli/src/Executable/GraphEditor.hs#L1200)
- [gets every line from the session, whenever the session answers](../../cli/src/Executable/GraphEditor.hs#L1211)
- [leaves nothing of a turn around the turns after it](../../cli/src/Executable/GraphEditor.hs#L1250)

**interrupted command**

- [says at which targets at had changed the graph when it is interrupted](../../cli/src/Executable/GraphEditor.hs#L1433)
- [names the target that at was writing at when the interrupt arrived](../../cli/src/Executable/GraphEditor.hs#L1436)
- [says nothing when at is interrupted before it has written anything](../../cli/src/Executable/GraphEditor.hs#L1441)
- [says nothing when at is interrupted in a command that changes nothing](../../cli/src/Executable/GraphEditor.hs#L1443)
- [names only the targets at which something was written](../../cli/src/Executable/GraphEditor.hs#L1445)
- [leaves the REPL where it was when at is interrupted](../../cli/src/Executable/GraphEditor.hs#L1452)
- [says how many commands of a line had run when it is interrupted](../../cli/src/Executable/GraphEditor.hs#L1456)
- [says that the interrupted command had written, also the first of a line](../../cli/src/Executable/GraphEditor.hs#L1463)
- [says that a command by itself had written when it is interrupted](../../cli/src/Executable/GraphEditor.hs#L1467)
- [says nothing when the first command of a line is interrupted before it writes](../../cli/src/Executable/GraphEditor.hs#L1469)
- [says nothing when the commands that had run changed nothing](../../cli/src/Executable/GraphEditor.hs#L1471)
- [says both of an at in a line](../../cli/src/Executable/GraphEditor.hs#L1477)
- [names a target once when an at in the command has named it](../../cli/src/Executable/GraphEditor.hs#L1480)
- [says nothing of a line that is not interrupted](../../cli/src/Executable/GraphEditor.hs#L1485)

**interrupt signal**

- [ends by the signal and prints nothing](../../cli/src/Executable/GraphEditor.hs#L1627)
- [warns of the damage that the line had read past](../../cli/src/Executable/GraphEditor.hs#L1631)
- [says what the line had changed, at SIGTERM and SIGHUP as at an interrupt](../../cli/src/Executable/GraphEditor.hs#L1652)
- [ends by SIGTERM in time when nothing takes what it has to say](../../cli/src/Executable/GraphEditor.hs#L1676)
- [fails, and says why, when its output cannot be written](../../cli/src/Executable/GraphEditor.hs#L1698)
- [ends by SIGPIPE, not with success, when the reader of its output has gone](../../cli/src/Executable/GraphEditor.hs#L1714)
- [fails at once when its standard output and error are both closed](../../cli/src/Executable/GraphEditor.hs#L1758)
- [does not go on with the line when what a command prints cannot be written](../../cli/src/Executable/GraphEditor.hs#L1776)
- [has written what the line printed when SIGTERM ends it](../../cli/src/Executable/GraphEditor.hs#L1799)
- [says that vi had changed the data file when the line is interrupted](../../cli/src/Executable/GraphEditor.hs#L1807)
- [says nothing of vi when the editor has not changed the data file](../../cli/src/Executable/GraphEditor.hs#L1818)
- [is interrupted in vi, and does not fail, when the wait for the editor fails](../../cli/src/Executable/GraphEditor.hs#L1825)
- [ends at a signal at once also while it collects garbage](../../cli/src/Executable/GraphEditor.hs#L1847)
- [stays when it gets a signal that it was started to ignore](../../cli/src/Executable/GraphEditor.hs#L1860)
- [ends at a second SIGTERM without waiting for what it has to say](../../cli/src/Executable/GraphEditor.hs#L1875)
- [ends by SIGTERM in time at its prompt when it leads its session and nobody reads](../../cli/src/Executable/GraphEditor.hs#L1957)
- [ends by SIGTERM in time while it writes when it leads its session and nobody reads](../../cli/src/Executable/GraphEditor.hs#L1961)

**exit code of errors**

- [is 0 for a command that succeeds](../../cli/src/Executable/GraphEditor.hs#L1975)
- [is 1 for a command that fails](../../cli/src/Executable/GraphEditor.hs#L1977)
- [is 0 for a command that only warns](../../cli/src/Executable/GraphEditor.hs#L1980)

</details>

<details><summary>cli/src/Graph/Command.hs: 15 of 20</summary>


**confirm or cancel**

- [proceeds on yes](../../cli/src/Graph/Command.hs#L184)

**reuse or import**

- [imports an uncached URL](../../cli/src/Graph/Command.hs#L720)
- [reuses a cached node that exists](../../cli/src/Graph/Command.hs#L722)
- [imports again when the cached node was deleted](../../cli/src/Graph/Command.hs#L725)

**as typed**

- [has the places where the path as expanded has what each %targets(…) became](../../cli/src/Graph/Command.hs#L1053)

**render copied meeting point**

- [says that a union was written with + only where a + or a %targets(…) was](../../cli/src/Graph/Command.hs#L1245)
- [advises ++ or plus = shared for a + only where that makes it a ++](../../cli/src/Graph/Command.hs#L1272)
- [says that a + is \| inside %targets(…), and advises nothing for it there](../../cli/src/Graph/Command.hs#L1313)
- [finds a union inside an & under \~](../../cli/src/Graph/Command.hs#L1317)

**system node error**

- [says what can't be done to a system node, why, and to which](../../cli/src/Graph/Command.hs#L1917)

**targets without file**

- [names the edge that leads to a target without a file, and its file](../../cli/src/Graph/Command.hs#L2046)
- [names an edge that was followed backwards by the file that records it](../../cli/src/Graph/Command.hs#L2060)
- [says which targets no edge led to](../../cli/src/Graph/Command.hs#L2070)
- [is a refusal for the damage that it names, like that of a change](../../cli/src/Graph/Command.hs#L2081)

**without added newline**

- [keeps the last byte of what isn't UTF-8, or has U+0000](../../cli/src/Graph/Command.hs#L2539)

</details>

<details><summary>cli/src/Graph/DualizeableSpec.hs: 3 of 3</summary>

- [flips inserted edges while dualized](../../cli/src/Graph/DualizeableSpec.hs#L28)
- [leaves edges alone while not dualized](../../cli/src/Graph/DualizeableSpec.hs#L31)
- [reads nodes with their edges swapped while dualized](../../cli/src/Graph/DualizeableSpec.hs#L34)

</details>

<details><summary>cli/src/Graph/FixSpec.hs: 58 of 58</summary>


**plan fix**

- [leaves an undamaged graph alone](../../cli/src/Graph/FixSpec.hs#L55)

**plan fix**

- [adds the record that an edge lacks, whichever one it is](../../cli/src/Graph/FixSpec.hs#L170)
- [rebuilds a node that has no file from every record of it](../../cli/src/Graph/FixSpec.hs#L180)
- [keeps a file that it can't read and rebuilds the node](../../cli/src/Graph/FixSpec.hs#L195)
- [rebuilds an unreadable node that no node records an edge with as empty](../../cli/src/Graph/FixSpec.hs#L211)
- [rebuilds a missing origin](../../cli/src/Graph/FixSpec.hs#L214)
- [corrects the id of a file whose edges are recorded for its name](../../cli/src/Graph/FixSpec.hs#L219)
- [leaves a file alone whose edges are recorded for the node it says it is](../../cli/src/Graph/FixSpec.hs#L232)
- [doesn't rebuild the node that a file in doubt says it is](../../cli/src/Graph/FixSpec.hs#L254)
- [leaves a file in doubt whose own edge leads to the node it says it is](../../cli/src/Graph/FixSpec.hs#L269)
- [does nothing about the data of a node that has no node file](../../cli/src/Graph/FixSpec.hs#L282)
- [removes what a fix kept of a node that has no file, and makes no node of it](../../cli/src/Graph/FixSpec.hs#L289)
- [takes no file for a kept one whose name only starts like one](../../cli/src/Graph/FixSpec.hs#L306)
- [leaves what was kept of a node that it rebuilds from other nodes' records](../../cli/src/Graph/FixSpec.hs#L323)
- [doesn't rebuild a node that the unreadable file may be](../../cli/src/Graph/FixSpec.hs#L349)
- [doesn't add a record that the unreadable file may have a say in](../../cli/src/Graph/FixSpec.hs#L361)
- [makes no repair either that the file seems to have no part in](../../cli/src/Graph/FixSpec.hs#L372)
- [repairs only the damage that involves one of the nodes](../../cli/src/Graph/FixSpec.hs#L388)
- [says nothing about the damage out of scope](../../cli/src/Graph/FixSpec.hs#L396)
- [rebuilds a node from every record of it](../../cli/src/Graph/FixSpec.hs#L399)
- [adds every record that a file it writes lacks](../../cli/src/Graph/FixSpec.hs#L410)
- [rebuilds no node whose file was created after the scan](../../cli/src/Graph/FixSpec.hs#L423)
- [leaves a file that can't be read as a node to a scope that has it](../../cli/src/Graph/FixSpec.hs#L430)
- [tells a graph from a directory with a file that is named like a node](../../cli/src/Graph/FixSpec.hs#L439)
- [doesn't take a directory for a graph for a file named like one that a fix kept](../../cli/src/Graph/FixSpec.hs#L444)
- [numbers the copies that it keeps from 2, and takes no other name for one](../../cli/src/Graph/FixSpec.hs#L453)

**fix**

- [lists its repairs, makes them, and says what is left](../../cli/src/Graph/FixSpec.hs#L607)
- [finds nothing to repair after that](../../cli/src/Graph/FixSpec.hs#L645)
- [only lists its repairs when asked to](../../cli/src/Graph/FixSpec.hs#L651)
- [writes nothing in a dry run of ge](../../cli/src/Graph/FixSpec.hs#L658)
- [says what it would do, not what it did, in a dry run of ge](../../cli/src/Graph/FixSpec.hs#L664)
- [refuses an id that names no node and no damage](../../cli/src/Graph/FixSpec.hs#L677)
- [says for which nodes there is nothing to repair](../../cli/src/Graph/FixSpec.hs#L687)
- [says so when there is nothing to repair](../../cli/src/Graph/FixSpec.hs#L692)
- [writes nothing if a file changed since it read the graph](../../cli/src/Graph/FixSpec.hs#L700)
- [writes nothing if a file that it took a new record from changed](../../cli/src/Graph/FixSpec.hs#L719)
- [writes nothing at all if one of the files can't be written](../../cli/src/Graph/FixSpec.hs#L744)
- [keeps a copy of a file only when it gets to replace the file](../../cli/src/Graph/FixSpec.hs#L760)
- [says that it stopped part way when an interrupt stops it there](../../cli/src/Graph/FixSpec.hs#L772)
- [says nothing when an interrupt stops it before it has written anything](../../cli/src/Graph/FixSpec.hs#L786)
- [leaves a file that it can't read as it is if the copy of it can't be written](../../cli/src/Graph/FixSpec.hs#L792)
- [never leaves a node without its file, also if the new one can't be written](../../cli/src/Graph/FixSpec.hs#L803)
- [does nothing if a node file can't be read, and says once which and why](../../cli/src/Graph/FixSpec.hs#L836)
- [says of a directory that is named like a node file what to do with it](../../cli/src/Graph/FixSpec.hs#L866)
- [says of a link to a file that isn't there what to do with it](../../cli/src/Graph/FixSpec.hs#L878)
- [says that a file changed if it was deleted while the graph was read](../../cli/src/Graph/FixSpec.hs#L903)
- [doesn't write a file over one whose name differs only in letter case](../../cli/src/Graph/FixSpec.hs#L923)
- [takes a file that was created since the scan for a file that changed](../../cli/src/Graph/FixSpec.hs#L955)
- [writes nothing if a file that an id correction goes by changed](../../cli/src/Graph/FixSpec.hs#L977)
- [does nothing in a directory where a file is only named like one that it kept](../../cli/src/Graph/FixSpec.hs#L1003)
- [has the files that it kept of a node deleted with the node](../../cli/src/Graph/FixSpec.hs#L1026)
- [removes what is left over of a deleted node, and brings no node back](../../cli/src/Graph/FixSpec.hs#L1043)
- [takes only a file for a copy that it kept: no directory, no symbolic link](../../cli/src/Graph/FixSpec.hs#L1075)
- [doesn't remove what has come to be under the name of a left-over copy](../../cli/src/Graph/FixSpec.hs#L1117)
- [keeps a copy under the next name if something that is no file of the node has the name](../../cli/src/Graph/FixSpec.hs#L1131)
- [only lists what is left over when asked to, and in a dry run of ge](../../cli/src/Graph/FixSpec.hs#L1165)
- [does nothing in a directory without node files](../../cli/src/Graph/FixSpec.hs#L1181)
- [does nothing in a directory where a file is only named like a node file](../../cli/src/Graph/FixSpec.hs#L1190)

</details>

<details><summary>cli/src/Graph/FsckSpec.hs: 35 of 35</summary>


**scan damage**

- [finds nothing in an undamaged graph](../../cli/src/Graph/FsckSpec.hs#L137)
- [reports exactly the damage that was done](../../cli/src/Graph/FsckSpec.hs#L139)

**fsck**

- [says that an undamaged graph is undamaged](../../cli/src/Graph/FsckSpec.hs#L206)
- [reads every node file as it is and goes on past the ones it can't read](../../cli/src/Graph/FsckSpec.hs#L216)
- [lists every piece of damage and fails](../../cli/src/Graph/FsckSpec.hs#L230)
- [drops a finding if the file that was missing has been written](../../cli/src/Graph/FsckSpec.hs#L257)
- [drops a finding if the other record of the edge has been written](../../cli/src/Graph/FsckSpec.hs#L265)
- [drops a finding if the lone record has been removed](../../cli/src/Graph/FsckSpec.hs#L273)
- [drops a finding if the file that couldn't be read as a node now can](../../cli/src/Graph/FsckSpec.hs#L280)
- [keeps a finding that holds, and has what only the latest reading finds](../../cli/src/Graph/FsckSpec.hs#L288)
- [says that nothing changed if its findings hold as they are](../../cli/src/Graph/FsckSpec.hs#L301)
- [reads the files of a new finding again, which may be out of date](../../cli/src/Graph/FsckSpec.hs#L307)
- [checks a finding that the files read again give in the same reading](../../cli/src/Graph/FsckSpec.hs#L319)
- [says that a graph that was only being written is undamaged](../../cli/src/Graph/FsckSpec.hs#L337)
- [reports a lone record whose other file is deleted meanwhile](../../cli/src/Graph/FsckSpec.hs#L345)
- [reports an edge to a missing file that is written without the record](../../cli/src/Graph/FsckSpec.hs#L356)
- [reports a file that can't be parsed and is rewritten as another such](../../cli/src/Graph/FsckSpec.hs#L364)
- [reports what its last reading shows if the files never hold still](../../cli/src/Graph/FsckSpec.hs#L379)
- [counts a finding once the next reading finds the same, files or not](../../cli/src/Graph/FsckSpec.hs#L395)
- [doesn't take a node that was created since the scan for a missing one](../../cli/src/Graph/FsckSpec.hs#L412)
- [does take a node for missing that a file read again refers to in vain](../../cli/src/Graph/FsckSpec.hs#L425)
- [waits before each reading that follows one that found other damage](../../cli/src/Graph/FsckSpec.hs#L436)
- [reads the files of its findings once more and doesn't wait](../../cli/src/Graph/FsckSpec.hs#L463)
- [does the same if a node file is dated in the future](../../cli/src/Graph/FsckSpec.hs#L465)
- [does the same if the directory is dated in the future](../../cli/src/Graph/FsckSpec.hs#L467)
- [does the same if another file comes and goes in the directory](../../cli/src/Graph/FsckSpec.hs#L469)
- [does the same if a file of a node of the finding that is no node file comes](../../cli/src/Graph/FsckSpec.hs#L473)
- [does the same if such a file goes](../../cli/src/Graph/FsckSpec.hs#L478)
- [reports an edge to an id that only differs in case from a file's name](../../cli/src/Graph/FsckSpec.hs#L483)
- [reports a node file that is a symbolic link to a file that isn't there](../../cli/src/Graph/FsckSpec.hs#L497)
- [reports what a fix kept of a node that has no file any more as left over](../../cli/src/Graph/FsckSpec.hs#L512)
- [says nothing of a kept file whose node has a file](../../cli/src/Graph/FsckSpec.hs#L540)
- [calls nothing left over in a directory that is no graph](../../cli/src/Graph/FsckSpec.hs#L546)
- [reports that the origin has no file](../../cli/src/Graph/FsckSpec.hs#L554)
- [says how much it found](../../cli/src/Graph/FsckSpec.hs#L561)

</details>

<details><summary>cli/src/Graph/Import/ByteString.hs: 2 of 2</summary>

- [importing data again leaves the graph unchanged](../../cli/src/Graph/Import/ByteString.hs#L168)
- [different data is imported separately](../../cli/src/Graph/Import/ByteString.hs#L170)

</details>

<details><summary>cli/src/Graph/Import/NodeFiles/Fixes.hs: 14 of 15</summary>

- [moves what a day has to a new node, or leaves it out](../../cli/src/Graph/Import/NodeFiles/Fixes.hs#L395)
- [keeps the edge that led to the old node](../../cli/src/Graph/Import/NodeFiles/Fixes.hs#L408)
- [puts new nodes under a new node, also if its label is in use](../../cli/src/Graph/Import/NodeFiles/Fixes.hs#L413)
- [moves both ends of an edge between two nodes that are left out](../../cli/src/Graph/Import/NodeFiles/Fixes.hs#L421)
- [keeps an edge to an index, which the new graph doesn't have](../../cli/src/Graph/Import/NodeFiles/Fixes.hs#L441)
- [decides on each node singly](../../cli/src/Graph/Import/NodeFiles/Fixes.hs#L447)
- [moves only the source of an edge from import-urls that is no URL](../../cli/src/Graph/Import/NodeFiles/Fixes.hs#L461)
- [makes no two edges one when it takes U+0000 out of labels](../../cli/src/Graph/Import/NodeFiles/Fixes.hs#L466)
- [gives another name to an edge with the name of a system node](../../cli/src/Graph/Import/NodeFiles/Fixes.hs#L469)
- [moves the data of system nodes](../../cli/src/Graph/Import/NodeFiles/Fixes.hs#L472)
- [gives another id to a node with one of a SQLite graph](../../cli/src/Graph/Import/NodeFiles/Fixes.hs#L478)
- [takes a date from a system node, with its times](../../cli/src/Graph/Import/NodeFiles/Fixes.hs#L487)
- [uses a data file whose name differs in capitals, but only one for a node](../../cli/src/Graph/Import/NodeFiles/Fixes.hs#L495)
- [leaves out data that can't be read or is too large, and times later than now](../../cli/src/Graph/Import/NodeFiles/Fixes.hs#L506)

</details>

<details><summary>cli/src/Graph/Import/NodeFiles/Plan.hs: 17 of 26</summary>

- [leaves out empty dates, and names of what it leaves out](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L440)
- [lists the user's edges out of system nodes, but not those of ge](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L467)
- [lists an edge between two nodes that are left out at its source](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L473)
- [leaves out a date that doesn't exist only if it leads to no node](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L478)
- [names the edge that makes a system node with other uses a date](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L497)
- [names the times that go with the date of a system node](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L500)
- [names what else is wrong with a system node that an edge makes a date](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L505)
- [names every edge whose label has U+0000](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L522)
- [keeps types and extensions given by hand, and counts what differs](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L527)
- [doesn't count sequence-ids as a tag, as ge doesn't, but as a list](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L620)
- [finds times later than the latest that a node may have](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L627)
- [finds fields that ge doesn't know](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L631)
- [finds fields that are there twice, of which ge reads one](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L638)
- [finds tags whose empty name becomes the member label](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L645)
- [keeps the times of a system node that is used as a date](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L653)
- [counts the times of nodes that are left out](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L665)
- [takes no imported URLs for types](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L679)

</details>

<details><summary>cli/src/Graph/Import/NodeFiles/Source.hs: 2 of 4</summary>

- [knows node files and data files under their exact names only](../../cli/src/Graph/Import/NodeFiles/Source.hs#L290)
- [counts all else but what macOS puts there, and the copies that fix kept apart](../../cli/src/Graph/Import/NodeFiles/Source.hs#L324)

</details>

<details><summary>cli/src/Graph/Import/NodeFilesSpec.hs: 14 of 34</summary>


**import node files**

- [takes a node file that is no file for damage](../../cli/src/Graph/Import/NodeFilesSpec.hs#L240)
- [asks nothing about a graph that it can import as it is](../../cli/src/Graph/Import/NodeFilesSpec.hs#L252)
- [refuses an edge from system-nodes that has the name of another system node](../../cli/src/Graph/Import/NodeFilesSpec.hs#L425)
- [takes a URL with a domain of any length](../../cli/src/Graph/Import/NodeFilesSpec.hs#L439)
- [refuses data whose name differs from its node's only in capitals](../../cli/src/Graph/Import/NodeFilesSpec.hs#L456)
- [gives a node no other data while its own isn't downloaded, and names what it doesn't import](../../cli/src/Graph/Import/NodeFilesSpec.hs#L465)
- [calls a new node by what it stands for while it asks](../../cli/src/Graph/Import/NodeFilesSpec.hs#L484)
- [refuses times that are later than the change since the clock was set back](../../cli/src/Graph/Import/NodeFilesSpec.hs#L528)
- [says that the new graph failed, not the data, when that can't be written](../../cli/src/Graph/Import/NodeFilesSpec.hs#L645)
- [names what a killed import left, and leaves it alone](../../cli/src/Graph/Import/NodeFilesSpec.hs#L659)
- [uses the types given by hand, under any of several nodes](../../cli/src/Graph/Import/NodeFilesSpec.hs#L666)
- [finds the extension of a name after NFC](../../cli/src/Graph/Import/NodeFilesSpec.hs#L697)

**imported tags**

- [keep what the type that the import gives a file keeps](../../cli/src/Graph/Import/NodeFilesSpec.hs#L841)
- [are tested in all of these cases](../../cli/src/Graph/Import/NodeFilesSpec.hs#L846)

</details>

<details><summary>cli/src/Graph/PathPattern/AllOf.hs: 14 of 14</summary>

- [leaves a path without %all as it is](../../cli/src/Graph/PathPattern/AllOf.hs#L415)
- [is the fork of the matches at the start of a path](../../cli/src/Graph/PathPattern/AllOf.hs#L418)
- [pins the node the walk is at, and chooses among several](../../cli/src/Graph/PathPattern/AllOf.hs#L420)
- [has the matches in the order of a listing, whatever ids the labels have](../../cli/src/Graph/PathPattern/AllOf.hs#L424)
- [expands for each walk of a fork before it](../../cli/src/Graph/PathPattern/AllOf.hs#L438)
- [expands for the node where the walks of a fork meet](../../cli/src/Graph/PathPattern/AllOf.hs#L443)
- [expands for each side of a union before it, as an alternative of its own](../../cli/src/Graph/PathPattern/AllOf.hs#L446)
- [expands for the node a path starts at after an @, written or not](../../cli/src/Graph/PathPattern/AllOf.hs#L449)
- [expands a second %all for each walk of the first](../../cli/src/Graph/PathPattern/AllOf.hs#L454)
- [notes a %all that matched nothing only if nothing of the path is left](../../cli/src/Graph/PathPattern/AllOf.hs#L457)
- [takes no label that is written for a marked step](../../cli/src/Graph/PathPattern/AllOf.hs#L468)
- [refuses a %all under a \~](../../cli/src/Graph/PathPattern/AllOf.hs#L473)
- [refuses where an alternative is no path without unions](../../cli/src/Graph/PathPattern/AllOf.hs#L475)
- [quotes a marked step as the %all it stands for](../../cli/src/Graph/PathPattern/AllOf.hs#L478)

</details>

<details><summary>cli/src/Graph/PathPattern/ExecutionSpec.hs: 46 of 46</summary>


**construct path reads**

- [for a path that resolves: 28 routes of one node](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L96)
- [for an ambiguous path, with its suggestions](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L105)
- [for a path it then constructs](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L114)
- [and asks only for what is known of the labels that its steps take](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L119)

**query reads**

- [what an alternative needs and none before it read](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L159)
- [no label of a direction that it has](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L163)
- [every label after a single one, whose alternative comes first](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L165)
- [a step backwards in the other direction](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L167)

**query labels**

- [the label that it takes from the current node, or a node by its id](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L187)
- [no label of a node that it only ends at](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L191)
- [every label where a step takes any](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L193)

**walks through a hub**

- [for the targets of a path](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L218)
- [for the edges that rm deletes](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L221)

**completion transitions**

- [reads a node once for all of its labels, and once for each that a step names](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L274)
- [asks what is known only of the labels that begin as is typed, unless another step takes any](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L279)
- [reads some of the nodes of a path that reaches very many](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L294)
- [reads some of the nodes also when each label leads to many others](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L304)
- [offers a label also where others lead to nodes that a later step reads](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L313)
- [tries a label at each of many nodes](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L328)
- [completes a path with the labels with which it matches something](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L334)
- [offers after a group the labels that one of its sides has, and after a join those of the node where they meet](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L341)
- [offers around a loop only the labels of a node that the loop returns to](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L352)
- [doesn't go through all matches of a path](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L356)
- [looks at all of a small graph, however many steps a path has](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L364)
- [completes a label inside a \~ and at the nodes to which the command moves](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L374)

**tag size**

- [does not refuse a path at the limit, though its edges to the target are more](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L481)
- [refuses a path over the limit](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L487)

**refusal advice**

- [is refused](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L519)
- [advises moving its unions out exactly where that brings it within the limit](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L521)
- [advises keeping one side of each union exactly where every way to keep one is within the limit](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L524)
- [does not say that it may come to fewer route steps than the limit](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L532)
- [speaks of no union for what a %targets(…) became, but of one typed beside it](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L534)
- [tells what a %targets(…) became from a union typed beside it by where it is, not by its shape](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L540)
- [does not say that a + made \| by an %override is moved out with the same meaning](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L573)
- [advises no !{…}, only the node to go to or separate commands](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L582)
- [is said without trying rewrites of the path for each node written](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L599)
- [is suggested where every copy comes the same way](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L612)
- [is not suggested where it would make walks meet that come different ways](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L615)
- [is suggested where the walks before the step meet at a join written before it](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L619)
- [is not suggested for a path typed inside an %override(…)](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L624)
- [are each quoted once, with how many copies a quote stands for](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L631)
- [say how many of the copies they list, where not all are in the circle](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L638)
- [say which of the steps typed the same the copied one is](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L645)
- [quote a step after \# as it is typed](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L652)
- [quote a step under two \~ as it is typed](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L655)

**refusal messages**

- [refusal-messages](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L671)

</details>

<details><summary>cli/src/Graph/Stubs.hs: 2 of 4</summary>

- [finds every node that the redirects lead to](../../cli/src/Graph/Stubs.hs#L136)
- [resolves ids in directives too, but no labels](../../cli/src/Graph/Stubs.hs#L139)

</details>

<details><summary>cli/src/Graph/SystemNodes/InitSpec.hs: 7 of 7</summary>

- [makes the system nodes of a new graph, and has nothing to say about it](../../cli/src/Graph/SystemNodes/InitSpec.hs#L38)
- [has nothing to say about a directory without any node file either](../../cli/src/Graph/SystemNodes/InitSpec.hs#L46)
- [says that it created them all in a graph that had nodes but not them](../../cli/src/Graph/SystemNodes/InitSpec.hs#L48)
- [changes nothing in a graph that has them](../../cli/src/Graph/SystemNodes/InitSpec.hs#L78)
- [takes an edge that only one of its nodes records for there](../../cli/src/Graph/SystemNodes/InitSpec.hs#L80)
- [says which edge it added between two nodes that were there](../../cli/src/Graph/SystemNodes/InitSpec.hs#L87)
- [says which node it created, which says that it added the edge to it](../../cli/src/Graph/SystemNodes/InitSpec.hs#L91)

</details>

<details><summary>cli/src/Graph/SystemNodes/Shared.hs: 2 of 5</summary>

- [has the member label that paths write as .](../../cli/src/Graph/SystemNodes/Shared.hs#L121)
- [has every id once](../../cli/src/Graph/SystemNodes/Shared.hs#L132)

</details>

<details><summary>cli/src/Graph/TextLabels.hs: 2 of 4</summary>

- [keeps the text of a label](../../cli/src/Graph/TextLabels.hs#L131)
- [has a text for . and the other system labels](../../cli/src/Graph/TextLabels.hs#L139)

</details>

<details><summary>cli/src/Graph/TypeNames.hs: 4 of 4</summary>

- [names the type that was chosen](../../cli/src/Graph/TypeNames.hs#L77)
- [finds the names in a group](../../cli/src/Graph/TypeNames.hs#L81)
- [leaves other paths](../../cli/src/Graph/TypeNames.hs#L87)
- [finds names from the node where the path starts, and what follows them](../../cli/src/Graph/TypeNames.hs#L90)

</details>

<details><summary>cli/src/Graph/TypeTree.hs: 6 of 14</summary>

- [takes an edge without a text for no name](../../cli/src/Graph/TypeTree.hs#L364)
- [takes the roots for top-level types too, if an edge says so](../../cli/src/Graph/TypeTree.hs#L368)
- [finds the only type of an extension, in the graph or in the table](../../cli/src/Graph/TypeTree.hs#L378)
- [says so if the extension has several types that fit](../../cli/src/Graph/TypeTree.hs#L381)
- [lists the types of an extension in the table's order, whichever have nodes](../../cli/src/Graph/TypeTree.hs#L386)
- [names files by the usual extension that the graph still has](../../cli/src/Graph/TypeTree.hs#L445)

</details>

<details><summary>cli/src/Graph/Versions.hs: 2 of 5</summary>

- [says which contents can't be read, and doesn't suggest them](../../cli/src/Graph/Versions.hs#L244)
- [writes sizes with a unit](../../cli/src/Graph/Versions.hs#L248)

</details>

<details><summary>cli/src/Models/Augmentation/Bundled.hs: 8 of 8</summary>


**bundled showable**

- [shows all properties](../../cli/src/Models/Augmentation/Bundled.hs#L116)
- [duplicate properties all appear in order](../../cli/src/Models/Augmentation/Bundled.hs#L123)

**bundled field access**

- [can access a](../../cli/src/Models/Augmentation/Bundled.hs#L223)
- [can access b](../../cli/src/Models/Augmentation/Bundled.hs#L224)
- [can access c](../../cli/src/Models/Augmentation/Bundled.hs#L225)
- [can access d](../../cli/src/Models/Augmentation/Bundled.hs#L226)
- [accesses first a in duplicated](../../cli/src/Models/Augmentation/Bundled.hs#L227)
- [can access any field from a type with multiple](../../cli/src/Models/Augmentation/Bundled.hs#L228)

</details>

<details><summary>cli/src/Models/Augmentation/FetchSpec.hs: 6 of 6</summary>


**listing reads**

- [finds its tags](../../cli/src/Models/Augmentation/FetchSpec.hs#L98)
- [reads the names of only the tags that it has](../../cli/src/Models/Augmentation/FetchSpec.hs#L100)
- [reads whether it is there, and of its edges only those from tags](../../cli/src/Models/Augmentation/FetchSpec.hs#L103)
- [reads the tags once for many nodes, and each of their names once](../../cli/src/Models/Augmentation/FetchSpec.hs#L111)

**fetch augmentations**

- [reads every tag of a node](../../cli/src/Models/Augmentation/FetchSpec.hs#L125)
- [reads no tags of an untagged node](../../cli/src/Models/Augmentation/FetchSpec.hs#L128)

</details>

<details><summary>cli/src/Models/Augmentation/Fetcher.hs: 3 of 3</summary>

- [has the default for a node that it knows nothing of](../../cli/src/Models/Augmentation/Fetcher.hs#L69)
- [combines by node](../../cli/src/Models/Augmentation/Fetcher.hs#L73)
- [combines into a bundle](../../cli/src/Models/Augmentation/Fetcher.hs#L76)

</details>

<details><summary>cli/src/Models/Augmentation/Preview.hs: 4 of 4</summary>

- [shows the modification time, without saying whether it is another](../../cli/src/Models/Augmentation/Preview.hs#L112)
- [shows the creation time instead](../../cli/src/Models/Augmentation/Preview.hs#L115)
- [shows both, the creation time first, at the same distance](../../cli/src/Models/Augmentation/Preview.hs#L118)
- [says how many more times the tree of dates has beside a recent change](../../cli/src/Models/Augmentation/Preview.hs#L125)

</details>

<details><summary>cli/src/Models/Command/Parse.hs: 3 of 3</summary>

- [parse: …](../../cli/src/Models/Command/Parse.hs#L713)
- [doesn't parse: …](../../cli/src/Models/Command/Parse.hs#L721)
- [doesn't parse: …](../../cli/src/Models/Command/Parse.hs#L730)

</details>

<details><summary>cli/src/Models/Command/SyntaxSpec.hs: 3 of 3</summary>

- [has the shared cases](../../cli/src/Models/Command/SyntaxSpec.hs#L26)
- [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- [reads the random lines as the grammar does](../../cli/src/Models/Command/SyntaxSpec.hs#L31)

</details>

<details><summary>cli/src/Models/Completion.hs: 37 of 37</summary>

- [named only while it runs](../../cli/src/Models/Completion.hs#L285)
- [looks up the path before the label](../../cli/src/Models/Completion.hs#L308)
- [looks up the labels after a node that is written as a name](../../cli/src/Models/Completion.hs#L311)
- [looks up the path through a closed group](../../cli/src/Models/Completion.hs#L344)
- [offers / after a finished term](../../cli/src/Models/Completion.hs#L350)
- [offers / after an empty label in quotes](../../cli/src/Models/Completion.hs#L357)
- [named only while it runs](../../cli/src/Models/Completion.hs#L361)
- [reads no operator in a quote or a regex](../../cli/src/Models/Completion.hs#L368)
- [named only while it runs](../../cli/src/Models/Completion.hs#L399)
- [offers / after a closed quote, which finishes the label](../../cli/src/Models/Completion.hs#L432)
- [offers candidates for each of the paths](../../cli/src/Models/Completion.hs#L476)
- [offers only candidates that parse in place, as the label](../../cli/src/Models/Completion.hs#L479)
- [offers a label by its id, and one without a text before a text is typed](../../cli/src/Models/Completion.hs#L487)
- [completes a word up to the cursor as it is written, though others need quotes](../../cli/src/Models/Completion.hs#L501)
- [quotes a label that a command would read as an option](../../cli/src/Models/Completion.hs#L507)
- [offers a label that parses back, quoted or not](../../cli/src/Models/Completion.hs#L515)
- [offers / after a term that is not a label](../../cli/src/Models/Completion.hs#L525)
- [offers no label](../../cli/src/Models/Completion.hs#L530)
- [named only while it runs](../../cli/src/Models/Completion.hs#L534)
- [offers the names that begin with what is typed, finished](../../cli/src/Models/Completion.hs#L551)
- [offers them where a command begins](../../cli/src/Models/Completion.hs#L556)
- [offers none where a command does not begin](../../cli/src/Models/Completion.hs#L561)
- [offers no path where a command begins](../../cli/src/Models/Completion.hs#L564)
- [named only while it runs](../../cli/src/Models/Completion.hs#L569)
- [completes the name, not a path, before a space](../../cli/src/Models/Completion.hs#L583)
- [lists a path as its last component](../../cli/src/Models/Completion.hs#L586)
- [completes no path where no command begins](../../cli/src/Models/Completion.hs#L589)
- [offers the names that begin with what is typed](../../cli/src/Models/Completion.hs#L594)
- [offers only names that the path parser takes after %](../../cli/src/Models/Completion.hs#L617)
- [offers no name in a label or a quote](../../cli/src/Models/Completion.hs#L628)
- [offers no name in a regex or a URL](../../cli/src/Models/Completion.hs#L633)
- [offers names in a path after another argument](../../cli/src/Models/Completion.hs#L637)
- [offers the nodes whose id begins with what is typed](../../cli/src/Models/Completion.hs#L647)
- [leaves one @ before the id it completes](../../cli/src/Models/Completion.hs#L654)
- [completes a path when no node's id begins with it](../../cli/src/Models/Completion.hs#L657)
- [completes the @ of a path when there is no node](../../cli/src/Models/Completion.hs#L660)
- [does not take more characters than an id has for one](../../cli/src/Models/Completion.hs#L663)

</details>

<details><summary>cli/src/Models/ContentType.hs: 5 of 8</summary>


**extension of**

- [is in NFC](../../cli/src/Models/ContentType.hs#L112)
- [is that of the last part of a URL's path](../../cli/src/Models/ContentType.hs#L114)

**examine**

- [reads content in pieces, also within a line and a character](../../cli/src/Models/ContentType.hs#L323)
- [takes work in proportion to the size for what isn't UTF-8](../../cli/src/Models/ContentType.hs#L328)
- [reads what isn't text only up to the piece that shows it](../../cli/src/Models/ContentType.hs#L334)

</details>

<details><summary>cli/src/Models/Damage.hs: 11 of 11</summary>


**damage among**

- [finds nothing when both nodes record an edge](../../cli/src/Models/Damage.hs#L218)
- [finds an edge that only its source records](../../cli/src/Models/Damage.hs#L224)
- [finds an edge that only its sink records](../../cli/src/Models/Damage.hs#L227)
- [finds an edge to a node that has no file](../../cli/src/Models/Damage.hs#L230)
- [finds an edge from a node that has no file](../../cli/src/Models/Damage.hs#L233)
- [says nothing about an edge whose other node was not looked at](../../cli/src/Models/Damage.hs#L236)
- [finds a file that says it is another node, and uses it by its name](../../cli/src/Models/Damage.hs#L239)
- [finds a loop that is recorded on one side only](../../cli/src/Models/Damage.hs#L245)
- [accepts a loop that is recorded on both sides](../../cli/src/Models/Damage.hs#L248)

**damage near**

- [damageNear and the damage among the other files are damageAmong](../../cli/src/Models/Damage.hs#L266)
- [describe damage](../../cli/src/Models/Damage.hs#L290)

</details>

<details><summary>cli/src/Models/FileTypes.hs: 7 of 8</summary>

- [has every type once](../../cli/src/Models/FileTypes.hs#L79)
- [has extensions that a file name can have, each once in a type](../../cli/src/Models/FileTypes.hs#L82)
- [has every type that another is a kind of](../../cli/src/Models/FileTypes.hs#L85)
- [has no type that is a kind of itself](../../cli/src/Models/FileTypes.hs#L87)
- [has every type under text as a kind of plain text](../../cli/src/Models/FileTypes.hs#L89)
- [has several types for one extension only where the content decides](../../cli/src/Models/FileTypes.hs#L91)
- [has the types that the rules name, and none for data that nothing is known of](../../cli/src/Models/FileTypes.hs#L93)

</details>

<details><summary>cli/src/Models/GraphSpec.hs: 16 of 16</summary>


**at**

- [fails to fetch a node not in the graph](../../cli/src/Models/GraphSpec.hs#L34)
- [fetches a node](../../cli/src/Models/GraphSpec.hs#L36)
- [inserts](../../cli/src/Models/GraphSpec.hs#L38)
- [deletes](../../cli/src/Models/GraphSpec.hs#L40)
- [adds outgoing edges](../../cli/src/Models/GraphSpec.hs#L48)
- [adds incoming edges](../../cli/src/Models/GraphSpec.hs#L50)
- [removes outgoing edges](../../cli/src/Models/GraphSpec.hs#L55)
- [removes incoming edges](../../cli/src/Models/GraphSpec.hs#L57)
- [replaces augmentation](../../cli/src/Models/GraphSpec.hs#L62)
- [modifies augmentation](../../cli/src/Models/GraphSpec.hs#L65)
- [overwrites augmentation](../../cli/src/Models/GraphSpec.hs#L72)

**subtractive filter graph**

- [filters out nodes](../../cli/src/Models/GraphSpec.hs#L82)
- [filters out edges](../../cli/src/Models/GraphSpec.hs#L85)

**additive filter graph**

- [filters out nodes](../../cli/src/Models/GraphSpec.hs#L91)
- [filters out irrelevant edges](../../cli/src/Models/GraphSpec.hs#L95)
- [filters out only irrelevant edges](../../cli/src/Models/GraphSpec.hs#L100)

</details>

<details><summary>cli/src/Models/HistorySpec.hs: 2 of 2</summary>

- [push history](../../cli/src/Models/HistorySpec.hs#L13)
- [back in time](../../cli/src/Models/HistorySpec.hs#L28)

</details>

<details><summary>cli/src/Models/Label.hs: 4 of 6</summary>

- [is the same label whatever is known of it](../../cli/src/Models/Label.hs#L302)
- [is fetched once for all the edges that have it](../../cli/src/Models/Label.hs#L305)
- [counts as one with a twin whose text can't be had for another reason](../../cli/src/Models/Label.hs#L343)
- [says what is wrong with up to ten texts](../../cli/src/Models/Label.hs#L347)

</details>

<details><summary>cli/src/Models/MiscSpec.hs: 2 of 2</summary>

- [doesn't segfault](../../cli/src/Models/MiscSpec.hs#L22)
- [doesn't show showable augmentations](../../cli/src/Models/MiscSpec.hs#L25)

</details>

<details><summary>cli/src/Models/NID.hs: 2 of 2</summary>

- [parses …](../../cli/src/Models/NID.hs#L109)
- [fails to parse …](../../cli/src/Models/NID.hs#L115)

</details>

<details><summary>cli/src/Models/NIDSpec.hs: 1 of 1</summary>

- [read show nid](../../cli/src/Models/NIDSpec.hs#L7)

</details>

<details><summary>cli/src/Models/Path/Parse.hs: 8 of 10</summary>


**render label**

- [reads back as the label](../../cli/src/Models/Path/Parse.hs#L124)
- [quotes only a label that is not a plain word](../../cli/src/Models/Path/Parse.hs#L127)
- [reads back as a path of one label](../../cli/src/Models/Path/Parse.hs#L130)
- [named only while it runs](../../cli/src/Models/Path/Parse.hs#L135)

**p directive**

- [named only while it runs](../../cli/src/Models/Path/Parse.hs#L588)
- [parse: …](../../cli/src/Models/Path/Parse.hs#L631)
- [parse fails: …](../../cli/src/Models/Path/Parse.hs#L635)
- [parse fails saying …: …](../../cli/src/Models/Path/Parse.hs#L639)

</details>

<details><summary>cli/src/Models/Path/ParsedPath.hs: 21 of 21</summary>

- [One](../../cli/src/Models/Path/ParsedPath.hs#L89)
- [Zero](../../cli/src/Models/Path/ParsedPath.hs#L92)
- [Wild](../../cli/src/Models/Path/ParsedPath.hs#L95)
- [Literal](../../cli/src/Models/Path/ParsedPath.hs#L98)
- [RegexMatch](../../cli/src/Models/Path/ParsedPath.hs#L101)
- [Absolute](../../cli/src/Models/Path/ParsedPath.hs#L104)
- [Backwards One](../../cli/src/Models/Path/ParsedPath.hs#L107)
- [Backwards Literal](../../cli/src/Models/Path/ParsedPath.hs#L110)
- [Simple sequence](../../cli/src/Models/Path/ParsedPath.hs#L113)
- [Simple union](../../cli/src/Models/Path/ParsedPath.hs#L116)
- [Simple intersection](../../cli/src/Models/Path/ParsedPath.hs#L119)
- [Precedence: / binds tighter than &](../../cli/src/Models/Path/ParsedPath.hs#L122)
- [Precedence: & binds tighter than +](../../cli/src/Models/Path/ParsedPath.hs#L125)
- [Precedence: complex expression](../../cli/src/Models/Path/ParsedPath.hs#L128)
- [Backwards with higher precedence](../../cli/src/Models/Path/ParsedPath.hs#L131)
- [Parentheses needed for lower precedence in Backwards](../../cli/src/Models/Path/ParsedPath.hs#L134)
- [Parentheses needed for + in &](../../cli/src/Models/Path/ParsedPath.hs#L137)
- [No parentheses needed for higher precedence](../../cli/src/Models/Path/ParsedPath.hs#L140)
- [Complex with Backwards and Absolute](../../cli/src/Models/Path/ParsedPath.hs#L143)
- [LocationFromHistory](../../cli/src/Models/Path/ParsedPath.hs#L146)
- [complex](../../cli/src/Models/Path/ParsedPath.hs#L149)

</details>

<details><summary>cli/src/Models/PathPattern/CompileSpec.hs: 178 of 178</summary>


**compile alternatives**

- [named only while it runs](../../cli/src/Models/PathPattern/CompileSpec.hs#L63)

**alternatives apart**

- [named only while it runs](../../cli/src/Models/PathPattern/CompileSpec.hs#L84)
- [copies of a step are written once each](../../cli/src/Models/PathPattern/CompileSpec.hs#L92)
- [has nothing for an alternative that is no path without unions](../../cli/src/Models/PathPattern/CompileSpec.hs#L98)
- [a step right after a starting @ that is left out is told from one that starts](../../cli/src/Models/PathPattern/CompileSpec.hs#L100)

**compile equivalences**

- [… == …](../../cli/src/Models/PathPattern/CompileSpec.hs#L122)

**compile at alternatives**

- [(@ + b)/@2 does not reach 2 without a b edge](../../cli/src/Models/PathPattern/CompileSpec.hs#L137)
- [(@ + a)/@2 reaches 2 along a](../../cli/src/Models/PathPattern/CompileSpec.hs#L139)
- [(@ + b)/@1 reaches the current node](../../cli/src/Models/PathPattern/CompileSpec.hs#L142)

**compile per copy choice**

- [\*/(c & d)/@ reaches 3](../../cli/src/Models/PathPattern/CompileSpec.hs#L164)
- [(a \| b \| c \| d)/(c & d)/@ reaches 3](../../cli/src/Models/PathPattern/CompileSpec.hs#L166)
- [(a \| b)/@/(c & d)/@ chooses once, so reaches nothing](../../cli/src/Models/PathPattern/CompileSpec.hs#L168)
- [(a ++ b ++ c ++ d)/(c & d)/@ chooses once, so reaches nothing](../../cli/src/Models/PathPattern/CompileSpec.hs#L170)
- [(\~c & \~d)/(\~a \| \~b) from 3 reaches 0 along both](../../cli/src/Models/PathPattern/CompileSpec.hs#L172)

**compile union regressions**

- [a side with several outputs before a joined conjunct](../../cli/src/Models/PathPattern/CompileSpec.hs#L206)
- [a nested union in a suffix chosen for each copy](../../cli/src/Models/PathPattern/CompileSpec.hs#L211)
- [a nested union in a joining side chosen for each copy](../../cli/src/Models/PathPattern/CompileSpec.hs#L216)
- [three levels of unions with several outputs](../../cli/src/Models/PathPattern/CompileSpec.hs#L222)

**compile joined sides**

- [((a & b)/@ \| c)/(x & y) has 4 alternatives](../../cli/src/Models/PathPattern/CompileSpec.hs#L229)
- [a/(@1 \| @2)/(x & y) lets each copy choose its node](../../cli/src/Models/PathPattern/CompileSpec.hs#L231)
- [a/(@1 ++ @2)/(x & y) chooses one node](../../cli/src/Models/PathPattern/CompileSpec.hs#L238)

**compile join before union**

- [(b & a)/(@/(@ \| c))](../../cli/src/Models/PathPattern/CompileSpec.hs#L246)
- [\~((@ \| \~c)/@/(\~b & \~a))](../../cli/src/Models/PathPattern/CompileSpec.hs#L248)
- [(b & a)/(x/@/(d \| c/@))](../../cli/src/Models/PathPattern/CompileSpec.hs#L250)
- [the union's sides are still chosen by each copy after the join](../../cli/src/Models/PathPattern/CompileSpec.hs#L252)

**compile same sides**

- [(a/@ \| a/@/@)/(d & e)](../../cli/src/Models/PathPattern/CompileSpec.hs#L267)
- [(p \| q) \| p and p \| (q \| p) are the three sides p, q and p](../../cli/src/Models/PathPattern/CompileSpec.hs#L274)
- [p with its inner union written the other way around is p again](../../cli/src/Models/PathPattern/CompileSpec.hs#L280)
- [p \| p/@ and p \| @/p are two sides](../../cli/src/Models/PathPattern/CompileSpec.hs#L284)
- [@/a is a where nothing forks after the @](../../cli/src/Models/PathPattern/CompileSpec.hs#L293)
- [p \| @/p is two sides when p forks, and then no command runs it](../../cli/src/Models/PathPattern/CompileSpec.hs#L301)
- [an unjoined side and a joined one differ](../../cli/src/Models/PathPattern/CompileSpec.hs#L310)
- [a test repeated after an @ side](../../cli/src/Models/PathPattern/CompileSpec.hs#L313)
- [a test that an @N side already passes](../../cli/src/Models/PathPattern/CompileSpec.hs#L322)
- [but @/@N, which tests the current node, is not the root @N](../../cli/src/Models/PathPattern/CompileSpec.hs#L332)
- [and conjuncts in another order are another side, as their routes are](../../cli/src/Models/PathPattern/CompileSpec.hs#L337)

**compile root join**

- [@/(c & @)/(@1 & d)](../../cli/src/Models/PathPattern/CompileSpec.hs#L361)
- [@/(c & @)/(d & @1)/@](../../cli/src/Models/PathPattern/CompileSpec.hs#L371)
- [@/(@ & c)/(d & @1)](../../cli/src/Models/PathPattern/CompileSpec.hs#L381)
- [@/((@ ++ c) & e)/(@1 & d)](../../cli/src/Models/PathPattern/CompileSpec.hs#L391)
- [@/((@ \| c)/(@1 & d))](../../cli/src/Models/PathPattern/CompileSpec.hs#L397)
- [sides that differ in a leading @ before a fork are two sides, and neither jumps](../../cli/src/Models/PathPattern/CompileSpec.hs#L402)
- [a leading @ before a side that does not fork changes nothing](../../cli/src/Models/PathPattern/CompileSpec.hs#L415)
- [compile many joined sides](../../cli/src/Models/PathPattern/CompileSpec.hs#L421)

**compile independent unions**

- [a union chooses once for each copy it has in the end](../../cli/src/Models/PathPattern/CompileSpec.hs#L470)

**compile sub unions**

- [a side that absorbs a prefix left out](../../cli/src/Models/PathPattern/CompileSpec.hs#L528)
- [a side with several outputs left out](../../cli/src/Models/PathPattern/CompileSpec.hs#L531)
- [random unions of three to six sides](../../cli/src/Models/PathPattern/CompileSpec.hs#L534)

**compile shared walks**

- [for copies made by two conjunctions](../../cli/src/Models/PathPattern/CompileSpec.hs#L639)
- [for copies a union with a conjunction makes](../../cli/src/Models/PathPattern/CompileSpec.hs#L667)
- [writing out the conjunctions of random paths](../../cli/src/Models/PathPattern/CompileSpec.hs#L689)

**compile choices written out**

- [an @ conjunct that chooses an @N side tests the current node](../../cli/src/Models/PathPattern/CompileSpec.hs#L770)
- [where every copy chose it, a side is as it is written alone](../../cli/src/Models/PathPattern/CompileSpec.hs#L782)
- [a leading @ in a side at the root is no side of its own](../../cli/src/Models/PathPattern/CompileSpec.hs#L788)

**compile root joins**

- [a leading @ in a root conjunct, alone or as a side of a union](../../cli/src/Models/PathPattern/CompileSpec.hs#L843)
- [@N and !{…} at the root, and a conjunction nested in another](../../cli/src/Models/PathPattern/CompileSpec.hs#L854)
- [a join right after another join](../../cli/src/Models/PathPattern/CompileSpec.hs#L867)

**compile interchangeable prefixes**

- [random prefixes rewritten at one place](../../cli/src/Models/PathPattern/CompileSpec.hs#L910)
- [a lone @ conjunct is no exception any more](../../cli/src/Models/PathPattern/CompileSpec.hs#L927)

**compile contradictions**

- [one alternative of many choices that contradict a join](../../cli/src/Models/PathPattern/CompileSpec.hs#L1172)
- [a conjunct that cannot be satisfied leaves nothing, wherever it is written](../../cli/src/Models/PathPattern/CompileSpec.hs#L1178)
- [a route that can only choose one side settles it for the others](../../cli/src/Models/PathPattern/CompileSpec.hs#L1187)
- [a union of targets after a join has its targets for alternatives](../../cli/src/Models/PathPattern/CompileSpec.hs#L1196)
- [joins that contradict each other where written leave no chain](../../cli/src/Models/PathPattern/CompileSpec.hs#L1204)

**compile override**

- [lowers + to \|](../../cli/src/Models/PathPattern/CompileSpec.hs#L1216)
- [lowers + to ++](../../cli/src/Models/PathPattern/CompileSpec.hs#L1219)
- [the innermost override wins, and \| and ++ are unaffected](../../cli/src/Models/PathPattern/CompileSpec.hs#L1222)

**compile union monotone**

- [named only while it runs](../../cli/src/Models/PathPattern/CompileSpec.hs#L1231)

**compile union monotone random**

- [union laws on random paths with joins](../../cli/src/Models/PathPattern/CompileSpec.hs#L1283)

**compile wild is union**

- [… \~ …](../../cli/src/Models/PathPattern/CompileSpec.hs#L1434)

**compile examples**

- [a/(b & c) copies the unjoined prefix](../../cli/src/Models/PathPattern/CompileSpec.hs#L1488)
- [(a \| b)/(c & d) chooses a side for each copy](../../cli/src/Models/PathPattern/CompileSpec.hs#L1495)
- [a/@/(b & c) shares the joined prefix and its edge](../../cli/src/Models/PathPattern/CompileSpec.hs#L1505)
- [(a & b)/(c & d) distributes prefix-major](../../cli/src/Models/PathPattern/CompileSpec.hs#L1512)
- [(a & b)/@ & c](../../cli/src/Models/PathPattern/CompileSpec.hs#L1515)
- [appending /@ to (a & b)/@ & c joins every output](../../cli/src/Models/PathPattern/CompileSpec.hs#L1523)
- [x/(@ & a)/@ copies x and keeps the zero-hop route first](../../cli/src/Models/PathPattern/CompileSpec.hs#L1531)
- [x/(a & @)/@ puts the a route first](../../cli/src/Models/PathPattern/CompileSpec.hs#L1538)
- [x/@/(@ & a)/@ shares x, so a is a loop](../../cli/src/Models/PathPattern/CompileSpec.hs#L1545)
- [(@ & a)/@ is a loop on current](../../cli/src/Models/PathPattern/CompileSpec.hs#L1552)
- [(\* & \*)/@ has two independent edges](../../cli/src/Models/PathPattern/CompileSpec.hs#L1555)
- [\*/@/(b & c) shares the wildcard edge](../../cli/src/Models/PathPattern/CompileSpec.hs#L1558)
- [a & a has independent occurrences](../../cli/src/Models/PathPattern/CompileSpec.hs#L1565)
- [@N at the root is a fixed vertex and every @N is one vertex](../../cli/src/Models/PathPattern/CompileSpec.hs#L1568)
- [@N & a are independent roots](../../cli/src/Models/PathPattern/CompileSpec.hs#L1571)
- [joining current with @N tests current](../../cli/src/Models/PathPattern/CompileSpec.hs#L1574)
- [an @ alternative joins, so (@ + a)/@N tests current](../../cli/src/Models/PathPattern/CompileSpec.hs#L1580)
- [an @ alternative on the right joins the prefix](../../cli/src/Models/PathPattern/CompileSpec.hs#L1585)
- [!{...} tests a variable](../../cli/src/Models/PathPattern/CompileSpec.hs#L1596)
- [exclusions meet](../../cli/src/Models/PathPattern/CompileSpec.hs#L1599)
- [contradictory fixed nodes drop the alternative](../../cli/src/Models/PathPattern/CompileSpec.hs#L1605)
- [a fixed node that is excluded drops the alternative](../../cli/src/Models/PathPattern/CompileSpec.hs#L1608)
- [\~(a/b) reverses the sequence and flips each step](../../cli/src/Models/PathPattern/CompileSpec.hs#L1611)
- [\~ keeps node specs in place](../../cli/src/Models/PathPattern/CompileSpec.hs#L1614)
- [%never compiles to no alternatives](../../cli/src/Models/PathPattern/CompileSpec.hs#L1617)
- [Show prints the helper syntax (a node spec joins, sharing a)](../../cli/src/Models/PathPattern/CompileSpec.hs#L1619)

**compile oracle**

- [named only while it runs](../../cli/src/Models/PathPattern/CompileSpec.hs#L1958)
- [an alternative in which the routes chose different sides](../../cli/src/Models/PathPattern/CompileSpec.hs#L1968)
- [an alternative that is no path without unions](../../cli/src/Models/PathPattern/CompileSpec.hs#L1972)

**compile union free**

- [outside the two classes exactly as before](../../cli/src/Models/PathPattern/CompileSpec.hs#L2047)
- [everywhere as the product written out](../../cli/src/Models/PathPattern/CompileSpec.hs#L2052)
- [route 0 has the steps it had](../../cli/src/Models/PathPattern/CompileSpec.hs#L2055)
- [the class is met, and changes what a path compiles to](../../cli/src/Models/PathPattern/CompileSpec.hs#L2063)
- [the examples of the two classes](../../cli/src/Models/PathPattern/CompileSpec.hs#L2070)
- [a leading @ keeps its conjunct together, as the product written out](../../cli/src/Models/PathPattern/CompileSpec.hs#L2117)

**compile product**

- [random conjunctions with joins, unions and conjuncts without a step](../../cli/src/Models/PathPattern/CompileSpec.hs#L2246)
- [with the routes in the same order when no conjunct forks or chooses](../../cli/src/Models/PathPattern/CompileSpec.hs#L2252)
- [the unions in the copies of a conjunct are different unions](../../cli/src/Models/PathPattern/CompileSpec.hs#L2255)
- [nested conjunctions are one conjunction first](../../cli/src/Models/PathPattern/CompileSpec.hs#L2266)
- [a shared union is chosen before](../../cli/src/Models/PathPattern/CompileSpec.hs#L2287)

**compile reversal**

- [on random paths and graphs](../../cli/src/Models/PathPattern/CompileSpec.hs#L2363)
- [the example that failed before chain-scoped joins](../../cli/src/Models/PathPattern/CompileSpec.hs#L2378)
- [a conjunct that forks and joins, and its reverse, which starts with @](../../cli/src/Models/PathPattern/CompileSpec.hs#L2398)
- [between two groups such a conjunct is refused, as is its reverse](../../cli/src/Models/PathPattern/CompileSpec.hs#L2419)

**compile union is its choices**

- [the routes that all chose p are C\[p\]](../../cli/src/Models/PathPattern/CompileSpec.hs#L2539)
- [the routes are in the order of C\[p\] also where a conjunct has a join](../../cli/src/Models/PathPattern/CompileSpec.hs#L2547)
- [a side written alone is no further alternative](../../cli/src/Models/PathPattern/CompileSpec.hs#L2560)

**compile repeated conjunct**

- [P/(q & q) reaches what P/q reaches](../../cli/src/Models/PathPattern/CompileSpec.hs#L2640)
- [sealed, q & q finds what q finds, in every context](../../cli/src/Models/PathPattern/CompileSpec.hs#L2649)
- [but not when q joins the outputs of P](../../cli/src/Models/PathPattern/CompileSpec.hs#L2677)
- [(b & @)/@1 and (b & @)/(@1 & @1)](../../cli/src/Models/PathPattern/CompileSpec.hs#L2682)

**compile chain scoped**

- [a join stops the copying of what is before it in its chain](../../cli/src/Models/PathPattern/CompileSpec.hs#L2749)
- [a leading @ is a join: the forks of its conjunct meet at the next](../../cli/src/Models/PathPattern/CompileSpec.hs#L2751)
- [the copies of a union that choose a joined side share its walk](../../cli/src/Models/PathPattern/CompileSpec.hs#L2774)
- [conjuncts in another order are another side](../../cli/src/Models/PathPattern/CompileSpec.hs#L2780)
- [one walk for a route inside a joined conjunct and one outside it](../../cli/src/Models/PathPattern/CompileSpec.hs#L2791)
- [the routes of an alternative are listed as its spelling lists them](../../cli/src/Models/PathPattern/CompileSpec.hs#L2807)
- [an alternative that starts with a side that is only @ is spelled without it](../../cli/src/Models/PathPattern/CompileSpec.hs#L2818)
- [routes that cross over at a shared join end where a route ends](../../cli/src/Models/PathPattern/CompileSpec.hs#L2825)
- [nesting a joined conjunction after a union changes nothing](../../cli/src/Models/PathPattern/CompileSpec.hs#L2843)
- [a join in a conjunct merges only within that copy](../../cli/src/Models/PathPattern/CompileSpec.hs#L2866)
- [a join in a conjunct of a left group does not stop its copying](../../cli/src/Models/PathPattern/CompileSpec.hs#L2883)
- [a side's conjunction keeps its own joins, copy by copy](../../cli/src/Models/PathPattern/CompileSpec.hs#L2897)
- [what follows the join of a shared side is still copied](../../cli/src/Models/PathPattern/CompileSpec.hs#L2904)
- [an @N after a conjunct that is only @ tests the current node](../../cli/src/Models/PathPattern/CompileSpec.hs#L2910)
- [a union before a join in a left conjunct chooses in every copy](../../cli/src/Models/PathPattern/CompileSpec.hs#L2920)

**compile copies**

- [(p & q)/r is p/r & q/r, and r/(p & q) is r/p & r/q](../../cli/src/Models/PathPattern/CompileSpec.hs#L2955)
- [a copy is chosen once only when no other union can tell its routes apart](../../cli/src/Models/PathPattern/CompileSpec.hs#L2970)
- [the routes of a joined conjunct in a joined conjunct are listed as written out](../../cli/src/Models/PathPattern/CompileSpec.hs#L2978)
- [two unions with conjunctions copy each other](../../cli/src/Models/PathPattern/CompileSpec.hs#L2995)
- [three unions with conjunctions, each route choosing in any order](../../cli/src/Models/PathPattern/CompileSpec.hs#L3000)
- [each copy in its own order](../../cli/src/Models/PathPattern/CompileSpec.hs#L3036)
- [a copy of a conjunct is apart from the other whatever follows](../../cli/src/Models/PathPattern/CompileSpec.hs#L3062)
- [routes that chose different sides do not meet at a later conjunct's join](../../cli/src/Models/PathPattern/CompileSpec.hs#L3081)
- [two unions are not each other's only reason for two copies](../../cli/src/Models/PathPattern/CompileSpec.hs#L3096)

**compile grid oracle**

- [on random sides with joins, node tests and shared unions](../../cli/src/Models/PathPattern/CompileSpec.hs#L3146)
- [the routes that chose a joined side share its walk](../../cli/src/Models/PathPattern/CompileSpec.hs#L3159)

**compile copied meeting points**

- [refuses a conjunct with a meeting point that a group copies](../../cli/src/Models/PathPattern/CompileSpec.hs#L3341)
- [names the conjunct, the join, the copier and what to write](../../cli/src/Models/PathPattern/CompileSpec.hs#L3359)
- [refuses when some way to take the sides of a \| copies one](../../cli/src/Models/PathPattern/CompileSpec.hs#L3397)
- [gives each union it reads with its place in the path](../../cli/src/Models/PathPattern/CompileSpec.hs#L3408)
- [a \| keeps no two groups apart, whatever joins its sides have](../../cli/src/Models/PathPattern/CompileSpec.hs#L3428)
- [a ++ is its choices: refused when one of them is](../../cli/src/Models/PathPattern/CompileSpec.hs#L3448)
- [runs a path with a join of the chain between the groups](../../cli/src/Models/PathPattern/CompileSpec.hs#L3454)
- [runs a meeting point that nothing copies](../../cli/src/Models/PathPattern/CompileSpec.hs#L3459)
- [runs a join that is no meeting point, though copied](../../cli/src/Models/PathPattern/CompileSpec.hs#L3467)
- [the leading @ of a conjunct that forks is refused where it is copied](../../cli/src/Models/PathPattern/CompileSpec.hs#L3479)
- [warns of an @ at an end of a copied conjunct that is a plain walk](../../cli/src/Models/PathPattern/CompileSpec.hs#L3484)
- [does not warn where the @ is inside, is not copied, or is a test](../../cli/src/Models/PathPattern/CompileSpec.hs#L3514)
- [does not warn unless the @ can be left out whatever is around it](../../cli/src/Models/PathPattern/CompileSpec.hs#L3526)
- [the side with a join of its own is one walk, whatever is before the join](../../cli/src/Models/PathPattern/CompileSpec.hs#L3562)
- [is the same for a path and its reverse](../../cli/src/Models/PathPattern/CompileSpec.hs#L3585)
- [is the hand rule, with every way to read the unions written out](../../cli/src/Models/PathPattern/CompileSpec.hs#L3592)
- [refuses a meeting point in a side of a union, and one deep in a copied conjunct](../../cli/src/Models/PathPattern/CompileSpec.hs#L3610)
- [refuses a join that a neighbouring conjunct brings several walks to](../../cli/src/Models/PathPattern/CompileSpec.hs#L3617)
- [looks at where the walks are, not at how the conjunct is written](../../cli/src/Models/PathPattern/CompileSpec.hs#L3667)
- [reads a \| union as one step inside a conjunct too](../../cli/src/Models/PathPattern/CompileSpec.hs#L3678)
- [refuses a \| of two joined sides before walks that an @N holds, though nothing is copied](../../cli/src/Models/PathPattern/CompileSpec.hs#L3698)
- [the results that made the rule: an @ on one walk that is no no-op](../../cli/src/Models/PathPattern/CompileSpec.hs#L3723)
- [no alternative of a path that is run has a join in two copies with a fork at one](../../cli/src/Models/PathPattern/CompileSpec.hs#L3750)
- [an @ that is warned about does nothing: without it the path compiles the same](../../cli/src/Models/PathPattern/CompileSpec.hs#L3807)
- [does bounded work, however much the path would compile to](../../cli/src/Models/PathPattern/CompileSpec.hs#L3852)

**compile every side**

- [routes that pick different sides share nothing of them](../../cli/src/Models/PathPattern/CompileSpec.hs#L4429)
- [routes that pick the same side share its joins: n sides, at most n nodes](../../cli/src/Models/PathPattern/CompileSpec.hs#L4442)
- [a union written as a side is its sides, and %never is no side](../../cli/src/Models/PathPattern/CompileSpec.hs#L4462)
- [p \| p is p where p has no join of its chain, or one route goes through](../../cli/src/Models/PathPattern/CompileSpec.hs#L4474)
- [the review's examples give one result in every order and grouping of their sides](../../cli/src/Models/PathPattern/CompileSpec.hs#L4561)
- [the order and the grouping of sides never matter](../../cli/src/Models/PathPattern/CompileSpec.hs#L4592)

</details>

<details><summary>cli/src/Models/PathPattern/LawsSpec.hs: 58 of 58</summary>


**law side twice**

- [p \| p finds what p finds where nothing copies the union](../../cli/src/Models/PathPattern/LawsSpec.hs#L922)
- [also where a join in its side cuts the union off from a fork outside](../../cli/src/Models/PathPattern/LawsSpec.hs#L929)
- [not where a fork stands in its stretch](../../cli/src/Models/PathPattern/LawsSpec.hs#L954)
- [nor where a join in a side of another union is taken to end the stretch](../../cli/src/Models/PathPattern/LawsSpec.hs#L967)
- [nor where a product copies the conjunct the union stands in](../../cli/src/Models/PathPattern/LawsSpec.hs#L983)
- [nor where a union with an & in a side is not taken for a fork](../../cli/src/Models/PathPattern/LawsSpec.hs#L993)
- [p ++ p compiles to what p compiles to, in every context](../../cli/src/Models/PathPattern/LawsSpec.hs#L1000)

**law empty side**

- [p ++ %never, %never ++ p, p \| %never and %never \| p compile to what p compiles to](../../cli/src/Models/PathPattern/LawsSpec.hs#L1021)
- [a side that is not empty is another matter: p ++ q does not compile to p](../../cli/src/Models/PathPattern/LawsSpec.hs#L1037)
- [the example of the document: (a \| b \| %never)/(c & d)](../../cli/src/Models/PathPattern/LawsSpec.hs#L1043)
- [as a step, %never makes its walk fail](../../cli/src/Models/PathPattern/LawsSpec.hs#L1053)

**law wild**

- [a path with \* finds what it finds with the \| of the labels of the graph](../../cli/src/Models/PathPattern/LawsSpec.hs#L1106)
- [and not what it finds with their ++](../../cli/src/Models/PathPattern/LawsSpec.hs#L1110)
- [4.9: a \| b finds what the regex of the two finds, in every context](../../cli/src/Models/PathPattern/LawsSpec.hs#L1118)
- [and a ++ b does not](../../cli/src/Models/PathPattern/LawsSpec.hs#L1128)

**law product**

- [across steps and \| unions whose sides have no join, & or ++](../../cli/src/Models/PathPattern/LawsSpec.hs#L1492)
- [the examples of the document](../../cli/src/Models/PathPattern/LawsSpec.hs#L1496)
- [not with a join in a side](../../cli/src/Models/PathPattern/LawsSpec.hs#L1504)
- [not with an & in a side](../../cli/src/Models/PathPattern/LawsSpec.hs#L1512)
- [not with a ++ in a side](../../cli/src/Models/PathPattern/LawsSpec.hs#L1538)
- [not for a conjunct that forks without a join, which is multiplied out first](../../cli/src/Models/PathPattern/LawsSpec.hs#L1549)
- [not across a ++, which is chosen before](../../cli/src/Models/PathPattern/LawsSpec.hs#L1574)
- [not with a join between the groups, at which the walks meet](../../cli/src/Models/PathPattern/LawsSpec.hs#L1580)
- [for a conjunct that forks in a side of a union, with its join in that side](../../cli/src/Models/PathPattern/LawsSpec.hs#L1588)
- [not where the join is in another side of the union than the fork](../../cli/src/Models/PathPattern/LawsSpec.hs#L1603)
- [nor where the fork stands next to a union with a join in every side](../../cli/src/Models/PathPattern/LawsSpec.hs#L1649)
- [which forks need a join, and which joins hold a fork together](../../cli/src/Models/PathPattern/LawsSpec.hs#L1679)

**law left distribution**

- [where A and B have no join of their chain, and C none and no ++](../../cli/src/Models/PathPattern/LawsSpec.hs#L1954)
- [not where A has a join and C forks](../../cli/src/Models/PathPattern/LawsSpec.hs#L1959)
- [not where C has a join of its chain](../../cli/src/Models/PathPattern/LawsSpec.hs#L1969)
- [not where C has a ++](../../cli/src/Models/PathPattern/LawsSpec.hs#L1988)

**law right distribution**

- [where R has no join of its chain and no ++, and P and Q no join if R has an &](../../cli/src/Models/PathPattern/LawsSpec.hs#L1998)
- [not where R has a join of its chain, at its end or earlier](../../cli/src/Models/PathPattern/LawsSpec.hs#L2006)
- [not where R has a ++](../../cli/src/Models/PathPattern/LawsSpec.hs#L2025)
- [not where R has an & and P a join of its chain](../../cli/src/Models/PathPattern/LawsSpec.hs#L2032)

**law unions and sequencing**

- [a ++ union distributes over / both ways, in every context](../../cli/src/Models/PathPattern/LawsSpec.hs#L2122)
- [a \| union does not](../../cli/src/Models/PathPattern/LawsSpec.hs#L2132)
- [a union that nothing copies finds the same written \| or ++](../../cli/src/Models/PathPattern/LawsSpec.hs#L2141)
- [not where a fork stands in its stretch](../../cli/src/Models/PathPattern/LawsSpec.hs#L2163)
- [nor where a product copies the conjunct the union stands in](../../cli/src/Models/PathPattern/LawsSpec.hs#L2167)
- [nor where a join in a side of another union is taken to end the stretch](../../cli/src/Models/PathPattern/LawsSpec.hs#L2179)
- [nor where a union with an & in a side is not taken for a fork](../../cli/src/Models/PathPattern/LawsSpec.hs#L2185)

**law conjunct twice**

- [sealed, q & q finds what q finds in every context, where both are run](../../cli/src/Models/PathPattern/LawsSpec.hs#L2285)
- [no pair is known to differ for a q that is not relative, nor where one path is refused](../../cli/src/Models/PathPattern/LawsSpec.hs#L2292)
- [a whole query is sealed: ls (q & q) finds what ls q finds, for every q](../../cli/src/Models/PathPattern/LawsSpec.hs#L2309)
- [sealed, a q that is not relative means something else](../../cli/src/Models/PathPattern/LawsSpec.hs#L2313)
- [not without the seal, next to a group](../../cli/src/Models/PathPattern/LawsSpec.hs#L2319)

**law relative**

- [ls P finds what ls @/P finds, for relative P with \~ and @N](../../cli/src/Models/PathPattern/LawsSpec.hs#L2406)
- [what is relative](../../cli/src/Models/PathPattern/LawsSpec.hs#L2420)
- [not for a path that is not relative](../../cli/src/Models/PathPattern/LawsSpec.hs#L2427)
- [nor for one that is relative only as written, before its \~ is applied](../../cli/src/Models/PathPattern/LawsSpec.hs#L2434)

**law sides and nodes**

- [in every alternative, however many routes take the sides](../../cli/src/Models/PathPattern/LawsSpec.hs#L2617)
- [the union is every way to give each continuation a side](../../cli/src/Models/PathPattern/LawsSpec.hs#L2628)
- [the examples of the document](../../cli/src/Models/PathPattern/LawsSpec.hs#L2633)
- [not for a join inside a conjunct of a group in the side](../../cli/src/Models/PathPattern/LawsSpec.hs#L2655)
- [nor over the copies of a conjunct that the union stands in](../../cli/src/Models/PathPattern/LawsSpec.hs#L2673)

**law order of alternatives**

- [is that of their smallest witnesses, whatever the order of the compiled patterns](../../cli/src/Models/PathPattern/LawsSpec.hs#L2704)
- [the alternative through a is first, though the pattern with b is](../../cli/src/Models/PathPattern/LawsSpec.hs#L2727)

</details>

<details><summary>cli/src/Models/PathPattern/MatchSpec.hs: 35 of 35</summary>


**reading once**

- [asks only for the labels that it doesn't have yet](../../cli/src/Models/PathPattern/MatchSpec.hs#L91)
- [has every label once it has the direction, but not the other direction](../../cli/src/Models/PathPattern/MatchSpec.hs#L94)
- [asks once whether a node is there](../../cli/src/Models/PathPattern/MatchSpec.hs#L97)
- [gives a node with all that was read of it](../../cli/src/Models/PathPattern/MatchSpec.hs#L100)

**match oracle**

- [named only while it runs](../../cli/src/Models/PathPattern/MatchSpec.hs#L116)

**pattern components**

- [agrees with a reference on the corpus](../../cli/src/Models/PathPattern/MatchSpec.hs#L233)
- [agrees with a reference on random patterns](../../cli/src/Models/PathPattern/MatchSpec.hs#L237)

**projections**

- [on the corpus](../../cli/src/Models/PathPattern/MatchSpec.hs#L337)
- [on random patterns](../../cli/src/Models/PathPattern/MatchSpec.hs#L347)

**matching candidates**

- [what loadPattern leaves gives the same matches as the whole graph](../../cli/src/Models/PathPattern/MatchSpec.hs#L367)

**last hops and targets**

- [last hops and targets are those of the walks](../../cli/src/Models/PathPattern/MatchSpec.hs#L382)

**step edges**

- [agrees with trying every edge, in the same order](../../cli/src/Models/PathPattern/MatchSpec.hs#L421)
- [finds nothing from a node that is absent](../../cli/src/Models/PathPattern/MatchSpec.hs#L426)

**matching is not quadratic**

- [patternComponents](../../cli/src/Models/PathPattern/MatchSpec.hs#L471)
- [loadPattern](../../cli/src/Models/PathPattern/MatchSpec.hs#L475)
- [matchPattern](../../cli/src/Models/PathPattern/MatchSpec.hs#L480)
- [patternComponents, variables numbered backwards](../../cli/src/Models/PathPattern/MatchSpec.hs#L484)
- [routeLastEdges, one component per route](../../cli/src/Models/PathPattern/MatchSpec.hs#L488)
- [targets, one component per route](../../cli/src/Models/PathPattern/MatchSpec.hs#L493)
- [the first routes of walks that meet at few nodes](../../cli/src/Models/PathPattern/MatchSpec.hs#L497)
- [the first routes when the others only branch off](../../cli/src/Models/PathPattern/MatchSpec.hs#L511)
- [the last hops and targets of walks up and down through a node](../../cli/src/Models/PathPattern/MatchSpec.hs#L525)
- [a literal step does not visit the other edges of its node](../../cli/src/Models/PathPattern/MatchSpec.hs#L534)

**repeated joins**

- [a walk that the other routes don't complete costs little, and is not kept](../../cli/src/Models/PathPattern/MatchSpec.hs#L585)

**match examples**

- [the last hops come in the order of the walks, also if a join spans a fixed node](../../cli/src/Models/PathPattern/MatchSpec.hs#L613)
- [a & a has k \* k witnesses stored as 2k partials](../../cli/src/Models/PathPattern/MatchSpec.hs#L618)
- [(a & a)/@ is one component](../../cli/src/Models/PathPattern/MatchSpec.hs#L625)
- [(\* & \*)/@ chooses labels independently](../../cli/src/Models/PathPattern/MatchSpec.hs#L632)
- [\*/@/(b & c) makes one label choice for the shared step](../../cli/src/Models/PathPattern/MatchSpec.hs#L637)
- [a route through a fixed node spans two components](../../cli/src/Models/PathPattern/MatchSpec.hs#L643)
- [x/(@ & a)/@ has final edges x and a, route 0 selecting x](../../cli/src/Models/PathPattern/MatchSpec.hs#L651)
- [x/(a & @)/@ selects a](../../cli/src/Models/PathPattern/MatchSpec.hs#L662)
- [components follow first appearance; witnesses are component-major](../../cli/src/Models/PathPattern/MatchSpec.hs#L669)
- [a missing fixed node does not match](../../cli/src/Models/PathPattern/MatchSpec.hs#L681)
- [orders alternatives by their smallest witness](../../cli/src/Models/PathPattern/MatchSpec.hs#L683)

</details>

<details><summary>cli/src/Models/PathPattern/ResiduateSpec.hs: 128 of 129</summary>


**alternative resolves**

- [unless a node of another route than the first is missing](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L78)
- [if any of its matches has all of its nodes](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L85)

**residuation properties**

- [named only while it runs](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L95)

**missing labels act as fresh labels**

- [missing labels act as a fresh label over the corpus](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L148)

**residuation coverage**

- [the corpus exercises creating, asking and doing nothing](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L188)

**walk examples**

- [mk a & a/@2 creates only 0 -a-\> 2](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L319)
- [mk a/\~a creates only 0 -a-\> new1: it is still going left to right](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L321)
- [mk a/a stays a chain of two](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L323)
- [mk a & a is one edge](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L325)
- [mk a/b & a/c shares the a node](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L327)
- [mk a/b & a/@2/c puts b and c under node 2](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L330)
- [mk a/\~a/b puts b under the current node](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L333)
- [mk a/\~a & b/\~b & c/\~c creates three edges](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L335)
- [mk a/b with an a edge puts b under its node](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L338)
- [a reverse step into a written node has no choice: mk \~a/@2](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L340)
- [an edge to an excluded node does not count: mk a/!{@1}](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L344)
- [unions are tried on their own: mk a + b asks](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L347)
- [mk a/\~a + (zz & a/\~a) creates 0 -a-\> new1, either way round](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L349)
- [two new nodes are not one: mk (a & b) + ((a & b)/@ & c) asks](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L352)
- [a possibility is listed once, also with one much like it between its two walks](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L360)
- [mk (a & a/@3)/\~x/(a + b) with 0 -x-\> 3 creates 0 -a-\> 3](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L366)
- [mk (a ++ b) & (b/c & b/@2/c) creates 0 -b-\> 2 and c under 2](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L369)
- [an unsatisfiable test cannot be constructed](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L372)
- [mk a/b/@2 & c/b/@2 creates two nodes](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L375)
- [mk (a & c)/@/b/@2 creates one](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L379)
- [with 1 -b-\> 2, mk a/b/@2 creates 0 -a-\> new1 -b-\> 2](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L382)
- [write a/@1/b/@2 for node 1](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L385)
- [mk (a/b & b)/@2 creates the three edges](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L388)
- [mk (\~b/b & \~a/b)/@ creates two sources](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L391)
- [mk a/b with two a edges lists both](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L396)
- [does nothing once one of them has b, and mk a/b/c lists two](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L398)
- [two a steps with different tests could follow each other's edge: mk a/!{@1}/b & a/c is refused](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L403)
- [a side with such a shape refuses the path, though another could be built: mk (c ++ b) & \~b](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L412)
- [the current node is the same written by its id: mk (a & b)/@ & @0/a](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L415)
- [mk a/@2/x & a/@3/y & a/z puts z under 2 or under 3](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L419)
- [mk (a \| a/@2)/(a & b) lists two](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L424)
- [mk a/b & c/\~c with 0 -a-\> 0 and 0 -a-\> 4 lists two](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L426)
- [mk (a & \~a/a)/@ with 0 -a-\> 2](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L429)
- [each choice is walked on its own: mk a/b & a/b/c lists two of four walks](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L434)
- [a join takes a node one of its steps could follow an edge to](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L437)
- [and asks when they could follow edges to different nodes](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L439)
- [with none it creates one node with an edge for each step](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L442)
- [a join and a step that could follow its edge: mk (a & b)/@ & a is refused](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L444)
- [not one that creates everything another creates and more](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L449)
- [equal ones count once: mk a + a/@](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L453)
- [one that creates nothing means the path resolves](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L455)
- [independent ends may already coincide](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L458)
- [every written node that does not exist is named: mk a/@7/b/@8 & c/@2](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L463)
- [also a node the path starts at: mk @7/x](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L465)
- [a node that is only excluded is no obstacle: mk a/!{@7}](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L467)
- [a side of a union that needs one is no possibility; the others are](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L469)
- [a path that resolves does nothing, whatever another side writes](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L475)
- [nor is the node it stands on created](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L477)
- [mk a & b/\~b/a/@2 creates all three: the first a is one step along, the edge is created three along](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L483)
- [the other way round the step follows: mk x/\~x/a & a/@2](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L486)
- [whichever route is written first: mk a/@2 & x/\~x/a](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L488)
- [the distance is counted along the route, also past a written node](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L490)
- [mk a/(b & \~a/a/@2) creates a node for a and puts b under it](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L494)
- [a join is as far as the furthest of its steps: mk (x/y & a)/@ & a/@2](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L497)
- [the join's w and a lone w could follow each other's edge: mk (x/y/z & w)/@ & w is refused](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L502)
- [not an edge created further along the same route: mk a/\~a/a/@2](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L506)
- [nor one into a node that is placed from where the step goes: mk (a/x & a)/!{@5}](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L509)
- [a step back does not follow an edge created further along: mk a/@2 & (a & b)/!{@0} & \~b & c/@0/\~b/@3](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L515)
- [on a path of three long routes over a graph with loops](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L521)
- [an edge another step finds does not make that step one of its creators](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L539)
- [steps that could follow each other's edges in a circle are refused](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L547)
- [whatever the graph holds, and with a step beside them](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L561)
- [mk \* & a creates only 0 -a-\> new1](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L567)
- [mk a/\~\* creates only a](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L569)
- [mk a & b & \*/c asks: c under the new a node or the new b node](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L571)
- [mk c & \*/b with 0 -a-\> 1 asks](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L576)
- [mk \*/b & c/\~c with 0 -a-\> 2 asks](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L581)
- [a regex step walks back along a created edge: mk a/\~regex with b given](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L583)
- [mk a/c/@ & \*/c/@ with b given creates only the a route](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L586)
- [a step that has to create one needs a label: mk \*](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L589)
- [also between two written nodes: mk \*/@2/\~b/@0 does not go along the b edge created after it](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L591)
- [but along one created at its own distance, whichever is written first](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L595)
- [a \* is not one of several steps into an unnamed node: mk (\~\* & b)/@ is refused](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L599)
- [mk a/\*/@5 with 0 -a-\> 2 and 6 -x-\> 5 needs a label for 2 -\*-\> 5](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L607)
- [the label error names the step that needs a label](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L616)
- [a wildcard edge needs a label from the chooser](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L618)
- [an unrelated existing label is not reused](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L620)
- [an existing wildcard edge satisfies the pattern](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L623)
- [an alternative lacking a label is an error, not dropped: mk a + \*](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L626)
- [whichever alternative comes first: mk \* + a](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L628)
- [a regex alternative lacking a label is an error: mk a + regex](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L630)
- [a path that already resolves is a no-op: mk a + \*](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L635)
- [but a refused path is refused also when it resolves: mk b + \*/\*](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L640)
- [a label-needing superset of another possibility is not needed: mk a + a/\*](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L643)
- [an existing edge for \* avoids the label: mk \* & a](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L646)
- [the error lists every possibility: mk c/d + c/e + \*](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L649)
- [a plain wildcard lists only its own possibility: mk a/\*](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L653)
- [an equally good label-free possibility is not taken: mk a/\* + \*/b](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L656)
- [a missing label equals no literal: mk "\\0MWild" + \*](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L660)
- [chooser-supplied labels are unaffected: mk a + \*](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L664)
- [a chooser's label is used](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L676)
- [leaves what mk p/q alone leaves: mk a then mk a/b/\~b/c](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L682)
- [but not cut just before @N: mk a then mk a/@2/(a & b) leaves an extra edge](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L690)
- [nor when the first command adds an edge beside one that a step of its own follows](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L696)
- [nor when a \* finds the edges that the first command created](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L703)
- [at the same pace the rest of the path creates no edge that a step of the prefix follows](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L709)
- [a variable without a bound vertex is an internal error](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L716)

**labels that are nodes**

- [uses the plain label that there is](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L730)
- [creates the plain label if the text finds none](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L732)
- [prefers the one label that isn't plain](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L734)
- [doesn't choose from several that aren't plain](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L736)
- [follows an edge with any label that the text finds](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L739)
- [doesn't follow an edge with another label](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L743)
- [needs no label for an edge that is there](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L745)
- [asks which edge to follow when twins lead to two nodes](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L748)

**design examples**

- […: mk …](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L904)
- [a refused path is refused whatever the graph holds](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L910)
- [there are 65 built and 33 refused](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L915)

**select matches reference**

- [over the corpus, with every chooser used on it](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L1070)
- [on random paths and graphs](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L1108)

**repairs limit**

- [at the limit the possibilities are those without one](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L1185)
- [one under it is an error](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L1190)
- [walks that are not listed count](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L1193)
- [a step with one edge to follow is one walk, however many there are](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L1199)
- [nothing is done twice: a path with one walk passes a limit of one](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L1207)
- [a refused path is refused whatever the limit](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L1218)
- [nor do steps back along created edges multiply them](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L1223)
- [stops a path with more walks at once](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L1232)
- [allows one with fewer](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L1237)
- [no limit allows the first](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L1242)
- [with more walks than the default](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L1249)
- [with a limit of one](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L1261)
- [on random paths and graphs](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L1267)

</details>

<details><summary>cli/src/Models/PathPattern/Suggest.hs: 17 of 17</summary>


**suggest path**

- [writes the node a step took: mk a/b with two a children](../../cli/src/Models/PathPattern/Suggest.hs#L424)
- [walks each line within the command's limit](../../cli/src/Models/PathPattern/Suggest.hs#L427)
- [keeps the alternative: mk a + b](../../cli/src/Models/PathPattern/Suggest.hs#L438)
- [keeps the alternative of an expanded %targets](../../cli/src/Models/PathPattern/Suggest.hs#L441)
- [keeps an @ alternative: mk (a & b)/(@ + c)](../../cli/src/Models/PathPattern/Suggest.hs#L446)
- [writes a node this command creates: mk a/@2/x & a/@3/y & a/z](../../cli/src/Models/PathPattern/Suggest.hs#L449)
- [excludes the other nodes for the created one: mk c & \*/b](../../cli/src/Models/PathPattern/Suggest.hs#L456)
- [writes a join once for each step into it: mk (a & c)/@](../../cli/src/Models/PathPattern/Suggest.hs#L462)
- [has no line where the other node is a created one: mk a & b & \*/c](../../cli/src/Models/PathPattern/Suggest.hs#L467)
- [has no line where copies of a step went different ways: mk a/(b & c)](../../cli/src/Models/PathPattern/Suggest.hs#L471)
- [writes the same lines whatever order the sides are written in: mk (x & y)/(a/@ \| a \| b)](../../cli/src/Models/PathPattern/Suggest.hs#L474)
- [shows no line that no command runs: mk a/!{@2} & (l/a/(c & d) & b)/(e & f)](../../cli/src/Models/PathPattern/Suggest.hs#L478)
- [shows no line that would create something else: mk (a & b)/(@ + a)](../../cli/src/Models/PathPattern/Suggest.hs#L487)
- [chooses among many written + without enumerating them](../../cli/src/Models/PathPattern/Suggest.hs#L494)
- [every line over the corpus creates exactly its possibility](../../cli/src/Models/PathPattern/Suggest.hs#L504)

**render surface path**

- [parses back](../../cli/src/Models/PathPattern/Suggest.hs#L564)
- [named only while it runs](../../cli/src/Models/PathPattern/Suggest.hs#L571)

</details>

<details><summary>cli/src/Models/PathPattern/SuggestSpec.hs: 5 of 5</summary>

- [where an alternative has several of the possibilities](../../cli/src/Models/PathPattern/SuggestSpec.hs#L73)
- [where a union is copied into conjuncts](../../cli/src/Models/PathPattern/SuggestSpec.hs#L77)
- [where a step is copied and its copies go the same way](../../cli/src/Models/PathPattern/SuggestSpec.hs#L79)
- [on random ambiguous paths and graphs](../../cli/src/Models/PathPattern/SuggestSpec.hs#L83)
- [most listed possibilities of random paths get a line](../../cli/src/Models/PathPattern/SuggestSpec.hs#L97)

</details>

<details><summary>cli/src/Models/PathPattern/WalkSpec.hs: 36 of 36</summary>


**walk laws**

- [hold on random paths and graphs that mk builds](../../cli/src/Models/PathPattern/WalkSpec.hs#L242)
- [hold on paths built so that steps follow edges of other routes](../../cli/src/Models/PathPattern/WalkSpec.hs#L246)
- [hold on paths that write no label twice](../../cli/src/Models/PathPattern/WalkSpec.hs#L249)
- [a conjunct that shares no label and no node with the rest changes nothing](../../cli/src/Models/PathPattern/WalkSpec.hs#L252)
- [a path that mk builds is still one with the sides of & and of unions swapped](../../cli/src/Models/PathPattern/WalkSpec.hs#L263)
- [the generators give paths that mk builds often enough to mean something](../../cli/src/Models/PathPattern/WalkSpec.hs#L272)

**walk staging**

- [leaves what mk p/q alone leaves, where no label is written twice, but for the exception](../../cli/src/Models/PathPattern/WalkSpec.hs#L439)
- [is tried on cuts of every kind](../../cli/src/Models/PathPattern/WalkSpec.hs#L444)
- [with no union: 1 -x-\> 1, 1 -x-\> 5 and (x & @)/i/(l & @)/@/b](../../cli/src/Models/PathPattern/WalkSpec.hs#L472)
- [on a graph with no edges: ((a \| !{@2}) & @)/i/(l & @)/@/b](../../cli/src/Models/PathPattern/WalkSpec.hs#L474)
- [the same with ((a \| @) & @)](../../cli/src/Models/PathPattern/WalkSpec.hs#L476)
- [the same with ++](../../cli/src/Models/PathPattern/WalkSpec.hs#L478)
- [from the generator, seed 6170797, shrunk](../../cli/src/Models/PathPattern/WalkSpec.hs#L480)
- [the case the property first failed on](../../cli/src/Models/PathPattern/WalkSpec.hs#L482)

**walk families**

- [nothing follows: every route creates its own three edges](../../cli/src/Models/PathPattern/WalkSpec.hs#L693)
- [a later step follows the edge another route creates nearer its start](../../cli/src/Models/PathPattern/WalkSpec.hs#L695)
- [a regex step comes after a literal step at its own distance](../../cli/src/Models/PathPattern/WalkSpec.hs#L698)
- [several such pairs are several regex steps: refused](../../cli/src/Models/PathPattern/WalkSpec.hs#L701)
- [a ring, two joins that could follow each other's edge, is refused](../../cli/src/Models/PathPattern/WalkSpec.hs#L703)
- [the relay: no first step sees the loop created two steps further along](../../cli/src/Models/PathPattern/WalkSpec.hs#L705)
- [the relay at the same pace: each first step follows the loop the next route creates](../../cli/src/Models/PathPattern/WalkSpec.hs#L708)
- [the result does not depend on the order of the routes](../../cli/src/Models/PathPattern/WalkSpec.hs#L711)
- [on random routes: any order of the routes gives the same](../../cli/src/Models/PathPattern/WalkSpec.hs#L717)
- [and a path that is refused is refused in any order, by the same bans](../../cli/src/Models/PathPattern/WalkSpec.hs#L724)

**walk cost counted**

- [a construction has no more batches of operations than operations](../../cli/src/Models/PathPattern/WalkSpec.hs#L802)
- [counts no case past 300 walks, also one that resolves](../../cli/src/Models/PathPattern/WalkSpec.hs#L822)
- [limits allocation only while the action runs, however it ends](../../cli/src/Models/PathPattern/WalkSpec.hs#L831)
- [one walk where steps follow edges created nearer the start](../../cli/src/Models/PathPattern/WalkSpec.hs#L838)
- [the relay takes three batches at every length](../../cli/src/Models/PathPattern/WalkSpec.hs#L841)
- [the batches do not grow with the number of routes](../../cli/src/Models/PathPattern/WalkSpec.hs#L846)
- [the relay at the same pace has a batch for each distance, and a few](../../cli/src/Models/PathPattern/WalkSpec.hs#L849)
- [steps with two edges to follow multiply the walks once](../../cli/src/Models/PathPattern/WalkSpec.hs#L851)

**walk cost**

- [nothing follows: about linearly](../../cli/src/Models/PathPattern/WalkSpec.hs#L864)
- [steps follow edges created nearer the start: at most quadratically](../../cli/src/Models/PathPattern/WalkSpec.hs#L865)
- [the relay: at most quadratically](../../cli/src/Models/PathPattern/WalkSpec.hs#L866)
- [the relay at the same pace: at most quadratically](../../cli/src/Models/PathPattern/WalkSpec.hs#L867)

</details>

<details><summary>cli/src/Models/PathPatternSpec.hs: 10 of 10</summary>

- [unions exclusions](../../cli/src/Models/PathPatternSpec.hs#L13)
- [keeps an exact node that is not excluded](../../cli/src/Models/PathPatternSpec.hs#L15)
- [rejects an exact node that is excluded](../../cli/src/Models/PathPatternSpec.hs#L17)
- [rejects two different exact nodes](../../cli/src/Models/PathPatternSpec.hs#L19)
- [numbers variables and edges by first appearance](../../cli/src/Models/PathPatternSpec.hs#L23)
- [is idempotent](../../cli/src/Models/PathPatternSpec.hs#L36)
- [prints incoming wildcards with their helper](../../cli/src/Models/PathPatternSpec.hs#L45)
- [parenthesizes exclusions of large NIDs](../../cli/src/Models/PathPatternSpec.hs#L48)
- [prints mixed small and large exclusions as NIDs](../../cli/src/Models/PathPatternSpec.hs#L51)
- [prints the canonical form](../../cli/src/Models/PathPatternSpec.hs#L54)

</details>

<details><summary>cli/src/MyPrelude/CollectionsSpec.hs: 6 of 6</summary>


**all pairs**

- [returns an empty list for an empty list](../../cli/src/MyPrelude/CollectionsSpec.hs#L8)
- [returns an empty list for a singleton list](../../cli/src/MyPrelude/CollectionsSpec.hs#L10)
- [returns all pairs](../../cli/src/MyPrelude/CollectionsSpec.hs#L12)

**all any order pairs**

- [returns an empty list for an empty list](../../cli/src/MyPrelude/CollectionsSpec.hs#L18)
- [returns an empty list for a singleton list](../../cli/src/MyPrelude/CollectionsSpec.hs#L20)
- [returns all pairs](../../cli/src/MyPrelude/CollectionsSpec.hs#L22)

</details>

<details><summary>cli/src/MyPrelude/Regex.hs: 4 of 4</summary>

- [takes $ for the very end of the text, also when a newline ends it](../../cli/src/MyPrelude/Regex.hs#L104)
- [takes ^ for the start of the text only](../../cli/src/MyPrelude/Regex.hs#L109)
- [takes a newline in the middle of the text for no end](../../cli/src/MyPrelude/Regex.hs#L112)
- [compiles one pattern to one regex, shown as it is written](../../cli/src/MyPrelude/Regex.hs#L115)

</details>

<details><summary>cli/src/MyPrelude/Time.hs: 1 of 1</summary>

- [… seconds -\> …](../../cli/src/MyPrelude/Time.hs#L97)

</details>

<details><summary>cli/src/System/ControllingTerminal.hs: 1 of 1</summary>

- [has a terminal drop what is queued for it and what is written to it afterwards](../../cli/src/System/ControllingTerminal.hs#L111)

</details>

<details><summary>cli/src/System/Directory/CreationDate.hs: 1 of 1</summary>

- [tells when a file was created, but not of one that isn't there](../../cli/src/System/Directory/CreationDate.hs#L53)

</details>

<details><summary>cli/src/System/Directory/ExtendedAttributes.hs: 1 of 1</summary>

- [names the extended attributes of a file](../../cli/src/System/Directory/ExtendedAttributes.hs#L57)

</details>

<details><summary>cli/src/System/Directory/LocalDisk.hs: 1 of 1</summary>

- [tells a local disk from what is none](../../cli/src/System/Directory/LocalDisk.hs#L45)

</details>

<details><summary>cli/src/System/FileCoordination.hs: 24 of 24</summary>


**peek NS error**

- [describes a file error of Cocoa as the SDK documents it](../../cli/src/System/FileCoordination.hs#L429)
- [describes any other error as the error describes itself](../../cli/src/System/FileCoordination.hs#L438)
- [gives texts that outlive the error](../../cli/src/System/FileCoordination.hs#L442)

**coordinated path kept**

- [after reading](../../cli/src/System/FileCoordination.hs#L474)
- [after writing](../../cli/src/System/FileCoordination.hs#L477)
- [after accessing several files](../../cli/src/System/FileCoordination.hs#L480)

**coordination frees autoreleased**

- [after reading](../../cli/src/System/FileCoordination.hs#L510)
- [after writing](../../cli/src/System/FileCoordination.hs#L514)
- [after accessing several files, by the whole and by each access](../../cli/src/System/FileCoordination.hs#L518)
- [after each access of several files, in a thread of its own](../../cli/src/System/FileCoordination.hs#L538)
- [after many reads in one thread](../../cli/src/System/FileCoordination.hs#L561)

**coordination error**

- [of reading](../../cli/src/System/FileCoordination.hs#L600)
- [of writing](../../cli/src/System/FileCoordination.hs#L602)
- [of preparing to access several files](../../cli/src/System/FileCoordination.hs#L604)
- [of each of many calls in a row](../../cli/src/System/FileCoordination.hs#L616)
- [and is freed once it is thrown](../../cli/src/System/FileCoordination.hs#L621)
- [and leaves nothing behind when it is read: not what its description autoreleases](../../cli/src/System/FileCoordination.hs#L636)
- [of the second of two files, when the first is held](../../cli/src/System/FileCoordination.hs#L656)

**coordinated body throws**

- [passes on an exception thrown while reading](../../cli/src/System/FileCoordination.hs#L688)
- [passes on an exception thrown while writing](../../cli/src/System/FileCoordination.hs#L691)
- [passes on an error call](../../cli/src/System/FileCoordination.hs#L694)
- [passes on an exception thrown while accessing several files](../../cli/src/System/FileCoordination.hs#L697)
- [passes on an exception thrown in a reader of several files](../../cli/src/System/FileCoordination.hs#L708)
- [still returns the result of a body that doesn't throw](../../cli/src/System/FileCoordination.hs#L721)

</details>

<details><summary>cli/src/System/Flock.hs: 6 of 6</summary>

- [waits for a lock until it is free: … while it is held …](../../cli/src/System/Flock.hs#L132)
- [has no lock once it is closed, though there is a copy of the descriptor](../../cli/src/System/Flock.hs#L141)
- [says what flock failed with](../../cli/src/System/Flock.hs#L148)
- [is ended by an exception while exceptions are masked](../../cli/src/System/Flock.hs#L152)
- [is ended at once by an exception, whenever that comes](../../cli/src/System/Flock.hs#L161)
- [has the lock if it returns, and not if it is ended just as it gets it](../../cli/src/System/Flock.hs#L175)

</details>

<details><summary>cli/src/System/OneCapabilitySpec.hs: 1 of 1</summary>

- [runs Haskell code on one core at a time](../../cli/src/System/OneCapabilitySpec.hs#L25)

</details>

<details><summary>cli/src/Utils/Effectful.hs: 1 of 1</summary>

- [runInputConstM alwaysSame](../../cli/src/Utils/Effectful.hs#L67)

</details>

<details><summary>cli/src/Utils/Parsing/Problems.hs: 9 of 9</summary>

- [has none for a path that parses](../../cli/src/Utils/Parsing/Problems.hs#L76)
- [places an unexpected end of the text](../../cli/src/Utils/Parsing/Problems.hs#L78)
- [places an unexpected character](../../cli/src/Utils/Parsing/Problems.hs#L80)
- [gives the stretch of an incomplete id](../../cli/src/Utils/Parsing/Problems.hs#L84)
- [gives every problem it found](../../cli/src/Utils/Parsing/Problems.hs#L88)
- [gives the stretch of the second of mixed union operators](../../cli/src/Utils/Parsing/Problems.hs#L90)
- [counts characters, not columns, after a tab](../../cli/src/Utils/Parsing/Problems.hs#L92)
- [gives the stretch of a splice](../../cli/src/Utils/Parsing/Problems.hs#L98)
- [gives the stretch of a setting of %override](../../cli/src/Utils/Parsing/Problems.hs#L103)

</details>

<details><summary>cli/src/Utils/Parsing.hs: 7 of 7</summary>

- [pRegex shownAndParsedAgain](../../cli/src/Utils/Parsing.hs#L113)
- [command emptyStillRequiresSpace](../../cli/src/Utils/Parsing.hs#L119)
- [command eofTerminated](../../cli/src/Utils/Parsing.hs#L122)
- [command unterminated](../../cli/src/Utils/Parsing.hs#L125)
- [command incomplete](../../cli/src/Utils/Parsing.hs#L128)
- [command spaceTerminated](../../cli/src/Utils/Parsing.hs#L131)

**custom parse errors**

- [incomplete NID](../../cli/src/Utils/Parsing.hs#L139)

</details>

<details><summary>cli/src/Utils/Prettyprinter.hs: 1 of 1</summary>

- [….width-…](../../cli/src/Utils/Prettyprinter.hs#L49)

</details>

<details><summary>cli/src/Utils/PrintedCommand.hs: 3 of 3</summary>

- [quotes a word only if it needs that](../../cli/src/Utils/PrintedCommand.hs#L53)
- [gives a shell the same word, without a backtick or a line break](../../cli/src/Utils/PrintedCommand.hs#L56)
- [escapes a backtick in a label of a command for ge](../../cli/src/Utils/PrintedCommand.hs#L64)

</details>

<details><summary>cli/src/Utils/ProgramAtBuild.hs: 1 of 1</summary>

- [names the commit, and says whether sources differ from it](../../cli/src/Utils/ProgramAtBuild.hs#L67)

</details>

<details><summary>cli/src/Utils/Testing/GoldenSpec.hs: 3 of 3</summary>

- [simple-text](../../cli/src/Utils/Testing/GoldenSpec.hs#L12)
- [show-list](../../cli/src/Utils/Testing/GoldenSpec.hs#L13)
- [binary-data](../../cli/src/Utils/Testing/GoldenSpec.hs#L14)

</details>

<details><summary>cli/src/Utils/Testing.hs: 2 of 2</summary>

- [serializes](../../cli/src/Utils/Testing.hs#L43)
- [deserializes](../../cli/src/Utils/Testing.hs#L44)

</details>

<details><summary>cli/src/Wasm/Api.hs: 14 of 14</summary>


**utf16**

- [counts one unit for a character in the Basic Multilingual Plane](../../cli/src/Wasm/Api.hs#L124)
- [counts two units for a character outside it](../../cli/src/Wasm/Api.hs#L126)
- [converts an offset after an emoji](../../cli/src/Wasm/Api.hs#L128)
- [converts the length of a suffix with an emoji](../../cli/src/Wasm/Api.hs#L131)

**path problems**

- [has none for a path that parses](../../cli/src/Wasm/Api.hs#L137)
- [places a problem after an emoji in UTF-16 code units](../../cli/src/Wasm/Api.hs#L140)
- [gives the stretch of an unquoted emoji, both of its units](../../cli/src/Wasm/Api.hs#L144)

**completions**

- [replaces the word after an emoji, not counting it](../../cli/src/Wasm/Api.hs#L151)
- [replaces a quote, counting its emoji twice](../../cli/src/Wasm/Api.hs#L170)
- [replaces a plain word, counting its letter twice](../../cli/src/Wasm/Api.hs#L175)
- [gives text that parses once a candidate is taken](../../cli/src/Wasm/Api.hs#L182)

**json**

- [says a path parses](../../cli/src/Wasm/Api.hs#L190)
- [gives the problems of a path that does not parse](../../cli/src/Wasm/Api.hs#L192)
- [gives completions](../../cli/src/Wasm/Api.hs#L195)

</details>

<details><summary>cli/test/fuzz/fuzz.py: 1 of 1</summary>

- [fuzz.py](../../cli/test/fuzz/fuzz.py#L1)

</details>

<details><summary>cli/test/golden/ge/damaged: 126 of 127</summary>

- [fix damaged system node](../../cli/test/golden/ge/damaged/fix-damaged-system-node.golden#L1)
- [fix dry run](../../cli/test/golden/ge/damaged/fix-dry-run.golden#L1)
- [fix every kind](../../cli/test/golden/ge/damaged/fix-every-kind.golden#L1)
- [fix id in doubt](../../cli/test/golden/ge/damaged/fix-id-in-doubt.golden#L1)
- [fix missing origin](../../cli/test/golden/ge/damaged/fix-missing-origin.golden#L1)
- [fix missing system node](../../cli/test/golden/ge/damaged/fix-missing-system-node.golden#L1)
- [fix then edit](../../cli/test/golden/ge/damaged/fix-then-edit.golden#L1)
- [fix then rmnf kept file](../../cli/test/golden/ge/damaged/fix-then-rmnf-kept-file.golden#L1)
- [fix undamaged](../../cli/test/golden/ge/damaged/fix-undamaged.golden#L1)
- [fix unparsable empty](../../cli/test/golden/ge/damaged/fix-unparsable-empty.golden#L1)
- [fix unparsable origin](../../cli/test/golden/ge/damaged/fix-unparsable-origin.golden#L1)
- [fix unparsable system node](../../cli/test/golden/ge/damaged/fix-unparsable-system-node.golden#L1)
- [fsck every kind](../../cli/test/golden/ge/damaged/fsck-every-kind.golden#L1)
- [fsck stray data](../../cli/test/golden/ge/damaged/fsck-stray-data.golden#L1)
- [fsck then fix line](../../cli/test/golden/ge/damaged/fsck-then-fix-line.golden#L1)
- [fsck undamaged](../../cli/test/golden/ge/damaged/fsck-undamaged.golden#L1)
- [id mismatch at rmnf](../../cli/test/golden/ge/damaged/id-mismatch-at-rmnf.golden#L1)
- [id mismatch at](../../cli/test/golden/ge/damaged/id-mismatch-at.golden#L1)
- [id mismatch fix](../../cli/test/golden/ge/damaged/id-mismatch-fix.golden#L1)
- [id mismatch ls](../../cli/test/golden/ge/damaged/id-mismatch-ls.golden#L1)
- [id mismatch mg](../../cli/test/golden/ge/damaged/id-mismatch-mg.golden#L1)
- [id mismatch mk](../../cli/test/golden/ge/damaged/id-mismatch-mk.golden#L1)
- [id mismatch rmnf](../../cli/test/golden/ge/damaged/id-mismatch-rmnf.golden#L1)
- [id mismatch seq](../../cli/test/golden/ge/damaged/id-mismatch-seq.golden#L1)
- [missing file at](../../cli/test/golden/ge/damaged/missing-file-at.golden#L1)
- [missing file cp](../../cli/test/golden/ge/damaged/missing-file-cp.golden#L1)
- [missing file fsck fix](../../cli/test/golden/ge/damaged/missing-file-fsck-fix.golden#L1)
- [missing file ls](../../cli/test/golden/ge/damaged/missing-file-ls.golden#L1)
- [missing file mg](../../cli/test/golden/ge/damaged/missing-file-mg.golden#L1)
- [missing file mk](../../cli/test/golden/ge/damaged/missing-file-mk.golden#L1)
- [missing file rm union](../../cli/test/golden/ge/damaged/missing-file-rm-union.golden#L1)
- [missing file rm](../../cli/test/golden/ge/damaged/missing-file-rm.golden#L1)
- [missing file rmnf data](../../cli/test/golden/ge/damaged/missing-file-rmnf-data.golden#L1)
- [missing file rn](../../cli/test/golden/ge/damaged/missing-file-rn.golden#L1)
- [missing file tag](../../cli/test/golden/ge/damaged/missing-file-tag.golden#L1)
- [one decision garbage](../../cli/test/golden/ge/damaged/one-decision-garbage.golden#L1)
- [one decision lone record](../../cli/test/golden/ge/damaged/one-decision-lone-record.golden#L1)
- [one decision missing](../../cli/test/golden/ge/damaged/one-decision-missing.golden#L1)
- [one decision undamaged](../../cli/test/golden/ge/damaged/one-decision-undamaged.golden#L1)
- [one shot at partly](../../cli/test/golden/ge/damaged/one-shot-at-partly.golden#L1)
- [one shot cd then rmnf garbage](../../cli/test/golden/ge/damaged/one-shot-cd-then-rmnf-garbage.golden#L1)
- [one shot decision at ls lone record](../../cli/test/golden/ge/damaged/one-shot-decision-at-ls-lone-record.golden#L1)
- [one shot decision at rmnf garbage](../../cli/test/golden/ge/damaged/one-shot-decision-at-rmnf-garbage.golden#L1)
- [one shot decision at rmnf lone last hop](../../cli/test/golden/ge/damaged/one-shot-decision-at-rmnf-lone-last-hop.golden#L1)
- [one shot decision at rmnf lone record](../../cli/test/golden/ge/damaged/one-shot-decision-at-rmnf-lone-record.golden#L1)
- [one shot decision at rmnf missing](../../cli/test/golden/ge/damaged/one-shot-decision-at-rmnf-missing.golden#L1)
- [one shot decision mg first garbage](../../cli/test/golden/ge/damaged/one-shot-decision-mg-first-garbage.golden#L1)
- [one shot decision mg first missing](../../cli/test/golden/ge/damaged/one-shot-decision-mg-first-missing.golden#L1)
- [one shot decision mg second garbage](../../cli/test/golden/ge/damaged/one-shot-decision-mg-second-garbage.golden#L1)
- [one shot decision mg second missing](../../cli/test/golden/ge/damaged/one-shot-decision-mg-second-missing.golden#L1)
- [one shot decision mg targets garbage](../../cli/test/golden/ge/damaged/one-shot-decision-mg-targets-garbage.golden#L1)
- [one shot decision mg targets missing](../../cli/test/golden/ge/damaged/one-shot-decision-mg-targets-missing.golden#L1)
- [one shot decision rmnf targets garbage](../../cli/test/golden/ge/damaged/one-shot-decision-rmnf-targets-garbage.golden#L1)
- [one shot decision rmnf targets lone record](../../cli/test/golden/ge/damaged/one-shot-decision-rmnf-targets-lone-record.golden#L1)
- [one shot decision rmnf targets missing](../../cli/test/golden/ge/damaged/one-shot-decision-rmnf-targets-missing.golden#L1)
- [one shot fix in command damage read before](../../cli/test/golden/ge/damaged/one-shot-fix-in-command-damage-read-before.golden#L1)
- [one shot fix in command files read before](../../cli/test/golden/ge/damaged/one-shot-fix-in-command-files-read-before.golden#L1)
- [one shot fix not repaired](../../cli/test/golden/ge/damaged/one-shot-fix-not-repaired.golden#L1)
- [one shot fix then ls](../../cli/test/golden/ge/damaged/one-shot-fix-then-ls.golden#L1)
- [one shot fix unparsable origin](../../cli/test/golden/ge/damaged/one-shot-fix-unparsable-origin.golden#L1)
- [one shot fix](../../cli/test/golden/ge/damaged/one-shot-fix.golden#L1)
- [one shot fsck damage](../../cli/test/golden/ge/damaged/one-shot-fsck-damage.golden#L1)
- [one shot fsck missing origin](../../cli/test/golden/ge/damaged/one-shot-fsck-missing-origin.golden#L1)
- [one shot fsck then fix](../../cli/test/golden/ge/damaged/one-shot-fsck-then-fix.golden#L1)
- [one shot fsck then ls](../../cli/test/golden/ge/damaged/one-shot-fsck-then-ls.golden#L1)
- [one shot fsck undamaged](../../cli/test/golden/ge/damaged/one-shot-fsck-undamaged.golden#L1)
- [one shot fsck unparsable origin](../../cli/test/golden/ge/damaged/one-shot-fsck-unparsable-origin.golden#L1)
- [one shot id mismatch vi](../../cli/test/golden/ge/damaged/one-shot-id-mismatch-vi.golden#L1)
- [one shot legacy unparsable origin](../../cli/test/golden/ge/damaged/one-shot-legacy-unparsable-origin.golden#L1)
- [one shot loop vi](../../cli/test/golden/ge/damaged/one-shot-loop-vi.golden#L1)
- [one shot ls missing origin](../../cli/test/golden/ge/damaged/one-shot-ls-missing-origin.golden#L1)
- [one shot ls then fix](../../cli/test/golden/ge/damaged/one-shot-ls-then-fix.golden#L1)
- [one shot ls warning](../../cli/test/golden/ge/damaged/one-shot-ls-warning.golden#L1)
- [one shot mk example](../../cli/test/golden/ge/damaged/one-shot-mk-example.golden#L1)
- [one shot opening outside decision](../../cli/test/golden/ge/damaged/one-shot-opening-outside-decision.golden#L1)
- [one shot rm refused](../../cli/test/golden/ge/damaged/one-shot-rm-refused.golden#L1)
- [one shot rmnf data refused](../../cli/test/golden/ge/damaged/one-shot-rmnf-data-refused.golden#L1)
- [one shot rmnf origin](../../cli/test/golden/ge/damaged/one-shot-rmnf-origin.golden#L1)
- [one shot seq at refused once](../../cli/test/golden/ge/damaged/one-shot-seq-at-refused-once.golden#L1)
- [one shot seq partly](../../cli/test/golden/ge/damaged/one-shot-seq-partly.golden#L1)
- [one shot seq refused once](../../cli/test/golden/ge/damaged/one-shot-seq-refused-once.golden#L1)
- [one shot seq warns once](../../cli/test/golden/ge/damaged/one-shot-seq-warns-once.golden#L1)
- [one shot startup creates system nodes](../../cli/test/golden/ge/damaged/one-shot-startup-creates-system-nodes.golden#L1)
- [one shot startup damage desc](../../cli/test/golden/ge/damaged/one-shot-startup-damage-desc.golden#L1)
- [one shot startup damage ls](../../cli/test/golden/ge/damaged/one-shot-startup-damage-ls.golden#L1)
- [one shot startup legacy graph](../../cli/test/golden/ge/damaged/one-shot-startup-legacy-graph.golden#L1)
- [one shot startup unparsable origin](../../cli/test/golden/ge/damaged/one-shot-startup-unparsable-origin.golden#L1)
- [one shot unparsable desc](../../cli/test/golden/ge/damaged/one-shot-unparsable-desc.golden#L1)
- [one shot unparsable ls](../../cli/test/golden/ge/damaged/one-shot-unparsable-ls.golden#L1)
- [one sided in fsck fix](../../cli/test/golden/ge/damaged/one-sided-in-fsck-fix.golden#L1)
- [one sided in ls](../../cli/test/golden/ge/damaged/one-sided-in-ls.golden#L1)
- [one sided in mg](../../cli/test/golden/ge/damaged/one-sided-in-mg.golden#L1)
- [one sided in mk example](../../cli/test/golden/ge/damaged/one-sided-in-mk-example.golden#L1)
- [one sided in mk](../../cli/test/golden/ge/damaged/one-sided-in-mk.golden#L1)
- [one sided in rm](../../cli/test/golden/ge/damaged/one-sided-in-rm.golden#L1)
- [one sided in tag](../../cli/test/golden/ge/damaged/one-sided-in-tag.golden#L1)
- [one sided out at rmnf](../../cli/test/golden/ge/damaged/one-sided-out-at-rmnf.golden#L1)
- [one sided out at](../../cli/test/golden/ge/damaged/one-sided-out-at.golden#L1)
- [one sided out fsck fix](../../cli/test/golden/ge/damaged/one-sided-out-fsck-fix.golden#L1)
- [one sided out ls](../../cli/test/golden/ge/damaged/one-sided-out-ls.golden#L1)
- [one sided out mg](../../cli/test/golden/ge/damaged/one-sided-out-mg.golden#L1)
- [one sided out mk](../../cli/test/golden/ge/damaged/one-sided-out-mk.golden#L1)
- [one sided out mv](../../cli/test/golden/ge/damaged/one-sided-out-mv.golden#L1)
- [one sided out rm](../../cli/test/golden/ge/damaged/one-sided-out-rm.golden#L1)
- [one sided out rmnf](../../cli/test/golden/ge/damaged/one-sided-out-rmnf.golden#L1)
- [one sided out rn](../../cli/test/golden/ge/damaged/one-sided-out-rn.golden#L1)
- [one sided out tag](../../cli/test/golden/ge/damaged/one-sided-out-tag.golden#L1)
- [one sided out unicode label](../../cli/test/golden/ge/damaged/one-sided-out-unicode-label.golden#L1)
- [several fix](../../cli/test/golden/ge/damaged/several-fix.golden#L1)
- [startup adds system edge](../../cli/test/golden/ge/damaged/startup-adds-system-edge.golden#L1)
- [startup creates system nodes](../../cli/test/golden/ge/damaged/startup-creates-system-nodes.golden#L1)
- [startup damage warning](../../cli/test/golden/ge/damaged/startup-damage-warning.golden#L1)
- [startup legacy graph](../../cli/test/golden/ge/damaged/startup-legacy-graph.golden#L1)
- [startup new graph](../../cli/test/golden/ge/damaged/startup-new-graph.golden#L1)
- [startup unparsable origin](../../cli/test/golden/ge/damaged/startup-unparsable-origin.golden#L1)
- [unparsable at vi](../../cli/test/golden/ge/damaged/unparsable-at-vi.golden#L1)
- [unparsable cd ls](../../cli/test/golden/ge/damaged/unparsable-cd-ls.golden#L1)
- [unparsable empty rmnf](../../cli/test/golden/ge/damaged/unparsable-empty-rmnf.golden#L1)
- [unparsable fsck](../../cli/test/golden/ge/damaged/unparsable-fsck.golden#L1)
- [unparsable ls](../../cli/test/golden/ge/damaged/unparsable-ls.golden#L1)
- [unparsable mg](../../cli/test/golden/ge/damaged/unparsable-mg.golden#L1)
- [unparsable mk elsewhere](../../cli/test/golden/ge/damaged/unparsable-mk-elsewhere.golden#L1)
- [unparsable rm](../../cli/test/golden/ge/damaged/unparsable-rm.golden#L1)
- [unparsable several rmnf](../../cli/test/golden/ge/damaged/unparsable-several-rmnf.golden#L1)
- [unparsable system node ls](../../cli/test/golden/ge/damaged/unparsable-system-node-ls.golden#L1)
- [vi undamaged](../../cli/test/golden/ge/damaged/vi-undamaged.golden#L1)

</details>

<details><summary>cli/test/golden/ge/data: 6 of 11</summary>

- [set data at](../../cli/test/golden/ge/data/set-data-at.golden#L1)
- [set data not single node](../../cli/test/golden/ge/data/set-data-not-single-node.golden#L1)
- [set data replaces](../../cli/test/golden/ge/data/set-data-replaces.golden#L1)
- [set data same node](../../cli/test/golden/ge/data/set-data-same-node.golden#L1)
- [set data](../../cli/test/golden/ge/data/set-data.golden#L1)
- [swap data not single node](../../cli/test/golden/ge/data/swap-data-not-single-node.golden#L1)

</details>

<details><summary>cli/test/golden/ge/directives: 25 of 27</summary>

- [all after start](../../cli/test/golden/ge/directives/all-after-start.golden#L1)
- [all ambiguous](../../cli/test/golden/ge/directives/all-ambiguous.golden#L1)
- [all nested](../../cli/test/golden/ge/directives/all-nested.golden#L1)
- [all note](../../cli/test/golden/ge/directives/all-note.golden#L1)
- [all tag](../../cli/test/golden/ge/directives/all-tag.golden#L1)
- [at last history](../../cli/test/golden/ge/directives/at-last-history.golden#L1)
- [at restores history](../../cli/test/golden/ge/directives/at-restores-history.golden#L1)
- [at targets per target](../../cli/test/golden/ge/directives/at-targets-per-target.golden#L1)
- [cd targets](../../cli/test/golden/ge/directives/cd-targets.golden#L1)
- [cl last](../../cli/test/golden/ge/directives/cl-last.golden#L1)
- [empty targets note](../../cli/test/golden/ge/directives/empty-targets-note.golden#L1)
- [mg targets](../../cli/test/golden/ge/directives/mg-targets.golden#L1)
- [mk from last](../../cli/test/golden/ge/directives/mk-from-last.golden#L1)
- [mk splice error](../../cli/test/golden/ge/directives/mk-splice-error.golden#L1)
- [mk tag targets](../../cli/test/golden/ge/directives/mk-tag-targets.golden#L1)
- [mk targets ambiguous](../../cli/test/golden/ge/directives/mk-targets-ambiguous.golden#L1)
- [mk targets shared](../../cli/test/golden/ge/directives/mk-targets-shared.golden#L1)
- [mk targets](../../cli/test/golden/ge/directives/mk-targets.golden#L1)
- [mv last](../../cli/test/golden/ge/directives/mv-last.golden#L1)
- [rm targets](../../cli/test/golden/ge/directives/rm-targets.golden#L1)
- [rmnf last](../../cli/test/golden/ge/directives/rmnf-last.golden#L1)
- [rn targets destination](../../cli/test/golden/ge/directives/rn-targets-destination.golden#L1)
- [seq expands in order](../../cli/test/golden/ge/directives/seq-expands-in-order.golden#L1)
- [tag history](../../cli/test/golden/ge/directives/tag-history.golden#L1)
- [targets many](../../cli/test/golden/ge/directives/targets-many.golden#L1)

</details>

<details><summary>cli/test/golden/ge: 3 of 3</summary>

- [hello world](../../cli/test/golden/ge/hello-world.golden#L1)
- [mg complex](../../cli/test/golden/ge/mg-complex.golden#L1)
- [mg](../../cli/test/golden/ge/mg.golden#L1)

</details>

<details><summary>cli/test/golden/ge/import: 1 of 1</summary>

- [import twice](../../cli/test/golden/ge/import/import-twice.golden#L1)

</details>

<details><summary>cli/test/golden/ge/mg: 10 of 16</summary>

- [data conflict](../../cli/test/golden/ge/mg/data-conflict.golden#L1)
- [directives](../../cli/test/golden/ge/mg/directives.golden#L1)
- [empty data](../../cli/test/golden/ge/mg/empty-data.golden#L1)
- [keep dataless](../../cli/test/golden/ge/mg/keep-dataless.golden#L1)
- [keep last](../../cli/test/golden/ge/mg/keep-last.golden#L1)
- [no data conflict](../../cli/test/golden/ge/mg/no-data-conflict.golden#L1)
- [origin survives](../../cli/test/golden/ge/mg/origin-survives.golden#L1)
- [same label data conflict](../../cli/test/golden/ge/mg/same-label-data-conflict.golden#L1)
- [same label](../../cli/test/golden/ge/mg/same-label.golden#L1)
- [several arguments several nodes](../../cli/test/golden/ge/mg/several-arguments-several-nodes.golden#L1)

</details>

<details><summary>cli/test/golden/ge/no-match: 7 of 7</summary>

- [at](../../cli/test/golden/ge/no-match/at.golden#L1)
- [cp](../../cli/test/golden/ge/no-match/cp.golden#L1)
- [mv](../../cli/test/golden/ge/no-match/mv.golden#L1)
- [neighbours](../../cli/test/golden/ge/no-match/neighbours.golden#L1)
- [rm](../../cli/test/golden/ge/no-match/rm.golden#L1)
- [seq](../../cli/test/golden/ge/no-match/seq.golden#L1)
- [success](../../cli/test/golden/ge/no-match/success.golden#L1)

</details>

<details><summary>cli/test/golden/ge/one-shot: 6 of 6</summary>

- [error](../../cli/test/golden/ge/one-shot/error.golden#L1)
- [parse error](../../cli/test/golden/ge/one-shot/parse-error.golden#L1)
- [seq stops at error](../../cli/test/golden/ge/one-shot/seq-stops-at-error.golden#L1)
- [success](../../cli/test/golden/ge/one-shot/success.golden#L1)
- [vi deleted current node](../../cli/test/golden/ge/one-shot/vi-deleted-current-node.golden#L1)
- [warning](../../cli/test/golden/ge/one-shot/warning.golden#L1)

</details>

<details><summary>cli/test/golden/ge/path: 123 of 129</summary>

- [already satisfied](../../cli/test/golden/ge/path/already-satisfied.golden#L1)
- [ambiguous construction](../../cli/test/golden/ge/path/ambiguous-construction.golden#L1)
- [at alternative current fixed](../../cli/test/golden/ge/path/at-alternative-current-fixed.golden#L1)
- [at alternative fixed tail](../../cli/test/golden/ge/path/at-alternative-fixed-tail.golden#L1)
- [at alternative right](../../cli/test/golden/ge/path/at-alternative-right.golden#L1)
- [chain scoped mk empty](../../cli/test/golden/ge/path/chain-scoped-mk-empty.golden#L1)
- [chain scoped mk no spelling](../../cli/test/golden/ge/path/chain-scoped-mk-no-spelling.golden#L1)
- [chain scoped mk noop](../../cli/test/golden/ge/path/chain-scoped-mk-noop.golden#L1)
- [chain scoped mk union repairs](../../cli/test/golden/ge/path/chain-scoped-mk-union-repairs.golden#L1)
- [chain scoped queries](../../cli/test/golden/ge/path/chain-scoped-queries.golden#L1)
- [chain scoped rm](../../cli/test/golden/ge/path/chain-scoped-rm.golden#L1)
- [clone all parents](../../cli/test/golden/ge/path/clone-all-parents.golden#L1)
- [clone long name](../../cli/test/golden/ge/path/clone-long-name.golden#L1)
- [clone missing destination](../../cli/test/golden/ge/path/clone-missing-destination.golden#L1)
- [clone several parents](../../cli/test/golden/ge/path/clone-several-parents.golden#L1)
- [clone zero edge first](../../cli/test/golden/ge/path/clone-zero-edge-first.golden#L1)
- [copied meeting point](../../cli/test/golden/ge/path/copied-meeting-point.golden#L1)
- [copy into folder](../../cli/test/golden/ge/path/copy-into-folder.golden#L1)
- [copy to prefix](../../cli/test/golden/ge/path/copy-to-prefix.golden#L1)
- [copy zero edge source](../../cli/test/golden/ge/path/copy-zero-edge-source.golden#L1)
- [describe keeps existing data](../../cli/test/golden/ge/path/describe-keeps-existing-data.golden#L1)
- [duplicate conjunction existing](../../cli/test/golden/ge/path/duplicate-conjunction-existing.golden#L1)
- [duplicate conjunction repair](../../cli/test/golden/ge/path/duplicate-conjunction-repair.golden#L1)
- [edge command errors](../../cli/test/golden/ge/path/edge-command-errors.golden#L1)
- [equivalent alternative repairs](../../cli/test/golden/ge/path/equivalent-alternative-repairs.golden#L1)
- [explicit shared prefix](../../cli/test/golden/ge/path/explicit-shared-prefix.golden#L1)
- [floating continuations](../../cli/test/golden/ge/path/floating-continuations.golden#L1)
- [independent construction](../../cli/test/golden/ge/path/independent-construction.golden#L1)
- [independent prefix](../../cli/test/golden/ge/path/independent-prefix.golden#L1)
- [join does nothing](../../cli/test/golden/ge/path/join-does-nothing.golden#L1)
- [joined construction](../../cli/test/golden/ge/path/joined-construction.golden#L1)
- [ls times](../../cli/test/golden/ge/path/ls-times.golden#L1)
- [mk cannot be constructed](../../cli/test/golden/ge/path/mk-cannot-be-constructed.golden#L1)
- [mk current node deleted](../../cli/test/golden/ge/path/mk-current-node-deleted.golden#L1)
- [mk left out side](../../cli/test/golden/ge/path/mk-left-out-side.golden#L1)
- [mk limit counts walks](../../cli/test/golden/ge/path/mk-limit-counts-walks.golden#L1)
- [mk max repairs is the commands](../../cli/test/golden/ge/path/mk-max-repairs-is-the-commands.golden#L1)
- [mk refusal as typed](../../cli/test/golden/ge/path/mk-refusal-as-typed.golden#L1)
- [mk refusal targets beside union](../../cli/test/golden/ge/path/mk-refusal-targets-beside-union.golden#L1)
- [mk refusal targets inner unions](../../cli/test/golden/ge/path/mk-refusal-targets-inner-unions.golden#L1)
- [mk refused shapes](../../cli/test/golden/ge/path/mk-refused-shapes.golden#L1)
- [move selected branch](../../cli/test/golden/ge/path/move-selected-branch.golden#L1)
- [move zero edge source](../../cli/test/golden/ge/path/move-zero-edge-source.golden#L1)
- [preview converges output](../../cli/test/golden/ge/path/preview-converges-output.golden#L1)
- [preview nonexistent node](../../cli/test/golden/ge/path/preview-nonexistent-node.golden#L1)
- [preview selected route](../../cli/test/golden/ge/path/preview-selected-route.golden#L1)
- [preview splice](../../cli/test/golden/ge/path/preview-splice.golden#L1)
- [quoted label and isolated node](../../cli/test/golden/ge/path/quoted-label-and-isolated-node.golden#L1)
- [redundant start join repairs](../../cli/test/golden/ge/path/redundant-start-join-repairs.golden#L1)
- [remove zero edge source](../../cli/test/golden/ge/path/remove-zero-edge-source.golden#L1)
- [rename first a](../../cli/test/golden/ge/path/rename-first-a.golden#L1)
- [rename first b](../../cli/test/golden/ge/path/rename-first-b.golden#L1)
- [rename incoming all parents](../../cli/test/golden/ge/path/rename-incoming-all-parents.golden#L1)
- [rename incoming several parents](../../cli/test/golden/ge/path/rename-incoming-several-parents.golden#L1)
- [rename incoming](../../cli/test/golden/ge/path/rename-incoming.golden#L1)
- [rename loop first](../../cli/test/golden/ge/path/rename-loop-first.golden#L1)
- [rename missing destination](../../cli/test/golden/ge/path/rename-missing-destination.golden#L1)
- [rename pinned parent](../../cli/test/golden/ge/path/rename-pinned-parent.golden#L1)
- [rename several parents](../../cli/test/golden/ge/path/rename-several-parents.golden#L1)
- [rename union destination](../../cli/test/golden/ge/path/rename-union-destination.golden#L1)
- [rename witnesses one parent](../../cli/test/golden/ge/path/rename-witnesses-one-parent.golden#L1)
- [rename zero edge first](../../cli/test/golden/ge/path/rename-zero-edge-first.golden#L1)
- [resolve](../../cli/test/golden/ge/path/resolve.golden#L1)
- [spec mk allow orphans gone](../../cli/test/golden/ge/path/spec-mk-allow-orphans-gone.golden#L1)
- [spec mk alternative label](../../cli/test/golden/ge/path/spec-mk-alternative-label.golden#L1)
- [spec mk extends prefix](../../cli/test/golden/ge/path/spec-mk-extends-prefix.golden#L1)
- [spec mk fixed tail](../../cli/test/golden/ge/path/spec-mk-fixed-tail.golden#L1)
- [spec mk label with other repair](../../cli/test/golden/ge/path/spec-mk-label-with-other-repair.golden#L1)
- [spec mk many repairs](../../cli/test/golden/ge/path/spec-mk-many-repairs.golden#L1)
- [spec mk no suggestion](../../cli/test/golden/ge/path/spec-mk-no-suggestion.golden#L1)
- [spec mk pin alternative](../../cli/test/golden/ge/path/spec-mk-pin-alternative.golden#L1)
- [spec mk refused whatever the limit](../../cli/test/golden/ge/path/spec-mk-refused-whatever-the-limit.golden#L1)
- [spec mk right evidence](../../cli/test/golden/ge/path/spec-mk-right-evidence.golden#L1)
- [spec mk shared prefix](../../cli/test/golden/ge/path/spec-mk-shared-prefix.golden#L1)
- [spec mk suggest at](../../cli/test/golden/ge/path/spec-mk-suggest-at.golden#L1)
- [spec mk suggest pin](../../cli/test/golden/ge/path/spec-mk-suggest-pin.golden#L1)
- [spec mk suggest run](../../cli/test/golden/ge/path/spec-mk-suggest-run.golden#L1)
- [spec mk too many repairs](../../cli/test/golden/ge/path/spec-mk-too-many-repairs.golden#L1)
- [spec mk written node other side](../../cli/test/golden/ge/path/spec-mk-written-node-other-side.golden#L1)
- [spec mk written node](../../cli/test/golden/ge/path/spec-mk-written-node.golden#L1)
- [spec mk written nodes union](../../cli/test/golden/ge/path/spec-mk-written-nodes-union.golden#L1)
- [spec query join all](../../cli/test/golden/ge/path/spec-query-join-all.golden#L1)
- [spec rename a first](../../cli/test/golden/ge/path/spec-rename-a-first.golden#L1)
- [spec rename copied guard](../../cli/test/golden/ge/path/spec-rename-copied-guard.golden#L1)
- [spec rm copied guard](../../cli/test/golden/ge/path/spec-rm-copied-guard.golden#L1)
- [spec tag written nodes](../../cli/test/golden/ge/path/spec-tag-written-nodes.golden#L1)
- [tag already holds](../../cli/test/golden/ge/path/tag-already-holds.golden#L1)
- [tag ambiguous prefix](../../cli/test/golden/ge/path/tag-ambiguous-prefix.golden#L1)
- [tag independent prefixes](../../cli/test/golden/ge/path/tag-independent-prefixes.golden#L1)
- [tag prefix holds one way](../../cli/test/golden/ge/path/tag-prefix-holds-one-way.golden#L1)
- [tag several matches](../../cli/test/golden/ge/path/tag-several-matches.golden#L1)
- [tag sides written out](../../cli/test/golden/ge/path/tag-sides-written-out.golden#L1)
- [tag way contains another](../../cli/test/golden/ge/path/tag-way-contains-another.golden#L1)
- [text keeps existing data](../../cli/test/golden/ge/path/text-keeps-existing-data.golden#L1)
- [union many alternatives](../../cli/test/golden/ge/path/union-many-alternatives.golden#L1)
- [union mixed operators](../../cli/test/golden/ge/path/union-mixed-operators.golden#L1)
- [union mk shared default](../../cli/test/golden/ge/path/union-mk-shared-default.golden#L1)
- [union query per copy](../../cli/test/golden/ge/path/union-query-per-copy.golden#L1)
- [union witness order](../../cli/test/golden/ge/path/union-witness-order.golden#L1)
- [walk back along created edge](../../cli/test/golden/ge/path/walk-back-along-created-edge.golden#L1)
- [walk chain](../../cli/test/golden/ge/path/walk-chain.golden#L1)
- [walk circle](../../cli/test/golden/ge/path/walk-circle.golden#L1)
- [walk created edge same pace](../../cli/test/golden/ge/path/walk-created-edge-same-pace.golden#L1)
- [walk created edge same route](../../cli/test/golden/ge/path/walk-created-edge-same-route.golden#L1)
- [walk existing not preferred](../../cli/test/golden/ge/path/walk-existing-not-preferred.golden#L1)
- [walk far side edge not followed](../../cli/test/golden/ge/path/walk-far-side-edge-not-followed.golden#L1)
- [walk far side written](../../cli/test/golden/ge/path/walk-far-side-written.golden#L1)
- [walk follows created edge](../../cli/test/golden/ge/path/walk-follows-created-edge.golden#L1)
- [walk join follows or asks](../../cli/test/golden/ge/path/walk-join-follows-or-asks.golden#L1)
- [walk join for one node](../../cli/test/golden/ge/path/walk-join-for-one-node.golden#L1)
- [walk later step follows earlier](../../cli/test/golden/ge/path/walk-later-step-follows-earlier.golden#L1)
- [walk more than five](../../cli/test/golden/ge/path/walk-more-than-five.golden#L1)
- [walk not from the right](../../cli/test/golden/ge/path/walk-not-from-the-right.golden#L1)
- [walk out and back twice](../../cli/test/golden/ge/path/walk-out-and-back-twice.golden#L1)
- [walk staging cut before node](../../cli/test/golden/ge/path/walk-staging-cut-before-node.golden#L1)
- [walk step outside circle waits](../../cli/test/golden/ge/path/walk-step-outside-circle-waits.golden#L1)
- [walk wildcard asks](../../cli/test/golden/ge/path/walk-wildcard-asks.golden#L1)
- [walk wildcard between written nodes](../../cli/test/golden/ge/path/walk-wildcard-between-written-nodes.golden#L1)
- [walk wildcard follows created](../../cli/test/golden/ge/path/walk-wildcard-follows-created.golden#L1)
- [walk written nodes ask](../../cli/test/golden/ge/path/walk-written-nodes-ask.golden#L1)
- [warning once same path](../../cli/test/golden/ge/path/warning-once-same-path.golden#L1)
- [warning once same text](../../cli/test/golden/ge/path/warning-once-same-text.golden#L1)
- [warning twice two texts](../../cli/test/golden/ge/path/warning-twice-two-texts.golden#L1)

</details>

<details><summary>cli/wasm/test/graph.test.mjs: 1 of 1</summary>

- [graph.test.mjs](../../cli/wasm/test/graph.test.mjs#L1)

</details>

## The app and the sync engine

<details><summary>Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift: 10 of 28</summary>

- [commands beside the service](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L348)
- [merges a synced graph](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L441)
- [directory is replaced](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L642)
- [killed before it tells the service](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L661)
- [pause during a rebuild](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L681)
- [stopped during a pause](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L733)
- [added twice at once](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L751)
- [closed terminal or pipe](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L771)
- [requests end with their command](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L854)
- [bad arguments and files](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L916)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphEncryptionTests/EncryptionVectorTests.swift: 10 of 10</summary>

- [derivations](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EncryptionVectorTests.swift#L12)
- [padded lengths](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EncryptionVectorTests.swift#L22)
- [tags](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EncryptionVectorTests.swift#L27)
- [segment name](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EncryptionVectorTests.swift#L42)
- [seals and opens](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EncryptionVectorTests.swift#L56)
- [names from content](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EncryptionVectorTests.swift#L76)
- [refuses](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EncryptionVectorTests.swift#L92)
- [key code](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EncryptionVectorTests.swift#L130)
- [accepts key code](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EncryptionVectorTests.swift#L137)
- [refuses key code](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EncryptionVectorTests.swift#L142)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift: 6 of 18</summary>

- [records name their graph and device](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L153)
- [later elements are ignored](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L182)
- [junk stays junk](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L203)
- [refuses other spellings of names](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L217)
- [key code spellings](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L263)
- [random keys have codes](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L294)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphLogStoreTests/BlobFlushTests.swift: 2 of 6</summary>

- [stores several](../../Nodal/GraphKit/Tests/GraphLogStoreTests/BlobFlushTests.swift#L55)
- [gone meanwhile](../../Nodal/GraphKit/Tests/GraphLogStoreTests/BlobFlushTests.swift#L86)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphLogStoreTests/ConvergenceTests.swift: 1 of 3</summary>

- [segments together](../../Nodal/GraphKit/Tests/GraphLogStoreTests/ConvergenceTests.swift#L163)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift: 17 of 23</summary>

- [nothing to read](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L329)
- [random damage](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L347)
- [damaged keys of inner pages](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L422)
- [damaged number of a row](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L444)
- [damaged number of a row without an ID](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L454)
- [damaged number in the index](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L468)
- [number of a lost row](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L560)
- [older graph](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L586)
- [gap of an older graph](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L596)
- [types of the values of a row](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L624)
- [small damage](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L645)
- [what was uploaded](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L692)
- [whether a damaged change was uploaded](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L723)
- [keeps its lock](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L736)
- [what is in the WAL](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L753)
- [goes on after the last change](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L767)
- [reads in parts](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L783)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphLogStoreTests/DataCopyTests.swift: 1 of 4</summary>

- [data that cannot be copied](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DataCopyTests.swift#L42)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphLogStoreTests/FileTypeTests.swift: 3 of 4</summary>

- [has every type once](../../Nodal/GraphKit/Tests/GraphLogStoreTests/FileTypeTests.swift#L7)
- [leads to types of the table without a cycle](../../Nodal/GraphKit/Tests/GraphLogStoreTests/FileTypeTests.swift#L21)
- [has the types that the rules name](../../Nodal/GraphKit/Tests/GraphLogStoreTests/FileTypeTests.swift#L33)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift: 6 of 49</summary>

- [times of neighbors](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L32)
- [edges without a text name no type](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L255)
- [damaged index of data](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L341)
- [labels of a view](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L447)
- [a view reads its plain labels together](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L473)
- [restates the length of the file](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L779)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphLogStoreTests/JudgingAnewTests.swift: 1 of 13</summary>

- [dismissed notice stays away](../../Nodal/GraphKit/Tests/GraphLogStoreTests/JudgingAnewTests.swift#L314)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphLogStoreTests/LabelTextVectorTests.swift: 1 of 1</summary>

- [normalization](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LabelTextVectorTests.swift#L18)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift: 16 of 101</summary>

- [writes nothing without a mode](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L17)
- [a refused edit leaves the others](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L235)
- [bytes that change](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L267)
- [read only](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L371)
- [removing what the change added](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L417)
- [devices of a pass that fails](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1106)
- [free space is read again](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1186)
- [waiting changes are found by an index](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1198)
- [own changes from the bucket](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1252)
- [joining](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1263)
- [many small segments](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1611)
- [receiving can be cancelled](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1802)
- [every segment is recorded](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2089)
- [holds back damaged changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2137)
- [files of unknown changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2180)
- [holds back changes on corrupt pages](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2195)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphLogStoreTests/LostChangesTests.swift: 2 of 8</summary>

- [of a removed node](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LostChangesTests.swift#L37)
- [of a removal](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LostChangesTests.swift#L50)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphLogStoreTests/MergeVectorTests.swift: 4 of 4</summary>


**merge vector tests**

- [merge](../../Nodal/GraphKit/Tests/GraphLogStoreTests/MergeVectorTests.swift#L182)
- [arrive](../../Nodal/GraphKit/Tests/GraphLogStoreTests/MergeVectorTests.swift#L193)

**writer tag vector tests**

- [writer tags](../../Nodal/GraphKit/Tests/GraphLogStoreTests/MergeVectorTests.swift#L237)

**system node vector tests**

- [new graph](../../Nodal/GraphKit/Tests/GraphLogStoreTests/MergeVectorTests.swift#L301)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift: 16 of 17</summary>

- [names a lost file](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L115)
- [unreadable folder](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L126)
- [files of a synced graph](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L140)
- [file that may not be uploaded](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L161)
- [edited meanwhile](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L173)
- [refuses a target](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L185)
- [says how much space it needs](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L216)
- [leaves nothing behind](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L235)
- [killed](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L254)
- [something comes to the target meanwhile](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L282)
- [the graph is replaced meanwhile](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L295)
- [length that cannot be](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L311)
- [no list of the changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L318)
- [nothing can be read](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L336)
- [id that is lost](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L353)
- [in maintenance](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L367)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift: 6 of 20</summary>

- [what does not matter](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L172)
- [any number](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L182)
- [says that it is unfinished](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L339)
- [lost change](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L461)
- [lost change of damaged tables](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L480)
- [notice of changes that waited](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L494)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphLogStoreTests/UnsentChangesTests.swift: 3 of 3</summary>

- [counts only after a write](../../Nodal/GraphKit/Tests/GraphLogStoreTests/UnsentChangesTests.swift#L17)
- [sees other programs](../../Nodal/GraphKit/Tests/GraphLogStoreTests/UnsentChangesTests.swift#L38)
- [forgets what was taken back](../../Nodal/GraphKit/Tests/GraphLogStoreTests/UnsentChangesTests.swift#L51)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphLogTests/OperationTests.swift: 5 of 9</summary>

- [damaged bytes](../../Nodal/GraphKit/Tests/GraphLogTests/OperationTests.swift#L53)
- [errors of the source are thrown](../../Nodal/GraphKit/Tests/GraphLogTests/OperationTests.swift#L79)
- [actions over the cap are refused](../../Nodal/GraphKit/Tests/GraphLogTests/OperationTests.swift#L114)
- [positions are counted from one](../../Nodal/GraphKit/Tests/GraphLogTests/OperationTests.swift#L149)
- [segment in a file](../../Nodal/GraphKit/Tests/GraphLogTests/OperationTests.swift#L166)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphLogTests/OperationVectorTests.swift: 4 of 5</summary>

- [item cap](../../Nodal/GraphKit/Tests/GraphLogTests/OperationVectorTests.swift#L9)
- [change ID](../../Nodal/GraphKit/Tests/GraphLogTests/OperationVectorTests.swift#L43)
- [change IDs of a segment](../../Nodal/GraphKit/Tests/GraphLogTests/OperationVectorTests.swift#L53)
- [segment](../../Nodal/GraphKit/Tests/GraphLogTests/OperationVectorTests.swift#L65)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphStoreTests/CodecTests.swift: 8 of 8</summary>


**CBOR tests**

- [encodes shortest forms](../../Nodal/GraphKit/Tests/GraphStoreTests/CodecTests.swift#L6)
- [round trips random values](../../Nodal/GraphKit/Tests/GraphStoreTests/CodecTests.swift#L27)
- [nesting limit](../../Nodal/GraphKit/Tests/GraphStoreTests/CodecTests.swift#L38)
- [floats must be shortest](../../Nodal/GraphKit/Tests/GraphStoreTests/CodecTests.swift#L50)
- [rejects huge lengths](../../Nodal/GraphKit/Tests/GraphStoreTests/CodecTests.swift#L67)

**shared vector tests**

- [well formed CBOR](../../Nodal/GraphKit/Tests/GraphStoreTests/CodecTests.swift#L108)
- [invalid CBOR](../../Nodal/GraphKit/Tests/GraphStoreTests/CodecTests.swift#L114)
- [hlc](../../Nodal/GraphKit/Tests/GraphStoreTests/CodecTests.swift#L120)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphStoreTests/DarwinNotificationTests.swift: 1 of 1</summary>

- [comes while every core is busy](../../Nodal/GraphKit/Tests/GraphStoreTests/DarwinNotificationTests.swift#L14)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphStoreTests/EngineLockTests.swift: 2 of 4</summary>

- [waiting until the engine lock is free](../../Nodal/GraphKit/Tests/GraphStoreTests/EngineLockTests.swift#L46)
- [takes a free lock after the timeout](../../Nodal/GraphKit/Tests/GraphStoreTests/EngineLockTests.swift#L61)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphStoreTests/GraphPlacesTests.swift: 1 of 5</summary>

- [shared text](../../Nodal/GraphKit/Tests/GraphStoreTests/GraphPlacesTests.swift#L21)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphStoreTests/GraphStoreErrorTests.swift: 6 of 6</summary>

- [says what a failure of SQ lite means](../../Nodal/GraphKit/Tests/GraphStoreTests/GraphStoreErrorTests.swift#L6)
- [says what an error of the system means](../../Nodal/GraphKit/Tests/GraphStoreTests/GraphStoreErrorTests.swift#L25)
- [says who finishes removing a graph](../../Nodal/GraphKit/Tests/GraphStoreTests/GraphStoreErrorTests.swift#L39)
- [describes errors of foundation](../../Nodal/GraphKit/Tests/GraphStoreTests/GraphStoreErrorTests.swift#L45)
- [describes JSON without the types of the program](../../Nodal/GraphKit/Tests/GraphStoreTests/GraphStoreErrorTests.swift#L61)
- [describes other errors by their words or their code](../../Nodal/GraphKit/Tests/GraphStoreTests/GraphStoreErrorTests.swift#L77)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphStoreTests/HLCLawTests.swift: 3 of 3</summary>

- [local events strictly increase](../../Nodal/GraphKit/Tests/GraphStoreTests/HLCLawTests.swift#L5)
- [receive dominates what is near and stays near now](../../Nodal/GraphKit/Tests/GraphStoreTests/HLCLawTests.swift#L17)
- [counter overflow advances wall](../../Nodal/GraphKit/Tests/GraphStoreTests/HLCLawTests.swift#L34)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphStoreTests/PrintedCommandTests.swift: 2 of 2</summary>

- [quotes only what needs it](../../Nodal/GraphKit/Tests/GraphStoreTests/PrintedCommandTests.swift#L7)
- [stays the same in a shell](../../Nodal/GraphKit/Tests/GraphStoreTests/PrintedCommandTests.swift#L17)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift: 4 of 18</summary>

- [missing container](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L66)
- [other successes](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L208)
- [never shows the signature](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L279)
- [other errors](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L376)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift: 14 of 40</summary>

- [stopped download](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L291)
- [replaced during a download](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L325)
- [small ones pass large ones](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L414)
- [lost and then refused](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L569)
- [lost and then missing](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L590)
- [only clients were tried](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L608)
- [one of two is no longer wanted](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L648)
- [due while another is under way](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L670)
- [client file that is pinned](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L703)
- [lost while many are under way](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L721)
- [few wait for a slow disk](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L845)
- [full disk](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L880)
- [many missing](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L905)
- [cancelled in the middle](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L918)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/CompleteCycleTests.swift: 8 of 18</summary>

- [ends if a file fails for another reason each time](../../Nodal/GraphKit/Tests/GraphSyncTests/CompleteCycleTests.swift#L80)
- [says that a file failed in the last round](../../Nodal/GraphKit/Tests/GraphSyncTests/CompleteCycleTests.swift#L254)
- [keeps the notices of the engine before](../../Nodal/GraphKit/Tests/GraphSyncTests/CompleteCycleTests.swift#L334)
- [says why a change was not announced](../../Nodal/GraphKit/Tests/GraphSyncTests/CompleteCycleTests.swift#L349)
- [sends all after it rejoined](../../Nodal/GraphKit/Tests/GraphSyncTests/CompleteCycleTests.swift#L367)
- [throws if cancelled](../../Nodal/GraphKit/Tests/GraphSyncTests/CompleteCycleTests.swift#L450)
- [sends after another wrote the status](../../Nodal/GraphKit/Tests/GraphSyncTests/CompleteCycleTests.swift#L477)
- [ends the notice of a file that is back](../../Nodal/GraphKit/Tests/GraphSyncTests/CompleteCycleTests.swift#L501)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift: 9 of 42</summary>

- [goes on after failures](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L143)
- [count that fell and rose](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L304)
- [segment that is too large](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L348)
- [journals](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L399)
- [joining device is not listed](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L427)
- [memory is bounded](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L599)
- [listing that fails halfway](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L730)
- [segments merged during a slow listing](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L761)
- [directory of another key in a listing](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L829)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift: 2 of 14</summary>

- [file that is done during a flush](../../Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift#L171)
- [downloads end](../../Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift#L277)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift: 7 of 15</summary>

- [complete cycles](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L107)
- [stops with a wrong key](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L220)
- [order](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L312)
- [stops in the middle](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L333)
- [kinds of failures](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L360)
- [forgets what arrived](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L387)
- [forgets waits](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L403)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/FilesToUploadTests.swift: 3 of 3</summary>

- [answers](../../Nodal/GraphKit/Tests/GraphSyncTests/FilesToUploadTests.swift#L42)
- [looks at few files](../../Nodal/GraphKit/Tests/GraphSyncTests/FilesToUploadTests.swift#L102)
- [looks at few files that fail](../../Nodal/GraphKit/Tests/GraphSyncTests/FilesToUploadTests.swift#L120)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift: 10 of 26</summary>

- [request during the first sync](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L196)
- [entry changed before the check](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L228)
- [other key was used](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L375)
- [late create](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L472)
- [reason stays](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L561)
- [wants are refused](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L606)
- [reason goes with the bucket](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L626)
- [key notice goes](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L636)
- [other bucket](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L726)
- [any first sync](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L880)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/HTTPObjectStoreTests.swift: 7 of 13</summary>

- [missing bucket](../../Nodal/GraphKit/Tests/GraphSyncTests/HTTPObjectStoreTests.swift#L53)
- [large bodies](../../Nodal/GraphKit/Tests/GraphSyncTests/HTTPObjectStoreTests.swift#L78)
- [slow upload](../../Nodal/GraphKit/Tests/GraphSyncTests/HTTPObjectStoreTests.swift#L94)
- [unclear answers](../../Nodal/GraphKit/Tests/GraphSyncTests/HTTPObjectStoreTests.swift#L117)
- [follows no redirect](../../Nodal/GraphKit/Tests/GraphSyncTests/HTTPObjectStoreTests.swift#L154)
- [cancellation](../../Nodal/GraphKit/Tests/GraphSyncTests/HTTPObjectStoreTests.swift#L210)
- [syncs two devices](../../Nodal/GraphKit/Tests/GraphSyncTests/HTTPObjectStoreTests.swift#L226)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift: 7 of 15</summary>

- [empty graph](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L111)
- [total without statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L121)
- [total grows](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L132)
- [progress grows](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L155)
- [segment that cannot be fetched](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L237)
- [what has to wait](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L257)
- [stops anywhere](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L521)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift: 8 of 27</summary>

- [retired during the look](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L225)
- [file that is named during the look](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L281)
- [unusable between listings](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L363)
- [late change](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L527)
- [move between plan and step](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L546)
- [graph changes during the look](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L557)
- [refused request](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L685)
- [entry stays behind](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L724)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/LostChangeTests.swift: 5 of 11</summary>

- [with the row of its segment](../../Nodal/GraphKit/Tests/GraphSyncTests/LostChangeTests.swift#L160)
- [with its segment](../../Nodal/GraphKit/Tests/GraphSyncTests/LostChangeTests.swift#L182)
- [of its own unsent](../../Nodal/GraphKit/Tests/GraphSyncTests/LostChangeTests.swift#L197)
- [without an entry](../../Nodal/GraphKit/Tests/GraphSyncTests/LostChangeTests.swift#L218)
- [retired](../../Nodal/GraphKit/Tests/GraphSyncTests/LostChangeTests.swift#L233)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift: 6 of 15</summary>

- [empty target](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L93)
- [losses](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L107)
- [no longer stopped](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L293)
- [engine that does not stop](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L310)
- [two sources at once](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L427)
- [any merge](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L460)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift: 5 of 17</summary>


**in memory object store tests**

- [listing semantics](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L8)
- [lost responses and failures before the write](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L24)

**object store semantics tests**

- [content of a file](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L143)

**S3 XML tests**

- [error document](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L216)

**S3 object store tests**

- [first page after many hidden objects](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L327)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift: 3 of 21</summary>

- [database that is locked](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L212)
- [two entries](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L542)
- [engine from before](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L580)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/RecoveryMarkTests.swift: 3 of 14</summary>

- [pause that ends](../../Nodal/GraphKit/Tests/GraphSyncTests/RecoveryMarkTests.swift#L137)
- [time without tries](../../Nodal/GraphKit/Tests/GraphSyncTests/RecoveryMarkTests.swift#L149)
- [interrupted under the lock](../../Nodal/GraphKit/Tests/GraphSyncTests/RecoveryMarkTests.swift#L305)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift: 8 of 21</summary>


**device record tests**

- [status vectors](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L134)
- [directory vectors](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L153)
- [records in a bucket](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L171)
- [junk statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L223)
- [malformed records](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L234)
- [later elements survive](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L254)

**remote graph tests**

- [junk](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L351)
- [failures that do not end](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L412)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/RepairFaultsTests.swift: 6 of 18</summary>

- [retired device with a damaged log](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairFaultsTests.swift#L125)
- [counts after a failed listing](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairFaultsTests.swift#L229)
- [counts only what was lacking](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairFaultsTests.swift#L249)
- [missing file that was uploaded](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairFaultsTests.swift#L279)
- [ends soon despite an old failure](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairFaultsTests.swift#L302)
- [failure after the end](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairFaultsTests.swift#L441)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift: 9 of 39</summary>

- [file that was there](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L544)
- [file that comes back](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L555)
- [many files](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L644)
- [knows few files at a time](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L664)
- [ends while edits go on](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L802)
- [forgets failures](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L816)
- [second engine of one store](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L897)
- [want while the bucket is another](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L947)
- [damaged report](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L1156)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift: 13 of 33</summary>

- [refused by a pause](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L73)
- [dropped meanwhile for another](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L115)
- [dropped while another is retired](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L130)
- [why a request was dropped](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L160)
- [retired before a move](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L171)
- [file in an unreadable folder](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L220)
- [wanted file that turned up](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L246)
- [move during the write](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L468)
- [rejoin across a merge](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L514)
- [file that cannot be read](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L644)
- [counts all](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L682)
- [uploads end with the old ID](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L721)
- [long upload](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L756)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift: 16 of 62</summary>

- [prepared live status](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L343)
- [stop after the status](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L411)
- [retired before the listing](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L710)
- [listing after failed ones](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L823)
- [ends the upload](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L985)
- [retired by both](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1004)
- [with a new key](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1023)
- [dropped meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1038)
- [other requests of a retired device](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1058)
- [merge drops requests](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1306)
- [done before the step](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1433)
- [open when the look begins](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1456)
- [retires itself during the look](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1479)
- [stops while leaving](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1509)
- [state in short](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1551)
- [any retirement](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1757)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/S3OverHTTPTests.swift: 2 of 2</summary>

- [names the reason of a refusal](../../Nodal/GraphKit/Tests/GraphSyncTests/S3OverHTTPTests.swift#L7)
- [refuses a wrong clock](../../Nodal/GraphKit/Tests/GraphSyncTests/S3OverHTTPTests.swift#L25)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/SegmentGroupsTests.swift: 4 of 6</summary>

- [groups grow](../../Nodal/GraphKit/Tests/GraphSyncTests/SegmentGroupsTests.swift#L55)
- [last download stalls](../../Nodal/GraphKit/Tests/GraphSyncTests/SegmentGroupsTests.swift#L107)
- [segments that cannot be stored](../../Nodal/GraphKit/Tests/GraphSyncTests/SegmentGroupsTests.swift#L140)
- [downloads that fail](../../Nodal/GraphKit/Tests/GraphSyncTests/SegmentGroupsTests.swift#L149)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/SigV4Tests.swift: 4 of 4</summary>

- [aws test suite](../../Nodal/GraphKit/Tests/GraphSyncTests/SigV4Tests.swift#L82)
- [suite is complete](../../Nodal/GraphKit/Tests/GraphSyncTests/SigV4Tests.swift#L102)
- [s3 documentation get object](../../Nodal/GraphKit/Tests/GraphSyncTests/SigV4Tests.swift#L114)
- [s3 documentation list objects](../../Nodal/GraphKit/Tests/GraphSyncTests/SigV4Tests.swift#L126)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift: 18 of 47</summary>

- [key while the first objects are written](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L275)
- [rests when nothing is due](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L431)
- [rests while it may not upload](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L445)
- [steady writer](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L481)
- [errors stay](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L499)
- [errors outlive the engine](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L541)
- [recorded errors end with their work](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L582)
- [recorded errors without kinds](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L635)
- [files go on after a discovery](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L747)
- [new errors replace old ones](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L767)
- [names what arrived late](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L869)
- [no downloads after a stop](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1104)
- [wait without a problem](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1130)
- [looks before it gives up](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1144)
- [sees that a repair gets on](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1174)
- [waits after a long look](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1194)
- [looks once the engine is gone](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1216)
- [flush during a discovery](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1230)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift: 2 of 5</summary>

- [errors stay apart](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L97)
- [rebuilding](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L155)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/UnsentIndexTests.swift: 10 of 13</summary>

- [repair](../../Nodal/GraphKit/Tests/GraphSyncTests/UnsentIndexTests.swift#L183)
- [leaves](../../Nodal/GraphKit/Tests/GraphSyncTests/UnsentIndexTests.swift#L198)
- [retires](../../Nodal/GraphKit/Tests/GraphSyncTests/UnsentIndexTests.swift#L212)
- [retires by force](../../Nodal/GraphKit/Tests/GraphSyncTests/UnsentIndexTests.swift#L219)
- [retired by another](../../Nodal/GraphKit/Tests/GraphSyncTests/UnsentIndexTests.swift#L225)
- [mark of a change that is only named](../../Nodal/GraphKit/Tests/GraphSyncTests/UnsentIndexTests.swift#L254)
- [something else has its name](../../Nodal/GraphKit/Tests/GraphSyncTests/UnsentIndexTests.swift#L268)
- [forced while something else has its name](../../Nodal/GraphKit/Tests/GraphSyncTests/UnsentIndexTests.swift#L304)
- [any statistics](../../Nodal/GraphKit/Tests/GraphSyncTests/UnsentIndexTests.swift#L315)
- [missing index](../../Nodal/GraphKit/Tests/GraphSyncTests/UnsentIndexTests.swift#L327)

</details>

<details><summary>Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift: 3 of 23</summary>

- [announces in between](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L384)
- [missing cache folder](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L429)
- [files of a graph that was moved](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L520)

</details>

<details><summary>Nodal/GraphKit/Tests/SyncServiceTests/BusyCoresTests.swift: 3 of 3</summary>

- [changed file](../../Nodal/GraphKit/Tests/SyncServiceTests/BusyCoresTests.swift#L16)
- [request to stop](../../Nodal/GraphKit/Tests/SyncServiceTests/BusyCoresTests.swift#L32)
- [notice of a wait](../../Nodal/GraphKit/Tests/SyncServiceTests/BusyCoresTests.swift#L59)

</details>

<details><summary>Nodal/GraphKit/Tests/SyncServiceTests/DamagedGraphWaysTests.swift: 4 of 6</summary>

- [in place](../../Nodal/GraphKit/Tests/SyncServiceTests/DamagedGraphWaysTests.swift#L160)
- [missing setting](../../Nodal/GraphKit/Tests/SyncServiceTests/DamagedGraphWaysTests.swift#L261)
- [no state of the engine](../../Nodal/GraphKit/Tests/SyncServiceTests/DamagedGraphWaysTests.swift#L286)
- [joining again beside it](../../Nodal/GraphKit/Tests/SyncServiceTests/DamagedGraphWaysTests.swift#L295)

</details>

<details><summary>Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift: 3 of 8</summary>

- [ends downloads](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L208)
- [late hurry](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L294)
- [damaged graph stays stopped](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L349)

</details>

<details><summary>Nodal/GraphKit/Tests/SyncServiceTests/GraphActionsTests.swift: 12 of 15</summary>

- [configures and moves](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphActionsTests.swift#L48)
- [add comes too late](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphActionsTests.swift#L76)
- [configures another graph than the entry](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphActionsTests.swift#L105)
- [names what the app has for another bucket](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphActionsTests.swift#L122)
- [does nothing without a yes](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphActionsTests.swift#L149)
- [shows the key code](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphActionsTests.swift#L162)
- [leaves a graph without its key](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphActionsTests.swift#L261)
- [can be cancelled](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphActionsTests.swift#L272)
- [cancellation is no failure](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphActionsTests.swift#L290)
- [status for the app](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphActionsTests.swift#L329)
- [stores entered credentials](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphActionsTests.swift#L347)
- [names the settings instead of commands](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphActionsTests.swift#L393)

</details>

<details><summary>Nodal/GraphKit/Tests/SyncServiceTests/GraphJoinTests.swift: 6 of 13</summary>

- [finds the graphs under the prefix](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphJoinTests.swift#L44)
- [joins with the key that is here](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphJoinTests.swift#L136)
- [takes the key code](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphJoinTests.swift#L154)
- [leaves what is there](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphJoinTests.swift#L178)
- [given up](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphJoinTests.swift#L300)
- [goes on after a crash](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphJoinTests.swift#L329)

</details>

<details><summary>Nodal/GraphKit/Tests/SyncServiceTests/KeychainTests.swift: 2 of 7</summary>

- [credentials are replaced](../../Nodal/GraphKit/Tests/SyncServiceTests/KeychainTests.swift#L137)
- [failures](../../Nodal/GraphKit/Tests/SyncServiceTests/KeychainTests.swift#L224)

</details>

<details><summary>Nodal/GraphKit/Tests/SyncServiceTests/RebuildIntoCommandTests.swift: 9 of 11</summary>

- [parses](../../Nodal/GraphKit/Tests/SyncServiceTests/RebuildIntoCommandTests.swift#L48)
- [whole local graph](../../Nodal/GraphKit/Tests/SyncServiceTests/RebuildIntoCommandTests.swift#L55)
- [edited meanwhile](../../Nodal/GraphKit/Tests/SyncServiceTests/RebuildIntoCommandTests.swift#L170)
- [database that says little](../../Nodal/GraphKit/Tests/SyncServiceTests/RebuildIntoCommandTests.swift#L186)
- [database that names another graph](../../Nodal/GraphKit/Tests/SyncServiceTests/RebuildIntoCommandTests.swift#L213)
- [before the first sync](../../Nodal/GraphKit/Tests/SyncServiceTests/RebuildIntoCommandTests.swift#L248)
- [way of the documentation](../../Nodal/GraphKit/Tests/SyncServiceTests/RebuildIntoCommandTests.swift#L288)
- [documentation without the last changes](../../Nodal/GraphKit/Tests/SyncServiceTests/RebuildIntoCommandTests.swift#L372)
- [broken configuration](../../Nodal/GraphKit/Tests/SyncServiceTests/RebuildIntoCommandTests.swift#L427)

</details>

<details><summary>Nodal/GraphKit/Tests/SyncServiceTests/RecordSizeTests.swift: 1 of 4</summary>

- [finding the key](../../Nodal/GraphKit/Tests/SyncServiceTests/RecordSizeTests.swift#L102)

</details>

<details><summary>Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift: 22 of 92</summary>

- [add refuses](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L236)
- [a folder without permission is no graph of node files](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L257)
- [keychain refuses](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L320)
- [merges where it is](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L363)
- [join refuses](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1022)
- [status of a file that turned up](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1106)
- [paused while a rebuild waits](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1207)
- [moved before the request](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1446)
- [merge refuses](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1516)
- [parent of a symbolic link](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1606)
- [leftovers go](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1640)
- [dismisses](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1718)
- [requests that are refused](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1944)
- [retires beside a newer program](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2070)
- [interrupted before the listing](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2110)
- [interrupted during the write](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2143)
- [waits for changes](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2184)
- [paused meanwhile](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2220)
- [recovery stops only its graph](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2272)
- [credentials that cannot be read](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2300)
- [paused during another join](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2503)
- [request of another database](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2930)

</details>

<details><summary>Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift: 17 of 26</summary>

- [errors keep their codes](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L26)

**argument tests**

- [errors](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L111)
- [program names](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L153)

**configuration tests**

- [changes are read](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L170)
- [entries at once](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L210)
- [directory is made meanwhile](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L238)
- [broken file](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L288)
- [origins](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L326)
- [lost region](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L380)
- [times](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L398)
- [paths](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L449)
- [object stores](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L465)

**keychain error tests**

- [readable statuses](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L506)
- [file store](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L524)
- [file of keys](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L543)

**launch agent tests**

- [loaded](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L592)
- [only the installed app owns the service](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L621)

</details>

<details><summary>Nodal/NodalTests/EmbeddedServiceTests.swift: 3 of 6</summary>

- [syncs two devices through a folder](../../Nodal/NodalTests/EmbeddedServiceTests.swift#L47)
- [a download that was asked for stays](../../Nodal/NodalTests/EmbeddedServiceTests.swift#L293)
- [local graph has nothing to download](../../Nodal/NodalTests/EmbeddedServiceTests.swift#L310)

</details>

<details><summary>Nodal/NodalTests/GeometryTests.swift: 4 of 4</summary>

- [unit point point conversion](../../Nodal/NodalTests/GeometryTests.swift#L37)
- [vector arithmetic](../../Nodal/NodalTests/GeometryTests.swift#L43)
- [rect center round trip](../../Nodal/NodalTests/GeometryTests.swift#L52)
- [unit point relative to degenerate rect](../../Nodal/NodalTests/GeometryTests.swift#L61)

</details>

<details><summary>Nodal/NodalTests/GraphJoiningTests.swift: 3 of 6</summary>

- [looks at the place](../../Nodal/NodalTests/GraphJoiningTests.swift#L129)
- [forgets a problem in another step](../../Nodal/NodalTests/GraphJoiningTests.swift#L152)
- [can be stopped](../../Nodal/NodalTests/GraphJoiningTests.swift#L168)

</details>

<details><summary>Nodal/NodalTests/GraphSyncStatusTests.swift: 2 of 4</summary>

- [follows the database and the configuration](../../Nodal/NodalTests/GraphSyncStatusTests.swift#L37)
- [keeps the last state if it cant be read](../../Nodal/NodalTests/GraphSyncStatusTests.swift#L110)

</details>

<details><summary>Nodal/NodalTests/LegacyTests.swift: 3 of 3</summary>

- [test fake NID](../../Nodal/NodalTests/LegacyTests.swift#L13)
- [test parse time](../../Nodal/NodalTests/LegacyTests.swift#L20)
- [test make date](../../Nodal/NodalTests/LegacyTests.swift#L34)

</details>

<details><summary>Nodal/NodalTests/LocalDataTests.swift: 10 of 10</summary>

- [a large text shows its first part](../../Nodal/NodalTests/LocalDataTests.swift#L24)
- [a text is whole up to the limit](../../Nodal/NodalTests/LocalDataTests.swift#L37)
- [a cut leaves no part of a character](../../Nodal/NodalTests/LocalDataTests.swift#L45)
- [illegal bytes at the cut are no text](../../Nodal/NodalTests/LocalDataTests.swift#L60)
- [a file is as large as when it is read](../../Nodal/NodalTests/LocalDataTests.swift#L73)
- [what nobody waits for is skipped](../../Nodal/NodalTests/LocalDataTests.swift#L86)
- [a large image has fewer pixels](../../Nodal/NodalTests/LocalDataTests.swift#L98)
- [a resolution that differs by direction stretches nothing](../../Nodal/NodalTests/LocalDataTests.swift#L127)
- [a document is no image](../../Nodal/NodalTests/LocalDataTests.swift#L169)
- [a changed file is other data](../../Nodal/NodalTests/LocalDataTests.swift#L177)

</details>

<details><summary>Nodal/NodalTests/LogGraphRepositoryTests.swift: 14 of 37</summary>

- [later watchers of a node](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L123)
- [a watched node is not read for each watcher](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L142)
- [follows the texts of labels](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L167)
- [data that is not shown is described](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L259)
- [what counts as text](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L275)
- [notices](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L373)
- [failures of edits](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L396)
- [the row of a tag removes only that tag](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L563)
- [damaged data is not available locally](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L678)
- [unreadable data counts as remote](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L687)
- [new data is not shown with the old content](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L702)
- [the node shows without its data](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L720)
- [a refused deletion is reported](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L800)
- [sort orders](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L818)

</details>

<details><summary>Nodal/NodalTests/SyncSettingsTests.swift: 16 of 27</summary>

- [asks before it goes on](../../Nodal/NodalTests/SyncSettingsTests.swift#L133)
- [can stop waiting](../../Nodal/NodalTests/SyncSettingsTests.swift#L182)
- [ends with its screen](../../Nodal/NodalTests/SyncSettingsTests.swift#L232)
- [begins one action at a time](../../Nodal/NodalTests/SyncSettingsTests.swift#L327)
- [says that it waits for the configuration](../../Nodal/NodalTests/SyncSettingsTests.swift#L346)
- [opens a graph again](../../Nodal/NodalTests/SyncSettingsTests.swift#L369)
- [keeps no secret](../../Nodal/NodalTests/SyncSettingsTests.swift#L382)
- [begins only with accepted credentials](../../Nodal/NodalTests/SyncSettingsTests.swift#L406)
- [asks azure only for ASAS](../../Nodal/NodalTests/SyncSettingsTests.swift#L441)
- [leaves out credentials that no field shows](../../Nodal/NodalTests/SyncSettingsTests.swift#L448)
- [says why stored credentials cannot be read](../../Nodal/NodalTests/SyncSettingsTests.swift#L459)
- [says what is lost with the key](../../Nodal/NodalTests/SyncSettingsTests.swift#L501)
- [a secret field takes a pasted code](../../Nodal/NodalTests/SyncSettingsTests.swift#L569)
- [secrets go with their fields](../../Nodal/NodalTests/SyncSettingsTests.swift#L703)
- [shows no key code that was hidden](../../Nodal/NodalTests/SyncSettingsTests.swift#L730)
- [cleans what is entered](../../Nodal/NodalTests/SyncSettingsTests.swift#L754)

</details>

<details><summary>Nodal/NodalTests/Tests.swift: 5 of 5</summary>

- [fake NID](../../Nodal/NodalTests/Tests.swift#L20)
- [a subscriber of a file is forgotten when it stops](../../Nodal/NodalTests/Tests.swift#L26)
- [a missing node file that is needed is reported](../../Nodal/NodalTests/Tests.swift#L84)
- [a tag of node files](../../Nodal/NodalTests/Tests.swift#L96)
- [a node with a missing child file is shown](../../Nodal/NodalTests/Tests.swift#L124)

</details>

<details><summary>Nodal/NodalTests/ThumbnailOrderTests.swift: 3 of 3</summary>

- [the highest row is next](../../Nodal/NodalTests/ThumbnailOrderTests.swift#L47)
- [rows ask with their places](../../Nodal/NodalTests/ThumbnailOrderTests.swift#L101)
- [places follow the sections](../../Nodal/NodalTests/ThumbnailOrderTests.swift#L125)

</details>

<details><summary>Nodal/NodalTests/TransitionVMTests.swift: 6 of 6</summary>

- [removing is described](../../Nodal/NodalTests/TransitionVMTests.swift#L41)
- [a full swipe only changes lists](../../Nodal/NodalTests/TransitionVMTests.swift#L50)
- [overlapping subscriptions leave the cell usable](../../Nodal/NodalTests/TransitionVMTests.swift#L76)
- [damaged data is no cloud file](../../Nodal/NodalTests/TransitionVMTests.swift#L105)
- [tapping cloud file shows loading and requests download](../../Nodal/NodalTests/TransitionVMTests.swift#L118)
- [erasing a transition VM preserves its identity](../../Nodal/NodalTests/TransitionVMTests.swift#L143)

</details>

<details><summary>Nodal/NodalTests/ZoomableViewTests.swift: 2 of 2</summary>


**UI image**

- [zoomable view zooms to fit initially](../../Nodal/NodalTests/ZoomableViewTests.swift#L69)

**prevent sleeping host**

- [toggling prevent sleeping preserves content identity](../../Nodal/NodalTests/ZoomableViewTests.swift#L127)

</details>

<details><summary>Nodal/NodalUITests/NodalUITests.swift: 3 of 3</summary>

- [test example](../../Nodal/NodalUITests/NodalUITests.swift#L26)
- [test secrets are hidden from accessibility](../../Nodal/NodalUITests/NodalUITests.swift#L37)
- [test launch performance](../../Nodal/NodalUITests/NodalUITests.swift#L108)

</details>

## Proofs and models

<details><summary>formalization/lean/Clock.lean: 24 of 33</summary>

- [next is bump](../../formalization/lean/Clock.lean#L82)
- [next in range](../../formalization/lean/Clock.lean#L92)
- [before bump](../../formalization/lean/Clock.lean#L102)
- [stamp floor](../../formalization/lean/Clock.lean#L106)
- [stamp later](../../formalization/lean/Clock.lean#L140)
- [run source](../../formalization/lean/Clock.lean#L171)
- [stamp valid](../../formalization/lean/Clock.lean#L180)
- [stamp counter](../../formalization/lean/Clock.lean#L196)
- [counter le](../../formalization/lean/Clock.lean#L212)
- [few steps](../../formalization/lean/Clock.lean#L224)
- [stamp wall](../../formalization/lean/Clock.lean#L229)
- [wall was read](../../formalization/lean/Clock.lean#L251)
- [causes earlier](../../formalization/lean/Clock.lean#L284)
- [one more fails](../../formalization/lean/Clock.lean#L329)
- [apart and set back fails](../../formalization/lean/Clock.lean#L337)
- [before 1970 fails](../../formalization/lean/Clock.lean#L344)
- [time can repeat](../../formalization/lean/Clock.lean#L378)
- [order total](../../formalization/lean/Clock.lean#L383)
- [order trans](../../formalization/lean/Clock.lean#L391)
- [order irrefl](../../formalization/lean/Clock.lean#L399)
- [edit is stamp](../../formalization/lean/Clock.lean#L404)
- [later in range](../../formalization/lean/Clock.lean#L426)
- [edit in range](../../formalization/lean/Clock.lean#L432)
- [receive is stamp](../../formalization/lean/Clock.lean#L462)

</details>

<details><summary>formalization/lean/Directory.lean: 10 of 10</summary>

- [reach mem](../../formalization/lean/Directory.lean#L29)
- [reach append](../../formalization/lean/Directory.lean#L34)
- [possible iff](../../formalization/lean/Directory.lean#L40)
- [possible same](../../formalization/lean/Directory.lean#L53)
- [sole iff](../../formalization/lean/Directory.lean#L74)
- [sole safe](../../formalization/lean/Directory.lean#L85)
- [safe le sole](../../formalization/lean/Directory.lean#L89)
- [two histories](../../formalization/lean/Directory.lean#L99)
- [no safe recovery](../../formalization/lean/Directory.lean#L103)
- [ReachF.field decides](../../formalization/lean/Directory.lean#L121)

</details>

<details><summary>formalization/lean/Files.lean: 3 of 6</summary>

- [honest step](../../formalization/lean/Files.lean#L93)
- [whole step](../../formalization/lean/Files.lean#L120)
- [lost stays](../../formalization/lean/Files.lean#L130)

</details>

<details><summary>formalization/lean/Graph.lean: 19 of 25</summary>

- [mem changes](../../formalization/lean/Graph.lean#L243)
- [midway act](../../formalization/lean/Graph.lean#L264)
- [midway all](../../formalization/lean/Graph.lean#L327)
- [le total](../../formalization/lean/Graph.lean#L345)
- [le trans](../../formalization/lean/Graph.lean#L351)
- [le antisymm](../../formalization/lean/Graph.lean#L356)
- [order le](../../formalization/lean/Graph.lean#L369)
- [order ge](../../formalization/lean/Graph.lean#L371)
- [order refl](../../formalization/lean/Graph.lean#L375)
- [order pick](../../formalization/lean/Graph.lean#L380)
- [is best congr](../../formalization/lean/Graph.lean#L398)
- [order foldl](../../formalization/lean/Graph.lean#L403)
- [order unique](../../formalization/lean/Graph.lean#L410)
- [holds empty](../../formalization/lean/Graph.lean#L418)
- [holds apply](../../formalization/lean/Graph.lean#L422)
- [holds congr](../../formalization/lean/Graph.lean#L470)
- [receive holds](../../formalization/lean/Graph.lean#L477)
- [holds exists](../../formalization/lean/Graph.lean#L593)
- [holds value](../../formalization/lean/Graph.lean#L610)

</details>

<details><summary>formalization/lean/Join.lean: 1 of 4</summary>

- [follows](../../formalization/lean/Join.lean#L71)

</details>

<details><summary>formalization/lean/Status.lean: 13 of 13</summary>

- [keeps trans](../../formalization/lean/Status.lean#L15)
- [prepares keeps](../../formalization/lean/Status.lean#L30)
- [safe iff](../../formalization/lean/Status.lean#L36)
- [monotone](../../formalization/lean/Status.lean#L60)
- [apply idem](../../formalization/lean/Status.lean#L108)
- [apply keeps](../../formalization/lean/Status.lean#L114)
- [commute iff](../../formalization/lean/Status.lean#L119)
- [top le iff](../../formalization/lean/Status.lean#L134)
- [run some](../../formalization/lean/Status.lean#L140)
- [run nil](../../formalization/lean/Status.lean#L148)
- [run none cons](../../formalization/lean/Status.lean#L150)
- [top congr](../../formalization/lean/Status.lean#L156)
- [run some congr](../../formalization/lean/Status.lean#L162)

</details>

<details><summary>formalization/lean/Sync.lean: 2 of 7</summary>

- [clean step](../../formalization/lean/Sync.lean#L148)
- [settled agree](../../formalization/lean/Sync.lean#L249)

</details>

<details><summary>formalization/test_change_sets.py: 1 of 5</summary>

- [joining devices notice lost segments](../../formalization/test_change_sets.py#L958)

</details>

<details><summary>formalization/test_graph_log.py: 4 of 4</summary>

- [operations](../../formalization/test_graph_log.py#L39)
- [ids](../../formalization/test_graph_log.py#L48)
- [generated](../../formalization/test_graph_log.py#L59)
- [round trip](../../formalization/test_graph_log.py#L69)

</details>

<details><summary>formalization/test_language.py: 2 of 2</summary>

- [the shared cases have the trees of the grammar](../../formalization/test_language.py#L16)
- [every rule occurs in a shared case](../../formalization/test_language.py#L22)

</details>

<details><summary>formalization/test_lean_clock.py: 1 of 1</summary>

- [vectors](../../formalization/test_lean_clock.py#L18)

</details>

<details><summary>formalization/test_places.py: 1 of 4</summary>

- [what makes nothing worse](../../formalization/test_places.py#L525)

</details>

<details><summary>formalization/test_reading_list.py: 7 of 7</summary>

- [haskell](../../formalization/test_reading_list.py#L23)
- [swift](../../formalization/test_reading_list.py#L48)
- [what cannot be read is an error](../../formalization/test_reading_list.py#L60)
- [a rule stands in its sentence](../../formalization/test_reading_list.py#L71)
- [code stays whole](../../formalization/test_reading_list.py#L81)
- [pages](../../formalization/test_reading_list.py#L136)
- [a missing chapter is an error](../../formalization/test_reading_list.py#L157)

</details>

<details><summary>formalization/test_requests.py: 1 of 3</summary>

- [renewing what is gone](../../formalization/test_requests.py#L191)

</details>

<details><summary>formalization/test_retiring.py: 5 of 6</summary>

- [one device](../../formalization/test_retiring.py#L427)
- [late writes](../../formalization/test_retiring.py#L431)
- [first sync](../../formalization/test_retiring.py#L434)
- [copies](../../formalization/test_retiring.py#L437)
- [joining](../../formalization/test_retiring.py#L442)

</details>

<details><summary>formalization/tla/FirstDirectory.tla: 1 of 1</summary>

- [FirstDirectory.tla](../../formalization/tla/FirstDirectory.tla#L1)

</details>

<details><summary>formalization/tla/StatusRetry.tla: 1 of 1</summary>

- [StatusRetry.tla](../../formalization/tla/StatusRetry.tla#L1)

</details>

## Everything else

<details><summary>infra/azure/tests/protection.tftest.hcl: 1 of 1</summary>

- [it exists](../../infra/azure/tests/protection.tftest.hcl#L17)

</details>

<details><summary>infra/r2/tests/protection.tftest.hcl: 1 of 1</summary>

- [it exists](../../infra/r2/tests/protection.tftest.hcl#L9)

</details>

<details><summary>infra/s3/tests/protection.tftest.hcl: 1 of 1</summary>

- [it exists](../../infra/s3/tests/protection.tftest.hcl#L10)

</details>

<details><summary>scripts/merge-test.sh: 1 of 1</summary>

- [merge-test.sh](../../scripts/merge-test.sh#L1)

</details>

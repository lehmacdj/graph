# Blobs

A **blob** is the content of a data version, stored outside the change. Its name is the 32-byte SHA-256 hash of its content, with no algorithm prefix. Set-data refers to the content by hash and size. The same content on two nodes is thus one blob.

## The local store

A blob file is written in this order, so that a file that a committed change names is complete even after a power loss:

1. Write to a temporary file in `blobs/`.
2. Flush it to stable storage (`F_FULLFSYNC` on Apple platforms).
3. Rename it to `blobs/<aa>/<hash>`.
4. Flush `blobs/<aa>/` and `blobs/`, so that the rename is durable. `blobs/` is flushed even if `<aa>` was there already, since another program may have just created it without having flushed that yet.
5. Check, inside the transaction that refers to the blob, that the graph's path still leads to the database file that this program has open.
6. Only then commit that transaction.

- A program that stores several files does each step for a whole group before it goes on to the next, so that one full flush serves them all. No file gets its name before its content is on stable storage. An import into a new graph, a backup and a rebuild into a new directory are the exception: they build a hidden directory that nothing else opens, and may flush all of it at the end, before it gets its own name. A kill can leave the temporary files of one group.
- The check in step 5 is for a program that keeps a graph open, such as the app or the REPL of `ge`, while the user moves the directory away and puts another graph in its place. The database that is open moves with the directory, but the file would go to the other graph, and the edit would lack its data. If the check fails, the program refuses the edit with a readable error (`graph-moved`), and the graph has to be opened again. A move after the check takes the file along. Writing through an open handle of the directory instead would need a version of its own of every file operation in both programs. [AGENT CHOICE: moved-directory-check] The engine checks in the same way before it records a downloaded file or change as received.
- Blob files are immutable. To edit data, for example with `vi`, a program edits a copy and stores the result as a new blob.
- The hash alone decides whether a file is right. If a version without inline content names a hash with the wrong size, readers accept the file and use its real length once they have it.
- A file whose content doesn't match its name counts as absent, for uploads, wants and readers alike, and is replaced.
- Programs stream blobs. They never hold a whole blob of more than 1 MiB in memory. `ge` does in two cases: what it fetches from a URL, and the text of a label that `vi` has saved, since composing it (NFC) takes all of it. [AGENT CHOICE: blobs-held-whole]
- A failed command may leave a blob file that nothing refers to, and so may a URL import. The command must not delete it: the engine or the app may be about to refer to it, and GraphKit doesn't check the file again inside its write transaction. These files cost only space. `ge` checks whether it may write before it reads a file or fetches anything, which avoids most of them.

## Inline content and references

A set-data may carry its content inline, of any size that the item cap allows (see Operations: Limits). A version with inline content needs no blob. Clients read the content from `data.inline` if it is there, and from the blob otherwise. They use inline content only if its bytes give the hash. If they don't, clients say that the data is damaged in the database and that a rebuild helps (`inline-data-damaged`), and neither show, copy nor keep it. If several current versions have the same content, clients use one whose inline bytes are intact. If all of them are damaged, a blob file with the hash isn't used instead: it may be missing, and a copy that has only the hash would replace bytes that a rebuild brings back. [AGENT CHOICE: intact-version]

- A set-data of a current version that has a hash and no inline content promises that the version's blob is in the bucket. A writer must upload the blob first if it writes such a set-data. This holds whatever the size of the content.
- Writers include inline content by default when the content is at most 1 KiB. This is a writer's convention, not part of the protocol. It covers copies by hash too: `mg`, `sd p`, `swd p` and `split` take the content from the source's `data.inline`, so they don't read a blob.
- Writers refer to a hash only if they hold its blob or if the hash is current. Either way the promise above holds: a writer that holds the blob uploads it before the change, a copy of a version with inline content carries that content, and the change that made any other hash current gave the same promise.
- Version 1 has no stricter rule for writers: if a device had to hold every blob that it refers to, a photo node couldn't be copied offline while the photo isn't on the phone. [AGENT CHOICE: blob-collection-fence]

## Uploading

A blob that a change names must be uploaded before the segment that holds the change, so that a device that gets the change can fetch its blob. This also holds for a segment that is sent again after a refusal, and in a repair, and the check is repeated each time. It covers every blob named, not only those of current versions. Otherwise, a replaced version's content might never reach the bucket and could be lost when its device removes its copy. Inline content is never uploaded as a blob by default.

The engine checks with HEAD which blobs of the changes that aren't sent are missing, and uploads them beside its other work. A change is taken into a segment only once its blobs are there, and other changes go on without it (see Discovery and upload). So a file that takes hours to upload holds up neither discovery nor other edits. [AGENT CHOICE: files-beside-changes] The name is the blob tag (see Encryption).

- **Checking content.** The engine computes the SHA-256 hash of the bytes as it seals them. If the result isn't the expected hash, it abandons the upload and treats the file as absent.
- **Missing everywhere.** A blob that a change names, that this device doesn't hold and that the bucket lacks doesn't stop the segment. Whoever wrote the change, the engine adds a `file missing` notice when it sends it: this device has no intact copy of the file, the bucket lacks it, and running `ge sync repair` on the other devices brings it back if one of them has it. The same notice covers a file that this device wants and that the bucket turns out to lack. One notice covers all such files, with their number and the first nodes. It goes when the bucket has them. If one of them turns up here later, for example because the user added the same file again, the engine uploads it: it looks for them here before it sends a segment that names them, at each discovery, and before this device retires. A file that came from another device, that the bucket has lost and that nobody here has wanted gets no notice. If the same content is stored here again, only a repair uploads it. [AGENT CHOICE: missing-file-notice] Readers that want the blob get a readable error saying that its data is missing.
- **Can't be read.** A file that exists but can't be read, because of permissions or an I/O error, isn't lost. The upload fails and is retried with backoff, and an `upload blocked` notice names the file and the error. Only the changes that need this file wait, since uploading them without it would lose data on other devices although it still exists here. Other changes go on. On other devices, this one can then show as missing or not sent yet (see Discovery and upload: What the bucket lacks). [AGENT CHOICE: held-back-changes] The notice says that the engine tries again by itself, that what keeps the file from being read has to be corrected if that lasts, since this may be the only copy, and that deleting the file lets the changes go without it.
- **Junk in the remote.** Only a device that wants the blob notices it, after two downloads about a second apart (see Encryption: Sealing and opening in pieces). The error names the object, and says: if the file still opens on another device, delete the object in the bucket, then run the repair on that device. [AGENT CHOICE: junk-blob-advice] A repair can only send an intact file, and every program compares a file with its hash before it opens it. Otherwise delete nothing, since the object may be all that is left of the file, or only the downloads of this device may be damaged. [AGENT CHOICE: junk-blob-advice]
- **Wanted, but can't be read here.** The engine fetches the file again, and puts the copy in its place only once it is checked against its hash. Until then the unreadable file stays untouched, since it may be the only copy, such as one that isn't uploaded yet. Before the engine asks the bucket for any file, it looks whether the folder for it can be written: otherwise it would download the whole file for nothing at each try. [AGENT CHOICE: replacing-unreadable-files]
- **Of no use here or there.** If the bucket has only junk for a wanted file, or if a file here can't be read and no copy can take its place, a `file unusable` notice says what is wrong on each side, since nobody may be waiting who would see the want's error. Such a file isn't missing, so it gets no `file missing` notice. One notice covers up to 100 of them, with their number, the first nodes and the error of the first file. It goes when they are here, when nobody wants them any more, or when the bucket turns out to lack them and nothing of them is here, which `file missing` then says. Once the user has dismissed it, it comes back only for another file. [AGENT CHOICE: unusable-file-notice] The device remembers longer than the notice that the bucket's object is of no use, since a good copy that came from elsewhere must then stay here (see Removing downloaded files). [AGENT CHOICE: unusable-file-notice]

### Blobs the remote lacks

The repair also puts back lost blobs, those whose changes are still in the bucket included (see Rebuilding and recovery: The repair). It lists `blobs/v1/` once, without checking each blob with HEAD. So it doesn't notice a stored file that is damaged. The error of a want for such a file says what to do (see Junk in the remote, above). A device downloads only the blobs that it wants, so only some devices may hold a lost one. The repair therefore ends by saying how many blobs of current versions the bucket still lacks.

A file that nothing names is never uploaded, since failed commands and URL imports leave such files. This includes files that only a change names which waits for an update: a repair after the update uploads them.

Uploading blobs doesn't delay discovery or other changes. Each blob has its own backoff, doubling from 30 seconds to an hour. The engine uploads up to four blobs at a time, of which at most one is over 16 MiB. When it flushes before it stops, it still sends small blobs, those of up to 1 MiB, at most 200 of them and 8 MiB together, and doesn't wait for larger ones. Up to four of these go beside the blobs that are already on their way. [AGENT CHOICE: files-beside-changes] If the connection is lost, a blob of over 16 MiB is sent again only after its backoff, and then only if a HEAD doesn't find it, since each time sends the whole blob. [AGENT CHOICE: files-beside-changes]

**Files above 20 MB wait for Wi-Fi.** On mobile data, the engine uploads no file above 20 MB (20,000,000 bytes of content), and the user can send those that wait all the same. A personal hotspot counts as mobile data, on a Mac too. Low Data Mode counts as well. [AGENT CHOICE: large-uploads-wait] Low Power Mode holds up no upload. [AGENT CHOICE: large-uploads-wait]

- **One limit.** It is the one up to which opening a node downloads its data by itself (see Imports, types and migration). [AGENT CHOICE: large-uploads-wait] Everything else goes over any connection, a large segment too. [AGENT CHOICE: large-uploads-wait]
- **Changes wait with their files,** as with any file that isn't uploaded yet. So an import, which is one change, waits as a whole if one of its files is that large. [AGENT CHOICE: large-uploads-wait] To send the change without the file was rejected, since other devices would take the file for lost. [AGENT CHOICE: large-uploads-wait] Other changes go on, later ones of the same node included. [AGENT CHOICE: large-uploads-wait]
- **A file on its way is cut short** when the connection becomes one of these, and begins anew on Wi-Fi, since each upload is one request. [AGENT CHOICE: large-uploads-wait] The engine goes on by itself when the system says that the connection has changed. [AGENT CHOICE: large-uploads-wait]
- **The engine first asks the bucket for the file,** with the HEAD that it makes anyway, and seals the file only once it may go. [AGENT CHOICE: large-uploads-wait] If the bucket has it, nothing waits. [AGENT CHOICE: large-uploads-wait]
- **Until it is known how the device is connected,** these files wait too. [AGENT CHOICE: large-uploads-wait] A sync that has to end waits at most a second for the system to say it. [AGENT CHOICE: large-uploads-wait]
- **A file that the bucket refuses for its size** doesn't count as waiting for Wi-Fi, since that wouldn't help it. Its notice stays. [AGENT CHOICE: large-uploads-wait] It is sent again only on Wi-Fi. [AGENT CHOICE: large-uploads-wait] An engine that begins anew doesn't know of the refusal, so the file counts as waiting until it was tried once more, which also helps if the bucket takes larger files by then. [AGENT CHOICE: large-uploads-wait]
- **A `file:` bucket** needs no connection, so nothing waits there. [AGENT CHOICE: large-uploads-wait]
- **It is no error.** The status says what waits. It gives the number of the changes, and the number and the size of the files, also while it isn't known how the device is connected. [AGENT CHOICE: large-uploads-wait] That an import waits as a whole is said beside it, whether or not there is one, since one change can hold thousands of nodes. [AGENT CHOICE: large-uploads-wait] No command that begins such an upload counts as a permission, a repair or a move included, since none of them says how much it sends. [AGENT CHOICE: large-uploads-wait]
- **`meta.send_anywhere`** holds the user's permission, so that it outlasts the engine. It is the number of the newest change at that moment, and lets go every file that a change up to this number names, and those that no change waits for since they turned up here again. [AGENT CHOICE: large-uploads-wait]
  - It is another permission than `load_anywhere`, since downloads can be many GB that nobody waits for. [AGENT CHOICE: large-uploads-wait]
  - Files that a repair or a move sends count by the changes that name them, which are old ones. So a permission that is given once the repair or the move is asked for covers all that it sends, also what it finds only later. [AGENT CHOICE: large-uploads-wait]
  - The engine deletes it once all changes up to this number are sent, except those with a notice that they can't be, no repair goes on, and no such returned file is left that could be sent. [AGENT CHOICE: large-uploads-wait] So it covers neither a later film nor a later repair. It deletes only the number that it read, so a permission that is given again meanwhile stays. [AGENT CHOICE: large-uploads-wait]
  - The app takes back one that the user gave only for the removal of the graph, if the graph stays. What was allowed before or since stays allowed. [AGENT CHOICE: large-uploads-wait] A file on its way is cut short then, as when the connection changes. [AGENT CHOICE: large-uploads-wait]
  - Whoever asks for a repair, a move, a merge or a switch to synced deletes it, since each of them can send far more than the user agreed to. [AGENT CHOICE: large-uploads-wait] So the user has to agree anew, also to what was still to be sent. [AGENT CHOICE: large-uploads-wait]
  - A rebuild in place keeps it, since the changes keep their numbers. [AGENT CHOICE: large-uploads-wait] A graph that is rebuilt into another directory has none, since its changes have other numbers, and the permission could let go what nobody was asked about. [AGENT CHOICE: large-uploads-wait]
- **A repair goes on with the other files,** and ends only once these are sent. [AGENT CHOICE: large-uploads-wait]

**If the bucket takes no blobs,** because it can't be reached, or refuses them all, they aren't all tried again and again, since each try reads, seals and sends a whole one:

- Once three blobs have failed since the last one got there, for reasons that aren't about one blob, no further blob begins until a pause is over, or a segment was sent. One or two that always fail pause nothing, since the reason can be theirs although it looks like the bucket's, such as a 400 for a large one. [AGENT CHOICE: pause-of-blob-uploads]
- The pause is 30 seconds, and doubles up to an hour. Then up to four blobs are tried, at most one of them over 16 MiB. Smaller ones go first, unless they have failed. Those that began before the pause aren't waited for. Once one gets there, all others may go. One that a listing or a HEAD finds there doesn't count, since that takes only the permission to read. If only one were tried, each that always fails would take a pause of up to an hour from the others. [AGENT CHOICE: pause-of-blob-uploads]
- If a change that was made during the pause names a new blob, that is tried at once, one at a time, since the pause can come from three that always fail. Once one of them fails, only those of later changes are, so an import of thousands at once tries one, and a first upload none. [AGENT CHOICE: pause-of-blob-uploads]
- A discovery that succeeds after one that failed ends the pause too. Any other one doesn't, since a credential may still read and no longer write. [AGENT CHOICE: pause-of-blob-uploads]
- A blob of over 16 MiB whose sending was cut off keeps its own backoff then. Such a discovery says that the bucket can be reached, not that the connection holds long enough, and each try sends the blob from its beginning. That stays so if a HEAD fails later, but one that has failed only at the HEAD doesn't wait. [AGENT CHOICE: cut-off-large-blobs]
- When a person asks for a look, who may just have corrected the bucket, one blob is tried at once, although a pause or its own backoff isn't over. If that fails, both go on as they were. Otherwise all may go. The app's own look at a return does none of this, since it comes many times a day, and each try can send a whole blob. [AGENT CHOICE: pause-of-blob-uploads]
- A flush before the engine stops doesn't wait for the end of a pause, since that would hold up a note for no other reason than an earlier failure. It sends no more once three blobs have failed so. [AGENT CHOICE: pause-of-blob-uploads]
- Blobs that have failed go behind all others, so that some that always fail don't hold up the rest. [AGENT CHOICE: pause-of-blob-uploads]
- That a blob can't be sealed because of the engine's cache, as on a full disk, counts like a failure of the bucket, since all blobs need the cache. [AGENT CHOICE: pause-of-blob-uploads]
- The status says such a failure of a blob until the blob's own backoff is over, and longer only while the bucket takes no blobs, or once the blob has failed three times. After a short loss of the connection, a blob that failed waits behind all others, which can take days, and they show that the bucket can be reached. That somebody comes back to the app changes nothing in it, or a failure of many days would look new each time. [AGENT CHOICE: pause-of-blob-uploads]
- A blob of more than 1 MiB is sealed only after the bucket has answered a HEAD for it. Otherwise each try without a connection would write it to the disk once more. [AGENT CHOICE: pause-of-blob-uploads]

## Large blobs

Version 1 doesn't chunk data.

Both writers refuse content above 4 GiB (4,294,967,296 bytes) before they store it, with a readable error that keeps the code `blob-too-large`. `:import` of a folder looks at the size of every file first, and refuses the whole import, naming each such file, before it stores anything. This applies to local graphs too, since they may be synced later. Version 1 uploads each blob in one request. With padding and the envelope, the largest blob stays below R2's 5 GiB limit for one request. Otherwise, a larger file could be written locally and could then never be uploaded. Readers don't enforce this limit. [AGENT CHOICE: blob-size-limit]

## Wants and pins

On a synced device it is normal for a blob to be missing. The app shows it as available remotely until it arrives. A client asks the engine for it with a row in `blob_want`. On a local graph, a missing blob is damage, and reading it gives a readable error.

A row in `blob_want` holds a client's want, a pin, or both. `pinned` has these bits, which can be combined:

| Bit | Reason |
|---|---|
| 2 | pinned: the device keeps all files, or this one belongs to a node that it keeps (see Keeping nodes) |
| 4 | wanted by a client until it is stored |

Every row has at least one bit set. A blob that is neither pinned nor wanted has no row. Inline content is never wanted as a blob.

**Wanting a blob:**

1. A client registers for the change notification. It must do this before it commits the want.
2. It upserts the row with `pinned = pinned | 4`, sets `wanted_at`, clears `error`, and sets `attempts` to 0. It then posts the notification. Wanting a blob again this way is also how a client retries after an error.
3. It checks the state once, and then after each notification, until the blob file exists, the row records an error, or 30 seconds have passed. `ge` registers with `notify_register_file_descriptor`, so it can wait in GHC's I/O manager.

- If no engine is running, the client fails at once: "can't download the data: the sync service isn't running" (`sync-service-not-running`). The want stays, so the next engine that runs downloads the blob.
- If the engine stops while the client waits, the client waits for the hand-over time (see Processes on one device). If the blob still hasn't come and no engine holds the lock, it fails: "the sync service stopped before it downloaded it" (`sync-service-stopped`). If another engine holds the lock, the client goes on waiting for it.
- The app waits 2 seconds instead, since its own engine may just be starting, and then says that sync isn't running (`sync-service-not-running`), whether or not an engine was there before. [AGENT CHOICE: engine-wait-in-the-app] It goes on following the file, and shows it as soon as it comes.
- A timeout or a recorded error fails with a readable message that keeps the underlying error.
- Wanting is a write, so clients can't want blobs while `maintenance` is set.

A reader that displays label texts doesn't wait for missing ones (see Labels and system nodes). Label texts have no pin of their own.

**Serving wants:**

- The engine serves rows with bit 4 first, newest first, whether or not they are pinned. Then it serves the other pinned rows, oldest first. So a client never waits behind thousands of pinned blobs.
- When the blob is stored, the engine deletes a row that lacks bit 2. On a pinned row it sets `present_at` and clears bit 4.
- If a want fails, the engine records the error. If it has no usable key, or can't reach the bucket to find it, it records that as the error of the clients' wants, so that they don't wait in vain. The wants stay. A pinned file is tried again with backoff, doubling from 30 seconds to an hour. The engine keeps this schedule in memory, so after a restart it tries once at once.
- **If the bucket can't be reached,** a client's want records that at once, and the file is tried again after 5 seconds, then after twice as long each time, up to a minute, and at once when the bucket has answered something. After about 20 failures in a row, no more pinned files are requested until the next discovery that succeeds. A request that got no answer counts against its file only if the file's try before got none either and the bucket has answered something in between: a file, a part of one or a whole discovery. Until there is such an answer, a pinned file isn't requested again. So a lost connection counts against no file, and one that always fails doesn't use up the connection.
- **1 GB of the disk stays free of pinned files.** The database needs space too, and on an iPhone a full disk stops every app from saving. While less is free, no pinned file is requested. A large one is begun only if all of it fits, with the others that are under way, and is given up if the space goes meanwhile. Smaller ones go on. Each time that the engine looks for files to fetch, as after every discovery, it looks at the disk again. A client's want isn't held up: somebody waits for that file, and a full disk fails it with a readable error. The status says it (`not-enough-space`). The free space is what the volume says, without what the system could delete, so an iPhone can refuse a little early. [AGENT CHOICE: space-left-free]
- **Pinned files wait for Wi-Fi.** While the system calls the connection expensive or constrained, as with mobile data, a personal hotspot or Low Data Mode, the engine requests no file that only a pin wants. Nobody waits for these, and they can be many GB. What a client wants, label texts included, and everything else that the engine receives uses any connection. Of what it sends, only files above 20 MB wait (see Blobs the remote lacks). A large file stops before its next part then, and goes on later where it stopped. The engine goes on by itself when the system says that the connection has changed.
  - **In Low Power Mode on battery they wait too,** also on Wi-Fi, until the mode is off or the device is plugged in. [AGENT CHOICE: waiting-for-power] Everything else goes on, as on mobile data. [AGENT CHOICE: waiting-for-power] The mode alone isn't enough, since a Mac can be in it all the time and would never get its files. [AGENT CHOICE: waiting-for-power]
  - The user can let the files load all the same, when they turn the setting on. One permission holds for both reasons, so the app says that it also covers mobile data if only Low Power Mode is in the way. [AGENT CHOICE: waiting-for-power] That lasts until this loading is done or the setting is turned off.
  - `meta.load_anywhere` holds this permission, so that it outlasts the engine, which on an iPhone ends whenever the user leaves the app. A client writes it together with `pin_all` or a new kept node, and the engine deletes it once it has asked for every pinned file, none of those left failed in a way that can pass by itself, and the device has read the whole history. A file that the bucket lacks or refuses, or that doesn't fit on the disk, doesn't keep it, since files that are added later would load over mobile data then. One that gets no answer, a cut-off one or a server error keeps it, for ever if that never ends, since the engine can't tell that from trouble that passes. If the engine stops asking because the disk is full, it deletes it at once. The engine deletes only the value that it read before it looked for files, so one that the user gives meanwhile stays. A database that is restored to another device brings the permission along. That isn't prevented, since nothing tells a copy (see Copies and device identity), and it ends with that loading. [AGENT CHOICE: loading-anywhere]
  - The graph's status says how many files wait and for what, and not as an error. Those that wait for both reasons are counted once. [AGENT CHOICE: waiting-for-power] It doesn't count those of which the bucket is known to have no usable copy, since the permission wouldn't bring them. On a retired device, which loads nothing, none waits. What failed before is tried at once on the next connection, except a file that the bucket lacks or has only as junk, which keeps its time. [AGENT CHOICE: waiting-for-wifi] Without a connection, and until the system has said how the device is connected, no pinned file is requested either, since the next connection can be mobile data. [AGENT CHOICE: waiting-for-wifi] A `file:` bucket needs no connection, so nothing waits there. [AGENT CHOICE: waiting-for-wifi]
- **The graph's status says why pinned files don't come,** also if discovery works and only files get no answer. It is one of the graph's errors, of the kind `downloads`. [AGENT CHOICE: errors-of-downloads]

**Pins.** `meta.pin_all` is a setting of the device that clients write. While it is on, the engine adds wants with bit 2 for the blobs of versions that arrive. When it is turned on, the engine does the same for every version in the log, replaced ones included, so that this device then holds all that the graph ever named. That holds each time it is turned on, also shortly after it was turned off. The engine only looks whether a file is there, and makes its name durable before it sets `present_at`: a program that was killed may have left a name that a power failure would take away. It doesn't check the content, since that would mean reading every file at each start. A damaged one is found when a program reads it, and by `ge backup`. **Files that have disappeared:** when an engine starts, and when a client turns the setting on, also if it is on already, `present_at` is cleared for each file that isn't there any more, so that the engine downloads it again. Until then, `present_at` tells `ge fsck` and `ge backup` that this device had the file, so neither takes its absence for a download that hasn't ended. A running engine doesn't look for such files, since that would mean asking for every file again and again. [AGENT CHOICE: files-that-disappeared] Files that only a change waiting for an update names can't be known, so the program says how many such changes there are. [AGENT CHOICE: pinning-commands] Turning the setting off clears only bit 2. The row is deleted only when no bit is left, so a client's want survives. The engine then sets the bit again for the files of kept nodes. The command and the switch are in Commands and configuration.

## Keeping nodes

A device can keep nodes: it downloads their files by itself, and they stay when the user removes downloaded files (see Removing downloaded files). Each device has its own list of kept nodes, so a small iPhone doesn't get what an iPad wants.

**What keeping a node covers:** the current data of the node, and that of each node that a live edge leads to from it, under any label. So a kept tag covers what is tagged, also what gets the tag later, and a kept photo covers the photo. It goes one step and no further, since links also lead back and across, and one tap could then mean the whole graph.

- If data is in conflict, each of its current versions counts. Replaced versions don't. [AGENT CHOICE: what-is-kept]
- A kept node that was merged away stands for its survivor, like any stored id of a stub (see Commands that rearrange facts: Stubs). One that was deleted covers nothing, and the app still lists it, so that the user notices and can take it off. [AGENT CHOICE: what-is-kept]

**The system node `offline` is kept by default on every device.** It is a tag (see Labels and system nodes: The tag `offline`), so a node that gets it on one device is on all of them. Each device can take it off its own list.

**A node that is tagged `#offline` counts as kept itself** on each device that keeps `offline`, so with the nodes that it links to. [OPEN: what-offline-covers]

**The list is `meta.keep`,** a JSON array of node ids, ascending, that clients write. Without the key, the device keeps `offline` and nothing else, so a database needs no migration for the default. Once the user has changed the list, it names every kept node, `offline` included if the device still keeps it, and `[]` means none. A setting of its own for `offline` would be a second thing that says what is kept. [AGENT CHOICE: list-of-kept-nodes]

**To the engine, a kept file is a pinned one.** It makes bit 2 match when it starts, and after every change of the list, of `pin_all` and of the graph, whichever program made it. It sets the bit for each file that a kept node covers, and while the device doesn't keep all files, it clears the bit of every other. [AGENT CHOICE: kept-files-are-pinned]

- So all that is said of pinned files holds for them: the order, the tries, the wait for Wi-Fi and for power, `load_anywhere`, the 1 GB that stays free, and files that have disappeared. [AGENT CHOICE: kept-files-are-pinned]
- A bit of its own would only let them come before the others while the device also loads all files, and an older `ge fsck` would take it for damage. [AGENT CHOICE: kept-files-are-pinned]
- **Ending a keep deletes nothing.** The files stay until the user removes downloaded files. [AGENT CHOICE: kept-files-are-pinned]

**What is tagged on another device loads without a question,** also if it is many GB. It waits for Wi-Fi and for power, and stops while less than 1 GB of the disk is free, which the status then says. [AGENT CHOICE: kept-without-a-question] The user can then take `offline` off this device's list, or the tag off the node, and remove downloaded files. A size limit would leave out files that somebody expects to have offline. [AGENT CHOICE: kept-without-a-question]

## Fetching

- The engine looks for a blob under `blobs/v1/<blob tag hex>`, computed with the graph's name key.
- It opens the object while streaming it, and writes each opened chunk to a temporary file in `blobs/`. Before it renames the file, every chunk must have been opened and its padding checked, and the content's hash must match. Then it makes the file and its name durable, as for other blob files.
- The engine fetches an object with one GET, or with ranges that all carry `If-Match` with the first response's ETag. Otherwise, one file could mix bytes from two writes of the object.
- **Several files at once.** The engine fetches several files at the same time, with up to 52 connections to a host for everything that it does. That is as many as it makes requests at once, since one that waits for a connection can run out of time. Those that have arrived are stored as a group: all their contents are durable before the first name, and all names before the transaction that marks them. A client's file goes first, and is stored without waiting for a group. [AGENT CHOICE: parallel-fetches]
- **Going on after a stop.** An object of over 1 MiB comes in parts of 4 MiB. What has arrived of it stays when the download stops, also when the program is killed, and the next engine fetches only the rest, and the first chunk again. Otherwise a file that takes longer than one visit to the app would never arrive on an iPhone. [AGENT CHOICE: resumed-downloads]
  - The temporary file holds the opened content. Its name has the hash of the blob, and its length, with zeros for the padding, tells where to go on. Nothing else is stored that could disagree with it after a crash. The length grows only when a chunk has been opened and its padding checked, so no later engine has to do that again. [AGENT CHOICE: resumed-downloads] Keeping the object's sealed bytes and opening them at the end was rejected: the disk would have to hold the file twice, and junk would show only after the whole download.
  - If the object has another ETag by then, the download goes on all the same: another envelope of the same content has the same chunks, and what is here is opened already. [AGENT CHOICE: resumed-downloads]
  - Nothing of the file is read when a download goes on, since reading several GB could take a whole visit. When the last chunk is open, the engine cuts the file to the content's length, which the first chunk tells, and hashes all of it from the disk. Nothing writes to it from then until it is renamed, and the engine holds a lock on it. So the bytes that are checked are those that get the name, also after a crash or a power failure that tore the file. [AGENT CHOICE: resumed-downloads]
  - If that hash is wrong, either the file here was torn or the object is junk. The engine empties the file, notes in its name that it begins anew, and downloads everything again. If the hash is wrong again, the object counts as junk. [AGENT CHOICE: resumed-downloads] Without the note, an object with other content that takes several visits would be downloaded for ever without an error, as no engine would know of the time before.
  - A chunk that doesn't open counts as junk at once, and what was kept stays for the second try. [AGENT CHOICE: resumed-downloads] Otherwise a file that takes several visits, with a damaged chunk near its end, would be downloaded for ever too.
  - The engine deletes the temporary file of a blob that nobody wants any more, that the bucket lacks or has only as junk, or that can't be written. It deletes all of them when the graph goes to another bucket or the device is retired. While less than 1 GB of the disk is free, or the rest doesn't fit, it deletes those that no client waits for, since they may be what fills the disk. [AGENT CHOICE: resumed-downloads]
- An object that fails as junk is fetched a second time. If that fails too, the want records the error of Encryption: Sealing and opening in pieces, which names the object and says what to do, and is tried again with backoff. Another key is never tried, because the header names the key to use (see Encryption).

## Removing downloaded files

Version 1 deletes no change, and nothing in the bucket. But a device can delete its own copies of files that the bucket has, to free space. Such a file is then one that isn't on this device, and comes back when it is opened (see Wants and pins).

**Files go only when the user asks for it.** Nothing removes them by itself, neither after some time nor when space gets short. **The bucket may then hold the only copy of a file.** The app says so before it removes anything (see Commands and configuration: Settings in the app).

**Only an iPhone and an iPad remove files so far,** since there the app runs the engine itself. So nothing is stored for it, neither a request nor a report, and a removal that was interrupted goes on only when the user taps again. [AGENT CHOICE: removal-only-on-ios] On a Mac, the engine is in another program, and a running `ge backup` relies on files that stay. [AGENT CHOICE: removal-only-on-ios]

**The bucket is asked first.** A copy is deleted only if a listing of `blobs/v1/`, made after the tap, has the object of the file, with the length that sealing a file of this length gives (see Encryption). [AGENT CHOICE: proof-before-removal]

- Nothing else counts: not that all changes are sent, not the mark that leaves a file out of the iPhone's backup, not what another device says, and not an earlier listing. The bucket could have been deleted since, and this copy could be the last. So removing files needs a connection, and a request for each 1,000 files of the graph. [AGENT CHOICE: proof-before-removal]
- The length shows an object that was cut short. It doesn't show one of the right length with damaged content: only a download would, which costs as much as the file. [AGENT CHOICE: proof-before-removal]
- So a file stays if it isn't uploaded yet, if the bucket refuses it, or if nothing names it, since such a file is never uploaded. [AGENT CHOICE: proof-before-removal]

**These stay too,** whatever the bucket has:

- the files of kept nodes, which is what keeping means (see Keeping nodes);
- a file of which this device knows that the bucket's object is of no use, since a repair may need this copy: one in `sync_state.unusable_files`, where it stays when a good copy comes from elsewhere; [AGENT CHOICE: files-that-stay]
- the current data of a node that labels an edge, so that lists can be read offline; [AGENT CHOICE: files-that-stay]
- a file that wasn't found here at the tap, since somebody may be about to open it. [AGENT CHOICE: files-that-stay]

All others go, those of replaced versions included. [AGENT CHOICE: files-that-stay]

**After a removal, a look before a move or a merge no longer counts** (see Rebuilding and recovery: Before a graph leaves a bucket), and the move or the merge looks again. Otherwise the files could go after the look has found them all here. The new bucket would then get the changes without them, and the old one, which the user may delete, would have the only copies. `ends` in `formalization/lean/Files.lean` is this rule. [AGENT CHOICE: removal-ends-a-look]

In the app, no look has to be repeated for this, since it keeps the two apart: for each graph, no removal runs between the start of such a look and the end of the move or the merge. [AGENT CHOICE: removal-ends-a-look] That holds in the whole app, whichever window asks, since an iPad can show two, and also for a removal that is under way when the look is to start. [AGENT CHOICE: removal-ends-a-look] Whichever comes second is refused, and the app says why. [AGENT CHOICE: removal-ends-a-look]

**A removal is a part of the engine's run.** [AGENT CHOICE: steps-of-removal] It holds that engine and its lock until its last page, ends with it, and is never handed to the next engine. [AGENT CHOICE: steps-of-removal] So the graph can't go to another bucket meanwhile. [AGENT CHOICE: steps-of-removal]

**How it goes.** The app refuses, and says what has to end first, unless all of this holds: [AGENT CHOICE: steps-of-removal]

- the device doesn't keep all files; [AGENT CHOICE: steps-of-removal]
- the engine may upload, and neither a pause nor a recovery's mark stops it; [AGENT CHOICE: steps-of-removal]
- the database is at the place that the engine lists, since an engine also exists if the configuration entry names another place. Only its cycle refuses that, and the removal would go by a bucket that this graph isn't in; [AGENT CHOICE: steps-of-removal]
- a repair, if one is under way, knows already which files the bucket lacks; [AGENT CHOICE: steps-of-removal]
- `unusable_files` has room left. Once it is full, objects of no use may be missing in it, and the removal could take the only good copy of one. [AGENT CHOICE: steps-of-removal]

Then the engine notes which files are here, with their blob tags, and lists the bucket after that. For each page of the listing, one write transaction does all of this: [AGENT CHOICE: steps-of-removal]

1. It ends the removal unless all of that still holds, also that the database is still at the place that was listed. Of a pause and a recovery's mark only the configuration entry tells, so it reads that too. [AGENT CHOICE: steps-of-removal]
2. It works out which files of the page stay. It takes the kept nodes from `meta` and the tables, not from the rows of `blob_want`, which lag behind when a node was kept a moment ago. [AGENT CHOICE: steps-of-removal]
3. It deletes the others, each as a whole, with their rows of `blob_want`. A row that says that the file is here would make the next engine fetch it again. [AGENT CHOICE: steps-of-removal]

- If the listing fails, the app says why. What earlier pages had proved is gone by then. [AGENT CHOICE: steps-of-removal]
- A view that has the file open reads it to the end, and its space is free after that. One that opens it later finds no file, and asks for it like for any that isn't on this device. [AGENT CHOICE: steps-of-removal]
- An edit that refers to the content at that moment needs no lock. If it found the file here and the file then goes, its change names one that the bucket has, which is all that the change promises (see Inline content and references). [AGENT CHOICE: steps-of-removal]

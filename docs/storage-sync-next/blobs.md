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
- Programs stream blobs. They never hold a whole blob of more than 1 MiB in memory. `ge` does in two cases: what it fetches from a URL, and the text of a label that `vi` has saved, since comparing it with its composed form (NFC) takes all of it. [AGENT CHOICE: blobs-held-whole]
- A failed command may leave a blob file that nothing refers to, and so may a URL import. The command must not delete it: the engine or the app may be about to refer to it, and GraphKit doesn't check the file again inside its write transaction. These files cost only space. `ge` checks whether it may write before it reads a file or fetches anything, which avoids most of them.

## Inline content and references

A set-data may carry its content inline, of any size that the item cap allows (see Operations: Limits). A version with inline content needs no blob. Clients read the content from `data.inline` if it is there, and from the blob otherwise. They use inline content only if its bytes give the hash. If they don't, clients say that the data is damaged in the database and that a rebuild helps (`inline-data-damaged`), and neither show, copy nor keep it. If several current versions have the same content, clients use one whose inline bytes are intact. If all of them are damaged, a blob file with the hash isn't used instead: it may be missing, and a copy that has only the hash would replace bytes that a rebuild brings back. [AGENT CHOICE: intact-version]

- A set-data of a current version that has a hash and no inline content promises that the version's blob is in the bucket. A writer must upload the blob first if it writes such a set-data. This holds whatever the size of the content.
- Writers include inline content by default when the content is at most 1 KiB. This is a writer's convention, not part of the protocol. It covers copies by hash too: `mg`, `sd p`, `swd p` and `split` take the content from the source's `data.inline`, so they don't read a blob.
- Writers refer to a hash only if they hold its blob or if the hash is current. Either way the promise above holds: a writer that holds the blob uploads it before the change, a copy of a version with inline content carries that content, and the change that made any other hash current gave the same promise.
- Version 1 has no stricter rule for writers: if a device had to hold every blob that it refers to, a photo node couldn't be copied offline while the photo isn't on the phone. [AGENT CHOICE: blob-collection-fence]

## Uploading

A blob that a change names must be uploaded before the segment that holds the change, so that a device that gets the change can fetch its blob. This also holds for a segment that is sent again after a refusal, and in a repair, and the check is repeated each time. It covers every blob named, not only those of current versions. Otherwise, a replaced version's content might never reach the bucket and could be lost when its device evicts it. Inline content is never uploaded as a blob by default.

The engine checks with HEAD which blobs of the changes that aren't sent are missing, and uploads them beside its other work. A change is taken into a segment only once its blobs are there, and other changes go on without it (see Discovery and upload). So a file that takes hours to upload holds up neither discovery nor other edits. [AGENT CHOICE: files-beside-changes] The name is the blob tag (see Encryption).

- **Checking content.** The engine computes the SHA-256 hash of the bytes as it seals them. If the result isn't the expected hash, it abandons the upload and treats the file as absent.
- **Missing everywhere.** A blob that a change names, that this device doesn't hold and that the bucket lacks doesn't stop the segment. Whoever wrote the change, the engine adds a `file missing` notice when it sends it: this device has no intact copy of the file, the bucket lacks it, and running `ge sync repair` on the other devices brings it back if one of them has it. The same notice covers a file that this device wants and that the bucket turns out to lack. One notice covers all such files, with their number and the first nodes. It goes when the bucket has them. If one of them turns up here later, for example because the user added the same file again, the engine uploads it: it looks for them here before it sends a segment that names them, at each discovery, and before this device retires. A file that came from another device, that the bucket has lost and that nobody here has wanted gets no notice. If the same content is stored here again, only a repair uploads it. [AGENT CHOICE: missing-file-notice] Readers that want the blob get a readable error saying that its data is missing.
- **Can't be read.** A file that exists but can't be read, because of permissions or an I/O error, isn't lost. The upload fails and is retried with backoff, and an `upload blocked` notice names the file and the error. Only the changes that need this file wait, since uploading them without it would lose data on other devices although it still exists here. Other changes go on. On other devices, this one can then show as missing or not sent yet (see Discovery and upload: What the bucket lacks). [AGENT CHOICE: held-back-changes] The notice says that the engine tries again by itself, that what keeps the file from being read has to be corrected if that lasts, since this may be the only copy, and that deleting the file lets the changes go without it.
- **Junk in the remote.** Only a device that wants the blob notices it, after two downloads about a second apart (see Encryption: Sealing and opening in pieces). The error names the object, and says: if the file still opens on another device, delete the object in the bucket, then run the repair on that device. [AGENT CHOICE: junk-blob-advice] A repair can only send an intact file, and every program compares a file with its hash before it opens it. Otherwise delete nothing, since the object may be all that is left of the file, or only the downloads of this device may be damaged. [AGENT CHOICE: junk-blob-advice]
- **Wanted, but can't be read here.** The engine fetches the file again, and puts the copy in its place only once it is checked against its hash. Until then the unreadable file stays untouched, since it may be the only copy, such as one that isn't uploaded yet. Before the engine asks the bucket for any file, it looks whether the folder for it can be written: otherwise it would download the whole file for nothing at each try. [AGENT CHOICE: replacing-unreadable-files]
- **Of no use here or there.** If the bucket has only junk for a wanted file, or if a file here can't be read and no copy can take its place, a `file unusable` notice says what is wrong on each side, since nobody may be waiting who would see the want's error. Such a file isn't missing, so it gets no `file missing` notice. One notice covers up to 100 of them, with their number, the first nodes and the error of the first file. It goes when they are here, when nobody wants them any more, or when the bucket turns out to lack them and nothing of them is here, which `file missing` then says. Once the user has dismissed it, it comes back only for another file. [AGENT CHOICE: unusable-file-notice]

### Blobs the remote lacks

The repair also puts back lost blobs, those whose changes are still in the bucket included (see Rebuilding and recovery: The repair). It lists `blobs/v1/` once, without checking each blob with HEAD. So it doesn't notice a stored file that is damaged. The error of a want for such a file says what to do (see Junk in the remote, above). A device downloads only the blobs that it wants, so only some devices may hold a lost one. The repair therefore ends by saying how many blobs of current versions the bucket still lacks.

A file that nothing names is never uploaded, since failed commands and URL imports leave such files. This includes files that only a change names which waits for an update: a repair after the update uploads them.

Uploading blobs doesn't delay discovery or other changes. Each blob has its own backoff, doubling from 30 seconds to an hour. The engine uploads up to four blobs at a time, of which at most one is over 16 MiB. When it flushes before it stops, it still sends small blobs, those of up to 1 MiB, at most 200 of them and 8 MiB together, and doesn't wait for larger ones. [AGENT CHOICE: files-beside-changes] If the connection is lost, a blob of over 16 MiB is sent again only after its backoff, and then only if a HEAD doesn't find it, since each time sends the whole blob. [AGENT CHOICE: files-beside-changes]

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
| 2 | pinned by the rule "all" |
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
- **The graph's status says why pinned files don't come,** also if discovery works and only files get no answer. It is one of the graph's errors, of the kind `downloads`. [AGENT CHOICE: errors-of-downloads]

**Pins.** `meta.pin_all` is a setting of the device that clients write. While it is on, the engine adds wants with bit 2 for the blobs of versions that arrive. When it is turned on, the engine does the same for every version in the log, replaced ones included, so that this device then holds all that the graph ever named. That holds each time it is turned on, also shortly after it was turned off. The engine only looks whether a file is there, and makes its name durable before it sets `present_at`: a program that was killed may have left a name that a power failure would take away. It doesn't check the content, since that would mean reading every file at each start. A damaged one is found when a program reads it, and by `ge backup`. **Files that have disappeared:** when an engine starts, and when a client turns the setting on, also if it is on already, `present_at` is cleared for each file that isn't there any more, so that the engine downloads it again. Until then, `present_at` tells `ge fsck` and `ge backup` that this device had the file, so neither takes its absence for a download that hasn't ended. A running engine doesn't look for such files, since that would mean asking for every file again and again. [AGENT CHOICE: files-that-disappeared] Files that only a change waiting for an update names can't be known, so the program says how many such changes there are. [AGENT CHOICE: pinning-commands] Turning the setting off clears only bit 2. The row is deleted only when no bit is left, so a client's want survives. The command and the switch are in Commands and configuration.

## Fetching

- The engine looks for a blob under `blobs/v1/<blob tag hex>`, computed with the graph's name key.
- It opens the object while streaming it, and writes each opened chunk to a temporary file in `blobs/`. Before it renames the file, the last chunk must have opened, the padding must be valid, and the content's hash must match. Then it makes the file and its name durable, as for other blob files.
- The engine fetches an object with one GET, or with ranges that all carry `If-Match` with the first response's ETag. Otherwise, one file could mix bytes from two writes of the object.
- **Several files at once.** The engine fetches several files at the same time, with up to 52 connections to a host for everything that it does. That is as many as it makes requests at once, since one that waits for a connection can run out of time. Those that have arrived are stored as a group: all their contents are durable before the first name, and all names before the transaction that marks them. A client's file goes first, and is stored without waiting for a group. [AGENT CHOICE: parallel-fetches]
- An object that fails as junk is fetched a second time. If that fails too, the want records the error of Encryption: Sealing and opening in pieces, which names the object and says what to do, and is tried again with backoff. Another key is never tried, because the header names the key to use (see Encryption).

## Collection and eviction

Version 1 keeps all data and all blobs. Version 1 evicts nothing.
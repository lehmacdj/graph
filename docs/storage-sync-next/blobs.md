# Blobs

A **blob** is the content of a data version, stored outside the operation. Its name is the 32-byte SHA-256 hash of its content, with no algorithm prefix. Set-data refers to the content by hash and size. The same content on two nodes is thus one blob. Another hash algorithm would need a new format version, with a new field or action kind.

## The local store

A blob file is written in this order, so that a file that a committed operation refers to is complete even after a power loss:

1. Write to a temporary file in `blobs/`.
2. Flush it to stable storage (`F_FULLFSYNC` on Apple platforms).
3. Rename it to `blobs/<aa>/<hash>`.
4. Flush `blobs/<aa>/`, and also `blobs/` if `<aa>` was just created, so that the rename is durable.
5. Only then commit the transaction that refers to the blob.

- Blob files are immutable. To edit data, for example with `vi`, a program edits a copy and stores the result as a new blob.
- A file whose content doesn't match its name counts as absent, for uploads, wants and readers alike, and is replaced.
- Programs stream blobs. They never hold a whole blob in memory.
- A failed command may leave a blob file that nothing refers to, and so may a URL import. The command must not delete it: the engine or the app may be about to refer to it, and GraphKit doesn't check the file again inside its write transaction. These files cost only space until blob collection. `ge` checks whether it may write before it reads a file or fetches anything, which avoids most of them.

## Inline content and references

A set-data may carry its content inline, of any size that the item cap allows (see Operations: Limits). A version with inline content needs no blob. Clients read the content from `data.inline` if it is there, and from the blob otherwise.

- A set-data of a current version that has a hash and no inline content promises that the version's blob is in the bucket. A writer must upload the blob first if it writes such a set-data. This holds whatever the size of the content.
- Writers include inline content by default when the content is at most 1 KiB. This is a writer's convention, not part of the protocol. It covers copies by hash too: `mg`, `sd p`, `swd p` and `split` take the content from the source's `data.inline`, so they don't read a blob. If they didn't, a device that started from a snapshot would have only the copy's hash, and no blob would hold its content.
- Writers refer to a hash only if they hold its blob or if the hash is current. Blob collection needs this rule and more (see Collection and eviction).

## Uploading

A blob that an own new operation refers to must be uploaded before the segment that contains that operation, so that a device that gets the operation can fetch its blob. This covers every referenced blob, not only those of current versions. Otherwise, a replaced version's content might never reach the bucket and could be lost when its device evicts it. Inline content is never uploaded as a blob by default. The promise about removed inline content still applies.

For each segment, the engine checks with HEAD which referenced blobs are missing and uploads them first (see Discovery and upload). The name is the blob tag (see Encryption).

- **Checking content.** The engine computes the SHA-256 hash of the bytes as it seals them. If the result isn't the expected hash, it abandons the upload and treats the file as absent.
- **Missing everywhere.** If a blob that an own operation refers to is missing both locally and from the remote, it was lost before it was uploaded. The engine records the error, adds a `data lost before upload` notice and uploads the segment anyway, so that the loss doesn't block every later operation. Readers that want the blob get a readable error saying that its data was lost before it was uploaded.
- **Can't be read.** A file that exists but can't be read, because of permissions or an I/O error, isn't lost. The upload fails and is retried with backoff, and an `upload blocked` notice names the file and the error. Uploading the segment without the blob would lose data on other devices although it still exists here. The notice says that deleting the file lets the operations go without it.
- **Junk in the remote.** If a device holds a blob and finds junk under its name, it uploads the blob again and replaces the junk. Otherwise, HEAD would go on finding the name, and the content would never reach the bucket.

**Uploads of history** also upload first each referenced blob that the uploader holds and the remote lacks. A blob that the uploader doesn't hold doesn't hold back its segment. It may still be in the remote, it may have been lost with it, or it may have been lost before its first upload. If the remote lost it, only a device that still holds the file can upload it again.

A file that exists but can't be read holds back its segment and that device's later ones, if the remote lacks the blob. [AGENT CHOICE: unreadable-blob-holds-history] That applies whoever wrote the change, with the same `upload blocked` notice. The history of other device ids goes on. During a union or a switch, the notice also says that nothing is downloaded until this is solved. [AGENT CHOICE: unreadable-blob-holds-history]

### Blobs the remote lacks

**A device looks for them only when it is asked to,** or when it repairs the bucket anyway. A restore, a `remote repaired` repair, the command `ge sync repair-blobs <dir>` and "Upload missing files" on the app's sync page set `sync_state.blob_repair` on the device where they run. The engine then lists `blobs/v1/` once, without checking each blob with HEAD, and uploads every blob that the graph refers to, that it holds, and that the remote lacks. This also repairs blobs that were lost while their segments survived.

The engine does this beside its other work, so discovery, uploads, flushing and stopping never wait for it. Its failures have their own backoff, on the same schedule as uploads, and don't delay uploads of operations. After all the blobs have been uploaded, it clears `blob_repair`.

A restore on one device doesn't set this on the others, although only they may hold some of the blobs. So a restore ends by saying how many blobs of current versions the bucket still lacks, and that a device that holds them can upload them in this way. Beyond that warning, it's up to the user.

## Large blobs

Version 1 doesn't chunk data. Chunked data can be added later with a new action kind or key, and no existing blobs would have to be migrated. A device that hasn't been upgraded defers a chunked write, and everything that its device writes afterwards, until it is upgraded. This cost is accepted.

Both writers refuse content above 4 GiB (4,294,967,296 bytes) before they store it, with a readable error that keeps the code `blob-too-large`. This applies to local graphs too, since they may be synced later. Version 1 uploads each blob in one request. With padding and the envelope, the largest blob stays below R2's 5 GiB limit for one request. Otherwise, a larger file could be written locally and would then hold back all later uploads of its device. Readers don't enforce this limit. [AGENT CHOICE: blob-size-limit]

## Wants and pins

On a synced device it is normal for a blob to be missing. The app shows it as available remotely until it arrives. A client asks the engine for it with a row in `blob_want`. On a local graph, a missing blob is damage, and reading it gives a readable error.

A row in `blob_want` holds a client's want, reasons to pin the blob, or both. `pinned` has these bits, which can be combined:

| Bit | Reason |
|---|---|
| 1 | pinned singly |
| 2 | pinned by the rule "all" |
| 4 | wanted by a client until it is stored |

Every row has at least one bit set. A blob that is neither pinned nor wanted has no row. Inline content is never wanted as a blob.

**Wanting a blob:**

1. A client registers for the change notification. It must do this before it commits the want.
2. It upserts the row with `pinned = pinned | 4`, sets `wanted_at`, clears `error`, and sets `attempts` to 0. It then posts the notification. Wanting a blob again this way is also how a client retries after an error.
3. It checks the state once, and then after each notification, until the blob file exists, the row records an error, or 30 seconds have passed. `ge` registers with `notify_register_file_descriptor`, so it can wait in GHC's I/O manager.

- If no engine is running, the client fails at once: "can't download the data: the sync service isn't running" (`sync-service-not-running`).
- If the engine stops while the client waits, the client waits for the hand-over time (see Processes on one device). If the blob still hasn't come and no engine holds the lock, it fails: "the sync service stopped before it downloaded it" (`sync-service-stopped`). If another engine holds the lock, the client goes on waiting for it.
- A timeout or a recorded error fails with a readable message that keeps the underlying error.
- Wanting is a write, so clients can't want blobs while `maintenance` is set.

A reader that displays label texts doesn't wait for missing ones (see Labels and system nodes). Label texts have no pin of their own.

**Serving wants:**

- The engine serves rows with bit 4 first, newest first, whether or not they are pinned. Then it serves the other pinned rows, oldest first. So a client never waits behind thousands of pinned blobs.
- When the blob is stored, the engine deletes a row that has neither bit 1 nor bit 2. On a pinned row it sets `present_at` and clears bit 4.
- If a want fails, the engine records the error. It retries with backoff, doubling from 30 seconds to an hour. It keeps this schedule in memory, so after a restart it tries once at once.

**Pins.** `meta.pin_all` is a setting of the device that clients write. While it is on, the engine adds wants with bit 2 for the blobs of versions that arrive, also when they arrive in a loaded snapshot. When it is turned on, the engine does the same for the current versions that are already there. [AGENT CHOICE: pinning-commands] Pinning chosen nodes is left for later. [AGENT CHOICE: pinning-commands] Turning a rule off or unpinning a blob clears only that reason. The row is deleted only when no bit is left, so a blob stays pinned while another reason remains, and a client's want survives an unpin. The command and the switch are in Commands and configuration.

## Fetching

- The engine looks for a blob under `blobs/v1/<blob tag hex>`, computed with the graph's name key.
- It opens the object while streaming it, and writes each opened chunk to a temporary file in `blobs/`. Before it renames the file, the last chunk must have opened, the padding must be valid, and the content's hash must match. Then it makes the file and its name durable, as for other blob files.
- The engine fetches an object with one GET, or with ranges that all carry `If-Match` with the first response's ETag. Otherwise, one file could mix bytes from two writes of the object.
- An object that fails as junk is fetched a second time. If that fails too, the want records "the stored copy is damaged or was written with a wrong key". Another key is never tried, because the header names the key to use (see Encryption).

## Collection and eviction

Version 1 keeps all data and all blobs, so compaction never touches `blobs/`. A later command, `ge blob gc`, can delete a blob from the bucket only if all these conditions hold:

- no current data version uses the blob;
- every device that is not retired, paused devices included, has acknowledged the change that stopped using it;
- writers refer to a hash only if they hold its blob or if the hash is current.

These conditions are necessary, but not enough. A device can copy a current hash and announce the copy only after the blob is deleted. [Stricter conditions](../storage-sync-verification.md#collecting-blobs-later) are left to the design of the command, and may need every device to be upgraded first. [AGENT CHOICE: blob-collection-fence]

The command deletes the object by its blob tag under the graph's name key. After that, the history still has the content's hash and size, and any inline content is still in its operation. Reading a version whose blob was deleted gives "the content of this version is no longer kept (blob-not-kept)". The command doesn't need snapshots. A snapshot holds only current versions, whose blobs are never collected.

Version 1 evicts nothing. A later version may let a device drop downloaded blobs that aren't pinned, which iOS will need. It must keep every blob that an own operation, or one waiting under an earlier id, refers to and that has yet to be announced. Before it drops any other blob, it must ask the bucket whether it has it. If the bucket lacks it, the device keeps it and [uploads it](#blobs-the-remote-lacks). [AGENT CHOICE: evict-checks-bucket] A blob that is evicted and needed again is wanted again.

Parity data for repairing damaged files is also left for later. It can be an ordinary node whose data is the parity information, marked by a system node, and that needs no format change.

# Encryption

Everything in object storage is encrypted and authenticated on the device, with keys the provider never sees. That covers segments, blobs, key records, supersession records, statuses, the directory and snapshots. There is no unencrypted mode: tests use a fixed test key.

The local database with its log, the blob files and log exports are not encrypted by the protocol. The operating system's file protection covers them.

## Primitives

Format version 1 encrypts with ChaCha20-Poly1305 (RFC 8439: 32-byte key, 12-byte nonce, 16-byte tag). It derives keys and names with HKDF (RFC 5869) and HMAC (RFC 2104), both with SHA-256. **(permanent)** These, with SHA-256 for the key code's check, are the only cryptographic functions of the encryption layer.

- In Swift they all come from CryptoKit (`ChaChaPoly`, `HKDF<SHA256>`, `HMAC<SHA256>`, `SHA256`), and random bytes come from `SecRandomCopyBytes`. This is a requirement: the app's encryption is then limited to the operating system's, which needs no export documentation in App Store Connect.
- SHA-256 is also the content hash that names data, blobs, export files and snapshot parts, so the entire protocol uses one hash function and needs no vendored C hash library in Swift or separate hash package in Haskell.
- The Haskell implementation uses `crypton` (`Crypto.Cipher.ChaChaPoly1305`, `Crypto.KDF.HKDF`, `Crypto.MAC.HMAC`) only for the shared test vectors, since the CLI never talks to object storage. The encryption layer adds no Swift dependency.

Below, `‖` is concatenation. `hkdf(ikm, salt, info, n)` is HKDF-SHA256 (extract with `salt`, then expand with `info` to `n` bytes). `hmac(k, x)` is HMAC-SHA256 (32 bytes). Every `info` string is ASCII and part of this specification.

## Graph keys

A **graph key** is 32 bytes from the system's cryptographic random source. It belongs to exactly one graph id and is never used for another graph, so rotating or restoring one graph never touches another. There is no passphrase: the provider holds all the ciphertext and could guess one offline, and CryptoKit has no Argon2.

A graph has one key at first. It gains one with every rotation [OPEN: rotation-confirmation] and with every restore that starts a key. Its graph id never changes.

From a graph key `K` of the graph with id `G` (16 bytes) come **(permanent)**:

- its **key id**, `hkdf(K, G, "io.github.lehmacdj.graph v1 key id", 16)`, which names the key in headers, object names, the Keychain and messages, and reveals nothing about it;
- its **encryption key**, `E = hkdf(K, G, "io.github.lehmacdj.graph v1 object encryption", 32)`.

## Names

Every graph key has a 32-byte **name key** `N`, which its key record carries. Names are computed with it:

- The **content tag** of an object of kind `k` with plaintext content `C` is `hmac(N, k ‖ C)`, with `k` as one byte. Segments, snapshot manifests and snapshot parts carry its first 16 bytes in their names. **(permanent)**
- The **blob tag** of the blob whose SHA-256 content hash is `H` is `hmac(N, 2 ‖ H)`. It depends on the content only through `H`, so a device computes a blob's name from the set-data action alone. It is keyed so that the provider cannot test whether it holds a file it can guess. **(permanent)** Its domain byte 2 is the kind of blobs, so a blob tag shares its domain with the content tag that a blob would have. That is harmless only as long as no blob is named by its content tag.
- The **vv tag** of a version vector `V` is `hmac(N, 9 ‖ V)`, with `V` encoded as in a snapshot manifest. The domain byte 9 is not an object kind. It only names snapshot directories. **(permanent)**

Name keys follow the chain of keys **(permanent)**:

- The first key `K₁` of a graph has `N = hkdf(K₁, G, "io.github.lehmacdj.graph v1 object names", 32)`.
- A key made by a rotation has the name key of the keys it replaces, so names never change at a rotation.
- A key made by a restore has the name key of the restore's current key, if it has one. A restore that holds no key of the graph derives a name key from the new key, as for a first key, because a name key is known only from a key record or from the first key. It holds none when every key is lost, and also when every key record is. Whether a restore can proceed when it has held keys but none is current is unsettled. [OPEN: restore-while-rotated-out]

A device that holds any key of a chain gets that key's name key from its record. Writers use the name key of their current key. A device knows more than one name key only when it holds keys from both sides of a restore that started a new name key.

**Finding a blob.** A reader looks for a blob under the name that its current key's name key gives. Only if nothing is there does it look under the names that the other name keys it knows give. `ge blob gc`, when it is built, deletes a blob by the name that its current name key gives.

## Object kinds

Every object is an envelope of one kind, which its name implies. The kind numbers 1 to 8 are **(permanent)**: 1 segment, 2 blob, 3 key record, 4 supersession record, 5 device status, 6 device directory, 7 snapshot manifest, 8 snapshot part. Objects defined later take numbers from 10 on, since the domain byte 9 already names snapshot directories, and a content-named kind 9 would share its tag's domain with vv tags.

Every envelope has a 32-byte **salt**, taken from the random source and chosen anew for each write, whatever its kind.

- A fresh salt gives a fresh object key, so no key and nonce ever seal two different chunks, except with negligible probability. That holds whatever the bytes are.
- The salt reveals nothing about the content. In particular, a holder of a replaced key cannot test guesses of a status or of the directory against it.

## Envelope

An envelope is a 53-byte header followed by the sealed body. The header, chunk size, nonce layout, associated data, framing and padding are **(permanent)**.

| Offset | Size | Field |
|---|---|---|
| 0 | 3 | magic: the ASCII bytes `gso` |
| 3 | 1 | envelope version, `1` |
| 4 | 1 | kind |
| 5 | 16 | key id of the graph key used |
| 21 | 32 | salt |

- **Object key.** `hmac(E, kind ‖ salt)`, with the kind as one byte and `E` the encryption key of the graph key that the header names.
- **Framed plaintext.** The content length `L` as an 8-byte big-endian unsigned integer, then the content (`L` bytes), then zero bytes up to the padded length `P = padmé(L + 8)`.
- **Chunks.** The framed plaintext is cut into chunks of 65,536 bytes. The last chunk holds the remaining 1 to 65,536 bytes.
- **Sealing.** Chunk `i` (from 0) is sealed with ChaCha20-Poly1305 under the object key. The nonce is `i` as an 11-byte big-endian integer, followed by the byte `1` for the last chunk and `0` for every other. The associated data is the 53 header bytes.
- **Body.** The sealed chunks in order, each its ciphertext followed by its tag. An envelope is `53 + P + 16·⌈P / 65536⌉` bytes.

**Padding** is Padmé. For `n ≥ 2`, `padmé(n)` rounds `n` up to a multiple of `2^(e − s)`, where `e = ⌊log₂ n⌋` and `s = ⌊log₂ e⌋ + 1`. It adds at most 12% (about 3% from 64 KiB up), and leaves about `log₂ log₂ n` bits of a length visible. The format fixes it, so writers have no choice.

## Opening an envelope

A reader opens an envelope against the kind that its name implies, and checks in this order:

1. The magic is right, and the length is at least `53 + 8 + 16`. Otherwise the object is **junk**.
2. The envelope version is `1`. Otherwise it is junk, not a sign that an upgrade is needed. A newer envelope has its own path component. This byte is not authenticated, so anyone with a credential could otherwise raise that report, or make a device take a new identity through the own-remote check. The format check finds newer formats (see Discovery and upload).
3. The kind is the one the name implies. Otherwise it is junk.
4. The key id names a key the reader can read with (see Finding the keys). If not, the reader lists `keys/v1/` again, once per key id per run. If a key record for that id is listed, the object **needs a key**. Otherwise it is junk.
5. The chunk count and `P` follow from the length. Every chunk opens. The chunk whose nonce ends in `1` is the last, and the object ends right after it. `L + 8 ≤ P`, `P = padmé(L + 8)`, and the padding is zero. Otherwise it is junk.
6. The name agrees with the opened content, using the name key of the key the header names. For a segment, manifest or part, the name's tag prefix is the first 16 bytes of the content tag. For a blob, the SHA-256 hash of the content is the wanted `H`, and the name is the blob tag. For the other kinds, the plaintext names its object, and the reader compares that with the object's name (see Key records, and Devices and the directory). Otherwise it is junk.

An object that is junk by step 1, 2, 3, 5 or 6 is fetched once more in the same run, since it may have been damaged in transit. It is invalid only if the second fetch fails too, and then stays invalid for the rest of the engine's run. An object that passes every step was written by a holder of the key for this graph, this kind and this content. Nothing in it was cut off, reordered or swapped with another object. Statuses and the directory can still be replaced by an older version of themselves.

**Why these rules are enough.** ChaCha20-Poly1305 does not commit to its key: a ciphertext can be made that opens under two keys. But a reader never tries keys. It takes the one key whose id the header names, that id is a hash of the key, and the header is authenticated with every chunk. Each object key seals one object's chunks, each under its own nonce, and a chunk is 1,024 cipher blocks, far below the cipher's limits. Steps 1 to 4 read bytes that are not authenticated yet, so they may lead only to "junk" or "needs a key".

## Objects that need a key

An object that needs a key is not junk, and it is not used. It never counts as invalid. It is listed or read as usual, but fetched again only when the set of keys the engine can read with changes.

The engine adds a `key needed` notice that names the key id, with one exception. If a key record it can open lists that key id as lost, a restore has given those objects up, and they are passed over silently. Otherwise every device would show the notice for good after such a restore.

- **Segment:** passed over. The reader goes on with the device's other listed segments. The device's operations wait only from the first seq that no readable segment holds, since the version vector cannot pass that seq. So a merged segment under a key the reader lacks costs nothing while the segments it merged still exist.
- **Status or directory:** what the reader recorded from its last readable version stays in force. A device's head stays where the reader last read it, and the reader applies that device's operations through it.
- **Snapshot:** skipped, as one that fails its checks.
- **Blob:** the blob's want records `key needed`.

The own-remote check handles one case differently: an own segment above `uploaded_seq` that needs a key (see Copies and device identity).

## Sealing and opening in pieces

Every envelope can be sealed and opened one chunk at a time. Blobs, and segments larger than 4 MiB, are always streamed and never held whole in memory. (Version 1 does not split a blob into several objects. See Blobs for that and for the largest blob a writer accepts.)

- **Sealing a blob.** The engine checks the file's hash before it starts, and takes `P` from the file's size and the name from `H`. It hashes the bytes again as it seals them. If the result is not `H`, it abandons the upload and treats the file as one whose content does not match its name. This keeps wrong content out of the bucket if the file is damaged between the two reads.
- **Opening a blob.** Each opened chunk is written to the temporary file in `blobs/` and hashed. The file is renamed into place only after the last chunk has opened, the padding has been checked and the hash has matched.
- **Sealing a large segment.** The engine reads the operation from its rows (see Local database: Schema) twice, as it reads a blob's file twice: once for the name, and once as it seals.
- **Opening a large segment.** Each opened chunk is written to a temporary file in the engine's cache. The segment counts as received only after the last chunk has opened, the padding has been checked and the name has matched (see Object storage: Segments).
- **Fetching.** An object is fetched with one `GET`, or with ranged `GET`s that all carry `If-Match` with the first response's ETag, as a resumed download does. An overwrite with equal plaintext between two requests then cannot mix the bytes of two writes.

A blob object that opens, but whose content does not hash to `H`, is junk. After the second fetch, its want records the failure ("the stored copy is damaged or was written with a wrong key"). A device that holds a blob and finds junk under its name uploads the blob again, replacing the junk. Otherwise the `HEAD` before every upload would find the name taken, and the content would never reach the bucket.

## Key records

For every key `K` of a graph, the bucket holds a **key record** at `keys/v1/<key id hex>.key`. [OPEN: rotation-confirmation] It is an envelope of kind 3 sealed with `K` itself. [OPEN: rotation-confirmation] Its content is a deterministically encoded CBOR array **(permanent)**: [OPEN: rotation-confirmation]

| Index | Field | Type |
|---|---|---|
| 0 | format version, `1` | uint |
| 1 | graph id | bytes(16) |
| 2 | key id of `K` | bytes(16) |
| 3 | name key `N` of `K` | bytes(32) |
| 4 | older keys: `[key id, graph key]` for every key of the graph that its writer could read with, ascending by key id | array of `[bytes(16), bytes(32)]` |
| 5 | lost keys: the key ids of keys that this key replaces and its writer could not read with, ascending | array of bytes(16) |

A reader checks that:

- field 2 agrees with the header's key id and with the name;
- field 1 is the remote's graph id;
- each older key's id is the one derived from that key;
- field 3 equals the name key in the record of each older key it lists, when the reader can open that record. As written, this makes a correct record junk if its writer can read keys with different name keys, for example after a lost key is found again. [OPEN: name-key-check]

A record that fails is junk, and the engine adds an `invalid key record` notice.

A first key's record lists no older and no lost keys, and its field 3 is derived from the key itself. Field 5 is non-empty only for a key that a restore made. Key records have no field for refusing objects that a replaced key seals after a rotation.

A key that a device holds is a key of this graph exactly when its record is listed under the graph's `keys/v1/` and opens.

**Replacing.** A key **replaces** every key that its record lists in field 4 or field 5, and every key that those keys replace. Acyclic replacement would follow if each record listed only keys made before its own, but the [pending-key procedure can give a cycle](../storage-sync-verification.md#concurrent-rotations-and-restores) through either field. [OPEN: concurrent-restore-key-cycle] Compaction's proposed [key-only deletion case](compaction-and-snapshots.md#deleting-segments) uses this relation. [OPEN: rotation-confirmation, stable-segment-rank]

## Supersession records

When a key `K'` replaces a key `K` that the maker of `K'` holds, the bucket holds `keys/v1/<K id hex>.next-<K' id hex>`. [OPEN: rotation-confirmation] [OPEN: supersession-from-readable-keys] It is an envelope of kind 4 sealed with the old key `K`. [OPEN: rotation-confirmation] Its content is the deterministically encoded CBOR array `[1, graph id, K id, K' id]` **(permanent)**. [OPEN: rotation-confirmation] A reader checks it against its name and header as it checks a key record. [OPEN: rotation-confirmation]

The record carries no key material. It tells a holder of `K`, authentically, that `K'` has replaced it. Its one reader is a device that holds `K` but not yet `K'`, and so cannot open the record of `K'`. A device that holds `K'` learns the same from the record of `K'`. A supersession record whose new key has no listed key record is ignored. [OPEN: rotation-confirmation]

## Writing records

Only the steps under Starting to use a key write key and supersession records, and these records are never replaced. A writer writes one with `If-None-Match: *`. If that fails because the name exists, the writer fetches the object and overwrites it only if it is junk. So each such name holds one plaintext. [OPEN: rotation-confirmation]

## Finding the keys

An engine works out its graph's keys from two things: the graph's key items in the Keychain (see Keys on devices), and the graph's `keys/v1/` listing. It does so:

- when it starts, before the own-remote check, its first discovery and its first upload;
- at each occasional format check;
- when an object names a key id that the engine cannot read with.

While it lacks a key it needs, it also reads its Keychain again at every discovery and whenever the app comes to the foreground, since iCloud Keychain may have delivered the key. [AGENT CHOICE: keychain-recheck] Reading the Keychain is local and makes no request.

1. **Held keys** are the key items whose key record is listed and opens. An item of this graph whose record is not listed is an **unrecorded item**. An engine never reads or writes with it, and only a restore uses it (see Keys in a restore).
   - An engine with no held key does not sync the graph. It uploads and downloads nothing, and its own operations wait in `op`. It records `key needed` ("this device doesn't have the graph's key yet; it arrives through iCloud Keychain from a device that syncs the graph").
   - The proposed check remembers the id of the key the engine last wrote with in `sync_state`. [OPEN: newest-key-record-gone] If that key's record disappears, including when the listing is empty, the engine stops uploading and reports `remote lost its keys` ("the remote no longer holds this graph's key records; restore it with ge sync restore"). [OPEN: newest-key-record-gone] This check alone can [forget a rotation observed before any write with the new key](../storage-sync-verification.md#losing-evidence-of-rotation). [OPEN: newest-key-record-gone] How the engine recognizes a restore that permits it to resume is unsettled. [OPEN: resume-after-key-loss]
2. The keys it **can read with** are the held keys and, transitively, the older keys that their records list. It keeps them in memory for the run. [OPEN: rotation-confirmation]
3. The engine finds evidence that a held key is **superseded** in either of two cases: a key record the engine can open says that its key replaces it, or a supersession record for it is listed and opens with it. A device that can open the replacing key record can therefore still see the replacement if the supersession record disappears. [OPEN: rotation-confirmation]
   - The **current key** is the held key with the largest key id (compared as bytes) among those that are not superseded. The engine seals every object it writes from then on with the current key, and names it with that key's name key. [OPEN: rotation-confirmation]
4. If every held key is superseded, the device is **rotated out** until the newer key reaches its Keychain. [OPEN: rotation-confirmation]
   - It stops uploading and writes no status, and it records `key needed`, naming the newer key id. Its own operations wait in `op`, so nothing is lost, and local reads and edits go on. This way nothing new is sealed with a key that may be in the wrong hands.
   - It goes on applying the segments sealed with keys it can read with, through the heads it last read. Statuses written after the rotation need the new key, so its view of the graph usually stops moving soon after theirs does.

A record that does not authenticate (junk, or one sealed with a key the reader cannot read with) can neither supersede a key nor change the current key. A status or the directory is sealed with its writer's current key too, and a device without a current key writes neither. A restore and a union seal the statuses they write for other devices with their current key.

## Starting to use a key

Three things make a key: switching a graph to synced (its first key), a rotation [OPEN: rotation-confirmation], and a restore that starts a key. Each makes it in the step that runs while holding the engine lock (see Rebuilding and recovery). That step generates the key and stores its Keychain item. Only then does it record the key id in `sync_state.key_pending`, in the step's transaction. If the item cannot be stored, the step fails and changes nothing.

While `key_pending` is set, the engine uploads nothing else. Which instant determines the older and lost keys, including on restart, is unsettled for both rotations and restores. [OPEN: concurrent-restore-key-cycle] The engine does the following before uploading anything else.

1. It writes the pending key's record, unless it is already there.
   - Its older keys are every key the engine can read with. [OPEN: concurrent-restore-key-cycle] For a restore, they also include every unrecorded item of the graph. [OPEN: concurrent-restore-key-cycle] A first key has none.
   - Its lost keys are the ids of the records listed under `keys/v1/` that the engine cannot open. [OPEN: concurrent-restore-key-cycle] Only a restore can have any.
   - Its name key is that of the engine's current key if it has one, and otherwise the one derived from the pending key (see Names).
2. It writes a supersession record to the pending key from each held key that the pending key's record, as it now stands in the bucket, lists as older. [OPEN: supersession-from-readable-keys] A first key has none, and neither does a restore that holds no key. The list is read back from the record so that the two agree even if a key arrives, or is superseded, between the steps or around a crash. [OPEN: rotation-confirmation]
3. It deletes `key_pending`, in a transaction of its own.

A key record therefore always exists before any object sealed with its key, and an engine that crashes resumes from `key_pending`. If the step's transaction does not commit, its Keychain item never gets a record and stays an unrecorded item. Engines ignore it. A later restore lists it as an older key, which is harmless, since it sealed nothing.

## Rotating the key

A rotation makes everything written from then on unreadable to anyone who holds only the old keys. It goes forward only: nothing is rewritten. Every holder of a newer key can still read what older keys sealed, through the key records. A rotation is a user action on one device: `ge sync rotate-key <dir>`, or "Replace this graph's key" in the app. It runs as a recovery does: the host lets go of the graph, the local step makes the key and sets `key_pending`, and the host resumes. The command waits until `key_pending` is gone. [OPEN: rotation-confirmation]

- Every other device goes on writing with the old key until it finds the rotation. That happens at its next start or format check, or as soon as it fetches an object sealed with the new key, such as the rotating device's next status. [OPEN: rotation-confirmation]
- From then on it writes with the new key if iCloud Keychain has delivered it. Otherwise it is rotated out until it arrives. [OPEN: rotation-confirmation]
- Objects written with the old key in the meantime are valid, and every device applies them. No reader refuses an object because a replaced key sealed it: cutting off a lost device is done by revoking its credential.
- Segments are cut from plaintext operations and sealed only when they are uploaded, so operations that waited are uploaded under the new key. For segments uploaded before the rotation but still awaiting announcement, see [rotation during an upload](../storage-sync-verification.md#rotation-during-an-upload). [OPEN: status-key-during-rotation]
- Old segments are never re-encrypted on purpose. An ordinary merge still seals its output with the compactor's current key. Compaction never touches blobs, so a blob stays under the key that first sealed it.
- Paused devices learn of the rotation when they resume. Retired devices never need to. [OPEN: rotation-confirmation]

**Two keys started at once** (two rotations, two restores, or one of each). If both records are valid and available and both items arrive, a reader compares ids only among keys that are still eligible. [OPEN: rotation-confirmation] Even if neither record existed when the two keys were made, one key can already list the other's unrecorded item as older, or both can be superseded. [OPEN: concurrent-restore-key-cycle] If those are the only two eligible keys, the larger id wins and both keys stay readable. [OPEN: rotation-confirmation] Until then, objects sealed with a missing key wait unless the reader can read with it through another key's record. [OPEN: rotation-confirmation]

## Keys in a restore

Rebuilding and recovery gives the steps of a restore. This section says which key a restore uses. A restore uploads under the graph's own id and seals everything it uploads with one key. It finds the keys as an engine does, without first requiring the key it last wrote with to be held, and compares the two logs before it makes or records a key. Then:

- **Every item has a record.** If it has a current key, and every key item of this graph in its Keychain has a listed record, it uses the current key.
- **Some item has no record.** The bucket might have lost a record, an old copy might have been copied back, or the item might belong to an unfinished or interrupted setup. The restore starts a new key and never goes back to a key that may have been replaced. The new record lists every key the restore can read with and every unrecorded item as older keys, and every listed record it cannot open as lost. [OPEN: concurrent-restore-key-cycle] The new key takes the name key of the restore's current key if it has one. Otherwise it has a name key of its own. Blobs still in the bucket under the old names are then not found again, even though their keys are held, and they count as blobs that no device holds. [OPEN: first-name-key-recovery]
- **No key item at all.** The restore starts a new key with a name key of its own. Its record lists the key ids of any records still under `keys/v1/` as lost keys. This is a **restore under a new key**. It asks first, saying that blobs no device holds stay unreadable, and that this is right only when no device has a key any more.

One case is not specified yet: every item has a listed record, but the device has no current key, for example because it is rotated out. [OPEN: restore-while-rotated-out]

**Objects sealed with lost keys** are kept. [OPEN: restore-under-new-key]

- Readers pass over them silently (see Objects that need a key). If a lost key turns up later, its objects can be read again. [OPEN: restore-under-new-key]
- A compactor never deletes a segment it cannot open, so the unreadable segments stay. A block that such a segment overlaps is never merged. Restores cut their uploads at block boundaries, so this affects only the blocks that were incomplete at the restore. [OPEN: restore-under-new-key]
- The unreadable blobs stay too, because blob collection never computes their names. Unreadable snapshots go: once a usable snapshot has a larger total, they are pruned. [OPEN: restore-under-new-key]

**When another device still has an old key.** A device cannot tell that every copy of a key is lost, only that its own Keychain has none. Suppose a phone holds O and a Mac restores without any item, making N. If O has a listed record, N's record lists O as lost. Until the phone can open N's record, the phone can still write with O if it has no other evidence of supersession. [OPEN: rotation-confirmation]

[Delivery in one direction](../storage-sync-verification.md#which-device-can-use-a-key) needn't settle both problems. If only the Mac gets O, the phone still lacks N. If only the phone gets N, both can select N but the Mac still lacks the key for O's objects. [OPEN: restore-under-new-key] If O's record was absent at restore and later returns, N needn't replace O and the larger id may even select O again. [OPEN: unrelated-current-keys]

- A log export is plaintext, and a restore seals its operations when it uploads them. A copy of the remote that is copied back is used as it is, and needs the keys it was sealed with.
- Other devices can learn of a replacement from a supersession record as after a rotation, or from a list of lost keys in a record they can open. [OPEN: rotation-confirmation] How this affects a device stopped on a missing key record is unsettled. [OPEN: resume-after-key-loss]

## Keys when a graph is first synced, joined or merged

**First sync.** Switching a graph to synced makes its first key in the same step. The engine writes the key record, then its directory entry, then its status, and only then uploads the log from seq 1. A second device can join only if iCloud Keychain is on. If the prefix already holds key records, the engine must not write a second first key, which would start a second chain with another name key. What keeps two engines that both find no key record from writing first keys at once is not settled. [OPEN: concurrent-first-keys] Rebuilding and recovery says what adding such a graph does. [OPEN: add-existing-graph]

**Joining and merging.** `ge sync join <dir> <graph id>`, with or without `--merge`, checks the keys before it changes anything:

- `keys/v1/` must list a record. Otherwise it fails with `graph-not-found`.
- A held key must open one. Otherwise the command refuses with `key-not-here`: "this device's Keychain has no key for graph <id> yet; it arrives through iCloud Keychain, so check that iCloud Keychain is on here and on a device that syncs the graph, then try again". [AGENT CHOICE: join-before-key]
- With `--merge`, the held key must also be current, since the union is sealed with it. A device whose held keys are all superseded refuses with `key-not-here`, naming the newer key id.

A merge uploads the other graph's operations from this device's plaintext log, sealed with the target graph's current key. The upload never reads the other graph's keys or remote. Completing the log before the merge may need both (see Rebuilding and recovery).

**A new device.** iCloud Keychain brings the graph's key items, usually within minutes when both devices are online and unlocked. The device gets a bucket credential of its own and then joins. If it keeps the full log, it backfills history sealed with older keys through the older keys that its current key's record lists. [OPEN: rotation-confirmation]

## Keys on devices

**Key items.** Each graph key is one generic password item in the data protection keychain (`kSecUseDataProtectionKeychain`):

- **Access group:** `YJTZ9H869C.io.github.lehmacdj.graph`, which Nodal (iOS and Mac Catalyst) and `graph-syncd.app` share.
- **Service and account:** service `io.github.lehmacdj.graph.key`, account `<graph id hex>.<key id hex>`.
- **Data:** the 32 key bytes.
- **Attributes:** `kSecAttrSynchronizable` and `kSecAttrAccessibleAfterFirstUnlock` (a synchronizable item cannot be `ThisDeviceOnly`). Engines started at login or in a background refresh can then read it, and iCloud Keychain carries it to the owner's other devices.

With one item per key, an item's data is a function of its account. Two devices never write different data under one account, and iCloud Keychain never has a conflict to resolve. [OPEN: rotation-confirmation] The bucket credential is a separate item on each device and stays `ThisDeviceOnly` (see Commands and configuration).

Two points are not yet verified on a provisioned build. One is that `graph-syncd.app` reads synchronizable items of the shared group without a prompt, and in the background after first unlock. The other is that a device removed from the Apple account stops receiving synchronizable items.

**Nothing deletes a key item automatically.** Deleting a synchronizable item deletes it on every device, and old keys are needed to read the bucket's history and to backfill a new device's log. Retiring (with or without `--force`), pausing, rotating, restoring and taking a new identity all keep every key item. Only an explicit action that says it acts on every device may delete a graph's keys, and version 1 has no such action. [AGENT CHOICE: forget-keys-action]

**Who reads and writes keys.** Engines read them: the app's engine on iOS, and `graph-syncd` on a Mac. The program that makes a key writes it: `graph-syncd` for `ge sync`, or the app. The Mac app makes keys when it enables sync, rotates or restores, but it never runs an engine. The apps may read a key to show it, but only after the device owner authenticates (`LAContext`, `deviceOwnerAuthentication`).

The CLI never reads or writes keys. No key is ever written in the clear to `graph.sqlite3`, `config.json`, logs, `sync_state`, a log export or the bucket. Key ids are not secret and may appear anywhere. Keys are not part of the database. A restored or copied database finds them in the Keychain if iCloud Keychain or an encrypted device backup brought them. Otherwise its engine reports `key needed`.

**The key code (permanent: a code that was once shown must stay valid).** A graph key is shown as `gk1-` followed by 55 characters in groups of 5 separated by hyphens. They are the Crockford base32 encoding (alphabet `0123456789abcdefghjkmnpqrstvwxyz`) of the 32 key bytes followed by the first 2 bytes of their SHA-256 hash. The bytes are read as one bit string, most significant bit first, and each character takes the next 5 bits. Crockford defines base32 for numbers, which would pad at the front; this encoding pads at the end. The 34 bytes are 272 bits and 55 characters hold 275, so the last character's three low bits are zero.

- **Reading a code.** A reader accepts either case, ignores spaces and hyphens, and maps `i` and `l` to `1` and `o` to `0`. It refuses a code with a wrong check or with spare bits that are not zero (`invalid-key-code`).
- **In version 1** the code is only shown, so that the owner can keep a copy outside iCloud. Entering a code is not built, but the protocol leaves room for it, so that iCloud Keychain never has to be the only way to carry a key.
- **How entering one would work.** A device given a code finds the graph by trying the code's key against the graph's key records (`wrong-graph-key` if none opens). Through the record's older keys, one code is enough to read everything sealed with that key and with the keys it replaces. It does not open objects sealed with a key that was started at the same time, until a later key replaces both. [OPEN: rotation-confirmation]

**Prompting to save the code.** When the app enables sync for a graph, it offers once to show the key code so that the owner can save it outside iCloud. The owner can skip this, and the code stays available in settings. The prompt says what losing every copy of the key costs: while a Mac keeps the full log, the history survives, but the content of every blob that no device holds is lost. The CLI never sees a key, so `ge sync add` cannot show the code. It says instead that the app can. [AGENT CHOICE: key-code-prompt]

**Status.** `ge sync status` and the sync page show, for each graph, its current key id, how many keys the engine can read with, whether it needs a key, and whether this device is rotated out (see Commands and configuration).

## A lost or stolen device

The order of these steps matters:

1. **Revoke that device's bucket credential at the provider.** On R2 or S3, delete its token. On Azure, delete its service principal or its stored access policy. This alone stops the device from reading, writing or deleting anything in the bucket, including operations that the other devices would accept.
2. **Take it out of iCloud Keychain.** Remove it from the Apple account (Find My, or the account's device list), or erase it remotely. Until then iCloud Keychain delivers every new key to it too, and step 3 protects nothing.
3. **Rotate the key of every graph it synced,** from a remaining device. Each graph has its own key. [OPEN: rotation-confirmation]
4. **Retire its device id** (`ge sync retire <dir> <device>`, or the sync page). Steps 3 and 4 may come in either order.

Rotation protects what is written afterwards from someone who holds only old keys and later gets the bucket's contents another way. It cannot protect what was uploaded before. It cannot protect the graph in the lost device's database, or on a Mac its full history. It protects nothing while the device's credential still works. [OPEN: rotation-confirmation]

## Lost keys

If one device loses its key items (a reset Keychain), iCloud Keychain brings them back. Until then its engine reports `key needed`, and its edits wait in `op`.

Every copy may be lost: iCloud Keychain was reset everywhere, and no code was saved. Then a device that keeps the full log restores under a new key. The graph keeps its id and its whole history, and every device picks up the new key through iCloud Keychain. What is lost is the snapshots and the content of every blob that no device holds: the log keeps only blob hashes, and the bucket's copies are sealed with the lost keys. The app's setup screen says so. A saved code would make those objects readable again, once entering codes is built. [OPEN: restore-under-new-key]

If no device keeps the full log, as in a graph synced only by iOS devices with their default setting, only the operations that those devices still hold can be restored. The state in their tables is not enough, because nothing re-adds facts from tables. History, and the facts of devices that are gone, then have gaps. Whether a restore runs at all from an incomplete log is under Rebuilding and recovery. [OPEN: restore-needs-complete-log]

## What encryption protects against

**The design assumes three adversaries:**

- the storage provider, and anyone who obtains the bucket's contents. They see everything stored and every request, and may keep it forever, objects that compaction deleted included;
- anyone who holds a bucket credential. They can also write and delete;
- someone with a lost or stolen device. It holds the keys, its own credential and the graph in plaintext, and on a Mac with its default setting the full log too.

**Without a key of the graph,** nobody can learn a label, node id, edge, data content, blob content hash, device name, version vector, head or retirement from the bucket. Nobody can forge, alter, truncate or splice an object, or move it to another content-derived name, device or graph, without every reader rejecting it. There are two limits. A status or the directory can be replaced by an older version of itself, which is authentic, and any object can be deleted.

**The provider sees:**

- the graph id and the device ids; the seq ranges and upload times of segments, so how many changes each device made and when; the number of operations each snapshot covers (`<total>` in its name); and when each status changes;
- object sizes rounded up by Padmé, which can still identify a known collection of files by its sizes, and the number of blobs;
- which objects are fetched when, from which address and with which credential; and the order of blob and segment uploads, and so which blobs a segment's upload needed;
- when a change reuses a blob that is already in the bucket, because the upload's `HEAD` succeeds. From this it learns which stored object was reused and when it was first uploaded, also across rotations, but not its content, hash or node.
- the key id in each header, and so how many rotations there were, when, and which key sealed each object.

Names are keyed for each graph, so the same file in two graphs has unrelated names.

**Not protected:**

- the local database, its log, the blob files and log exports;
- a device in the wrong hands with its passcode. It holds every key and the current graph, and on a Mac with its default setting the full history;
- authenticity between devices: any holder of a key can write as any device id. Signing operations per device is left for later, and a signature can come with a new object version;
- availability: anyone with a credential can delete objects;
- everything uploaded before a rotation, against whoever held the old key;
- content that a later purge removes, against anyone who holds a key and copied the ciphertext before the purge;
- files that a holder of a replaced key can guess. With the bucket's listing they can check whether such a file was uploaded, and when, also after the rotation.

**Someone who holds a replaced key** and has the bucket's contents can read everything sealed with the keys up to theirs: what was uploaded before the rotation, what lagging devices seal with the old key before they notice it, and every blob first uploaded before the rotation, even when a later change uses it again. They also hold the name key. They can use it to confirm a guess of any content-named plaintext, such as a file, but not of a status or the directory. With a credential that still works, they can also delete objects, and write segments and statuses under the old key that every device accepts.

**Someone with a credential but no key** can do the following, none of which reveals or forges content:

- delete objects, or put back an older status or directory;
- put junk under any name, which costs readers a second fetch and a notice;
- make an object look as if it needs a key, by also placing a file under a key record's name. That raises a false `key needed` notice. Under a device's own prefix it makes that device take a new identity (see Copies and device identity);
- delete a key record or a supersession record. An engine that remembers only its last write can then [fall back to a replaced key](../storage-sync-verification.md#losing-evidence-of-rotation). [OPEN: newest-key-record-gone]

**Trust in iCloud Keychain.** The keys rest there, end-to-end encrypted by Apple with the passcodes of the account's devices. They are also in encrypted device backups, which include items that are not `ThisDeviceOnly`.

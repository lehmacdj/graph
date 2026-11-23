# Encryption, version 2

This updates [encryption-combined.md](encryption-combined.md) (2026-10-29) and its companion [encryption-rotation-explainer.md](encryption-rotation-explainer.md) to be consistent with every decision in [storage-sync-decisions.md](../storage-sync-decisions.md) through 2026-11-04. The source drafts [encryption-fable.md](encryption-fable.md) and [encryption-opus.md](encryption-opus.md) are unchanged and are not needed to read this one.

The decisions that change the design most:

- **The operation log is the definitive copy** (2026-11-02). Macs keep the full log by default and iOS devices do not (2026-11-04). The local log is plaintext. Re-seeding and joining a re-seeded remote are gone, replaced by `ge sync restore` and by unions of logs (`join --merge`).
- **One graph id for good** (2026-11-04). A restore keeps the graph id. A new key is a new key record under the same id. There is no `repoint`.
- **A lost key no longer loses the history** when a device holds the full log: it restores under a new key. What is still lost is the content of blobs that no device holds, since the log keeps only their hashes.
- **Devices** (batch 5, D1 to D10): a directory object and per-device statuses with heads; readers apply a device's operations only through its head; retire, pause and `retire --force` replace `ge sync remove`; restores and unions write statuses (D10). D7 gave statuses the content salt "for now" and asked for deterministic encryption to be revisited as a whole, which Part 3 does.
- **The purge rules are frozen in version 1** (2026-11-04): action kind 0 is a redacted action; compaction keeps the most reduced form ([compaction-v2.md](compaction-v2.md)). (2026-11-24: withdrawn. Version 1 has no redaction and action kind 0 is reserved; compaction still keeps the most reduced form, which covers trimming only. Nothing in this draft depended on redaction.)
- **Azure** needs per-device credentials of its own kind (a stored access policy, at most five per container, or an Entra ID service principal per device). URL imports and the removal of `@file-hashes` (2026-11-04) do not touch encryption: downloads are cached in memory only, and `@import-urls` labels travel inside encrypted operations like any other label.

Part 2 is specification text for `docs/storage-sync.md`, normative, with each subsection naming the spec section it belongs to. The other parts are not spec text.

**Reconciled 2026-11-04** with [compaction-v2.md](compaction-v2.md), [devices.md](devices.md) and [groups-v2.md](groups-v2.md). Each change is marked "Reconciled 2026-11-04" where it is made:

- "The 'key replaces' clause never decides anything" had one exception, a found lost key; corrected in Compaction and snapshots and in Part 9 item 6.
- Questions 1 and 2 now say how their answers change compaction-v2's deletion rule and its question 10, and compaction-v2 says the same.
- Question 3 (a) now says that old snapshots are pruned by compaction-v2's snapshot pruning, so only segments and blobs stay.
- Part 7 named a question "when a restore starts a key" that Part 8 does not have; corrected.
- Part 3's Azure ETag row was re-checked against the Put Blob documentation.
- Part 9 items 7 to 10 are now fixed in compaction-v2 and noted in devices.md's header.

**Refined 2026-11-14** after a review of the constructions against their primitives and of the key rules against failure cases. Each change is marked "Refined 2026-11-14" where it is made:

- **A deleted supersession record could bring a replaced key back as current** (the larger key id won, half the time the old key's). A key is now also superseded when a key record the engine can open lists it as older, which no deletion undoes (Finding the keys, step 3). "Replaces", which compaction-v2's deletion rule relies on, is defined from the same lists.
- **A restore that holds key items without listed records** contradicted the definition of a held key (such items are not held, so the new record would have listed nothing). Such items are now named unrecorded items and listed as older keys (Starting to use a key, Restoring a remote).
- **A rolled-back or partly deleted `keys/v1/` makes engines fall back to a replaced key without a notice.** Not fixed in the text; new open question 10.
- **The threat model** now says what a credential holder without a key and what a holder of a replaced key can each still do, and names two things it had left out: an older status put back, and guesses about small plaintexts confirmed through content salts.
- **An unknown envelope version is junk,** not "upgrade needed": the header is not authenticated until a chunk opens, and the text already said a new envelope version uses a new path component.
- **After a restore under a new key,** objects sealed with the lost keys no longer raise a `key needed` notice forever, and question 3 states what keeping them costs compaction.
- **Blob sealing** must hash the bytes it seals; the determinism claim rested on that without saying it. Question 2 gains this as a reason for random salts.
- Smaller corrections: "every referenced blob" (not "current"; oplog-v2 Part 5 item 8), the count of blobs on the owner's graph (23,549, not 25,464), key and supersession records written with `If-None-Match`, the key code's three spare bits, statuses excepted from "a name never holds two plaintexts".

**Reconciled 2026-11-16** with compaction-v2 question 10's new recommendation (never re-encrypt old segments): Compaction and snapshots no longer reads as if re-encryption happens. The other mentions (question 1, Part 9 item 8, Part 10) already said so. Marked where made.

## Part 1: summary and threat model (not spec text)

Every object under a graph's prefix is an **envelope**: a 53-byte cleartext header (magic, envelope version, kind, key id, salt) followed by the padded plaintext sealed with ChaCha20-Poly1305 in 64 KiB chunks under a per-object key derived from the graph key and the salt. Content-named objects (segments, blobs, snapshot parts and manifests) are named by a keyed hash of their content under the graph's **name key**, so a name always denotes one plaintext. In the text below their salt is that keyed hash too, so encryption is deterministic; whether it should stay so is open question 1 and 2. Objects with fixed names that only their writers replace (key records, supersession records) have random salts. Each graph has its own keys. A key travels between the owner's devices as a synchronizable item in iCloud Keychain, in the access group that Nodal and `graph-syncd.app` share. The CLI never sees a key. The local database, its log, blob files and log exports are plaintext.

**Adversaries designed for:** the storage provider and anyone who obtains the bucket's contents (they see everything stored and every request, and keep it forever, including objects that compaction or a purge deleted); anyone holding a bucket token or an Azure credential (they also write and delete); a lost or stolen device (it holds the keys, its own credential and the graph in plaintext, with the full log if it is a Mac).

**Guaranteed without a key of the graph:** no label, node id, edge, data content, blob content hash, device name, version vector, head, retirement or label text can be learned from the bucket, and no object can be forged, altered, truncated, spliced, moved to another name or another graph without every reader rejecting it. Two limits (Refined 2026-11-14): a status or the directory can be replaced by an older version of itself, which is authentic (readers keep the larger heads and version vectors, see Devices), and any object can be deleted.

**Visible to the provider:** the graph id; device ids (as `ops/v1/` and `devices/v1/` prefixes), and the seq ranges and times of their segments, so how many changes each device made and when; the number of operations each snapshot covers (the `<total>` in its name); when each device's status changes; object sizes rounded up by Padmé (at most 12%, about 3% from 64 KiB up), which can still identify a known collection of files by its sizes; the number of blobs; which objects are fetched when, from which address and credential; the order of blob and segment uploads, and so which blobs a segment's upload needed; when a blob that already existed is reused (the upload skips it after a HEAD that succeeds); the key id in each header, so the number and timing of rotations and which key wrote each object; and, with deterministic encryption, which writes repeated an earlier plaintext. Part 3 lists exactly what determinism adds.

**Not protected:** the local database, its log, blob files and log exports (the operating system's file protection: FileVault, iOS Data Protection); a device in the wrong hands with its passcode (it holds every key, the current graph, and on a Mac the full history); authenticity between devices (any holder of a key can write as any device id, decision 5.4 is deferred); availability (a credential holder can delete); everything uploaded before a rotation, against whoever held the old key; content removed by a later purge, against anyone who copied the ciphertext before and holds a key; and, with the fixed name key of the text, the ability of an old-key holder who also gets the bucket's listing to recognise files they can guess that were uploaded after the rotation (open question 1).

**What a holder of a replaced key can still do** (Refined 2026-11-14; a thief whose device was rotated out). With the bucket's contents: read everything sealed with the keys up to theirs, which is everything uploaded before the rotation, whatever lagging devices seal with the old key before they notice it, and every blob first uploaded before the rotation even when a later change uses it again (blobs are never re-encrypted; the content is one they could already read). With the fixed name key they also hold the name key, so they can confirm a guess of any content-named plaintext written after the rotation: a guessable file from its blob name, and with content salts the plaintext of a status or the directory, which is small and partly guessable (Part 3). With a credential that still works: write segments and statuses under the old key that every device accepts (open question 5), and delete.

**What a credential holder without any key can still do** (Refined 2026-11-14): delete objects; put back an older status or directory; place junk under any name, which costs readers a second fetch and a notice; make an object look as if it needs a key by also placing a file under a key record's name, which raises a false `key needed` notice and, under a device's own prefix, makes that device take a new identity (see Copies of a database); and delete the newest key record, after which engines go back to the key before it (open question 10). None of these reveals or forges content.

**Trust added by the conveyance:** the keys rest in iCloud Keychain, end-to-end encrypted by Apple with the account's device passcodes, and in encrypted device backups (items that are not `ThisDeviceOnly` are included in them). That is the owner's choice (answer 1 of 2026-10-26).

## Part 2: specification text

### Scope (replaces the fourth bullet)

- Everything stored in object storage is encrypted and authenticated on the device with keys the provider never sees (see Encryption). The local database, including its operation log, the blob files and log exports are not encrypted by the protocol.

### Encryption (new section, after Blobs and before Object storage)

**Primitives** (permanent). Format version 1 encrypts with ChaCha20-Poly1305 (RFC 8439: 32-byte key, 12-byte nonce, 16-byte tag) and derives keys, salts and names with HKDF (RFC 5869) and HMAC (RFC 2104), both with SHA-256. These are the only cryptographic functions of the encryption layer. In Swift they all come from CryptoKit (`ChaChaPoly`, `HKDF<SHA256>`, `HMAC<SHA256>`, `SHA256`), and random bytes come from `SecRandomCopyBytes`. BLAKE3 stays the content hash that names data (set-data actions, blob files, redaction digests); it is not used as a cipher, a key derivation or a MAC. The Haskell implementation uses `crypton` (`Crypto.Cipher.ChaChaPoly1305`, `Crypto.KDF.HKDF`, `Crypto.MAC.HMAC`) only for the shared test vectors, since the CLI never talks to object storage.

Below, `‖` is concatenation, `hkdf(ikm, salt, info, n)` is HKDF-SHA256 (extract with `salt`, then expand with `info` to `n` bytes), `hmac(k, x)` is HMAC-SHA256 (32 bytes), and every `info` string is ASCII and part of this specification.

**Graph keys.** A graph's objects are encrypted with **graph keys**: 32 bytes each from the system's cryptographic random source. A graph key belongs to exactly one graph id and is never used for another graph. A graph has one key at first and gains one with every rotation and with every restore that starts a key (see Starting to use a key); it never changes its graph id. From a graph key `K` of the graph with id `G` (16 bytes):

- its **key id** is `hkdf(K, G, "io.github.lehmacdj.graph v1 key id", 16)`; it names the key in headers, object names, the Keychain and messages, and reveals nothing about it;
- its **encryption key** is `E = hkdf(K, G, "io.github.lehmacdj.graph v1 object encryption", 32)`.

**Name keys.** Every key has a **name key** `N`, recorded in its key record (see Key records). The first key `K₁` of a graph has `N = hkdf(K₁, G, "io.github.lehmacdj.graph v1 object names", 32)`. A key made by a rotation has the name key of the keys it replaces, so names never change with rotation (open question 1). A key made by a restore whose maker holds no key of the graph (see Finding the keys; every key is lost, or every key record is) has the name key derived from itself as for a first key, since a name key is known only from a key record or from the first key. A device that holds any key of a chain gets its name key from the record. Writers use the name key of their current key. A device knows more than one name key only if it holds keys from both sides of a restore under a new key.

**Object kinds and salts.** Every object is an envelope of one kind, which its name implies, and has a 32-byte **salt**:

| Kind | Object | Salt |
|---|---|---|
| 1 | segment | content salt |
| 2 | blob | blob salt |
| 3 | key record | random |
| 4 | supersession record | random |
| 5 | device status | content salt (D7, "for now"; open question 2) |
| 6 | device directory | content salt (as statuses; open question 2) |
| 7 | snapshot manifest | content salt |
| 8 | snapshot part | content salt |

- The **content salt** of an object of kind `k` with plaintext content `C` is `hmac(N, k ‖ C)`, `k` as one byte.
- The **blob salt** of the blob whose BLAKE3 content hash is `H` is `hmac(N, 2 ‖ H)`. It depends on the content only through `H`, so a device computes a blob's name from the set-data action alone.
- A **random** salt is 32 bytes from the random source, chosen anew for each write.
- The **name tag** of a version vector `V` is `hmac(N, 9 ‖ V)` with `V` deterministically encoded as in a snapshot manifest. Domain byte 9 is not an object kind; it only names snapshot directories.

Objects defined later take the next kind numbers (purge records, if they come, are one).

**Envelope** (permanent). An envelope is a 53-byte header followed by the sealed body:

| Offset | Size | Field |
|---|---|---|
| 0 | 3 | magic: the ASCII bytes `gso` |
| 3 | 1 | envelope version, `1` |
| 4 | 1 | kind |
| 5 | 16 | key id of the graph key used |
| 21 | 32 | salt |

The **object key** is `hmac(E, kind ‖ salt)`, with `E` the encryption key of the graph key the header names. The **framed plaintext** is the content length `L` as an 8-byte big-endian unsigned integer, the content (`L` bytes), and zero bytes up to the padded length `P = padmé(L + 8)`. It is cut into chunks of 65,536 bytes, the last holding the remaining 1 to 65,536 bytes. Chunk `i` (from 0) is sealed with ChaCha20-Poly1305 under the object key, with the nonce `i` as an 11-byte big-endian integer followed by the byte `1` for the last chunk and `0` for every other, and with the 53 header bytes as associated data. The body is the sealed chunks in order, each its ciphertext followed by its tag. An envelope is `53 + P + 16·⌈P / 65536⌉` bytes.

**Padding** (permanent; fixed by the format, not by writers). For `n ≥ 2`, `padmé(n)` rounds `n` up to a multiple of `2^(e − s)`, where `e = ⌊log₂ n⌋` and `s = ⌊log₂ e⌋ + 1` (Padmé, Nikitin et al. 2019). It adds at most 12% and leaves about `log₂ log₂ n` bits of a length visible.

**Opening an envelope.** A reader opens an envelope against the kind its name implies, and checks in order:

1. the magic, and that the length is at least `53 + 8 + 16`; otherwise the object is **junk**;
2. the envelope version is `1`; otherwise junk. (Refined 2026-11-14: this said that an unknown version means an upgrade is needed. A new envelope version uses a new path component, see Object storage, so no program writes another version under `v1/`; and the byte is not authenticated, so anyone with a credential could otherwise raise that report, or make a device take a new identity through the own-remote check. A newer format is found by the format check's listing, and a newer plaintext format version inside an opened envelope is still reported as before.)
3. the kind is the one its name implies; otherwise junk;
4. the key id names a key the reader can read with (see Finding the keys); if not, the reader lists `keys/v1/` again (once per key id per run): if a key record for that id is listed, the object **needs a key** (below), otherwise it is junk;
5. the chunk count and `P` follow from the length; every chunk opens; the chunk whose nonce ends in `1` is the last and the object ends right after it; `L + 8 ≤ P`, `P = padmé(L + 8)` and the padding is zero; otherwise junk;
6. for a content salt, the salt equals `hmac(N, kind ‖ content)`, with `N` the name key of the key the header names; for a blob salt, the BLAKE3 hash of the content is the wanted `H` and the salt equals `hmac(N, 2 ‖ H)`; and the name agrees with the salt and the plaintext (see Object storage and Key records); otherwise junk.

Junk is handled as a content-hash mismatch was: an object that fails step 1, 2, 3, 5 or 6 is fetched once more in the same run (it may have been damaged in transit) and is invalid only if the second fetch fails too. Passing steps 5 and 6 means that the object was written by a holder of the key, for this graph, this kind and this name, and that nothing was cut off, reordered or swapped between objects.

**Why this is enough** (Refined 2026-11-14; not a rule, the argument for the rules). ChaCha20-Poly1305 by itself does not commit to its key: a ciphertext can be made that opens under two keys. Here a reader never tries keys: it takes the one key whose id the header names, the id is a hash of that key, and the header is authenticated with every chunk, so an envelope opens under one key only. Each object key seals at most one object's chunks, each under its own nonce, so the cipher's limits (2^32 blocks per nonce, a fresh nonce per message) are never near: a chunk is 1,024 blocks. Steps 1 to 4 read bytes that are not yet authenticated, so nothing but "junk" or "needs a key" may follow from them.

**An object that needs a key** is neither junk nor used. It never counts as invalid, and it is fetched again only when the keys the engine can read with change. The engine adds a `key needed` notice naming the key id, unless a key record it can open lists that key id among its lost keys: those objects were given up by a restore under a new key and are passed over silently (Refined 2026-11-14: without this, every device would show the notice for good after such a restore). For each kind:

- a segment that needs a key is passed over: the reader goes on with the device's other listed segments, and the device's operations wait only from the first seq that no readable segment holds (the version vector cannot pass it). A merged segment sealed with a key the reader lacks therefore costs nothing while the segments it merged still exist;
- a status or the directory that needs a key leaves what the reader recorded from its last readable version in force: a device's head stays at the last head the reader read (heads never decrease), and the reader applies that device's operations through it;
- a snapshot that needs a key is skipped, as one that fails its checks;
- a blob that needs a key records `key needed` on its want.

The own-remote check treats one case differently (see Copies of a database).

**Determinism.** For an object with a content or blob salt, the salt is a function of the content, and the object key and nonces are functions of the salt and the graph key. So the same object written twice with one key is the same bytes, and no key and nonce ever seal two different chunks except with negligible probability (an HMAC-SHA256 collision, or a BLAKE3 collision for blobs). Writers with different keys of one chain produce different bytes under the same name. What a name always denotes is one plaintext: **the name of a content-named object or of a record never holds two different plaintexts**. That is the property the protocol relies on (retried uploads, `uploaded_key`, compaction, snapshot builders). It holds for content-named objects by construction, and for key and supersession records because their writers never replace them. Statuses and the directory are the exception: they are named by role, their plaintext changes, and conditional writes order their versions (Refined 2026-11-14: this sentence claimed the property for them too). (Part 3 lists every rule that depends on this.)

For a blob the argument has a condition (Refined 2026-11-14): the blob salt comes from `H`, not from the bytes being sealed, so the bytes sealed must be the ones that hash to `H`. If a blob file changed between hashing and sealing (damage, since blob files are immutable), two different contents would be sealed with one key and nonce, which reveals where they differ to anyone holding both ciphertexts and lets them forge that chunk. So a sealer computes the BLAKE3 hash of the bytes as it seals them, and if the result is not `H` it abandons the upload and treats the file as one whose content does not match its name. Random salts (open question 2 (b)) need no such condition.

**Streaming.** Every envelope can be sealed and opened a chunk at a time. Blobs are never held whole in memory for encryption: sealing knows `P` from the file's size and the salt from its hash before it starts, and checks the hash again over the bytes it seals (see Determinism); opening writes each opened chunk to the temporary file in `blobs/` and computes the BLAKE3 hash as it goes, and the file is renamed into place only after the last chunk opened, the padding checked and the hash matched. An object is fetched by one GET, or by ranges that all carry `If-Match` with the first response's ETag (as a resumed download does), so an overwrite with equal plaintext between requests cannot mix two writes' bytes.

### Keys in the bucket (new section, after Encryption)

**Key records.** For every key `K` of a graph, the bucket holds its key record at `keys/v1/<key id hex>.key`: an envelope of kind 3 sealed with `K` itself, whose content is a deterministically encoded CBOR array:

| Index | Field | Type |
|---|---|---|
| 0 | format version, `1` | uint |
| 1 | graph id | bytes(16) |
| 2 | key id of `K` | bytes(16) |
| 3 | name key `N` of `K` | bytes(32) |
| 4 | older keys: `[key id, graph key]` of every key of the graph its writer could read with, ascending by key id | array of `[bytes(16), bytes(32)]` |
| 5 | lost keys: key ids of keys this key replaces that its writer could not read with, ascending | array of bytes(16) |

A reader checks that the header's key id, field 2 and the name agree, that field 1 is the remote's graph id, that every older key's id is its derivation, and that field 3 equals the name key in the records of the older keys it lists when it can open them; otherwise the record is junk (the engine adds an `invalid key record` notice). The record of a first key lists no older and no lost keys, and its field 3 is derived from that key. Field 5 is non-empty only for a key made by a restore. A key record is how a device knows that a key it holds is a key of this graph: it is, exactly when its record is listed under the graph's `keys/v1/` and opens.

A key `K'` **replaces** every key its record lists in field 4 or field 5, and every key those replace (Refined 2026-11-14: defined here because the rules below and compaction-v2's deletion rule use it). A record lists only keys that existed before its own key was made, so replacement has no cycles.

**Supersession records.** When a key `K'` replaces a key `K` that its maker holds, the bucket holds `keys/v1/<K id hex>.next-<K' id hex>`: an envelope of kind 4 sealed with the old key `K`, whose content is `[1, graph id, K id, K' id]`, checked against its name and header like a key record. It carries no key material: it tells a holder of `K`, authentically, that `K` has been replaced and by which key. A supersession record whose new key has no listed key record is ignored. Its one reader is a device that holds `K` and not yet `K'`, which cannot open `K'`'s record (Refined 2026-11-14: a device that holds `K'` learns the same from `K'`'s record, see Finding the keys, step 3).

**Writing records.** Key and supersession records are written only by the steps of Starting to use a key, and never replaced: a writer writes with `If-None-Match: *`, and if that fails because the name exists it fetches the object and overwrites it only if it is junk (Refined 2026-11-14: this was a fetch followed by an unconditional write; statuses already need conditional writes, so every provider has them). So each such name holds one plaintext.

**Finding the keys.** An engine works out the keys of its graph from the graph's key items in its Keychain (see Keys on devices) and the graph's `keys/v1/` listing: when it starts, before the own-remote check, its first discovery and its first upload; at each occasional format check; and when an object names a key id it cannot read with. While it lacks a key it needs, it also reads its Keychain again (a local read, no request) at every discovery and when the app comes to the foreground, since iCloud Keychain may have delivered it.

1. The graph's **held keys** are the key items whose key record is listed and opens. A key item of this graph whose record is not listed is an **unrecorded item**: an engine never reads or writes with it, and only a restore uses it (see Restoring a remote). An engine with no held key does not sync the graph: it uploads and downloads nothing, its own operations wait in `op`, and it records `key needed` ("this device doesn't have the graph's key yet; it arrives through iCloud Keychain from a device that syncs the graph"). If `keys/v1/` lists nothing at all while this device has uploaded before (`uploaded_seq > 0`), the engine records `remote lost its keys` instead ("the remote no longer holds this graph's key records; restore it with ge sync restore"), and makes no key itself.
2. The keys it **can read with** are the held keys and, transitively, the older keys their records list. It keeps them in memory for the run.
3. A held key is **superseded** when a key record the engine can open says that its key replaces it (it lists the held key's id in field 4 or 5), or when a supersession record for it is listed and opens with it. (Refined 2026-11-14: the first clause covered only field 5. A supersession record can be deleted by anyone with a credential, or lost with part of the bucket; with only that to go on, a device holding old `K₁` and new `K₂` would then see two keys not superseded and take the larger id, which is `K₁`'s half the time. `K₂`'s record names `K₁` and cannot be changed without `K₂`. Losing `K₂`'s record as well is open question 10.) The **current key** is the held key with the largest key id (compared as bytes) among those not superseded. Every object the engine writes from then on is sealed with the current key and named with its name key.
4. If every held key is superseded, the device has been **rotated out** until the newer key reaches its Keychain. It stops uploading and writes no status (its own operations wait in `op`; nothing is lost). It goes on applying what it can read: segments sealed with keys it can read with, through the heads it last read. Other devices' statuses written after the rotation need the new key, so in practice its view of the graph stops moving soon after theirs do. It records `key needed` naming the newer key id.

An unauthenticated record (junk, or one sealed with a key the reader cannot read with) can neither supersede a key nor change the current key.

**Starting to use a key.** Three steps make a key: switching a graph to synced (its first key), rotating, and a restore that starts a key (see Restoring a remote). Each, in the step that runs holding the engine lock (see Running a recovery), generates the key, stores its Keychain item, and only then records its key id in `sync_state.key_pending` in the transaction of the step; if the item cannot be stored, the step fails and changes nothing. While `key_pending` is set the engine uploads nothing else, and it first, each step idempotent:

1. writes the key record of the pending key, unless it is already there: as older keys, every key it can read with, and for a restore also every unrecorded item of the graph (none for a first key); as lost keys, the key ids of the records listed under `keys/v1/` that it cannot open (none except in a restore); and as name key, the name key of its current key if it has one, else one derived from the pending key;
2. writes a supersession record to the pending key from each held key that the pending key's record, as it now stands in the bucket, lists as older (none for a first key, or for a restore that holds no key);
3. deletes `key_pending`, in a transaction of its own.

So a key record always exists before any object sealed with its key, and an engine that crashes resumes from `key_pending`. (Refined 2026-11-14: step 2 wrote "from each held key that is not superseded", worked out again after a crash. A key that arrived between the two steps would then get a supersession record without being in the record, and a key that someone else had superseded meanwhile would get none. Reading the list back from the record keeps the two in agreement. Step 1's lost keys were "the records listed, for a restore that holds no key", which left out records a restore cannot open while it holds other keys.) A Keychain item whose key never got a record (the step's transaction did not commit) is an unrecorded item: engines ignore it, and a later restore lists it as an older key, which is harmless since it sealed nothing.

**Rotating the key** makes objects written from then on unreadable to holders of only the old keys. It rewrites nothing: objects sealed with older keys stay readable to every holder of a newer key, through the key records. A rotation is a user action on one device (`ge sync rotate-key <dir>`, or the app's "Replace this graph's key"). Every other device keeps writing with the old key until it finds the supersession record (at its next start or format check, or as soon as it fetches an object sealed with the new key, which includes the rotating device's next status); from then on it writes with the new key if iCloud Keychain has delivered it, and otherwise is rotated out until it arrives (step 4 of Finding the keys). Objects written with the old key meanwhile are valid and applied everywhere. Segments are cut from plaintext operations and sealed when uploaded, so operations that waited are uploaded under the new key. Paused devices learn of the rotation when they resume, retired devices never need to.

**Two keys started at once** (two rotations, two restores, or one of each). Both new keys get records and both supersede the old keys their makers held; iCloud Keychain carries both to every device; every device then takes the one with the larger key id as current, and both stay readable. Until a device holds both, objects sealed with the one it lacks need a key, so their changes look delayed, never lost. Nothing needs the user.

### Keys on devices (new paragraphs in Sync configuration)

**Key items.** Each graph key is one generic password item in the data protection keychain (`kSecUseDataProtectionKeychain`), in the access group `YJTZ9H869C.io.github.lehmacdj.graph` that Nodal (iOS and Mac Catalyst) and `graph-syncd.app` share, with service `io.github.lehmacdj.graph.key`, account `<graph id hex>.<key id hex>`, the 32 key bytes as data, `kSecAttrSynchronizable` set, and `kSecAttrAccessibleAfterFirstUnlock` (synchronizable items cannot be `ThisDeviceOnly`), so that engines started at login or in a background refresh can read them and iCloud Keychain carries them to the owner's other devices. An item's data is a function of its account (the key id is derived from the key), so two devices never write different data under one account and iCloud Keychain has no conflict to resolve. Bucket credentials stay a separate item per device, `ThisDeviceOnly`: an R2 or S3 token, or on Azure a per-device credential (see the providers decision).

**Nothing deletes a key item automatically.** Deleting a synchronizable item deletes it on every device, and old keys are needed to read the history in the bucket and to backfill a new device's log. Retiring (with or without `--force`), pausing, rotating, restoring and taking a new identity keep every key item. Only an explicit action that says it acts on every device may delete a graph's keys (open question 9).

**Who reads keys.** Engines read them (on iOS the app's engine, on a Mac `graph-syncd`); the program that makes a key writes it (`graph-syncd` for `ge sync`, or the app). The apps may read a key to show it, only after the device owner authenticates (`LAContext`, `deviceOwnerAuthentication`). The CLI never reads or writes keys, and no key is ever written to `graph.sqlite3`, `config.json`, logs, `sync_state`, a log export or the bucket in the clear. Key ids are not secret and may appear anywhere.

**The key code** (permanent: a code once shown must stay valid). A graph key is shown to the user as `gk1-` followed by Crockford base32 (alphabet `0123456789abcdefghjkmnpqrstvwxyz`) of the 32 key bytes and the first 2 bytes of their SHA-256 hash, 55 characters in groups of 5 separated by hyphens. The 34 bytes are 272 bits and 55 characters hold 275, so the last character's three low bits are zero (Refined 2026-11-14: unstated before). A reader of a code accepts either case, ignores spaces and hyphens, maps `i` and `l` to `1` and `o` to `0`, and refuses a wrong check or spare bits that are not zero (`invalid-key-code`). In version 1 the code is only shown, so that the owner can keep a copy outside iCloud; entering a code is not built, but the format allows it: a device given a code finds the graph by trying the code's key against the graph's key records (`wrong-graph-key` if none opens), and the record's older keys make one code enough to read everything sealed with that key and the keys it replaces. It does not open objects sealed with a key started at the same time as the code's (see Two keys started at once) until a later key replaces both.

### Object storage (replaces the layout, the key paragraph, the segment format paragraph and the first sentence of the checks)

Everything for a graph lives under `<prefix>/<graph id hex>/` (as before). All hex is lowercase. Every object is an envelope (see Encryption).

```
ops/v1/<device hex>/<seq end>-<seq start>-<salt prefix>.seg      kind 1
blobs/v1/<blob salt hex>                                         kind 2
keys/v1/<key id hex>.key                                         kind 3
keys/v1/<old key id hex>.next-<new key id hex>                   kind 4
devices/v1/<device hex>                                          kind 5
devices/v1/directory                                             kind 6
snapshots/v1/<total>-<vv name>/manifest-<salt prefix>.snap       kind 7
snapshots/v1/<total>-<vv name>/<part>-<salt prefix>.part         kind 8
```

Segment keys start with the last seq they contain, zero-padded to 20 digits, so that every segment holding operations above some seq sorts after that seq. A `<salt prefix>` is the first 16 bytes (32 hex digits) of the object's content salt, so a retried upload writes the same key, and the name reveals nothing about the content without the key. A blob's key is its full blob salt (64 hex digits). `<vv name>` is the first 16 bytes of the name tag of the snapshot's version vector; `<total>` and `<part>` are as the compaction design gives them. An object name never holds two different plaintexts (see Determinism); content-named objects are written with identical bytes by every holder of the same key. Statuses and the directory are overwritten in place, with conditional writes (see the devices design). The `v1` path component is the object format version, which includes the envelope; a new envelope version or plaintext format uses a new one.

The plaintext of a **segment** is a CBOR array `[ 1 (format version), graph id (bytes16), device (bytes16), seq start, seq end, [ op bytes ... ] ]`, deterministically encoded, where each operation is embedded as a CBOR byte string holding its original encoding (or a more reduced form, see Forms of an operation in the compaction design). The plaintext of a blob object is the blob's content. A log export holds the same segment plaintexts, unencrypted, named by a BLAKE3 prefix of the plaintext (see the op-log design).

A reader checks a segment before applying anything from it: it opens the envelope (the salt's first 16 bytes must equal the name's salt prefix), then checks that the plaintext's graph id is the remote's, its device and range match its key, and it holds exactly the operations from seq start to seq end of that device, in order, each with that device and seq (read from keys 1 and 2). A segment that fails is not applied, and the engine adds an `invalid segment` notice; a segment that opens and whose plaintext names an unknown format version is not applied and the engine reports that an upgrade is needed (an unknown envelope version is junk, see Opening an envelope); a segment that needs a key is passed over (see Encryption). In the rest of the paragraph, "a content hash that does not match" reads "junk under Opening an envelope".

### Discovery (amendments)

The occasional format check lists `keys/v1/` too (see Finding the keys). A segment, status or directory that needs a key is listed or read at every discovery but fetched again only after the keys the engine can read with change. A device whose status needs a key keeps the head last read for it.

### Upload (amendments)

Uploads wait while the engine has no current key, or `key_pending` is set (see Keys in the bucket). Each segment is cut from the operations in `op` and sealed with the current key only when it is uploaded; the status that announces a cut is sealed with the same key. For each segment the engine first uploads every referenced blob that is missing remotely, checking with HEAD for the blob's name, then the segment, then the status. (Refined 2026-11-14: this said "every referenced current blob", which would be a relaxation of the spec's rule that nobody decided; oplog-v2 Part 5 item 8.) Inline data (a set-data's optional content) travels inside the encrypted operation and is never uploaded as a blob.

### Blobs (amendments)

"The engine verifies a blob's hash before uploading it and after downloading it" reads "The engine verifies a blob's hash before sealing it and while opening it (see Streaming)." A blob object that opens but whose content does not hash to the wanted `H` is junk; after the second fetch the failure is recorded on the want ("the stored copy is damaged or was written with a wrong key"). A label text longer than the inline limit is a blob like any other. A device that holds a blob and finds junk under its name uploads it again, replacing the junk; otherwise the HEAD before every upload would find the name taken and the content would never reach the bucket (Refined 2026-11-14). A reader looks for a blob under the name its current key's name key gives, and only if that is missing, under the names of the other name keys it knows (there is more than one only after a restore under a new key). `ge blob gc` deletes a blob object by the name its current name key gives.

### Copies of a database (amendments to The engine double-checks against the remote)

"Holds exactly the local operations" and "holds different bytes" are comparisons of the opened segments' operations by the same-operation rule of the compaction design. A segment under `uploaded_key` is still not fetched, since its name holds one plaintext. "A segment there of a format version the engine does not know" means an envelope that opens and whose plaintext names an unknown format version; an envelope of an unknown envelope version is junk (Refined 2026-11-14, see Opening an envelope, step 2). Add after the sentence on segments of an unknown format version: "An own segment above `uploaded_seq` that needs a key (its key's record is listed but this device does not hold the key) was written by another database holding this device id with a key this database never used: the engine takes a new identity, as for an unknown format version." Add: "Graph keys are not part of the database. A restored or copied database finds them in the Keychain if iCloud Keychain or a restored encrypted backup brought them; otherwise its engine reports `key needed`."

### Modes (amendment to Switching a local graph to synced)

Add: "Switching makes the graph's first key (see Starting to use a key). The engine then writes the key record, its entry in the directory and its status, in that order, before it uploads the log from seq 1." What switching does when the prefix already holds key records (two copies of one local graph, both switched) is operation log question 10; a second first key there would be a second chain with a name key of its own (Refined 2026-11-14).

### Restoring a remote (encryption paragraphs; replaces the encryption amendments to Re-seeding a lost remote)

A restore (`ge sync restore <dir>`, `--from <dir>`, or the app's Recovery section) uploads under the graph's own id and seals everything it uploads with its current key. Before uploading, it finds the keys as an engine does, and:

- if it has a current key and every key item of this graph in its Keychain has a listed record, it uses that key;
- if its Keychain has unrecorded items of this graph (the bucket lost their records, or a copy of the remote from before a rotation was copied back), it starts a new key (see Starting to use a key): its record lists every key the restore can read with and every unrecorded item as older, and names as lost every listed record it cannot open. A restore never goes back to a key that may have been replaced. The new key carries the name key of the restore's current key if it has one. If it has none (every record is gone), the new key has a name key of its own, and blobs that survived in the bucket under the old names are not found again, although their keys are held; they count as blobs no device holds. (Refined 2026-11-14: this bullet said "every key it holds", but an item without a record is not a held key, so the record would have listed nothing and the old objects would have been junk. The name-key consequence was unstated.)
- if its Keychain has no key item of the graph at all, it starts a new key with a name key of its own, whose record lists the key ids of any records still under `keys/v1/` as lost keys. This is a **restore under a new key**; it asks first, saying that blobs no device holds stay unreadable, and that it is right only when no device has a key any more. What happens to the objects the lost keys sealed is open question 3.

A device cannot tell that every copy of a key is lost, only that its own Keychain has none (Refined 2026-11-14). If another device still holds an old key and has not received the new one, that device cannot open the new key's record and nothing supersedes its key for it, so it goes on writing with the old key. Its objects need a key on the restored side and are passed over, and it shows `key needed` for the new key, since every status written after the restore needs it. Nothing is lost: once iCloud Keychain brings either key to the other side, the new key's record makes every device follow the new key and the passed-over objects are read.

A restore writes the directory and the statuses D10 calls for, sealed with the key it uses. A log export restored with `--from` is sealed on upload; a copy of the remote copied back is used as it is, and needs the keys it was sealed with. Other devices then find the new key's supersession records (or, after a restore under a new key, its lost-keys field) and follow it as after a rotation.

### Joining and unions (amendments to Sync configuration)

`ge sync join <dir> <graph id>` and `ge sync join --merge` check, before changing anything, that `keys/v1/` lists a record (`graph-not-found` otherwise) and that a held key opens one (`key-not-here`: "this device's Keychain has no key for graph <id> yet; it arrives through iCloud Keychain, so check that iCloud Keychain is on here and on a device that syncs the graph, then try again"; open question 6). A union uploads the other graph's operations from this device's plaintext log, sealed with this graph's current key; the other graph's keys and remote are never read. The statuses a union writes for the other graph's device ids are sealed with the current key.

### Compaction and snapshots (requirements on the compaction design)

A compactor opens every input (so it needs the keys they were sealed with; every engine has them through the key records), builds the merged plaintext from the operations' most reduced forms, and seals it with its current key. Two compactors with the same key write the same object. With different keys of one chain (one has not yet seen a rotation) they write the same name with the same plaintext and different bytes, which is allowed and leaves nothing to clean up. A compactor justifies deleting a segment only by segments it has opened and checked in that pass, never by finding an object under an expected name, and it never deletes a segment it cannot open. While the name key never changes within a chain, the outranking clause "sealed with a key that replaces `X`'s" decides almost nothing: equal plaintexts under a chain have equal names. It matters if names come from each key (open question 1 (b)). Under a fixed name key it matters in one case only: a restore under a new key starts a new name key, and a compactor that later holds a found lost key as well can open segments of one range on both sides, under different names. (Reconciled 2026-11-04: this said "never decides anything", which missed that case. Compaction-v2 keeps the clause.) "A key that replaces" is the relation defined under Key records. A compactor never opens an object sealed with a key newer than its current key without first taking that key as current (an unknown key id makes it find the keys again), so a merge never moves operations back under a replaced key. A compactor that cannot open an input leaves its block alone; a rotated-out device compacts nothing. After a restore under a new key that keeps the old objects (open question 3 (a)), that rule leaves every block overlapped by a segment sealed with a lost key unmerged for good, unless the compaction design lets a compactor pass over such a segment when the segments it can open hold every seq of the block, as a reader does (Refined 2026-11-14; compaction-v2's Building a block, conditions 2 and 3, does not allow it today). Snapshot manifests and parts are envelopes of kinds 7 and 8 with content salts; the vv name is the version vector's name tag. Compaction never touches `blobs/`, so re-encrypting history after a rotation (compaction question 10) would leave every blob under the key it was first sealed with. (Reconciled 2026-11-16: compaction question 10 now recommends never re-encrypting; old segments move under a newer key only when an ordinary merge rewrites them.)

### Devices: statuses and the directory (amendment to the devices design)

Statuses are kind 5 and the directory kind 6. Each is written with the writer's current key; a writer that has no current key (rotated out, or no held key) writes neither. A restore and a union write statuses for other device ids with their current key (D10). A status or directory that needs a key leaves the reader's recorded values in force (see Encryption). A 412 on a status write whose new content needs a key the engine lacks means a newer key exists: the engine is rotated out, as the devices design says. Since a credential holder can put back an older status, readers keep the larger head and version-vector values, as the devices design says.

### Processes on one device (amendments)

The table's engine rows read "engine; reads the graph keys"; Nodal on a Mac: "client only; it makes keys when it enables sync, rotates or restores, and may show one after the owner authenticates"; the CLI: "client only; it never reads credentials or graph keys". `ge sync rotate-key <dir>` and `ge sync restore <dir>` run through the recovery procedure: the host lets go of the graph, the local step makes the key and sets `key_pending`, the host resumes, and the command waits until `key_pending` is gone (and, for a restore, until its uploads finish).

### Schema (amendments to the `sync_state` comment)

Add `key_pending (TEXT: the key id, in hex, of a key whose records the engine must write before uploading anything else)`, and the notice kinds `key needed`, `invalid key record` and `remote lost its keys`. `ge sync status` and the sync page show each graph's current key id, how many keys it can read with, whether a key is needed, and whether the device is rotated out.

### Key lifecycle (new subsection of Sync configuration)

**First sync.** `ge sync add <dir>` (through `graph-syncd`) or the app's "Enable sync" switches the graph to synced and makes its first key in one step. The engine writes the key record before anything else. The device needs iCloud Keychain on for other devices to join; setup offers to show the key code (open question 7).

**A new device.** iCloud Keychain brings the graph's key items (usually within minutes, when both devices are online and unlocked). The device gets its own bucket credential (`ge sync set-credentials`, or the app's Credentials section) and joins, which refuses with `key-not-here` until a held key's record opens. A new device that keeps the full log backfills history sealed with older keys through the older keys its current key's record lists.

**Rotation.** See Rotating the key. Other devices need nothing from the user: they pause at most until iCloud Keychain delivers the new key.

**A lost or stolen device**, in this order:

1. Revoke that device's bucket credential at the provider: on R2 or S3, delete its token; on Azure, delete its service principal or its stored access policy. This alone stops it from reading, writing or deleting anything in the bucket, including writing operations other devices would accept.
2. Take it out of iCloud Keychain: remove it from the Apple account (Find My, or the account's device list), or erase it remotely. Until this is done, iCloud Keychain delivers every new key to the lost device too, and step 3 protects nothing.
3. Rotate the key of every graph the device synced (one key per graph), from a remaining device.
4. Retire its device id (`ge sync retire <dir> <device>`, or the sync page). Steps 3 and 4 may come in either order.

Rotation protects what is written afterwards from a holder of the old keys who later gets the bucket's contents another way. It cannot protect what was uploaded before, the graph and (on a Mac) its full history in the lost device's database, or anything while the device's credential is still valid.

**A lost key.** One device losing its items (a reset Keychain) gets them back from iCloud Keychain; until then its engine reports `key needed` and its edits wait in `op`. If every copy is lost (iCloud Keychain reset everywhere, no saved code), a device that keeps the full log restores under a new key: the graph keeps its id and its whole history, and every device picks up the new key through iCloud Keychain. What is lost is the content of every blob that no device holds (the log keeps only hashes, and the bucket's copies are sealed with the lost keys), and the snapshots. A graph synced only by devices that do not keep the full log (iOS by default) can restore only what those devices hold: the current state their tables imply is not enough, since nothing re-adds facts from tables (decided 2026-11-04), so history and facts of devices that are gone have gaps. Entering a saved code (not built in version 1) would make the old objects readable again. The app's setup screen says so.

## Part 3: deterministic encryption, where the design relies on it (not spec text)

D7 asked for deterministic encryption to be revisited as a whole. This part separates two things the text bundles: **deterministic names** (equal plaintext gives equal object names) and **deterministic bytes** (equal plaintext gives equal ciphertext). In the text both come from the content salt. They can be separated: an object can be named by a keyed hash of its content and still be sealed under a random salt, with the reader checking the name against the opened plaintext instead of checking the salt.

### Every rule that depends on equal plaintext giving equal names or bytes

| Object | Rule | Needs equal names | Needs equal bytes |
|---|---|---|---|
| Blob | A reader finds a blob from the set-data alone (`H` → name) | yes, essential: there is no other index | no |
| Blob | Upload skips a blob the remote has (HEAD by name), so content on two nodes, `mg` copies by hash, and two devices importing one file make one object | yes | no |
| Blob | `ge blob gc` deletes by name from `H`; blob wants and pins are keyed by `H` | yes | no |
| Segment | A retried upload writes the same key, so a crash between PUT and recording leaves no duplicate | yes (else duplicates, which readers tolerate) | no |
| Segment | `uploaded_key`: the object under the recorded name is that upload, so the own-remote check fetches nothing at a normal start | no: a random name recorded at upload works the same | no |
| Segment | Two compactors of one block write one object | yes (else two objects of one range) | no: the text already allows different bytes across keys |
| Segment | Compaction's deletion rule: "`Y`'s name differs from `X`'s" and outranking | yes, as written. With random names, equal range, forms and key never outrank each other, so a tiebreak is needed (below) | no |
| Snapshot | Builders of the same `V` meet one directory and skip parts already present (HEAD) | yes | no |
| Snapshot | The vv name in the directory lets readers order snapshots and builders find "the same snapshot" | yes | no |
| Status, directory | No-op rewrites leave the ETag unchanged, so readers' conditional GETs answer 304 | no | yes, on R2 and S3, whose ETag for a single PUT is an MD5 of the bytes; not on Azure, whose Put Blob documentation describes the ETag only as a value for conditional requests (its example is `"0x8CB171BA9E94B0B"`, not a hash) and returns the content hash separately as `Content-MD5` (re-checked 2026-11-04 on learn.microsoft.com, `put-blob`) |
| Status, directory | Conditional writes (If-Match) settle races | no | no: they compare ETags of what the writer read |
| All | Padmé is fixed by the format "because two writers of one object must produce the same bytes" | no | yes, as justified; fixed padding is still the simplest rule without that reason |

Nothing in the protocol needs deterministic bytes for correctness. The one benefit of them is unchanged ETags after no-op rewrites of statuses and the directory, and writers already avoid such rewrites: a device writes its status when its head, version vector or name changed, at start only "if the status it reads differs from what it would write" (devices.md section 4), which a writer can judge by comparing plaintexts. Deterministic names are essential for blobs and convenient for segments and snapshots.

### What determinism reveals

To the provider, without a key:

- **Blob reuse.** Because blob names are a function of `H`, a set-data whose blob is already in the bucket uploads nothing, and the provider sees a HEAD that succeeds on an old object just before a segment upload. So it learns that some change reused content stored earlier, and which object, and so when that content was first uploaded. Examples: `mg` (copies data by hash), reverting a node to an earlier version, the same file imported on two nodes or two devices. It does not learn the content, the node, or the hash.
- **Names across rotations.** With the fixed name key, a blob keeps its name forever, so the provider can link uses of one blob before and after a rotation. It could do the same from the HEAD pattern alone.
- **Repeated plaintexts (deterministic bytes only).** A segment retried or merged twice with one key, and a status rewritten without change, give equal bytes. The first is already visible from the names and ranges. The second is "a write changed nothing", which writers avoid.
- **Nothing across graphs.** Each graph has its own name key, so the same file in two graphs has unrelated names.

To a holder of an old key (a thief whose device was rotated out, if they also get the bucket's listing): with the fixed name key they hold the name key, so they can compute the name of any file they can guess and see whether, and when, it was uploaded, including after the rotation. They cannot open objects sealed with the new key, nor see which node uses the blob. With per-key name keys this stops at the rotation.

The same holds for every content salt, not only for blob names (Refined 2026-11-14). A content salt is `hmac(N, kind ‖ content)` and sits in the cleartext header, so a holder of `N` can test a guess of the whole plaintext of any content-salted object. A segment or a snapshot part holds random node ids and cannot be guessed. A status can: it holds a device name, a head, a version vector and a few flags, and someone who knew the devices before the rotation can try heads and counts until the salt matches, and so follow how much each device writes after the rotation. Random salts (question 2 (b)) remove this for statuses and the directory, which then carry no keyed hash at all; segment and snapshot names keep a 16-byte keyed hash, which stays unguessable. A name key per key (question 1 (b)) removes it for everything.

**What content salts ask of writers** (Refined 2026-11-14). A content salt makes the key and nonces a function of the plaintext, so the cipher is safe only if the salt really was computed from the bytes sealed. For segments, statuses and snapshots the sealer computes both from one buffer. For a blob the salt comes from the recorded hash `H`, and the bytes come from a file read later, so the sealer must check the hash over the bytes it seals (Part 2, Determinism). With random salts no such condition exists: a fresh salt gives a fresh key whatever the bytes are.

### The alternatives and what each costs

Each is costed by its lasting complexity (rules and concepts the finished system keeps), implementation effort (nothing is built, so effort is the code to write), and runtime cost.

**Blob names** (open question 1):

- *(a) A name key fixed for a key chain* (the text). Lasting: one name per blob; one HEAD, one GET, one gc rule; the compaction clause "a key that replaces" never decides anything. Effort: least. Runtime: none. Reveals: blob reuse to the provider; guessed files to old-key holders, after rotations too.
- *(b) A name key per key.* Lasting: after a rotation a blob has a name per key. A writer uploads an old blob again when a new set-data uses it (or HEADs every key's name first); readers try each key's name, newest first, paying a 404 per newer key for blobs written before; `ge blob gc` deletes every name; compaction needs the "key replaces" clause, since two compactors on either side of a rotation write one range under two names; snapshot names change at a rotation. Effort: those five places. Runtime: one 404 per newer key per old-blob read, and re-uploads of reused blobs after each rotation (the number of reused blobs is not measured). Reveals: blob reuse within one key; nothing to old-key holders about later uploads. The re-upload hides that old content is in use again, not the content: the old-key holder could already read the copy uploaded before the rotation (Refined 2026-11-14).
- *(c) A random blob object id in the set-data action.* The writer (the CLI included: it needs no key, only random bytes) picks a 16-byte id when it stores new content, records it beside the hash in the local `data` row, and reuses it for the same hash on that device; the object is `blobs/v1/<id hex>`, and the reader checks the content's BLAKE3 hash against `H`. Lasting: a permanent field on set-data and on snapshot data rows; a local hash-to-id mapping; content imported on two devices becomes two objects; `mg`, restores and splits copy the id with the hash; a key-independent name, so restores under a new key, rotations and gc need no name rules. Effort: a format change in both implementations, before the freeze. Runtime: about 18 bytes per set-data that names a blob (a one-byte key, a one-byte header and 16 bytes); the owner's `pictures` graph has 25,464 data files, of which 1,915 are at most 1 KiB and travel inline (decision log, 2026-10-30), so 23,549 blobs and about 424 KB of log (Refined 2026-11-14: this counted all 25,464, about 458 KB); duplicate uploads only when two devices store the same content independently. Reveals: nothing about reuse across devices; reuse within a device stays visible through the HEAD pattern unless the writer skips the HEAD for ids it uploaded itself.

**Bytes of content-named objects, statuses and the directory** (open question 2):

- *(a) Content salts* (the text, and D7 for statuses). Lasting: three salt rules (content, blob, random) keyed by kind; names come from the salt; the rule that a blob's sealer checks the hash of the bytes it seals. Effort: as drafted. Runtime: none. Reveals: repeated plaintexts, as above, and to a holder of a replaced key, guesses of a status's or the directory's plaintext.
- *(b) Random salts everywhere, names from keyed hashes.* Every envelope gets a fresh random salt. A content-named object's name carries the first 16 bytes of `hmac(N, kind ‖ content)` (blobs: `hmac(N, 2 ‖ H)`), and a reader checks the name against the opened plaintext at step 6 instead of the salt. Lasting: one salt rule for every kind, plus one naming rule for content-named kinds; statuses and the directory need no exception. Effort: the same as (a), since nothing is built; the vectors change. Runtime: none on R2; no-op rewrites (which writers avoid) change the ETag. Reveals: nothing beyond names.
- *(c) Random names for segments and snapshots too* (only blobs keep keyed names). Lasting: retried uploads and concurrent compactors leave duplicate segments, so compaction needs a tiebreak "same range, forms and key: the smaller name outranks". It is a strict order only if applied between segments sealed with the same key; applied across keys it can form a cycle with "a key that replaces" (compaction-v2 Part 8). Snapshot builders can no longer meet one directory, so two builders upload two snapshots. Effort: those rules. Runtime: duplicate objects until a pass removes them. Reveals: nothing more than (b), since equal ranges are visible from names either way.

## Part 4: test vectors needed (not spec text)

The shared vectors in `docs/storage-sync-vectors/` gain an `encryption` section, generated by `generate.py` with the Python `cryptography` package (ChaCha20Poly1305, HKDF, HMAC), independent of both implementations. Swift checks them with CryptoKit and Haskell with `crypton`.

- **Derivations:** a fixed graph id and three fixed keys `K₁`, `K₂` (a rotation of `K₁`) and `K₃` (a restore under a new key); each key's id and encryption key; the name key of `K₁`, carried by `K₂`; the name key of `K₃`, derived from it.
- **Padmé:** `padmé(n)` for boundary values (8, 9, 15, 16, 17, 255, 256, 257, 511, 512, 4,096, 65,535, 65,536, 65,537, 4 MiB, 4 MiB + 1, 2^31 + 1).
- **Salts and names:** the blob salt and object name of every existing blob vector; the content salt and object name of every existing segment vector; a status, a directory, a manifest and a part with their names; the name tag and vv name of a version vector.
- **Whole envelopes:** every existing segment vector sealed with `K₁`; the same segment sealed with `K₂` (same name, different bytes); blobs of 0 and 1 byte; blobs whose padded framed plaintext is exactly 65,536 bytes and one byte more (one and two chunks); a multi-chunk blob given by a rule ("byte `i` is `i mod 251`", about 300 KiB) with the envelope's length and SHA-256 rather than its bytes.
- **Records:** the key record of `K₁` (no older keys), the key record of `K₂` listing `K₁`, the supersession record `K₁ → K₂`, and the key record of `K₃` listing `K₁`'s and `K₂`'s ids as lost keys, each with a fixed salt given in the vector (writers use random salts; readers must open these).
- **Junk, each with the outcome it must produce:** a flipped tag; a dropped, repeated or swapped chunk; truncation at a chunk boundary; an extra chunk after the last; a last flag on a middle chunk; non-zero padding; a padded length that is not `padmé(L + 8)`; `L` larger than the body; a wrong kind for the name; envelope version 2 (junk); an unknown key id with and without a listed record (needs a key, junk); a content salt that does not match the content; a segment under another device's or range's name; a blob under another blob's name; an envelope sealed for another graph id; a key record whose field 2 or 3 disagrees.
- **Key codes:** the code of `K₁`; the same in upper case, with spaces and without hyphens, with `o`, `i` and `l`; a wrong check character; a last character whose spare bits are not zero.

If open question 2 picks random salts, the salt vectors become name-tag vectors and the envelopes carry fixed salts given in the vector, as records do now.

Which key is current (held, readable, superseded, rotated out, keys started at once, lost keys) is engine behaviour in Swift only, so it is GraphKit tests against the in-memory object store with an in-memory key store. End-to-end (`scripts/sync-e2e.sh`, `file:` endpoints, a file-backed key store, never the real Keychain, `XDG_DATA_HOME` in scratch for any `ge` run): a rotation with a second device that receives the key late; two concurrent rotations converging; a rotation whose supersession record is then deleted from the store (every device keeps the new key); a rotation interrupted between the key record and the supersession records; a device that never receives the key waiting with its edits kept; a restore into an emptied remote by a device that holds the keys (it starts a new key, and the others follow); a restore under a new key by a full-log device with the key store emptied; and a check that no object in the bucket contains a known label, node id, device name or blob hash in the clear.

## Part 5: what is permanent (not spec text)

**Permanent** (in stored objects; changing it means a new path version, which old readers ignore): the primitives; every `info` string and derivation (key id, encryption key, first name key, object key, content and blob salts, the name tag); the envelope header, chunk size, nonce layout, associated data and framing; Padmé; the kind numbers 1 to 8, domain byte 9, and the salt or naming rule of each kind; the object names; the key record (fields 0 to 5) and supersession record formats and paths; that a rotation's key carries its predecessor's name key (if open question 1 keeps it); the key code format.

**Protocol rules that can change without a format change:** which key is current (all devices should agree, but a change only shifts which valid key is used); stopping uploads when rotated out; when keys are looked for; the `key needed` waiting; when a restore starts a key; how a reader picks among name keys.

**Local policy:** the Keychain item's layout (sticky, since changing it needs a migration on every device, but outside the format); iCloud Keychain as the conveyance; showing the key behind device authentication; the rotation and restore commands and screens; `key_pending`.

## Part 6: what changed from encryption-combined.md (not spec text)

**Kept:** the primitives and CryptoKit-only rule; one key per graph; key ids; the envelope, 64 KiB chunks, the nonce layout and Padmé; key records with older keys; supersession records; "needs a key" as a third outcome; one synchronizable Keychain item per key; nothing deleting key items; the `key_pending` step; the lost-device order; the key code; streaming blobs.

**Changed by decisions:**

- **Re-seeding and joining a re-seeded remote are gone** (2026-11-02 to 2026-11-04). The re-seed amendments, "a re-seed makes a new graph id and key", join step 5's blob listing, and the re-seed case of Starting to use a key go. Restore takes their place as the third step that can make a key.
- **One graph id for good.** "A graph key belongs to exactly one graph id (a re-seed … makes a new key)" becomes: a graph gains keys but never changes its id.
- **A lost key loses blobs, not history,** where a device keeps the full log. The restore under a new key is new, with a name key of its own and the key record's new field 5 (lost keys), so that a device that later holds both an old and a new key follows the new one.
- **"The name key never changes"** becomes "a rotation carries the name key": a restore under a new key cannot carry a name key it lost. The check "field 3 equals the `N` of every other key record" becomes "of the older keys it lists".
- **A restore into a remote that lost its key records starts a new key** instead of rewriting the records of held keys (oplog-opus and oplog-fable proposed the latter; see Part 9).
- **Heads (D1).** A rotated-out device can apply only through the heads it can read, so it is close to paused, not "downloading what it can read". A status or directory that needs a key keeps the last head read. A segment that needs a key no longer stops its device's operations when another readable segment holds them.
- **Kinds 5 to 8 and domain 9** for statuses, the directory and snapshots, with the salt D7 decided for statuses.
- **Retire and pause** replace `ge sync remove` in "nothing deletes a key item"; retiring is now step 4 of the lost-device procedure, not "once retirement exists".
- **Azure credentials** in step 1 of the lost-device procedure and in the credentials item.
- **The local log, log exports and unions** are plaintext or sealed on upload; a union never needs the other graph's keys.
- **The own-remote check** compares by the same-operation rule (compaction-v2), not bytes.

**Removed as moot:** the re-seed paragraph and join steps; `join_uploading_blobs`; "a re-seed always makes a new key"; the problem item on the setup draft's `join` checking `ops/v1/` (now the key-record check plus the directory).

## Part 7: what happened to the old draft's seven questions (not spec text)

No decision since 2026-10-29 answers any of the seven directly. They were never put to the owner.

| Old | Topic | Now |
|---|---|---|
| 1 | Names after a rotation | **Still open, widened:** question 1, one of three options for blob names, within D7's revisit of deterministic encryption |
| 2 | Chunk size | **Still open, unchanged:** question 8 |
| 3 | A device that knows of a newer key it lacks | **Still open, updated:** question 4. Heads (D1) mean it freezes in both directions either way |
| 4 | Refusing old-key objects written after a rotation | **Still open, updated:** question 5, with Azure credentials |
| 5 | Joining before the key has arrived | **Still open, updated:** question 6. A join is now an empty store that rebuilds (compaction-v2), and `join --merge` is a union |
| 6 | Prompting to save the key code | **Still open, updated:** question 7. A lost key no longer loses the history where a Mac keeps the full log (2026-11-02, 2026-11-04) |
| 7 | "Forget this graph's keys on every device" | **Still open, updated:** question 9. `ge sync remove` is gone (2026-11-04); nothing deletes a graph for good |

Questions 2, 3 and 10 are new: deterministic or random bytes for every kind (D7's revisit), what a restore under a new key does with the old objects, and what engines do when the bucket's newest key record is gone (added 2026-11-14). (Reconciled 2026-11-04: this sentence listed "when a restore starts a key" as a question, but Part 8 has none. When a restore starts a key is set by the text, Restoring a remote, because the alternative, rewriting the records of held keys, can bring back a replaced key as current; Part 9 item 4.)

## Part 8: open questions for the owner (not spec text)

Each question is self-contained. "Lasting" is the complexity the finished system keeps, "effort" the work to build it, "runtime" the cost when running.

### 1. How blobs are named (old question 1, widened by D7's revisit)

**Background.** A blob is a file's content, stored in the bucket once and referred to from operations by its BLAKE3 hash. The provider must not learn the hash, or it could test whether it holds a file it can guess. So the bucket names a blob by a keyed hash of its BLAKE3 hash, computed with the graph's name key, which every key record carries. A reader finds a blob from the operation alone, and an upload skips content the bucket already has. Example: after `mg a b`, `b`'s data is `a`'s blob; the upload makes one HEAD, finds it, and uploads nothing. When a lost phone forces a rotation, the thief keeps the old keys.

**Options** (Part 3 has the full costs):

- **(a) One name key for the whole key chain** (the text). Lasting: one name per blob; least code. Runtime: none. Reveals: the provider sees when old content is reused (the HEAD that succeeds); a holder of an old key who gets the listing can check whether a guessable file (a public PDF) was uploaded, before or after the rotation.
- **(b) A name key per key.** Lasting: names per key in five places (writers, readers, gc, compaction's "key replaces" clause, snapshots). Runtime: after a rotation, reused old blobs are uploaded again, and reading an old blob costs a 404 per newer key. Reveals: reuse within one key; nothing to old-key holders about later uploads. It also stops old-key holders from confirming guesses about statuses (question 2).
- **(c) A random id per blob, in the set-data action.** Lasting: a permanent field (about 18 bytes per set-data that names a blob; about 424 KB over the 23,549 blobs of the owner's graph); a local hash-to-id map; every command that copies data by hash (`mg`, `sd p`, `swd`, `split`) copies the id too; content imported independently on two devices stored twice; no key-dependent blob names anywhere, so rotations, restores under a new key and gc have no name rules. Effort: a format change before the freeze, in both implementations. Reveals: reuse only within one device, and only through HEADs.

**Recommendation: (a).** What it reveals needs either the provider watching reuse (no content, no hash, no node) or an old key plus the bucket's listing plus a guessable file. (c) is the only option that removes both, and it costs a permanent field and duplicate storage; it is worth taking only if blob reuse is itself something to hide. (b) pays five lasting rules to hide from an old-key holder that a file is in use, when they could already read that file from before the rotation.

**Depends on it** (Reconciled 2026-11-04): the name key also names segments and snapshots, so this answer shapes compaction. Under (a), compaction-v2's outranking clause "a key that replaces" decides only in the found-lost-key case. Under (b), that clause decides after every rotation, whenever two compactors on either side of it merge one block. Under (c), segment and snapshot names are unchanged from (a). Whether old segments are re-encrypted after a rotation is compaction-v2 question 10, which now recommends never (Refined 2026-11-14: it recommended allowing it when this paragraph was written). If it were allowed, a rewrite under (a) would put new bytes under an existing segment name, and under (b) it would have a new name and the old object would be deleted. Either way blobs are never re-encrypted, and an ordinary merge still seals its output with the compactor's current key.

### 2. Deterministic or random bytes (D7's revisit, for every kind)

**Background.** An envelope's salt decides its per-object key. In the text, a segment's, status's or snapshot's salt is a keyed hash of its content, so writing the same plaintext twice with one key gives identical bytes. Part 3 shows that nothing in the protocol needs identical bytes: names (which do need to be deterministic for blobs, and are convenient for segments and snapshots) can be computed from the content separately. The one effect of identical bytes is that a status rewritten without change keeps its ETag on R2 and S3 (not on Azure), and writers already avoid such rewrites. Example: a device restarts, reads its own status, finds it matches, and writes nothing.

Two more differences were found on review (Refined 2026-11-14; Part 3 has both). First, a content salt is a keyed hash of the plaintext shown in the object's header, and under question 1 (a) the key of that hash survives rotations. So a thief with an old key who later gets the bucket can test guesses of a status written after the rotation (device name, head, version vector) and follow how much each device writes. Second, with content salts the cipher is safe only while the salt matches the bytes sealed; for a blob that needs a rule (the sealer checks the hash of what it seals), where a random salt is safe whatever the bytes are.

**Options:**

- **(a) Content salts** (the text; D7 "for now"). Lasting: three salt rules by kind, and the blob sealer's hash check as a safety rule. Effort: as drafted. Runtime: none. Reveals: that a write repeated an earlier plaintext; to an old-key holder, guessed statuses after a rotation.
- **(b) Random salts everywhere, names from a keyed hash of the content.** Lasting: one salt rule for every kind, and one naming rule for content-named kinds; no exception for mutable objects. A retried upload, or a second compactor of one block, then puts different bytes with the same plaintext under an existing name, so "segments and blobs are never rewritten in place" (spec, Object storage) reads "never hold another plaintext"; the text already allows that across keys (Refined 2026-11-14). Effort: the same (nothing is built). Runtime: none on R2; an Azure ETag changes on every write under either option. Reveals: nothing beyond names.
- **(c) Random names for segments and snapshots too.** Lasting: duplicate segments after retries and concurrent compactions, a tiebreak rule in compaction restricted to segments of one key, and duplicate snapshots from concurrent builders. Reveals: nothing more than (b).

**Recommendation: (b).** It is simpler (one salt rule, encryption separate from naming, no safety condition on writers), costs nothing at run time, and hides what (a) reveals. (Refined 2026-11-14: this said "the difference is small; (a) is also sound". (a) is sound if the blob rule is kept, but the two differences above make (b) the safer default, not only the tidier one.)

**Depends on it** (Reconciled 2026-11-04): (a) and (b) leave compaction-v2's deletion rule as written. (c) needs a tiebreak there ("same range, forms and key: the smaller name outranks"), which forms a strict order only between segments of one key, as compaction-v2 Part 8 says. This answer also settles D7 for statuses and the directory, which [devices.md](devices.md) section 2 argued for by an unchanged ETag that does not hold on Azure (Part 3).

### 3. A restore under a new key: the objects sealed with the lost keys (new)

**Background.** If every copy of a graph's keys is lost (iCloud Keychain reset on every device, no saved code), a Mac that keeps the full log restores the graph under a new key, keeping the graph id (decided 2026-11-04). Everything already in the bucket is sealed with the lost keys: on the owner's graph about 24 MB of log (oplog-fable section 2) plus every blob and snapshot. Nobody can read those objects, unless a saved code or a Keychain restored from an old encrypted backup turns up later, which would make every old blob readable again, including blobs no device holds.

**Options:**

- **(a) Keep them.** Readers pass over them ("needs a key"; the new key's record names the lost keys so that a device holding both follows the new one). Lasting: the reader rules of this draft (already needed for rotations), and a second name key per graph if the old key ever reappears; a found key recovers old blobs. Runtime: the unreadable segments and blobs stay forever, since compaction never deletes what it cannot open and gc never finds their names. Old snapshots go: an engine cannot use a snapshot whose manifest it cannot open (compaction-v2, Layout), so they hold back no new build, and compaction-v2's pruning deletes them once a snapshot the engine can use has a larger total (Reconciled 2026-11-04, this said that every unreadable object stays; reworded 2026-11-14 to compaction-v2's new "can use"). A new device lists and fetches each old segment once to learn it needs a key (a ranged GET of the 53-byte header would do). Compaction never merges a block that an unreadable segment overlaps (compaction-v2, Building a block), so on each device id the blocks that were incomplete at the restore stay unmerged for good, unless compaction learns to pass over segments sealed with a lost key (Refined 2026-11-14). The restore's own upload is cut at block boundaries, so this touches the tail of each device's history, not all of it.
- **(b) Delete them as part of the restore,** after uploading, with a prompt. Lasting: a deletion step for objects whose key is not held, the one place where the protocol deletes by key id. Runtime: the remote is clean. A found key then recovers nothing from the bucket; a copy of the remote taken as a backup still holds them.
- **(c) Require an empty remote** (the user empties the prefix, or restores to another bucket under the same graph id). Lasting: no deletion rule; the restore refuses a non-empty prefix. Runtime: as (b), with a manual step.

**Recommendation: (a).** The reader rules are needed anyway, a found key keeps its value, and the clutter is bounded by what the bucket held. It also covers the case no device can rule out, that another device still holds an old key: under (b) that device's objects would be deleted unread (Refined 2026-11-14). The owner keeps backups of the remote by hand, so (b) and (c) mostly duplicate what a backup already protects.

### 4. A rotated-out device, while the new key has not arrived (old question 3)

**Background.** After a rotation, a device that has seen the "replaced" note but not yet received the new key from iCloud Keychain is rotated out. Normally that lasts minutes; with iCloud Keychain off on it, indefinitely. New since the old draft: readers apply a device's operations only through the head in its status (D1), and statuses written after the rotation are sealed with the new key. So under either option the device soon stops seeing others' changes.

**Options:**

- **(a) Stop uploading** (the text). Nothing new is sealed with a key the owner replaced. Its edits wait locally.
- **(b) Keep uploading with the old key.** Its edits reach the others. After a lost-device rotation, new data stays readable with the stolen key for as long as some device lags.

Lasting and effort: the same (one rule). Runtime: (a) delays one device's edits; (b) leaks them to the old key.

**Recommendation: (a).** A rotation is for the case where the old key is in the wrong hands, and with heads the device gains little from uploading while it cannot see the others.

### 5. Refusing old-key objects written after a rotation (old question 4)

**Background.** A thief with an old key and a credential that still works can write segments and statuses that every device accepts, because older keys stay valid for reading. Per-device credentials (one token per device on R2; on Azure a stored access policy, at most five per container, or a service principal per device) let step 1 of the lost-device procedure cut the thief off.

**Options:** (a) No refusal; rely on revoking the credential (the text). (b) Refuse: a rotation records a version-vector cutoff, and objects sealed with a replaced key above it are junk. Lasting: (b) adds a cutoff to key records and a rule to every reader. Runtime: under (b), devices that uploaded with the old key just after the rotation leave gaps until they upload again under the new key.

**Recommendation: (a).** Revocation is per device on every provider in use, and it also stops deletion, which (b) cannot.

### 6. Joining before the key has arrived (old question 5)

**Background.** `ge sync join <dir> <graph id>` creates an empty store that rebuilds from the remote; `join --merge` uploads this device's log into the graph (a union). Neither can do anything until iCloud Keychain has brought a key. Example: a new Mac where iCloud Keychain is still syncing, or turned off.

**Options:** (a) Refuse with `key-not-here` (the text), which also catches a mistyped graph id; the user retries. (b) Create the store and let the engine wait with `key needed`. Lasting: equal. Runtime: (b) needs no retry, but can leave an empty store that never syncs, and for `--merge` a graph switched to a remote it cannot yet read.

**Recommendation: (a).**

### 7. Prompting to save the key code (old question 6)

**Background.** The app may show a graph's key code behind device authentication (decided). The question is whether setup also prompts once to save it outside iCloud. What a lost key costs has changed: if a Mac keeps the full log (the default), a restore under a new key keeps the whole history, and only the content of blobs that no device holds is lost (the log keeps their hashes). On the owner's graph that is any of the 23,549 data files over 1 KiB (25,464 less the 1,915 small enough to travel inside operations; decision log, 2026-10-30) not downloaded on a device; how many that would be is not measured. A graph synced only by iOS devices (which do not keep the full log by default) loses more.

**Options:** (a) Prompt once at first sync, skippable. (b) Never prompt; the code stays reachable in settings. Lasting and effort: the same. Runtime: none.

**Recommendation: (a)**, with the prompt's text saying what a lost key now costs (unreachable blobs, not the history, while a Mac keeps the full log).

### 8. Chunk size (old question 2)

**Background.** Envelopes are sealed in fixed chunks; the size is permanent. 64 KiB (the text): 64 KiB of memory per open stream, 16 bytes of tag per chunk (0.024%). 1 MiB: 0.0015%, 1 MiB buffers. Neither matters for cost.

**Recommendation: 64 KiB.**

### 9. A "forget this graph's keys on every device" action (old question 7)

**Background.** Key items are never deleted automatically, since deleting a synchronizable item deletes it on every device. `ge sync remove` is gone; leaving is `ge sync retire`, which keeps the keys, and there is no command that deletes a graph for good. An explicit "forget keys everywhere" would be the only way to lose keys by a click. It is local policy, not format.

**Recommendation: not in version 1;** key items cost nothing.

### 10. A bucket whose newest key record is gone (new, 2026-11-14)

**Background.** Which key a device writes with is worked out from the key records in the bucket: a key in the Keychain counts only if its record is listed. Example: the owner rotates from `K₁` to `K₂` after losing a phone. Later `K₂`'s record disappears: a copy of the remote taken before the rotation is copied back, part of the bucket is lost, or someone with a working credential deletes it (deleting needs no key). Every engine then sees `K₁` with a record and `K₂` without one, treats `K₂` as an unrecorded item, and goes back to writing with `K₁`, with no notice. The rotation is undone for everything written from then on. A restore never does this (it starts a new key instead), but engines get there without a restore, and their automatic `remote repaired` uploads then use `K₁` too. The text handles only the case where every key record is gone (`remote lost its keys`).

**Options:**

- **(a) Accept it** (the text). Lasting: nothing. It relies on the lost-device procedure revoking the thief's credential before the rotation, and on the owner running a restore soon after copying an old remote back; whatever engines upload in between is sealed with the old key.
- **(b) Each engine remembers the key it last wrote with** (a key id in `sync_state`). If that key is no longer a held key because its record is gone, the engine uploads nothing and reports `remote lost its keys` until a restore starts a new key. Lasting: one more `sync_state` value; it replaces the text's special case "`keys/v1/` lists nothing and this device has uploaded before", which becomes an instance of it. Effort: small. Runtime: none. Gap: a device that never wrote with `K₂` (it was offline since before the rotation) still falls back to `K₁` until the restore.
- **(c) Any unrecorded item stops uploads.** Lasting: one rule, no stored value, and it covers every device that has received the item. But an item is unrecorded for a moment in every rotation (iCloud Keychain can deliver it before the maker's engine writes the record), and for good if the maker crashes or goes offline at that point, so one interrupted rotation would stop every device until a restore.

**Recommendation: (b).** It closes the common case for one stored value and removes a special case. (c) makes every device depend on one device finishing a step.

## Part 9: problems found in the specification and other drafts (not spec text)

1. **A rotated-out device cannot "keep downloading what it can read"** (old draft, explainer). Under D1 readers apply only through heads, and statuses written after a rotation need the new key. It applies through the last heads it read and then stops. Fixed in Finding the keys, step 4.
2. **"A segment that needs a key stops its device's operations"** (old draft) is wrong once compaction can merge under a newer key, and after a restore under a new key: readable segments may hold the same seqs. Fixed: the reader passes over it.
3. **A restore under a new key cannot keep "the name key from the first key".** That key is lost. The old draft's check that every key record carries the same `N` would also call the new record junk next to an old one opened with a found key. Fixed with per-chain name keys and the key record's field 5.
4. **oplog-opus ("first writes the records of the keys it holds, steps 1 and 2 for each held key") and oplog-fable 3.9 ("the key record of each key it holds")** cannot know, after the bucket's records are lost, which held key replaced which, and a restore from a copy taken before a rotation would bring back the replaced key as current. Replaced by starting a new key whenever the restorer holds keys without listed records.
5. **"Remote repaired" with no key records.** The op-log decision lets an engine re-upload its own operations the remote lacks. If the remote lost `keys/v1/` too, the engine has no held key and would report `key needed`, which misleads. Added `remote lost its keys`; only a restore makes the key.
6. **compaction-v2's "sealed with a key that replaces `X`'s" clause never decides anything under a fixed name key**, since equal plaintexts under one chain have one name, and the only differing names (across a restore under a new key) belong to segments the compactor cannot open. It is needed only under per-key name keys (question 1 (b)). Reconciled 2026-11-04: not quite. It also decides once a lost key is found again after a restore under a new key, when a compactor can open segments under both name keys. Compaction-v2 now says so and keeps the clause.
7. **compaction-v2 question 4 says "unchanged parts are skipped by HEAD".** A part's plaintext includes the vv name and it lives in the directory of its `V`, so no part is shared between snapshots of different version vectors. Skipping by HEAD helps only for retries and for two builders of the same `V`. Reconciled 2026-11-04: corrected in compaction-v2 questions 3 and 4.
8. **oplog-opus's "a full re-encryption of history after a rotation is possible by moving the graph"** relied on a new graph id and `repoint`, both gone (2026-11-04). Re-encryption is only in place (compaction question 10, which since 2026-11-14 recommends never doing it), and compaction never rewrites blobs, so blobs stay under the key they were first sealed with in any case. Compaction question 10 should say so. Reconciled 2026-11-04: it now does.
9. **devices.md section 2 justifies the content salt by an unchanged ETag.** Azure's ETag changes on every write whatever the bytes (provider documentation, not re-checked here), and writers do not make no-op writes anyway. The argument holds only on R2 and S3 and buys little (question 2). Reconciled 2026-11-04: Azure's documentation re-checked (Part 3), and devices.md's header now marks section 2's argument as superseded by D7 and its revisit here.
10. **devices.md section 6 still says "the user may instead `ge sync remove` the graph"**, and its question 5 recommends `remove`. D5 and the 2026-11-04 decision replaced it with `ge sync retire --force` and `pause`. Reconciled 2026-11-04: devices.md's header now lists both as superseded.
11. **Kind numbers were unassigned** for the directory (D1) and for snapshot manifests, parts and the vv name (compaction-v2 "under the kind 'snapshot version vector'"). Assigned here: 6, 7, 8 and domain byte 9.
12. **The spec's Running a recovery, Re-seeding and Sync configuration** still name `reseed`, `join_saved_state`, `join_uploading_blobs` and `remove`, and the spec's Scope bullet says encryption is "not yet in this text". The op-log rewrite removes the first; this draft replaces the Scope bullet.
13. **Blobs are the weak point of a lost key.** The decision "the log is definitive for metadata only" means that after every key is lost, every blob that no device holds is gone for good. Neither op-log draft says this where it says "a lost key no longer loses history".
14. **A union cannot use the other graph's remote.** It uploads from the local plaintext log, so `join --merge` from a device that does not keep the full log must first download its own history from its old remote while it can still read it (the decision's prompt to switch to keeping it). The other graph's keys must still be on that device for that download; the union itself needs only this graph's key.
15. **Not verified on a provisioned build** (carried over): that `graph-syncd.app` reads synchronizable items of the shared group without a prompt and in the background after first unlock; that a device removed from the Apple account stops receiving synchronizable items. Both need real devices and accounts.
16. **Carried over and still open elsewhere:** `ObjectStore` moves whole objects as `Data` and needs streaming, a batch delete and conditional puts; the spec's "encrypted objects will use `ops/v2`" goes and development buckets are discarded.

Found 2026-11-14 (not fixed in the other files):

17. **compaction-v2, Building a block, conditions 2 and 3,** require every listed segment that overlaps a block to be opened. After a restore under a new key that keeps the old objects (question 3 (a)), segments sealed with lost keys overlap blocks for good, so those blocks never merge. A reader passes over such a segment when readable segments hold its seqs; a compactor could do the same.
18. **compaction-v2's deletion rule** uses "a key that replaces `X`'s, directly or through other replacements (see Encryption)", which this draft did not define. Defined now under Key records, from fields 4 and 5 of key records.
19. **No draft gives the directory object's plaintext format** (`devices/v1/directory`, kind 6). devices.md predates D1, and its header only describes the object. Like a status, it should name the graph id so that a reader checks it.
20. **devices.md section 2** says deterministic encryption of a status "reveals only that a write changed nothing". Under a name key that survives rotations it also lets a holder of a replaced key confirm guesses of a status's plaintext (Part 3).
21. **The spec's upload rule (HEAD, then skip)** lets junk under a blob's name keep the content out of the bucket for good. The Blobs amendment here adds the re-upload; oplog-v2 question 4 (uploading blobs the remote lacks) should count junk as lacking.
22. **The decision log's Part 2, Encryption,** lists questions 1 to 9; it needs question 10 added, and its line for question 2 could say that the recommendation is now firmer.

## Part 10: corrections to the rotation explainer (not spec text)

The explainer stays right about what a rotation writes and what it protects. These sentences change:

- "This page explains key rotation in the combined encryption design (`design.md` next to it)": the design is this file.
- "A device that sees the 'A replaced by B' note before B has arrived … keeps downloading and showing what others did, as long as it can open it": it shows others' changes only up to the point it last could read their status, which is usually just before the rotation. Its own edits wait, as before.
- "Later, once device retirement exists, retire the phone's device id": retirement exists (`ge sync retire <dir> <device>`, or the sync page); it can come before or after the rotation.
- Step 1, "Revoke the phone's bucket token in the Cloudflare dashboard": on Azure, delete the phone's service principal or its access policy instead.
- "What you don't get: the graph as it was when the phone was taken is in the phone's database": on a Mac, the whole history is there too, since Macs keep the full log.
- "Anything uploaded before it … Nothing is re-encrypted, because history is kept forever": still true of rotation itself. An ordinary compaction merge seals its output with the compactor's current key, so old segments move under the new key only as they happen to be merged; rewriting them on purpose is compaction question 10, which recommends never (Refined 2026-11-14). Blobs are never re-encrypted.
- A new paragraph on a lost key: if every copy of a key is lost, a Mac that keeps the full log puts the whole graph back under a new key, with the same graph id; the content of files no device has downloaded is what is lost.
- "Recognising files, with the recommended naming": still true under question 1 (a); it now sits beside a third option, random blob ids, which also hides reuse.

# Encryption: the combined design

This merges `docs/storage-sync-drafts/encryption-fable.md` and `encryption-opus.md` under the owner's answers of 2026-10-26 recorded in the decision log's Encryption section, the export-compliance requirement (every cryptographic function of the encryption layer from CryptoKit), labels as nodes v3 (inline data in set-data, label texts as blobs) and the setup draft's answers (the service ships only with the app; `graph-syncd.app` has its own provisioning profile). Part 2 is specification text for `docs/storage-sync.md`, normative and in its style; the other parts are not spec text.

What each draft contributed:

- From Opus: the cleartext header carrying the full salt (which fixes the Fable flaw: a segment's reader can derive its object key before decrypting), 64 KiB STREAM chunks with the index and a last-chunk flag in the nonce, Padmé padding, key ids, key records listing older keys, authenticated supersession records, "the object needs a key" as a third outcome beside valid and junk, comparing decrypted operations in the own-remote check, cutting segments from plaintext and encrypting at upload.
- From Fable: one key per graph; a name key that does not change with rotation (offered here as the recommended side of an open question); streaming blobs chunk by chunk into the temporary file and renaming only after the hash checks; the rule that compaction justifies deletions by opened content, never by names; the explicit list of what the provider still sees.
- New here: CryptoKit-only derivations (HKDF-SHA256 and HMAC-SHA256 instead of BLAKE3's derive and keyed modes); one synchronizable Keychain item per key, which makes iCloud Keychain carry every key (including both keys of a concurrent rotation) with no conflicts; a single pending-key step that first sync, rotation and re-seeding share; random salts for the bookkeeping objects whose names are fixed; the rule that a key item is never deleted by sync code, because deleting a synchronizable item deletes it on every device; and a lost-device procedure that must take the device out of iCloud Keychain before rotating, since otherwise iCloud Keychain hands the new key to the lost device.

## Part 1: summary and threat model (not spec text)

Every object under a graph's prefix is an **envelope**: a 53-byte cleartext header (magic, envelope version, kind, key id, salt) followed by the padded plaintext sealed with ChaCha20-Poly1305 in 64 KiB chunks under a per-object key. The per-object key comes from the graph key and the salt. For content-named objects (segments, blobs, snapshots) the salt is an HMAC of the content under the graph's name key, so encryption is deterministic and names stay functions of content. For bookkeeping objects with fixed names (key records, supersession records, device records) the salt is random. Each graph has its own keys; a key travels between the owner's devices as a synchronizable item in iCloud Keychain, in the access group that Nodal and `graph-syncd.app` share. The CLI never sees a key.

**Adversaries designed for:** the storage provider and anyone who obtains the bucket's contents (they see everything stored and every request, and keep it forever); anyone holding a bucket token (they also write and delete); a lost or stolen device (it holds the keys, its own token and the whole graph in plaintext).

**Guaranteed without a key of the graph:** no label, node id, edge, data content, blob content hash, device name, version vector or label text can be learned from the bucket, and no object can be forged, altered, truncated, spliced, moved to another name or another graph without every reader rejecting it.

**Visible to the provider:** the graph id; device ids and the seq ranges of their segments (how many changes each device made, and when); object sizes rounded up by Padmé (at most 12%, about 3% from 64 KiB up); the number of blobs; which objects are fetched when and from which address and token; the order of blob and segment uploads; the key id in each header, so the number and timing of rotations and which key wrote each object; equality of objects (a retried upload, two devices compacting one block, two nodes with the same file).

**Not protected:** the local database and blob files (the operating system's file protection); a device in the wrong hands with its passcode (it holds the current graph in plaintext and every key); authenticity between devices (any holder of a key can write as any device id; decision 5.4 is deferred); availability (a token holder can delete); everything uploaded before a rotation, against whoever held the old key; and, with the recommended fixed name key, the ability of an old-key holder who also gets the bucket's listing to recognise files they can guess that were uploaded after the rotation (open question 1).

**Trust added by the conveyance:** the keys rest in iCloud Keychain, end-to-end encrypted by Apple with the account's device passcodes, and in encrypted device backups (items that are not `ThisDeviceOnly` are included in them). That is the owner's choice (answer 1); it trusts Apple's keychain sync with the key that keeps the graph from Cloudflare.

## Part 2: specification text

### Scope (replaces the fourth bullet)

- Everything stored in object storage is encrypted and authenticated on the device with keys the provider never sees (see Encryption). The local database and blob files are not encrypted by the protocol.

### Encryption (new section, after Blobs and before Object storage)

**Primitives** (permanent). Format version 1 encrypts with ChaCha20-Poly1305 (RFC 8439: 32-byte key, 12-byte nonce, 16-byte tag) and derives keys and salts with HKDF (RFC 5869) and HMAC (RFC 2104), both with SHA-256. These are the only cryptographic functions of the encryption layer; in Swift they all come from CryptoKit (`ChaChaPoly`, `HKDF<SHA256>`, `HMAC<SHA256>`, `SHA256`), and random bytes come from `SecRandomCopyBytes`. BLAKE3 stays the content hash that names data (set-data actions, blob files); it is not used as a cipher, a key derivation or a MAC. The Haskell implementation uses `crypton` (`Crypto.Cipher.ChaChaPoly1305`, `Crypto.KDF.HKDF`, `Crypto.MAC.HMAC`) only for the shared test vectors, since the CLI never talks to object storage.

Below, `‖` is concatenation, `hkdf(ikm, salt, info, n)` is HKDF-SHA256 (extract with `salt`, then expand with `info` to `n` bytes), `hmac(k, x)` is HMAC-SHA256 (32 bytes), and every `info` string is ASCII and part of this specification.

**Graph keys.** A graph's objects are encrypted with a **graph key**: 32 bytes from the system's cryptographic random source. A graph key belongs to exactly one graph id; it is never used for another graph (a re-seed, which makes a new graph id, makes a new key). A graph has one key at first and gains one with every rotation (see Rotating the key). From a graph key `K` of the graph with id `G` (16 bytes):

- its **key id** is `hkdf(K, G, "io.github.lehmacdj.graph v1 key id", 16)`; it names the key in headers, object names, the Keychain and messages, and reveals nothing about it;
- its **encryption key** is `E = hkdf(K, G, "io.github.lehmacdj.graph v1 object encryption", 32)`.

**The name key** of a graph is `N = hkdf(K₁, G, "io.github.lehmacdj.graph v1 object names", 32)`, where `K₁` is the graph's first key (the one made when the graph was first synced). It never changes: rotation leaves every object name as it was (see open question 1). Every key record carries `N` (see Key records), so a device that holds any key of the graph gets it without knowing `K₁`.

**Object kinds and salts.** Every object is an envelope of one kind, which its name implies, and has a 32-byte **salt**:

| Kind | Object | Salt |
|---|---|---|
| 1 | segment | content salt |
| 2 | blob | blob salt |
| 3 | key record | random |
| 4 | supersession record | random |

- The **content salt** of an object of kind `k` with plaintext content `C` is `hmac(N, k ‖ C)`, `k` as one byte.
- The **blob salt** of the blob whose BLAKE3 content hash is `H` is `hmac(N, 2 ‖ H)`. It depends on the content only through `H`, so a device computes a blob's name from the set-data action alone.
- A **random** salt is 32 bytes from the random source, chosen anew for each write.

Content-named objects use content or blob salts; objects whose names are fixed by their role use random salts. Objects defined later (device records, snapshots, discovery heads) take the next kind numbers, with content salts if they are named by content and random salts otherwise.

**Envelope** (permanent). An envelope is a 53-byte header followed by the sealed body:

| Offset | Size | Field |
|---|---|---|
| 0 | 3 | magic: the ASCII bytes `gso` |
| 3 | 1 | envelope version, `1` |
| 4 | 1 | kind |
| 5 | 16 | key id of the graph key used |
| 21 | 32 | salt |

The **object key** is `hmac(E, kind ‖ salt)`, with `E` the encryption key of the graph key the header names. The **framed plaintext** is the content length `L` as an 8-byte big-endian unsigned integer, the content (`L` bytes), and zero bytes up to the padded length `P = padmé(L + 8)`. It is cut into chunks of 65,536 bytes, the last holding the remaining 1 to 65,536 bytes. Chunk `i` (from 0) is sealed with ChaCha20-Poly1305 under the object key, with the nonce `i` as an 11-byte big-endian integer followed by the byte `1` for the last chunk and `0` for every other, and with the 53 header bytes as associated data. The body is the sealed chunks in order, each its ciphertext followed by its tag. An envelope is `53 + P + 16·⌈P / 65536⌉` bytes.

**Padding** (permanent; fixed by the format, not by writers, because encryption is deterministic and two writers of one object must produce the same bytes). For `n ≥ 2`, `padmé(n)` rounds `n` up to a multiple of `2^(e − s)`, where `e = ⌊log₂ n⌋` and `s = ⌊log₂ e⌋ + 1` (Padmé, Nikitin et al. 2019). It adds at most 12% and leaves about `log₂ log₂ n` bits of a length visible.

**Opening an envelope.** A reader opens an envelope against the kind its name implies, and checks in order:

1. the magic, and that the length is at least `53 + 8 + 16`; otherwise the object is **junk**;
2. the envelope version; an unknown version was written by a newer program: the object is not used and the engine reports that an upgrade is needed, as for an unknown format version;
3. the kind is the one its name implies; otherwise junk;
4. the key id names a key the reader can read with (see Finding the keys); if not, the reader lists `keys/v1/` again (once per key id per run): if a key record for that id is listed, the object **needs a key** (below), otherwise it is junk;
5. the chunk count and `P` follow from the length; every chunk opens; the chunk whose nonce ends in `1` is the last and the object ends right after it; `L + 8 ≤ P`, `P = padmé(L + 8)` and the padding is zero; otherwise junk;
6. for a content salt, the salt equals `hmac(N, kind ‖ content)`; for a blob salt, the BLAKE3 hash of the content is the wanted `H` and the salt equals `hmac(N, 2 ‖ H)`; and the name agrees with the salt and the plaintext (see Object storage and Key records); otherwise junk.

Junk is handled as a content-hash mismatch was: an object that fails step 1, 3, 5 or 6 is fetched once more in the same run (it may have been damaged in transit) and is invalid only if the second fetch fails too. Passing steps 5 and 6 means that the object was written by a holder of the key, for this graph, this kind and this name, and that nothing was cut off, reordered or swapped between objects.

**An object that needs a key** is neither junk nor used. A segment that needs a key is skipped like a segment of an unknown format version: its device's operations from that segment on wait (the version vector cannot pass it); it is fetched again only when the keys the engine can read with change; the engine adds a `key needed` notice naming the key id. It never counts as invalid and never makes a device take a new identity except in the own-remote check (see Copies of a database). A blob that needs a key records `key needed` on its want.

**Determinism.** For an object with a content or blob salt, the salt is a function of the content, and the object key and nonces are functions of the salt and the graph key; so the same object written twice with one key is the same bytes, and no key and nonce ever seal two different chunks except with negligible probability (an HMAC-SHA256 collision, or a BLAKE3 collision for blobs). Writers with different keys of one graph produce different bytes under the same name. What a name always denotes is one plaintext: **an object name never holds two different plaintexts**. That is the property the protocol relies on (retried uploads, `uploaded_key`, compaction), and it holds for content-named objects by construction and for fixed-name objects because their writers never replace them (see Key records).

**Streaming.** Every envelope can be sealed and opened a chunk at a time. Blobs are never held whole in memory for encryption: sealing knows `P` from the file's size and the salt from its hash before it starts; opening writes each opened chunk to the temporary file in `blobs/` and computes the BLAKE3 hash as it goes, and the file is renamed into place only after the last chunk opened, the padding checked and the hash matched.

### Keys in the bucket (new section, after Encryption)

**Key records.** For every key `K` of a graph, the bucket holds its key record at `keys/v1/<key id hex>.key`: an envelope of kind 3 sealed with `K` itself, whose content is a deterministically encoded CBOR array:

| Index | Field | Type |
|---|---|---|
| 0 | format version, `1` | uint |
| 1 | graph id | bytes(16) |
| 2 | key id of `K` | bytes(16) |
| 3 | name key `N` | bytes(32) |
| 4 | older keys: `[key id, graph key]` of every key of the graph its writer could read with, ascending by key id | array of `[bytes(16), bytes(32)]` |

A reader checks that the header's key id, field 2 and the name agree, that field 1 is the remote's graph id, that every older key's id is its derivation, and that field 3 equals the `N` of every other key record it has opened for the graph; otherwise the record is junk (the engine adds an `invalid key record` notice). The record of a graph's first key lists no older keys, and its field 3 is derived from that key. A key record is how a device knows that a key it holds is a key of this graph: it is, exactly when its record is listed under the graph's `keys/v1/` and opens.

**Supersession records.** When a key `K'` replaces a key `K`, the bucket holds `keys/v1/<K id hex>.next-<K' id hex>`: an envelope of kind 4 sealed with the old key `K`, whose content is `[1, graph id, K id, K' id]`, checked against its name and header like a key record. It carries no key material: it tells a holder of `K`, authentically, that `K` has been replaced and by which key. A supersession record whose new key has no listed key record is ignored.

**Writing records.** Key and supersession records are written only by the steps of Starting to use a key, and never replaced: a writer fetches the name first and writes only if nothing is there or what is there is junk. So each such name holds one plaintext, like every other name.

**Finding the keys.** An engine works out the keys of its graph from the graph's key items in its Keychain (see Keys on devices) and the graph's `keys/v1/` listing: when it starts, before the own-remote check, its first discovery and its first upload; at each occasional format check; and when an object names a key id it cannot read with. While it lacks a key it needs, it also reads its Keychain again (a local read, no request) at every discovery and when the app comes to the foreground, since iCloud Keychain may have delivered it.

1. The graph's **held keys** are the key items whose key record is listed and opens. An engine with no held key does not sync the graph: it uploads and downloads nothing, its own operations wait in `op`, and it records `key needed` ("this device doesn't have the graph's key yet; it arrives through iCloud Keychain from a device that syncs the graph").
2. The keys it **can read with** are the held keys and, transitively, the older keys their records list. It keeps them in memory for the run.
3. A held key is **superseded** when a supersession record for it is listed and opens with it. The **current key** is the held key with the largest key id (compared as bytes) among those not superseded. Every object the engine writes from then on is sealed with the current key.
4. If every held key is superseded, the device has been rotated out until the newer key reaches its Keychain: it stops uploading (its own operations wait in `op`; nothing is lost), keeps downloading and applying what it can read, and records `key needed` naming the newer key id.

An unauthenticated record (junk, or one sealed with a key the reader cannot read with) can neither supersede a key nor change the current key.

**Starting to use a key.** Three steps make a key: switching a graph to synced (its first key), re-seeding (the new graph id's first key) and rotating. Each, in the step that runs holding the engine lock (see Running a recovery), generates the key, stores its Keychain item, and only then records its key id in `sync_state.key_pending` in the transaction of the step; if the item cannot be stored, the step fails and changes nothing. While `key_pending` is set the engine uploads nothing else, and it first, each step idempotent:

1. writes the key record of the pending key, listing as older keys every key it can read with (none for a first key);
2. for a rotation, writes a supersession record from each held key that is not superseded to the pending key;
3. deletes `key_pending`, in a transaction of its own.

So a key record always exists before any object sealed with its key, and an engine that crashes resumes from `key_pending`. A Keychain item whose key never got a record (the step's transaction did not commit) is ignored everywhere, since it is not held.

**Rotating the key** makes objects written from then on unreadable to holders of only the old keys. It rewrites nothing: objects sealed with older keys stay readable to every holder of a newer key, through the key records. A rotation is a user action on one device (`ge sync rotate-key <dir>`, or the app's "Replace this graph's key"). Every other device keeps writing with the old key until it finds the supersession record (at its next start or format check, or as soon as it fetches an object sealed with the new key); from then on it writes with the new key if iCloud Keychain has delivered it, and otherwise stops uploading until it arrives (step 4 of Finding the keys). Objects written with the old key meanwhile are valid and applied everywhere. Segments are cut from plaintext operations and sealed when uploaded, so operations that waited are uploaded under the new key.

**Two rotations at once.** Both new keys get records and both supersede the old key; iCloud Keychain carries both to every device; every device then takes the one with the larger key id as current, and both stay readable. Until a device holds both, it reports `key needed` for objects sealed with the one it lacks, so their changes look delayed, never lost. Nothing needs the user.

### Keys on devices (new paragraphs in Sync configuration)

**Key items.** Each graph key is one generic password item in the data protection keychain (`kSecUseDataProtectionKeychain`), in the access group `<team id>.io.github.lehmacdj.graph` that Nodal (iOS and Mac Catalyst) and `graph-syncd.app` share, with service `io.github.lehmacdj.graph.key`, account `<graph id hex>.<key id hex>`, the 32 key bytes as data, `kSecAttrSynchronizable` set, and `kSecAttrAccessibleAfterFirstUnlock` (synchronizable items cannot be `ThisDeviceOnly`), so that engines started at login or in a background refresh can read them and iCloud Keychain carries them to the owner's other devices. An item's data is a function of its account (the key id is derived from the key), so two devices never write different data under one account and iCloud Keychain has no conflict to resolve. The bucket credentials stay a separate item per device, `ThisDeviceOnly` (one token per device).

**Nothing deletes a key item automatically.** Deleting a synchronizable item deletes it on every device, and old keys are needed to read the history. Removing a graph from a device (`ge sync remove`), re-seeding, rotating and taking a new identity keep every key item. Only an explicit action that says it acts on every device may delete a graph's keys.

**Who reads keys.** Engines read them (on iOS the app's engine, on a Mac `graph-syncd`); the program that makes a key writes it (`graph-syncd` for `ge sync`, or the app). The apps may read a key to show it, only after the device owner authenticates (`LAContext`, `deviceOwnerAuthentication`). The CLI never reads or writes keys, and no key is ever written to `graph.sqlite3`, `config.json`, logs, `sync_state` or the bucket in the clear.

**The key code** (permanent: a code once shown must stay valid). A graph key is shown to the user as `gk1-` followed by Crockford base32 (alphabet `0123456789abcdefghjkmnpqrstvwxyz`) of the 32 key bytes and the first 2 bytes of their SHA-256 hash, 55 characters in groups of 5 separated by hyphens. A reader of a code accepts either case, ignores spaces and hyphens, maps `i` and `l` to `1` and `o` to `0`, and refuses a wrong check (`invalid-key-code`). In version 1 the code is only shown, so that the owner can keep a copy outside iCloud; entering a code is not built, but the format allows it: a device given a code finds the graph by trying the code's key against the graph's key records (`wrong-graph-key` if none opens), and the record's older keys make one code enough to read everything up to that key.

### Object storage (replaces the layout, the key paragraph, the segment format paragraph and the first sentence of the checks)

Everything for a graph lives under `<prefix>/<graph id hex>/` (as before). All hex is lowercase. Every object is an envelope (see Encryption).

```
ops/v1/<device hex>/<seq end>-<seq start>-<salt prefix>.seg    kind 1
blobs/v1/<blob salt hex>                                       kind 2
keys/v1/<key id hex>.key                                       kind 3
keys/v1/<old key id hex>.next-<new key id hex>                 kind 4
```

Segment keys start with the last seq they contain, zero-padded to 20 digits, so that every segment holding operations above some seq sorts after that seq. `<salt prefix>` is the first 16 bytes (32 hex digits) of the segment's content salt, so a retried upload writes the same key, and the name reveals nothing about the content without the key. A blob's key is its full blob salt (64 hex digits). An object name never holds two different plaintexts (see Determinism); content-named objects are written with identical bytes by every holder of the same key. (Objects the protocol keeps for its own bookkeeping, such as a device's status, may be overwritten.) The `v1` path component is the object format version, which includes the envelope; a new envelope version or plaintext format uses a new one.

The plaintext of a **segment** is a CBOR array `[ 1 (format version), graph id (bytes16), device (bytes16), seq start, seq end, [ op bytes ... ] ]`, deterministically encoded, where each operation is embedded as a CBOR byte string holding its original encoding. The plaintext of a blob object is the blob's content.

A reader checks a segment before applying anything from it: it opens the envelope (the salt's first 16 bytes must equal the name's salt prefix), then checks that the plaintext's graph id is the remote's, its device and range match its key, and it holds exactly the operations from seq start to seq end of that device, in order, each with that device and seq (read from keys 1 and 2). A segment that fails is not applied, and the engine adds an `invalid segment` notice; a segment of an unknown envelope or format version is not applied and the engine reports that an upgrade is needed; a segment that needs a key waits (see Encryption). In the rest of the paragraph, "a content hash that does not match" reads "junk under Opening an envelope".

### Discovery (amendments)

The occasional listing of `ops/` also lists `keys/v1/` (see Finding the keys). A segment that needs a key is listed at every discovery but fetched again only after the keys the engine can read with change.

### Upload (amendments)

Replace "For each segment it first uploads every referenced blob that is missing remotely (checking with HEAD), then the segment" with: "Uploads wait while the engine has no current key, or `key_pending` is set (see Keys in the bucket). For each segment it first uploads every referenced blob that is missing remotely, checking with HEAD for the blob's name, then the segment, each sealed with the current key." Add: "A segment is cut from the plaintext operations in `op` and sealed only when it is uploaded." Inline data (a set-data's optional content) travels inside the encrypted operation and is never uploaded as a blob.

### Blobs (amendments)

Replace "The engine verifies a blob's hash before uploading it and after downloading it" with "The engine verifies a blob's hash before sealing it and while opening it (see Streaming)." A blob object that opens but whose content does not hash to the wanted `H` is junk; after the second fetch the failure is recorded on the want ("the stored copy is damaged or was written with a wrong key"). A label text longer than the inline limit is a blob like any other.

### Copies of a database (amendments to The engine double-checks against the remote)

Read "holds exactly the local operations" and "holds different bytes" as comparisons of the opened segment's operation bytes with the local ones; a segment under `uploaded_key` is still not fetched, since its name holds one plaintext. Add after the sentence on segments of an unknown format version: "An own segment above `uploaded_seq` that needs a key (its key's record is listed but this device does not hold the key) was written by another database holding this device id with a key this database never used: the engine takes a new identity, as for an unknown format version." Add: "The graph keys are not part of the database. A restored or copied database finds them in the Keychain if iCloud Keychain or a restored encrypted backup brought them; otherwise its engine reports `key needed`."

### Modes (amendment to Switching a local graph to synced)

Add: "Switching makes the graph's first key (see Starting to use a key), so the first object the engine uploads is its key record."

### Re-seeding a lost remote (amendments)

A re-seed makes a new graph id and with it a new first key, in the step that writes the seed operations; its first upload is that key's record, and it shows the new graph id only after its seed operations are uploaded, as before. The old graph's key items stay. Step 1 of joining checks, before changing anything, that the joining device holds a key whose record is listed in the new remote's `keys/v1/`; if it does not, the join refuses (`key-not-here`: "this device's Keychain has no key for graph <id> yet; it arrives through iCloud Keychain, so check that iCloud Keychain is on here and on the device that re-seeded, then try again"). In step 5, the listing of `blobs/v1/` is compared with the blob names (blob salts) of the referenced blobs, which need the new graph's name key.

### Compaction and snapshots (requirements on the compaction design)

A compactor opens every input (so it needs the keys they were sealed with; every engine has them), builds the merged plaintext from the operations' bytes, which stay byte for byte, and seals it with its current key. Two compactors with the same key write the same object; with different keys (one has not yet seen a rotation) they write the same name with the same plaintext and different bytes, which is allowed (an object name never holds two plaintexts) and leaves nothing to clean up. A compactor justifies deleting a segment only by segments it has opened and checked in that pass, comparing operation bytes, never by finding an object under an expected name. Trimming superseded inline content (labels v3) happens in this rewrite. Snapshot objects are envelopes with content salts under kind numbers the compaction design takes; the content hash in a snapshot's name becomes the first 16 bytes of its content salt. A compactor that cannot open an input leaves its block alone.

### Device records and other bookkeeping objects (requirement)

Device records (decision 5.1) hold device names and version vectors, so they are envelopes too, with a random salt, under a kind number of their own. Since a token holder can put back an older record, a record's content must be monotonic (version vector, last-active time) and readers keep the larger values.

### Processes on one device (amendments)

The table's engine rows read "engine; reads the graph keys"; Nodal on a Mac: "client only; it makes keys when it enables sync and may show one after the owner authenticates"; the CLI: "client only; it never reads credentials or graph keys". `ge sync rotate-key <dir>` runs through the recovery procedure: the host lets go of the graph, the local step makes the key and sets `key_pending`, the host resumes, and the command waits until `key_pending` is gone.

### Schema (amendments to the `sync_state` comment)

Add `key_pending (TEXT: the key id, in hex, of a key whose records the engine must write before uploading anything else)`, and the notice kinds `key needed` and `invalid key record`. `ge sync status` shows each graph's current key id, how many keys it can read with, and whether a key is needed.

### Key lifecycle (new subsection of Sync configuration)

**First sync.** `ge sync add <dir>` (through `graph-syncd`) or the app's "Enable sync" switches the graph to synced and makes its first key in one step (see Starting to use a key). The engine writes the key record before anything else. The device needs iCloud Keychain on for other devices to join; the app offers to show the key code once, behind device authentication, for a copy outside iCloud.

**A new device.** iCloud Keychain brings the graph's key items (usually within minutes, when both devices are online and unlocked). The device gets its own bucket token (`ge sync set-credentials`, or the app's Credentials section) and joins (`ge sync join <dir> <graph id> …`, or the app), which refuses with `key-not-here` until a held key's record opens in the graph's `keys/v1/`. A mistyped graph id is caught by the same check.

**Rotation.** See Rotating the key. Other devices need nothing from the user: they pause uploading at most until iCloud Keychain delivers the new key.

**A lost or stolen device**, in this order:

1. Revoke that device's bucket token at the provider. This alone stops it from reading, writing or deleting anything in the bucket, including writing operations other devices would accept.
2. Take it out of iCloud Keychain: remove it from the Apple account (Find My, or the account's device list), or erase it remotely. Until this is done, iCloud Keychain delivers every new key to the lost device too, and step 3 protects nothing.
3. Rotate the key of every graph the device synced (one key per graph), from a remaining device.
4. Retire its device id (decision 5.2), once retirement exists.

Rotation protects what is written afterwards from a holder of the old keys who later gets the bucket's contents another way. It cannot protect what was uploaded before, the graph in the lost device's database, or anything while the device's token is still valid.

**A lost key.** One device losing its items (a reset Keychain) gets them back from iCloud Keychain; until then its engine reports `key needed` and its edits wait in `op`. If every copy is lost (iCloud Keychain reset everywhere), the bucket cannot be read until code entry exists, by a device given a saved code. Without a code, any device that still has its database re-seeds (a new graph id and key), keeping the current state and losing the history; without a database too, the graph is gone. The app's setup screen says so.

## Part 3: test vectors needed (not spec text)

The shared vectors in `docs/storage-sync-vectors/` gain an `encryption` section, generated by `generate.py` with the Python `cryptography` package (ChaCha20Poly1305, HKDF, HMAC), independent of both implementations. Swift checks them with CryptoKit and Haskell with `crypton`.

- **Derivations:** a fixed graph id and two fixed keys `K₁`, `K₂`; each key's id and encryption key; the name key from `K₁`.
- **Padmé:** `padmé(n)` for boundary values (8, 9, 15, 16, 17, 255, 256, 257, 511, 512, 4,096, 65,535, 65,536, 65,537, 4 MiB, 4 MiB + 1, 2^31 + 1).
- **Salts and names:** the blob salt and object name of every existing blob vector; the content salt and object key of every existing segment vector (replacing the plain BLAKE3 names).
- **Whole envelopes:** every existing segment vector sealed with `K₁`; the same segment sealed with `K₂` (same name, different bytes); blobs of 0 and 1 byte; blobs whose padded framed plaintext is exactly 65,536 bytes and one byte more (one and two chunks); a multi-chunk blob given by a rule ("byte `i` is `i mod 251`", length about 300 KiB) with the envelope's length and SHA-256 rather than its bytes.
- **Records:** the key record of `K₁` (no older keys), the key record of `K₂` listing `K₁`, and the supersession record `K₁ → K₂`, each with a fixed salt given in the vector (writers use random salts; readers must open these).
- **Junk, each with the outcome it must produce:** a flipped tag; a dropped, repeated or swapped chunk; truncation at a chunk boundary; an extra chunk after the last; a last flag on a middle chunk; non-zero padding; a padded length that is not `padmé(L + 8)`; `L` larger than the body; a wrong kind for the name; envelope version 2 (upgrade needed); an unknown key id with and without a listed record (needs a key, junk); a content salt that does not match the content; a segment under another device's or range's name; a blob under another blob's name; an envelope sealed for another graph id; a key record whose field 2 or 3 disagrees.
- **Key codes:** the code of `K₁`; the same in upper case, with spaces and without hyphens, with `o`, `i` and `l`; a wrong check character.

The rules about which key is current (held, readable, superseded, rotated out, two rotations at once) are engine behaviour in Swift only, so they are GraphKit tests against the in-memory object store with an in-memory key store, not shared vectors. End-to-end (`scripts/sync-e2e.sh`, `file:` endpoints, a file-backed key store, never the real Keychain): a rotation with a second device that receives the key late, two concurrent rotations converging, a device that never receives the key waiting with its edits kept, and a check that no object in the bucket contains a known label, node id or blob hash in the clear.

## Part 4: what is permanent (not spec text)

**Permanent** (in stored objects; changing it means a new path version, which old readers ignore): the primitives; every `info` string and derivation (key id, encryption key, name key, object key, content and blob salts); the envelope header, chunk size, nonce layout, associated data and framing; Padmé; the kind numbers 1 to 4 and the salt rule of each; the object names, including which salt they use; the key record and supersession record formats and paths; that the name key comes from the first key and never changes (if open question 1 keeps it); the key code format, since saved codes must stay valid.

**Protocol rules that can change without a format change**, since they are behaviour, not bytes: which key is current (all devices should agree, but a change only shifts which valid key is used); stopping uploads when rotated out; when keys are looked for; the `key needed` waiting.

**Local policy:** the Keychain item's layout (sticky, since changing it needs a migration on every device, but outside the format); iCloud Keychain as the conveyance; showing the key behind device authentication; the rotation commands and screens; `key_pending`.

## Part 5: open questions for the owner (not spec text)

**1. Blob and segment names after a rotation.** This decides whether a rotation hides the names of later uploads from holders of old keys, against extra uploads, requests and rules.

- *A fixed name key* (the text above): names never change with rotation, so nothing is uploaded twice and a blob has one name forever; HEAD, fetching, join step 5 and compaction each deal with one name; two compactors on either side of a rotation write the same name. The cost: a holder of an old key (a thief, if the bucket's contents also leak) can compute the names of files they can guess and see whether they were uploaded after the rotation, and can tell which blob a later upload is (not its content, and not where it is used).
- *Names from the current key* (`N` derived from each key): a rotation also hides later names. The costs: after a rotation, a device uploads again any old blob that a new set-data refers to (or HEADs it under every key's name first); readers try each key's name, newest first, paying a 404 per newer key for blobs written before; join step 5 compares the listing with every key's names; two compactors on either side of a rotation write two segments of the same range under different names, so compaction needs Opus's equal-span deletion rule to remove the older one; and an object's name no longer identifies its content across keys.

Recommendation: the fixed name key. What it leaks needs the old key and the bucket's contents and a guessable file, and what it saves is permanent machinery in five places.

**2. Chunk size.** 64 KiB (the text): memory per open stream is 64 KiB, overhead 16 bytes per 64 KiB (0.02%). 1 MiB: overhead 0.0015%, 1 MiB buffers. Neither matters for cost; it is fixed once frozen. Recommendation: 64 KiB.

**3. A rotated-out device, while the new key has not arrived.** Stop uploading (the text): nothing new is sealed with a key the owner replaced, at the cost of that device's edits waiting, normally for minutes, indefinitely if its iCloud Keychain is off. Or keep uploading with the old key until the new one arrives: no waiting, but after a lost-device rotation new data stays readable with the stolen key for as long as some device lags. Recommendation: stop, since a rotation is for the case where the old key is in the wrong hands.

**4. Refusing old-key objects written after a rotation.** No (the text): rely on revoking the lost device's token, which stops it writing anything. Yes would stop a thief who still has a valid token, but needs a rotation to record a version vector as a cutoff, and devices that uploaded with the old key just after the rotation would leave gaps until they upload again. Recommendation: no.

**5. Joining before the key has arrived.** Refuse with `key-not-here` (the text), so a mistyped graph id or a device without iCloud Keychain is caught at once and the user retries. Or create the store and let the engine wait for the key, which needs no retry but leaves an empty store that may never sync. Recommendation: refuse.

**6. Offering the key code at first sync.** The app may show it behind authentication (decided). Whether setup also prompts the owner to save a copy once, since without a copy an iCloud Keychain reset everywhere loses the history (re-seeding keeps only the current state). Recommendation: prompt once, skippable.

**7. A "forget this graph's keys on every device" action.** Needed only to clean up after deleting a graph for good; it is the one way to lose keys by a click. Recommendation: not in version 1; key items cost nothing.

## Part 6: problems and dependencies found (not spec text)

1. **iCloud Keychain gives new keys to a lost device.** Neither draft had this conveyance; with it, rotation protects nothing until the lost device is out of the iCloud account. The lost-device procedure therefore has a step that the app can only describe, not perform, and its effect needs checking: that a device removed from the Apple account stops receiving synchronizable items (expected, since it leaves the keychain's circle of trust, but not verified here, and verifying needs real devices and accounts).
2. **Deleting a synchronizable item deletes it everywhere.** Any code path that "cleans up" keys on one device (removing a graph, a re-seed, a reset in a test against the real Keychain) would destroy the keys on every device. The spec rule above forbids it; tests must use an in-memory or file-backed key store only.
3. **Not verified on a provisioned build:** that `graph-syncd.app` (launch agent) can read synchronizable items of the shared group without a prompt, and in a background context after first unlock; this joins the setup draft's list of manual tests for the owner.
4. **The setup draft's `join` checks that `ops/v1/` is non-empty.** That becomes the key-record check (`graph-not-found` when `keys/v1/` is empty, `key-not-here` when no held key opens a record).
5. **Rotation and first sync share one engine step** (`key_pending`), so `ge sync rotate-key` uses the recovery procedure of the setup draft; the procedure's "wait for the outcome" gains "until `key_pending` is gone".
6. **The `ObjectStore` interface moves whole objects as `Data`.** Streaming blobs needs a streaming interface (both drafts found this).
7. **A reader's maximum segment size is still unstated.** Decrypting holds plaintext and ciphertext at once unless the segment is downloaded to a file first, so the bound matters for memory on iOS (both drafts, both compaction drafts and both groups drafts found this).
8. **Inline data (labels v3) and encryption interact only through compaction:** trimming superseded inline content happens in the decrypt-and-reseal rewrite, so it needs nothing more from this design. Label texts longer than the inline limit are ordinary blobs, encrypted and padded.
9. **Device records (batch 5) and snapshots (compaction)** must take kind numbers and salt rules from this design when they are specified; the devices and compaction designs should say so.
10. **The spec's "encrypted objects will use `ops/v2`"** and the scope bullet go; development buckets written by current builds are discarded (both drafts).

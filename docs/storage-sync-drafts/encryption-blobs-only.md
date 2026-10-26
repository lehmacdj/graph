# Encrypting only blobs: design draft

This drafts the alternative to encrypting every object ([encryption-fable.md](encryption-fable.md), [encryption-opus.md](encryption-opus.md), compared in the decision log): blobs (node data, the files) are encrypted; segments, snapshots, device records and everything else stay as version 1 specifies them. It follows the owner's answers so far: one key per graph, carried between devices by iCloud Keychain (with another way kept possible), rotation included, the apps may show the key, one bucket token per device, and only CryptoKit for cryptography (export compliance).

Part 1 says what stays visible. Part 2 is the design in the spec's style. Part 3 is what this makes simpler than encrypting everything, which is most of the case for it. Part 4 is what it gives up. Part 5 lists the open questions.

## 1. What the provider sees

**Hidden:** the contents of every blob (every file and every node's data).

**Visible, as in version 1 today:**

- every label, so tag names, the names under which children are linked and the date tree's labels;
- every node id (random) and the whole structure of the graph: which node links to which, under which label;
- every operation's time, device and sequence number, so when each edit was made and by which device;
- for each data value, its BLAKE3 hash and its exact size (a data version is hash and size, decision 2.2), so the provider can confirm whether a file it can guess (a public PDF, a photo it has seen) is in the graph, and on which node;
- device records (batch 5), including device names, unless their name field is encrypted (open question 3);
- snapshots, which are the same information as the operations.

How much this matters depends on what labels hold. In this graph, labels often are content: a child linked as `"meeting with Ana about the move"` or a tag `#medical` says as much as a file would. Part 4 returns to this.

## 2. Design

### Keys

A graph has a **graph key**: 32 random bytes from `SecRandomCopyBytes`, made by the device that first syncs the graph (switching it to synced, or re-seeding it). Its **key id** is the first 16 bytes of `HMAC-SHA256(key: K, message: "io.github.lehmacdj.graph key id")`. A rotation makes a new graph key; every blob object names the key it was encrypted with.

The graph key is held only by sync engines, in a synchronizable Keychain item in the access group that the app and graph-syncd share, so that iCloud Keychain carries it to the user's other Apple devices; the item holds a small CBOR value `[1 (item version), graph id, key, older keys]`. It is never in the database, the sync configuration or a backup of the graph directory, and `ge` never reads it. The apps read it only to show it (behind device authentication). The format keeps entering a key by hand possible (as a code of base32 text with a check, defined with the shared vectors), so that a release to other users can offer it without a format change.

### Blob objects

A blob is still stored at `blobs/v1/<H>`, where `H` is its BLAKE3 content hash in hex, as today. The object is an **envelope**:

| Offset | Size | Field |
|---|---|---|
| 0 | 3 | magic: the ASCII bytes `gsb` |
| 3 | 1 | envelope version, `1` |
| 4 | 16 | key id of the graph key `K` used |

followed by the blob's content cut into chunks of 65,536 bytes (the last holding the remaining 0 to 65,536 bytes; an empty blob is one empty chunk), each sealed with ChaCha20-Poly1305 (CryptoKit `ChaChaPoly`) under the **blob key** and the 20 header bytes as associated data. The blob key is `HKDF<SHA256>(inputKeyMaterial: K, salt: graph id, info: "io.github.lehmacdj.graph blob" ‖ H, outputByteCount: 32)`. The nonce of chunk `i` is `i` as an 11-byte big-endian integer followed by `1` for the last chunk and `0` for every other. A blob object is therefore `20 + n + 16 · ⌈max(n, 1) / 65536⌉` bytes for `n` bytes of content.

Each blob key encrypts exactly one content (it is derived from that content's hash), so fixed nonces never repeat under one key. Encryption is deterministic: the same blob under the same key is the same bytes on every device, so a retried upload rewrites identical bytes and two devices uploading one blob write the same object.

A reader knows `H` from the operation that names the blob, so it can derive the key before reading anything: no salt is stored. **Opening** a blob object: the magic and a length of at least 36 bytes, else junk; an unknown envelope version means a newer program (upgrade needed); a key id the engine does not hold means the blob **needs a key** (below); each chunk must open and the last chunk must end the object, else junk; the content's BLAKE3 hash must be `H`, else junk. Junk is handled as a hash mismatch is today (fetched once more in the run, then recorded as a failure on the want). Blobs are encrypted and decrypted a chunk at a time, streamed between the file and the network.

No padding: the exact size is already in every set-data action, so padding the object would hide nothing.

### Key records and rotation

The bucket holds a **key record** for every graph key at `keys/v1/<key id hex>.key`: a blob-style envelope (magic `gsk`, kind of its own) encrypted with that key under `HKDF<SHA256>(K, salt: graph id, info: "io.github.lehmacdj.graph key record")`, holding `[1, graph id, key id, older keys: [[key id, key], ...]]`. It is written before the first blob that uses the key, and lets a device that holds only the newest key read every older blob. A key belongs to the graph exactly when its record is listed and opens, which is also how a device checks a key given to it.

**Rotating**: a device makes a new key, stores it in the Keychain item, uploads its key record listing every older key, then uploads a **supersession record** `keys/v1/<old key id hex>.next-<new key id hex>`, encrypted with the old key and naming the new one, and from then on encrypts new blobs with the new key. iCloud Keychain carries the new key to the user's other devices; a device that sees the supersession record before the new key reaches it is **rotated out** (below). Old blobs are never re-encrypted.

An engine reads `keys/v1/` when it starts, at the occasional format check, and when a blob names a key id it does not hold.

### Needing a key

A blob that needs a key is not downloaded: the want records `key needed`, and the data shows as unavailable for that reason ("this device doesn't have the key this file was encrypted with"). Nothing else waits: operations, discovery and apply never need a key.

A device with no key at all for the graph syncs every operation and uploads every operation it writes, but cannot upload its own blobs, and segments wait behind blobs (a segment is uploaded only after the blobs it references). Its edits that set data therefore wait until it has a key; edits that don't set data are blocked behind them too, because uploads are in seq order. A rotated-out device is in the same position until the new key reaches it, unless open question 2 lets it upload under the old key.

### What does not change

The key layout except `keys/v1/`, the segment format and its content-hashed names, discovery, the own-remote check (it still compares bytes), the set-data action, the `data` table, local blob files, compaction (in either draft), snapshots, the join and re-seed procedures except that a re-seed makes a new key and join step 5 needs the key to upload blobs, and the CLI.

## 3. What this makes simpler than encrypting everything

**The graph never waits for a key.** In the full designs, a segment that needs a key stops its device's later operations (the version vector cannot pass it), a device without the key syncs nothing, and a rotated-out device stops uploading everything. Here a missing key only makes files unavailable, and only blocks uploads of edits that set data. Losing the key on every device loses the files, not the graph: the structure, labels and history stay readable and syncable.

**Segments stay as they are.** No envelope, no salt, no padding for segments; their names stay content hashes of their bytes; a retried upload is the same bytes without any determinism argument. The own-remote check compares bytes, as the spec says today; both full designs had to change it to compare decrypted operations, or a device would take a new identity after a rotation.

**Compaction needs no key and copies bytes.** Both compaction drafts assumed this, and both full encryption designs broke it: compaction must decrypt and re-encrypt, so it needs the key, and concurrent compactors under different key generations no longer produce identical merged objects (the Opus encryption draft needed a new deletion rule for that). Here compaction is exactly as drafted, and could even run on a machine without the key.

**Snapshots and device records need nothing.** The full designs encrypt them as two more kinds of envelope.

**No keyed names, no name key.** Blob names stay `H`, so the HEAD before an upload, fetching a want, join step 5's listing comparison and the engine's cache of remote blobs are unchanged. The full designs need a name key, and the merged one had to choose between renaming blobs on rotation (Opus) and a name key that never rotates (Fable).

**No salt in the header.** The reader derives the blob key from `H`, which the operation gives it. The full designs store a 32-byte salt per object because a segment's reader has no such value (the flaw in the Fable draft was missing exactly this).

**Less to freeze.** The permanent format additions are one envelope (20-byte header, chunking, one HKDF derivation), the key record and the supersession record. The full designs also freeze padding, the segment, snapshot, device-record and key-record envelopes, five object kinds and the salt rules.

**Smaller and cheaper.** Segments carry no overhead (the full designs add 77 bytes plus padding to each, about 26% for small segments before compaction). There is nothing to encrypt or decrypt on the hot path of discovery and apply.

**Debugging stays easy.** The bucket's operations can be read with ordinary CBOR tools; the full designs need a dump command that holds the key.

**Smaller implementation.** One envelope for blobs in GraphKit (open, seal, stream), key records and rotation, the Keychain item, and `key needed` on wants. The Haskell side needs only test vectors for the blob envelope, since `ge` never talks to object storage. The full designs touch upload, discovery, the own-remote check, compaction, snapshots, device records and the join.

Rotation itself is about the same in both: key records, supersession records, a device that learns of a newer key. What is simpler here is what a rotated-out device cannot do (upload files) rather than how rotation works.

## 4. What it gives up

**Labels and structure are visible to the provider, forever.** History is kept forever and the provider may keep copies, so a later switch to encrypting operations protects only what is written after it; earlier operations stay readable to anyone holding a copy, unless a device rewrites them (a full re-upload, or a re-seed, which loses history).

**Known files can be confirmed.** A set-data action names the blob's BLAKE3 hash in the clear, so anyone with the bucket can check whether a file they have is in the graph and on which node, and exact sizes fingerprint files too. Hiding the hash would mean operations naming blobs by a keyed hash, but `ge` writes set-data actions and never holds the key, so it cannot compute one; the engine would have to rewrite operations at upload, which breaks "an operation's bytes never change". So this design accepts it.

**Device names are visible** in device records, unless their name field alone is encrypted (open question 3).

**Integrity of operations is not authenticated.** Anyone with a bucket token can write well-formed operations, as today; the full designs reject objects written without the key. With one bucket token per device and revocation, this is the same exposure as 5.4 (signing), which is deferred.

## 5. Open questions

1. **Is this enough?** The deciding question is whether labels and structure are private in the owner's graphs. If they are, only full encryption protects them, and choosing this now leaves them readable forever in the history.
2. **A rotated-out device:** stop uploading blobs (and so every later edit) until the new key arrives, as the full designs do; or keep uploading blobs under the old key, readable to everyone through the key records but also to the thief, with no edit waiting. With iCloud Keychain carrying the new key within minutes, the wait is usually short.
3. **Device names:** leave device records in the clear, or encrypt the name field alone with a key derived from the graph key (the record stays readable without the key, except the name).
4. **Later full encryption:** if wanted later, operations move to an encrypted `ops/v2` (new segments only), and the blob envelope stays. Should the blob envelope be designed so the full design's envelope can be a superset of it, or is a second envelope acceptable?

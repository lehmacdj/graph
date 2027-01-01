# Encryption

Everything in object storage is encrypted and authenticated on the device, with a key the provider never sees. That covers segments, blobs, statuses and the directory. Encrypting only the blobs would leave the hash and size of every content in the clear, and short texts such as labels could be found by hashing guesses. There is no unencrypted mode: tests use a fixed test key.

The local database with its log, the blob files and backups of them are not encrypted by the protocol. The operating system's file protection covers them (on a Mac, FileVault).

## Primitives

Format version 1 encrypts with ChaCha20-Poly1305 (RFC 8439: 32-byte key, 12-byte nonce, 16-byte tag). It derives keys and names with HKDF (RFC 5869) and HMAC (RFC 2104), both with SHA-256. **(permanent)** These, with SHA-256 for the key code's check, are the only cryptographic functions of the encryption layer.

- In Swift they all come from CryptoKit (`ChaChaPoly`, `HKDF<SHA256>`, `HMAC<SHA256>`, `SHA256`), and random bytes come from `SecRandomCopyBytes`. This is a requirement: the app's encryption is then limited to the operating system's, which needs no export documentation in App Store Connect.
- SHA-256 is also the content hash that names data and blobs, so the entire protocol uses one hash function and needs no vendored C hash library in Swift or separate hash package in Haskell. On Apple Silicon, CryptoKit's SHA-256 also measured faster on one thread than the vendored BLAKE3 (about 3.2 against 2.3 GB/s).
- The Haskell implementation uses `crypton` (`Crypto.Cipher.ChaChaPoly1305`, `Crypto.KDF.HKDF`, `Crypto.MAC.HMAC`) only for the shared test vectors, since the CLI never talks to object storage. The encryption layer adds no Swift dependency.

Below, `‖` is concatenation. `hkdf(ikm, salt, info, n)` is HKDF-SHA256 (extract with `salt`, then expand with `info` to `n` bytes). `hmac(k, x)` is HMAC-SHA256 (32 bytes). Every `info` string is ASCII and part of this specification.

## Graph keys

A **graph key** is 32 bytes from the system's cryptographic random source. Each synced graph has one fixed graph key for its life, never shared with another graph. There is no passphrase: the provider holds all the ciphertext and could guess one offline, and CryptoKit has no Argon2.

Version 1 has no in-place key rotation and stores no key records or supersession records in object storage. Rotation in place was designed and dropped for its complexity: it needs those records, a rule for which key wins, and rules for concurrent keys, rollbacks and merged segments. To replace a graph's key (after a lost device or total key loss), move to a new synced graph `G_new` and merge the existing log into it with `ge sync join --merge` (see A lost or stolen device, and Lost keys).

From the graph key `K` of the graph with id `G` (16 bytes) come **(permanent)**:

- its **key id**, `hkdf(K, G, "io.github.lehmacdj.graph v1 key id", 16)`, which names the key in headers, the Keychain and messages, and reveals nothing about it [AGENT CHOICE: single-key-details];
- its **encryption key**, `E = hkdf(K, G, "io.github.lehmacdj.graph v1 object encryption", 32)`;
- its **name key**, `N = hkdf(K, G, "io.github.lehmacdj.graph v1 object names", 32)`.

## Names

Every graph has one 32-byte **name key** `N`, derived directly from `(K, G)` as above. Names are computed with it:

- The **content tag** of an object of kind `k` with plaintext content `C` is `hmac(N, k ‖ C)`, with `k` as one byte. Segments carry its first 16 bytes in their names. **(permanent)**
- The **blob tag** of the blob whose SHA-256 content hash is `H` is `hmac(N, 2 ‖ H)`. It depends on the content only through `H`, so a device computes a blob's name from the set-data action alone. It is keyed so that the provider cannot test whether it holds a file it can guess. **(permanent)** Its domain byte 2 is the kind of blobs, so a blob tag shares its domain with the content tag that a blob would have. That is harmless only as long as no blob is named by its content tag.
- The domain byte 9 is reserved **(permanent)**.

**Finding a blob.** A reader looks for a blob under `blobs/v1/<blob tag hex>`.

## Object kinds

Every object is an envelope of one kind, which its name implies. The kind numbers 1 to 8 are **(permanent)**: 1 segment, 2 blob, 3 reserved (unused in version 1), 4 reserved (unused in version 1), 5 device status, 6 device directory, 7 reserved for snapshots, 8 reserved (unused in version 1). Objects defined later take numbers from 10 on, since 9 is reserved too. Kinds 3 and 4 were meant for key records, which version 1 doesn't have. [AGENT CHOICE: single-key-details]

Every envelope has a 32-byte **salt**, taken from the random source and chosen anew for each write, whatever its kind.

- A fresh salt gives a fresh object key, so no key and nonce ever seal two different chunks, except with negligible probability. That holds whatever the bytes are.
- The salt reveals nothing about the content.

## Envelope

An envelope is a 53-byte header followed by the sealed body. The header, chunk size, nonce layout, associated data, framing and padding are **(permanent)**.

| Offset | Size | Field |
|---|---|---|
| 0 | 3 | magic: the ASCII bytes `gso` |
| 3 | 1 | envelope version, `1` |
| 4 | 1 | kind |
| 5 | 16 | key id of the graph key used |
| 21 | 32 | salt |

- **Object key.** `hmac(E, kind ‖ salt)`, with the kind as one byte and `E` the encryption key of the graph key.
- **Framed plaintext.** The content length `L` as an 8-byte big-endian unsigned integer, then the content (`L` bytes), then zero bytes up to the padded length `P = padmé(L + 8)`.
- **Chunks.** The framed plaintext is cut into chunks of 65,536 bytes. The last chunk holds the remaining 1 to 65,536 bytes.
- **Sealing.** Chunk `i` (from 0) is sealed with ChaCha20-Poly1305 under the object key. The nonce is `i` as an 11-byte big-endian integer, followed by the byte `1` for the last chunk and `0` for every other. The associated data is the 53 header bytes, then the object's name in ASCII. The name is the part of the key after `<prefix>/<graph id hex>/`, without a slash before it, such as `blobs/v1/<tag>`, `ops/v1/<device>/<last>-<first>-<tag>.seg`, `devices/v1/<device>` or `devices/v1/directory`. So a swapped object fails at its first chunk, and a reader that fetches it in parts needs only the first part to notice. A chunk that opens can be trusted without the others. The prefix and the graph id are left out: the folder of a graph can then be copied to another prefix, and the object key already depends on the graph id.
- **Body.** The sealed chunks in order, each its ciphertext followed by its tag. An envelope is `53 + P + 16·⌈P / 65536⌉` bytes.

**Padding** is Padmé. For `n ≥ 2`, `padmé(n)` rounds `n` up to a multiple of `2^(e − s)`, where `e = ⌊log₂ n⌋` and `s = ⌊log₂ e⌋ + 1`. It adds at most 12% (about 3% from 64 KiB up), and leaves about `log₂ log₂ n` bits of a length visible. The format fixes it, so writers have no choice.

## Opening an envelope

A reader opens an envelope against the kind that its name implies, and checks in this order:

1. The magic is right, and the length is at least `53 + 8 + 16`. Otherwise the object is **junk**. A status or the directory is at most 1 MiB (1,048,576 bytes) long **(permanent)**, which leaves room for about 60,000 devices, and a longer one is junk too, and isn't fetched. A writer checks the sealed size before it uploads one. If it is over the limit, it uploads nothing, leaves the object in the bucket as it is, and reports `object-too-large`. [AGENT CHOICE: validity-details] The limit keeps somebody who has only the bucket's credential from making every device load gigabytes. [AGENT CHOICE: validity-details]
2. The envelope version is `1`. Otherwise it is junk, not a sign that an upgrade is needed. A newer envelope has its own path component. The byte is part of the header that every chunk authenticates, but it is looked at before any chunk is opened. So anyone with a credential could otherwise raise that report. The format check finds newer formats (see Discovery and upload).
3. The kind is the one the name implies. Otherwise it is junk.
4. The header's key id equals the graph's key id. Otherwise the object is **junk**, except for the directory, where the engine stops (see Devices and the directory: The directory). [AGENT CHOICE: directory-of-another-key, single-key-details] This is **(permanent)**: a program that read such an object otherwise would have it replaced by older ones, which take it for damaged.
5. The chunk count and `P` follow from the length: of the `B` bytes after the header, `⌈B / 65552⌉` is the chunk count, and `P` is `B` less 16 bytes for each chunk. A last chunk of 16 bytes or fewer would hold nothing, and is junk. Every chunk opens. An object that was sealed for another name fails here, and can't be told from a damaged one. The chunk whose nonce ends in `1` is the last, and the object ends right after it. `L + 8 ≤ P`, `P = padmé(L + 8)`, and the padding is zero. Otherwise it is junk.
6. The name agrees with the opened content, using the graph's name key `N`. For a segment, the name's tag prefix is the first 16 bytes of the content tag. For a blob, the SHA-256 hash of the content is the wanted `H`, and the name is the blob tag. For a status, the plaintext names its device and graph id (see Devices and the directory). For the directory, the plaintext names its graph id (see Devices and the directory). Otherwise it is junk. For a status or the directory, the format version is read first. If it is a uint other than `1`, the ids aren't checked, since a later version may have moved them. The object isn't junk, and the engine reports that an upgrade is needed (see Devices and the directory).

An object that is junk by any of steps 1 to 6 is fetched once more in the same run, since it may have been damaged in transit: a segment at the next discovery, a status or the directory at once. It is invalid only if the second fetch fails too, and is then tried again only at the next complete listing (see Object storage: How readers check a segment). A blob that is wanted is the exception: its want is tried again with backoff, since the user may have repaired the object meanwhile. An object that passes every step was written by a holder of the graph's key for this graph, this name and this content. Nothing in it was cut off, reordered or swapped with another object. Statuses and the directory can still be replaced by another authentic version of themselves, an older one or one from a copy of the graph's folder.

**Why these rules are enough.** ChaCha20-Poly1305 does not commit to its key: a ciphertext can be made that opens under two keys. But a reader never tries keys. It uses only the graph's single key whose id matches the header, that id is derived from the key and graph id, and the header and the name are authenticated with every chunk. Each object key seals one object's chunks, each under its own nonce, and a chunk is 1,024 cipher blocks, far below the cipher's limits.

## Sealing and opening in pieces

Every envelope can be sealed and opened one chunk at a time. Blobs of more than 1 MiB and large segments are streamed and never held whole in memory. Only an object that is opened to find the graph's key may have up to 4 MiB for that. A segment is large if its plaintext is over 4 MiB when it is sealed, or if the object is longer than 4 MiB when it is opened. The two needn't agree, since the bytes are the same either way. (Version 1 does not split a blob into several objects. See Blobs for that and for the largest blob a writer accepts.)

- **Sealing a blob.** The engine checks the file's hash before it starts, and takes `P` from the file's size and the name from `H`. It hashes the bytes again as it seals them. If the result is not `H`, it abandons the upload and treats the file as one whose content does not match its name. This keeps wrong content out of the bucket if the file is damaged between the two reads.
- **Opening a blob.** Each opened chunk is written to the temporary file in `blobs/`. Content that comes in one piece is hashed as it is opened, and that of an object in parts at the end, from the file (see Blobs: Fetching). The file is renamed into place only after the last chunk has opened, the padding has been checked and the hash has matched.
- **Sealing a large segment.** The engine writes the plaintext to a temporary file in its cache, and reads that twice, as it reads a blob's file twice: once for the name, and once as it seals. It computes the tag again as it seals, and abandons the upload if the two differ. [AGENT CHOICE: check-before-last-chunk]
- **When the check happens.** For a blob and a large segment, the last chunk is sent only after the check has passed. Otherwise the complete wrong object could already be in the bucket. [AGENT CHOICE: check-before-last-chunk]
- **Opening a large segment.** Each opened chunk is written to a temporary file in the engine's cache. The segment counts as received only after the last chunk has opened, the padding has been checked and the name has matched (see Object storage: Segments).
- **Temporary files after a crash.** When an engine starts, holding the engine lock, it deletes its own temporary files in its cache. In `blobs/`, it deletes those of downloads, which only the engine makes, except those with which a download goes on (see Blobs: Fetching), and other temporary files that are more than a day old, since another program may be writing a newer one.
- **Fetching.** An object is fetched with one `GET`, or with ranged `GET`s that all carry `If-Match` with the first response's ETag. An overwrite with equal plaintext between two requests then cannot mix the bytes of two writes. Only opened chunks may come from two envelopes (see Blobs: Fetching). A download that delivers fewer or more bytes than the object's length is a failed download, not junk, and doesn't use up the second fetch. [AGENT CHOICE: incomplete-downloads]

A blob object that opens, but whose content does not hash to `H`, is junk. After the second fetch, its want records the failure, which says what to do (see Blobs: Uploading, Junk in the remote). Nothing replaces junk by itself, since the `HEAD` before an upload only finds that the name is taken. After the user has deleted the object, a repair on a device that holds the blob uploads it again.

## Finding the key

An engine needs the graph's key from the Keychain (see Keys on devices) before it discovers, uploads or writes statuses. It looks for the key when it starts. While it lacks the key, it also reads its Keychain again whenever the app comes to the foreground and when a discovery falls due, **before** testing whether it holds the key. [AGENT CHOICE: keychain-recheck] Reading the Keychain is local and makes no request.

Whenever any program reads a Keychain item `<graph id hex>.<key id hex>`, it checks that the item holds 32 bytes and that `hkdf(K, G, "io.github.lehmacdj.graph v1 key id", 16)` equals `<key id hex>`. If the check fails, it refuses to use that item and records `invalid-key-item` rather than treating valid remote objects as junk. [AGENT CHOICE: local-key-lookup]

- If `sync_state.key_id` is recorded, the engine looks up `<graph id hex>.<key id hex>` in the Keychain and verifies its derived key id. [AGENT CHOICE: local-key-lookup] If that item is absent, it does not switch to another key from the remote; it waits with `key needed` as below. [AGENT CHOICE: local-key-lookup]
- If `sync_state.key_id` is not set, the engine fetches `devices/v1/directory` (or, if it is missing, any other object under `<prefix>/<graph id hex>/`), reads the 16 bytes at offset 5 of its header, looks up `<graph id hex>.<header key id hex>` in the Keychain, verifies its derived key id, and opens that object to authenticate it before recording `sync_state.key_id`. [AGENT CHOICE: local-key-lookup] For the directory, opening includes checking its graph id. If the directory is damaged, the engine tries other objects in the same way, and stops with `no-usable-object` if none opens. If the remote holds no object at all and the Keychain holds exactly one valid `<graph id hex>.*` item, the engine uses it and records `sync_state.key_id`; if more than one valid item exists with no surviving object to tell them apart, it refuses with `ambiguous-graph-key`. [AGENT CHOICE: local-key-lookup]
- While the engine lacks the key, it does not sync the graph: uploads, downloads and status writes wait, its changes stay marked as not sent, and it records `key needed` ("this device doesn't have the graph's key yet; it arrives through iCloud Keychain from a device that syncs the graph"), and says what to do if no device has it any more (see [Lost keys](#lost-keys)).

## Keys in a repair

A repair uploads under the graph's own id and seals everything with the graph's key `K`, found by the rules above. Because `E` and `N` are derived directly from `(K, G)`, even if the bucket lost `devices/v1/directory` or every other object, a device with `K` finds all surviving blobs and segments and produces the same blob names. A copy of the bucket that is copied back is used as it is, and needs the graph's key.

A device that doesn't hold `K` can't repair. After total key loss, recover into a new graph instead (see Lost keys).

## Keys when a graph is first synced, joined or merged

**First sync.** In its local step, `ge sync add` checks the Keychain for existing `<graph id hex>.*` items (verifying each item's derived key id). If none exists, it generates a random 32-byte key `K` and stores its Keychain item (`account = <graph id hex>.<key id hex>`). If exactly one valid item already exists for this graph id (for instance because another copy of this local graph was added elsewhere), it reuses that item rather than creating a second key for the same graph id. [AGENT CHOICE: local-key-lookup] If several valid items exist, it takes the one with the smallest key id, so that all devices with the same Keychain choose alike. [AGENT CHOICE: local-key-lookup] Two copies can each have stored a key and stopped before their local step. Taking a key that nothing was sealed with yet is safe: the first-sync check stops this database if the place in the bucket is taken, whatever key was used there, and a merge takes the key that the directory names. If only damaged ones exist, it refuses with `invalid-key-item` and makes no second key. If storing a new item fails (`key-not-stored`), the step fails and changes nothing. Only after the Keychain item is stored (or verified) does the step's transaction switch `mode` to `synced`, record `sync_state.key_id` [AGENT CHOICE: local-key-lookup], set `sync_state.first_sync_pending = 1` [AGENT CHOICE: first-sync-pending], and set `sync_state.repair = 1`. The transaction also gives the database a new random device id, and is flushed. [AGENT CHOICE: new-id-when-added] The changes that the database holds already keep the earlier id as their author, so programs label that device by its short id (see Devices and the directory: Device names). [AGENT CHOICE: new-id-when-added]

While `sync_state.first_sync_pending` is set, the engine makes the first-sync check before any discovery, directory write, status write or upload. [AGENT CHOICE: first-sync-pending]

1. List `<prefix>/<graph id hex>/` (one request). If the listing is empty, create `devices/v1/directory` sealed with `K`, with `If-None-Match: *`. It lists only this device's id. [AGENT CHOICE: first-sync-pending] A successful response confirms the create.
2. If the listing was nonempty or the create met a 412, fetch `devices/v1/directory`. After an ambiguous failure, back off and read it again. [AGENT CHOICE: conditional-write-failures] If the read after an ambiguous failure finds no directory, start with the prefix listing again before retrying the conditional create. [AGENT CHOICE: first-sync-pending] A [failed request before commit](../storage-sync-formalization.md#who-created-the-directory) can leave the prefix empty.
3. **An existing directory is this device's own create** if it opens under `K` and lists this device's id, alone or among others. That tells a crash or a lost response apart from a graph that was already there: the id was drawn when this database was added, so no other copy of the graph has it. [AGENT CHOICE: new-id-when-added] So the creator goes on too if its confirmation was lost and another device joined before it looked again.
4. Once the create is confirmed, clear `first_sync_pending`, in a flushed transaction, since a power loss that brought the flag back could stop the real creator later, if the directory is gone by then. [AGENT CHOICE: first-sync-pending] The device then syncs like any other, and its repair sends the log.
5. If anything else is there, stop, keep the flag, and record `graph-already-exists` in `last_error`. [AGENT CHOICE: first-sync-pending] If a directory is there, the text names `ge sync join --merge`, which accepts a graph that is stopped here (see Rebuilding and recovery: Merging graphs). Otherwise it says that the place in the bucket isn't empty but holds no graph that can be joined. If the directory was sealed with another key, and no device or key code has that key any more, nobody can open what is there: the graph has to be added with another prefix. If the directory is damaged, a join refuses too, so the text says that a syncing device has to repair it first. If it has an unknown format version, the engine stops with `upgrade-needed` instead, and keeps the flag too. If the directory is gone when the engine reads it, the engine lists the place again before another create. The user can go on editing meanwhile, and nothing is uploaded. The engine checks again whenever it starts.

The conditional create serializes competing writes to that one name while it exists. A graph id is random, so only copies of one graph meet under it. A database that is copied after it was added shares the new id. If both then meet the directory, both go on, like any two copies of a synced database (see Copies and device identity).

**Joining and merging.** `ge sync join <dir> <graph id>`, with or without `--merge`, checks the remote and key before it changes anything:

- It fetches `devices/v1/directory`. If the object is absent, it fails with `graph-not-found` ("nothing exists at this graph id, or its directory is temporarily missing; check the id with `ge sync status` on a device that syncs it, or wait for a syncing device to repair the directory").
- If the directory fails header checks 1 to 3 (bad magic, length, version or kind), it fails with `invalid-directory` ("the graph's directory object is damaged or invalid; wait for a syncing device to repair it").
- It reads the 16 bytes at offset 5 of the header, looks up `<graph id hex>.<header key id hex>` in the Keychain, and verifies its derived key id. If no such item exists, the command refuses with `key-not-here`: "this device's Keychain has no key for graph `<id>` yet; it arrives through iCloud Keychain, so check that iCloud Keychain is on here and on a device that syncs the graph, then try again". It doesn't create the store and wait for the key instead: a mistyped graph id, or iCloud Keychain being off, would leave an empty store that never syncs, or a merged graph that can't read its remote. [AGENT CHOICE: join-before-key]
- It verifies that the key opens `devices/v1/directory` (otherwise it fails with `invalid-directory`). It also checks that the directory names `<graph id>`.
- If a key code is given, it is checked before anything changes, also when an unfinished join goes on. A code that doesn't fit is refused (`wrong-graph-key`), and the key of one that fits is stored if the Keychain lacks it.
- A join records `sync_state.key_id` when it creates the database. A merge writes the key id into the entry's origin, and the step to the target records it (see Rebuilding and recovery: The place of a graph). [AGENT CHOICE: local-key-lookup]

A merge uploads the source graph's changes from this device's plaintext log, sealed with the target graph's key. The upload never reads the source graph's key or bucket. Only the look at the old bucket before a synced graph leaves it needs both (see Rebuilding and recovery: Moving a graph).

**A new device.** iCloud Keychain brings the graph's key item, usually within minutes when both devices are online and unlocked. The bucket's credential comes in the same way, and then the device joins.

## Keys on devices

**Key items.** Each graph key is one generic password item in the data protection keychain (`kSecUseDataProtectionKeychain`):

- **Access group:** `YJTZ9H869C.io.github.lehmacdj.graph`, which Nodal (iOS and Mac Catalyst) and `graph-syncd.app` share.
- **Service and account:** service `io.github.lehmacdj.graph.key`, account `<graph id hex>.<key id hex>`. [AGENT CHOICE: single-key-details]
- **Data:** the 32 key bytes.
- **Attributes:** `kSecAttrSynchronizable` and `kSecAttrAccessibleAfterFirstUnlock` (a synchronizable item cannot be `ThisDeviceOnly`). Engines started at login or in a background refresh can then read it, and iCloud Keychain carries it to the owner's other devices.

Because an item's data is a function of its account, two devices never write different data under one account, so iCloud Keychain never has a conflict to resolve—even if two copies race `ge sync add`. The bucket's credential is a synchronizable item too (see Commands and configuration). Its data can change, but entering it again on any device settles that.

What is not yet verified on a provisioned build is listed in [Implementation plan: Gates](implementation-plan.md#gates).

**Nothing deletes a key item automatically.** Deleting a synchronizable item deletes it on every device. Retiring (with or without `--force`), pausing and rejoining all keep the key item. Version 1 has no action that deletes a graph's key. [AGENT CHOICE: forget-keys-action]

**Who reads and writes keys.** Engines read them: the app's engine on iOS, and `graph-syncd` on a Mac. The program that makes a key writes it: `graph-syncd` for `ge sync`, or the app. The Mac app makes a key when it enables sync, but it never runs an engine. The apps may read a key to show it, but only after the device owner authenticates (`LAContext`, `deviceOwnerAuthentication`).

The CLI never reads or writes keys. No key is ever written in the clear to `graph.sqlite3`, `config.json`, logs, `sync_state` or the bucket. Key ids are not secret and may appear anywhere (including `sync_state.key_id`). Keys are not part of the database. A restored or copied database finds its key in the Keychain if iCloud Keychain or an encrypted device backup brought it. Otherwise its engine reports `key needed`.

**The key code (permanent: a code that was once shown must stay valid).** A graph key is shown as `gk1-` followed by 55 characters in groups of 5 separated by hyphens. They are the Crockford base32 encoding (alphabet `0123456789abcdefghjkmnpqrstvwxyz`) of the 32 key bytes followed by the first 2 bytes of their SHA-256 hash. The bytes are read as one bit string, most significant bit first, and each character takes the next 5 bits. Crockford defines base32 for numbers, which would pad at the front; this encoding pads at the end. The 34 bytes are 272 bits and 55 characters hold 275, so the last character's three low bits are zero.

- **Reading a code.** A reader first drops every hyphen (`-`) and every character with the Unicode property White_Space, wherever they are, the prefix included. So a no-break space from pasted text does no harm. It accepts the ASCII letters in either case, and no other character that a case conversion would turn into one of them, such as the Kelvin sign. It then maps `i` and `l` to `1` and `o` to `0`. It refuses a code with another character, with another number of characters, with a wrong check or with spare bits that are not zero (`invalid-key-code`). The prefix `gk1` is required, and is read with the same mapping. Without it, a later kind of code couldn't be told apart. A later reader may accept more spellings, but not fewer, since it could then refuse a code that was accepted before. [AGENT CHOICE: key-code-spelling]
- **In version 1** the app shows the code, so that the owner can keep a copy outside iCloud, and takes one when it joins a graph whose key isn't on the device. The sync settings of a graph here that lacks its key (`key needed`) take one too, and store it. The field uses the system's own secure text entry, like that of a password: what is entered can't be seen, other programs can't read it through the accessibility interface, and on a Mac they can't watch the keys while it is typed (secure event input). `ge` never takes a code.
- **How entering one works.** A device given a code and a graph id computes the key id from `(K, G)` and checks that it matches and opens `devices/v1/directory` (`wrong-graph-key` otherwise). It also checks that the directory names that graph id. For a graph that is here already, the key id must equal the recorded `sync_state.key_id`, and the bucket isn't asked. So a device can get its key back and repair a bucket that lost its directory. Only if no key id is recorded, the check with the directory applies.

**Prompting to save the code.** When the app enables sync for a graph, it offers once to show the key code so that the owner can save it outside iCloud. The owner can skip this, and the code stays available in settings. The prompt says what losing every copy of the key costs: the history survives on the devices, but the content of every blob that no device holds is lost. The CLI never sees a key, so `ge sync add` cannot show the code. It says instead that the app can. [AGENT CHOICE: key-code-prompt]

**Status.** `ge sync status` and the sync page show, for each graph, its key id and whether the key is needed.

## A lost or stolen device

The order of these steps matters [AGENT CHOICE: key-replacement-steps]:

1. **Revoke the bucket credential at the provider.** Your devices share it, so all of them stop syncing until step 3, and their edits wait. On R2 or S3, delete its token. On Azure, delete its stored access policy. This stops the device from reading, writing or deleting anything in the bucket, including changes that the other devices would accept. On Azure, also end the leases that it may have left, which would lock objects for the other devices (`infra/buckets azure unlock`).
2. **Take it out of iCloud Keychain.** Remove it from the Apple account (Find My, or the account's device list), or erase it remotely. Until then iCloud Keychain delivers keys of new graphs to it too, and the new credential.
3. **Only then make a new credential,** and enter it on one of your devices. iCloud Keychain brings it to the others.
4. **Retire its device id** (`ge sync retire <dir> <device>`, or the sync page).
5. **Replace the graph's key by moving to a new graph** (since version 1 has no in-place rotation). Skipping this step leaves the graph on the compromised key: revoking the lost device's credential stops it from reaching the bucket directly, but every future change uploaded under the old key remains readable to the holder of the lost device if the bucket's contents are ever leaked or obtained from the provider. To replace the key without losing edits or letting devices recreate the old prefix under the compromised key, follow this order [AGENT CHOICE: key-replacement-steps]:
   1. Choose a Mac that will do the merge, and turn on `ge sync all-files` there. Let every other remaining device finish uploading, then pause each of them (`ge sync pause`) and stop editing on it.
   2. Let that Mac go on syncing until it has read everything and holds every file, replaced versions included, **before** the merge, because after the merge its database reads only the new graph.
   3. Create a new empty synced graph `G_new` in a temporary directory (which generates a fresh key `K_new`) and run `ge sync join --merge <old dir> <G_new>` on that Mac.
   4. On each other remaining device, resume its old graph (`ge sync resume`), and merge it into `G_new` in the same way right afterwards. It sends only what `G_new` lacks, such as an edit made after step 1 or a file that only this device has. (Until then the old graph stays paused, so that the device writes nothing more under the old key. Before it merges, it looks at the old bucket once more, and sends an edit made after step 1 there too, under the old key. The lost device can't read the bucket any more.)
   5. Retire the temporary seed device in `G_new` and remove its directory, so that the list of devices doesn't go on showing it.
   6. Delete `<prefix>/<old graph id hex>/` (or the old bucket only if `G_new` uses a different bucket) only once every remaining device has merged the old graph, and `ge sync status` shows on each of them that the merge, its repair and its uploads are done. The merge command can end before that. If a remaining device breaks or is erased before it has merged, the old bucket can hold the only copy of what it sent last. Then first join the old graph anew in a temporary directory (`ge sync join`), turn on `ge sync all-files` there, wait until it has read everything, and merge it too.
   7. From then on, merge a backup or a copy of the old graph into `G_new`. One that is put back in its old place doesn't sync, since the entry there names `G_new`, and the message names the merge. At another path nothing notices it. So don't run the `ge sync add` that `ge backup` printed for it: that would make the old prefix again, under the old key.

Moving to `G_new` protects future changes written to `G_new` against a holder of the old key, even if the bucket is later leaked. It cannot protect what was already in the lost device's database with its full history, nor anything previously uploaded to the old graph against an adversary who copied that ciphertext and holds the old key, since deleted ciphertext may be kept forever.

## Lost keys

If one device loses its key item (a reset Keychain), iCloud Keychain brings it back. Until then its engine reports `key needed`, and its edits wait in the database.

Every copy may be lost: iCloud Keychain was reset everywhere, and no code was saved. Then recover into a new graph: pause the old graph on every other device, and leave it paused until its turn; on a Mac, create a new empty synced graph `G_new` in a temporary directory (generating `K_new`), run `ge sync join --merge <old dir> <G_new>` to upload the whole history and every locally held blob into `G_new`, merge the old graph of every other device and of every backup that may hold more into `G_new` in the same way, resuming it just before, and retire and remove the temporary seed device. A device that only joined with an empty directory would leave behind its unsent edits and the files that only it has. Nothing old is deleted before all of them have merged and finished their repair. What is lost is the content of every blob that no device holds, and every change that only the old bucket has, such as one that was sent by a device that is gone and read by no other. The log keeps only blob hashes, and the old bucket's copies are sealed with the lost key. The app's setup screen says so. If a saved key code might still exist, keep `<prefix>/<old graph id hex>/`, because entering that code in the app makes the old blobs readable again; otherwise delete `<prefix>/<old graph id hex>/` once every remaining device has merged the old graph and its repair and uploads are done.

## What encryption protects against

**The design assumes three adversaries:**

- the storage provider, and anyone who obtains the bucket's contents. They see everything stored and every request, and may keep it forever, deleted ones included;
- anyone who holds a bucket credential. They can also write and delete;
- someone with a lost or stolen device. It holds the key, the bucket's credential and the graph in plaintext, with its full history.

**Without the graph's key,** nobody can learn a label, node id, edge, data content, blob content hash, change id or device name from the bucket. Nobody can forge, alter, truncate or splice an object, or move it to another name or graph, without every reader rejecting it. There are two limits. A status or the directory can be replaced by another authentic version of itself: an older one, or the one from a copy of the graph's folder under another prefix. And any object can be deleted.

**The provider sees:**

- the graph id and the device ids; the positions and upload times of segments, so how many changes each device sent and when; and when each status changes;
- most likely that a device was retired, and when: its status grows by a few bytes, which can pass a step of the padding, the device stops making requests, and the others then read that status only in a complete listing. Padding every status to one size, and going on reading those of retired devices, would hide it. That isn't worth the requests, since it says nothing of the graph's content or of the device's name;
- object sizes rounded up by Padmé, which can still identify a known collection of files by its sizes, and the number of blobs;
- which objects are fetched when, from which address and with which credential; and the order of blob and segment uploads, and so which blobs a segment's upload needed;
- when a change reuses a blob that is already in the bucket, because the upload's `HEAD` succeeds. From this it learns which stored object was reused and when it was first uploaded, but not its content, hash or node;
- the key id in each header;
- the name and version of the program, the version of the system and the user's languages, which the system adds to each request. They tell a Mac from a phone.

Names are keyed for each graph, so the same file in two graphs has unrelated names.

**Not protected:**

- the local database, its log, the blob files and backups of them. On a Mac, the password protects them from somebody who has the computer only if FileVault is on;
- a device in the wrong hands with its passcode. It holds the key and the graph with its full history;
- authenticity between devices: any holder of the key can write as any device id;
- availability: anyone with a credential can delete objects;
- everything uploaded to a graph before replacing its key (by moving to a new graph), against someone who holds both the old key and a copy of the old prefix or bucket.

**Someone with a credential but no key** can do the following, none of which reveals or forges content:

- delete objects, or put back an older status or directory;
- delete or corrupt `devices/v1/directory`, which blocks new joins until an existing syncing engine repairs it;
- plant an object under an empty `<prefix>/<graph id hex>/`, which stops a local graph's first sync (`ge sync add`) until it is deleted;
- put junk under any name, which costs readers a second fetch and a notice. No device counts positions by names alone (see Discovery and upload: Upload).

**Trust in iCloud Keychain.** The keys rest there, end-to-end encrypted by Apple with the passcodes of the account's devices. They are also in encrypted device backups, which include items that are not `ThisDeviceOnly`. The bucket's credential rests there too, so whoever gets into the owner's iCloud Keychain can read and write everything. That is accepted: it can still be ended, at the price of a long recovery. Revoking the credential at the provider shuts every device out of the bucket, and the graph then moves to a new key (see A lost or stolen device), once the Apple Account is safe again.

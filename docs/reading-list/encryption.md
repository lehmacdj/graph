# Encryption

[The document](../../docs/storage-sync-next/encryption.md) · [All documents](README.md)

<details><summary>21 of 272 rules have no test</summary>

- … tests use a fixed test key. [↓](#no-test-1)
- The local database with its log, the blob files and backups of them are not encrypted by the protocol. [↓](#no-test-2)
- In Swift they all come from CryptoKit (`ChaChaPoly`, `HKDF<SHA256>`, `HMAC<SHA256>`, `SHA256`), and random bytes … [↓](#no-test-3)
- The Haskell implementation uses `crypton` (`Crypto.Cipher.ChaChaPoly1305`, `Crypto.KDF.HKDF`, `Crypto.MAC.HMAC`) only for the shared test vectors, since the CLI never talks to object storage. [↓](#no-test-4)
- … the CLI never talks to object storage. [↓](#no-test-5)
- The encryption layer adds no Swift dependency. [↓](#no-test-6)
- A graph key is 32 bytes from the system's cryptographic random source. [↓](#no-test-7)
- The domain byte 9 is reserved. [↓](#no-test-8)
- … 3 reserved (unused in version 1), 4 reserved (unused in version 1) … [↓](#no-test-9)
- … 7 reserved for snapshots, 8 reserved (unused in version 1). [↓](#no-test-10)
- Objects defined later take numbers from 10 on, since 9 is reserved too. [↓](#no-test-11)
- Reading the Keychain is local and makes no request. [↓](#no-test-12)
- If both then meet the directory, both go on, like any two copies of a synced database (see Copies and device identity). [↓](#no-test-13)
- The CLI never reads or writes keys. [↓](#no-test-14)
- `ge` never takes a code. [↓](#no-test-15)
- Take it out of iCloud Keychain. [↓](#no-test-16)
- Then first join the old graph anew in a temporary directory (`ge sync join`), turn on `ge sync all-files` there, wait until it has read … [↓](#no-test-17)
- So don't run the `ge sync add` that `ge backup` printed for it: that would make the old prefix again, under the old key. [↓](#no-test-18)
- Then recover into a new graph: pause the old graph on every other device, and leave it paused until its turn; on a Mac, create a new empty synced graph `G_new` in a temporary directory … [↓](#no-test-19)
- The app's setup screen says so. [↓](#no-test-20)
- If a saved key code might still exist, keep `<prefix>/<old graph id hex>/`, because entering that code in the app makes the old blobs readable again; … [↓](#no-test-21)

</details>

<details><summary>Sections</summary>

- [Primitives](#primitives)
- [Graph keys](#graph-keys)
- [Names](#names)
- [Object kinds](#object-kinds)
- [Envelope](#envelope)
- [Opening an envelope](#opening-an-envelope)
- [Sealing and opening in pieces](#sealing-and-opening-in-pieces)
- [Finding the key](#finding-the-key)
- [Keys in a repair](#keys-in-a-repair)
- [Keys when a graph is first synced, joined or merged](#keys-when-a-graph-is-first-synced-joined-or-merged)
- [Keys on devices](#keys-on-devices)
- [A lost or stolen device](#a-lost-or-stolen-device)
- [Lost keys](#lost-keys)
- [What encryption protects against](#what-encryption-protects-against)

</details>

<b>Everything in object storage is encrypted and authenticated on the device</b>, with a key the provider never sees.

- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)
- shared case: [envelopes](../../docs/storage-sync-vectors/encryption.json#L291)
- Not checked: The tests open sample objects and check the key ids used on first sync.

… <b>with a key the provider never sees</b>.

- app: [key stays secret](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L389) – The key is written nowhere but into its store.
- Not checked: The check covers stored values but not request headers or diagnostics.

<b>There is no unencrypted mode</b>: tests use a fixed test key.

- app: [used with ge](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L895) – Two devices that are used with `ge` only. Nothing in the bucket is in the clear.

<a name="no-test-1"></a>… <b>tests use a fixed test key</b>.

- **Nothing checks this.**
- Not checked: Some tests deliberately generate fresh keys to exercise first sync.

<a name="no-test-2"></a><b>The local database with its log, the blob files and backups of them are not encrypted by the protocol.</b>

- **Nothing checks this.**
- Not checked: The tests read SQLite directly but do not distinguish protocol encryption from platform protection.

## [Primitives](../../docs/storage-sync-next/encryption.md#primitives)

Format version 1 encrypts with <b>ChaCha20-Poly1305 (RFC 8439: 32-byte key, 12-byte nonce, 16-byte tag)</b>.

- shared case: [envelopes](../../docs/storage-sync-vectors/encryption.json#L291)

It derives keys and names with <b>HKDF (RFC 5869) and HMAC (RFC 2104), both with SHA-256</b>.

- shared case: [other graphs](../../docs/storage-sync-vectors/encryption.json#L9)
- shared case: [content tags](../../docs/storage-sync-vectors/encryption.json#L96)
- shared case: [blob tags](../../docs/storage-sync-vectors/encryption.json#L272)

These, with SHA-256 for the key code's check, are <b>the only cryptographic functions of the encryption layer</b>.

- shared case: [envelopes](../../docs/storage-sync-vectors/encryption.json#L291)
- Not checked: The vectors need each of them. That there is no other is not checked.

<a name="no-test-3"></a><b>In Swift they all come from CryptoKit</b> (`ChaChaPoly`, `HKDF<SHA256>`, `HMAC<SHA256>`, `SHA256`), and random bytes …

- **Nothing checks this.**
- Not checked: It is about the imports, which no test reads.

… <b>random bytes come from `SecRandomCopyBytes`</b>.

- app: [every write draws a new salt](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L106)
- Not checked: The test sees that they differ, not where they come from.

<b>SHA-256 is also the content hash that names data and blobs</b>, so the entire protocol uses one hash function and needs no vendored C hash …

- shared case: [inline other hash](../../docs/storage-sync-vectors/operations.json#L2841) – Inline content of the right size whose hash is another.
- shared case: [blob tags](../../docs/storage-sync-vectors/encryption.json#L272)

<a name="no-test-4"></a>The Haskell implementation <b>uses `crypton` (`Crypto.Cipher.ChaChaPoly1305`, `Crypto.KDF.HKDF`, `Crypto.MAC.HMAC`) only for the shared test vectors</b>, since the CLI never talks to object storage.

- **Nothing checks this.**
- Not checked: It is about which module uses the library, which no test reads.

<a name="no-test-5"></a>… <b>the CLI never talks to object storage</b>.

- **Nothing checks this.**
- Not checked: It is about what the program leaves out. ge has no code for it.

<a name="no-test-6"></a><b>The encryption layer adds no Swift dependency.</b>

- **Nothing checks this.**
- Not checked: It is about Package.swift, which no test reads.

<b>Every `info` string is ASCII</b> and part of this specification.

- shared case: [key id](../../docs/storage-sync-vectors/encryption.json#L5)
- shared case: [encryption key](../../docs/storage-sync-vectors/encryption.json#L6)
- shared case: [name key](../../docs/storage-sync-vectors/encryption.json#L7)
- Not checked: Known outputs check the bytes for the specified derivations only.

## [Graph keys](../../docs/storage-sync-next/encryption.md#graph-keys)

<a name="no-test-7"></a>A graph key is <b>32 bytes from the system's cryptographic random source</b>.

- **Nothing checks this.**
- Not checked: Length rejection does not check generation from system entropy.

Each synced graph has <b>one fixed graph key for its life</b>, never shared with another graph.

- app: [two copies](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L752) – Two copies are added at once, and one goes on at any request of the other. One syncs, and the other stops, with one key and with two. The step of a merge then brings everything together.
- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)
- app: [forgetting](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L305) – What is about the old bucket goes, and the rest stays.
- Not checked: The tests cover initial use and retaining the key id through a remote change.

… <b>never shared with another graph</b>.

- app: [key is replaced](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1162) – The steps after the loss of a device (encryption.md, "A lost or stolen device"), without those at the provider and at Apple.
- Not checked: Each graph has an item of its own. Their bytes aren't compared.

Version 1 has no in-place key rotation and <b>stores no key records or supersession records in object storage</b>.

- app: [key stays secret](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L389)
- Not checked: The test looks for the key itself in the bucket, not for other records about it.

To replace a graph's key (after a lost device or total key loss), <b>move to a new synced graph `G_new` and merge the existing log into it</b> with `ge sync join --merge` (see A lost or stolen device, and Lost keys).

- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)
- Not checked: The merge is exercised without simulating full key loss.

its key id, <b>`hkdf(K, G, "io.github.lehmacdj.graph v1 key id", 16)`</b>, which names the key in headers, the Keychain and messages, and reveals nothing about it;

- shared case: [key id](../../docs/storage-sync-vectors/encryption.json#L5)
- shared case: [other graphs](../../docs/storage-sync-vectors/encryption.json#L9)

its encryption key, <b>`E = hkdf(K, G, "io.github.lehmacdj.graph v1 object encryption", 32)`</b>;

- shared case: [encryption key](../../docs/storage-sync-vectors/encryption.json#L6)
- shared case: [other graphs](../../docs/storage-sync-vectors/encryption.json#L9)

its name key, <b>`N = hkdf(K, G, "io.github.lehmacdj.graph v1 object names", 32)`</b>.

- shared case: [name key](../../docs/storage-sync-vectors/encryption.json#L7)
- shared case: [other graphs](../../docs/storage-sync-vectors/encryption.json#L9)

## [Names](../../docs/storage-sync-next/encryption.md#names)

The content tag of an object of kind `k` with plaintext content `C` is <b>`hmac(N, k ‖ C)`, with `k` as one byte</b>.

- shared case: [content tags](../../docs/storage-sync-vectors/encryption.json#L96)

<b>Segments carry its first 16 bytes in their names.</b>

- shared case: [segment one operation](../../docs/storage-sync-vectors/encryption.json#L293) – A segment of one operation.
- shared case: [segment two operations](../../docs/storage-sync-vectors/encryption.json#L306) – A segment of two operations at the positions 7 and 8.

The blob tag of the blob whose SHA-256 content hash is `H` is <b>`hmac(N, 2 ‖ H)`</b>.

- shared case: [blob tags](../../docs/storage-sync-vectors/encryption.json#L272)
- shared case: [blob empty](../../docs/storage-sync-vectors/encryption.json#L319) – A blob of 0 bytes.

<a name="no-test-8"></a><b>The domain byte 9 is reserved</b>.

- **Nothing checks this.**
- Not checked: Nothing to run: it decides about later versions.

<b>A reader looks for a blob under `blobs/v1/<blob tag hex>`.</b>

- app: [damaged objects](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L334)
- shared case: [blob several chunks](../../docs/storage-sync-vectors/encryption.json#L371) – 300 KiB in five chunks, the last one partial.

## [Object kinds](../../docs/storage-sync-next/encryption.md#object-kinds)

The kind numbers 1 to 8 are: <b>1 segment, 2 blob</b>, 3 reserved (unused in version 1), 4 reserved (unused in version 1), 5 device …

- shared case: [segment one operation](../../docs/storage-sync-vectors/encryption.json#L293)
- shared case: [blob empty](../../docs/storage-sync-vectors/encryption.json#L319)

<a name="no-test-9"></a>… <b>3 reserved (unused in version 1), 4 reserved (unused in version 1)</b> …

- **Nothing checks this.**
- Not checked: Nothing to run: it decides about later versions.

… <b>5 device status, 6 device directory</b> …

- shared case: [status](../../docs/storage-sync-vectors/encryption.json#L397) – The status of a live device.
- shared case: [directory one device](../../docs/storage-sync-vectors/encryption.json#L448) – The directory as its creator writes it.

<a name="no-test-10"></a>… <b>7 reserved for snapshots, 8 reserved (unused in version 1)</b>.

- **Nothing checks this.**
- Not checked: Nothing to run: it decides about later versions.

<a name="no-test-11"></a><b>Objects defined later take numbers from 10 on</b>, since 9 is reserved too.

- **Nothing checks this.**
- Not checked: Nothing to run: it decides about later versions.

<b>Every envelope has a 32-byte salt</b>, taken from the random source and chosen anew for each write, whatever its kind.

- shared case: [envelopes](../../docs/storage-sync-vectors/encryption.json#L291)

… <b>taken from the random source and chosen anew for each write, whatever its kind</b>.

- app: [every write draws a new salt](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L106)
- Not checked: Two blob writes check freshness without establishing the source for every kind.

## [Envelope](../../docs/storage-sync-next/encryption.md#envelope)

An envelope is <b>a 53-byte header followed by the sealed body</b>.

- ge: [envelopes of the segments, in cli/src/DAL/Log/EncryptionSpec.hs](../../cli/src/DAL/Log/EncryptionSpec.hs#L365)
- app: [segment](../../Nodal/GraphKit/Tests/GraphLogTests/OperationVectorTests.swift#L65)
- shared case: [blob empty](../../docs/storage-sync-vectors/encryption.json#L319)

<b>magic: the ASCII bytes `gso`</b>

- shared case: [status](../../docs/storage-sync-vectors/encryption.json#L397)
- shared case: [wrong magic](../../docs/storage-sync-vectors/encryption.json#L552) – The first byte is changed.

<b>envelope version, `1`</b>

- shared case: [segment two operations](../../docs/storage-sync-vectors/encryption.json#L306)
- shared case: [envelope version 2](../../docs/storage-sync-vectors/encryption.json#L633) – Sealed correctly under version 2. It is junk, not a sign that an upgrade is needed.

<b>4 · 1 · kind</b>

- shared case: [directory one device](../../docs/storage-sync-vectors/encryption.json#L448)
- shared case: [wrong kind](../../docs/storage-sync-vectors/encryption.json#L645) – A segment's envelope under a blob's name.

<b>5 · 16 · key id of the graph key used</b>

- app: [header names the key](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L295)
- shared case: [segment one operation](../../docs/storage-sync-vectors/encryption.json#L293)

<b>21 · 32 · salt</b>

- shared case: [blob one byte](../../docs/storage-sync-vectors/encryption.json#L332) – A blob of 1 byte, padded by 1.

<b>`hmac(E, kind ‖ salt)`</b>, with the kind as one byte and `E` the encryption key of the graph key.

- shared case: [envelopes](../../docs/storage-sync-vectors/encryption.json#L291)

The <b>content length `L` as an 8-byte big-endian unsigned integer</b>, then the content (`L` bytes), then zero bytes up to the padded length `P = padmé(L + 8)`.

- shared case: [blob several chunks](../../docs/storage-sync-vectors/encryption.json#L371)
- shared case: [blob one byte](../../docs/storage-sync-vectors/encryption.json#L332)

… <b>then the content (`L` bytes), then zero bytes up to the padded length `P = padmé(L + 8)`</b>.

- shared case: [blob one byte](../../docs/storage-sync-vectors/encryption.json#L332)
- shared case: [blob one chunk and a byte](../../docs/storage-sync-vectors/encryption.json#L358) – One byte more, which needs a second chunk.

The framed plaintext is <b>cut into chunks of 65,536 bytes</b>.

- shared case: [blob several chunks](../../docs/storage-sync-vectors/encryption.json#L371)

<b>The last chunk holds the remaining 1 to 65,536 bytes.</b>

- app: [round trips](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L40) – Contents around every boundary, in uneven pieces on both sides.
- shared case: [blob one chunk](../../docs/storage-sync-vectors/encryption.json#L345) – The framed plaintext is exactly one chunk.
- shared case: [blob one chunk and a byte](../../docs/storage-sync-vectors/encryption.json#L358)

<b>Chunk `i` (from 0) is sealed with ChaCha20-Poly1305 under the object key.</b>

- shared case: [blob many chunks](../../docs/storage-sync-vectors/encryption.json#L384) – 17 MB in more than 255 chunks, so that the number of a chunk takes two bytes.

<b>The nonce is `i` as an 11-byte big-endian integer</b>, followed by the byte `1` for the last chunk and `0` for every other.

- shared case: [blob many chunks](../../docs/storage-sync-vectors/encryption.json#L384)

… <b>the byte `1` for the last chunk and `0` for every other</b>.

- shared case: [early last flag](../../docs/storage-sync-vectors/encryption.json#L950) – Chunk 0 is sealed as the last chunk.
- shared case: [blob one chunk](../../docs/storage-sync-vectors/encryption.json#L345)

<b>The associated data is the 53 header bytes, then the object's name in ASCII.</b>

- shared case: [envelopes](../../docs/storage-sync-vectors/encryption.json#L291)
- shared case: [sealed without a name](../../docs/storage-sync-vectors/encryption.json#L1057) – Only the header is authenticated.
- shared case: [chunk of another name](../../docs/storage-sync-vectors/encryption.json#L1144) – The last chunk is from an envelope with the same salt and content, sealed for another name. The first one opens.

<b>The name is the part of the key after `<prefix>/<graph id hex>/`, without a slash before it</b>, such as `blobs/v1/<tag>`, `ops/v1/<device>/<last>-<first>-<tag>.seg`, …

- shared case: [sealed with the whole key](../../docs/storage-sync-vectors/encryption.json#L1069) – The name begins after the graph id, not before it.
- shared case: [sealed with a leading slash](../../docs/storage-sync-vectors/encryption.json#L1081) – Nor with the slash.
- shared case: [envelopes](../../docs/storage-sync-vectors/encryption.json#L291)

So <b>a swapped object fails at its first chunk</b>, and a reader that fetches it in parts needs only the first part to notice.

- app: [moved object fails at its first chunk](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L164) – The first chunk is enough to notice it, so nothing after it is needed.
- shared case: [moved large blob](../../docs/storage-sync-vectors/encryption.json#L1105) – The same in five chunks. The first one already doesn't open.

… <b>a reader that fetches it in parts needs only the first part to notice</b>.

- app: [moved object is not read to its end](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L521) – Of a large object that was sealed for another name, only the first part is fetched.

The prefix and the graph id are left out: <b>the folder of a graph can then be copied to another prefix</b>, and the object key already depends on the graph id.

- app: [copied to another prefix](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L539) – A graph's folder can be copied to another prefix as it is.

The <b>sealed chunks in order, each its ciphertext followed by its tag</b>.

- shared case: [blob several chunks](../../docs/storage-sync-vectors/encryption.json#L371)
- shared case: [swapped chunks](../../docs/storage-sync-vectors/encryption.json#L855) – Chunks 1 and 2 are swapped.

An envelope is <b>`53 + P + 16·⌈P / 65536⌉` bytes</b>.

- shared case: [blob many chunks](../../docs/storage-sync-vectors/encryption.json#L384)
- shared case: [blob one chunk](../../docs/storage-sync-vectors/encryption.json#L345)
- shared case: [blob empty](../../docs/storage-sync-vectors/encryption.json#L319)

For `n ≥ 2`, <b>`padmé(n)` rounds `n` up to a multiple of `2^(e − s)`</b>, where `e = ⌊log₂ n⌋` and `s = ⌊log₂ e⌋ + 1`.

- shared case: [padme](../../docs/storage-sync-vectors/encryption.json#L25)
- Not checked: The pairs begin at eight, the smallest framed length.

## [Opening an envelope](../../docs/storage-sync-next/encryption.md#opening-an-envelope)

A reader opens an envelope against the kind that its name implies, and <b>checks in this order</b>:

- shared case: [directory of another key version 2](../../docs/storage-sync-vectors/encryption.json#L729) – The same with envelope version 2, which is junk, since the version comes before the key.
- shared case: [status of another key as the directory](../../docs/storage-sync-vectors/encryption.json#L705) – The same under the directory's name, which is junk too, since the kind comes before the key.
- shared case: [refused](../../docs/storage-sync-vectors/encryption.json#L526)
- Not checked: Step numbers do not test every pair of simultaneous failures.

<b>The magic is right</b>, and the length is at least `53 + 8 + 16`.

- shared case: [wrong magic](../../docs/storage-sync-vectors/encryption.json#L552)

… <b>length is at least `53 + 8 + 16`</b>.

- shared case: [empty object](../../docs/storage-sync-vectors/encryption.json#L528) – No bytes at all.
- shared case: [too short](../../docs/storage-sync-vectors/encryption.json#L540) – One byte shorter than the shortest length allowed.
- shared case: [blob empty](../../docs/storage-sync-vectors/encryption.json#L319)

<b>A status or the directory is at most 1 MiB</b> (1,048,576 bytes) long, which leaves room for about 60,000 devices, and a …

- app: [statuses](../../Nodal/GraphKit/Tests/SyncServiceTests/RecordSizeTests.swift#L38)
- app: [the limit is exact](../../Nodal/GraphKit/Tests/SyncServiceTests/RecordSizeTests.swift#L78) – No envelope is exactly as long as the limit, so these aren't any: only the longer one isn't opened to find that out.
- shared case: [largest status](../../docs/storage-sync-vectors/encryption.json#L423) – A status whose envelope is the longest that is no longer than 1 MiB. One byte more is status-over-1-MiB.
- shared case: [largest directory](../../docs/storage-sync-vectors/encryption.json#L474) – As many devices as fit into 1 MiB, 60,715. One more is directory-over-1-MiB.
- shared case: [status over 1 MiB](../../docs/storage-sync-vectors/encryption.json#L564) – A valid status whose envelope is longer than 1 MiB, which isn't fetched.
- shared case: [directory over 1 MiB](../../docs/storage-sync-vectors/encryption.json#L598) – The same for the directory, with 60,716 devices.

… <b>a longer one is junk too, and isn't fetched</b>.

- app: [too long records](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L364) – Junk that isn't even fetched, whatever it holds.
- app: [limits](../../Nodal/GraphKit/Tests/GraphSyncTests/HTTPObjectStoreTests.swift#L188)
- Not checked: Refusal and transport limits are tested separately.

<b>A writer checks the sealed size before it uploads one.</b>

- app: [writes](../../Nodal/GraphKit/Tests/SyncServiceTests/RecordSizeTests.swift#L53) – Nothing is written that readers would take for junk, and what is there stays.
- app: [status that is too large](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1262) – A status that no reader would take: it isn't uploaded, and the user learns why.

If it is over the limit, it <b>uploads nothing, leaves the object in the bucket as it is, and reports `object-too-large`</b>.

- app: [writes](../../Nodal/GraphKit/Tests/SyncServiceTests/RecordSizeTests.swift#L53)
- app: [status that is too large](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1262)
- Not checked: The directory case starts with no prior object.

<b>The envelope version is `1`. Otherwise it is junk</b>, not a sign that an upgrade is needed.

- shared case: [envelope version 2](../../docs/storage-sync-vectors/encryption.json#L633)
- shared case: [directory of another key version 2](../../docs/storage-sync-vectors/encryption.json#L729)

<b>The kind is the one the name implies.</b>

- shared case: [wrong kind](../../docs/storage-sync-vectors/encryption.json#L645)
- shared case: [wrong kind for a status](../../docs/storage-sync-vectors/encryption.json#L657) – The directory's envelope under a status's name.

<b>The header's key id equals the graph's key id.</b>

- shared case: [unknown key id](../../docs/storage-sync-vectors/encryption.json#L669) – Sealed with another key for the same graph id.
- shared case: [status of another key](../../docs/storage-sync-vectors/encryption.json#L693) – A status that was sealed with another key is junk. Only for the directory does the engine stop.

Otherwise the object is junk, <b>except for the directory, where the engine stops</b> (see Devices and the directory: The directory).

- app: [directory of another key](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L177) – While the directory is sealed with another key, nothing is sent or replaced, whatever makes the engine run. Afterwards it goes on by itself.
- shared case: [directory of another key](../../docs/storage-sync-vectors/encryption.json#L717) – A directory that was sealed with another key. It isn't junk: the engine stops and leaves it alone.

<b>The chunk count and `P` follow from the length.</b>

- shared case: [dropped chunk](../../docs/storage-sync-vectors/encryption.json#L777) – Chunk 1 is missing.
- shared case: [extra chunk](../../docs/storage-sync-vectors/encryption.json#L928) – Another chunk follows the last one. It is sealed as chunk 1 and as the last.

<b>Every chunk opens.</b>

- shared case: [flipped tag](../../docs/storage-sync-vectors/encryption.json#L741) – The last bit of the tag is changed.
- shared case: [flipped ciphertext](../../docs/storage-sync-vectors/encryption.json#L753) – A bit of the first ciphertext byte is changed.
- shared case: [flipped salt](../../docs/storage-sync-vectors/encryption.json#L765) – The salt gives another object key.
- shared case: [repeated chunk](../../docs/storage-sync-vectors/encryption.json#L811) – Chunk 1 comes twice.

<b>An object that was sealed for another name fails here</b>, and can't be told from a damaged one.

- app: [segments](../../Nodal/GraphKit/Tests/GraphSyncTests/SwappedObjectsTests.swift#L84) – In one log, and in those of two devices.
- app: [statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/SwappedObjectsTests.swift#L115)
- app: [blobs](../../Nodal/GraphKit/Tests/GraphSyncTests/SwappedObjectsTests.swift#L167) – Downloaded in one request, and in parts.
- shared case: [moved blob](../../docs/storage-sync-vectors/encryption.json#L1093) – A valid blob under another blob's name.
- shared case: [moved segment to another tag](../../docs/storage-sync-vectors/encryption.json#L1166) – A valid segment under the tag of another.
- shared case: [moved segment to another device](../../docs/storage-sync-vectors/encryption.json#L1178) – A valid segment under another device's log. Its tag is right.
- shared case: [moved segment to another range](../../docs/storage-sync-vectors/encryption.json#L1190) – A valid segment under another last position. Its tag is right.
- shared case: [moved status](../../docs/storage-sync-vectors/encryption.json#L1202) – A valid status under another device's name.
- shared case: [moved status of a newer version](../../docs/storage-sync-vectors/encryption.json#L1214) – A status of format version 2 under another device's name. No upgrade is asked for.

<b>The chunk whose nonce ends in `1` is the last, and the object ends right after it.</b>

- shared case: [early last flag](../../docs/storage-sync-vectors/encryption.json#L950)
- shared case: [cut at chunk boundary](../../docs/storage-sync-vectors/encryption.json#L894) – The last chunk is missing.
- shared case: [empty last chunk](../../docs/storage-sync-vectors/encryption.json#L992) – A full chunk that isn't the last, then a last chunk that holds no bytes.

<b>`L + 8 ≤ P`</b>, `P = padmé(L + 8)`, and the padding is zero.

- shared case: [content length too large](../../docs/storage-sync-vectors/encryption.json#L1033) – L is 1000 in a framed plaintext of 10 bytes.
- shared case: [content length overflows](../../docs/storage-sync-vectors/encryption.json#L1045) – L is 2^64 - 1, so L + 8 overflows 64 bits.

… <b>`P = padmé(L + 8)`</b> …

- shared case: [wrong padded length](../../docs/storage-sync-vectors/encryption.json#L1021) – Padded to 16 bytes instead of 10.

… <b>the padding is zero</b>.

- shared case: [nonzero padding](../../docs/storage-sync-vectors/encryption.json#L1009) – The padding byte is 1.

For a segment, <b>the name's tag prefix is the first 16 bytes of the content tag</b>.

- shared case: [segment with another tag](../../docs/storage-sync-vectors/encryption.json#L1238) – The same for a segment.

For a blob, <b>the SHA-256 hash of the content is the wanted `H`, and the name is the blob tag</b>.

- shared case: [blob under another name](../../docs/storage-sync-vectors/encryption.json#L1226) – Sealed for this name, which isn't that of the content.
- Not checked: The vector checks the name without independently supplying a requested hash.

For a status, <b>the plaintext names its device and graph id</b> (see Devices and the directory).

- shared case: [status of another device](../../docs/storage-sync-vectors/encryption.json#L1250) – Sealed for this name, but the plaintext names another device.
- shared case: [status of another graph](../../docs/storage-sync-vectors/encryption.json#L1262) – Sealed with this graph's keys, but the plaintext names another graph id.

For the directory, <b>the plaintext names its graph id</b> (see Devices and the directory).

- shared case: [directory of another graph](../../docs/storage-sync-vectors/encryption.json#L1274) – Sealed with this graph's keys, but the plaintext names another graph id.

<b>If it is a uint other than `1`, the ids aren't checked</b>, since a later version may have moved them.

- app: [records of a later version are not junk](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L204) – Calling it junk would let an old program rebuild a newer directory.
- shared case: [status newer version](../../docs/storage-sync-vectors/encryption.json#L500) – A status of format version 2 in another layout. It opens, and the reader reports that an upgrade is needed.
- shared case: [directory newer version](../../docs/storage-sync-vectors/encryption.json#L513) – The same for the directory.

The object isn't junk, and <b>the engine reports that an upgrade is needed</b> (see Devices and the directory).

- app: [newer versions](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L122) – Even if nothing after the version can be read.
- Not checked: Only the result of a discovery is checked, not the notice.

An object that is junk by any of steps 1 to 6 is <b>fetched once more in the same run, since it may have been damaged in transit: a segment at the next discovery, a status or the directory at once</b>.

- app: [damage from transit](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L455)
- app: [damage from transit](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L383) – One damaged download is no reason to replace an object, or to take a device for one without a status.

It is <b>invalid only if the second fetch fails too</b>, and is then tried again only at the next complete listing (see Object …

- app: [segments that cannot be used](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L318) – One bad object doesn't stop the others, nor hold up what was read.
- app: [damaged objects](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L334)

… <b>tried again only at the next complete listing</b> …

- app: [invalid segment is tried again](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L373) – A connection damaged two downloads of a good segment. The next complete listing has it fetched again, and the notice goes, also one from before a restart.
- Not checked: No equivalent status or directory schedule is checked.

A blob that is wanted is the exception: <b>its want is tried again with backoff</b>, since the user may have repaired the object meanwhile.

- app: [damaged objects](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L334)
- Not checked: A retry is requested without checking the delay after junk.

But <b>a reader never tries keys</b>.

- app: [never uses a wrong key](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L129) – With a wrong key, everything good in the bucket looks like junk.
- Not checked: The final key selection does not reveal all attempts.

## [Sealing and opening in pieces](../../docs/storage-sync-next/encryption.md#sealing-and-opening-in-pieces)

<b>Every envelope can be sealed and opened one chunk at a time.</b>

- app: [large objects are piecewise](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L55) – Neither side holds more than about a chunk, also where the padding alone fills chunks.
- shared case: [envelopes](../../docs/storage-sync-vectors/encryption.json#L291)
- Not checked: Opening in pieces covers all kinds and bounded reads cover a blob.

<b>Blobs and large segments are always streamed and never held whole in memory.</b>

- app: [large objects are piecewise](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L55)
- Not checked: The codec bounds blob reads without bounding engine memory or segment buffering.

A segment is large if its plaintext is <b>over 4 MiB when it is sealed</b>, or if the object is longer than 4 MiB when it is opened.

- app: [refused large change](../../Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift#L102) – A large change that the bucket refuses is tried again after 30 seconds and then after twice as long each time, whatever else happens.
- Not checked: The exact limit isn't tested.

… <b>longer than 4 MiB when it is opened</b>.

- app: [fetching](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteSegmentsTests.swift#L81)
- Not checked: The test has a smaller limit, and sees only that the file is gone afterwards.

(<b>Version 1 does not split a blob into several objects.</b>

- shared case: [blob many chunks](../../docs/storage-sync-vectors/encryption.json#L384)
- Not checked: The vector describes one envelope outside the engine.

The engine <b>checks the file's hash before it starts</b>, and takes `P` from the file's size and the name from `H`.

- app: [changes while it is sealed](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1912) – A file that changes each time between the look at it and its sealing counts as absent, so that it doesn't hold back the changes that name it.
- Not checked: The failed upload does not locate the first hash check.

… <b>takes `P` from the file's size and the name from `H`</b>.

- shared case: [blob tags](../../docs/storage-sync-vectors/encryption.json#L272)
- shared case: [blob one chunk and a byte](../../docs/storage-sync-vectors/encryption.json#L358)
- Not checked: The vectors do not use a filesystem.

<b>It hashes the bytes again as it seals them.</b>

- app: [abandons changed content](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L122)

If the result is not `H`, <b>it abandons the upload and treats the file as one whose content does not match its name</b>.

- app: [changes while it is sealed](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L1912)
- app: [abandons changed content](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L122)

<b>Content that comes in one piece is hashed as it is opened, and that of an object in parts at the end, from the file (see Blobs: Fetching).</b>

- app: [damaged objects](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L334)
- app: [torn file](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L726) – The program was killed while it wrote, or the power failed: the end of the file is missing, or doesn't hold what came. Only what is wrong comes again, or everything, once.

The file is <b>renamed into place only after the last chunk has opened, the padding has been checked and the hash has matched</b>.

- app: [damaged objects](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L334)
- Not checked: No final file remains on authentication failure but intermediate visibility is not checked.

The engine <b>writes the plaintext to a temporary file in its cache</b>, and reads that twice, as it reads a blob's file twice: once for the name, and once as it seals.

- app: [large change without space](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L674) – A large change whose file can't be written keeps back only itself.

… <b>reads that twice, as it reads a blob's file twice</b> …

- app: [does not seal under another name](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L139)

It <b>computes the tag again as it seals, and abandons the upload if the two differ</b>.

- app: [does not seal under another name](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L139)
- Not checked: A wrong name is exercised outside the file upload path.

For a blob and a large segment, <b>the last chunk is sent only after the check has passed</b>.

- app: [abandons changed content](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L122)
- Not checked: Only the blob sealer's output length is asserted.

<b>Each opened chunk is written to a temporary file in the engine's cache.</b>

- app: [fetching](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteSegmentsTests.swift#L81)

The segment counts as received <b>only after the last chunk has opened, the padding has been checked and the name has matched</b> (see Object storage: Segments).

- app: [fetching](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteSegmentsTests.swift#L81)
- shared case: [nonzero padding](../../docs/storage-sync-vectors/encryption.json#L1009)
- shared case: [segment with another tag](../../docs/storage-sync-vectors/encryption.json#L1238)
- Not checked: The database is not inspected during a large fetch.

When an engine starts, <b>holding the engine lock, it deletes its own temporary files in its cache</b>.

- app: [temporary files](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1436) – What a stopped engine left in its cache goes, and what other programs may be writing stays.
- Not checked: The test checks cleanup without observing lock ownership.

In `blobs/`, <b>it deletes those of downloads, which only the engine makes, except those with which a download goes on (see Blobs: Fetching), and other temporary files that are more than a day old</b>, since another program may be writing a newer one.

- app: [temporary files](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1436)
- Not checked: Fresh and 90000-second-old files leave the exact cutoff open.

An object is fetched with one `GET`, or with <b>ranged `GET`s that all carry `If-Match` with the first response's ETag</b>.

- app: [replaced during every download](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L566) – An object that changes again and again ends the attempt.
- app: [conditional requests](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L465)

A download that delivers <b>fewer or more bytes than the object's length is a failed download, not junk</b>, and doesn't use up the second fetch.

- app: [incomplete transfers are not junk](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L220)
- app: [answers cut short](../../Nodal/GraphKit/Tests/GraphSyncTests/HTTPObjectStoreTests.swift#L177)

… <b>doesn't use up the second fetch</b>.

- app: [failures do not block](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L468) – The segments that fail come last the next time, so that they never keep the others from being fetched.
- Not checked: Only requests that fail, not answers of a wrong length.

<b>A blob object that opens, but whose content does not hash to `H`, is junk.</b>

- shared case: [blob under another name](../../docs/storage-sync-vectors/encryption.json#L1226)
- Not checked: No independent requested hash is supplied to the opener.

<b>After the second fetch, its want records the failure</b>, which says what to do (see Blobs: Uploading, Junk in the remote).

- app: [damaged objects](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L334)
- Not checked: The failure is a damaged tag rather than mismatched content.

<b>Nothing replaces junk by itself</b>, since the `HEAD` before an upload only finds that the name is taken.

- app: [objects that cant be used](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L764) – Junk, objects of a newer version and names of nothing are neither replaced nor deleted, and the repair ends.

<b>After the user has deleted the object, a repair on a device that holds the blob uploads it again.</b>

- app: [objects that cant be used](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L764)

## [Finding the key](../../docs/storage-sync-next/encryption.md#finding-the-key)

An engine needs the graph's key from the Keychain (see Keys on devices) <b>before it discovers, uploads or writes statuses</b>.

- app: [never uses a wrong key](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L129)

<b>It looks for the key when it starts.</b>

- app: [key comes later](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1074) – The key reaches a device late, and nothing tells its service.

While it lacks the key, it also reads its Keychain again <b>whenever the app comes to the foreground</b> and when a discovery falls due, before testing whether it holds the key.

- app: [key that an early look finds](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L383) – The graph then doesn't wait for the time of the next look.
- app: [stops and starts again](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L174) – The app goes to the background and comes back. What it sent at last is announced.
- Not checked: That the app starts the service in the foreground is not tested with a key that arrives.

… <b>when a discovery falls due, before testing whether it holds the key</b>.

- app: [key that arrives later](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L344) – The Keychain is read again when a discovery falls due.
- app: [early looks for the key](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L363) – A look for the key before its time, such as after a changed configuration, doesn't put off the next one. An edit causes none.
- app: [key that an early look finds](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L383)

<a name="no-test-12"></a><b>Reading the Keychain is local and makes no request.</b>

- **Nothing checks this.**
- Not checked: A property of the system. The tests have a store of keys in memory.

Whenever any program reads a Keychain item `<graph id hex>.<key id hex>`, <b>it checks that the item holds 32 bytes</b> and that `hkdf(K, G, "io.github.lehmacdj.graph v1 key id", 16)` equals `<key id hex>`.

- app: [stored key must match its name](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L274)

… <b>equals `<key id hex>`</b>.

- app: [stored key must match its name](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L274)

If the check fails, <b>it refuses to use that item and records `invalid-key-item`</b> rather than treating valid remote objects as junk.

- app: [never uses a wrong key](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L129)
- app: [refusals](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L281) – Nothing changes, neither here nor in the key store nor in the bucket.
- app: [refusals](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L374) – Nothing is created, and nothing is written to the bucket.

If `sync_state.key_id` is recorded, <b>the engine looks up `<graph id hex>.<key id hex>` in the Keychain</b> and verifies its derived key id.

- app: [key item](../../Nodal/GraphKit/Tests/SyncServiceTests/KeychainTests.swift#L187) – The item is the one of encryption.md, Keys on devices.
- app: [never uses a wrong key](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L129)

If that item is absent, <b>it does not switch to another key from the remote</b>; it waits with `key needed` as below.

- app: [never uses a wrong key](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L129)
- app: [lacks the key](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L701) – The key arrives later than the database, such as with a copy of it.

If `sync_state.key_id` is not set, <b>the engine fetches `devices/v1/directory`</b> (or, if it is missing, any other object under `<prefix>/<graph id hex>/`), …

- app: [never uses a wrong key](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L129)

… <b>reads the 16 bytes at offset 5 of its header</b> …

- app: [header names the key](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L295)

… <b>opens that object to authenticate it before recording `sync_state.key_id`</b>.

- app: [key of an empty place](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L310)
- app: [never uses a wrong key](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L129)
- app: [key that a damaged object names](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L247) – Anybody who can write to the bucket can name a key in a header, so only an object that opens says which key is the right one.

For the directory, <b>opening includes checking its graph id</b>.

- shared case: [directory of another graph](../../docs/storage-sync-vectors/encryption.json#L1274)

<b>If the directory is damaged, the engine tries other objects</b> in the same way, and stops with `no-usable-object` if none opens.

- app: [key from any object](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L230) – The directory is missing or damaged, and other objects say which key is the right one.
- app: [key behind damaged objects](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L265) – Many damaged objects come before the good ones.

… <b>stops with `no-usable-object` if none opens</b>.

- app: [key of an empty place](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L310)

If the remote holds no object at all and the Keychain holds <b>exactly one valid `<graph id hex>.*` item, the engine uses it and records `sync_state.key_id`</b>; if more than one valid item exists with no surviving object to tell them …

- app: [key of an empty place](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L310)
- Not checked: A directory is created without inspecting the recorded key id.

… <b>it refuses with `ambiguous-graph-key`</b>.

- app: [key of an empty place](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L310)

While the engine lacks the key, it does not sync the graph: <b>uploads, downloads and status writes wait</b>, its changes stay marked as not sent, and it records `key needed` ("this …

- app: [never uses a wrong key](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L129)
- app: [key comes later](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1074)

… <b>its changes stay marked as not sent</b> …

- app: [never uses a wrong key](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L129)

… <b>it records `key needed`</b> …

- app: [never uses a wrong key](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L129)
- Not checked: The notice prefix is checked without the iCloud explanation.

## [Keys in a repair](../../docs/storage-sync-next/encryption.md#keys-in-a-repair)

A repair <b>uploads under the graph's own id and seals everything with the graph's key `K`</b>, found by the rules above.

- app: [whole bucket](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L394) – It holds nothing, or what it held some time ago.
- Not checked: The restored graph and blob names are checked without opening every blob.

Because `E` and `N` are derived directly from `(K, G)`, even if the bucket lost `devices/v1/directory` or every other object, a device with `K` <b>finds all surviving blobs and segments and produces the same blob names</b>.

- app: [single objects](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L418) – Any single object. Every device says that a change is missing until it is back.
- app: [whole bucket](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L394)

<b>A copy of the bucket that is copied back is used as it is</b>, and needs the graph's key.

- app: [whole bucket](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L394)

<b>A device that doesn't hold `K` can't repair.</b>

- app: [never uses a wrong key](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L129)
- Not checked: No repair is asked for.

## [Keys when a graph is first synced, joined or merged](../../docs/storage-sync-next/encryption.md#keys-when-a-graph-is-first-synced-joined-or-merged)

In its local step, `ge sync add` <b>checks the Keychain for existing `<graph id hex>.*` items</b> (verifying each item's derived key id).

- app: [reuses the key](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L324) – One good item is used, whatever else is there.
- app: [keys of one graph](../../Nodal/GraphKit/Tests/SyncServiceTests/KeychainTests.swift#L220) – A graph's keys are read without those of other graphs, and names that aren't a key's are left out.

If none exists, <b>it generates a random 32-byte key `K` and stores its Keychain item</b> (`account = <graph id hex>.<key id hex>`).

- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)
- app: [key item](../../Nodal/GraphKit/Tests/SyncServiceTests/KeychainTests.swift#L187)
- Not checked: Stored identity and size do not establish the random source.

If exactly one valid item already exists for this graph id (for instance because another copy of this local graph was added elsewhere), <b>it reuses that item</b> rather than creating a second key for the same graph id.

- app: [reuses the key](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L324)

If several valid items exist, <b>it takes the one with the smallest key id</b>, so that all devices with the same Keychain choose alike.

- app: [several unused keys](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L336) – Two copies stored a key each and stopped before their local step. Then iCloud Keychain brings both keys to both, and both take the same.
- model: [controls](../../formalization/test_first_sync.py#L238)

<b>If only damaged ones exist, it refuses with `invalid-key-item` and makes no second key.</b>

- app: [refusals](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L281)
- Not checked: The error and database are checked without recounting damaged items.

<b>If storing a new item fails (`key-not-stored`), the step fails and changes nothing.</b>

- app: [refusals](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L281)

<b>Only after the Keychain item is stored (or verified)</b> does the step's transaction switch `mode` to `synced`, record …

- app: [refusals](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L281)
- app: [several unused keys](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L336)

… <b>switch `mode` to `synced`, record `sync_state.key_id`</b> …

- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)

… <b>set `sync_state.first_sync_pending = 1`</b> …

- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)

… <b>set `sync_state.repair = 1`</b>.

- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)

The transaction also <b>gives the database a new random device id</b>, and is flushed.

- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)
- model: [controls](../../formalization/test_first_sync.py#L238)
- Not checked: The id must change but its entropy is not measured.

… <b>and is flushed</b>.

- app: [is flushed](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L264) – The step is on stable storage before anything relies on it, and so is the end of the check.
- Not checked: The test checks fullfsync settings.

While `sync_state.first_sync_pending` is set, the engine makes the first-sync check <b>before any discovery, directory write, status write or upload</b>.

- app: [foreign places](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L502) – Whatever else is there stays, and nothing is sent.
- app: [failed create](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L459) – The create failed, so it lists again before it sends it once more.

<b>List `<prefix>/<graph id hex>/` (one request).</b>

- app: [failed create](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L459)
- Not checked: An empty Azure page with a continuation requires more requests.

If the listing is empty, <b>create `devices/v1/directory` sealed with `K`, with `If-None-Match: *`</b>.

- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)
- model: [one copy goes on and the other can merge](../../formalization/test_first_sync.py#L224)
- Not checked: The model checks conditional creation and the engine test checks key identity.

<b>It lists only this device's id.</b>

- app: [rejoins during the first sync](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1275) – The device has created the directory without having learned so. It finds that out before it takes another id.

<b>If the listing was nonempty or the create met a 412, fetch `devices/v1/directory`.</b>

- app: [foreign places](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L502)
- model: [one copy goes on and the other can merge](../../formalization/test_first_sync.py#L224)

<b>After an ambiguous failure, back off and read it again.</b>

- app: [lost answer](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L416) – The answer to the create is lost, and perhaps the looks after it fail too. Another device joins before the first one looks again, or doesn't.
- Not checked: The delay is asserted after the follow-up reads fail.

If the read after an ambiguous failure finds no directory, <b>start with the prefix listing again before retrying the conditional create</b>.

- app: [failed create](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L459)

An existing directory is this device's own create <b>if it opens under `K` and lists this device's id, alone or among others</b>.

- app: [lost answer](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L416)
- app: [foreign places](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L502)

Once the create is confirmed, <b>clear `first_sync_pending`, in a flushed transaction</b>, since a power loss that brought the flag back could stop the real creator …

- app: [lost answer](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L416)
- app: [is flushed](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L264)

The device then syncs like any other, and <b>its repair sends the log</b>.

- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)

If anything else is there, <b>stop, keep the flag, and record `graph-already-exists` in `last_error`</b>.

- app: [foreign places](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L502)

If a directory is there, <b>the text names `ge sync join --merge`</b>, which accepts a graph that is stopped here (see Rebuilding and recovery: Merging graphs).

- app: [foreign places](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L502)

Otherwise it says that <b>the place in the bucket isn't empty but holds no graph that can be joined</b>.

- app: [foreign places](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L502)

If the directory was sealed with another key, and no device or key code has that key any more, nobody can open what is there: <b>the graph has to be added with another prefix</b>.

- app: [foreign places](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L502)

If the directory is damaged, a join refuses too, so <b>the text says that a syncing device has to repair it first</b>.

- app: [foreign places](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L502)
- Not checked: Only the word indicating damage is asserted.

If it has an unknown format version, <b>the engine stops with `upgrade-needed` instead, and keeps the flag too</b>.

- app: [foreign places](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L502)

<b>If the directory is gone when the engine reads it, the engine lists the place again before another create.</b>

- app: [failed create](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L459)
- Not checked: The model stops after a 412 followed by an absent directory.

<b>The user can go on editing meanwhile, and nothing is uploaded.</b>

- app: [two copies](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L752)
- app: [foreign places](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L502)
- app: [expect stopped, in Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L123) – The engine has stopped, has sent nothing, and an engine that starts again stops too.

<b>The engine checks again whenever it starts.</b>

- app: [foreign places](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L502)

<a name="no-test-13"></a><b>If both then meet the directory, both go on</b>, like any two copies of a synced database (see Copies and device identity).

- app: **no test**
- model: [one copy goes on and the other can merge](../../formalization/test_first_sync.py#L224)
- Not checked: The model includes copying after add but omits physical key storage. The model allows this but doesn't demand it.

`ge sync join <dir> <graph id>`, with or without `--merge`, <b>checks the remote and key before it changes anything</b>:

- app: [refusals](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L374)
- app: [targets](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L222)

<b>If the object is absent, it fails with `graph-not-found`</b> ("nothing exists at this graph id, or its directory is temporarily missing; …

- app: [refusals](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L374)
- app: [targets](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L222)
- Not checked: Only the code is checked.

<b>If the directory fails header checks 1 to 3</b> (bad magic, length, version or kind), it fails with `invalid-directory` ("the …

- app: [refusals](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L374)
- app: [targets](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L222)
- Not checked: Wrong version and kind are not isolated at join.

It reads the 16 bytes at offset 5 of the header, <b>looks up `<graph id hex>.<header key id hex>` in the Keychain, and verifies its derived key id</b>.

- app: [refusals](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L374)

If no such item exists, <b>the command refuses with `key-not-here`</b>: "this device's Keychain has no key for graph `<id>` yet; it arrives through …

- app: [refusals](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L374)
- app: [targets](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L222)
- Not checked: The full iCloud advice is not asserted.

<b>It verifies that the key opens `devices/v1/directory`</b> (otherwise it fails with `invalid-directory`).

- app: [refusals](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L374)

<b>It also checks that the directory names `<graph id>`.</b>

- shared case: [directory of another graph](../../docs/storage-sync-vectors/encryption.json#L1274)
- Not checked: The envelope check is isolated from the join command.

If a key code is given, it is checked before anything changes, <b>also when an unfinished join goes on</b>.

- app: [code for an unfinished join](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L480) – An unfinished join was copied to a device without the key. A code is checked there like that of a new join, and gives it the key.

<b>A code that doesn't fit is refused (`wrong-graph-key`)</b>, and the key of one that fits is stored if the Keychain lacks it.

- app: [key codes](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L435) – A device without the key gets it from its code. A code that doesn't open this graph isn't stored, and no error repeats it.
- app: [targets](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L222)

… <b>the key of one that fits is stored if the Keychain lacks it</b>.

- app: [key codes](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L435)
- app: [code for an unfinished join](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L480)

<b>A join records `sync_state.key_id` when it creates the database.</b>

- app: [reads the history](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L62)

<b>A merge writes the key id into the entry's origin</b>, and the step to the target records it (see Rebuilding and recovery: The place of a graph).

- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L98) – The request is one write, and nothing else has happened then. The step begins with what the file says on stable storage, and ends before the request goes.

… <b>the step to the target records it</b> …

- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)
- Not checked: With the older request in the database.

A merge uploads the source graph's changes from this device's plaintext log, <b>sealed with the target graph's key</b>.

- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)
- Not checked: The target reads the merged log without checking every envelope directly.

<b>The upload never reads the source graph's key or bucket.</b>

- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)
- Not checked: The old bucket is unchanged. That the old key isn't read is unchecked.

<b>Only the look at the old bucket before a synced graph leaves it needs both</b> (see Rebuilding and recovery: Moving a graph).

- app: [out of reach](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L176) – The user can go on without the bucket, and learns what is missing here.
- Not checked: The failed look is checked without tracing later uploads.

<b>The bucket's credential comes in the same way, and then the device joins.</b>

- app: [needs credentials](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphJoinTests.swift#L74)
- app: [joins with nothing typed](../../Nodal/GraphKit/Tests/SyncServiceTests/SharedCredentialTests.swift#L234) – The other device has the key and the credentials from iCloud Keychain.
- app: [joins with nothing typed](../../Nodal/NodalTests/GraphJoiningTests.swift#L105) – The key and the credentials came from iCloud Keychain.
- Not checked: Only with a fake Keychain.

## [Keys on devices](../../docs/storage-sync-next/encryption.md#keys-on-devices)

Each graph key is <b>one generic password item in the data protection keychain</b> (`kSecUseDataProtectionKeychain`):

- app: [key item](../../Nodal/GraphKit/Tests/SyncServiceTests/KeychainTests.swift#L187)

Access group: <b>`YJTZ9H869C.io.github.lehmacdj.graph`</b>, which Nodal (iOS and Mac Catalyst) and `graph-syncd.app` share.

- app: [key item](../../Nodal/GraphKit/Tests/SyncServiceTests/KeychainTests.swift#L187)
- Not checked: The mock checks the query without validating signed entitlements.

Service and account: <b>service `io.github.lehmacdj.graph.key`, account `<graph id hex>.<key id hex>`</b>.

- app: [key item](../../Nodal/GraphKit/Tests/SyncServiceTests/KeychainTests.swift#L187)

Data: <b>the 32 key bytes</b>.

- app: [key item](../../Nodal/GraphKit/Tests/SyncServiceTests/KeychainTests.swift#L187)

Attributes: <b>`kSecAttrSynchronizable` and `kSecAttrAccessibleAfterFirstUnlock`</b> (a synchronizable item cannot be `ThisDeviceOnly`).

- app: [key item](../../Nodal/GraphKit/Tests/SyncServiceTests/KeychainTests.swift#L187)
- Not checked: The mock checks attributes without testing actual delivery or background access.

Because an item's data is a function of its account, <b>two devices never write different data under one account</b>, so iCloud Keychain never has a conflict to resolve—even if two copies race `ge sync add`.

- app: [damaged key item](../../Nodal/GraphKit/Tests/SyncServiceTests/KeychainTests.swift#L240) – A damaged item is given as it is, for the check of whoever takes the key, and isn't replaced: that would happen on every device.
- Not checked: The mock checks refusal to overwrite an inconsistent item.

<b>The bucket's credential is a synchronizable item too</b> (see Commands and configuration).

- app: [credentials item](../../Nodal/GraphKit/Tests/SyncServiceTests/KeychainTests.swift#L127) – The item is the one of commands-and-configuration.md, Credentials.
- app: [item of this device does not count](../../Nodal/GraphKit/Tests/SyncServiceTests/KeychainTests.swift#L168) – An item that stays on this device, as test versions stored it, is another one.

<b>Nothing deletes a key item automatically.</b> Deleting a synchronizable item deletes it on every device.

- app: [key is replaced](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1162)
- Not checked: Through two merges, a retirement and a pause.

<b>Retiring (with or without `--force`), pausing and rejoining all keep the key item.</b>

- app: [key is replaced](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1162)
- Not checked: Not with `--force`, and no rejoin.

<b>Version 1 has no action that deletes a graph's key.</b>

- app: [credentials leave the key](../../Nodal/GraphKit/Tests/SyncServiceTests/KeychainTests.swift#L205) – iCloud Keychain would delete the key on every device, so no call deletes anything.

Engines read them: <b>the app's engine on iOS, and `graph-syncd` on a Mac</b>.

- app: [used with ge](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L895)
- app: [refreshes](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L441) – In the background, the app sends what waits and looks for what others have sent, and ends.
- Not checked: Both take keys from a file or from memory.

<b>The program that makes a key writes it</b>: `graph-syncd` for `ge sync`, or the app.

- app: [enables sync](../../Nodal/NodalTests/SyncSettingsTests.swift#L265)
- app: [adds a local graph](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L174)
- Not checked: The tests observe the key without identifying the writing process.

<b>The Mac app makes a key when it enables sync, but it never runs an engine.</b>

- app: [enables sync](../../Nodal/NodalTests/SyncSettingsTests.swift#L265)
- Not checked: That it runs no engine is not tested.

The apps may read a key to show it, but <b>only after the device owner authenticates</b> (`LAContext`, `deviceOwnerAuthentication`).

- app: [shows the key code only to the owner](../../Nodal/NodalTests/SyncSettingsTests.swift#L869)
- Not checked: The authentication callback is simulated.

<a name="no-test-14"></a><b>The CLI never reads or writes keys.</b>

- **Nothing checks this.**
- Not checked: It is about what the program leaves out. ge has no code for it.

<b>No key is ever written in the clear to `graph.sqlite3`</b>, `config.json`, logs, `sync_state` or the bucket.

- app: [key stays secret](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L389)

<b>No key is ever written in the clear to `graph.sqlite3`, `config.json`</b> …

- app: [key stays secret](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L389)
- Not checked: The database and the bucket, not `config.json`.

… <b>logs, `sync_state` or the bucket</b>.

- app: [key stays secret](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L389)
- app: [keys are not printed](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L339)
- Not checked: Debug output and first-sync files do not cover all logs.

<b>A restored or copied database finds its key in the Keychain</b> if iCloud Keychain or an encrypted device backup brought it.

- app: [key comes later](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1074)
- Not checked: The test restores simulated key storage without restoring a database backup.

<b>Otherwise its engine reports `key needed`.</b>

- app: [lacks the key](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L701)

A graph key is shown as <b>`gk1-` followed by 55 characters in groups of 5 separated by hyphens</b>.

- shared case: [key codes](../../docs/storage-sync-vectors/encryption.json#L2306)

They are the <b>Crockford base32 encoding</b> (alphabet `0123456789abcdefghjkmnpqrstvwxyz`) of the 32 key bytes followed by …

- shared case: [key codes](../../docs/storage-sync-vectors/encryption.json#L2306)

… <b>the first 2 bytes of their SHA-256 hash</b>.

- shared case: [key codes](../../docs/storage-sync-vectors/encryption.json#L2306)
- shared case: [wrong check character](../../docs/storage-sync-vectors/encryption.json#L2381)

The bytes are read as one bit string, <b>most significant bit first</b>, and each character takes the next 5 bits.

- shared case: [key codes](../../docs/storage-sync-vectors/encryption.json#L2306)

The 34 bytes are 272 bits and 55 characters hold 275, so <b>the last character's three low bits are zero</b>.

- shared case: [spare bits not zero](../../docs/storage-sync-vectors/encryption.json#L2385)

A reader first <b>drops every hyphen (`-`) and every character with the Unicode property White\_Space</b>, wherever they are, the prefix included.

- shared case: [hyphens in the prefix](../../docs/storage-sync-vectors/encryption.json#L2371)
- shared case: [no break spaces](../../docs/storage-sync-vectors/encryption.json#L2359)
- shared case: [next lines](../../docs/storage-sync-vectors/encryption.json#L2367)
- shared case: [line separators](../../docs/storage-sync-vectors/encryption.json#L2363)
- Not checked: Not every Unicode whitespace or non-ASCII dash is exercised.

It <b>accepts the ASCII letters in either case, and no other character that a case conversion would turn into one of them</b>, such as the Kelvin sign.

- shared case: [upper case](../../docs/storage-sync-vectors/encryption.json#L2311)
- shared case: [kelvin sign](../../docs/storage-sync-vectors/encryption.json#L2409)

It then <b>maps `i` and `l` to `1` and `o` to `0`</b>.

- shared case: [o and i](../../docs/storage-sync-vectors/encryption.json#L2323)
- shared case: [o and l](../../docs/storage-sync-vectors/encryption.json#L2327)

It <b>refuses a code with another character</b>, with another number of characters, with a wrong check or with spare bits that …

- shared case: [letter outside alphabet](../../docs/storage-sync-vectors/encryption.json#L2397)
- shared case: [underscores](../../docs/storage-sync-vectors/encryption.json#L2401)
- shared case: [file separators](../../docs/storage-sync-vectors/encryption.json#L2413)
- shared case: [digit not ascii](../../docs/storage-sync-vectors/encryption.json#L2405)

… <b>with another number of characters</b> …

- app: [what is wrong with a key code](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L313) – What is wrong, without a word of the code: the message is the same for another one.
- shared case: [too short](../../docs/storage-sync-vectors/encryption.json#L540)
- shared case: [too long](../../docs/storage-sync-vectors/encryption.json#L2393)

… <b>with a wrong check</b> …

- shared case: [wrong key character](../../docs/storage-sync-vectors/encryption.json#L2377)
- shared case: [wrong check character](../../docs/storage-sync-vectors/encryption.json#L2381)

… <b>with spare bits that are not zero (`invalid-key-code`)</b>.

- shared case: [spare bits not zero](../../docs/storage-sync-vectors/encryption.json#L2385)
- Not checked: The specific message for spare bits is not asserted.

<b>The prefix `gk1` is required, and is read with the same mapping.</b>

- shared case: [prefix missing](../../docs/storage-sync-vectors/encryption.json#L2417)
- shared case: [prefix gk2](../../docs/storage-sync-vectors/encryption.json#L2421)
- shared case: [prefix gki](../../docs/storage-sync-vectors/encryption.json#L2331)
- shared case: [prefix gkl upper case](../../docs/storage-sync-vectors/encryption.json#L2339)

In version 1 <b>the app shows the code</b>, so that the owner can keep a copy outside iCloud, and takes one when it joins …

- app: [enables sync](../../Nodal/NodalTests/SyncSettingsTests.swift#L265)
- app: [shows the key code only to the owner](../../Nodal/NodalTests/SyncSettingsTests.swift#L869)

… <b>takes one when it joins a graph whose key isn't on the device</b>.

- app: [joins by the key code](../../Nodal/NodalTests/GraphJoiningTests.swift#L55)

<b>The sync settings of a graph here that lacks its key (`key needed`) take one too, and store it.</b>

- app: [takes the key code](../../Nodal/NodalTests/SyncSettingsTests.swift#L919)

<b>The field uses the system's own secure text entry</b>, like that of a password: what is entered can't be seen, other programs can't …

- app: [secrets are entered in secure fields](../../Nodal/NodalTests/SyncSettingsTests.swift#L1035) – Each field that takes a secret is the system's for passwords, and is empty after the app was in the background.
- Not checked: The UI test checks secure entry without probing accessibility or Mac event input.

<a name="no-test-15"></a><b>`ge` never takes a code.</b>

- **Nothing checks this.**
- Not checked: ge hands all of ge sync to the service, which asks for the code itself.

A device given a code and a graph id computes the key id from `(K, G)` and <b>checks that it matches and opens `devices/v1/directory`</b> (`wrong-graph-key` otherwise).

- app: [key codes](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L435)
- Not checked: No correct code is paired with a damaged directory body in this test.

<b>It also checks that the directory names that graph id.</b>

- shared case: [directory of another graph](../../docs/storage-sync-vectors/encryption.json#L1274)

For a graph that is here already, <b>the key id must equal the recorded `sync_state.key_id`, and the bucket isn't asked</b>.

- app: [takes the key code of a graph that is here](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphActionsTests.swift#L231) – Without the bucket, since the database says which key it is.

<b>Only if no key id is recorded, the check with the directory applies.</b>

- app: [takes the key code without a recorded key](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphActionsTests.swift#L266) – Then only the bucket says which one it is.

When the app enables sync for a graph, <b>it offers once to show the key code</b> so that the owner can save it outside iCloud.

- app: [enables sync](../../Nodal/NodalTests/SyncSettingsTests.swift#L265)

<b>The owner can skip this, and the code stays available in settings.</b>

- app: [takes the key code](../../Nodal/NodalTests/SyncSettingsTests.swift#L919)
- Not checked: Later availability is checked without skipping the prompt.

<b>The prompt says what losing every copy of the key costs</b>: the history survives on the devices, but the content of every blob that no device holds is lost.

- app: [says what is lost with the key](../../Nodal/NodalTests/SyncSettingsTests.swift#L895) – All that is lost with the key: files, and changes too.

The CLI never sees a key, so <b>`ge sync add` cannot show the code. It says instead that the app can.</b>

- ge: [adds a local graph](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L174)
- app: **no test**

`ge sync status` and the sync page <b>show, for each graph, its key id</b> and whether the key is needed.

- ge: **no test**
- app: [enables sync](../../Nodal/NodalTests/SyncSettingsTests.swift#L265)
- Not checked: The settings model is checked without the rendered id.

… <b>whether the key is needed</b>.

- ge: [key comes later](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1074)
- app: [takes the key code](../../Nodal/NodalTests/SyncSettingsTests.swift#L919)

## [A lost or stolen device](../../docs/storage-sync-next/encryption.md#a-lost-or-stolen-device)

<b>Revoke the bucket credential at the provider.</b>

- app: [infra/test](../../infra/test)
- Not checked: The script checks provider operations without enforcing recovery order.

On Azure, <b>also end the leases that it may have left</b>, which would lock objects for the other devices (`infra/buckets azure unlock`).

- app: [infra/test](../../infra/test)

<a name="no-test-16"></a><b>Take it out of iCloud Keychain.</b>

- **Nothing checks this.**
- Not checked: Nothing to run: it is a step of the user.

<b>Retire its device id</b> (`ge sync retire <dir> <device>`, or the sync page).

- app: [retires another](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L196) – Only element 7 changes, also in a status with elements that nobody knows yet.

<b>Replace the graph's key by moving to a new graph</b> (since version 1 has no in-place rotation).

- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)
- Not checked: The merge test does not simulate compromise or check the recovery sequence.

Choose a Mac that will do the merge, and <b>turn on `ge sync all-files` there</b>.

- ge: **no test**
- app: [key is replaced](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1162)

<b>Let every other remaining device finish uploading, then pause each of them</b> (`ge sync pause`) and stop editing on it.

- ge: **no test**
- app: [key is replaced](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1162)

Let that Mac go on syncing until it has read everything and <b>holds every file, replaced versions included, before the merge</b>, because after the merge its database reads only the new graph.

- ge: **no test**
- app: [brings everything](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L75) – It sends what this device has, reads what others have sent, and gets every file, also those of replaced versions.
- app: [key is replaced](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1162)

<b>Create a new empty synced graph `G_new` in a temporary directory</b> (which generates a fresh key `K_new`) and run `ge sync join --merge <old dir> <G_new>` on that Mac.

- ge: **no test**
- app: [key is replaced](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1162)

On each other remaining device, <b>resume its old graph (`ge sync resume`), and merge it into `G_new` in the same way right afterwards</b>.

- ge: **no test**
- app: [key is replaced](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1162)

<b>It sends only what `G_new` lacks</b>, such as an edit made after step 1 or a file that only this device has.

- app: [backup from before](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L146) – The source is restored from a backup, in its old place, whose entry names the target. An edit that is only in the backup would never reach the graph that its device has joined.
- Not checked: Nothing is lost in the test, but it counts no requests.

<b>Before it merges, it looks at the old bucket once more</b>, and sends an edit made after step 1 there too, under the old key.

- app: [brings everything](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L75)

<b>Retire the temporary seed device in `G_new` and remove its directory</b>, so that the list of devices doesn't go on showing it.

- ge: **no test**
- app: [key is replaced](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1162)
- Not checked: Its directory stays.

Delete `<prefix>/<old graph id hex>/` (or the old bucket only if `G_new` uses a different bucket) <b>only once every remaining device has merged the old graph</b>, and `ge sync status` shows on each of them that the merge, its repair and its uploads are done.

- ge: **no test**
- app: [key is replaced](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1162)
- Not checked: The test keeps to the order. Nothing warns who doesn't.

… <b>its repair and its uploads are done</b>.

- ge: **no test**
- app: [key is replaced](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1162)
- Not checked: The test looks into the database, not at `ge sync status`.

<a name="no-test-17"></a>Then <b>first join the old graph anew in a temporary directory</b> (`ge sync join`), turn on `ge sync all-files` there, wait until it has read …

- **Nothing checks this.**
- Not checked: Nothing to run: it is a step of the user.

From then on, <b>merge a backup or a copy of the old graph into `G_new`</b>.

- ge: **no test**
- app: [stops anywhere](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L342) – After a stop at every request, transaction and write of the entry, the user resumes the graph, and merges it again if it is where it was.
- Not checked: A copy, not a backup.

<b>One that is put back in its old place doesn't sync</b>, since the entry there names `G_new`, and the message names the merge.

- app: [older backup afterwards](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L535) – Once the graph has gone, a backup from before that doesn't follow by itself. Its edits wait, and come along if the user asks for the same again.

<a name="no-test-18"></a>So <b>don't run the `ge sync add` that `ge backup` printed for it</b>: that would make the old prefix again, under the old key.

- **Nothing checks this.**
- Not checked: Nothing to run: it is a step of the user.

## [Lost keys](../../docs/storage-sync-next/encryption.md#lost-keys)

<b>Until then its engine reports `key needed`, and its edits wait in the database.</b>

- app: [key comes later](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1074)

<a name="no-test-19"></a>Then recover into a new graph: <b>pause the old graph on every other device, and leave it paused until its turn</b>; on a Mac, create a new empty synced graph `G_new` in a temporary directory …

- **Nothing checks this.**
- Not checked: Nothing to run: it is a step of the user.

… <b>on a Mac, create a new empty synced graph `G_new`</b> …

- ge: **no test**
- app: [key is replaced](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1162)

… <b>upload the whole history and every locally held blob into `G_new`</b> …

- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)
- Not checked: No merge in this test loses all source keys.

… <b>merge the old graph of every other device and of every backup that may hold more</b> …

- ge: **no test**
- app: [key is replaced](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1162)
- Not checked: The test still has the old key.

… <b>resuming it just before</b> …

- ge: **no test**
- app: [key is replaced](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1162)

… <b>retire and remove the temporary seed device</b>.

- ge: **no test**
- app: [key is replaced](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1162)

<b>Nothing old is deleted before all of them have merged and finished their repair.</b>

- ge: **no test**
- app: [key is replaced](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1162)
- Not checked: The test still has the old key.

<a name="no-test-20"></a><b>The app's setup screen says so.</b>

- **Nothing checks this.**
- Not checked: No test reads this text of the screen.

<a name="no-test-21"></a><b>If a saved key code might still exist, keep `<prefix>/<old graph id hex>/`</b>, because entering that code in the app makes the old blobs readable again; …

- **Nothing checks this.**
- Not checked: Nothing to run: it is a step of the user.

… <b>otherwise delete `<prefix>/<old graph id hex>/` once every remaining device has merged the old graph and its repair and uploads are done</b>.

- ge: **no test**
- app: [key is replaced](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1162)

## [What encryption protects against](../../docs/storage-sync-next/encryption.md#what-encryption-protects-against)

Without the graph's key, <b>nobody can learn a label, node id, edge, data content, blob content hash, change id or device name from the bucket</b>.

- app: [used with ge](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L895)
- Not checked: Not for change ids.

<b>Nobody can forge, alter, truncate or splice an object</b>, or move it to another name or graph, without every reader rejecting it.

- app: [every byte counts](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L150) – A changed byte anywhere is refused, and so is a cut anywhere.
- shared case: [flipped tag](../../docs/storage-sync-vectors/encryption.json#L741)
- shared case: [cut at chunk boundary](../../docs/storage-sync-vectors/encryption.json#L894)
- shared case: [swapped chunks](../../docs/storage-sync-vectors/encryption.json#L855)
- Not checked: The checks cover specific corruptions without proving authenticity.

… <b>move it to another name or graph</b> …

- app: [segments](../../Nodal/GraphKit/Tests/GraphSyncTests/SwappedObjectsTests.swift#L84)
- app: [segment of another graph](../../Nodal/GraphKit/Tests/GraphSyncTests/SwappedObjectsTests.swift#L93) – In the place of the same segment of this graph, and under its own name.
- app: [statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/SwappedObjectsTests.swift#L115)
- app: [status of another graph](../../Nodal/GraphKit/Tests/GraphSyncTests/SwappedObjectsTests.swift#L124)
- app: [directory of another graph](../../Nodal/GraphKit/Tests/GraphSyncTests/SwappedObjectsTests.swift#L136) – A graph has only one directory, so it can only be another graph's. That isn't junk: the engine stops, and leaves it there.
- app: [blobs](../../Nodal/GraphKit/Tests/GraphSyncTests/SwappedObjectsTests.swift#L167)
- app: [blob of another graph](../../Nodal/GraphKit/Tests/GraphSyncTests/SwappedObjectsTests.swift#L174)
- shared case: [moved blob](../../docs/storage-sync-vectors/encryption.json#L1093)
- shared case: [moved segment to another device](../../docs/storage-sync-vectors/encryption.json#L1178)
- shared case: [moved status](../../docs/storage-sync-vectors/encryption.json#L1202)
- shared case: [another graph](../../docs/storage-sync-vectors/encryption.json#L681) – Sealed for another graph id with the same key, which gives another key id.
- shared case: [directory of another graph](../../docs/storage-sync-vectors/encryption.json#L1274)

Names are keyed for each graph, so <b>the same file in two graphs has unrelated names</b>.

- app: [names differ between graphs](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L288) – So that nobody sees that two graphs hold the same file. The others have another key or another id.

<b>delete or corrupt `devices/v1/directory`, which blocks new joins</b> until an existing syncing engine repairs it;

- app: [refusals](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L374)

plant an object under an empty `<prefix>/<graph id hex>/`, which <b>stops a local graph's first sync</b> (`ge sync add`) until it is deleted;

- app: [foreign places](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L502)

put <b>junk under any name, which costs readers a second fetch and a notice</b>.

- app: [segments that cannot be used](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L318)
- Not checked: The tests distinguish malformed names, which are never fetched.

<b>No device counts positions by names alone</b> (see Discovery and upload: Upload).

- app: [planted position](../../Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift#L290) – Somebody without the key deletes the status, and plants a name with the last position that there is. It doesn't count.

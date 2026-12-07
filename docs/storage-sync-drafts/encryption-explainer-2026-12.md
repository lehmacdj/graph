# Encryption, names and rotation: an explainer and the questions of 2026-12

This note explains how the specification encrypts and names objects and how it replaces a graph's key, and then asks the owner whether two simpler designs should replace parts of it (no rotation in version 1, and all key state in iCloud Keychain), together with the open questions `blob-names`, `random-or-deterministic-sealing` and `rotation-confirmation`. The specification ([storage-sync-next.md](../storage-sync-next.md)) states the rules; where this note differs from it, the specification wins. It replaces the [rotation explainer](encryption-rotation-explainer.md) and [encryption-v2](encryption-v2.md) Part 10 as the background for these questions.

Citations such as `encryption.md:50` are file and line in `docs/storage-sync-next/`; `encryption-v2.md` and `oplog-opus.md` are in `docs/storage-sync-drafts/`, and `decisions:285` is a line of `docs/storage-sync-decisions.md`. Code paths are relative to the repository. An agent wrote this note on 2026-12-06; a second agent checked its sources and its findings were fixed. The owner's additions of 2026-12-07 (Every derivation, Where keys and records live, the two simpler designs) were checked by two reviewers, and their findings are fixed or answered under "Review responses". A verification pass on 414db504 found three more problems (a stop with no way out, question 2's premise, the order of a move), and a final check found two checks missing from question 2's comparison. All three review passes are done, and their fixes are applied. The sections "What encryption guards against" and "How several keys share one bucket", added later on 2026-12-07 at the owner's request, have not been reviewed by a second agent.

## Part 1: Explainer

### What encryption guards against

Encryption earns its rules only against someone who gets the bucket's bytes without a key. This section names each adversary the design considers, what they get, and which measure stops them; Part 2's questions are judged against it. The specification's version is "What encryption protects against" (encryption.md:285-324).

**What is protected.** The graph's content: labels, node ids, edges, data and blob content. Part of its metadata: device names, version vectors, heads, blob hashes. The integrity of every object: nobody without a key can forge, alter, truncate or move one (encryption.md:293). Not availability: anyone with a credential can delete (encryption.md:310).

**The adversaries.**

1. **The provider, or anyone who gets a copy of the bucket:** a breach at Cloudflare, a legal demand, a backup of the bucket, an old remote left behind after a move. They read every stored byte, forever, including objects compaction deleted (encryption.md:289). Encryption is the only defense against them, and the main reason to encrypt at all: without a key they get only the metadata under "Who can learn what".
2. **Someone with a bucket credential but no key,** such as a token leaked from a Mac's backup. All that (1) gets, plus writing and deleting. Encryption stops forgery. It can't stop deletion, putting back an older status or directory, junk under any name, a false `key needed`, or stopping engines by deleting the newest key record (encryption.md:317-322). The fix is revoking the token; each device has its own (commands-and-configuration.md:142).
3. **A lost or stolen device,** unlocked or with its passcode. It holds every key, its own credential, the graph in plaintext, and on a Mac the full log (encryption.md:291). Encryption protects nothing on the device. Revoking its credential ends its bucket access at once, and removing it from the Apple account stops iCloud Keychain delivering new keys to it (encryption.md:270-271). What remains is the keys it already holds.
4. **A leaked key code,** from a breached password manager or a found printout. The key and nothing else.
5. **Apple, or whoever takes over the owner's Apple account.** Trusted, not defended: the keys live in iCloud Keychain and in encrypted device backups (encryption.md:324). Whoever reads the owner's Keychain reads every graph. No option in Part 2 changes this.
6. **The owner's own devices.** Trusted: any key holder can write as any device id, and per-device signatures are left for later (encryption.md:309).

**The combination that rotation is for.** (3) and (4) alone read nothing in the bucket: the device's credential is revoked, and a code is only a key. They matter only joined with (1) or (2): an old key plus a copy of the bucket obtained later by another route. Against that combination:

| Measure | Protects | Doesn't protect |
|---|---|---|
| revoking the credential | everything, as long as the key holder has no other route to the bucket | anything, once they get a copy another way |
| rotation, question 1 (a) | objects sealed after the other devices switch to the new key | everything sealed before; blobs first uploaded before, even when reused later; whether a guessable file was stored later, under a shared name key (question 4) |
| a move to a new remote under a new key, question 1 (b) | everything in the new remote, history included, once the old remote is deleted | the old remote until it is deleted, and any copy of it already taken |

Neither protects what is on the device or what was already copied. Question 1 therefore comes down to how likely (3) or (4) is to meet (1) or (2) later, and how quickly after a theft the owner wants future writes out of the old key's reach: one tap, or a move.

**Which question bears on which adversary.**

- Question 1: only (3) or (4) joined with (1) or (2), as above.
- Question 2: none. The keys are in iCloud Keychain under both answers, so trust in Apple is the same. A key record is sealed with the key it describes, so (1) learns only its key id, which every header shows anyway. Under records, (2) can stop engines by deleting them (encryption.md:165), but (2) can already delete everything.
- Question 3: none.
- Question 4: against (1), keyed names show when a change reuses a stored blob, and which one (encryption.md:300); random ids hide that. Against (3) or (4) with a later copy, a name key shared across rotations confirms whether a guessable file was stored (encryption.md:313).
- Question 5: against (1), content salts make a rewrite of unchanged content visible as equal bytes. Against (3) or (4) with a later copy, content salts let them confirm guesses of a status (first edge case of question 5).

### How an object is encrypted

**The graph key.** Each graph has a graph key: 32 random bytes, made on one device and carried to the others by iCloud Keychain, never seen by the provider (encryption.md:19, 239-244). A graph starts with one key and gains one at every rotation and at every restore that starts a key (encryption.md:21).

**Derived keys.** From a graph key and the graph id come its **key id**, which names the key everywhere and reveals nothing about it, its **encryption key** `E`, and, for a first key, its **name key** `N`; a key made later carries `N` in its record (encryption.md:23-40). Every derivation is tabled below.

**The envelope.** Every object in the bucket is an envelope (encryption.md:57-71). A 53-byte header holds the magic `gso`, the envelope version 1, the kind, the key id and a 32-byte salt. The object key is `hmac(E, kind ‖ salt)`. The content is preceded by its 8-byte length, padded with Padmé, and cut into chunks of 64 KiB, a size the owner made permanent (decisions:285). Each chunk is sealed with ChaCha20-Poly1305 under the object key, with the chunk index and a last-chunk flag as the nonce and the header as associated data. A 3,000,000-byte photo is stored as 46 chunks in 3,015,445 bytes.

**Salts.** In the text every write draws a fresh random salt, so sealing the same content twice gives different bytes (encryption.md:50-53; open `random-or-deterministic-sealing`).

**Opening.** A reader checks the magic, version, kind and key id, opens every chunk, checks the padding, and finally checks the name against the opened content (encryption.md:77-84). It never tries keys: the header names the one to use (encryption.md:88). If the reader lacks that key but a key record with that id is listed, the object **needs a key**: it is not used, not counted invalid, and read again when the reader's keys change (encryption.md:82, 90-99).

### Every derivation

`hkdf` is HKDF-SHA256 and `hmac` is HMAC-SHA256 (encryption.md:9, 15). Every `info` string starts with `io.github.lehmacdj.graph v1` (abbreviated `v1` below). The derivations are permanent and open (`envelope-and-derivations`, `cipher-and-kdf`).

| Value | Computed as | Random or computed | Source |
|---|---|---|---|
| graph id `G` | 16 bytes | random, once per graph | identifiers-and-clocks.md:35; open `graph-id-size` |
| graph key `K` | 32 bytes | random, once per key | encryption.md:19 |
| key id | `hkdf(K, G, "v1 key id", 16)` | computed | encryption.md:25 |
| encryption key `E` | `hkdf(K, G, "v1 object encryption", 32)` | computed | encryption.md:26 |
| name key `N` of a first key | `hkdf(K₁, G, "v1 object names", 32)` | computed | encryption.md:38 |
| name key of a later key | copied from the maker's current key; derived as for a first key when the maker has no current key (a restore holding no key, or a rotated-out device) | carried or computed | encryption.md:39-40, 184; open `blob-names` |
| salt | 32 bytes, for every write of every kind | random | encryption.md:50; open `random-or-deterministic-sealing` |
| object key | `hmac(E, kind ‖ salt)` | computed | encryption.md:67 |
| nonce of chunk `i` | `i` as 11 bytes, then `1` for the last chunk, `0` otherwise | computed | encryption.md:70 |
| content hash `H` of a blob | BLAKE3 of the content, 32 bytes | computed | blobs.md:3 |
| content tag | `hmac(N, kind ‖ plaintext)` | computed | encryption.md:32 |
| blob tag | `hmac(N, 2 ‖ H)` | computed | encryption.md:33 |
| vv tag | `hmac(N, 9 ‖ V)` | computed | encryption.md:34 |
| key code check | first 2 bytes of SHA-256 of `K` | computed | encryption.md:256; open `key-code-format` |

So every kind is sealed the same way, and kinds differ only in their name and in which key seals them:

| Kind | Sealed with | Salt | Name from |
|---|---|---|---|
| 1 segment | writer's or compactor's current key | random | content tag (first 16 bytes) |
| 2 blob | current key of the first uploader | random | blob tag |
| 3 key record | the key it describes | random | key id |
| 4 supersession record | the old key | random | old and new key ids |
| 5 status, 6 directory | writer's current key | random | device id, or role |
| 7 manifest, 8 part | builder's current key | random | vv tag and content tag |

Sources: encryption.md:50, 117, 145, 168, 173; compaction-and-snapshots.md:17; object-storage.md:11-20.

### Where keys and records live

| What | Where | Format | Sealed with |
|---|---|---|---|
| graph key | iCloud Keychain: one generic password per key, access group `YJTZ9H869C.io.github.lehmacdj.graph`, service `io.github.lehmacdj.graph.key`, account `<graph id hex>.<key id hex>`, synchronizable, after first unlock | the 32 key bytes | Apple's end-to-end encryption |
| key record | bucket, `keys/v1/<key id hex>.key` | `[1, graph id, key id, N, [[older id, older key]…], [lost id…]]` | the key it describes |
| supersession record | bucket, `keys/v1/<old id hex>.next-<new id hex>` | `[1, graph id, old id, new id]` | the old key |
| key being started | local database, `sync_state.key_pending` | key id in hex | none: not secret |
| key last written with | local database, `sync_state` (name unassigned) | key id | none; open `newest-key-record-gone` |

Sources: encryption.md:117-126, 145, 239-246; local-database.md:199, 202. No key is ever written to `graph.sqlite3`, `config.json`, logs, a log export or the bucket in the clear, and the CLI never reads or writes keys (encryption.md:254). The bucket credential is a separate, device-only Keychain item (encryption.md:246).

What a device reads, and when:

- **At start,** before its own-remote check, first discovery and first upload: its Keychain items for the graph and the `keys/v1/` listing; it opens the record of each item it holds and every supersession record from a held key, works out the keys it can read with and its current key, and checks that the key it last wrote with is still recorded (encryption.md:155-171).
- **At every format check,** and whenever an object names a key id it can't read with: the same again (encryption.md:158-159). While it lacks a key it needs, it also rereads its Keychain at every discovery and when the app comes to the foreground (encryption.md:161).
- **On joining:** `keys/v1/` must list a record (`graph-not-found`), and a held key must open one (`key-not-here`), before anything changes (encryption.md:228-231).
- **At a rotation, on the device that rotates:** it stores the new item, records `key_pending`, writes the key record, then one supersession record from each held key the record lists as older, then clears `key_pending` (encryption.md:177-186). **On the others:** they find the keys again when they meet the new key (encryption.md:194).

### How objects are named

| Object | Name | Source |
|---|---|---|
| segment | `ops/v1/<device>/<seq end>-<seq start>-<tag prefix>.seg`, the prefix being the first 16 bytes of the content tag `hmac(N, 1 ‖ plaintext)` | object-storage.md:13, 23; encryption.md:32 |
| blob | `blobs/v1/<blob tag>`, the tag being `hmac(N, 2 ‖ H)`, with `H` the BLAKE3 hash | object-storage.md:14; encryption.md:33 |
| snapshot | a directory named by the total and the first 16 bytes of the vv tag `hmac(N, 9 ‖ V)`, files by their content tag prefix | object-storage.md:19-20; encryption.md:34; compaction-and-snapshots.md:139 |
| key record | `keys/v1/<key id>.key` | object-storage.md:15 |
| supersession record | `keys/v1/<old key id>.next-<new key id>` | object-storage.md:16 |
| status, directory | by role: `devices/v1/<device>`, `devices/v1/directory` | object-storage.md:17-18 |

A content-named object's name never holds two different plaintexts, although the bytes under it may differ (object-storage.md:31-34). Statuses and the directory are overwritten in place, always with a conditional write (object-storage.md:35, 72). A blob's tag depends on the content only through `H`, so a device computes the name from the set-data alone, and it is keyed so that the provider cannot test whether it holds a file it can guess (encryption.md:33). The prototype today names blobs by their raw hash (`Nodal/GraphKit/Sources/GraphSync/Segment.swift:186`); neither implementation has any encryption code yet.

### What a rotation does

Say the owner's iPhone is stolen and the graph's only key is `K1`. The owner revokes the iPhone's token, removes it from the Apple account, rotates from the Mac, and retires the iPhone's id (encryption.md:268-273). The Mac's rotation runs as a recovery does (encryption.md:192):

1. It generates `K2`, stores its Keychain item, and only then records `key_pending`; if the item can't be stored, nothing changes (encryption.md:177).
2. It writes `K2`'s key record, sealed with `K2`, listing `K1` as an older key and carrying the inherited `N` (encryption.md:181-184), with `If-None-Match: *`; records are never replaced (encryption.md:151).
3. It writes the supersession record `K1.next-K2`, sealed with `K1` (encryption.md:185).
4. It clears `key_pending` and seals everything after with `K2` (encryption.md:168, 186).

The iPad keeps writing with `K1` until its next start or format check, or until it fetches an object sealed with `K2` (encryption.md:194). It then finds its keys (encryption.md:155-171): `K1` is superseded, so its current key is `K2` if iCloud Keychain has delivered it. Otherwise it is **rotated out**: it stops uploading, writing its status and compacting, its edits wait, and it applies others' changes only through the heads it last read (encryption.md:169-171; compaction-and-snapshots.md:39; decisions:292).

What the iPad sealed with `K1` meanwhile stays valid (encryption.md:196; decisions:293). Nothing is re-encrypted on purpose: old segments stay under `K1`, merges seal with the compactor's current key, and blobs keep the key that first sealed them (encryption.md:198; decisions:294). Names don't change, so a reused blob isn't uploaded again. Key items are never deleted automatically, since deleting a synchronizable item deletes it everywhere (encryption.md:250; `SecItem.h`).

**Two rotations at once** (encryption.md:201). The Mac makes `K2` and the iPad `K3` in the same minute. Each writes with its own key, objects sealed with the key a device lacks wait, and once each device holds both, all take the larger key id. If one record was written after the other was listed, the later key wins instead (Problems found, 1). A code of `K3` doesn't open `K2`'s objects until a later rotation replaces both (encryption.md:260).

### How several keys share one bucket

This is the scheme under rotation, question 1 (a). It is neither one credential per key nor several keys sealing each object, and nothing is stored twice:

- **Credentials and keys are separate.** A credential belongs to a device and grants access only; nothing is encrypted for it (commands-and-configuration.md:142). Every device's credential reads and writes every object, whichever key sealed it.
- **Each object is sealed once, under one key,** and its header names that key's id (encryption.md:64). No per-object key is wrapped for several graph keys. After a rotation from `K1` to `K2`, new objects are sealed with `K2`; stored ones stay under `K1` and are never re-encrypted or copied (encryption.md:192, 198). A year after the iPhone's theft, the bucket holds the segments up to the rotation under `K1`, later ones under `K2`, and the March photo under `K1` for good, even after a change reuses it.
- **Devices hold every key,** each as its own Keychain item, and open an object with the key its header names (encryption.md:88).
- **The newest key leads to the older ones.** `K2`'s record, sealed with `K2`, carries `K1`'s bytes in its older keys (encryption.md:125), so a device or key code holding only `K2` reads the history too.
- **Names don't depend on the sealing key.** The name key is carried down the chain, so the March photo keeps its name and isn't uploaded again (question 4).

So an object is readable by holders of the key that sealed it or of any later key in its chain. Under question 1 (b) a remote has one key and none of this applies; the only time data is written twice is a move, which uploads everything again under a new key into a new remote, after which the old remote is deleted.

### Deterministic names and deterministic bytes

**Deterministic names**: equal plaintext gives equal names. **Deterministic bytes**: equal plaintext gives equal ciphertext. The text has the first, not the second. It relies on deterministic names to find a blob from a set-data's hash alone (encryption.md:33; blobs.md:93); to skip uploading a blob already present, found with `HEAD` (blobs.md:3; discovery-and-upload.md:73; `Nodal/GraphKit/Sources/GraphSync/SyncEngine.swift:976-982`), so `mg` uploads nothing (commands-that-rearrange-facts.md:71); for blob repair and gc (blobs.md:44, 106); for retried uploads that write the same names (discovery-and-upload.md:69; copies-and-device-identity.md:63, 67); and for compactors and snapshot builders that meet on one name (compaction-and-snapshots.md:41, 56, 143). Restores compare operations, not names or bytes (rebuilding-and-recovery.md:61, 63). Nothing relies on equal bytes: different bytes under one name are already allowed (object-storage.md:34), and ranged fetches carry `If-Match` (encryption.md:111).

### Who can learn what

**The provider,** or anyone with a copy of the bucket, sees the graph and device ids, each segment's seq range and upload time, snapshot totals, when statuses change, sizes rounded up by Padmé, access patterns, which stored blob an upload reused, and the key id in every header (encryption.md:295-301). It learns no labels, node ids, content, blob hashes, device names or version vectors, and can't forge an object, but it can delete (encryption.md:293).

**A holder of a replaced key** with a later copy of the bucket reads everything sealed with `K1`, including blobs first uploaded before the rotation (encryption.md:315). Holding the name key, they can check whether and when a file they can guess was uploaded, after the rotation too (encryption.md:313), but not guess statuses, which carry no keyed hash under random salts (encryption.md:53). Both points depend on open questions.

**A stranger** without a key learns nothing unless they get the bucket's contents. With a credential, they can delete objects, put back an older status, put junk anywhere, raise a false `key needed`, and stop engines by deleting key records (encryption.md:317-322, 165).

### Rotation compared with moving to a new key

**What rotation adds to revoking a credential.** Revoking a lost device's token stops it at once from reading, writing and deleting (encryption.md:270). Rotation adds one thing: what is written afterwards stays unreadable to someone who holds the old key and later gets the bucket's contents another way (encryption.md:275), through a breach at the provider, another leaked credential, or a copy kept as a backup (rebuilding-and-recovery.md:83). A key code leaked from a password manager is the same case. Rotation protects nothing uploaded before it, and nothing on the lost device (encryption.md:275, 308).

**Moving instead.** Without rotation, the lost-device steps are: revoke the token, remove the device from the Apple account, retire its id (encryption.md:270-273). To put future writes out of the old key's reach too, the owner moves the graph (rebuilding-and-recovery.md:85-91): pause the other devices (rebuilding-and-recovery.md:87; a paused engine neither uploads nor downloads, retiring-pausing-and-rejoining.md:63), bring the restoring Mac up to date with the old remote, restore into an empty bucket or prefix under a new key, change each device's entry, and later delete the old remote. As the text is written, a restore into an empty remote already starts a new key, because none of its Keychain items has a record there; its record then lists the old keys as older keys (encryption.md:182, 208). Under one key per remote, that restore would list none.

A move has costs a rotation doesn't:

- It uploads the log again (about 24 MB on the owner's graph: encryption-v2.md:431) and every blob the restoring device holds (blobs.md:40). Blobs no device holds are lost unless fetched first. `pin_all` fetches only the blobs of versions that arrive (blobs.md:89), so a Mac that joined from a snapshot lacks older versions' blobs. The `pictures` graph has 49.4 GB of data files (oplog-opus.md:430, not measured again).
- An iPhone that doesn't keep the full log deletes operations once they are announced (local-database.md:40). Its announced operations reach the new remote only through the Mac, so it must be paused before the Mac catches up; anything it announces after the Mac's last fetch is otherwise lost to the new remote, and the iPhone goes on under a new id (rebuilding-and-recovery.md:91).
- Every device's entry changes by hand, and the bookkeeping for a changed remote is still open (`remote-change-bookkeeping`, rebuilding-and-recovery.md:93).

It also gains something: everything in the new remote is sealed under the new key and named with a new name key, so once the old remote is deleted, the old key opens nothing there, history included. Rotation never achieves that.

**Hooks that keep rotation addable.** Under one key per remote, version 1 would keep:

1. the key id in every header (encryption.md:64);
2. key records at `keys/v1/<key id>.key` holding `[1, graph id, key id, N]`, with readers taking `N` from field 3, never deriving it;
3. an authenticated stop: a device reports "upgrade needed" and stops every remote write (uploads, statuses, the directory), compaction, restores, joins, and the own-remote check's repairs and new identities when a supersession record from a key it holds opens with that key, when a record that opens has an unknown version or more than four elements, or when two listed records open;
4. a record that doesn't open stops nothing: objects naming its id need a key, as today (encryption.md:82);
5. kind 4 and its `.next-` names, read by version 1 and written only by later programs; other names under `keys/v1/` are ignored;
6. one Keychain item per key (encryption.md:242);
7. the remembered key last written with, cleared when the remote changes, so that an old copy replacing the remote stops uploads (encryption.md:165). Under one key per remote, the way out is to empty the prefix and restore into it, a move in place. The copied-back record opens, so a rule allowing restores into a remote whose records don't open wouldn't reach this case, and a rule for it would be one more exception for a mistake the owner makes by hand.

A later program then writes records with older keys and supersession records sealed with the old key. Version-1 devices open the supersession record, stop and ask for an upgrade, and nothing already stored changes. The stop needs a record sealed with a key the device holds, so a file planted by someone with a credential but no key stops nothing. That person can already stop every device by deleting the records (encryption.md:165), but only destructively.

### What the bucket's key records do

Each thing below is something iCloud Keychain alone can't do:

- **Which key belongs to this remote.** A graph keeps its id for good (decisions:214) and key items are never deleted (encryption.md:250). After a move under a new key, the Keychain holds two keys for one graph id; the listed record says which one the remote uses (encryption.md:163). Without rotation there are other ways: a header's key id is authenticated once its object opens (encryption.md:88), so any object that opens names the key; only an empty remote gives no hint, and the device restoring into it made the key itself; and the device entry, changed by hand at a move, could carry the key id, which isn't secret (encryption.md:254). So without rotation the record is one authenticated object in place of those rules, not the only way.
- **A key on its way, or damage.** A listed record makes a header's unknown key id a key not yet delivered; without one, a header damaged in transit can't be told from a key on its way (encryption.md:82).
- **Rotation, if kept.** A rotated-out device lacks the new item by definition, so only the bucket can tell it to stop (decisions:292). One saved code reads its key, the older keys and the name key only through the records (encryption.md:124-125, 260); the owner wants that path outside iCloud kept possible (decisions:288, answer 1).
- **Order of delivery.** With rotation, a new device reads all history from the newest key, whatever order its items arrive in (encryption.md:235).

Without rotation, one saved code gives its key id, `E` and `N`, so it recovers everything with or without records.

## Part 2: The questions of this batch

These five come first. Questions 1 and 2 decide what the later questions ask, and question 3 is needed whatever they answer; questions 4 and 5 follow the order of the specification's open questions. Questions 6 to 8 (Part 3) follow from the answers: question 1 (b) makes 6 and 8 moot and settles 7.

### 1. Rotation in version 1, or one key per remote

**Changing it later** costs nothing if version 1 keeps the hooks listed under "Rotation compared with moving to a new key": a later program adds rotation without a format version, after each device is upgraded. This revisits the owner's answer to include rotation (decisions:288, answer 4), and the answers of 2026-12-06 (decisions:292-294) would wait until rotation is added.

**Question.** Should version 1 replace a graph's key in place, or keep one key per remote, so that replacing a key means moving the graph to an empty remote under a new key?

**Recommendation: (b), one key per remote, with the hooks.** It removes most key rules, settles questions 6 to 8 and narrows question 4. The tradeoff: after a stolen iPhone, replacing the key is a move of the whole graph instead of one tap on the Mac, and writes until then stay under the old key.

**Options.**

- **(a) Rotation** (the text). Lasting: key chains with older and lost keys, supersession records, choosing the current key, the rotated-out state, two keys at once, compaction's "a key that replaces" clause, and Problems found 1 and 2. Effort: as drafted. Runtime: none until a rotation, then minutes of waiting.
- **(b) One key per remote, with hooks.** Lasting: one four-field record per remote, seven hooks, and restores under a new key only into an empty remote, which settles `restore-under-new-key` and makes `name-key-check` and `restore-while-rotated-out` moot. Effort: less than (a). Runtime of a key change: a move.
- **(c) As (b), without hooks.** Lasting, effort: least. Runtime: as (b). Adding rotation later takes a format version.

**Edge cases that separate them.**

- The thief's key never meets a copy of the bucket: equal, since revoking the token is what counts.
- A later breach at the provider: (a) protects new writes after one tap; (b) after the move, and then the history too, once the old remote is deleted.
- Every key lost: (a) restores into the same remote (encryption.md:213-217); (b) needs an empty one.
- An old copy added back with `rclone copy`: (a) keeps the current key (encryption.md:166-168); under (b) two records open and uploads stop. A copy that replaces the remote stops both (encryption.md:165): (a) recovers with a restore in place, (b) only by emptying the remote and restoring everything into it.

**Decisive premise.** The hooks keep rotation addable without a format version. Checked against the specification only, not modelled; the stop rule is new. The rest is the owner's judgment of how rare a lost key meeting a copy of the bucket is.

### 2. All key state in iCloud Keychain

**Changing it later** takes a format version: records added later would be objects that version-1 readers neither write nor check.

**Question.** Should the bucket hold no key records or supersession records, with the keys kept only in iCloud Keychain and a copy of each in the owner's password manager?

**Recommendation: no, and under question 1 (b) a little less narrowly than it first seemed,** since five rules would replace the record. Still a close call. Keep one small record per remote. Without rotation, Keychain-only can work, by trusting the key id of objects that open or a key id in the device's entry; the record replaces those rules with one authenticated object, and is what a later rotation extends.

**Options.**

- **(a) Records in the bucket.** Lasting: kind 3 (and kind 4 under rotation) and the rules for finding keys. Effort: as drafted. Runtime: one listing and one `GET` per key at start.
- **(b) Keychain only.** Lasting: the items alone and a password-manager copy per key, renewed at every key change; under rotation, item attributes for how keys relate, and no way to detect a rotated-out device. Effort: less engine code. Runtime: none at start.

**Edge cases that separate them.**

- After a move under a new key, the iPad holds `K1` and `K2` for one graph id. Under (a) the listed record names `K2`. Under (b) the iPad takes the key of the first object that opens, or the key id in its entry; in a remote still empty, or when two devices restore into one empty remote at once, only the entry or a first-writer rule decides.
- Joining, and switching a graph to synced over an existing prefix: under (a) both check the listed record (encryption.md:226-231); under (b) they check the directory, or any object, instead.
- A header damaged in transit names an unknown key id: under (a) it is junk once no record is listed; under (b) it may be a key on its way.
- Under rotation only: after a Keychain reset everywhere, (a) needs one code, (b) a code per key; a family member's iPad or a later Linux build reads all history from one code only under (a).

**Decisive premise.** Under question 1 (b), nothing forces records: object headers or the entry can name the key, and the hooks need version 1 to read `.next-` records, not to write key records. What decides is whether one authenticated record per remote is simpler than the rules that replace it: the key from objects that open, the key id in the entry, a rule for an empty remote, and two checks that today read the listed record. Joining's `graph-not-found` and `key-not-here` (encryption.md:228-231) would move to the directory object, which first sync writes before the log (encryption.md:226). First sync's refusal to write a second first key into a prefix that holds records (encryption.md:226) would become a refusal on any object in the prefix. and than a later rotation adding records to remotes that have none. Under question 1 (a): the rotated-out stop (decisions:292) and recovery outside iCloud (decisions:288, answer 1) need records. Checked against the specification.

### 3. One Keychain item per key (needs only a yes)

**Changing it later** takes a migration of Keychain items that older programs on other devices wouldn't follow, since they look up `<graph id hex>.<key id hex>` accounts (encryption.md:242).

**Question.** Is each graph key one iCloud Keychain item of its own, never updated, rather than one item per graph holding all its keys? It is needed under both answers to question 1: a move gives one graph id a second key. (part of `rotation-confirmation`)

**Recommendation: yes.** It has no conflicts, since an item is never updated (encryption.md:246).

**Options.**

- **(a) One item per key** (the text). Lasting: an item per key, add-only. Effort: as drafted. Runtime: none; the number of items costs the user nothing (decisions:288, answer 2).
- **(b) One item per graph, holding a list.** Lasting: an item updated at every key change. Effort: about the same. Runtime: none.

**Edge cases that separate them.** Two key starts at once write different lists under one account under (b), and one may overwrite the other and lose a key. An update reaches every copy (`SecItem.h`, caveats of `kSecAttrSynchronizable`).

**Decisive premise.** How iCloud Keychain settles two different writes to one item isn't documented in the SDK headers (not checked elsewhere). (a) never depends on it.

### 4. How blobs are named

**Changing it later** takes a new format version: blob names are permanent, so a change means `blobs/v2/` and uploading every blob again, or readers trying both forms for good. Option (c) adds a field to every set-data that names a blob, so it can only come before the freeze.

**If question 1 is answered (b),** a graph has one key per remote, so (a) and (b) below coincide and the rotation edge cases go. The choice is then between a keyed name and a random id, decided by the second premise below, and the recommendation stays a keyed name.

**Question.** Should a blob's name be a keyed hash of its content hash under one name key shared by every key of a chain, so names survive rotations; under a name key of each graph key's own; or a random id that each set-data carries? (`blob-names`)

**Recommendation: (a), one name key per chain,** with rotations refused on a rotated-out device so that names really never change at a rotation. One name per blob, and no name rules at rotations. It gives up blobs whose records were lost with no current key (the restore case below), and hiding, from a holder of a replaced key with a later copy of the listing, whether a file they can guess was uploaded after the rotation.

**Example.** After the iPhone's theft the Mac rotates from `K1` to `K2`. A week later `mg` on the iPad gives a node the hash of a 3 MB photo uploaded in March. Under (a) the `HEAD` finds the photo and nothing is uploaded. Under (b) its name under `K2`'s name key is new, so the iPad uploads it again or first checks a name per key. Under (c) the set-data copies the photo's id, and the `HEAD` finds it. The thief, holding `K1`'s name key and a public PDF, can see under (a) whether and when the owner stored that PDF, after the rotation too, and under (b) or (c) cannot.

**Options.**

- **(a) One name key per chain** (the text). Lasting: one name per blob, one `HEAD`, one `GET`, one rule for gc; names change only when a restore starts a new name key, and readers then try the other name keys they know (encryption.md:40-44). Effort: least. Runtime: none.
- **(b) A name key per graph key.** Lasting: after a rotation a blob has a name per key, so writers upload reused blobs again or check every name, readers try each key's name, gc deletes every name, segment and snapshot names change at rotations, and compaction's "a key that replaces" clause decides after every rotation (compaction-and-snapshots.md:60, 68). Effort: rules in those five places. Runtime: a 404 per newer key when reading an old blob, and uploads of reused blobs again after each rotation (how many is not measured). Uploading a reused blob again hides only that old content is in use again, since the thief can already read the copy from before the rotation; (b) also hides guessable files uploaded after it.
- **(c) A random 16-byte id in each set-data that names a blob.** Lasting: a permanent field, also in snapshots; a local map from hash to id; `mg`, `sd p`, `swd p`, `split` and restores copy the id; the same file imported on two devices becomes two objects. No blob name depends on a key, but segments and snapshots still need name keys. Effort: a format change in both implementations. Runtime: about 18 bytes per set-data, about 424 KB of log for the 23,549 blob-backed files of the owner's `pictures` graph (25,464 files, of which 1,915 are inline: decisions:164).

Unkeyed names, as in the prototype, are excluded by a decision (decisions:286).

**Edge cases that separate them.**

- Reuse after a rotation, as in the example.
- A restore whose bucket lost every key record, on a device with no current key: under (a) the new key gets a name key of its own, and blobs under the old names are not found again although their keys are held (encryption.md:208). Under (b) each held key gives its own names, so readers find them by trying each older key's name. Under (c) they are found.
- A rotation started on a rotated-out device, such as the iPad before `K2` arrives: under (a) as written it gets a name key of its own (encryption.md:184), so names change at that rotation and readers must try two name keys, unless such a rotation is refused. Under (b) names change at every rotation anyway. Under (c) blob names don't depend on keys.
- Two devices import the same file: one object under (a) and (b), two under (c).
- Collection: one name under (a), one per key under (b), every id for the hash under (c).

**Decisive premise.** What (a) reveals beyond (b) needs a replaced key and a copy of the listing taken after the rotation. The lost-device procedure revokes the thief's credential before the rotation (encryption.md:270, 275), so the thief also needs a breach at the provider, and they already hold every blob uploaded before it (encryption.md:315). If the owner wants to hide from such a thief that a guessable file was stored after a rotation, (b) or (c) wins. Between (a) and (c), which is the whole question under question 1 (b): keyed names show the provider when a change reuses a stored blob, and which one, but not its content, hash or node (encryption.md:300). If that reuse itself is worth hiding, (c) wins, at the cost of a permanent field and duplicate uploads across devices. Checked against the specification, the decision log and the prototype's upload code. Not measured: how many blobs are reused after a rotation.

### 5. Random or content-derived salts

**Changing it later** costs nothing under (b): readers never check how a salt was made (encryption.md:77-86), so later writers could switch to content salts without a format version. A version-1 reader that checked content salts would need a new envelope version to stop. (c) changes names, which takes a format version.

**If question 1 is answered (b),** the status guess after a rotation (the first edge case) goes away, and the recommendation stays.

**Question.** Should every write be sealed under a fresh random salt, or under a salt computed from the content, so that writing the same plaintext twice gives the same bytes? Names come from keyed hashes of the content either way. (`random-or-deterministic-sealing`)

**Recommendation: (b), random salts, with readers that don't check how a salt was made.** One salt rule, and no safety rule on writers. It gives up only an unchanged ETag when a status is rewritten without a change, which writers avoid anyway.

**Options.**

- **(a) Content salts** `hmac(N, kind ‖ content)`, keyed with the name key, for segments, snapshots, statuses and the directory, and `hmac(N, 2 ‖ H)` for blobs (encryption-v2.md:83-89). Lasting: a salt rule per kind, and the hash check while sealing a blob (encryption.md:107) becomes a safety rule: if the file changed between hashing and sealing, one key and nonce would seal two plaintexts. Effort: about the same as (b), since nothing is built; the test vectors differ. Runtime: none. An unchanged status keeps its ETag on R2 and S3 (not checked), not on Azure (object-storage.md:59). A variant keyed per graph key instead of with `N` would stop the status guesses after a rotation, but it keeps the per-kind rules and the safety rule and gains nothing over (b), so it is left out.
- **(b) Random salts everywhere** (the text). Lasting: one rule; the hash check only keeps wrong content out. Effort: as drafted. Runtime: none. A later resumable upload of a large segment must store its salt to reproduce the bytes (object-storage.md:95): 32 bytes.
- **(c) Random names too, for segments and snapshots.** Lasting: duplicate segments after retries and concurrent compactions, a compaction tiebreak that is a strict order only within one key, and duplicate snapshots from concurrent builders. Effort: those three rules. Runtime: duplicate objects until compaction removes them, and a second snapshot upload when two builders meet. It hides nothing more than (b), since seq ranges are in the names anyway.

**Edge cases that separate them.**

- A status after a rotation, for example `[1, G, iPad, 4812, [[Mac, 9301], [iPad, 4812]], "iPad", "Nodal 1.0, iPadOS 27.1", null]`. Under (a), with a name key that survives rotations, the thief tries guesses until one gives the salt in the header. The listing already shows seq ranges (encryption.md:297), so this adds the version vector, the name and the program text.
- A blob file damaged or changed in place between hashing and sealing: (a) is safe only with the check; (b) is safe without it.
- A retried upload: equal bytes under (a), different bytes under (b). The ranged-fetch rule (encryption.md:111) is needed under both, since two compactors on either side of a rotation write one name with different bytes (compaction-and-snapshots.md:41).

**Decisive premise.** Nothing in the protocol needs equal bytes: the text already allows different bytes under one name (object-storage.md:34) and no rule compares ciphertexts. Checked against the specification. Not checked: that R2's ETag for a single `PUT` is an MD5 of the bytes.

## Part 3: Later questions, which follow from the answers

Ask these only if question 1 is answered (a).

### 6. Key records carry the older keys

**Changing it later** takes a new key record format, since field 4 is permanent (encryption.md:117, 125).

**Moot if question 1 is answered (b):** a record then has four fields, a restore into an empty remote lists no older keys, and field 4 is left to a later program.

**Question.** Should each key record carry the older keys themselves, sealed under the new key, so that whoever holds the newest key can read the whole history? Or only their ids, with every device reading old objects with old keys from its own Keychain? (part of `rotation-confirmation`)

**Recommendation: keep the keys in the record** (the text). It makes one key code enough to recover the whole history. It gives no one a key that iCloud Keychain wouldn't give them anyway.

**Example.** After rotations to `K2`, `K3` and `K4`, the owner sets up a new iPad. iCloud Keychain delivers `K4` first. Under (a) the iPad backfills the full log at once through `K4`'s record (encryption.md:235); under (b) segments under `K1` to `K3` need a key until each item arrives. If iCloud Keychain is later reset everywhere and only `K4`'s code was saved, under (a) the code opens everything (encryption.md:260); under (b) every blob no device holds under `K1` to `K3` is lost.

**Options.**

- **(a) Older keys in field 4.** Lasting: a field with key material, and "can read with" is transitive (encryption.md:166). Effort: as drafted. Runtime: 52 bytes of CBOR per older key per record.
- **(b) Ids only.** Lasting: a list of ids; every device needs every key item, and recovery outside iCloud needs a code per key. Effort: slightly less. Runtime: 17 bytes per older key per record, and backfills that wait for each item.

**Edge cases that separate them.** The delivery order of key items and the saved code, as in the example. A restore after the bucket lost its key records: under (a) the new record carries every unrecorded item, so they count as graph keys again (encryption.md:182, 208); under (b) devices match their items against the listed ids, which works only where they hold the items.

**Decisive premise.** iCloud Keychain carries every key item to every device, and nothing deletes them (encryption.md:244, 250), so (a) exposes nothing new. The owner wants another way than iCloud Keychain to stay possible (decisions:288, answer 1), which (a) meets with one code. Not verified: that a device removed from the Apple account stops receiving items (encryption.md:248).

### 7. Supersession records

**Changing it later** takes a format version: kind 4 and its name are permanent (encryption.md:145; object-storage.md:16), and version-1 readers decide that they are rotated out from these records.

**If question 1 is answered (b),** version 1 reads kind 4 as a hook and later programs write it, so this question is settled as (a).

**Question.** A device holding the old key but not yet the new one must stop uploading (decided, decisions:292). Should it learn of the rotation from a note sealed with the old key, or from seeing a key record it cannot open? (part of `rotation-confirmation`)

**Recommendation: keep supersession records** (the text), though it is close. The stop then comes only from a record sealed with a key the device holds. Someone with a credential but no key can stop every device under either option: under (a) by deleting the key records (encryption.md:165), which needs a restore to undo; under (b) by planting one file, which deleting it undoes. The cost of (a) is one object kind and one step when a key starts.

**Options.**

- **(a) Supersession records.** Lasting: kind 4, the `.next-` name, step 2 of starting a key (encryption.md:185), and ignoring a record whose new key has no listed record (encryption.md:147). Effort: as drafted. Runtime: one small object per held key per rotation.
- **(b) No supersession records.** A device that lists a key record it cannot open, and that no record it can open names as older or lost, stops uploading until that key arrives. Lasting: one rule with one exception, no kind 4. Effort: less. Runtime: none, apart from the stops in the edge cases below.
- Writing on with the old key is excluded by the decision above.

**Edge cases that separate them.**

- Someone with a credential but no key puts a file at `keys/v1/<random>.key`. Under (a) it is ignored unless an object names that id. Under (b) every device stops uploading until someone deletes the file.
- Two rotations at once: under (a) both devices keep uploading; under (b) each stops until the other's key arrives, usually minutes.
- A restore under a new key on the Mac while the iPad holds only the old key (encryption.md:219): under (a) the iPad goes on writing objects the Mac's side passes over; under (b) it stops and its edits wait, which loses nothing.

**Decisive premise.** The text's rule that bytes that don't authenticate lead only to "junk" or "needs a key" and never change keys or raise other reports (encryption.md:80, 88, 173). If the owner is willing to let an unauthenticated file stop syncing, since availability isn't protected anyway (encryption.md:310), (b) saves one object kind and wins. Checked against the specification only.

### 8. Which key wins after two key starts at once

**Changing it later** costs nothing: readers accept every key in the chain of a held key, whatever the current key (encryption.md:166, 196), so a later program may choose differently without a format version.

**Moot if question 1 is answered (b):** a remote lists one key record, and a second one that opens stops uploads.

**Question.** After two rotations or restores start keys at once, which key do devices write with: the larger key id, or a third key that the first device holding both starts, replacing both? (part of `rotation-confirmation`)

**Recommendation: the larger key id** (the text). It needs only a yes. The graph keeps two branches until the next rotation, so a code of one doesn't open the other's objects (encryption.md:260).

**Options.**

- **(a) Larger key id.** Lasting: one comparison (encryption.md:168). Effort: as drafted. Runtime: none.
- **(b) Start a key that replaces both.** Lasting: a key started without a user action, and (a) still as a tiebreak, since two devices can converge at once. Effort: a trigger and its tests. Runtime: one more key item and record per fork.

**Edge cases that separate them.** A key code saved after the fork, as above. A device that holds only `K1` and receives `K2` first writes with `K2`, then moves to `K3` if it is larger; under both options nothing is lost.

If the iPad writes `K3`'s record after `K2`'s is listed but before `K2` reaches it, `K3`'s record lists `K2` as a lost key (encryption.md:183). Then `K3` replaces `K2` (encryption.md:141) whatever the ids, so the later key wins under both options and no fork exists for (b) to join. Devices that lack `K2` pass over its objects without a `key needed` notice (encryption.md:94), and `K3`'s code never opens them. Limiting lost keys to restores (Problems found, 1) would make this an ordinary fork.

**Decisive premise.** Devices that disagree about the current key cost only delays, since every key stays readable once its item arrives (encryption.md:196, 201), in the case above without a notice. Checked against the specification only.

### Parts that need no question

- **Rotation goes forward only.** The owner's answers of 2026-12-06 settle it: no refusal of old-key objects (decisions:293), no re-encryption of old segments (decisions:294), and compaction never touches blobs (blobs.md:100). No alternative is left in version 1. If question 1 is answered (b), these answers wait until rotation is added.

### Problems found in the specification

1. **Lost keys outside restores.** encryption.md:183 and 137 say that only a restore lists lost keys. But step 1 lists every record the engine cannot open, so a rotation that runs while another new key's record is listed and not yet held lists that key as lost. That happens with two rotations close together, or when a rotated-out device rotates, which nothing forbids. The later key then replaces the other whatever the ids, so the larger-id rule of encryption.md:201 doesn't decide, and devices pass over the other key's objects without a notice (encryption.md:94) until it arrives.
2. **Names at a rotation from a rotated-out device.** A rotated-out device has no current key (encryption.md:169), so a key it starts gets a name key of its own (encryption.md:184), and names change at that rotation, contrary to encryption.md:39. Nothing forbids such a rotation.
3. **Chunk size.** open-questions.md:115 (`envelope-and-derivations`) still calls the chunk size an open question of its own. The owner decided it (decisions:285).
4. **Heads.** encryption.md:293 says that without a key nobody learns a head. Segment names give seq ranges (encryption.md:297), from which heads can mostly be inferred.
5. **The firmer reason for random salts.** encryption-v2.md:315 and 417 say that content salts let a thief follow how much each device writes (open-questions.md:18 says only that guesses of statuses can be tested, which is right). The listing shows that already. What they add is the version vector, the name and the program text.

### Review responses

Two reviews of the 2026-12-07 version found these problems. Each was checked against its source.

- **Accepted and fixed:** the stop rule was open to a planted file, and now needs a record sealed with a held key (hook 3); the stop covers every remote write, compaction, restores, joins and the own-remote check; restores into an empty remote list no older keys under question 1 (b), so records have four fields, question 6 is moot and `name-key-check` is moot; question 2's premise is stated for each answer to question 1, with the two keys of one graph id after a move; question 7's claim about what a credential holder can stop, which was wrong, since deleting every key record stops every device (encryption.md:165); the name key of a key made with no current key (encryption.md:184); the vv name is 16 bytes of the tag (compaction-and-snapshots.md:139); the copied-back remote, with encryption.md:165-168, and the remembered key as hook 7; the moot count; the move's costs (catching up first, `pin_all` missing older blobs, blobs.md:89) and its gain (a new name key); the (a)-against-(c) premise of question 4; the salt rules of encryption-v2.md:83-89; and the format (five questions in this batch, effort and runtime for every option).
- **Accepted with a change:** a version-1 device ignores names under `keys/v1/` other than records and `.next-` records, and reads `.next-` records only from keys it holds (hook 5).
- **Rejected:** that version 1 should stop on any second listed record, including one it can't open. That is the unauthenticated stop both reviews warned against; a supersession record sealed with the old key covers the same case, a later key's record that a version-1 device can't open yet. Question 7 keeps its recommendation, more weakly, since its stated reason was wrong and its decisive premise is now the rule that unauthenticated bytes change nothing (encryption.md:80, 173).
- **Second round:** the three problems of the verification pass were checked and fixed. For the stop after a copy replaces the remote, the note states the cost (empty the prefix and restore) rather than adding a rule, since the copied-back record opens and an exception would serve only a mistake made by hand.

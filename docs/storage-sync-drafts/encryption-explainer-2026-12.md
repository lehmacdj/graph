# Encryption, names and rotation: an explainer and the questions of 2026-12

This note explains how the specification encrypts and names the objects in the bucket and how it replaces a graph's key. It then asks five questions: whether version 1 replaces keys in place or keeps one key per remote; whether the bucket holds key records or iCloud Keychain holds all key state; one Keychain item per key; how blobs are named (`blob-names`); and random or content-derived salts (`random-or-deterministic-sealing`). Part 3 holds three questions of `rotation-confirmation` that remain only if rotation stays. The specification ([storage-sync-next.md](../storage-sync-next.md)) states the rules and wins wherever this note differs. This note replaces the [rotation explainer](encryption-rotation-explainer.md) and [encryption-v2](encryption-v2.md) Part 10 as the background for these questions.

Citations such as `encryption.md:50` are file and line in `docs/storage-sync-next/`; `encryption-v2.md` and `oplog-opus.md` are in `docs/storage-sync-drafts/`; `decisions:285` is a line of `docs/storage-sync-decisions.md`.

## Part 1: Explainer

### Terms

A graph's changes are **operations**, and each device numbers its own by **seq**. A device uploads them in **segments**, objects that each hold a run of its seqs. The content of a data version is a **blob**, an object of its own; the **set-data** operation that gives a node that version carries the blob's BLAKE3 hash (a fast cryptographic hash) and size. Each device writes a **status** object that announces, among other things, its **head**: the last seq it has uploaded. The **directory** object lists the graph's device ids and names. A **version vector** gives a head for each device. A **snapshot** is the graph's state at a version vector, stored as a manifest and parts. **Compaction** merges segments into larger ones and deletes the ones it merged. The **remote** is the bucket and prefix a graph syncs through; each device names it in the graph's configuration **entry**, and reaches it with a bucket **token** of its own.

### The threat model

**The owner's threat model** (the owner, 2026-12-07). The encryption key mainly guards against a leak of the bucket's contents. A stolen unlocked device is complete compromise and may already have made a copy; the owner wants a way to cut it off from future updates, which doesn't need to be easy. A leaked key code is a negligible risk. iCloud Keychain, iCloud and the owner's own devices are treated as uncompromised.

A **key record** is a small object in the bucket, sealed with the key it describes, which says that the key belongs to the graph. A **key code** is a graph key written out as text (`gk1-` and 55 characters) for the owner to keep outside iCloud, for example in a password manager; version 1 only shows it, and entering one isn't built (encryption.md:256-259).

**The adversaries:**

1. **Anyone who gets the bucket's contents:** the provider, a breach at Cloudflare, a legal demand, a stray copy such as a backup or an old remote left behind after a move. This is the main adversary. They read every stored byte and every request, forever, including objects that compaction deleted (encryption.md:289). Without a key they learn no labels, node ids, edges, data, blob hashes, device names or version vectors, and can't forge, alter, truncate or move an object (encryption.md:293). They do see the graph and device ids; each segment's seq range and upload time, so how many changes each device made and when, from which each device's head can mostly be inferred (the specification says heads are hidden: see Problems found 4); snapshot totals; when statuses change; sizes rounded up by padding; which objects are fetched when and by whom; when an upload reuses a blob already stored, and which one; and the key id in every header (encryption.md:295-301).
2. **Someone with a token but no key.** All that (1) gets, plus writing and deleting. The token is a separate, device-only Keychain item, apart from the graph key (encryption.md:246), and each device has its own (commands-and-configuration.md:142). With the devices trusted, the realistic routes to one are the Cloudflare account where tokens are made, and a token mishandled when it is pasted into a device. Encryption stops forgery. It doesn't stop deleting objects, putting back an older status or directory, junk under any name, a false `key needed` notice, or stopping every engine by deleting the key records (encryption.md:165, 317-322). The remedy is revoking the token.
3. **A stolen device,** unlocked or with its passcode: full compromise. It holds every key, its own token, the graph in plaintext, and on a Mac the full log (encryption.md:291). Revoking its token ends its access to the bucket at once (encryption.md:270). Removing it from the Apple account should stop iCloud Keychain delivering new keys to it, but that is not yet verified on a device (encryption.md:248). Cutting it off from future updates also needs what is written later to be out of its keys' reach, should its holder later get the bucket's contents by route (1) or a token by route (2). Question 1 is about that.
4. **A leaked key code** gives the key alone: (3) without the device. The owner treats it as negligible.
5. **Apple, iCloud and the owner's devices** are trusted. The keys live in iCloud Keychain and in encrypted device backups (encryption.md:324), and any key holder can write as any device id (encryption.md:309). No option in Part 2 changes this.

Nothing protects availability, since anyone with a token can delete (encryption.md:310), or anything stored on a device.

### How an object is encrypted

**The graph key.** Each graph has a graph key: 32 random bytes, made on one device and carried to the others by iCloud Keychain, never seen by the provider (encryption.md:19). A graph starts with one key; rotations and some restores add more (encryption.md:21).

**Building blocks.** `‖` means concatenation. **HMAC** (`hmac(k, x)`, HMAC-SHA256) is a keyed hash: without `k` nobody can compute it, or test a guess of `x` against it. **HKDF** (`hkdf(K, salt, info, n)`, HKDF-SHA256) derives from one secret several independent keys, one for each `info` label. **ChaCha20-Poly1305** is an **AEAD** cipher (authenticated encryption): it encrypts a message and adds a 16-byte tag, so that changing any byte of the message, or of its **associated data** (bytes authenticated along with it but not encrypted), makes opening fail. Each sealing takes a key and a **nonce**, a 12-byte number that must never be used twice with one key.

**Derived keys.** From a graph key `K` and the graph id come its **key id**, a 16-byte hash that names the key everywhere and reveals nothing about it, and its **encryption key** `E`. Each key also has a **name key** `N`, used only to name objects (next section): a graph's first key derives its own, and a key made later inherits it (encryption.md:23-40).

**The envelope.** Every object in the bucket is an envelope (encryption.md:57-71). A 53-byte header, in the clear, holds the magic `gso`, the envelope version 1, the object's kind, the key id and a 32-byte **salt**: random bytes, stored in the clear, that give each write its own object key, `hmac(E, kind ‖ salt)`. The content is preceded by its 8-byte length and padded with **Padmé**, which rounds the length up to hide the exact size, by at most 12% (about 3% from 64 KiB up). It is then cut into 64 KiB chunks (decisions:285). Each chunk is sealed under the object key, with the chunk's index and a last-chunk flag as its nonce and the header as associated data, so that the header can't be changed and chunks can't be dropped, reordered or swapped between objects. A 3,000,000-byte photo is stored as 46 chunks in 3,015,445 bytes.

**Why a key and nonce must never repeat.** ChaCha20 encrypts by XOR with a stream of bytes computed from the key and nonce. Two plaintexts sealed under the same pair give ciphertexts whose XOR is the XOR of the two plaintexts, which often reveals both, and the authentication key repeats too, which lets anyone who sees both forge chunks under that pair. The nonces here are only chunk indexes, so what keeps every pair unique is that each write has its own object key. In the specification every write draws a fresh random salt, so that holds whatever the bytes are, and sealing the same content twice gives different bytes (encryption.md:50-53; open `random-or-deterministic-sealing`). Question 5 turns on this.

**Opening.** A reader checks the header, opens every chunk, checks the padding and checks the name against the opened content (encryption.md:77-84). It never tries keys: it uses the one whose id the header names (encryption.md:88). An object that fails is **junk**. An object that names a key the reader doesn't hold, but whose key record is listed in the bucket, **needs a key**: it is passed over, not counted invalid, and read again when the reader's keys change (encryption.md:82, 90-99).

### How objects are named

Names are keyed with the name key, so they mean nothing to someone without it, and computed from the content, so equal content gets equal names (encryption.md:32-34; object-storage.md:13-20):

- a segment: `ops/v1/<device>/<seq end>-<seq start>-<tag>.seg`, the tag being the first 16 bytes of its **content tag** `hmac(N, 1 ‖ plaintext)`;
- a blob: `blobs/v1/<blob tag>`, the tag being `hmac(N, 2 ‖ H)` with `H` the blob's BLAKE3 hash. A device computes it from a set-data's hash alone, and since it is keyed, the provider can't test whether it holds a file it can guess (encryption.md:33);
- a snapshot: a directory named by its total and the first 16 bytes of `hmac(N, 9 ‖ V)` for its version vector `V`, and its files by their content tags;
- a status `devices/v1/<device>` and the directory `devices/v1/directory`: named by role, overwritten in place, always with a conditional write (object-storage.md:35, 72).

A content-named object's name never holds two different plaintexts, although the bytes under it may differ (object-storage.md:31-34). The prototype names blobs by their raw hash today (`Nodal/GraphKit/Sources/GraphSync/Segment.swift:186`); neither implementation has any encryption code yet.

**Deterministic names, not deterministic bytes.** Equal plaintext gives equal names but not equal ciphertext. The design relies on equal names: to find a blob from a set-data's hash alone (blobs.md:93); to skip uploading a blob already present, found with `HEAD` (discovery-and-upload.md:73; `Nodal/GraphKit/Sources/GraphSync/SyncEngine.swift:976-982`), so that `mg` uploads nothing (commands-that-rearrange-facts.md:71); for blob repair and collection (blobs.md:44, 106); for retried uploads that write the same names (discovery-and-upload.md:69); and for compactors and snapshot builders that meet on one name (compaction-and-snapshots.md:41, 143). Nothing relies on equal bytes: different bytes under one name are already allowed (object-storage.md:34), and ranged fetches carry `If-Match` so that two writes' bytes are never mixed (encryption.md:111).

### How several keys share one bucket

Rotation, which the specification includes and question 1 asks about, gives a graph several keys over time. They share one bucket as follows, and nothing is stored twice:

- **Tokens and keys are separate.** A token belongs to a device and grants access only; nothing is encrypted for it (commands-and-configuration.md:142). Every token reads and writes every object, whichever key sealed it.
- **Each object is sealed once, under one key,** which its header names. After a rotation from `K1` to `K2`, new objects are sealed with `K2`; stored ones stay under `K1` and are never re-encrypted or copied (encryption.md:192, 198). A year after a theft, the bucket holds the segments up to the rotation under `K1`, later ones under `K2`, and a photo uploaded in March under `K1` for good, even after a later change reuses it.
- **Devices hold every key,** each as its own Keychain item, and open each object with the key its header names (encryption.md:88, 239-246).
- **Key records link the keys.** Each key's record holds its key id, its name key, its **older keys** (the bytes of every earlier key its maker could read with) and its **lost keys** (the ids of earlier keys its maker couldn't read, which only a restore should produce) (encryption.md:117-126, 137). A key belongs to the graph exactly when its record is listed and opens (encryption.md:139). Through the older keys, whoever holds only `K2`, a new device or later `K2`'s code, reads the history too (encryption.md:235, 260).
- **The current key.** A key is **superseded** when a record the device can open says a newer key replaces it. A device writes with its **current key**: of the keys it holds that aren't superseded, the one with the largest key id (encryption.md:167-168).
- **Supersession records tell old keys about new ones.** A device that holds `K1` but hasn't received `K2` yet can't open `K2`'s record. So a rotation also writes `keys/v1/<K1 id>.next-<K2 id>`, sealed with `K1` and carrying no key, which tells that device authentically that `K1` is replaced (encryption.md:145-147). Until `K2` arrives, the device is **rotated out** (next section).
- **Names don't depend on the sealing key.** The name key is carried down the chain, so the March photo keeps its name and isn't uploaded again (question 4 asks about this).

So an object is readable by holders of the key that sealed it or of any later key in its chain. Under one key per remote (question 1 (b)) none of this applies: replacing the key is a move.

### What a rotation does

Say the owner's iPhone is stolen and the graph's only key is `K1`. The specification's steps are: revoke the iPhone's token, remove it from the Apple account, rotate from the Mac, and retire the iPhone's device id (encryption.md:268-273). The rotation lets go of the graph while the Mac makes the key, then resumes (encryption.md:192):

1. The Mac generates `K2` and stores its Keychain item, and only then records `key_pending` in its database; if the item can't be stored, nothing changes (encryption.md:177).
2. It writes `K2`'s key record, listing `K1` as an older key and carrying `K1`'s name key. Records are written only if absent and never replaced (encryption.md:151, 181-184).
3. It writes the supersession record `K1.next-K2` (encryption.md:185).
4. It clears `key_pending` and seals everything after with `K2`.

The iPad keeps writing with `K1` until its next start or format check, or until it fetches an object sealed with `K2` (encryption.md:194). Then it switches to `K2` if iCloud Keychain has delivered it. Otherwise it is rotated out: it stops uploading, writing its status and compacting, its edits wait, and it applies others' changes only through the heads it last read (encryption.md:169-171). The owner decided this on 2026-12-06, so that nothing new is sealed with a key that may be in the wrong hands (decisions:292).

What the iPad sealed with `K1` meanwhile stays valid: no reader ever refuses an object because a replaced key sealed it (decisions:293). So a holder of `K1` with a working token can still write segments and statuses that every device accepts (encryption.md:315). Nothing is re-encrypted (decisions:294), and blobs keep the key that first sealed them. Key items are never deleted automatically, since deleting a synchronizable item deletes it on every device (encryption.md:250).

**Two rotations at once** (encryption.md:201). The Mac makes `K2` and the iPad `K3` in the same minute. Each writes with its own key, objects sealed with the key a device lacks wait, and once each device holds both, all take the larger key id. A code of `K3` doesn't open `K2`'s objects until a later rotation replaces both (encryption.md:260). If one record was written after the other was listed, it lists the other key as lost, and that later key wins instead (Problems found 1).

### Rotation compared with moving to a new key

**What rotation adds to revoking a token.** What is written afterwards stays unreadable to someone who holds the old key and later gets the bucket's contents another way (encryption.md:275). It protects nothing uploaded before, nothing on the device, and not the bucket's integrity against an old-key holder with a token.

**Moving instead.** Without rotation, the lost-device steps are revoke, remove and retire. To put future writes out of the old key's reach, the owner moves the graph (rebuilding-and-recovery.md:85-91): pause the other devices, bring the Mac up to date with the old remote, restore into an empty bucket or prefix, which starts a new key, change each device's entry, and later delete the old remote. Under one key per remote, the new key's record lists no older keys and has a name key of its own.

A move costs what a rotation doesn't:

- It uploads the log again (about 24 MB on the owner's graph: encryption-v2.md:431) and every blob the Mac holds (blobs.md:40). Blobs no device holds are lost unless fetched first, and `pin_all` fetches only the blobs of versions that arrive (blobs.md:89), so a Mac that joined from a snapshot lacks older versions' blobs. The `pictures` graph has 49.4 GB of data files (oplog-opus.md:430, not measured again).
- An iPhone that doesn't keep the full log deletes operations once they are announced (local-database.md:40), so it must be paused before the Mac catches up. Whatever it announces after the Mac's last fetch never reaches the new remote, and the iPhone goes on under a new device id (rebuilding-and-recovery.md:91).
- Every device's entry changes by hand, and the bookkeeping for a changed remote is open (`remote-change-bookkeeping`).

It gains something too. Everything in the new remote is sealed with the new key and named with a new name key, and the old key's objects are junk there, since its record isn't listed. Once the old remote is deleted, the old key opens nothing and can write nothing that devices accept, history included. Rotation never achieves that.

**Hooks that keep rotation addable.** Under one key per remote, a later program could add rotation without a format version, once every device is upgraded, if version 1 keeps the following. Hooks 2, 3 and 7 depend on question 2's answer, and that question gives the reasons.

1. The key id in every header (encryption.md:64).
2. The name key. With key records (question 2 (a)): a record at `keys/v1/<key id>.key` holding `[1, graph id, key id, N]`, and readers take `N` from the record, never deriving it, so that a later key can inherit one. Without (question 2 (b)): `N` derived from the key, as for a first key.
3. An authenticated stop. Version 1 lists `keys/v1/` at start, at each **format check** (an occasional listing that looks for newer formats, discovery-and-upload.md:50) and when an object names an unknown key id. It reports "upgrade needed" and stops every remote write (uploads, statuses, the directory), compaction, restores, joins, and the start-up check that repairs the remote's copy of its own operations, when: with records, a supersession record from a key it holds opens with that key, a record that opens has an unknown version or more than four fields, or two listed records open; without records, any record there opens with a key it holds.
4. A record that doesn't open stops nothing: objects that name its id need a key, as today (encryption.md:82). So a file planted by someone with a token but no key stops nothing.
5. Kinds 3 and 4 and their names keep their meaning; `.next-` records are written only by later programs; other names under `keys/v1/` are ignored.
6. One Keychain item per key (encryption.md:242; question 3).
7. With records: each device remembers the key it last wrote with, and forgets it when its entry's remote changes (encryption.md:165). Suppose that after a move from `K1` to `K2` the owner, by mistake, copies a backup of the old remote over the new one, replacing its contents. `K2`'s record is gone, so the Mac uploads nothing and reports `remote lost its keys`, instead of writing under `K1` again without a word. The way out is to empty the prefix and restore into it, a move in place. Without records, the rule of question 2 that a device uses only its remote's key does this job.

A later program then writes records that list older keys, and supersession records. Version-1 devices find one that opens, stop and ask for an upgrade, and nothing already stored changes.

### What the bucket's key records do

iCloud Keychain alone can't do these:

- **Which key belongs to this remote.** A graph keeps its id for good (decisions:214) and key items are never deleted (encryption.md:250), so after a move the Keychain holds two keys for one graph id; the listed record says which one the remote uses, and only its objects are read (encryption.md:163).
- **A key on its way, or damage.** A listed record makes an unknown key id in a header a key not yet delivered, not damage from transit (encryption.md:82).
- **Rotation, if kept.** A rotated-out device lacks the new key by definition, so only the bucket can tell it to stop (decisions:292). One saved code reads its key, the older keys and the name key only through the records (encryption.md:124-125, 260), and the owner wants that path outside iCloud kept possible (decisions:288, answer 1).
- **Order of delivery.** With rotation, a new device reads all history from the newest key, whatever order its items arrive in (encryption.md:235).

Without rotation, one saved code gives its key id, `E` and `N`, so it recovers everything with or without records.

### Reference: derivations, kinds and where keys live

Every `info` string starts with `io.github.lehmacdj.graph v1`, abbreviated `v1`. The derivations are permanent and open (`envelope-and-derivations`, `cipher-and-kdf`). Source: encryption.md:15-70 unless noted.

| Value | Computed as |
|---|---|
| graph id `G` | 16 random bytes, once per graph (open `graph-id-size`) |
| graph key `K` | 32 random bytes, once per key |
| key id | `hkdf(K, G, "v1 key id", 16)` |
| encryption key `E` | `hkdf(K, G, "v1 object encryption", 32)` |
| name key `N` of a first key | `hkdf(K₁, G, "v1 object names", 32)` |
| name key of a later key | the maker's current key's; derived as for a first key when the maker has none (encryption.md:184; open `blob-names`) |
| salt | 32 random bytes, for every write |
| object key | `hmac(E, kind ‖ salt)` |
| nonce of chunk `i` | `i` as 11 bytes, then `1` for the last chunk, `0` otherwise |
| content hash `H` of a blob | BLAKE3 of the content (blobs.md:3) |
| content tag | `hmac(N, kind ‖ plaintext)` |
| blob tag | `hmac(N, 2 ‖ H)` |
| vv tag | `hmac(N, 9 ‖ V)` |
| key code check | first 2 bytes of SHA-256 of `K` (open `key-code-format`) |

| Kind | Sealed with | Named by |
|---|---|---|
| 1 segment | writer's or compactor's current key | content tag (first 16 bytes) |
| 2 blob | current key of the first uploader | blob tag |
| 3 key record | the key it describes | key id |
| 4 supersession record | the old key | old and new key ids |
| 5 status, 6 directory | writer's current key | device id, or role |
| 7 manifest, 8 part | builder's current key | vv tag and content tag |

| What | Where | Format | Protected by |
|---|---|---|---|
| graph key | iCloud Keychain: one generic password per key, access group `YJTZ9H869C.io.github.lehmacdj.graph`, service `io.github.lehmacdj.graph.key`, account `<graph id hex>.<key id hex>`, synchronizable, readable after first unlock | the 32 key bytes | Apple's end-to-end encryption |
| key record | `keys/v1/<key id hex>.key` | CBOR (a binary encoding like JSON) `[1, graph id, key id, N, [[older id, older key]…], [lost id…]]` | the key it describes |
| supersession record | `keys/v1/<old id hex>.next-<new id hex>` | `[1, graph id, old id, new id]` | the old key |
| key being started | local database, `sync_state.key_pending` | key id | nothing: not secret |
| key last written with | local database, `sync_state` | key id | nothing; open `newest-key-record-gone` |
| bucket token | its own Keychain item on each device, never synchronized | access key id and secret | the device |

No key is ever written in the clear to `graph.sqlite3`, `config.json`, logs, a log export or the bucket, and the CLI never reads or writes keys (encryption.md:254).

## Part 2: The questions of this batch

These five come first. The answers on rotation and on key records decide what the later questions ask; one Keychain item per key is needed whatever they answer; blob names and salts follow the order of the specification's open questions. Part 3 follows from the first answer: under one key per remote with hooks (question 1 (b)), the questions on older keys in records and on which key wins are moot, and the one on supersession records is settled as keeping them, since version 1 reads them as a hook; without hooks (question 1 (c)), all three are moot.

### What each question changes against the threat model

A stolen device or a leaked code reads nothing in the bucket once the token is revoked. It matters only joined with the main adversary later: an old key plus a copy of the bucket obtained another way, or plus a token obtained another way.

| Measure | Keeps later writes unreadable to the old key | Keeps the old key from writing objects devices accept | Doesn't protect |
|---|---|---|---|
| revoking the token | only while the key holder has no other route to the bucket | only while they have no other token | anything, once they get a copy or a token another way |
| rotation (question 1 (a)) | yes, from when the other devices switch | no (decisions:293) | everything sealed before; blobs first uploaded before, even when reused; whether a guessable file was stored later, under a shared name key |
| a move under a new key (question 1 (b) or (c)) | yes, from the move | yes, in the new remote | the old remote until it is deleted, and any copy already taken |

Neither protects what is on the device or what was already copied.

- **Rotation or one key per remote** matters only for that combination. Both give the cut-off from future updates the owner wants; a move is much more work, but the owner said the cut-off needn't be easy, and only a move also stops the old key writing accepted objects and covers the history once the old remote is deleted.
- **Key records or Keychain only** changes nothing against the bucket's contents: a record is sealed with its own key and shows only its key id, which every header shows anyway. Under rotation, Keychain-only loses the rotated-out stop, so a lagging device goes on sealing new edits with a replaced key, which weakens the cut-off. Under one key per remote, Keychain-only needs a rule that devices read only with the remote's key, or the old key could still write accepted objects in the new remote. A token holder can stop every engine by deleting the records, but can delete everything anyway.
- **One Keychain item per key** changes nothing against any adversary.
- **Blob names.** Against the bucket's contents, keyed names and random ids differ only in that random ids hide two devices storing the same content independently. Against an old key with a later copy, a name key shared across rotations confirms whether a guessable file was stored after the rotation (encryption.md:313); after a move, the new remote has a new name key.
- **Salts.** Against the bucket's contents, content salts show a rewrite of unchanged content as equal bytes. Against an old key with a later copy, they let its holder confirm guesses of a status, until a move. Random salts also remove every risk of a repeated key and nonce.

### 1. Rotation in version 1, or one key per remote

**Changing it later** costs nothing under (b): a later program adds rotation without a format version, once every device is upgraded, if version 1 keeps the hooks listed under "Rotation compared with moving to a new key". They work under either answer to question 2. Under (c), adding rotation takes a format version. (b) and (c) revisit the owner's answer to include rotation (decisions:288, answer 4), and the answers of 2026-12-06 (decisions:292-294) would wait until rotation is added.

**Question.** Should version 1 replace a graph's key in place (rotation), or keep one key per remote, so that replacing a key means moving the graph to an empty remote under a new key?

**Recommendation: (b), one key per remote, with the hooks.** It removes most key rules, settles Part 3 and narrows the blob-name question. The tradeoff: after a theft, replacing the key is a move of the whole graph instead of one tap on the Mac, and writes until the move stay under the old key. The owner's threat model favours (b): the cut-off it asks for needn't be easy, and a move also stops the old key writing accepted objects.

**Options.**

- **(a) Rotation** (the specification). Lasting: key chains with older and lost keys, supersession records, choosing the current key, the rotated-out state, two keys at once, compaction's rule ranking equal segments by key (compaction-and-snapshots.md:60), and Problems found 1 and 2. Effort: as drafted. Runtime: none until a rotation; then a rotated-out device waits for iCloud Keychain to deliver the new key, usually minutes.
- **(b) One key per remote, with hooks.** Lasting: one four-field record per remote (none under question 2 (b)), the hooks, and restores under a new key only into an empty remote, which settles `restore-under-new-key` and makes `name-key-check` and `restore-while-rotated-out` moot. Effort: less than (a). Runtime of a key change: a move.
- **(c) As (b), without hooks.** Lasting and effort: least. Runtime: as (b). Adding rotation later takes a format version.

**Edge cases that separate them.**

- The thief's key never meets a copy of the bucket or another token: all equal, since revoking the token is what counts.
- A later breach at the provider: (a) protects writes after one tap; (b) after the move, and the history too once the old remote is deleted.
- The thief holds `K1` and later gets a working token another way, such as through the Cloudflare account: under (a) they can write segments and statuses that every device applies, for good (encryption.md:315; decisions:293); under (b), after the move, their objects are junk in the new remote, which lists only `K2`'s record (encryption.md:82, 139).
- Every key lost: (a) restores into the same remote (encryption.md:213-217); (b) into an empty one.
- A backup taken before a key change is added back with `rclone copy`, which adds objects and deletes none: under (a), `K2`'s record says it replaces `K1`, so devices keep writing with `K2` (encryption.md:166-168); under (b) two records open and uploads stop until the owner empties the remote and restores into it. A backup that replaces the remote's contents stops both (encryption.md:165): (a) recovers with a restore in place, (b) by emptying the remote and restoring everything.

**Decisive premise.** The hooks keep rotation addable without a format version, with or without key records (question 2's premise shows how). Checked against the specification only, not modelled; the stop rule is new. The rest is the owner's judgment of how likely a stolen key is to meet a copy of the bucket or another token.

### 2. Key records in the bucket, or all key state in iCloud Keychain

**Changing it later** needs every device upgraded first, either way. From (a) to (b): version-1 devices refuse a remote without a record (`graph-not-found`), but no format version is needed. From (b) to (a): no format version either, if version 1 lists `keys/v1/` and stops at any record that opens (hook 3); without that, a format version.

**Question.** Should the bucket hold no key records or supersession records, with the keys only in iCloud Keychain and a copy of each in the owner's password manager?

**Recommendation: (a), keep one small record per remote.** Under question 1 (b) it is a close call: Keychain-only works, but these rules replace the one record:

1. A device reads and writes only with its remote's key, recorded in its entry when it joins or makes the key.
2. In an empty remote, the device that first syncs or restores into it made the key; if two devices restore into one empty remote at once, nothing in the bucket decides, only each device's entry.
3. Joining's checks that the graph exists and that this device holds its key (encryption.md:228-231) read the directory object instead, which first sync writes before the log (encryption.md:226).
4. First sync's refusal to start a second first key in a prefix that holds records (encryption.md:226) becomes a refusal on any object in the prefix.
5. A header naming any other key id is junk; there is no "needs a key".
6. Version 1 still lists `keys/v1/`, normally empty, and stops at any record that opens with a key it holds (hook 3).

The record is one authenticated object in place of these, and what a later rotation extends. Under question 1 (a), (b) undoes decided rules (below).

**Options.**

- **(a) Records in the bucket.** Lasting: kind 3 (and kind 4 under rotation) and the rules for finding keys. Effort: as drafted. Runtime: one listing and one `GET` per key at start.
- **(b) Keychain only.** Lasting under question 1 (b): rules 1 to 6 and a password-manager copy of each remote's key. Under question 1 (a): also item attributes for how keys relate, a code to save for every key, and no rotated-out stop. Effort: less engine code. Runtime: one listing of `keys/v1/` at start.

**Edge cases that separate them.**

- After a move, the iPad holds `K1` and `K2` for one graph id. Under (a) the listed record names `K2`. Under (b) the entry does; in a remote still empty, or when two devices restore into it at once, only the entry decides.
- After the move, the thief with `K1` and a token writes into the new remote: junk under (a) because `K1` has no listed record; under (b) junk only through rule 1.
- A backup from before the move replaces the new remote: (a) stops with `remote lost its keys` (hook 7); under (b) rule 1 keeps devices on `K2` and the copied objects count as junk.
- Under question 1 (a) only: a rotated-out device can't be told to stop (decisions:292), so it keeps sealing new edits with a replaced key; after iCloud Keychain is reset everywhere, (a) needs one saved code and (b) one per key; a family member's device or a later Linux build reads all history from one code only under (a).

**Decisive premise.** Under question 1 (b), rotation stays addable without records, as long as version 1 lists `keys/v1/` and stops at any record that opens with a key it holds (hooks 2 and 3 without records). A later program's first rotation writes `K1`'s record with the name key derived from `K1`, which is the first-key rule version 1 already uses, and `K2`'s record inheriting it, so nothing stored is renamed. A version-1 device holding either key finds a record that opens and stops before it could name anything with `K2`'s own derived name key. So the choice is whether one authenticated record per remote is simpler than rules 1 to 6. Under question 1 (a), records are needed: the rotated-out stop (decisions:292) and recovery from one code outside iCloud (decisions:288, answer 1) both read them. Checked against the specification, not modelled.

### 3. One Keychain item per key (needs only a yes)

**Changing it later** takes a migration of Keychain items that older programs on other devices wouldn't follow, since they look up `<graph id hex>.<key id hex>` accounts (encryption.md:242).

**Question.** Is each graph key one iCloud Keychain item of its own, never updated, rather than one item per graph holding all its keys? It is needed under every answer to question 1, since a move gives one graph id a second key. (part of `rotation-confirmation`)

**Recommendation: yes.** Since an item is never updated, iCloud Keychain never has two versions of one item to reconcile (encryption.md:246).

**Options.**

- **(a) One item per key** (the specification). Lasting: an item per key, add-only. Effort: as drafted. Runtime: none; the number of items costs the owner nothing (decisions:288, answer 2).
- **(b) One item per graph, holding a list.** Lasting: an item updated at every key change. Effort: about the same. Runtime: none.

**Edge cases that separate them.** Two devices starting keys at once write different lists under one account under (b), and one may overwrite the other and lose a key. An update reaches every copy (`SecItem.h`, caveats of `kSecAttrSynchronizable`).

**Decisive premise.** How iCloud Keychain settles two different writes to one item isn't documented in the SDK headers (not checked elsewhere). (a) never depends on it.

### 4. How blobs are named

**Changing it later** takes a new format version: blob names are permanent, so a change means `blobs/v2/` and uploading every blob again, or readers trying both forms for good. Option (c) adds a field to every set-data that names a blob, so it can only come before the freeze.

**Under question 1 (b) or (c)** a remote has one key, so (a) and (b) coincide and the rotation edge cases go. The choice is then a keyed name or a random id, and the recommendation stays a keyed name.

**Question.** Should a blob's name be a keyed hash of its content hash under one name key shared by every key of a chain, so that names survive rotations; under a name key of each graph key's own; or a random id that each set-data carries? (`blob-names`)

**Recommendation: (a), one name key per chain,** with rotations refused on a rotated-out device, so that names really never change at a rotation. One name per blob, and no name rules at rotations. It gives up the blobs stranded by a restore after the bucket lost its key records (below), and lets a holder of a replaced key with a later copy confirm whether a guessable file was stored after the rotation, which under the owner's threat model needs a stolen device and a later bucket leak.

**Example.** After the iPhone's theft the Mac rotates from `K1` to `K2`. A week later `mg` on the iPad gives a node the hash of a 3 MB photo uploaded in March. Under (a) the `HEAD` finds the photo and nothing is uploaded. Under (b) its name under `K2`'s name key is new, so the iPad uploads it again or first checks a name per key. Under (c) the set-data copies the photo's id and the `HEAD` finds it, so the provider sees the reuse just as under (a). The thief, holding `K1`'s name key and a public PDF, can see under (a) whether and when the owner stored that PDF, after the rotation too, and under (b) or (c) cannot.

**Options.**

- **(a) One name key per chain** (the specification). Lasting: one name per blob, one `HEAD`, one `GET`, one rule for collection; names change only when a restore starts a new name key, and readers then try the other name keys they know (encryption.md:40-44). Effort: least. Runtime: none.
- **(b) A name key per graph key.** Lasting: after a rotation a blob has a name per key, so writers upload reused blobs again or check every name, readers try each key's name, collection deletes every name, segment and snapshot names change at rotations, and compaction's rule for equal segments under a replacing key decides after every rotation (compaction-and-snapshots.md:60, 68). Effort: rules in those five places. Runtime: a 404 per newer key when reading an old blob, and uploads of reused blobs again after each rotation (how many is not measured).
- **(c) A random 16-byte id in each set-data that names a blob.** Lasting: a permanent field, also in snapshots; a local map from hash to id; `mg`, `sd p`, `swd p`, `split` and restores copy the id; the same file imported on two devices becomes two objects. Segments and snapshots still need name keys. What it hides from the provider beyond (a) is only that two devices stored the same content independently; a reuse that copies the id checks and fetches that id, as (a) does. Effort: a format change in both implementations. Runtime: about 18 bytes per set-data, about 424 KB of log for the 23,549 blob-backed files of the owner's `pictures` graph (25,464 files, 1,915 of them inline: decisions:164).

Unkeyed names, as in the prototype, are excluded by a decision (decisions:286).

**Edge cases that separate them.**

- Reuse after a rotation, as in the example.
- Someone with a token deletes everything under `keys/v1/`, and the Mac, holding `K1` and `K2`, restores. With no record listed, neither key counts as the graph's, so the Mac has no current key and the restore starts `K3`. A name key is known only from a record or from the first key, and the Mac can't tell which of its items was first, so `K3` gets a name key of its own (encryption.md:40, 208). Under (a), blobs still in the bucket under the old names are then not found again, although their keys are held. Under (b) readers find them by trying each older key's own name. Under (c) the set-data's ids find them.
- A rotation started on a rotated-out device, such as the iPad before `K2` arrives: under (a) as written its key gets a name key of its own (encryption.md:184), so names change at that rotation and readers must try two name keys, unless such a rotation is refused. Under (b) names change at every rotation anyway. Under (c) blob names don't depend on keys.
- Two devices import the same file: one object under (a) and (b), two under (c).
- Collection: one name under (a), one per key under (b), every id for the hash under (c).

**Decisive premise.** What (a) reveals beyond (b) needs a replaced key and a copy of the listing taken after the rotation. Since the thief's token is revoked first (encryption.md:270), that takes a bucket leak, and they already hold every blob uploaded before (encryption.md:315). Between (a) and (c), the whole question under question 1 (b): keyed names show the provider when an upload reuses a stored blob (encryption.md:300), and (c) shows the same except for independent duplicates across devices. Checked against the specification, the decision log and the prototype's upload code. Not measured: how many blobs are reused after a rotation, or how often two devices import the same file.

### 5. Random or content-derived salts

**Changing it later** costs nothing under (b), if version-1 readers never check how a salt was made (encryption.md:77-86): later writers could switch to content salts without a format version. Under (a), if version-1 readers check that salts are content-derived, moving to random salts takes a new envelope version; if they don't check, either direction is free. (c) changes names, which takes a format version.

**Under question 1 (b) or (c),** the status guesses after a rotation (first edge case) go away, and the recommendation stays.

**Question.** Should every write be sealed under a fresh random salt, or under a salt computed from the content, so that writing the same plaintext twice gives the same bytes? Names come from keyed hashes of the content either way. (`random-or-deterministic-sealing`)

**Recommendation: (b), random salts, with readers that don't check how a salt was made.** One salt rule, and no safety rule on writers. It gives up only an unchanged ETag when a status is rewritten without a change, which writers avoid anyway.

**Options.**

- **(a) Content salts** `hmac(N, kind ‖ content)` for segments, snapshots, statuses and the directory, and `hmac(N, 2 ‖ H)` for blobs (encryption-v2.md:83-89). Lasting: a salt rule per kind, and the hash check while sealing a blob (encryption.md:107) becomes a safety rule: if the file changes between hashing and sealing, its salt still comes from the old hash, so one key and nonce would seal two plaintexts (see "Why a key and nonce must never repeat"). Effort: about the same as (b), since nothing is built; the test vectors differ. Runtime: none. An unchanged status keeps its ETag on R2 and S3 (not checked), not on Azure (object-storage.md:59). A variant keyed per graph key stops the status guesses after a rotation but keeps both rules, so it is left out.
- **(b) Random salts everywhere** (the specification). Lasting: one rule; the hash check only keeps wrong content out. Effort: as drafted. Runtime: none. A later resumable upload of a large segment must store its 32-byte salt to reproduce the bytes (object-storage.md:95).
- **(c) Random names too, for segments and snapshots.** Lasting: duplicate segments after retries and concurrent compactions, a tiebreak between two compactors' outputs for one block that orders them strictly only within one key, and duplicate snapshots from concurrent builders. Effort: those three rules. Runtime: duplicate objects until compaction removes them, and a second snapshot upload when two builders meet. It hides nothing more than (b), since seq ranges are in the names anyway.

**Edge cases that separate them.**

- A status after a rotation, for example `[1, G, iPad, 4812, [[Mac, 9301], [iPad, 4812]], "iPad", "Nodal 1.0, iPadOS 27.1", null]`. Under (a), with a name key that survives rotations, the thief tries guesses until one gives the salt in the header. The listing already shows seq ranges (encryption.md:297), so this adds the version vector, the name and the program text.
- A blob file damaged or changed in place between hashing and sealing: (a) is safe only with the check; (b) is safe without it.
- A retried upload: equal bytes under (a), different bytes under (b). The ranged-fetch rule (encryption.md:111) is needed under both, since two compactors on either side of a rotation write one name with different bytes (compaction-and-snapshots.md:41).

**Decisive premise.** Nothing in the protocol needs equal bytes: the specification already allows different bytes under one name (object-storage.md:34), and no rule compares ciphertexts. Checked against the specification. Not checked: that R2's ETag for a single `PUT` is an MD5 of the bytes.

## Part 3: Later questions, which follow from the answers

Ask these only if question 1 is answered (a).

### 6. Key records carry the older keys

**Changing it later** takes a new key record format, since field 4 is permanent (encryption.md:117, 125). Moot under question 1 (b) or (c): a record has four fields and a restore into an empty remote lists no older keys.

**Question.** Should each key record carry the older keys themselves, sealed under the new key, so that whoever holds the newest key reads the whole history, or only their ids, with every device reading old objects with old keys from its own Keychain? (part of `rotation-confirmation`)

**Recommendation: keep the keys in the record** (the specification). One key code then recovers the whole history, and nobody gets a key that iCloud Keychain wouldn't give them.

**Example.** After rotations to `K2`, `K3` and `K4`, the owner sets up a new iPad, and iCloud Keychain delivers `K4` first. Under (a) the iPad backfills the full log at once through `K4`'s record (encryption.md:235); under (b) segments under `K1` to `K3` need a key until each item arrives. If iCloud Keychain is later reset everywhere and only `K4`'s code was saved, under (a) the code opens everything (encryption.md:260); under (b) every blob no device holds under `K1` to `K3` is lost.

**Options.**

- **(a) Older keys in field 4.** Lasting: a field with key material, and reading through it is transitive (encryption.md:166). Effort: as drafted. Runtime: 52 bytes per older key per record.
- **(b) Ids only.** Lasting: every device needs every key item, and recovery outside iCloud needs a code per key. Effort: slightly less. Runtime: 17 bytes per older key per record, and backfills that wait for each item.

**Edge cases that separate them.** The delivery order and the saved code, as in the example. A restore after the bucket lost its records: under (a) the new record carries every held key, so they count as the graph's again (encryption.md:182, 208); under (b) only devices holding the items can match them to the listed ids.

**Decisive premise.** iCloud Keychain carries every key item to every device and nothing deletes them (encryption.md:244, 250), so (a) exposes nothing new; the owner wants a way outside iCloud kept possible (decisions:288, answer 1), which (a) meets with one code. Not verified: that a device removed from the Apple account stops receiving items (encryption.md:248).

### 7. Supersession records

**Changing it later** takes a format version: kind 4 and its name are permanent (encryption.md:145), and version-1 readers learn that they are rotated out from these records. Settled as (a) under question 1 (b), where version 1 reads kind 4 as a hook; moot under (c).

**Question.** A device holding the old key but not yet the new one must stop uploading (decisions:292). Should it learn of the rotation from a note sealed with the old key, or from seeing a key record it cannot open? (part of `rotation-confirmation`)

**Recommendation: keep supersession records** (the specification), though it is close. The stop then comes only from a record sealed with a key the device holds. A token holder can stop every device either way: under (a) by deleting the key records (encryption.md:165), undone by a restore; under (b) by planting one file, undone by deleting it. The cost of (a) is one object kind and one step when a key starts.

**Options.**

- **(a) Supersession records.** Lasting: kind 4, its `.next-` name, a step when a key starts (encryption.md:185), and ignoring one whose new key has no listed record (encryption.md:147). Effort: as drafted. Runtime: one small object per held key per rotation.
- **(b) None.** A device that lists a key record it can't open, which no record it can open names as older or lost, stops uploading until that key arrives. Lasting: one rule with one exception. Effort: less. Runtime: none, apart from the stops below.

**Edge cases that separate them.**

- Someone with a token but no key puts a file at `keys/v1/<random>.key`: under (a) it is ignored unless an object names that id; under (b) every device stops uploading until someone deletes it.
- Two rotations at once: under (a) both devices keep uploading; under (b) each stops until the other's key arrives, usually minutes.
- A restore under a new key on the Mac while the iPad holds only the old key (encryption.md:219): under (a) the iPad goes on writing objects the Mac's side passes over; under (b) it stops and its edits wait, which loses nothing.

**Decisive premise.** The specification's rule that bytes that don't authenticate lead only to "junk" or "needs a key" and never change keys (encryption.md:88, 173). If the owner accepts that an unauthenticated file may stop syncing, since availability isn't protected anyway (encryption.md:310), (b) saves a kind and wins. Checked against the specification only.

### 8. Which key wins after two key starts at once

**Changing it later** costs nothing: readers accept every key in the chain of a held key, whatever the current key (encryption.md:166, 196). Moot under question 1 (b) or (c): a remote lists one record, and a second that opens stops uploads.

**Question.** After two rotations or restores start keys at once, which key do devices write with: the larger key id, or a third key that the first device holding both starts, replacing both? (part of `rotation-confirmation`)

**Recommendation: the larger key id** (the specification). The graph keeps two branches until the next rotation, so a code of one doesn't open the other's objects (encryption.md:260).

**Options.**

- **(a) Larger key id.** Lasting: one comparison (encryption.md:168). Effort: as drafted. Runtime: none.
- **(b) A key that replaces both.** Lasting: a key started without a user action, and (a) still as a tiebreak, since two devices can converge at once. Effort: a trigger and its tests. Runtime: one more key item and record per fork.

**Edge cases that separate them.** A key code saved after the fork, as above. If the iPad writes `K3`'s record after `K2`'s is listed but before `K2` reaches it, `K3`'s record lists `K2` as lost (encryption.md:183), so `K3` wins under both options whatever the ids; devices lacking `K2` pass over its objects without a notice (encryption.md:94), and `K3`'s code never opens them (Problems found 1).

**Decisive premise.** Devices that disagree about the current key cost only delays, since every key stays readable once its item arrives (encryption.md:196, 201). Checked against the specification only.

### Parts that need no question

**Rotation goes forward only.** The owner's answers of 2026-12-06 settle it: no refusal of old-key objects (decisions:293), no re-encryption of old segments (decisions:294), and compaction never touches blobs (blobs.md:100). Under question 1 (b) or (c), these answers wait until rotation is added.

## Problems found in the specification

1. **Lost keys outside restores.** encryption.md:137 and 183 say only a restore lists lost keys. But step 1 of starting a key lists every record the engine can't open, so a rotation that runs while another new key's record is listed and not yet held lists that key as lost: with two rotations close together, or when a rotated-out device rotates, which nothing forbids. The later key then replaces the other whatever the ids, so the larger-id rule (encryption.md:201) doesn't decide, and devices pass over the other key's objects without a notice (encryption.md:94).
2. **Names at a rotation from a rotated-out device.** Such a device has no current key (encryption.md:169), so a key it starts gets a name key of its own (encryption.md:184), and names change at that rotation, contrary to encryption.md:39.
3. **Chunk size.** open-questions.md:115 (`envelope-and-derivations`) still lists the chunk size as open; the owner decided it (decisions:285).
4. **Heads.** encryption.md:293 says that without a key nobody learns a head, but segment names give seq ranges (encryption.md:297), from which heads can mostly be inferred.
5. **The reason for random salts.** encryption-v2.md:315 and 417 say content salts let a thief follow how much each device writes, which the listing shows already; what they add is the version vector, the device name and the program text.

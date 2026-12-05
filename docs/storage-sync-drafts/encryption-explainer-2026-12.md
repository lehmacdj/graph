# Encryption, names and rotation: an explainer and the questions of 2026-12

This note explains how the specification encrypts and names objects and how it replaces a graph's key, and then asks the owner the open questions `blob-names`, `random-or-deterministic-sealing` and `rotation-confirmation`. The specification ([storage-sync-next.md](../storage-sync-next.md)) states the rules; where this note differs from it, the specification wins. It replaces the [rotation explainer](encryption-rotation-explainer.md) and [encryption-v2](encryption-v2.md) Part 10 as the background for these questions.

Citations such as `encryption.md:50` are file and line in `docs/storage-sync-next/`. `decisions:285` is a line of `docs/storage-sync-decisions.md`. Code paths are relative to the repository. An agent wrote this note on 2026-12-06, and a second agent checked that each cited source establishes its premise; its nine findings are fixed here.

## Part 1: Explainer

### How an object is encrypted

**The graph key.** Each graph has a graph key: 32 random bytes, made on one device and carried to the others by iCloud Keychain, never seen by the provider (encryption.md:19, 239-244). A graph starts with one key and gains one at every rotation and at every restore that starts a key (encryption.md:21).

**Derived keys.** From a graph key `K` and the 16-byte graph id `G`, HKDF-SHA256 derives the **key id** (16 bytes, which names the key in headers, object names and Keychain accounts and reveals nothing about it) and the **encryption key** `E` (encryption.md:23-26). Each key also has a 32-byte **name key** `N`, which its key record carries (encryption.md:30). The first key's name key is derived from that key, and a key made by a rotation inherits the name key of the keys it replaces, so names don't change at a rotation (encryption.md:38-39), except when a rotated-out device rotates (Problems found, 2). That inheritance is open (`blob-names`).

**The envelope.** Every object in the bucket is an envelope (encryption.md:57-71). A 53-byte header holds the magic `gso`, the envelope version 1, the kind, the key id and a 32-byte salt. The object key is `hmac(E, kind ‖ salt)`. The content is preceded by its 8-byte length, padded with Padmé, and cut into chunks of 64 KiB, a size the owner made permanent (decisions:285). Each chunk is sealed with ChaCha20-Poly1305 under the object key, with the chunk index and a last-chunk flag as the nonce and the header as associated data. For example, a 3,000,000-byte photo taken on the iPhone is framed to 3,000,008 bytes, padded to 3,014,656, sealed as 46 chunks, and stored as 3,015,445 bytes.

**Salts.** In the text, every write draws a fresh random salt, whatever the kind, so each write has its own object key and sealing the same content twice gives different bytes (encryption.md:50-53). This is open (`random-or-deterministic-sealing`).

**Opening.** A reader checks the magic, version, kind and key id, opens every chunk, checks the padding, and finally checks the name against the opened content (encryption.md:77-84). It never tries keys: the header names the one to use (encryption.md:88). If the reader lacks that key but a key record with that id is listed, the object **needs a key**: it is not used, not counted invalid, and read again when the reader's keys change (encryption.md:82, 90-99).

### How objects are named

| Object | Name | Source |
|---|---|---|
| segment | `ops/v1/<device>/<seq end>-<seq start>-<tag prefix>.seg`, the prefix being the first 16 bytes of the content tag `hmac(N, 1 ‖ plaintext)` | object-storage.md:13, 23; encryption.md:32 |
| blob | `blobs/v1/<blob tag>`, the tag being `hmac(N, 2 ‖ H)`, with `H` the BLAKE3 hash | object-storage.md:14; encryption.md:33 |
| snapshot | a directory named by the total and the vv tag `hmac(N, 9 ‖ V)`, files by their content tag prefix | object-storage.md:19-20; encryption.md:34 |
| key record | `keys/v1/<key id>.key` | object-storage.md:15 |
| supersession record | `keys/v1/<old key id>.next-<new key id>` | object-storage.md:16 |
| status, directory | by role: `devices/v1/<device>`, `devices/v1/directory` | object-storage.md:17-18 |

A content-named object's name never holds two different plaintexts, although the bytes under it may differ (object-storage.md:31-34). Statuses and the directory are overwritten in place, always with a conditional write (object-storage.md:35, 72). A blob's tag depends on the content only through `H`, so a device computes the name from the set-data alone, and it is keyed so that the provider cannot test whether it holds a file it can guess (encryption.md:33). The prototype today names blobs by their raw hash (`Nodal/GraphKit/Sources/GraphSync/Segment.swift:186`); neither implementation has any encryption code yet.

### What a rotation does

Say the owner's iPhone is stolen. The graph's only key is `K1`. The order is: revoke the iPhone's bucket token, remove the iPhone from the Apple account, rotate from a remaining device, and retire the iPhone's device id (encryption.md:268-273).

On the Mac, "Replace this graph's key" runs as a recovery does (encryption.md:192):

1. The local step generates `K2` and stores its Keychain item: service `io.github.lehmacdj.graph.key`, account `<graph id hex>.<K2 id hex>`, synchronizable, readable after first unlock (encryption.md:242-244). Only then does it record `key_pending`. If the item can't be stored, nothing changes (encryption.md:177).
2. The engine writes `K2`'s **key record**, sealed with `K2`: the graph id, `K2`'s id, the inherited name key `N`, the older keys `[[K1 id, K1]]` and no lost keys (encryption.md:117-126, 181-184). It writes with `If-None-Match: *`, and records are never replaced (encryption.md:151).
3. It writes the **supersession record** `keys/v1/<K1 id>.next-<K2 id>`, sealed with `K1`. It holds `[1, G, K1 id, K2 id]` and no key material (encryption.md:145-147, 185).
4. It clears `key_pending`, and from then on seals everything with `K2` (encryption.md:168, 186). A key's record therefore exists before any object sealed with it (encryption.md:188).

The iPad keeps writing with `K1` until it notices the rotation: at its next start or format check, or when it fetches an object sealed with `K2`, such as the Mac's next status (encryption.md:194). It then finds its keys (encryption.md:155-171). Its held keys are the Keychain items whose record is listed and opens. It can read with those and, transitively, the older keys their records list. A held key is superseded when a record it can open says so, and the current key is the held key with the largest id among those not superseded.

- If iCloud Keychain has delivered `K2`, the iPad's current key is `K2`.
- If not, the iPad is **rotated out**: it stops uploading, writes no status and compacts nothing; its edits wait locally, and it applies others' segments only through the heads it last read (encryption.md:169-171; compaction-and-snapshots.md:39). The owner decided this on 2026-12-06 (decisions:292). It reads its Keychain again at every discovery (encryption.md:161).

What the iPad uploaded under `K1` before it noticed stays valid; no reader refuses an object because a replaced key sealed it (encryption.md:196; decisions:293). Nothing is re-encrypted on purpose: old segments stay under `K1`, an ordinary merge seals its output with the compactor's current key, and blobs stay under the key that first sealed them (encryption.md:198; decisions:294). Names do not change, so a blob uploaded before the rotation is found and not uploaded again when a later change reuses it. Key items are never deleted automatically, since deleting a synchronizable item deletes it on every device (encryption.md:250; the SDK's `SecItem.h`, caveats of `kSecAttrSynchronizable`).

**Two rotations at once** (encryption.md:201). The owner presses "Replace" on the Mac and on the iPad in the same minute, so the Mac makes `K2` and the iPad makes `K3`. The bucket holds two records, each listing `K1`, and two supersession records from `K1`. The Mac holds `K1` and `K2`: `K1` is superseded, `K2` is not, so it writes with `K2`. The iPad writes with `K3`. Objects sealed with the key a device lacks need a key, so their changes are delayed, not lost. Once each device holds both, every device takes the larger key id, and both stay readable. That holds only if neither record was written after the other was listed; otherwise the later key wins (Problems found, 1). A saved key code of `K3` does not open `K2`'s objects until a later rotation replaces both (encryption.md:260). There is one Keychain item per key, so an item's data is a function of its account, and no two devices ever write different data under one account (encryption.md:246).

### Deterministic names and deterministic bytes

**Deterministic names** means that equal plaintext gives equal object names. **Deterministic bytes** means that equal plaintext gives equal ciphertext. The text has the first and not the second: names come from keyed hashes of the content, and every salt is random.

The design relies on deterministic names here:

- **Finding a blob.** A set-data holds only the hash and size. The name computed from `H` is the only index (encryption.md:33; blobs.md:93).
- **Dedup of blobs.** The same content on two nodes is one blob (blobs.md:3). Before uploading a segment, the engine checks each referenced blob's name with `HEAD` and skips those present (discovery-and-upload.md:73), as the prototype does today (`SyncEngine.swift:976-982`). `mg` gives the survivor a set-data with the same hash (commands-that-rearrange-facts.md:71), so it uploads nothing.
- **Repairs and collection.** Blob repair lists `blobs/v1/` once and compares it with names computed from hashes (blobs.md:44). `ge blob gc` deletes by name (blobs.md:106).
- **Idempotent uploads.** A retried upload writes the same names, so a crash between `PUT` and recording leaves no duplicate (discovery-and-upload.md:69; copies-and-device-identity.md:67). The segment named by `uploaded_key` is known to be the engine's own upload, so a normal start fetches no segment (copies-and-device-identity.md:63).
- **Compaction and snapshots.** Two compactors of one block write one name (compaction-and-snapshots.md:41), and a deletion needs a differently named segment (compaction-and-snapshots.md:56). Builders of the same snapshot meet in one directory (compaction-and-snapshots.md:143).

Restores and comparisons rely on neither. A restore compares operations by the same-operation rule and uploads each operation that no valid listed segment holds (rebuilding-and-recovery.md:61, 63). Nothing relies on equal bytes: the text already allows different bytes under one name (object-storage.md:34; compaction-and-snapshots.md:41), and ranged fetches carry `If-Match` so that two writes can't mix (encryption.md:111).

### Who can learn what

**The provider,** and anyone who gets a copy of the bucket, sees the graph id and device ids, each segment's seq range and upload time, snapshot totals, when statuses change, sizes rounded up by Padmé, who fetches what and when, which stored blob an upload reused, and the key id in every header, so how many rotations there were and when (encryption.md:295-301). It cannot learn labels, node ids, edges, content, blob hashes, device names or version vectors, and it cannot forge or splice an object; it can delete objects (encryption.md:293). The same file in two graphs has unrelated names (encryption.md:303).

**A holder of a replaced key,** such as the iPhone's thief who later gets a copy of the bucket, reads everything sealed with `K1`: everything before the rotation, what lagging devices sealed with `K1` afterwards, and every blob first uploaded before the rotation, even when later changes reuse it (encryption.md:315). They also hold the name key, so they can compute the name of a file they can guess and see whether and when it was uploaded, after the rotation too (encryption.md:313). They cannot test guesses of a status or of the directory, since those carry no keyed hash under random salts (encryption.md:53). If the iPhone's token still worked, they could also delete objects and write segments and statuses under `K1` that every device accepts (encryption.md:315). Two of these points depend on open questions: names surviving rotations (`blob-names`) and random salts.

**A stranger** with no key learns nothing unless they get the bucket's contents, and then learns what the provider does. With a bucket credential but no key, they can delete objects, put back an older status, put junk under any name, raise a false `key needed`, and delete the newest key record, which stops the engines that wrote with it (encryption.md:317-322).

## Part 2: The questions

They follow the order of the specification's open questions. `rotation-confirmation` bundles five decisions; three have a real alternative and are asked as questions 3 to 5, one needs only a yes (question 6), and one is settled by the owner's answers ("Parts that need no question").

### 1. How blobs are named

**Changing it later** takes a new format version: blob names are permanent, so a change means `blobs/v2/` and uploading every blob again, or readers trying both forms for good. Option (c) adds a field to every set-data that names a blob, so it can only come before the freeze.

**Question.** Should a blob's name be a keyed hash of its content hash under one name key shared by every key of a chain, so names survive rotations; under a name key of each graph key's own; or a random id that each set-data carries? (`blob-names`)

**Recommendation: (a), one name key per chain,** with rotations refused on a rotated-out device so that names really never change at a rotation. One name per blob, and no name rules at rotations. It gives up blobs whose records were lost with no current key (the restore case below), and hiding, from a holder of a replaced key with a later copy of the listing, whether a file they can guess was uploaded after the rotation.

**Example.** After the iPhone's theft the Mac rotates from `K1` to `K2`. A week later `mg` on the iPad gives a node the hash of a 3 MB photo uploaded in March. Under (a) the `HEAD` finds the photo and nothing is uploaded. Under (b) its name under `K2`'s name key is new, so the iPad uploads it again or first checks a name per key. Under (c) the set-data copies the photo's id, and the `HEAD` finds it. The thief, holding `K1`'s name key and a public PDF, can see under (a) whether and when the owner stored that PDF, after the rotation too, and under (b) or (c) cannot.

**Options.**

- **(a) One name key per chain** (the text). Lasting: one name per blob, one `HEAD`, one `GET`, one rule for gc; names change only when a restore starts a new name key, and readers then try the other name keys they know (encryption.md:40-44). Effort: least. Runtime: none.
- **(b) A name key per graph key.** Lasting: after a rotation a blob has a name per key, so writers upload reused blobs again or check every name, readers try each key's name, gc deletes every name, segment and snapshot names change at rotations, and compaction's "a key that replaces" clause decides after every rotation (compaction-and-snapshots.md:60, 68). Effort: rules in those five places. Runtime: a 404 per newer key when reading an old blob, and uploads of reused blobs again after each rotation (how many is not measured). It hides only that old content is in use again; the thief can already read the copy from before the rotation.
- **(c) A random 16-byte id in each set-data that names a blob.** Lasting: a permanent field, also in snapshots; a local map from hash to id; `mg`, `sd p`, `swd p`, `split` and restores copy the id; the same file imported on two devices becomes two objects. No blob name depends on a key, but segments and snapshots still need name keys. Effort: a format change in both implementations. Runtime: about 18 bytes per set-data, about 424 KB of log for the 23,549 blob-backed files of the owner's `pictures` graph (25,464 files, of which 1,915 are inline: decisions:164).

Unkeyed names, as in the prototype, are excluded by a decision (decisions:286).

**Edge cases that separate them.**

- Reuse after a rotation, as in the example.
- A restore whose bucket lost every key record, on a device with no current key: under (a) the new key gets a name key of its own, and blobs under the old names are not found again although their keys are held (encryption.md:208). Under (b) each held key gives its own names, so readers find them by trying each older key's name. Under (c) they are found.
- A rotation started on a rotated-out device, such as the iPad before `K2` arrives: under (a) as written it gets a name key of its own (encryption.md:184), so names change at that rotation and readers must try two name keys, unless such a rotation is refused. Under (b) names change at every rotation anyway. Under (c) blob names don't depend on keys.
- Two devices import the same file: one object under (a) and (b), two under (c).
- Collection: one name under (a), one per key under (b), every id for the hash under (c).

**Decisive premise.** What (a) reveals beyond (b) needs a replaced key and a copy of the listing taken after the rotation. The lost-device procedure revokes the thief's credential before the rotation (encryption.md:270, 275), so the thief also needs a breach at the provider, and they already hold every blob uploaded before it (encryption.md:315). If the owner wants to hide from such a thief that a guessable file was stored after a rotation, (b) or (c) wins. Checked against the specification, the decision log and the prototype's upload code. Not measured: how many blobs are reused after a rotation.

### 2. Random or content-derived salts

**Changing it later** costs nothing under (b): readers never check how a salt was made (encryption.md:77-86), so later writers could switch to content salts without a format version. A version-1 reader that checked content salts would need a new envelope version to stop. (c) changes names, which takes a format version.

**Question.** Should every write be sealed under a fresh random salt, or under a salt computed from the content, so that writing the same plaintext twice gives the same bytes? Names come from keyed hashes of the content either way. (`random-or-deterministic-sealing`)

**Recommendation: (b), random salts, with readers that don't check how a salt was made.** One salt rule, and no safety rule on writers. It gives up only an unchanged ETag when a status is rewritten without a change, which writers avoid anyway.

**Options.**

- **(a) Content salts** `hmac(N, kind ‖ content)`, keyed with the name key (encryption-v2.md:88), for segments, snapshots, statuses and blobs. Lasting: a salt rule per kind, and the hash check while sealing a blob (encryption.md:107) becomes a safety rule: if the file changed between hashing and sealing, one key and nonce would seal two plaintexts. Effort: about the same as (b), since nothing is built; the test vectors differ. Runtime: none. An unchanged status keeps its ETag on R2 and S3 (not checked), not on Azure (object-storage.md:59). A variant keyed per graph key instead of with `N` would stop the status guesses after a rotation, but it keeps the per-kind rules and the safety rule and gains nothing over (b), so it is left out.
- **(b) Random salts everywhere** (the text). Lasting: one rule; the hash check only keeps wrong content out. Effort: as drafted. Runtime: none. A later resumable upload of a large segment must store its salt to reproduce the bytes (object-storage.md:95): 32 bytes.
- **(c) Random names too, for segments and snapshots.** Lasting: duplicate segments after retries and concurrent compactions, a compaction tiebreak that is a strict order only within one key, and duplicate snapshots from concurrent builders. Effort: those three rules. Runtime: duplicate objects until compaction removes them, and a second snapshot upload when two builders meet. It reveals nothing more than (b), since seq ranges are in the names anyway.

**Edge cases that separate them.**

- A status after a rotation, for example `[1, G, iPad, 4812, [[Mac, 9301], [iPad, 4812]], "iPad", "Nodal 1.0, iPadOS 27.1", null]`. Under (a), with a name key that survives rotations, the thief tries guesses until one gives the salt in the header. The listing already shows seq ranges (encryption.md:297), so this adds the version vector, the name and the program text.
- A blob file damaged or changed in place between hashing and sealing: (a) is safe only with the check; (b) is safe without it.
- A retried upload: equal bytes under (a), different bytes under (b). The ranged-fetch rule (encryption.md:111) is needed under both, since two compactors on either side of a rotation write one name with different bytes (compaction-and-snapshots.md:41).

**Decisive premise.** Nothing in the protocol needs equal bytes: the text already allows different bytes under one name (object-storage.md:34) and no rule compares ciphertexts. Checked against the specification. Not checked: that R2's ETag for a single `PUT` is an MD5 of the bytes.

### 3. Key records carry the older keys

**Changing it later** takes a new key record format, since field 4 is permanent (encryption.md:117, 125).

**Question.** Should each key record carry the older keys themselves, sealed under the new key, so that whoever holds the newest key can read the whole history? Or only their ids, with every device reading old objects with old keys from its own Keychain? (part of `rotation-confirmation`)

**Recommendation: keep the keys in the record** (the text). It makes one key code enough to recover the whole history. It gives no one a key that iCloud Keychain wouldn't give them anyway.

**Example.** After rotations to `K2`, `K3` and `K4`, the owner sets up a new iPad. iCloud Keychain delivers `K4` first. Under (a) the iPad backfills the full log at once through `K4`'s record (encryption.md:235); under (b) segments under `K1` to `K3` need a key until each item arrives. If iCloud Keychain is later reset everywhere and only `K4`'s code was saved, under (a) the code opens everything (encryption.md:260); under (b) every blob no device holds under `K1` to `K3` is lost.

**Options.**

- **(a) Older keys in field 4.** Lasting: a field with key material, and "can read with" is transitive (encryption.md:166). Effort: as drafted. Runtime: 52 bytes of CBOR per older key per record.
- **(b) Ids only.** Lasting: a list of ids; every device needs every key item, and recovery outside iCloud needs a code per key. Effort: slightly less. Runtime: 17 bytes per older key per record, and backfills that wait for each item.

**Edge cases that separate them.** The delivery order of key items and the saved code, as in the example. A restore after the bucket lost its key records: under (a) the new record carries every unrecorded item, so they count as graph keys again (encryption.md:182, 208); under (b) devices match their items against the listed ids, which works only where they hold the items.

**Decisive premise.** iCloud Keychain carries every key item to every device, and nothing deletes them (encryption.md:244, 250), so (a) exposes nothing new. The owner wants another way than iCloud Keychain to stay possible (decisions:288, answer 1), which (a) meets with one code. Not verified: that a device removed from the Apple account stops receiving items (encryption.md:248).

### 4. Supersession records

**Changing it later** takes a format version: kind 4 and its name are permanent (encryption.md:145; object-storage.md:16), and version-1 readers decide that they are rotated out from these records.

**Question.** A device holding the old key but not yet the new one must stop uploading (decided, decisions:292). Should it learn of the rotation from a note sealed with the old key, or from seeing a key record it cannot open? (part of `rotation-confirmation`)

**Recommendation: keep supersession records** (the text). Without a key, someone with a credential can then stop only the engines that wrote with the newest key, by deleting its record (encryption.md:322); under (b) one planted file stops every device. The cost is one object kind and one step when a key starts.

**Options.**

- **(a) Supersession records.** Lasting: kind 4, the `.next-` name, step 2 of starting a key (encryption.md:185), and ignoring a record whose new key has no listed record (encryption.md:147). Effort: as drafted. Runtime: one small object per held key per rotation.
- **(b) No supersession records.** A device that lists a key record it cannot open, and that no record it can open names as older or lost, stops uploading until that key arrives. Lasting: one rule with one exception, no kind 4. Effort: less. Runtime: none, apart from the stops in the edge cases below.
- Writing on with the old key is excluded by the decision above.

**Edge cases that separate them.**

- Someone with a credential but no key puts a file at `keys/v1/<random>.key`. Under (a) it is ignored unless an object names that id. Under (b) every device stops uploading until someone deletes the file.
- Two rotations at once: under (a) both devices keep uploading; under (b) each stops until the other's key arrives, usually minutes.
- A restore under a new key on the Mac while the iPad holds only the old key (encryption.md:219): under (a) the iPad goes on writing objects the Mac's side passes over; under (b) it stops and its edits wait, which loses nothing.

**Decisive premise.** Under (a), a file that does not authenticate can neither supersede a key nor change the current key (encryption.md:173), so a credential without a key stops only some engines (encryption.md:322); under (b) it stops all of them. Availability is not protected either way (encryption.md:310), so the question is whether that difference is worth one object kind. Checked against the specification only.

### 5. Which key wins after two key starts at once

**Changing it later** costs nothing: readers accept every key in the chain of a held key, whatever the current key (encryption.md:166, 196), so a later program may choose differently without a format version.

**Question.** After two rotations or restores start keys at once, which key do devices write with: the larger key id, or a third key that the first device holding both starts, replacing both? (part of `rotation-confirmation`)

**Recommendation: the larger key id** (the text). It needs only a yes. The graph keeps two branches until the next rotation, so a code of one doesn't open the other's objects (encryption.md:260).

**Options.**

- **(a) Larger key id.** Lasting: one comparison (encryption.md:168). Effort: as drafted. Runtime: none.
- **(b) Start a key that replaces both.** Lasting: a key started without a user action, and (a) still as a tiebreak, since two devices can converge at once. Effort: a trigger and its tests. Runtime: one more key item and record per fork.

**Edge cases that separate them.** A key code saved after the fork, as above. A device that holds only `K1` and receives `K2` first writes with `K2`, then moves to `K3` if it is larger; under both options nothing is lost.

If the iPad writes `K3`'s record after `K2`'s is listed but before `K2` reaches it, `K3`'s record lists `K2` as a lost key (encryption.md:183). Then `K3` replaces `K2` (encryption.md:141) whatever the ids, so the later key wins under both options and no fork exists for (b) to join. Devices that lack `K2` pass over its objects without a `key needed` notice (encryption.md:94), and `K3`'s code never opens them. Limiting lost keys to restores (Problems found, 1) would make this an ordinary fork.

**Decisive premise.** Devices that disagree about the current key cost only delays, since every key stays readable once its item arrives (encryption.md:196, 201), in the case above without a notice. Checked against the specification only.

### 6. One Keychain item per key (needs only a yes)

**Changing it later** takes a migration of Keychain items that older programs on other devices wouldn't follow, since they look up `<graph id hex>.<key id hex>` accounts (encryption.md:242).

**Question.** Is each graph key one iCloud Keychain item of its own, never updated, rather than one item per graph holding all its keys? (part of `rotation-confirmation`)

**Recommendation: yes.** An item per graph is changed at every rotation. An update reaches every copy (`SecItem.h`, caveats of `kSecAttrSynchronizable`), and two rotations at once would write different data under one account, where one may overwrite the other and lose a key. How iCloud Keychain settles that isn't documented in the headers (not checked). One item per key is never updated, so it has no conflict (encryption.md:246). Lasting: one item per key against one per graph; effort and runtime about equal, and the number of items costs the user nothing (decisions:288, answer 2).

### Parts that need no question

- **Rotation goes forward only.** The owner's answers of 2026-12-06 settle it: no refusal of old-key objects (decisions:293), no re-encryption of old segments (decisions:294), and compaction never touches blobs (blobs.md:100). No alternative is left in version 1.

### Problems found in the specification

1. **Lost keys outside restores.** encryption.md:183 and 137 say that only a restore lists lost keys. But step 1 lists every record the engine cannot open, so a rotation that runs while another new key's record is listed and not yet held lists that key as lost. That happens with two rotations close together, or when a rotated-out device rotates, which nothing forbids. The later key then replaces the other whatever the ids, so the larger-id rule of encryption.md:201 doesn't decide, and devices pass over the other key's objects without a notice (encryption.md:94) until it arrives.
2. **Names at a rotation from a rotated-out device.** A rotated-out device has no current key (encryption.md:169), so a key it starts gets a name key of its own (encryption.md:184), and names change at that rotation, contrary to encryption.md:39. Nothing forbids such a rotation.
3. **Chunk size.** open-questions.md:115 (`envelope-and-derivations`) still calls the chunk size an open question of its own. The owner decided it (decisions:285).
4. **Heads.** encryption.md:293 says that without a key nobody learns a head. Segment names give seq ranges (encryption.md:297), from which heads can mostly be inferred.
5. **The firmer reason for random salts.** encryption-v2.md:315 and 417 say that content salts let a thief follow how much each device writes (open-questions.md:18 says only that guesses of statuses can be tested, which is right). The listing shows that already. What they add is the version vector, the name and the program text.

# Encryption, names and rotation: an explainer and the questions of 2026-12

This note explains how the specification encrypts and names the objects in the bucket and how it replaces a graph's key, then asks five questions: rotation in place or one key per remote; key records in the bucket or all key state in iCloud Keychain; one Keychain item per key; how blobs are named (`blob-names`); and random or content-derived salts (`random-or-deterministic-sealing`). Part 3 holds three questions of `rotation-confirmation` that remain only if rotation stays. The specification ([storage-sync-next.md](../storage-sync-next.md)) states the rules and wins wherever this note differs; its encryption chapter is `storage-sync-next/encryption.md`. Citations are light: `encryption.md:50` is a line of that chapter, `decisions:285` a line of `docs/storage-sync-decisions.md`.

## Part 1: Explainer

### Terms

A graph's changes are **operations**, which each device numbers by **seq**. A device uploads them in **segments**, objects that each hold a run of its seqs. The content of a data version is a **blob**, an object of its own; the **set-data** operation that gives a node that version carries the blob's BLAKE3 hash (a fast cryptographic hash). Each device writes a **status** object whose **head** is the last seq it has uploaded; raising the head **announces** those operations. The **directory** object lists the graph's device ids and names. A **version vector** gives a head for each device, and a **snapshot** is the graph's state at one. **Compaction** merges segments into larger ones and deletes the ones it merged. The **remote** is the bucket and prefix a graph syncs through; each device names it in the graph's configuration **entry** and reaches it with a bucket **token** of its own. A **restore** uploads one device's log (and the blobs it holds) into a remote again, after damage or into an empty remote. A **format check** is an occasional listing that looks for newer formats.

### The threat model

**The owner's threat model** (the owner, 2026-12-07). The encryption key mainly guards against a leak of the bucket's contents. A stolen unlocked device is complete compromise and may already have made a copy; the owner wants a way to cut it off from future updates, which doesn't need to be easy. A leaked key code is a negligible risk. iCloud Keychain, iCloud and the owner's own devices are treated as uncompromised.

A **key record** is a small object in the bucket, sealed with the key it describes, which says that the key belongs to the graph. A **key code** is a graph key written out as text (`gk1-` and 55 characters) for keeping outside iCloud, for example in a password manager; version 1 only shows it, and entering one isn't built.

**The adversaries:**

1. **Anyone who gets the bucket's contents:** the provider, a breach, a legal demand, a stray backup or an old remote left behind after a move. This is the main adversary. They see every stored byte and every request, and may keep them forever, deleted objects included (encryption.md:289). Without a key they learn no labels, node ids, edges, data, blob hashes, device names or version vectors, and can't forge or alter an object. They do see the graph and device ids; each segment's seq range and upload time, from which each device's head can mostly be inferred (the specification says heads are hidden: Problems found 4); snapshot totals; when statuses change; sizes rounded up by padding; who fetches what, when; when an upload reuses a stored blob, and which one; and the key id in every header (encryption.md:295-301).
2. **Someone with a token but no key:** all that (1) gets, plus writing and deleting. The token is a device-only Keychain item, separate from the graph key, and each device has its own. With the devices trusted, the realistic routes to one are the Cloudflare account where tokens are made, and a token mishandled when it is pasted into a device. Encryption stops forgery, but not deleting, putting back an older status, planting junk, or stopping every engine by deleting the key records. The remedy is revoking the token.
3. **A stolen device:** full compromise. It holds every key, its own token, the graph in plaintext, and on a Mac the full log. Revoking its token ends its bucket access at once. Removing it from the Apple account should stop iCloud Keychain delivering new keys to it, which is not yet verified on a device (encryption.md:248). Cutting it off from future updates also needs later writes to be out of its keys' reach, should its holder later get the bucket's contents by route (1) or a token by route (2): question 1.
4. **A leaked key code** gives its holder a key; they still need the bucket's contents to read anything, and a token to write. The owner treats this as negligible.
5. **Apple, iCloud and the owner's devices** are trusted. Keys live in iCloud Keychain and encrypted device backups, and any key holder can write as any device id. No option in Part 2 changes this.

Nothing protects availability (anyone with a token can delete) or what is stored on a device.

### How an object is encrypted

**The graph key.** Each graph has a graph key: 32 random bytes, made on one device, carried to the others by iCloud Keychain and never seen by the provider. A graph starts with one key; rotations and some restores add more.

**Building blocks.** `‖` means concatenation. **HMAC** (`hmac(k, x)`) is a keyed hash: without `k` nobody can compute it, or test a guess of `x` against it. **HKDF** derives from one secret several independent keys, one per label. **ChaCha20-Poly1305** is an **AEAD** cipher (authenticated encryption): it encrypts and adds a tag, so that changing any byte of the message, or of its **associated data** (bytes authenticated with it but not encrypted), makes opening fail. Each sealing takes a key and a **nonce**, a number that must never be used twice with one key.

**Derived keys.** From a graph key come its **key id**, a 16-byte hash that names the key everywhere and reveals nothing about it, and its **encryption key** `E`. Each key also has a **name key** `N`, used only for names: a graph's first key derives its own, and later keys inherit it.

**The envelope.** Every object in the bucket is an envelope: a 53-byte header in the clear, holding the kind, the key id and a 32-byte **salt**, then the sealed body. The salt gives each write its own object key, `hmac(E, kind ‖ salt)`. The content is padded with **Padmé**, which rounds its length up, by at most 12%, to hide the exact size, and cut into 64 KiB chunks (decisions:285). Each chunk is sealed with the chunk's index as nonce and the header as associated data, so the header can't be changed and chunks can't be dropped, reordered or swapped between objects. A 3,000,000-byte photo is stored as 46 chunks in 3,015,445 bytes.

**Why a key and nonce must never repeat.** ChaCha20 encrypts by XOR with a stream computed from the key and nonce. Two plaintexts sealed under the same pair give ciphertexts whose XOR is the XOR of the plaintexts, which often reveals both, and the authentication key repeats too, which lets anyone who sees both forge chunks. The nonces are only chunk indexes, so what keeps the pairs unique is that each write has its own object key. In the specification every write draws a fresh random salt, so a repeat has negligible probability whatever the bytes are, and sealing the same content twice gives different bytes (open `random-or-deterministic-sealing`). Question 5 turns on this.

**Opening.** A reader checks the header, opens every chunk, checks the padding and checks the name against the content. It never tries keys: it uses the one whose id the header names. An object that fails is **junk**. An object naming a key the reader doesn't hold, but whose key record is listed in the bucket, **needs a key**: it is passed over and read again when the reader's keys change.

### How objects are named

Names are keyed with the name key, so they mean nothing without it, and computed from the content, so equal content gets equal names:

- a segment: `ops/v1/<device>/<seq end>-<seq start>-<tag>.seg`, the tag being 16 bytes of `hmac(N, 1 ‖ plaintext)`;
- a blob: `blobs/v1/<blob tag>`, the tag being `hmac(N, 2 ‖ H)` with `H` its BLAKE3 hash, so a device computes it from a set-data alone, and the provider can't test whether it holds a file it can guess;
- a snapshot: a directory named by its total and a keyed hash of its version vector;
- a status `devices/v1/<device>` and the directory `devices/v1/directory`: named by role and overwritten in place.

The design relies on equal names: to find a blob from a set-data's hash; to skip uploading a blob already present, found with `HEAD`, so that `mg` uploads nothing; for blob repair and collection; for retried uploads; and for compactors and snapshot builders that meet on one name. Nothing relies on equal bytes: different bytes under one name are already allowed (object-storage.md:34). The prototype names blobs by their raw hash today (`Nodal/GraphKit/Sources/GraphSync/Segment.swift:186`); neither implementation has encryption code yet.

### How several keys share one bucket

Rotation, which the specification includes and question 1 asks about, gives a graph several keys over time. They share one bucket as follows:

- **Tokens and keys are separate.** Every token reads and writes every object, whichever key sealed it.
- **Each object is sealed once, under one key,** which its header names. After a rotation from `K1` to `K2`, new objects are sealed with `K2`; stored ones are never re-encrypted on purpose (decisions:294), though an ordinary merge seals its output with the compactor's current key. A year after a theft, a photo uploaded in March is still under `K1`, even after a later change reuses it.
- **Devices hold every key,** each as its own Keychain item, and open each object with the key its header names.
- **Key records link the keys.** Each key's record holds its key id, its name key, its **older keys** (the bytes of every earlier key its maker could read with) and its **lost keys** (ids of earlier keys its maker couldn't read, which only a restore should produce). A key belongs to the graph exactly when its record is listed and opens. Through the older keys, whoever holds only `K2`, such as a new device, reads the history too.
- **The current key.** A key is **superseded** when a record the device can open says a newer key replaces it. A device writes with its **current key**: of its keys that aren't superseded, the one with the largest key id.
- **Supersession records.** A device that holds `K1` but hasn't received `K2` can't open `K2`'s record. So a rotation also writes `keys/v1/<K1 id>.next-<K2 id>`, sealed with `K1` and carrying no key, which tells that device authentically that `K1` is replaced. Until `K2` arrives the device is **rotated out** (next section).
- **Names don't depend on the sealing key.** The name key is carried down the chain, so the March photo keeps its name and isn't uploaded again (question 4).

### What a rotation does

Say the owner's iPhone is stolen and the graph's only key is `K1`. The specification's steps are: revoke the iPhone's token, remove it from the Apple account, rotate from the Mac, and retire the iPhone's device id. The Mac's rotation makes `K2` and stores its Keychain item, writes `K2`'s record listing `K1` as older and carrying `K1`'s name key, writes `K1.next-K2`, and from then on seals with `K2`. Records are never replaced.

The iPad keeps writing with `K1` until its next start or format check, or until it fetches an object sealed with `K2`. Then it switches if iCloud Keychain has delivered `K2`. Otherwise it is rotated out: it stops uploading, writing its status and compacting, its edits wait, and it applies others' changes only through the heads it last read. The owner decided this on 2026-12-06 (decisions:292), so that nothing new is sealed with a key that may be in the wrong hands.

What the iPad sealed with `K1` meanwhile stays valid: no reader refuses an object because a replaced key sealed it (decisions:293). So a holder of `K1` with a working token can still write segments and statuses that every device accepts (encryption.md:315). Key items are never deleted automatically, since deleting a synchronizable item deletes it on every device.

**Two rotations at once.** If the Mac makes `K2` and the iPad `K3` in the same minute, objects sealed with a key a device lacks wait, and once each device holds both, all take the larger key id (question 8).

### What the bucket's key records do

iCloud Keychain alone can't do these:

- **Which key belongs to this remote.** A graph keeps its id for good and key items are never deleted, so after a move the Keychain holds two keys for one graph id. The listed record says which one the remote uses, and only its objects are read. Without records, each device's entry has to say it (question 2).
- **A key on its way.** A listed record makes an unknown key id in a header a key not yet delivered, not damage.
- **Rotation, if kept.** A rotated-out device lacks the new key by definition, so only the bucket can tell it to stop. One saved code reads its older keys and the name key only through the records, and the owner wants that path outside iCloud kept possible (decisions:288, answer 1). A new device reads all history from the newest key, whatever order its items arrive in.

Without rotation, one saved code gives its key id, `E` and `N`, so it recovers everything with or without records.

### Rotation compared with moving to a new key

**Moving instead.** Without rotation, the lost-device steps are revoke, remove and retire. To put future writes out of the old key's reach, the owner moves the graph (rebuilding-and-recovery.md:85-91): pause the other devices, bring the Mac up to date, restore into an empty bucket or prefix under a new key, change each device's entry, and later delete the old remote. A move costs what a rotation doesn't:

- It uploads the log again (about 24 MB on the owner's graph: encryption-v2.md:431) and every blob the Mac holds. Blobs no device holds are lost unless fetched first; a Mac that joined from a snapshot lacks older versions' blobs (blobs.md:89). The `pictures` graph has 49.4 GB of data files (oplog-opus.md:430).
- An iPhone that doesn't keep the full log deletes operations once announced (local-database.md:40), so it must be paused before the Mac catches up; whatever it announces after that never reaches the new remote, and it goes on under a new device id.
- Every entry changes by hand, and the bookkeeping for a changed remote is open (`remote-change-bookkeeping`).

It gains something too. The new remote is sealed with the new key and named with a new name key, and devices bound to the new key treat the old key's objects as junk. A leak of the new remote alone gives the old key nothing, history included, though a provider that kept the old remote's objects still holds them under the old key.

**Hooks that keep rotation addable.** Under one key per remote, a later program can add rotation without a new format or rewriting stored data, though every device must be upgraded first, if version 1 keeps these. Each works with or without key records (question 2):

1. **The key id in every header.**
2. **The name key.** With records, readers take `N` from the record and never derive it, so a later key can inherit one. Without, `N` is derived from the key, as for a first key.
3. **An authenticated stop.** Version 1 lists `keys/v1/` at start, at each format check, and before it treats an object naming an unknown key id as junk or as needing a key. It tries every Keychain item of the graph whose id a record there names. It stops syncing the graph with "upgrade needed" when, with records, a `.next-` record from a key it holds opens, or a record that opens has an unknown version or more than four fields; without records, when any record there opens. With records, two records that open also stop it, with a notice that the remote holds two keys, which usually means a backup was copied in.
4. **A record that doesn't open stops nothing.** With records, objects naming its id need a key, as today; without, they are junk. So a file planted by someone without a key stops nothing.
5. **Kinds 3 and 4 and their names keep their meaning.** Version 1 never writes kind 4 (nor, without records, kind 3), and ignores other names under `keys/v1/`.
6. **One Keychain item per key** (question 3).

A later program adding rotation must, before it seals anything with `K2`, write a record that opens with every key a version-1 device may hold: with records, `K1.next-K2`; without, `K1`'s own record, carrying the name key derived from `K1`, and `K2`'s inheriting it. Every version-1 device then stops at its next check, and nothing stored is renamed.

### Reference: derivations and where keys live

Every `info` string starts with `io.github.lehmacdj.graph v1`, abbreviated `v1`. The derivations are permanent and open (`envelope-and-derivations`, `cipher-and-kdf`). `hkdf(ikm, salt, info, n)` is HKDF-SHA256; `hmac` is HMAC-SHA256.

| Value | Computed as |
|---|---|
| graph id `G` | 16 random bytes, once per graph (open `graph-id-size`) |
| graph key `K` | 32 random bytes, once per key |
| key id | `hkdf(K, G, "v1 key id", 16)` |
| encryption key `E` | `hkdf(K, G, "v1 object encryption", 32)` |
| name key `N` of a first key | `hkdf(K₁, G, "v1 object names", 32)` |
| name key of a later key | the maker's current key's; derived as for a first key when the maker has none (open `blob-names`) |
| salt | 32 random bytes, for every write |
| object key | `hmac(E, kind ‖ salt)` |
| nonce of chunk `i` | `i` as 11 bytes, then `1` for the last chunk, `0` otherwise |
| content tag | `hmac(N, kind ‖ plaintext)` |
| blob tag | `hmac(N, 2 ‖ H)`, `H` the BLAKE3 hash |
| vv tag | `hmac(N, 9 ‖ V)` |
| key code check | first 2 bytes of SHA-256 of `K` (open `key-code-format`) |

| What | Where | Format |
|---|---|---|
| graph key | iCloud Keychain: one synchronizable generic password per key, access group `YJTZ9H869C.io.github.lehmacdj.graph`, service `io.github.lehmacdj.graph.key`, account `<graph id hex>.<key id hex>` | the 32 key bytes |
| key record | `keys/v1/<key id hex>.key` | CBOR (binary, like JSON) `[1, graph id, key id, N, [[older id, older key]…], [lost id…]]` |
| supersession record | `keys/v1/<old id hex>.next-<new id hex>` | `[1, graph id, old id, new id]` |
| key being started, key last written with | local database, `sync_state` | key ids, not secret |
| bucket token | its own device-only Keychain item | access key id and secret |

No key is ever written in the clear to the database, configuration, logs, an export or the bucket, and the CLI never reads or writes keys.

## Part 2: The questions of this batch

These five come first. The answers on rotation and on key records decide what the later questions ask; one Keychain item per key is needed whatever they answer; blob names and salts follow the order of the specification's open questions.

**Which later questions remain.** Part 3 assumes rotation with key records: answer it only for question 1 (a) with question 2 (a). Rotation without records would drop the decided stop for rotated-out devices (decisions:292). Under question 1 (b), the questions on older keys in records and on which key wins are moot. The one on supersession records is settled only for the hand-over to a later program: with records, version 1 must recognise `.next-` records, since a device holding only `K1` can learn of `K2` from nothing else; without records, `K1`'s own record does that and the question is moot. Under question 1 (c) all three are moot.

### What each question changes against the threat model

A stolen device or a leaked code reads nothing in the bucket once the token is revoked. It matters only joined later with the main adversary (an old key plus a copy of the bucket obtained another way) or with a token obtained another way.

| Measure | Later writes unreadable to the old key | Old key can't write objects devices accept | Not protected |
|---|---|---|---|
| revoking the token | only while the key holder has no other route to the bucket | only while they have no other token | anything, once they get a copy or a token another way |
| rotation (question 1 (a)) | yes, as each device switches | no (decisions:293) | everything sealed before; blobs first uploaded before, even when reused; whether a guessable file was stored later |
| a move (question 1 (b) or (c)) | yes, from the move | yes, for devices bound to the new key | the old remote, and any copy of it the provider or anyone else kept |

- **Rotation or one key per remote** matters only for that combination. Both give the cut-off the owner wants; a move is much more work, but the owner said the cut-off needn't be easy, and only a move also stops the old key writing accepted objects.
- **Key records or Keychain only** changes nothing against the bucket's contents: a record shows only its key id, which every header shows anyway. Under rotation, Keychain-only loses the rotated-out stop, so a lagging device goes on sealing with a replaced key. Under one key per remote it changes what is detected after mistakes (question 2's edge cases).
- **Blob names.** Against the bucket's contents, random ids hide only independent duplicates across devices. Under rotation, a shared name key lets an old key with a later copy confirm whether a guessable file was stored after the rotation.
- **Salts.** Against the bucket's contents, content salts show unchanged rewrites as equal bytes. Under rotation, they let an old key with a later copy confirm guesses of a status or the directory.

### 1. Rotation in version 1, or one key per remote

**Changing it later.** Under (b), adding rotation needs every device upgraded and a later program that writes records, but no new format and no rewrite of stored data, given the hooks above. Under (c) it takes a format version. (b) and (c) revisit the owner's answer to include rotation (decisions:288, answer 4), and the answers of 2026-12-06 (decisions:292-294) would wait until rotation is added.

**Question.** Should version 1 replace a graph's key in place (rotation), or keep one key per remote, so that replacing a key means moving the graph to an empty remote under a new key?

**Recommendation: (b), one key per remote, with the hooks.** It removes most key rules, settles Part 3 and narrows the blob-name question. The tradeoff: after a theft, replacing the key is a move of the whole graph instead of one action on the Mac, and writes until the move stay under the old key. The owner's threat model favours (b): the cut-off needn't be easy, and a move also stops the old key writing accepted objects.

**Options.**

- **(a) Rotation** (the specification). Lasting: key chains with older and lost keys, supersession records, choosing the current key, the rotated-out state, two keys at once, compaction's rule ranking equal segments by key, and two flaws in its text (see Problems found). Effort: as drafted. Runtime: none until a rotation; then a rotated-out device waits for iCloud Keychain, usually minutes.
- **(b) One key per remote, with hooks.** Lasting: at most one four-field record per remote, the six hooks, and restores under a new key only into an empty remote. That settles whether a restore may start a new key in a remote that has one, and removes the open cases of checking inherited name keys and restoring while rotated out. Effort: less than (a). Runtime of a key change: a move.
- **(c) As (b), without hooks.** Lasting and effort: least. Runtime: as (b). Adding rotation later takes a format version.

**Edge cases that separate them.**

- The thief's key never meets a copy of the bucket or another token: all equal, since revoking the token is what counts.
- A later breach at the provider: (a) protects writes from when each device switches; (b) from the move, and a leak of the new remote alone also exposes no history, though a provider that kept the old remote still holds it under `K1`.
- The thief holds `K1` and later gets a token another way, such as through the Cloudflare account. Under (a) they can write segments and statuses that every device applies, for good (encryption.md:315). Under (b) their objects are junk to devices bound to `K2`. They can still disrupt: with records, by putting `K1`'s record back, which stops every device; and a device that joins afterwards, holding both keys, could take whichever record it finds, under either answer to question 2.
- Every key lost: (a) restores into the same remote; (b) into an empty one.
- A backup taken before a key change is added back with `rclone copy`, which adds objects and deletes none. Under (a), `K2`'s record says it replaces `K1`, so devices stay on `K2`. Under (b) with records, two records open and every device stops until the owner empties the remote and restores into it; without records, the added objects are junk and devices stay on `K2`.

**Decisive premise.** The hooks keep rotation addable without a new format, with or without key records: a later program writes, before sealing anything with `K2`, a record that every version-1 device can open, and each stops before it could name anything wrongly. Checked against the specification only, not modelled; the stop rule is new. The rest is the owner's judgment of how likely a stolen key is to meet a copy of the bucket or another token.

### 2. Key records in the bucket, or all key state in iCloud Keychain

**Changing it later** needs every device upgraded first, either way, but no new format. From (a) to (b), version-1 devices refuse a remote without records (`graph-not-found` when joining, `remote lost its keys` or `key needed` when syncing). From (b) to (a), they stop at the first record (hook 3); without that hook it would take a format version.

**Question.** Should the bucket hold no key records or supersession records, with the keys only in iCloud Keychain?

**Recommendation: (a), keep one small record per remote.** Under question 1 (b) it is a close call. Keychain-only works, but these rules replace the one record:

1. A device reads and writes only with its remote's key, saved in its entry when it makes the key or joins; a joining device takes the key the directory is sealed with.
2. In an empty remote, the device that first syncs or restores into it makes the key. If two devices restore into one empty remote at once, each treats the other's uploads as junk and they overwrite each other's statuses and the directory, with nothing to stop them; the owner must not do that.
3. Joining's checks that the graph exists and that this device holds its key read the directory instead.
4. First sync refuses a prefix holding any object, not just one holding records.
5. An object naming another key id is junk, after hook 3's listing; nothing "needs a key".
6. Version 1 still lists `keys/v1/` and stops at any record that opens (hook 3).

Under question 1 (a), (b) would undo decided rules (below).

**Options.**

- **(a) Records in the bucket.** Lasting: kind 3 (and kind 4 under rotation), the rules for finding keys, and the remembered key last written with. Effort: as drafted. Runtime: one listing and one `GET` per key at start, a listing at each format check.
- **(b) Keychain only.** Lasting under question 1 (b): rules 1 to 6. Under question 1 (a): also item attributes for how keys relate, a code to save for every key, and no rotated-out stop. Effort: less engine code. Runtime: the same listings, no `GET`.

**Edge cases that separate them.**

- After a move, the iPad holds `K1` and `K2` for one graph id: under (a) the listed record names `K2`; under (b) the entry does.
- A backup from before the move replaces the new remote's contents. Under (a), each device that wrote with `K2` remembers it, finds its record gone, and stops with `remote lost its keys`; a restore from the Mac's full log then rebuilds the remote completely. Under (b), rule 1 keeps devices off `K1`, but nothing stops them: each uploads again only its own operations the remote lacks, and statuses that are now junk leave other devices' operations unannounced. Operations that only an iPhone had announced, or that a retired device wrote, stay missing, and the owner sees junk notices but nothing that says to restore.
- Two devices restore into one empty remote at once: under (a) two records open and both stop; under (b) see rule 2.
- Under question 1 (a) only: a rotated-out device can't be told to stop (decisions:292), so it keeps sealing with a replaced key; after iCloud Keychain is reset everywhere, (a) needs one saved code and (b) one per key; a later Linux build reads all history from one code only under (a).

**Decisive premise.** Under question 1 (b), rotation stays addable without records: the later program writes `K1`'s record with the name key version 1 already derives from it, and `K2`'s inheriting it, so nothing is renamed, and a version-1 device holding either key opens one and stops. So the choice is whether one authenticated record per remote is simpler than rules 1 to 6 and worth the backup detection above. Under question 1 (a), records are needed: the rotated-out stop (decisions:292) and recovery from one code outside iCloud (decisions:288, answer 1) read them. Checked against the specification, not modelled.

### 3. One Keychain item per key (needs only a yes)

**Changing it later** takes a migration of Keychain items that older programs on other devices wouldn't follow, since they look up one account per key.

**Question.** Is each graph key one iCloud Keychain item of its own, never updated, rather than one item per graph holding all its keys? It is needed under every answer to question 1, since a move gives one graph id a second key. (part of `rotation-confirmation`)

**Recommendation: yes.** An item that is never updated never has two versions for iCloud Keychain to reconcile.

**Options.**

- **(a) One item per key** (the specification). Lasting: an item per key, add-only. Effort: as drafted. Runtime: none; the number of items costs the owner nothing (decisions:288, answer 2).
- **(b) One item per graph, holding a list.** Lasting: an item updated at every key change. Effort: about the same. Runtime: none.

**Edge cases that separate them.** Two devices starting keys at once write different lists under one account under (b), and one may overwrite the other and lose a key, since an update reaches every copy (`SecItem.h`, caveats of `kSecAttrSynchronizable`).

**Decisive premise.** How iCloud Keychain settles two different writes to one item isn't documented in the SDK headers (not checked elsewhere). (a) never depends on it.

### 4. How blobs are named

**Changing it later** takes a new format version: blob names are permanent, so a change means `blobs/v2/` and uploading every blob again. Option (c) adds a field to every set-data that names a blob, so it can only come before the freeze.

**Under question 1 (b) or (c)** a remote has one key, so (a) and (b) coincide and the rotation edge cases go. The choice is then a keyed name or a random id, and the recommendation stays a keyed name.

**Question.** Should a blob's name be a keyed hash of its content hash under one name key shared by every key of a chain, so that names survive rotations; under a name key of each graph key's own; or a random id that each set-data carries? (`blob-names`)

**Recommendation: (a), one name key per chain,** with rotations refused on a rotated-out device, so that names really never change at a rotation. One name per blob, and no name rules at rotations. It gives up the blobs stranded by a restore after the bucket lost its key records (below), and lets a thief holding `K1` and a later copy of the bucket confirm whether the owner stored a file they can guess, such as a public PDF, after the rotation.

**Example.** After the iPhone's theft the Mac rotates from `K1` to `K2`. A week later `mg` on the iPad gives a node the hash of a 3 MB photo uploaded in March. Under (a) the `HEAD` finds the photo and nothing is uploaded. Under (b) its name under `K2`'s name key is new, so the iPad uploads it again or checks a name per key. Under (c) the set-data copies the photo's id and the `HEAD` finds it, so the provider sees the reuse as under (a).

**Options.**

- **(a) One name key per chain** (the specification). Lasting: one name per blob, one `HEAD`, one `GET`, one rule for collection; names change only when a restore starts a new name key, and readers then try the other name keys they know. Effort: least. Runtime: none.
- **(b) A name key per graph key.** Lasting: after a rotation a blob has a name per key, so writers upload reused blobs again or check every name, readers try each key's name, collection deletes every name, segment and snapshot names change at rotations, and compaction's rule ranking equal segments by key decides after every rotation. Effort: rules in those five places. Runtime: a 404 per newer key when reading an old blob, and reused blobs uploaded again after each rotation (how many is not measured).
- **(c) A random 16-byte id in each set-data that names a blob.** Lasting: a permanent field, also in snapshots; a local map from hash to id; `mg`, `sd p`, `swd p`, `split` and restores copy the id; the same file imported on two devices becomes two objects. Segments and snapshots still need name keys. It hides from the provider only that two devices stored the same content independently, and only with random salts: under question 5 (a), both copies carry the same salt `hmac(N, 2 ‖ H)` in their clear headers. Effort: a format change in both implementations. Runtime: about 18 bytes per set-data, about 424 KB of log for the 23,549 blob-backed files of the owner's `pictures` graph (decisions:164).

Unkeyed names, as in the prototype, are excluded by a decision (decisions:286).

**Edge cases that separate them.**

- Reuse after a rotation, as in the example.
- Someone with a token deletes everything under `keys/v1/`, and the Mac, holding `K1` and `K2`, restores. With no record listed, neither key counts as the graph's, so the restore starts `K3`. A name key is known only from a record or from the first key, and the Mac can't tell which of its items was first, so `K3` gets a name key of its own (encryption.md:40, 208). Under (a), blobs still in the bucket under the old names are then not found again, although their keys are held. Under (b) readers find them by each older key's own name. Under (c) the set-data's ids find them.
- A rotation started on a rotated-out device, such as the iPad before `K2` arrives: under (a) as written its key gets a name key of its own, since the device has no current key to inherit from, so names change unless such a rotation is refused. Under (b) names change at every rotation anyway; under (c) blob names don't depend on keys.
- Two devices import the same file: one object under (a) and (b), two under (c).

**Decisive premise.** What (a) reveals beyond (b) needs a replaced key and a copy of the listing taken after the rotation; since the thief's token is revoked first, that takes a bucket leak, and they already hold every blob uploaded before (encryption.md:315). Between (a) and (c), the whole question under question 1 (b), keyed names show the provider when an upload reuses a stored blob (encryption.md:300), and (c) shows the same except for independent duplicates across devices. Checked against the specification, the decision log and the prototype's upload code (`SyncEngine.swift:976-982`). Not measured: how many blobs are reused after a rotation, or how often two devices import the same file.

### 5. Random or content-derived salts

**Changing it later** costs nothing under (b), if version-1 readers never check how a salt was made: later writers could switch without a format version. Under (a), the same holds if readers don't check; if they do, moving to random salts takes a new envelope version. (c) changes names, which takes a format version.

**Under question 1 (b) or (c),** the status guesses after a rotation (first edge case) go away, and the recommendation stays.

**Question.** Should every write be sealed under a fresh random salt, or under a salt computed from the content, so that writing the same plaintext twice gives the same bytes? Names come from keyed hashes of the content either way. (`random-or-deterministic-sealing`)

**Recommendation: (b), random salts, with readers that don't check how a salt was made.** One salt rule, and no safety rule on writers. It gives up only an unchanged ETag when a status is rewritten without a change, which writers avoid anyway.

**Options.**

- **(a) Content salts:** `hmac(N, kind ‖ content)` for segments, snapshots, statuses and the directory, and `hmac(N, 2 ‖ H)` for blobs (encryption-v2.md:83-89). Lasting: a salt rule per kind, and a safety rule for blobs. A blob's salt comes from its hash, taken before sealing; if the file changes in between, one key and nonce seal two plaintexts, and since chunks stream to the provider as they are sealed, the specification's check of the hash at the end comes too late. So the bytes hashed and the bytes sealed must come from one unchangeable copy, or nothing may be sent until the hash is verified. Effort: about the same as (b), plus that rule. Runtime: a copy of each blob before upload, or holding it back until it is hashed. An unchanged status keeps its ETag on R2 and S3 (not checked), not on Azure. A variant keyed per graph key stops the status guesses after a rotation but keeps both rules.
- **(b) Random salts everywhere** (the specification). Lasting: one rule; the hash check only keeps wrong content out. Effort: as drafted. Runtime: none. A later resumable upload of a large segment must store its 32-byte salt.
- **(c) Random names too, for segments and snapshots.** Lasting: duplicate segments after retries and concurrent compactions, a tiebreak between two compactors' outputs for one block, and duplicate snapshots. Effort: those rules. Runtime: duplicates until compaction removes them. It hides nothing more than (b), since seq ranges are in the names anyway.

**Edge cases that separate them.**

- A status after a rotation, for example `[1, G, iPad, 4812, [[Mac, 9301], [iPad, 4812]], "iPad", "Nodal 1.0, iPadOS 27.1", null]`. Under (a), with a name key that survives rotations, the thief tries guesses until one gives the salt in the header. The listing already shows seq ranges, so this adds the version vector, the name and the program text.
- A blob file changed in place while it uploads: (a) needs the rule above; (b) is safe without it.
- Two devices import the same file: under (a) both blob objects carry the same salt, which links them even under random ids (question 4 (c)); under (b) nothing links them.
- A retried upload: equal bytes under (a), different bytes under (b). Fetches must pin one version of an object under both, since two compactors on either side of a rotation write one name with different bytes.

**Decisive premise.** Nothing in the protocol needs equal bytes: the specification already allows different bytes under one name (object-storage.md:34), and no rule compares ciphertexts. Checked against the specification. Not checked: that R2's ETag for a single `PUT` is an MD5 of the bytes.

## Part 3: Later questions, for rotation with key records

### 6. Key records carry the older keys

**Changing it later** takes a new key record format, since the field is permanent.

**Question.** Should each key record carry the older keys themselves, sealed under the new key, so that whoever holds the newest key reads the whole history, or only their ids, with every device reading old objects with old keys from its own Keychain? (part of `rotation-confirmation`)

**Recommendation: keep the keys in the record** (the specification). One key code then recovers the whole history, and nobody gets a key that iCloud Keychain wouldn't give them.

**Example.** After rotations to `K2`, `K3` and `K4`, the owner sets up a new iPad, and iCloud Keychain delivers `K4` first. Under (a) the iPad backfills the full log at once through `K4`'s record; under (b) segments under `K1` to `K3` wait for each item. If iCloud Keychain is later reset everywhere and only `K4`'s code was saved, under (a) the code opens everything; under (b) every blob no device holds under `K1` to `K3` is lost.

**Options.**

- **(a) Older keys in the record.** Lasting: a field with key material, and reading through it is transitive. Effort: as drafted. Runtime: 52 bytes per older key per record.
- **(b) Ids only.** Lasting: every device needs every key item, and recovery outside iCloud needs a code per key. Effort: slightly less. Runtime: 17 bytes per older key per record, and backfills that wait for each item.

**Edge cases that separate them.** The delivery order and the saved code, as in the example. A restore after the bucket lost its records: under (a) the new record carries every held key, so they count as the graph's again; under (b) only devices holding the items can match them to the listed ids.

**Decisive premise.** iCloud Keychain carries every key item to every device and nothing deletes them, so (a) exposes nothing new; the owner wants a way outside iCloud kept possible (decisions:288, answer 1), which (a) meets with one code. Not verified: that a device removed from the Apple account stops receiving items (encryption.md:248).

### 7. Supersession records

**Changing it later** takes a format version: the kind and its name are permanent, and version-1 readers learn that they are rotated out from these records.

**Question.** A device holding the old key but not yet the new one must stop uploading (decisions:292). Should it learn of the rotation from a note sealed with the old key, or from seeing a key record it cannot open? (part of `rotation-confirmation`)

**Recommendation: keep supersession records** (the specification), though it is close. The stop then comes only from a record sealed with a key the device holds. A token holder can stop every device either way: under (a) by deleting the key records, undone by a restore; under (b) by planting one file. The cost of (a) is one object kind and one step when a key starts.

**Options.**

- **(a) Supersession records.** Lasting: kind 4, its name, a step when a key starts, and ignoring one whose new key has no listed record. Effort: as drafted. Runtime: one small object per held key per rotation.
- **(b) None.** A device that lists a key record it can't open, which no record it can open names as older or lost, stops uploading until that key arrives. Lasting: one rule with one exception. Effort: less. Runtime: none, apart from the stops below.

**Edge cases that separate them.**

- Someone with a token but no key puts a file at `keys/v1/<random>.key`: under (a) it is ignored unless an object names that id; under (b) every device stops uploading until someone deletes it.
- Two rotations at once: under (a) both devices keep uploading; under (b) each stops until the other's key arrives, usually minutes.
- A restore under a new key on the Mac while the iPad holds only the old key: under (a) the iPad goes on writing objects the Mac's side passes over; under (b) its edits wait.

**Decisive premise.** The specification's rule that bytes that don't authenticate lead only to "junk" or "needs a key" and never change keys (encryption.md:88, 173). If the owner accepts that an unauthenticated file may stop syncing, since availability isn't protected anyway, (b) saves a kind and wins. Checked against the specification only.

### 8. Which key wins after two key starts at once

**Changing it later** costs nothing: readers accept every key in the chain of a held key, whatever the current key.

**Question.** After two rotations or restores start keys at once, which key do devices write with: the larger key id, or a third key that the first device holding both starts, replacing both? (part of `rotation-confirmation`)

**Recommendation: the larger key id** (the specification). The graph keeps two branches until the next rotation, so a code of one doesn't open the other's objects.

**Options.**

- **(a) Larger key id.** Lasting: one comparison. Effort: as drafted. Runtime: none.
- **(b) A key that replaces both.** Lasting: a key started without a user action, and (a) still as a tiebreak, since two devices can converge at once. Effort: a trigger and its tests. Runtime: one more key item and record per fork.

**Edge cases that separate them.** A key code saved after the fork, as above. If the iPad writes `K3`'s record after `K2`'s is listed but before `K2` reaches it, `K3`'s record lists `K2` as lost, so `K3` wins under both options whatever the ids; devices lacking `K2` pass over its objects without a notice, and `K3`'s code never opens them (encryption.md:94, 183).

**Decisive premise.** Devices that disagree about the current key cost only delays, since every key stays readable once its item arrives. Checked against the specification only.

### Parts that need no question

**Rotation goes forward only.** The owner's answers of 2026-12-06 settle it: no refusal of old-key objects, no re-encryption of old segments (decisions:293-294), and compaction never touches blobs. Under question 1 (b) or (c), these answers wait until rotation is added.

## Problems found in the specification

1. **Lost keys outside restores.** encryption.md:137 and 183 say only a restore lists lost keys. But step 1 of starting a key lists every record the engine can't open, so a rotation that runs while another new key's record is listed and not yet held lists that key as lost: with two rotations close together, or when a rotated-out device rotates, which nothing forbids. The later key then replaces the other whatever the ids, so the larger-id rule (encryption.md:201) doesn't decide, and devices pass over the other key's objects without a notice.
2. **Names at a rotation from a rotated-out device.** Such a device has no current key (encryption.md:169), so a key it starts gets a name key of its own (encryption.md:184), and names change at that rotation, contrary to encryption.md:39.
3. **Chunk size.** open-questions.md:115 (`envelope-and-derivations`) still lists the chunk size as open; the owner decided it (decisions:285).
4. **Heads.** encryption.md:293 says that without a key nobody learns a head, but segment names give seq ranges (encryption.md:297), from which heads can mostly be inferred.
5. **The reason for random salts.** encryption-v2.md:315 and 417 say content salts let a thief follow how much each device writes, which the listing shows already; what they add is the version vector, the device name and the program text.

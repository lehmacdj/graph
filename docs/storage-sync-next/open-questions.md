# Open questions

Sorted by when each must be answered, which follows what a wrong answer would cost later. Each group's heading says what that cost is. The independent check of this order is recorded in the [decision log](../storage-sync-decisions.md#how-open-questions-are-sorted). Entries marked "New" either came up while this document was written, or are known items that were narrowed, moved or given a place here. Their place is only a suggestion.

## Before the format is frozen

A wrong answer here needs a new format version. Some of these need only a yes, and some are sync rules that go with a format question, such as what a rotated-out device does, which goes with rotation.

### operation-limit

- **Question:** How large may one operation be: 4 MiB, the size at which writers cut a change, or 64 MiB? The answer also sets the largest segment a reader must accept.
- **The text assumes:** 4 MiB (4,194,304 bytes), and the cut at the same size. A set-data whose replaces list can't fit is refused. Since inline content may be of any size, the limit also bounds inline content. Raising the limit later needs a new object format (`ops/v2/`), not only a new operation format version, because the segment limit binds operations of every format version. Both programs still use 64 MiB (see Implementation plan).
- **Details:** [groups question 1](../storage-sync-drafts/groups-v2.md#1-the-operation-limit-4-mib-or-keep-64-mib-old-questions-3-and-7) (older than this specification: it caps inline content at 1 KiB), [Operations: Limits](operations.md#limits), [Object storage: Segments](object-storage.md#segments)

### change-timestamps

- **Question:** When a change is written as several operations, do they all carry one clock timestamp, or does each have its own?
- **The text assumes:** one timestamp for each change, the same in every part. The clock advances once, and drift, cuts of the history and clamping all go by the change.
- **Details:** [groups question 2](../storage-sync-drafts/groups-v2.md#2-one-timestamp-per-change-or-one-per-part-old-question-4)

### group-marker

- **Question:** How does an operation say that it is part of a larger change? Either every part carries `[first seq, last seq]`, or every part but the last carries a "continues" mark.
- **The text assumes:** `[first, last]` in key 6 of every part.
- **Details:** [groups question 3](../storage-sync-drafts/groups-v2.md#3-the-marker-first-last-on-every-part-or-continues-on-all-but-the-last-old-question-5) (older than this specification: its option (a) says that any one part shows where its change ends, which no longer holds for an invalid group, see [Local database: Schema](local-database.md#schema) and [Finding the end of a change](writing-and-applying-changes.md#receiving)), [analysis of 2026-12, A](../storage-sync-drafts/groups-questions-2026-12.md#a-whether-continues-can-be-made-safe-by-timestamps)

### group-wrong-last

- **Question:** If a group's stated last seq is wrong, does the first part still decide where the change ends (perhaps with a limit on the span), or does the group end where its matching parts end?
- **The text assumes:** the group ends where its parts end. If it stops early, only the parts up to there apply as nothing, and the next change starts after them.
- **Details:** [groups question 9](../storage-sync-drafts/groups-v2.md#9-a-group-whose-stated-last-seq-is-wrong-new-refined-2026-11-14), [analysis and model of 2026-12, B](../storage-sync-drafts/groups-questions-2026-12.md#b-the-model-of-a-wrong-last-seq)

### groups-design-base

- **Question:** Is a change that is too large for one operation written as consecutive operations of one device, marked in key 6, held until all of them have arrived and applied in one transaction? This needs only a yes. One transaction for each group and heads at the ends of changes are already decided.
- **The text assumes:** yes.
- **Details:** [decision log, Atomic groups](../storage-sync-decisions.md#atomic-groups), [groups Part 1](../storage-sync-drafts/groups-v2.md#part-1-specification-text)

### trimmed-is-more-reduced

- **Question:** When a device holds both the original and the trimmed form of an operation (one without its inline content), must it keep the trimmed form and pass it on? Version 1 never trims, but its compactors must follow the rule if trimming is to last once a later program does it.
- **The text assumes:** yes. The original comes before the trimmed form, and devices keep, upload and merge the most reduced form. Recognizing the two as the same operation is decided, and doesn't depend on this.
- **Details:** [compaction question 9](../storage-sync-drafts/compaction-v2.md#9-trimmings-place-beside-redaction-new-old-question-8-settled)

### import-flag-key

- **Question:** Which key of the operation map holds the import flag, which says that the operation's clock counts for no node's times? `import-flag-value` asks about its value.
- **The text assumes:** key 7.
- **Details:** [operation log question 11](../storage-sync-drafts/oplog-v2.md#11-the-key-number-of-the-import-flag)

### set-data-keys

- **Question:** Which keys do a set-data's inline content and replaces list use: content 4 and replaces 5, or the other way around? Origin would be key 6 either way.
- **The text assumes:** inline content is key 4, replaces key 5 and origin key 6. The decided rules on trimming and inline content already call inline content key 4.
- **Details:** [conflicts (opus), section 10, question 9](../storage-sync-drafts/conflicts-opus.md#10-open-questions-for-the-owner), [conflicts (fable), section 1.1](../storage-sync-drafts/conflicts-fable.md#11-the-set-data-action), [decision log, Label text: inline data and blobs](../storage-sync-decisions.md#label-text-inline-data-and-blobs)

### origin-field

- **Question:** Should a set-data that restates an existing version (when a conflict is resolved by choosing a version, or in `split`) carry that version's device and time, so that its label doesn't change? Older readers would defer operations that use the field if it were added later.
- **The text assumes:** yes, as an optional `[device, wall, counter]` in key 6 that only labels the version. This is the draft's recommendation, made when seeding and joining would also have written the field. They are gone, and the decision log gives no recommendation of its own. The field has no rule for a time later than its operation's, such as clamping, and the draft has none either. Nor does anything say whether `mg`, `sd p` and `swd`, which copy another node's data, count as restating a version. The text leaves them out.
- **Details:** [conflicts (opus), sections 1.1](../storage-sync-drafts/conflicts-opus.md#11-what-a-set-data-carries) and [1.7](../storage-sync-drafts/conflicts-opus.md#17-labels-of-versions), and [section 10, question 7](../storage-sync-drafts/conflicts-opus.md#10-open-questions-for-the-owner)

### add-node-time-shape

- **Question:** What is the shape of the optional creation time on an add-node, `[wall, counter]` or `[wall, counter, device]`, and which key holds it?
- **The text assumes:** nothing about the key, the shape or what makes a value malformed. The decided rules are stated: the field is optional, only add-node has it, and a time later than its operation's is clamped. There is no recommendation. One draft suggests key 5 for `[wall, counter]`, since the removal actions use key 4. The other gives no key. The `null` "unknown" value of the second draft is not needed for imports now that the import flag exists, but no source drops it.
- **Details:** [decision log, Clocks and times](../storage-sync-decisions.md#clocks-and-times-batch-4-and-the-date-tree-redesign), [date tree (fable), section 3.1](../storage-sync-drafts/datetree-fable.md#31-in-operations-permanent), [date tree (opus), section 4](../storage-sync-drafts/datetree-opus.md#4-operation-format-permanent)

### new-field-writer-rule

- **Question:** Does the writer rule stay that a new field may only add information a reader could ignore, and that a change to what an action does is always a new action kind? Readers now defer any operation with an unknown key, so no reader ignores a field.
- **The text assumes:** nothing. There is no recommendation. The text says only that new kinds and keys can be added, and that older readers defer the operations that use them.
- **Details:** [decision log, 6.5 under Blobs and evolution](../storage-sync-decisions.md#blobs-and-evolution-batch-6)

### integer-range

- **Question:** Is every unsigned integer of format version 1 below 2^63, so that it fits SQLite's signed 64-bit `INTEGER`? This needs only a yes.
- **The text assumes:** yes. An operation or segment with a larger value is invalid, and a seq is in `1 ..< 2^63` in every format version.
- **Details:** [decision log, entry 6.4](../storage-sync-decisions.md#blobs-and-evolution-batch-6)

### segment-target-size

- **Question:** Do writers aim for segments of 4 MiB when they split their operations for upload? This needs only a yes. The limit on operations, the cap on merged segments and the largest segment a reader must accept are questions of their own.
- **The text assumes:** yes.
- **Details:** [decision log, entry 6.4](../storage-sync-decisions.md#blobs-and-evolution-batch-6)

### nid-normalization

- **Question:** Do node ids need any normalization rule? They are 12 ASCII characters. This needs only a yes to having no rule.
- **The text assumes:** no rule is needed. Node ids are compared exactly.
- **Details:** [decision log, entry 1.2](../storage-sync-decisions.md#edges-nodes-adds-and-removals-batch-1)

### names-not-in-operations

- **Question:** Is it right that operations never hold a device's name, and that names come from the devices' statuses through a local table, with a short id to tell equal names apart? This needs only a yes.
- **The text assumes:** no operation holds a device's name. Other chapters state the rest: Devices and the directory, Local database, and Data conflicts in use.
- **Details:** [decision log, entry 2.5](../storage-sync-decisions.md#node-data-and-conflicts-batch-2-and-the-conflict-syntax), [devices, section 5](../storage-sync-drafts/devices.md#5-device-names-replaces-decision-25s-proposed-mechanism)

### concurrent-renames-and-moves

- **Question:** When two devices concurrently rename or move the same edge, do both new edges stay, so that the user removes one? This needs only a yes.
- **The text assumes:** yes, both stay. This follows from add-wins.
- **Details:** [decision log, entries 3.1 and 3.2](../storage-sync-decisions.md#commands-that-rearrange-facts-and-mg-batch-3), [batch 3 (opus), sections 2.2](../storage-sync-drafts/batch3-opus.md#22-concurrency) and [3.2](../storage-sync-drafts/batch3-opus.md#32-concurrency)

### replaces-other-nodes

- **Question:** A set-data's replaces list may name versions of other nodes, though no writer needs this. Is it right to tolerate such lists, say that writers never write them, and accept that they don't touch the other nodes for node times or for the checks after a deletion?
- **The text assumes:** yes, as review question 1 recommends. Such a list still kills the tags it names, and the operation is valid.
- **Details:** [review question 1, "Also under this heading"](../storage-sync-drafts/review-findings-questions.md#1-what-may-be-redacted-and-what-a-redacted-action-carries), [finding 28](../storage-sync-drafts/decided-review-data-model.md#10-smaller-points)

### import-flag-value

- **New:** Suggested
- **Question:** Is the import flag's value the CBOR `true`, or a type that version 1 already uses (such as the unsigned integer 1)? The only draft that defines the flag uses `true`, but booleans are not among the types allowed in version-1 operations.
- **The text assumes:** `true`, allowed only as the value of this flag. Any other value makes the operation invalid, `false` included.
- **Details:** [operation log, section 1.3](../storage-sync-drafts/oplog-v2.md#13-operations), [prototype specification, Encoding](../storage-sync.md#encoding)

### replaces-always-present

- **New:** Suggested
- **Question:** Does every set-data carry its replaces list even when it is empty, or is an empty list left out? Leaving it out saves 2 bytes, but a missing list and an empty one are then both possible encodings unless one is made invalid.
- **The text assumes:** always present. A set-data without it is invalid. Both conflicts drafts specify and recommend this, but one of them also asks it as a question, and the decision log records no answer.
- **Details:** [conflicts (fable), section 10, question 11](../storage-sync-drafts/conflicts-fable.md#10-open-questions-for-the-owner), [conflicts (opus), section 1.1](../storage-sync-drafts/conflicts-opus.md#11-what-a-set-data-carries)

### inconsistent-inline-comparison

- **New:** Suggested
- **Question:** Two encodings of one operation differ only in inline content that doesn't match its hash or size. Are they the same operation? The decision log says that encodings are the same if they are equal once inline content is removed, which says yes if read literally. The compaction design removes only consistent inline content, which says no. One encoding is invalid and applies as nothing, while the other may be valid.
- **The text assumes:** no. Only consistent inline content is ignored when operations are compared, so an invalid operation and a valid one can't be taken for the same operation. The decision that inconsistent inline content makes an action invalid came after the trimming rule in the decision log.
- **Details:** [decision log, Trimming and When a set-data carries its content inline](../storage-sync-decisions.md#label-text-inline-data-and-blobs), [compaction, Forms of an operation](../storage-sync-drafts/compaction-v2.md#operations-forms-of-an-operation-new-subsection-after-unknown-data-is-preserved)

### invalid-and-unknown

- **New:** Suggested
- **Question:** An operation of a known format version has an unknown action kind or key and also a known field that breaks a rule. Does it wait for an upgrade, or is it invalid and applied as nothing at once? The sources disagree.
- **The text assumes:** it waits. The groups draft defers operations with unknown kinds or keys first, and judges validity only once nothing in the change waits. The prototype's specification and shared vectors treat it as invalid: "an unknown key does not excuse a known field of the wrong type". The result is the same for every device once upgraded, as long as newer programs don't loosen the rules for known fields.
- **Details:** [groups, Applying a change](../storage-sync-drafts/groups-v2.md#applying-a-change-replaces-the-first-two-paragraphs-of-applying-an-operation-and-the-sections-title), [prototype specification, Encoding](../storage-sync.md#encoding), [vector generator, `known-key-other-type-with-unknown-key`](../storage-sync-vectors/generate.py)

### operation-limit-scope

- **New:** Suggested
- **Question:** Does the limit on an operation's size bind operations of later format versions? Because a segment may be 1 KiB larger than the limit, an operation slightly over the limit can arrive in a valid segment. A version-1 reader could then skip it as invalid, while a newer reader applies it.
- **The text assumes:** it binds only version 1. A version-1 reader defers a larger operation of an unknown version if its segment is valid. The groups draft calls any larger operation invalid, but also says that older readers read only three keys of an operation of another version. Its question 1 says a future action with a larger payload needs a new format version, and that older readers would see such segments as invalid. Either answer leaves the segment limit binding every format version, so an operation more than about 1 KiB over the limit needs a new object format (`ops/v2/`) whatever the answer. The answer decides only the band of about 1 KiB that a valid segment can hold above the limit.
- **Details:** [Operations: Limits](operations.md#limits), [Object storage: Segments](object-storage.md#segments), [groups, "Encoding, sizes"](../storage-sync-drafts/groups-v2.md#encoding-sizes-replaces-actions-apply-in-array-order--are-split-see-seed-operations) and [question 1](../storage-sync-drafts/groups-v2.md#1-the-operation-limit-4-mib-or-keep-64-mib-old-questions-3-and-7), [compaction, "Segment size a reader must accept"](../storage-sync-drafts/compaction-v2.md#object-storage-compaction-and-snapshots-replaces-compaction-not-in-version-1-of-the-implementation)

### chunked-data-later

- **Question:** A device that isn't upgraded would defer the first chunked write of another device, and everything that device writes afterwards. Is adding chunked data later still cheap enough to leave chunking out of version 1?
- **The text assumes:** Version 1 has no chunking, and chunking can be added later with a new action kind or key. It says that the cost still has to be confirmed.
- **Details:** [decision log, 6.2 under Blobs and evolution](../storage-sync-decisions.md#blobs-and-evolution-batch-6)

### status-before-first-segment

- **New:** Suggest 1, since one source calls the rule permanent
- **Question:** Must a device's status always exist before its first segment? The devices design says yes, and calls it permanent. The merge uploads its own history before it writes its own status, and uploads other devices' operations before it writes their statuses, so that each head is at a whole change. Restores write statuses after operations too.
- **The text assumes:** The rule holds except in restores and unions, which upload operations first. The merge text points out the contradiction.
- **Details:** [devices, permanent rules](../storage-sync-drafts/devices.md#11-what-is-permanent-and-what-is-policy) and [operation log, merging graphs, steps 3 to 5](../storage-sync-drafts/oplog-v2.md#111-merging-graphs-new-subsection-after-restoring-a-remote-replaces---merge-in-sync-configuration)

### blob-names

- **Question:** How should the bucket name blobs: by a keyed hash under one name key that survives rotations, under a name key per graph key, or by a random id stored in each set-data? This decides what the provider and a holder of a replaced key can learn, and whether names change at a rotation.
- **The text assumes:** one name key for a chain of keys. A restore that holds no key starts a new one, and readers then try the other name keys they know.
- **Details:** [encryption question 1](../storage-sync-drafts/encryption-v2.md#1-how-blobs-are-named-old-question-1-widened-by-d7s-revisit)

### random-or-deterministic-sealing

- **Question:** Should each write be sealed under a fresh random salt, or under a salt computed from the content, so that writing the same content twice gives the same bytes? With random salts, names still come from a keyed hash of the content.
- **The text assumes:** a random salt for every write of every kind. Segments, manifests and parts have a content tag in their names, and blobs have a blob tag. (With content salts, checking a blob's hash while sealing it would also be a rule that keeps the cipher safe. With random salts, it only keeps wrong content out of the bucket.) The draft's third option makes names random too. The recommendation of random salts is firmer because, with content salts, a holder of a replaced key can test guesses of statuses written after a rotation. The owner said they would look at deterministic encryption as a whole with this question.
- **Details:** [encryption question 2](../storage-sync-drafts/encryption-v2.md#2-deterministic-or-random-bytes-d7s-revisit-for-every-kind), [encryption, Part 3: where the design relies on deterministic names and bytes](../storage-sync-drafts/encryption-v2.md#part-3-deterministic-encryption-where-the-design-relies-on-it-not-spec-text)

### rotated-out-device

- **Question:** A device knows that its key was replaced, but iCloud Keychain hasn't delivered the new one. Should it stop uploading, or go on with the old key? It is a sync rule, not format, but it goes with rotation, so it is asked before the freeze.
- **The text assumes:** it stops uploading and compacting, and writes no status, until the new key arrives.
- **Details:** [encryption question 4](../storage-sync-drafts/encryption-v2.md#4-a-rotated-out-device-while-the-new-key-has-not-arrived-old-question-3)

### refuse-old-key-objects

- **Question:** Should devices refuse objects that were sealed with a replaced key after a rotation? That needs a permanent cutoff field in key records.
- **The text assumes:** no refusal and no such field. Cutting off a lost device is done by revoking its credential.
- **Details:** [encryption question 5](../storage-sync-drafts/encryption-v2.md#5-refusing-old-key-objects-written-after-a-rotation-old-question-4)

### re-encrypt-after-rotation

- **Note:** Decided together with rotation. Changing it later needs no format change.
- **Question:** After a rotation, are old segments rewritten under the new key? That helps only against someone who holds an old key and gets the bucket's contents later, and it leaves blobs under the old key. It also needs an exception to the rule against writing a block again with nothing new in it.
- **The text assumes:** never, as recommended. An ordinary merge still seals its output with the current key.
- **Details:** [compaction question 10](../storage-sync-drafts/compaction-v2.md#10-re-encrypting-old-segments-after-a-rotation-old-question-11)

### chunk-size

- **Question:** How large are the chunks that an object is sealed in, 64 KiB or 1 MiB? The size is permanent.
- **The text assumes:** 64 KiB (65,536 bytes).
- **Details:** [encryption question 8](../storage-sync-drafts/encryption-v2.md#8-chunk-size-old-question-2)

### rotation-confirmation

- **Question:** Should key records that list older keys, supersession records, rotation that only goes forward, and one iCloud Keychain item per key be part of version 1 as described? After two rotations at once, every device takes the larger key id. The owner asked to understand rotation better before the format is frozen.
- **The text assumes:** yes, all of it.
- **Details:** [encryption, Keys in the bucket](../storage-sync-drafts/encryption-v2.md#keys-in-the-bucket-new-section-after-encryption), [rotation explainer](../storage-sync-drafts/encryption-rotation-explainer.md#how-replacing-a-graphs-key-works) (with the corrections in encryption-v2, Part 10)

### name-key-check

- **New:** Suggest 1, with rotation, since readers must agree on which key records are valid
- **Question:** What should a reader check about name keys when a key record lists older keys with different name keys? This happens if a lost key is found after a restore under a new key, or if two restores each start a name key. The next rotation then makes a record that the current check calls junk, and no device can use its key.
- **The text assumes:** the check as drafted, with this problem stated. There is no recommendation.
- **Details:** [encryption, Key records](../storage-sync-drafts/encryption-v2.md#keys-in-the-bucket-new-section-after-encryption) and [Part 9, item 3](../storage-sync-drafts/encryption-v2.md#part-9-problems-found-in-the-specification-and-other-drafts-not-spec-text)

### segment-cap

- **Question:** How large may a merged segment be, 4 MiB or 16 MiB? The size limit that every reader must accept is permanent and follows from the larger of this cap and the operation limit.
- **The text assumes:** 4 MiB for the whole plaintext of any segment with more than one operation, and a limit of 4 MiB plus 1 KiB for readers.
- **Details:** [compaction question 6](../storage-sync-drafts/compaction-v2.md#6-fan-in-and-cap-old-question-3), the cap only

### undecodable-operations

- **Question:** May a compactor merge operations that it cannot decode (unknown kinds, unknown format versions, invalid operations), and may it rely on the parts of an operation that the same-operation rule reads staying the same in every later format version?
- **The text assumes:** yes to both, which makes key 5, each action's key 0, and key 4 of kind 5 permanent in every later format version.
- **Details:** [compaction question 7](../storage-sync-drafts/compaction-v2.md#7-compacting-operations-a-device-cannot-decode-and-what-comparisons-may-assume-of-future-versions-old-question-9-decision-66-is-tentative)

### compaction-permanent-points

- **Question:** Are these the right permanent rules for compaction: merged segments are ordinary segments, readers accept segments up to the operation limit plus 1 KiB, and `snapshots/` is the prefix for snapshots, whose unknown formats readers ignore? Each needs only a yes. (Complete history and the same-operation rule are decided, and the operation limit is a question of its own.)
- **The text assumes:** yes.
- **Details:** [compaction, Part 3](../storage-sync-drafts/compaction-v2.md#part-3-what-is-permanent-and-what-is-policy)

### directory-contents

- **Question:** What is the plaintext format of the directory object (`devices/v1/directory`), and how does a later version extend it?
- **The text assumes:** It lists device ids and should name the graph id. Its encoding is left open. There is no recommendation beyond naming the graph id.
- **Details:** [encryption, Part 9, item 19](../storage-sync-drafts/encryption-v2.md#part-9-problems-found-in-the-specification-and-other-drafts-not-spec-text)

### directory-retirements

- **Question:** Does the directory mark retired ids? If so, is that written before or after the retired status?
- **The text assumes:** A retirement writes the directory. What it changes there, and the order of the two writes, are left open. There is no recommendation.
- **Details:** [encryption, Part 9, item 19](../storage-sync-drafts/encryption-v2.md#part-9-problems-found-in-the-specification-and-other-drafts-not-spec-text)

### directory-id-removal

- **Question:** Are ids ever removed from the directory?
- **The text assumes:** It lists every device id that ever announced, retired ones included. Whether ids can be removed is left open. There is no recommendation.
- **Details:** [encryption, Part 9, item 19](../storage-sync-drafts/encryption-v2.md#part-9-problems-found-in-the-specification-and-other-drafts-not-spec-text)

### status-full-log-element

- **New:** Suggest 1, since it is stored in every status; it needs only a yes
- **Question:** Should a status say whether the device keeps the full log as a three-valued element 8: 0 no, 1 yes but not complete, 2 complete? What a status carries is decided, but not this encoding.
- **The text assumes:** element 8 with these values, left out of statuses written for other devices. Only a complete log counts for the warning.
- **Details:** [oplog, section 1.15](../storage-sync-drafts/oplog-v2.md#115-devices-amendments-to-the-devices-design), [review question 15](../storage-sync-drafts/review-findings-questions.md#15-which-full-logs-count-for-the-none-keeps-it-warning)

### full-log-status-write

- **New:** Suggest 1, with `status-full-log-element`
- **Question:** If a status says whether the device keeps the full log, should a device write its status when only that value changes? The status rules don't make it do so until the engine restarts.
- **The text assumes:** There is no extra status write when only this value changes.
- **Details:** [oplog, section 1.15](../storage-sync-drafts/oplog-v2.md#115-devices-amendments-to-the-devices-design), [review question 15](../storage-sync-drafts/review-findings-questions.md#15-which-full-logs-count-for-the-none-keeps-it-warning)

### operation-encoding

- **New:** Suggest 1. It was settled without the owner, in the first prototype specification, and was never asked. It needs only a yes. Changing it after the freeze takes a new operation format version, and every reader keeps decoding version 1 for good.
- **Question:** Is the byte format of an operation right? Operations are deterministic CBOR (RFC 8949 section 4.2.1) that uses only unsigned integers, byte and text strings, arrays, maps with unsigned keys and `null`. Decoding has two phases, with nesting of at most 16 levels and the NaN rule. Keys 0 (format version), 1 (device, 16 random bytes) and 2 (seq) are the same in every format version. Keys 3 to 5 hold the clock's wall time, its counter and the actions. An action is a map with its kind in key 0, kinds 1 to 5 and their field keys as tabled. NIDs are text strings, and a tag is `[bytes16, uint, uint]`. A list of tags that isn't sorted or has a duplicate makes its operation invalid. A set-data's key 3 is present exactly when key 2 is a hash. A segment's plaintext is `[1, graph id, device, seq start, seq end, [op bytes]]`.
- **The text assumes:** all of this, as stated under Operations and Object storage: Segments, and the device id's size under Identifiers and clocks. Set-data's keys 4 to 6, key 6, key 7, the add-node time and the `true` type are open questions of their own. The HLC with a 64-bit wall time and a 32-bit counter, BLAKE3, `(device, seq)` as an operation's identity and kind 0 being reserved are the owner's. The device id's size is part of this question.
- **Details:** [prototype specification, Encoding](../storage-sync.md#encoding), [decision log, Foundations of the format](../storage-sync-decisions.md#foundations-of-the-format)

### graph-id-size

- **New:** Suggest 1. The size was settled without the owner, in the first prototype specification. It needs only a yes. A graph id is in every object name, segment, status and key record, and in the key derivations, so changing its size after the freeze takes a new format version.
- **Question:** Is a graph id 16 random bytes? That the graph keeps one id for good is the owner's decision. Only the size is in question.
- **The text assumes:** 16 random bytes, generated when the graph is created, and written as lowercase hex in object names.
- **Details:** [prototype specification, Identifiers and clocks](../storage-sync.md#identifiers-and-clocks), [decision log, Foundations of the format](../storage-sync-decisions.md#foundations-of-the-format)

### object-names

- **New:** Suggest 1. It was settled without the owner, in the encryption, compaction and operation log drafts, and was never asked. It needs only a yes. Changing a name after the freeze takes a new `v…` path component, which version-1 readers never read.
- **Question:** Are the bucket's object names right? Segments are `ops/v1/<device>/<seq end>-<seq start>-<tag prefix>.seg`, with seqs zero-padded to 20 digits so that names sort by their last seq. The other names are `keys/v1/<id>.key` and `.next-<id>`, `devices/v1/<device>`, `devices/v1/directory` and `snapshots/v1/…`. A new envelope or plaintext format takes a new `v…` component. The name of a content-named object or of a key or supersession record never holds two different plaintexts. That rule follows from naming objects by their content and from never replacing records, so it is part of this question and not one of its own.
- **The text assumes:** the names in the table under Object storage: Layout, and the rule under Content-named objects and bookkeeping objects. The status and directory names are the owner's. Blob names are the open question `blob-names`, and the tag prefix depends on `random-or-deterministic-sealing`.
- **Details:** [encryption, Object storage](../storage-sync-drafts/encryption-v2.md#object-storage-replaces-the-layout-the-key-paragraph-the-segment-format-paragraph-and-the-first-sentence-of-the-checks), [compaction, Snapshots](../storage-sync-drafts/compaction-v2.md#snapshots) (older than this specification: it names snapshot objects by a content hash, not by `<tag prefix>`), [Object storage: Layout](object-storage.md#layout), [decision log, Encryption](../storage-sync-decisions.md#encryption)

### cipher-and-kdf

- **New:** Suggest 1. An agent offered to make this call unless the owner wanted it, and the owner didn't answer, so it was settled without the owner. It needs only a yes. Changing it after the freeze takes a new envelope version under a new path component.
- **Question:** Should the encryption layer use ChaCha20-Poly1305 as its cipher, rather than AES-GCM (both are in CryptoKit), and HKDF and HMAC with SHA-256 for keys and names? Using only CryptoKit is the owner's requirement.
- **The text assumes:** ChaCha20-Poly1305 (RFC 8439), HKDF (RFC 5869) and HMAC (RFC 2104) with SHA-256, as under Encryption: Primitives.
- **Details:** [decision log, Encryption](../storage-sync-decisions.md#encryption), [encryption, Encryption](../storage-sync-drafts/encryption-v2.md#encryption-new-section-after-blobs-and-before-object-storage)

### envelope-and-derivations

- **New:** Suggest 1. It was settled without the owner: both encryption drafts and the combined design chose it, and it was never shown to the owner. It needs only a yes. Changing it after the freeze takes a new envelope version under a new path component.
- **Question:** Is the encryption layer's fixed layout right? It covers the key id, encryption key and first name key derivations with their `info` strings, the vv tag `hmac(N, 9 ‖ V)` that names snapshot directories, and envelope kinds 1 to 8, with later kinds starting at 10 so that no kind shares the domain byte 9 of vv tags. It also covers the envelope: the 53-byte header (`gso`, envelope version, kind, key id, salt), the object key, the nonce (chunk index and a last-chunk byte), the header as associated data, and the 8-byte length before the content. Padding (Padmé) is the owner's, and the chunk size, the content tag and the blob tag are open questions of their own.
- **The text assumes:** the layout under Encryption: Graph keys, Names, Object kinds and Envelope. Later object kinds start at 10, since the vv tag's domain byte 9 would otherwise be the next kind's content tag domain. The drafts said only that later kinds take the next numbers.
- **Details:** [decision log, Encryption](../storage-sync-decisions.md#encryption), [encryption, Encryption](../storage-sync-drafts/encryption-v2.md#encryption-new-section-after-blobs-and-before-object-storage), [encryption, Part 5](../storage-sync-drafts/encryption-v2.md#part-5-what-is-permanent-not-spec-text)

### key-code-format

- **New:** Suggest 1. The decision log says it was settled without the owner, in the combined design. It needs only a yes. A code that was shown and saved must stay valid, so after the first code is shown, a change takes a new prefix, and readers keep accepting `gk1-` codes for good.
- **Question:** Is this the format of the key code? A graph key is shown as `gk1-` followed by 55 characters in groups of 5: the Crockford base32 (`0-9a-z` without `i l o u`) of the 32 key bytes and the first 2 bytes of their SHA-256 as a check, read as one bit string, most significant bit first, so the 3 spare bits are at the end. Readers accept either case, ignore spaces and hyphens, and read `i` and `l` as `1` and `o` as `0`.
- **The text assumes:** this format, as under Encryption: Keys on devices. That the apps may show the key, behind device authentication, is the owner's.
- **Details:** [decision log, Encryption](../storage-sync-decisions.md#encryption), [encryption, Keys on devices](../storage-sync-drafts/encryption-v2.md#keys-on-devices-new-paragraphs-in-sync-configuration)

### status-encoding

- **New:** Suggest 1. What a status holds is the owner's, but its encoding was settled without the owner and was never shown to the owner. It needs only a yes. Changing it after the freeze takes a new status directory, `devices/v2/`.
- **Question:** Is the encoding of a device status right? It is a CBOR array: element 0 is the status format version, then the graph id, device, head, version vector (pairs sorted by device), name, program text, and retired (`null` or `[wall ms, by device]`). Readers ignore elements they don't know, so later versions may append. A changed meaning needs `devices/v2/`.
- **The text assumes:** this encoding, as under Devices and the directory: The status object. Element 8 is the open question `status-full-log-element`. A status under `devices/v1/` whose element 0 isn't 1 needs an upgrade, although no writer that follows the text writes one there.
- **Details:** [Devices and the directory: The status object](devices-and-the-directory.md#the-status-object), [devices, The status object](../storage-sync-drafts/devices.md#2-the-status-object-new-subsection-under-object-storage) (older than this specification: it seals statuses with a content salt, and says nothing writes a retired status again), [decision log, Devices and discovery](../storage-sync-decisions.md#devices-and-discovery-batch-5)

### label-node-existence

- **New:** Suggest 1. The labels drafts added it after the owner's answer on node existence, which came before labels were nodes, and it was never asked. It needs only a yes. Every device computes existence from all operations and never stores it, so a new operation format version wouldn't change how existing operations count. Changing it after the freeze takes an upgrade of every device, during which devices show different sets of nodes and the writes that depend on existence (ensuring add-nodes, refusing `*@P`) differ too.
- **Question:** Does a node exist while it labels a live edge, even if it has no tag, edge or data of its own? Without the rule, a label whose own creation hasn't arrived, or was removed, could label edges while it doesn't exist.
- **The text assumes:** yes, as under Merge semantics: Node existence. The other cases there are the owner's.
- **Details:** [decision log, Edges, nodes, adds and removals](../storage-sync-decisions.md#edges-nodes-adds-and-removals-batch-1), [labels (opus), 1.2](../storage-sync-drafts/labels-opus-v2.md#12-label-nodes-are-ordinary-nodes), [labels (fable), 2.1](../storage-sync-drafts/labels-fable-v2.md#21-edges-and-label-nodes)

## Before real data syncs

No format change, but devices could disagree, or data could be lost. Some of these need only a yes before such operations enter real history.

### deleted-node-times

- **Question:** Are creation and modification times kept for every node that any applied operation touched, or dropped when a node no longer exists? If they are dropped, devices can show different times for a node that reappears.
- **The text assumes:** they are kept for every touched node.
- **Details:** [compaction question 2](../storage-sync-drafts/compaction-v2.md#2-node-times-for-nodes-that-no-longer-exist-new-from-t2-and-the-snapshot)

### deletion-leaves-a-mark

- **Question:** Does deleting a node always write a deletion version of its data, even when the node has no data? Otherwise, an edit made concurrently on another device can leave the node alive but unreachable, with no conflict shown. Nodes that survive a deletion would then be found by a query, and no notice would be stored.
- **The text assumes:** yes, always, even when the only current versions are deletions. The last part was worked out from the case in the review: if the second deletion wrote nothing, a concurrent edit would replace the old deletion and no conflict would show. The text keeps the stored notice, which is decided, and marks where the query would replace it. The recommended query lists every node that exists, has a deletion among its current versions, and has no live edge leading to it, and nothing is stored or dismissed.
- **Details:** [review question 8](../storage-sync-drafts/review-findings-questions.md#8-finding-nodes-that-survived-a-deletion)

### one-command-one-change

- **Note:** Not new. The decision log lists it as assumed, without a group, so its place here is only a suggestion.
- **Question:** Is each command one change that every device applies whole, with each command of a `;` sequence and each target of `at` as its own change? This is recommended and assumed, and needs only a yes.
- **The text assumes:** yes. That a URL import belongs to its command's change is already decided. The brief listed this as a group 4 item. It is left open because the boundaries between changes, and the one timestamp of each, go into stored operations. A later rule could only affect new history. Nothing would be lost, and devices would not disagree.
- **Details:** [decision log, entry 3.4, under Foundations of the format](../storage-sync-decisions.md#foundations-of-the-format), [groups Part 1, Operations](../storage-sync-drafts/groups-v2.md#operations-replaces-the-opening-paragraph-an-operation-is-one-transaction-)

### label-touched-by-add

- **New:** Suggested
- **Question:** Does adding an edge with a label change the label node's modification time? The decision says that removing an edge counts for both endpoints and not for its label, and otherwise that every action touching a node counts. It doesn't say whether an add-edge touches its label. All devices must use the same rule.
- **The text assumes:** it doesn't, so adding and removing an edge touch the same two nodes.
- **Details:** [decision log, entry T2, under Clocks and times](../storage-sync-decisions.md#clocks-and-times-batch-4-and-the-date-tree-redesign)

### creation-time-without-add-node

- **New:** Suggested
- **Question:** What creation time does a node have when no add-node action ever named it, for example when only an edge names it? Is it unknown, or does it come from the first operation that named the node? Correct writers add each new node, so this arises only with a faulty writer, for an id that only labels edges, or until a missing operation arrives.
- **The text assumes:** nothing. It says that the rule isn't settled. All devices must use the same rule. The compaction draft mentions both answers in passing, in the example of its question 2.
- **Details:** [compaction question 2](../storage-sync-drafts/compaction-v2.md#2-node-times-for-nodes-that-no-longer-exist-new-from-t2-and-the-snapshot), [decision log, Clocks and times](../storage-sync-decisions.md#clocks-and-times-batch-4-and-the-date-tree-redesign)

### check-change-when-written

- **Question:** Does a writer decode and validate each change before committing it, or is a change checked only before it is uploaded? What does the engine do if its own check still fails? It is asked before real data syncs because otherwise a local graph can build months of changes on an invalid operation, and then be unable to sync.
- **The text assumes:** Writers validate at commit and roll back on failure. The engine also checks before uploading, and stops uploads if that fails.
- **Details:** [groups question 10](../storage-sync-drafts/groups-v2.md#10-validating-own-changes-when-they-are-written-new-refined-2026-11-14-was-part-8-item-9)

### restore-needs-complete-log

- **Question:** Does a restore need a complete log or an export? A restore from part of a log writes heads that are too low.
- **The text assumes:** It needs a complete log or `--from`. Otherwise it refuses, and names the devices whose statuses say that they hold a complete one.
- **Details:** [operation log question 3](../storage-sync-drafts/oplog-v2.md#3-what-a-restore-needs-and-how-it-runs), part A

### writes-during-restore

- **Question:** Can clients write while a restore runs, or does the restore hold writes until its upload ends?
- **The text assumes:** Clients may go on writing, and an interrupted upload resumes from `history_upload`.
- **Details:** [operation log question 3](../storage-sync-drafts/oplog-v2.md#3-what-a-restore-needs-and-how-it-runs), part B

### recovery-pause-flag

- **Question:** Do a recovery and the user's pause share one flag, cleared by `ge sync resume`?
- **The text assumes:** There is one `paused` flag, and `resume` clears it, also when a recovery that didn't finish left it set. A recovery refuses on a paused graph.
- **Details:** [operation log question 3](../storage-sync-drafts/oplog-v2.md#3-what-a-restore-needs-and-how-it-runs), part C

### missing-blob-uploads

- **Question:** Does every engine repair blobs that the remote lacks? What starts that on devices other than the one that ran the restore, and which references count? An iPhone that holds the only copy finds nothing wrong with its own operations, and has no `ge`, so none of the proposed triggers starts the repair there.
- **The text assumes:** A restore, `remote repaired` or `ge sync repair-blobs` starts a repair on the device where it runs. The trigger on other devices is missing. Uploads of history also upload their blobs first, so restores keep this rule although the question says their separate blob step could go.
- **Details:** [operation log question 4](../storage-sync-drafts/oplog-v2.md#4-uploading-blobs-the-remote-lacks-during-restores-only-or-as-a-standing-duty)

### partial-exports

- **Question:** May a device with an incomplete log export it?
- **The text assumes:** A device with an incomplete log refuses without `--partial`.
- **Details:** [operation log question 5](../storage-sync-drafts/oplog-v2.md#5-exports-of-an-incomplete-log-and-what-an-export-holds-besides-segments)

### export-device-records

- **Question:** Does an export hold only segment files, or also each device's name and retirement as the exporting database knew them? It is asked before real data syncs because it sets the layout of exports, which are kept as backups.
- **The text assumes:** Exports hold segment files only.
- **Details:** [operation log question 5](../storage-sync-drafts/oplog-v2.md#5-exports-of-an-incomplete-log-and-what-an-export-holds-besides-segments)

### export-unknown-ids

- **Question:** What does a restore from an export write for an id that only the export knows?
- **The text assumes:** A retired status, at the end of the last whole change uploaded for that id. The recommendation's claim that a live device retired this way can rejoin without losing anything isn't always true (see `retired-head-mismatch`).
- **Details:** [operation log question 5](../storage-sync-drafts/oplog-v2.md#5-exports-of-an-incomplete-log-and-what-an-export-holds-besides-segments)

### add-existing-graph

- **Question:** What does `ge sync add` do when the remote already holds a graph with this id? In particular, what can the original do if its copy synced first, since neither adding nor merging works then?
- **The text assumes:** nothing
- **Details:** [operation log question 10](../storage-sync-drafts/oplog-v2.md#10-switching-to-synced-when-the-remote-already-holds-a-graph-of-that-id)

### full-log-off-deletes

- **New:** It is in group 4 as part of operation log question 1; suggest 2, since it can lose data
- **Question:** When a device stops keeping the full log, does it delete the history it holds, or does deleting take a separate command? If the remote has lost some of it unnoticed, this may be the only copy.
- **The text assumes:** it deletes the history after a confirmation, as recommended. The warning checks whether another device has a complete log, not whether the remote does.
- **Details:** [operation log question 1](../storage-sync-drafts/oplog-v2.md#1-the-full-log-setting-its-name-its-controls-and-turning-it-off)

### durable-before-handing-on

- **Question:** Must an export make a local graph's operations durable? A power loss could otherwise roll them back and lead to other operations under the same seqs. The recommended durable commit before reading doesn't cover changes that another process writes between that commit and the start of the read transaction. A commit that changes no row may flush nothing (not tested).
- **The text assumes:** Every operation the export reads is durable before the first file is written. The exact method is missing. Copies of a directory still have no barrier.
- **Details:** [review question 13](../storage-sync-drafts/review-findings-questions.md#13-operations-handed-on-before-they-are-durable)

### export-into-new-directory

- **New:** It is in group 4 as half of operation log question 7; suggest 2
- **Question:** Does `ge sync restore <new dir> --from <export>` make a local graph? If so, how does it handle gaps, operations ahead of the clock or waiting for an upgrade, and devices that are alive and had announced more than the export holds? A local graph has no engine to retry deferred changes. Syncing it can leave out operations and publish heads that are too low, so this failed the conditions for an agent choice.
- **The text assumes:** It makes a local graph with a new device id, replays the export, and can be synced with `ge sync add`. The rules for the cases above are missing.
- **Details:** [operation log question 7](../storage-sync-drafts/oplog-v2.md#7-graphs-without-a-remote-rebuilding-and-restoring-a-local-graph)

### merge-leaves-old-remote

- **New:** Operation log question 9, listed in group 4; suggest 2
- **Question:** Before a synced source merges, does it upload its pending changes to its old remote, retire there, or do neither? The recommendation retires its id there and keeps using the id in the target. That breaks the decided rule that a device that has read its own status as retired never writes a live status under that id again. Doing nothing leaves its unannounced changes out of the old graph, so this failed the conditions for an agent choice.
- **The text assumes:** nothing
- **Details:** [operation log question 9](../storage-sync-drafts/oplog-v2.md#9-what-a-merge-does-to-the-remote-the-graph-leaves)

### merge-retired-source

- **New:** Suggest 2, with merge-leaves-old-remote
- **Question:** What does `join --merge` do if the source's own device id is already retired in its old remote? The merge writes a live status under that id in the target, but a device that has read its own status as retired never does that. The merge could refuse until the device rejoins, or take a new identity first.
- **The text assumes:** nothing
- **Details:** [operation log, merging graphs](../storage-sync-drafts/oplog-v2.md#111-merging-graphs-new-subsection-after-restoring-a-remote-replaces---merge-in-sync-configuration), [decision log, Devices and discovery](../storage-sync-decisions.md#devices-and-discovery-batch-5)

### copy-before-first-announcement

- **New:** Operation log question 13, listed in group 4; suggest 2
- **Question:** If a copy is detected after a graph switches to synced but before its first announcement, is its whole log renumbered, or is that log shared history? Suppose the original deletes an edge after the copy. The deletion kills the old id's tag, but the copy's renumbered tag stays live, so the edge comes back on every device. The duplicated operations can't be removed later. Under the alternative, the copy may publish a retired status for a live original. This failed the conditions for an agent choice.
- **The text assumes:** The ordinary rule, which renumbers everything above `uploaded_seq`, and its consequence that deletions can be undone.
- **Details:** [operation log question 13](../storage-sync-drafts/oplog-v2.md#13-a-copy-detected-before-a-switched-graphs-log-is-announced-new-refined-2026-11-14-from-groups-v2-part-8-item-14)

### renumbering-announced-operations

- **New:** Suggest 2
- **Question:** What happens if a merging device takes a new identity before its first announcement in the target? The merge resets `uploaded_seq` to 0, so the device also renumbers operations that its old remote announced. Example: an iPad deleted edge E, which the Mac added as `(mac, 10)`. The Mac applied that deletion and then merges. If it becomes a new id, E's add becomes `(new, 10)`. The Mac's tables have E's tag dead. Other devices apply `(new, 10)`, which the iPad's deletion doesn't name, so they show E. The same is true of replaces lists.
- **The text assumes:** The sources' rules, with this problem stated. How to avoid it is missing.
- **Details:** [operation log, merging graphs, step 2](../storage-sync-drafts/oplog-v2.md#111-merging-graphs-new-subsection-after-restoring-a-remote-replaces---merge-in-sync-configuration) and [groups, taking a new identity](../storage-sync-drafts/groups-v2.md#copies-of-a-database-taking-a-new-identity-amends-the-second-and-third-bullets)

### retired-head-mismatch

- **New:** Suggest 2
- **Question:** What does a retired device do before it rejoins if its retired head differs from `uploaded_seq`? Example 1: a status write raised the head to 600, its response was lost, and another device then retired it. Its `uploaded_seq` is still 500, so rejoining renumbers 501 to 600, which others may already have applied. Example 2: a restore from an old export retires the id at 500, but the device had announced through 600. Rejoining renumbers only operations above 600. Operations 501 to 600 reach nobody unless a complete log restores them.
- **The text assumes:** The old id uses `uploaded_seq` as the boundary, as in the sources, with both cases stated. The answer is missing.
- **Details:** [devices, rejoining](../storage-sync-drafts/devices.md#a-retired-device) and [operation log question 5](../storage-sync-drafts/oplog-v2.md#5-exports-of-an-incomplete-log-and-what-an-export-holds-besides-segments)

### resuming-history-upload

- **New:** Suggest 2
- **Question:** What must a device record to resume an upload of history after a crash? `history_upload` holds neither the union's last own seq at the local step nor the operations that it uploaded above a known head. If it crashes after uploading them and before raising the head, it finds them already in the target and may never announce them. A switch to synced with shared history doesn't record that upload at all.
- **The text assumes:** `history_upload` only starts a restore or union again. What else is needed is missing.
- **Details:** [operation log, schema](../storage-sync-drafts/oplog-v2.md#15-schema-amendments) and [merging graphs](../storage-sync-drafts/oplog-v2.md#111-merging-graphs-new-subsection-after-restoring-a-remote-replaces---merge-in-sync-configuration)

### remote-change-bookkeeping

- **New:** Suggest 2
- **Question:** If a graph moves or merges into another remote, what happens to the state recorded for the old one? This includes `status_etag` and the heads and ETags in `device`. A head kept from the old remote may be above the new remote's, so the device could apply operations that aren't announced there. But a restore or union still needs the names and retirements in `device`.
- **The text assumes:** Only that a merge resets `uploaded_seq` and `uploaded_key`. Otherwise nothing.
- **Details:** [operation log, moving a graph](../storage-sync-drafts/oplog-v2.md#110-restoring-a-remote-replaces-re-seeding-a-lost-remote-the-join-of-a-re-seeded-remote-and-its-five-steps) and [merging](../storage-sync-drafts/oplog-v2.md#111-merging-graphs-new-subsection-after-restoring-a-remote-replaces---merge-in-sync-configuration) and [devices, local database](../storage-sync-drafts/devices.md#7-local-database-amendments-to-schema)

### lost-operations-trigger

- **New:** Suggest 2; needs only a yes
- **Question:** If a status write is refused and the head there equals `uploaded_seq`, does the engine first check for lost own operations? One decision says to check when the head is below `uploaded_seq`. Another includes an equal head.
- **The text assumes:** It also checks when they are equal, before writing its status. This only adds a check.
- **Details:** [decision log, the operation log](../storage-sync-decisions.md#the-operation-log-as-the-definitive-copy) and [who writes statuses](../storage-sync-decisions.md#devices-and-discovery-batch-5)

### unreadable-blob-in-history

- **New:** Suggest 2
- **Question:** In an upload of history, if a local blob file can't be read and the operation that needs it belongs to another device, does the segment wait, or go without the blob? The decision covers only the device's own data.
- **The text assumes:** Own operations wait with `upload blocked`. Nothing for other devices' operations.
- **Details:** [decision log, unreadable blobs](../storage-sync-decisions.md#blobs-and-evolution-batch-6) and [operation log, blobs](../storage-sync-drafts/oplog-v2.md#113-blobs-amendments)

### own-operations-after-downgrade

- **New:** Suggest 2
- **Question:** After a downgrade, what does an engine do with its own operations in `op` that have a format version, kind or key it doesn't know? Does it upload them or wait? A check that they are valid can't pass, but they aren't invalid either. The same question arises when it takes a new identity, because it can't find and rewrite all the references in them. The decided rule for a newer own segment takes a new identity, which a downgrade can also cause, so it leads straight to this case. The sources cover only that segment and received operations.
- **The text assumes:** nothing
- **Details:** [decision log, newer-format segments](../storage-sync-decisions.md#devices-and-discovery-batch-5) and [unknown operations](../storage-sync-decisions.md#blobs-and-evolution-batch-6) and [groups, invalid operations and unknown data](../storage-sync-drafts/groups-v2.md#invalid-operations-and-unknown-data-amendments)

### restore-under-new-key

- **Question:** When every copy of a graph's keys is lost and a restore starts a new key, should it keep the objects sealed with the lost keys, delete them, or require an empty remote?
- **The text assumes:** it keeps them, readers pass over them, and compaction leaves the blocks they overlap unmerged.
- **Details:** [encryption question 3](../storage-sync-drafts/encryption-v2.md#3-a-restore-under-a-new-key-the-objects-sealed-with-the-lost-keys-new)

### newest-key-record-gone

- **Question:** If the record of the newest key disappears from the bucket, should engines go back to an older key, remember the key they last wrote with and stop when its record is gone, or stop whenever the Keychain has a key without a record? If they remember it, two more things need settling: how an engine recognizes that a restore has ended the stop, since its remembered key's own record stays missing, and what the stored value is called. The first is harder if the restorer never received the remembered key, because the new record then doesn't list it.
- **The text assumes:** engines remember the key they last wrote with, and stop uploading with `remote lost its keys` until a restore starts a new key. The text doesn't say how an engine recognizes that restore.
- **Details:** [encryption question 10](../storage-sync-drafts/encryption-v2.md#10-a-bucket-whose-newest-key-record-is-gone-new-2026-11-14)

### conditional-write-failures

- **Question:** What should a writer do when a conditional write fails with something other than 412, such as 409, 429, 404 or a lost response?
- **The text assumes:** 409, 429 and server errors are retried with backoff after reading the object again. A 404 on the device's own status means the status was lost, so the engine runs the checks for lost own operations and then creates it. A directory write whose response was lost is repeated after reading the directory.
- **Details:** [review question 17](../storage-sync-drafts/review-findings-questions.md#17-conditional-writes-that-fail-without-a-412)

### compaction-design-base

- **New:** Suggest 2, before any engine merges or deletes segments; it needs only a yes
- **Question:** Are the main choices of the compaction design right? They are: build blocks only from segments opened in the same pass; delete a segment only when segments that outrank it hold all its operations in forms at least as reduced; require every input's key; build snapshots from a log in a scratch database. The decision log says they are carried into the draft "but not decided", and they are not a numbered question. A wrong deletion rule could lose history.
- **The text assumes:** all of them. (The fan-in, and how and by whom snapshots are built, are separate choices. The 4 MiB cap and the replaced-key case have their own questions.)
- **Details:** [compaction, Part 1](../storage-sync-drafts/compaction-v2.md#part-1-specification-text) and [Part 4](../storage-sync-drafts/compaction-v2.md#part-4-failure-and-concurrency-for-what-is-new)

### restored-head-inside-segment

- **New:** Suggest 2: new devices can be held back without end
- **Question:** A restore can write a head that falls inside a merged segment. For example, the bucket lost a status but kept its segments, and the restorer holds less than the bucket. Readers don't fetch a segment that ends above the head, and the restore uploads nothing because the operations are already there. New devices then stop before that segment. Copying an old status back has the same effect. Should a restore upload the operations up to the head again as their own segment, or should readers fetch a segment that spans the head and apply only the operations through it? What about copied-back statuses?
- **The text assumes:** readers never fetch a segment that ends above the head, so these devices wait until the head is raised past the segment's end. There is no other rule. The draft's statement that "some segment ends exactly at the head" does not hold in this case.
- **Details:** [compaction, History is complete](../storage-sync-drafts/compaction-v2.md#object-storage-compaction-and-snapshots-replaces-compaction-not-in-version-1-of-the-implementation) and [Discovery after compaction](../storage-sync-drafts/compaction-v2.md#discovery-after-compaction-amendment-to-discovery)

### restored-status-fields

- **New:** Suggest 2
- **Question:** What should the required fields of a status written by a restore or a union contain when the writer lacks the values? This covers the version vector, the name, the program text, and the time and device of the retirement. The vector matters for a live status, because it feeds the conditions for trimming and collection. A union writes retired statuses for ids it may know nothing about, such as a local copy's original.
- **The text assumes:** names and retirements from the writer's `device` table, and the decided program text for a restore. It leaves the version vector unspecified, and for unknown devices the name, the retirement fields and a union's program text.
- **Details:** [devices, section 2](../storage-sync-drafts/devices.md#2-the-status-object-new-subsection-under-object-storage), [decision log, Devices and discovery](../storage-sync-decisions.md#devices-and-discovery-batch-5)

### restore-while-rotated-out

- **New:** Suggest 2, together with restore-under-new-key
- **Question:** Which key should a restore use when every key item of this device has a listed record, but it has no current key? The usual case is a rotated-out device: its keys are replaced, and the new one has not arrived. Should the restore wait, refuse, or start a new key?
- **The text assumes:** nothing. The draft's three cases don't cover this one.
- **Details:** [encryption, Restoring a remote](../storage-sync-drafts/encryption-v2.md#restoring-a-remote-encryption-paragraphs-replaces-the-encryption-amendments-to-re-seeding-a-lost-remote)

### divergence-over-lost-range

- **New:** Suggest 2, since devices end up with different data for good
- **Question:** What happens when a restore or a merge brings a different history of a device id over a range that the remote has lost, but that other devices applied before it was lost? For example, the remote lost a device's operations from seq 96 on while its head says 100, and a power-loss rollback left a copy with other operations at 96 to 100. The restore or merge compares only seqs that both sides hold, finds no difference and uploads its own 96 onward. Devices that applied the old 96 to 100 skip the new ones as duplicates and apply 101 onward on top of the old history, while a device that joins later gets the new ones.
- **The text assumes:** nothing detects or prevents it. The refusal at two histories of one device id covers only seqs that both sides hold.
- **Details:** [Rebuilding and recovery: Restoring a remote](rebuilding-and-recovery.md#restoring-a-remote) (step 2) and [Merging graphs](rebuilding-and-recovery.md#merging-graphs) (step 1), [Copies of a local graph](copies-and-device-identity.md#copies-of-a-local-graph), [Receiving](writing-and-applying-changes.md#receiving), [decision log, Groups question 8](../storage-sync-decisions.md#the-operation-log-as-the-definitive-copy), [analysis of 2026-12, C](../storage-sync-drafts/groups-questions-2026-12.md#c-what-detecting-two-histories-downloads)

### replay-run-at-log-end

- **New:** Suggest 2, since a device, and a local graph for good, can be left behind its own changes; it depends on `group-wrong-last`
- **Question:** When a replay meets a run of parts at the end of a device's `op` rows that stops short of its stated last seq, does it also read the next operation from `deferred` to find where the run ends?
- **The text assumes:** nothing. A rebuild replays `op` rows and then retries `deferred`, so as written the device stays behind the run until a discovery downloads the run again. A local graph never downloads, so it stays there. Reading `deferred` too would end the run as on first applying it.
- **Details:** [Finding the end of a change](writing-and-applying-changes.md#receiving), [Rebuilding](rebuilding-and-recovery.md#rebuilding) (steps 2 and 3), [Changes and groups: Where changes start and end](changes-and-groups.md#where-changes-start-and-end), [analysis and model of 2026-12, B](../storage-sync-drafts/groups-questions-2026-12.md#b-the-model-of-a-wrong-last-seq)

### rollout

- **Question:** What must the first version that syncs real data be able to do with a compacted remote, and in what order are snapshot building and merging added? It is a question of order, not of design.
- **The text assumes:** The first version can read a compacted remote. Building snapshots comes next, and then merging and deleting segments.
- **Details:** [compaction question 11](../storage-sync-drafts/compaction-v2.md#11-rollout-old-question-13)

### mg-creation-time

- **Question:** When two nodes are merged, does the survivor take the earlier of the two creation times? `mg` would write an add-node with the merged node's time, which stays on the survivor for good. This also settles what is written when that time is unknown. It needs only a yes, before such operations enter real history.
- **The text assumes:** Yes. `mg` writes one add-node with the merged node's creation time, or none if the time is unknown.
- **Details:** [T10 and review finding 26](../storage-sync-drafts/review-findings-questions.md#already-covered-by-an-open-question)

### mg-keep-write

- **New:** Suggest 2, since it can lose data
- **Question:** With `--keep`, does `mg` also write the survivor's own value again, so that two opposite merges end in a conflict instead of leaving neither node with data? The `mg` drafts do this, and a recorded item says it was kept, but there is no explicit answer. It needs an exception to the rule that data isn't set to the value it already has. A concurrent edit of the survivor then conflicts with its own unchanged value. For twins, merging in opposite directions with `--keep` also removes both membership edges, so writing the text again is not enough. Refusing `--keep` for twins would be.
- **The text assumes:** it isn't written, with the loss stated. The drafts recommend writing it. Nothing is recommended for twins.
- **Details:** [mg (Opus), sections 3.2](../storage-sync-drafts/mg-opus.md#32-d2-copying-plus-a-stub-decided) and [5](../storage-sync-drafts/mg-opus.md#5-concurrent-cases-as-the-model-computed-them), [mg (Fable), section 3.1](../storage-sync-drafts/mg-fable.md#31-candidate-2-copy-plus-stub-decided-33), [batch 3 (Opus), section 5.4](../storage-sync-drafts/batch3-opus.md#54-data), and [the decision log, `mg` on conflicted data](../storage-sync-decisions.md#commands-that-rearrange-facts-and-mg-batch-3)

### mg-on-conflicted-data

- **Note:** Ask with `mg-keep-write`. An agent chose this first, but the decision log assumes another answer until the owner confirms it, so it needs the owner.
- **Question:** What does `mg` do when the data of one of its nodes is in conflict? The decision log assumes that it refuses unless `--keep` settles the conflict, but there is no explicit answer.
- **The text assumes:** `mg` fails with `data-conflict`, with or without `--keep`, and the user resolves the conflict with one `sd` first. It is one rule with no exceptions, can't discard an edit the user hasn't seen, and can be relaxed later without a format change.
- **Other options:** Refuse unless `--keep` settles it (the log's assumption): one step instead of two, but it depends on what `--keep` writes (`mg-keep-write`), `--keep` doesn't choose among a survivor's own versions, and it would discard edits from other devices that the user may not have seen. Copy every version to the survivor: no refusal, but more to resolve afterwards, and another rule for data in `mg`.
- **Details:** [conflicts question 12](../storage-sync-drafts/conflicts-opus.md#10-open-questions-for-the-owner) and [the decision log, `mg` on conflicted data](../storage-sync-decisions.md#commands-that-rearrange-facts-and-mg-batch-3)

### explicit-destination-edges

- **Question:** Do `rn` and `mv` add their destination edge with a fresh tag even if that edge exists? If not, one device's rename and another device's removal of the destination can together leave no edge. It needs only a yes, before such operations enter real history.
- **The text assumes:** Yes, as `cl`, `cp` and `mg` do.
- **Details:** [decision log, Commands that rearrange facts](../storage-sync-decisions.md#commands-that-rearrange-facts-and-mg-batch-3)

### system-node-ids

- **New:** Suggested
- **Question:** What are the fixed ids of the new system nodes: the label index, `plain-labels`, the system labels, the scheme node and the hierarchy's plain labels? Programs with different tables would write different nodes into one graph.
- **The text assumes:** nothing
- **Details:** [labels (fable) v2, section 3](../storage-sync-drafts/labels-fable-v2.md#3-system-nodes-and-the-hierarchy) has ids for seven nodes of a different hierarchy, and says they may be replaced; [decision log, System labels and system nodes](../storage-sync-decisions.md#system-labels-and-system-nodes)

### member-label-name

- **New:** Suggested
- **Question:** What is the member label's canonical name, which also keys its index entry? Programs with different names would write different index entries into one graph.
- **The text assumes:** nothing
- **Details:** [decision log, System labels and system nodes](../storage-sync-decisions.md#system-labels-and-system-nodes)

### https-hierarchy-label

- **New:** Suggested
- **Question:** Is the scheme node's `https` label one of the hierarchy's plain labels, with a fixed id? Programs that disagree would write different label nodes into one graph.
- **The text assumes:** nothing
- **Details:** [decision log, System labels and system nodes](../storage-sync-decisions.md#system-labels-and-system-nodes), [decision log, URL imports](../storage-sync-decisions.md#url-imports-and-file-hashes-from-34)

### vi-final-newline

- **New:** Suggest 2
- **Question:** Should `vi` drop a final newline that the editor added? Without this, the first edit of a label with vim leaves a label that no typed text finds. With it, a newline that the user meant to add is lost, and so is a final byte 0x0A added to binary data. It is half of review question 10, taken out of group 4 because it can change or lose data.
- **The text assumes:** `vi` drops a final newline unless the data ended in one before the edit.
- **Details:** [review question 10](../storage-sync-drafts/review-findings-questions.md#10-what-bytes-count-as-a-labels-text-when-it-is-edited-by-hand)

### nfc-unassigned-code-points

- **New:** Suggest 2
- **Question:** Is it acceptable that two implementations may normalize a text differently, if one doesn't know some of its code points yet? They would store different labels for one typed text. It is part of review question 10, taken out of group 4 because it affects stored data and devices could differ.
- **The text assumes:** It is accepted.
- **Details:** [review question 10](../storage-sync-drafts/review-findings-questions.md#10-what-bytes-count-as-a-labels-text-when-it-is-edited-by-hand)

### label-deleted-while-used

- **New:** Suggest 2
- **Question:** One device deletes a plain label while another adds an edge with it. Should the surviving edge be allowed to lose its label's text? Only the log would still hold the text. This is review question 9, taken out of group 4 because text is lost from the graph's state.
- **The text assumes:** It is accepted, and using a label writes nothing more.
- **Details:** [review question 9](../storage-sync-drafts/review-findings-questions.md#9-rmnf-of-a-label-against-a-concurrent-use)

### dd-destination-edges

- **New:** Suggest 2
- **Question:** Does `dd` add its numbered edges with fresh tags even if they exist? One source recommends this, and another recommends writing only the missing ones. If it writes only missing ones, a concurrent removal can lose a connection.
- **The text assumes:** nothing beyond removals and adds
- **Details:** [Opus, sections 1.2](../storage-sync-drafts/batch3-opus.md#12-destinations-are-explicit-adds-recommended-amendment) and [4](../storage-sync-drafts/batch3-opus.md#4-dd-dedup) and [Fable, sections 2.1](../storage-sync-drafts/batch3-fable.md#21-actions) and [4](../storage-sync-drafts/batch3-fable.md#4-dd)

### split-structural-edges

- **New:** Suggest 2
- **Question:** `split` copies every edge of a node. What should it do with `merged-into` edges, a plain label's membership edge, and index entries? Copying them makes a fork of every stub into the node, leaves the new node without a membership of its own, or makes typed names ambiguous.
- **The text assumes:** It copies every edge, as the decision says. Nothing about these edges.
- **Details:** [Node data and conflicts: 2.4](../storage-sync-decisions.md#node-data-and-conflicts-batch-2-and-the-conflict-syntax)

### imported-version-times

- **New:** Suggest 2
- **Question:** How does a reader know that a version's time is unknown because it was imported? The import flag is on the operation, but the rows of versions, in the tables and in snapshots, don't have it. Review question 18 wants to show "imported" instead of a time.
- **The text assumes:** The time is unknown, and nothing records that.
- **Details:** [review question 18](../storage-sync-drafts/review-findings-questions.md#18-split-on-a-node-without-a-conflict-and-the-order-of-imported-versions)

## Before the owner's graph is migrated

The migration writes the answer into history.

### type-tree-shape

- **Question:** How are media types and extensions stored: a node for each type with the files as its members, or the type as a label on an edge that leads to the file? The migration writes the shape into history.
- **The text assumes:** One node for each type and each extension, with its files as members, as for tags.
- **Details:** [types and extensions question 1](../storage-sync-drafts/types-extensions.md#4-open-questions-for-the-owner)

### normalized-type-values

- **Question:** Are types and extensions normalized before they are stored, or stored as found?
- **The text assumes:** They are in lowercase. Types have no parameters. Extensions have no dot, and are what follows the last dot.
- **Details:** [types and extensions question 2](../storage-sync-drafts/types-extensions.md#4-open-questions-for-the-owner)

### import-types

- **Question:** What does an import write for a file: a type, an extension, or both? Does it write an extension when the source names none?
- **The text assumes:** Always a type. An extension only if the source names one that agrees. A reused node gets only what it lacks entirely.
- **Details:** [types and extensions question 3](../storage-sync-drafts/types-extensions.md#4-open-questions-for-the-owner)

### migration-typing

- **Question:** Does the import of the owner's graph inspect every file and write its type? If it doesn't, 25,542 files have no type, and a device without the content can't tell what they are.
- **The text assumes:** Yes, in the import's own change. Until then, imports on node-file graphs write no types.
- **Details:** [types and extensions question 4](../storage-sync-drafts/types-extensions.md#4-open-questions-for-the-owner)

### import-type-source

- **Question:** If a file's content, its `Content-Type` and the extension in its name disagree, which one decides the type?
- **The text assumes:** The content decides. `Content-Type` is used only when the content gives a generic type. An extension that disagrees is not written.
- **Details:** [types and extensions question 6](../storage-sync-drafts/types-extensions.md#4-open-questions-for-the-owner)

### import-text-data

- **Question:** Does the migration give plain text a type? Most of it is bookmarks and descriptions, and new ones written by hand get no type.
- **The text assumes:** Yes, like any other data, as `text/plain`.
- **Details:** [types and extensions question 5](../storage-sync-drafts/types-extensions.md#4-open-questions-for-the-owner)

### reuse-by-hash

- **Question:** Which existing node may an import reuse if it has the same content? The owner's tentative answer is a node with a matching media type. It is to be asked again after the type questions. A type corrected by hand no longer matches, so each later import of that file would make a new node.
- **The text assumes:** Only a node with the same hash and the type that the import detects, and never one in conflict. The smallest id wins. Node-file graphs keep `@file-hashes`.
- **Details:** [review question 7](../storage-sync-drafts/review-findings-questions.md#7-which-nodes-an-import-may-reuse-by-hash)

### import-creation-times

- **Question:** A node can have several times in the date tree. Does the import write only the earliest as its creation time, or all of them? If it writes all, what do the others do to its modification time, and how are times finer than a millisecond converted?
- **The text assumes:** The creation time is the earliest one, which is decided. The formula in Merge semantics counts every time field for the modification time, so the latest would become it if all were written. Nothing about whether the others are written, or the conversion.
- **Details:** [decision log, T8 under Clocks and times](../storage-sync-decisions.md#clocks-and-times-batch-4-and-the-date-tree-redesign)

### hierarchy-label-edits

- **Question:** May users edit the hard-coded plain labels that spell the names of system nodes? Do the import and constructions use them, rather than a twin, for an edge with the same text?
- **The text assumes:** Data writes to system nodes with fixed ids are refused, and ensure writes never overwrite. A text's id never changes its text. The import and constructions use the hard-coded label.
- **Details:** [review question 11](../storage-sync-drafts/review-findings-questions.md#11-editing-the-hard-coded-plain-labels-of-the-hierarchy)

### nfc-url-labels

- **New:** Suggest 3
- **Question:** Is it acceptable that the rest of a URL is normalized to NFC, so a URL with other raw characters is stored changed? The migration writes it, and nobody has counted such URLs in the owner's graph. It is part of review question 10.
- **The text assumes:** It is accepted, and such URLs are counted at the migration.
- **Details:** [review question 10](../storage-sync-drafts/review-findings-questions.md#10-what-bytes-count-as-a-labels-text-when-it-is-edited-by-hand)

### url-splitting

- **New:** Suggest 3
- **Question:** How exactly is a URL split into its domain and the rest? Examples are an empty path or one that is only `/`, the slash before the path, a user name, and a query without a path. The migration writes the result as label texts.
- **The text assumes:** The rest starts after the slash, as in the example. Nothing about the other cases.
- **Details:** [URL imports: `@import-urls` shape](../storage-sync-decisions.md#url-imports-and-file-hashes-from-34)

### converted-tree-remnants

- **New:** Suggest 3
- **Question:** What does the import keep of a year, month or day node that also has other edges or data, or of anything else under `import-dates` or `file-hashes` that `ge` didn't write? The date tree drafts keep it under `import-dates`, which the owner removes completely.
- **The text assumes:** nothing
- **Details:** [date tree drafts: Opus, section 8](../storage-sync-drafts/datetree-opus.md#8-migration) and [Fable, section 6](../storage-sync-drafts/datetree-fable.md#6-migration)

## Can change at any time, but not chosen

These can change at any time, without a format change or a migration, so agents may decide them under the conditions in Choices made by agents. These have no recommendation or design yet, came up while this document was written, or need the owner because they would replace an earlier decision.

### idempotence-requirement

- **Question:** Must applying an action twice have the same effect as applying it once? The reason was that operations were applied again after an upgrade, which no longer happens. That actions don't depend on their order stays in any case.
- **The text assumes:** nothing. There is no recommendation, and only order independence is required. The list of what was open before this document was written didn't place this question in a group. It affects the text, not the format, so it isn't needed before the freeze.
- **Details:** [decision log, 6.5 under Blobs and evolution](../storage-sync-decisions.md#blobs-and-evolution-batch-6)

### old-id-retirement-after-crash

- **New:** Suggest 4
- **Question:** A device that lost own operations takes a new id and then retires its old id. How does it remember to do this if it crashes between the two? Otherwise the old id stays live and holds back blob collection and trimming.
- **The text assumes:** The order, but no state that survives a crash.
- **Details:** [decision log, the operation log](../storage-sync-decisions.md#the-operation-log-as-the-definitive-copy) and [operation log question 2](../storage-sync-drafts/oplog-v2.md#2-a-device-that-cannot-re-upload-its-own-lost-operations)

### merge-configuration-crash

- **New:** Suggest 4
- **Question:** A merge changes the graph id in the database and the remote in the configuration file, which can't be one transaction. What order are they written in, and how does a device recover if it crashes between them? Until then, it may look for the target's graph at the old remote and find no key records.
- **The text assumes:** Both changes belong to the local step. The recovery from a crash between them is missing.
- **Details:** [operation log, merging graphs, step 2](../storage-sync-drafts/oplog-v2.md#111-merging-graphs-new-subsection-after-restoring-a-remote-replaces---merge-in-sync-configuration)

### node-times-table

- **New:** Suggest 4
- **Question:** What is the table that caches node creation and modification times? The design requires it and snapshots carry its values, but no source defines its name, columns or indexes. The date-tree drafts cache times for tags instead, which was decided against. What indexes its later searches by date need is also open.
- **The text assumes:** `node_time`, one row per node, with the wall and counter of both times, all nullable, and no search indexes.
- **Details:** [compaction, what a snapshot holds](../storage-sync-drafts/compaction-v2.md#snapshots)

### op-clock-columns

- **New:** Suggest 4
- **Question:** What do `op.hlc_wall` and `op.hlc_counter` hold for an invalid operation kept in a full log, or a backfilled operation of an unknown format version, if it has no timestamp that the reader can read? The current schema requires both columns.
- **The text assumes:** The source's `NOT NULL` columns, with the missing case stated. Invalid operations have NULL group columns.
- **Details:** [operation log, schema](../storage-sync-drafts/oplog-v2.md#15-schema-amendments)

### new-identity-notice

- **New:** Suggest 4
- **Question:** When a copy takes a new identity, does the user get a notice, and what kind is it? A review question assumes one exists. The design renamed `copy detected` to `copy diverged`, but that name covers another case, where two operations have one `(device, seq)`. The new-identity case was left without a kind.
- **The text assumes:** `copy diverged` only for different operations under one seq. No notice for a new identity because of a copy.
- **Details:** [operation log, schema](../storage-sync-drafts/oplog-v2.md#15-schema-amendments) and [review question 16](../storage-sync-drafts/review-findings-questions.md#16-ids-a-device-used-to-hold)

### invalid-count-after-replay

- **New:** Suggest 4
- **Question:** Does a rebuild that applies invalid operations again add them to `invalid_ops` and to the notices again?
- **The text assumes:** nothing
- **Details:** [operation log, rebuilding](../storage-sync-drafts/oplog-v2.md#19-rebuilding-new-devices-and-backfill-replaces-rebuilding)

### label-text-wait-spelling

- **New:** Suggest 4
- **Question:** How does a user ask a query to download missing label texts and wait for them? The option is decided, but its spelling isn't, and no source recommends one.
- **The text assumes:** nothing
- **Details:** [Typing and matching labels](../storage-sync-decisions.md#typing-and-matching-labels)

### label-listing-details

- **New:** Suggest 4
- **Question:** In what order are labels listed, and does `ge` mark a label whose name is in conflict? The app shows a badge for it.
- **The text assumes:** Labels are sorted by shown text, then by label id and target id, with labels that have no text last. `ge` writes a label whose name is in conflict with its id, and adds a note.
- **Details:** [labels (Fable) v2, section 4.4](../storage-sync-drafts/labels-fable-v2.md#44-output), [labels (Fable) v3, section 1.2](../storage-sync-drafts/labels-fable-v3.md#12-one-behaviour-while-the-text-is-unknown), [labels (Opus) v2, section 8](../storage-sync-drafts/labels-opus-v2.md#8-app), and [conflicts (Opus), section 6](../storage-sync-drafts/conflicts-opus.md#6-labels)

### naming-a-stub

- **New:** Suggest 4
- **Question:** How does a user name a stub itself, when its typed id means its survivor? `mg` must accept it to finish a merge. A user must also be able to reach a stub's data, for example to resolve a conflict, and a typed id in a path that walks to it also means the survivor.
- **The text assumes:** In `mg`, a stub's id means the stub if another argument is its survivor or a candidate. Nothing for other commands.
- **Details:** [Commands that rearrange facts](../storage-sync-decisions.md#commands-that-rearrange-facts-and-mg-batch-3)

### node-file-url-imports

- **New:** Suggest 4
- **Question:** On node-file graphs, a URL import is a change of its own and stays if its command fails. Does that change too, until the migration? The owner's answers don't say.
- **The text assumes:** nothing
- **Details:** [URL imports: U2](../storage-sync-decisions.md#url-imports-and-file-hashes-from-34)

### sd-output

- **New:** Suggest 4
- **Question:** When `sd` resolves a conflict, does it print each content that it replaced? It replaces every current version, including one that arrived after the user last listed them.
- **The text assumes:** yes, as both conflict drafts recommended for the command that `sd` replaced. The exact output is not specified.
- **Details:** [conflicts (Opus), section 4.3](../storage-sync-drafts/conflicts-opus.md#43-choose) and [conflicts (Fable), section 4.5](../storage-sync-drafts/conflicts-fable.md#45-keep-pv)

### url-reuse-opt-in

- **Note:** No recommendation
- **Question:** How does a user ask `ge` to reuse the node of an earlier URL import without downloading it again? Only the spelling is open.
- **The text assumes:** nothing
- **Details:** [URL imports: U3](../storage-sync-decisions.md#url-imports-and-file-hashes-from-34)

### pinning-commands

- **Note:** No design
- **Question:** What commands does `ge` have for pinning blobs, and what controls does the app have? They still have to be designed. Only calls in GraphKit exist.
- **The text assumes:** nothing
- **Details:** [decision log, 6.10 under Blobs and evolution](../storage-sync-decisions.md#blobs-and-evolution-batch-6)

### build-order

- **New:** Suggest 4
- **Question:** In what order is the work built? The sources give constraints, such as building the format changes together, but no order for all the work.
- **The text assumes:** Only the constraints that the sources give.
- **Details:** [implementation plan rows of the spec audit](../storage-sync-drafts/spec-audit.md#implementation-plan)

### snapshot-builders

- **New:** 4, but it needs the owner, since it would replace an earlier decision
- **Question:** Which devices build snapshots? The owner decided that iOS builds them in a background task, before full logs existed, and the decision log now marks that as contested.
- **The text assumes:** Only a device whose full log is complete builds snapshots, iOS included. This is not the recommendation, which also lets other devices build when no device that is neither retired nor paused keeps the full log. A status does not say whether a device is paused. Under the text, a graph where no device has a complete log gets no new snapshots. Under the recommendation, a builder with an incomplete log starts from what it built last, otherwise from the newest usable snapshot that passes its checks, or else empty. It takes the operations above that from listed segments, and measures by their listed sizes.
- **Details:** [compaction question 5](../storage-sync-drafts/compaction-v2.md#5-who-builds-snapshots-and-from-what-old-question-7-reshaped)

### snapshot-run-at-log-end

- **New:** Suggest 4, since it only makes a snapshot's version vector lower; it depends on `group-wrong-last`
- **Question:** When a snapshot builder's catch-up meets a run of parts that stops short of its stated last seq, and the next operation is in `deferred`, does it read that operation to find where the run ends?
- **The text assumes:** nothing. The builder reads only `op` rows, so it stops before the run and the snapshot's `V` is lower than it could be.
- **Details:** [Building a snapshot](compaction-and-snapshots.md#building-a-snapshot), [Finding the end of a change](writing-and-applying-changes.md#receiving), [analysis and model of 2026-12, B](../storage-sync-drafts/groups-questions-2026-12.md#b-the-model-of-a-wrong-last-seq)

## Reserved for the owner

These could change at any time too, but the owner has said they want to think about them.

### star-for-member

- **Question:** Should `*` become the spelling that creates or names a child as a member? Both `*` and `.` stay for now.
- **The text assumes:** Both spellings stay, and only `.` constructs a member.
- **Details:** [decision log, System labels and system nodes](../storage-sync-decisions.md#system-labels-and-system-nodes)

### hierarchy-shape

- **Question:** What should the hierarchy of system nodes look like once the parts that carry meaning are designed?
- **The text assumes:** Today's shape: `system-nodes` links directly to each system node, apart from two nested cases.
- **Details:** [decision log, System labels and system nodes](../storage-sync-decisions.md#system-labels-and-system-nodes)

### hierarchy-root-token

- **Question:** Which token does `ge` use for the root of the hierarchy of system nodes? It must not read as the start of an id, a label or the current node.
- **The text assumes:** nothing; system nodes are written by their ids until it is chosen
- **Details:** [review question 20](../storage-sync-drafts/review-findings-questions.md#20-how-ge-names-a-system-node)

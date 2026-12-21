# Object storage

A synced graph lives in an object storage bucket that all of the owner's devices reach. The bucket holds the complete operation log, the blobs, and the small objects that the protocol uses for its own bookkeeping. Every object is encrypted (see Encryption).

## Layout

Everything for a graph lives under `<prefix>/<graph id hex>/`. The prefix is chosen in the sync configuration, has no leading or trailing `/`, and may be empty (then keys start with the graph id). All hex is lowercase.

The object names below are **(permanent)**. The names inside `snapshots/v1/` belong to snapshot format 1 (see Compaction and snapshots: What is permanent). "Kind" is the envelope kind (see Encryption: Object kinds).

| Object | Name under `<prefix>/<graph id hex>/` | Kind |
|---|---|---|
| segment | `ops/v1/<device hex>/<seq end>-<seq start>-<tag prefix>.seg` | 1 |
| blob | `blobs/v1/<blob tag hex>` | 2 |
| device status | `devices/v1/<device hex>` | 5 |
| device directory | `devices/v1/directory` | 6 |
| snapshot manifest | `snapshots/v1/<total>-<vv name>/manifest-<tag prefix>.snap` | 7 |
| snapshot part | `snapshots/v1/<total>-<vv name>/<part>-<tag prefix>.part` | 8 |

- `<seq end>` and `<seq start>` are zero-padded to 20 digits. Segment names start with the last seq they contain, so every segment holding operations above some seq sorts after that seq. That is how discovery finds a merged segment whose range starts below what the reader already has, and segments that were uploaded out of order.
- `<tag prefix>` is the first 16 bytes (32 hex digits) of the object's content tag, a keyed hash of its plaintext (see Encryption: Names). A retried upload therefore writes the same name, and the name reveals nothing about the content to anyone without the key.
- `<blob tag hex>` is the blob's full tag, 64 hex digits.
- `<total>`, `<vv name>` and `<part>` are defined under Compaction and snapshots: Snapshot layout.

The `v1` path component is the object format version, which includes the envelope. A new envelope version or a new plaintext format uses a new component, such as `ops/v2/`, and readers of version 1 never read it.

## Content-named objects and bookkeeping objects

**The name of a content-named object never holds two different plaintexts (permanent).** The content-named objects are segments, blobs, and snapshot manifests and parts. Their names come from their content, so the rule holds by construction.

- Retried uploads, `uploaded_key`, compaction and concurrent snapshot builders all rely on this rule.
- The bytes under such a name may change. A retried upload, or a second compactor of the same block, may put different bytes with the same plaintext there, because each write draws a new salt.
- Statuses and the directory are named by role instead. They are overwritten in place, and their plaintext changes. Every write of one is conditional, which is what orders its versions (see Conditional writes).

## What a provider must offer

The default provider is Cloudflare R2, through its S3 API. Any S3-compatible store that offers the following works too:

- `PUT`, `GET`, `HEAD` and `DELETE`. Deleting a key that is already gone succeeds.
- A read or a listing that starts after a write has completed sees that write.
- Listings in ascending order of key, paginated by continuation token (1,000 keys a page on R2 and S3), with a start position and a delimiter. They return each key's ETag, size and `LastModified`.
- Conditional writes: `If-Match` with an ETag and `If-None-Match: *`, checked atomically against the committed object. Each successful write returns the new ETag.
- Conditional reads: a `GET` with `If-None-Match` and an ETag, which answers 304 when the object has not changed. Readers also use the object's `LastModified` from responses.
- Ranged reads that carry `If-Match`.
- A `Date` header on responses, which the engine uses to notice clock skew (see Identifiers and clocks).

Where there is a batch delete (`DeleteObjects` on R2 and S3, up to 1,000 keys), compaction uses it. Nothing in the protocol depends on whether a listing's start position is inclusive.

Every engine's credential must allow reading, listing, writing and deleting objects. Compaction and snapshot pruning need the right to delete.

**Azure Blob Storage** has no S3 endpoint. If it is used, GraphKit gets a native backend for it, not a gateway or a self-hosted S3 server. Its REST API has everything the protocol needs:

- Put Blob takes `If-Match` and `If-None-Match` (`*` fails if the blob exists) and fails with 412. Get Blob and Get Blob Properties take `If-None-Match` and answer 304.
- List Blobs lists in alphabetical order, with each blob's `Etag` and `Last-Modified`, up to 5,000 a page with an opaque `NextMarker`. Since version 2023-05-03 it takes `startFrom`, which is inclusive where S3's `start-after` is exclusive, so the backend skips an exact match.
- The account must not have a hierarchical namespace, which sorts `/` differently.
- It is treated as having no batch delete, so compaction deletes key by key.
- An ETag changes at every write, whatever the bytes. Nothing may rely on equal bytes keeping an ETag.

Each device has its own credential, so that one device can be cut off. On R2 and S3 that is one token per device. Azure has two ways, and the choice limits the number of devices:

- A service SAS bound to a stored access policy can be revoked, but a container holds at most five policies, so this allows at most five devices per container. An ad hoc SAS can only be revoked by rotating the account key, which revokes every device.
- An Entra ID service principal per device has a role on the container and is revoked by deleting it. The backend then fetches OAuth tokens.

Storing the credentials is under Commands and configuration.

**`file:` endpoints.** An endpoint may be a `file:` URL of a local directory that holds buckets, with the same semantics as object storage. It checks and performs each conditional write under a lock. Tests use it to sync processes on one machine without a network. Objects are encrypted there too, with a fixed test key.

## Conditional writes

Every write of a status or of the directory is conditional. It carries `If-Match` with the ETag of the version that the writer last read or wrote, or `If-None-Match: *` when it knows of none. After a successful write the writer records the new ETag. Content-named objects need no condition, since a name holds one plaintext.

- **412** means that the condition failed. The writer reads the object again and decides by what it finds. For the device's own status, see [When a status write is refused](discovery-and-upload.md#when-a-status-write-is-refused). For retiring another device, see [Retiring another device](retiring-pausing-and-rejoining.md#retiring-another-device). For a restore or union writing another device's status, see [Statuses that restores and unions write](devices-and-the-directory.md#statuses-that-restores-and-unions-write). For the directory, see [The directory](devices-and-the-directory.md#the-directory).
- **409, 429 and server errors** alone establish neither success nor a competing write. (S3 may answer 409 to concurrent conditional writes, and R2 answers 429 when one key is written more than about once a second.) A lost response can also hide a successful write.
- **Retrying a status or directory write.** After such a failure, back off and read the object again. [AGENT CHOICE: conditional-write-failures] If the ETag changed, handle the new version as after a 412, including any reason to stop. [AGENT CHOICE: conditional-write-failures] If it still matches the original read, the writer may retry the original proposal if that write is still allowed. [AGENT CHOICE: conditional-write-failures] If a conditional create now finds an object, process that version as after a 412. [AGENT CHOICE: conditional-write-failures]
- **A missing own status.** If the engine finds no status, including after a 404, the proposed response is to check for lost own operations before trying to create it. [OPEN: missing-own-status] A device that cannot replace them [writes no live status under the old id](copies-and-device-identity.md#when-the-remote-lacks-own-operations). A conditional create protects against a [racing restore](../storage-sync-verification.md#recreating-a-missing-status) while its status remains present. It gives no evidence of a [lost retirement](devices-and-the-directory.md#who-writes-a-status). [OPEN: unseen-retirement]

Reading a fresh ETag alone [can undo a retirement or lower a head](../storage-sync-verification.md#retrying-a-conditional-write) if the writer sends its old proposal unchanged. For a directory addition, add the id to the directory as read again. If the id is there already, that addition is done.

## Segments

A **segment** holds consecutive operations of one device. Its plaintext is a deterministically encoded CBOR array **(permanent)**:

```
[ 1 (format version), graph id (bytes16), device (bytes16),
  seq start, seq end, [ op bytes ... ] ]
```

Each operation is a CBOR byte string that holds its original encoding, or a more reduced form of it (see Operations). Each operation is one change, so a segment holds whole changes. A merged segment (see Compaction and snapshots) is an ordinary segment **(permanent)**.

**Size.** A segment's plaintext is at most 4 GiB (4,294,967,296 bytes), and a larger segment is invalid **(permanent)**. The limit holds whatever the format versions of the operations inside. Raising it, or the item cap (see Operations: Limits), needs a new object format (`ops/v2/`). A version-1 restore uploads each operation that no valid listed segment holds (see Rebuilding and recovery: Restoring a remote), so a segment it couldn't check would count as absent, and a restore holding another history could upload its own segment beside it.

Writers and compactors keep the whole plaintext of every segment with more than one operation within 4 MiB (4,194,304 bytes), framing included. [OPEN: segment-cap] The framing counts because each operation has a length prefix of 1 to 5 bytes: 40,000 operations of 100 bytes carry about 80 KiB of prefixes. A writer puts an operation larger than that alone in its segment.

**Large segments.** A segment larger than 4 MiB is sealed chunk by chunk (see Encryption: Sealing and opening in pieces) and uploaded in one request. Its envelope stays below R2's limit for one request, as a blob's does; Azure's limit hasn't been checked (see Choices made by agents: blob-size-limit). In version 1 an interrupted upload is sent again whole. A later program may upload it in parts (multipart uploads in S3 and R2, Put Block in Azure) with no format change, since readers see one object. That needs requests for each provider, the cleanup of unfinished uploads, and the same sealed bytes when an upload resumes.

**Fetching.** A reader fetches a segment with one `GET`, or with ranged `GET`s so that an interrupted fetch resumes (see Encryption: Sealing and opening in pieces). It opens a segment larger than 4 MiB into a temporary file in the engine's cache. Nothing of a segment reaches the database until it has opened whole and passed the checks below. An abandoned fetch leaves only a cache file.

- On receipt of a new operation, the transaction that applies or defers it copies it into its rows (see Writing and applying changes). Backfill instead fills missing history without applying or deferring it. Whether backfill creates any new history rows beyond the vector is open. [OPEN: backfill-past-vector]
- A path that fetches a seq the device already holds compares the fetched operation with the stored one by the same-operation rule, streaming both through decoding windows, and stores nothing, unless the most reduced form of the two differs from the stored one. Then it stores that form, which may be neither of the two: each may have a different action trimmed (see Operations: Forms of an operation). A rebuild from the remote replaces a row of another device that holds a different operation (see Rebuilding and recovery). These paths are the own-remote check, the compare steps of a restore and of a union, a full-log device's rebuild catch-up and [backfill](compaction-and-snapshots.md#backfill), compaction's checks before deleting, and a reader that meets two segments holding one seq.

### How readers check a segment

A name whose seq start is 0, or greater than its seq end, is not a segment. The engine skips it, never fetches it, and reports it once with an `invalid segment` notice.

Before applying anything from a segment, a reader opens the envelope (see Encryption: Opening an envelope), which includes checking the name's tag prefix. It then checks the plaintext:

- its graph id is the remote's;
- its device and seq range match the name;
- it holds exactly the operations from seq start to seq end of that device, in order, each with that device and seq (read from the operation's keys 1 and 2, see Operations);
- every integer of its framing (format version, seq start and seq end) is below 2^63, and the plaintext is within the size limit above. The operations are byte strings to this check; Operations says what makes one invalid.

The outcomes are:

- **Invalid.** A segment that fails a check is not applied, and the engine adds an `invalid segment` notice. An operation whose keys 0, 1 and 2 cannot be read has no identity, so it makes its whole segment invalid. Any other invalid operation does not (see Operations).
- **Unknown format version.** A segment that opens, but whose plaintext names an unknown format version, is not applied, and the engine reports that an upgrade is needed. An unknown envelope version is junk instead.

A segment's name holds one plaintext, so while it runs an engine fetches an invalid segment, or one of an unknown format version, only once and not at every discovery. Junk is the exception, since it may be damage from transit. An object that opens as junk is fetched once more in the same run, and is invalid only if the second fetch gives junk too. For a large segment, that is two whole downloads. The limit is needed because an object that was never a segment also fails every time, and must not keep the own-remote check from ever passing: discovery and upload wait for that check. Until the second fetch, junk counts as a failed download:

- In discovery, it is retried with the download backoff, after the other devices' segments of that discovery have been applied.
- In the own-remote check, it is retried with that check's backoff.
- When a discovery runs that check because of something under the device's own id, the discovery fails before it applies anything, since a copy must take its new identity first.

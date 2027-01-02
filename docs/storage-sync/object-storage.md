# Object storage

A synced graph lives in an object storage bucket that all of the owner's devices reach. The bucket holds every change that a device has sent, the blobs, and the small objects that the protocol uses for its own bookkeeping. Every object is encrypted (see Encryption).

## Layout

Everything for a graph lives under `<prefix>/<graph id hex>/`. The prefix is chosen in the sync configuration, has no leading or trailing `/`, and may be empty (then keys start with the graph id). All hex is lowercase.

Whoever adds or moves a graph can give it only a prefix whose parts between the `/` have the letters a to z and A to Z, digits, `-`, `_` and `.`, and of which none is empty or ends with a dot. [AGENT CHOICE: new-prefixes] Azure leaves out a dot at the end of a name, so the objects would be elsewhere than the configuration says. A `file:` bucket lists "ü" in another form than it was given, so nothing would be found there. Spaces work, but without them the rule is short. A graph that has another prefix already goes on under it, since a changed one would lead it to another place. [AGENT CHOICE: new-prefixes]

A join and a merge go where a graph is already, so they look under any prefix. [AGENT CHOICE: new-prefixes] The bucket can hold the only copy of the graph, and then no device is left that could move it. If they find nothing under a prefix that a new place can't have, they say what is wrong with it, since that can be why. [AGENT CHOICE: new-prefixes]

The object names below are **(permanent)**. "Kind" is the envelope kind (see Encryption: Object kinds).

| Object | Name under `<prefix>/<graph id hex>/` | Kind |
|---|---|---|
| segment | `ops/v1/<device hex>/<last>-<first>-<tag prefix>.seg` | 1 |
| blob | `blobs/v1/<blob tag hex>` | 2 |
| device status | `devices/v1/<device hex>` | 5 |
| device directory | `devices/v1/directory` | 6 |

- The segments under one device id are that device's **log** in the bucket. Every segment takes the next free **positions** of its log, counted from 1, and `<first>` and `<last>` are the first and the last one that it takes, zero-padded to 20 digits. Positions only serve to find segments. They say nothing about which changes are inside, or who wrote them. Names start with the last position, so every segment that reaches beyond some position sorts after it.
- `<tag prefix>` is the first 16 bytes (32 hex digits) of the object's content tag, a keyed hash of its plaintext (see Encryption: Names). The same plaintext therefore always gets the same tag prefix, and the name reveals nothing about the content to anyone without the key.
- `<blob tag hex>` is the blob's full tag, 64 hex digits.

The `v1` path component is the object format version, which includes the envelope. A new envelope version or a new plaintext format uses a new component, such as `ops/v2/`, and readers of version 1 never read it.

## Content-named objects and bookkeeping objects

**The name of a content-named object never holds two different plaintexts (permanent).** The content-named objects are segments and blobs. Their names come from their content, so the rule holds by construction.

- The bytes under such a name may change. A retried upload may put different bytes with the same plaintext there, because each write draws a new salt.
- Statuses and the directory are named by role instead. They are overwritten in place, and their plaintext changes. Every write of one is conditional, which is what orders its versions (see Conditional writes).

## What a provider must offer

The default provider is Cloudflare R2, through its S3 API. Any S3-compatible store that offers the following works too:

- `PUT`, `GET` and `HEAD`.
- A read or a listing that starts after a write has completed sees that write.
- An object is read and listed only once it is complete. A reader fetches every segment that a listing shows, also one that nobody has announced, and would take a half-written one for invalid.
- Listings in ascending order of key, paginated by continuation token (1,000 keys a page on R2 and S3), with a start position and a delimiter. They return each key's ETag, size and `LastModified`. A client takes an answer as a page of a listing only if it has the expected root element and says whether more pages follow, whatever prefixes its XML uses for namespaces. Anything else is a failed request and never an empty listing, since a device that takes a full bucket for an empty one would say that nothing is missing.
- Conditional writes: `If-Match` with an ETag and `If-None-Match: *`, checked atomically against the committed object. Each successful write returns the new ETag.
- Conditional reads: a `GET` with `If-None-Match` and an ETag, which answers 304 when the object has not changed. Readers also use the object's `LastModified` from responses.
- Ranged reads that carry `If-Match`.
- A `Date` header on responses, which the engine uses to notice clock skew (see Identifiers and clocks).

Nothing in the protocol depends on whether a listing's start position is inclusive.

Every engine's credential must allow reading, listing and writing objects. Version 1 deletes nothing in the bucket, so a credential without the right to delete works. S3 and Azure can withhold that right, and can keep what a device overwrites as an older version. R2 can do neither: its only permission that writes objects also deletes them. So a stolen R2 credential can empty the bucket until it is revoked, and a repair then puts back what the devices hold. On Azure, the right to write also allows leases that never end. A stolen device can lock objects with them, also beyond its revocation, until an administrator ends the leases (`infra/buckets azure unlock`). The script `infra/buckets` creates buckets and credentials that meet these requirements, on R2, S3 and Azure.

**Azure Blob Storage** has no S3 endpoint, so GraphKit has a native backend for it, not a gateway or a self-hosted S3 server. The endpoint is `https://<account>.blob.core.windows.net`, by which the programs know that it is Azure, and the bucket is the container. The objects and their names are the same as on S3, so a graph can move between the two like between any two buckets (see Rebuilding and recovery: Moving a graph). Its REST API has everything the protocol needs:

- Put Blob takes `If-Match` and `If-None-Match` (`*` fails if the blob exists) and fails with 412 and the code `ConditionNotMet` or `TargetConditionNotMet`. A 412 with another code, such as that of a lease, is an error, and the writer doesn't take it for a failed condition. The error 409 with the code `BlobAlreadyExists` means the same as that 412. Any other 409 establishes nothing (see Conditional writes). Get Blob and Get Blob Properties take `If-None-Match` and answer 304.
- One Put Blob request may be up to 5,000 MiB with service version 2019-12-12 or later, which is more than the largest envelope (about 4.06 GiB).
- List Blobs lists in alphabetical order, with each blob's `Etag` and `Last-Modified`, up to 5,000 a page with an opaque `NextMarker`. Since version 2023-05-03 it takes `startFrom`, which is inclusive where S3's `start-after` is exclusive, so the backend skips an exact match.
- The account must not have a hierarchical namespace, which sorts `/` differently. With the rights of a device's SAS, this shows only once the container holds an object, in the resource type that listings and reads give. So the first sync can write its first objects before the next listing refuses with `hierarchical-namespace`. Nothing is lost, since the graph stays on the device, and the setup steps name the setting.
- An ETag changes at every write, whatever the bytes. Nothing may rely on equal bytes keeping an ETag.

The devices of one Apple Account share one credential (see [Credentials](commands-and-configuration.md#credentials)). On R2 and S3 that is a token. On Azure it is a shared access signature (SAS):

- A service SAS for the container, bound to a stored access policy of its own, with the rights to read, create, write and list, and none to delete. Deleting the policy revokes it at once. The name of a deleted policy must never be used again for the same container: a new policy of that name would make the old SAS valid again, also on a stolen device. A container holds at most five policies, so at most five credentials work for one container at a time. [AGENT CHOICE: azure-credentials] A service principal of Entra ID has no such limit, but needs a tenant, a secret that expires, and an engine that fetches tokens. [AGENT CHOICE: azure-credentials] A SAS without a policy can be revoked only by rotating the account key, so the programs refuse it and say why. Rotating the account key ends every SAS that was signed with it, those with a policy too, so all devices then need new ones. [AGENT CHOICE: azure-credentials]
- The policy has an expiry date, and a new policy can take up to 30 seconds to work. Azure's documentation names no separate codes for a SAS that has expired, was revoked or doesn't work yet. So the message for a refused SAS names all three, and the engine tries again with backoff. What waits is sent once the SAS works.
- The storage account must allow access with its shared key, since no service SAS works otherwise. Microsoft recommends to disallow it, so the setup steps say this.
- With a SAS, a request runs in the service version that its `api-version` parameter names, and otherwise in that of the SAS. The backend always names the version itself, since an older one has no `startFrom` and smaller limits.
- An account with a geo-redundant copy can lose the last writes if Microsoft or the user fails over to the copy. A repair on each device then brings back what the devices hold.

Storing the credentials is under Commands and configuration.

**`file:` endpoints.** An endpoint may be a `file:` URL of a local directory that holds buckets, with the same semantics as object storage. It checks and performs each conditional write under a lock. Tests use it to sync processes on one machine without a network. Objects are encrypted there too, with the graph's own key as elsewhere.

- **Names in a `file:` bucket.** Each object is a file directly in the bucket's directory, named by its whole key with `%` written as `%25`, `/` as `%2F` and a `.` at the start as `%2E`, and a file whose name starts with a `.` is no object. [AGENT CHOICE: folder-names] A folder for each part of a key would look nicer, but a file system can't hold both `a` and `a/b`. [AGENT CHOICE: folder-names]
- **A `file:` bucket whose directory is gone.** The bucket is there if its directory holds the file `.lock`. Only a step of a person that begins a bucket makes it: adding a graph, or moving one to another bucket. Neither makes it if the configuration, or the graph, names that bucket already, since its drive is away then. If `.lock` isn't there, or disappears during a request, the request fails with `bucket-folder-missing` and makes no directory. The error counts as a lack of connection, so edits stay unsent and the engine tries again. Other errors of a drive keep their own text, and nothing counts as sent after them either. The directory can be on a drive that isn't connected, with an empty mount point in its place. A bucket made there would take edits that no other device gets, and what was sent before would seem to be missing. Telling this from what the engine has sent before, instead of from `.lock`, would notice it only after a write, and would bring the same rule to every provider. No program can tell a drive that is away from a bucket that is lost for good, or from a copy without hidden files. So the error says to move back a directory that was moved, and only in these two cases to make `.lock` and then repair the bucket. An empty directory that an older version has made in a bucket's place has a `.lock` and passes for the bucket. [AGENT CHOICE: missing-bucket-folder]

## Conditional writes

Every write of a status or of the directory is conditional. It carries `If-Match` with the ETag of the version that the writer last read or wrote, or `If-None-Match: *` when it knows of none. After a successful write the writer records the new ETag. Content-named objects need no condition, since a name holds one plaintext.

- **412** means that the condition failed (on Azure, only with the codes named above). The writer reads the object again and decides by what it finds. For the device's own status, see [Upload](discovery-and-upload.md#upload). For retiring another device, see [Retiring another device](retiring-pausing-and-rejoining.md#retiring-another-device). For the directory, see [The directory](devices-and-the-directory.md#the-directory).
- **409, 429 and server errors** alone establish neither success nor a competing write. (S3 may answer 409 to concurrent conditional writes, and R2 answers 429 when one key is written more than about once a second. A few codes with the status 400, such as S3's `RequestTimeout` for an upload that stalled, are about the connection and mean the same.) A lost response can also hide a successful write.
- **Retrying a status or directory write.** After such a failure, back off and read the object again. [AGENT CHOICE: conditional-write-failures] If the ETag changed, handle the new version as after a 412, including any reason to stop. [AGENT CHOICE: conditional-write-failures] If it still matches the original read, the writer may retry the original proposal. [AGENT CHOICE: conditional-write-failures] Before it repeats a retirement, it looks whether that is still asked for. [AGENT CHOICE: conditional-write-failures] Another status needs no such look when a repair or a retirement is asked for meanwhile: the first try can have been written just as well, it announces only segments that are there, and the repair or the retirement reads the bucket after it. [AGENT CHOICE: conditional-write-failures] If a conditional create now finds an object, process that version as after a 412. [AGENT CHOICE: conditional-write-failures]
- **A missing own status.** If the engine finds its own status absent, it reads its own log and then creates one with `If-None-Match: *` (see [Upload](discovery-and-upload.md#upload)), unless its `device` row says that the id is retired (see [Who writes a status](devices-and-the-directory.md#who-writes-a-status)).

Reading a fresh ETag alone [can undo a retirement](../storage-sync-formalization.md#retrying-a-conditional-write) if the writer sends its old proposal unchanged. For a directory addition, add the id to the directory as read again. If the id is there already, that addition is done.

## Segments

A **segment** holds changes, whoever wrote them. Its plaintext is a deterministically encoded CBOR array of exactly six elements **(permanent)** [AGENT CHOICE: details-of-hash-names]:

```
[ 1 (format version), graph id (bytes16), device (bytes16),
  first, last,
  [ change bytes ... ] ]
```

- **Elements 2 to 4** are those of its name: the device id whose log it is in, and its first and last position. An uploaded segment takes as many positions as it holds changes. A reader doesn't rely on that, since a segment that a later program merges can hold more or fewer.
- **No segment says that it holds another.** A reader reads every segment that is listed, whatever others hold (see Compaction and snapshots) **(permanent)**.
- **Element 5 holds each change as a CBOR byte string** of its original encoding, so that a reader can skip one alone. Their order has no meaning for a reader. An empty list is valid and holds nothing [AGENT CHOICE: validity-details], but no writer writes one.

**Size.** A segment's plaintext is at most 4 GiB (4,294,967,296 bytes), and a larger segment is invalid **(permanent)**. The limit holds whatever the format versions of the changes inside. Raising it, or the item cap (see Operations: Limits), needs a new object format (`ops/v2/`).

Writers keep the whole plaintext of every segment with more than one change within 4 MiB (4,194,304 bytes), framing included. A writer puts a change larger than that alone in its segment.

**Large segments.** A segment larger than 4 MiB is sealed chunk by chunk (see Encryption: Sealing and opening in pieces) and uploaded in one request. Its envelope stays below R2's limit for one request, as a blob's does, and below Azure's. In version 1 an interrupted upload is sent again whole.

**Fetching.** A reader fetches a segment with one `GET`, or with ranged `GET`s so that an interrupted fetch resumes (see Encryption: Sealing and opening in pieces). It opens a segment larger than 4 MiB into a temporary file in the engine's cache. [AGENT CHOICE: storing-large-changes] Nothing of a segment reaches the database until it has opened whole and passed the checks below. [AGENT CHOICE: storing-large-changes] An abandoned fetch leaves only a cache file.

### How readers check a segment

A name whose first position is 0 or greater than its last, or whose last is 2^63 or more, is not a segment. Neither is a name under `ops/v1/` of any other shape than Layout gives, such as one with uppercase hex, another number of digits or another ending. The engine skips it, never fetches it, and reports it once with an `invalid segment` notice. It reports at most five such names for each listing, so that a bucket full of them doesn't flood the notices.

Before taking anything from a segment, a reader opens the envelope (see Encryption: Opening an envelope), which includes checking the name's tag prefix. It reads the format version next (see The format version comes first), and then checks the frame:

- its graph id is the bucket's, and its device and positions match the name **(permanent)**;
- it has exactly six elements of the types above **(permanent)**. A segment that needs more takes a new format version, so an older program reports that it needs an upgrade instead of skipping something;
- every integer of its framing after the format version is below 2^63, and its first position is above 0 and not above its last **(permanent)**; [AGENT CHOICE: validity-details]
- the plaintext is within the size limit above, and all of it is in the encoding of Operations (Encoding and Decoding), with nothing after the array. The change bytes in element 5 are byte strings here, and have checks of their own. [AGENT CHOICE: validity-details] This whole point is **(permanent)**.

**The format version comes first (permanent).** The plaintext of a segment, a status and the directory is an array whose element 0 is the format version. A reader looks at it before anything else. Any uint other than `1` is an unknown version, 0 and values of 2^63 and more included. The reader then reports that an upgrade is needed, checks nothing else, trailing bytes included, and never overwrites the object. Only the header of the array and the version itself must be in the encoding of Operations: Encoding, that is in shortest form and with a definite length. If the plaintext isn't such an array, or element 0 isn't a uint, a segment is invalid, and a status or the directory is junk. [AGENT CHOICE: validity-details] This whole paragraph is **(permanent)**.

The outcomes are:

- **Invalid.** A reader takes nothing from a segment that fails a check, and the engine adds an `invalid segment` notice. It counts as a listed segment that holds nothing, so its changes count as missing (see Discovery and upload: What the bucket lacks). The notice names the object, and says: if other devices report it too, delete it in the bucket, and then run `ge sync repair` on every device. If only this device reports it, the downloads were probably damaged, and nothing should be deleted. Deleting and repairing brings its changes back, because a repair goes by the names in the listing, and a device that read the segment before it was damaged doesn't fetch it again.
- **A change without an id** (see Operations: The id of a change) is skipped alone, and the segment's other changes apply **(permanent)**. [AGENT CHOICE: details-of-hash-names] The engine adds an `invalid change` notice that names the object.
- **An unknown or invalid change** with an id is kept (see Unknown and invalid operations).
- **Unknown format version.** From a segment that opens, but whose format version is unknown, a reader takes nothing, and the engine reports that an upgrade is needed. An unknown envelope version is junk instead.

A segment's name holds one plaintext, so while it runs an engine fetches an invalid segment, or one of an unknown format version, only once and not at every discovery. Junk is the exception, since it may be damage from transit. An object that opens as junk is fetched once more in the same run, and is invalid only if the second fetch gives junk too. Until then, junk counts as a failed download, which is tried again at the next discovery. An invalid segment is fetched again at each complete listing. The notice goes when it opens, or when a complete listing no longer holds it. So a connection that damages two downloads doesn't keep a good segment unread.
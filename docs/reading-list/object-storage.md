# Object storage

[The document](../../docs/storage-sync-next/object-storage.md) · [All documents](README.md)

<details><summary>10 of 152 rules have no test</summary>

- The bucket holds every change that a device has sent, the blobs, and the small objects that the protocol uses for its own bookkeeping. [↓](#no-test-1)
- A new envelope version or a new plaintext format uses a new component, such as `ops/v2/`, and readers of version 1 never read it. [↓](#no-test-2)
- The default provider is Cloudflare R2, through its S3 API. [↓](#no-test-3)
- An object is read and listed only once it is complete. [↓](#no-test-4)
- Nothing in the protocol depends on whether a listing's start position is inclusive. [↓](#no-test-5)
- One Put Blob request may be up to 5,000 MiB with service version 2019-12-12 or later, which is more than the largest envelope (about 4.06 GiB). [↓](#no-test-6)
- Nothing may rely on equal bytes keeping an ETag. [↓](#no-test-7)
- The policy has an expiry date, and a new policy can take up to 30 seconds to work. [↓](#no-test-8)
- If it still matches the original read, the writer may retry the original proposal if that write is still allowed. [↓](#no-test-9)
- every integer of its framing after the format version is below 2^63, and its first position is above 0 and not above its last; [↓](#no-test-10)

</details>

<details><summary>Sections</summary>

- [Layout](#layout)
- [Content-named objects and bookkeeping objects](#content-named-objects-and-bookkeeping-objects)
- [What a provider must offer](#what-a-provider-must-offer)
- [Conditional writes](#conditional-writes)
- [Segments](#segments)
  - [How readers check a segment](#how-readers-check-a-segment)

</details>

<a name="no-test-1"></a><b>The bucket holds every change that a device has sent</b>, the blobs, and the small objects that the protocol uses for its own bookkeeping.

- app: **no test**
- model: [a bucket that keeps everything](../../formalization/test_change_sets.py#L928)
- Not checked: The model compares surviving edits across devices without inspecting every remote byte.

<b>Every object is encrypted</b> (see Encryption).

- ge: **no test**
- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)
- app: [expect nothing in the clear, in Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L962) – Neither the words, nor ids of nodes, names of devices or hashes of files, in the names or in the contents of the objects.

## [Layout](../../docs/storage-sync-next/object-storage.md#layout)

<b>Everything for a graph lives under `<prefix>/<graph id hex>/`.</b>

- app: [statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L330)
- app: [other graphs](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L655) – Graphs under one prefix have nothing to do with each other.

The prefix is chosen in the sync configuration, <b>has no leading or trailing `/`</b>, and may be empty (then keys start with the graph id).

- ge: [commands](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L46)
- app: **no test**

… <b>may be empty (then keys start with the graph id)</b>.

- app: [takes only graphs](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphJoinTests.swift#L58) – Others can keep something there too, and a page can be empty before the last one.

<b>All hex is lowercase.</b>

- shared case: [device uppercase](../../docs/storage-sync-vectors/encryption.json#L182) – All hex is lowercase.
- shared case: [tag uppercase](../../docs/storage-sync-vectors/encryption.json#L188) – As above.
- shared case: [segment one operation](../../docs/storage-sync-vectors/encryption.json#L293) – A segment of one operation.

<b>`ops/v1/<device hex>/<last>-<first>-<tag prefix>.seg` · 1</b>

- shared case: [segment one operation](../../docs/storage-sync-vectors/encryption.json#L293)
- shared case: [range](../../docs/storage-sync-vectors/encryption.json#L120) – The last position comes first in the name.

<b>`blobs/v1/<blob tag hex>` · 2</b>

- shared case: [blob empty](../../docs/storage-sync-vectors/encryption.json#L319) – A blob of 0 bytes.
- shared case: [blob one byte](../../docs/storage-sync-vectors/encryption.json#L332) – A blob of 1 byte, padded by 1.

<b>`devices/v1/<device hex>` · 5</b>

- app: [statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L330)
- shared case: [status](../../docs/storage-sync-vectors/encryption.json#L397) – The status of a live device.

<b>`devices/v1/directory` · 6</b>

- shared case: [directory one device](../../docs/storage-sync-vectors/encryption.json#L448) – The directory as its creator writes it.

<b>Every segment takes the next free positions of its log, counted from 1</b>, and `<first>` and `<last>` are the first and the last one that it takes, zero-padded to 20 digits.

- app: [uploads changes and their blobs](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L99) – The large change goes alone, through a file. The first two follow when their file is uploaded.
- app: [own status that cannot be used](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L330) – The status is gone or junk: the count goes on after the log. One of a newer version is left alone.

… <b>zero-padded to 20 digits</b>.

- shared case: [positions not padded](../../docs/storage-sync-vectors/encryption.json#L212) – As above.
- shared case: [last 19 digits](../../docs/storage-sync-vectors/encryption.json#L200) – Positions have 20 digits.
- shared case: [first 21 digits](../../docs/storage-sync-vectors/encryption.json#L206) – As above.

<b>Positions only serve to find segments.</b>

- app: [segment with the changes of others](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L498) – A later program writes a segment with the changes of two others, and may delete those. All that are there are read, and each change counts once.
- shared case: [more operations than positions](../../docs/storage-sync-vectors/operations.json#L3448) – Two operations at one position, as a later program can write that merges the segments one-operation and another-at-the-same-position.
- shared case: [operations of two devices](../../docs/storage-sync-vectors/operations.json#L3299) – Whoever wrote them, and in any order.

`<tag prefix>` is <b>the first 16 bytes (32 hex digits) of the object's content tag</b>, a keyed hash of its plaintext (see Encryption: Names).

- shared case: [segment two operations](../../docs/storage-sync-vectors/encryption.json#L306) – A segment of two operations at the positions 7 and 8.
- shared case: [segment with another tag](../../docs/storage-sync-vectors/encryption.json#L1238) – The same for a segment.

`<blob tag hex>` is <b>the blob's full tag, 64 hex digits</b>.

- shared case: [blob tags](../../docs/storage-sync-vectors/encryption.json#L272)
- shared case: [blob several chunks](../../docs/storage-sync-vectors/encryption.json#L371) – 300 KiB in five chunks, the last one partial.

<a name="no-test-2"></a><b>A new envelope version or a new plaintext format uses a new component</b>, such as `ops/v2/`, and readers of version 1 never read it.

- **Nothing checks this.**
- Not checked: Nothing to run: it decides about later versions.

… <b>readers of version 1 never read it</b>.

- app: [newer formats](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L952)

## [Content-named objects and bookkeeping objects](../../docs/storage-sync-next/object-storage.md#content-named-objects-and-bookkeeping-objects)

<b>The name of a content-named object never holds two different plaintexts</b>.

- app: [does not seal under another name](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L139)
- shared case: [blob under another name](../../docs/storage-sync-vectors/encryption.json#L1226) – Sealed for this name, which isn't that of the content.
- shared case: [segment with another tag](../../docs/storage-sync-vectors/encryption.json#L1238)
- Not checked: Wrong names are refused for sample plaintexts.

A retried upload may put different bytes with the same plaintext there, because <b>each write draws a new salt</b>.

- app: [every write draws a new salt](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L106)
- Not checked: Only repeated blob sealing is compared.

<b>They are overwritten in place</b>, and their plaintext changes.

- app: [statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L330)
- app: [directory additions](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L426)

<b>Every write of one is conditional</b>, which is what orders its versions (see Conditional writes).

- app: [statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L330)
- app: [directory that keeps changing](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L514) – A bucket that refuses every write, as if others were faster each time.
- model: [kept all, in formalization/tla/StatusRetry.tla](../../formalization/tla/StatusRetry.tla#L69)
- Not checked: The model assumes a readable initial object and two writers.

## [What a provider must offer](../../docs/storage-sync-next/object-storage.md#what-a-provider-must-offer)

<a name="no-test-3"></a><b>The default provider is Cloudflare R2</b>, through its S3 API.

- **Nothing checks this.**
- Not checked: Nothing to run: it is what the guides recommend.

<b>`PUT`, `GET` and `HEAD`</b>.

- app: [signs what it sends](../../Nodal/GraphKit/Tests/GraphSyncTests/HTTPObjectStoreTests.swift#L34) – The stores on a service over real HTTP, against servers on this machine.
- app: [reads](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L64)

<b>A read or a listing that starts after a write has completed sees that write.</b>

- app: [reads](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L64)
- Not checked: The external providers are simulated.

<a name="no-test-4"></a><b>An object is read and listed only once it is complete.</b>

- **Nothing checks this.**
- Not checked: Taken from the providers. No test looks at an object while it is written.

<b>Listings in ascending order of key, paginated by continuation token</b> (1,000 keys a page on R2 and S3), with a start position and a delimiter.

- app: [lists page by page](../../Nodal/GraphKit/Tests/GraphSyncTests/HTTPObjectStoreTests.swift#L62)
- app: [list bucket result](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L158)
- Not checked: The public providers' page limits are not tested.

… <b>with a start position and a delimiter</b>.

- app: [requests and responses](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L407)
- app: [lists page by page](../../Nodal/GraphKit/Tests/GraphSyncTests/HTTPObjectStoreTests.swift#L62)

They <b>return each key's ETag, size and `LastModified`</b>.

- app: [list bucket result](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L158)
- app: [parses listings](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L130)

A client takes an answer as a page of a listing <b>only if it has the expected root element and says whether more pages follow</b>, whatever prefixes its XML uses for namespaces.

- app: [answers that are no listing](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L214)
- app: [listings that lack something](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L179)
- app: [answers that are no listing](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L161)

… <b>whatever prefixes its XML uses for namespaces</b>.

- app: [listing with a namespace prefix](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L195) – An endpoint may use any prefix for the namespace.
- app: [namespaces in a listing](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L166) – Names with a prefix of XML are the same names.

<b>Anything else is a failed request and never an empty listing</b>, since a device that takes a full bucket for an empty one would say that nothing is missing.

- app: [listings of another request](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L175) – What doesn't fit the request is no listing, or it would seem to have fewer objects.
- app: [answers that are no listing](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L214)
- Not checked: The S3 parser rejects malformed pages without checking the caller's error path.

Conditional writes: <b>`If-Match` with an ETag and `If-None-Match: *`, checked atomically</b> against the committed object.

- app: [conditional requests](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L465)
- app: [conditional writes](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L96)
- app: [racing writers](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L123) – Of writers that all read the same version, one gets through each time.

<b>Each successful write returns the new ETag.</b>

- app: [reads](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L64)
- app: [etags are equal everywhere](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L106) – A listing gives ETags as the headers do, so that they can be compared.

Conditional reads: <b>a `GET` with `If-None-Match` and an ETag, which answers 304</b> when the object has not changed.

- app: [conditional requests](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L465)
- app: [reads](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L64)

<b>Readers also use the object's `LastModified` from responses.</b>

- app: [reads](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L64)
- Not checked: Only the returned metadata is checked.

<b>Ranged reads that carry `If-Match`.</b>

- app: [conditional requests](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L465)
- app: [reads](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L64)

<b>A `Date` header on responses</b>, which the engine uses to notice clock skew (see Identifiers and clocks).

- app: [clock skew](../../Nodal/GraphKit/Tests/GraphSyncTests/HTTPObjectStoreTests.swift#L240)

<a name="no-test-5"></a><b>Nothing in the protocol depends on whether a listing's start position is inclusive.</b>

- **Nothing checks this.**
- Not checked: The stores in the tests all leave the start position out.

<b>Every engine's credential must allow reading, listing and writing objects.</b>

- app: [infra/test](../../infra/test)
- Not checked: Provisioned policy contents are checked against mocked services.

<b>Version 1 deletes nothing in the bucket</b>, so a credential without the right to delete works.

- app: [objects that cant be used](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L764) – Junk, objects of a newer version and names of nothing are neither replaced nor deleted, and the repair ends.
- app: [deletes nothing in the bucket](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L360) – One repair is enough only as long as every loss comes from outside.

S3 and Azure can withhold that right, and <b>can keep what a device overwrites as an older version</b>.

- app: [infra/s3/tests/buckets.tftest.hcl](../../infra/s3/tests/buckets.tftest.hcl)
- app: [infra/azure/tests/buckets.tftest.hcl](../../infra/azure/tests/buckets.tftest.hcl)
- Not checked: Configuration enables versioning without exercising retrieval.

A stolen device can lock objects with them, also beyond its revocation, until an administrator ends the leases (<b>`infra/buckets azure unlock`</b>).

- app: [infra/test](../../infra/test)
- Not checked: The script breaks a simulated lease.

The script `infra/buckets` <b>creates buckets and credentials that meet these requirements</b>, on R2, S3 and Azure.

- app: [infra/test](../../infra/test)
- app: [infra/r2/tests/buckets.tftest.hcl](../../infra/r2/tests/buckets.tftest.hcl)
- app: [infra/s3/tests/buckets.tftest.hcl](../../infra/s3/tests/buckets.tftest.hcl)
- app: [infra/azure/tests/buckets.tftest.hcl](../../infra/azure/tests/buckets.tftest.hcl)
- Not checked: The provider calls are simulated.

<b>The endpoint is `https://<account>.blob.core.windows.net`</b>, by which the programs know that it is Azure, and the bucket is the container.

- app: [knows azure by the host](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L392)
- app: [infra/test](../../infra/test)

… <b>the bucket is the container</b>.

- app: [texts that are no SAS](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L274)

<b>The objects and their names are the same as on S3</b>, so a graph can move between the two like between any two buckets (see …

- app: [syncs two devices](../../Nodal/GraphKit/Tests/GraphSyncTests/HTTPObjectStoreTests.swift#L249) – Two devices sync through the service, with failures on the way.

Put Blob takes `If-Match` and `If-None-Match` (`*` fails if the blob exists) and <b>fails with 412 and the code `ConditionNotMet` or `TargetConditionNotMet`</b>.

- app: [refusals](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L23)

<b>A 412 with another code, such as that of a lease, is an error</b>, and the writer doesn't take it for a failed condition.

- app: [other reasons](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L50)

The error <b>409 with the code `BlobAlreadyExists` means the same as that 412</b>. Any other 409 establishes nothing (see Conditional writes).

- app: [refusals](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L23)

<b>Any other 409 establishes nothing</b> (see Conditional writes).

- app: [other reasons](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L50)

<b>Get Blob and Get Blob Properties take `If-None-Match` and answer 304.</b>

- app: [reads](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L64)
- Not checked: Only conditional GET is checked.

<a name="no-test-6"></a><b>One Put Blob request may be up to 5,000 MiB</b> with service version 2019-12-12 or later, which is more than the largest envelope (about 4.06 GiB).

- **Nothing checks this.**
- Not checked: Taken from Azure's documentation. No test sends so much.

<b>List Blobs lists in alphabetical order</b>, with each blob's `Etag` and `Last-Modified`, up to 5,000 a page with an opaque `NextMarker`.

- app: [lists like the other stores](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L80) – The start is exclusive, wherever it is, as in the other stores.

… <b>with each blob's `Etag` and `Last-Modified`</b> …

- app: [parses listings](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L130)

… <b>an opaque `NextMarker`</b>.

- app: [parses listings](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L130)
- app: [empty pages before the first object](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L194) – A page without entries before the end isn't an empty place.

Since version 2023-05-03 it takes `startFrom`, which is inclusive where S3's `start-after` is exclusive, so <b>the backend skips an exact match</b>.

- app: [lists like the other stores](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L80)

<b>The account must not have a hierarchical namespace</b>, which sorts `/` differently.

- app: [infra/azure/tests/buckets.tftest.hcl](../../infra/azure/tests/buckets.tftest.hcl)

So the first sync can write its first objects before <b>the next listing refuses with `hierarchical-namespace`</b>.

- app: [refuses a hierarchical namespace](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L219)

<b>An ETag changes at every write, whatever the bytes.</b>

- app: [refusals](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L23)
- Not checked: The simulated service changes its ETag on an identical write.

<a name="no-test-7"></a><b>Nothing may rely on equal bytes keeping an ETag.</b>

- **Nothing checks this.**
- Not checked: No test writes equal bytes again to see what depends on it.

<b>The devices of one Apple Account share one credential</b> (see Credentials).

- app: [joins with nothing typed](../../Nodal/GraphKit/Tests/SyncServiceTests/SharedCredentialTests.swift#L234) – The other device has the key and the credentials from iCloud Keychain.

A service SAS for the container, <b>bound to a stored access policy of its own</b>, with the rights to read, create, write and list, and none to delete.

- app: [infra/test](../../infra/test)
- app: [forms of ASAS](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L246)

… <b>rights to read, create, write and list, and none to delete</b>.

- app: [infra/test](../../infra/test)

<b>Deleting the policy revokes it at once.</b>

- app: [infra/test](../../infra/test)
- Not checked: Revocation removes the policy without measuring when the SAS stops working.

<b>The name of a deleted policy must never be used again</b> for the same container: a new policy of that name would make the old SAS valid …

- app: [infra/test](../../infra/test)

A container holds at most five policies, so <b>at most five credentials work for one container at a time</b>.

- app: [infra/test](../../infra/test)

A SAS without a policy can be revoked only by rotating the account key, so <b>the programs refuse it and say why</b>.

- app: [texts that are no SAS](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L274)
- Not checked: The parser checks the missing policy error, not the explanation.

<a name="no-test-8"></a><b>The policy has an expiry date</b>, and a new policy can take up to 30 seconds to work.

- **Nothing checks this.**
- Not checked: infra/buckets sets it. Its tests pretend to be Azure and look at no date.

So <b>the message for a refused SAS names all three</b>, and the engine tries again with backoff.

- app: [says what is wrong with the SAS](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L347)

… <b>the engine tries again with backoff</b>.

- app: [backoff](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1301) – Failures are retried less and less often, until the bucket answers again.

<b>What waits is sent once the SAS works.</b>

- app: [refused credentials](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L182) – Refused credentials say nothing about a file. They are an error of the engine, as for a segment.

<b>The storage account must allow access with its shared key</b>, since no service SAS works otherwise.

- app: [infra/azure/tests/buckets.tftest.hcl](../../infra/azure/tests/buckets.tftest.hcl)

<b>The backend always names the version itself</b>, since an older one has no `startFrom` and smaller limits.

- app: [signs what it sends](../../Nodal/GraphKit/Tests/GraphSyncTests/HTTPObjectStoreTests.swift#L34)
- app: [Nodal/GraphKit/Tests/GraphSyncTests/LocalAzureServer.swift](../../Nodal/GraphKit/Tests/GraphSyncTests/LocalAzureServer.swift)
- Not checked: The server fixture requires an explicit version for the tested requests.

<b>An endpoint may be a `file:` URL of a local directory that holds buckets</b>, with the same semantics as object storage.

- app: [endpoints](../../Nodal/GraphKit/Tests/GraphSyncTests/FileSystemObjectStoreTests.swift#L259)
- app: [listing semantics match the in memory store](../../Nodal/GraphKit/Tests/GraphSyncTests/FileSystemObjectStoreTests.swift#L14)

It <b>checks and performs each conditional write under a lock</b>.

- app: [racing writers](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L123)
- app: [objects](../../Nodal/GraphKit/Tests/GraphSyncTests/FileSystemObjectStoreTests.swift#L47)
- Not checked: Atomic results and a lock file do not establish the lock scope.

<b>Objects are encrypted there too, with a fixed test key.</b>

- app: [used with ge](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L895) – Two devices that are used with `ge` only. Nothing in the bucket is in the clear.
- Not checked: The key there is made for the graph, as elsewhere.

<b>Only a step of a person that begins a bucket makes it</b>: adding a graph, or moving one to another bucket.

- app: [add and move make the buckets folder](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2376) – Only these make the folder of a `file:` bucket.
- app: [commands without the buckets folder](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2332) – The drive of a `file:` bucket isn't connected. What the user asks for then waits.

<b>Neither makes it if the configuration, or the graph, names that bucket already</b>, since its drive is away then.

- app: [another graph makes no stand in](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2436) – Made for another graph, it would take the edits of the first.

<b>If `.lock` isn't there, or disappears during a request, the request fails with `bucket-folder-missing` and makes no directory.</b>

- app: [bucket that is gone](../../Nodal/GraphKit/Tests/GraphSyncTests/FileSystemObjectStoreTests.swift#L64) – Its drive isn't connected. There can be an empty directory in its place.
- app: [bucket that goes during a put](../../Nodal/GraphKit/Tests/GraphSyncTests/FileSystemObjectStoreTests.swift#L125) – Another bucket can be in its place then.

<b>The error counts as a lack of connection, so edits stay unsent and the engine tries again.</b>

- app: [drive that is away](../../Nodal/GraphKit/Tests/GraphSyncTests/FileSystemObjectStoreTests.swift#L196) – Edits made meanwhile wait, and nothing counts as missing. The place of the drive can be one where anybody can make a directory.
- app: [shared cases](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L54)

So <b>the error says to move back a directory that was moved, and only in these two cases to make `.lock` and then repair the bucket</b>.

- app: [buckets folder that never comes back](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2407) – The folder is a copy without hidden files, or there is none any more. The error says what helps.

## [Conditional writes](../../docs/storage-sync-next/object-storage.md#conditional-writes)

<b>Every write of a status or of the directory is conditional.</b>

- app: [statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L330)
- app: [simultaneous directory additions](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L535)
- model: [kept all, in formalization/tla/StatusRetry.tla](../../formalization/tla/StatusRetry.tla#L69)

It carries <b>`If-Match` with the ETag of the version that the writer last read or wrote</b>, or `If-None-Match: *` when it knows of none.

- app: [statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L330)
- app: [conditional requests](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L465)

… <b>`If-None-Match: *` when it knows of none</b>.

- app: [conditional requests](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L465)
- app: [statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L330)
- model: [controls](../../formalization/test_first_sync.py#L238)

<b>After a successful write the writer records the new ETag.</b>

- app: [uploads changes and their blobs](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L99)

<b>412 means that the condition failed</b> (on Azure, only with the codes named above).

- app: [conditional requests](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L465)
- app: [refusals](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L23)

<b>The writer reads the object again and decides by what it finds.</b>

- app: [retired meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L289) – Another device's retirement of this one isn't undone.
- app: [simultaneous directory additions](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L535)
- model: [retired, in formalization/tla/StatusRetry.tla](../../formalization/tla/StatusRetry.tla#L68)

<b>409, 429 and server errors alone establish neither success nor a competing write.</b>

- app: [failed writes](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L504)
- app: [other reasons](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L50)

<b>A lost response can also hide a successful write.</b>

- app: [lost connections](../../Nodal/GraphKit/Tests/GraphSyncTests/HTTPObjectStoreTests.swift#L137) – URLSession doesn't send a write again by itself: that would turn a write that took effect into a refused one.
- app: [unclear writes](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L397) – A failure before the write, and one after it whose answer is lost.

<b>After such a failure, back off and read the object again.</b>

- app: [failed create](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L459) – The create failed, so it lists again before it sends it once more.
- app: [lost answer](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L416) – The answer to the create is lost, and perhaps the looks after it fail too. Another device joins before the first one looks again, or doesn't.
- app: [unclear writes](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L397)
- Not checked: The delay before each ambiguous status or directory retry is not pinned.

<b>If the ETag changed, handle the new version as after a 412</b>, including any reason to stop.

- app: [unclear writes](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L397)
- model: [retired, in formalization/tla/StatusRetry.tla](../../formalization/tla/StatusRetry.tla#L68)

<a name="no-test-9"></a>If it still matches the original read, the writer may retry the original proposal <b>if that write is still allowed</b>.

- app: **no test**
- model: [retired, in formalization/tla/StatusRetry.tla](../../formalization/tla/StatusRetry.tla#L68)
- Not checked: The model covers retirement but no local permission changes.

<b>If a conditional create now finds an object, process that version as after a 412.</b>

- app: [lost answer](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L416)

If the engine finds its own status absent, <b>it reads its own log and then creates one with `If-None-Match: *`</b> (see Upload), unless its `device` row says that the id is retired (see Who writes a status).

- app: [lost status](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1125) – This device's status is gone or damaged, and is there again after the next discovery, without a new change.
- app: [own log after a lost status](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1166) – After the status was lost, what a copy of this database wrote meanwhile is read, and the count goes on after it, so that others miss nothing.
- app: [statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L330)
- Not checked: Recreation and the create condition are tested separately.

… <b>unless its `device` row says that the id is retired</b> …

- app: [retired meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L289)
- Not checked: The test checks that a retired writer makes no more requests with its status still present.

For a directory addition, <b>add the id to the directory as read again</b>.

- app: [simultaneous directory additions](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L535)
- model: [kept all, in formalization/tla/StatusRetry.tla](../../formalization/tla/StatusRetry.tla#L69)

<b>If the id is there already, that addition is done.</b>

- app: [directory additions](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L426)

## [Segments](../../docs/storage-sync-next/object-storage.md#segments)

Its plaintext is a <b>deterministically encoded CBOR array of exactly six elements</b>:

- shared case: [one operation](../../docs/storage-sync-vectors/operations.json#L3228) – A segment of one operation.
- shared case: [five elements](../../docs/storage-sync-vectors/operations.json#L3774) – The operations are missing.
- shared case: [seven elements](../../docs/storage-sync-vectors/operations.json#L3784) – A segment that needs more elements takes a new format version.
- shared case: [long form version](../../docs/storage-sync-vectors/operations.json#L3804) – The version in two bytes.

Elements 2 to 4 are those of its name: <b>the device id whose log it is in, and its first and last position</b>.

- shared case: [another device](../../docs/storage-sync-vectors/operations.json#L3674) – It names device B.
- shared case: [another first position](../../docs/storage-sync-vectors/operations.json#L3664) – Positions 2 to 3 under a name for 1 to 3.
- shared case: [another last position](../../docs/storage-sync-vectors/operations.json#L3654) – Position 1 under a name for 1 to 2.

<b>An uploaded segment takes as many positions as it holds changes.</b>

- app: [uploads changes and their blobs](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L99)

A reader doesn't rely on that, since <b>a segment that a later program merges can hold more or fewer</b>.

- shared case: [more operations than positions](../../docs/storage-sync-vectors/operations.json#L3448)
- shared case: [fewer operations than positions](../../docs/storage-sync-vectors/operations.json#L3475) – Two operations at three positions, those of one-operation and operations-again, which share one.

<b>No segment says that it holds another.</b> A reader reads every segment that is listed, whatever others hold (see Compaction and snapshots).

- shared case: [seven elements with a list](../../docs/storage-sync-vectors/operations.json#L3794) – An array before the operations, as in an earlier draft of the format.

<b>A reader reads every segment that is listed, whatever others hold</b> (see Compaction and snapshots).

- app: [segment with the changes of others](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L498)

Element 5 holds <b>each change as a CBOR byte string of its original encoding</b>, so that a reader can skip one alone.

- app: [preparing segments](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1708)
- shared case: [operation not bytes](../../docs/storage-sync-vectors/operations.json#L3734) – An operation that isn't in a byte string.
- shared case: [operations that dont apply](../../docs/storage-sync-vectors/operations.json#L3369) – One of an unknown version, one with an unknown key and an invalid one, before a valid one that applies. The bytes of all of them are kept.

<b>Their order has no meaning for a reader.</b>

- app: [any order](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L879) – A change applies whatever is missing before it, and only once.
- shared case: [edge removed](../../docs/storage-sync-vectors/merge.json#L53) – Without node tags, nothing is left.

<b>An empty list is valid and holds nothing</b>, but no writer writes one.

- app: [segments](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L905) – What a segment holds is recorded, also of changes that were there.
- shared case: [no operations](../../docs/storage-sync-vectors/operations.json#L3353) – It holds nothing. No writer writes it.

… <b>no writer writes one</b>.

- app: [preparing segments](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1708)

A segment's plaintext is <b>at most 4 GiB (4,294,967,296 bytes)</b>, and a larger segment is invalid.

- ge: [takes a segment of 4 GiB, and none that is larger](../../cli/src/DAL/Log/VectorsSpec.hs#L86)
- app: [at most four gi b](../../Nodal/GraphKit/Tests/GraphLogTests/SegmentSizeTests.swift#L10) – Whole segments but for their size, whose one operation is zeros that are made as they are read.

Writers keep the whole plaintext of every segment with more than one change <b>within 4 MiB (4,194,304 bytes), framing included</b>.

- app: [framing counts](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L154) – Two changes whose byte strings take exactly 4 MiB don't fit into one segment with its frame.

<b>A writer puts a change larger than that alone in its segment.</b>

- app: [uploads changes and their blobs](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L99)

A segment larger than 4 MiB is <b>sealed chunk by chunk</b> (see Encryption: Sealing and opening in pieces) and uploaded in one request.

- app: [large objects are piecewise](../../Nodal/GraphKit/Tests/GraphEncryptionTests/EnvelopeTests.swift#L55) – Neither side holds more than about a chunk, also where the padding alone fills chunks.
- Not checked: Chunked sealing is checked outside the upload path.

… <b>uploaded in one request</b>.

- app: [stops after each request](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L185) – Each request of an upload fails in turn, before it takes effect and after, and the engine is stopped by it. Another one then goes on.
- Not checked: No large segment is sent there.

In version 1 <b>an interrupted upload is sent again whole</b>.

- app: [stops after each request](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L185)

A reader fetches a segment with <b>one `GET`, or with ranged `GET`s so that an interrupted fetch resumes</b> (see Encryption: Sealing and opening in pieces).

- app: [fetching](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteSegmentsTests.swift#L81)

It <b>opens a segment larger than 4 MiB into a temporary file in the engine's cache</b>.

- app: [fetching](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteSegmentsTests.swift#L81)
- Not checked: The test has a smaller limit, and sees only that the file is gone afterwards.

<b>Nothing of a segment reaches the database until it has opened whole and passed the checks below.</b>

- app: [invalid segments and changes without an ID](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1339)
- app: [fetching](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteSegmentsTests.swift#L81)
- Not checked: Envelope rejection and database exclusion are exercised separately.

<b>An abandoned fetch leaves only a cache file.</b>

- app: [temporary files](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1436) – What a stopped engine left in its cache goes, and what other programs may be writing stays.

### [How readers check a segment](../../docs/storage-sync-next/object-storage.md#how-readers-check-a-segment)

A name whose <b>first position is 0 or greater than its last, or whose last is 2^63 or more</b>, is not a segment.

- shared case: [first 0](../../docs/storage-sync-vectors/encryption.json#L140) – Positions are counted from 1.
- shared case: [first above last](../../docs/storage-sync-vectors/encryption.json#L152) – The first position is greater than the last.
- shared case: [last 2^63](../../docs/storage-sync-vectors/encryption.json#L158) – Positions are below 2^63.

Neither is a name under `ops/v1/` of <b>any other shape than Layout gives</b>, such as one with uppercase hex, another number of digits or another ending.

- shared case: [device uppercase](../../docs/storage-sync-vectors/encryption.json#L182)
- shared case: [tag not hex](../../docs/storage-sync-vectors/encryption.json#L194) – A tag prefix with a letter that isn't hex.
- shared case: [another ending](../../docs/storage-sync-vectors/encryption.json#L248) – As above.
- shared case: [last 19 digits](../../docs/storage-sync-vectors/encryption.json#L200)

The engine <b>skips it, never fetches it, and reports it once</b> with an `invalid segment` notice.

- app: [completes the directory](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L927)

It reports <b>at most five such names for each listing</b>, so that a bucket full of them doesn't flood the notices.

- app: [many strange names](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L412) – Names that nothing should have are all reported in the end, and once.

Before taking anything from a segment, a reader <b>opens the envelope (see Encryption: Opening an envelope), which includes checking the name's tag prefix</b>.

- shared case: [segment with another tag](../../docs/storage-sync-vectors/encryption.json#L1238)

<b>its graph id is the bucket's</b>, and its device and positions match the name;

- shared case: [another graph](../../docs/storage-sync-vectors/operations.json#L3684) – It names another graph.
- shared case: [graph short](../../docs/storage-sync-vectors/operations.json#L3854) – A graph id of 15 bytes.

… <b>its device and positions match the name</b>;

- shared case: [segment of another device](../../docs/storage-sync-vectors/encryption.json#L1286) – It was sealed for this name and the tag is right, so the envelope opens. The segment's own checks refuse it. The salt and the content are those of segment-one-operation, and the bytes differ.
- shared case: [segment of another range](../../docs/storage-sync-vectors/encryption.json#L1298) – As above, with another last position.

it has <b>exactly six elements of the types above</b>.

- shared case: [position true](../../docs/storage-sync-vectors/operations.json#L3714) – A first position that is true, which some languages take for 1.
- shared case: [operations not array](../../docs/storage-sync-vectors/operations.json#L3744) – One operation without the array.
- shared case: [device text](../../docs/storage-sync-vectors/operations.json#L2281) – A device that is text.
- shared case: [seven elements](../../docs/storage-sync-vectors/operations.json#L3784)

<a name="no-test-10"></a><b>every integer of its framing after the format version is below 2^63</b>, and its first position is above 0 and not above its last;

- **Nothing checks this.**
- Not checked: No name can have such a position, so a segment with one fails by its name first.

… <b>its first position is above 0 and not above its last</b>;

- shared case: [first position 0](../../docs/storage-sync-vectors/operations.json#L3754) – Positions are counted from 1.
- shared case: [first position above last](../../docs/storage-sync-vectors/operations.json#L3764) – Positions 2 to 1.

the plaintext is within the size limit above, and all of it is in the encoding of Operations (Encoding and Decoding), <b>with nothing after the array</b>.

- shared case: [trailing byte](../../docs/storage-sync-vectors/operations.json#L2985) – A byte after a valid operation.
- shared case: [cut](../../docs/storage-sync-vectors/operations.json#L2991) – A valid operation without its last byte.
- shared case: [depth 17](../../docs/storage-sync-vectors/operations.json#L3057) – An unknown key nested one level too deep.

<b>Any uint other than `1` is an unknown version</b>, 0 and values of 2^63 and more included.

- shared case: [version 0](../../docs/storage-sync-vectors/operations.json#L1560) – Format version 0, which nothing defines.
- shared case: [version 2^63](../../docs/storage-sync-vectors/operations.json#L2919) – Format versions are below 2^63.
- shared case: [version largest](../../docs/storage-sync-vectors/operations.json#L1568) – Format version 2^63 - 1.
- shared case: [version 0](../../docs/storage-sync-vectors/encryption.json#L1806) – Any uint other than 1 is an unknown version.
- shared case: [version 2^63](../../docs/storage-sync-vectors/encryption.json#L1814) – As above.

The reader then <b>reports that an upgrade is needed</b>, checks nothing else, trailing bytes included, and never overwrites the object.

- app: [segments that cannot be used](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L318) – One bad object doesn't stop the others, nor hold up what was read.
- app: [newer versions](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L122) – Even if nothing after the version can be read.

… <b>checks nothing else, trailing bytes included</b> …

- shared case: [version 2 trailing byte](../../docs/storage-sync-vectors/operations.json#L4044) – Nothing after an unknown version is checked, so a byte after the array doesn't matter.
- shared case: [version 2 cut](../../docs/storage-sync-vectors/operations.json#L4054) – Two of the three elements are missing.
- shared case: [version 2 depth 17](../../docs/storage-sync-vectors/encryption.json#L1886) – Element 1 is nested too deep.

… <b>never overwrites the object</b>.

- app: [directory of a newer version is left alone](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L462)
- app: [own status that cannot be used](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L330)
- Not checked: No segment overwrite is attempted.

Only the header of the array and the version itself must be in the encoding of Operations: Encoding, that is <b>in shortest form and with a definite length</b>.

- shared case: [version 2 in two bytes](../../docs/storage-sync-vectors/operations.json#L3904) – The version itself must be in shortest form.
- shared case: [version 2 indefinite array](../../docs/storage-sync-vectors/operations.json#L3924) – The array must have a definite length.
- shared case: [version 2 long form header](../../docs/storage-sync-vectors/encryption.json#L1902) – So must the header of the array.

If the plaintext isn't such an array, or <b>element 0 isn't a uint, a segment is invalid, and a status or the directory is junk</b>.

- shared case: [version negative](../../docs/storage-sync-vectors/operations.json#L2907) – A format version that is negative.
- shared case: [version float](../../docs/storage-sync-vectors/operations.json#L2913) – A format version that is a float.
- shared case: [version text](../../docs/storage-sync-vectors/encryption.json#L1750) – A version that is text.
- shared case: [no elements](../../docs/storage-sync-vectors/encryption.json#L1950) – An empty array.

<b>A reader takes nothing from a segment that fails a check</b>, and the engine adds an `invalid segment` notice.

- app: [invalid segments and changes without an ID](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1339)
- shared case: [trailing byte](../../docs/storage-sync-vectors/operations.json#L2985)

… <b>the engine adds an `invalid segment` notice</b>.

- app: [segments that cannot be used](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L318)

<b>It counts as a listed segment that holds nothing, so its changes count as missing</b> (see Discovery and upload: What the bucket lacks).

- app: [segments that cannot be used](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L318)
- app: [lost segment](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L286) – Neither a damaged segment nor a missing one holds up the join. It says what is missing, and after a repair all is there.

<b>The notice names the object</b>, and says: if other devices report it too, delete it in the bucket, and then …

- app: [segments that cannot be used](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L318)

… <b>delete it in the bucket, and then run `ge sync repair` on every device</b>.

- app: [segments that cannot be used](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L318)

<b>If only this device reports it, the downloads were probably damaged, and nothing should be deleted.</b>

- app: [segments that cannot be used](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L318)

A change without an id (see Operations: The id of a change) <b>is skipped alone, and the segment's other changes apply</b>.

- app: [invalid segments and changes without an ID](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1339)
- shared case: [operations without an id](../../docs/storage-sync-vectors/operations.json#L3406) – An array, no bytes and a cut operation between two valid ones, which apply.
- model: [a bucket that keeps everything](../../formalization/test_change_sets.py#L928)

The engine adds <b>an `invalid change` notice that names the object</b>.

- app: [invalid segments and changes without an ID](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1339)

<b>An unknown or invalid change with an id is kept</b> (see Unknown and invalid operations).

- app: [invalid changes apply as nothing](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1315)
- app: [changes that wait for an upgrade](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1102)

From a segment that opens, but <b>whose format version is unknown, a reader takes nothing</b>, and the engine reports that an upgrade is needed.

- shared case: [version 2 alone](../../docs/storage-sync-vectors/operations.json#L4024) – An array of the version and nothing else.
- shared case: [version 2 cut](../../docs/storage-sync-vectors/operations.json#L4054)

<b>An unknown envelope version is junk instead.</b>

- shared case: [envelope version 2](../../docs/storage-sync-vectors/encryption.json#L633) – Sealed correctly under version 2. It is junk, not a sign that an upgrade is needed.

A segment's name holds one plaintext, so while it runs an engine fetches an invalid segment, or one of an unknown format version, <b>only once and not at every discovery</b>.

- app: [segments that cannot be used](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L318)

An object that opens as junk is <b>fetched once more in the same run</b>, and is invalid only if the second fetch gives junk too.

- app: [damage from transit](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L455)

… <b>invalid only if the second fetch gives junk too</b>.

- app: [segments that cannot be used](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L318)
- app: [damage from transit](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L455)

Until then, junk counts as a failed download, <b>which is tried again at the next discovery</b>.

- app: [damage from transit](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L455)

<b>An invalid segment is fetched again at each complete listing.</b>

- app: [invalid segment is tried again](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L373) – A connection damaged two downloads of a good segment. The next complete listing has it fetched again, and the notice goes, also one from before a restart.

<b>The notice goes when it opens</b>, or when a complete listing no longer holds it.

- app: [invalid segment is tried again](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L373)

… <b>when a complete listing no longer holds it</b>.

- app: [notices go with their cause](../../Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift#L339) – A status that opens again, an invalid segment that is deleted, and names that nothing should have, of which each listing reports five.

# Ideas for later

Features that might be built after version 1. Nothing here is a rule or a decision to build something, and no program or chapter may rely on it. None is designed: each entry says what the idea is, and what was already learned about it. Whoever takes one up starts with its design. Earlier notes with more detail are in the history of `storage-sync/`.

## Seeing and finding

- **Operations that know the history,** with edits as nodes. A read-only view in which paths follow what an edit did, worked out from the log, as virtual nodes inside the graph, so that notes, tags and links about an edit are ordinary facts. Undoing a deletion belongs here, without an interface of its own. Worked out for it in a model: a change that adds back what a deletion removed, read from the log, needs nothing new in what is stored, and works on any device and at any later time.
  - Tried and advised against: edits that write nodes about themselves (191 to 550 MB instead of 107 in a made-up graph with a year of edits), and edits that can be switched off (false conflicts).
  - To solve: `*` leaves these edges out, notes would be cut off if the history is rewritten, and a node id worked out from a change id could be another node's, so the owner wants a check for duplicates and a way out.
- **Tags below tags.** `#love-live/aqours/ruby-kurosawa` counts as one tag, and what has it counts as tagged with its parents too. A new system node marks the label of such a link, so a shortcut such as `#love-live/ruby` with a plain label isn't a second one. It needs no new index. To solve: how such a label is typed without every new edge with that word becoming a subtag.
- **Finding nodes by date** with `%created(…)` and `%modified(…)`, ranges, and dates in natural language as in the owner's `wiki-lsp` (with Duckling). Duckling reads `march` as the next one, but computes the past ones too. It adds about 27 MB to `ge`, or 12 MB with English only (estimates).
- **The path language in the app.**
- **Sorting by creation time in the app,** which sorts only by modification time now.
- **Short ids on screen.** Programs show the first 8 characters of an id, or more where that is ambiguous, and accept any unambiguous beginning. Whatever is kept (scripts, logs, links) has the whole id.
- **Names in several languages** for semantic labels, with an edge from the name to its language.
- **Other labels as membership.** Readers count only the member label now. If that is too strict in practice, a named edge could count too, as a file name does in a directory.

## Files and types

- **Keeping one single file** on a device, without what its node links to (see [Keeping nodes](storage-sync/blobs.md#keeping-nodes)). Left out for simplicity.
- **Removing downloaded files on a Mac,** as an iPhone does. To solve: a running `ge backup` expects files to stay, the tap has to reach the engine in another program, and the user can put another graph at the directory's path meanwhile, whose files would go.
- **Deleting files from the bucket** that no version uses any more (`ge blob gc`). Known to be hard: a device that is offline may copy an old version of a node and so need the file again after it was deleted.
- **Splitting large files into chunks,** as a new action. Devices that aren't upgraded would wait with such changes.
- **Remembering downloads for a session,** in memory only and as long as the response's cache headers allow, so that a later command doesn't download the same URL again.
- **Trying https first, then http,** when a stored URL is downloaded again, since the graph doesn't say which of the two it was.
- **Uploading in parts,** so that an interrupted upload goes on instead of starting again. Readers would still see one object.
- **Fetching large segments in resumable parts.** A segment over 4 MiB, such as that of an import, is fetched from the start again after an interruption; files go on where they stopped. The same could serve both with a named file in the engine's cache, its clean-up and a rule for freeing it.
- **Repair data** (parity), with which a damaged file can be mended. It could be the data of another node.
- **Importing files, and editing data, in the app.**
- **Apple's names of types (UTIs)** as another tree that leads to the same type nodes.

## Syncing and storage

- **Several writers on one device,** each treated much like a device of its own, so that its edits show at once and are merged before they are uploaded. To solve: where an edit is kept until then so that a crash doesn't lose it, how a program reads what it doesn't hold itself, what happens without the sync service, and what the user sees if an edit is refused in the end.
- **Devices without the full history,** to save space on a phone.
- **Purging history,** so that something deleted is really gone from the bucket and the devices. Backups would stay as they are. A hash names a change, so no other change can have its id. Only a new object format could leave inline content out and mark that (see [The id of a change](storage-sync/operations.md#the-id-of-a-change)). Every device would have to understand it first.
- **Merging small segments, and snapshots,** so that a new device joins faster. Deleting the merged ones is the hard part, since another device may be listing them, and version 1 has no limit on how long a listing takes. The directories `merged/` and `snapshots/` are ignored by version 1.
- **Applying downloaded edits in the order of their times** over all devices, so that a label's use rarely arrives before the label.
- **Signed changes,** so that a holder of the key can't write as another device.
- **A new key for a graph** (rotation). Version 1 repairs what has another key id as damage, so it would need new paths in the bucket.
- **A single sync from `ge`** without the service.
- **Checking a graph on the iPhone.** The full check (`ge fsck`) exists only on the Mac, for the Mac's copy. The sync settings of the app could offer "Check this graph".
- **Removing an unreadable graph that was never synced** from an iPhone or iPad. It can't be rebuilt from a bucket, and the cleaning after an interruption takes the graph's id and the mark only from its database.
- **Log exports:** the changes of a graph in plain files, as a backup that is smaller than a copy and can be read without the database.
- **Entering a key code in `ge`.**

## Changing what is stored

- **Ids of 22 characters** for new nodes, 131 bits instead of 71, one form for all ids. Existing nodes keep theirs. Best decided together with edits as nodes.
- **Folding twins** (plain labels with the same text) by itself, and a smarter merge of copies of a graph that diverged long ago.
- **Reading the uses of a merged label** as uses of the one that stays, instead of moving them.
- **Details that old programs may ignore,** with a mark of their own, so that adding one doesn't make other devices wait for an update.
- **The newest wins** for chosen fields, and **lists with an order.**

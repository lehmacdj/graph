# Discovery and upload

Remote changes have no push channel, so engines look for them. A device's status says how many positions of its log are announced. Discovery reads the directory and the statuses, and lists a log only when its status shows something new. Once a day, a complete listing finds whatever that misses.

## Discovery

A discovery:

1. Reads the directory with a conditional `GET`. If it is missing or junk, or the engine has another reason to complete it, see Devices and the directory: The directory.
2. Reads the status of every device it lists with a conditional `GET`, its own included. For each status that changed, it records the fields and `LastModified` in the `device` table. ETags aren't stored, so after a start the engine reads each status whole once. A status of a retired device whose log has been read to its count is read only in a complete listing.
3. For every log whose count is above `read_to`, lists `ops/v1/<device>/`, starting after `ops/v1/<device>/<read_to>.`, with the number padded to 20 digits. `.` sorts after `-` and before every digit, and that name never exists. So the listing holds exactly the segments that end above `read_to`, whether or not a provider's start position is inclusive. The device's own log is read like any other, since a copy of its database may write there.
4. Fetches and applies every listed segment that it hasn't read, also one that ends above the count (see Writing and applying changes). It tells segments apart by their whole names, never by their positions. When all of them are read, it sets `read_to` to the count. One above the count matters too: an upload whose status write was refused leaves such a segment behind (see The complete listing). A segment that it can't use, because it is invalid or of an unknown version, doesn't hold this up. The complete listing finds it again after an update. One that it couldn't fetch does hold it up: `read_to` stays, and each discovery lists that log again until the segment is there.

**If a status shows fewer positions than `read_to`,** the bucket went back or another database wrote it. The engine sets `read_to` to 0 and reads that log again from the start, skipping the segments that it has read. Otherwise new edits could take positions that it has passed. If the count falls and rises above `read_to` again between two discoveries, only the next complete listing finds what is new. If only a status goes back, edits that end above its count can also stay unseen until the next complete listing, for any device that hadn't read them yet.

A failed download is tried again at the next discovery. After about 20 failures in a row to download, or 20 in a row to store what was downloaded, the engine ends this discovery, so that a lost connection or a full disk doesn't make it ask for everything that waits. What has arrived begins to be stored within about a second, also while other downloads stall, and before the engine stops for a pause or at the end of its time in the background. If the system kills the program instead, the next discovery fetches again what wasn't stored yet. The numbers are policy. A listed segment that answers 404 is gone, for example because the user deleted a damaged one: the engine lists that log again, at once the first time and then with a second between tries, and gives up on the log for this discovery after 30 seconds. Listings are paginated with the provider's continuation tokens. A request in which nothing moves for 60 seconds fails, so that a dead connection doesn't hold up the engine. [AGENT CHOICE: silent-requests] A listing also fails if a continuation token comes twice or 1,000 pages in a row are empty, since it could go on for ever, and the engine sends no edits while it lists. [AGENT CHOICE: endless-listings] A listing may take any time, for example if the device sleeps meanwhile: version 1 deletes nothing, so the listing only lacks what came since it began, and a later one finds that. There is no time limit, since a listing that is slow for a reason that stays would fail each time: a request in which nothing moves and pages without end still end it, but an answer that trickles in doesn't. [AGENT CHOICE: no-time-limit-for-listings]

### The complete listing

Once a day while it runs, and at its start if the last one is more than a day old, the engine lists every name under `ops/v1/`, including logs that have no status and segments beyond the announced positions. [AGENT CHOICE: details-of-hash-names] It fetches and applies every segment that it hasn't read, in any order. The listing is complete once it has read them all, and the engine then records `sync_state.listed_ms`. A segment that it can't use, because it is invalid or of an unknown version, doesn't hold this up. One that can't be fetched at all does, since the changes that seem to be missing could be in it. The engine then reports no losses, and `last_error` names the object and the error.

This is needed because a refused upload leaves its segment behind. A reader that goes by positions can miss it. It also finds a log whose status is gone. A year of edits on four devices takes about 75 requests.

It also compares the marks of the changes that aren't sent with the index by which they are found (`change_not_sent`), and sends what a damaged index hid. Until then, a client may call the graph synced although an edit isn't sent: comparing the two reads the whole table, and no edit is lost by the delay. [AGENT CHOICE: compare-unsent-at-listing]

### What the bucket lacks

After a complete listing, the engine compares it with what it holds. Two things show a loss:

- **a change that this device holds,** isn't marked as not sent, and is in no listed segment;
- **a change that something names and that this device lacks:** as the previous one of a change it holds, or among the last ids of a status.

It lists once more before it reports, so that an upload in progress doesn't count. Then it adds a `changes missing` notice that says how many changes of which devices are missing (for a change that this device lacks, the device that wrote the change naming it, or "a device that isn't known"), how many of them this device holds, and what to do: "The bucket lacks 214 changes; this device holds 210 of them. Run `ge sync repair <dir>` on this device, then on every other device and on backups." For changes that this device lacks, it says that they are "missing or not sent yet", and that a device which holds one back shows why. If they are probably only not sent yet (see below), it doesn't name the repair first. A complete listing that lacks nothing drops the notice. A missing change that arrives in a segment from the bucket isn't missing any more: the transaction that stores it takes it out of `missing_changes`, and drops the notice when none is left. Every transaction that changes `missing_changes` also writes the notice anew from it, so that the two never contradict each other. A device never deletes anything of its own because the bucket lacks it, and never repairs the bucket unasked.

The engine records the missing changes in `sync_state.missing_changes`. The user can dismiss the notice. It then comes back only when a change is missing that isn't in `missing_dismissed`, and `ge sync status` goes on showing the number (see Local database: Sync state). [AGENT CHOICE: dismissing-loss-notices] A notice that stayed until everything is back would stay for ever once no device or backup holds a change any more. [AGENT CHOICE: dismissing-loss-notices] There is no command that declares a change lost.

**A change that its device holds back looks the same.** Its file can't be read, or it fails validation (see Upload), while later changes name it as their previous one. The notice then stays on the other devices, also after repairs, until that change is sent. The device that holds it shows an `upload blocked` notice with the reason. [AGENT CHOICE: held-back-changes] The same can happen while a change waits for a file whose upload takes long. Its device then shows no notice, but `ge sync status` there says how many changes wait for a file. After a merge or a move, which sends all files again, this can last until they are uploaded. [AGENT CHOICE: files-beside-changes]

**A change that is only waiting for its files can mostly be told from a lost one.** The migration writes a graph as one change, so an edit made during its first upload goes ahead of everything else. A repair on the other devices, which can take long, would do nothing about that. The notice says "probably not sent yet" if this device holds none of the changes, no status names one among its last ids, and the segments that this device has read fill each log up to its announced count. A lost segment leaves a gap there. A bucket that was set back to an older state can look the same, so the notice still names the repair, for the case that everything is sent and it stays. There the device that wrote the changes notices the loss itself. [AGENT CHOICE: awaited-history]

**A graph whose beginning isn't here yet** isn't shown as up to date. After a join during the first upload, the bucket holds the directory and perhaps a status that announces nothing, which is also what a new graph without edits leaves there. So the line says only what is true of both, "No other device has sent anything of this graph yet", and what it means if the graph isn't new. If edits went ahead, it says that the beginning is missing. Both go away with the first change that arrives, or that this device writes. The system nodes don't count here, since every program adds them when it opens the empty graph. A mark in the bucket for a first upload under way would tell the two apart, and was left out, since every reader would have to handle one that stays after a crash. [AGENT CHOICE: awaited-history]

**A newer format.** While a listed segment has a format version that the engine doesn't know, or there is a newer format directory under `ops/`, any change may be in it. The engine then reports no change as missing, and the `upgrade needed` notice says that the program must be updated before it can tell whether something is missing.

**During a repair,** nothing is reported until the repair has marked what the bucket lacks (see Rebuilding and recovery: The repair). [AGENT CHOICE: nothing-sent-before-the-mark]

**Not every loss is noticed by every device.** A joining device can miss one if no status names the change yet. The devices that hold it notice. Nobody can know about a change that no database holds and nothing names.

### When discovery runs

- when the app comes to the foreground, or the service starts;
- when somebody asks for it: `ge sync now`, "Look now", or a person who comes back to the app, but then at most every 30 seconds. That makes no change due, so an upload that failed keeps its own waiting time. [AGENT CHOICE: look-now] If a person asks, and not only comes back, they may just have corrected the bucket. So the changes whose upload failed are tried once, and one waiting blob (see Blobs: Blobs the remote lacks). If that fails, no wait gets longer; [AGENT CHOICE: look-now]
- after the device uploads, except for the last upload before an engine stops or pauses, which has only 15 seconds;
- regularly while the app is in the foreground or the service runs. On macOS the interval after a discovery is 30 seconds if the graph changed here or remotely since the previous discovery. Otherwise it doubles, up to 5 minutes.

An engine that lacks the graph's key does not discover. While it lacks the key, it reads its Keychain again when a discovery falls due before testing whether it holds the key (see Encryption: Finding the key). [AGENT CHOICE: keychain-recheck] Neither does one whose device is paused or retired, or whose first-sync check is pending. These occasions and intervals are policy.

Requests on R2 stay within the free tier. With three always-on Macs and a phone, the worst case is about 84,000 class A and 1.1 million class B requests a month, against 1 million and 10 million free. The complete listings of these devices add about 10,000 class A requests a month after a year.

### The occasional format check

With each complete listing, the engine also lists the graph root `<prefix>/<graph id hex>/`, `ops/`, `blobs/` and `devices/`, each with delimiter `/`, and `devices/v1/` (see Devices and the directory: The directory). [AGENT CHOICE: single-key-details] If it finds an unknown top-level directory (such as a future `keys/`) or a format directory newer than the engine knows, other devices run a newer version, and the engine reports that an upgrade is needed. Only a newer format directory under `ops/` stops the reports of losses, since only that can hold changes. It ignores `snapshots/` and `merged/`, since what a later program puts there holds nothing that isn't in the log. An upgrade notice is dropped when a later format check finds no newer format, the engine has skipped no segment of an unknown format version, no status and no directory has an unknown version, and no change waits for an upgrade (see Local database: Sync state).

## Upload

Changes are committed locally at once, and only uploads are batched. The engine uploads the changes marked `not_sent` when one of these holds:

- no new change has come for 3 seconds;
- the oldest change not yet sent is 45 seconds old;
- the changes not yet sent exceed 4 MiB, without those that are held back or wait for a file (a change whose file is done may wait for one of the times above);
- the app goes to the background, or the service is asked to stop.

Uploads wait while a repair is asked for and hasn't yet marked what the bucket lacks (`sync_state.repair` is 1, see Rebuilding and recovery: The repair). [AGENT CHOICE: nothing-sent-before-the-mark] They also wait while the engine lacks the graph's key, while the first-sync check is pending [AGENT CHOICE: first-sync-pending], and while the database is migrated. These times are policy.

**The steps:**

1. Take the changes that aren't sent, in the order of their local numbers. That is the order in which this device wrote its own, so other devices don't see one of them before the one that it names, unless that one is left out below. Changes of other devices, which a repair sends, can have arrived in another order. A notice about a missing change then goes when that change arrives. Leave out each change whose stored bytes no longer give its id, each change of this device that fails validation (see Unknown and invalid operations: Checks before uploading), each that waits for a blob file which can't be read, and each whose blobs are still being uploaded (see Blobs). [AGENT CHOICE: files-beside-changes] These last ones cause no notice here. For the others that are left out, an `upload blocked` notice names each one, up to 20 and then their number, and the remaining changes are sent. So one damaged row never stops the rest, also when a repair rescues what it can from a damaged database. [AGENT CHOICE: held-back-changes]
2. Split them greedily into segments of at most 4 MiB of plaintext, framing included. A change that doesn't fit goes alone in its segment (see Object storage: Segments). The first segment starts right after the count in the status that the write of step 4 is conditional on, or, if there is none, as Writing the status says for a missing one. Each following one starts right after the one before it, and each takes one position for each of its changes. No other position is skipped, except after a lost status (see Writing the status). If the positions would reach 2^63, which only a broken status can cause, the engine uploads nothing and reports it (`positions-used-up`). The changes stay marked as not sent, and rejoining under a new device id starts a new log. So a segment can share positions with one that an earlier, refused upload left behind. Their names differ, and readers go by whole names.
3. For each segment: first upload every blob that its changes name, that this device holds and that the bucket lacks, checking the blob's name with `HEAD`. During a repair, its one listing of `blobs/v1/` replaces these requests, except for a file that is neither listed nor here. This covers every blob named, not just those that are still current. A set-data with inline content needs none. Then upload the segment.
4. Write the status with the new count and the last ids (see Devices and the directory: The status object), on the condition that it hasn't changed since it was last read or written.
5. When that write is accepted, clear the `not_sent` marks and record the segments as read, in one transaction. If `read_to` of the own log was at the old count, it moves to the new one.

In a long upload, the engine may write the status after any segment, so that a large backlog becomes visible bit by bit. This is policy. On iOS, a background upload must include the status write too. Otherwise what it uploads may stay invisible for up to a day.

**After a crash, a refusal or an unknown outcome,** the changes are still marked as not sent. The engine reads the status and starts again from step 1, at the next free positions. [AGENT CHOICE: details-of-hash-names] The segments that it had uploaded stay as duplicates, which is harmless: readers skip the changes that they have. The changes keep their bytes and ids.

- If the status is **retired**, the device stops syncing (see Retiring, pausing and rejoining: A retired device).
- If it is **missing** or **junk**, the engine first lists its own whole log and reads what it hasn't read, since a copy of this database may have written there. It then writes a new status, whose count goes on from the last position of the listed segments that it has read, or from the count that it last knew for its own log, whichever is higher. With neither, it starts from 0. A name alone doesn't count, nor does a segment that is invalid or of an unknown format version, since anyone with a credential can put junk under any name. While a listed segment can't be fetched, the device writes no status and tries again. The new status takes over the last ids that the `device` table holds for this device, so that a known loss isn't forgotten. Positions that are lost with the end of a log stay unused. So other devices that had read the old positions don't miss new ones. `read_to` of the own log moves to the new count with it. [AGENT CHOICE: count-after-lost-status]
- If it changed in any other way, a copy of this database wrote it, an older bucket was copied back, or this device's own write had succeeded and only the reply was lost. None of that needs a rule of its own.

Backoff and rereading are under Object storage (Conditional writes). A failed upload is tried again after 30 seconds, then after twice as long each time, up to an hour, as for blobs. Each segment that fails has a backoff of its own, which its changes keep. Neither new edits nor other uploads that succeed shorten it, so a large change isn't sent again with every edit. When the app comes to the foreground, or the user asks for a sync, the engine tries again at once. A failure that doesn't concern the segment's changes, such as a lost connection or a refused credential, shows as the sync's error, without an `upload blocked` notice. After three of them in a row, the engine stops trying the other segments, and begins again after 30 seconds. If the store refuses a segment for its size, or this device can't read what it needs, the notice names the changes. [AGENT CHOICE: failed-uploads] A large change, unlike a large blob, holds up discovery and other uploads while it is being sent.

A sync that has to end, such as the app's refresh in the background, goes on as long as something gets further, but only for a limited number of rounds. It first sends the small blobs that a flush sends too, and the changes that then wait for no other, so that a note reaches the other devices even if the time ends during a large blob. [AGENT CHOICE: files-beside-changes] If a change isn't sent or a repair isn't done, and nothing else says why, it records the error `not-all-sent`: "Not everything could be sent to the bucket this time. The next sync goes on with it." A pause, a rejoin or repair that is only requested, and edits made during the sync are no such error. The limit is policy, and high enough that a large repair never reaches it.

## Writing the status

Besides announcing changes, a device writes its status:

- when it joins, or takes a new device id, after its directory entry, with `If-None-Match: *`;
- at the end of every repair, even if nothing was missing; [AGENT CHOICE: repair-details]
- when its engine starts, if the plaintext of the status it reads differs from what it would write;
- when its name changes;
- otherwise at most once an hour while its engine runs, if its last ids changed, so that "last synced" stays fresh and other devices can notice a loss of what this one holds;
- when it retires itself.

A salt is new at every write, so a write that changes nothing would still change the ETag and make every reader fetch the status again. The engine therefore compares plaintexts, and writes nothing when nothing would change, except at the end of a repair.

The engine never writes its status while it lacks the graph's key, after it has been retired, or while `sync_state.repair` is 1 [AGENT CHOICE: nothing-sent-before-the-mark], since it doesn't know then which of its changes the bucket holds. It keeps the ETag of its status, as last read or written, in memory.

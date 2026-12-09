# Devices and the directory

Each device id has one small object in the bucket, its **status**. The status says how far that device's operations may be applied, what the device has applied from others, its name, and whether it is retired. A **directory** lists the device ids. Both are encrypted (see Encryption), and both may be overwritten in place, because they are the protocol's own bookkeeping and hold none of the graph's content.

**The statuses are the truth, and the directory is their index.** Each device is the authority on its own status, except that another device may retire it.

## The status object

A status is an envelope of kind 5 at `devices/v1/<device hex>` **(permanent)**. [OPEN: envelope-and-derivations] Its plaintext is a deterministically encoded CBOR array. [OPEN: status-encoding] Elements 0 to 7, with their meanings, are **(permanent)**: [OPEN: status-encoding]

| Index | Field | Type |
|---|---|---|
| 0 | status format version, `1` | uint |
| 1 | graph id | bytes(16) |
| 2 | device | bytes(16) |
| 3 | head: the seq through which this device's operations are announced | uint |
| 4 | version vector: `[device (bytes16), seq (uint)]`, ascending by device bytes, no duplicates, seq ≥ 1 | array |
| 5 | name | text |
| 6 | program: the program and system that wrote it, for display only (for example `graph-syncd 0.4, macOS 27.1`) | text |
| 7 | retired: `null`, or `[wall ms (uint), by (bytes16)]`, when it was retired and by which device | array or null |
| 8 | full log: `0` when the device does not keep the full log, `1` when it keeps it but its log is not complete (it is backfilling), `2` when its log is complete; absent means unknown [OPEN: status-full-log-element] | uint |

A reader ignores the elements after those it knows, so a later version may append information that a reader can ignore. [OPEN: status-encoding] If the meaning of an existing element changes, that is a new status format version under a new directory (`devices/v2/`), which version-1 readers never read. [OPEN: status-encoding] If element 0 is not `1`, the status needs an upgrade: the device's operations are not applied, and the engine reports that an upgrade is needed. No writer that follows this text writes such a status under `devices/v1/`, since a changed meaning goes to `devices/v2/`. The rule covers only a status that another program put there. [OPEN: status-encoding]

- **Head.** The device's operations through its head are **announced**. They exist in its prefix and may be applied. A reader never applies an operation above the head, whatever segments the prefix lists **(permanent)**.
- **A head may stand at any seq,** since every seq is one change (see Changes).
- **No writer ever lowers a head (permanent).** A head can still fall when an old copy of the remote is copied back, or when someone with a credential puts an old status back.
- **Version vector.** This is the device's `version_vector` table at the time of the write: one highest applied seq for each device id. It says exactly which operations the device has, whatever segments they came in. The device's own entry may be above its head, by the operations it has written but not yet announced. Other devices show that difference as changes not yet uploaded. It feeds the device list, retirement decisions, and the conditions for trimming and later blob collection.
- **Last synced** is not a field. It is the status object's `LastModified`.

**Checks.** A reader uses a status only if all of these hold:

- the envelope opens as kind 5;
- element 1 is the remote's graph id, and element 2 is the device its name gives;
- every integer is below 2^63;
- the version vector is sorted and has no duplicates;
- the texts contain no U+0000.

A status that fails is junk. The engine adds an `invalid device status` notice and treats the device as having no status, so its operations are not announced. A status that needs a key is neither junk nor usable: the values last read stay in force (see Encryption: Objects that need a key). If none were ever read, the device's head is unknown.

**Readers believe the bucket about other devices.** They keep no record that overrides a status they can read. Nothing in the graph's state depends on a status going back. A reader never lowers its own version vector, and retirement only affects the device list, the conditions for trimming and blob collection, and when snapshots are built. So a device wrongly shown as live only errs on the safe side. A device may see an id that it had seen retired shown as live again. It then adds a notice: the remote's record of that device went back, perhaps because an old backup was copied back, and the user should run `ge sync restore` or retire the device again.

## Who writes a status

A status is written only in the ways below, and always with a conditional write (see Object storage: Conditional writes) **(permanent)**:

- **The device itself** writes its own (see Discovery and upload: Writing the status).
- **A device that retires another** writes that device's status once more, with element 7 set (see Retiring, pausing and rejoining).
- **A restore or a union** writes statuses for other devices, as described below.

After a status is retired, nothing writes it again, except that a restore or a union may raise its head. It stays retired **(permanent)**. Once a device has read its own status as retired, it never writes a live status under that id again.

## The directory

The **directory** is an envelope of kind 6 at `devices/v1/directory` **(permanent)**. [OPEN: envelope-and-derivations] It lists device ids, and discovery reads it to find devices without listing. Its plaintext format is not specified. [OPEN: directory-contents] Like a status, it should name the graph id, so that a reader can check it. [OPEN: directory-contents] It is also not specified whether the directory marks an id as retired, or what exactly a retirement changes in it. [OPEN: directory-retirements]

- It must list every device that writes. It also lists every device id that ever announced operations, retired or not. [OPEN: directory-id-removal] A new device finds the history of retired devices only through it, and compaction finds the devices to compact in it.
- A device writes its id into the directory when it joins, before its first status. Readers rely only on heads, so segments without a status are simply not read yet. A new device writes its status before its first segment, as policy (see Discovery and upload), while restores and unions upload operations first and write the status for them afterwards. A retirement writes the directory too. [OPEN: directory-retirements]
- An engine that has reason to distrust or complete the directory lists `devices/v1/` and adds every id it finds that is missing. A joining device, a rebuild from the remote, a restore and the occasional format check always do this. So does an engine that finds the directory missing or junk. The listing costs one request per 1,000 ids. The directory's own name in the listing is not a device id.
- An engine also adds any id that its own `device` table knows and the directory lacks. It adds its own id, if it is missing, before its next status write. Copying back a backup that is older than a join is the usual cause.
- A directory that needs a key leaves the ids that the reader already knows in force. A device without a current key writes neither the directory nor a status.

Every directory write is conditional, so when two devices add ids at once, the loser reads the directory again and adds its id to the new version (see Object storage: Conditional writes).

Statuses that went back (a head that fell, or a retirement undone) cannot be repaired from the directory. `ge sync restore` repairs them. It counts a status as lost when it is missing, and also when it is behind what the restorer knows.

## Statuses that restores and unions write

Rebuilding and recovery gives the steps of a restore and of a union. This section says what their statuses contain. In every case, operations are uploaded before the head is written.

**A restore:**

- **Lost statuses.** It writes every status that was lost, from its local `device` table, with the name and any retirement. The head is the last seq of that device that the restorer holds without a gap. From an export, the database and the export count together (see Rebuilding and recovery).
- **Retirements.** It sets the retirements again that its `device` table records and a status no longer shows.
- **Heads that are too low.** It may raise any device's head to the point above, retired devices included (their statuses stay retired), and it never lowers one. Raising is safe because a restorer holds another device's operations only if it applied them, and it applied them only if they were announced. An export of a synced graph also holds only announced operations. Without raising, when a restore that was behind wrote a low head, the operations above it would stay unannounced for good, although some devices had applied them.
- **Program text.** Every status that it writes for another device has the program text (element 6) "restored by <restorer's name> on <date>", until a live device's next write replaces it. The text is for display only. The device may be gone without having been retired, and then the status would look like any live one. At the end, `ge sync restore` lists these statuses, each with the command to retire it. A restore never writes a device as retired just because it might be gone: a live device that found itself retired would stop syncing.
- **Unknown ids.** An id that its `device` table does not know, from an export, gets a retired status, as a union gives an id that its target lacks. [OPEN: export-unknown-ids] The head is the last seq of that id that the database and the export hold without a gap, as for every other head a restore writes. [OPEN: export-unknown-ids]

**A union:**

- **Own id known.** It is refused when the target knows the merging device's own id. Support for this can be added later.
- **Other ids without a status in the target.** It writes the directory entry and a retired status. The head is the last seq of that id that the source holds without a gap, once the target holds each of those operations, whether the union uploaded it or found it there.
- **Other ids with a status in the target,** live or retired. It leaves the status as it is, but raises its head to the last seq of that id that the source holds without a gap, if that is above it, once the target holds each of those operations, whether the union uploaded it or found it there. Operations that an interrupted upload left above the head count too, since the comparison found them equal to the source's. So a union never retires a live device. The target may share history with the source, so an id may be live there.

Switching a local graph to synced uploads the operations of other device ids in its log with statuses, as a union into an empty remote does.

A restore or union that finds two different operations under one `(device, seq)` refuses before it uploads or writes anything (see Rebuilding and recovery).

Statuses that a restore or a union writes for another device leave out element 8. [OPEN: status-full-log-element] Not specified yet: which version vector these statuses carry, and where the name, program text and time of retirement come from when the writer has no record of the device. [OPEN: restored-status-fields]

Two further rules:

- A restore or union's statuses take part in discovery, compaction, snapshots and the conditions for trimming like any others.
- A status may be lost while its segments survive, and a merged segment may run past the head that a restore then writes. No reader fetches that segment, and the restore uploads nothing there, since the operations are already in a valid segment. Devices that lack them wait at the last seq they can get from other segments, until the head is raised to the segment's end or above. A copied-back old status has the same effect. There is no rule for this yet. [OPEN: restored-head-inside-segment]

**A live device** whose status another device wrote learns of it when its next conditional write of that status fails, at its next discovery, or when its engine starts. See Discovery and upload: When a status write is refused.

## Device names

A device's name is element 5 of its status. It is not stored in operations, so a renamed device shows its new name on every version it ever wrote. The program that runs the engine supplies the name:

- **macOS:** the hostname, not the computer name. The engine checks it when it starts and at each discovery, so a rename is announced soon. All programs on a Mac share the database and its device id, so they share the name.
- **iOS and iPadOS:** the user-assigned device name, if Apple grants the app the entitlement `com.apple.developer.device-information.user-assigned-device-name`. Otherwise the user sets a name on the sync page, which defaults to the model (`UIDevice.current.model`: "iPhone" or "iPad"). It is kept in the app's defaults, one per device and not per graph. If the entitlement is granted, the field stays as an override.

**Labels.** The **short id** of a device is the first six hex digits of its device id.

- Names are shown trimmed, and an empty name shows as the short id.
- A device is labelled `<name>` when no other device in the local `device` table has the same name, retired devices included. Otherwise it is labelled `<name> (<short id>)`.
- A device with no `device` row, because no status has been read yet, is labelled by its short id alone.
- `ge` labels its own device with its name followed by `(this device)`. If the own device has no row, it may call it "this device".
- A data version is labelled with its device's label and the time it was written (see Data conflicts in use).

**The `device` table.** The engine keeps what the bucket says about each device, its own included, in the local `device` table, and updates it at every discovery. Clients read names, heads, version vectors, retirements and full-log states there. They write only the column that asks for a retirement. `ge` never works out other devices' names itself. (The schema is under Local database, and the device list under Commands and configuration.)

## When no device keeps the full log

Nothing brings back the history of a lost remote if no device, export or copy of the remote holds it. So `ge sync status` and the sync page show each device's full-log state (element 8) beside its "last synced" date, and they warn when no complete full log is known. [OPEN: status-full-log-element]

- **What counts.** A log counts only if its device is not retired and its status says that its log is complete. A backfilling device doesn't count, and neither does a device whose status a restore wrote. [OPEN: status-full-log-element] The log of the device that shows the warning counts by its own state. Another device's log counts only if its status was written within the last 30 days. A device that died without being retired would otherwise hide the warning for good. [AGENT CHOICE: full-log-warning-age]
- **No complete full log at all:** "no device keeps the full history of this graph; if the remote is lost, its history and the changes of devices that are gone cannot be restored".
- **Only silent devices keep one:** "the only full history is on <device>, last synced 94 days ago", naming the device that synced most recently. [AGENT CHOICE: full-log-warning-age]
- The confirmation of `ge sync retire`, and of turning the full-log setting off, says so too when that device is the last one with a complete full log.
- For these confirmations, another device's log counts only if the version vector in its status covers the version vector of the device whose log is going: this device's when it turns its setting off or retires itself, and the other device's, from its `device` row, when it retires another. [AGENT CHOICE: full-log-warning-age]
- Otherwise the confirmation names the devices that keep a full log and how many changes the going log holds beyond theirs: "the Mac mini's full history ends 50 changes of iPhone before this device's; turning this off leaves those only in the remote". [AGENT CHOICE: full-log-warning-age]

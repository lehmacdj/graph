# Devices and the directory

Each device id has one small object in the bucket, its **status**. The status says how far that device's operations may be applied, what the device has applied from others, its name, and whether it is retired. A **directory** lists the device ids. Both are encrypted (see Encryption), and both may be overwritten in place, because they are the protocol's own bookkeeping and hold none of the graph's content.

**The statuses are the truth, and the directory is their index.** Each device is the authority on its own status, except that another device may retire it.

## The status object

A status is an envelope of kind 5 at `devices/v1/<device hex>` **(permanent)**. Its plaintext is a deterministically encoded CBOR array. Elements 0 to 7, with their meanings, are **(permanent)**:

| Index | Field | Type |
|---|---|---|
| 0 | status format version, `1` | uint |
| 1 | graph id | bytes(16) |
| 2 | device | bytes(16) |
| 3 | head: the seq through which this device's operations are announced | uint |
| 4 | version vector: `[device (bytes16), seq (uint)]`, ascending by device bytes, no duplicates, seq ≥ 1 | array |
| 5 | name | text |
| 6 | program: the program and system that wrote it, for display only (for example `graph-syncd 0.4, macOS 27.1`) | text |
| 7 | retired: `null`, or `[wall ms (int), by (bytes16)]`, when it was retired and by which device | array or null |

A reader ignores the elements after those it knows, so a later version may append information that a reader can ignore. If the meaning of an existing element changes, that is a new status format version under a new directory (`devices/v2/`), which version-1 readers never read. If element 0 is not `1`, the status needs an upgrade: the device's operations are not applied, and the engine reports that an upgrade is needed. No writer that follows this text writes such a status under `devices/v1/`, since a changed meaning goes to `devices/v2/`. The rule covers only a status that another program put there.
**Elements that a program doesn't know.** A program that rewrites another device's status changes only the elements that its rule names, and keeps the trailing elements it doesn't know **(permanent)**. A device writes its own status whole, with only the elements its program knows. So after a downgrade a trailing element disappears. A later version may use one only for what may disappear, such as what the program supports, unless older programs can no longer open the database.

- **Head.** The device's operations through its head are **announced**. They exist in its prefix and may be applied. A reader never applies an operation above the head, whatever segments the prefix lists **(permanent)**.
- **The head counts only operations under `ops/v1/` (permanent).** If a later program writes operation 100 in a form that fits only in a later object format, such as `ops/v2/`, its head stays at 99. Version-1 readers stop there and miss that device's later edits until they are upgraded, and the [occasional format check](discovery-and-upload.md#the-occasional-format-check) reports the newer format. How that format announces its operations is decided with it, for example under a new device id. It must also keep older programs from opening the device's database, or a downgrade could withdraw the announcement.
- **A head may stand at any seq,** since every seq is one change (see Changes).
- **No writer ever lowers a head (permanent).** A head can still fall when an old copy of the remote is copied back, or when someone with a credential puts an old status back.
- **Version vector.** This is the device's `version_vector` table at the time of the write: one highest applied seq for each device id. It says exactly which operations the device has, whatever segments they came in. The device's own entry may be above its head, by the operations it has written but not yet announced. Other devices show that difference as changes not yet uploaded. It feeds the device list, retirement decisions, and the conditions for trimming and later blob collection.
- **Last synced** is not a field. It is the status object's `LastModified`.

**Checks.** A reader uses a status only if all of these hold:

- the envelope opens as kind 5;
- element 1 is the remote's graph id, and element 2 is the device its name gives;
- every integer is below 2^63, and the wall time of a retirement, which is signed, is at least -2^63;
- the version vector is sorted and has no duplicates, and each seq in it is at least 1;
- the texts contain no U+0000.

Elements after 7 have to pass only the checks that every CBOR object must pass, such as the depth limit of 16. A later version must stay within those.

A status that fails is read once more, since the download may have been damaged. If it fails again, it is junk. The engine adds an `invalid device status` notice and treats the device as having no status, so its operations are not announced.

**Readers believe the bucket about other devices.** They keep no record that overrides a status they can read. Reading a lower head doesn't roll back applied operations or lower the reader's version vector. A new reader or a [rebuild from the remote](../storage-sync-verification.md#which-prefix-can-an-offline-reader-rebuild) can see less history. Treating a retired id as live is conservative for trimming and blob collection. Retirement also affects the device list and when snapshots are built. A device may see an id that it had seen retired shown as live again. It then adds a `retirement lost` notice: the remote's record of that device went back, perhaps because an old backup was copied back, and the user should run `ge sync restore` or retire the device again.

## Who writes a status

A status is written only in the ways below, and always with a conditional write (see Object storage: Conditional writes) **(permanent)**:

- **The device itself** writes its own (see Discovery and upload: Writing the status).
- **A device that retires another** writes that device's status once more, with element 7 set (see Retiring, pausing and rejoining).
- **A restore or a union** writes statuses for other devices, as described below.
- **A device that had to take a new id** raises the head of an earlier id over the changes that wait under it (see Copies and device identity: Changes that wait under an earlier id).

A writer that finds a retired status leaves it alone, except that a restore, a union or the retired device itself may raise its head. The device may raise it only to the last seq that it recorded as announced (see Retiring, pausing and rejoining: A retired device), and once it has a new id, over the changes that wait under the retired one. Any such update preserves the retirement **(permanent)**. Once a device has read its own status as retired, it never writes a live status under that id again.

**A retirement that the device never saw.** If its status disappears first, even a complete set of segments [cannot distinguish that history from losing a live status](../storage-sync-verification.md#recreating-a-missing-status). The device may then write a live status again, with `If-None-Match: *`. Before that, it runs the [own-remote check](copies-and-device-identity.md#the-own-remote-check). A device that saw the retirement shows the notice above, and the user can retire the device again. Retiring doesn't take away a device's access. A device given away with its key and credential could go on downloading and uploading edits, so erase it or [revoke its bucket credential](encryption.md#a-lost-or-stolen-device) first.

## The directory

The **directory** is an envelope of kind 6 at `devices/v1/directory` **(permanent)**. It lists device ids, and discovery reads it to find devices without listing. Its plaintext is a deterministically encoded CBOR array **(permanent)**:

```
[ 1 (format version), graph id (bytes16), [ device id (bytes16) ... ] ]
```

The device ids are ascending by their bytes, without duplicates.

- **Later elements.** A reader ignores the elements after those it knows, and every program that rewrites the directory keeps them **(permanent)**. A rebuilt directory loses them, so a later version may put there only what is safe to lose. A changed meaning goes to `devices/v2/`.
- **An unknown version.** If the first element is a uint other than `1`, the engine reports that an upgrade is needed, never writes the object, and goes on with the devices it already knows. A device that hasn't added its own id to the directory before then writes no status and uploads nothing until it is upgraded, and joining, rejoining and restoring refuse with the same report.
- **Junk.** A directory that fails any other check, including one that names another graph id, is read once more, as a status is, and is junk if it fails again. So a damaged download doesn't make an engine replace a good directory, which would drop its later elements.
- **Retirements** are not recorded in it. Only the status says that a device is retired.

Who writes it, and when:

- It must list every device that writes. It also lists every device id that ever announced operations, retired or not, and no program removes one. A new device finds the history of retired devices only through it, and compaction finds the devices to compact in it.
- A device writes its id into the directory when it joins, before its first status. Readers rely only on heads, so segments without a status are simply not read yet. A new device writes its status before its first segment, as policy (see Discovery and upload), while restores and unions upload operations first and write the status for them afterwards.
- An engine that has reason to distrust or complete the directory lists `devices/v1/` and adds every id it finds that is missing. A joining device, a rebuild from the remote, a restore and the occasional format check always do this. So does an engine that finds the directory missing or junk, except while `sync_state.first_sync_pending` is set (then it runs the first-sync gate instead, see Encryption). [AGENT CHOICE: first-sync-pending] The listing costs one request per 1,000 ids. The directory's own name in the listing is not a device id.
- An engine also adds any id that its own `device` table knows and the directory lacks. It adds its own id, if it is missing, before its next status write. Copying back a backup that is older than a join is the usual cause.
- A device without the graph's key writes neither the directory nor a status. While `first_sync_pending` is set, an engine runs only the first-sync gate and never repairs an existing directory or writes a status (see Encryption). [AGENT CHOICE: first-sync-pending]

Every directory write is conditional, so when two devices add ids at once, the loser reads the directory again and adds its id to the new version (see Object storage: Conditional writes).

Statuses that went back (a head that fell, or a retirement undone) cannot be repaired from the directory. `ge sync restore` repairs them. It counts a status as lost when it is missing, and also when it is behind what the restorer knows.

## Statuses that restores and unions write

Rebuilding and recovery gives the steps of a restore and of a union. This section says what their statuses contain. In every case, operations are uploaded before the head is written.

**A restore:**

- **Lost statuses.** It writes every status that was lost, from its local `device` table, with the name and any retirement. The head is the last seq of that device that the restorer and the bucket hold together without a gap. An export counts too (see Rebuilding and recovery).
- **Retirements.** It sets the retirements again that its `device` table records and a status no longer shows.
- **Heads that are too low.** It may raise any device's head to the point above, retired devices included (their statuses stay retired), and it never lowers one. A foreign operation in a log or [export](rebuilding-and-recovery.md#log-exports) needn't have been announced. Shared history can be there before its first upload. Without raising, when a restore that was behind wrote a low head, the operations above it would stay unannounced for good, although some devices had applied them.
- **Program text.** Every status that it writes for another device has the program text (element 6) "restored by <restorer's name> on <date>", until a live device's next write replaces it. The text is for display only. The device may be gone without having been retired, and then the status would look like any live one. At the end, `ge sync restore` lists these statuses, each with the command to retire it. A restore never writes a device as retired just because it might be gone: a live device that found itself retired would stop syncing.
- **Unknown ids.** An id that its `device` table does not know, from the bucket or from an export, gets a live status, with the head that every restored status gets. A live device that found itself retired would stop syncing. In return, an id that was retired looks live until the user retires it again.

**A union:**

- **Own id known.** If the target knows the merging device's own id, the device takes a new one, and the old id is one of the other ids below (see Rebuilding and recovery: Merging graphs).
- **Other ids without a status in the target.** It writes the directory entry and a retired status, with the [head that a restore would write](rebuilding-and-recovery.md#restoring-a-remote). [AGENT CHOICE: one-head-rule] When no status exists yet in the target, a racing union and restore both try to create it, so the first conditional write sets whether the new status starts live or retired (see [concurrent merges and foreign status creation](../storage-sync-verification.md#concurrent-merges-and-foreign-status-creation)). If a racing union creates a retired status for a device whose own merge already committed locally, that device stops with its merge unfinished (see Rebuilding and recovery: Resuming uploads of history).
- **Other ids with a status in the target,** live or retired. It leaves the status as it is, but raises its head to that point if it is lower. [AGENT CHOICE: one-head-rule] Operations that an interrupted upload left above the head count too. So a union never retires a live device. The target may share history with the source, so an id may be live there.

Switching a local graph to synced uploads the operations of other device ids in its log with statuses, as a union into an empty remote does.

A restore or union that finds two different operations under one `(device, seq)` refuses before it uploads or writes anything (see Rebuilding and recovery).

**Fields.** When a program creates a status for another id:

- The name, the version vector and any retirement come from the id's `device` row. Without a row, or where a value is missing, the name and the vector are empty. [AGENT CHOICE: restored-status-content] An empty vector holds back trimming until the device writes its status or is retired.
- A union writes the retirement in the row, or else one of now by the merging device. [AGENT CHOICE: restored-status-content]
- The program text of a union is "merged by <merging device's name> on <date>". [AGENT CHOICE: restored-status-content]

Two further rules:

- A restore or union's statuses take part in discovery, compaction, snapshots and the conditions for trimming like any others.
- **A head can stand inside a merged segment,** for example after an old status was copied back, at a conflict, or after a late write. Readers never fetch a segment that ends above the head. [AGENT CHOICE: one-head-rule] Devices that lack its operations wait and [report them as missing](discovery-and-upload.md#missing-operations), until the device itself or a restore raises the head.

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

**The `device` table.** The engine keeps what the bucket says about each device, its own included, in the local `device` table, and updates it at every discovery from the statuses it reads. Clients read names, heads, version vectors and retirements there. They write only the column that asks for a retirement. `ge` never works out other devices' names itself. (The schema is under Local database, and the device list under Commands and configuration.)

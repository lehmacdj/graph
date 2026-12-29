# Devices and the directory

Each device id has one small object in the bucket, its **status**. The status says how many positions of the device's log are announced, which changes the device holds, its name, and whether it is retired. A **directory** lists the device ids. Both are encrypted (see Encryption), and both may be overwritten in place, because they are the protocol's own bookkeeping and hold none of the graph's content.

Neither is needed to have the graph: every change is in a segment, and a complete listing finds every segment. They make new changes quick to find, and losses visible.

## The status object

A status is an envelope of kind 5 at `devices/v1/<device hex>` **(permanent)**. Its plaintext is a deterministically encoded CBOR array. Elements 0 to 7, with their meanings, are **(permanent)**:

| Index | Field | Type |
|---|---|---|
| 0 | status format version, `1` | uint |
| 1 | graph id | bytes(16) |
| 2 | device | bytes(16) |
| 3 | count: the position up to which this device's log is announced | uint |
| 4 | last ids: change ids, ascending bytewise, no duplicates | array of bytes(16) |
| 5 | name | text |
| 6 | program: the program and system that wrote it, for display only (for example `graph-syncd 0.4, macOS 27.1`) | text |
| 7 | retired: `null`, or `[wall ms (int), by (bytes16)]`, when it was retired and by which device | array or null |

A reader ignores the elements after those it knows, so a later version may append information that a reader can ignore. If the meaning of an existing element changes, that is a new status format version under a new directory (`devices/v2/`), which version-1 readers never read. If element 0 is a uint other than `1`, the engine reports that an upgrade is needed and doesn't write that object (see Object storage: How readers check a segment). If it isn't a uint, the status is junk.

**Elements that a program doesn't know.** A program that retires another device changes only element 7, and keeps the trailing elements it doesn't know **(permanent)**. A device writes its own status whole, with only the elements its program knows. So after a downgrade a trailing element disappears. A later version may use one only for what may disappear.

- **Count.** Every segment of the log that ends at or below the count is in the bucket. The count can fall, when an older bucket is copied back or another database with the same id writes. Readers then read the log again (see Discovery and upload: Discovery).
- **Last ids.** They let every reader notice a loss. Following the previous ids from them leads to every change that the device holds and that is in the bucket, whoever wrote it. So they are the ids of the changes that the device holds, that aren't marked `not_sent`, and that no other such change names as its previous one. [AGENT CHOICE: details-of-hash-names] The changes that this very write announces count as sent. A change that the device holds and hasn't sent is never among them, since others would report a loss that isn't one. The writer keeps every id that it doesn't hold from the status that this write replaces, which is the one that the write is conditional on. So a known loss isn't forgotten. The previous id of a change that is invalid or waits for an update isn't used, so the list can hold more ids than it needs, which is harmless. A writer names at most 50,000 ids, so that the status stays below 1 MiB. It prefers those that the device doesn't hold. Which of the others it leaves out doesn't matter. The list is sorted all the same. Leaving some out can hide a loss from others, but never reports a false one. So readers take the list only as a hint about losses, never as proof that a device holds a change or that nothing is missing **(permanent)**. [AGENT CHOICE: status-id-limit] There is about one id for each database that ever wrote. A change that is held back alone isn't among them, but a later change can name it as its previous one. Other devices then report it as missing or not sent yet. [AGENT CHOICE: held-back-changes] A later version can list such changes in a trailing element, which version-1 readers ignore.
- **Last synced** is not a field. It is the status object's `LastModified`.

**Checks.** A reader uses a status only if all of these hold. They concern elements 0 to 7. These checks are **(permanent)**. Later elements have to pass only the checks that every CBOR object must pass, such as the depth limit of 16, and a later version must stay within those. **(permanent)** A program that adds an element to a status or to the directory keeps it small, at most 64 KiB, and puts anything larger elsewhere in the bucket. Older programs keep what they don't know, so a large element could leave no room for a retirement or for another device (`object-too-large`), and trying again wouldn't help. [AGENT CHOICE: room-for-later-writers]

- the envelope opens as kind 5;
- the plaintext is in the encoding of Operations (Encoding and Decoding), with nothing after the array, and has at least the eight elements above, each of its type; [AGENT CHOICE: validity-details]
- a retirement has exactly its two elements; [AGENT CHOICE: validity-details]
- element 1 is the bucket's graph id, and element 2 is the device its name gives;
- every other integer is below 2^63, and the wall time of a retirement, which is signed, is at least -2^63;
- the last ids are sorted, have no duplicates and are 16 bytes each, however many there are;
- the texts contain no U+0000.

A status that fails is read once more, since the download may have been damaged. If it fails again, it is junk. The engine adds an `invalid device status` notice and treats the device as having no status. The last ids that it named before go on counting, since they only show losses. The notice goes when the status opens again. The complete listing still finds its log.

## Who writes a status

A status is written only in two ways, and always with a conditional write (see Object storage: Conditional writes) **(permanent)**:

- **The device itself** writes its own (see Discovery and upload: Writing the status).
- **A device that retires another** writes that device's status once more, with element 7 set (see Retiring, pausing and rejoining).

Once a device has read its own status as retired, it never writes a live status under that id again.

**Readers believe the bucket about other devices.** They keep no record that overrides a status they can read. A device may see an id that it had seen retired shown as live again. It then adds a `retirement lost` notice, which says that the user can retire it again. If a device's own retired status disappears [before it has read it](../storage-sync-verification.md#recreating-a-missing-status), the device goes on as a live one. Retiring doesn't take away a device's access. A device given away with its key and credential could go on downloading and uploading edits, so erase it or [revoke its bucket credential](encryption.md#a-lost-or-stolen-device) first.

A lost status needs no repair by others. A device that still syncs writes its own again: a discovery that finds it missing or junk makes a status write due at once.

## The directory

The **directory** is an envelope of kind 6 at `devices/v1/directory` **(permanent)**. It lists device ids, and discovery reads it to find devices without listing. Its plaintext is a deterministically encoded CBOR array **(permanent)**:

```
[ 1 (format version), graph id (bytes16), [ device id (bytes16) ... ] ]
```

The device ids are ascending by their bytes, without duplicates. An empty list is valid, though no program writes one.

- **Later elements.** A reader ignores the elements after those it knows, and every program that rewrites the directory keeps them **(permanent)**. A rebuilt directory loses them, so a later version may put there only what is safe to lose. A changed meaning goes to `devices/v2/`.
- **An unknown version.** If the first element is a uint other than `1`, the engine reports that an upgrade is needed, never writes the object, and goes on with the devices it already knows. A device that hasn't added its own id to the directory before then writes no status and uploads nothing until it is upgraded, and joining and rejoining refuse with the same report.
- **Checks.** The envelope opens as kind 6. The plaintext is in the encoding of Operations (Encoding and Decoding), with nothing after the array, and has at least the three elements above, each of its type. It names the bucket's graph id. The device ids are 16 bytes each, sorted and without duplicates. Later elements have to pass only the checks that every CBOR object must pass. [AGENT CHOICE: validity-details] This whole point is **(permanent)**.
- **Junk.** A directory that fails one of these checks is read once more, as a status is, and is junk if it fails again. So a damaged download doesn't make an engine replace a good directory, which would drop its later elements.
- **Another key.** If the header names another key than the graph's, the engine doesn't replace the directory. It stops with `wrong-graph-key`, and names both key ids. One graph never has two keys unless something went wrong, and the directory is the evidence. The text says that the user can merge into the graph that is there if they have its key, and otherwise delete the object, if nothing in the bucket is needed. [AGENT CHOICE: directory-of-another-key]
- **Retirements** are not recorded in it. Only the status says that a device is retired.

Who writes it, and when:

- It must list every device id that has a status, retired or not, and no program removes one: other devices would add it back.
- A device writes its id into the directory when it joins, before its first status. It adds its own id, if it is missing, before any other status write.
- The complete listing lists `devices/v1/` and adds every id it finds that is missing. So does an engine that finds the directory missing or junk, except while `sync_state.first_sync_pending` is set (then it makes the first-sync check instead, see Encryption). [AGENT CHOICE: first-sync-pending] The listing costs one request per 1,000 ids. The directory's own name in the listing is not a device id. Any other name that isn't 32 lowercase hex digits is skipped, never fetched, and reported once.
- A device without the graph's key writes neither the directory nor a status.

Every directory write is conditional, so when two devices add ids at once, the loser reads the directory again and adds its id to the new version (see Object storage: Conditional writes).

## Device names

A device's name is element 5 of its status. It is not stored in changes, so a renamed device shows its new name on every version it ever wrote. The program that runs the engine supplies the name:

- **macOS:** the hostname, not the computer name. The engine checks it when it starts and at each discovery, so a rename is announced soon. All programs on a Mac share the database and its device id, so they share the name. If two databases share a device id, the name is that of the last one to write the status.
- **iOS and iPadOS:** the user-assigned device name, if Apple grants the app the entitlement `com.apple.developer.device-information.user-assigned-device-name`. Otherwise the user sets a name on the sync page, which defaults to the model (`UIDevice.current.model`: "iPhone" or "iPad"). It is kept in the app's defaults, one per device and not per graph. If the entitlement is granted, the field stays as an override.

Before a program writes a name into a status, it removes every U+0000 and cuts the name to at most 255 bytes of UTF-8, after a whole character as a reader sees it (an extended grapheme cluster of Unicode), so that an emoji isn't split. Otherwise every reader could call the status junk. [AGENT CHOICE: device-name-length]

**Labels.** The **short id** of a device is the first six hex digits of its device id.

- Names are shown trimmed, and an empty name shows as the short id.
- A device is labelled `<name>` when no other device in the local `device` table has the same name, retired devices included. Names are compared trimmed and in NFC, so two that look the same count as the same. Otherwise it is labelled `<name> (<short id>)`.
- A device with no `device` row, because no status has been read, is labelled by its short id alone. A row stays when the status is gone, so the name stays known there.
- `ge` labels its own device with its name followed by `(this device)`. If the own device has no row, it may call it "this device".
- A data version is labelled with its device's label and the time it was written (see Data conflicts in use).

**The `device` table.** The engine keeps what the bucket says about each device, its own included, in the local `device` table, and updates it at every discovery from the statuses it reads. Clients read names, counts and retirements there. They write only the column that asks for a retirement. `ge` never works out other devices' names itself. (The schema is under Local database, and the device list under Commands and configuration.)

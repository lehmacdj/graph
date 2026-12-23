# Copies and device identity

A graph directory can be copied like any other: by hand, by Time Machine, by a disk that goes back to an earlier state, or by cloning a virtual machine. The copy and the original then share a device id, and both may go on.

**That is harmless, and nothing needs to notice it.** Two databases that write different changes give them different ids. A removal names what its writer saw, so it can't hit a change of the other database. Both may write to one log in the bucket, since a status write is refused if the other one wrote in between, and each then sends again at the next free positions (see Discovery and upload: Upload). Both read the log, so each gets the other's changes. Both may send the same unsent changes, and every reader takes them once.

- **A disk that goes back** loses what was written since. The device gets back what the bucket holds, its own changes included, like any other device's.
- **In the device list,** the two show as one device, with the name of the last one to write. Retiring it retires both. To tell them apart, the user runs `ge sync rejoin <dir>` in one of them, which gives it a new device id (see Retiring, pausing and rejoining). No database takes a new id because it is a copy. [AGENT CHOICE: copies-keep-their-id]
- **A copy of a local graph** is a second local graph with the same graph id. Once one of them is synced, `ge sync add` refuses the other and names `ge sync join --merge`, which brings the edits of both together (see Commands and configuration). [OPEN: add-for-existing-graph] Each gets a device id of its own when it is added or merged, so they show as two devices. [AGENT CHOICE: new-id-when-added]
- **One engine at a time** still holds for one directory, since the engine lock is a file in it (see Processes on one device).

**What it relies on.** Two different changes must not get equal ids. The previous id, the clock and 8 random bytes make that sure for copies, for restored disks and for clocks that were set back. A virtual machine that is resumed twice from one saved state could draw the same random bytes twice. Both must then also make the same edit at the same clock, and the two edits count as one.

## Settled, but still linked from the verification tracker

Changes are named by a hash of their content, so none of these has a rule.

### Copies of a local graph

### Copy marker

### Taking a new identity

### Changes that wait under an earlier id

### The own-remote check

### Two histories in the bucket

### When the bucket holds a different change

### When the remote lacks own operations

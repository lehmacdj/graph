# Compaction and snapshots

Compaction would merge small segments, so that devices list and fetch fewer objects. A snapshot would let a device start from a state instead of reading the whole log.

- **Version 1 merges no segments.** For a simulated year of 124,000 changes in 72,926 uploads, a joining device needs about 17 minutes of requests with 6 at once and 7 minutes with 16, at an assumed 85 ms for each and without the transfer.
- **Version 1 has no snapshots.** A joining device reads every segment. Applying that year of changes took 69 to 110 seconds on an M1 Max with one segment for each change, and 13 seconds with large segments. An iPhone wasn't measured: if it needs more than about a minute for this alone, the question goes back to the owner.
- **Version 1 deletes nothing in the bucket.** So a loss can only come from outside, and one repair on each device and backup is enough.

## What the format keeps open

A version-1 program never needs anything from `merged/` or `snapshots/` to be complete **(permanent)**, since the programs in use go on ignoring both:

- **`merged/`.** Version 1 ignores the directory and reads every segment under `ops/v1/` itself. So a fault in a program that merges can't hide an edit from a version-1 device, and can be corrected later. [AGENT CHOICE: rollout]
- **`snapshots/`.** Version-1 programs ignore this directory too. Envelope kind 7 is reserved for a snapshot (see Encryption: Object kinds).
- **A segment that holds the changes of others.** Version-1 readers read a segment under `ops/v1/` that holds the changes of other segments like any other, skip the changes that they have, and list again when a listed segment is gone.

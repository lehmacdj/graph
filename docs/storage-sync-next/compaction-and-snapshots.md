# Compaction and snapshots

Compaction would merge small segments, so that devices list and fetch fewer objects. A snapshot would let a device start from a state instead of reading the whole log.

- **Version 1 merges no segments.** A later version adds merging.
- **Version 1 has no snapshots.** A joining device reads every segment.
- **Version 1 deletes nothing in the bucket.** So a loss can only come from outside, and one repair on each device and backup is enough. A later program that deletes merged segments gives this up: one round then isn't always enough.

## What the format keeps open

A later program can add both without a new format version, in directories that version-1 programs ignore:

- **Merged segments under `merged/`** hold the changes of many small ones, which stay where they are. A program that knows them joins fast. Version 1 ignores the directory and reads every segment under `ops/v1/` itself. So a fault in a program that merges can't hide an edit from a version-1 device, and can be corrected later. What they look like, and what their readers rely on, isn't fixed.
- A **snapshot** is a cache, whose format version 1 doesn't fix. It would live under `snapshots/v1/`, which version-1 programs ignore, with envelope kind 7. The device that starts from one must still fetch the whole log afterwards, since every device keeps the full history.
- **Replacing small segments.** A later program can also write an ordinary segment under `ops/v1/` that holds the changes of several small ones, and delete those. Version-1 readers read it like any other, skip the changes that they have, and list again when a listed segment is gone. This needs more rules: comparing the ids of the changes in the new segment with those of the old ones before anything is deleted, never merging a segment that can't be read whole or holds a change without an id, listing again just before each delete, writing the new segment into the same log with an end that isn't below the end of the last one that it replaces, since a reader lists only what ends above its `read_to`, waiting before the delete until every listing has ended that began before the new segment was there, and a fixed order that decides which of two equal segments stays. The wait is needed because a listing comes in pages: the new segment can appear under a name that a listing has already passed, and an old one can go before the listing comes to it. No listed segment is gone then, and the reader takes itself for complete without those changes until its next complete listing. Since no reader uses a listing that took more than an hour (see Discovery and upload), it is enough to delete an old segment only when the new one has been there for clearly longer, such as a day.

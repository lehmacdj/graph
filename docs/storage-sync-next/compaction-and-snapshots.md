# Compaction and snapshots

Compaction would merge small segments, so that devices list and fetch fewer objects. A snapshot would let a device start from a state instead of reading the whole log.

- **Version 1 merges no segments.** A later version adds merging.
- **Version 1 has no snapshots.** A joining device reads every segment.
- **Version 1 deletes nothing in the bucket.** So a loss can only come from outside, and one repair on each device and backup is enough. A later program that deletes merged segments gives this up: one round then isn't always enough.

## What the format keeps open

A later program can add both without a new format version:

- A **merged segment** is an ordinary segment that lists the segments whose changes it holds, in element 5 of its frame **(permanent)** (see Object storage: Segments). A version-1 reader that has read it counts those as read, and doesn't fetch them. The complete listing takes the longest ranges first, so it meets merged segments before the small ones.
- A merged segment holds every change of the segments that it lists, once each. Its range covers theirs. A program doesn't merge a segment that it can't read whole, or that holds a change without an id. Every version-1 reader trusts the list, so a merged segment that lacks a change would hide it for good. Before a program uploads one, it therefore opens what it sealed and compares the ids of the changes in it with those of the listed segments. A list takes room in the segment, 36 bytes for one listed segment, so a change near the largest size may not fit beside it (see Operations: Limits). The program leaves the segment of such a change alone. One segment lists at most 100,000 others, since readers of version 1 hold the list in memory, also on a phone. They don't enforce that. [AGENT CHOICE: room-for-later-writers]
- A **snapshot** is a cache, whose format version 1 doesn't fix. It would live under `snapshots/v1/`, which version-1 programs ignore, with envelope kind 7. The device that starts from one must still fetch the whole log afterwards, since every device keeps the full history.
- **Deleting merged segments** needs more rules: listing again just before each delete, and a fixed order that decides which of two equal segments stays. Version-1 readers already list again when a listed segment is gone.

# Open questions

A new entry is a heading `### its-name` (one word, the same as in its markers) with the bullets `- **Question:**`, `- **The text assumes:**` and `- **Details:**`, which links to the section with the analysis. It goes under one of these headings (`##`), by what a wrong answer would cost later:

- **Before real data syncs:** no format change, but devices could disagree, or data could be lost.
- **Before the owner's graph is migrated:** the migration writes the answer into history.
- **Can change at any time:** for the owner only where it changes what they see or a decision of theirs, or where they want to think about it. Agents may decide [the rest](../CLAUDE.md#choices-agents-may-make).

## Before real data syncs

### object-name-in-associated-data

- **Question:** Should each chunk also authenticate the name of its object, relative to the graph's folder in the bucket, such as `blobs/v1/<tag>`? Without it, a file that somebody with the bucket's credential swapped for another is noticed only after it was downloaded completely, and a program can't trust a part of a large file, which playing a long video would need. It is a safeguard, not the repair of a hole. Recommended: yes. It costs no space, but then an object can't be copied to another name without sealing it again. Later it needs a new version of the envelope, and buckets that were filled before the change must be started again.
- **The text assumes:** no.
- **Details:** [Encryption: Envelope](encryption.md#envelope).

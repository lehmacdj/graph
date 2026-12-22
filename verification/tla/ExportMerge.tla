-------------------------- MODULE ExportMerge --------------------------
EXTENDS Naturals

\* Finishing a merge through an export, on a device that was retired
\* during it (rebuilding-and-recovery.md, Resuming uploads of history).
\* The old directory's own id A is retired in the target at head 1. Its
\* log holds A:1 to A:n, each with a blob, and its uploaded_seq is 0,
\* since the local step reset it. The user exports the log, restores it
\* into a new directory with a new id, merges that into the target, and
\* removes the old directory. Programs go on writing in the old one.
CONSTANTS
  Cap,    \* "uploaded" ends the own id's rows at uploaded_seq, as an
          \* export of a synced graph does. "log" writes them all.
  Blobs,  \* TRUE if the new directory also gets the old one's blobs
  Guard   \* TRUE if the old directory is removed only when the target
          \* has all that it holds, and nothing can write in between

VARIABLES n, exported, new, blobs, head, stored, step
vars == <<n, exported, new, blobs, head, stored, step>>
Last == 3

Init ==
  /\ n = 2 /\ exported = 0 /\ new = 0 /\ blobs = {}
  /\ head = 1 /\ stored = {1} /\ step = "export"

Write ==
  /\ step # "removed" /\ n < Last /\ n' = n + 1
  /\ UNCHANGED <<exported, new, blobs, head, stored, step>>

Export ==
  /\ step = "export" /\ exported' = IF Cap = "log" THEN n ELSE 0
  /\ step' = "restore" /\ UNCHANGED <<n, new, blobs, head, stored>>

Restore ==
  /\ step = "restore" /\ new' = exported /\ step' = "merge"
  /\ blobs' = IF Blobs THEN 1..n ELSE {}
  /\ UNCHANGED <<n, exported, head, stored>>

\* A blob that the uploader lacks doesn't hold back its segment.
Merge ==
  /\ step = "merge" /\ step' = "merged"
  /\ stored' = stored \cup (blobs \cap 1..new)
  /\ head' = IF new > head THEN new ELSE head
  /\ UNCHANGED <<n, exported, new, blobs>>

Done == head >= n /\ 1..n \subseteq stored
Remove ==
  /\ step = "merged" /\ (Guard => Done) /\ step' = "removed"
  /\ UNCHANGED <<n, exported, new, blobs, head, stored>>

\* The user can start again with a newer export.
Again ==
  /\ step = "merged" /\ Guard /\ ~Done /\ step' = "export"
  /\ UNCHANGED <<n, exported, new, blobs, head, stored>>

Next == Write \/ Export \/ Restore \/ Merge \/ Remove \/ Again
Spec == Init /\ [][Next]_vars /\ WF_vars(Next)

Edits == step = "removed" => head >= n
Data == step = "removed" => 1..n \subseteq stored
Finishes == <>(step = "removed")
========================================================================

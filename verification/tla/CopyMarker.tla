---------------------------- MODULE CopyMarker ----------------------------
CONSTANT Policy
VARIABLES original, backup, copy, seen, killed

\* A:41 is a durable pending add. A starts at head 40. A backup taken
\* before acknowledgement has uploaded_seq 40 even if the PUT succeeded.
\* The clone B is detected before it writes. It has no edits of its own.
Initial(stage) ==
  /\ original = stage
  /\ backup = FALSE
  /\ copy = "closed"
  /\ seen = {}
  /\ killed = {}

OriginalStep ==
  /\ original # "recorded"
  /\ original' = CASE original = "pending" -> "uploaded"
                   [] original = "uploaded" -> "announced"
                   [] original = "announced" -> "recorded"
  /\ UNCHANGED <<backup, copy, seen, killed>>

Backup ==
  /\ ~backup
  /\ original # "recorded"
  /\ backup' = TRUE
  /\ UNCHANGED <<original, copy, seen, killed>>

\* Give the proposed check a perfectly fresh read, atomic with renumbering.
\* "hold" waits for the old operation to appear, possibly forever.
OpenCopy ==
  /\ backup
  /\ copy = "closed"
  /\ Policy # "hold" \/ original # "pending"
  /\ copy' = IF Policy = "marker" \/ original = "pending"
             THEN "renumbered" ELSE "shared"
  /\ UNCHANGED <<original, backup, seen, killed>>

PublishCopy ==
  /\ copy = "renumbered"
  \* For "check" restrict the search to executions where a second
  \* observation at publication would still see no original segment.
  /\ Policy # "check" \/ original = "pending"
  /\ copy' = "announced"
  /\ UNCHANGED <<original, backup, seen, killed>>

\* A reader sees announcements independently. It deletes the only
\* observed tag once. A second tag can only come from the same edit.
Announced ==
  (IF original \in {"announced", "recorded"} THEN {"A:41"} ELSE {})
  \cup (IF copy = "announced" THEN {"B:1"} ELSE {})

Discover ==
  /\ \E tag \in Announced \ seen : seen' = seen \cup {tag}
  /\ UNCHANGED <<original, backup, copy, killed>>

Remove ==
  /\ seen = {"A:41"}
  /\ killed = {}
  /\ killed' = seen
  /\ UNCHANGED <<original, backup, copy, seen>>

Next == OriginalStep \/ Backup \/ OpenCopy \/ PublishCopy \/ Discover \/ Remove

\* Snapshot the backup after the announcement but before A recorded it.
Init == Initial("pending")
LostResponseInit == Initial("announced")

NoResurrection == killed # {} => seen \subseteq killed
=============================================================================

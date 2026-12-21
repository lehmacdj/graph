-------------------------- MODULE ExportOrigin --------------------------
EXTENDS Naturals

\* One durable add of an edge on A. Common earlier history under
\* other ids supplies its nodes. The only tags for the edge are A:1
\* and R:1. The export files, segments and applied changes agree at
\* every common id. Directory entries and keys are already correct.
CONSTANTS Source, Rule
Moved == Source \in {"local", "updated", "staged", "fresh", "lostReply"}
Separate == Source = "independent"
Shared == Source = "shared"

\* "a" and "r" are the current heads. staged says the remote has
\* segment A:1. prior remembers announcement of A:1 before restore.
\* files is a set of operation ids in the export directory.
VARIABLES phase, a, r, staged, prior, files, killed
vars == <<phase, a, r, staged, prior, files, killed>>

Init ==
  /\ phase = "local" /\ files = {} /\ killed = {}
  /\ a = 0 /\ r = 0 /\ staged = FALSE /\ prior = FALSE

\* Local exports include every operation. Then the initial directory
\* create succeeds, the gate clears and the own status starts at 0.
\* In the shared case R made a copy while local, kept A:1 unchanged
\* and is now switching. A:1 is a foreign op in R's complete log.
Switch ==
  /\ phase = "local"
  /\ files' = IF Moved /\ Source # "fresh" THEN {"A1"} ELSE {}
  /\ phase' = IF Moved THEN "export" ELSE "synced"
  /\ UNCHANGED <<a, r, staged, prior, killed>>

\* Exporting while A is synced normally omits its unannounced
\* operation. An update doesn't remove an older file for A:1.
SaveOwn ==
  /\ phase = "export"
  /\ files' = IF Rule = "uncapped" \/ a = 1 THEN files \cup {"A1"}
              ELSE files
  /\ phase' = "synced"
  /\ UNCHANGED <<a, r, staged, prior, killed>>

\* A move to a different volume triggers the marker even though
\* the old database is gone. Assume the marker runs before any
\* own-remote check. In "staged" A uploaded its segment without
\* announcing it before the move.
Move ==
  /\ (phase = "synced" /\ Moved /\ Source # "lostReply") \/
     phase = "moved"
  /\ staged' = (staged \/ Source = "staged")
  /\ phase' = IF Rule = "preserve" THEN "handoff" ELSE "add"
  /\ UNCHANGED <<a, r, prior, files, killed>>

\* Control only. A is gone for good, no other copy can disagree and
\* R was authorized to finish the inherited prefix under A's tags.
Preserve ==
  /\ phase = "handoff"
  /\ staged' = TRUE /\ a' = 1 /\ prior' = TRUE
  /\ phase' = "remove"
  /\ UNCHANGED <<r, files, killed>>

\* R joins at A:0 and adds the very same edge independently. R does
\* not see A:1. In the move case R:1 is instead the renumbered A:1.
Add ==
  /\ (phase = "synced" /\ Separate) \/ phase = "add"
  /\ r' = 1 /\ phase' = "remove"
  /\ UNCHANGED <<a, staged, prior, files, killed>>

Remove ==
  /\ phase = "remove"
  /\ killed' = IF r = 1 THEN {"R1"} ELSE {"A1"}
  /\ r' = r + 1
  /\ phase' = IF Separate THEN "announce"
              ELSE IF Source \in {"fresh", "updated"} THEN "update"
              ELSE "compare"
  /\ UNCHANGED <<a, staged, prior, files>>

\* R writes its announced operations. Larger blocks replace only
\* covered files for the same device, never old A files with R files.
Update ==
  /\ phase = "update"
  /\ files' = files \cup (IF r = 2 THEN {"R1", "R2"} ELSE {"R1", "A1"})
  /\ phase' = "compare"
  /\ UNCHANGED <<a, r, staged, prior, killed>>

\* In the independent history, A announces and exports before R
\* learns of A:1. In "lostReply", A announces but a lost reply
\* leaves uploaded_seq at 0. The local export already holds A:1.
Announce ==
  /\ phase = "announce" \/
     (phase = "synced" /\ Source = "lostReply")
  /\ staged' = TRUE /\ a' = 1 /\ prior' = TRUE
  /\ files' = IF Separate THEN {"A1"} ELSE files
  /\ phase' = "rollback"
  /\ UNCHANGED <<r, killed>>

\* An old status replaces the status before R sees A:1.
Rollback ==
  /\ phase = "rollback"
  /\ a' = 0 /\ staged' \in BOOLEAN
  /\ phase' = IF Separate THEN "compare" ELSE "moved"
  /\ UNCHANGED <<r, prior, files, killed>>

\* The comparison always succeeds, even if A:1 is already present.
\* A's status is known and live. "proof" is an oracle, unavailable
\* from these files. "current" and "segment" test possible substitutes.
Compare ==
  /\ phase = "compare"
  /\ LET allow == CASE Rule = "proof" -> prior
                    [] Rule = "current" -> a = 1
                    [] Rule = "segment" -> staged
                    [] OTHER -> TRUE
     IN phase' = IF "A1" \in files /\ allow THEN "upload" ELSE "done"
  /\ UNCHANGED <<a, r, staged, prior, files, killed>>

Upload ==
  /\ phase = "upload"
  /\ staged' = TRUE /\ phase' = "raise"
  /\ UNCHANGED <<a, r, prior, files, killed>>

Raise ==
  /\ phase = "raise" /\ staged
  /\ a' = 1 /\ phase' = "done"
  /\ UNCHANGED <<r, staged, prior, files, killed>>

\* Test the claim for a fresh synced export, even without a move.
\* Export uses one read transaction while the background upload of
\* shared history has either not started or already announced A:1.
PublishShared ==
  /\ phase = "synced" /\ Shared /\ ~prior
  /\ staged' = TRUE /\ a' = 1 /\ prior' = TRUE
  /\ UNCHANGED <<phase, r, files, killed>>

ExportShared ==
  /\ phase = "synced" /\ Shared
  /\ Rule # "wait" \/ prior
  /\ files' = {"A1"} /\ phase' = "exported"
  /\ UNCHANGED <<a, r, staged, prior, killed>>

Next == Switch \/ SaveOwn \/ Move \/ Preserve \/ Add \/ Remove \/ Update \/
        Announce \/ Rollback \/ Compare \/ Upload \/ Raise \/
        PublishShared \/ ExportShared
Spec == Init /\ [][Next]_vars /\ WF_vars(Next)

\* A fresh reader after restore applies both announced prefixes.
\* The independent A add is concurrent with R's removal and must
\* survive. A renumbered copy is the very edit that R removed.
Adds == (IF a = 1 THEN {"A1"} ELSE {}) \cup
        (IF r = 2 THEN {"R1"} ELSE {})
Live == Adds \ killed
NoReturn == (phase = "done" /\ Moved) => Live = {}
Recovered == (phase = "done" /\ Separate) => Live = {"A1"}
EarlierHead == (phase = "done" /\ prior) => a = 1
OnlyAnnounced == (phase \in {"compare", "exported"} /\ "A1" \in files)
                 => prior
Covered == a = 1 => staged
Finished == <> (phase = IF Shared THEN "exported" ELSE "done")
========================================================================

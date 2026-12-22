-------------------------- MODULE ForeignCreate --------------------------
EXTENDS Naturals

\* One target, different from both sources. B is a detected local
\* copy after A:1. A wrote A:2 later. Both commands can pass all
\* checks. A's id is initially unknown in the target. B is accepted
\* and its own id is fresh. Only A's history and status are shown.
\*
\* In "restore", replace A's command with a third device's restore
\* of A:1,2. A was known live there. A's status is missing in the
\* target. The restorer has no knowledge of a retirement.
CONSTANTS Kind, Rule
Merge == Kind = "merge"

\* a = the command with A:1,2. b = B's union with A:1.
\* bound means A has committed its local step, changing graphs.
\* prefix is the last seq readable in segments irrespective of head.
VARIABLES a, b, bound, entry, prefix, status, head, first
vars == <<a, b, bound, entry, prefix, status, head, first>>

Init ==
  /\ a = IF Merge THEN "check" ELSE "upload"
  /\ b = "upload" /\ bound = FALSE
  /\ entry = ~Merge /\ prefix = 0 /\ status = "none" /\ head = 0
  /\ first = "none"

\* A new merge refuses if the target already knows its own id.
\* B's preflight looks for B's id, so A's entry cannot exclude B.
Check ==
  /\ a = "check"
  /\ Rule # "bFirst" \/ b = "done"
  /\ a' = IF entry THEN "refused"
          ELSE IF Rule = "claim" THEN "register"
          ELSE "commit"
  /\ UNCHANGED <<b, bound, entry, prefix, status, head, first>>

\* The hypothetical claim must obtain the live status before the
\* local switch. A directory insertion alone does not reserve it.
ClaimEntry ==
  /\ a = "register"
  /\ a' = IF entry THEN "refused" ELSE "claim"
  /\ entry' = TRUE
  /\ UNCHANGED <<b, bound, prefix, status, head, first>>

Commit ==
  /\ a = "commit"
  /\ bound' = TRUE
  /\ a' = IF Rule = "early" THEN "early" ELSE "start"
  /\ UNCHANGED <<b, entry, prefix, status, head, first>>

\* After committing, A's engine runs its startup own-remote check
\* before any upload. Finding a retired status stops it before AUpload.
OwnCheck ==
  /\ a = "start"
  /\ a' = IF status = "retired" /\ Rule # "revive"
          THEN "stopped"
          ELSE "upload"
  /\ UNCHANGED <<b, bound, entry, prefix, status, head, first>>

\* Atomic If-None-Match: *. A failed claim refuses before switching.
\* The "early" control tries the same create right after switching.
TryZero ==
  /\ a \in {"claim", "early"}
  /\ entry' = TRUE
  /\ IF status = "none"
     THEN /\ status' = "live" /\ first' = "live"
          /\ a' = IF a = "claim" THEN "commit" ELSE "upload"
     ELSE /\ a' = IF a = "claim" THEN "refused" ELSE "stopped"
          /\ UNCHANGED <<status, first>>
  /\ UNCHANGED <<b, bound, prefix, head>>

\* B's first step includes its own local commit, its uploads and
\* announcement, and ensuring the directory entry for A. The two
\* uploaders always agree on A:1. No other interruption or loss.
BUpload ==
  /\ b = "upload"
  /\ Rule # "aFirst" \/ a = "done"
  /\ b' = "write" /\ entry' = TRUE
  /\ prefix' = IF prefix = 0 THEN 1 ELSE prefix
  /\ UNCHANGED <<a, bound, status, head, first>>

\* Linearize a successful conditional write or a no-op after
\* rereading. Where A has a status, a union leaves its state alone.
BWrite ==
  /\ b = "write"
  /\ b' = "done"
  /\ status' = IF status = "none" THEN "retired" ELSE status
  /\ first' = IF first = "none" THEN "retired" ELSE first
  /\ head' = IF head = 0 THEN 1 ELSE head
  /\ UNCHANGED <<a, bound, entry, prefix>>

AUpload ==
  /\ a = "upload"
  /\ a' = "write" /\ entry' = TRUE /\ prefix' = 2
  /\ UNCHANGED <<b, bound, status, head, first>>

\* A's directory entry is folded into this step too. The text writes it
\* after the upload.
\* A attempts to publish its own head. A refused create revealing
\* retirement stops the device, unlike a restore for a foreign id,
\* which may raise a retired head while preserving the retirement.
AWrite ==
  /\ a = "write"
  /\ IF Merge /\ status = "retired" /\ Rule # "revive"
     THEN /\ a' = "stopped" /\ UNCHANGED <<head, status, first>>
     ELSE /\ a' = "done" /\ head' = 2
          /\ status' = IF status = "none" \/ Rule = "revive"
                        THEN "live" ELSE status
          /\ first' = IF first = "none" THEN "live" ELSE first
  /\ UNCHANGED <<b, bound, entry, prefix>>

Next == Check \/ ClaimEntry \/ Commit \/ OwnCheck \/ TryZero \/ BUpload \/
        BWrite \/ AUpload \/ AWrite
Spec == Init /\ [][Next]_vars /\ WF_vars(Next)

Covered == status # "none" => entry /\ head <= prefix
Preserved == first # "none" => status = first
NoStop == bound => a # "stopped"
NoStranded == (bound /\ a = "stopped") => prefix = head
NoClaimBeforeCommit == (Merge /\ status = "live") => bound
Final == a \in {"done", "refused", "stopped"} /\ b = "done"
RestoresLive == Final => status = "live"
RestoresRetired == Final => status = "retired"
Settled == <> Final
Complete == <> (Final /\
                IF a = "refused" THEN ~bound /\ head = 1
                ELSE a = "done" /\ head = 2)
========================================================================

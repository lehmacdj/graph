-------------------------- MODULE LocalHandoff --------------------------
EXTENDS Naturals, FiniteSets

\* Local copy rollback -> switch or third-graph merge with delayed PUT.
\* Single fixed graph key v1, seq 1 of A. B's copy marker always fires on
\* open (keeping bVal under A, fresh id B). A's marker is retained on A
\* (power loss keeps inode; BackupRollback models an older-backup restore
\* onto A that also retains A's marker so A reuses A's id).
CONSTANTS Target, PowerLoss, DurableFence, BackupRollback, Policy
Readers == {"R1", "R2"}

VARIABLES firstTag, aVal, aDurable, rolledBack, bVal, dirExists, status,
          head, ver, oracleVal, segments, aPc, aEtag, aPutAfterRetire,
          bPc, bEtag, applied
vars == <<firstTag, aVal, aDurable, rolledBack, bVal, dirExists, status,
          head, ver, oracleVal, segments, aPc, aEtag, aPutAfterRetire,
          bPc, bEtag, applied>>

Init ==
  /\ firstTag \in {"x", "y"} /\ aVal = "x" /\ aDurable = FALSE
  /\ rolledBack = FALSE /\ bVal = "none" /\ dirExists = (Target = "third")
  /\ status = "none" /\ head = 0 /\ ver = 0 /\ oracleVal = "none"
  /\ segments = {} /\ aPc = "local" /\ aEtag = 0
  /\ aPutAfterRetire = FALSE /\ bPc = "unopened" /\ bEtag = 0
  /\ applied = [r \in Readers |-> "none"]

\* Assumed durable fence (modeled as preventing power-loss rollback of
\* flushed writes, without claiming hardware proof).
FenceA ==
  /\ aPc = "local" /\ ~aDurable /\ aDurable' = TRUE
  /\ UNCHANGED <<firstTag, aVal, rolledBack, bVal, dirExists, status,
                 head, ver, oracleVal, segments, aPc, aEtag,
                 aPutAfterRetire, bPc, bEtag, applied>>

\* File copy B taken while A is local. B's copy marker fires on open,
\* keeping bVal under A's id and giving B a fresh own id B.
CopyB ==
  /\ aPc = "local" /\ bVal = "none" /\ (~DurableFence \/ aDurable)
  /\ bVal' = aVal /\ bPc' = "detected"
  /\ UNCHANGED <<firstTag, aVal, aDurable, rolledBack, dirExists, status,
                 head, ver, oracleVal, segments, aPc, aEtag,
                 aPutAfterRetire, bEtag, applied>>

\* Power-loss rollback on A (A's marker retained) loses only unflushed
\* writes (~aDurable) and lets A reuse seq 1 for "y".
PowerLossA ==
  /\ PowerLoss /\ ~rolledBack /\ aPc = "local" /\ aVal = "x" /\ ~aDurable
  /\ aVal' = "y" /\ aDurable' = FALSE /\ rolledBack' = TRUE
  /\ UNCHANGED <<firstTag, bVal, dirExists, status, head, ver, oracleVal,
                 segments, aPc, aEtag, aPutAfterRetire, bPc, bEtag,
                 applied>>

\* Independent older-backup restore onto A with A's marker retained (e.g.
\* same machine and inode), bypassing DurableFence so A reuses A's id.
RestoreBackupA ==
  /\ BackupRollback /\ ~rolledBack /\ aPc = "local" /\ aVal = "x"
  /\ bVal # "none" /\ aVal' = "y" /\ aDurable' = FALSE /\ rolledBack' = TRUE
  /\ UNCHANGED <<firstTag, bVal, dirExists, status, head, ver, oracleVal,
                 segments, aPc, aEtag, aPutAfterRetire, bPc, bEtag,
                 applied>>

\* A starts ge sync add ("same") or join --merge ("third"), after flushing.
AStart ==
  /\ aPc = "local" /\ bVal # "none" /\ aDurable' = TRUE /\ dirExists' = TRUE
  /\ aPc' = IF Target = "same" THEN "need-status" ELSE "preflight"
  /\ UNCHANGED <<firstTag, aVal, rolledBack, bVal, status, head, ver,
                 oracleVal, segments, aEtag, aPutAfterRetire, bPc, bEtag,
                 applied>>

\* Third-graph merge preflight for A: refuse if target knows A or holds a
\* differing segment under A.
APreflight ==
  /\ Target = "third" /\ aPc = "preflight"
  /\ IF status # "none" \/ (\E s \in segments : s # aVal)
     THEN aPc' = "refused" /\ UNCHANGED aEtag
     ELSE aPc' = "uploading" /\ aEtag' = ver
  /\ UNCHANGED <<firstTag, aVal, aDurable, rolledBack, bVal, dirExists,
                 status, head, ver, oracleVal, segments, aPutAfterRetire,
                 bPc, bEtag, applied>>

\* On ge sync add, A creates live status at head 0 before uploading seq 1.
ACreateZero ==
  /\ Target = "same" /\ aPc = "need-status" /\ status = "none"
  /\ status' = "live" /\ ver' = ver + 1 /\ aEtag' = ver + 1
  /\ aPc' = "uploading"
  /\ UNCHANGED <<firstTag, aVal, aDurable, rolledBack, bVal, dirExists,
                 head, oracleVal, segments, aPutAfterRetire, bPc, bEtag,
                 applied>>

\* A executes its segment PUT to ops/v1/<A>/ before writing its status.
\* A retirement in devices/v1/<A> does not cancel an outstanding PUT.
AUpload ==
  /\ aPc = "uploading" /\ segments' = segments \cup {aVal}
  /\ aPutAfterRetire' = (aPutAfterRetire \/ status = "retired")
  /\ aPc' = "announcing"
  /\ UNCHANGED <<firstTag, aVal, aDurable, rolledBack, bVal, dirExists,
                 status, head, ver, oracleVal, aEtag, bPc, bEtag, applied>>

\* A attempts its conditional status write to announce head 1.
\* Under "digest", oracleVal is an oracle abstraction of the exact logical
\* value in status, with no hash implementation modeled.
AAnnounce ==
  /\ aPc = "announcing"
  /\ IF (Target = "same" /\ status = "live" /\ ver = aEtag) \/
        (Target = "third" /\ status = "none")
     THEN /\ status' = "live" /\ head' = 1 /\ ver' = ver + 1
          /\ aEtag' = ver + 1 /\ aPc' = "done"
          /\ oracleVal' = IF Policy = "digest" THEN aVal ELSE oracleVal
     ELSE /\ UNCHANGED <<status, head, ver, aEtag, oracleVal>>
          /\ aPc' = IF status = "retired" THEN "stopped"
                    ELSE IF \E s \in segments : s # aVal THEN "new-id"
                    ELSE "done"
  /\ UNCHANGED <<firstTag, aVal, aDurable, rolledBack, bVal, dirExists,
                 segments, aPutAfterRetire, bPc, bEtag, applied>>

\* B's merge preflight. On "same", isolate post-preflight conflict under
\* A's live status by requiring status = "live".
BPreflight ==
  /\ bPc = "detected" /\ dirExists /\ (Target = "same" => status = "live")
  /\ IF \E s \in segments : s # bVal
     THEN bPc' = "refused" /\ UNCHANGED bEtag
     ELSE IF Policy = "retire-first" /\ status = "live"
     THEN bPc' = "retiring" /\ bEtag' = ver
     ELSE bPc' = "uploading" /\ UNCHANGED bEtag
  /\ UNCHANGED <<firstTag, aVal, aDurable, rolledBack, bVal, dirExists,
                 status, head, ver, oracleVal, segments, aPc, aEtag,
                 aPutAfterRetire, applied>>

\* Alternative: retire A via If-Match before B uploads A's history.
BRetireA ==
  /\ Policy = "retire-first" /\ bPc = "retiring"
  /\ IF status = "retired"
     THEN bPc' = "uploading" /\ UNCHANGED <<status, ver, bEtag>>
     ELSE IF ver = bEtag
     THEN /\ status' = "retired" /\ ver' = ver + 1
          /\ bPc' = "uploading" /\ UNCHANGED bEtag
     ELSE bEtag' = ver /\ UNCHANGED <<status, ver, bPc>>
  /\ UNCHANGED <<firstTag, aVal, aDurable, rolledBack, bVal, dirExists,
                 head, oracleVal, segments, aPc, aEtag, aPutAfterRetire,
                 applied>>

\* B uploads its inherited seq-1 segment under A's prefix.
BUpload ==
  /\ bPc = "uploading"
  /\ segments' = segments \cup {bVal} /\ bPc' = "announcing"
  /\ UNCHANGED <<firstTag, aVal, aDurable, rolledBack, bVal, dirExists,
                 status, head, ver, oracleVal, aPc, aEtag,
                 aPutAfterRetire, bEtag, applied>>

\* D10 union status write: create retired at head 1 if absent, else keep
\* state (live or retired) and raise head to 1 if below 1.
BAnnounce ==
  /\ bPc = "announcing"
  /\ IF status = "none"
     THEN /\ status' = "retired" /\ head' = 1 /\ ver' = ver + 1
          /\ oracleVal' = IF Policy = "digest" THEN bVal ELSE oracleVal
     ELSE IF head = 0
     THEN /\ UNCHANGED status /\ head' = 1 /\ ver' = ver + 1
          /\ oracleVal' = IF Policy = "digest" THEN bVal ELSE oracleVal
     ELSE UNCHANGED <<status, head, ver, oracleVal>>
  /\ bPc' = "done"
  /\ UNCHANGED <<firstTag, aVal, aDurable, rolledBack, bVal, dirExists,
                 segments, aPc, aEtag, aPutAfterRetire, bEtag, applied>>

\* Readers deterministically pick the first eligible segment under the
\* single fixed ascending object name order (firstTag sorts first).
\* Oracle filtering never deletes a physically conflicting segment.
Eligible ==
  IF Policy = "digest" THEN {s \in segments : s = oracleVal} ELSE segments

First(S) ==
  IF firstTag \in S THEN firstTag ELSE IF "x" \in S THEN "x" ELSE "y"

Read(r) ==
  /\ applied[r] = "none" /\ head = 1 /\ Eligible # {}
  /\ applied' = [applied EXCEPT ![r] = First(Eligible)]
  /\ UNCHANGED <<firstTag, aVal, aDurable, rolledBack, bVal, dirExists,
                 status, head, ver, oracleVal, segments, aPc, aEtag,
                 aPutAfterRetire, bPc, bEtag>>

Next ==
  \/ FenceA \/ CopyB \/ PowerLossA \/ RestoreBackupA
  \/ AStart \/ APreflight \/ ACreateZero \/ AUpload \/ AAnnounce
  \/ BPreflight \/ BRetireA \/ BUpload \/ BAnnounce
  \/ \E r \in Readers : Read(r)

Spec == Init /\ [][Next]_vars

NoByteConflict == Cardinality(segments) <= 1
NoVisibleConflict == head = 1 => Cardinality(segments) <= 1
NoPostRetireConflict == ~(aPutAfterRetire /\ Cardinality(segments) > 1)
HeadCovered ==
  head = 1 =>
    (IF Policy = "digest" THEN oracleVal \in segments ELSE segments # {})
ReadersAgree ==
  \A r1, r2 \in Readers :
    applied[r1] # "none" /\ applied[r2] # "none" => applied[r1] = applied[r2]
LocalMatchesRemote ==
  bPc = "done" => \A r \in Readers : applied[r] \in {"none", bVal}
========================================================================

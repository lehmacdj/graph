-------------------------- MODULE SnapshotPhase --------------------------
EXTENDS Naturals

\* Restarting a snapshot rebuild, together with the check of the
\* device's own remote at every engine start. SnapshotRecovery has a
\* single fixed snapshot and no restart. test_snapshot_restart.py runs
\* the local transactions with no remote changes.
\*
\* R rebuilds from a snapshot. It wrote and announced R:1. Another
\* device A announced 1 and 2. A:2 waits in R's deferred table on a
\* full-log device. Its wait has ended by the time R picks a snapshot,
\* since a snapshot too far ahead of the clock would be refused.
\* Selecting a snapshot includes downloading and checking every part.
\*
\* Snapshots have a vector (A, R) at or below the heads.
\*   S0 (1, 0)  an older usable snapshot
\*   S1 (2, 1)  the newest at the start
\*   S2 (4, 0)  published later by a builder that applied A:3 and A:4
\*              but stopped before R:1 at a gap or for clock drift
\*
\* Mode      "transit" keeps no full log, "full" has an incomplete one
\* Own       "unrecorded" means the reply to the status write was lost,
\*           so uploaded = 0 and op still holds R:1. "dropped" means it
\*           was recorded and a transit device deleted the row.
\* Change    "newer" publishes S2 and "lower" loses S1. With either, the
\*           remote can also lose segments and R can restart once.
\*           "quiet" allows no fault, restart or new snapshot.
\* Check     "first" runs the own-remote check before the engine goes
\*           on with a rebuild, "wait" after maintenance clears. The
\*           text puts it before the first discovery and upload, and
\*           says a copy takes a new identity before it downloads
\*           anything. It doesn't name the rebuild, which downloads
\*           too. (The copy marker's check waits for maintenance.)
\* Fallback  catch-up may use a retained op row of another device
\*           (open question rebuild-retained-operations)
\* Rule      "text"   steps 1 to 5 of starting from a snapshot
\*           "phase"  restart at step 5 once step 4 has committed
\*           "retain" step 4 keeps covered deferred rows as history,
\*                    and own op rows above uploaded_seq
\*           "both"   phase and retain
\*           "hold"   both, and no own row leaves op until a check of
\*                    the remote after maintenance finds it there
\* All rules except "text" are candidates.
CONSTANTS Mode, Own, Change, Check, Fallback, Rule

FullLog == Mode = "full"
Durable == Rule \in {"phase", "both", "hold"}
Retain == Rule \in {"retain", "both", "hold"}
Hold == Rule = "hold"

VA(s) == CASE s = "S0" -> 1 [] s = "S1" -> 2 [] OTHER -> 4
VR(s) == IF s = "S1" THEN 1 ELSE 0
Max(x, y) == IF x >= y THEN x ELSE y

\* maint, resume, vvA, vvR, uploaded, opR1, opA2 and defA2 are durable.
\* peakA and peakR record the largest vector that step 4 or 5
\* committed, leaving out the vector that step 1 empties.
VARIABLES phase, maint, resume, chosen, vvA, vvR, peakA, peakR,
          uploaded, opR1, opA2, defA2, remR1, remA2, s1, s2, crashed
local == <<maint, resume, vvA, vvR, peakA, peakR,
           uploaded, opR1, opA2, defA2>>
remote == <<remR1, remA2, s1, s2>>
vars == <<phase, chosen, local, remote, crashed>>

Start == IF Check = "first" THEN "check" ELSE "resume"

Init ==
  /\ phase = Start /\ maint = TRUE /\ resume = "step1" /\ chosen = "S0"
  /\ vvA = 1 /\ vvR = 1 /\ peakA = 0 /\ peakR = 0
  /\ uploaded = (IF Own = "dropped" THEN 1 ELSE 0)
  /\ opR1 = (Own # "dropped" \/ FullLog)
  /\ opA2 = FALSE /\ defA2 = FullLog
  /\ remR1 = TRUE /\ remA2 = TRUE /\ s1 = TRUE /\ s2 = FALSE
  /\ crashed = FALSE

\* A match confirms the announcement. Recording it deletes the row on a
\* transit device. A remote operation above uploaded_seq that the
\* database lacks makes it a copy. A recorded operation missing from
\* the remote is uploaded again if op holds it, once maintenance is
\* clear. Without the row the device needs a new identity ("lost"),
\* which is unsettled in the middle of a rebuild. An unrecorded one that
\* the remote lost is unsettled too. Here the device keeps its row and
\* goes on.
OwnCheck ==
  /\ phase = "check"
  /\ phase' = IF uploaded = 0 /\ remR1 /\ ~opR1 THEN "copy"
              ELSE IF uploaded = 1 /\ ~remR1 /\ ~opR1 THEN "lost"
              ELSE IF maint THEN "resume" ELSE "done"
  /\ uploaded' = IF remR1 /\ opR1 THEN 1 ELSE uploaded
  /\ opR1' = IF remR1 /\ ~FullLog /\ ~(Hold /\ maint)
             THEN FALSE ELSE opR1
  /\ remR1' = (remR1 \/ (uploaded = 1 /\ opR1 /\ ~maint))
  /\ UNCHANGED <<chosen, maint, resume, vvA, vvR, peakA, peakR,
                 opA2, defA2, remA2, s1, s2, crashed>>

Resume ==
  /\ phase = "resume" /\ phase' = resume
  /\ UNCHANGED <<chosen, local, remote, crashed>>

\* Step 1 empties the tables and the vector, and keeps op and deferred.
Step1 ==
  /\ phase = "step1" /\ phase' = "choose" /\ vvA' = 0 /\ vvR' = 0
  /\ UNCHANGED <<chosen, maint, resume, peakA, peakR, uploaded, opR1,
                 opA2, defA2, remote, crashed>>

\* Step 2 takes the usable snapshot with the largest total.
Choose ==
  /\ phase = "choose" /\ phase' = "step4"
  /\ chosen' = IF s2 THEN "S2" ELSE IF s1 THEN "S1" ELSE "S0"
  /\ UNCHANGED <<local, remote, crashed>>

\* Step 4 commits the last part, the vector and the deletions.
Step4 ==
  /\ phase = "step4" /\ phase' = "step5"
  /\ vvA' = VA(chosen) /\ vvR' = VR(chosen)
  /\ peakA' = Max(peakA, vvA') /\ peakR' = Max(peakR, vvR')
  /\ resume' = IF Durable THEN "step5" ELSE "step1"
  /\ defA2' = (defA2 /\ vvA' < 2)
  /\ opA2' = (opA2 \/ (Retain /\ defA2 /\ vvA' >= 2))
  /\ opR1' = (opR1 /\ (\/ FullLog \/ vvR' = 0 \/ Hold
                       \/ (Retain /\ uploaded = 0)))
  /\ UNCHANGED <<chosen, maint, uploaded, remote, crashed>>

\* Step 5 catches up from segments, deferred rows and own op rows. A
\* gap in A waits without blocking. A gap in R's own history blocks
\* (open question rebuild-missing-own-operations).
Step5 ==
  /\ phase = "step5" /\ (vvR = 1 \/ remR1 \/ opR1)
  /\ LET next == vvA >= 2 \/ remA2 \/ defA2 \/ (Fallback /\ opA2)
     IN /\ vvA' = IF ~next THEN vvA ELSE IF s2 THEN 4 ELSE Max(vvA, 2)
        /\ defA2' = (defA2 /\ ~next)
        /\ opA2' = (opA2 \/ (FullLog /\ vvA < 2 /\ next))
  /\ vvR' = 1 /\ peakA' = Max(peakA, vvA') /\ peakR' = 1
  /\ opR1' = (opR1 /\ (FullLog \/ Hold \/ uploaded = 0))
  /\ maint' = FALSE
  /\ phase' = IF Check = "wait" \/ Hold THEN "check" ELSE "done"
  /\ UNCHANGED <<chosen, resume, uploaded, remote, crashed>>

\* One restart at any point before the rebuild finishes.
Crash ==
  /\ Change # "quiet" /\ maint /\ ~crashed /\ phase \notin {"copy", "lost"}
  /\ crashed' = TRUE /\ phase' = Start
  /\ UNCHANGED <<chosen, local, remote>>

\* The remote can lose either segment or S1, or gain S2, at any time.
Remote ==
  /\ Change # "quiet"
  /\ \/ remR1' = FALSE /\ UNCHANGED <<remA2, s1, s2>>
     \/ remA2' = FALSE /\ UNCHANGED <<remR1, s1, s2>>
     \/ Change = "newer" /\ s2' = TRUE /\ UNCHANGED <<remR1, remA2, s1>>
     \/ Change = "lower" /\ s1' = FALSE /\ UNCHANGED <<remR1, remA2, s2>>
  /\ UNCHANGED <<phase, chosen, local, crashed>>

Work == OwnCheck \/ Resume \/ Step1 \/ Choose \/ Step4 \/ Step5
Next == Work \/ Crash \/ Remote
Spec == Init /\ [][Next]_vars /\ WF_vars(Work)

TypeOK ==
  /\ phase \in {"check", "resume", "step1", "choose", "step4", "step5",
               "done", "copy", "lost"}
  /\ resume \in {"step1", "step5"} /\ chosen \in {"S0", "S1", "S2"}
  /\ {vvA, peakA} \subseteq {0, 1, 2, 4}
  /\ {vvR, peakR, uploaded} \subseteq {0, 1}
  /\ {maint, opR1, opA2, defA2, remR1, remA2, s1, s2, crashed}
     \subseteq BOOLEAN
WaitsAbove == vvA >= 2 => ~defA2

\* Proposed properties. The text requires none of them.
\* R is the only writer of R:1 here, so calling it a copy is wrong.
NoFalseCopy == phase # "copy"
OwnAvailable == maint => remR1 \/ opR1
ReceivedAvailable == FullLog => remA2 \/ opA2 \/ defA2
\* With a durable phase step 4 commits once and step 5 only raises the
\* vector, so NoRollback then holds by construction.
NoRollback == phase \in {"step5", "done"} => vvA >= peakA /\ vvR >= peakR
NoFinishedRollback == phase = "done" => vvA >= peakA /\ vvR >= peakR
\* At the time an own row is deleted, the remote holds the operation.
DeletesConfirmed == [][opR1 /\ ~opR1' => remR1]_vars
Finishes == <>(phase = "done")
\* Weaker. The rebuild doesn't block for ever at step 5.
Settles == <>(phase \in {"done", "copy", "lost"})
==========================================================================

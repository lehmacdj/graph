------------------------- MODULE ResumeHistory -------------------------
EXTENDS Naturals

\* Switch: R has no own edits. Its gate is durably clear after
\* creating the directory. The own status at 0 can be ensured on
\* the ordinary path. R must still upload A:1,2 from its local copy.
\* Union: the local step authorized R:1 and A:1,2 as history. A
\* later own cut may reach 2. The target configuration is installed.
\* Idle: R has A:1,2 in a full log. A's remote objects have been
\* lost, but no switch, restore or union is in progress. "rollback"
\* starts after a reader also saw a copied-back status at head 0.
\* An unauthorized upload ends the trace at its first segment.
CONSTANTS Kind, Rule
Union == Kind \in {"union", "local"}
Switch == Kind \in {"switch", "full"}
Requested == Union \/ Switch
\* A stale cached high head can distinguish an ordinary full log.
\* But after seeing A:0 copied back, its table can say 0 while
\* the vector and retained rows still cover A:1,2.
Cached == IF Kind = "idle" THEN 2 ELSE 0
Boundary == IF Union THEN 1 ELSE 0

\* pending is the persisted job, independent of the directory gate.
\* The candidate also persists Boundary. A crash forgets phase
\* and selected. No ordinary uploads or new foreign arrivals here.
VARIABLES phase, pending, selected, cut, own, sent, entry, status,
          retained, crashed, fault
vars == <<phase, pending, selected, cut, own, sent, entry, status,
          retained, crashed, fault>>

Init ==
  /\ pending = (Union \/ (Switch /\
       Rule \notin {"none", "later", "infer", "absent", "prune",
                    "above"}))
  /\ phase = IF Switch THEN IF Rule = "later" THEN "arm" ELSE "choose"
             ELSE "start"
  /\ selected = 0 /\ own = 0
  \* A local source has no recorded cut yet (represented by 0).
  /\ cut = IF Kind = "union" THEN 1 ELSE 0
  /\ sent = 0 /\ entry = (Kind = "rollback") /\ status = FALSE
  /\ retained = TRUE /\ crashed = FALSE /\ fault = "ready"

\* The switch can be interrupted before this separate transaction.
Arm ==
  /\ phase = "arm"
  /\ pending' = TRUE /\ phase' = "choose"
  /\ UNCHANGED <<selected, cut, own, sent, entry, status, retained,
                 crashed, fault>>

\* "recheck" mistakes our own entry in the target, which the
\* committed union has just written, for a reason to refuse a new
\* request to start a union.
\* "infer" goes by the retained rows alone. "absent" also wants a
\* segment to be missing, so it forgets the status once both exist.
Guess == retained /\ (Rule = "infer" \/ (Rule = "absent" /\ sent < 2) \/
                      (Rule = "above" /\ Cached < 2))
Start ==
  /\ phase = "start"
  /\ phase' = IF Rule = "recheck" /\ own > 0 THEN "refused"
              ELSE IF pending \/ Guess
                   THEN "choose" ELSE "idle"
  /\ UNCHANGED <<pending, selected, cut, own, sent, entry, status,
                 retained, crashed, fault>>

\* Only the initial union has an own history boundary. Simulate
\* inferring it from a later cut on restart, or saving it exactly.
Choose ==
  /\ phase = "choose"
  /\ selected' = IF Rule = "latest" /\ crashed THEN cut ELSE Boundary
  /\ phase' = IF Union /\ own = 0 THEN "own" ELSE "copy"
  /\ UNCHANGED <<pending, cut, own, sent, entry, status, retained,
                 crashed, fault>>

\* Abstract the own history uploads and status at the selected end.
\* ActiveCut checks the segment, status and recording steps.
PublishOwn ==
  /\ phase = "own"
  /\ own' = selected /\ phase' = "copy"
  /\ UNCHANGED <<pending, selected, cut, sent, entry, status,
                 retained, crashed, fault>>

\* One operation per segment. On restart compare and skip any
\* already held in the target. All common operations agree.
Copy ==
  /\ phase = "copy"
  /\ sent' = IF sent = 2 THEN sent ELSE sent + 1
  /\ phase' = IF ~Requested THEN "unauthorized"
              ELSE IF sent' = 2 THEN "entry" ELSE "copy"
  /\ pending' = IF Rule = "segments" /\ sent' = 2 THEN FALSE ELSE pending
  /\ UNCHANGED <<selected, cut, own, entry, status, retained, crashed, fault>>

Register ==
  /\ phase = "entry"
  /\ entry' = TRUE /\ phase' = "check"
  /\ UNCHANGED <<pending, selected, cut, own, sent, status,
                 retained, crashed, fault>>

\* Target initially lacks A's status. Every proposal here is a
\* conditional create of A's retired status through 2. "check"
\* represents rereading it before retrying and after a 412.
Check ==
  /\ phase = "check"
  /\ phase' = IF status THEN "finish" ELSE "put"
  /\ UNCHANGED <<pending, selected, cut, own, sent, entry, status,
                 retained, crashed, fault>>

Put ==
  /\ phase = "put"
  /\ \/ /\ status
        /\ phase' = "check" /\ UNCHANGED <<status, fault>>
     \/ /\ ~status /\ status' = TRUE
        /\ phase' = "finish" /\ UNCHANGED fault
     \/ /\ ~status /\ fault = "ready"
        /\ fault' \in {"failed", "late", "lostReply"}
        /\ status' = (fault' = "lostReply") /\ phase' = "check"
  /\ LET drop == Rule = "onSend"
     IN /\ pending' = (pending /\ ~drop)
        /\ retained' = (retained /\ ~drop)
  /\ UNCHANGED <<selected, cut, own, sent, entry, crashed>>

\* A delayed conditional create either commits or loses to a retry.
Late ==
  /\ fault = "late"
  /\ fault' = "settled" /\ status' = TRUE
  /\ UNCHANGED <<phase, pending, selected, cut, own, sent, entry,
                 retained, crashed>>

Finish ==
  /\ phase = "finish"
  /\ pending' = FALSE /\ phase' = "idle"
  /\ retained' = (Union \/ Kind = "full")
  /\ UNCHANGED <<selected, cut, own, sent, entry, status, crashed, fault>>

Advance ==
  /\ Union /\ cut < 2 /\ phase # "idle" /\ cut' = 2
  /\ UNCHANGED <<phase, pending, selected, own, sent, entry, status,
                 retained, crashed, fault>>

Crash ==
  /\ phase # "idle" /\ ~crashed
  /\ crashed' = TRUE /\ phase' = "start" /\ selected' = 0
  /\ UNCHANGED <<pending, cut, own, sent, entry, status, retained, fault>>

\* A faulty reconciliation treats no scheduled work as no rows
\* left in transit. This is not a specified permission to prune.
Prune ==
  /\ Kind = "switch" /\ phase = "idle" /\ ~pending /\ retained
  /\ Rule \in {"prune", "saved"}
  /\ retained' = FALSE
  /\ UNCHANGED <<phase, pending, selected, cut, own, sent, entry,
                 status, crashed, fault>>

Work == Prune \/ Arm \/ Start \/ Choose \/ PublishOwn \/ Copy \/ Register \/
        Check \/ Put \/ Finish
Next == Work \/ Late \/ Advance \/ Crash
Spec == Init /\ [][Next]_vars /\ WF_vars(Work) /\ WF_vars(Late)

Covered == status => entry /\ sent = 2
Authorized == sent > 0 => Requested
OwnBound == (Union /\ phase = "copy") => own = Boundary
Kept == ~retained => status /\ Kind = "switch"
Completed == <> (phase = "idle" /\ ~pending /\ own = Boundary /\
                  status = Requested /\ (Requested => sent = 2) /\
                  (Kind = "switch" => ~retained))
========================================================================

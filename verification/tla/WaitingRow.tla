---------------------------- MODULE WaitingRow ----------------------------
EXTENDS Naturals

\* Another device at head 1. Its seq 1 in the bucket differs from the
\* one applied here. The replacement is valid but 61 s ahead. Writing
\* --from-remote's choice to op doesn't admit its timestamp.
CONSTANT Policy
VARIABLES phase, history, deferred, ready, applied
vars == <<phase, history, deferred, ready, applied>>

Init ==
  /\ phase = "before"
  /\ history = "old"
  /\ deferred = FALSE /\ ready = FALSE
  /\ applied = "old"

\* Rebuild, compare, defer for drift and finish. The bucket is then
\* unavailable. In "move" the replacement waits only in deferred.
Replace ==
  /\ phase = "before"
  /\ phase' = "rebuilt"
  /\ history' = IF Policy = "move" THEN "empty" ELSE "new"
  /\ deferred' = (Policy # "op")
  /\ applied' = "empty"
  /\ UNCHANGED ready

\* The applied vector is empty, so op covers it even in "move".
\* No new network input or passage of time between rebuilds.
Local ==
  /\ phase = "rebuilt"
  /\ phase' = "offline"
  /\ IF history = "new" /\ Policy = "all"
     THEN /\ applied' = "new"
          /\ deferred' = FALSE
     ELSE UNCHANGED <<applied, deferred>>
  /\ UNCHANGED <<history, ready>>

Time ==
  /\ phase = "offline" /\ ~ready
  /\ ready' = TRUE
  /\ UNCHANGED <<phase, history, deferred, applied>>

Retry ==
  /\ ready /\ deferred
  /\ applied' = "new"
  /\ history' = "new"
  /\ deferred' = FALSE
  /\ UNCHANGED <<phase, ready>>

Next == Replace \/ Local \/ Time \/ Retry
Spec == Init /\ [][Next]_vars /\ WF_vars(Next)
Stored == phase = "before" \/ history = "new" \/ deferred
Admitted == applied = "new" => ready
OneCopy == ~(history = "new" /\ deferred)
EventuallyApplied == <> (applied = "new")
=============================================================================

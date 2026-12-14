------------------------- MODULE ReplayBoundary -------------------------
EXTENDS Naturals

\* One other writer. Each change adds a distinct, permanent fact.
\* Full-log reader loads a snapshot through Last, then backfills every
\* operation. All effects fit the snapshot format. A newer builder knew
\* the entire log. This program may recognize only a prefix of it.
CONSTANTS Last, Scenario, Policy
VARIABLES phase, known, head, vv, target, limit, interrupted
vars == <<phase, known, head, vv, target, limit, interrupted>>

Init ==
  /\ phase = "loaded"
  /\ known \in IF Scenario = "head" THEN {Last} ELSE 0..Last
  /\ head = Last
  /\ vv = Last
  /\ target = 0
  /\ limit = 0
  /\ interrupted = FALSE

\* A status can go back without lowering the already applied vector.
\* Alternatively, --from-remote has since rebuilt through the lower
\* head, keeping the remaining rows in op. No gaps or deferred rows.
Prepare(h, remote) ==
  /\ phase = "loaded"
  /\ Scenario # "decode" \/ (h = Last /\ ~remote)
  /\ remote => h <= known
  /\ head' = h
  /\ vv' = IF remote THEN h ELSE vv
  /\ phase' = "ready"
  /\ UNCHANGED <<known, target, limit, interrupted>>

\* The cached head can rise again before any more operations apply.
ReadStatus(h) ==
  /\ phase = "ready" /\ h > head
  /\ head' = h
  /\ UNCHANGED <<phase, known, vv, target, limit, interrupted>>

\* target is a ghost recording the pre-rebuild vector. Only limit is
\* available to the replay loop. "saved" rejects an incompatible replay
\* before clearing anything, including a conflict with the head cap.
Start ==
  /\ phase = "ready"
  /\ target' = vv
  /\ IF Policy \in {"saved", "volatile"} /\ (vv > known \/ vv > head)
     THEN /\ phase' = "refused"
          /\ UNCHANGED <<vv, limit>>
     ELSE /\ phase' = "replay"
          /\ limit' = CASE Policy = "cached" -> head
                          [] Policy \in {"volatile", "saved"} -> vv
                          [] OTHER -> Last
          /\ vv' = 0
  /\ UNCHANGED <<known, head, interrupted>>

Replay ==
  /\ phase = "replay"
  /\ vv < limit
  /\ vv < known
  /\ vv' = vv + 1
  /\ UNCHANGED <<phase, known, head, target, limit, interrupted>>

\* Restart from zero, as required by rebuild_source = log. Recomputing
\* a volatile limit from the partial vector can shorten the replay.
Restart ==
  /\ phase = "replay" /\ ~interrupted
  /\ interrupted' = TRUE
  /\ limit' = IF Policy = "volatile" THEN vv ELSE limit
  /\ vv' = 0
  /\ known' \in IF Scenario \in {"downgrade", "upgrade"}
                THEN 0..known ELSE {known}
  /\ UNCHANGED <<phase, head, target>>

\* A compatible engine eventually returns. Its only opportunity to
\* finish is the original replay through the same persisted bound.
Upgrade ==
  /\ Scenario = "upgrade"
  /\ phase = "replay" /\ interrupted /\ known < limit
  /\ known' = Last
  /\ UNCHANGED <<phase, head, vv, target, limit, interrupted>>

Finish ==
  /\ phase = "replay"
  /\ vv = limit \/ (Policy = "defer" /\ vv = known)
  /\ phase' = "done"
  /\ UNCHANGED <<known, head, vv, target, limit, interrupted>>

Next ==
  \/ \E h \in 0..Last :
       (\E remote \in BOOLEAN : Prepare(h, remote)) \/ ReadStatus(h)
  \/ Start \/ Replay \/ Restart \/ Upgrade \/ Finish

Spec == Init /\ [][Next]_vars /\ WF_vars(Next)
Stable == phase \in {"done", "refused"} => vv = target
Capped == phase \in {"replay", "done"} => vv <= head
Justified == phase = "refused" => target > head \/ target > known
Terminates == <> (phase \in {"done", "refused"})
=========================================================================

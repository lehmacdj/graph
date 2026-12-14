------------------------- MODULE SnapshotRecovery -------------------------
EXTENDS Naturals

CONSTANTS Head, KeepCovered
VARIABLES remote, op, deferred, vv, loading, received
vars == <<remote, op, deferred, vv, loading, received>>

\* One other writer, one segment per seq, immutable announced prefix.
\* A full-log reader joined from snapshot 1. The writer has since
\* published a complete snapshot at Head and is no longer available.
\* received is a history variable, invisible to the protocol.
Init ==
  /\ remote = 1..Head
  /\ vv = 1
  /\ op = {}
  /\ deferred = {}
  /\ loading = FALSE
  /\ received = {}

\* A gap can leave later operations waiting. Only the next seq applies.
Receive(s) ==
  /\ ~loading
  /\ s \in remote
  /\ s > vv
  /\ \A i \in (vv+1)..(s-1) : i \notin remote \/ i \in deferred
  /\ received' = received \cup {s}
  /\ IF s = vv + 1
     THEN /\ vv' = s
          /\ op' = op \cup {s}
          /\ deferred' = deferred \ {s}
     ELSE /\ s \notin deferred
          /\ deferred' = deferred \cup {s}
          /\ UNCHANGED <<vv, op>>
  /\ UNCHANGED <<remote, loading>>

Backfill(s) ==
  /\ ~loading
  /\ s \in (remote \cap (1..vv)) \ op
  /\ op' = op \cup {s}
  /\ received' = received \cup {s}
  /\ UNCHANGED <<remote, deferred, vv, loading>>

Lose(s) ==
  /\ s \in remote
  /\ remote' = remote \ {s}
  /\ UNCHANGED <<op, deferred, vv, loading, received>>

\* Rebuilding and recovery: choose the source before clearing the vector.
Start ==
  /\ ~loading
  /\ ~((1..vv) \subseteq op)
  /\ loading' = TRUE
  /\ vv' = 0
  /\ UNCHANGED <<remote, op, deferred, received>>

\* Starting from a snapshot, step 4. All deferred rows are covered here.
\* Restarting before this transaction repeats Start's empty state.
Finish ==
  /\ loading
  /\ vv' = Head
  /\ op' = IF KeepCovered THEN op \cup deferred ELSE op
  /\ deferred' = {}
  /\ loading' = FALSE
  /\ UNCHANGED <<remote, received>>

Next ==
  \/ \E s \in 1..Head : Receive(s) \/ Backfill(s) \/ Lose(s)
  \/ Start
  \/ Finish

\* A full-log reader retains bytes it acquired, even after remote loss.
HistoryAvailable == received \subseteq (remote \cup op \cup deferred)
RowsDisjoint == op \cap deferred = {}
=============================================================================

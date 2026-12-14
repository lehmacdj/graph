-------------------------- MODULE RebuildReplay ---------------------------
EXTENDS Naturals

CONSTANTS Head, UseRetained, PrefixOnly
VARIABLES remote, op, deferred, phase, vv, first
vars == <<remote, op, deferred, phase, vv, first>>
Seqs == 1..Head

\* One other writer. Each valid operation adds a distinct permanent fact.
\* Full-log reader previously applied through Head. A snapshot through k
\* followed by ordinary sync can leave only k+1..Head stored before backfill.
\* Arbitrary singleton segments may subsequently disappear.
Init ==
  /\ remote \in SUBSET Seqs
  /\ \E k \in 0..Head : op = (k+1)..Head
  /\ deferred = {}
  /\ phase = "before"
  /\ vv = Head
  /\ first = 0

\* Zero is --from-remote. A snapshot may be used with an incomplete log.
\* Its vector need not equal the previous one (older snapshots may be lost).
Start(base) ==
  /\ phase = "before"
  /\ base = 0 \/ op # Seqs
  /\ phase' = "catchup"
  /\ vv' = base
  /\ UNCHANGED <<remote, op, deferred, first>>

Available == IF UseRetained THEN remote \cup op ELSE remote

CatchUp ==
  /\ phase = "catchup"
  /\ vv+1 \in Available
  /\ op' = op \cup {vv+1}
  /\ vv' = vv+1
  /\ UNCHANGED <<remote, deferred, phase, first>>

\* Fetched rows already in op are compared without storing another copy.
\* All remaining fetched rows are above a gap. The model coalesces
\* their receives. No new bytes arrive between the two rebuilds.
Finish ==
  /\ phase = "catchup"
  /\ vv+1 \notin Available
  /\ deferred' = remote \ ((1..vv) \cup op)
  /\ phase' = "ready"
  /\ first' = vv
  /\ UNCHANGED <<remote, op, vv>>

LocalStart ==
  /\ phase = "ready"
  /\ (1..vv) \subseteq op
  /\ phase' = "local"
  /\ vv' = 0
  /\ UNCHANGED <<remote, op, deferred, first>>

Replay ==
  /\ phase = "local"
  /\ vv+1 \in op
  /\ vv' = vv+1
  /\ UNCHANGED <<remote, op, deferred, first, phase>>

\* The literal rule requires every row. The candidate stops at a gap.
LocalFinish ==
  /\ phase = "local"
  /\ vv+1 \notin op
  /\ PrefixOnly \/ op \subseteq (1..vv)
  /\ phase' = "retry"
  /\ deferred' = deferred \ (1..vv)
  /\ UNCHANGED <<remote, op, first, vv>>

Retry ==
  /\ phase = "retry"
  /\ vv+1 \in deferred
  /\ vv' = vv+1
  /\ op' = op \cup {vv+1}
  /\ deferred' = deferred \ {vv+1}
  /\ UNCHANGED <<remote, first, phase>>

Next ==
  \/ \E base \in 0..Head : Start(base)
  \/ CatchUp \/ Finish \/ LocalStart \/ Replay \/ LocalFinish \/ Retry

Stable == (phase = "retry" /\ vv+1 \notin deferred) => vv = first
CanFinish == phase = "local" => ENABLED (Replay \/ LocalFinish)
=============================================================================

--------------------------- MODULE BucketRestore ---------------------------
EXTENDS KeptIds, Integers

\* KeptIds, with a status that can be lost or replaced by an older one,
\* and a restore that holds nothing itself. It takes the head from the
\* segments in the bucket, announced or not. Both writers may stop for
\* good, so only the restore is sure to go on.
CONSTANT From  \* "bucket": count every segment. "none": the restorer has
               \* no log, so it writes head 0, as the text says.
VARIABLES ever, old, plan, faulted
all == <<vars, ever, old, plan, faulted>>
NoPlan == [end |-> -1, seen |-> None]

RInit == Init /\ ever = 0 /\ old = status /\ plan = NoPlan
              /\ faulted = FALSE

\* Whole segments that cover 1 to s, none of them ending above s.
Covers(s) == \A q \in 1..s : \E g \in segs : Has(g, q) /\ Hi(g) <= s
End == CHOOSE s \in 0..N : Covers(s) /\ \A q \in 0..N : Covers(q) => q <= s

Engines ==
  /\ Next
  /\ ever' = IF status'.head > ever THEN status'.head ELSE ever
  /\ UNCHANGED <<old, plan, faulted>>
Save == /\ old' = status
        /\ UNCHANGED <<vars, ever, plan, faulted>>
\* An older copy comes back, or nothing is left, which counts as head 0.
Fault ==
  /\ ~faulted
  /\ faulted' = TRUE
  /\ status' \in {old, [status EXCEPT !.head = 0]}
  /\ UNCHANGED <<log, flushed, copied, failed, segs, known, ready, ever,
                 old, plan>>
\* A restore can always run again, with a new listing.
Plan ==
  /\ plan' = [end |-> IF From = "bucket" THEN End ELSE 0, seen |-> status]
  /\ plan' # plan
  /\ UNCHANGED <<vars, ever, old, faulted>>
Raise ==
  /\ plan.seen = status
  /\ plan.end > status.head
  /\ status' = [status EXCEPT !.head = plan.end]
  /\ ever' = IF plan.end > ever THEN plan.end ELSE ever
  /\ plan' = NoPlan
  /\ UNCHANGED <<log, flushed, copied, failed, segs, known, ready, old,
                 faulted>>

RNext == Engines \/ Save \/ Fault \/ Plan \/ Raise
RSpec == RInit /\ [][RNext]_all /\ WF_all(Plan) /\ SF_all(Raise)
\* What was ever announced is announced again, for good.
Back == <>[](ever <= status.head)
=============================================================================

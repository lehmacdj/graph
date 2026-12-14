----------------------------- MODULE SegmentRank ----------------------------
EXTENDS Naturals

\* Two names for one announced segment with identical range, operations
\* and forms. Key 3 replaces 2, which replaces 1. Keys 1 and 3 share
\* name key X. Key 2 has name key Y. All three keys are readable.
\* Rank by the sealing key is therefore strict for keys, but may change
\* for a NAME between opening the objects and issuing a DELETE.
CONSTANT Rule
Names == {"X", "Y"}
Other(n) == IF n = "X" THEN "Y" ELSE "X"
Keys(n) == IF n = "X" THEN {1, 3} ELSE {2}

\* The ordered candidate also requires a higher immutable object name.
\* Check both possible orders of the two names.
VARIABLES seal, version, approved, higher

\* Zero means absent. Each approval is an independent compactor's
\* observation of both names together. Version numbers are ideal ETags
\* which change at every PUT, even if a previous key is used again.
Init ==
  /\ higher \in Names
  /\ seal = [n \in Names |-> IF n = "X" THEN 3 ELSE 2]
  /\ version = [n \in Names |-> 1]
  /\ approved = [n \in Names |-> 0]

Put(n) ==
  /\ version[n] < 3
  /\ \E k \in Keys(n) : seal' = [seal EXCEPT ![n] = k]
  /\ version' = [version EXCEPT ![n] = @ + 1]
  /\ UNCHANGED <<approved, higher>>

Approve(n) ==
  /\ approved[n] = 0
  /\ seal[n] # 0
  /\ seal[Other(n)] > seal[n]
  /\ Rule # "ordered" \/ Other(n) = higher
  /\ approved' = [approved EXCEPT ![n] = version[n]]
  /\ UNCHANGED <<seal, version, higher>>

Delete(n) ==
  /\ approved[n] # 0
  /\ IF Rule = "target" /\ approved[n] # version[n]
     THEN UNCHANGED seal
     ELSE seal' = [seal EXCEPT ![n] = 0]
  /\ approved' = [approved EXCEPT ![n] = 0]
  /\ UNCHANGED <<version, higher>>

Next == \E n \in Names : Put(n) \/ Approve(n) \/ Delete(n)

HistorySurvives == \E n \in Names : seal[n] # 0
=============================================================================

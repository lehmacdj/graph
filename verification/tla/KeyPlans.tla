------------------------------ MODULE KeyPlans ------------------------------
EXTENDS Naturals

\* Two makers of keys. Both have the same current key. Restorers also
\* have a leftover unrecorded item, so both sorts of maker need new keys.
\* These fixed predecessors are omitted. All name keys agree. No loss.
\* Key numbers order ids as bytes, independently of generation order.
CONSTANTS Policy, Rotators
Keys == {1, 2}
VARIABLES stage, delivered, older, lost, restarted
vars == <<stage, delivered, older, lost, restarted>>

Exposed == {k \in Keys : stage[k] # "new"}
Published == {k \in Keys : stage[k] = "written"}

\* Each maker has its own item on creation. A delivery copies the item to
\* the other maker. Before publishing, the only other key is either
\* readable, an unrecorded item, or unavailable. Only a restore includes
\* unrecorded items or lists unavailable keys. Apart from "literal" we
\* omit self edges even if the other key's record gives back this key.
Items(k) == ({k} \cap Exposed) \cup delivered
Older(k) == CASE k \in Rotators -> Items(k) \cap Published
              [] Policy = "literal" -> Items(k)
              [] OTHER -> Items(k) \ {k}
Lost(k) == IF k \in Rotators THEN {} ELSE Published \ Items(k)
Frozen(k) == Policy \in {"both", "forget", "overlap"} \/
             (Policy = "restores" /\ k \notin Rotators)

Init ==
  /\ stage = [k \in Keys |-> "new"]
  /\ delivered = {}
  /\ older = [k \in Keys |-> {}]
  /\ lost = [k \in Keys |-> {}]
  /\ restarted = {}

\* Fixing the inputs before making an item visible. A non-frozen field
\* will instead be read by Prepare, after key_pending was committed.
Create(k) ==
  /\ stage[k] = "new"
  /\ stage' = [stage EXCEPT ![k] = "pending"]
  /\ older' = [older EXCEPT ![k] = Older(k)]
  /\ lost' = [lost EXCEPT ![k] = Lost(k)]
  /\ UNCHANGED <<delivered, restarted>>

Deliver(k) ==
  /\ k \in Exposed \ delivered
  /\ delivered' = delivered \cup {k}
  /\ UNCHANGED <<stage, older, lost, restarted>>

Prepare(k) ==
  /\ stage[k] = "pending"
  /\ stage' = [stage EXCEPT ![k] = "prepared"]
  /\ older' = IF Policy = "older" \/ Frozen(k)
              THEN older ELSE [older EXCEPT ![k] = Older(k)]
  /\ lost' = IF Policy = "lost" \/ Frozen(k)
             THEN lost ELSE [lost EXCEPT ![k] = Lost(k)]
  /\ UNCHANGED <<delivered, restarted>>

\* At most one interruption per writer before its record is in the
\* bucket. "forget" keeps only the id and reconstructs both fields.
Restart(k) ==
  /\ stage[k] \in {"prepared", "pending"}
  /\ k \notin restarted
  /\ restarted' = restarted \cup {k}
  /\ stage' = [stage EXCEPT ![k] = "pending"]
  /\ older' = IF Policy = "forget"
              THEN [older EXCEPT ![k] = Older(k)] ELSE older
  /\ lost' = IF Policy = "forget"
             THEN [lost EXCEPT ![k] = Lost(k)] ELSE lost
  /\ UNCHANGED delivered

Write(k) ==
  /\ stage[k] = "prepared"
  \* For the larger-id check, both keys must start before either PUT.
  /\ IF Policy \in {"overlap", "late"} THEN Exposed = Keys ELSE TRUE
  /\ stage' = [stage EXCEPT ![k] = "written"]
  /\ UNCHANGED <<delivered, older, lost, restarted>>

Next == \E k \in Keys :
  Create(k) \/ Deliver(k) \/ Prepare(k) \/ Restart(k) \/ Write(k)
Spec == Init /\ [][Next]_vars /\ WF_vars(Next)

\* With two fresh keys every cycle among them has length one or two.
Pred(k) == older[k] \cup lost[k]
Acyclic == \A k \in Published :
  /\ k \notin Pred(k)
  /\ \A j \in Published \cap Pred(k) : k \notin Pred(j)

\* Once both records and both items have arrived, all replacement
\* evidence can be read directly. The shared predecessor is superseded.
Settled == Published = Keys /\ delivered = Keys
Candidates == Keys \ (Pred(1) \cup Pred(2))
HasCurrent == Settled => Candidates # {}
LargestSurvives == Settled => 2 \in Candidates
Settles == <> Settled
=============================================================================

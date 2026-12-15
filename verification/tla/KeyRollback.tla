--------------------------- MODULE KeyRollback ---------------------------
EXTENDS Naturals

\* One device with the key and record of K1 throughout. Another device
\* has put the record of K2 replacing K1 but may not have published the
\* supersession record yet. An interruption can delay that second PUT.
\* In the orphan scenario only the Keychain item was ever stored.
CONSTANTS Scenario, Guard
VARIABLES stage, delivered, last, observed, memory, canRestart, bad, sent
vars == <<stage, delivered, last, observed, memory, canRestart, bad, sent>>

Init ==
  /\ stage = IF Scenario = "orphan" THEN "orphan" ELSE "record"
  /\ delivered = (Scenario = "orphan")
  /\ last = 1
  /\ observed = FALSE
  /\ memory = FALSE
  /\ canRestart \in BOOLEAN
  /\ bad = FALSE
  /\ sent = FALSE

Restoring == Scenario \in {"linked", "independent"}
Listed == stage \in {"record", "complete", "noticeGone"}
Held == Listed /\ delivered
\* A .next is effective only while its target has a listed record.
Evidence == Held \/ stage = "complete"
\* K3 arrives with its record. It replaces K1 and, only for "linked",
\* explicitly lists K2 too. No reader can open K2's missing record.
Current == CASE stage = "restored" -> 3
             [] Held -> 2
             [] Evidence -> 0
             [] OTHER -> 1

\* observed is a ghost for the property. memory is the candidate's
\* record that this writer learned of the K1 -> K2 replacement.
Observe ==
  /\ Evidence /\ ~memory
  /\ observed' = TRUE /\ memory' = TRUE
  /\ UNCHANGED <<stage, delivered, last, canRestart, bad, sent>>

Restart ==
  /\ canRestart
  /\ canRestart' = FALSE
  /\ memory' = IF Guard = "volatile" THEN FALSE ELSE memory
  /\ UNCHANGED <<stage, delivered, last, observed, bad, sent>>

\* Separate record publication from supersession and item delivery.
Publish ==
  /\ stage = "record"
  /\ stage' = "complete"
  /\ UNCHANGED <<delivered, last, observed, memory, canRestart, bad, sent>>

Deliver ==
  /\ ~delivered
  /\ delivered' = TRUE
  /\ UNCHANGED <<stage, last, observed, memory, canRestart, bad, sent>>

Lose ==
  /\ stage = "complete"
  /\ Scenario \in {"notice", "record"} \/ (Restoring /\ last = 2)
  /\ stage' = IF Scenario = "notice" THEN "noticeGone" ELSE "recordGone"
  /\ UNCHANGED <<delivered, last, observed, memory, canRestart, bad, sent>>

Restore ==
  /\ stage = "recordGone" /\ Restoring
  /\ stage' = "restored"
  /\ UNCHANGED <<delivered, last, observed, memory, canRestart, bad, sent>>

Allowed ==
  /\ Current # 0
  /\ CASE Guard = "last" -> last # 2 \/ Held
       [] Guard = "items" -> ~delivered \/ Listed
       [] OTHER -> ~(memory \/ last = 2) \/ Held \/
                   (Current = 3 /\ Scenario = "linked")

\* Each new write uses a fresh view. In-flight requests are excluded.
\* Once restored, require a new write under K3. In the orphan case the
\* old K1 is still legitimate. Otherwise require an eventual K2 write.
Goal == IF Restoring THEN 3 ELSE IF Scenario = "orphan" THEN 1 ELSE 2
Write ==
  /\ Allowed
  /\ last' = Current
  /\ observed' = (observed \/ Evidence)
  /\ memory' = (memory \/ Evidence)
  /\ bad' = (bad \/ (observed /\ Current = 1))
  /\ sent' = (sent \/ Current = Goal)
  /\ UNCHANGED <<stage, delivered, canRestart>>

Next == Publish \/ Deliver \/ Observe \/ Lose \/ Restore \/ Restart \/ Write
Spec == Init /\ [][Next]_vars /\ WF_vars(Next)
NoReturn == ~bad
Progress == <> sent
=========================================================================

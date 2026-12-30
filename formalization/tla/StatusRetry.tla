-------------------------- MODULE StatusRetry --------------------------
EXTENDS Naturals

\* Two writers, one initially readable object. For a status, A wants
\* to announce an uploaded segment (advance 100 to 120). B wants to
\* retire A at the head it reads. For a directory, each adds its id.
\* The set represents just the facts that can be added to the object.
CONSTANTS Kind, Rule, Fault
Actors == {"A", "B"}
Status == Kind = "status"

VARIABLES facts, rev, view, token, phase, failed, committed
vars == <<facts, rev, view, token, phase, failed, committed>>

Init ==
  /\ facts = {} /\ rev = 0
  /\ view = [i \in Actors |-> {}] /\ token = [i \in Actors |-> 0]
  /\ phase = [i \in Actors |-> "put"]
  /\ failed = {} /\ committed = {}

\* Each actor can have at most one ambiguous attempt. The condition
\* need not be evaluated on a request that never reaches the store.
CanFail(i, when) == i \notin failed /\ Fault \in {when, "either"}

FailBefore(i) ==
  /\ phase[i] = "put" /\ CanFail(i, "before")
  /\ phase' = [phase EXCEPT ![i] = "retry"]
  /\ failed' = failed \cup {i}
  /\ UNCHANGED <<facts, rev, view, token, committed>>

Refused(i) ==
  /\ phase[i] = "put" /\ token[i] # rev
  /\ phase' = [phase EXCEPT ![i] = "412"]
  /\ UNCHANGED <<facts, rev, view, token, failed, committed>>

Put(i) ==
  /\ phase[i] = "put" /\ token[i] = rev
  /\ facts' = view[i] \cup {i}
  /\ rev' = rev + 1
  /\ committed' = committed \cup {i}
  /\ \/ /\ phase' = [phase EXCEPT ![i] = "done"]
        /\ UNCHANGED failed
     \/ /\ CanFail(i, "after")
        /\ phase' = [phase EXCEPT ![i] = "retry"]
        /\ failed' = failed \cup {i}
  /\ UNCHANGED <<view, token>>

\* 412 always re-evaluates the read. After an ambiguous response,
\* either bind the next proposal to the read or retain the original
\* proposal and condition without a read. Refreshing just the ETag
\* is unsafe, even if the writer checks the retirement bit.
RetryOrRead(i) ==
  /\ phase[i] \in {"retry", "412"}
  /\ LET check == phase[i] = "412" \/ (Rule = "review" /\ token[i] # rev)
         retain == ~check /\ Rule = "original"
         stop == (check /\ i \in facts) \/
                 (Status /\ "B" \in facts /\ (check \/ Rule = "retired"))
     IN /\ phase' = [phase EXCEPT ![i] = IF stop THEN "done" ELSE "put"]
        /\ view' = [view EXCEPT ![i] = IF check THEN facts ELSE @]
        /\ token' = [token EXCEPT ![i] = IF retain THEN @ ELSE rev]
  /\ UNCHANGED <<facts, rev, failed, committed>>

Next == \E i \in Actors : FailBefore(i) \/ Refused(i) \/ Put(i) \/ RetryOrRead(i)
Spec == Init /\ [][Next]_vars /\ WF_vars(Next)

\* A successful write counts even if its response was lost.
HeadKept == "A" \in committed => "A" \in facts
Retired == "B" \in committed => "B" \in facts
KeptAll == committed = facts
\* Can the command infer that its retirement did not commit?
StillLive == phase["B"] = "retry" => "B" \notin committed
Finished == <> ((\A i \in Actors : phase[i] = "done") /\
                (IF Status THEN "B" \in facts ELSE facts = Actors))
========================================================================

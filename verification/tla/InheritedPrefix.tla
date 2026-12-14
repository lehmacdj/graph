------------------------- MODULE InheritedPrefix -------------------------
EXTENDS Naturals

\* Proposed recovery of an inherited prefix, at the user's request.
\* Only A writes new operations under A's ID. B has an earlier backup
\* of A, opens under a fresh ID, and wants to recover the first two
\* operations as history. Status, directory and head 0 already exist.
CONSTANTS Restore, Diverged
Writers == {"A", "B"}
End(w) == IF w = "A" THEN 3 ELSE 2

\* One segment per uploader, starting at 1. Operation 2 can differ if
\* A reused a seq after a power loss. The names are content-dependent
\* and the ranges differ, so neither PUT overwrites the other's object.
Value(w) == IF Diverged /\ w = "A" THEN "replacement" ELSE "inherited"

VARIABLES pc, cached, segments, head, interrupted
vars == <<pc, cached, segments, head, interrupted>>

Init ==
  /\ pc = [w \in Writers |-> IF w = "A" THEN "offline" ELSE "read"]
  /\ cached = [w \in Writers |-> 0]
  /\ segments = {}
  /\ head = 0
  /\ interrupted = {}

\* No fairness for Return. A may remain offline throughout recovery.
Return ==
  /\ pc["A"] = "offline"
  /\ pc' = [pc EXCEPT !["A"] = "read"]
  /\ UNCHANGED <<cached, segments, head, interrupted>>

\* Only successful raises change the status here, so the head uniquely
\* identifies its ETag. Each uploader checks all overlaps, even those
\* above the head. Refuse on disagreement, the most conservative case.
Read(w) ==
  /\ pc[w] = "read"
  /\ w = "A" \/ Restore \/ head >= End(w)
  /\ cached' = [cached EXCEPT ![w] = head]
  /\ pc' = [pc EXCEPT ![w] =
       CASE (\E s \in segments : Value(s) # Value(w)) -> "refuse"
         [] head >= End(w) -> "done"
         [] OTHER -> "upload"]
  /\ UNCHANGED <<segments, head, interrupted>>

Upload(w) ==
  /\ pc[w] = "upload"
  /\ segments' = segments \cup {w}
  /\ pc' = [pc EXCEPT ![w] = "announce"]
  /\ UNCHANGED <<cached, head, interrupted>>

Announce(w) ==
  /\ pc[w] = "announce"
  /\ IF cached[w] = head
     THEN /\ head' = End(w)
          /\ pc' = [pc EXCEPT ![w] = "reply"]
     ELSE /\ UNCHANGED head
          /\ pc' = [pc EXCEPT ![w] = "read"]
  /\ UNCHANGED <<cached, segments, interrupted>>

Record(w) ==
  /\ pc[w] = "reply"
  /\ pc' = [pc EXCEPT ![w] = "done"]
  /\ UNCHANGED <<cached, head, segments, interrupted>>

\* One crash per engine, including a lost status reply. The original
\* bytes are still on disk. The next attempt rereads before writing.
Interrupt(w) ==
  /\ pc[w] \in {"upload", "announce", "reply"}
  /\ w \notin interrupted
  /\ interrupted' = interrupted \cup {w}
  /\ pc' = [pc EXCEPT ![w] = "read"]
  /\ UNCHANGED <<cached, head, segments>>

Work(w) == Read(w) \/ Upload(w) \/ Announce(w) \/ Record(w)
Next == Return \/ \E w \in Writers : Work(w) \/ Interrupt(w)
Spec == Init /\ [][Next]_vars /\ (\A w \in Writers : WF_vars(Work(w)))

\* Readers can only use a whole segment ending at or below the head.
Visible == {s \in segments : End(s) <= head}
Agreement == \A s, t \in Visible : Value(s) = Value(t)
Coverage == head = 0 \/ (\E s \in Visible : End(s) = head)
Recovered == <>(\E s \in Visible : Value(s) = "inherited")
CaughtUp == (pc["A"] # "offline") ~> (head = 3)
=============================================================================

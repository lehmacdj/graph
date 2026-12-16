--------------------------- MODULE ActiveCut ---------------------------
EXTENDS Naturals

\* One writer. Three valid, durable edits at most, each in a segment
\* of its own. Later cuts may be recorded between any two steps.
\* No gaps, competing statuses, retirement, or bucket loss.
CONSTANT Policy
VARIABLES cut, target, sent, head, local, phase, restarted
vars == <<cut, target, sent, head, local, phase, restarted>>

Init ==
  /\ cut = 1 /\ target = 0 /\ sent = 0 /\ head = 0 /\ local = 0
  /\ phase = "idle" /\ restarted = FALSE

\* A later local edit and the durable commit that covers it. "extend"
\* also retargets the upload already in progress.
Later ==
  /\ cut < 3
  /\ cut' = cut + 1
  /\ target' = IF Policy = "extend" /\ phase = "sending"
               THEN cut + 1 ELSE target
  /\ UNCHANGED <<sent, head, local, phase, restarted>>

\* On restart, a contiguous uploaded prefix matches the local log.
\* Confirm it through the status before uploading anything else.
Begin ==
  /\ phase = "idle" /\ local < cut
  /\ target' = IF local < sent THEN sent ELSE cut
  /\ phase' = CASE local < head -> "record"
                [] local < sent -> "confirm"
                [] OTHER -> "sending"
  /\ UNCHANGED <<cut, sent, head, local, restarted>>

Send ==
  /\ phase = "sending" /\ sent < target
  /\ sent' = sent + 1
  /\ UNCHANGED <<cut, target, head, local, phase, restarted>>

\* Optional early announcement may stop at any sent segment.
Publish ==
  /\ phase \in {"sending", "confirm"} /\ sent > head
  /\ sent = target \/ Policy = "early"
  /\ head' = IF Policy = "latest-head" THEN cut ELSE sent
  /\ phase' = "record"
  /\ UNCHANGED <<cut, target, sent, local, restarted>>

\* Pending-only devices drop the local bytes through local here.
Record ==
  /\ phase = "record"
  /\ local' = IF Policy = "latest-local" THEN cut ELSE head
  /\ phase' = "idle" /\ target' = 0
  /\ UNCHANGED <<cut, sent, head, restarted>>

\* Includes lost replies after either a segment PUT or a status PUT.
Restart ==
  /\ phase # "idle" /\ ~restarted
  /\ restarted' = TRUE /\ phase' = "idle" /\ target' = 0
  /\ UNCHANGED <<cut, sent, head, local>>

Work == Begin \/ Send \/ Publish \/ Record
Next == Work \/ Later \/ Restart
Spec == Init /\ [][Next]_vars /\ WF_vars(Work)

HeadCovered == head <= sent
Recorded == local <= head
Recoverable == local <= sent
Durable == sent <= cut
Drained == <>[](local = cut)
========================================================================

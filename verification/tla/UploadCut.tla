---------------------------- MODULE UploadCut ----------------------------
EXTENDS Naturals, Sequences

\* A fixed local cut has two pending segments, in order. All required
\* blobs are present. Remote writes are atomic and no other writer
\* changes this status. Nothing is lost from the bucket.
CONSTANTS Policy, Scenario
VARIABLES segments, head, recorded, phase, key, stable, stale, readable, edit
vars == <<segments, head, recorded, phase, key, stable, stale, readable, edit>>

Last == 2
End == Len(segments)
\* A restart starts with an uploaded segment to check, and a
\* rotation discovered before the own-remote check.
Restart == Scenario = "restart"
Init ==
  /\ segments = IF Restart THEN <<1>> ELSE <<>>
  /\ head = 0 /\ recorded = 0
  /\ phase = IF Restart THEN "check" ELSE "send"
  /\ key = IF Restart THEN 0 ELSE 1
  /\ stable = FALSE /\ stale = FALSE /\ readable = TRUE /\ edit = FALSE

\* Zero means rotated out. In the concurrent case both keys replace
\* a common predecessor, neither lists the other, and 2 wins by id.
\* The writer still has 1. A reader of the new status might have only 2.
Concurrent == Scenario = "concurrent"
Opens(k, s) == k = s \/ (~Concurrent /\ k = 2 /\ s = 1)
Rotate ==
  /\ Scenario # "steady" /\ key = 1
  /\ key' = IF Concurrent THEN 2 ELSE 0
  /\ UNCHANGED <<segments, head, recorded, phase, stable, stale, readable, edit>>
Receive ==
  /\ key = 0 /\ key' = 2
  /\ UNCHANGED <<segments, head, recorded, phase, stable, stale, readable, edit>>

\* Each PUT starts and finishes in one step. Optional early status
\* after the first segment. An interrupted attempt need not be retried
\* from byte zero: the own-remote check can confirm the uploaded prefix.
Send ==
  /\ phase = "send" /\ End < Last
  /\ segments' = Append(segments, key)
  /\ phase' \in IF End + 1 = Last THEN {"status"} ELSE {"send", "status"}
  /\ UNCHANGED <<head, recorded, stale, readable>>

\* Strict waits for the same key on every newly announced segment.
\* Repeat retries all mismatches. Selective retries only segments
\* the status key cannot open via its record. Neither rewrites history.
Pending == (head + 1)..End
Mismatch == CASE Policy \in {"strict", "repeat"} ->
                   {i \in Pending : segments[i] # key}
              [] Policy = "selective" ->
                   {i \in Pending : ~Opens(key, segments[i])}
              [] OTHER -> {}

Retry ==
  /\ phase = "status" /\ Policy \in {"repeat", "selective"}
  /\ \E i \in Mismatch :
       /\ \A j \in Mismatch : i <= j
       /\ segments' = [segments EXCEPT ![i] = key]
  /\ UNCHANGED <<head, recorded, phase, stale, readable>>

\* Pin: keep using the first unannounced segment's key for the status.
\* Current: seal each new object with the current key at that write.
Announce ==
  /\ phase = "status" /\ End > head
  /\ Mismatch = {}
  /\ LET chosen == IF Policy = "pin" THEN segments[head + 1] ELSE key
     IN /\ stale' = (stale \/ chosen # key)
        /\ readable' = (readable /\
             \A i \in Pending : Opens(chosen, segments[i]))
  /\ head' = End /\ phase' = "record"
  /\ UNCHANGED <<segments, recorded>>

Record ==
  /\ phase = "record"
  /\ recorded' = head /\ phase' = "send"
  /\ UNCHANGED <<segments, head, stale, readable>>

\* One immutable payload per seq, every segment matches the local log.
\* Already announced rows may now be pruned. Raise the head first for
\* uploaded rows that aren't yet announced, even for an incomplete cut.
Check ==
  /\ phase = "check"
  /\ recorded' = head
  /\ phase' = IF head < End THEN "status" ELSE "send"
  /\ UNCHANGED <<segments, head, stale, readable>>

Attempt ==
  /\ key # 0
  /\ Send \/ Retry \/ Announce \/ Record \/ Check
  /\ UNCHANGED <<key, stable, edit>>

\* Interrupt before or after any PUT, including a lost response.
\* A request that never commits can also simply stutter.
Interrupt ==
  /\ ~stable
  /\ phase' = "check"
  /\ UNCHANGED <<segments, head, recorded, key, stable, stale, readable, edit>>
Recover ==
  /\ ~stable /\ stable' = TRUE
  /\ UNCHANGED <<segments, head, recorded, phase, key, stale, readable, edit>>

\* Edits outside this cut can continue forever without extending it.
Edit ==
  /\ edit' = ~edit
  /\ UNCHANGED <<segments, head, recorded, phase, key, stable, stale, readable>>

Next == Rotate \/ Receive \/ Attempt \/ Interrupt \/ Recover \/ Edit
Spec == Init /\ [][Next]_vars /\ WF_vars(Recover) /\ WF_vars(Receive)
        /\ WF_vars(Attempt)

Covered == recorded <= head /\ head <= End /\ End <= Last
Current == ~stale
Readable == readable
Announced == <> (recorded = Last)
=========================================================================

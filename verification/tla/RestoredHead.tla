---------------------------- MODULE RestoredHead ---------------------------
EXTENDS Naturals

\* A compactor read head 16 and opened 1..8 and 9..16. The status is
\* then lost and a restore can attest only through 8. A previously
\* started pass can still publish 1..16 and delete both inputs.
CONSTANTS Split, Cross
End(s) == IF s = "prefix" THEN 8 ELSE 16

VARIABLES objects, pending, restored, listed, vv
vars == <<objects, pending, restored, listed, vv>>

Init ==
  /\ objects = {"prefix", "suffix"}
  /\ pending = {"prefix", "suffix"}
  /\ restored = FALSE
  /\ listed = "none"
  /\ vv = 0

Merge ==
  /\ "block" \notin objects
  /\ objects' = objects \cup {"block"}
  /\ UNCHANGED <<pending, restored, listed, vv>>

\* The covering block passes the at-or-below test for the cached head.
\* One deletion per input in this pass, with no later compaction pass.
Delete(s) ==
  /\ "block" \in objects
  /\ s \in objects \cap pending
  /\ pending' = pending \ {s}
  /\ objects' = objects \ {s}
  /\ UNCHANGED <<restored, listed, vv>>

\* Give the splitting alternative even an atomic boundary repair
\* and status publication. No reader runs until the status is back.
Restore ==
  /\ ~restored
  /\ restored' = TRUE
  /\ objects' = IF Split THEN objects \cup {"prefix"} ELSE objects
  /\ UNCHANGED <<pending, listed, vv>>

\* All bytes agree at equal seqs. Look for the first segment that
\* contains the next missing operation. The suffix starts above 8.
ListNext ==
  /\ restored /\ vv < 8 /\ listed = "none"
  /\ "prefix" \in objects \/ (Cross /\ "block" \in objects)
  /\ listed' = IF "prefix" \in objects THEN "prefix" ELSE "block"
  /\ UNCHANGED <<objects, pending, restored, vv>>

Fetch ==
  /\ listed # "none"
  /\ listed' = "none"
  /\ IF listed \notin objects
     THEN UNCHANGED vv    \* 404, relist
     ELSE vv' = IF End(listed) > 8 THEN 8 ELSE End(listed)
  /\ UNCHANGED <<objects, pending, restored>>

Read == ListNext \/ Fetch
Next == Merge \/ (\E s \in objects : Delete(s)) \/ Restore \/ Read
Spec == Init /\ [][Next]_vars /\ WF_vars(Restore) /\ WF_vars(Read)
Capped == vv <= 8
Present == "prefix" \in objects \/ "block" \in objects
CatchUp == <> (vv = 8)
=============================================================================

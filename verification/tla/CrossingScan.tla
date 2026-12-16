------------------------- MODULE CrossingScan --------------------------
EXTENDS Naturals, FiniteSets

\* Fix operation 1002. All three names end at 1008 and sort by start.
\* X = 1002..1008, B = 999..1008, Y = 993..1008. Y merges X and
\* earlier inputs, using a listing taken before a delayed B arrived.
\* B agrees through 1001 but differs at 1002. Only "known" has
\* independent evidence of which operation belongs there.
CONSTANTS Scenario, Policy, Truth
X == 1002
Y == 993
B == 999
Value(s) == IF s = B THEN "b" ELSE "x"
MinName(ss) == CHOOSE a \in ss : \A b \in ss : a <= b
MaxName(ss) == CHOOSE a \in ss : \A b \in ss : a >= b

\* Model successful pages and GETs. Either the reader can already
\* use end 1008, or a proposed rule lets it inspect a crossing
\* segment and use just the prefix through restored head 1002.
VARIABLES live, stage, cursor, seen, passes, outcome
vars == <<live, stage, cursor, seen, passes, outcome>>

Init ==
  /\ live = IF Scenario = "single" THEN {B} ELSE {B, X}
  /\ stage = IF Scenario = "pages" THEN "merge" ELSE "static"
  /\ cursor = 0 /\ seen = {} /\ passes = 0 /\ outcome = "pending"

Merge ==
  /\ stage = "merge"
  /\ live' = live \cup {Y} /\ stage' = "delete"
  /\ UNCHANGED <<cursor, seen, passes, outcome>>

\* All inputs have smaller span. A stricter candidate requires
\* the witness to sort AFTER the segment being deleted too.
Delete ==
  /\ stage = "delete"
  /\ live' = IF Policy = "forward" THEN live ELSE live \ {X}
  /\ stage' = "done"
  /\ UNCHANGED <<cursor, seen, passes, outcome>>

\* The first 999 names are singletons through 998 and a segment
\* 999..1001. Removing the seven early inputs of 993..1008 leaves
\* 992. In static cases there is no page boundary among the names.
Split == Scenario = "pages" /\ stage # "done" /\ Policy # "atomic"
Goal == IF Policy = "twice" THEN 2 ELSE 1
Visit ==
  /\ passes < Goal
  /\ LET rest == {s \in live : s > cursor}
         more == cursor = 0 /\ Split /\ Cardinality(rest) > 1
         page == IF more THEN {MinName(rest)} ELSE rest
     IN /\ seen' = seen \cup page
        /\ cursor' = IF more THEN MinName(rest) ELSE 0
        /\ passes' = IF more THEN passes ELSE passes + 1
  /\ UNCHANGED <<live, stage, outcome>>

Decide ==
  /\ passes = Goal /\ outcome = "pending"
  /\ LET values == {Value(s) : s \in seen}
     IN outcome' =
          IF seen = {} THEN "wait"
          ELSE CASE Policy = "first" -> Value(MinName(seen))
                 [] Policy = "last" -> Value(MaxName(seen))
                 [] Policy = "known" ->
                      IF Truth \in values THEN Truth ELSE "wait"
                 [] OTHER ->
                      IF values = {"x", "b"} THEN "conflict"
                      ELSE Value(MinName(seen))
  /\ UNCHANGED <<live, stage, cursor, seen, passes>>

Read == Visit \/ Decide
Next == Merge \/ Delete \/ Read
Spec == Init /\ [][Next]_vars /\ WF_vars(Read)

Safe == outcome \in {"pending", "wait", "conflict", Truth}
Survives == \E s \in live : Value(s) = Truth
Answered == <> (outcome = Truth)
Detected == <> (outcome = "conflict")
Stopped == <> (outcome # "pending")
Waiting == <> (outcome = "wait")
=======================================================================

----------------------- MODULE BackfillRows ------------------------
EXTENDS Naturals

\* A full-log reader lacks history through its snapshot. A backfill
\* opens 1..2. Study what it does with 2. Bit 0 means present.
\* Bits 1 and 2 record omissions of consistent inline content from
\* two different actions. Assume all forms are of the same operation.
CONSTANTS Policy, Scenario
VARIABLES phase, first, history, waiting, vv, route, aborted
vars == <<phase, first, history, waiting, vv, route, aborted>>

\* In "cross" the reader may inspect a segment across head 1.
\* Operation 2 has never been announced. Otherwise head = 2. In "missing"
\* and "covered" no row of 2 is stored yet. The other cases keep 2
\* waiting for the clock, testing two possible representations.
InHead == Scenario # "cross"
ClockWait == Scenario \in {"wait", "both", "plain"}
Old == IF Scenario = "plain" THEN {0} ELSE {0, 2}
Incoming == IF Scenario = "plain" THEN {0} ELSE {0, 1}

Init ==
  /\ phase = "list" /\ first = FALSE
  /\ vv = IF Scenario = "covered" THEN 2 ELSE 1
  /\ history = IF Scenario = "both" THEN Old ELSE {}
  /\ waiting = IF ClockWait THEN Old ELSE {}
  /\ route = "none" /\ aborted = FALSE

\* Pick the table before starting the store transaction. Only "stale"
\* relies on that choice at commit.
Fetch ==
  /\ phase = "list"
  /\ phase' = "fetched"
  /\ route' = IF waiting # {} THEN "waiting" ELSE "history"
  /\ UNCHANGED <<first, history, waiting, vv, aborted>>

Abort ==
  /\ phase = "fetched" /\ ~aborted
  /\ aborted' = TRUE /\ phase' = "list" /\ route' = "none"
  /\ UNCHANGED <<first, history, waiting, vv>>

\* One short transaction. "all" inserts even a suffix past the head.
\* "head" inserts the announced suffix even when it is still waiting.
\* "covered" ignores every uncovered row, even one we already hold.
\* "one" and "join" update only op if both exist. "current" updates every
\* existing copy. "existing" never fills a missing op row for 2.
Store ==
  /\ phase = "fetched"
  /\ phase' = "done" /\ first' = TRUE
  /\ LET admit == Policy = "all" \/ InHead
         toLog == CASE Policy \in {"all", "head"} -> admit
                    [] Policy = "stale" -> InHead /\ route = "history"
                    [] Policy = "covered" -> vv = 2
                    [] Policy = "existing" -> history # {}
                    [] OTHER -> InHead /\ (vv = 2 \/ history # {})
         toWait == CASE Policy = "stale" -> route = "waiting"
                     [] Policy = "covered" -> FALSE
                     [] Policy \in {"one", "join"} ->
                         waiting # {} /\ history = {}
                     [] OTHER -> InHead /\ waiting # {}
         reduced == history \cup waiting \cup Incoming
     IN /\ history' = IF toLog THEN reduced ELSE history
        /\ waiting' = IF toWait THEN reduced ELSE waiting
  /\ UNCHANGED <<vv, route, aborted>>

\* When the clock admits 2, install the waiting bytes and remove
\* deferred in the same transaction. "join" reconciles the two
\* copies at promotion instead of keeping them in sync throughout.
Retry ==
  /\ InHead /\ vv = 1 /\ waiting # {}
  /\ vv' = 2 /\ waiting' = {}
  /\ history' = IF Policy = "join" THEN waiting \cup history ELSE waiting
  /\ UNCHANGED <<phase, first, route, aborted>>

Next == Fetch \/ Abort \/ Store \/ Retry
Spec == Init /\ [][Next]_vars /\ WF_vars(Next)

\* Checking stronger candidate obligations separately is intentional.
Exportable == history = {} \/ InHead
NoNewHistory == history = {} \/ vv = 2 \/ Scenario = "both"
NoNewWait == waiting = {} \/ ClockWait
NoStaleWait == waiting = {} \/ vv = 1
CoveredStored == (phase = "done" /\ vv = 2) => history # {}
Reduced == (phase = "done" /\ ClockWait) =>
             history \cup waiting = Old \cup Incoming
Consistent == history = {} \/ waiting = {} \/ history = waiting
Finished == <>[](first /\ (~ClockWait \/ vv = 2))
===================================================================

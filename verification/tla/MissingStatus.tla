------------------------- MODULE MissingStatus -------------------------
EXTENDS Naturals

\* One established writer has locally recorded announcements 1..2.
\* Its third durable operation is still in op. Each segment holds one
\* operation. Seq 3 is cut. All operations at the same seq agree. The directory is
\* intact but the status is missing. No further outside loss.
CONSTANTS Scene, Rule
Kept == IF Scene \in {"transit", "middle", "tail"} THEN {3} ELSE 1..3
LostReply == Scene \in {"reply", "raise", "retire"}
Before == IF LostReply \/ Scene \in {"lost", "repair"} THEN 3 ELSE 2
WasRetired == Scene \in {"unseen", "known", "retire"}
Remembered == Scene = "known"

VARIABLES phase, objects, head, retired, restarted, rival
vars == <<phase, objects, head, retired, restarted, rival>>

Init ==
  /\ phase = "read" /\ head = 0 /\ retired = FALSE
  /\ restarted = FALSE /\ rival = FALSE
  /\ objects \in CASE Scene = "middle" -> {{2}}
                   [] Scene \in {"tail", "repair"} -> {{1, 3}}
                   [] LostReply -> {1..3}
                   [] Scene \in {"lost", "unseen", "known"} ->
                        {1..2}
                   [] OTHER -> SUBSET (1..3)

\* In this model 0 denotes absence. No one writes a head of zero.
\* A nonzero status read after a crash already covers our log
\* through its head unless a deliberately bad policy created it.
Read ==
  /\ phase = "read"
  /\ phase' =
      IF retired \/ (Remembered /\ Rule # "forget") THEN "stopped"
      ELSE IF head = 3 THEN "done"
      ELSE IF head = 2 THEN "send"
      ELSE IF Rule = "rush" THEN "create"
      ELSE IF Rule = "wait" THEN "wait"
      ELSE "inspect"
  /\ UNCHANGED <<objects, head, retired, restarted, rival>>

\* Compare listing the whole prefix with checking just seq 2, or
\* only asking if *some* segment ends at or above 2.
Required ==
  CASE Rule = "tail" -> {2}
    [] Rule = "end" -> IF objects \cap {2, 3} = {} THEN {2} ELSE {}
    [] Rule = "stage" -> 1..3
    [] OTHER -> 1..2

Inspect ==
  /\ phase = "inspect"
  /\ LET missing == Required \ objects
     IN IF missing = {} THEN /\ phase' = "create" /\ UNCHANGED objects
        ELSE IF ~(missing \subseteq Kept)
             THEN /\ phase' = "new" /\ UNCHANGED objects
             ELSE /\ \E i \in missing : objects' = objects \cup {i}
                  /\ UNCHANGED phase
  /\ UNCHANGED <<head, retired, restarted, rival>>

\* A restorer saw the lost head of 3, live or retired. The original
\* writer's status response was lost. All three segments survive.
Restore ==
  /\ Scene \in {"retire", "raise"} /\ head = 0
  /\ head' = 3 /\ retired' = (Scene = "retire")
  /\ rival' = TRUE
  /\ UNCHANGED <<phase, restarted, objects>>

\* If-None-Match: * or a deliberately unconditional replacement.
\* A matching 3 is confirmed only after checking the old prefix.
Create ==
  /\ phase = "create"
  /\ IF head # 0 /\ Rule # "overwrite"
     THEN /\ phase' = "read" /\ UNCHANGED <<head, retired>>
     ELSE /\ phase' = "record" /\ retired' = FALSE
          /\ head' = IF 3 \in objects /\ Rule \notin {"recorded", "overwrite"}
                     THEN 3 ELSE 2
  /\ UNCHANGED <<objects, restarted, rival>>

\* Recording and pruning are abstract. A restart re-reads any
\* successful status and never drops the pending third operation.
Record ==
  /\ phase = "record"
  /\ phase' = IF head = 3 THEN "done" ELSE "send"
  /\ UNCHANGED <<objects, head, retired, restarted, rival>>

Send ==
  /\ phase = "send"
  /\ objects' = objects \cup {3} /\ phase' = "announce"
  /\ UNCHANGED <<head, retired, restarted, rival>>

\* A retirement may land just after recreating the status. If the
\* writer tries to raise it again, its conditional update then fails.
Retire ==
  /\ Scene = "repair" /\ head > 0 /\ ~retired
  /\ retired' = TRUE
  /\ UNCHANGED <<phase, objects, head, restarted, rival>>

Announce ==
  /\ phase = "announce"
  /\ IF retired THEN /\ phase' = "read" /\ UNCHANGED head
                ELSE /\ head' = 3 /\ phase' = "record"
  /\ UNCHANGED <<objects, retired, restarted, rival>>

Restart ==
  /\ ~restarted /\ phase \in {"inspect", "create", "record", "announce"}
  /\ restarted' = TRUE /\ phase' = "read"
  /\ UNCHANGED <<objects, head, retired, rival>>

Work == Read \/ Inspect \/ Create \/ Record \/ Send \/ Announce
Next == Work \/ Restore \/ Retire \/ Restart
Spec == Init /\ [][Next]_vars /\ WF_vars(Work)

\* Covered and TailCovered test the segments that exist now.
\* Historical also compares against a status this writer cannot
\* necessarily observe. It is a stronger target to test.
Covered == 1..head \subseteq objects
TailCovered == head = 0 \/ 2 \in objects
NoOverwrite == rival => (head = 3 /\ retired = (Scene = "retire"))
RivalRetired == (rival /\ Scene = "retire") => retired
KnownFinal == Remembered => (head = 0 \/ retired)
Historical == head = 0 \/ (Before <= head /\ (WasRetired => retired))
RetirementKeepsHead == retired => Before <= head
Complete == <> (phase = "done" /\ head = 3)
Recovered == <> (head = 3 /\ (phase = "done" \/
                               (retired /\ phase = "stopped")))
Switched == <> (phase = "new" /\ head = 0)
Settled == <> (IF Remembered \/ retired THEN phase = "stopped"
               ELSE IF 1..2 \subseteq (Kept \cup objects)
                    THEN phase = "done" /\ head = 3
                    ELSE phase = "new" /\ head = 0)
======================================================================

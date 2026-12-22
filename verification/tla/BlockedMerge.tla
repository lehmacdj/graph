------------------------- MODULE BlockedMerge -------------------------
EXTENDS Naturals

\* An unfinished union on a device that must rejoin, when part of the
\* union can't be sent. RetiredMerge.tla has the case without obstacles.
\*
\* B retired A at 1 in the target and removed A:1. A merged its graph
\* before it saw this. Its log holds A:1, A:2 and C:1, another device's
\* operation. A then wrote A:3. The user has asked A to rejoin.
\*
\* Rule is what comes first:
\*   text    a new id N at once, for all that A didn't record as sent
\*   head    a new id at once, for what is above the retired head
\*   finish  the whole union under the old ids, then a new id
\*   park    a new id at once, for A:3 alone. The union goes on under
\*           the old ids. A proposal, not in the specification.
\* Fault is one obstacle:
\*   own, foreign  the file of A:2's or C:1's blob can't be read
\*   invalid       A:2 is invalid, so A stops all its uploads
\*   unknown       this program doesn't understand A:2
\*   diffA, diffC  the target holds another A:2 or C:1, announced
\* Help:
\*   none     the obstacle stays
\*   fix      the user makes the file readable, or upgrades
\*   late     another holder restores A through 2, once A is N
\*   replace  A rebuilds, and takes the target's C:1
\*   blind    a rival operation counts as sent. A broken rule
\*   match    a rival A:2 splits after the last operation that agrees
CONSTANTS Rules, Faults, Help
VARIABLES rule, fault, a, c, job, read, kept, sent, crashed, helped
vars == <<rule, fault, a, c, job, read, kept, sent, crashed, helped>>

\* a and c are A:2 and C:1 in the target. 0 absent, 1 uploaded,
\* 2 announced, 3 a rival announced instead.
\* read is a boundary not yet acted on, lost in a crash. kept is the
\* last seq left under A. sent is what N announced, by A's old seqs.
None == 4
New == kept # None

Init ==
  /\ rule \in Rules /\ fault \in Faults
  /\ a = IF fault = "diffA" THEN 3 ELSE 0
  /\ c = IF fault = "diffC" THEN 3 ELSE 0
  /\ job = TRUE /\ read = None /\ kept = None /\ sent = {}
  /\ crashed = FALSE /\ helped = FALSE

\* Who sends the union's operations of A.
Whole == IF New THEN rule = "park" ELSE rule = "finish"
Sendable == /\ fault # "invalid"
            /\ fault \in {"own", "unknown"} => helped

StageA ==
  /\ job /\ Whole /\ a = 0 /\ Sendable /\ a' = 1
  /\ UNCHANGED <<rule, fault, c, job, read, kept, sent, crashed, helped>>

StageC ==
  /\ job /\ (Whole \/ New) /\ c = 0
  /\ fault # "invalid" /\ (fault = "foreign" => helped)
  /\ c' = 1
  /\ UNCHANGED <<rule, fault, a, job, read, kept, sent, crashed, helped>>

\* A union uploads the whole log before it raises any head.
There(x) == x \in {1, 2} \/ (x = 3 /\ Help = "blind")
RaiseA ==
  /\ Whole /\ a = 1 /\ There(c) /\ a' = 2
  /\ UNCHANGED <<rule, fault, c, job, read, kept, sent, crashed, helped>>
RaiseC ==
  /\ c = 1 /\ (IF Whole THEN a # 1 /\ There(a) ELSE New) /\ c' = 2
  /\ UNCHANGED <<rule, fault, a, job, read, kept, sent, crashed, helped>>

Finish ==
  /\ job /\ (New \/ Whole)
  /\ c = 2 \/ (c = 3 /\ (Help = "blind" \/ helped))
  /\ Whole => a # 1 /\ There(a)
  /\ job' = FALSE
  /\ UNCHANGED <<rule, fault, a, c, read, kept, sent, crashed, helped>>

Read ==
  /\ ~New /\ read = None /\ (rule = "finish" => ~job)
  /\ read' = CASE rule = "text" -> 0
                [] rule = "head" ->
                     IF a < 2 \/ (a = 3 /\ Help = "match") THEN 1 ELSE 2
                [] OTHER -> 2
  /\ UNCHANGED <<rule, fault, a, c, job, kept, sent, crashed, helped>>

\* A program can't renumber an operation that it doesn't understand.
Rejoin ==
  /\ read # None /\ (read >= 2 \/ fault # "unknown" \/ helped)
  /\ kept' = read /\ read' = None
  /\ UNCHANGED <<rule, fault, a, c, job, sent, crashed, helped>>

\* In seq order. The same obstacle holds A:2 back under its new id.
Send ==
  /\ New /\ fault # "invalid"
  /\ \E i \in ((kept + 1)..3) \ sent :
       /\ \A j \in (kept + 1)..(i - 1) : j \in sent
       /\ (i = 2 => Sendable) /\ sent' = sent \cup {i}
  /\ UNCHANGED <<rule, fault, a, c, job, read, kept, crashed, helped>>

Assist ==
  /\ ~helped /\ helped' = TRUE
  /\ \/ Help = "fix" /\ a' = a
     \/ Help = "late" /\ New /\ a < 2 /\ a' = 2
     \/ Help = "replace" /\ New /\ c = 3 /\ a' = a
  /\ UNCHANGED <<rule, fault, c, job, read, kept, sent, crashed>>

Crash ==
  /\ ~crashed /\ crashed' = TRUE /\ read' = None
  /\ UNCHANGED <<rule, fault, a, c, job, kept, sent, helped>>

Work == StageA \/ StageC \/ RaiseA \/ RaiseC \/ Finish \/ Read \/
        Rejoin \/ Send \/ Assist
Spec == Init /\ [][Work \/ Crash]_vars /\ WF_vars(Work)

\* No edit is announced under both ids.
Once == ~(1 \in sent \/ (a = 2 /\ 2 \in sent))
\* B's removal names A:1 and so misses it under N.
BRemoves == 1 \notin sent
\* The same, had C:1 removed A:2 before the merge.
CRemoves == ~(c = 2 /\ 2 \in sent)
\* A finished union announced the operations of A's own log.
Honest == job \/ (c = 2 /\ (kept \in {2, None} => a = 2))

Rejoined == <>New
\* A's edits after the merge reach the others.
Fresh == <>(3 \in sent)
Complete == <>(~job /\ c = 2 /\ (a = 2 \/ 2 \in sent) /\ 3 \in sent)
Settled == <>(~job /\ 3 \in sent)
========================================================================

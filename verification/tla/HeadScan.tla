---------------------------- MODULE HeadScan ----------------------------
EXTENDS Naturals

\* A reader compares everything it finds for seq 10 of one device while
\* the head rises 16, 32, 64 and compactors merge behind it.
\*   X  1..16  original    T1 17..32  later upload
\*   Y  1..32  original    T2 33..64  later upload
\*   W  1..64  original    B  10..16  conflicting upload
\*                         Z  10..64  conflicting upload
\* Candidate reader, not an adopted rule. A page returns all live names
\* whose ends lie in a range, as Scan.Grouped assumes. GroupScan checks
\* how a reader gets such pages from truncated listings.
\*
\* Policy, for a reader that knows head H and skips names above it:
\*   once     stops when it has checked through the first H
\*   listing  reads the status again, and compares it with the end of
\*            its listing, which may be past names it skipped
\*   relist   counts only what it checked, and lists again from H + 1
\*   keep     keeps the skipped names and fetches them when H rises
\*   cross    also opens names that start at or below H and end above
\*            it, uses them through H, and lists the whole prefix
CONSTANTS Scenario, Policy
Segs == {"X", "Y", "W", "T1", "T2", "B", "Z"}
Start(s) == CASE s \in {"X", "Y", "W"} -> 1
              [] s \in {"B", "Z"} -> 10
              [] s = "T1" -> 17
              [] s = "T2" -> 33
End(s) == CASE s \in {"X", "B"} -> 16
            [] s \in {"Y", "T1"} -> 32
            [] s \in {"W", "T2", "Z"} -> 64
Conflicting == {"B", "Z"}
Value(s) == CASE s \in {"X", "Y", "W"} -> "x"
              [] s \in Conflicting -> "b"
              [] OTHER -> "other"

\* cursor: names ending below it are dealt with. todo: names to fetch.
\* kept: skipped names. checked: names opened since the last restart.
\* top: the highest head so far, which a slow pass may still go by.
VARIABLES live, ever, head, top, again, phase, known, cursor, todo, kept,
          checked, outcome
bucket == <<live, ever, head, top, again>>
reader == <<phase, known, cursor, todo, kept, checked, outcome>>
vars == <<bucket, reader>>

\* "fallen": 1..16 was merged into Y, then the status was lost and
\* restored at 16. No head falls after the scan begins.
\* "falls": an old status of 16 is copied back once, at any time.
Init ==
  /\ live = IF Scenario = "fallen" THEN {"Y", "B"} ELSE {"X"}
  /\ ever = IF Scenario = "fallen" THEN {"X", "T1", "Y", "B"} ELSE {"X"}
  /\ head = 16 /\ again = FALSE
  /\ top = IF Scenario = "fallen" THEN 32 ELSE 16
  /\ phase = "status" /\ known = 0 /\ cursor = 1
  /\ todo = {} /\ kept = {} /\ checked = {} /\ outcome = "pending"

Put(s) ==
  /\ live' = live \cup {s} /\ ever' = ever \cup {s}
  /\ UNCHANGED <<head, top, again, reader>>

Upload == \E s \in {"T1", "T2", "B", "Z"} \ ever :
  /\ s = "T2" => top = 32
  /\ Put(s)

Announce ==
  /\ \/ head = 16 /\ "T1" \in ever /\ head' = 32
     \/ head = 32 /\ "T2" \in ever /\ head' = 64
  /\ top' = IF head' > top THEN head' ELSE top
  /\ UNCHANGED <<live, ever, again, reader>>

\* It happens at the top, so the head can rise again afterwards.
Fall ==
  /\ Scenario = "falls" /\ head > 16 /\ head = top /\ ~again
  /\ head' = 16 /\ again' = TRUE
  /\ UNCHANGED <<live, ever, top, reader>>

\* A compactor opened its inputs at some earlier time.
Merge == \E s \in {"Y", "W"} \ ever :
  /\ End(s) <= top
  /\ s = "W" => "T2" \in ever
  /\ Put(s)

\* A slow pass writes Y once more after W replaced it.
MergeAgain ==
  /\ Scenario = "rise" /\ "Y" \in ever \ live /\ ~again
  /\ live' = live \cup {"Y"} /\ again' = TRUE
  /\ UNCHANGED <<ever, head, top, reader>>

\* The witness has a larger span and the same operations, ends at or
\* after the deleted name and at or below the head. It may be gone.
Delete == \E s \in live \ Conflicting :
  /\ \E w \in ever \cap {"Y", "W"} :
       /\ Start(w) <= Start(s) /\ End(s) <= End(w) /\ w # s
       /\ End(w) - Start(w) > End(s) - Start(s) /\ End(w) <= top
  /\ live' = live \ {s}
  /\ UNCHANGED <<ever, head, top, again, reader>>

Through(c, h) == IF Policy = "cross" THEN c = 65 ELSE c > h
Wanted(s, h) == IF Policy = "cross" THEN Start(s) <= h ELSE End(s) <= h

ReadStatus ==
  /\ phase = "status"
  /\ known' = IF Policy = "once" /\ cursor > 1 THEN known ELSE head
  /\ todo' = {s \in kept : Wanted(s, known')}
  /\ kept' = kept \ todo'
  /\ phase' = IF todo' # {} THEN "fetch"
              ELSE IF Through(cursor, known') THEN "decide" ELSE "list"
  /\ UNCHANGED <<bucket, cursor, checked, outcome>>

\* The end of a page is arbitrary. 65 stands for the end of the prefix.
List ==
  /\ phase = "list"
  /\ \E d \in {17, 33, 65} :
       LET page == {s \in live : cursor <= End(s) /\ End(s) < d}
       IN /\ d > cursor
          /\ todo' = {s \in page : Wanted(s, known)}
          /\ kept' = IF Policy = "keep" THEN kept \cup (page \ todo')
                     ELSE {}
          /\ cursor' = IF Policy = "relist" /\ d > known + 1
                       THEN known + 1 ELSE d
  /\ phase' = "fetch"
  /\ UNCHANGED <<bucket, known, checked, outcome>>

\* A name that is gone restarts the scan and drops what it checked.
Fetch ==
  /\ phase = "fetch"
  /\ todo' = {}
  /\ IF todo \subseteq live
     THEN /\ checked' = checked \cup todo
          /\ phase' = IF Through(cursor, known) THEN "status"
                      ELSE "list"
          /\ UNCHANGED <<cursor, kept>>
     ELSE /\ checked' = {} /\ kept' = {} /\ cursor' = 1
          /\ phase' = "status"
  /\ UNCHANGED <<bucket, known, outcome>>

Decide ==
  /\ phase = "decide"
  /\ outcome' = LET vals == {Value(s) : s \in checked} \ {"other"}
                IN IF vals = {} THEN "missing"
                   ELSE IF vals = {"x", "b"} THEN "conflict"
                   ELSE CHOOSE v \in vals : TRUE
  /\ phase' = "done"
  /\ UNCHANGED <<bucket, known, cursor, todo, kept, checked>>

Read == ReadStatus \/ List \/ Fetch \/ Decide
Next == Upload \/ Announce \/ Fall \/ Merge \/ MergeAgain \/ Delete \/ Read
Spec == Init /\ [][Next]_vars /\ WF_vars(Read)

Safe == outcome \in {"pending", "x", "conflict"}
\* "missing" is a gap that the reader sees. This is the silent error.
NotFooled == outcome # "b"
\* An original segment within the top survives at every moment.
Covered == \E s \in live : Value(s) = "x" /\ End(s) <= top
Halts == <>(outcome # "pending")
\* Its violation shows a reader that relied on a merged segment alone.
NoLate == ~(outcome = "x" /\ checked \cap {"X", "Y"} = {})
\* A conflict that no segment within the head shows.
NoNeedlessStop ==
  outcome = "conflict" =>
    \E s \in checked : Value(s) = "b" /\ End(s) <= known
=========================================================================

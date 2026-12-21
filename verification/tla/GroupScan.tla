--------------------------- MODULE GroupScan ---------------------------
EXTENDS Naturals, FiniteSets

\* Fix one device and target seq 12. Names are positive integers in
\* ascending key order (padded segment end, then start, then tag).
\*   name  range    end  span  at 12  origin
\*    1 P1 1..4       4     4  other  ordinary earlier upload
\*    2 P2 5..6       6     2  other  ordinary earlier upload
\*    3 P3 7..8       8     2  other  ordinary earlier upload
\*    4 P4 9..10     10     2  other  ordinary earlier upload
\*    5 E  1..12     12    12  x      delayed or resplit upload
\*    6 B0 11..13    13     3  b      conflicting upload (earlier case)
\*    7 X0 12..13    13     2  x      initial upload (earlier case)
\*    8 Z  1..16     16    16  x      level-1 16^1 compactor block
\*    9 Y  9..16     16     8  x      delayed or resplit upload
\*   10 B1 10..16    16     7  b      conflicting upload
\*   11 B2 11..16    16     6  b      conflicting upload (oversized)
\*   12 X  12..16    16     5  x      initial rightmost upload
\*   13 S  13..16    16     4  other  delayed or resplit suffix upload
\*   14 W  1..256   256   256  x      level-2 16^2 compactor block
\*
\* Candidate reader, not an adopted rule. The reader advances only
\* across complete groups of names with the same padded segment end.
\* On a truncated page it drops the trailing end group and lists again
\* after (end - 1) dot. If an entire truncated page has one end, it
\* surfaces a stall instead of continuing by last name.
\*
\* Model vs compaction. Every trace is a projection onto seq 12 and
\* the listed names, not a full compactor build. Z and W abstract
\* other inputs (such as 11 and 17..256) and assume a pass opened its
\* inputs before conflicting uploads landed. E, Y, and S are ordinary
\* delayed or resplit uploads, not 16^k compactor outputs. PageSize
\* scales down the provider page limit, so oversized and transient
\* stalls test the stall rule given a full single-end page rather than
\* claiming ordinary single-writer traffic fills 1000 keys at one end.
CONSTANTS Scenario, Mode, WitnessRule, PageSize

P1 == 1
P2 == 2
P3 == 3
P4 == 4
E  == 5
B0 == 6
X0 == 7
Z  == 8
Y  == 9
B1 == 10
B2 == 11
X  == 12
S  == 13
W  == 14
Truth == "x"

Start(s) ==
  CASE s \in {P1, E, Z, W} -> 1
    [] s = P2 -> 5
    [] s = P3 -> 7
    [] s \in {P4, Y} -> 9
    [] s = B1 -> 10
    [] s \in {B0, B2} -> 11
    [] s \in {X0, X} -> 12
    [] s = S  -> 13
    [] OTHER  -> 0

End(s) ==
  CASE s = P1 -> 4
    [] s = P2 -> 6
    [] s = P3 -> 8
    [] s = P4 -> 10
    [] s = E  -> 12
    [] s \in {B0, X0} -> 13
    [] s \in {Z, Y, B1, B2, X, S} -> 16
    [] s = W  -> 256
    [] OTHER  -> 0

Span(s) == End(s) - Start(s) + 1
BadSegs == {B0, B1, B2}
Orig(s) == s \notin BadSegs
Covers(s, q) == Start(s) <= q /\ q <= End(s)

Value(s) ==
  IF ~Covers(s, 12) THEN "other"
  ELSE IF s \in BadSegs THEN "b"
  ELSE Truth

Good(s) == Value(s) = Truth
Vals(ss) == {Value(s) : s \in ss} \ {"other"}
MinName(ss) == CHOOSE a \in ss : \A b \in ss : a <= b
MaxName(ss) == CHOOSE a \in ss : \A b \in ss : a >= b
FirstK(ss, k) == {s \in ss : Cardinality({t \in ss : t < s}) < k}

InitLive ==
  CASE Scenario = "boundary"  -> {P1, B1, X}
    [] Scenario = "earlier"   -> {P1, B0, X0}
    [] Scenario = "oversized" -> {B1, B2, X}
    [] Scenario = "transient" -> {P1, P2, B1, X}
    [] Scenario = "complete"  -> {P1, P2, P3, P4, B1, X}
    [] Scenario = "dynamic"   -> {P1, P2, P3, P4, X}

Inserts ==
  CASE Scenario = "boundary"  -> {Z}
    [] Scenario = "earlier"   -> {E, S}
    [] Scenario = "oversized" -> {Z}
    [] Scenario = "transient" -> {Y, Z, W}
    [] Scenario = "complete"  -> {Y, Z, W}
    [] Scenario = "dynamic"   -> {B1, Y, Z, W}

\* P2..P4 stay static to keep the state space compact. P1 may be
\* deleted once a larger block covers 1..4, exercising Page 1 404s.
Deletable == {P1, X0, X, Y, Z}

\* ever tracks every name ever live, so stale compactors may justify
\* a deletion with a witness already deleted by a newer pass. reput
\* lets a slow 16^1 compactor put Z back once after W deleted Z.
\* afterEnd models start-after "(afterEnd)." (0 means before end 1).
\* afterName models start-after a concrete name in naive and unsafe
\* fallback controls. seen keeps the seq 12 values fetched so far.
VARIABLES live, ever, reput, phase, afterEnd, afterName, listed,
          nextEnd, nextName, finishAfterFetch, seen, outcome
vars == <<live, ever, reput, phase, afterEnd, afterName, listed,
          nextEnd, nextName, finishAfterFetch, seen, outcome>>

Init ==
  /\ live = InitLive
  /\ ever = InitLive
  /\ reput = FALSE
  /\ phase = "list"
  /\ afterEnd = 0
  /\ afterName = 0
  /\ listed = {}
  /\ nextEnd = 0
  /\ nextName = 0
  /\ finishAfterFetch = FALSE
  /\ seen = {}
  /\ outcome = "pending"

Insert(s) ==
  /\ s \notin ever
  /\ live' = live \cup {s}
  /\ ever' = ever \cup {s}
  /\ UNCHANGED <<reput, phase, afterEnd, afterName, listed, nextEnd,
                 nextName, finishAfterFetch, seen, outcome>>

\* A slow 16^1 compactor may re-upload Z after W deleted Z.
Reput ==
  /\ Z \in (ever \ live)
  /\ ~reput
  /\ live' = live \cup {Z}
  /\ reput' = TRUE
  /\ UNCHANGED <<ever, phase, afterEnd, afterName, listed, nextEnd,
                 nextName, finishAfterFetch, seen, outcome>>

\* Every seq in a deleted segment needs an original witness in ever
\* with strictly larger span. Under "sameOrLater", each witness must
\* also have the same or a later segment end. In "earlier", deleting
\* X0 (12..13) requires both E (1..12) for 12 and S (13..16) for 13.
WitnessFor(y, s, q) ==
  /\ Orig(y)
  /\ Covers(y, q)
  /\ Span(y) > Span(s)
  /\ (WitnessRule = "rankOnly" \/ End(s) <= End(y))

CanDelete(s) ==
  /\ s \in Deletable
  /\ \A q \in Start(s)..End(s) : \E y \in ever : WitnessFor(y, s, q)

Delete(s) ==
  /\ CanDelete(s)
  /\ live' = live \ {s}
  /\ UNCHANGED <<ever, reput, phase, afterEnd, afterName, listed,
                 nextEnd, nextName, finishAfterFetch, seen, outcome>>

List ==
  /\ phase = "list"
  /\ LET rest == {s \in live : End(s) > afterEnd /\ s > afterName}
     IN IF rest = {}
        THEN /\ phase' = "decide"
             /\ UNCHANGED <<afterEnd, afterName, listed, nextEnd,
                            nextName, finishAfterFetch, outcome>>
        ELSE LET page  == FirstK(rest, PageSize)
                 trunc == Cardinality(rest) > PageSize
                 lo    == End(MinName(page))
                 hi    == End(MaxName(page))
             IN IF ~trunc
                THEN /\ listed' = page
                     /\ nextEnd' = afterEnd
                     /\ nextName' = afterName
                     /\ finishAfterFetch' = TRUE
                     /\ phase' = "fetch"
                     /\ UNCHANGED <<afterEnd, afterName, outcome>>
                ELSE IF Mode = "naive"
                THEN /\ listed' = page
                     /\ nextEnd' = 0
                     /\ nextName' = MaxName(page)
                     /\ finishAfterFetch' = FALSE
                     /\ phase' = "fetch"
                     /\ UNCHANGED <<afterEnd, afterName, outcome>>
                ELSE IF lo < hi
                THEN /\ listed' = {s \in page : End(s) < hi}
                     /\ nextEnd' = hi - 1
                     /\ nextName' = 0
                     /\ finishAfterFetch' = FALSE
                     /\ phase' = "fetch"
                     /\ UNCHANGED <<afterEnd, afterName, outcome>>
                ELSE IF Mode = "unsafeOversized"
                THEN /\ listed' = page
                     /\ nextEnd' = hi - 1
                     /\ nextName' = MaxName(page)
                     /\ finishAfterFetch' = FALSE
                     /\ phase' = "fetch"
                     /\ UNCHANGED <<afterEnd, afterName, outcome>>
                ELSE /\ outcome' = "stall"
                     /\ phase' = "done"
                     /\ listed' = {}
                     /\ UNCHANGED <<afterEnd, afterName, nextEnd,
                                    nextName, finishAfterFetch>>
  /\ UNCHANGED <<live, ever, reput, seen>>

\* Open every kept segment on the page. A 404 restarts the scan.
Fetch ==
  /\ phase = "fetch"
  /\ listed' = {}
  /\ nextEnd' = 0
  /\ nextName' = 0
  /\ finishAfterFetch' = FALSE
  /\ IF listed \subseteq live
     THEN /\ seen' = seen \cup Vals(listed)
          /\ IF finishAfterFetch
             THEN /\ phase' = "decide"
                  /\ UNCHANGED <<afterEnd, afterName>>
             ELSE /\ afterEnd' = nextEnd
                  /\ afterName' = nextName
                  /\ phase' = "list"
     ELSE /\ seen' = {}
          /\ afterEnd' = 0
          /\ afterName' = 0
          /\ phase' = "list"
  /\ UNCHANGED <<live, ever, reput, outcome>>

Decide ==
  /\ phase = "decide"
  /\ outcome' =
       IF seen = {} THEN "missing"
       ELSE IF seen = {"x", "b"} THEN "conflict"
       ELSE IF Truth \in seen THEN Truth
       ELSE "b"
  /\ phase' = "done"
  /\ UNCHANGED <<live, ever, reput, afterEnd, afterName, listed,
                 nextEnd, nextName, finishAfterFetch, seen>>

Read == List \/ Fetch \/ Decide
Next == (\E s \in Inserts : Insert(s)) \/ Reput \/
        (\E s \in live : Delete(s)) \/ Read
Spec == Init /\ [][Next]_vars /\ WF_vars(Read)

RankCovered ==
  \A e \in ever : Orig(e) =>
    e \in live \/
    \A q \in Start(e)..End(e) :
      \E w \in live :
        Orig(w) /\ Covers(w, q) /\ Span(w) > Span(e)

GroupCovered ==
  \A e \in ever : Orig(e) =>
    e \in live \/
    \A q \in Start(e)..End(e) :
      \E w \in live :
        /\ Orig(w)
        /\ Covers(w, q)
        /\ Span(w) > Span(e)
        /\ End(e) <= End(w)

Found ==
  \/ Truth \in seen
  \/ (phase \in {"list", "fetch"} \/ outcome = "stall") /\
     \E w \in live : Good(w) /\ End(w) > afterEnd

Safe == outcome \in {"pending", "stall", "conflict", Truth}
Halts == <> (outcome # "pending")
Completes == <> (outcome \in {"conflict", Truth})
Detected == <> (outcome = "conflict")
========================================================================

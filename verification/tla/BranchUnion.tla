--------------------------- MODULE BranchUnion ---------------------------
EXTENDS Naturals, Sequences

\* LocalHandoff.tla with several seqs, segments that cut them differently,
\* and the own-remote check. A and its file copy B both merge into a
\* third graph. A power loss made A reuse seqs that B's copy also holds.
\* Only A's namespace is shared. The file copy and rollback precede Init.
\* 1 is common. 2 and 3 are reused suffix positions. A pair represents
\* a block. Splitting it lets us vary end order independently of tag order.
CONSTANTS Shapes, Policy, Tags
VARIABLES Shape, Tag
ASSUME Shapes \subseteq {"wide", "higher", "apart", "ties", "equal", "inside"}
       /\ Policy \in {"first", "stop", "stream"}
       /\ Tags \subseteq {"a", "b"}

NA == IF Shape = "higher" THEN 2 ELSE 3
NB == IF Shape \in {"wide", "apart", "inside"} THEN 2 ELSE 3
Byte(w, i) == IF i = 1 \/ Shape \in {"equal", "inside"} THEN "c" ELSE w
Log(w, n) == [i \in 1..n |-> Byte(w, i)]
Seg(w, l, h) == [lo |-> l, hi |-> h, val |-> Byte(w, l)]
Plan(w, n, pair) ==
  {Seg(w, 1, 1)} \cup
    (IF pair THEN {Seg(w, 2, 3)} ELSE {Seg(w, i, i) : i \in 2..n})
A == Plan("a", NA, Shape \in {"wide", "ties", "inside", "equal"})
B == Plan("b", NB, Shape \in {"higher", "equal"})
Covers(s, i) == i \in s.lo..s.hi
Has(S, w, i) == \E s \in S : Covers(s, i) /\ s.val = Byte(w, i)
Diff(S, w, n) ==
  {i \in 1..n : \E s \in S : Covers(s, i) /\ s.val # Byte(w, i)}
Missing(P, S, w) ==
  {s \in P : \E i \in s.lo..s.hi : ~Has(S, w, i)}
FirstPut(P) == CHOOSE s \in P : \A t \in P : s.lo <= t.lo

\* u is recorded uploaded_seq. ann remembers A's status write for
\* checking coverage and delivering its reply, even if the reply is lost.
VARIABLES a, b, store, kind, head, u, ann, readers
remote == <<Shape, Tag, store, kind, head, ann>>
jobs == <<a, b, u>>
vars == <<jobs, remote, readers>>
Eligible == {s \in store : s.hi <= head}
Bad == Diff(store, "a", NA)
Extra == \E s \in store : s.hi > NA
Confirmed ==
  CHOOSE k \in 0..NA :
    /\ \A i \in 1..k : Has(store, "a", i)
    /\ k = NA \/ ~Has(store, "a", k+1)
Initial(v) == [log |-> v, saw |-> FALSE]
Init ==
  /\ Shape \in Shapes /\ Tag \in Tags
  /\ a = "local" /\ b = "local" /\ u = 0 /\ ann = 0
  /\ store = {} /\ kind = "none" /\ head = 0
  /\ readers = <<Initial(<<>>), Initial(<<>>), Initial(Log("b", NB))>>

\* Compare every available overlap, including above the head, then commit.
\* Directory additions are folded into status creation.
JoinA ==
  /\ a = "local"
  /\ a' = CASE kind # "none" -> "known"
             [] Bad # {} -> "refuse"
             [] OTHER -> "start"
  /\ UNCHANGED <<b, u, remote, readers>>

JoinB ==
  /\ b = "local"
  \* Isolate reuse of an already compared crossing block.
  /\ Shape = "inside" => Seg("a", 2, 3) \in store
  /\ b' = IF Diff(store, "b", NB) = {} THEN "start" ELSE "refuse"
  /\ UNCHANGED <<a, u, remote, readers>>

\* B starts under its fresh id. No other writer ever puts B segments.
\* Resume with a fresh foreign comparison if history was interrupted.
CheckB ==
  /\ b \in {"start", "resume"}
  /\ b' = IF b = "resume" /\ Diff(store, "b", NB) # {}
          THEN "late" ELSE "send"
  /\ UNCHANGED <<a, u, remote, readers>>

\* A starts, restarts, or learns of a changed status (including a 412).
\* Full comparison, even of earlier segments. Stop at unspecified cases.
\* A matching prefix found before the first status is announced here.
CheckA ==
  /\ a \in {"start", "restart"} \/ (a \in {"send", "done"} /\ head > u)
  /\ CASE kind = "retired" ->
            /\ a' = "repair" /\ UNCHANGED <<u, head, kind, ann>>
       [] kind # "retired" /\ (Extra \/ Bad \ (1..u) # {}) ->
            /\ a' = "copy" /\ UNCHANGED <<u, head, kind, ann>>
       [] kind # "retired" /\ ~Extra /\ Bad # {} /\ Bad \ (1..u) = {} ->
            /\ a' = "low" /\ UNCHANGED <<u, head, kind, ann>>
       [] OTHER ->
            /\ head <= Confirmed
            /\ IF Confirmed > head
               THEN /\ head' = Confirmed /\ ann' = Confirmed
                    /\ kind' = "live"
                    /\ a' = "ack" /\ u' = head
               ELSE /\ u' = head /\ UNCHANGED <<head, kind, ann>>
                    /\ a' = IF head = NA THEN "done" ELSE "send"
  /\ UNCHANGED <<Shape, Tag, b, store, readers>>

\* PUTs in seq order based on the passed comparison. A racing object
\* with different bytes has another name and cannot cancel this PUT.
PutA ==
  LET todo == Missing(A, store, "a") IN
    /\ a = "send" /\ todo # {}
    /\ store' = store \cup {FirstPut(todo)}
    /\ UNCHANGED <<Shape, Tag, jobs, kind, head, ann, readers>>

PutB ==
  LET todo == Missing(B, store, "b") IN
    /\ b = "send" /\ todo # {}
    /\ store' = store \cup {FirstPut(todo)}
    /\ UNCHANGED <<Shape, Tag, jobs, kind, head, ann, readers>>

\* Conditional write. A stale A instead takes CheckA. B recomputes
\* against the current status, preserving live and never lowering.
PublishA ==
  /\ a = "send" /\ Missing(A, store, "a") = {}
  /\ head = u /\ kind # "retired"
  /\ kind' = "live" /\ head' = NA /\ ann' = NA /\ a' = "ack"
  /\ UNCHANGED <<Shape, Tag, b, store, u, readers>>

PublishB ==
  /\ b = "send" /\ Missing(B, store, "b") = {}
  /\ kind' = IF kind = "none" THEN "retired" ELSE kind
  /\ head' = IF head < NB THEN NB ELSE head
  /\ b' = "done" /\ UNCHANGED <<Shape, Tag, a, u, store, ann, readers>>

\* The reply records A's own successful proposal, never B's later raise.
Record ==
  /\ a = "ack"
  /\ u' = ann
  /\ a' = IF u' = NA THEN "done" ELSE "send"
  /\ UNCHANGED <<b, remote, readers>>

\* Engine crashes retain remote objects, local job and recorded u.
RestartA ==
  /\ a \in {"send", "ack", "done"} /\ a' = "restart"
  /\ UNCHANGED <<b, u, remote, readers>>

RestartB ==
  /\ b = "send" /\ b' = "resume"
  /\ UNCHANGED <<a, u, remote, readers>>

\* Retired repair needs a readable witness. Operations forbids giving
\* a used seq different bytes. Stop at that conflict.
\* The pending flag survives restart. No live rewrite.
Repair ==
  LET absent == {i \in 1..head : i <= NA /\ ~Has(Eligible, "a", i)}
  IN /\ a = "repair"
     /\ CASE absent = {} -> a' = "stopped" /\ UNCHANGED store
          [] absent \cap Bad # {} ->
               /\ a' = "retired-clash" /\ UNCHANGED store
          [] OTHER ->
               LET i == CHOOSE j \in absent : \A k \in absent : j <= k
               IN /\ store' = store \cup {Seg("a", i, i)}
                  /\ UNCHANGED a
     /\ UNCHANGED <<Shape, Tag, b, u, kind, head, ann, readers>>

\* One complete discovery listing, in end/start/tag order. Fetch every
\* eligible name above the starting vector. Compare even skipped bytes.
Before(s, t) ==
  \/ s.hi < t.hi
  \/ s.hi = t.hi /\ (s.lo < t.lo \/ (s.lo = t.lo /\ s.val = Tag /\ s # t))
Winner(S, i) ==
  CHOOSE s \in S : Covers(s, i) /\
    (\A t \in S : Covers(t, i) => s = t \/ Before(s, t))
Scan(log, listed) ==
  LET v == Len(log)
      S == {s \in listed : s.hi > v}
      Can(k) == \A i \in (v+1)..k : \E s \in S : Covers(s, i)
      n == CHOOSE k \in v..head : Can(k) /\ (k = head \/ ~Can(k+1))
      next == [i \in 1..n |-> IF i <= v THEN log[i] ELSE Winner(S, i).val]
      clash == \E s \in S : \E i \in s.lo..s.hi : s.val # next[i]
  IN [log |-> IF clash /\ Policy = "stop" THEN log ELSE next, saw |-> clash]
Apply(r, listed) ==
  LET old == readers[r] IN
    /\ r # 3 \/ b = "done"
    /\ Len(old.log) < head
    /\ LET got == Scan(old.log, listed) IN
         readers' = [readers EXCEPT ![r] =
           [log |-> got.log, saw |-> old.saw \/ got.saw]]
    /\ UNCHANGED <<jobs, remote>>

Read(r) == Apply(r, Eligible)

\* A crash after committing a prefix of the fetches loses the listing.
\* The next Read starts strictly above the retained vector.
Interrupted(r) ==
  /\ Policy = "stream"
  /\ \E t \in Eligible :
       /\ t.hi > Len(readers[r].log)
       /\ Apply(r, {s \in Eligible : s = t \/ Before(s, t)})

Next ==
  \/ JoinA \/ JoinB \/ CheckA \/ CheckB \/ PutA \/ PutB
  \/ PublishA \/ PublishB \/ Record \/ RestartA \/ RestartB \/ Repair
  \/ \E r \in 1..3 : Read(r) \/ Interrupted(r)
Spec == Init /\ [][Next]_vars

\* Readers are fair even after writers disappear. A pending retirement
\* repair eventually runs. No fairness assumption on unfinished uploads.
Fair == Spec /\ WF_vars(Repair) /\ (\A r \in 1..3 : WF_vars(Read(r)))
Current == \A r \in 1..3 : (r # 3 \/ b = "done") =>
  Len(readers[r].log) >= head
Returning == Fair /\ WF_vars(CheckA)
CatchUp == <>[]Current
Same(i, j) ==
  LET x == readers[i].log
      y == readers[j].log
  IN \A k \in DOMAIN x \cap DOMAIN y : x[k] = y[k]
Quiet == \A r \in 1..3 : ~readers[r].saw
Agree == Same(1, 2)
QuietPair == ~readers[1].saw /\ ~readers[2].saw => Agree
QuietLocal == ~(a = "done" /\ b = "done" /\ Current /\ Quiet /\ ~Same(1, 3))
Hybrid == readers[1].log = <<"c", "b", "a">>
NoSplit == ~(~Agree /\ Hybrid /\ Current /\ b = "done" /\ a = "done")
NoConflict == Bad = {} \/ Diff(store, "b", NB) = {}
NoHidden == ~(kind = "retired" /\ ~NoConflict /\ Diff(Eligible, "b", NB) = {}
              /\ readers[1].log = Log("b", NB) /\ ~readers[1].saw)
NoRepeat == ~(a = "copy" /\ kind = "live" /\ u = 0 /\ ann = NA
              /\ NA \in Bad)
NoLow == ~(a = "low" /\ u \in Bad)
NoRaise == ~(a = "copy" /\ head > NA /\ u = NA /\ b = "done")
NoLate == b # "late"
NoGap == \A i \in 1..head : \E s \in Eligible : Covers(s, i)
Covered ==
  /\ u <= head /\ ann <= head
  /\ \A i \in 1..u : Has(Eligible, "a", i)
  /\ \A i \in 1..ann : Has(Eligible, "a", i)
  /\ (ann > 0) = (kind = "live")
  /\ \A i \in 1..head : \E s \in store : Covers(s, i)
  /\ b = "done" => head >= NB /\ (\A i \in 1..NB : Has(store, "b", i))
  /\ kind = "retired" => head = NB /\ u = 0
  /\ \A r \in 1..2 : Len(readers[r].log) <= head
NoSuccess == ~(a = "done" /\ b = "done" /\ Current)
NoSilentSplit == ~(a = "done" /\ b = "done" /\ Quiet /\ Current /\ ~Agree)
Readable == Shape # "inside" => NoGap
=============================================================================

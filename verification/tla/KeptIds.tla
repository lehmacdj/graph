------------------------------ MODULE KeptIds ------------------------------
EXTENDS Naturals, Sequences

\* Pending changes that keep their id when a database is copied. A is the
\* original and B a copy, whose new changes go under another id and are
\* left out. Both send the changes they hold under A's id, as history,
\* and raise its head. Anyone may retire the id meanwhile.
\*
\* A change is 1, or 2 if A writes it after a power failure. So two
\* changes with one seq differ exactly if A reused the seq.
CONSTANTS N,
  Flush,   \* "cut": before an upload. "edit": also after every edit.
  Count    \* What a head may stand on. "ending": segments that end at or
           \* below it. "any": also one that crosses it.
W == {"A", "B"}
None == [head |-> 0, retired |-> TRUE, read |-> FALSE]

VARIABLES log, flushed, copied, failed, segs, status, known, ready
vars == <<log, flushed, copied, failed, segs, status, known, ready>>

Init ==
  /\ log = [w \in W |-> <<>>]
  /\ flushed = 0
  /\ copied = FALSE
  /\ failed = FALSE
  /\ segs = {}
  /\ status = [head |-> 0, retired |-> FALSE, read |-> TRUE]
  /\ known = [w \in W |-> None]
  /\ ready = [w \in W |-> 0]

Hi(g) == g.lo + Len(g.ops) - 1
Has(g, s) == g.lo <= s /\ s <= Hi(g)
Op(g, s) == g.ops[s - g.lo + 1]
Differs(w, s) == \E g \in segs : Has(g, s) /\ Op(g, s) # log[w][s]

\* What stays under this id. From the first difference on, the changes
\* go to the database's new id.
Agreeing(w) ==
  LET bad == {s \in 1..Len(log[w]) : Differs(w, s)}
  IN IF bad = {} THEN log[w]
     ELSE SubSeq(log[w], 1, (CHOOSE s \in bad : \A t \in bad : s <= t) - 1)

Edit ==
  /\ Len(log["A"]) < N
  /\ ~(known["A"].read /\ known["A"].retired)
  /\ log' = [log EXCEPT !["A"] = Append(@, IF failed THEN 2 ELSE 1)]
  /\ flushed' = IF Flush = "edit" THEN Len(log["A"]) + 1 ELSE flushed
  /\ UNCHANGED <<copied, failed, segs, status, known, ready>>

Copy ==
  /\ ~copied
  /\ copied' = TRUE
  /\ log' = [log EXCEPT !["B"] = log["A"]]
  /\ UNCHANGED <<flushed, failed, segs, status, known, ready>>

Forget(w) ==
  /\ known' = [known EXCEPT ![w] = None]
  /\ ready' = [ready EXCEPT ![w] = 0]

\* The power fails, and A forgets what isn't flushed.
Fail ==
  /\ ~failed
  /\ flushed < Len(log["A"])
  /\ failed' = TRUE
  /\ log' = [log EXCEPT !["A"] = SubSeq(@, 1, flushed)]
  /\ Forget("A")
  /\ UNCHANGED <<flushed, copied, segs, status>>

Stop(w) ==
  /\ known[w].read
  /\ Forget(w)
  /\ UNCHANGED <<log, flushed, copied, failed, segs, status>>

\* Reads the status, and compares all segments.
Read(w) ==
  /\ w = "B" => copied
  /\ known[w] # status
  /\ known' = [known EXCEPT ![w] = status]
  /\ ready' = [ready EXCEPT ![w] = 0]
  /\ log' = [log EXCEPT ![w] = Agreeing(w)]
  /\ flushed' = IF w = "A" /\ Len(log'["A"]) < flushed
                THEN Len(log'["A"]) ELSE flushed
  /\ UNCHANGED <<copied, failed, segs, status>>

Held(s, end) == \E g \in segs : Has(g, s) /\
                  (Count = "any" \/ Hi(g) <= end)
Lacks(w) == {s \in 1..Len(log[w]) : ~Held(s, Len(log[w]))}

\* Any run of seqs that includes one that is missing.
Upload(w) ==
  /\ known[w].read
  /\ \E lo, hi \in 1..Len(log[w]) :
       /\ \E s \in lo..hi : s \in Lacks(w)
       /\ segs' = segs \cup {[lo |-> lo, ops |-> SubSeq(log[w], lo, hi)]}
  /\ flushed' = IF w = "A" THEN Len(log["A"]) ELSE flushed
  /\ UNCHANGED <<log, copied, failed, status, known, ready>>

\* It lists the segments again, and compares them.
List(w) ==
  /\ known[w].read
  /\ Len(log[w]) > known[w].head
  /\ Lacks(w) = {}
  /\ ready[w] # Len(log[w])
  /\ IF Agreeing(w) = log[w]
     THEN /\ ready' = [ready EXCEPT ![w] = Len(log[w])]
          /\ UNCHANGED known
     ELSE Forget(w)
  /\ UNCHANGED <<log, flushed, copied, failed, segs, status>>

\* The status write. Its reply can be lost, since `known` stays behind.
Announce(w) ==
  /\ ready[w] > known[w].head
  /\ IF known[w] = status
     THEN status' = [status EXCEPT !.head = ready[w]]
     ELSE UNCHANGED status
  /\ Forget(w)
  /\ UNCHANGED <<log, flushed, copied, failed, segs>>

Retire ==
  /\ ~status.retired
  /\ status' = [status EXCEPT !.retired = TRUE]
  /\ UNCHANGED <<log, flushed, copied, failed, segs, known, ready>>

Work(w) == Read(w) \/ Upload(w) \/ List(w) \/ Announce(w)
Next == Edit \/ Copy \/ Fail \/ Retire \/ \E w \in W : Work(w) \/ Stop(w)
Spec == Init /\ [][Next]_vars
\* No stops, so that every engine gets on with its work.
Steady == Init /\ [][Edit \/ Copy \/ Fail \/ Retire \/
                     \E w \in W : Work(w)]_vars
          /\ \A w \in W : WF_vars(Work(w))

\* Readers use whole segments that end at or below the head.
Visible == {g \in segs : Hi(g) <= status.head}
Agreement == \A g, h \in Visible : \A s \in 1..N :
  Has(g, s) /\ Has(h, s) => Op(g, s) = Op(h, s)
Covered == \A s \in 1..status.head : \E g \in Visible : Has(g, s)
\* A never finds a head above its own last change.
NoStranger == status.head <= Len(log["A"]) \/ failed
\* Every change gets out, under this id.
Announced == <>[](\A w \in W : Len(log[w]) <= status.head)
Whole == Agreeing("A") = log["A"] /\ Agreeing("B") = log["B"]
=============================================================================

---------------------------- MODULE KeyVisibility ----------------------------
EXTENDS Naturals

\* Two devices: A still has the old key, B starts a replacement.
\* Ids are in byte order, old > new to expose a missing edge.
\* A valid record and its own item are needed to hold a key.
CONSTANT Mode
Old == 3
Middle == 2
New == 1
Keys == {Old, Middle, New}
Readers == {"A", "B"}
Rotation == Mode \in {"held", "readable"}
Absent == Mode = "absent"

VARIABLES items, listed, links, done
vars == <<items, listed, links, done>>

\* For a rotation B has Middle which opens Old. A missed the earlier
\* notice Old -> Middle, now gone. In a restore B had no item at all.
\* If the old record was missing, New did not list Old as lost.
Older(k) == CASE k = Middle -> {Old}
              [] k = New /\ Rotation -> {Middle, Old}
              [] OTHER -> {}
Lost(k) == IF k = New /\ Mode = "lost" THEN {Old} ELSE {}

Init ==
  /\ items = [d \in Readers |->
       IF d = "A" THEN {Old} ELSE IF Rotation THEN {Middle, New} ELSE {New}]
  /\ listed = IF Rotation THEN Keys ELSE IF Absent THEN {New} ELSE {Old, New}
  /\ links = {}
  /\ done = ~Rotation

Held(d) == items[d] \cap listed
\* Both older lists already include every transitive older key. No
\* other source can give an unknown key's secret in these histories.
Readable(d) == Held(d) \cup UNION {Older(k) : k \in Held(d)}
Open(d) == listed \cap Readable(d)
Replaced(d) == UNION {Older(k) \cup Lost(k) : k \in Open(d)}
Eligible(d) == Held(d) \ (Replaced(d) \cup links)
Current(d, k) == k \in Eligible(d) /\ \A j \in Eligible(d) : j <= k

\* One-way delivery may be followed eventually by the other direction.
Deliver(d) ==
  /\ ~Rotation
  /\ items[d] # {Old, New}
  /\ items' = [items EXCEPT ![d] = {Old, New}]
  /\ UNCHANGED <<listed, links, done>>

\* A previously absent old record may return after the restore.
ReturnOld ==
  /\ Old \notin listed
  /\ listed' = listed \cup {Old}
  /\ UNCHANGED <<items, links, done>>

\* New's record exists. Complete the configured set of .next records,
\* each pointing to New. No further items arrive in this test.
Notify ==
  /\ ~done
  /\ links' = Older(New) \cap
        (IF Mode = "held" THEN Held("B") ELSE Readable("B"))
  /\ done' = TRUE
  /\ UNCHANGED <<items, listed>>

Next == Notify \/ ReturnOld \/ (\E d \in Readers : Deliver(d))
Spec == Init /\ [][Next]_vars /\ WF_vars(Next)

Both(d) == items[d] = {Old, New}
Follow == \A d \in Readers : Current(d, New)
Access == \A d \in Readers : {Old, New} \subseteq Readable(d)
OldArrived == Both("B") => Follow
NewArrived == Both("A") => Access
FullyDelivered == ((\A d \in Readers : Both(d)) /\ Old \in listed) => Follow
CatchUp == <> (Follow /\ Access)
Published == <> done
Warned == done => Eligible("A") = {}
StillReadable == {Old, Middle, New} \subseteq Readable("B")
=============================================================================

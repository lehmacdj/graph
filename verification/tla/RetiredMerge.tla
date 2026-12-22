-------------------------- MODULE RetiredMerge --------------------------
EXTENDS Naturals

\* What happens after ForeignCreate's race. A has committed its merge
\* into the target, so uploaded_seq is 0 and history_upload is set. A
\* concurrent union B then created A's status as retired at head 1.
\*
\* A's log at the local step holds A:1, A:2 and C:1. C is a device of
\* A's old remote that the target doesn't know. Its operation reached A
\* after B was copied from A. A:3 was written after the local step. B's
\* graph applied A:1 and deleted what it added, naming the tag A:1. D is
\* another union holding A:1 and A:2 from an older copy. Every overlap
\* agrees, nothing is lost or rolled back and every upload can succeed.
\* A keeps the full log.
\*
\* Rule selects what A does about its retired id before renumbering.
\*   "text"    renumber everything above uploaded_seq = 0, which is
\*             the rule for rejoining as written. A refused status
\*             write looks for a retirement before anything else, so
\*             nothing records the retired head first.
\*   "head"    CANDIDATE. Read the retired head and renumber above it
\*             in the next local transaction. A restart between the
\*             two reads it again.
\*   "finish"  CANDIDATE. Finish the union first, with A's own id
\*             treated like any other id of the source. Upload through
\*             the local step, raise the retired head, record it as
\*             uploaded_seq, and only then stop or rejoin. This needs
\*             an exception to three rules. A retired device uploads
\*             nothing above its retired head, writes no status and
\*             stops syncing. A can't tell this retirement from one
\*             that a user asked for.
\* Saved tells whether the last own seq at the local step survives a
\* restart (open question union-history-boundary). If not, a local
\* source with no recorded cut resumes with 0.
\* Job tells whether history_upload survives the change of identity
\* ("kept" or "lost"). The specification doesn't say.
\* DUnion lets D raise the retired head. Rejoins is the user's choice.
CONSTANTS Rule, Job, Saved, DUnion, Rejoins

Own == 1..3
Step == 2
Max(x, y) == IF x >= y THEN x ELSE y

\* uploaded, job, bound and A's log are durable at A. bound is the last
\* seq kept under A after renumbering, or 9 while A has not rejoined.
\* seen is the volatile head A last read or wrote. end is where the
\* union's own history stops.
VARIABLES phase, uploaded, job, bound, seen, end,
          segA, headA, headC, headN, dDone, crashed
vars == <<phase, uploaded, job, bound, seen, end,
          segA, headA, headC, headN, dDone, crashed>>

\* A may have uploaded A:2 before meeting the retired status.
Init ==
  /\ phase = "stopped" /\ uploaded = 0 /\ job = TRUE /\ bound = 9
  /\ seen = 0 /\ segA \in {1, 2} /\ headA = 1 /\ headC = 0 /\ headN = 0
  /\ dDone = FALSE /\ crashed = FALSE /\ end = Step

\* D10 lets a union raise a retired head and keeps the retirement.
DRaise ==
  /\ DUnion /\ ~dDone /\ dDone' = TRUE
  /\ segA' = 2 /\ headA' = Max(headA, 2)
  /\ UNCHANGED <<end, phase, uploaded, job, bound, seen, headC, headN,
                 crashed>>

\* "finish" only. Uploads precede the status. The status write is a
\* compare-and-set against a fresh read, so it never lowers a head.
FinishUpload ==
  /\ Rule = "finish" /\ phase = "stopped" /\ job /\ bound = 9
  /\ segA' = Max(segA, end) /\ headC' = 1 /\ phase' = "raise"
  /\ UNCHANGED <<end, uploaded, job, bound, seen, headA, headN,
                 dDone, crashed>>
FinishRaise ==
  /\ phase = "raise"
  /\ headA' = Max(headA, end) /\ seen' = headA' /\ phase' = "record"
  /\ UNCHANGED <<end, uploaded, job, bound, segA, headC, headN,
                 dDone, crashed>>
FinishRecord ==
  /\ phase = "record"
  /\ uploaded' = seen /\ job' = FALSE /\ phase' = "stopped"
  /\ UNCHANGED <<end, bound, seen, segA, headA, headC, headN,
                 dDone, crashed>>

\* The user's request. "finish" carries it out after the union.
ReadHead ==
  /\ Rejoins /\ phase = "stopped" /\ bound = 9
  /\ Rule = "finish" => ~job
  /\ seen' = IF Rule = "head" THEN headA ELSE uploaded
  /\ phase' = "rejoin"
  /\ UNCHANGED <<end, uploaded, job, bound, segA, headA, headC, headN,
                 dDone, crashed>>

\* One local transaction. It cannot also check the remote.
Renumber ==
  /\ phase = "rejoin"
  /\ bound' = seen /\ uploaded' = 0
  /\ job' = (job /\ Job = "kept") /\ phase' = "new"
  /\ UNCHANGED <<end, seen, segA, headA, headC, headN, dDone, crashed>>

\* Under the new id. A's announced prefix is already there, so a kept
\* job has only C's row left to send.
ResumeJob ==
  /\ phase = "new" /\ job
  /\ headC' = 1 /\ job' = FALSE
  /\ UNCHANGED <<end, phase, uploaded, bound, seen, segA, headA, headN,
                 dDone, crashed>>
Announce ==
  /\ phase = "new" /\ headN = 0 /\ headN' = 3 - bound
  /\ headN' > 0
  /\ UNCHANGED <<end, phase, uploaded, job, bound, seen, segA, headA,
                 headC, dDone, crashed>>

\* One restart. Everything durable stays and volatile reads are lost.
Crash ==
  /\ ~crashed /\ crashed' = TRUE /\ seen' = 0
  /\ end' = IF Saved THEN end ELSE 0
  /\ phase' = IF bound = 9 THEN "stopped" ELSE "new"
  /\ UNCHANGED <<uploaded, job, bound, segA, headA, headC, headN, dDone>>

Work == FinishUpload \/ FinishRaise \/ FinishRecord \/ ReadHead \/
        Renumber \/ ResumeJob \/ Announce
Next == Work \/ DRaise \/ Crash
Spec == Init /\ [][Next]_vars /\ WF_vars(Work)

\* What a reader of the target applies.
UnderA(i) == i <= headA
UnderN(i) == headN > 0 /\ i > bound
TypeOK ==
  /\ phase \in {"stopped", "raise", "record", "rejoin", "new"}
  /\ uploaded \in 0..3 /\ bound \in 0..3 \cup {9} /\ {seen, end} \subseteq 0..3
  /\ {segA, headA} \subseteq 1..2 /\ headC \in 0..1
  /\ headN \in 0..3 /\ {job, dDone, crashed} \subseteq BOOLEAN
Covered == headA <= segA
\* B's deletion names the tag A:1, so a copy under N would be live.
\* A:1 stays announced here, so NoDuplicate implies this too.
NoResurrection == ~UnderN(1)
NoDuplicate == \A i \in Own : ~(UnderA(i) /\ UnderN(i))
\* The union's result, whether or not the user ever rejoins.
UnionFinishes == <>(headC = 1 /\ \A i \in 1..Step : UnderA(i) \/ UnderN(i))
\* Without a rejoin, A also records its result and drops the job.
Recorded == <>[](~job /\ uploaded = headA)
AllVisible == <>(headC = 1 /\ \A i \in Own : UnderA(i) \/ UnderN(i))
=========================================================================

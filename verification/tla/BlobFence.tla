--------------------------- MODULE BlobFence ---------------------------
EXTENDS Naturals

\* Can blob collection be added after version 1 (blobs.md, Collection
\* and eviction)? One blob h, used by one version that all devices have.
\* P replaces that version (its op 1) and later collects h. Q copies h
\* to another node by its hash (its op 1). A version-1 writer may do
\* that when it holds the blob, or when h is current for it.
\*
\* Q's status holds the version vector at the time of the write. Its own
\* entry counts operations that Q has not announced yet.
\*
\* Rule, for what P checks before it deletes h:
\*   stated  no current version uses h, and Q's status covers P's op 1
\*   own     also, P has applied everything Q's status counts as Q's own
\*   keep    the same, but P keeps the bytes. It then writes op 2, and
\*           drops them once Q's status covers op 2 and P has applied
\*           Q's own operations. If one uses h, P uploads h again.
\* Holds: Q starts with the blob. Retired: P skips Q's status, as for a
\* device that is retired, and Q's edits come back after a rejoin.
CONSTANTS Rule, Holds, Retired

VARIABLES present, keeps, gc, pHead, pSeen, qSeen, qOp, qHas, status
vars == <<present, keeps, gc, pHead, pSeen, qSeen, qOp, qHas, status>>

Init ==
  /\ present = TRUE /\ keeps = FALSE /\ gc = "wait"
  /\ pHead = 0 /\ pSeen = 0 /\ qSeen = 0 /\ qOp = "none"
  /\ qHas = Holds /\ status = [p |-> 0, own |-> 0]

Vector == [p |-> qSeen, own |-> IF qOp = "none" THEN 0 ELSE 1]

Copy ==
  /\ qOp = "none" /\ (qHas \/ qSeen = 0)
  /\ qOp' = "made"
  /\ UNCHANGED <<present, keeps, gc, pHead, pSeen, qSeen, qHas, status>>

\* HEAD, and the upload if the blob is missing and Q holds it. Without
\* it, the segment goes up all the same (data lost before upload).
Check ==
  /\ qOp = "made" /\ qOp' = "checked"
  /\ present' = (present \/ qHas)
  /\ UNCHANGED <<keeps, gc, pHead, pSeen, qSeen, qHas, status>>

\* The segment, and the status that announces it.
Announce ==
  /\ qOp = "checked" /\ qOp' = "announced" /\ status' = Vector
  /\ UNCHANGED <<present, keeps, gc, pHead, pSeen, qSeen, qHas>>

QDiscover ==
  /\ qSeen < pHead /\ qSeen' = pHead
  /\ UNCHANGED <<present, keeps, gc, pHead, pSeen, qOp, qHas, status>>

QStatus ==
  /\ status # Vector /\ status' = Vector
  /\ UNCHANGED <<present, keeps, gc, pHead, pSeen, qSeen, qOp, qHas>>

\* Eviction spares a blob that an operation still to be uploaded uses.
Evict ==
  /\ qHas /\ qOp \in {"none", "announced"} /\ qHas' = FALSE
  /\ UNCHANGED <<present, keeps, gc, pHead, pSeen, qSeen, qOp, status>>

Replace ==
  /\ pHead = 0 /\ pHead' = 1
  /\ UNCHANGED <<present, keeps, gc, pSeen, qSeen, qOp, qHas, status>>

PDiscover ==
  /\ pSeen = 0 /\ qOp = "announced" /\ pSeen' = 1
  /\ UNCHANGED <<present, keeps, gc, pHead, qSeen, qOp, qHas, status>>

\* P's own version of h is gone, and Q's copy would be current.
Covered(n) ==
  Retired \/ (status.p >= n /\ (Rule = "stated" \/ status.own <= pSeen))

Collect ==
  /\ gc = "wait" /\ pHead = 1 /\ pSeen = 0 /\ Covered(1)
  /\ present' = FALSE
  /\ IF Rule = "keep"
     THEN keeps' = TRUE /\ pHead' = 2 /\ gc' = "kept"
     ELSE gc' = "done" /\ UNCHANGED <<keeps, pHead>>
  /\ UNCHANGED <<pSeen, qSeen, qOp, qHas, status>>

Finish ==
  /\ gc = "kept" /\ Covered(2) /\ gc' = "done"
  /\ keeps' = FALSE /\ present' = (present \/ pSeen = 1)
  /\ UNCHANGED <<pHead, pSeen, qSeen, qOp, qHas, status>>

Work == Check \/ Announce \/ QDiscover \/ QStatus \/ PDiscover \/
        Replace \/ Collect \/ Finish
Next == Work \/ Copy \/ Evict
Spec == Init /\ [][Next]_vars /\ WF_vars(Work)

\* The bytes of an operation that uses h exist somewhere.
Bytes == qOp # "none" => present \/ keeps \/ qHas
\* What a set-data promises to every device that reads it.
Promise == <>[](qOp = "announced" => present)
Settles == <>(gc = "done" \/ qOp # "none")
\* Fails if h is never collected for good.
NeverGone == ~(gc = "done" /\ ~present /\ qSeen = pHead)
========================================================================

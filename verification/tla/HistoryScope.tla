------------------------ MODULE HistoryScope ------------------------
EXTENDS Naturals

\* Foreign history scope during a committed merge or switch (v1,
\* single fixed graph key). ResumeHistory and ForeignCreate check job
\* persistence, own cuts and status races. This model tests conflating
\* source op rows with later target discovery or backfill, followed by
\* outside loss or rollback and a restart.
\*
\* Scenario
\*   "union"    committed merge, full_log on, target has B 1 at 1
\*   "switch"   after first_sync_pending clears (CANDIDATE switch job),
\*              target starts empty, peer B later writes B 1 at 1
\*   "backfill" local merge, full_log off, discovery sets vv[B], user
\*              turns full_log on, then backfill inserts B 1 into op
\*   "hole"     complete-log merge (vv[A] = 1) with sparse suffix and
\*              hole A 1,3 in op, target has A 1,2 at head 2,
\*              or 0 if an earlier upload stopped before its status
\*
\* Rule says how a restart finds the operations it may upload. The
\* specification names no way. All of these are candidates.
\*   "scan"   every op row of another device
\*   "max"    rows through a saved largest seq for each device
\*   "prefix" rows through a saved contiguous prefix for each device
\*   "freeze" exactly the (device, seq) pairs held at the commit. This
\*            is the reference answer, so NoForeignRepair holds by
\*            construction. The checks are that work still finishes.
\*
\* Order says when discovery and backfill of the target may run.
\*   "cleared"  after the job is cleared
\*   "uploaded" after every operation and head is in the target, with
\*              the job possibly still recorded. Merging graphs has the
\*              device download the target's operations after step 4 and
\*              doesn't say whether the job is cleared first.
\*   "any"      at any time. The text doesn't order a switch's upload
\*              of history against discovery. It does order a union's.
\*
\* Fault selects target-only damage ("none", "loss", "rollback" or
\* "any").
CONSTANTS Scenario, Rule, Order, Fault

Hole == Scenario = "hole"
Devs == IF Hole THEN {"A"} ELSE {"A", "B"}
MaxSeq == IF Hole THEN 3 ELSE 1
Seqs == 1..MaxSeq
SourceOps == IF Hole THEN {<<"A", 1>>, <<"A", 3>>} ELSE {<<"A", 1>>}
TgtDev == IF Hole THEN "A" ELSE "B"
TgtSeq == IF Hole THEN 2 ELSE 1
TgtOp == <<TgtDev, TgtSeq>>

ContigPrefix(S, d) ==
  CHOOSE h \in 0..MaxSeq :
    /\ \A k \in 1..h : <<d, k>> \in S
    /\ <<d, h + 1>> \notin S

SourcePrefix(d) == ContigPrefix(SourceOps, d)

MaxBound(d) ==
  IF \E s \in Seqs : <<d, s>> \in SourceOps
  THEN CHOOSE m \in Seqs :
         /\ <<d, m>> \in SourceOps
         /\ \A s \in Seqs : <<d, s>> \in SourceOps => s <= m
  ELSE 0

VARIABLES job, full, op, vv, segs, head, peer, fault, crash, sent, raised
vars == <<job, full, op, vv, segs, head, peer, fault, crash, sent, raised>>

Init ==
  /\ job = TRUE /\ full = (Scenario # "backfill")
  /\ op = SourceOps /\ vv = [d \in Devs |-> IF d = "A" THEN 1 ELSE 0]
  /\ segs = CASE Scenario = "hole" -> {<<"A", 1>>, <<"A", 2>>}
              [] Scenario = "switch" -> {}
              [] OTHER -> {<<"B", 1>>}
  /\ head \in {[d \in Devs |->
                 IF d = "A" /\ Hole THEN h
                 ELSE IF d = "B" /\ Scenario \in {"union", "backfill"}
                      THEN 1 ELSE 0] : h \in {0, 2}}
  /\ peer = (Scenario # "switch") /\ fault = FALSE /\ crash = FALSE
  /\ sent = {} /\ raised = [d \in Devs |-> 0]

\* Volatile memory holds SourceOps before crash. After restart,
\* the engine rebuilds authorized rows from durable state under Rule.
ActiveScope ==
  IF ~crash THEN SourceOps
  ELSE CASE Rule = "scan" -> op
         [] Rule = "freeze" -> SourceOps
         [] Rule = "max" -> {p \in op : p[2] <= MaxBound(p[1])}
         [] Rule = "prefix" -> {p \in op : p[2] <= SourcePrefix(p[1])}

ScopeHead(d) == ContigPrefix(ActiveScope, d)

Uploaded ==
  /\ SourceOps \subseteq segs
  /\ \A d \in Devs : head[d] >= SourcePrefix(d)
MayDownload == Order = "any" \/ ~job \/ (Order = "uploaded" /\ Uploaded)

\* Switch only. Peer B joins after the directory gate and writes B 1.
PeerWrite ==
  /\ ~peer /\ peer' = TRUE
  /\ segs' = segs \cup {TgtOp}
  /\ head' = [head EXCEPT ![TgtDev] = TgtSeq]
  /\ UNCHANGED <<job, full, op, vv, fault, crash, sent, raised>>

\* Ordinary discovery applies TgtOp when announced and present.
Discover ==
  /\ MayDownload
  /\ vv[TgtDev] = TgtSeq - 1 /\ head[TgtDev] >= TgtSeq
  /\ TgtOp \in segs
  /\ vv' = [vv EXCEPT ![TgtDev] = TgtSeq]
  /\ op' = IF full THEN op \cup {TgtOp} ELSE op
  /\ UNCHANGED <<job, full, segs, head, peer, fault, crash, sent, raised>>

\* Turning full_log on is allowed during history_upload. Guarded by
\* vv[TgtDev] = TgtSeq so the backfill scenario isolates backfill.
EnableFullLog ==
  /\ Scenario = "backfill" /\ ~full /\ vv[TgtDev] = TgtSeq
  /\ full' = TRUE
  /\ UNCHANGED <<job, op, vv, segs, head, peer, fault, crash, sent, raised>>

\* Backfill inserts a covered target op missing from op.
Backfill ==
  /\ MayDownload
  /\ full /\ vv[TgtDev] >= TgtSeq
  /\ TgtOp \notin op /\ TgtOp \in segs /\ op' = op \cup {TgtOp}
  /\ UNCHANGED <<job, full, vv, segs, head, peer, fault, crash, sent, raised>>

\* Outside segment loss, a head put back by one or both on TgtOp.
TargetFault ==
  /\ job /\ ~fault /\ peer /\ fault' = TRUE
  /\ \/ /\ Fault \in {"loss", "any"}
        /\ segs' = segs \ {TgtOp} /\ UNCHANGED head
     \/ /\ Fault \in {"rollback", "any"} /\ head[TgtDev] = TgtSeq
        /\ head' = [head EXCEPT ![TgtDev] = TgtSeq - 1]
        /\ UNCHANGED segs
     \/ /\ Fault = "any" /\ head[TgtDev] = TgtSeq
        /\ segs' = segs \ {TgtOp}
        /\ head' = [head EXCEPT ![TgtDev] = TgtSeq - 1]
  /\ UNCHANGED <<job, full, op, vv, peer, crash, sent, raised>>

\* Process crash and restart while history_upload is active.
Crash ==
  /\ job /\ ~crash /\ crash' = TRUE
  /\ UNCHANGED <<job, full, op, vv, segs, head, peer, fault, sent, raised>>

\* Step 3 uploads missing in-scope operations in seq order.
UploadOp(d, s) ==
  /\ job /\ <<d, s>> \in ActiveScope /\ <<d, s>> \notin segs
  /\ \A k \in 1..(s - 1) : <<d, k>> \in ActiveScope => <<d, k>> \in segs
  /\ segs' = segs \cup {<<d, s>>} /\ sent' = sent \cup {<<d, s>>}
  /\ UNCHANGED <<job, full, op, vv, head, peer, fault, crash, raised>>

\* Step 4 writes or raises a status once in-scope ops exist in target.
WriteStatus(d) ==
  /\ job /\ ScopeHead(d) > 0 /\ head[d] < ScopeHead(d)
  /\ \A s \in Seqs : <<d, s>> \in ActiveScope => <<d, s>> \in segs
  /\ head' = [head EXCEPT ![d] = ScopeHead(d)]
  /\ raised' = [raised EXCEPT ![d] =
       IF ScopeHead(d) > raised[d] THEN ScopeHead(d) ELSE raised[d]]
  /\ UNCHANGED <<job, full, op, vv, segs, peer, fault, crash, sent>>

\* Clear history_upload once all in-scope ops and heads are confirmed.
Finish ==
  /\ job
  /\ \A p \in ActiveScope : p \in segs
  /\ \A d \in Devs : head[d] >= ScopeHead(d)
  /\ job' = FALSE
  /\ UNCHANGED <<full, op, vv, segs, head, peer, fault, crash, sent, raised>>

Work == (\E d \in Devs, s \in Seqs : UploadOp(d, s)) \/
        (\E d \in Devs : WriteStatus(d)) \/ Finish
Next == Work \/ PeerWrite \/ Discover \/ EnableFullLog \/ Backfill \/
        TargetFault \/ Crash
Spec == Init /\ [][Next]_vars /\ WF_vars(Work)

NoForeignRepair == sent \subseteq SourceOps
NoExcessHead == \A d \in Devs : raised[d] <= SourcePrefix(d)
\* Checked when a status is written. Outside loss can break it later.
CoveredWrites ==
  [][\A d \in Devs : head'[d] > head[d] =>
       \A k \in 1..head'[d] : <<d, k>> \in segs']_vars
Completed == <> (~job /\ SourceOps \subseteq segs /\
                 \A d \in Devs : head[d] >= SourcePrefix(d))
=====================================================================

------------------------- MODULE FirstDirectory -------------------------
EXTENDS FiniteSets, Naturals

\* Fixed graph and authenticated directory under its one key. Start
\* after the local add transactions. A and B denote distinct attempts.
\* B can hold A's local history and later add A to the directory.
CONSTANTS Scenario, Rule
Actors == IF Scenario \in {"expand", "stray", "restore",
                          "fail", "waiting"}
          THEN {"A"} ELSE {"A", "B"}
Id(a) == IF Scenario = "clone" THEN "A" ELSE a

\* The set owners records successful creators, even across loss.
\* token is the exact envelope written, abstracted as a unique
\* pair (attempt, request number). issued counts bodies saved
\* locally before sending. Only an addition rewrites a directory in
\* this model. "stamp" assumes every writer preserves the attempt id,
\* which all requests of one attempt share. "copied" is the same rule
\* after B's database was copied from A's with the id already saved.
\* Until "ordinary", the engine may do only its first-sync checks.
VARIABLES phase, token, ids, owners, crashed, lost, other, erased,
          mixed, delayed, issued
vars == <<phase, token, ids, owners, crashed, lost, other, erased,
          mixed, delayed, issued>>

Init ==
  /\ phase = [a \in Actors |-> IF Scenario = "waiting"
                                 THEN "waiting" ELSE "list"]
  /\ token = <<"none", 0>> /\ ids = {} /\ owners = {}
  /\ crashed = {} /\ lost = {} /\ erased = FALSE
  /\ other = (Scenario = "stray") /\ mixed = FALSE
  /\ delayed = [a \in Actors |-> 0] /\ issued = delayed

Local(a, next) ==
  /\ phase' = [phase EXCEPT ![a] = next]
  /\ UNCHANGED <<token, ids, owners, crashed, lost, other, erased,
                 mixed, delayed, issued>>

ListPrefix(a) ==
  /\ phase[a] = "list"
  /\ IF other \/ ids # {} THEN Local(a, "read")
     ELSE /\ phase' = [phase EXCEPT ![a] = "put"]
          /\ issued' = [issued EXCEPT ![a] = @ + 1]
          /\ UNCHANGED <<token, ids, owners, crashed, lost, other,
                         erased, mixed, delayed>>

\* A restarted database with first_sync_pending can be waiting
\* for its Keychain item. Assume the item eventually arrives and
\* discovery continues falling due, without a foreground event.
Arrive(a) ==
  /\ phase[a] = "waiting"
  /\ Local(a, "tick0")

Due(a) ==
  /\ phase[a] \in {"tick0", "tick1"}
  /\ Local(a, IF Rule # "gated" THEN "list"
              ELSE IF phase[a] = "tick0" THEN "tick1" ELSE "tick0")

\* The conditional test and commit are atomic. A successful response
\* may be lost. Crash also covers a stop before clearing the marker.
Create(a) ==
  /\ phase[a] = "put"
  /\ token = <<"none", 0>> \/ Rule = "overwrite"
  /\ token' = <<a, issued[a]>>
  /\ ids' = {Id(a)} /\ owners' = owners \cup {a}
  /\ mixed' = (mixed \/ other)
  /\ \/ /\ phase' = [phase EXCEPT ![a] = "ack"]
        /\ UNCHANGED lost
     \/ /\ a \notin lost
        /\ phase' = [phase EXCEPT ![a] = "unknown"]
        /\ lost' = lost \cup {a}
  /\ UNCHANGED <<crashed, other, erased, delayed, issued>>

Refused(a) ==
  /\ phase[a] = "put" /\ token # <<"none", 0>> /\ Rule # "overwrite"
  /\ Local(a, "read")

\* No commit yet: the request failed, or is still outstanding.
\* To the engine this looks just like a lost successful response.
FailBefore(a) ==
  /\ Scenario \in {"fail", "combined", "late", "latejoin"}
  /\ phase[a] = "put" /\ a \notin lost
  /\ phase' = [phase EXCEPT ![a] = "unknown"]
  /\ lost' = lost \cup {a}
  /\ delayed' = IF Scenario \in {"late", "latejoin"}
                THEN [delayed EXCEPT ![a] = issued[a]] ELSE delayed
  /\ UNCHANGED <<token, ids, owners, crashed, other, erased, mixed, issued>>

\* An outstanding first request can land after a negative read, even
\* after another conditional attempt. It never returns a response.
FinishLate(a) ==
  /\ delayed[a] > 0
  /\ delayed' = [delayed EXCEPT ![a] = 0]
  /\ IF token = <<"none", 0>>
     THEN /\ token' = <<a, delayed[a]>>
          /\ ids' = {Id(a)} /\ owners' = owners \cup {a}
          /\ mixed' = (mixed \/ other)
     ELSE UNCHANGED <<token, ids, owners, mixed>>
  /\ UNCHANGED <<phase, crashed, lost, other, erased, issued>>

Recognizes(a) ==
  /\ Id(a) \in ids
  /\ CASE Rule \in {"sole", "retry"} -> ids = {Id(a)}
       [] Rule = "stamp" -> token[1] = a
       [] Rule = "copied" -> token[1] \in Actors
       [] Rule = "body" -> token[1] = a /\ ids = {Id(a)}
                           /\ token[2] \in 1..issued[a]
       [] Rule = "latest" -> token = <<a, issued[a]>> /\ ids = {Id(a)}
       [] OTHER -> TRUE

Read(a) ==
  /\ phase[a] \in {"read", "unknown"}
  /\ Local(a, IF Recognizes(a) THEN "ordinary"
              ELSE IF Rule \in {"retry", "body", "latest", "stamp"}
                        /\ phase[a] = "unknown"
                        /\ ids = {} THEN "list" ELSE "stopped")

Acknowledge(a) ==
  /\ phase[a] = "ack"
  /\ Local(a, "ordinary")

Crash(a) ==
  /\ a \notin crashed
  /\ phase[a] \notin {"ordinary", "waiting", "tick0", "tick1",
                       "stopped"}
  /\ crashed' = crashed \cup {a}
  /\ phase' = [phase EXCEPT ![a] =
       IF Rule = "volatile" THEN "ordinary" ELSE "list"]
  /\ UNCHANGED <<token, ids, owners, lost, other, erased,
                 mixed, delayed, issued>>

\* Between writing the entry for shared history and its retired
\* status. "expand" instead permits an unrelated join after create.
AddId ==
  /\ ids # {}
  /\ LET share == Scenario \in {"share", "combined", "late"} /\
                  (\E a \in Actors : a = "B" /\ phase[a] = "ordinary")
         added == IF share THEN "A" ELSE "C"
     IN /\ Scenario \in {"expand", "latejoin"} \/ share
        /\ added \notin ids
        /\ ids' = ids \cup {added}
  /\ UNCHANGED <<phase, token, owners, crashed, lost, other, erased,
                 mixed, delayed, issued>>

\* Test limits separately: lose the directory before any status, or
\* copy a non-directory object back in the middle of first sync.
Loss ==
  /\ Scenario = "loss" /\ ~erased /\ ids # {}
  /\ \A a \in Actors : phase[a] # "ordinary"
  /\ erased' = TRUE /\ ids' = {} /\ token' = <<"none", 0>>
  /\ UNCHANGED <<phase, owners, crashed, lost, other, mixed, delayed, issued>>

CopyBack ==
  /\ Scenario = "restore" /\ ~other /\ ids = {}
  /\ other' = TRUE
  /\ UNCHANGED <<phase, token, ids, owners, crashed, lost, erased,
                 mixed, delayed, issued>>

Work(a) == ListPrefix(a) \/ Create(a) \/ Refused(a) \/ FailBefore(a)
           \/ Read(a) \/ Acknowledge(a) \/ Arrive(a) \/ Due(a)
Next == AddId \/ Loss \/ CopyBack
        \/ (\E a \in Actors : Work(a) \/ Crash(a) \/ FinishLate(a))
Spec == Init /\ [][Next]_vars /\ (\A a \in Actors : WF_vars(Work(a)))

Admitted == {a \in Actors : phase[a] = "ordinary"}
Single == Cardinality(owners) <= 1
CreatorOnly == Admitted \subseteq owners
Existing == (\E a \in Actors : phase[a] = "stopped") =>
              other \/ ids # {}
EmptyAtCreate == ~mixed
NoCreate == owners = {}
Started == <> (Admitted # {})
Settled == <>[](\A a \in Actors : phase[a] \in {"ordinary", "stopped"})
=======================================================================

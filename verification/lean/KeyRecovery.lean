-- Can a device that wrote with K2 date a K3 restore from the public
-- events? The restorer has K1 and an orphan, so it starts a key even
-- if it doesn't know K2. It never gets K2's item. There is no K2 hint
-- in an earlier notice or local cache. K3's plan is fixed privately
-- and its item is not delivered to the observer before publication.
namespace KeyRecovery

inductive Event where
  | prepare3 | publish2 | use2 | lose2 (keepObject : Bool) | publish3
  deriving DecidableEq

inductive Public where
  | record2 | write2 | loss2 (keepObject : Bool) | record3 (lists2 : Bool)
  deriving DecidableEq

structure State where
  listed2 : Bool := false
  object2 : Bool := false
  plan : Option Bool := none
  visible : List Public := []
  deriving DecidableEq

-- A listed K2 record is unreadable to the restorer, so K3 lists its
-- id as lost. With headers enabled, the restorer also uses the id in a
-- surviving K2 object's header. Assume a genuine object in these runs.
def step (headers : Bool) (s : State) : Event → Option State
  | .prepare3 => do
    guard s.plan.isNone
    return { s with plan := some (s.listed2 || (headers && s.object2)) }
  | .publish2 => do
    guard (!s.listed2 && !s.object2)
    return { s with listed2 := true, visible := s.visible ++ [.record2] }
  | .use2 => do
    guard (s.listed2 && !s.object2)
    return { s with object2 := true, visible := s.visible ++ [.write2] }
  | .lose2 keep => do
    guard (s.listed2 && s.object2)
    return { s with listed2 := false, object2 := keep,
                    visible := s.visible ++ [.loss2 keep] }
  | .publish3 => do
    let lists2 ← s.plan
    return { s with plan := none, visible := s.visible ++ [.record3 lists2] }

def observe (headers : Bool) (events : List Event) : Option (List Public) := do
  let final ← events.foldlM (step headers) {}
  return final.visible

def delayed (keep : Bool) : List Event :=
  [.prepare3, .publish2, .use2, .lose2 keep, .publish3]
def fresh (keep : Bool) : List Event :=
  [.publish2, .use2, .lose2 keep, .prepare3, .publish3]

theorem same_evidence (headers keep : Bool) (h : (headers && keep) = false) :
    observe headers (delayed keep) =
      some [.record2, .write2, .loss2 keep, .record3 false] ∧
    observe headers (delayed keep) = observe headers (fresh keep) := by
  cases headers <;> cases keep <;> first | decide | contradiction

-- If the record is listed during preparation, even the original
-- procedure distinguishes the case.
example : observe false [.publish2, .use2, .prepare3, .lose2 false, .publish3] =
    some [.record2, .write2, .loss2 false, .record3 true] := by decide

-- There is also a distinguishing observation if the restorer sees
-- the surviving object and includes ids learned from its header.
example : observe true (fresh true) =
    some [.record2, .write2, .loss2 true, .record3 true] ∧
    observe true (delayed true) ≠ observe true (fresh true) := by decide

-- No deterministic rule over just these events can reject the delayed
-- plan and automatically resume on the fresh one without such a hint.
-- Requiring that distinction is a candidate policy.
theorem cannot_date_plan (headers keep : Bool) (h : (headers && keep) = false)
    (resume : List Public → Bool)
    (reject : (observe headers (delayed keep)).map resume = some false) :
    (observe headers (fresh keep)).map resume ≠ some true := by
  rw [← (same_evidence headers keep h).2, reject]
  decide

end KeyRecovery

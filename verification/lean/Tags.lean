-- One tag at a time. An operation can both create and kill the tag.
-- Facts carried by tags are immutable and outside this model.
namespace Tags

variable {Tag : Type}

structure Change (Tag : Type) where
  adds : Tag → Prop
  kills : Tag → Prop

structure State (Tag : Type) where
  live : Tag → Prop
  dead : Tag → Prop

def applyChange (s : State Tag) (c : Change Tag) : State Tag where
  live t := (s.live t ∨ (c.adds t ∧ ¬s.dead t)) ∧ ¬c.kills t
  dead t := s.dead t ∨ c.kills t

def replay (s : State Tag) (xs : List (Change Tag)) :=
  xs.foldl applyChange s

-- Independent set semantics for the whole history.
def interpret (xs : List (Change Tag)) : State Tag where
  live t := (∃ c ∈ xs, c.adds t) ∧ ¬∃ c ∈ xs, c.kills t
  dead t := ∃ c ∈ xs, c.kills t

theorem replay_correct (xs : List (Change Tag)) :
    replay (interpret []) xs = interpret xs := by
  rw [← List.reverse_reverse xs]
  generalize xs.reverse = ys
  induction ys with
  | nil => rfl
  | cons c xs ih =>
    unfold replay at *
    rw [List.reverse_cons, List.foldl_append, ih]
    simp only [List.foldl_cons, List.foldl_nil, applyChange, interpret]
    congr 1 <;> funext t <;> apply propext <;>
      simp [or_and_right, exists_or] <;> grind

theorem convergence {xs ys : List (Change Tag)} (h : xs.Perm ys) :
    replay (interpret []) xs = replay (interpret []) ys := by
  rw [replay_correct, replay_correct]
  unfold interpret
  simp only [h.mem_iff]

-- A snapshot forgets tombstones of covered operations. Its future
-- may kill a covered tag again but can never create it again.
def prune (s : State Tag) (covered : Tag → Prop) : State Tag :=
  { s with dead := fun t => s.dead t ∧ ¬covered t }

theorem prune_safe (s : State Tag) (covered : Tag → Prop)
    (xs : List (Change Tag))
    (fresh : ∀ c ∈ xs, ∀ t, c.adds t → ¬covered t) :
    prune (replay (prune s covered) xs) covered =
      prune (replay s xs) covered := by
  induction xs generalizing s with
  | nil =>
    simp [prune, replay]
  | cons c cs ih =>
    have step : prune (applyChange (prune s covered) c) covered =
        prune (applyChange s c) covered := by
      have hc := fresh c (by simp)
      unfold prune applyChange
      congr 1 <;> funext t <;> apply propext <;> grind
    have tail := fun s => ih s (fun d hd => fresh d (by simp [hd]))
    change prune (replay (applyChange (prune s covered) c) cs) covered =
      prune (replay (applyChange s c) cs) covered
    rw [← tail (applyChange (prune s covered) c), step, tail]

-- Loading the snapshot and applying the suffix agrees with replaying
-- the whole log. Compare both after dropping the same covered tombstones.
theorem snapshot_correct (past future : List (Change Tag))
    (covered : Tag → Prop)
    (fresh : ∀ c ∈ future, ∀ t, c.adds t → ¬covered t) :
    prune (replay (prune (interpret past) covered) future) covered =
      prune (interpret (past ++ future)) covered := by
  rw [prune_safe _ _ _ fresh, ← replay_correct past,
      ← replay_correct (past ++ future)]
  simp [replay]

end Tags

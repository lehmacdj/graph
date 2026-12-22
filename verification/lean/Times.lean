-- Node times (merge-semantics.md, "Node times") for one fixed node.
--
-- Input abstraction: each valid applied operation is already mapped to
-- one `Contribution` for the node. What the mapping must do, and what
-- this file therefore does not check:
-- * Times are ranks in the total order of pairs `(wall, counter)`,
--   as node times are stored; equal ranks mean equal times.
-- * `created` is the earliest time the operation's add-nodes of the node
--   give: a time field clamped to (min with) the operation's timestamp,
--   or else the timestamp itself unless the import flag is set. `none`
--   if no add-node names the node, or every one gives nothing.
-- * `modified` is the latest of: the operation's timestamp, if it has no
--   import flag and an action touches the node (add-node, remove-node,
--   set-data naming it; add-edge or remove-edge with it as source or
--   sink, never as label); and every clamped time field of its add-nodes
--   of the node. `none` if neither gives anything.
-- * An operation that does not touch the node contributes `none, none`.
-- `none` in the result means the time is unknown.
namespace Times

structure Contribution where
  created : Option Nat
  modified : Option Nat

-- Combine two optional times; an unknown time is the identity.
def combine (f : Nat → Nat → Nat) : Option Nat → Option Nat → Option Nat
  | none, b => b
  | a, none => a
  | some a, some b => some (f a b)

structure Times where
  created : Option Nat
  modified : Option Nat
  deriving DecidableEq

-- Incremental update, as when a device applies one more operation.
def step (s : Times) (c : Contribution) : Times where
  created := combine min s.created c.created
  modified := combine max s.modified c.modified

def unknown : Times := ⟨none, none⟩

def accumulate (s : Times) (xs : List Contribution) : Times :=
  xs.foldl step s

-- Specification, independent of order: `o` is the least (or, for
-- `Latest`, greatest) known time in `xs`, or unknown if there is none.
def Earliest (xs : List (Option Nat)) : Option Nat → Prop
  | none => ∀ o ∈ xs, o = none
  | some t => some t ∈ xs ∧ ∀ u, some u ∈ xs → t ≤ u

def Latest (xs : List (Option Nat)) : Option Nat → Prop
  | none => ∀ o ∈ xs, o = none
  | some t => some t ∈ xs ∧ ∀ u, some u ∈ xs → u ≤ t

theorem earliest_fold (a : Option Nat) (xs : List (Option Nat)) :
    Earliest (a :: xs) (xs.foldl (combine min) a) := by
  induction xs generalizing a with
  | nil =>
    cases a <;> simp [Earliest]
  | cons b xs ih =>
    have h := ih (combine min a b)
    revert h
    cases a <;> cases b <;> cases hf : xs.foldl _ _ <;>
      simp_all [Earliest, combine] <;> grind

theorem latest_fold (a : Option Nat) (xs : List (Option Nat)) :
    Latest (a :: xs) (xs.foldl (combine max) a) := by
  induction xs generalizing a with
  | nil =>
    cases a <;> simp [Latest]
  | cons b xs ih =>
    have h := ih (combine max a b)
    revert h
    cases a <;> cases b <;> cases hf : xs.foldl _ _ <;>
      simp_all [Latest, combine] <;> grind

theorem earliest_unique {xs : List (Option Nat)} {o p : Option Nat}
    (ho : Earliest xs o) (hp : Earliest xs p) : o = p := by
  cases o <;> cases p <;> simp_all [Earliest] <;> grind

theorem latest_unique {xs : List (Option Nat)} {o p : Option Nat}
    (ho : Latest xs o) (hp : Latest xs p) : o = p := by
  cases o <;> cases p <;> simp_all [Latest] <;> grind

theorem accumulate_fields (s : Times) (xs : List Contribution) :
    accumulate s xs =
      ⟨(xs.map (·.created)).foldl (combine min) s.created,
       (xs.map (·.modified)).foldl (combine max) s.modified⟩ := by
  induction xs generalizing s with
  | nil => rfl
  | cons c xs ih => exact ih (step s c)

theorem earliest_cons_none {xs : List (Option Nat)} {o : Option Nat} :
    Earliest (none :: xs) o ↔ Earliest xs o := by
  cases o <;> simp [Earliest]

theorem latest_cons_none {xs : List (Option Nat)} {o : Option Nat} :
    Latest (none :: xs) o ↔ Latest xs o := by
  cases o <;> simp [Latest]

theorem earliest_perm {xs ys : List (Option Nat)} {o : Option Nat}
    (h : xs.Perm ys) : Earliest xs o ↔ Earliest ys o := by
  cases o <;> simp only [Earliest, h.mem_iff]

theorem latest_perm {xs ys : List (Option Nat)} {o : Option Nat}
    (h : xs.Perm ys) : Latest xs o ↔ Latest ys o := by
  cases o <;> simp only [Latest, h.mem_iff]

-- Accumulating from unknown computes the extrema. Unknown inputs are
-- ignored, and the result is unknown exactly when every input is.
theorem accumulate_correct (xs : List Contribution) :
    Earliest (xs.map (·.created)) (accumulate unknown xs).created ∧
      Latest (xs.map (·.modified)) (accumulate unknown xs).modified := by
  rw [accumulate_fields]
  exact ⟨earliest_cons_none.mp (earliest_fold _ _),
    latest_cons_none.mp (latest_fold _ _)⟩

theorem accumulate_nil : accumulate unknown [] = unknown := rfl

-- A cached result (local tables, snapshot) can be extended later.
theorem accumulate_append (xs ys : List Contribution) :
    accumulate unknown (xs ++ ys) =
      accumulate (accumulate unknown xs) ys :=
  List.foldl_append ..

theorem convergence {xs ys : List Contribution} (h : xs.Perm ys) :
    accumulate unknown xs = accumulate unknown ys := by
  have ⟨cx, mx⟩ := accumulate_correct xs
  have ⟨cy, my⟩ := accumulate_correct ys
  have hc := earliest_unique ((earliest_perm (h.map _)).mp cx) cy
  have hm := latest_unique ((latest_perm (h.map _)).mp mx) my
  cases hx : accumulate unknown xs
  cases hy : accumulate unknown ys
  simp_all

-- Examples: imported operations without dates, then clamped fields.
example :
    accumulate unknown [⟨none, none⟩, ⟨none, none⟩] = unknown := rfl
example : accumulate unknown [⟨some 5, some 9⟩, ⟨none, some 7⟩,
    ⟨some 3, some 3⟩] = ⟨some 3, some 9⟩ := rfl

end Times

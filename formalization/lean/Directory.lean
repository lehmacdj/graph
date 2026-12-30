-- Recovering from an ambiguous create of devices/v1/directory.
--
-- Candidate model, not an adopted rule. `ge sync add` sends a
-- conditional create of the directory and loses the response, so it
-- does not know whether its own create won. Assumed, not proved: the
-- graph and its single key authenticate every write; device IDs are
-- distinct and fixed for the attempt; the winning create holds exactly
-- its creator's ID; later writes only add arbitrary authenticated IDs
-- and never remove; no bucket loss. The device then knows only its own
-- ID and the directory's IDs as a finite unordered set, with no
-- history or linkage evidence. A `List Nat` stands for that set.
-- Which creators are possible depends on membership only. A policy
-- could look at order or repeats, but every possible creator allows
-- the same lists, so that doesn't help it.
namespace Directory

-- `Reach c d`: an execution whose create came from `c` ends at `d`.
inductive Reach (c : Nat) : List Nat → Prop where
  | create : Reach c [c]
  | add (x : Nat) {d : List Nat} : Reach c d → Reach c (x :: d)

-- Two lists describe the same set of IDs.
def Same (o o' : List Nat) : Prop := ∀ x, x ∈ o ↔ x ∈ o'

-- Some execution created by `c` ends at a directory observed as `o`.
def Possible (c : Nat) (o : List Nat) : Prop :=
  ∃ d, Reach c d ∧ Same d o

theorem Reach.mem {c : Nat} {d : List Nat} (r : Reach c d) : c ∈ d := by
  induction r with
  | create => simp
  | add x _ ih => exact List.mem_cons_of_mem x ih

theorem reach_append (c : Nat) (l : List Nat) : Reach c (l ++ [c]) := by
  induction l with
  | nil => exact .create
  | cons x l ih => exact .add x ih

-- Exactly the members could be the creator.
theorem possible_iff (c : Nat) (o : List Nat) : Possible c o ↔ c ∈ o := by
  constructor
  · rintro ⟨d, r, s⟩
    exact (s c).1 r.mem
  · intro h
    refine ⟨o ++ [c], reach_append c o, fun x => ?_⟩
    simp only [List.mem_append, List.mem_singleton]
    constructor
    · rintro (hx | hx)
      · exact hx
      · exact hx ▸ h
    · exact Or.inl

theorem possible_same {c : Nat} {o o' : List Nat} (s : Same o o') :
    Possible c o ↔ Possible c o' := by
  rw [possible_iff, possible_iff]
  exact s c

-- A permission to claim the create, given own ID and observation.
abbrev Policy := Nat → List Nat → Prop

-- No device that did not create the directory ever claims it.
def Safe (p : Policy) : Prop :=
  ∀ me c o, Possible c o → p me o → c = me

-- The real creator claims in every execution, expanded or not.
def Recovers (p : Policy) : Prop :=
  ∀ c o, Possible c o → p c o

-- Claim only when the directory is still exactly one's own ID.
def sole : Policy := fun me o => Same o [me]

-- On a nonempty observation, only `me` is a possible creator iff the
-- observation is `me` alone.
theorem sole_iff {me : Nat} {o : List Nat} (ne : ∃ x, x ∈ o) :
    (∀ c, Possible c o → c = me) ↔ sole me o := by
  simp only [possible_iff, sole, Same, List.mem_singleton]
  constructor
  · intro h x
    obtain ⟨y, hy⟩ := ne
    refine ⟨h x, fun hx => ?_⟩
    rw [hx, ← h y hy]
    exact hy
  · exact fun s c hc => (s c).1 hc

theorem sole_safe : Safe sole :=
  fun _ c o hc s => (sole_iff ⟨c, (possible_iff c o).1 hc⟩).2 s c hc

-- Every safe policy claims only where `sole` does, on nonempty sets.
theorem safe_le_sole {p : Policy} (safe : Safe p) {me : Nat}
    {o : List Nat} (ne : ∃ x, x ∈ o) (h : p me o) : sole me o :=
  (sole_iff ne).1 fun c hc => safe me c o hc h

-- `sole` still recovers a directory that nobody has expanded.
example (c : Nat) : sole c [c] := fun _ => Iff.rfl

-- Two histories over the same IDs. In the first `a` created the
-- directory and `b` joined; in the second the roles swap. The
-- device `a` observes the same set either way.
theorem two_histories {a b : Nat} :
    Reach a [b, a] ∧ Reach b [a, b] ∧ Same [b, a] [a, b] :=
  ⟨.add b .create, .add a .create, fun _ => by simp [or_comm]⟩

theorem no_safe_recovery (p : Policy) : ¬(Safe p ∧ Recovers p) := by
  rintro ⟨safe, recovers⟩
  obtain ⟨ra, rb, s⟩ := two_histories (a := 0) (b := 1)
  have claim : p 0 [1, 0] := recovers 0 _ ⟨_, ra, fun _ => Iff.rfl⟩
  have : 1 = 0 := safe 0 1 _ ⟨_, rb, fun x => (s x).symm⟩ claim
  exact absurd this (by decide)

-- Contrast, as an assumption only: a creator field written by the
-- create and preserved by every add decides the claim exactly.
structure Fielded where
  creator : Nat
  ids : List Nat

inductive ReachF (c : Nat) : Fielded → Prop where
  | create : ReachF c ⟨c, [c]⟩
  | add (x : Nat) {d : Fielded} :
      ReachF c d → ReachF c ⟨d.creator, x :: d.ids⟩

theorem ReachF.field_decides {c : Nat} {d : Fielded} (r : ReachF c d)
    (me : Nat) : d.creator = me ↔ c = me := by
  induction r with
  | create => exact Iff.rfl
  | add _ _ ih => exact ih

end Directory

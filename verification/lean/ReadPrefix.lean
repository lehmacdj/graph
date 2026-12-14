-- Which part of an announced history is reachable in a stable listing?
-- A segment is valid, opens, and holds every seq in its inclusive range.
-- All overlaps agree. Upgrades and drift do not block applying an
-- available next seq. The theorem concerns a static listing only.
namespace ReadPrefix

structure Segment where
  first : Nat
  last : Nat

def Contains (s : Segment) (n : Nat) : Prop :=
  s.first ≤ n ∧ n ≤ s.last

abbrev Listing := Segment → Prop

-- Physical coverage is weaker than coverage using only segments whose
-- last seq is at or below the announced head.
def Covers (held : Listing) (head : Nat) : Prop :=
  ∀ n, 1 ≤ n → n ≤ head → ∃ s, held s ∧ Contains s n

def Whole (held : Listing) (head : Nat) : Listing :=
  fun s => held s ∧ s.last ≤ head

-- Only the prefix through head is applied, even after opening a larger
-- segment. Any segment covering the next seq is an allowed choice.
inductive Reads (available : Listing) (head : Nat) : Nat → Nat → Prop
  | done : Reads available head head 0
  | take {v steps : Nat} {s : Segment} :
      v < head → available s → Contains s (v + 1) →
      Reads available head (min s.last head) steps →
      Reads available head v (steps + 1)

theorem catch_up {available : Listing} {head : Nat}
    (cover : Covers available head) (v : Nat) (h : v ≤ head) :
    ∃ steps, Reads available head v steps ∧ steps ≤ head - v := by
  by_cases e : v = head
  · subst v
    exact ⟨0, .done, by omega⟩
  obtain ⟨s, hs, next⟩ := cover (v+1) (by omega) (by omega)
  have := next.2
  obtain ⟨steps, run, bound⟩ := catch_up cover (min s.last head) (by omega)
  exact ⟨steps+1, .take (by omega) hs next run, by omega⟩
termination_by head - v
decreasing_by omega

theorem requires_coverage {available : Listing} {head v steps : Nat}
    (run : Reads available head v steps) :
    ∀ n, v < n → n ≤ head → ∃ s, available s ∧ Contains s n := by
  induction run with
  | done => intro n _ _; omega
  | @take v steps s _ hs next _ ih =>
    intro n afterV beforeHead
    by_cases h : n ≤ s.last
    · have := next.1
      exact ⟨s, hs, by constructor <;> omega⟩
    · exact ih n (by omega) beforeHead

-- Instantiate with either the whole listing or Whole held head.
theorem coverage_iff (available : Listing) (head : Nat) :
    Covers available head ↔ ∃ steps, Reads available head 0 steps := by
  constructor
  · intro cover
    obtain ⟨steps, run, _⟩ := catch_up cover 0 (Nat.zero_le _)
    exact ⟨steps, run⟩
  · rintro ⟨_, run⟩
    exact requires_coverage run

-- A segment ending exactly at the head alone need not cover a gap.
-- These objects can arise from merging 1..16 and restoring only a
-- singleton at 8. A fresh reader needs seq 1.
def mixed : Listing := fun s => s = ⟨1, 16⟩ ∨ s = ⟨8, 8⟩

example : ∃ s, mixed s ∧ s.last = 8 := ⟨⟨8, 8⟩, Or.inr rfl, rfl⟩

example : ¬∃ steps, Reads (Whole mixed 8) 8 0 steps := by
  rintro ⟨steps, run⟩
  cases run with
  | take _ held next _ =>
    rcases held with ⟨rfl | rfl, last⟩
    · exact absurd last (by decide)
    · exact absurd next.1 (by decide)

example : Reads mixed 8 0 1 :=
  .take (s := ⟨1, 16⟩) (by decide) (Or.inl rfl) ⟨by decide, by decide⟩ .done

end ReadPrefix

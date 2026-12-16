-- Progress of one active upload before its first status, without
-- mid-cut announcements. Count completed service steps, not seconds.
-- A step sends one pending segment or, if none remain, writes the
-- status. Work added to this cut before step i is extra i. New cuts
-- recorded separately don't add work here. Assume a fixed split, no
-- crashes or contention, and that each step eventually succeeds.
namespace Cut

abbrev Arrivals := Nat → Nat

-- The number of segment writes admitted to this cut in the first n
-- steps, including its original backlog. Only consulted while active.
def demand (initial : Nat) (extra : Arrivals) : Nat → Nat
  | 0 => initial
  | n + 1 => demand initial extra n + extra n

-- some 0 waits for the status write; none means it was published.
def serve (state : Option Nat) (extra : Nat) : Option Nat :=
  match state with
  | none => none
  | some backlog =>
    match backlog + extra with
    | 0 => none
    | left + 1 => some left

def run (initial : Nat) (extra : Arrivals) : Nat → Option Nat
  | 0 => some initial
  | n + 1 => serve (run initial extra n) (extra n)

variable {initial n left : Nat} {extra : Arrivals}

-- Exact remaining work, including when the sender has caught up with
-- the segments but has not yet published the status.
theorem active_iff :
    run initial extra n = some left ↔
      (∀ k ≤ n, k ≤ demand initial extra k) ∧
      n + left = demand initial extra n := by
  induction n generalizing left with
  | zero => simp [run, demand, eq_comm]
  | succ n ih =>
    constructor
    · intro h
      rw [run] at h
      cases e : run initial extra n with
      | none => simp [e, serve] at h
      | some p =>
        obtain ⟨all, total⟩ := ih.mp e
        simp only [e, serve] at h
        split at h
        · contradiction
        · injection h
          have next : n + 1 + left = demand initial extra (n + 1) := by
            rw [demand]
            omega
          refine ⟨fun k hk => ?_, next⟩
          rcases Nat.eq_or_lt_of_le hk with rfl | hlt
          · omega
          · exact all k (Nat.le_of_lt_succ hlt)
    · rintro ⟨all, total⟩
      have prev := all n (Nat.le_succ n)
      let p := demand initial extra n - n
      have active : run initial extra n = some p :=
        ih.mpr ⟨fun k hk => all k (Nat.le.step hk), by unfold p; omega⟩
      rw [demand] at total
      have count : p + extra n = left + 1 := by unfold p; omega
      simp [run, serve, active, count]

-- There must have been a service step left for the status at some
-- prefix, even if more cuts would have arrived after that prefix.
theorem published_iff :
    run initial extra n = none ↔ ∃ k ≤ n, demand initial extra k < k := by
  constructor
  · intro h
    apply Classical.byContradiction
    intro hnone
    have no : ∀ k ≤ n, k ≤ demand initial extra k :=
      fun k hk => Nat.le_of_not_lt fun lt => hnone ⟨k, hk, lt⟩
    have le := no n (Nat.le_refl n)
    have still : run initial extra n = some (demand initial extra n - n) :=
      active_iff.mpr ⟨no, by omega⟩
    simp [h] at still
  · rintro ⟨k, hk, lt⟩
    cases e : run initial extra n with
    | none => rfl
    | some x => exact (Nat.not_le.mpr lt ((active_iff.mp e).1 k hk)).elim

theorem frozen (initial : Nat) :
    run initial (fun _ => 0) n = none ↔ initial < n := by
  have eq (k : Nat) : demand initial (fun _ => 0) k = initial := by
    induction k with
    | zero => rfl
    | succ k ih => simp [demand, ih]
  rw [published_iff]
  simp only [eq]
  exact ⟨fun ⟨_, le, lt⟩ => Nat.lt_of_lt_of_le lt le,
    fun lt => ⟨n, Nat.le_refl n, lt⟩⟩

-- This covers finitely many later cuts and bounded retargeting. The
-- bound is on *additional segment work*, not on the number of edits.
theorem bounded (limit : Nat)
    (cap : demand initial extra (initial + limit + 1) ≤ initial + limit) :
    run initial extra (initial + limit + 1) = none := by
  exact published_iff.mpr ⟨_, Nat.le_refl _, by omega⟩

-- One new segment joins before every step. Any finite delay is
-- possible given enough free seqs. Every service step is productive.
theorem chasing (initial n : Nat) :
    run initial (fun _ => 1) n = some initial := by
  induction n with
  | zero => rfl
  | succ n ih => simp [run, serve, ih]

end Cut

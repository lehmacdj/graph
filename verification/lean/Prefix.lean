-- Catch-up after loading a snapshot, for one writer's operation log.
--
-- Abstraction (what this file assumes rather than checks):
-- * Seqs are the writer's positive sequence numbers; a set of seqs is a
--   `Nat → Prop`. Seq 0 is never consulted (replay looks at `k + 1`), so
--   positivity needs no hypothesis.
-- * `base` is the seq the snapshot covers through; `head` is the writer's
--   head that both catch-up and local replay are capped by.
-- * `retained` are seqs whose bytes are still in the local op table,
--   `fetched` those obtained from the remote. Bytes are not modelled:
--   a seq in a set stands for its bytes being present and valid.
-- * Catch-up applies every seq in `(base, v]`; it stops at `v` because it
--   reached `head` or because the next seq is available nowhere.
-- * The final op table holds exactly the retained rows and the applied
--   ones: catch-up fills no other gap.
namespace Prefix

structure CatchUp where
  base : Nat
  head : Nat
  v : Nat
  retained : Nat → Prop
  fetched : Nat → Prop
  final : Nat → Prop
  base_le_v : base ≤ v
  v_le_head : v ≤ head
  avail : ∀ s, base < s → s ≤ v → retained s ∨ fetched s
  stop : v = head ∨ ¬(retained (v + 1) ∨ fetched (v + 1))
  final_iff : ∀ s, final s ↔ retained s ∨ (base < s ∧ s ≤ v)

-- Local replay from 0: advance while the next seq is in `ops` and the
-- head is not reached. `Stops ops head n` means replay ends at `n`,
-- i.e. `n` ends the longest contiguous prefix of `ops` capped by `head`.
inductive Reaches (ops : Nat → Prop) (head : Nat) : Nat → Prop
  | start : Reaches ops head 0
  | step {k} : Reaches ops head k → k < head → ops (k + 1) →
      Reaches ops head (k + 1)

def Stops (ops : Nat → Prop) (head n : Nat) : Prop :=
  Reaches ops head n ∧ (n < head → ¬ops (n + 1))

theorem reaches_iff (ops : Nat → Prop) (head n : Nat) :
    Reaches ops head n ↔ n ≤ head ∧ (∀ s, 1 ≤ s → s ≤ n → ops s) := by
  constructor
  · intro r
    induction r with
    | start => exact ⟨Nat.zero_le _, fun _ _ _ => by omega⟩
    | @step k _ lt row ih =>
      refine ⟨lt, ?_⟩
      intro s pos le
      by_cases h : s = k + 1
      · exact h.symm ▸ row
      · exact ih.2 s pos (by omega)
  · induction n with
    | zero => exact fun _ => .start
    | succ k ih =>
      rintro ⟨le, all⟩
      exact .step (ih ⟨by omega, fun s pos h => all s pos (by omega)⟩)
        le (all _ (by omega) (by omega))

-- Offline reconstruction of a saved vector entry for another writer.
-- "known" includes invalid rows and excludes rows awaiting an upgrade.
-- A full log alone doesn't establish either the cap or decodability.
theorem replay_target_iff (stored known : Nat → Prop) (head target : Nat) :
    Stops (fun s => stored s ∧ known s) (min head target) target ↔
      target ≤ head ∧ (∀ s, 1 ≤ s → s ≤ target → stored s ∧ known s) := by
  rw [Stops, reaches_iff]
  simp [show ¬target < min head target by omega, Nat.le_min]

-- Catch-up leaves `v + 1` out of the final table unless `v` is the head.
theorem not_final_succ (c : CatchUp) (h : c.v < c.head) :
    ¬c.final (c.v + 1) := by
  rw [c.final_iff]
  rcases c.stop with e | n
  · omega
  · intro hf
    rcases hf with r | ⟨_, le⟩
    · exact n (Or.inl r)
    · omega

-- Main result: if the final table covers `1..v`, local replay stops at
-- exactly `v`.
theorem replay_stops_iff (c : CatchUp)
    (covers : ∀ s, 1 ≤ s → s ≤ c.v → c.final s) (n : Nat) :
    Stops c.final c.head n ↔ n = c.v := by
  rw [Stops, reaches_iff]
  have := c.v_le_head
  constructor
  · rintro ⟨⟨le, rows⟩, stopped⟩
    rcases Nat.lt_trichotomy n c.v with h | h | h
    · exact absurd (covers (n + 1) (by omega) h) (stopped (by omega))
    · exact h
    · exact absurd (rows (c.v + 1) (by omega) h) (not_final_succ c (by omega))
  · rintro rfl
    exact ⟨⟨this, covers⟩, not_final_succ c⟩

-- A retry of fetched-but-deferred rows after local replay cannot pass
-- the stopping point either. No new bytes arrive between rebuilds.
theorem replay_and_retry (c : CatchUp)
    (baseStored : ∀ s, 1 ≤ s → s ≤ c.base → c.retained s)
    (deferred : Nat → Prop) (source : ∀ s, deferred s → c.fetched s)
    (n : Nat) :
    (Stops c.final c.head n ∧ (n < c.head → ¬deferred (n + 1))) ↔ n = c.v := by
  have covers : ∀ s, 1 ≤ s → s ≤ c.v → c.final s := by
    intro s pos bound
    rw [c.final_iff]
    by_cases h : s ≤ c.base
    · exact Or.inl (baseStored s pos h)
    · exact Or.inr ⟨by omega, bound⟩
  rw [replay_stops_iff c covers]
  refine ⟨And.left, ?_⟩
  rintro rfl
  refine ⟨rfl, ?_⟩
  intro lt row
  rcases c.stop with eq | gap
  · omega
  · exact gap (Or.inr (source _ row))

-- Requiring every retained row to be replayable is too strong: a row
-- kept past a gap is never reached. Snapshot through 2, head 4, rows
-- 1, 2 and 4 retained, seq 3 available nowhere, so catch-up stops at 2.
def gapped : CatchUp where
  base := 2
  head := 4
  v := 2
  retained s := s = 1 ∨ s = 2 ∨ s = 4
  fetched _ := False
  final s := s = 1 ∨ s = 2 ∨ s = 4
  base_le_v := by decide
  v_le_head := by decide
  avail := by intro s _ _; omega
  stop := by simp
  final_iff := by intro s; omega

theorem gapped_covers : ∀ s, 1 ≤ s → s ≤ gapped.v → gapped.final s := by
  intro s _ h; simp only [gapped] at *; omega

theorem gapped_not_all_replayable :
    ¬∃ n, Stops gapped.final gapped.head n ∧
      ∀ s, gapped.retained s → s ≤ n := by
  rintro ⟨n, st, all⟩
  have := (replay_stops_iff gapped gapped_covers n).1 st
  have := all 4 (by simp [gapped])
  simp [gapped] at *
  omega

-- Tests.

example : Stops gapped.final gapped.head 2 :=
  (replay_stops_iff gapped gapped_covers 2).2 rfl

example : ¬Stops gapped.final gapped.head 4 := fun h => by
  have := (replay_stops_iff gapped gapped_covers 4).1 h
  simp [gapped] at this

-- Fetched rows fill the gap: catch-up and replay both reach the head.
def filled : CatchUp where
  base := 2
  head := 4
  v := 4
  retained s := s = 1 ∨ s = 2 ∨ s = 4
  fetched s := s = 3
  final s := s = 1 ∨ s = 2 ∨ s = 4 ∨ (2 < s ∧ s ≤ 4)
  base_le_v := by decide
  v_le_head := by decide
  avail := by intro s _ _; omega
  stop := Or.inl rfl
  final_iff := by intro s; omega

example : Stops filled.final filled.head 4 :=
  (replay_stops_iff filled
    (by intro s _ h; simp only [filled] at *; omega) 4).2 rfl

end Prefix

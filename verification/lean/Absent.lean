-- What would keep every possible earlier status safe after loss?
-- See open-questions.md#missing-own-status.
--
-- One live device has recorded k as its last announced seq. Its own
-- status is absent, the directory has no retirement proof, and its
-- segments and any other evidence it can see are fixed. Assumed, not
-- proved: `possible` holds of every status that may have existed
-- before, consistent with those observations, and may be any predicate,
-- including the empty one; k and every possible head are at most a
-- known N (the last local seq or the wire cap); `ok i` says that stable
-- evidence lets the device make seq i readable before recreating (a
-- matching remote operation, or retained local bytes it uploads first),
-- with no new outside loss meanwhile. `ok` doesn't depend on the head
-- that is written. That fits readers that open a segment crossing the
-- head, or evidence with no such segment. For readers that skip those,
-- 1..2 alone supplies seq 1 at head 2 but not at head 1, and the
-- results below do not apply (restored-head-inside-segment).
--
-- A full-log device checks through k. A device without the full log
-- can miss a gap in the middle. Even checking through k is weaker than
-- keeping every possible old status as `Keeps` does in Status.lean.
-- Retirement is permanent, but how to preserve an unseen retirement
-- across status loss is open.
namespace Absent

structure State where
  head : Nat
  retired : Bool

-- Seqs 1..h can all be made readable. Vacuous for h = 0.
def Covers (ok : Nat → Prop) (h : Nat) : Prop :=
  ∀ i, 0 < i → i ≤ h → ok i

theorem Covers.mono {ok : Nat → Prop} {a b : Nat} (c : Covers ok b)
    (ab : a ≤ b) : Covers ok a :=
  fun i p le => c i p (Nat.le_trans le ab)

-- The largest i ≤ n with p i, or 0: a finite maximum.
def top (p : Nat → Prop) [DecidablePred p] : Nat → Nat
  | 0 => 0
  | n + 1 => if p (n + 1) then n + 1 else top p n

section Top
variable {p : Nat → Prop} [DecidablePred p]

theorem top_le (n : Nat) : top p n ≤ n := by
  induction n with
  | zero => exact Nat.le_refl 0
  | succ n ih => unfold top; split <;> omega

theorem le_top {i : Nat} (pi : p i) : ∀ {n}, i ≤ n → i ≤ top p n
  | 0, le => le
  | n + 1, le => by
    unfold top; split
    · exact le
    · have : i ≠ n + 1 := fun e => by simp_all
      exact le_top pi (by omega)

theorem top_spec (n : Nat) : top p n = 0 ∨ p (top p n) := by
  induction n with
  | zero => exact .inl rfl
  | succ n ih => unfold top; split <;> simp_all
end Top

variable (N k : Nat) (possible : State → Prop) (ok : Nat → Prop)

-- A live recreation at h that is safe whichever old status existed.
def Robust (h : Nat) : Prop :=
  h ≤ N ∧ k ≤ h ∧ Covers ok h ∧
    ∀ s, possible s → s.retired = false ∧ s.head ≤ h

-- The maximum of k and every possible head, decided classically.
def Needed (i : Nat) : Prop := i = k ∨ ∃ s, possible s ∧ s.head = i

noncomputable instance : DecidablePred (Needed k possible) :=
  fun _ => Classical.propDecidable _

noncomputable def least : Nat := top (Needed k possible) N

theorem least_min {h : Nat} (r : Robust N k possible ok h) :
    least N k possible ≤ h := by
  unfold least
  rcases top_spec (p := Needed k possible) N with z | e | ⟨s, ps, e⟩
  · rw [z]; exact Nat.zero_le h
  · rw [e]; exact r.2.1
  · rw [← e]; exact (r.2.2.2 s ps).2

-- 1..k and the whole prefix of every possible status, which is live.
def Recoverable : Prop :=
  Covers ok k ∧ ∀ s, possible s → s.retired = false ∧ Covers ok s.head

theorem robust_iff (kN : k ≤ N) (bound : ∀ s, possible s → s.head ≤ N) :
    (∃ h, Robust N k possible ok h) ↔ Recoverable k possible ok := by
  constructor
  · exact fun ⟨_, _, kh, c, all⟩ =>
      ⟨c.mono kh, fun s ps => ⟨(all s ps).1, c.mono (all s ps).2⟩⟩
  · intro ⟨ck, live⟩
    refine ⟨least N k possible, top_le N, le_top (.inl rfl) kN, ?_,
      fun s ps => ⟨(live s ps).1, le_top (.inr ⟨s, ps, rfl⟩) (bound s ps)⟩⟩
    unfold least
    rcases top_spec (p := Needed k possible) N with z | e | ⟨s, ps, e⟩
    · rw [z]; exact fun i p le => absurd le (by omega)
    · rw [e]; exact ck
    · rw [← e]; exact (live s ps).2

-- Complete history does not help if an unseen retirement at k may
-- have happened: the local rule passes, but no live head is robust.
example : ¬ ∃ h, Robust N k
    (fun s => s = ⟨k, false⟩ ∨ s = ⟨k, true⟩) (fun _ => True) h :=
  fun ⟨_, _, _, _, all⟩ => nomatch (all ⟨k, true⟩ (.inr rfl)).1

-- Another database could have announced 120, with 101..120 now
-- lost to this device. Its own lost PUT response alone cannot explain
-- that loss, since it keeps unacknowledged operations. Recreating 100
-- lowers a possible head, and any h ≥ 120 announces a lost seq.
example : Covers (· ≤ 100) 100 ∧ ¬ ∃ h, Robust 200 100
    (fun s => s = ⟨100, false⟩ ∨ s = ⟨120, false⟩) (· ≤ 100) h := by
  refine ⟨fun _ _ le => le, fun ⟨h, _, _, c, all⟩ => ?_⟩
  have : 120 ≤ h := (all _ (.inr rfl)).2
  have : 101 ≤ 100 := c 101 (by decide) (by omega)
  exact absurd this (by decide)

end Absent

-- One readable status, no bucket loss or rollback. Only the announced
-- head and the retirement bit matter here. Sequence numbers are Nat,
-- abstracting from the wire bound. See object-storage.md and
-- retiring-pausing-and-rejoining.md.
namespace Status

structure State where
  head : Nat
  retired : Bool
  deriving DecidableEq

def Keeps (old new : State) : Prop :=
  old.head ≤ new.head ∧ (old.retired = true → new.retired = true)

theorem Keeps.trans {a b c : State} (ab : Keeps a b) (bc : Keeps b c) :
    Keeps a c :=
  ⟨Nat.le_trans ab.1 bc.1, fun h => bc.2 (ab.2 h)⟩

-- The first argument is the version used to prepare the body. A
-- live writer announces a nondecreasing head. A retirement keeps the
-- head. A restore may raise either a live or a retired head, and may
-- set a lost retirement again in the same write.
inductive Prepares : State → State → Prop where
  | announce (h k : Nat) : h ≤ k → Prepares ⟨h, false⟩ ⟨k, false⟩
  | retire (h : Nat) : Prepares ⟨h, false⟩ ⟨h, true⟩
  | restore (h k : Nat) (r : Bool) :
      h ≤ k → Prepares ⟨h, r⟩ ⟨k, r⟩
  | reassert (h k : Nat) : h ≤ k → Prepares ⟨h, false⟩ ⟨k, true⟩

theorem Prepares.keeps {a b : State} (p : Prepares a b) : Keeps a b := by
  cases p <;> simp_all [Keeps]

-- Necessary as well as sufficient to protect these facts for every
-- proposed body. A stale retirement can lose the newer head. A live
-- announcement can undo retirement even if the new head is higher.
theorem safe_iff (server read : State) :
    (∀ body, Prepares read body → Keeps server body) ↔ Keeps server read := by
  constructor
  · intro safe
    obtain ⟨h, r⟩ := read
    cases r
    · exact ⟨(safe _ (.retire h)).1,
        (safe _ (.announce h (h + 1) (Nat.le_succ h))).2⟩
    · exact safe _ (.restore h h true (Nat.le_refl _))
  · exact fun h _ p => h.trans p.keeps

-- Model successful conditional PUTs only. Same-tag snapshots must
-- agree on both facts, without needing unique tags for identical facts.
-- A failed request changes nothing. An acknowledged or unacknowledged
-- commit is one step. The proposal must use the same view as the token.
variable {Token : Type} (agrees : Token → State → Prop)

inductive Writes : State → State → Prop where
  | start (s) : Writes s s
  | put {start server read body} (etag : Token) :
      Writes start server →
      agrees etag server → agrees etag read →
      Prepares read body → Writes start body

theorem monotone
    (binding : ∀ e x y, agrees e x → agrees e y → x = y)
    {a b : State} (w : Writes agrees a b) : Keeps a b := by
  induction w with
  | start => exact ⟨Nat.le_refl _, id⟩
  | put e _ serverTag readTag prepared ih =>
    have eq := binding e _ _ serverTag readTag
    rw [← eq] at prepared
    exact ih.trans prepared.keeps

-- No server-side tag collision is needed to break either fact when
-- the client refreshes just the precondition on an old body.
example : Prepares ⟨100, false⟩ ⟨100, true⟩ ∧
    ¬ Keeps ⟨120, false⟩ ⟨100, true⟩ :=
  ⟨.retire 100, by simp [Keeps]⟩

example : Prepares ⟨100, false⟩ ⟨120, false⟩ ∧
    ¬ Keeps ⟨100, true⟩ ⟨120, false⟩ :=
  ⟨.announce 100 120 (by decide), by simp [Keeps]⟩

end Status

-- Who writes a status, in devices-and-the-directory.md, for one foreign id. Only two
-- intents: a restore that knows no retirement of the id, and a union.
-- Each prefix is uploaded and confirmed. Each intent applies atomically
-- to the current status (a conditional write against a fresh read, or
-- no write). No loss, explicit retirement or reasserted retirement.
namespace ForeignStatus
open Status

-- The seq is the last one the writer holds without a gap.
inductive Intent where
  | restore (seq : Nat)
  | union (seq : Nat)

def Intent.seq : Intent → Nat
  | .restore k | .union k => k

-- The retirement bit that an intent gives a missing status.
def Intent.retires : Intent → Bool
  | .restore _ => false
  | .union _ => true

-- None is a missing status.
def apply (i : Intent) : Option State → Option State
  | none => some ⟨i.seq, i.retires⟩
  | some s => some ⟨max s.head i.seq, s.retired⟩

theorem apply_idem (i : Intent) (o : Option State) :
    apply i (apply i o) = apply i o := by
  cases o <;> simp [apply, Nat.max_assoc]

-- On a present status an intent is a restore step, so it keeps both
-- facts and fits the Writes model above.
theorem apply_keeps (i : Intent) (s : State) :
    ∃ t, apply i (some s) = some t ∧ Prepares s t ∧ Keeps s t :=
  let p : Prepares s _ := .restore _ _ _ (Nat.le_max_left s.head i.seq)
  ⟨_, rfl, p, p.keeps⟩

theorem commute_iff (i j : Intent) (o : Option State) :
    apply i (apply j o) = apply j (apply i o) ↔
      o.isSome ∨ i.retires = j.retires := by
  cases o with
  | none =>
    simp [apply, Nat.max_comm j.seq i.seq]
    exact eq_comm
  | some s => simp [apply, Nat.max_assoc, Nat.max_comm i.seq j.seq]

-- Intents in the order their writes take effect.
def run (o : Option State) (l : List Intent) : Option State :=
  l.foldl (fun o i => apply i o) o

def top (l : List Intent) : Nat := (l.map Intent.seq).foldr max 0

theorem top_le_iff {l : List Intent} {n : Nat} :
    top l ≤ n ↔ ∀ i ∈ l, i.seq ≤ n := by
  induction l with
  | nil => simp [top]
  | cons i l ih => rw [List.forall_mem_cons, ← ih]; exact Nat.max_le

theorem run_some (s : State) (l : List Intent) :
    run (some s) l = some ⟨max s.head (top l), s.retired⟩ := by
  induction l generalizing s with
  | nil => simp [run, top]
  | cons i l ih =>
    show run (some ⟨max s.head i.seq, s.retired⟩) l = _
    rw [ih]; simp [top, Nat.max_assoc]

theorem run_nil : run none [] = none := rfl

theorem run_none_cons (i : Intent) (l : List Intent) :
    run none (i :: l) = some ⟨top (i :: l), i.retires⟩ := by
  show run (some ⟨i.seq, i.retires⟩) l = _
  rw [run_some]; rfl

-- Reordering and repeating the same intents leaves the final head alone.
theorem top_congr {l l' : List Intent} (same : ∀ i, i ∈ l ↔ i ∈ l') :
    top l = top l' := by
  have le {a b : List Intent} (h : ∀ i ∈ a, i ∈ b) : top a ≤ top b :=
    top_le_iff.2 fun i m => top_le_iff.1 (Nat.le_refl _) i (h i m)
  exact Nat.le_antisymm (le fun i => (same i).1) (le fun i => (same i).2)

theorem run_some_congr (s : State) {l l' : List Intent}
    (same : ∀ i, i ∈ l ↔ i ∈ l') :
    run (some s) l = run (some s) l' := by
  rw [run_some, run_some, top_congr same]

-- When missing, the first write's kind decides retirement.
example : run none [.restore 5, .union 5] = some ⟨5, false⟩ ∧
    run none [.union 5, .restore 5] = some ⟨5, true⟩ := ⟨rfl, rfl⟩

end ForeignStatus

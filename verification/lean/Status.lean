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
-- head. A restore may raise either a live or a retired head.
inductive Prepares : State → State → Prop where
  | announce (h k : Nat) : h ≤ k → Prepares ⟨h, false⟩ ⟨k, false⟩
  | retire (h : Nat) : Prepares ⟨h, false⟩ ⟨h, true⟩
  | restore (h k : Nat) (r : Bool) :
      h ≤ k → Prepares ⟨h, r⟩ ⟨k, r⟩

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

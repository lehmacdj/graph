-- A paged scan finds a segment that holds an operation even while
-- compactors delete segments with stale witnesses.
--
-- Candidate, not adopted. Fix a writer, one seq and one operation at
-- that seq. `Good x` says that segment name `x` carries exactly this
-- operation at the seq. Names are `Nat` ranks in the immutable order in
-- which the bucket lists objects.
--
-- A run starts with a live set holding at least one Good name, `ever`
-- equal to it, nothing checked and the cursor before every name.
-- Events, interleaved freely:
-- * `insert z`: a `PUT` of `z`, including one that re-creates a name
--   that was deleted earlier. Nothing is assumed about its payload, so
--   it may carry a conflicting operation at the seq.
-- * `delete x y`: deletes `x`. If `x` is Good, `y` must be Good, ranked
--   strictly after `x` and live at some point (`y ∈ ever`); it may have
--   been deleted since. Other names are deleted without a witness.
-- * `page d`: a completed listing page from the cursor `c` adds every
--   live name in `[c, d)` to `checked` and moves the cursor to `d`. It
--   idealizes that every listed object could be opened and checked, and
--   the result kept. The proof never uses `c ≤ d`, so pages need not be
--   monotone.
-- * `restart`: when a page cannot be completed, the scan starts over
--   and drops what it has checked.
--
-- Limits. No outside loss (bucket failure, manual deletion, lifecycle
-- rules). A page is an atomic view of the live names in its range; no
-- other listing guarantees are modelled. The scan need not finish.
namespace Scan

structure St where
  live : Nat → Prop
  ever : Nat → Prop
  checked : Nat → Prop
  cursor : Nat

variable (Good : Nat → Prop)

inductive Step : St → St → Prop
  | insert (s : St) (z : Nat) :
      Step s ⟨fun a => s.live a ∨ a = z, fun a => s.ever a ∨ a = z,
        s.checked, s.cursor⟩
  | delete (s : St) (x y : Nat) : (Good x → s.ever y ∧ Good y ∧ x < y) →
      Step s ⟨fun a => s.live a ∧ a ≠ x, s.ever, s.checked, s.cursor⟩
  | page (s : St) (d : Nat) :
      Step s ⟨s.live, s.ever,
        fun a => s.checked a ∨ (s.live a ∧ s.cursor ≤ a ∧ a < d), d⟩
  | restart (s : St) : Step s ⟨s.live, s.ever, fun _ => False, 0⟩

inductive Reach : St → Prop
  | init (l : Nat → Prop) (g : Nat) : l g → Good g →
      Reach ⟨l, l, fun _ => False, 0⟩
  | step {s t : St} : Reach s → Step Good s t → Reach t

-- Stale witnesses stay sound: every Good name ever live has a live Good
-- name at or after it.
def Covered (s : St) : Prop :=
  ∀ e, s.ever e → Good e → ∃ w, s.live w ∧ Good w ∧ e ≤ w

-- The scan has checked a Good name, or one is live at or past the
-- cursor.
def Found (s : St) : Prop :=
  (∃ x, s.checked x ∧ Good x) ∨ ∃ w, s.live w ∧ Good w ∧ s.cursor ≤ w

structure Inv (s : St) : Prop where
  seen : ∃ e, s.ever e ∧ Good e
  covered : Covered Good s
  found : Found Good s

-- Deleting `x` leaves a live Good name at or after any live Good `w`:
-- `w` itself, or if `w = x` one at or after the witness for `x`.
theorem delete_keeps {s : St} (cov : Covered Good s) {x y : Nat}
    (hj : Good x → s.ever y ∧ Good y ∧ x < y) {w : Nat}
    (hw : s.live w) (hg : Good w) :
    ∃ v, (s.live v ∧ v ≠ x) ∧ Good v ∧ w ≤ v := by
  by_cases hwx : w = x
  · obtain ⟨hy, hgy, hxy⟩ := hj (hwx ▸ hg)
    obtain ⟨v, hv, hgv, hyv⟩ := cov y hy hgy
    exact ⟨v, ⟨hv, by omega⟩, hgv, by omega⟩
  · exact ⟨w, ⟨hw, hwx⟩, hg, Nat.le_refl w⟩

theorem reach_inv {s : St} (h : Reach Good s) : Inv Good s := by
  induction h with
  | init l g hl hg =>
    exact ⟨⟨g, hl, hg⟩, fun e he hge => ⟨e, he, hge, Nat.le_refl e⟩,
      Or.inr ⟨g, hl, hg, Nat.zero_le g⟩⟩
  | step _ hst ih =>
    obtain ⟨seen, cov, found⟩ := ih
    cases hst with
    | insert z =>
      refine ⟨?_, ?_, ?_⟩
      · obtain ⟨e, he, hg⟩ := seen
        exact ⟨e, Or.inl he, hg⟩
      · rintro e (he | he) hg
        · obtain ⟨w, hw, hgw, hew⟩ := cov e he hg
          exact ⟨w, Or.inl hw, hgw, hew⟩
        · exact ⟨e, Or.inr he, hg, Nat.le_refl e⟩
      · rcases found with found | ⟨w, hw, hg, hle⟩
        · exact Or.inl found
        · exact Or.inr ⟨w, Or.inl hw, hg, hle⟩
    | delete x y hj =>
      refine ⟨seen, ?_, ?_⟩
      · intro e he hg
        obtain ⟨w, hw, hgw, hew⟩ := cov e he hg
        obtain ⟨v, hv, hgv, hwv⟩ := delete_keeps Good cov hj hw hgw
        exact ⟨v, hv, hgv, Nat.le_trans hew hwv⟩
      · rcases found with found | ⟨w, hw, hg, hle⟩
        · exact Or.inl found
        · obtain ⟨v, hv, hgv, hwv⟩ := delete_keeps Good cov hj hw hg
          exact Or.inr ⟨v, hv, hgv, Nat.le_trans hle hwv⟩
    | page d =>
      -- A live Good name past the cursor is either in this page, so
      -- checked now, or still past the new cursor.
      refine ⟨seen, cov, ?_⟩
      rcases found with ⟨x, hx, hg⟩ | ⟨w, hw, hg, hle⟩
      · exact Or.inl ⟨x, Or.inl hx, hg⟩
      · by_cases hwd : w < d
        · exact Or.inl ⟨w, Or.inr ⟨hw, hle, hwd⟩, hg⟩
        · exact Or.inr ⟨w, hw, hg, Nat.not_lt.mp hwd⟩
    | restart =>
      -- The Good name that started the run is covered by a live one.
      obtain ⟨e, he, hg⟩ := seen
      obtain ⟨w, hw, hgw, _⟩ := cov e he hg
      exact ⟨⟨e, he, hg⟩, cov, Or.inr ⟨w, hw, hgw, Nat.zero_le w⟩⟩

-- In every reachable state the scan has checked a Good name or a live
-- Good name remains at or past the cursor.
theorem reach_found {s : St} (h : Reach Good s) : Found Good s :=
  (reach_inv Good h).found

-- Once no live name remains at or past the cursor, the scan has checked
-- a Good name, even if that name has been deleted since.
theorem end_checked {s : St} (h : Reach Good s)
    (done : ∀ a, s.live a → a < s.cursor) : ∃ x, s.checked x ∧ Good x := by
  rcases reach_found Good h with found | ⟨w, hw, _, hle⟩
  · exact found
  · exact absurd (done w hw) (Nat.not_lt.mpr hle)

-- Model Good by an immutable payload: `payload x` is the value that name
-- `x` holds at the seq, if any, and `expected` the original operation.
-- If the checked names that hold the seq agree when the scan ends, they
-- all hold `expected`, and at least one does.
theorem end_value {Val : Type} (payload : Nat → Option Val)
    (expected : Val) {s : St}
    (h : Reach (fun x => payload x = some expected) s)
    (done : ∀ a, s.live a → a < s.cursor)
    (agree : ∀ x y a b, s.checked x → s.checked y →
      payload x = some a → payload y = some b → a = b) :
    (∃ x, s.checked x ∧ payload x = some expected) ∧
      ∀ x a, s.checked x → payload x = some a → a = expected :=
  let ⟨g, hg, hga⟩ := end_checked _ h done
  ⟨⟨g, hg, hga⟩, fun x a hx ha => agree x g a expected hx hg ha hga⟩

end Scan

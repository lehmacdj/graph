-- A paged scan finds a segment that holds an operation even while
-- compactors delete segments with stale witnesses.
--
-- Candidate, not adopted. Fix a writer, one seq and one operation at
-- that seq. `Good x` says that segment name `x` carries exactly this
-- operation at the seq. Names are `Nat`s. The bucket lists names by
-- `group` (for example the segment's end seq): a page covers a range of
-- complete groups. A group may hold any number of names, and nothing is
-- assumed about their order within it. `outranks y x` is a fixed strict
-- order on names, independent of `group`, as in Compaction.lean.
--
-- A run starts with a live set holding at least one Good name, `ever`
-- equal to it, nothing checked and the cursor before every group.
-- Events, interleaved freely:
-- * `insert z`: a `PUT` of `z`, including one that re-creates a name
--   that was deleted earlier. Nothing is assumed about its payload, so
--   it may carry a conflicting operation at the seq.
-- * `delete x y`: deletes `x`. If `x` is Good, `y` must be Good,
--   outrank `x`, be in the same group as `x` or a later one, and have
--   been live at some point (`y ∈ ever`); it may have been deleted
--   since. A pass that checked a witness before the scan began needs
--   the run to start earlier, with `restart` where the scan begins.
--   Other names are deleted without a witness.
-- * `page d`: a completed listing page from the cursor `c` adds every
--   live name whose group is in `[c, d)` to `checked` and moves the
--   cursor to `d`. It idealizes that every listed object could be
--   opened and checked, and the result kept. The proof never uses
--   `c ≤ d`, so pages need not be monotone.
-- * `restart`: when a page cannot be completed, the scan starts over
--   and drops what it has checked.
--
-- The former scan in strict name order is the case `group = id` and
-- `outranks y x := x < y`; see `Scan.end_value` at the end.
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

namespace Grouped

variable (group : Nat → Nat) (outranks : Nat → Nat → Prop)
  (Good : Nat → Prop)

inductive Step : St → St → Prop
  | insert (s : St) (z : Nat) :
      Step s ⟨fun a => s.live a ∨ a = z, fun a => s.ever a ∨ a = z,
        s.checked, s.cursor⟩
  | delete (s : St) (x y : Nat) :
      (Good x → s.ever y ∧ Good y ∧ outranks y x ∧ group x ≤ group y) →
      Step s ⟨fun a => s.live a ∧ a ≠ x, s.ever, s.checked, s.cursor⟩
  | page (s : St) (d : Nat) :
      Step s ⟨s.live, s.ever, fun a => s.checked a ∨
        (s.live a ∧ s.cursor ≤ group a ∧ group a < d), d⟩
  | restart (s : St) : Step s ⟨s.live, s.ever, fun _ => False, 0⟩

inductive Reach : St → Prop
  | init (l : Nat → Prop) (g : Nat) : l g → Good g →
      Reach ⟨l, l, fun _ => False, 0⟩
  | step {s t : St} : Reach s → Step group outranks Good s t → Reach t

-- Stale witnesses stay sound: every Good name ever live is itself live
-- or outranked by a live Good name, in its own group or a later one.
def Covered (s : St) : Prop :=
  ∀ e, s.ever e → Good e →
    ∃ w, s.live w ∧ Good w ∧ (w = e ∨ outranks w e) ∧ group e ≤ group w

-- The scan has checked a Good name, or one is live in a group at or
-- past the cursor.
def Found (s : St) : Prop :=
  (∃ x, s.checked x ∧ Good x) ∨ ∃ w, s.live w ∧ Good w ∧ s.cursor ≤ group w

structure Inv (s : St) : Prop where
  seen : ∃ e, s.ever e ∧ Good e
  covered : Covered group outranks Good s
  found : Found group Good s

variable {outranks} in
theorem at_least_trans
    (trans : ∀ a b c, outranks a b → outranks b c → outranks a c)
    {a b c : Nat} :
    (a = b ∨ outranks a b) → (b = c ∨ outranks b c) →
      (a = c ∨ outranks a c) := by
  rintro (rfl | hab) (rfl | hbc)
  · exact Or.inl rfl
  · exact Or.inr hbc
  · exact Or.inr hab
  · exact Or.inr (trans a b c hab hbc)

-- Deleting `x` leaves a live Good name at or above any live Good `w`,
-- in its group or a later one: `w` itself, or if `w = x` the live name
-- covering the witness `y`. That name outranks `x`, so it is not `x`.
theorem delete_keeps (irrefl : ∀ a, ¬outranks a a)
    (trans : ∀ a b c, outranks a b → outranks b c → outranks a c)
    {s : St} (cov : Covered group outranks Good s) {x y : Nat}
    (hj : Good x → s.ever y ∧ Good y ∧ outranks y x ∧ group x ≤ group y)
    {w : Nat} (hw : s.live w) (hg : Good w) :
    ∃ v, (s.live v ∧ v ≠ x) ∧ Good v ∧ (v = w ∨ outranks v w) ∧
      group w ≤ group v := by
  by_cases hwx : w = x
  · obtain ⟨hy, hgy, hyx, hxy⟩ := hj (hwx ▸ hg)
    obtain ⟨v, hv, hgv, hvy, hyv⟩ := cov y hy hgy
    have hvx : outranks v x := by
      rcases hvy with rfl | hvy
      · exact hyx
      · exact trans v y x hvy hyx
    refine ⟨v, ⟨hv, fun h => irrefl x (h ▸ hvx)⟩, hgv, ?_, ?_⟩
    · rw [hwx]; exact Or.inr hvx
    · rw [hwx]; exact Nat.le_trans hxy hyv
  · exact ⟨w, ⟨hw, hwx⟩, hg, Or.inl rfl, Nat.le_refl _⟩

theorem reach_inv (irrefl : ∀ a, ¬outranks a a)
    (trans : ∀ a b c, outranks a b → outranks b c → outranks a c)
    {s : St} (h : Reach group outranks Good s) :
    Inv group outranks Good s := by
  induction h with
  | init l g hl hg =>
    exact ⟨⟨g, hl, hg⟩,
      fun e he hge => ⟨e, he, hge, Or.inl rfl, Nat.le_refl _⟩,
      Or.inr ⟨g, hl, hg, Nat.zero_le _⟩⟩
  | step _ hst ih =>
    obtain ⟨seen, cov, found⟩ := ih
    cases hst with
    | insert z =>
      refine ⟨?_, ?_, ?_⟩
      · obtain ⟨e, he, hg⟩ := seen
        exact ⟨e, Or.inl he, hg⟩
      · rintro e (he | he) hg
        · obtain ⟨w, hw, hgw, hwe⟩ := cov e he hg
          exact ⟨w, Or.inl hw, hgw, hwe⟩
        · exact ⟨e, Or.inr he, hg, Or.inl rfl, Nat.le_refl _⟩
      · rcases found with found | ⟨w, hw, hg, hle⟩
        · exact Or.inl found
        · exact Or.inr ⟨w, Or.inl hw, hg, hle⟩
    | delete x y hj =>
      refine ⟨seen, ?_, ?_⟩
      · intro e he hg
        obtain ⟨w, hw, hgw, hwe, hew⟩ := cov e he hg
        obtain ⟨v, hv, hgv, hvw, hwv⟩ :=
          delete_keeps group outranks Good irrefl trans cov hj hw hgw
        exact ⟨v, hv, hgv, at_least_trans trans hvw hwe,
          Nat.le_trans hew hwv⟩
      · rcases found with found | ⟨w, hw, hg, hle⟩
        · exact Or.inl found
        · obtain ⟨v, hv, hgv, _, hwv⟩ :=
            delete_keeps group outranks Good irrefl trans cov hj hw hg
          exact Or.inr ⟨v, hv, hgv, Nat.le_trans hle hwv⟩
    | page d =>
      -- A live Good name in a group past the cursor is either in this
      -- page, so checked now, or still past the new cursor.
      refine ⟨seen, cov, ?_⟩
      rcases found with ⟨x, hx, hg⟩ | ⟨w, hw, hg, hle⟩
      · exact Or.inl ⟨x, Or.inl hx, hg⟩
      · by_cases hwd : group w < d
        · exact Or.inl ⟨w, Or.inr ⟨hw, hle, hwd⟩, hg⟩
        · exact Or.inr ⟨w, hw, hg, Nat.not_lt.mp hwd⟩
    | restart =>
      -- The Good name that started the run is covered by a live one.
      obtain ⟨e, he, hg⟩ := seen
      obtain ⟨w, hw, hgw, _⟩ := cov e he hg
      exact ⟨⟨e, he, hg⟩, cov, Or.inr ⟨w, hw, hgw, Nat.zero_le _⟩⟩

-- In every reachable state the scan has checked a Good name or a live
-- Good name remains in a group at or past the cursor.
theorem reach_found (irrefl : ∀ a, ¬outranks a a)
    (trans : ∀ a b c, outranks a b → outranks b c → outranks a c)
    {s : St} (h : Reach group outranks Good s) : Found group Good s :=
  (reach_inv group outranks Good irrefl trans h).found

-- Once no live name remains in a group at or past the cursor, the scan
-- has checked a Good name, even if that name has been deleted since.
theorem end_checked (irrefl : ∀ a, ¬outranks a a)
    (trans : ∀ a b c, outranks a b → outranks b c → outranks a c)
    {s : St} (h : Reach group outranks Good s)
    (done : ∀ a, s.live a → group a < s.cursor) :
    ∃ x, s.checked x ∧ Good x := by
  rcases reach_found group outranks Good irrefl trans h with
    found | ⟨w, hw, _, hle⟩
  · exact found
  · exact absurd (done w hw) (Nat.not_lt.mpr hle)

-- A reader that stops at a head needs only the Good names passed. Take
-- Good to mean "holds the operation and ends at or below H", for the
-- head H that the reader reads after its last page. If heads never
-- fall, every head a compactor used before then is at most H, so its
-- witnesses are Good too. The first live copy must end at or below H as
-- well. A head restored inside its only segment breaks that.
--
-- `checked` includes every name listed up to the cursor. A reader that
-- skips the names above an older head may only count its cursor up to
-- that head.
theorem end_checked_below (H : Nat) (irrefl : ∀ a, ¬outranks a a)
    (trans : ∀ a b c, outranks a b → outranks b c → outranks a c)
    {s : St} (h : Reach group outranks (fun x => Good x ∧ group x ≤ H) s)
    (past : H < s.cursor) : ∃ x, s.checked x ∧ Good x ∧ group x ≤ H := by
  rcases reach_found group outranks _ irrefl trans h with
    ⟨x, hx, hg⟩ | ⟨w, _, hg, hle⟩
  · exact ⟨x, hx, hg⟩
  · exact absurd (Nat.lt_of_lt_of_le past hle) (Nat.not_lt.mpr hg.2)

-- Stopping at the head read before the scan is not enough. Names 0 and
-- 1 end at 16, and 1 conflicts. The head rises to 32, a compactor puts
-- 2, which ends at 32, and deletes 0 by it. A reader that stops after 16
-- has checked just the conflicting name.
example : ∃ s, Reach (fun x => if x = 2 then 32 else 16)
    (fun y x => x < y) (fun x => x ≠ 1) s ∧
    s.cursor = 17 ∧ s.checked 1 ∧ ∀ x, s.checked x → x = 1 := by
  refine ⟨_, .step (.step (.step (.init (fun x => x = 0 ∨ x = 1) 0
    (Or.inl rfl) (by decide)) (.insert _ 2)) (.delete _ 0 2 ?_))
    (.page _ 17), rfl, ?_, ?_⟩
  · intro _
    exact ⟨Or.inr rfl, by decide, by decide, by decide⟩
  · simp
  · intro x hx
    simp at hx
    obtain ⟨⟨_, _⟩, h17⟩ := hx
    split at h17 <;> omega

-- `agree` is equality of the values, so a value must identify the
-- operation, as bytes do when an operation has one encoding. Pairwise
-- matching of trimmed forms is weaker and does not give this result.
--
-- Model Good by an immutable payload: `payload x` is the value that name
-- `x` holds at the seq, if any, and `expected` the original operation.
-- If the checked names that hold the seq agree when the scan ends, they
-- all hold `expected`, and at least one does.
theorem end_value {Val : Type} (payload : Nat → Option Val)
    (expected : Val) (irrefl : ∀ a, ¬outranks a a)
    (trans : ∀ a b c, outranks a b → outranks b c → outranks a c)
    {s : St} (h : Reach group outranks (fun x => payload x = some expected) s)
    (done : ∀ a, s.live a → group a < s.cursor)
    (agree : ∀ x y a b, s.checked x → s.checked y →
      payload x = some a → payload y = some b → a = b) :
    (∃ x, s.checked x ∧ payload x = some expected) ∧
      ∀ x a, s.checked x → payload x = some a → a = expected :=
  let ⟨g, hg, hga⟩ := end_checked group outranks _ irrefl trans h done
  ⟨⟨g, hg, hga⟩, fun x a hx ha => agree x g a expected hx hg ha hga⟩

-- The same for a reader that stops at a head and compares only the
-- names ending at or below it. Names above it may conflict.
theorem end_value_below {Val : Type} (payload : Nat → Option Val)
    (expected : Val) (H : Nat) (irrefl : ∀ a, ¬outranks a a)
    (trans : ∀ a b c, outranks a b → outranks b c → outranks a c)
    {s : St} (h : Reach group outranks
      (fun x => payload x = some expected ∧ group x ≤ H) s)
    (past : H < s.cursor)
    (agree : ∀ x y a b, s.checked x → s.checked y →
      group x ≤ H → group y ≤ H →
      payload x = some a → payload y = some b → a = b) :
    (∃ x, s.checked x ∧ group x ≤ H ∧ payload x = some expected) ∧
      ∀ x a, s.checked x → group x ≤ H → payload x = some a →
        a = expected :=
  let ⟨g, hg, hga, hgH⟩ :=
    end_checked_below group outranks _ H irrefl trans h past
  ⟨⟨g, hg, hgH, hga⟩,
    fun x a hx hH ha => agree x g a expected hx hg hH hgH ha hga⟩

end Grouped

-- The former scan in strict name order: each name is its own group and
-- a witness must sort strictly after the name it justifies deleting.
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

-- The scan has checked a Good name, or one is live at or past the
-- cursor.
def Found (s : St) : Prop :=
  (∃ x, s.checked x ∧ Good x) ∨ ∃ w, s.live w ∧ Good w ∧ s.cursor ≤ w

-- A strict run is a grouped run with `group = id` and
-- `outranks y x := x < y`.
variable {Good} in
theorem Reach.grouped {s : St} (h : Reach Good s) :
    Grouped.Reach id (fun y x => x < y) Good s := by
  induction h with
  | init l g hl hg => exact .init l g hl hg
  | step _ hst ih =>
    refine .step ih ?_
    cases hst with
    | insert z => exact .insert _ z
    | delete x y hj =>
      refine .delete _ x y fun hg => ?_
      obtain ⟨hy, hgy, hxy⟩ := hj hg
      exact ⟨hy, hgy, hxy, Nat.le_of_lt hxy⟩
    | page d => exact .page _ d
    | restart => exact .restart _

theorem strict_irrefl : ∀ a : Nat, ¬a < a := Nat.lt_irrefl

theorem strict_trans : ∀ a b c : Nat, b < a → c < b → c < a :=
  fun _ _ _ hab hbc => Nat.lt_trans hbc hab

-- In every reachable state the scan has checked a Good name or a live
-- Good name remains at or past the cursor.
theorem reach_found {s : St} (h : Reach Good s) : Found Good s :=
  Grouped.reach_found id (fun y x => x < y) Good strict_irrefl
    strict_trans h.grouped

-- Once no live name remains at or past the cursor, the scan has checked
-- a Good name, even if that name has been deleted since.
theorem end_checked {s : St} (h : Reach Good s)
    (done : ∀ a, s.live a → a < s.cursor) : ∃ x, s.checked x ∧ Good x :=
  Grouped.end_checked id (fun y x => x < y) Good strict_irrefl
    strict_trans h.grouped done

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
  Grouped.end_value id (fun y x => x < y) payload expected strict_irrefl
    strict_trans h.grouped done agree

end Scan

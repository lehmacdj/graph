-- Deleting segments with stale witnesses keeps an operation covered.
--
-- Spec: docs/storage-sync-next/compaction-and-snapshots.md, "Deleting
-- segments" and "When a stale witness is safe".
--
-- Fix a writer, one seq, a minimum reduced form and a head. Seg is
-- the set of names whose plaintext holds this operation at least that
-- reduced and ends at or below this head. The target of a deletion
-- can use a different witness for each seq. This proof applies to
-- each independently. Every witness for an eligible name must also
-- be eligible. Use the final head for a run with nondecreasing heads.
--
-- R y x is a stable strict order on names that contains every allowed
-- witness pair. Acyclic replacement of keys alone does not supply it:
-- a different key can seal the same plaintext under the same name.
-- See SegmentRank.tla and the candidate order below.
--
-- Events, interleaved freely across compactors:
-- * `insert z`: a `PUT` of `z`, including one that re-creates a name
--   that was deleted earlier.
-- * `delete x y`: a compactor deletes `x`, justified by a `y` that it
--   wrote or opened at some earlier point (`y ∈ ever`), which may have
--   been deleted since by another compactor. The premise does not ask
--   that `x` or `y` be live, nor anything about the invariant.
--
-- Limits. Only compactor deletions are modelled: no external loss
-- (bucket failure, manual deletion, lifecycle rules; see "History is
-- complete"). Payloads, keys and the per-operation choice of `Y` are
-- abstracted into `Seg` and `R`. Liveness of compaction is not covered.
namespace Compaction

structure St (Seg : Type) where
  live : Seg → Prop
  ever : Seg → Prop

variable {Seg : Type} (R : Seg → Seg → Prop)

inductive Step : St Seg → St Seg → Prop
  | insert (s : St Seg) (z : Seg) :
      Step s ⟨fun a => s.live a ∨ a = z, fun a => s.ever a ∨ a = z⟩
  | delete (s : St Seg) (x y : Seg) : s.ever y → R y x →
      Step s ⟨fun a => s.live a ∧ a ≠ x, s.ever⟩

-- States reachable by finitely many steps from one where the segments
-- seen so far are exactly the live ones.
inductive Reach : St Seg → Prop
  | init (l : Seg → Prop) : Reach ⟨l, l⟩
  | step {s t : St Seg} : Reach s → Step R s t → Reach t

-- Every segment ever seen has itself or something outranking it live.
def Covered (s : St Seg) : Prop :=
  ∀ e, s.ever e → ∃ w, s.live w ∧ (w = e ∨ R w e)

theorem reach_covered
    (irrefl : ∀ a, ¬R a a)
    (trans : ∀ a b c, R a b → R b c → R a c)
    {s : St Seg} (h : Reach R s) : Covered R s := by
  induction h with
  | init l => exact fun e he => ⟨e, he, Or.inl rfl⟩
  | step _ hst ih =>
    cases hst with
    | insert z =>
      intro e he
      cases he with
      | inl he =>
        let ⟨w, hw, hwe⟩ := ih e he
        exact ⟨w, Or.inl hw, hwe⟩
      | inr he => exact ⟨e, Or.inr he, Or.inl rfl⟩
    | delete x y hy hyx =>
      -- A live `v` at or above `y` also outranks `x`, so it isn't `x`.
      let ⟨v, hv, hvy⟩ := ih y hy
      have hvx : R v x := by
        cases hvy with
        | inl h => exact h ▸ hyx
        | inr h => exact trans v y x h hyx
      have hne : v ≠ x := fun h => irrefl x (h ▸ hvx)
      intro e he
      let ⟨w, hw, hwe⟩ := ih e he
      -- Keep the old witness unless it is `x`; then `v` replaces it.
      by_cases hwx : w = x
      · subst hwx
        refine ⟨v, ⟨hv, hne⟩, Or.inr ?_⟩
        cases hwe with
        | inl h => exact h ▸ hvx
        | inr h => exact trans v w e hvx h
      · exact ⟨w, ⟨hw, hwx⟩, hwe⟩

-- Coverage persists: once any eligible segment has existed, some
-- eligible segment is live, i.e. some live segment of `D` at or below
-- the head holds `(D, s)` in a form at least as reduced as `f`.
theorem reach_some_live
    (irrefl : ∀ a, ¬R a a)
    (trans : ∀ a b c, R a b → R b c → R a c)
    {s : St Seg} (h : Reach R s) {e : Seg} (he : s.ever e) :
    ∃ w, s.live w :=
  let ⟨w, hw, _⟩ := reach_covered R irrefl trans h e he
  ⟨w, hw⟩

-- A possible stable order. For one writer, a name fixes its span,
-- start seq and plaintext. "trimmed" indexes individual actions in
-- the range by (seq, action index). Compare unchanging name bytes in
-- a fixed total order, here represented by ranks in a finite run.
structure Rank where
  span : Nat
  start : Nat
  trimmed : Nat × Nat → Prop
  name : Nat

def Includes (y x : Rank) : Prop :=
  ∀ i, x.trimmed i → y.trimmed i

-- For equal ranges, the same forms can justify deletion only towards
-- a larger name. The key replacement test may further restrict such
-- deletions; this order deliberately does not depend on a sealing key.
def Higher (y x : Rank) : Prop :=
  y.span > x.span ∨
    (y.span = x.span ∧ y.start = x.start ∧ Includes y x ∧
      (¬Includes x y ∨ y.name > x.name))

theorem higher_irrefl (x : Rank) : ¬Higher x x := by
  simp [Higher, Includes]

theorem higher_trans (z y x : Rank) :
    Higher z y → Higher y x → Higher z x := by
  have chain : ∀ a b c, Includes a b → Includes b c → Includes a c :=
    fun _ _ _ ab bc i h => ab i (bc i h)
  unfold Higher
  rintro (larger | ⟨eq, start, zy, strict⟩)
    (other | ⟨eq', start', yx, strict'⟩)
  · left; omega
  · left; omega
  · left; omega
  · refine Or.inr ⟨eq.trans eq', start.trans start', chain z y x zy yx, ?_⟩
    by_cases xz : Includes x z
    · exact Or.inr (Nat.lt_trans
        (strict'.resolve_left (fun h => h (chain x z y xz zy)))
        (strict.resolve_left (fun h => h (chain y x z yx xz))))
    · exact Or.inl xz

theorem ranked_coverage (rank : Seg → Rank)
    {s : St Seg} (h : Reach (fun y x => Higher (rank y) (rank x)) s)
    {e : Seg} (he : s.ever e) : ∃ w, s.live w :=
  reach_some_live _ (fun x => higher_irrefl (rank x))
    (fun z y x => higher_trans (rank z) (rank y) (rank x)) h he

end Compaction

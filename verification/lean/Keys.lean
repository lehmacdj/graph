-- Key replacement (encryption.md, "Key records", "Finding the keys",
-- "Starting to use a key"), under the proposed rule that a key's record
-- fixes BOTH its older keys (field 4) and its lost keys (field 5) before the
-- key is exposed anywhere.
--
-- Model:
-- * A history lists plans in generation order, newest first, even
--   when a key item is never followed by publication. Such a plan can
--   be a leaf. Record PUT order does not determine the order here.
--   Each step adds a record with a fresh key id (`Wf`). Key ids are an
--   arbitrary type with decidable equality; nothing compares them as bytes.
-- * A record's direct predecessors are the union of its two fields. `Wf`
--   requires every id in either field to be the id of an earlier record:
--   any subset of the existing keys, including the empty one.
-- * "Replaces" is the transitive closure of the direct relation.
-- * The order used in the proofs is insertion order (`rank`), never the
--   key ids. Crypto, record contents other than the two lists, junk
--   records, deletion and concurrency are outside this file.
namespace Keys

variable {α : Type} [DecidableEq α]

structure Rec (α : Type) where
  id : α
  older : List α
  lost : List α

def Rec.direct (r : Rec α) (k : α) : Prop := k ∈ r.older ∨ k ∈ r.lost

def ids (h : List (Rec α)) : List α := h.map Rec.id

-- Each new record has a fresh id and names only keys that already exist,
-- in both fields.
def Wf : List (Rec α) → Prop
  | [] => True
  | r :: h => Wf h ∧ r.id ∉ ids h ∧ ∀ k, r.direct k → k ∈ ids h

-- `a` directly replaces `b`: some record of `a` lists `b` in field 4 or 5.
def Directly (h : List (Rec α)) (a b : α) : Prop :=
  ∃ r ∈ h, r.id = a ∧ r.direct b

-- `a` replaces `b`.
def Replaces (h : List (Rec α)) : α → α → Prop := Relation.TransGen (Directly h)

-- Insertion position: the first key gets 0, the next 1, and so on.
def rank : List (Rec α) → α → Nat
  | [], _ => 0
  | r :: h, k => if k = r.id then h.length else rank h k

theorem rank_lt {h : List (Rec α)} {k : α} (hk : k ∈ ids h) :
    rank h k < h.length := by
  induction h with
  | nil => simp [ids] at hk
  | cons r h ih =>
    simp only [rank]
    split
    · simp
    · simp only [ids, List.map_cons, List.mem_cons] at hk
      rcases hk with hk | hk
      · contradiction
      · have := ih hk; simp; omega

-- Every direct replacement goes from a later key to an earlier one.
theorem directly_rank {h : List (Rec α)} (wf : Wf h) {a b : α}
    (d : Directly h a b) :
    a ∈ ids h ∧ b ∈ ids h ∧ rank h b < rank h a := by
  induction h with
  | nil => obtain ⟨_, hr, _⟩ := d; simp at hr
  | cons r h ih =>
    obtain ⟨wfh, fresh, preds⟩ := wf
    obtain ⟨s, hs, rfl, hb⟩ := d
    simp only [List.mem_cons] at hs
    rcases hs with rfl | hs
    · have bh := preds b hb
      have bne : b ≠ s.id := fun e => fresh (e ▸ bh)
      refine ⟨List.mem_cons_self .., List.mem_cons_of_mem _ bh, ?_⟩
      simp only [rank, bne, if_false, if_true]
      exact rank_lt bh
    · obtain ⟨ah, bh, lt⟩ := ih wfh ⟨s, hs, rfl, hb⟩
      have ane : s.id ≠ r.id := fun e => fresh (e ▸ ah)
      have bne : b ≠ r.id := fun e => fresh (e ▸ bh)
      refine ⟨List.mem_cons_of_mem _ ah, List.mem_cons_of_mem _ bh, ?_⟩
      simp only [rank, ane, bne, if_false]
      exact lt

theorem replaces_rank {h : List (Rec α)} (wf : Wf h) {a b : α}
    (p : Replaces h a b) : rank h b < rank h a := by
  induction p with
  | single d => exact (directly_rank wf d).2.2
  | tail _ d ih => have := (directly_rank wf d).2.2; omega

-- No key replaces itself, for every history built by the rule.
theorem replaces_irrefl {h : List (Rec α)} (wf : Wf h) (a : α) :
    ¬ Replaces h a a := fun p => Nat.lt_irrefl _ (replaces_rank wf p)

-- The rule on field 5 matters: if a record could list as lost a key made
-- after it, two records would replace each other.
example : Replaces [⟨1, [0], []⟩, ⟨0, [], [1]⟩] 0 0 :=
  .tail (.single ⟨⟨0, [], [1]⟩, by simp, rfl, by simp [Rec.direct]⟩)
    ⟨⟨1, [0], []⟩, by simp, rfl, by simp [Rec.direct]⟩

omit [DecidableEq α] in
theorem exists_max (f : α → Nat) :
    ∀ {s : List α}, s ≠ [] → ∃ m ∈ s, ∀ x ∈ s, f x ≤ f m
  | [], ne => absurd rfl ne
  | [a], _ => ⟨a, by simp⟩
  | a :: b :: s, _ => by
    obtain ⟨m, hm, hmax⟩ := exists_max f (s := b :: s) (by simp)
    by_cases le : f a ≤ f m
    · refine ⟨m, by simp_all, ?_⟩
      intro x hx; simp only [List.mem_cons] at hx
      rcases hx with rfl | hx
      · exact le
      · exact hmax x (by simp_all)
    · refine ⟨a, by simp, ?_⟩
      intro x hx; simp only [List.mem_cons] at hx
      rcases hx with rfl | hx
      · exact Nat.le_refl _
      · have := hmax x (by simp_all); omega

-- `held` is a nonempty finite set of keys. `ev k k'` is whatever evidence a
-- device has that `k'` supersedes `k` (a key record it can open, or a
-- supersession record). The hypothesis `closed` asks, for each held `k`:
-- * every piece of evidence against `k` names a held key (inside the set),
-- * and that key really replaces `k` in the history (sound).
-- Partial delivery need not satisfy the first part: a device can open a
-- record or supersession record naming a key `k'` whose Keychain item has
-- not reached it, and then every held key may be superseded (rotated out).
-- The theorem says nothing about that case.
theorem exists_unsuperseded {h : List (Rec α)} (wf : Wf h)
    (held : List α) (ne : held ≠ [])
    (ev : α → α → Prop)
    (closed : ∀ k ∈ held, ∀ k', ev k k' → k' ∈ held ∧ Replaces h k' k) :
    ∃ k ∈ held, ∀ k', ¬ ev k k' := by
  obtain ⟨m, hm, hmax⟩ := exists_max (rank h) ne
  refine ⟨m, hm, fun k' e => ?_⟩
  obtain ⟨hk', p⟩ := closed m hm k' e
  have := replaces_rank wf p
  have := hmax k' hk'
  omega

end Keys

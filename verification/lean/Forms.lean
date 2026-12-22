-- Combining forms of an operation, for a later program that trims.
-- Version 1 compares bytes and never combines (operations.md).
--
-- Scope: one or more decoded encodings of one (device, seq) whose maps
-- are byte-identical outside key 5 and whose action arrays share a
-- length `n`. CBOR decoding, validity, those header checks and
-- undecodable encodings (compared as bytes) are the caller's.
--
-- `A` is every action as bytes, valid or not. `t` is the trimmed form:
-- it drops key 4 of a set-data whose inline content matches keys 2 and
-- 3, and fixes every other action, including inline content with a
-- wrong hash or size. The only fact assumed of `t` is idempotence.
-- SHA-256 is never assumed injective: where `t` must be injective, that
-- is an explicit hypothesis.
namespace Forms

variable {A : Type} (t : A → A)

def Idempotent : Prop := ∀ a, t (t a) = t a

-- `a` is at least as reduced as `b`.
def MoreReduced (a b : A) : Prop := a = b ∨ a = t b

-- Two actions at one index of the same operation.
def Same (a b : A) : Prop := MoreReduced t a b ∨ MoreReduced t b a

-- `t` is injective among the actions it changes.
def TrimInjective : Prop :=
  ∀ a b, t a = t b → t a ≠ a → t b ≠ b → a = b

variable {t}

theorem moreReduced_trim (hi : Idempotent t) {a b : A}
    (h : MoreReduced t a b) : t a = t b := by
  rcases h with rfl | rfl
  · rfl
  · exact hi b

theorem moreReduced_trans (hi : Idempotent t) {a b c : A}
    (hab : MoreReduced t a b) (hbc : MoreReduced t b c) :
    MoreReduced t a c := by
  rcases hab with rfl | rfl <;> rcases hbc with rfl | rfl
  · exact Or.inl rfl
  · exact Or.inr rfl
  · exact Or.inr rfl
  · exact Or.inr (hi _)

theorem moreReduced_antisymm (hi : Idempotent t) {a b : A}
    (hab : MoreReduced t a b) (hba : MoreReduced t b a) : a = b := by
  rcases hab with h | h
  · exact h
  rcases hba with h' | h'
  · exact h'.symm
  · subst h'
    rwa [hi] at h

-- Needs only idempotence.
theorem same_trim (hi : Idempotent t) {a b : A} (h : Same t a b) :
    t a = t b := by
  rcases h with h | h
  · exact moreReduced_trim hi h
  · exact (moreReduced_trim hi h).symm

theorem same_iff_trim (hi : Idempotent t) (hj : TrimInjective t)
    {a b : A} : Same t a b ↔ t a = t b := by
  refine ⟨same_trim hi, fun h => ?_⟩
  by_cases ha : t a = a
  · exact Or.inl (Or.inr (ha.symm.trans h))
  by_cases hb : t b = b
  · exact Or.inr (Or.inr (hb.symm.trans h.symm))
  · exact Or.inl (Or.inl (hj a b h ha hb))

theorem same_trans_iff (hi : Idempotent t) :
    (∀ a b c : A, Same t a b → Same t b c → Same t a c) ↔
      TrimInjective t := by
  constructor
  · intro htr a b h ha hb
    rcases htr a (t a) b (Or.inr (Or.inr rfl)) (Or.inl (Or.inr h))
      with (e | e) | (e | e)
    · exact e
    · exact absurd (h.trans e.symm) ha
    · exact e.symm
    · exact absurd (h.symm.trans e.symm) hb
  · intro hj a b c hab hbc
    exact (same_iff_trim hi hj).2 ((same_trim hi hab).trans
      (same_trim hi hbc))

-- Operations: the action arrays, as `Fin n → A`.
variable {n : Nat}

def trimOp (t : A → A) (x : Fin n → A) : Fin n → A := fun i => t (x i)

def MoreReducedOp (t : A → A) (x y : Fin n → A) : Prop :=
  ∀ i, MoreReduced t (x i) (y i)

def SameOp (t : A → A) (x y : Fin n → A) : Prop :=
  ∀ i, Same t (x i) (y i)

theorem sameOp_iff_trim (hi : Idempotent t) (hj : TrimInjective t)
    {x y : Fin n → A} : SameOp t x y ↔ trimOp t x = trimOp t y :=
  ⟨fun h => funext fun i => (same_iff_trim hi hj).1 (h i),
   fun h i => (same_iff_trim hi hj).2 (congrFun h i)⟩

-- `i₀` asks for at least one action: with none, all ops are the same.
theorem sameOp_trans_iff (hi : Idempotent t) (i₀ : Fin n) :
    (∀ x y z : Fin n → A, SameOp t x y → SameOp t y z → SameOp t x z) ↔
      TrimInjective t := by
  rw [← same_trans_iff hi]
  constructor
  · intro h a b c hab hbc
    exact h (fun _ => a) (fun _ => b) (fun _ => c) (fun _ => hab)
      (fun _ => hbc) i₀
  · intro h x y z hxy hyz i
    exact h _ _ _ (hxy i) (hyz i)

-- Least upper bound of a family, more reduced being higher.
def IsLub (t : A → A) (xs : List (Fin n → A)) (u : Fin n → A) : Prop :=
  (∀ x ∈ xs, MoreReducedOp t u x) ∧
    ∀ v, (∀ x ∈ xs, MoreReducedOp t v x) → MoreReducedOp t v u

-- A nonempty finite chain has a greatest element.
theorem exists_max (hi : Idempotent t) {α : Type} (f : α → A)
    (xs : List α) (hne : xs ≠ [])
    (hp : ∀ x ∈ xs, ∀ y ∈ xs, Same t (f x) (f y)) :
    ∃ m ∈ xs, ∀ y ∈ xs, MoreReduced t (f m) (f y) := by
  induction xs with
  | nil => contradiction
  | cons x xs ih =>
    by_cases he : xs = []
    · subst he
      refine ⟨x, List.mem_singleton_self x, fun y hy => ?_⟩
      rw [List.mem_singleton.1 hy]
      exact Or.inl rfl
    obtain ⟨m, hm, hmax⟩ := ih he fun a ha b hb =>
      hp a (List.mem_cons_of_mem _ ha) b (List.mem_cons_of_mem _ hb)
    rcases hp x List.mem_cons_self m (List.mem_cons_of_mem _ hm)
      with h | h
    · refine ⟨x, List.mem_cons_self, fun y hy => ?_⟩
      rcases List.mem_cons.1 hy with rfl | hy
      · exact Or.inl rfl
      · exact moreReduced_trans hi h (hmax y hy)
    · refine ⟨m, List.mem_cons_of_mem _ hm, fun y hy => ?_⟩
      rcases List.mem_cons.1 hy with rfl | hy
      · exact h
      · exact hmax y hy

-- The most reduced form: it exists, is unique, and takes each action
-- from some input at the same index. No injectivity is needed.
theorem mostReduced (hi : Idempotent t) (xs : List (Fin n → A))
    (hne : xs ≠ []) (hp : ∀ x ∈ xs, ∀ y ∈ xs, SameOp t x y) :
    ∃ u, IsLub t xs u ∧ (∀ i, ∃ x ∈ xs, u i = x i) ∧
      ∀ v, IsLub t xs v → v = u := by
  have h (i : Fin n) :=
    exists_max hi (· i) xs hne fun x hx y hy => hp x hx y hy i
  obtain ⟨g, hg⟩ := Classical.axiomOfChoice h
  have lub : IsLub t xs fun i => g i i :=
    ⟨fun y hy i => (hg i).2 y hy, fun v hv i => hv (g i) (hg i).1 i⟩
  refine ⟨_, lub, fun i => ⟨g i, (hg i).1, rfl⟩, fun v hv => ?_⟩
  exact funext fun i =>
    moreReduced_antisymm hi (lub.2 v hv.1 i) (hv.2 _ lub.1 i)

-- The most reduced form is the same operation as each input.
theorem lub_same {xs : List (Fin n → A)} {u : Fin n → A}
    (hu : IsLub t xs u) : ∀ x ∈ xs, SameOp t u x :=
  fun x hx i => Or.inl (hu.1 x hx i)

-- Identical inputs keep their form: nothing is trimmed.
theorem lub_identical (hi : Idempotent t) {xs : List (Fin n → A)}
    {x u : Fin n → A} (hx : x ∈ xs) (hall : ∀ y ∈ xs, y = x)
    (hu : IsLub t xs u) : u = x :=
  funext fun i => moreReduced_antisymm hi (hu.1 x hx i)
    (hu.2 x (fun y hy _ => hall y hy ▸ Or.inl rfl) i)

-- Which observations can future decoders attach to this action array?
-- Include validity and logical effects. Exclude representation details
-- such as the number of inline bytes or where to look for a blob.
def trimAt (t : A → A) (x : Fin n → A) (i : Fin n) : Fin n → A :=
  fun j => if i = j then t (x j) else x j

theorem observe_iff_one {O : Type} (hi : Idempotent t)
    (observe : (Fin n → A) → O) :
    (∀ x y, SameOp t x y → observe x = observe y) ↔
    (∀ x i, observe (trimAt t x i) = observe x) := by
  constructor
  · intro agree x i
    apply agree
    intro j
    unfold trimAt
    split
    · exact Or.inl (Or.inr rfl)
    · exact Or.inl (Or.inl rfl)
  · intro one
    have all (x : Fin n → A) : observe (trimOp t x) = observe x := by
      let cut (k : Nat) (j : Fin n) := if j.val < k then t (x j) else x j
      have h (k : Nat) (hk : k ≤ n) : observe (cut k) = observe x := by
        induction k with
        | zero => simp [cut]
        | succ k ihk =>
          let i : Fin n := ⟨k, hk⟩
          have e : cut (k + 1) = trimAt t (cut k) i := by
            funext j
            by_cases he : i = j
            · subst j
              simp [cut, trimAt, i]
            · have hne : j.val ≠ k := fun h => he (Fin.ext h.symm)
              have lt : j.val < k + 1 ↔ j.val < k := by omega
              simp [trimAt, he, cut, lt]
          rw [e, one, ihk (by omega)]
      have last : cut n = trimOp t x :=
        funext fun j => if_pos j.isLt
      rw [← last, h n (Nat.le_refl _)]
    intro x y h
    have eq : trimOp t x = trimOp t y :=
      funext fun i => same_trim hi (h i)
    rw [← all x, eq, all y]

-- A hypothetical validity test requires at least one of two actions
-- to be inline. Each input passes. Their most reduced form fails.
namespace Example

def left (i : Fin 2) : Bool := i == 0
def right (i : Fin 2) : Bool := i == 1
def neither (_ : Fin 2) := false
def dropInline (_ : Bool) := false
def someInline (x : Fin 2 → Bool) := x 0 || x 1

example :
    SameOp dropInline left right ∧
    IsLub dropInline [left, right] neither ∧
    someInline left ∧ someInline right ∧ ¬someInline neither := by
  refine ⟨?_, ⟨?_, ?_⟩, by decide, by decide, by decide⟩
  · intro i
    by_cases h : i = 0
    · subst i
      exact Or.inr (Or.inr rfl)
    · exact Or.inl (Or.inr (by simp [left, h, dropInline]))
  · exact fun _ _ _ => Or.inr rfl
  · intro v hv i
    have h := hv left (by simp) i
    have h' := hv right (by simp) i
    unfold MoreReduced left right dropInline at *
    simp [neither] at *
    grind

end Example

-- A streaming comparison at one position. Remember the least reduced
-- input as well as the most reduced one. The latter alone can hide a
-- disagreement between two inline forms after seeing a trimmed form.
def Spans (t : A → A) (xs : List A) (b : A × A) : Prop :=
  b.1 ∈ xs ∧ b.2 ∈ xs ∧
  ∀ x ∈ xs, MoreReduced t x b.1 ∧ MoreReduced t b.2 x

theorem Spans.pairwise {xs : List A} {b : A × A} (s : Spans t xs b) :
    ∀ x ∈ xs, ∀ y ∈ xs, Same t x y := by
  intro x hx y hy
  rcases (s.2.2 x hx).1 with rfl | rfl <;>
    rcases (s.2.2 y hy).1 with rfl | rfl
  · exact Or.inl (Or.inl rfl)
  · exact Or.inr (Or.inr rfl)
  · exact Or.inl (Or.inr rfl)
  · exact Or.inl (Or.inl rfl)

variable [DecidableEq A]

def push (t : A → A) (b : A × A) (x : A) : Option (A × A) :=
  if x = b.1 then some b
  else if x = t b.1 then some (b.1, x)
  else if b.1 = t x then some (x, b.1)
  else none

theorem push_correct (hi : Idempotent t) {xs : List A} {b : A × A}
    (s : Spans t xs b) (x : A) :
    match push t b x with
    | none => ¬Same t x b.1
    | some c => Spans t (x :: xs) c := by
  obtain ⟨lo, high, between⟩ := s
  by_cases h : x = b.1
  · rw [push, if_pos h]
    subst x
    refine ⟨List.mem_cons_self, List.mem_cons_of_mem _ high, fun y hy => ?_⟩
    rcases List.mem_cons.1 hy with rfl | hy
    · exact between _ lo
    · exact between _ hy
  rw [push, if_neg h]
  by_cases h₂ : x = t b.1
  · rw [if_pos h₂]
    subst x
    refine ⟨List.mem_cons_of_mem _ lo, List.mem_cons_self, fun y hy => ?_⟩
    rcases List.mem_cons.1 hy with rfl | hy
    · exact ⟨Or.inr rfl, Or.inl rfl⟩
    · exact ⟨(between y hy).1,
        Or.inr (moreReduced_trim hi (between y hy).1).symm⟩
  rw [if_neg h₂]
  by_cases h₃ : b.1 = t x
  · rw [if_pos h₃]
    refine ⟨List.mem_cons_self, List.mem_cons_of_mem _ lo, fun y hy => ?_⟩
    rcases List.mem_cons.1 hy with rfl | hy
    · exact ⟨Or.inl rfl, Or.inr h₃⟩
    · have e : y = b.1 := by
        rcases (between y hy).1 with he | he
        · exact he
        · rw [he, h₃, hi]
      exact ⟨Or.inr (e.trans h₃), Or.inl e.symm⟩
  · rw [if_neg h₃]
    simp [Same, MoreReduced, h, h₂, h₃, Ne.symm h]

-- Scan all encodings at this index in any order, with no assumption
-- on collisions. Success returns two input actions. Failure implies
-- a real disagreement in the input family.
theorem scan_correct (hi : Idempotent t) (a : A) (xs : List A) :
    match xs.foldlM (push t) (a, a) with
    | none => ∃ x ∈ a :: xs, ∃ y ∈ a :: xs, ¬Same t x y
    | some c => Spans t (a :: xs) c := by
  rw [← List.reverse_reverse xs]
  generalize xs.reverse = ys
  induction ys with
  | nil =>
    exact ⟨by simp, by simp, fun y hy => by
      obtain rfl := List.mem_singleton.1 hy
      exact ⟨Or.inl rfl, Or.inl rfl⟩⟩
  | cons x rest ih =>
    rw [List.reverse_cons, List.foldlM_append, ← List.cons_append]
    generalize rest.reverse = xs at *
    cases he : xs.foldlM (push t) (a, a) with
    | none =>
      rw [he] at ih
      obtain ⟨y, hy, z, hz, bad⟩ := ih
      exact ⟨y, List.mem_append_left _ hy, z,
        List.mem_append_left _ hz, bad⟩
    | some b =>
      rw [he] at ih
      have s : Spans t (a :: xs) b := ih
      have h := push_correct hi s x
      have single : (some b >>= fun b' => [x].foldlM (push t) b') =
          push t b x := by
        simp [List.foldlM_cons]
      rw [single]
      cases hpush : push t b x <;> rw [hpush] at h
      · exact ⟨x, by simp, b.1, List.mem_append_left _ s.1, h⟩
      · simpa [Spans, or_comm, or_left_comm, or_assoc] using h

-- Two different originals and one possible common result. This is a
-- toy trim, independent of the actual hash function.
example :
    let t := fun _ : Nat => 0
    [1, 0, 1].foldlM (push t) (1, 1) = some (1, 0) ∧
    [0, 2].foldlM (push t) (1, 1) = none := by decide

end Forms

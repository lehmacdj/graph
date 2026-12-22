-- Could a status commit to the operations through its head?
--
-- Not adopted for version 1. The status would carry a digest chained over every
-- operation from seq 1 through the head, each reduced by `norm` to what
-- all its valid forms share. The proof asks what such a digest gives if
-- the hash has no collisions, trimming never changes `norm` and every
-- later status extends a prefix that its writer checked. No format,
-- hash or normal form is proposed here. Agreement below always means
-- agreement on `norm`. A real one must also keep everything that
-- affects what an operation does.
--
-- It says nothing about a status that is lost or replaced by an older
-- one. A new chain can then start from the restored status.
namespace PrefixDigest

variable {Op Norm D : Type} (norm : Op → Norm) (h : D → Norm → D)

def digest (s : D) (ops : List Op) : D :=
  ops.foldl (fun d o => h d (norm o)) s

-- The ideal hash. Equal outputs come from equal inputs. No hash of fixed
-- size satisfies this. It stands for finding no collision.
def Ideal : Prop := ∀ d d' a b, h d a = h d' b → d = d' ∧ a = b

variable {norm h}

theorem digest_inj (hi : Ideal h) : ∀ (xs ys : List Op) (s t : D),
    xs.length = ys.length → digest norm h s xs = digest norm h t ys →
    s = t ∧ xs.map norm = ys.map norm
  | [], [], _, _, _, e => ⟨e, rfl⟩
  | x :: xs, y :: ys, s, t, hl, e => by
    have ⟨h1, h2⟩ := digest_inj hi xs ys (h s (norm x)) (h t (norm y))
      (by simpa using hl) e
    have ⟨h3, h4⟩ := hi _ _ _ _ h1
    exact ⟨h3, by simp [h2, h4]⟩

-- Any mix of forms with the same `norm` gives the same digest, so a
-- compactor or trimmer never has to touch the status.
theorem digest_forms {xs ys : List Op} (e : xs.map norm = ys.map norm)
    (s : D) : digest norm h s xs = digest norm h s ys := by
  have k (l : List Op) : digest norm h s l = (l.map norm).foldl h s := by
    simp [digest, List.foldl_map]
  rw [k, k, e]

structure Status (D : Type) where
  head : Nat
  digest : D

variable (norm h) in
def status (s : D) (ops : List Op) : Status D :=
  ⟨ops.length, digest norm h s ops⟩

-- A reader holds one candidate for each seq through the head and applies
-- them only if together they give the status's digest. How it finds them
-- among the listed segments, and whether it can, is not modelled.
variable (norm h) in
def Accepts (s : D) (st : Status D) (ops : List Op) : Prop :=
  status norm h s ops = st

theorem accepts_iff {s : D} {st : Status D} {ops : List Op} :
    Accepts norm h s st ops ↔
      ops.length = st.head ∧ digest norm h s ops = st.digest := by
  cases st; simp [Accepts, status]

-- Successful writes in order, assuming conditional writes serialize them
-- and each writer accepted the status that it replaces before appending.
-- Writes that change only other fields, such as a retirement, keep head
-- and digest and need no step here.
variable (norm h) in
inductive Later (s : D) (st : Status D) : Status D → Prop
  | refl : Later s st st
  | write {mid : Status D} (held new : List Op) :
      Later s st mid → Accepts norm h s mid held →
      Later s st (status norm h s (held ++ new))

theorem head_le {s : D} {st st' : Status D}
    (l : Later norm h s st st') : st.head ≤ st'.head := by
  induction l with
  | refl => exact Nat.le_refl _
  | write held new _ ha ih =>
    have := (accepts_iff.1 ha).1
    simp only [status, List.length_append]; omega

-- Two accepting readers at different times agree, up to `norm`, on every
-- seq they share.
theorem readers_agree (hi : Ideal h) {s : D} {st st' : Status D}
    (l : Later norm h s st st') {xs : List Op}
    (hx : Accepts norm h s st xs) :
    ∀ ys, Accepts norm h s st' ys →
      (ys.take st.head).map norm = xs.map norm := by
  have ⟨xl, xd⟩ := accepts_iff.1 hx
  induction l with
  | refl =>
    intro ys hy
    have ⟨yl, yd⟩ := accepts_iff.1 hy
    rw [← yl, List.take_length]
    exact (digest_inj hi ys xs s s (by omega) (by rw [yd, xd])).2
  | @write mid held new lm ha ih =>
    intro ys hy
    have ⟨yl, yd⟩ := accepts_iff.1 hy
    have e := (digest_inj hi ys (held ++ new) s s yl yd).2
    have hle := head_le lm
    have hl := (accepts_iff.1 ha).1
    rw [List.map_take, e, ← List.map_take,
      List.take_append_of_le_length (by omega)]
    exact ih held ha

-- Controls. An operation is (has inline data, value), and the ideal hash
-- keeps its whole input.
section Controls
abbrev O := Bool × Nat
def hash {N : Type} (d : List N) (a : N) : List N := a :: d

example {N : Type} : Ideal (hash (N := N)) := by
  intro d d' a b e; simp only [hash, List.cons.injEq] at e
  exact ⟨e.2, e.1⟩

-- The normal form is the value. A trimmed copy keeps the digest. Over
-- the bytes of each form it would change.
example : digest Prod.snd hash [] [(true, 1), (true, 2)] =
    digest Prod.snd hash [] [((false, 1) : O), (true, 2)] := by decide
example : digest id hash [] [((true, 1) : O)] ≠
    digest id hash [] [((false, 1) : O)] := by decide

-- A writer that extends the head without checking the prefix replaces
-- seq 1. An old reader keeps 1 there and a new one gets 9.
example :
    let st := status Prod.snd hash [] [((true, 1) : O)]
    let st' := status Prod.snd hash [] [((true, 9) : O), (true, 2)]
    st.head ≤ st'.head ∧ st.digest = [1] ∧
      st'.digest.reverse.take st.head = [9] := by decide

-- A reader that finds only the other upload stops instead of applying it.
example : (digest Prod.snd hash [] [((true, 9) : O)] ==
    digest Prod.snd hash [] [((true, 1) : O)]) = false := by decide
end Controls

end PrefixDigest

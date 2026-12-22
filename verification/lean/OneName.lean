/-!
Whether two places can ever hold different changes under one `(id, seq)`,
if nothing is renumbered.

A place is anything that holds changes: a database, the bucket, an export
or an old copy of either. Any number of places can hand each other any
part of what they hold, at any time and in any order. That covers uploads,
downloads, restores, compaction, copied files and merged graphs, with or
without heads. A database writes under an id that is new to everyone, or
that it alone has written under so far.

A power failure can take away changes that a place received. With `edits`
flushed it can't take back the seqs that the place has handed out.
-/

variable {Change : Type}

structure State (Change : Type) where
  /-- What each place holds under an id and seq. -/
  held : Nat → Nat → Nat → Option Change
  /-- The id that a place writes under, and its next seq. -/
  writer : Nat → Option (Nat × Nat)
  /-- Every change that was ever written. No device can read this. -/
  written : Nat → Nat → Option Change

def start : State Change :=
  ⟨fun _ _ _ => none, fun _ => none, fun _ _ => none⟩

def put (f : Nat → α) (k : Nat) (v : α) : Nat → α :=
  fun x => if x = k then v else f x

inductive Step (edits : Bool) : State Change → State Change → Prop
  /-- A place starts to write under an id that nobody has used. -/
  | takeId (p i) (unused : ∀ n, s.written i n = none)
      (free : ∀ q n, s.writer q ≠ some (i, n)) :
      Step edits s { s with writer := put s.writer p (some (i, 0)) }
  /-- It stops, for example because its file was copied. -/
  | giveUp (p) :
      Step edits s { s with writer := put s.writer p none }
  | edit (p i n c) (own : s.writer p = some (i, n)) :
      Step edits s
        ⟨put s.held p (put (s.held p) i (put (s.held p i) n (some c))),
          put s.writer p (some (i, n + 1)),
          put s.written i (put (s.written i) n (some c))⟩
  /-- One place gives another whatever part of its changes. -/
  | give (p q) (part : Nat → Nat → Bool) :
      Step edits s
        ⟨put s.held q
          (fun i n => if part i n then s.held p i n else s.held q i n),
          s.writer, s.written⟩
  /-- Changes are lost, by accident or on purpose. -/
  | lose (p) (part : Nat → Nat → Bool) :
      Step edits s
        ⟨put s.held p (fun i n => if part i n then none else s.held p i n),
          s.writer, s.written⟩
  /-- Without the flush, a power failure also takes back a seq. -/
  | undo (p i n) (own : s.writer p = some (i, n + 1))
      (unflushed : edits = false) :
      Step edits s
        ⟨put s.held p (put (s.held p) i (put (s.held p i) n none)),
          put s.writer p (some (i, n)), s.written⟩

inductive Reachable (edits : Bool) : State Change → Prop
  | start : Reachable edits start
  | step : Reachable edits s → Step edits s t → Reachable edits t

/-- What is held was written, only one place writes under an id, and
nothing was written under it from the next seq on. -/
structure Good (s : State Change) : Prop where
  true : ∀ p i n c, s.held p i n = some c → s.written i n = some c
  alone : ∀ p q i m n, s.writer p = some (i, m) →
    s.writer q = some (i, n) → p = q
  fresh : ∀ p i n, s.writer p = some (i, n) →
    ∀ m, n ≤ m → s.written i m = none

theorem step_good {s t : State Change} (g : Good s) (h : Step true s t) :
    Good t := by
  obtain ⟨tr, al, fr⟩ := g
  cases h with
  | takeId p i unused free =>
    refine ⟨tr, ?_, ?_⟩ <;> simp only [put]
    · intro a b j m n ha hb
      split at ha <;> split at hb
      · simp_all
      · simp only [Option.some.injEq, Prod.mk.injEq] at ha
        exact absurd (ha.1 ▸ hb) (free b n)
      · simp only [Option.some.injEq, Prod.mk.injEq] at hb
        exact absurd (hb.1 ▸ ha) (free a m)
      · exact al a b j m n ha hb
    · intro a j n ha m hm
      split at ha
      · simp only [Option.some.injEq, Prod.mk.injEq] at ha
        exact ha.1 ▸ unused m
      · exact fr a j n ha m hm
  | giveUp p =>
    refine ⟨tr, ?_, ?_⟩ <;> simp only [put]
    · intro a b j m n ha hb
      split at ha <;> split at hb
      all_goals first
        | exact al a b j m n ha hb
        | simp_all
    · intro a j n ha m hm
      split at ha
      · simp at ha
      · exact fr a j n ha m hm
  | edit p i n c own =>
    have new : s.written i n = none := fr p i n own n (Nat.le_refl n)
    refine ⟨?_, ?_, ?_⟩ <;> simp only [put]
    · intro a j k d ha
      by_cases hp : a = p <;> by_cases hj : j = i <;> by_cases hk : k = n
      all_goals simp only [put, hp, hj, hk, if_true, if_false] at ha ⊢
      all_goals first
        | exact ha
        | exact tr _ _ _ _ ha
        | exact absurd (tr _ _ _ _ ha) (by simp [new])
    · intro a b j m k ha hb
      split at ha <;> split at hb
      · simp_all
      · simp only [Option.some.injEq, Prod.mk.injEq] at ha
        rename_i h1 h2
        exact h1.trans (al p b i n k own (ha.1 ▸ hb))
      · simp only [Option.some.injEq, Prod.mk.injEq] at hb
        rename_i h1 h2
        exact (al a p i m n (hb.1 ▸ ha) own).trans h2.symm
      · exact al a b j m k ha hb
    · intro a j k ha m hm
      by_cases hp : a = p
      · simp only [hp, if_true, Option.some.injEq, Prod.mk.injEq] at ha
        obtain ⟨rfl, rfl⟩ := ha
        have : m ≠ n := by omega
        simp only [put, this, if_true, if_false]
        exact fr p i n own m (by omega)
      · simp only [hp, if_false] at ha
        have : j ≠ i := fun e => hp (al a p i k n (e ▸ ha) own)
        simp only [this, if_false]
        exact fr a j k ha m hm
  | give p q part =>
    refine ⟨?_, al, fr⟩
    simp only [put]
    intro a j k d ha
    split at ha
    · dsimp only at ha
      split at ha
      · exact tr p j k d ha
      · exact tr q j k d ha
    · exact tr a j k d ha
  | lose p part =>
    refine ⟨?_, al, fr⟩
    simp only [put]
    intro a j k d ha
    split at ha
    · dsimp only at ha
      split at ha
      · simp at ha
      · exact tr p j k d ha
    · exact tr a j k d ha
  | undo p i n own unflushed => simp at unflushed

theorem reachable_good {s : State Change} (h : Reachable true s) :
    Good s := by
  induction h with
  | start => exact ⟨by simp [start], by simp [start], by simp [start]⟩
  | step _ st ih => exact step_good ih st

/-- With every edit flushed, one `(id, seq)` names one change
everywhere, for good. So nobody has to choose between two. -/
theorem one_name {s : State Change} (h : Reachable true s)
    (hp : s.held p i n = some a) (hq : s.held q i n = some b) : a = b := by
  have g := reachable_good h
  have := (g.true p i n a hp).symm.trans (g.true q i n b hq)
  exact Option.some.inj this

/-- Two devices that applied the same prefixes show the same, whatever
order and way the changes came in. `show` stands for a state that depends
only on the set of applied changes, which Tags.lean proves for edges. -/
theorem same_view {s : State Change} (h : Reachable true s)
    (vector : Nat → Nat)
    (hp : ∀ i n, n < vector i → (s.held p i n).isSome)
    (hq : ∀ i n, n < vector i → (s.held q i n).isSome)
    (view : (Nat → Nat → Option Change) → β) :
    view (fun i n => if n < vector i then s.held p i n else none) =
      view (fun i n => if n < vector i then s.held q i n else none) := by
  congr 1
  funext i n
  by_cases lt : n < vector i
  · simp only [lt, if_true]
    obtain ⟨a, ha⟩ := Option.isSome_iff_exists.mp (hp i n lt)
    obtain ⟨b, hb⟩ := Option.isSome_iff_exists.mp (hq i n lt)
    rw [ha, hb, one_name h ha hb]
  · simp [lt]

/-- Without the flush, an edit, a copy, a power failure and another edit
give two changes one name. -/
theorem undone_edit_conflicts : ∃ s : State Bool, Reachable false s ∧
    s.held 0 0 0 = some true ∧ s.held 1 0 0 = some false := by
  refine ⟨_, .step (.step (.step (.step (.step .start
    (.takeId 0 0 (fun _ => rfl) (by simp [start])))
    (.edit 0 0 0 false (by simp [put])))
    (.give 0 1 (fun _ _ => true)))
    (.undo 0 0 0 (by simp [put]) rfl))
    (.edit 0 0 0 true (by simp [put])), ?_, ?_⟩ <;> simp [put]

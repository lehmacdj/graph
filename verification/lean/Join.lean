/-!
What a complete listing finds, and so what a device holds that has joined.

The rules are in docs/storage-sync-next: Discovery and The complete listing in
Discovery and upload, and New devices in Rebuilding and recovery. A listing
isn't one moment: it comes in pages, several logs at once, while other devices
upload. A joining device reads each listed segment, and goes on where it
stopped with those that it has read. It has joined when the listing is through
and every listed segment is read. No program deletes a segment.

Left out: segments that can't be read, which are reported (here, one holds the
changes that can be read from it), a bucket that loses something, and what
changes amount to, which is in Graph.lean.
-/
namespace Join

-- A segment's name goes with one content, since the name has its tag.
variable {Name Change : Type} (holds : Name → Change → Prop)

structure State (Name Change : Type) where
  /-- The segments in the bucket -/
  there : Name → Prop
  /-- The names that the listing is through with, present or not -/
  passed : Name → Prop
  listed : Name → Prop
  read : Name → Prop
  held : Change → Prop

inductive Step (s : State Name Change) : State Name Change → Prop
  | upload (n : Name) : Step s { s with there := fun x => s.there x ∨ x = n }
  /-- One page, or several at once: what is there now under some names -/
  | page (names : Name → Prop) :
    Step s { s with
      passed := fun x => s.passed x ∨ names x
      listed := fun x => s.listed x ∨ (names x ∧ s.there x) }
  | read (n : Name) (listed : s.listed n) :
    Step s { s with
      read := fun x => s.read x ∨ x = n
      held := fun c => s.held c ∨ holds n c }

/-- Any number of steps, during one listing -/
inductive Steps (s : State Name Change) : State Name Change → Prop
  | refl : Steps s s
  | step {t t' : State Name Change} :
    Steps s t → Step holds t t' → Steps s t'

/-- A listing begins, for the first time or after a stop. What was read before
stays. It may leave out some names, such as those before the one that it starts
after. -/
structure BeginsAfter (out : Name → Prop) (s : State Name Change) : Prop where
  passed : ∀ n, s.passed n → out n
  listed : ∀ n, ¬s.listed n
  read : ∀ n, s.read n → ∀ c, holds n c → s.held c

/-- A complete listing begins. -/
abbrev Begins (s : State Name Change) : Prop :=
  BeginsAfter holds (fun _ => False) s

structure Done (s : State Name Change) : Prop where
  through : ∀ n, s.passed n
  all : ∀ n, s.listed n → s.read n

/-- What stays true during a listing: each segment that it doesn't leave out
and that was there is listed, or the listing still comes to it. -/
structure Follows (out : Name → Prop) (s t : State Name Change) : Prop where
  found : ∀ n, s.there n → ¬out n →
    t.there n ∧ (t.listed n ∨ ¬t.passed n)
  read : ∀ n, t.read n → ∀ c, holds n c → t.held c
  kept : ∀ c, s.held c → t.held c

theorem follows {out : Name → Prop} {s t : State Name Change}
    (begins : BeginsAfter holds out s) (steps : Steps holds s t) :
    Follows holds out s t := by
  induction steps with
  | refl =>
    exact ⟨fun n h o => ⟨h, .inr fun p => o (begins.passed n p)⟩,
      begins.read, fun _ h => h⟩
  | step _ one ih =>
    obtain ⟨found, read, kept⟩ := ih
    cases one with
    | upload n =>
      exact ⟨fun a h o => ⟨.inl (found a h o).1, (found a h o).2⟩, read, kept⟩
    | page names =>
      refine ⟨fun a h o => ?_, read, kept⟩
      have := found a h o
      by_cases p : names a <;> grind
    | read n _ =>
      refine ⟨found, fun a h c hc => ?_, fun c h => .inl (kept c h)⟩
      cases h with
      | inl h => exact .inl (read a h c hc)
      | inr h => exact .inr (h ▸ hc)

/-- A listing finds every change that was in a segment which it doesn't leave
out when it began. -/
theorem listed_holds {out : Name → Prop} {s t : State Name Change}
    (begins : BeginsAfter holds out s) (steps : Steps holds s t)
    (done : Done t) (n : Name) (c : Change) (there : s.there n) (o : ¬out n)
    (hc : holds n c) : t.held c := by
  have f := follows holds begins steps
  cases (f.found n there o).2 with
  | inl h => exact f.read n (done.all n h) c hc
  | inr h => exact absurd (done.through n) h

/-- **A device that has joined holds every change that the bucket had when the
listing began,** whatever was uploaded meanwhile and however often the device
stopped before. -/
theorem joined_holds {s t : State Name Change} (begins : Begins holds s)
    (steps : Steps holds s t) (done : Done t) (n : Name) (c : Change)
    (there : s.there n) (hc : holds n c) : t.held c :=
  listed_holds holds begins steps done n c there id hc

/-- What a discovery relies on when it moves `read_to` of a log to the count of
its status: every announced change up to that count is held. Names are those of
one log, `last` is where a segment ends, and `at` where a change was announced.
The listing begins after the status was read, and leaves out what ends at or
below `read_to`. All that it lists is read, also what ends above the count. -/
theorem read_to_covers (last : Name → Nat) («at» : Change → Nat)
    {readTo count : Nat} {s t : State Name Change}
    (known : ∀ c, «at» c ≤ readTo → s.held c)
    (announced : ∀ c, readTo < «at» c → «at» c ≤ count →
      ∃ n, s.there n ∧ holds n c ∧ «at» c ≤ last n)
    (begins : BeginsAfter holds (fun n => last n ≤ readTo) s)
    (steps : Steps holds s t) (done : Done t)
    (c : Change) (h : «at» c ≤ count) : t.held c := by
  by_cases old : «at» c ≤ readTo
  · exact (follows holds begins steps).kept c (known c old)
  · obtain ⟨n, there, hc, ends⟩ := announced c (Nat.not_le.1 old) h
    exact listed_holds holds begins steps done n c there (by omega) hc

end Join

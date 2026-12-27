/-!
What a complete listing finds, and so what a device holds that has joined.

The rules are in docs/storage-sync-next: The complete listing in Discovery and
upload, and New devices in Rebuilding and recovery. A listing isn't one moment:
it comes in pages, several logs at once, while other devices upload. A joining
device reads each listed segment, and goes on where it stopped with those that
it has read. If a listed segment is gone, it lists again. It has joined when
the listing is through and every listed segment is read.

Version 1 deletes no segment. Compaction and snapshots keeps it open that a
later program replaces small segments by one that holds all their changes. The
readers of version 1 stay as they are, so what they need of that program is
stated here, too.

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
  /-- Those that have been there ever since the listing began -/
  since : Name → Prop
  /-- The names that the listing is through with, present or not -/
  passed : Name → Prop
  listed : Name → Prop
  read : Name → Prop
  held : Change → Prop

/-- When another program may delete a segment -/
abbrev Rule (Name Change : Type) := State Name Change → Name → Prop

/-- Version 1 -/
def never : Rule Name Change := fun _ _ => False

/-- Another segment is there that holds all of its changes. -/
def replaced : Rule Name Change := fun s n =>
  ∃ m, m ≠ n ∧ s.there m ∧ ∀ c, holds n c → holds m c

/-- That one was there before any listing began that still runs. -/
def longReplaced : Rule Name Change := fun s n =>
  ∃ m, m ≠ n ∧ s.since m ∧ ∀ c, holds n c → holds m c

inductive Step (may : Rule Name Change) (s : State Name Change) :
    State Name Change → Prop
  | upload (n : Name) :
    Step may s { s with there := fun x => s.there x ∨ x = n }
  | delete (n : Name) (allowed : may s n) :
    Step may s { s with
      there := fun x => s.there x ∧ x ≠ n
      since := fun x => s.since x ∧ x ≠ n }
  /-- One page, or several at once: what is there now under some names -/
  | page (names : Name → Prop) :
    Step may s { s with
      passed := fun x => s.passed x ∨ names x
      listed := fun x => s.listed x ∨ (names x ∧ s.there x) }
  | read (n : Name) (listed : s.listed n) (there : s.there n) :
    Step may s { s with
      read := fun x => s.read x ∨ x = n
      held := fun c => s.held c ∨ holds n c }

/-- Any number of steps, during one listing -/
inductive Steps (may : Rule Name Change) (s : State Name Change) :
    State Name Change → Prop
  | refl : Steps may s s
  | step {t t' : State Name Change} :
    Steps may s t → Step holds may t t' → Steps may s t'

/-- A listing begins, for the first time, after a stop, or because a listed
segment was gone. What was read before stays. -/
structure Begins (s : State Name Change) : Prop where
  since : ∀ n, s.since n ↔ s.there n
  passed : ∀ n, ¬s.passed n
  listed : ∀ n, ¬s.listed n
  read : ∀ n, s.read n → ∀ c, holds n c → s.held c

structure Done (s : State Name Change) : Prop where
  through : ∀ n, s.passed n
  all : ∀ n, s.listed n → s.read n

/-- What stays true during a listing: each change that the bucket had is in
a listed segment or in one that the listing still comes to. -/
structure Follows (s t : State Name Change) : Prop where
  found : ∀ n c, s.there n → holds n c →
    ∃ m, holds m c ∧ (t.listed m ∨ (t.there m ∧ ¬t.passed m))
  since : ∀ n, t.since n → t.there n ∧ (t.listed n ∨ ¬t.passed n)
  read : ∀ n, t.read n → ∀ c, holds n c → t.held c

theorem follows {may : Rule Name Change}
    (safe : ∀ t n, may t n → longReplaced holds t n)
    {s t : State Name Change} (begins : Begins holds s)
    (steps : Steps holds may s t) : Follows holds s t := by
  induction steps with
  | refl =>
    exact ⟨fun n c h hc => ⟨n, hc, .inr ⟨h, begins.passed n⟩⟩,
      fun n h => ⟨(begins.since n).1 h, .inr (begins.passed n)⟩, begins.read⟩
  | step _ one ih =>
    obtain ⟨found, since, read⟩ := ih
    cases one with
    | upload n =>
      refine ⟨fun a c h hc => ?_, fun a h => ?_, read⟩
      · obtain ⟨m, hm, h⟩ := found a c h hc
        exact ⟨m, hm, h.imp id (fun h => ⟨.inl h.1, h.2⟩)⟩
      · exact ⟨.inl (since a h).1, (since a h).2⟩
    | delete n allowed =>
      refine ⟨fun a c h hc => ?_, fun a h => ?_, read⟩
      · obtain ⟨m, hm, h⟩ := found a c h hc
        by_cases e : m = n
        · obtain ⟨k, ne, long, all⟩ := safe _ _ allowed
          have := since k long
          exact ⟨k, all c (e ▸ hm), this.2.imp id (fun p => ⟨⟨this.1, ne⟩, p⟩)⟩
        · exact ⟨m, hm, h.imp id (fun h => ⟨⟨h.1, e⟩, h.2⟩)⟩
      · exact ⟨⟨(since a h.1).1, h.2⟩, (since a h.1).2⟩
    | page names =>
      refine ⟨fun a c h hc => ?_, fun a h => ?_, read⟩
      · obtain ⟨m, hm, h⟩ := found a c h hc
        refine ⟨m, hm, ?_⟩
        by_cases p : names m <;> grind
      · have := since a h
        by_cases p : names a <;> grind
    | read n _ _ =>
      refine ⟨found, since, fun a h c hc => ?_⟩
      cases h with
      | inl h => exact .inl (read a h c hc)
      | inr h => exact .inr (h ▸ hc)

/-- **A device that has joined holds every change that the bucket had when the
listing began,** whatever was uploaded meanwhile and however often the device
stopped before, if segments are only deleted long after they were replaced. -/
theorem joined_holds {may : Rule Name Change}
    (safe : ∀ t n, may t n → longReplaced holds t n)
    {s t : State Name Change} (begins : Begins holds s)
    (steps : Steps holds may s t) (done : Done t)
    (n : Name) (c : Change) (there : s.there n) (hc : holds n c) :
    t.held c := by
  have f := follows holds safe begins steps
  obtain ⟨m, hm, h⟩ := f.found n c there hc
  cases h with
  | inl h => exact f.read m (done.all m h) c hm
  | inr h => exact absurd (done.through m) h.2

/-- In version 1, which deletes nothing -/
theorem joined_holds_v1 {s t : State Name Change} (begins : Begins holds s)
    (steps : Steps holds never s t) (done : Done t)
    (n : Name) (c : Change) (there : s.there n) (hc : holds n c) :
    t.held c :=
  joined_holds holds (fun _ _ h => h.elim) begins steps done n c there hc

/-- **Listing again when a listed segment is gone isn't enough.** The listing
is through with the name of the new segment before that is there, and the old
one is deleted before the listing comes to it. No listed segment is gone, and
yet the device has joined without the change. -/
theorem replaced_is_not_enough :
    ∃ (holds : Bool → Unit → Prop) (s t : State Bool Unit),
      Begins holds s ∧ Steps holds (replaced holds) s t ∧ Done t ∧
      s.there true ∧ holds true () ∧ ¬t.held () ∧
      ∀ n, t.listed n → t.there n := by
  refine ⟨fun _ _ => True, ⟨(· = true), (· = true), fun _ => False,
    fun _ => False, fun _ => False, fun _ => False⟩, _, ?_,
    .step (.step (.step (.step .refl (.page (· = false))) (.upload false))
      (.delete true ⟨false, ?_⟩)) (.page (· = true)), ?_, rfl, trivial, ?_⟩
  · constructor <;> simp
  · simp
  · constructor <;> simp
  · simp

end Join

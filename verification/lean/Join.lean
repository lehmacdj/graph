/-!
What a complete listing finds, and so what a device holds that has joined.

The rules are in docs/storage-sync-next: Discovery and The complete listing in
Discovery and upload, and New devices in Rebuilding and recovery. A listing
isn't one moment: it comes in pages, several logs at once, while other devices
upload. If its last page comes too late, it isn't used. A joining device reads
each listed segment, and goes on where it stopped with those that it has read.
If a listed segment is gone, it lists again. It has joined when the listing is
through and every listed segment is read.

Version 1 deletes no segment. Compaction and snapshots keeps it open that a
later program replaces small segments by one that holds all their changes. The
readers of version 1 stay as they are, so what they need of that program is
stated here, too: how long it waits.

Left out: segments that can't be read, which are reported (here, one holds the
changes that can be read from it), a bucket that loses something, differences
between the clocks that measure the two times, and what changes amount to,
which is in Graph.lean.
-/
namespace Join

-- A segment's name goes with one content, since the name has its tag.
variable {Name Change : Type} (holds : Name → Change → Prop)

structure State (Name Change : Type) where
  now : Nat
  /-- When the listing began -/
  begun : Nat
  /-- The segments in the bucket -/
  there : Name → Prop
  /-- Since when each of them is there -/
  added : Name → Nat
  /-- The names that the listing is through with, present or not -/
  passed : Name → Prop
  listed : Name → Prop
  read : Name → Prop
  held : Change → Prop

/-- When another program may delete a segment -/
abbrev Rule (Name Change : Type) := State Name Change → Name → Prop

/-- Version 1 -/
def never : Rule Name Change := fun _ _ => False

/-- Another segment that holds all of its changes has been there for a time. -/
def replaced (wait : Nat) : Rule Name Change := fun s n =>
  ∃ m, m ≠ n ∧ s.there m ∧ s.added m + wait ≤ s.now ∧
    ∀ c, holds n c → holds m c

/-- limit is how long a listing may take. -/
inductive Step [DecidableEq Name] (limit : Nat) (may : Rule Name Change)
    (s : State Name Change) : State Name Change → Prop
  | time (t : Nat) (later : s.now ≤ t) : Step limit may s { s with now := t }
  | upload (n : Name) (new : ¬s.there n) :
    Step limit may s { s with
      there := fun x => s.there x ∨ x = n
      added := fun x => if x = n then s.now else s.added x }
  | delete (n : Name) (allowed : may s n) :
    Step limit may s { s with there := fun x => s.there x ∧ x ≠ n }
  /-- One page, or several at once: what is there now under some names -/
  | page (names : Name → Prop) (soon : s.now ≤ s.begun + limit) :
    Step limit may s { s with
      passed := fun x => s.passed x ∨ names x
      listed := fun x => s.listed x ∨ (names x ∧ s.there x) }
  | read (n : Name) (listed : s.listed n) (there : s.there n) :
    Step limit may s { s with
      read := fun x => s.read x ∨ x = n
      held := fun c => s.held c ∨ holds n c }

/-- Any number of steps, during one listing -/
inductive Steps [DecidableEq Name] (limit : Nat) (may : Rule Name Change)
    (s : State Name Change) : State Name Change → Prop
  | refl : Steps limit may s s
  | step {t t' : State Name Change} :
    Steps limit may s t → Step holds limit may t t' → Steps limit may s t'

/-- A listing begins, for the first time, after a stop, or because the last
one took too long or a listed segment was gone. What was read before stays. -/
structure Begins (s : State Name Change) : Prop where
  now : s.now = s.begun
  passed : ∀ n, ¬s.passed n
  listed : ∀ n, ¬s.listed n
  read : ∀ n, s.read n → ∀ c, holds n c → s.held c

structure Done (s : State Name Change) : Prop where
  through : ∀ n, s.passed n
  all : ∀ n, s.listed n → s.read n

/-- What stays true during a listing: it can't get through any more, or each
change that the bucket had is in a listed segment or in one that the listing
still comes to, and that also holds for each segment that was there. -/
structure Follows (limit : Nat) (s t : State Name Change) : Prop where
  after : t.begun ≤ t.now
  found : (t.begun + limit < t.now ∧ ∃ n, ¬t.passed n) ∨
    ∀ n c, s.there n → holds n c →
      ∃ m, holds m c ∧ (t.listed m ∨ (t.there m ∧ ¬t.passed m))
  old : ∀ n, t.there n → t.listed n ∨ ¬t.passed n ∨ t.begun ≤ t.added n
  read : ∀ n, t.read n → ∀ c, holds n c → t.held c

theorem follows [DecidableEq Name] {limit wait : Nat} (longer : limit < wait)
    {may : Rule Name Change} (safe : ∀ t n, may t n → replaced holds wait t n)
    {s t : State Name Change} (begins : Begins holds s)
    (steps : Steps holds limit may s t) : Follows holds limit s t := by
  induction steps with
  | refl =>
    exact ⟨Nat.le_of_eq begins.now.symm,
      .inr fun n c h hc => ⟨n, hc, .inr ⟨h, begins.passed n⟩⟩,
      fun n _ => .inr (.inl (begins.passed n)), begins.read⟩
  | @step t' _ _ one ih =>
    obtain ⟨after, found, old, read⟩ := ih
    cases one with
    | time t later =>
      refine ⟨Nat.le_trans after later, ?_, old, read⟩
      exact found.imp (fun h => ⟨Nat.lt_of_lt_of_le h.1 later, h.2⟩) id
    | upload n new =>
      refine ⟨after, found.imp id fun f a c h hc => ?_, fun a h => ?_, read⟩
      · obtain ⟨m, hm, h⟩ := f a c h hc
        exact ⟨m, hm, h.imp id (fun h => ⟨.inl h.1, h.2⟩)⟩
      · by_cases e : a = n
        · simp [e, after]
        · simpa [e] using old a (h.resolve_right e)
    | delete n allowed =>
      refine ⟨after, ?_, fun a h => old a h.1, read⟩
      cases found with
      | inl h => exact .inl h
      | inr f =>
        obtain ⟨k, ne, there, long, all⟩ := safe _ _ allowed
        by_cases e : (∃ x, ¬t'.passed x) ∧ t'.begun + limit < t'.now
        · exact .inl ⟨e.2, e.1⟩
        refine .inr fun a c h hc => ?_
        obtain ⟨m, hm, h⟩ := f a c h hc
        by_cases same : m = n
        · subst same
          cases h with
          | inl h => exact ⟨m, hm, .inl h⟩
          | inr h =>
            refine ⟨k, all c hm, ?_⟩
            have : ¬t'.begun + limit < t'.now := fun l => e ⟨⟨m, h.2⟩, l⟩
            cases old k there with
            | inl l => exact .inl l
            | inr r =>
              cases r with
              | inl p => exact .inr ⟨⟨there, ne⟩, p⟩
              | inr p => omega
        · exact ⟨m, hm, h.imp id (fun h => ⟨⟨h.1, same⟩, h.2⟩)⟩
    | page names soon =>
      refine ⟨after, ?_, fun a h => ?_, read⟩
      · cases found with
        | inl h => exact absurd soon (Nat.not_le.2 h.1)
        | inr f =>
          refine .inr fun a c h hc => ?_
          obtain ⟨m, hm, h⟩ := f a c h hc
          refine ⟨m, hm, ?_⟩
          by_cases p : names m <;> grind
      · have := old a h
        by_cases p : names a <;> grind
    | read n _ _ =>
      refine ⟨after, found, old, fun a h c hc => ?_⟩
      cases h with
      | inl h => exact .inl (read a h c hc)
      | inr h => exact .inr (h ▸ hc)

/-- **A device that has joined holds every change that the bucket had when the
listing began,** whatever was uploaded meanwhile and however often the device
stopped before, if a segment is only deleted when the one that replaces it has
been there for longer than a listing may take. -/
theorem joined_holds [DecidableEq Name] {limit wait : Nat}
    (longer : limit < wait) {may : Rule Name Change}
    (safe : ∀ t n, may t n → replaced holds wait t n)
    {s t : State Name Change} (begins : Begins holds s)
    (steps : Steps holds limit may s t) (done : Done t)
    (n : Name) (c : Change) (there : s.there n) (hc : holds n c) :
    t.held c := by
  have f := follows holds longer safe begins steps
  cases f.found with
  | inl h => exact absurd (done.through _) h.2.choose_spec
  | inr found =>
    obtain ⟨m, hm, h⟩ := found n c there hc
    cases h with
    | inl h => exact f.read m (done.all m h) c hm
    | inr h => exact absurd (done.through m) h.2

/-- In version 1, which deletes nothing, however long a listing may take -/
theorem joined_holds_v1 [DecidableEq Name] {limit : Nat}
    {s t : State Name Change} (begins : Begins holds s)
    (steps : Steps holds limit never s t) (done : Done t)
    (n : Name) (c : Change) (there : s.there n) (hc : holds n c) :
    t.held c :=
  joined_holds holds (Nat.lt_succ_self limit) (fun _ _ h => h.elim)
    begins steps done n c there hc

/-- **Waiting for as long as a listing may take, and listing again when a
listed segment is gone, isn't enough.** The listing is through with the name
of the new segment before that is there, and the old one is deleted before the
listing comes to it. No listed segment is gone, and yet the device has joined
without the change. So without a limit, no waiting time is enough. -/
theorem waiting_must_be_longer (limit : Nat) :
    ∃ (holds : Bool → Unit → Prop) (s t : State Bool Unit),
      Begins holds s ∧ Steps holds limit (replaced holds limit) s t ∧
      Done t ∧ s.there true ∧ holds true () ∧ ¬t.held () ∧
      ∀ n, t.listed n → t.there n := by
  refine ⟨fun _ _ => True, ⟨0, 0, (· = true), fun _ => 0, fun _ => False,
    fun _ => False, fun _ => False, fun _ => False⟩, _, ?_,
    .step (.step (.step (.step (.step .refl
      (.page (· = false) (by simp))) (.upload false (by simp)))
      (.time limit (by simp))) (.delete true ⟨false, ?_⟩))
      (.page (· = true) (by simp)), ?_, rfl, trivial, ?_⟩
  · constructor <;> simp
  · simp
  · constructor <;> simp
  · simp

end Join

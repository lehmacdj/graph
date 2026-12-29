-- Hybrid logical clocks, as in identifiers-and-clocks.md: no change waits, and
-- a device leaves out times that are far ahead of its own clock. Walls are
-- signed milliseconds, with the actual 32-bit counter. First they have no
-- limits. The section on the range of wall times adds these.
namespace Clock

structure Ts where
  wall : Int
  counter : Nat
  deriving DecidableEq, Repr

abbrev B : Nat := 4294967296
abbrev maxDrift : Int := 60000

def Valid (t : Ts) : Prop := t.counter < B

def Before (a b : Ts) : Prop :=
  a.wall < b.wall ∨ (a.wall = b.wall ∧ a.counter < b.counter)

instance (a b : Ts) : Decidable (Before a b) := by
  unfold Before
  infer_instance

def bump (t : Ts) : Ts :=
  if t.counter + 1 < B then ⟨t.wall, t.counter + 1⟩ else ⟨t.wall + 1, 0⟩

def later (a b : Ts) : Ts := if Before a b then b else a

abbrev FarAhead (now : Int) (t : Ts) : Prop := t.wall > now + maxDrift

-- One step of a clock that shows `now`, from any number of times.
def stamp (now : Int) : List Ts → Ts
  | [] => ⟨now, 0⟩
  | t :: rest =>
    if FarAhead now t then stamp now rest else later (bump t) (stamp now rest)

theorem before_bump (t : Ts) : Before t (bump t) := by
  unfold bump
  split <;> simp [Before] <;> omega

theorem stamp_floor (now : Int) (l : List Ts) :
    ¬ Before (stamp now l) ⟨now, 0⟩ := by
  induction l with
  | nil => simp [stamp, Before]
  | cons t rest ih =>
    unfold stamp
    split
    · exact ih
    · unfold later
      split <;> simp only [Before] at * <;> omega

-- The specification's two steps are this one.
theorem local_event (now : Int) (t : Ts) :
    stamp now [t] =
      if FarAhead now t ∨ now > t.wall then ⟨now, 0⟩ else bump t := by
  simp only [stamp, later, bump, Before, FarAhead]
  by_cases far : t.wall > now + maxDrift
  · simp [far]
  · by_cases old : now > t.wall
    · by_cases full : t.counter + 1 < B <;> simp [far, old, full] <;>
        first | omega | (intro; congr 1 <;> omega) | skip
    · by_cases full : t.counter + 1 < B <;> simp [far, old, full] <;> omega

theorem receiving (now : Int) (state remote : Ts) :
    stamp now [state, remote] =
      if FarAhead now state then
        if FarAhead now remote then ⟨now, 0⟩
        else later (bump remote) ⟨now, 0⟩
      else later (bump state) (
        if FarAhead now remote then ⟨now, 0⟩
        else later (bump remote) ⟨now, 0⟩) := by
  simp only [stamp]

-- Whatever a step doesn't leave out, its result is later than.
theorem stamp_later {now : Int} {l : List Ts} {t : Ts} (h : t ∈ l)
    (near : ¬ FarAhead now t) : Before t (stamp now l) := by
  induction l with
  | nil => cases h
  | cons u rest ih =>
    have step := before_bump t
    unfold stamp
    rcases List.mem_cons.mp h with rfl | inRest
    · rw [if_neg near]
      unfold later
      split <;> unfold Before at * <;> omega
    · have := ih inRest
      split
      · exact this
      · unfold later
        split <;> unfold Before at * <;> omega

-- All steps of all devices in the order in which they really happen. Each
-- starts from results of earlier ones: the device's own state, a change that
-- arrives, or the state in a database that was copied or went back.
structure Run where
  now : Nat → Int
  inputs : Nat → List Nat
  ts : Nat → Ts
  earlier : ∀ i, ∀ j ∈ inputs i, j < i
  step : ∀ i, ts i = stamp (now i) ((inputs i).map ts)

theorem stamp_valid (now : Int) (l : List Ts) : Valid (stamp now l) := by
  induction l with
  | nil => simp [stamp, Valid]
  | cons t rest ih =>
    unfold stamp
    split
    · exact ih
    · unfold later
      split
      · exact ih
      · unfold bump Valid B
        split <;> simp only <;> omega

-- No counter was full before step `j`.
def Room (r : Run) (j : Nat) : Prop := ∀ i, i < j → (r.ts i).counter + 1 < B

theorem stamp_counter {now : Int} {l : List Ts} {n : Nat}
    (h : ∀ t ∈ l, t.counter < n) : (stamp now l).counter ≤ n := by
  induction l with
  | nil => simp [stamp]
  | cons t rest ih =>
    have tail := ih fun u m => h u (List.mem_cons_of_mem t m)
    have head := h t List.mem_cons_self
    unfold stamp
    split
    · exact tail
    · unfold later
      split
      · exact tail
      · unfold bump
        split <;> simp only <;> omega

theorem counter_le (r : Run) (i : Nat) : (r.ts i).counter ≤ i := by
  induction i using Nat.strongRecOn with
  | ind i ih =>
    rw [r.step i]
    refine stamp_counter fun t m => ?_
    obtain ⟨j, inInputs, rfl⟩ := List.mem_map.mp m
    have less := r.earlier i j inInputs
    have := ih j less
    omega

-- It takes 2^32 steps to fill one.
theorem few_steps (r : Run) {j : Nat} (few : j < B) : Room r j := by
  intro i less
  have := counter_le r i
  omega

theorem stamp_wall {now : Int} {l : List Ts}
    (room : ∀ t ∈ l, t.counter + 1 < B) :
    (stamp now l).wall = now ∨ ∃ t ∈ l, (stamp now l).wall = t.wall := by
  induction l with
  | nil => exact .inl rfl
  | cons t rest ih =>
    have tail := ih fun u m => room u (List.mem_cons_of_mem t m)
    have tail : (stamp now rest).wall = now ∨
        ∃ u ∈ t :: rest, (stamp now rest).wall = u.wall :=
      tail.imp id fun ⟨u, m, e⟩ => ⟨u, List.mem_cons_of_mem t m, e⟩
    unfold stamp
    split
    · exact tail
    · unfold later
      split
      · exact tail
      · refine .inr ⟨t, List.mem_cons_self, ?_⟩
        unfold bump
        rw [if_pos (room t List.mem_cons_self)]

-- Unless a counter was full, no time is later than a clock that was read.
theorem wall_was_read (r : Run) {i : Nat} (room : Room r i) :
    ∃ k, k ≤ i ∧ (r.ts i).wall ≤ r.now k := by
  induction i using Nat.strongRecOn with
  | ind i ih =>
    have source := stamp_wall (now := r.now i) (l := (r.inputs i).map r.ts)
      fun t m => by
        obtain ⟨j, inInputs, rfl⟩ := List.mem_map.mp m
        exact room j (r.earlier i j inInputs)
    rw [← r.step i] at source
    rcases source with here | ⟨t, m, e⟩
    · exact ⟨i, Nat.le_refl i, by omega⟩
    · obtain ⟨j, inInputs, rfl⟩ := List.mem_map.mp m
      have less := r.earlier i j inInputs
      obtain ⟨k, le, read⟩ := ih j less fun a b => room a (by omega)
      exact ⟨k, by omega, by omega⟩

-- No clock shows a time more than maxDrift before one that any clock showed.
def Steady (r : Run) : Prop :=
  ∀ i j, i ≤ j → r.now i ≤ r.now j + maxDrift

inductive Causes (r : Run) : Nat → Nat → Prop
  | input {i j : Nat} : i ∈ r.inputs j → Causes r i j
  | chain {i j k : Nat} : Causes r i j → Causes r j k → Causes r i k

theorem causes_earlier {r : Run} {i j : Nat} (h : Causes r i j) : i < j := by
  induction h with
  | input m => exact r.earlier _ _ m
  | chain _ _ a b => omega

theorem causes_before {r : Run} (steady : Steady r) {i j : Nat}
    (h : Causes r i j) (room : Room r j) : Before (r.ts i) (r.ts j) := by
  induction h with
  | @input i j m =>
    have less := r.earlier j i m
    obtain ⟨k, le, read⟩ :=
      wall_was_read r (i := i) fun a b => room a (by omega)
    have := steady k j (by omega)
    rw [r.step j]
    refine stamp_later (List.mem_map_of_mem m) ?_
    simp only [FarAhead]
    omega
  | chain _ b ihA ihB =>
    have := causes_earlier b
    have x := ihA fun a less => room a (by omega)
    have y := ihB room
    unfold Before at *
    omega

-- A cut of a device's history: those of the changes that it has applied whose
-- timestamp isn't after the limit. A change has one timestamp, so it is in a
-- cut or not, whatever times its add-node actions carry.
def Cut (r : Run) (applied : Nat → Prop) (limit : Ts) (i : Nat) : Prop :=
  applied i ∧ ¬ Before limit (r.ts i)

-- It holds no effect without its cause, unless the cause hasn't arrived.
theorem cut_closed {r : Run} (steady : Steady r) {applied : Nat → Prop}
    {limit : Ts} {i j : Nat} (h : Causes r i j) (room : Room r j)
    (arrived : applied i) (held : Cut r applied limit j) :
    Cut r applied limit i := by
  refine ⟨arrived, ?_⟩
  have := causes_before steady h room
  have := held.2
  unfold Before at *
  omega

-- Enough for it: each clock is always within half of maxDrift of the time.
theorem half_is_enough (r : Run) (time : Nat → Int)
    (onward : ∀ i j, i ≤ j → time i ≤ time j)
    (close : ∀ i, time i - 30000 ≤ r.now i ∧ r.now i ≤ time i + 30000) :
    Steady r := by
  intro i j le
  have a := onward i j le
  have b := close i
  have c := close j
  simp only [maxDrift]
  omega

-- The bound is exact: one millisecond more, and an effect comes first.
theorem one_more_fails :
    stamp 0 [stamp (maxDrift + 1) []] = ⟨0, 0⟩ ∧
      Before (stamp 0 [stamp (maxDrift + 1) []]) (stamp (maxDrift + 1) []) := by
  decide

-- Clocks that differ by less than maxDrift, and that are each set back by
-- less than it, aren't enough. A shows 50 s and B shows 0. A writes. Both are
-- set back by 50 s. B sees A's change, 100 s ahead of its clock, and answers.
theorem apart_and_set_back_fails :
    Before (stamp (-50000) [stamp (-50000) [⟨0, 0⟩, stamp 50000 []]])
      (stamp 50000 []) := by
  decide

-- What a wrong clock does to others: nobody dates a change later than a minute
-- and a millisecond after its own clock, whatever arrives.
theorem stamp_near (now : Int) (l : List Ts) :
    now ≤ (stamp now l).wall ∧ (stamp now l).wall ≤ now + maxDrift + 1 := by
  induction l with
  | nil => simp only [stamp, maxDrift]; omega
  | cons t rest ih =>
    unfold stamp
    split
    · exact ih
    · rename_i near
      unfold later
      split
      · exact ih
      · rename_i notBefore
        have grows := before_bump t
        unfold FarAhead at near
        unfold Before at *
        refine ⟨by omega, ?_⟩
        unfold bump
        split <;> simp only <;> omega

-- That millisecond is needed: the limit applies to the times that go in.
theorem past_the_limit :
    stamp 0 [⟨maxDrift, B - 1⟩] = ⟨maxDrift + 1, 0⟩ := by
  decide

-- After a wrong clock is corrected, a timestamp can occur twice.
theorem time_can_repeat :
    stamp 0 [stamp (maxDrift + 1) [stamp 0 []]] = stamp 0 [] := by
  decide

-- The order of changes, and of the data versions that they set. An id has 16
-- bytes. Read as one number, the first byte highest, ids compare as their
-- bytes do.
structure Version where
  time : Ts
  id : Nat
  index : Nat
  deriving DecidableEq

-- Two changes compare as their versions with the index 0.
def Version.Before (a b : Version) : Prop :=
  Clock.Before a.time b.time ∨ a.time = b.time ∧
    (a.id < b.id ∨ a.id = b.id ∧ a.index < b.index)

theorem order_total {a b : Version} (other : a ≠ b) :
    a.Before b ∨ b.Before a := by
  obtain ⟨⟨w, c⟩, i, x⟩ := a
  obtain ⟨⟨w', c'⟩, i', x'⟩ := b
  simp only [ne_eq, Version.mk.injEq, Ts.mk.injEq, Version.Before,
    Clock.Before] at *
  omega

theorem order_trans {a b c : Version} (x : a.Before b) (y : b.Before c) :
    a.Before c := by
  obtain ⟨⟨_, _⟩, _, _⟩ := a
  obtain ⟨⟨_, _⟩, _, _⟩ := b
  obtain ⟨⟨_, _⟩, _, _⟩ := c
  simp only [Version.Before, Clock.Before, Ts.mk.injEq] at *
  omega

theorem order_irrefl (a : Version) : ¬ a.Before a := by
  simp only [Version.Before, Clock.Before]
  omega

-- The range of wall times, which are signed 64-bit integers

abbrev least : Int := -9223372036854775808
abbrev greatest : Int := 9223372036854775807

def InRange (t : Ts) : Prop := least ≤ t.wall ∧ t.wall ≤ greatest

instance (t : Ts) : Decidable (InRange t) := by
  unfold InRange
  infer_instance

-- An edit is refused (`clock-at-its-end`) if the time can't grow any more.
def edit (now : Int) (state : Ts) : Option Ts :=
  if FarAhead now state ∨ now > state.wall then some ⟨now, 0⟩
  else if InRange (bump state) then some (bump state) else none

-- Receiving leaves out what would leave the range.
def receive (now : Int) (state remote : Ts) : Ts :=
  stamp now ([state, remote].filter fun t => InRange (bump t))

theorem edit_is_stamp {now : Int} {state t : Ts}
    (done : edit now state = some t) : t = stamp now [state] := by
  rw [local_event]
  unfold edit at done
  split at done
  · rename_i h; rw [if_pos h]; exact (Option.some.inj done).symm
  · rename_i h
    rw [if_neg h]
    split at done
    · exact (Option.some.inj done).symm
    · cases done

theorem edit_refused {now : Int} {state : Ts} (valid : Valid state)
    (inRange : InRange state) :
    edit now state = none ↔ state = ⟨greatest, B - 1⟩ ∧
      now ≤ greatest ∧ greatest ≤ now + maxDrift := by
  obtain ⟨wall, counter⟩ := state
  simp only [Valid, B] at valid
  simp only [InRange, least, greatest] at inRange
  unfold edit
  split
  · rename_i early
    simp only [FarAhead, maxDrift] at early
    simp only [reduceCtorEq, false_iff, Ts.mk.injEq, greatest, maxDrift, B]
    omega
  · rename_i early
    simp only [FarAhead, maxDrift] at early
    split
    · rename_i fits
      simp only [InRange, bump, least, greatest, B] at fits
      simp only [reduceCtorEq, false_iff, Ts.mk.injEq, greatest, maxDrift, B]
      split at fits <;> simp only at fits <;> omega
    · rename_i fits
      simp only [InRange, bump, least, greatest, B] at fits
      simp only [true_iff, Ts.mk.injEq, greatest, maxDrift, B]
      split at fits <;> simp only at fits <;> omega

theorem stamp_in_range {now : Int} {l : List Ts}
    (clock : InRange ⟨now, 0⟩) (h : ∀ t ∈ l, InRange (bump t)) :
    InRange (stamp now l) := by
  induction l with
  | nil => exact clock
  | cons t rest ih =>
    have tail := ih fun u m => h u (List.mem_cons_of_mem t m)
    unfold stamp
    split
    · exact tail
    · unfold later
      split
      · exact tail
      · exact h t List.mem_cons_self

theorem edit_in_range {now : Int} {state t : Ts} (clock : InRange ⟨now, 0⟩)
    (done : edit now state = some t) : InRange t := by
  unfold edit at done
  split at done
  · cases done; exact clock
  · split at done
    · rename_i h; cases done; exact h
    · cases done

theorem receive_in_range {now : Int} (state remote : Ts)
    (clock : InRange ⟨now, 0⟩) : InRange (receive now state remote) :=
  stamp_in_range clock fun _ m => by simpa using (List.mem_filter.mp m).2

-- Before the last millisecond, the limits change nothing.
theorem receive_is_stamp {now : Int} {state remote : Ts}
    (a : InRange state) (b : InRange remote)
    (early : state.wall < greatest ∧ remote.wall < greatest) :
    receive now state remote = stamp now [state, remote] := by
  have fits : ∀ t : Ts, InRange t → t.wall < greatest → InRange (bump t) := by
    intro t h less
    unfold InRange bump at *
    split <;> simp only <;> omega
  unfold receive
  simp [List.filter, fits state a early.1, fits remote b early.2]

-- `now + maxDrift` may stop at the greatest wall time instead of overflowing.
theorem far_ahead_saturates {now : Int} {t : Ts} (inRange : InRange t) :
    t.wall > min (now + maxDrift) greatest ↔ FarAhead now t := by
  unfold InRange at inRange
  simp only [FarAhead]
  omega

end Clock

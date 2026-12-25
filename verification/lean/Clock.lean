-- Hybrid logical clocks, as in identifiers-and-clocks.md: no change waits, and
-- a device leaves out times that are far ahead of its own clock. Walls are
-- signed milliseconds, with the actual 32-bit counter. Walls are unbounded
-- here. A result that no longer fits SQLite needs a separate policy.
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

def value (t : Ts) : Int := t.wall * 4294967296 + t.counter

theorem value_bump (t : Ts) (h : Valid t) :
    Valid (bump t) ∧ value (bump t) = value t + 1 := by
  unfold bump Valid value B at *
  split <;> simp only <;> omega

theorem stamp_bound (r : Run) (i : Nat) (l : List Nat)
    (h : ∀ j ∈ l, j < i ∧ Valid (r.ts j) ∧
      ∃ k, k ≤ j ∧ value (r.ts j) ≤ r.now k * 4294967296 + j) :
    Valid (stamp (r.now i) (l.map r.ts)) ∧ ∃ k, k ≤ i ∧
      value (stamp (r.now i) (l.map r.ts)) ≤ r.now k * 4294967296 + i := by
  induction l with
  | nil =>
    refine ⟨by simp [stamp, Valid], i, Nat.le_refl i, ?_⟩
    simp only [List.map, stamp, value]
    omega
  | cons a rest ih =>
    have tail := ih fun j m => h j (List.mem_cons_of_mem a m)
    obtain ⟨less, valid, k, kLe, bound⟩ := h a List.mem_cons_self
    have next := value_bump _ valid
    simp only [List.map, stamp]
    split
    · exact tail
    · unfold later
      split
      · exact tail
      · exact ⟨next.1, k, by omega, by omega⟩

theorem ts_bound (r : Run) (i : Nat) :
    Valid (r.ts i) ∧
      ∃ k, k ≤ i ∧ value (r.ts i) ≤ r.now k * 4294967296 + i := by
  induction i using Nat.strongRecOn with
  | ind i ih =>
    rw [r.step i]
    exact stamp_bound r i _ fun j m =>
      ⟨r.earlier i j m, ih j (r.earlier i j m)⟩

-- With fewer than 2^32 steps, no time is later than a clock that was read.
theorem wall_was_read (r : Run) {i : Nat} (few : i < B) :
    ∃ k, k ≤ i ∧ (r.ts i).wall ≤ r.now k := by
  obtain ⟨_, k, le, bound⟩ := ts_bound r i
  refine ⟨k, le, ?_⟩
  unfold value at bound
  unfold B at few
  omega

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
    (h : Causes r i j) (few : j < B) : Before (r.ts i) (r.ts j) := by
  induction h with
  | @input i j m =>
    have less := r.earlier j i m
    obtain ⟨k, le, read⟩ := wall_was_read r (i := i) (by omega)
    have := steady k j (by omega)
    rw [r.step j]
    refine stamp_later (List.mem_map_of_mem m) ?_
    simp only [FarAhead]
    omega
  | chain _ b ihA ihB =>
    have := causes_earlier b
    have x := ihA (by omega)
    have y := ihB few
    unfold Before at *
    omega

-- A cut holds each change whose timestamp isn't after its limit.
theorem cut_closed {r : Run} (steady : Steady r) {i j : Nat} {limit : Ts}
    (h : Causes r i j) (few : j < B) (held : ¬ Before limit (r.ts j)) :
    ¬ Before limit (r.ts i) := by
  have := causes_before steady h few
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

end Clock

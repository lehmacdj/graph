import Lean.Data.Json
-- The hybrid logical clock of docs/storage-sync-next/identifiers-and-clocks.md:
-- first its rules, then what they guarantee.
--
-- The comments at the rules are part of the specification, and the exact cases
-- stand only here. Shorten or change one only as you would change the
-- specification. What the chapter marks as (permanent) is permanent here too.
--
-- The program at the end runs the rules on test vectors.
namespace Clock

-- MARK: The rules

-- A timestamp, and the state of a clock. `wall` is in milliseconds since the
-- Unix epoch, signed.
structure Ts where
  wall : Int
  counter : Nat
  deriving DecidableEq, Repr

-- The limits of the chapter's section Integers. `B` is 2^32.
abbrev B : Nat := 4294967296
abbrev least : Int := -9223372036854775808
abbrev greatest : Int := 9223372036854775807

-- A minute. See the chapter's section Drift.
abbrev maxDrift : Int := 60000

def Valid (t : Ts) : Prop := t.counter < B

def InRange (t : Ts) : Prop := least ≤ t.wall ∧ t.wall ≤ greatest

instance (t : Ts) : Decidable (InRange t) := by
  unfold InRange
  infer_instance

def Before (a b : Ts) : Prop :=
  a.wall < b.wall ∨ (a.wall = b.wall ∧ a.counter < b.counter)

instance (a b : Ts) : Decidable (Before a b) := by
  unfold Before
  infer_instance

-- What orders two data versions: the timestamp of the change that set each, the
-- change's id, and the index of the action. An id has 16 bytes. Here it is one
-- number, the first byte highest, since such numbers compare as the bytes do.
structure Version where
  time : Ts
  id : Nat
  index : Nat
  deriving DecidableEq

-- Changes are ordered by `(wall, counter, change id)`, with the ids compared
-- bytewise. Two data versions of one change are ordered by their index. Two
-- changes compare as versions with the index 0.
def Version.Before (a b : Version) : Prop :=
  Clock.Before a.time b.time ∨ a.time = b.time ∧
    (a.id < b.id ∨ a.id = b.id ∧ a.index < b.index)

-- A time is far ahead if it is more than `maxDrift` ahead of `now`, the time
-- that the device's physical clock shows.
abbrev FarAhead (now : Int) (t : Ts) : Prop := t.wall > now + maxDrift

-- One more than a time. If the counter would overflow, it is `(wall + 1, 0)`.
def bump (t : Ts) : Ts :=
  if t.counter + 1 < B then ⟨t.wall, t.counter + 1⟩ else ⟨t.wall + 1, 0⟩

def later (a b : Ts) : Ts := if Before a b then b else a

-- The largest of `(now, 0)` and one more than each of some times, without those
-- that are far ahead.
def stamp (now : Int) : List Ts → Ts
  | [] => ⟨now, 0⟩
  | t :: rest =>
    if FarAhead now t then stamp now rest else later (bump t) (stamp now rest)

-- An edit. The database's state is `(wall, counter)`, and the result is its new
-- state and the timestamp of the edit's change:
-- 1. If the state is far ahead, or `now > wall`, the result is `(now, 0)`.
-- 2. Otherwise it is `(wall, counter + 1)`.
-- 3. If the counter would overflow in 2, it is `(wall + 1, 0)` instead.
-- 4. If the wall time can't grow in 3 either, the edit is refused
--    (`clock-at-its-end`), which is `none` here.
def edit (now : Int) (state : Ts) : Option Ts :=
  if FarAhead now state ∨ now > state.wall then some ⟨now, 0⟩
  else if InRange (bump state) then some (bump state) else none

-- A change arrives with the timestamp `(rw, rc)`, which it keeps. The
-- database's state is `(wall, counter)`, and its new state is the largest of
-- - `(now, 0)`,
-- - `(wall, counter + 1)`, but not if the state is far ahead, and
-- - `(rw, rc + 1)`, but not if the change's timestamp is far ahead.
-- If a counter would overflow, `(wall + 1, 0)` or `(rw + 1, 0)` takes the place
-- of that time, or none if the wall time can't grow either. The limit applies
-- to the times that go in, not to the result. So a timestamp exactly `maxDrift`
-- ahead with a full counter counts, and leaves the state 1 ms further ahead.
def receive (now : Int) (state remote : Ts) : Ts :=
  stamp now ([state, remote].filter fun t => InRange (bump t))

-- MARK: What they guarantee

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

-- The first two rules of `edit`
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

-- The rules of `receive`, without the range of wall times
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
-- arrives, or the state in a database that was copied or went back. The first
-- step of a database starts from `(0, 0)`.
structure Run where
  now : Nat → Int
  inputs : Nat → List Nat
  ts : Nat → Ts
  isFirst : Nat → Bool
  earlier : ∀ i, ∀ j ∈ inputs i, j < i
  step : ∀ i, ts i = stamp (now i)
    ((if isFirst i then [⟨0, 0⟩] else []) ++ (inputs i).map ts)

-- What a step starts from
theorem Run.source (r : Run) {i : Nat} {t : Ts}
    (h : t ∈ (if r.isFirst i then [⟨0, 0⟩] else []) ++ (r.inputs i).map r.ts) :
    t = ⟨0, 0⟩ ∨ ∃ j ∈ r.inputs i, r.ts j = t := by
  rcases List.mem_append.mp h with a | b
  · split at a
    · exact .inl (List.mem_singleton.mp a)
    · cases a
  · exact .inr (List.mem_map.mp b)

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

theorem counter_le (r : Run) (i : Nat) : (r.ts i).counter ≤ i + 1 := by
  induction i using Nat.strongRecOn with
  | ind i ih =>
    rw [r.step i]
    refine stamp_counter fun t m => ?_
    rcases r.source m with rfl | ⟨j, inInputs, rfl⟩
    · simp
    · have less := r.earlier i j inInputs
      have := ih j less
      omega

-- It takes 2^32 - 1 steps to fill one.
theorem few_steps (r : Run) {j : Nat} (few : j + 1 < B) : Room r j := by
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

-- Unless a counter was full, no time is later than a clock that was read, or
-- than the first state.
theorem wall_was_read (r : Run) {i : Nat} (room : Room r i) :
    (r.ts i).wall ≤ 0 ∨ ∃ k, k ≤ i ∧ (r.ts i).wall ≤ r.now k := by
  induction i using Nat.strongRecOn with
  | ind i ih =>
    have source := stamp_wall (now := r.now i)
      (l := (if r.isFirst i then [⟨0, 0⟩] else []) ++ (r.inputs i).map r.ts)
      fun t m => by
        rcases r.source m with rfl | ⟨j, inInputs, rfl⟩
        · decide
        · exact room j (r.earlier i j inInputs)
    rw [← r.step i] at source
    rcases source with here | ⟨t, m, e⟩
    · exact .inr ⟨i, Nat.le_refl i, by omega⟩
    · rcases r.source m with rfl | ⟨j, inInputs, rfl⟩
      · exact .inl (by simp only at e; omega)
      · have less := r.earlier i j inInputs
        rcases ih j less fun a b => room a (by omega) with zero | ⟨k, le, read⟩
        · exact .inl (by omega)
        · exact .inr ⟨k, by omega, by omega⟩

-- No clock shows a time more than `maxDrift` before one that any device's clock
-- showed earlier.
def Steady (r : Run) : Prop :=
  ∀ i j, i ≤ j → r.now i ≤ r.now j + maxDrift

-- The first state isn't far ahead for any clock, as none shows a time before
-- 1970.
def After1970 (r : Run) : Prop := ∀ i, 0 ≤ r.now i + maxDrift

inductive Causes (r : Run) : Nat → Nat → Prop
  | input {i j : Nat} : i ∈ r.inputs j → Causes r i j
  | chain {i j k : Nat} : Causes r i j → Causes r j k → Causes r i k

theorem causes_earlier {r : Run} {i j : Nat} (h : Causes r i j) : i < j := by
  induction h with
  | input m => exact r.earlier _ _ m
  | chain _ _ a b => omega

-- With `Steady`, `Room` and `After1970`, a change that could have seen another
-- has a larger timestamp. By `edit_is_stamp` and `receive_is_stamp`, that holds
-- for the two steps, except in the last millisecond of the range.
theorem causes_before {r : Run} (steady : Steady r) (after : After1970 r)
    {i j : Nat} (h : Causes r i j) (room : Room r j) :
    Before (r.ts i) (r.ts j) := by
  induction h with
  | @input i j m =>
    have less := r.earlier j i m
    have near : ¬ FarAhead (r.now j) (r.ts i) := by
      have := after j
      rcases wall_was_read r (i := i) fun a b => room a (by omega) with
        zero | ⟨k, le, read⟩
      · simp only [FarAhead]; omega
      · have := steady k j (by omega)
        simp only [FarAhead]; omega
    rw [r.step j]
    exact stamp_later (List.mem_append_right _ (List.mem_map_of_mem m)) near
  | chain _ b ihA ihB =>
    have := causes_earlier b
    have x := ihA fun a less => room a (by omega)
    have y := ihB room
    unfold Before at *
    omega

-- `Steady` holds if every device's clock is always within half of `maxDrift` of
-- the real time.
theorem half_is_enough (r : Run) (time : Nat → Int)
    (onward : ∀ i j, i ≤ j → time i ≤ time j)
    (close : ∀ i, time i - maxDrift / 2 ≤ r.now i ∧
      r.now i ≤ time i + maxDrift / 2) :
    Steady r := by
  intro i j le
  have a := onward i j le
  have b := close i
  have c := close j
  simp only [maxDrift] at *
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

-- Without `After1970`, an effect can come first, too. A's clock shows a second
-- before 1970. It writes its first change, and B, a minute behind, answers.
theorem before_1970_fails :
    Before (stamp (-61000) [⟨0, 0⟩, stamp (-1000) [⟨0, 0⟩]])
      (stamp (-1000) [⟨0, 0⟩]) := by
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

-- The millisecond is needed: the last rule of `receive`.
theorem past_the_limit :
    stamp 0 [⟨maxDrift, B - 1⟩] = ⟨maxDrift + 1, 0⟩ := by
  decide

-- After a wrong clock is corrected, a timestamp can occur twice.
theorem time_can_repeat :
    stamp 0 [stamp (maxDrift + 1) [stamp 0 []]] = stamp 0 [] := by
  decide

-- The order is total.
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

-- Unless it is refused, an edit is a step.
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

-- An edit is refused only in the very last state, and only if the clock isn't
-- more than `maxDrift` before it.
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

-- What the two steps leave always fits the range.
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

-- MARK: The program

open Lean (Json fromJson? toJson)

def run (input : String) : Except String Json := do
  let ts (j : Json) (key : String) : Except String Ts := do
    let (wall, counter) ← j.getObjValAs? (Int × Nat) key
    pure ⟨wall, counter⟩
  let results ← (← (← Json.parse input).getArr?).mapM fun j => do
    let now ← j.getObjValAs? Int "now"
    let state ← ts j "state"
    let result ← match ← j.getObjValAs? String "event" with
      | "local" => pure (edit now state)
      | "receive" => pure (some (receive now state (← ts j "remote")))
      | event => throw s!"unknown event {event}"
    pure (match result with
      | some t => toJson (t.wall, t.counter)
      | none => "refused")
  pure (Json.arr results)

end Clock

def main : IO Unit := do
  let input ← (← IO.getStdin).readToEnd
  IO.println (← IO.ofExcept (Clock.run input)).compress

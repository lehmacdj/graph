-- Hybrid logical clocks, as in identifiers-and-clocks.md. Work in
-- milliseconds, with the actual 32-bit counter. Wall time is unbounded
-- here. A result that no longer fits SQLite needs a separate policy.
namespace Clock

structure Ts where
  wall : Nat
  counter : Nat
  deriving DecidableEq, Repr

def B : Nat := 2 ^ 32
def Valid (t : Ts) : Prop := t.counter < B

def Before (a b : Ts) : Prop :=
  a.wall < b.wall ∨ (a.wall = b.wall ∧ a.counter < b.counter)

instance (a b : Ts) : Decidable (Before a b) := by
  unfold Before
  infer_instance

def bump (t : Ts) : Ts :=
  if t.counter + 1 < B then ⟨t.wall, t.counter + 1⟩ else ⟨t.wall + 1, 0⟩

def later (a b : Ts) : Ts := if Before a b then b else a

def tick (now : Nat) (t : Ts) : Ts :=
  if now > t.wall then ⟨now, 0⟩ else bump t

-- Only called for an admitted timestamp. Invalid operations don't move
-- the clock. An operation waiting for drift has no receive step yet.
def receive (now : Nat) (t r : Ts) : Ts :=
  later ⟨now, 0⟩ (later (bump t) (bump r))

theorem trans {a b c : Ts} (h : Before a b) (k : Before b c) :
    Before a c := by
  unfold Before at *
  omega

theorem before_bump (t : Ts) : Before t (bump t) := by
  unfold bump
  split <;> simp [Before]

theorem bump_valid (t : Ts) : Valid (bump t) := by
  unfold bump
  split <;> simp_all [Valid, B]

theorem tick_step (now : Nat) (t : Ts) :
    Before t (tick now t) ∧ Valid (tick now t) := by
  unfold tick
  split
  · simp only [Before, Valid]
    have : 0 < B := by decide
    omega
  · exact ⟨before_bump t, bump_valid t⟩

theorem later_valid {a b : Ts} (ha : Valid a) (hb : Valid b) :
    Valid (later a b) := by
  unfold later
  split <;> assumption

theorem before_later {x a b : Ts} (h : Before x a ∨ Before x b) :
    Before x (later a b) := by
  unfold later
  split <;> unfold Before at * <;> omega

theorem receive_step (now : Nat) (t r : Ts) :
    Before t (receive now t r) ∧ Before r (receive now t r) ∧
      Valid (receive now t r) := by
  exact ⟨before_later (.inr (before_later (.inl (before_bump t)))),
    before_later (.inr (before_later (.inr (before_bump r)))),
    later_valid (by simp [Valid, B])
      (later_valid (bump_valid t) (bump_valid r))⟩

-- Steps connect clock states. The observed input can be the change
-- itself or any valid covered timestamp at most the snapshot maximum.
-- This assumes an accurate maximum and a durable, uninterrupted clock
-- history. Nothing requires the physical clock to be monotone.
inductive Causes : Ts → Ts → Prop
  | localStep (now : Nat) (t : Ts) : Causes t (tick now t)
  | prior (now : Nat) (t r : Ts) : Causes t (receive now t r)
  | observed (now : Nat) (t r a : Ts) (seen : a = r ∨ Before a r) :
      Causes a (receive now t r)
  | chain {a b c : Ts} : Causes a b → Causes b c → Causes a c

theorem causes_before {a b : Ts} (h : Causes a b) : Before a b := by
  induction h with
  | localStep now t => exact (tick_step now t).1
  | prior now t r => exact (receive_step now t r).1
  | observed now t r a seen =>
    have step := (receive_step now t r).2.1
    rcases seen with rfl | earlier
    · exact step
    · exact trans earlier step
  | chain _ _ ab bc => exact trans ab bc

-- Natural numbers stand for devices in byte order. A causal predecessor
-- has a strictly smaller pair, so its device never breaks a tie.
def InCut (a : Ts) (da : Nat) (limit : Ts) (dLimit : Nat) : Prop :=
  Before a limit ∨ (a = limit ∧ da ≤ dLimit)

theorem cut_closed {a b limit : Ts} {da db dLimit : Nat}
    (h : Causes a b) (included : InCut b db limit dLimit) :
    InCut a da limit dLimit := by
  have ab := causes_before h
  left
  rcases included with earlier | ⟨rfl, _⟩
  · exact trans ab earlier
  · exact ab

theorem later_wall (a b : Ts) : (later a b).wall = max a.wall b.wall := by
  unfold later
  split <;> unfold Before at * <;> omega

-- Only the remote wall is tested for admission. The successor of either
-- input can carry, so a prior clock within the bound is not inductive.
theorem receive_wall_drift {t r : Ts} {now d : Nat}
    (ht : t.wall ≤ now + d) (hr : r.wall ≤ now + d) :
    (receive now t r).wall ≤ now + d + 1 := by
  rw [receive, later_wall, later_wall]
  unfold bump
  split <;> split <;> simp only <;> omega

theorem exceeds_iff {t r : Ts} {now d : Nat}
    (vt : Valid t) (vr : Valid r)
    (ht : t.wall ≤ now + d) (hr : r.wall ≤ now + d) :
    now + d < (receive now t r).wall ↔
      (t.wall = now + d ∧ t.counter + 1 = B) ∨
      (r.wall = now + d ∧ r.counter + 1 = B) := by
  rw [receive, later_wall, later_wall]
  unfold Valid at vt vr
  unfold bump
  split <;> split <;> simp only <;> omega

theorem receive_drift_tight (now : Nat) :
    receive now ⟨0, 0⟩ ⟨now + 60000, B - 1⟩ = ⟨now + 60001, 0⟩ := by
  simp [receive, later, Before, bump, B] <;> omega

-- A strict wall cap and a pair later than the observation cannot
-- coexist at the maximum counter. The device tiebreak isn't enough
-- when the receiving device sorts before the observer's source.
theorem no_capped_successor {w : Nat} {s : Ts} (hs : Valid s)
    (laterThan : Before ⟨w, B - 1⟩ s) : w < s.wall := by
  unfold Valid at hs
  simp only [Before] at laterThan
  omega

-- Candidate only. With unchanged input clocks these are the earliest
-- physical times at which a strict limit on the result would allow a
-- step. A receive-only guard misses a carry on the following local edit.
theorem receive_when (now d : Nat) (t r : Ts) :
    (receive now t r).wall ≤ now + d ↔
      max (bump t).wall (bump r).wall - d ≤ now := by
  simp only [receive, later_wall]
  omega

theorem tick_when (now d : Nat) (t : Ts) :
    (tick now t).wall ≤ now + d ↔ (bump t).wall - d ≤ now := by
  unfold tick bump
  split <;> split <;> simp only <;> omega

theorem carry_on_next_edit (now : Nat) :
    let t := receive now ⟨0, 0⟩ ⟨now + 60000, B - 2⟩
    t.wall = now + 60000 ∧ (tick now t).wall = now + 60001 := by
  simp [receive, later, Before, tick, bump, B,
    show ¬now + 60000 < now by omega]

end Clock

-- Silence cannot decide whether to re-publish an inherited add.
--
-- A copy inherits an add whose original segment it cannot see. At
-- each step it observes only whether that segment is visible. A
-- deterministic policy maps the observations so far to "publish the
-- add under a fresh tag now". Publication is permanent.
--
-- If the policy eventually publishes while the original stays absent
-- forever, the original can return one step later. The copy saw the
-- same observations up to its decision, so both tags get published.
--
-- Limitations. This is a restricted result, not a blanket
-- impossibility claim. The copy cannot fence the original
-- irrevocably, cannot recover by publishing under the original tag,
-- and has no out-of-band signal. Its only input is visible or absent.
-- A protocol with any of those escapes this model.
namespace Silence

-- `env i` is true when the original segment is visible at step `i`.
abbrev Env := Nat → Bool

-- Observations at steps 0 through `n`.
def hist (env : Env) (n : Nat) : List Bool :=
  (List.range (n + 1)).map env

-- Decision on a finite observation history: publish fresh now?
abbrev Policy := List Bool → Bool

def freshPublished (p : Policy) (env : Env) (n : Nat) : Prop :=
  ∃ k, k ≤ n ∧ p (hist env k) = true

def absent : Env := fun _ => false

-- Absent before step `t`, then published forever.
def lateReturn (t : Nat) : Env := fun i => decide (t ≤ i)

-- In these runs the segment is visible exactly when it is published.
def originalPublished (env : Env) (n : Nat) : Prop := env n = true

def bothPublished (p : Policy) (env : Env) (n : Nat) : Prop :=
  freshPublished p env n ∧ originalPublished env n

instance (p : Policy) (env : Env) (n : Nat) :
    Decidable (bothPublished p env n) := by
  unfold bothPublished freshPublished originalPublished; infer_instance

def Live (p : Policy) : Prop := ∃ n, p (hist absent n) = true

def SafeOnLateReturns (p : Policy) : Prop :=
  ∀ t n, ¬bothPublished p (lateReturn t) n

theorem hist_lateReturn (n : Nat) :
    hist (lateReturn (n + 1)) n = hist absent n := by
  unfold hist
  apply List.map_congr_left
  intro i hi
  simp only [List.mem_range] at hi
  simp [lateReturn, absent]
  omega

-- The late-return run that defeats a decision at step `n`.
theorem late_return_publishes_both (p : Policy) (n : Nat)
    (h : p (hist absent n) = true) :
    hist (lateReturn (n + 1)) n = hist absent n ∧
      bothPublished p (lateReturn (n + 1)) (n + 1) := by
  refine ⟨hist_lateReturn n, ⟨n, by omega, ?_⟩, ?_⟩
  · rw [hist_lateReturn, h]
  · simp [originalPublished, lateReturn]

theorem no_live_and_safe (p : Policy) :
    ¬(Live p ∧ SafeOnLateReturns p) := by
  rintro ⟨⟨n, h⟩, safe⟩
  exact safe (n + 1) (n + 1) (late_return_publishes_both p n h).2

-- Why two tags matter. An edge is visible while some added tag is
-- not killed. A remove kills exactly the tags its author saw.
inductive Tag where
  | original
  | fresh
  deriving DecidableEq

def visible (adds kills : List Tag) : Prop :=
  ∃ t ∈ adds, t ∉ kills

instance (adds kills : List Tag) : Decidable (visible adds kills) := by
  unfold visible; infer_instance

-- One tag: removing it works.
example : ¬visible [.original] [.original] := by decide

-- Both tags: removing either one leaves the other. Every reader
-- applies the same rule correctly; the edge comes back anyway.
theorem remove_one_leaves_other :
    visible [.original, .fresh] [.original] ∧
      visible [.original, .fresh] [.fresh] := by
  decide

-- Examples.

-- Wait for three silent steps, then publish.
def timeout : Policy := fun h => decide (3 ≤ h.length) && h.all (· == false)

example : Live timeout := ⟨2, by decide⟩
example : timeout (hist absent 1) = false := by decide
-- The original returns at step 3, after the decision at step 2.
example : bothPublished timeout (lateReturn 3) 3 := by decide
-- A return before the deadline is safe for this run.
example : ¬bothPublished timeout (lateReturn 2) 5 := by decide

-- Never publishing is safe on every late return but not live.
def hold : Policy := fun _ => false

example : SafeOnLateReturns hold := by
  rintro t n ⟨⟨k, _, h⟩, _⟩
  cases h

example : ¬Live hold := by
  rintro ⟨n, h⟩
  cases h

end Silence

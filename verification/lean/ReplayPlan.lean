-- Candidate step 2 of offline local replay for other synced writers.
--
-- Scope, abstraction, and limits.
-- * Models only step 2 of a candidate local log rebuild for other synced
--   writers indexed by `Fin w` with stable identities and no key changes.
--   Own unannounced writes and headless local graphs are outside scope.
-- * Each `(d, s)` with positive `s` has candidate input state `gap`,
--   `upgradeWait`, `clockWait`, or `ready`. Step 2 normally skips drift
--   checks for covered rows, so `clockWait` models rows where drift
--   checking applies, such as waiting replacements or rows past target.
--   Known invalid rows count as `ready` because they advance as empty.
-- * Replay interleaves writers arbitrarily in per-writer seq order under
--   the candidate cap `min (head d) (target d)`, never exceeding `head`.
-- * Interruption clears the tables and resets the working vector to zero
--   while keeping `target`. The no-duplicate guarantee covers the final
--   completed pass even if an earlier interrupted pass already applied rows.
-- * `Compatible` relates only the initial preflight context to the final
--   resumed context. No completion guarantee holds under a rollback or
--   downgrade on restart.
-- * Decisive assumptions are a fixed successful preflight before clearing,
--   atomic per-seq steps, and a trustworthy pre-rebuild target vector.
-- * Materialized facts, CBOR decoding, chunk rows, snapshot choice,
--   post-replay retries of deferred rows, and log or vector corruption
--   are outside scope.
namespace ReplayPlan

inductive RowState where
  | gap | upgradeWait | clockWait | ready
  deriving DecidableEq

abbrev Vec (w : Nat) := Fin w → Nat
def zero {w : Nat} : Vec w := fun _ => 0
def set {w : Nat} (v : Vec w) (d : Fin w) (n : Nat) : Vec w :=
  fun i => if i = d then n else v i

def vecSum : {w : Nat} → Vec w → Nat
  | 0, _ => 0
  | _ + 1, v => v 0 + vecSum (fun i => v i.succ)

theorem vecSum_zero {w : Nat} : vecSum (zero (w := w)) = 0 := by
  induction w with
  | zero => rfl
  | succ w ih => change 0 + vecSum (zero (w := w)) = 0; rw [ih]

theorem vecSum_set_succ {w : Nat} (v : Vec w) (d : Fin w) :
    vecSum (set v d (v d + 1)) = vecSum v + 1 := by
  induction w with
  | zero => exact d.elim0
  | succ w ih =>
    refine Fin.cases ?_ (fun d' => ?_) d
    · have ht : (fun i : Fin w => set v 0 (v 0 + 1) i.succ) =
          (fun i : Fin w => v i.succ) := by funext i; simp [set, Fin.ext_iff]
      dsimp only [vecSum]; rw [ht]; simp only [set, ↓reduceIte]; omega
    · have h0 : set v d'.succ (v d'.succ + 1) 0 = v 0 := by
        simp [set, Fin.ext_iff]
      have ht : (fun i : Fin w => set v d'.succ (v d'.succ + 1) i.succ) =
          set (fun i : Fin w => v i.succ) d' (v d'.succ + 1) := by
        funext i; simp [set, Fin.ext_iff]
      dsimp only [vecSum]; rw [h0, ht, ih (fun i => v i.succ) d']; omega

theorem vecSum_le {w : Nat} {u v : Vec w} (h : ∀ d, u d ≤ v d) :
    vecSum u ≤ vecSum v := by
  induction w with
  | zero => exact Nat.le_refl 0
  | succ _ ih =>
    have := h 0; have := ih (fun i => h i.succ); dsimp only [vecSum]; omega

theorem vecSum_lt {w : Nat} {u v : Vec w} (hle : ∀ d, u d ≤ v d)
    {d : Fin w} (hlt : u d < v d) : vecSum u < vecSum v := by
  induction w with
  | zero => exact d.elim0
  | succ w ih =>
    refine Fin.cases (fun hlt => ?_) (fun d' hlt => ?_) d hlt
    · have := vecSum_le (fun i : Fin w => hle i.succ)
      dsimp only [vecSum]; omega
    · have := hle 0; have := ih (fun i => hle i.succ) hlt
      dsimp only [vecSum]; omega

structure Env (w : Nat) where
  head : Vec w
  state : Fin w → Nat → RowState

def cap {w : Nat} (env : Env w) (target : Vec w) : Vec w :=
  fun d => min (env.head d) (target d)

def Preflight {w : Nat} (env : Env w) (target : Vec w) : Prop :=
  ∀ d, target d ≤ env.head d ∧
    ∀ s, 1 ≤ s → s ≤ target d → env.state d s = .ready

theorem preflight_le {w : Nat} {env : Env w} {u v : Vec w}
    (hpre : Preflight env v) (hle : ∀ d, u d ≤ v d) : Preflight env u :=
  fun d => ⟨Nat.le_trans (hle d) (hpre d).1,
    fun s h1 h2 => (hpre d).2 s h1 (Nat.le_trans h2 (hle d))⟩

-- Applied operations are recorded in execution order in `ops`.
inductive Trace {w : Nat} (env : Env w) (bound : Vec w) :
    Vec w → Vec w → List (Fin w × Nat) → Prop
  | nil (v : Vec w) : Trace env bound v v []
  | step {v₀ v : Vec w} {ops : List (Fin w × Nat)} (d : Fin w) :
      v₀ d < bound d → env.state d (v₀ d + 1) = .ready →
      Trace env bound (set v₀ d (v₀ d + 1)) v ops →
      Trace env bound v₀ v ((d, v₀ d + 1) :: ops)

def Terminal {w : Nat} (env : Env w) (bound v : Vec w) : Prop :=
  ∀ d, ¬ (v d < bound d ∧ env.state d (v d + 1) = .ready)

section
variable {w : Nat} {env : Env w} {bound v₀ v target : Vec w}
  {ops : List (Fin w × Nat)}

theorem trace_le (tr : Trace env bound v₀ v ops) : ∀ d, v₀ d ≤ v d := by
  induction tr with
  | nil _ => exact fun _ => Nat.le_refl _
  | @step u _ _ d _ _ _ ih =>
    intro i; have := ih i; by_cases h : i = d
    · subst h; simp only [set, ↓reduceIte] at this; omega
    · simp only [set, h, ↓reduceIte] at this; exact this

theorem trace_le_bound (tr : Trace env bound v₀ v ops)
    (h0 : ∀ d, v₀ d ≤ bound d) : ∀ d, v d ≤ bound d := by
  induction tr with
  | nil _ => exact h0
  | @step u _ _ d hlt _ _ ih =>
    apply ih; intro i; by_cases h : i = d
    · subst h; simp only [set, ↓reduceIte]; omega
    · simp only [set, h, ↓reduceIte]; exact h0 i

theorem trace_length (tr : Trace env bound v₀ v ops) :
    ops.length + vecSum v₀ = vecSum v := by
  induction tr with
  | nil _ => simp
  | @step u _ _ d _ _ _ ih =>
    simp only [List.length_cons, vecSum_set_succ] at ih ⊢; omega

theorem trace_mem_iff (tr : Trace env bound v₀ v ops) :
    ∀ d s, (d, s) ∈ ops ↔ v₀ d < s ∧ s ≤ v d := by
  induction tr with
  | nil _ => intro d s; simp
  | @step u _ _ d _ _ tr' ih =>
    intro i s; have hle := trace_le tr' d
    simp only [set, ↓reduceIte] at hle
    simp only [List.mem_cons, Prod.mk.injEq, ih]
    by_cases hi : i = d
    · subst hi; simp only [set, ↓reduceIte, true_and]; omega
    · simp only [set, hi, ↓reduceIte, false_and, false_or]

theorem trace_nodup (tr : Trace env bound v₀ v ops) : ops.Nodup := by
  induction tr with
  | nil _ => exact List.nodup_nil
  | @step u _ _ d _ _ tr' ih =>
    refine List.nodup_cons.2 ⟨fun hm => ?_, ih⟩
    have := (trace_mem_iff tr' d (u d + 1)).1 hm
    simp only [set, ↓reduceIte] at this; omega

theorem trace_mono {b₁ b₂ : Vec w} (hle : ∀ d, b₁ d ≤ b₂ d)
    (tr : Trace env b₁ v₀ v ops) : Trace env b₂ v₀ v ops := by
  induction tr with
  | nil u => exact .nil u
  | step d hlt hr _ ih => exact .step d (Nat.lt_of_lt_of_le hlt (hle d)) hr ih

-- No replay step applies above the permanent head or target, and every run
-- from zero finishes in at most `vecSum target` steps.
theorem step_bound (tr : Trace env (cap env target) zero v ops) :
    (∀ d, v d ≤ env.head d ∧ v d ≤ target d) ∧ ops.length ≤ vecSum target := by
  have hle : ∀ d, v d ≤ env.head d ∧ v d ≤ target d := fun d => by
    have := trace_le_bound tr (fun _ => Nat.zero_le _) d
    simp only [cap] at this
    exact ⟨Nat.le_trans this (Nat.min_le_left _ _),
      Nat.le_trans this (Nat.min_le_right _ _)⟩
  have hlen := trace_length tr; rw [vecSum_zero] at hlen
  have := vecSum_le (fun d => (hle d).2); exact ⟨hle, by omega⟩

-- Under successful preflight, every terminal interleaving reaches `target`
-- in exact step count with the exact deduplicated operation set.
theorem terminal_reaches_target (hpre : Preflight env target)
    (tr : Trace env (cap env target) zero v ops)
    (hterm : Terminal env (cap env target) v) :
    v = target ∧ ops.length = vecSum target ∧ ops.Nodup ∧
      ∀ d s, (d, s) ∈ ops ↔ 1 ≤ s ∧ s ≤ target d := by
  have hle := (step_bound tr).1
  have heq : v = target := by
    funext d; apply Nat.le_antisymm (hle d).2
    apply Classical.byContradiction; intro hnot
    have hlt : v d < target d := by omega
    have hcap : v d < cap env target d := by
      have := (hpre d).1; simp only [cap]; omega
    exact hterm d ⟨hcap, (hpre d).2 (v d + 1) (by omega) hlt⟩
  have hlen := trace_length tr; rw [vecSum_zero, heq] at hlen
  refine ⟨heq, by omega, trace_nodup tr, fun d s => ?_⟩
  rw [trace_mem_iff tr, heq]; simp only [zero]; omega

-- Finite achievability. From any partial vector at or below `target`,
-- replay can reach `target` in exact remaining steps.
theorem achievable (hpre : Preflight env target) (v₀ : Vec w)
    (h0 : ∀ d, v₀ d ≤ target d) :
    ∃ ops, Trace env (cap env target) v₀ target ops ∧
      Terminal env (cap env target) target ∧
      ops.length = vecSum target - vecSum v₀ := by
  by_cases h : ∃ d, v₀ d < target d
  · obtain ⟨d, hlt⟩ := h
    have hcap : v₀ d < cap env target d := by
      have := (hpre d).1; simp only [cap]; omega
    have hu : ∀ i, set v₀ d (v₀ d + 1) i ≤ target i := fun i => by
      by_cases hi : i = d
      · subst hi; simp only [set, ↓reduceIte]; omega
      · simp only [set, hi, ↓reduceIte]; exact h0 i
    obtain ⟨ops, tr, hterm, hlen⟩ := achievable hpre (set v₀ d (v₀ d + 1)) hu
    have := vecSum_lt h0 hlt; have := vecSum_set_succ v₀ d
    exact ⟨(d, v₀ d + 1) :: ops,
      .step d hcap ((hpre d).2 (v₀ d + 1) (by omega) hlt) tr,
      hterm, by simp; omega⟩
  · have heq : v₀ = target := funext fun d => by
      have := h0 d; have : ¬ v₀ d < target d := fun lt => h ⟨d, lt⟩; omega
    subst heq
    exact ⟨[], .nil _, fun d ⟨hlt, _⟩ => by simp only [cap] at hlt; omega,
      by simp⟩
termination_by vecSum target - vecSum v₀
decreasing_by
  have := vecSum_lt h0 hlt; have := vecSum_set_succ v₀ d; omega

end

-- Durable resumption with zero or more crash-restarts from zero using the
-- saved target vector. Intermediate attempts may run under other contexts.
inductive Resumed {w : Nat} (target : Vec w) :
    Env w → Vec w → List (Fin w × Nat) → Prop
  | fresh {env v ops} :
      Trace env (cap env target) zero v ops → Resumed target env v ops
  | restart {env₁ env₂ v₁ v₂ ops₁ ops₂} :
      Resumed target env₁ v₁ ops₁ →
      Trace env₂ (cap env₂ target) zero v₂ ops₂ → Resumed target env₂ v₂ ops₂

-- Relates only initial preflight context `env₀` to final context `env₁`.
-- Permits higher heads and changes above target, giving no guarantee if
-- `env₁` rolls back a head or downgrades a row inside target.
def Compatible {w : Nat} (env₀ env₁ : Env w) (target : Vec w) : Prop :=
  ∀ d, env₀.head d ≤ env₁.head d ∧
    ∀ s, 1 ≤ s → s ≤ target d →
      env₀.state d s = .ready → env₁.state d s = .ready

theorem resumed_reaches_target {w : Nat} {env₀ env₁ : Env w} {target v : Vec w}
    {ops : List (Fin w × Nat)} (hpre : Preflight env₀ target)
    (hcomp : Compatible env₀ env₁ target) (res : Resumed target env₁ v ops)
    (hterm : Terminal env₁ (cap env₁ target) v) :
    v = target ∧ ops.length = vecSum target ∧ ops.Nodup ∧
      ∀ d s, (d, s) ∈ ops ↔ 1 ≤ s ∧ s ≤ target d := by
  have hpre₁ : Preflight env₁ target := fun d =>
    ⟨Nat.le_trans (hpre d).1 (hcomp d).1,
      fun s h1 h2 => (hcomp d).2 s h1 h2 ((hpre d).2 s h1 h2)⟩
  have tr : Trace env₁ (cap env₁ target) zero v ops := by
    cases res with | fresh t => exact t | restart _ t => exact t
  exact terminal_reaches_target hpre₁ tr hterm

-- Negative control. Reconstructing `target` from `(env, v)` alone fails
-- whenever `v` is strictly below a preflighted target.
def ConsistentTarget {w : Nat} (env : Env w) (v target : Vec w) : Prop :=
  Preflight env target ∧ ∃ ops, Trace env (cap env target) zero v ops

theorem consistent_of_le {w : Nat} {env : Env w} {v target : Vec w}
    (hpre : Preflight env target) (hle : ∀ d, v d ≤ target d) :
    ConsistentTarget env v target := by
  obtain ⟨ops, tr, _, _⟩ :=
    achievable (preflight_le hpre hle) zero (fun _ => Nat.zero_le _)
  exact ⟨hpre, ops, trace_mono (fun d => by
    simp only [cap]; have := hle d; omega) tr⟩

theorem no_reconstruct_from_partial {w : Nat} {env : Env w} {v target : Vec w}
    (hpre : Preflight env target) (hle : ∀ d, v d ≤ target d)
    (hpartial : ∃ d, v d < target d) (reconstruct : Env w → Vec w → Vec w) :
    ∃ t, ConsistentTarget env v t ∧ reconstruct env v ≠ t := by
  obtain ⟨d, hlt⟩ := hpartial
  have c1 := consistent_of_le (preflight_le hpre hle) (fun _ => Nat.le_refl _)
  have c2 := consistent_of_le hpre hle
  by_cases h : reconstruct env v = v
  · exact ⟨target, c2, fun eq => by have := congrFun (h.symm.trans eq) d; omega⟩
  · exact ⟨v, c1, h⟩

-- Concrete 2-writer non-vacuity and separating overlap/wait restart cases.
-- Writer 0 has head 3 with seq 1 ready, seq 2 gap, seq 3 ready.
-- Writer 1 has head 4 with seqs 1 and 2 ready, seq 3 clockWait, seq 4 upgrade.
def d1 : Fin 2 := ⟨1, by decide⟩
def vec2 (a b : Nat) : Vec 2 := fun d => if d.val = 0 then a else b

def twoWriterEnv : Env 2 where
  head := vec2 3 4
  state d s := match d.val, s with
    | 0, 1 | 0, 3 | 1, 1 | 1, 2 => .ready
    | 1, 3 => .clockWait
    | 1, 4 => .upgradeWait
    | _, _ => .gap

def twoWriterAfterWait : Env 2 where
  head := twoWriterEnv.head
  state d s := if d.val = 1 ∧ s = 3 then .ready else twoWriterEnv.state d s

theorem twoWriter_preflight : Preflight twoWriterEnv (vec2 1 2) := by
  rintro ⟨_ | _ | _, hi⟩
  · exact ⟨by simp [twoWriterEnv, vec2], fun s h1 h2 => by
      match s with | 0 => omega | 1 => rfl | _ + 2 => simp [vec2] at h2⟩
  · exact ⟨by simp [twoWriterEnv, vec2], fun s h1 h2 => by
      match s with | 0 => omega | 1 | 2 => rfl | _ + 3 => simp [vec2] at h2⟩
  · omega

-- Non-vacuity witness exercising `Compatible` and `resumed_reaches_target`.
-- Pass 1 applies `(1, 1)` to reach `(0, 1)` and crashes. Pass 2 restarts
-- under `twoWriterAfterWait`, where `(1, 3)` leaves `clockWait`, yet still
-- finishes at `(1, 2)` with deduplicated length 3, while uncapped replay
-- through `head` reaches `(1, 3)`.
theorem twoWriter_compatible_restart_and_wait_separation :
    (∃ ops, Resumed (vec2 1 2) twoWriterAfterWait (vec2 1 2) ops ∧
        Terminal twoWriterAfterWait
          (cap twoWriterAfterWait (vec2 1 2)) (vec2 1 2) ∧
        ops.length = 3 ∧ ops.Nodup) ∧
      (∃ ops, Trace twoWriterAfterWait twoWriterAfterWait.head
          zero (vec2 1 3) ops ∧
        Terminal twoWriterAfterWait twoWriterAfterWait.head (vec2 1 3)) := by
  have h1 : set zero d1 (zero d1 + 1) = vec2 0 1 := by
    funext d; match d with
    | ⟨0, _⟩ => simp [set, zero, vec2, d1, Fin.ext_iff]
    | ⟨1, _⟩ => simp [set, zero, vec2, d1]
  have trPre : Trace twoWriterEnv
      (cap twoWriterEnv (vec2 1 2)) zero (vec2 0 1) [(d1, 1)] :=
    .step d1 (by decide) rfl (h1 ▸ .nil _)
  have hcomp : Compatible twoWriterEnv twoWriterAfterWait (vec2 1 2) :=
    fun _ => ⟨Nat.le_refl _, fun _ _ _ hr => by
      simp only [twoWriterAfterWait]; split <;> first | rfl | exact hr⟩
  have hpre2 : Preflight twoWriterAfterWait (vec2 1 2) := fun d =>
    ⟨Nat.le_trans (twoWriter_preflight d).1 (hcomp d).1,
      fun s h1 h2 => (hcomp d).2 s h1 h2 ((twoWriter_preflight d).2 s h1 h2)⟩
  obtain ⟨ops, trPost, hterm, _⟩ :=
    achievable hpre2 zero (fun _ => Nat.zero_le _)
  have res : Resumed (vec2 1 2) twoWriterAfterWait (vec2 1 2) ops :=
    .restart (.fresh trPre) trPost
  have ⟨_, hlen, hnd, _⟩ :=
    resumed_reaches_target twoWriter_preflight hcomp res hterm
  refine ⟨⟨ops, res, hterm, by simpa [vecSum, vec2] using hlen, hnd⟩, ?_⟩
  have hpre3 : Preflight twoWriterAfterWait (vec2 1 3) := by
    rintro ⟨_ | _ | _, hi⟩
    · exact hpre2 ⟨0, hi⟩
    · refine ⟨by simp [twoWriterAfterWait, twoWriterEnv, vec2],
        fun s h1 h2 => ?_⟩
      by_cases hs : s = 3
      · subst hs; rfl
      · exact (hpre2 ⟨1, hi⟩).2 s h1 (by simp [vec2] at h2 ⊢; omega)
    · omega
  obtain ⟨ops3, tr3, _, _⟩ := achievable hpre3 zero (fun _ => Nat.zero_le _)
  refine ⟨ops3, trace_mono (fun _ => Nat.min_le_left _ _) tr3, ?_⟩
  rintro ⟨_ | _ | _, hi⟩ ⟨_, hr⟩
  · simp [twoWriterAfterWait, twoWriterEnv, vec2] at hr
  · simp [twoWriterAfterWait, twoWriterEnv, vec2] at hr
  · omega

-- Overlap negative control. At partial (0, 1), targets (0, 1), (1, 1) with
-- retained overlap row (1, 2), and (1, 2) are all consistent.
theorem twoWriter_no_reconstruct (reconstruct : Env 2 → Vec 2 → Vec 2) :
    ConsistentTarget twoWriterEnv (vec2 0 1) (vec2 1 1) ∧
      ∃ t, ConsistentTarget twoWriterEnv (vec2 0 1) t ∧
        reconstruct twoWriterEnv (vec2 0 1) ≠ t := by
  have hle11 : ∀ d, vec2 1 1 d ≤ vec2 1 2 d := by
    intro d; simp only [vec2]; split <;> omega
  refine ⟨consistent_of_le (preflight_le twoWriter_preflight hle11)
      (fun d => by simp only [vec2]; split <;> omega), ?_⟩
  exact no_reconstruct_from_partial twoWriter_preflight
    (fun d => by simp only [vec2]; split <;> omega)
    ⟨⟨0, by decide⟩, by decide⟩ reconstruct

end ReplayPlan

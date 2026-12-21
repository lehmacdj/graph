-- What evidence could tell a restore which head to publish?
-- A view projection can forget provenance even when all the bytes
-- that overlap agree. This is about existence, not computability.
namespace Origin

variable {History View : Type}

-- For each history, through "needed" the operation must reach readers.
-- Past "limit" at least one operation must stay unannounced. The
-- interval is inclusive. These are requirements, not wire fields.
structure Bounds where
  needed : Nat
  limit : Nat

def Fits (b : Bounds) (head : Nat) := b.needed ≤ head ∧ head ≤ b.limit

def Works (observe : History → View) (goal : History → Bounds)
    (choose : View → Nat) :=
  ∀ x, Fits (goal x) (choose (observe x))

private theorem least {P : Nat → Prop} {n : Nat} (p : P n) :
    ∃ m, P m ∧ ∀ k, P k → m ≤ k := by
  induction n using Nat.strongRecOn with
  | ind n ih =>
    by_cases smaller : ∃ k, k < n ∧ P k
    · obtain ⟨k, lt, pk⟩ := smaller
      exact ih k lt pk
    · exact ⟨n, p, fun k pk => Nat.le_of_not_lt fun lt =>
        smaller ⟨k, lt, pk⟩⟩

-- A deterministic rule can meet all the requirements exactly when
-- no possible history requires a higher head than another with the
-- same evidence allows. This includes x = y.
theorem exists_iff (observe : History → View) (goal : History → Bounds) :
    (∃ choose, Works observe goal choose) ↔
      ∀ x y, observe x = observe y → (goal x).needed ≤ (goal y).limit := by
  constructor
  · rintro ⟨choose, works⟩ x y eq
    have need := (works x).1
    rw [eq] at need
    exact Nat.le_trans need (works y).2
  · intro aligned
    -- Choose the least upper bound on all the required prefixes.
    have perView : ∀ v, ∃ h, ∀ x, observe x = v → Fits (goal x) h := by
      intro v
      by_cases seen : ∃ y, observe y = v
      · obtain ⟨y, ey⟩ := seen
        let enough := fun k => ∀ x, observe x = v → (goal x).needed ≤ k
        have exampleBound : enough (goal y).limit :=
          fun x ex => aligned x y (ex.trans ey.symm)
        obtain ⟨h, lower, minimal⟩ := least (P := enough) exampleBound
        exact ⟨h, fun x ex => ⟨lower x ex, minimal (goal x).limit
          (fun z ez => aligned z x (ez.trans ex.symm))⟩⟩
      · exact ⟨0, fun x ex => absurd ⟨x, ex⟩ seen⟩
    obtain ⟨choose, ok⟩ := Classical.axiomOfChoice perView
    exact ⟨choose, fun x => ok (observe x) x rfl⟩

-- ExportOrigin.tla. Fix G, A and R. The export holds A:1. A's
-- status advertises head 0 (its advertised vector may already
-- include A:1). R has no A entry in its local vector. R:1 adds
-- that edge and R:2 removes only R:1. All that varies in the view
-- is the add payload of each tag (including the clock) and whether
-- the matching segment A:1 survives. No marker history is supplied.
variable {Payload : Type}

structure Case (Payload : Type) where
  old : Payload
  independent : Option Payload  -- none means R:1 is A:1 renumbered
  segment : Bool

def view (x : Case Payload) : Payload × Payload × Bool :=
  (x.old, x.independent.getD x.old, x.segment)

-- If the adds were independent, A:1 was announced, went missing
-- and was never removed. If R:1 is the same edit with a new tag,
-- reintroducing A:1 escapes R's removal. The two requirements
-- concern recovery of user edits, beyond agreement on common ids.
def wanted (x : Case Payload) : Bounds :=
  if x.independent.isSome then ⟨1, 1⟩ else ⟨0, 0⟩

-- Even with a known answer to "does the segment survive?", no
-- such rule exists if independent adds can share the same payload.
-- A and R can have equal (wall, counter) on separate devices.
theorem no_rule (payload : Payload) (segment : Bool) :
    ¬ ∃ choose, Works (fun other : Option Payload =>
        view ⟨payload, other, segment⟩)
        (fun other => wanted ⟨payload, other, segment⟩) choose := by
  rw [exists_iff]
  intro ok
  have impossible : 1 ≤ 0 := ok (some payload) none rfl
  exact absurd impossible (by decide)

-- A trusted label for an independent edit suffices for this pair.
-- Prior announcement supplies that label only if the moved edit
-- was never announced. A lost reply can break that implication.
theorem label_suffices : Works (fun x : Case Payload =>
    (view x, x.independent.isSome)) wanted
    (fun v => if v.2 then 1 else 0) := by
  intro x
  simp [Fits, wanted]
  split <;> simp

-- With a lost reply the add can have been both announced and
-- renumbered. More generally, if the old history reached p before
-- loss and renumbering moved every edit after b, restoring at least
-- p and keeping the old prefix through at most b are compatible
-- exactly when p ≤ b. The second bound for independent single adds
-- removed after renumbering is Handoff.no_revival_iff in Tags.lean.
theorem can_restore (p b : Nat) :
    (∃ h, Fits ⟨p, b⟩ h) ↔ p ≤ b :=
  ⟨fun ⟨_, ph, hb⟩ => Nat.le_trans ph hb,
    fun le => ⟨p, Nat.le_refl _, le⟩⟩

example : ¬∃ h, Fits ⟨1, 0⟩ h := by
  rw [can_restore]
  decide

-- A union's history upload has an exact boundary: which operations
-- were already written under the source id at the local step? This
-- specialization also applies to the job flag (no job = 0, job = 1).
theorem exact_iff (observe : History → View) (endAt : History → Nat) :
    (∃ choose : View → Nat, ∀ x, choose (observe x) = endAt x) ↔
      ∀ x y, observe x = observe y → endAt x = endAt y := by
  let b := fun x => Bounds.mk (endAt x) (endAt x)
  constructor
  · rintro ⟨choose, works⟩ x y e
    rw [← works x, ← works y, e]
  · intro determines
    have aligned : ∀ x y, observe x = observe y → (b x).needed ≤ (b y).limit :=
      fun x y e => Nat.le_of_eq (determines x y e)
    obtain ⟨choose, works⟩ := (exists_iff observe b).2 aligned
    exact ⟨choose, fun x => Nat.le_antisymm (works x).2 (works x).1⟩

-- Assume the current log, cut, vector and other fixed fields can be
-- the same for every split of n edits before/after the local step.
-- Whatever *additional* state is available must then distinguish all
-- n+1 boundaries. A cursor that only tracks progress need not do so.
theorem boundaries (n : Nat) (record : Fin (n + 1) → View) :
    (∃ choose : View → Nat, ∀ i, choose (record i) = i.val) ↔
      ∀ i j, record i = record j → i = j := by
  rw [exact_iff]
  exact ⟨fun h i j eq => Fin.ext (h i j eq),
    fun h i j eq => congrArg Fin.val (h i j eq)⟩

-- Current metadata alone, and then an explicit stored end.
example (state : View) :
    ¬∃ choose : View → Nat, ∀ i : Fin 3, choose state = i.val := by
  rintro ⟨_, h⟩
  have : 1 = (2 : Nat) := (h 1).symm.trans (h 2)
  exact absurd this (by decide)

example (state : View) (n : Nat) :
    ∃ choose : View × Nat → Nat,
      ∀ i : Fin (n + 1), choose (state, i.val) = i.val :=
  ⟨Prod.snd, fun _ => rfl⟩

end Origin

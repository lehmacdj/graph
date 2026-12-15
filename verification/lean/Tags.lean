-- One tag at a time. An operation can both create and kill the tag.
-- Facts carried by tags are immutable and outside this model.
namespace Tags

variable {Tag : Type}

structure Change (Tag : Type) where
  adds : Tag → Prop
  kills : Tag → Prop

structure State (Tag : Type) where
  live : Tag → Prop
  dead : Tag → Prop

def applyChange (s : State Tag) (c : Change Tag) : State Tag where
  live t := (s.live t ∨ (c.adds t ∧ ¬s.dead t)) ∧ ¬c.kills t
  dead t := s.dead t ∨ c.kills t

def replay (s : State Tag) (xs : List (Change Tag)) :=
  xs.foldl applyChange s

-- Independent set semantics for the whole history.
def interpret (xs : List (Change Tag)) : State Tag where
  live t := (∃ c ∈ xs, c.adds t) ∧ ¬∃ c ∈ xs, c.kills t
  dead t := ∃ c ∈ xs, c.kills t

theorem replay_correct (xs : List (Change Tag)) :
    replay (interpret []) xs = interpret xs := by
  rw [← List.reverse_reverse xs]
  generalize xs.reverse = ys
  induction ys with
  | nil => rfl
  | cons c xs ih =>
    unfold replay at *
    rw [List.reverse_cons, List.foldl_append, ih]
    simp only [List.foldl_cons, List.foldl_nil, applyChange, interpret]
    congr 1 <;> funext t <;> apply propext <;>
      simp [or_and_right, exists_or] <;> grind

theorem convergence {xs ys : List (Change Tag)} (h : xs.Perm ys) :
    replay (interpret []) xs = replay (interpret []) ys := by
  rw [replay_correct, replay_correct]
  unfold interpret
  simp only [h.mem_iff]

-- A snapshot forgets tombstones of covered operations. Its future
-- may kill a covered tag again but can never create it again.
def prune (s : State Tag) (covered : Tag → Prop) : State Tag :=
  { s with dead := fun t => s.dead t ∧ ¬covered t }

theorem prune_safe (s : State Tag) (covered : Tag → Prop)
    (xs : List (Change Tag))
    (fresh : ∀ c ∈ xs, ∀ t, c.adds t → ¬covered t) :
    prune (replay (prune s covered) xs) covered =
      prune (replay s xs) covered := by
  induction xs generalizing s with
  | nil =>
    simp [prune, replay]
  | cons c cs ih =>
    have step : prune (applyChange (prune s covered) c) covered =
        prune (applyChange s c) covered := by
      have hc := fresh c (by simp)
      unfold prune applyChange
      congr 1 <;> funext t <;> apply propext <;> grind
    have tail := fun s => ih s (fun d hd => fresh d (by simp [hd]))
    change prune (replay (applyChange (prune s covered) c) cs) covered =
      prune (replay (applyChange s c) cs) covered
    rw [← tail (applyChange (prune s covered) c), step, tail]

-- Loading the snapshot and applying the suffix agrees with replaying
-- the whole log. Compare both after dropping the same covered tombstones.
theorem snapshot_correct (past future : List (Change Tag))
    (covered : Tag → Prop)
    (fresh : ∀ c ∈ future, ∀ t, c.adds t → ¬covered t) :
    prune (replay (prune (interpret past) covered) future) covered =
      prune (interpret (past ++ future)) covered := by
  rw [prune_safe _ _ _ fresh, ← replay_correct past,
      ← replay_correct (past ++ future)]
  simp [replay]

-- Renaming tags, as a new identity renumbers its pending operations.
-- Every set of tags is renamed by its direct image.
def image (f : Tag → Tag) (p : Tag → Prop) (t : Tag) : Prop :=
  ∃ u, p u ∧ f u = t

def Change.rename (f : Tag → Tag) (c : Change Tag) : Change Tag :=
  ⟨image f c.adds, image f c.kills⟩

def State.rename (f : Tag → Tag) (s : State Tag) : State Tag :=
  ⟨image f s.live, image f s.dead⟩

-- The tags that the history adds or kills anywhere.
def support (xs : List (Change Tag)) (t : Tag) : Prop :=
  ∃ c ∈ xs, c.adds t ∨ c.kills t

def InjOn (f : Tag → Tag) (p : Tag → Prop) : Prop :=
  ∀ a b, p a → p b → f a = f b → a = b

-- Only tags in the support need distinct names: f may merge others.
theorem interpret_rename (f : Tag → Tag) (xs : List (Change Tag))
    (inj : InjOn f (support xs)) :
    interpret (xs.map (Change.rename f)) = (interpret xs).rename f := by
  have ex (q : Change Tag → Prop) :
      (∃ c ∈ xs.map (Change.rename f), q c) ↔ ∃ c ∈ xs, q (c.rename f) :=
    ⟨fun ⟨_, h, hq⟩ => by grind,
      fun ⟨c, h, hq⟩ => ⟨_, List.mem_map_of_mem h, hq⟩⟩
  unfold interpret State.rename
  congr 1 <;> funext t <;> apply propext <;>
    simp only [ex, Change.rename, image]
  · constructor
    · rintro ⟨⟨c, hc, u, hu, rfl⟩, hk⟩
      exact ⟨u, ⟨⟨c, hc, hu⟩, fun ⟨d, hd, hk'⟩ => hk ⟨d, hd, u, hk', rfl⟩⟩,
        rfl⟩
    · rintro ⟨u, ⟨⟨c, hc, hu⟩, hk⟩, rfl⟩
      refine ⟨⟨c, hc, u, hu, rfl⟩, fun ⟨d, hd, v, hv, he⟩ => hk ⟨d, hd, ?_⟩⟩
      exact inj v u ⟨d, hd, .inr hv⟩ ⟨c, hc, .inl hu⟩ he ▸ hv
  · grind

-- A change whose tags f fixes is unchanged by the renaming.
theorem rename_fixed (f : Tag → Tag) (c : Change Tag)
    (h : ∀ t, c.adds t ∨ c.kills t → f t = t) : c.rename f = c := by
  obtain ⟨adds, kills⟩ := c
  unfold Change.rename image
  congr 1 <;> funext t <;> apply propext <;> grind

-- Rename only the pending changes. The fixed changes keep their bytes,
-- so f must fix every tag that they add or kill.
theorem replay_rename_pending (f : Tag → Tag)
    (fixed pending : List (Change Tag))
    (inj : InjOn f (support (fixed ++ pending)))
    (keep : ∀ t, support fixed t → f t = t) :
    replay (interpret []) (fixed ++ pending.map (Change.rename f)) =
      (interpret (fixed ++ pending)).rename f := by
  have same : fixed.map (Change.rename f) = fixed :=
    (List.map_congr_left fun c hc => rename_fixed f c fun t ht =>
      keep t ⟨c, hc, ht⟩).trans (List.map_id fixed)
  rw [replay_correct, ← interpret_rename f _ inj, List.map_append, same]

-- The changes of a log whose suffix is renamed.
theorem exists_mem_rename (f : Tag → Tag) (xs ys : List (Change Tag))
    (q : Change Tag → Prop) :
    (∃ c ∈ xs ++ ys.map (Change.rename f), q c) ↔
      (∃ c ∈ xs, q c) ∨ ∃ c ∈ ys, q (c.rename f) := by
  grind

-- Renaming keeps sets of tags apart where f is injective on them.
theorem image_inj {f : Tag → Tag} {s p q : Tag → Prop} (inj : InjOn f s)
    (hp : ∀ t, p t → s t) (hq : ∀ t, q t → s t) :
    image f p = image f q ↔ p = q := by
  refine ⟨fun h => funext fun t => propext ?_, fun h => h ▸ rfl⟩
  have := congrFun h (f t)
  unfold image at this
  grind [InjOn]

-- Renumber only tags that pending changes add, and only to names that
-- no fixed change adds or kills. A fixed change may still kill a moved
-- tag by its old name, which the renamed add escapes. Live tags agree
-- iff a pending change also kills each dead moved tag: a test on
-- the pending log and the unpruned tombstones.
theorem replay_rename_moved_iff (f : Tag → Tag)
    (fixed pending : List (Change Tag))
    (inj : InjOn f (support (fixed ++ pending)))
    (added : ∀ t, f t ≠ t → ∃ c ∈ pending, c.adds t)
    (noFixedAdd : ∀ t, f t ≠ t → ¬∃ c ∈ fixed, c.adds t)
    (fresh : ∀ t, f t ≠ t → ¬support fixed (f t)) :
    (replay (interpret []) (fixed ++ pending.map (Change.rename f))).live =
        ((interpret (fixed ++ pending)).rename f).live ↔
      ∀ t, f t ≠ t → (interpret (fixed ++ pending)).dead t →
        (interpret pending).dead t := by
  -- The replay also revives each moved tag that only fixed changes kill.
  have replayed :
      (replay (interpret []) (fixed ++ pending.map (Change.rename f))).live =
        image f fun t => (interpret (fixed ++ pending)).live t ∨
          f t ≠ t ∧ ¬(interpret pending).dead t := by
    funext x
    apply propext
    rw [replay_correct]
    simp only [interpret, exists_mem_rename, Change.rename, image]
    grind [InjOn, support]
  rw [replayed]
  refine (image_inj inj ?_ ?_).trans ?_
  · grind [interpret, support]
  · grind [interpret, support]
  simp only [funext_iff, eq_iff_iff, or_iff_left_iff_imp]
  refine forall_congr' fun t => ⟨fun h ht hd => ?_, fun h ⟨ht, hp⟩ => ?_⟩
  · exact Classical.byContradiction fun hp => (h ⟨ht, hp⟩).2 hd
  · have ⟨c, hc, ha⟩ := added t ht
    exact ⟨⟨c, List.mem_append_right _ hc, ha⟩, fun hd => hp (h ht hd)⟩

-- replay_rename_pending needs keep even for a bijective f.
-- A fixed change kills tag false, which a pending change adds. Renaming
-- the add to true escapes the kill: true is live, but renaming the
-- interpreted state gives a dead true.
def killF : Change Bool := ⟨fun _ => False, (· = false)⟩
def addF : Change Bool := ⟨(· = false), fun _ => False⟩

theorem fixed_kill_misses_moved_add :
    InjOn not (support ([killF] ++ [addF])) ∧
      replay (interpret []) ([killF] ++ [addF].map (Change.rename not)) ≠
        (interpret ([killF] ++ [addF])).rename not := by
  refine ⟨fun a b _ _ h => by cases a <;> cases b <;> simp_all, fun h => ?_⟩
  rw [replay_correct] at h
  have := congrArg (·.live true) h
  simp [interpret, State.rename, Change.rename, image, killF, addF] at this

-- A pending add and a pending removal of it. A retained foreign
-- removal may or may not also name this same tag. A device without
-- the foreign bytes sees the same live/dead sets and pending log.
def other (namesOld : Bool) : Change Bool :=
  ⟨fun _ => False, fun t => namesOld = true ∧ t = false⟩

def before (namesOld : Bool) : State Bool :=
  interpret [other namesOld, addF, killF]

def after (namesOld : Bool) : State Bool :=
  interpret (other namesOld :: [addF, killF].map (Change.rename not))

theorem indistinguishable : before false = before true := by
  unfold before interpret
  congr 1 <;> funext t <;> apply propext <;>
    simp [other, addF, killF]

-- The old id now has a lower vector. A later add at the original
-- tag must be killed only in the history with the foreign removal.
theorem old_add (named : Bool) :
    (applyChange (after named) addF).live false ↔ named = false := by
  cases named <;>
    simp [applyChange, after, interpret, Change.rename, image, other, addF, killF]

-- The pending bytes are fixed in this pair of histories. No function
-- of the tag sets alone recovers the two different replay results.
theorem cannot_move_from_sets (move : State Bool → State Bool) :
    ¬ ∀ named, move (before named) = after named := by
  intro ok
  have eq : after false = after true := by
    rw [← ok, ← ok, indistinguishable]
  have live := (old_add false).2 rfl
  rw [eq, old_add] at live
  contradiction

end Tags

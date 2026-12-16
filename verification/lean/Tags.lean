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

-- Only membership counts, including when a reader gets matching
-- copies in different orders or receives a removal before its add.
theorem replay_eq {xs ys : List (Change Tag)}
    (h : ∀ c, c ∈ xs ↔ c ∈ ys) :
    replay (interpret []) xs = interpret ys := by
  rw [replay_correct]
  simp only [interpret, h]

theorem convergence {xs ys : List (Change Tag)} (h : xs.Perm ys) :
    replay (interpret []) xs = replay (interpret []) ys := by
  rw [replay_eq (ys := ys) (fun _ => h.mem_iff), replay_correct]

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

-- Handing a log from an old device D to a new device R.
-- Original edits 1..n each create, at index 0, a different fact that
-- is initially absent, tagged D:i. At handoff R keeps D:1..b and
-- renumbers b+1..n in order to R:1..n-b; nothing else creates R tags.
-- Right after renumbering R issues one removal of every tag it holds.
-- A fresh reader eventually receives the whole new suffix, the removal
-- and the old prefix D:1..h. Assumed, not proved: every copy of a seq
-- has the same contents (so a restored or late copy is the same
-- change), the old prefix is stable and the new suffix is complete.
-- There are no other adds or removals.
namespace Handoff

open Tags

inductive Dev
  | D
  | R

abbrev Tag := Dev × Nat

def add (t : Tag) : Change Tag := ⟨(· = t), fun _ => False⟩

-- The tags D:1..p and R:1..q.
def held (p q : Nat) : Tag → Prop
  | (.D, k) => 1 ≤ k ∧ k ≤ p
  | (.R, j) => 1 ≤ j ∧ j ≤ q

-- The old prefix D:1..h and the new suffix R:1..n-b.
def received (n b h : Nat) : List (Change Tag) :=
  (List.range' 1 h).map (fun k => add (.D, k)) ++
    (List.range' 1 (n - b)).map (fun j => add (.R, j))

def before (n b h : Nat) := interpret (received n b h)

-- What R holds right after renumbering is exactly before n b b.
def removal (n b : Nat) : Change Tag :=
  ⟨fun _ => False, (before n b b).live⟩

def after (n b h : Nat) := interpret (received n b h ++ [removal n b])

-- The tags of edit i: its old tag, and its new tag if renumbered.
def copy (b i : Nat) (t : Tag) : Prop :=
  t = (.D, i) ∨ (b < i ∧ t = (.R, i - b))

-- An occurrence of edit i at the reader, before the removal.
def occ (n b h i : Nat) (t : Tag) : Prop :=
  copy b i t ∧ (before n b h).live t

def Dup (n b h i : Nat) : Prop :=
  ∃ t u, t ≠ u ∧ occ n b h i t ∧ occ n b h i u
def Gap (n b h i : Nat) : Prop := ¬∃ t, occ n b h i t
def Once (n b h i : Nat) : Prop :=
  ∃ t, occ n b h i t ∧ ∀ u, occ n b h i u → u = t
-- The fact of edit i is still live after the removal.
def Revived (n b h i : Nat) : Prop :=
  ∃ t, copy b i t ∧ (after n b h).live t

-- p holds of every edit 1..n.
def All (n : Nat) (p : Nat → Prop) : Prop := ∀ i, 1 ≤ i → i ≤ n → p i

def Exact (n b h : Nat) : Prop := All n (Once n b h)

theorem exists_append {P : Change Tag → Prop} (xs ys : List (Change Tag)) :
    (∃ c ∈ xs ++ ys, P c) ↔ (∃ c ∈ xs, P c) ∨ ∃ c ∈ ys, P c := by
  simp only [List.mem_append, or_and_right, exists_or]

theorem exists_map {P : Change Tag → Prop} (l : List Nat)
    (f : Nat → Change Tag) : (∃ c ∈ l.map f, P c) ↔ ∃ k ∈ l, P (f k) :=
  ⟨fun ⟨_, hc, p⟩ =>
      have ⟨k, hk, e⟩ := List.mem_map.1 hc
      ⟨k, hk, e ▸ p⟩,
    fun ⟨k, hk, p⟩ => ⟨f k, List.mem_map_of_mem hk, p⟩⟩

theorem adds_received (n b h : Nat) (t : Tag) :
    (∃ c ∈ received n b h, c.adds t) ↔ held h (n - b) t := by
  rw [received, exists_append, exists_map, exists_map]
  obtain ⟨d, k⟩ := t
  cases d <;> simp [add, held] <;> omega

theorem kills_received (n b h : Nat) (t : Tag) :
    ¬∃ c ∈ received n b h, c.kills t := by
  rw [received, exists_append, exists_map, exists_map]
  simp [add]

theorem live_before (n b h : Nat) (t : Tag) :
    (before n b h).live t ↔ held h (n - b) t :=
  ⟨fun l => (adds_received n b h t).1 l.1,
    fun l => ⟨(adds_received n b h t).2 l, kills_received n b h t⟩⟩

theorem live_after (n b h : Nat) (t : Tag) :
    (after n b h).live t ↔ held h (n - b) t ∧ ¬held b (n - b) t := by
  show (_ ∧ _) ↔ _
  rw [exists_append, exists_append, adds_received]
  simp [kills_received, removal, live_before]

-- Exactly the old tags D:i with b < i ≤ h survive the removal.
theorem residue (n b h : Nat) (t : Tag) :
    (after n b h).live t ↔ ∃ i, b < i ∧ i ≤ h ∧ t = (.D, i) := by
  obtain ⟨d, k⟩ := t
  cases d <;> simp [live_after, held] <;> omega

-- Every tag the reader holds is a copy of some edit 1..n.
theorem only_copies {n b h : Nat} (hh : h ≤ n) {t : Tag}
    (live : (before n b h).live t) : ∃ i, 1 ≤ i ∧ i ≤ n ∧ copy b i t := by
  obtain ⟨d, k⟩ := t
  rw [live_before] at live
  cases d with
  | D => exact ⟨k, live.1, by simp [held] at live; omega, .inl rfl⟩
  | R =>
    simp only [held] at live
    exact ⟨b + k, by omega, by omega, .inr ⟨by omega, by simp⟩⟩

-- Per-edit criteria, for 1 ≤ i ≤ n.
section
variable {n b h i : Nat} (hb : b ≤ n) (hi : 1 ≤ i) (hn : i ≤ n)
include hb hi hn

theorem dup_iff : Dup n b h i ↔ b < i ∧ i ≤ h := by
  constructor
  · rintro ⟨t, u, ne, ⟨ct, lt⟩, ⟨cu, lu⟩⟩
    rcases ct with rfl | ⟨_, rfl⟩ <;> rcases cu with rfl | ⟨_, rfl⟩ <;>
      simp_all [live_before, held]
  · intro ⟨lt, le⟩
    refine ⟨(.D, i), (.R, i - b), by simp, ⟨.inl rfl, ?_⟩,
      ⟨.inr ⟨lt, rfl⟩, ?_⟩⟩ <;> simp [live_before, held] <;> omega

theorem gap_iff : Gap n b h i ↔ h < i ∧ i ≤ b := by
  constructor
  · intro g
    refine ⟨Nat.lt_of_not_le fun le => g ⟨(.D, i), .inl rfl, ?_⟩,
      Nat.le_of_not_lt fun lt => g ⟨(.R, i - b), .inr ⟨lt, rfl⟩, ?_⟩⟩
    all_goals simp [live_before, held]; omega
  · rintro ⟨lt, le⟩ ⟨t, ct, lt'⟩
    rcases ct with rfl | ⟨_, rfl⟩ <;> simp [live_before, held] at lt' <;>
      omega

omit hb hi hn in
theorem revived_iff : Revived n b h i ↔ b < i ∧ i ≤ h := by
  simp only [Revived, residue]
  constructor
  · rintro ⟨t, ct, j, lt, le, rfl⟩
    rcases ct with ct | ⟨_, ct⟩ <;> simp at ct
    omega
  · intro ⟨lt, le⟩
    exact ⟨(.D, i), .inl rfl, i, lt, le, rfl⟩

end

theorem once_iff {n b h i : Nat} :
    Once n b h i ↔ ¬Gap n b h i ∧ ¬Dup n b h i :=
  ⟨fun ⟨t, ot, uniq⟩ => ⟨fun g => g ⟨t, ot⟩,
      fun ⟨u, v, ne, ou, ov⟩ => ne ((uniq u ou).trans (uniq v ov).symm)⟩,
    fun ⟨ng, nd⟩ =>
      have ⟨t, ot⟩ := Classical.not_not.mp ng
      ⟨t, ot, fun u ou => Classical.byContradiction fun ne =>
        nd ⟨u, t, ne, ou, ot⟩⟩⟩

-- Edit i occurs once iff it lies on the same side of h as of b.
theorem once_index {n b h i : Nat} (hb : b ≤ n) (hi : 1 ≤ i)
    (hn : i ≤ n) : Once n b h i ↔ (i ≤ h ↔ i ≤ b) := by
  rw [once_iff, gap_iff hb hi hn, dup_iff hb hi hn]
  omega

-- Over all edits 1..n.
section
variable {n b h : Nat} (hb : b ≤ n) (hh : h ≤ n)
include hb

include hh in
theorem no_dup_iff : All n (¬Dup n b h ·) ↔ h ≤ b := by
  constructor
  · intro none
    refine Nat.le_of_not_lt fun lt => none (b + 1) (by omega) (by omega) ?_
    exact (dup_iff hb (by omega) (by omega)).2 ⟨by omega, by omega⟩
  · intro le i hi hn d
    have := (dup_iff hb hi hn).1 d
    omega

theorem no_gap_iff : All n (¬Gap n b h ·) ↔ b ≤ h := by
  constructor
  · intro none
    refine Nat.le_of_not_lt fun lt => none (h + 1) (by omega) (by omega) ?_
    exact (gap_iff hb (by omega) (by omega)).2 ⟨by omega, by omega⟩
  · intro le i hi hn g
    have := (gap_iff hb hi hn).1 g
    omega

include hh in
theorem no_revival_iff : All n (¬Revived n b h ·) ↔ h ≤ b := by
  rw [← no_dup_iff hb hh]
  simp only [All, revived_iff]
  exact forall_congr' fun i => forall_congr' fun hi =>
    forall_congr' fun hn => not_congr (dup_iff hb hi hn).symm

include hh in
theorem exact_iff : Exact n b h ↔ b = h := by
  have split : Exact n b h ↔ All n (¬Gap n b h ·) ∧ All n (¬Dup n b h ·) :=
    ⟨fun e => ⟨fun i hi hn => (once_iff.1 (e i hi hn)).1,
        fun i hi hn => (once_iff.1 (e i hi hn)).2⟩,
      fun ⟨g, d⟩ i hi hn => once_iff.2 ⟨g i hi hn, d i hi hn⟩⟩
  rw [split, no_gap_iff hb, no_dup_iff hb hh]
  omega

end

-- If the final h may be either of two values, no b is exact for both.
theorem no_b_fits_two {n b h₁ h₂ : Nat} (hb : b ≤ n) (h₁n : h₁ ≤ n)
    (h₂n : h₂ ≤ n) (ne : h₁ ≠ h₂) :
    ¬(Exact n b h₁ ∧ Exact n b h₂) :=
  fun ⟨e₁, e₂⟩ =>
    ne (((exact_iff hb h₁n).1 e₁).symm.trans ((exact_iff hb h₂n).1 e₂))

-- Every prefix the reader passes through on the way to b is
-- safe, and restoring the old prefix through b makes it complete.
theorem safe_prefixes {n b : Nat} (hb : b ≤ n) (h : Nat) (le : h ≤ b)
    (i : Nat) (hi : 1 ≤ i) (hn : i ≤ n) :
    ¬Dup n b h i ∧ ¬Revived n b h i :=
  ⟨(no_dup_iff hb (by omega)).2 le i hi hn,
    (no_revival_iff hb (by omega)).2 le i hi hn⟩

theorem complete {n b : Nat} (hb : b ≤ n) : Exact n b b :=
  (exact_iff hb hb).2 rfl

-- Empty old prefix (b = 0) and empty new suffix (b = n) need no cases.
example : received 2 0 0 = [add (.R, 1), add (.R, 2)] := rfl
example : received 2 2 2 = [add (.D, 1), add (.D, 2)] := rfl
example (n : Nat) : Exact n 0 0 := complete (Nat.zero_le n)
example (n : Nat) : Exact n n n := complete (Nat.le_refl n)
-- A reader restored to an empty prefix misses edit 1 when b = 2.
example : Gap 3 2 0 1 := (gap_iff (by omega) (by omega) (by omega)).2
  ⟨by omega, by omega⟩

end Handoff

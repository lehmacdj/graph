-- Page refinement of Scan.Grouped.Step.page for a sorted bucket listing.
--
-- Source. Candidate grouped-end scan in docs/storage-sync-verification.md
-- ("Scanning complete end groups") over the segment names of
-- docs/storage-sync-next/object-storage.md (`<end>-<start>-<tag>.seg`,
-- fixed-width ends, single fixed graph key v1). The rule is a candidate
-- and is not adopted by the owner.
--
-- Model. A listing snapshot is a list `xs` of objects of any type α with
-- an end `e a` for each, sorted by end. Objects sharing an end form a
-- group and stay distinct. A call from end `c` returns exactly the first
-- `P > 0` entries with end at least `c`, and reports truncation iff more
-- remain. Seeking after `<k>.` selects ends above `k`, since '-' < '.' <
-- digits.
-- On a truncated page the reader keeps the entries with ends below the
-- last one's, which drops the entire last group, and continues at that
-- end. Seqs start at 1, so `seek_start` covers a first call that seeks
-- after `0.`.
--
-- Limits. One fixed snapshot, with no concurrent writes, no under-capacity
-- truncated pages and no foreign keys using page slots. Stall recovery
-- policy is not modelled. Files here are standalone, so nothing imports
-- Scan.lean. `more_refines` and `done_refines` state the facts about a
-- page that its `page` step consumes, for the same interval of ends.
-- They don't cover changes between the listing and the fetches, which
-- Scan.lean handles by assuming every listed object could be read.
namespace GroupPage

-- A segment name `<k>-...` sorts before the seek key `<k>.`.
example : '-'.toNat < '.'.toNat ∧ '.'.toNat < '0'.toNat := by decide

variable {α : Type}

abbrev Sorted (e : α → Nat) (xs : List α) : Prop :=
  xs.Pairwise (e · ≤ e ·)

-- Entries whose end is at least `c` (the model's cursor).
def fromEnd (e : α → Nat) (c : Nat) (xs : List α) : List α :=
  xs.filter (c ≤ e ·)

-- Entries listed after seek key `<k>.`.
def afterDot (e : α → Nat) (k : Nat) (xs : List α) : List α :=
  xs.filter (k < e ·)

-- The page a call from end `c` returns: the first `P` entries.
abbrev pg (P : Nat) (e : α → Nat) (c : Nat) (xs : List α) : List α :=
  (fromEnd e c xs).take P

inductive Step (α : Type) where
  | done (kept : List α) (next : Nat)
  | more (kept : List α) (next : Nat)
  | stall
  deriving DecidableEq, Repr

def pageStep (P : Nat) (e : α → Nat) (xs : List α) (c : Nat) : Step α :=
  match (pg P e c xs).getLast? with
  | none => .done [] c
  | some z =>
    if P < (fromEnd e c xs).length then
      if (pg P e c xs).all (e · == e z) then .stall
      else .more ((pg P e c xs).filter (e · < e z)) (e z)
    else .done (pg P e c xs) (e z + 1)

def runScan (P : Nat) (e : α → Nat) (xs : List α) :
    Nat → Nat → List α → Option (List α)
  | 0, _, _ => none
  | fuel + 1, c, acc =>
    match pageStep P e xs c with
    | .done kept _ => some (acc ++ kept)
    | .more kept d => runScan P e xs fuel d (acc ++ kept)
    | .stall => none

-- Tight per-end size assumption: no group exceeds `P`, and a group
-- followed by a later end is strictly smaller than `P`.
def Fits (P : Nat) (e : α → Nat) (xs : List α) : Prop :=
  (∀ k, xs.countP (e · == k) ≤ P) ∧
  ∀ k, ∀ b ∈ xs, k < e b → xs.countP (e · == k) < P

section Proofs
variable {e : α → Nat} {xs : List α} {P c : Nat}

theorem seek_start (h : ∀ a ∈ xs, 0 < e a) :
    afterDot e 0 xs = fromEnd e 0 xs :=
  List.filter_congr fun a ha => by have := h a ha; simp; omega

theorem all_iff {page : List α} {hi : Nat} :
    page.all (e · == hi) = true ↔ ∀ a ∈ page, e a = hi := by simp

theorem sorted_split {l : List α} (hs : Sorted e l) (t : Nat) :
    l.filter (e · < t) ++ l.filter (t ≤ e ·) = l := by
  induction l with
  | nil => rfl
  | cons a tl ih =>
    have ⟨ha, htl⟩ := List.pairwise_cons.1 hs
    by_cases h : e a < t
    · simp [h, ih htl]
    · have h0 : tl.filter (e · < t) = [] :=
        List.filter_eq_nil_iff.2 fun b hb => by have := ha b hb; simp; omega
      have h1 : tl.filter (t ≤ e ·) = tl :=
        List.filter_eq_self.2 fun b hb => by have := ha b hb; simp; omega
      have hta : t ≤ e a := by omega
      simp [h, hta, h0, h1]

-- Facts about the last entry `z` of a prefix page of a sorted list.
theorem page_last {r : List α} (hs : Sorted e r) {z : α}
    (h : (r.take P).getLast? = some z) :
    z ∈ r.take P ∧ (∀ x ∈ r.take P, e x ≤ e z) ∧
      ∀ x ∈ r.drop P, e z ≤ e x := by
  obtain ⟨ys, hys⟩ := List.getLast?_eq_some_iff.1 h
  have hp : Sorted e (ys ++ [z] ++ r.drop P) := by
    rw [← hys, List.take_append_drop]; exact hs
  have ⟨hl, _, hlr⟩ := List.pairwise_append.1 hp
  have hys' := (List.pairwise_append.1 hl).2.2
  refine ⟨List.mem_of_getLast? h, fun x hx => ?_, fun x hx =>
    hlr z (List.mem_append_right _ (List.mem_singleton_self z)) x hx⟩
  rw [hys] at hx
  rcases List.mem_append.1 hx with hx | hx
  · exact hys' x hx z (by simp)
  · simp at hx; simp [hx]

theorem rest_nil {r : List α} (hP : 0 < P)
    (h : (r.take P).getLast? = none) : r = [] := by
  rcases List.take_eq_nil_iff.1 (List.getLast?_eq_none_iff.1 h) with h | h
  · omega
  · exact h

theorem afterDot_eq {hi : Nat} (hc : c ≤ hi) (h1 : 0 < hi) :
    (fromEnd e c xs).filter (hi ≤ e ·) = afterDot e (hi - 1) xs := by
  simp only [fromEnd, afterDot, List.filter_filter]
  exact List.filter_congr fun a _ => by
    by_cases h1 : hi ≤ e a <;> by_cases h2 : c ≤ e a <;>
      simp [h1, h2] <;> omega

-- Dropping the entire last group of a prefix page and seeking after
-- `(hi - 1).` returns a nonempty prefix of whole groups iff the page
-- covers multiple ends. The prefix is exactly the objects with ends in
-- `[c, hi)`. Truncation is not needed for this identity: it decides
-- only whether the last group might be incomplete.
theorem drop_last_group (hs : Sorted e xs) {z : α}
    (hl : (pg P e c xs).getLast? = some z) :
    ((∃ a ∈ pg P e c xs, e a ≠ e z) ↔
      (pg P e c xs).filter (e · < e z) ≠ [] ∧
      fromEnd e c xs = (pg P e c xs).filter (e · < e z) ++
        afterDot e (e z - 1) xs) ∧
    (pg P e c xs).filter (e · < e z) =
      xs.filter (fun a => c ≤ e a ∧ e a < e z) := by
  have hr : Sorted e (fromEnd e c xs) := hs.filter _
  have ⟨hmem, hle, hge⟩ := page_last hr hl
  have hc : c ≤ e z := by
    have := (List.mem_filter.1 (List.mem_of_mem_take hmem)).2
    simpa using this
  have hkept : (pg P e c xs).filter (e · < e z) =
      (fromEnd e c xs).filter (e · < e z) := by
    have hdrop : ((fromEnd e c xs).drop P).filter (e · < e z) = [] :=
      List.filter_eq_nil_iff.2 fun b hb => by have := hge b hb; simp; omega
    have := congrArg (List.filter (e · < e z))
      (List.take_append_drop P (fromEnd e c xs))
    rw [List.filter_append, hdrop, List.append_nil] at this
    exact this
  refine ⟨⟨fun ⟨a, ha, hne⟩ => ?_, fun ⟨hk, _⟩ => ?_⟩, ?_⟩
  · have hlt : e a < e z := Nat.lt_of_le_of_ne (hle a ha) hne
    refine ⟨fun h => ?_, ?_⟩
    · have : a ∈ (pg P e c xs).filter (e · < e z) :=
        List.mem_filter.2 ⟨ha, by simp [hlt]⟩
      rw [h] at this; simp at this
    · rw [hkept, ← afterDot_eq hc (by omega)]
      exact (sorted_split hr (e z)).symm
  · obtain ⟨a, ha⟩ := List.exists_mem_of_ne_nil _ hk
    have ⟨hap, hlt⟩ := List.mem_filter.1 ha
    exact ⟨a, hap, by simp at hlt; omega⟩
  · rw [hkept]; simp only [fromEnd, List.filter_filter]
    exact List.filter_congr fun a _ => by simp; exact Bool.and_comm _ _

-- On a continuing page the kept objects are exactly the listed ones with
-- `c ≤ end < d`, the next listing starts at end `d` (seeking after
-- `d-1.`), nothing is lost between them and the remainder shrinks.
theorem more_refines (hs : Sorted e xs) {kept : List α} {d : Nat}
    (hstep : pageStep P e xs c = .more kept d) :
    kept ≠ [] ∧ c < d ∧
    (∀ a, a ∈ kept ↔ a ∈ xs ∧ c ≤ e a ∧ e a < d) ∧
    afterDot e (d - 1) xs = fromEnd e d xs ∧
    fromEnd e c xs = kept ++ fromEnd e d xs ∧
    (fromEnd e d xs).length < (fromEnd e c xs).length := by
  simp only [pageStep] at hstep
  split at hstep
  · cases hstep
  · rename_i z hl
    split at hstep
    · split at hstep
      · cases hstep
      · rename_i hall
        injection hstep with hk hd; subst hk hd
        have hex : ∃ a ∈ pg P e c xs, e a ≠ e z :=
          Classical.byContradiction fun h => hall (all_iff.2 fun a ha =>
            Classical.byContradiction fun hne => h ⟨a, ha, hne⟩)
        have ⟨hiff, hwhole⟩ := drop_last_group hs hl
        have ⟨hk, hsp⟩ := hiff.1 hex
        have ⟨a, ha⟩ := List.exists_mem_of_ne_nil _ hk
        have hmem : a ∈ xs.filter (fun a => c ≤ e a ∧ e a < e z) := by
          rw [← hwhole]; exact ha
        have hma : c ≤ e a ∧ e a < e z := by
          simpa using (List.mem_filter.1 hmem).2
        have hpos := List.length_pos_of_mem ha
        have hdot : afterDot e (e z - 1) xs = fromEnd e (e z) xs := by
          simp only [afterDot, fromEnd]
          exact List.filter_congr fun b _ => by simp; omega
        rw [hdot] at hsp
        have hlen := congrArg List.length hsp
        rw [List.length_append] at hlen
        refine ⟨hk, by omega, fun x => ?_, hdot, hsp, by omega⟩
        rw [hwhole, List.mem_filter]; simp
    · cases hstep

-- On a final page `kept` is every listed object from `c`, and no listed
-- object lies at or above the returned cursor.
theorem done_refines (hs : Sorted e xs) (hP : 0 < P)
    {kept : List α} {d : Nat}
    (hstep : pageStep P e xs c = .done kept d) :
    kept = fromEnd e c xs ∧ ∀ a ∈ xs, e a < d := by
  have hr : Sorted e (fromEnd e c xs) := hs.filter _
  have hmem {a : α} : a ∈ fromEnd e c xs ↔ a ∈ xs ∧ c ≤ e a := by
    simp [fromEnd]
  simp only [pageStep] at hstep
  split at hstep
  · rename_i hl
    have hnil := rest_nil hP hl
    injection hstep with hk hd; subst hk hd
    exact ⟨hnil.symm, fun a ha => Classical.byContradiction fun h => by
      have := hmem.2 ⟨ha, by omega⟩; simp [hnil] at this⟩
  · rename_i z hl
    split at hstep
    · split at hstep <;> cases hstep
    · rename_i hnot
      injection hstep with hk hd; subst hk hd
      have htake := List.take_of_length_le (Nat.le_of_not_lt hnot)
      have ⟨hhi, hle, _⟩ := page_last hr hl
      rw [htake] at hhi hle
      refine ⟨htake, fun a ha => ?_⟩
      have hc := (hmem.1 hhi).2
      by_cases h : c ≤ e a
      · have := hle a (hmem.2 ⟨ha, h⟩); omega
      · omega

-- A stall happens iff the page is truncated and its first `P` entries
-- all share one end (with later entries beyond them).
theorem stall_iff (hP : 0 < P) :
    pageStep P e xs c = .stall ↔
      P < (fromEnd e c xs).length ∧
      ∃ k, ∀ a ∈ pg P e c xs, e a = k := by
  simp only [pageStep]
  split
  · rename_i hl
    have := rest_nil hP hl
    simp [this]
  · rename_i z hl
    have hmem := List.mem_of_getLast? hl
    by_cases htr : P < (fromEnd e c xs).length
    · simp only [htr, if_true, true_and]
      by_cases hall : ∀ a ∈ pg P e c xs, e a = e z
      · rw [if_pos (all_iff.2 hall)]
        exact ⟨fun _ => ⟨e z, hall⟩, fun _ => rfl⟩
      · have hn : ¬ (pg P e c xs).all (e · == e z) = true := by
          rw [all_iff]; exact hall
        rw [if_neg hn]
        constructor
        · intro h; cases h
        · rintro ⟨k, hk⟩
          exact absurd (fun a ha => by rw [hk a ha, ← hk z hmem]) hall
    · simp [htr]

-- Under `Fits` a scan never stalls, including a final group of size `P`.
theorem no_stall_of_fits (hs : Sorted e xs) (hP : 0 < P)
    (hfit : Fits P e xs) : pageStep P e xs c ≠ .stall := by
  intro hst
  have hr : Sorted e (fromEnd e c xs) := hs.filter _
  obtain ⟨htr, k, hall⟩ := (stall_iff hP).1 hst
  obtain ⟨z, hl⟩ : ∃ z, (pg P e c xs).getLast? = some z := by
    cases h : (pg P e c xs).getLast? with
    | none => have := rest_nil hP h; simp [this] at htr
    | some z => exact ⟨z, rfl⟩
  have ⟨hmem, _, hge⟩ := page_last hr hl
  have hz : e z = k := hall z hmem
  have hcnt : (pg P e c xs).countP (e · == k) = P := by
    rw [List.countP_eq_length.2 fun b hb => by simp [hall b hb],
      List.length_take]; omega
  have hdrop : (fromEnd e c xs).drop P ≠ [] := fun h => by
    have := congrArg List.length h; simp at this; omega
  obtain ⟨b, hb⟩ := List.exists_mem_of_ne_nil _ hdrop
  have hbxs : b ∈ xs := (List.mem_filter.1 (List.mem_of_mem_drop hb)).1
  have hsub : (fromEnd e c xs).countP (e · == k) ≤ xs.countP (e · == k) :=
    List.Sublist.countP_le List.filter_sublist
  have hsplit : (fromEnd e c xs).countP (e · == k) =
      (pg P e c xs).countP (e · == k) +
        ((fromEnd e c xs).drop P).countP (e · == k) := by
    rw [← List.countP_append, List.take_append_drop]
  rcases Nat.eq_or_lt_of_le (hge b hb) with heq | hlt
  · have : 0 < ((fromEnd e c xs).drop P).countP (e · == k) :=
      List.countP_pos_iff.2 ⟨b, hb, by simp; omega⟩
    have := hfit.1 k; omega
  · have := hfit.2 k b hbxs (by omega); omega

theorem runScan_complete_aux (hs : Sorted e xs) (hP : 0 < P)
    (hfit : Fits P e xs) :
    ∀ fuel c acc, xs = acc ++ fromEnd e c xs →
      (fromEnd e c xs).length < fuel →
      runScan P e xs fuel c acc = some xs := by
  intro fuel
  induction fuel with
  | zero => intro c acc _ h; omega
  | succ fuel ih =>
    intro c acc hacc hlt
    have hns := no_stall_of_fits (c := c) hs hP hfit
    cases hstep : pageStep P e xs c with
    | done kept d =>
      have ⟨hk, _⟩ := done_refines hs hP hstep
      simp only [runScan, hstep]; rw [hk]; exact congrArg some hacc.symm
    | more kept d =>
      have ⟨_, _, _, _, hsp, hdec⟩ := more_refines hs hstep
      simp only [runScan, hstep]
      exact ih d (acc ++ kept) (by rw [List.append_assoc, ← hsp, ← hacc])
        (by omega)
    | stall => exact absurd hstep hns

-- Bounded completion on a fixed sorted list, even when the final group
-- has exactly `P` entries. `xs.length + 1` pages are enough.
theorem runScan_complete (hs : Sorted e xs) (hP : 0 < P)
    (hfit : Fits P e xs) :
    runScan P e xs (xs.length + 1) 0 [] = some xs := by
  have h0 : fromEnd e 0 xs = xs := List.filter_eq_self.2 fun _ _ => by simp
  exact runScan_complete_aux hs hP hfit _ 0 [] (by simp [h0])
    (by rw [h0]; omega)

end Proofs

-- Objects as (end, start). The final group has exactly `P = 2` objects.
-- The first page splits it, so `pageStep` drops it. Seeking after `15.`
-- returns both, while seeking after `16.` would skip them.
def full : List (Nat × Nat) := [(4, 1), (16, 1), (16, 5)]
example :
    (fromEnd Prod.fst 0 full).take 2 = [(4, 1), (16, 1)] ∧
    pageStep 2 Prod.fst full 0 = .more [(4, 1)] 16 ∧
    afterDot Prod.fst 15 full = [(16, 1), (16, 5)] ∧
    afterDot Prod.fst 16 full = [] ∧
    runScan 2 Prod.fst full 3 0 [] = some full := by decide

-- Every group has size at most `P = 2`. A later end follows the group of
-- exactly 2, so the scan stalls at 16.
example :
    pageStep 2 Prod.fst (full ++ [(256, 17)]) 0 = .more [(4, 1)] 16 ∧
    pageStep 2 Prod.fst (full ++ [(256, 17)]) 16 = .stall ∧
    runScan 2 Prod.fst (full ++ [(256, 17)]) 5 0 [] = none := by decide

end GroupPage

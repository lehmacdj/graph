-- Is the surviving state enough to identify a missing operation?
-- Each history below belongs to one writer and an existing node.
-- Both operations write inline data in action slot 0, no other actions.
-- Tag identity then reduces to the seq. The same non-import clocks,
-- times of the node, names and status fields are fixed in both runs.
namespace LostRange

inductive Content where
  | red | blue | green
  deriving DecidableEq

structure Write where
  seq : Nat
  content : Content
  replaces : List Nat
  deriving DecidableEq

def first (value : Content) : Write := ⟨1, value, []⟩

-- The second operation refers to the tag of the first, not its contents.
def second : Write := ⟨2, .green, [1]⟩

-- In this example every removal lists an earlier write, and neither
-- tag has been killed before its add. There are no uncovered tombstones.
def applyWrite (live : List Write) (w : Write) : List Write :=
  w :: live.filter (fun old => !w.replaces.contains old.seq)

structure Evidence where
  head : Nat
  remaining : List Write
  snapshot : List Write
  deriving DecidableEq

-- The first segment has disappeared. The snapshot was made before loss.
-- Both versions of the missing write are the same size. The backup
-- candidate is the same in both worlds and only holds the first seq.
def observe (lost : Content) : Evidence :=
  let log := [first lost, second]
  ⟨log.length, log.drop 1, log.foldl applyWrite []⟩

theorem indistinguishable :
    observe .red = observe .blue ∧ first .red ≠ first .blue := by
  decide

-- 'true' authorizes publishing the supplied candidate. A refusal or
-- indefinite wait counts as 'false'. No independently retained witness
-- to the missing segment is available.
abbrev Authorize := Evidence → Write → Bool

-- Exclude an unchanged write, which the writer would skip.
def Safe (allow : Authorize) : Prop :=
  ∀ lost candidate, lost ≠ .green → allow (observe lost) candidate = true →
    candidate = first lost

theorem cannot_recover_every_match (allow : Authorize) (safe : Safe allow) :
    allow (observe .red) (first .red) = false := by
  have h := safe .blue (first .red) (by decide)
  rw [← indistinguishable.1] at h
  exact Bool.eq_false_iff.mpr (fun yes => indistinguishable.2 (h yes))

-- Even a successful comparison of reconstructed snapshots accepts the
-- wrong candidate. This is a loss of history, not a different live value.
def matchesSnapshot : Authorize := fun evidence candidate =>
  decide ((candidate :: evidence.remaining).foldl applyWrite [] =
    evidence.snapshot)

example : matchesSnapshot (observe .blue) (first .red) = true := by decide
example : ¬Safe matchesSnapshot := by
  intro safe
  exact indistinguishable.2 (safe .blue (first .red) (by decide) (by decide))

end LostRange

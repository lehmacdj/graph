/-!
No change reaches a bucket without its file, unless a device says so.

The rules are in docs/storage-sync: Uploading in Blobs, and The repair and
Before a graph leaves a bucket in Rebuilding and recovery. Any number of
devices and buckets, and one change that names one file. That covers any
number, since each step does to every change and file what it does to this one
or leaves it alone. Every request is a step of its own, so that other devices
come between an answer and what a device does with it.

Files can disappear from devices, and a backup can come back without its files.
A device can also delete its copy of a file (Removing downloaded files in
Blobs).

Left out: buckets that lose something, for which there is the repair, files
that can't be read, which hold their changes back (so no step), damaged
objects, and that anybody ever does these steps.
-/
namespace Files

variable {Id Place : Type}

structure Device (Place : Type) where
  place : Place
  /-- It has the change. -/
  knows : Prop
  file : Prop
  /-- The bucket has answered that it has the file, or that it lacks it. -/
  there : Prop
  lacks : Prop
  /-- It has looked before it leaves the bucket, and nothing came or went
  since. -/
  looked : Prop

structure World (Id Place : Type) where
  change : Place → Prop
  file : Place → Prop
  /-- When a device sent the change there, it said that the file is missing. -/
  said : Place → Prop
  device : Id → Device Place
  /-- A device has lost the file, or came back without it. -/
  lost : Prop

def World.set [DecidableEq Id] (w : World Id Place) (i : Id)
    (d : Device Place) : World Id Place :=
  { w with device := fun j => if j = i then d else w.device j }

def World.empty (place : Id → Place) : World Id Place :=
  ⟨fun _ => False, fun _ => False, fun _ => False,
    fun i => ⟨place i, False, False, False, False, False⟩, False⟩

/-- look: before a device leaves a bucket, it fetches the file if it lacks it,
or learns that the bucket lacks it, too. ends: after it deletes a copy, it has
to look again. -/
inductive Step [DecidableEq Id] (look ends : Prop) (w : World Id Place) (i : Id) :
    World Id Place → Prop
  | write : Step look ends w i
      (w.set i { w.device i with
        knows := True, file := True, looked := False })
  | ask (knows : (w.device i).knows) : Step look ends w i
      (w.set i { w.device i with
        there := w.file (w.device i).place
        lacks := ¬w.file (w.device i).place })
  | upload (file : (w.device i).file) : Step look ends w i
      { w with file := fun p => w.file p ∨ p = (w.device i).place }
  | send (knows : (w.device i).knows)
      (may : (w.device i).there ∨ (w.device i).lacks ∧ ¬(w.device i).file) :
      Step look ends w i { w with
        change := fun p => w.change p ∨ p = (w.device i).place
        said := fun p => w.said p ∨
          p = (w.device i).place ∧ ¬(w.device i).there }
  | receive (sent : w.change (w.device i).place) : Step look ends w i
      (w.set i { w.device i with knows := True, looked := False })
  | fetch (there : w.file (w.device i).place) : Step look ends w i
      (w.set i { w.device i with file := True })
  | look (found : (w.device i).knows →
      (w.device i).file ∨ (w.device i).lacks) : Step look ends w i
      (w.set i { w.device i with looked := True })
  /-- A move or a merge -/
  | move (p : Place) (looked : look → (w.device i).looked) : Step look ends w i
      (w.set i { w.device i with
        place := p, there := False, lacks := False, looked := False })
  /-- A backup or a copy of another device takes its place. -/
  | copy (j : Id) : Step look ends w i
      (w.set i { w.device j with
        there := False, lacks := False, looked := False })
  | copyWithoutFiles (j : Id) : Step look ends w i
      { w.set i { w.device j with
          file := False, there := False, lacks := False, looked := False } with
        lost := True }
  /-- The device deletes its copy, since the bucket has answered that it has the
  file. -/
  | drop (there : (w.device i).there) : Step look ends w i
      (w.set i { w.device i with
        file := False, looked := (w.device i).looked ∧ ¬ends })
  | lose : Step look ends w i
      { w.set i { w.device i with file := False } with lost := True }

inductive Steps [DecidableEq Id] (look ends : Prop) (w : World Id Place) :
    World Id Place → Prop
  | refl : Steps look ends w w
  | step {t t' : World Id Place} (i : Id) :
    Steps look ends w t → Step look ends t i t' → Steps look ends w t'

/-- Whatever happens to the devices -/
structure Honest (w : World Id Place) : Prop where
  answer : ∀ i, (w.device i).there → w.file (w.device i).place
  sent : ∀ p, w.change p → w.file p ∨ w.said p

theorem honest_step [DecidableEq Id] {look ends : Prop} {w w' : World Id Place}
    {i : Id} (s : Step look ends w i w') (h : Honest w) : Honest w' := by
  obtain ⟨answer, sent⟩ := h
  cases s <;> constructor <;> simp only [World.set] <;> intro x <;>
    grind

/-- **No change is in a bucket without its file, unless the device that sent
it said that the file is missing.** -/
theorem missing_is_said [DecidableEq Id] {look ends : Prop} {place : Id → Place}
    {w : World Id Place} (s : Steps look ends (.empty place) w) (p : Place)
    (sent : w.change p) : w.file p ∨ w.said p := by
  have : Honest w := by
    clear sent
    induction s with
    | refl => constructor <;> simp [World.empty]
    | step _ _ s ih => exact honest_step s ih
  exact this.sent p sent

/-- While no device loses the file -/
structure Whole (w : World Id Place) : Prop where
  answer : ∀ i, (w.device i).there →
    w.file (w.device i).place ∧ ¬(w.device i).lacks
  lacks : ∀ i, (w.device i).lacks → (w.device i).file
  known : ∀ i, (w.device i).knows →
    (w.device i).file ∨ w.file (w.device i).place
  looked : ∀ i, (w.device i).looked → (w.device i).knows → (w.device i).file
  sent : ∀ p, w.change p → w.file p

theorem whole_step [DecidableEq Id] {w w' : World Id Place} {i : Id}
    (s : Step True True w i w') (kept : ¬w'.lost) (h : Whole w) : Whole w' := by
  obtain ⟨answer, lacks, known, looked, sent⟩ := h
  cases s with
  | copyWithoutFiles j => exact absurd trivial kept
  | lose => exact absurd trivial kept
  | _ =>
    constructor <;> simp only [World.set] <;> intro x <;>
      grind

theorem lost_stays [DecidableEq Id] {look ends : Prop} {w w' : World Id Place}
    {i : Id} (s : Step look ends w i w') (h : w.lost) : w'.lost := by
  cases s <;> simp_all [World.set]

/-- **If no device loses the file, every bucket that has the change has the
file,** and each device that has the change has the file or finds it in its
bucket, also after moves and merges. -/
theorem no_file_left_behind [DecidableEq Id] {place : Id → Place}
    {w : World Id Place} (s : Steps True True (.empty place) w)
    (kept : ¬w.lost) : Whole w := by
  induction s with
  | refl => constructor <;> simp [World.empty]
  | step _ _ s ih =>
    exact whole_step s kept (ih (fun h => kept (lost_stays s h)))

/-- **Without the look, a move leaves the file behind,** although nothing is
lost: a device has the change of another one, but not yet the file, and the new
bucket gets the change alone. -/
theorem look_is_needed : ∃ w : World Bool Bool,
    Steps False True (.empty fun _ => false) w ∧ ¬w.lost ∧
    w.change true ∧ ¬w.file true ∧ w.file false := by
  refine ⟨_, .step true (.step true (.step true (.step true (.step false
    (.step false (.step false (.step false .refl .write) (.upload ?_))
    (.ask ?_)) (.send ?_ ?_)) (.receive ?_)) (.move true ?_)) (.ask ?_))
    (.send ?_ ?_), ?_⟩ <;> simp [World.set, World.empty]

/-- **A copy that goes between the look and the move is left behind,** if the
device doesn't look again: the new bucket gets the change alone, and only the
old one has the file. -/
theorem look_ends_with_drop : ∃ w : World Unit Bool,
    Steps True False (.empty fun _ => false) w ∧ ¬w.lost ∧
    w.change true ∧ ¬w.file true ∧ ¬(w.device ()).file ∧ w.file false := by
  refine ⟨_, .step () (.step () (.step () (.step () (.step () (.step ()
    (.step () (.step () .refl .write) (.upload ?_)) (.ask ?_)) (.look ?_))
    (.drop ?_)) (.move true ?_)) (.ask ?_)) (.send ?_ ?_), ?_⟩ <;>
    simp [World.set, World.empty]

end Files

/-!
Which changes the buckets hold, and what each database takes for sent.

A database marks each change that it still has to send (not_sent). The rules
are in docs/storage-sync: Upload and What the bucket lacks in Discovery
and upload, and The repair and Moving a graph in Rebuilding and recovery. The
theorems say that a database never takes a change for sent that its bucket
never got, whatever stops, fails, is copied, goes back or moves. So a change
that is held, not marked and not listed is a loss, a repair marks it again,
and databases that have read a bucket, miss nothing and have nothing to send
hold the same changes. By Graph.lean, they then show the same graph.

Left out: changes that a device lacks but that a change or a status names,
segments that are listed but damaged, when a device finds what is new, changes
that wait or can't be sent, blobs, notices, and whether anybody ever takes
these steps. What is one transaction or one request is one step here. The
sides of a rule that a step assumes are said there.
-/
namespace Sync

variable {Change Id Place : Type}

structure Database (Place Change : Type) where
  /-- The bucket and the graph id that it syncs with -/
  place : Place
  held : Change → Prop
  /-- Marked as not sent -/
  unsent : Change → Prop
  /-- In a segment that this run of the engine has uploaded, while the status
  that announces it isn't accepted yet. This is in memory, not in the file. -/
  sending : Change → Prop
  /-- Downloaded and not stored yet -/
  fetched : Change → Prop

namespace Database

variable (d : Database Place Change)

/-- The user edits. -/
def write (c : Change) : Database Place Change :=
  { d with
    held := fun x => d.held x ∨ x = c
    unsent := fun x => d.unsent x ∨ x = c }

/-- The engine uploads a segment, and may never learn that it did. -/
def send (cs : Change → Prop) : Database Place Change :=
  { d with sending := fun x => d.sending x ∨ cs x }

/-- The bucket accepts the status, and the marks of what was sent go. -/
def accept : Database Place Change :=
  { d with
    unsent := fun x => d.unsent x ∧ ¬d.sending x
    sending := fun _ => False }

def fetch (cs : Change → Prop) : Database Place Change :=
  { d with fetched := fun x => d.fetched x ∨ cs x }

/-- The engine stores what it has downloaded. -/
def store : Database Place Change :=
  { d with
    held := fun x => d.held x ∨ d.fetched x
    fetched := fun _ => False }

/-- The engine stops, crashes, or gives up. Every copy of the file is like
this, too. -/
def stop : Database Place Change :=
  { d with sending := fun _ => False, fetched := fun _ => False }

/-- A move or a merge goes to another place, and everything has to be sent
there. The engine of the old place has stopped. -/
def move (p : Place) : Database Place Change :=
  { d with
    place := p
    unsent := d.held
    sending := fun _ => False
    fetched := fun _ => False }

/-- A repair marks what a listing lacks, and nothing that it has but kept: the
changes whose file is missing or can't be read. -/
def repair (listed kept : Change → Prop) : Database Place Change :=
  { d with unsent := fun x => (d.held x ∨ d.unsent x) ∧ (¬listed x ∨ kept x) }

end Database

/-- The databases are those of all devices, with their copies and backups. -/
structure World (Id Place Change : Type) where
  buckets : Place → Change → Prop
  databases : Id → Database Place Change

/-- What the bucket of a database holds -/
def World.bucket (w : World Id Place Change) (i : Id) : Change → Prop :=
  w.buckets (w.databases i).place

def World.set [DecidableEq Id] (w : World Id Place Change) (i : Id)
    (d : Database Place Change) : World Id Place Change :=
  { w with databases := fun j => if j = i then d else w.databases j }

def World.add (w : World Id Place Change) (p : Place) (cs : Change → Prop) :
    World Id Place Change :=
  { w with buckets := fun q x => w.buckets q x ∨ (q = p ∧ cs x) }

inductive Step [DecidableEq Id] (w : World Id Place Change) :
    World Id Place Change → Prop
  | write (i : Id) (c : Change) : Step w (w.set i ((w.databases i).write c))
  | send (i : Id) (cs : Change → Prop)
      (own : ∀ c, cs c → (w.databases i).unsent c) :
    Step w ((w.set i ((w.databases i).send cs)).add (w.databases i).place cs)
  | accept (i : Id) : Step w (w.set i (w.databases i).accept)
  | fetch (i : Id) (cs : Change → Prop) (there : ∀ c, cs c → w.bucket i c) :
    Step w (w.set i ((w.databases i).fetch cs))
  | store (i : Id) : Step w (w.set i (w.databases i).store)
  | stop (i : Id) : Step w (w.set i (w.databases i).stop)
  /-- A database is copied, backed up, or goes back to an older copy. -/
  | copy (i j : Id) : Step w (w.set i (w.databases j).stop)
  | move (i : Id) (p : Place) : Step w (w.set i ((w.databases i).move p))
  /-- Nothing that was listed has been lost since. -/
  | repair (i : Id) (listed kept : Change → Prop)
      (there : ∀ c, listed c → w.bucket i c) :
    Step w (w.set i ((w.databases i).repair listed kept))
  /-- Somebody copies objects into a bucket, such as from an older copy. -/
  | restore (p : Place) (cs : Change → Prop) : Step w (w.add p cs)

/-- Any number of steps. None of them takes anything out of a bucket. -/
inductive Steps [DecidableEq Id] (w : World Id Place Change) :
    World Id Place Change → Prop
  | refl : Steps w w
  | step {v v' : World Id Place Change} : Steps w v → Step v v' → Steps w v'

/-- The database takes nothing for sent, sending or stored that its bucket
doesn't have. Any world will do, also one after a loss. -/
structure Clean (w : World Id Place Change) (i : Id) : Prop where
  sent : ∀ c, (w.databases i).held c → (w.databases i).unsent c ∨ w.bucket i c
  sending : ∀ c, (w.databases i).sending c → w.bucket i c
  fetched : ∀ c, (w.databases i).fetched c → w.bucket i c

/-- Each condition of Clean after a step of the database k -/
local macro "clean_after" clean:ident i:ident k:ident : tactic => `(tactic|
  (by_cases e : $i = $k <;> constructor <;> intro x <;>
    have := ($clean).sent x <;> have := ($clean).sending x <;>
    have := ($clean).fetched x <;>
    simp_all [World.set, World.add, World.bucket, Database.write,
      Database.send, Database.accept, Database.fetch, Database.store,
      Database.stop, Database.move, Database.repair] <;>
    grind))

/-- Without a loss, a clean database stays clean, unless one that isn't takes
its place, such as an older copy that no repair has looked at since. -/
theorem clean_step [DecidableEq Id] {w w' : World Id Place Change}
    (s : Step w w') {i : Id} (clean : Clean w i) :
    Clean w' i ∨ ∃ j, ¬Clean w j ∧ w'.databases i = (w.databases j).stop := by
  cases s
  case copy k j =>
    by_cases other : Clean w j
    · left
      by_cases e : i = k
      · constructor <;> intro x <;> have := other.sent x <;>
          simp_all [World.set, World.bucket, Database.stop]
      · clean_after clean i k
    · by_cases e : i = k
      · exact .inr ⟨j, other, by simp [World.set, e]⟩
      · left
        clean_after clean i k
  all_goals left
  case write k _ => clean_after clean i k
  case send k _ _ => clean_after clean i k
  case accept k => clean_after clean i k
  case fetch k _ _ => clean_after clean i k
  case store k => clean_after clean i k
  case stop k => clean_after clean i k
  case move k _ => clean_after clean i k
  case repair k _ _ _ => clean_after clean i k
  case restore p _ => clean_after clean i i

def World.empty (p : Place) : World Id Place Change :=
  ⟨fun _ _ => False, fun _ =>
    ⟨p, fun _ => False, fun _ => False, fun _ => False, fun _ => False⟩⟩

/-- As long as no bucket has lost anything, every database is clean, whatever
was copied, went back or moved. -/
theorem always_clean [DecidableEq Id] {p : Place}
    {w : World Id Place Change} (s : Steps (.empty p) w) (i : Id) :
    Clean w i := by
  induction s generalizing i with
  | refl => constructor <;> simp [World.empty]
  | step _ s ih =>
    exact (clean_step s (ih i)).resolve_right (fun ⟨j, bad, _⟩ => bad (ih j))

/-- A database never lets go of a change, unless a copy or a backup takes its
place. -/
theorem held_stays [DecidableEq Id] {w w' : World Id Place Change}
    (s : Step w w') (i : Id) :
    (∀ c, (w.databases i).held c → (w'.databases i).held c) ∨
      ∃ j, w'.databases i = (w.databases j).stop := by
  cases s
  case copy k j =>
    by_cases e : i = k
    · exact .inr ⟨j, by simp [World.set, e]⟩
    · left
      simp [World.set, e]
  case restore => exact .inl fun _ h => h
  all_goals
    left
    intro c
    simp only [World.set, World.add, Database.write, Database.send,
      Database.accept, Database.fetch, Database.store, Database.stop,
      Database.move, Database.repair]
    grind

/-- **A move or a merge brings everything along:** if the database had read its
old bucket, then once it has nothing to send, its new bucket has every change
that the old one had when it left. -/
theorem move_brings_everything {w w' : World Id Place Change} {i : Id}
    (read : ∀ c, w.bucket i c → (w.databases i).held c)
    (kept : ∀ c, (w.databases i).held c → (w'.databases i).held c)
    (clean : Clean w' i) (nothing : ∀ c, ¬(w'.databases i).unsent c)
    (c : Change) (old : w.bucket i c) : w'.bucket i c :=
  (clean.sent c (kept c (read c old))).resolve_left (nothing c)

/-- What the database would report after a listing, of what it holds -/
def Reports (w : World Id Place Change) (i : Id) (listed : Change → Prop)
    (c : Change) : Prop :=
  (w.databases i).held c ∧ ¬(w.databases i).unsent c ∧ ¬listed c

/-- **No false report.** If no bucket has lost anything, a listing that begins
now has every change that the database now takes for sent. So what is reported
is what one listing lacked, and one that began after it lacks, too. -/
theorem no_false_report [DecidableEq Id] {p : Place}
    {w : World Id Place Change} (s : Steps (.empty p) w) (i : Id)
    (listed : Change → Prop) (whole : ∀ c, w.bucket i c → listed c)
    (c : Change) : ¬Reports w i listed c := by
  have := (always_clean s i).sent c
  have := whole c
  unfold Reports
  grind

/-- One listing isn't enough: a change can be written, sent and accepted
after the listing passed its log. -/
theorem one_listing_fails : ∃ (w : World Unit Unit Unit)
    (listed : Unit → Prop), Steps (.empty ()) w ∧
    (∀ c, (World.empty () : World Unit Unit Unit).bucket () c → listed c) ∧
    Reports w () listed () := by
  refine ⟨_, fun _ => False, .step (.step (.step .refl (.write () ()))
    (.send () (fun _ => True) ?_)) (.accept ()), ?_, ?_⟩ <;>
    simp [World.empty, World.bucket, World.set, World.add, Reports,
      Database.write, Database.send, Database.accept]

/-- **A repair makes any database clean,** whatever was lost before, if nothing
is left of an upload or a download from before the loss. By clean_step, it
stays clean while nothing else is lost and no older copy replaces it. -/
theorem repair_cleans [DecidableEq Id] (w : World Id Place Change) (i : Id)
    (listed kept : Change → Prop) (there : ∀ c, listed c → w.bucket i c)
    (sending : ∀ c, (w.databases i).sending c → w.bucket i c)
    (fetched : ∀ c, (w.databases i).fetched c → w.bucket i c) :
    Clean (w.set i ((w.databases i).repair listed kept)) i := by
  constructor <;> intro c <;> have := there c <;> have := sending c <;>
    have := fetched c <;>
    simp_all [World.set, World.bucket, Database.repair] <;> grind

/-- A download from before the loss that is stored after the repair takes the
lost change for sent again. -/
theorem old_download_undoes_repair : ∃ (w : World Unit Unit Unit)
    (none : Unit → Prop),
    Clean (w.set () ((w.databases ()).stop.repair none none)) () ∧
    ¬Clean (w.set () ((w.databases ()).repair none none).store) () := by
  refine ⟨⟨fun _ _ => False, fun _ => ⟨(), fun _ => False, fun _ => False,
    fun _ => False, fun _ => True⟩⟩, fun _ => False, ?_, fun h => ?_⟩
  · constructor <;>
      simp [World.set, World.bucket, Database.stop, Database.repair]
  · have := h.sent ()
    simp [World.set, World.bucket, Database.store, Database.repair] at this

/-- **A device whose database has no mark, and of which a listing reports
nothing, holds no change that its bucket lacks,** whatever was lost or copied
before. So it can be retired, and erased. -/
theorem retired_leaves_no_change {w : World Id Place Change} {i : Id}
    {listed : Change → Prop} (there : ∀ c, listed c → w.bucket i c)
    (nothing : ∀ c, ¬(w.databases i).unsent c)
    (unreported : ∀ c, ¬Reports w i listed c) (c : Change)
    (held : (w.databases i).held c) : w.bucket i c := by
  have := there c
  have := nothing c
  have := unreported c
  unfold Reports at *
  grind

/-- The database is clean, has nothing to send, and has read its bucket. -/
structure Settled (w : World Id Place Change) (i : Id) : Prop where
  clean : Clean w i
  nothing : ∀ c, ¬(w.databases i).unsent c
  read : ∀ c, w.bucket i c → (w.databases i).held c

/-- **Settled databases of one place hold the same changes,** those of the
bucket. -/
theorem settled_agree {w : World Id Place Change} {i j : Id}
    (hi : Settled w i) (hj : Settled w j)
    (same : (w.databases i).place = (w.databases j).place) (c : Change) :
    ((w.databases i).held c ↔ w.bucket i c) ∧
      ((w.databases i).held c ↔ (w.databases j).held c) := by
  have := hi.clean.sent c
  have := hi.nothing c
  have := hi.read c
  have := hj.clean.sent c
  have := hj.nothing c
  have := hj.read c
  simp only [World.bucket, same] at *
  grind

end Sync

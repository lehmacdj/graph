import Lean.Data.Json
/-!
The state of a graph, and how a device computes it.

The rules are those of docs/storage-sync-next: Merge semantics, and The steps
and Tombstones in Writing and applying changes. The first part says what a set
of changes amounts to, without any order. The second part is the procedure
that a device follows, change by change, with its tables and tombstones. The
theorems say that it computes just that, whatever arrives in whatever order
and however often. The program at the end runs the procedure on test vectors,
so that the definitions here can be compared with the other models and the
stores.

Left out: the clock of the device, the order in which versions are listed,
labels and their twins, bytes without an id (which have no effect), and which
changes a program writes.
-/
namespace Graph

/-! ## Changes -/

abbrev Node := String

/-- The time of a change, or of a node -/
structure Stamp where
  wall : Int
  counter : Nat
  deriving DecidableEq

/-- What one action created: the id of its change, and its index there -/
structure Tag where
  change : String
  index : Nat
  deriving DecidableEq

inductive Content
  | deletion
  | bytes (hash : String) (size : Nat)
  deriving DecidableEq

inductive Fact
  | edge (source label sink : Node)
  | node (node : Node)
  | data (node : Node) (content : Content)
  deriving DecidableEq

inductive Action
  | addEdge (source label sink : Node)
  | removeEdge (source label sink : Node) (removed : List Tag)
  | addNode (node : Node) (created : Option Stamp)
  | removeNode (node : Node) (removed : List Tag)
  | setData (node : Node) (content : Content) (replaces : List Tag)

structure Change where
  id : String
  time : Stamp
  isImport : Bool
  actions : List Action

/-- The tags that an action lists. It kills them wherever they are. -/
def Action.kills : Action → List Tag
  | .removeEdge _ _ _ tags | .removeNode _ tags | .setData _ _ tags => tags
  | _ => []

/-- What an action creates under its own tag -/
def Action.fact : Action → Option Fact
  | .addEdge s l o => some (.edge s l o)
  | .addNode n _ => some (.node n)
  | .setData n c _ => some (.data n c)
  | _ => none

def Action.touches (n : Node) : Action → Bool
  | .addEdge s _ o | .removeEdge s _ o _ => s == n || o == n
  | .addNode m _ | .removeNode m _ | .setData m _ _ => m == n

/-- No action lists its own tag, or that of a later action (Tags and lists of
tags). A change that does is invalid. -/
def Change.Valid (c : Change) : Prop :=
  ∀ (i : Nat) (a : Action), c.actions[i]? = some a →
    ∀ t ∈ a.kills, t.change = c.id → t.index < i

/-! ## What a set of changes amounts to

A set is given as a list, and only membership counts. -/

def Created (cs : List Change) (t : Tag) (f : Fact) : Prop :=
  ∃ c ∈ cs, c.id = t.change ∧
    ∃ a, c.actions[t.index]? = some a ∧ a.fact = some f

def Killed (cs : List Change) (t : Tag) : Prop :=
  ∃ c ∈ cs, ∃ a ∈ c.actions, t ∈ a.kills

/-- A fact is live while its action has been applied and nothing kills it. No
time is in that, so what exists doesn't depend on the clock. -/
def Live (cs : List Change) (t : Tag) (f : Fact) : Prop :=
  Created cs t f ∧ ¬Killed cs t

def Stamp.le (a b : Stamp) : Bool :=
  a.wall < b.wall || (a.wall == b.wall && a.counter ≤ b.counter)

def Stamp.ge (a b : Stamp) : Bool := b.le a

def clamp (t : Stamp) (c : Change) : Stamp := if t.le c.time then t else c.time

/-- The creation times that a change gives for a node -/
def Change.creations (c : Change) (n : Node) : List Stamp :=
  c.actions.flatMap fun
    | .addNode m (some t) => if m = n then [clamp t c] else []
    | .addNode m none => if m = n ∧ ¬c.isImport then [c.time] else []
    | _ => []

/-- The modification times that a change gives for a node -/
def Change.modifications (c : Change) (n : Node) : List Stamp :=
  (if ¬c.isImport ∧ c.actions.any (·.touches n) then [c.time] else []) ++
    c.actions.flatMap fun
      | .addNode m (some t) => if m = n then [clamp t c] else []
      | _ => []

/-- The best of the times that p holds for, or none if there are none -/
def IsBest (better : Stamp → Stamp → Bool) (p : Stamp → Prop) :
    Option Stamp → Prop
  | none => ∀ t, ¬p t
  | some t => p t ∧ ∀ u, p u → better t u

def IsCreated (cs : List Change) (n : Node) : Option Stamp → Prop :=
  IsBest Stamp.le fun t => ∃ c ∈ cs, t ∈ c.creations n

def IsModified (cs : List Change) (n : Node) : Option Stamp → Prop :=
  IsBest Stamp.ge fun t => ∃ c ∈ cs, t ∈ c.modifications n

/-! ## What a device does -/

structure Store where
  /-- The live facts: the tables edge, node and data -/
  rows : List (Tag × Fact)
  tombstones : List Tag
  /-- The changes that were applied or are invalid (states 3 and 4) -/
  done : List String
  created : Node → Option Stamp
  modified : Node → Option Stamp

def Store.empty : Store := ⟨[], [], [], fun _ => none, fun _ => none⟩

/-- One action of the change with this id -/
def Store.act (s : Store) (id : String) (index : Nat) (a : Action) : Store :=
  let rows := s.rows.filter (·.1 ∉ a.kills)
  let tombstones := s.tombstones ++
    a.kills.filter fun t => t.change ∉ s.done ∧ t.change ≠ id
  { s with
    tombstones
    rows := match a.fact with
      | some f => if ⟨id, index⟩ ∈ tombstones then rows
          else (⟨id, index⟩, f) :: rows
      | none => rows }

def Store.actAll (s : Store) (id : String) : Nat → List Action → Store
  | _, [] => s
  | i, a :: as => (s.act id i a).actAll id (i + 1) as

def pick (better : Stamp → Stamp → Bool) (s : Option Stamp) (t : Stamp) :
    Option Stamp :=
  match s with
  | none => some t
  | some s => if better s t then some s else some t

/-- A change that was decided never needs its tombstones again. -/
def Store.finish (s : Store) (id : String) : Store :=
  { s with
    tombstones := s.tombstones.filter (·.change ≠ id)
    done := id :: s.done }

def Store.apply (s : Store) (c : Change) : Store :=
  let s := (s.actAll c.id 0 c.actions).finish c.id
  { s with
    created := fun n => (c.creations n).foldl (pick Stamp.le) (s.created n)
    modified := fun n =>
      (c.modifications n).foldl (pick Stamp.ge) (s.modified n) }

/-- What a device finds in a segment. One that waits for a newer program has
no effect, and arrives again once the program knows it. -/
inductive Arrival
  | valid (change : Change)
  | invalid (id : String)
  | waits (id : String)

def Store.receive (s : Store) : Arrival → Store
  | .valid c => if c.id ∈ s.done then s else s.apply c
  | .invalid id => if id ∈ s.done then s else s.finish id
  | .waits _ => s

def receiveAll (as : List Arrival) : Store := as.foldl Store.receive .empty

/-! ## The device computes what the set amounts to -/

/-- The changes among the arrivals -/
def changes (as : List Arrival) : List Change :=
  as.filterMap fun | .valid c => some c | _ => none

def Decided (as : List Arrival) (id : String) : Prop :=
  (∃ c, .valid c ∈ as ∧ c.id = id) ∨ .invalid id ∈ as

/-- Equal ids mean equal bytes, and every program judges the same bytes in the
same way, unless it waits for a newer one. -/
structure Consistent (as : List Arrival) : Prop where
  valid : ∀ c, .valid c ∈ as → c.Valid
  one : ∀ c d, .valid c ∈ as → .valid d ∈ as → c.id = d.id → c = d
  apart : ∀ c, .valid c ∈ as → .invalid c.id ∉ as

/-- The store holds what the changes amount to. -/
structure Holds (s : Store) (cs : List Change) (done : String → Prop) :
    Prop where
  rows : ∀ t f, (t, f) ∈ s.rows ↔ Live cs t f
  tombstones : ∀ t, t ∈ s.tombstones ↔ Killed cs t ∧ ¬done t.change
  done : ∀ id, id ∈ s.done ↔ done id
  created : ∀ n, IsCreated cs n (s.created n)
  modified : ∀ n, IsModified cs n (s.modified n)

theorem mem_changes {as : List Arrival} {c : Change} :
    c ∈ changes as ↔ .valid c ∈ as := by
  simp only [changes, List.mem_filterMap]
  constructor
  · rintro ⟨a, ha, h⟩
    cases a <;> simp_all
  · exact fun h => ⟨_, h, rfl⟩

/-- After some actions of a change, whose id is new -/
structure Midway (s s' : Store) (id : String) (acts : List Action) :
    Prop where
  rows : ∀ t f, (t, f) ∈ s'.rows ↔
    ((t, f) ∈ s.rows ∨ (t.change = id ∧ t ∉ s.tombstones ∧
      ∃ a, acts[t.index]? = some a ∧ a.fact = some f)) ∧
    ¬∃ a ∈ acts, t ∈ a.kills
  tombstones : ∀ t, t ∈ s'.tombstones ↔ t ∈ s.tombstones ∨
    ((∃ a ∈ acts, t ∈ a.kills) ∧ t.change ∉ s.done ∧ t.change ≠ id)
  done : s'.done = s.done
  created : s'.created = s.created
  modified : s'.modified = s.modified

theorem Midway.act {s s' : Store} {id : String} {acts : List Action}
    (h : Midway s s' id acts) (a : Action)
    (valid : ∀ t ∈ a.kills, t.change = id → t.index < acts.length)
    (before : ∀ (i : Nat) (b : Action), acts[i]? = some b →
      ∀ t ∈ b.kills, t.change = id → t.index < i) :
    Midway s (s'.act id acts.length a) id (acts ++ [a]) := by
  have own : ¬∃ b ∈ acts ++ [a], (⟨id, acts.length⟩ : Tag) ∈ b.kills := by
    rintro ⟨b, hb, ht⟩
    rcases List.mem_append.1 hb with hb | hb
    · obtain ⟨i, hi, e⟩ := List.mem_iff_getElem.1 hb
      exact Nat.lt_asymm hi (before i b (by simp [hi, e]) _ ht rfl)
    · simp only [List.mem_singleton] at hb
      exact Nat.lt_irrefl _ (valid _ (hb ▸ ht) rfl)
  refine ⟨?_, ?_, h.done, h.created, h.modified⟩
  · intro t f
    have next : (∃ b, (acts ++ [a])[t.index]? = some b ∧ b.fact = some f) ↔
        (∃ b, acts[t.index]? = some b ∧ b.fact = some f) ∨
          (t.index = acts.length ∧ a.fact = some f) := by
      rcases Nat.lt_trichotomy t.index acts.length with lt | eq | gt
      · simp [List.getElem?_append_left lt]
        omega
      · simp [eq]
      · have : (acts ++ [a])[t.index]? = none := by simp; omega
        have : acts[t.index]? = none := by simp; omega
        simp_all
        omega
    have mine : t = ⟨id, acts.length⟩ ↔
        t.change = id ∧ t.index = acts.length := by
      cases t
      simp
    have kills : (∃ b ∈ acts ++ [a], t ∈ b.kills) ↔
        (∃ b ∈ acts, t ∈ b.kills) ∨ t ∈ a.kills := by grind
    have dead : (⟨id, acts.length⟩ : Tag) ∈ (s'.act id acts.length a).tombstones
        ↔ ⟨id, acts.length⟩ ∈ s.tombstones := by
      simp [Store.act, h.tombstones]
    rw [next, kills]
    cases fact : a.fact with
    | none =>
      simp only [Store.act, fact, List.mem_filter, h.rows]
      grind
    | some g =>
      by_cases tomb : (⟨id, acts.length⟩ : Tag) ∈ s.tombstones
      · have : (s'.act id acts.length a).rows =
            s'.rows.filter (·.1 ∉ a.kills) := by
          have := dead.2 tomb
          simp only [Store.act] at this ⊢
          simp only [fact, if_pos this]
        rw [this]
        simp only [List.mem_filter, h.rows]
        grind
      · have : (s'.act id acts.length a).rows = (⟨id, acts.length⟩, g) ::
            s'.rows.filter (·.1 ∉ a.kills) := by
          have := mt dead.1 tomb
          simp only [Store.act] at this ⊢
          simp only [fact, if_neg this]
        rw [this]
        simp only [List.mem_cons, List.mem_filter, h.rows, Prod.mk.injEq]
        grind
  · intro t
    simp only [Store.act, List.mem_append, List.mem_filter, h.tombstones,
      h.done]
    grind

theorem midway_all (s : Store) (id : String) (acts rest : List Action)
    (s' : Store) (h : Midway s s' id acts)
    (valid : ∀ (i : Nat) (b : Action), (acts ++ rest)[i]? = some b →
      ∀ t ∈ b.kills, t.change = id → t.index < i) :
    Midway s (s'.actAll id acts.length rest) id (acts ++ rest) := by
  induction rest generalizing acts s' with
  | nil => simpa [Store.actAll] using h
  | cons a rest ih =>
    have step := h.act a (valid acts.length a (by simp)) fun i b hb =>
      valid i b (by
        have := (List.getElem?_eq_some_iff.1 hb).1
        rw [List.getElem?_append_left this]
        exact hb)
    have := ih (acts ++ [a]) _ step (by simpa using valid)
    simpa [Store.actAll] using this

/-! ### Times -/

theorem le_total (a b : Stamp) : a.le b = false → b.le a = true := by
  simp only [Stamp.le, Bool.or_eq_false_iff, Bool.and_eq_false_iff,
    Bool.or_eq_true, Bool.and_eq_true, decide_eq_true_eq,
    decide_eq_false_iff_not, beq_iff_eq, beq_eq_false_iff_ne]
  omega

theorem le_trans {a b c : Stamp} : a.le b → b.le c → a.le c := by
  simp only [Stamp.le, Bool.or_eq_true, Bool.and_eq_true,
    decide_eq_true_eq, beq_iff_eq]
  omega

theorem le_antisymm {a b : Stamp} : a.le b → b.le a → a = b := by
  cases a
  cases b
  simp only [Stamp.le, Bool.or_eq_true, Bool.and_eq_true,
    decide_eq_true_eq, beq_iff_eq, Stamp.mk.injEq]
  omega

/-- What both orders of times have in common -/
structure Order (better : Stamp → Stamp → Bool) : Prop where
  total : ∀ a b, better a b = false → better b a = true
  trans : ∀ {a b c}, better a b → better b c → better a c
  antisymm : ∀ {a b}, better a b → better b a → a = b

theorem order_le : Order Stamp.le := ⟨le_total, le_trans, le_antisymm⟩

theorem order_ge : Order Stamp.ge :=
  ⟨fun a b h => le_total b a h, fun h i => le_trans i h,
    fun h i => le_antisymm i h⟩

theorem Order.refl {better} (o : Order better) (a : Stamp) : better a a := by
  cases h : better a a
  · exact h ▸ o.total a a h
  · rfl

theorem Order.pick {better} (o : Order better) {p : Stamp → Prop}
    {s : Option Stamp} (h : IsBest better p s) (t : Stamp) :
    IsBest better (fun u => p u ∨ u = t) (pick better s t) := by
  have := o.refl t
  cases s with
  | none => simp_all [IsBest, Graph.pick]
  | some s =>
    obtain ⟨ps, best⟩ := h
    simp only [Graph.pick]
    split
    · exact ⟨.inl ps, by grind⟩
    · rename_i worse
      have better := o.total _ _ (by simpa using worse)
      refine ⟨.inr rfl, fun u hu => ?_⟩
      rcases hu with hu | rfl
      · exact o.trans better (best u hu)
      · exact this

theorem IsBest.congr {better} {p q : Stamp → Prop} {s : Option Stamp}
    (h : IsBest better p s) (e : ∀ t, p t ↔ q t) : IsBest better q s := by
  have : p = q := funext fun t => propext (e t)
  exact this ▸ h

theorem Order.foldl {better} (o : Order better) {p : Stamp → Prop}
    {s : Option Stamp} (h : IsBest better p s) (ts : List Stamp) :
    IsBest better (fun u => p u ∨ u ∈ ts) (ts.foldl (Graph.pick better) s) := by
  induction ts generalizing p s with
  | nil => exact h.congr (by simp)
  | cons t ts ih => exact (ih (o.pick h t)).congr (by simp [or_assoc])

theorem Order.unique {better} (o : Order better) {p : Stamp → Prop}
    {s t : Option Stamp} (hs : IsBest better p s) (ht : IsBest better p t) :
    s = t := by
  cases s <;> cases t <;> simp_all [IsBest]
  exact o.antisymm (hs.2 _ ht.1) (ht.2 _ hs.1)

/-! ### Changes in any order -/

theorem Holds.empty : Holds .empty [] fun _ => False := by
  constructor <;>
    simp [Store.empty, Live, Created, Killed, IsCreated, IsModified, IsBest]

theorem Holds.apply {s : Store} {cs : List Change} {done : String → Prop}
    (h : Holds s cs done) (c : Change) (valid : c.Valid)
    (new : ¬done c.id) (known : ∀ d ∈ cs, done d.id) :
    Holds (s.apply c) (c :: cs) fun id => id = c.id ∨ done id := by
  have m : Midway s (s.actAll c.id 0 c.actions) c.id c.actions := by
    have := midway_all s c.id [] c.actions s
      ⟨by simp, by simp, rfl, rfl, rfl⟩ (by simpa [Change.Valid] using valid)
    simpa using this
  have other : ∀ d ∈ cs, d.id ≠ c.id := fun d hd e => new (e ▸ known d hd)
  have created : ∀ t f, Created (c :: cs) t f ↔ Created cs t f ∨
      (t.change = c.id ∧ ∃ a, c.actions[t.index]? = some a ∧
        a.fact = some f) := by
    intro t f
    simp only [Created, List.mem_cons, exists_eq_or_imp]
    grind
  have killed : ∀ t, Killed (c :: cs) t ↔ Killed cs t ∨
      ∃ a ∈ c.actions, t ∈ a.kills := by
    intro t
    simp only [Killed, List.mem_cons, exists_eq_or_imp]
    grind
  refine ⟨?_, ?_, ?_, ?_, ?_⟩
  · intro t f
    simp only [Store.apply, Store.finish, m.rows, h.rows, Live, created,
      killed, h.tombstones]
    grind [Created]
  · intro t
    simp only [Store.apply, Store.finish, List.mem_filter, m.tombstones,
      h.tombstones, killed, h.done]
    grind
  · intro id
    simp [Store.apply, Store.finish, m.done, h.done]
  · intro n
    simp only [Store.apply, Store.finish, m.created]
    exact (order_le.foldl (h.created n) _).congr (by simp [or_comm])
  · intro n
    simp only [Store.apply, Store.finish, m.modified]
    exact (order_ge.foldl (h.modified n) _).congr (by simp [or_comm])

/-- An invalid change has no effect, except that its tags never exist. -/
theorem Holds.finish {s : Store} {cs : List Change} {done : String → Prop}
    (h : Holds s cs done) (id : String) :
    Holds (s.finish id) cs fun other => other = id ∨ done other := by
  refine ⟨h.rows, fun t => ?_, fun other => ?_, h.created, h.modified⟩
  · simp only [Store.finish, List.mem_filter, h.tombstones]
    grind
  · simp [Store.finish, h.done]

/-- Only membership counts. -/
theorem Holds.congr {s : Store} {cs ds : List Change} {p q : String → Prop}
    (h : Holds s cs p) (same : ∀ c, c ∈ cs ↔ c ∈ ds) (e : ∀ id, p id ↔ q id) :
    Holds s ds q := by
  obtain ⟨rows, tombstones, done, created, modified⟩ := h
  constructor <;>
    simp_all only [Live, Created, Killed, IsCreated, IsModified] <;> grind

theorem receive_holds {s : Store} {as : List Arrival} (a : Arrival)
    (ok : Consistent (as ++ [a])) (h : Holds s (changes as) (Decided as)) :
    Holds (s.receive a) (changes (as ++ [a])) (Decided (as ++ [a])) := by
  have known : ∀ d ∈ changes as, Decided as d.id := fun d hd =>
    .inl ⟨d, mem_changes.1 hd, rfl⟩
  cases a with
  | valid c =>
    simp only [Store.receive]
    split
    · rename_i seen
      have seen := (h.done _).1 seen
      have here : .valid c ∈ as := by
        rcases seen with ⟨d, hd, e⟩ | bad
        · exact ok.one d c (by simp [hd]) (by simp) e ▸ hd
        · exact absurd (List.mem_append_left _ bad) (ok.apart c (by simp))
      refine h.congr (fun d => ?_) fun id => ?_
      · simp only [mem_changes, List.mem_append, List.mem_singleton]
        grind
      · simp only [Decided, List.mem_append, List.mem_singleton]
        grind
    · rename_i new
      have new := mt (h.done _).2 new
      refine (h.apply c (ok.valid c (by simp)) new known).congr
        (fun d => ?_) fun id => ?_
      · simp only [mem_changes, List.mem_cons, List.mem_append,
          Arrival.valid.injEq]
        grind
      · simp only [Decided, List.mem_append, List.mem_singleton]
        grind
  | invalid id =>
    simp only [Store.receive]
    split
    · refine h.congr (fun d => ?_) fun other => ?_
      · simp [mem_changes]
      · rename_i seen
        have seen := (h.done _).1 seen
        have : Arrival.invalid id ∈ as := by
          rcases seen with ⟨d, hd, e⟩ | bad
          · exact absurd (by simp [e]) (ok.apart d (by simp [hd]))
          · exact bad
        simp only [Decided, List.mem_append, List.mem_singleton]
        grind
    · refine (h.finish id).congr (fun d => ?_) fun other => ?_
      · simp [mem_changes]
      · simp only [Decided, List.mem_append, List.mem_singleton]
        grind
  | waits id =>
    refine h.congr (fun d => ?_) fun other => ?_
    · simp [mem_changes]
    · simp [Decided]

/-- **The device computes what the set of its changes amounts to,** whatever
arrives, in whatever order, and however often. -/
theorem receiveAll_holds (as : List Arrival) (ok : Consistent as) :
    Holds (receiveAll as) (changes as) (Decided as) := by
  rw [← List.reverse_reverse as] at ok ⊢
  generalize as.reverse = bs at ok ⊢
  induction bs with
  | nil => exact Holds.empty.congr (by simp [changes]) (by simp [Decided])
  | cons a bs ih =>
    rw [List.reverse_cons] at ok ⊢
    have before : Consistent bs.reverse :=
      ⟨fun c hc => ok.valid c (List.mem_append_left _ hc),
        fun c d hc hd => ok.one c d (List.mem_append_left _ hc)
          (List.mem_append_left _ hd),
        fun c hc bad => ok.apart c (List.mem_append_left _ hc)
          (List.mem_append_left _ bad)⟩
    simpa [receiveAll] using receive_holds a ok (ih before)

/-- **Devices that hold the same changes show the same graph,** also if one of
them had to wait for a newer program first. The order of rows may differ. -/
theorem convergence {as bs : List Arrival} (ok : Consistent as)
    (ok' : Consistent bs) (same : ∀ c, .valid c ∈ as ↔ .valid c ∈ bs) :
    (∀ row, row ∈ (receiveAll as).rows ↔ row ∈ (receiveAll bs).rows) ∧
      (receiveAll as).created = (receiveAll bs).created ∧
      (receiveAll as).modified = (receiveAll bs).modified := by
  have h := receiveAll_holds as ok
  have h' := (receiveAll_holds bs ok').congr (ds := changes as)
    (q := Decided bs) (by simp [mem_changes, same]) (by simp)
  exact ⟨fun ⟨t, f⟩ => (h.rows t f).trans (h'.rows t f).symm,
    funext fun n => order_le.unique (h.created n) (h'.created n),
    funext fun n => order_ge.unique (h.modified n) (h'.modified n)⟩

/-- The hypotheses can hold: a removal arrives before what it removes. -/
example : Consistent [
    .valid ⟨"b", ⟨1, 0⟩, false, [.removeNode "n" [⟨"a", 0⟩]]⟩,
    .valid ⟨"a", ⟨0, 0⟩, false, [.addNode "n" none]⟩] := by
  constructor
  · intro c hc i a ha
    simp at hc
    rcases hc with rfl | rfl <;> cases i <;> simp_all [Action.kills]
    all_goals (subst ha; simp)
  · intro c d hc hd e
    simp at hc hd
    rcases hc with rfl | rfl <;> rcases hd with rfl | rfl <;> simp_all
  · simp

/-! ## Reading a graph

Which nodes exist and what data they have is read from the live facts, so it is
the same wherever these are. -/

def origin : Node := "000000000000"

/-- Whether a live fact makes the node exist. A deletion doesn't. -/
def Fact.keeps (n : Node) : Fact → Bool
  | .edge s l o => s == n || l == n || o == n
  | .node m => m == n
  | .data m (.bytes _ _) => m == n
  | .data _ .deletion => false

def Exists (cs : List Change) (n : Node) : Prop :=
  n = origin ∨ ∃ t f, Live cs t f ∧ f.keeps n

/-- What tells contents apart: the hash alone, or none for a deletion -/
def Content.hash : Content → Option String
  | .deletion => none
  | .bytes hash _ => some hash

/-- One of the contents of the node. Equal contents of several versions are
one. -/
def HasContent (cs : List Change) (n : Node) (h : Option String) : Prop :=
  ∃ t c, Live cs t (.data n c) ∧ c.hash = h

/-- What a node's data is read as -/
inductive Value
  | noData
  | content (hash : String)
  | conflict
  deriving DecidableEq

/-- The table of Node data in Merge semantics -/
def IsValue (cs : List Change) (n : Node) : Value → Prop
  | .noData => ∀ h, HasContent cs n h → h = none
  | .content hash => ∀ h, HasContent cs n h ↔ h = some hash
  | .conflict => ∃ h i, h ≠ i ∧ HasContent cs n h ∧ HasContent cs n i

def Store.exists (s : Store) (n : Node) : Bool :=
  n == origin || s.rows.any (·.2.keeps n)

def Store.contents (s : Store) (n : Node) : List (Option String) :=
  s.rows.filterMap fun
    | (_, .data m c) => if m = n then some c.hash else none
    | _ => none

def Store.value (s : Store) (n : Node) : Value :=
  match s.contents n with
  | [] => .noData
  | h :: others =>
    if others.any (· ≠ h) then .conflict
    else match h with
      | none => .noData
      | some hash => .content hash

theorem Holds.exists {s : Store} {cs : List Change} {done : String → Prop}
    (h : Holds s cs done) (n : Node) : s.exists n ↔ Exists cs n := by
  simp only [Store.exists, Exists, Bool.or_eq_true, beq_iff_eq, List.any_eq_true,
    Prod.exists, h.rows]

theorem Holds.contents {s : Store} {cs : List Change} {done : String → Prop}
    (h : Holds s cs done) (n : Node) (c : Option String) :
    c ∈ s.contents n ↔ HasContent cs n c := by
  simp only [Store.contents, List.mem_filterMap, HasContent, ← h.rows]
  constructor
  · rintro ⟨⟨t, f⟩, hr, e⟩
    cases f <;> simp at e
    obtain ⟨rfl, rfl⟩ := e
    exact ⟨t, _, hr, rfl⟩
  · rintro ⟨t, d, hr, rfl⟩
    exact ⟨_, hr, by simp⟩

theorem Holds.value {s : Store} {cs : List Change} {done : String → Prop}
    (h : Holds s cs done) (n : Node) : IsValue cs n (s.value n) := by
  have mem := h.contents n
  unfold Store.value
  cases e : s.contents n with
  | nil => simp [IsValue, ← mem, e]
  | cons first others =>
    simp only
    split
    · rename_i differs
      simp only [List.any_eq_true, decide_eq_true_eq] at differs
      obtain ⟨other, ho, ne⟩ := differs
      exact ⟨other, first, ne, (mem _).1 (by simp [e, ho]),
        (mem _).1 (by simp [e])⟩
    · rename_i same
      have same : ∀ h ∈ others, h = first := by simpa using same
      cases first <;> simp only [IsValue, ← mem, e, List.mem_cons] <;> grind

/-- **Unions.** In two histories put together, a fact stays unless a change of
either lists its tag. So what one side added survives whatever the other did
without having seen it. -/
theorem live_union (cs ds : List Change) (t : Tag) (f : Fact) :
    Live (cs ++ ds) t f ↔
      (Created cs t f ∨ Created ds t f) ∧ ¬Killed cs t ∧ ¬Killed ds t := by
  simp only [Live, Created, Killed, List.mem_append]
  grind

/-! ## The program

It reads graphs as JSON, each with its arrivals, and writes what a device then
shows. test_lean_graph.py runs it. -/

open Lean (Json ToJson FromJson toJson fromJson?)

instance : FromJson Stamp := ⟨fun j => do
  let (wall, counter) ← fromJson? (α := Int × Nat) j
  return ⟨wall, counter⟩⟩

instance : ToJson Stamp := ⟨fun t => toJson (t.wall, t.counter)⟩

instance : FromJson Tag := ⟨fun j => do
  let (change, index) ← fromJson? (α := String × Nat) j
  return ⟨change, index⟩⟩

instance : ToJson Tag := ⟨fun t => toJson (t.change, t.index)⟩

instance : FromJson Content := ⟨fun
  | .null => return .deletion
  | j => do
    let (hash, size) ← fromJson? (α := String × Nat) j
    return .bytes hash size⟩

instance : ToJson Content := ⟨fun
  | .deletion => .null
  | .bytes hash size => toJson (hash, size)⟩

instance : ToJson Fact := ⟨fun
  | .edge s l o => toJson ["edge", s, l, o]
  | .node n => toJson ["node", n]
  | .data n c => toJson [toJson "data", toJson n, toJson c]⟩

def parseAction (j : Json) : Except String Action := do
  let at' (α) [FromJson α] (i : Nat) : Except String α :=
    j.getArrVal? i >>= fromJson?
  match ← at' String 0 with
  | "addEdge" => return .addEdge (← at' _ 1) (← at' _ 2) (← at' _ 3)
  | "removeEdge" =>
    return .removeEdge (← at' _ 1) (← at' _ 2) (← at' _ 3) (← at' _ 4)
  | "addNode" => return .addNode (← at' _ 1) (← at' _ 2)
  | "removeNode" => return .removeNode (← at' _ 1) (← at' _ 2)
  | "setData" => return .setData (← at' _ 1) (← at' _ 2) (← at' _ 3)
  | kind => throw s!"unknown action {kind}"

def parseArrival (j : Json) : Except String Arrival := do
  let id ← j.getObjValAs? String "id"
  match ← j.getObjValAs? String "outcome" with
  | "valid" =>
    return .valid {
      id
      time := ← j.getObjValAs? Stamp "time"
      isImport := ← j.getObjValAs? Bool "import"
      actions := ← (← j.getObjValAs? (List Json) "actions").mapM parseAction }
  | "invalid" => return .invalid id
  | "waits" => return .waits id
  | outcome => throw s!"unknown outcome {outcome}"

/-- Whether every action lists only tags that it may, as Change.Valid says -/
def Change.checks (c : Change) : Bool :=
  c.actions.zipIdx.all fun (a, i) =>
    a.kills.all fun t => t.change ≠ c.id || t.index < i

theorem Change.checks_iff (c : Change) : c.checks ↔ c.Valid := by
  simp only [Change.checks, Change.Valid, List.all_eq_true, Prod.forall,
    List.mem_zipIdx_iff_getElem?, Bool.or_eq_true, decide_eq_true_eq]
  grind

def Store.show (s : Store) (nodes : List Node) : Json :=
  let each (f : Node → Json) := Json.mkObj (nodes.map fun n => (n, f n))
  Json.mkObj [
    ("rows", toJson s.rows),
    ("tombstones", toJson s.tombstones.eraseDups),
    ("nodes", toJson (nodes.filter s.exists)),
    ("contents", each fun n => toJson (s.contents n)),
    ("values", each fun n => match s.value n with
      | .noData => .null
      | .content hash => hash
      | .conflict => true),
    ("created", each fun n => toJson (s.created n)),
    ("modified", each fun n => toJson (s.modified n))]

def run (input : String) : Except String Json := do
  let graphs ← (← Json.parse input).getArr?
  let shown ← graphs.mapM fun g => do
    let arrivals ← (← g.getObjValAs? (List Json) "arrivals").mapM parseArrival
    if let some c := (changes arrivals).find? (!·.checks) then
      throw s!"{c.id} isn't valid"
    return (receiveAll arrivals).show (← g.getObjValAs? (List Node) "nodes")
  return toJson shown

end Graph

def main : IO Unit := do
  let input ← (← IO.getStdin).readToEnd
  IO.println (← IO.ofExcept (Graph.run input)).compress

# Label types in the CLI: labels on edges as augmentations

Status: design note for the owner. First written 2026-10-29 and revised 2026-10-30; this version (2026-11-03) brings it in line with every decision recorded since, listed against the earlier version in "Changes against the 2026-10-29 version" at the end. Nothing is built. It answers question 10 of the decision log's "Labels as nodes" section as the owner answered it ("we need two label models in the CLI while migrating anyways … having edges be things other than strings … like augmentations"): what the label types look like at each layer, and how much is duplicated.

It assumes the labels design of [labels-fable-v2.md](labels-fable-v2.md), [labels-opus-v2.md](labels-opus-v2.md) and their v3 addenda as the decision log summarises them, overridden where the owner decided otherwise: the answers of 2026-10-29 and 2026-10-30 (no special syntax for system labels, `.` for the member relation, any node usable as a semantic label, the 1 KiB inline limit, fetching texts on use); plain labels as self-labelled members of `plain-labels`; the label index `labels` in the shape of [label-index-opus.md](label-index-opus.md), holding only semantic and system labels, with names for display only; editable plain label texts; `mg` of plain labels only into same-text twins; the `merged-into` stubs of decision 3.3 with their answers of 2026-11-01 and 2026-11-02 (uses moved, no read-through, chains, cycles and forks resolved at read time); no date tree in the SQLite format (2026-11-01) and the time answers that followed; and the operation log as the definitive copy (2026-11-02). File references are to `cli/src` unless they say otherwise; they were re-checked against the repository on 2026-11-03. The data types of section 2 were type-checked in a scratch module for the first version; the changes in this version are small and were not.

Reconciled 2026-11-04: the owner answered this draft's questions on 2026-11-03 and 2026-11-04 (decision log, "Label types in the code"); section 4 still shows them as they were asked. Two decisions of 2026-11-04 touch the text below. `@file-hashes` goes, so the SQLite hierarchy loses `file-hashes` as well as `import-dates`, and the import writes no hash edges. And [groups-v2.md](groups-v2.md) (Importing) proposes that the import be one change written as an atomic group, with the import flag on every part, which answers the last sentence of 2.9 there. [types-extensions.md](types-extensions.md) 2.8 needs `mime-types` and `file-extensions` among `hierarchyLabels`; both are in today's hierarchy, which this draft keeps, so nothing changes.

## 0. Summary

- The label type parameter `t` of `Edge' n t`, `Connect' n t`, `Node' n ti to a` and `GraphMetadataEditing' t` already exists, but every layer that does real work fixes it to `Text`. Only the model modules, a few utilities and two interposers are generic in it. Nothing of labels as nodes is built yet.
- Proposal: one label type, `Label a = Label {node :: NID, info :: a}`, whose `a` says how much of the label a layer knows, as `Node t a`'s augmentation does for nodes. The store and the effect interface know only the id (`Label ()`); path matching, construction and display know the label's kind and texts (`Label LabelInfo`): a plain label's text, or another label's names (for display) and index keys (for typing). A missing text is a `LabelText` with a hash and no text. One function per step turns a node's labels from one detail to the next.
- A typed text finds labels in one way only: the plain labels with its hash (members of `plain-labels` through `plain-labels -P-> P`), plus every label the index `labels` keys under those plain labels. Names never make a text find a label. System labels are found the same way, through index entries that every program ensures, so they need no kind of their own in the type (question 4).
- The interface gains `GetLabelledEdges` (for `rmnf` and for `mg`, which now moves a label's uses) and a set of labels in `GetNodeEdges`. Which labelled edges are uses (not the membership edge, not index entries) is a pure function above the interface.
- Times leave the label design: the SQLite format has no date tree, so node times become a small effect of their own, and the date tree, with its labels, lives only behind the node-file interpreter.
- Node-file graphs keep `Text` labels below the effect interface only: their interpreter stays at `GraphMetadataEditing' Text`, and one adapter module presents them above it as a graph of plain labels with virtual label ids. The same adapter builds the in-memory test fixtures from `Edge Text` literals, so the many specs written with text labels keep their form. The second model costs one module that is deleted with node files.

## 1. How the label parameter is used today

### Generic in `t`

- The model types: `Edge' n t` (`Models/Edge.hs:10`), `Connect' n t` (`Models/Connect.hs:19`), `Node' n ti to a` (`Models/Node.hs:61`, with separate incoming and outgoing label types "to allow separately mapping over the incoming and outgoing edges in a type changing way"), `Graph' n t a` (`Models/Graph.hs:29`), with their operations (`matchConnect`, `edgesOfNode`, `insertEdge`, `mergeNodeInto`, ...). The only constraint is `ValidTransition t = (Eq, Ord, Show, NFData)` (`Models/Common.hs:11`).
- The effect `GraphMetadataEditing' t` (`Graph/GraphMetadataEditing.hs:29`), including `GetNodeEdges :: NID -> Direction -> Maybe t -> …` (`:36`), and its in-memory interpreters and `cachingReadingInMemory` in the same module.
- `Graph/Utils.hs` (`getNodes`, `transitionsVia`, `mergeNode` at `:150`, `cloneNode`, …: every function is `forall t`), `Graph/Dualizeable.hs` (`dualizingGraphMetadataEditing`), `HasGraph t` (`Graph/GraphEditing.hs`).
- `NodeEdits t` (`Models/Augmentation/NodeEdits.hs`), the node-file write log, and `NodeDTO t` / `ConnectDTO t` (`DAL/DTO.hs:14,40`).
- The construction machinery: `Patch' l` and `Residual' l` (`Models/PathPattern/Residuate.hs:100,110`), already instantiated at two label types, `Text` and `PatchLabel = Known Text | Missing Matcher` (`:136`).
- The pattern graph `Graph' PVertex PEdge PAug` (`Models/PathPattern.hs`): the one place where the model is already used with labels that aren't text (`PEdge`, an edge id and a matcher) and with an augmentation (`PAug`, a node test). This is the existence proof of what the owner asks for.

### Fixed to `Text`

- The aliases everything else uses: `type GraphMetadataEditing = GraphMetadataEditing' Text` (`Graph/GraphMetadataEditing.hs:69`), `GraphMetadataReading` (`:27`); about 35 modules use them, and about 50 name `Node Text`, `Edge Text`, `Connect Text` or `@Text` (most of them specs: `DAL/Interpreters/GraphEditingSpec.hs` alone has about 120 lines that do).
- Both store interpreters. Node files: `runGraphMetadataEditing` and `cachingGraphMetadataEditingInState` (`DAL/Interpreters/GraphMetadataEditing.hs:28`), `GraphWithEdits = Graph Text (Bundled [NodeEdits Text, IsThin])` (`:79`). SQLite: `Store.toEdge`/`edgeRow`/`toConnect` read and write the label column as text (`DAL/SQLite/Store.hs:71-82`), `nodeWithEdges … Maybe Text` (`:128`), the schema's `l TEXT` with indexes `edge_slo`, `edge_los`, `edge_ols` (`DAL/SQLite/Database.hs:159-163`), and the operation format `AddEdge (Edge Text)` (`DAL/SQLite/Operation.hs:73`, decoder `label :: CBOR -> Either Text Text` at `:329`). `runScopedGraphEditing` instantiates both at `@Text` (`Graph/AppInterpreters.hs:117-122`). The import from node files copies `c.transition` straight across (`DAL/SQLite/Import.hs:112`).
- The path language. Syntax: `Literal Text` (`Models/Path.hs:67`), `RegexMatch`, `Wild`. Patterns: `Matcher = MLiteral Text | MWild | MRegex CheckedRegex` (`Models/PathPattern.hs:101`), `matcherAccepts :: Matcher -> Text -> Bool` (`:161`). Matching: `Lookup = NID -> Maybe (Node Text ())` (`Models/PathPattern/Match.hs:93`), the `NodeReader`, whose label filter passed to `GetNodeEdges` is the literal's text, `Partial.labels`, `Witness.labels :: Map EdgeId Text` (`:61,77`), `ConcreteHop.label :: Text` (`:84`). `stepEdges` (`:341`) finds a literal by a range in `Set (Connect Text)`, which works because `Connect`'s derived `Ord` sorts by label first. Construction: `LabelChooser m = Matcher -> m (Maybe Text)` (`Residuate.hs:185`), `lastEdgeOf :: … Maybe (Edge Text, ConcreteHop)` and `relabelPath` (`Graph/PathPattern/Execution.hs:858,868`).
- Completion: `CompletionLookups.labelsAfter :: Path -> m [Text]` (`Models/Completion.hs:82`), implemented by `completionTransitions :: … -> Eff r (Set Text)` (`Graph/PathPattern/Execution.hs:1079`), which collects `(.transition)` of the reached nodes' outgoing edges and keeps those for which `prefix :/ Literal l` resolves.
- Display: `renderLabel`/`quoteLabel :: Text -> Text` (`Models/Path/Parse.hs:30,41`), `docTransition`, `docTransitions :: [Text]`, `docNodeListing … [Text] … Node Text PreviewAugmentation` (`Models/Augmentation/Preview.hs:40-67`), `printTransitions` (`Graph/Command.hs:106`), and `ls`'s listing of `([Text], NID, Maybe (Node Text PreviewAugmentation))` (`Graph/Command.hs:1512`).
- The augmentations and times: `Tags {tags :: Set Text}` takes the tag names from the labels of the edges out of `tags` (`Models/Augmentation/Tags.hs:15-35`, the path `~*/…/~*/%{Absolute tagsNID}`); `fetchTimestamps` matches the date tree's labels by regex and parses `(.label)` of each hop (`Models/Augmentation/Timestamps.hs:26-47`); `Graph/Time.hs` writes the date tree with text labels above the interface (`tagWithTime`, `tagNodesWithTime`, `taggingFreshNodesWithTime`, all `HasGraph Text`), called by `Graph/Command.hs:1637,1706,1712` and the importers; `getNodeWith :: … -> Eff r (Maybe (Node Text a))` (`Graph/Augmentation.hs:8`). System node edges are written with text labels, `import-dates` among them (`Graph/SystemNodes/Init.hs:17-27`).

### What each consumer needs from a label

| consumer | needs |
| --- | --- |
| store (operation, schema, indexes) | an id; equality and order for set semantics |
| effect interface | an id; filtering a node's edges by a set of labels; the edges a node labels |
| literal step (`foo`) | the labels typing `foo` finds: plain labels with `foo`'s hash, and the labels indexed under them; no text needed (matching by hash) |
| label by id (`foo@N`, `*@N`, `.`) | the id; for `foo@N`, whether `foo` is one of `N`'s texts (a plain label's text; another label's names or keys) |
| regex and wild steps, completion | every text of a label where it is on the device (names and keys, indexed or not), and knowing which labels lack them (to skip and count them) |
| construction (`mk`, `rn`, `tag`, indexing) | the one indexed non-plain label a text finds (several: refuse as ambiguous), else "the plain label for this text", made at apply time; out of `labels`, the plain label only |
| display (`ls`, previews, residuals, errors) | text, names and keys, the kind, the member label (shown `.`), and the id where a label would not type back or its text is missing |
| `mg`, `rmnf` | a node's labelled edges; which of them are uses; the kinds and texts of the two nodes of a merge |
| tags | the tag names (plain labels on the edges out of `tags`) |
| times | nothing on SQLite (times come from operations); the date tree's text labels on node files, below the interface (2.7) |
| node-file storage | text, as today |

## 2. Proposed types

### 2.1 The label and its detail

```haskell
-- Models/Label.hs
-- | The label of an edge: the node that labels it, and what this layer
-- knows of that node ('()' for nothing, 'LabelInfo' for its kind and
-- texts). Like a node's augmentation, the detail differs by layer; the id
-- is the label.
data Label a = Label {node :: NID, info :: a}
  deriving stock (Eq, Ord, Show, Generic, Functor, Foldable, Traversable)
  deriving anyclass (NFData)

type LabelRef = Label ()

-- | A text as the graph holds it: by the hash of its content, with the
-- content where it is on this device (always for content of at most 1 KiB,
-- which is inline; a longer text is a blob, fetched on use).
data LabelText = LabelText {hash :: BlobHash, text :: Maybe Text}

data LabelInfo
  = -- | a plain label: the edge (plain-labels, P, P) is live. Its texts are
    -- the live versions of its data: one, or several while concurrent edits
    -- conflict (it is found by each meanwhile), none if its data was
    -- deleted. Plain labels with one hash are one label.
    PlainLabel (Set LabelText)
  | -- | any other node used as a label, system labels included. Names (the
    -- data of its name nodes) are for display only; keys (the texts of the
    -- plain labels K of live entries labels -K-> L) are what typing finds.
    -- Both empty for a nameless, unindexed label, and for one whose
    -- creating operations have not arrived.
    OtherLabel {names :: Set LabelText, keys :: Set LabelText}

-- | Every text a label answers to in a regex, in text@N and in completion:
-- a plain label's texts, or another label's names and keys.
labelTexts :: LabelInfo -> Set LabelText
```

The derived order puts `node` first, so a set of `Connect' NID (Label a)` is still ordered by label id, and the order of `info` never matters (it is a function of the id within one read). A missing text is `LabelText h Nothing`; a label with no known kind (its creating operation not here) is `OtherLabel mempty mempty`. Both degrade to `*@N` as v3 specifies, and the first still matches typed text by hash. Nothing else represents absence. Kind and texts are re-read from the current state on every read, so nothing needs repair when a text arrives or a plain label's text is edited by hand.

What makes a node a semantic label is only that it is used as one: any node may label an edge, even one without a name. The kind is decided at each read: a node is plain exactly when `(plain-labels, P, P)` is live (an edge `plain-labels -P-> R` with `R ≠ P` makes nothing plain); anything else is an `OtherLabel`.

**System labels** are system nodes like `tagsNID`: constants in `Graph/SystemNodes.hs` (`memberLabelNID`, `nameLabelNID`, `descriptionLabelNID`, `favoritesLabelNID`, `worseLabelNID`, `mergedIntoLabelNID`, and `labelsNID` and `plainLabelsNID` for the index and the plain labels), entries in the program's table of system nodes, which `ge` and the app need to create them and the app localizes from. Code that needs one compares ids (`l.node == memberLabelNID`); nothing pattern-matches on a kind of system label. They have no syntax of their own and no case of their own in `LabelInfo`: a system label is typed through its index entry, which every program ensures when it opens the graph, keyed by the hard-coded plain label of its hierarchy name; the member label is also written `.`. Being in the program's table matters only for the text it is shown by (2.5). A system label from a newer program is an `OtherLabel` whose keys the newer program wrote, so an older program types and shows it by them (question 4).

The hierarchy keeps today's shape (answer 8), gaining the nodes for labels and losing `import-dates` on SQLite graphs (T8; node-file graphs keep it, T9). Its edges use plain labels with hard-coded ids that count as system nodes, so the system parts become:

```haskell
-- | The plain labels of the hierarchy: fixed ids, created with their texts
-- (and their membership edges) by every program.
hierarchyLabels :: Map NID Text
-- | The hierarchy's edges, each labelled by one of 'hierarchyLabels'.
hierarchyEdges :: [Edge LabelRef]
-- | What makes labels of them: the membership edge of each hierarchy label,
-- and the index entry of each system label, keyed by its hierarchy label.
-- SQLite graphs only; node-file graphs have no index (2.8).
labelSystemEdges :: [Edge LabelRef]
```

The layers, by what they put in `t`:

| layer | edge type | why that much |
| --- | --- | --- |
| operation format, schema, `Store` | `Edge LabelRef` | three ids, as the format says |
| `GraphMetadataEditing' LabelRef` | `Node LabelRef ()` | what every store can give cheaply |
| path matching, construction, completion | `Node (Label LabelInfo) ()` | regex, wild and residuals need texts |
| display, augmentations, `mg` | `Label LabelInfo` | texts, kind, id for labels that would not type back and missing texts |
| node files, below the interface only | `Edge Text`, `NodeDTO Text` | the stored format; unchanged |

### 2.2 The effect interface

`GraphMetadataEditing` becomes `GraphMetadataEditing' LabelRef`, with two changes. `GetNodeEdges` filters by a set of labels, because a typed text finds every plain label node with its hash and every label indexed under them. And the edges a node labels become readable, because `rmnf` of a label node removes them (answer 4), `mg` moves them (decided 2026-11-02, no read-through), and a node used only as a label exists:

```haskell
GetNodeEdges ::
  NID -> Direction -> Maybe (Set t) -> GraphMetadataEditing' t m (Maybe (Node t ()))
-- | every edge labelled by this node (SQLite: the @edge_los@ index)
GetLabelledEdges :: NID -> GraphMetadataEditing' t m (Set (Edge t))
```

`GetLabelledEdges` returns every edge labelled by the node, including the two kinds that are not uses: a plain label's membership edge `(plain-labels, P, P)` and the index entries `(labels, P, L)` it keys. Which edges are uses is a pure function above the interface, so no store knows the rule:

```haskell
-- | An edge labelled by its label as a use: not a membership edge, not an
-- index entry. Listings of a label's uses and @mg@'s edge count use this.
isUse :: Edge LabelRef -> Bool
```

`DeleteNode` keeps its meaning at the interface (the node and its edges). `rmnf` is written as `GetLabelledEdges`, deleting each, then `DeleteNode`, so no interpreter needs to know of labels; how `rmnf` and `mg` treat each kind of labelled edge is in 2.6.

### 2.3 Reading labels

Resolving labels is a separate reading effect, as fetching an augmentation is a separate function from `getNodeMetadata` (`getNodeWith`):

```haskell
-- Graph/LabelReading.hs
data LabelReading :: Effect where
  -- | what is known of each label; every label asked for is in the result.
  -- 'LocalOnly' answers at once from what is on the device; 'FetchAndWait'
  -- (the opt-in of answer 15, for regex steps and display) downloads the
  -- missing texts first.
  LabelInfos :: Fetching -> Set NID -> LabelReading m (Map NID LabelInfo)
  -- | the labels typing this text finds: the plain labels with its hash,
  -- and the sinks of the index entries keyed by those plain labels. Names
  -- play no part.
  LabelsForText :: Text -> LabelReading m (Set NID)

data Fetching = LocalOnly | FetchAndWait

-- | Give a node's labels their detail, as 'getNodeWith' gives a node its
-- augmentation: one 'LabelInfos' for all of the node's labels.
resolveLabels ::
  (LabelReading :> r) =>
  Fetching -> Node LabelRef a -> Eff r (Node (Label LabelInfo) a)

-- | The plain label for a text: the first in code point order of those with
-- its hash, or a new node with a random id (its membership edge
-- plain-labels -P-> P and its inline data in one write), reporting which,
-- so that @mk@ and @tag@ can print "created 1 plain label". Written in
-- terms of the two effects; no store implements it.
plainLabelFor ::
  (Members [LabelReading, FreshNID] r, HasGraph LabelRef r) =>
  Text -> Eff r (Created, LabelRef)
```

An index entry counts only when its key is a plain label with known data and its sink is not a plain label (plain labels have no index entries, decided 2026-10-30). Whether `LabelsForText` follows an entry whose sink is a `merged-into` stub to the survivor is new question 12.

Label texts are fetched on use (answer 13): `LocalOnly` never waits, and a missing text is requested as node data is, so whether a later read has it is the sync engine's concern. Interpreters of `LabelReading`: SQLite, indexed (`LabelsForText` is one query of three index searches: `data_hash`, the membership probe through `edge_ols`, and the entries through `edge_slo`, about 15 µs in the label-index draft's model; a label's keys are an `edge_ols` probe on incoming edges from `labels`), and one generic interpreter in terms of `GraphMetadataEditing' LabelRef` and `GraphDataEditing`, used by in-memory graphs, which reads `@plain-labels/t` and `@labels/t` by path.

### 2.4 Path matching and construction

The syntax keeps `Literal Text`: it is what was typed. It gains one step for a label given by id, which `text@N`, `*@N` and `.` all parse to (`.` is the member label, a constant, so parsing stays pure; a label written literally `.` is `"."`, a `Literal`):

```haskell
-- Models/Path.hs: @text\@N@ is LabelById (Just text) N, @*\@N@ is
-- LabelById Nothing N, @.@ is LabelById Nothing memberLabelNID
  | LabelById (Maybe Text) (NIDVal p)

data Matcher                                                          -- compiled
  = MLiteral Text | MLabel (Maybe Text) NID | MWild | MRegex CheckedRegex
data StepMatcher = SLabels (Set NID) | SWild | SRegex CheckedRegex   -- resolved
resolveMatchers :: (LabelReading :> r) => PatternPath -> Eff r (EdgeId -> StepMatcher)

type Lookup = NID -> Maybe (Node (Label LabelInfo) ())
stepEdges :: Lookup -> NID -> EdgeSpec -> StepMatcher -> [(Label LabelInfo, NID)]
```

The pattern's matcher gains the resolved form, and resolution is one effectful pass before matching (the literal texts of a pattern, each looked up once per query). In a query a literal resolves to `SLabels` of everything `LabelsForText` gives: every plain label with that text and every label indexed under it, of every kind (answer 3 as narrowed by the index); a semantic label that only has that name is not matched by the literal. `MLabel t n` resolves to `SLabels {n}`, refused if `t` is given and is not one of `labelTexts` of `n`. `SLabels` keeps `stepEdges`' range lookup (one range per id, in a set ordered by id), and is what `GetNodeEdges` is given. `SRegex` tests the present texts of `labelTexts` (a plain label's texts, another label's names and keys, indexed or not, as decided 2026-10-30) and counts labels whose texts are all missing, for the "skipped N labels" note, unless the query asked to fetch and wait. In queries `*` is the usual spelling for members; `.` matches only edges labelled by the member label, not old `""` tag edges. `Partial`, `Witness`, `ConcreteHop` and `lastEdgeOf` carry `Label LabelInfo`. Construction:

```haskell
data PatchLabel = Existing (Label LabelInfo) | NewPlain Text | Missing Matcher
type Residual = Residual' PatchLabel          -- already generic in its label
type LabelChooser m = Matcher -> m (Maybe PatchLabel)
applyResidual :: … -> Residual -> Eff r ()     -- NewPlain t ↦ plainLabelFor t
```

A literal step that must create an edge, where the walk did not follow an existing edge, chooses among what `LabelsForText t` gives: exactly one non-plain label (semantic or system, indexed under `t`) is `Existing` (answer 3); several are refused as ambiguous, listing each as `t@N` to choose from; none gives `NewPlain t`, which may still be several existing plain twins (they are one label, and `plainLabelFor` takes the first). So `mk x/description` uses the description system label, as decided for every indexed label. `t@N` and `*@N` give `Existing` of that label, which is how a plain label is chosen where the bare text would mean an indexed one. Making a plain label node waits until the residual is chosen, so a refused or ambiguous construction creates nothing.

One construction rule is new (accepted 2026-10-30, indexing with existing path forms): a step that creates an edge **out of `labels`** resolves a bare text to its plain label only (`NewPlain t`, or the existing plain twins), never to an indexed label, because an entry must be keyed by a plain label. So `mk @labels/author/@S` indexes `S` under `author`, and `rm @labels/author/@S` un-indexes it with nothing new. Any other write under `labels` (an entry with a non-plain key, or with a plain sink) is refused, as are writes under `plain-labels` by path; both with readable errors that keep their codes (`index-key-not-plain`, `index-plain-sink`, `plain-labels-by-path`). (The decision log's example `mk @labels/*@L/@L` is in the shape of the Fable draft, which was not chosen; in the chosen shape the key is a plain label's text.)

Nothing else makes semantic labels: they are made by hand with ordinary commands (`mk` a node, give it a name node, index it if it should be typeable, use it with `t@N`, `*@N` or its key), and there are no `label new`, `label rename` or `label promote` commands. A `*@N` or `t@N` that names a `merged-into` stub is new question 11.

Completion: `completionTransitions` returns `Set (Label LabelInfo)`; `labelsAfter` renders them with `renderLabels`, leaving out labels without text (owner, 2026-10-29), so an unindexed semantic label completes as `author@S`. Its check that `prefix :/ Literal l` resolves becomes a check with `SLabels {l.node}`, which is cheaper than today's.

### 2.5 Display

```haskell
-- Models/Path/Parse.hs: as now, for a text
renderLabel :: Text -> Text
-- | How a listing writes each of its labels. A function of the whole
-- listing, so that what it prints types back.
renderLabels :: Foldable f => f (Label LabelInfo) -> Label LabelInfo -> Text
```

The text a label is shown by: a plain label's text (the first in code point order while edits conflict; the conflict itself shows where the node's data is used, as for any conflicted node); a system label in the program's table, the table's text (localized in the app); any other label, its first name, else its first key, else none. The rules for writing it in `ge`, so that output types back:

- The member label is `.`; a plain label whose text is `.` is `"."`, and any text that would not read back is quoted, as `renderLabel` does now.
- A non-plain label is written bare only when its shown text is one of its keys and no other label in the listing shows that text; otherwise `text@N`. So an unindexed semantic label is always `text@L` (decided 2026-10-30).
- A plain label is written bare, unless a non-plain label in the same listing is indexed under its text: there the bare text would mean the indexed label in a construction, so the plain label is `text@P` (`P` its first twin), as `text@N` is meant for (follow-up of 2026-10-29). This refinement is mine; see question 14.
- A label with no shown text is `*@N` (a missing text, a nameless unindexed label, or one whose creating operations have not arrived).

`docTransitions`, `docNodeListing`, `Tags` (`Set (Label LabelInfo)`) and the residual renderers take resolved labels and a renderer from `renderLabels`. The app shows a missing text as the label's full node id in grey (answer 19), which is the app's concern, not this type's. `ls @S` shows a label's keys as its incoming `labels` edges, and `ls @labels` is the short list of labels made typeable.

### 2.6 `mg` and `rmnf` over labels

Both are written above the interface with `GetLabelledEdges`, `isUse` and `LabelInfos`.

`mg a b` (decision 3.3 and its answers): `a`'s edges move to `b`, then `a`'s data and its other edges go and `a -merged-into-> b` is added, all in one operation. Labels add:

- **Kinds.** If either node is plain, the merge is allowed only when both are plain with a common text hash (twins), and the survivor is the smaller id unless `--keep` names one; anything else is refused with a readable error keeping its code (decided 2026-10-30). A node whose kind is unknown (its creating operations have not arrived) reads as an `OtherLabel`, so merging it with a plain label is refused until they arrive.
- **Uses move.** Every edge `a` labels is removed and added under `b` as an explicit add (no read-through, decided 2026-11-02), except a plain `a`'s membership edge, which is dropped (moving it would make `b` a plain label of `a`'s text). Index entries keyed by a plain `a` are labelled edges too and move like uses, so they become keyed by `b`, a twin with the same text, and mean the same. Entries pointing at a non-plain `a` are endpoint edges and move like any, so `b` becomes typeable by `a`'s keys.
- **Size.** The large-merge prompt (above about 10,000 edges) counts endpoint edges and uses together.
- **Times.** `mg` writes one add-node on `b` carrying `a`'s creation time (decided 2026-11-03); on node files it is what `mergeNode` does today with the date-tree edges. Both go through the times effect (2.7).

`rmnf L` removes every edge `L` labels (answer 4), which for a plain label includes the index entries it keys; whether those entries are re-keyed to a same-text twin instead is new question 13. `rmnf` of a stub deletes only the stub (decided 2026-11-02), which needs nothing from the label types.

### 2.7 Times leave the label design

The first version listed the date tree as a consumer of label texts (`fetchTimestamps` matches its labels by regex) and assumed one plain label node per created node until the tree's redesign. That is gone: the SQLite format has no date tree (2026-11-01); a node's creation and modification times come from operations, cached in node rows; the node-file import converts the tree into add-node times and does not import it, and `import-dates` is removed (T8). Node-file graphs keep writing the tree while they stay editable (T9).

So the date tree belongs below the interface, with node files, and is never seen as labels by anything above it. Commands state what happened to a node's time, and each store interprets it:

```haskell
-- Graph/NodeTimes.hs (sketch)
data NodeTimes :: Effect where
  -- | creation and modification times, as the store knows them
  GetNodeTimes :: Set NID -> NodeTimes m (Map NID Times)
  -- | these nodes were just made, or touched (today's re-dating by @tag@)
  Created, Touched :: Set NID -> NodeTimes m ()
  -- | @mg@: the survivor takes the merged node's creation time
  CarryCreation :: NID -> NID -> NodeTimes m ()
```

On SQLite, `GetNodeTimes` reads the node rows, `Created` and `Touched` do nothing (the operation's clock records them), and `CarryCreation` writes the add-node with a time. On node files, the interpreter writes and reads the date tree with text labels at `GraphMetadataEditing' Text`, as `Graph/Time.hs` and `fetchTimestamps` do today, and `CarryCreation` does nothing because `mergeNode` moves the time edges. `taggingFreshNodesWithTime` keeps intercepting `FreshNID` above the interface but calls `Created` instead of writing edges. The node-file adapter then never sees date-tree labels. This is a sketch: the time work owns the effect's exact shape; for this design it only matters that times are not labels (question 15).

### 2.8 Node-file graphs during migration

The node-file interpreters and the DTO keep `Text`. One adapter presents a node-file graph above the interface as a graph whose labels are all plain:

```haskell
-- DAL/Interpreters/TextLabels.hs
-- | The id a text label of a node-file graph goes by above the interface:
-- derived from the text, never stored, never a node of the graph.
virtualLabel :: Text -> NID

textLabelsAsNodes ::
  (Members [GraphMetadataEditing' Text, Error UserError] r) =>
  Eff (GraphMetadataEditing' LabelRef : LabelReading : r) a -> Eff r a
```

It keeps the texts it has handed out in a `State (Map NID Text)` (an id is handed out only by a read or by `LabelsForText`, so every id it is given back is in the map). `LabelInfos` answers `PlainLabel` with the text, always present, although no membership edge exists; `LabelsForText t` answers `{virtualLabel t}`, plus the system label whose node-file text is `t` among those the adapter maps (below), so constructions on node files behave as on SQLite. Node-file graphs have no index: there are no `labels` or `plain-labels` edges to read, and writes under them are refused.

A few system labels map to the texts node files use today, so `tag`, `desc` and the favourite commands keep writing what they write now. The adapter reads a node-file graph exactly as the import does (R4, and "existing `""` edges are not migrated"): `"favorites"`, `"worse"` and `"description"` read as `favoritesLabelNID`, `worseLabelNID` and `descriptionLabelNID` and write back as those texts. System labels new with this design have no text in node files; question 5 asks what each writes (recommended: the member label writes `""` and reads back as a plain label, as at import; `merged-into` writes `"merged-into"` and reads back plain, so `mg` works there but leaves an inert stub; `name` and index writes are refused). Writing an edge with any other non-plain label is refused: "node-file graphs have only plain labels (no-semantic-labels-in-node-files)". The hierarchy edges are written with their texts (`hierarchyEdges` rendered through `hierarchyLabels`, plus `import-dates`, which node files keep); `labelSystemEdges` are not written. `GetLabelledEdges` of a virtual id is refused, since a virtual label is no node (question 3), and of anything else is empty. `plainLabelFor` works unchanged, since `LabelsForText` always finds the virtual label and no node is created. Virtual ids never reach storage; the "new nodes get random ids" rule is about stored nodes and is not affected.

Test fixtures: `graphWithEdges [Edge tagsNID "foo" n2, …]` builds a `Graph Text ()` today. Run through the adapter, the same fixtures serve as `GraphMetadataEditing' LabelRef` graphs, so the specs keep their text literals. Specs that need semantic labels, the index, stubs or missing texts build a `LabelRef` graph with data directly.

### 2.9 The import

The SQLite import (`DAL/SQLite/Import.hs`) reads `Edge Text` from node files and writes, in one change: one plain label node per distinct text, each with its membership edge `plain-labels -P-> P` and inline data; the system parts (`hierarchyLabels`, `hierarchyEdges`, `labelSystemEdges`); `favorites`, `worse` and `description` edges moved onto their system labels (R4), `""` edges left as plain labels; and no date tree: each dated node gets an add-node time for every instant the tree records (T6, T8), the tree's own nodes and labels are not imported, and the operation carries the flag that keeps its clock out of node times (decided 2026-11-03). Imported edges and data have no time (T4, T6). The text-to-node mapping, `labelNodesForImport :: Set Text -> IO (Map Text LabelRef, [Action])`, is the other place text labels exist, and it stays while node files are an import source. Leaving the date tree out removes its instant texts from the import's plain labels altogether. Under the operation log as the definitive copy the import is the only writer of re-added facts; whether it becomes an atomic group is for the groups work, not this design.

## 3. Duplication and alternatives

### Under this proposal

- Written once and shared by both stores: everything above the interface (commands, path compile/match/residuate, completion, display, augmentations, `mg`, `rmnf`, `Graph/Utils.hs`), `resolveLabels`, `plainLabelFor`, `renderLabels`, `isUse`, the rules for system labels and the index.
- Per layer, one conversion each: rows to `LabelRef` (`Store`), `LabelRef` to `Label LabelInfo` (`resolveLabels`), `Label LabelInfo` to text (`renderLabels`). These are not duplication: each adds the detail its layer needs, as `getNodeWith` does for nodes.
- Per store: the `LabelReading` interpreters (SQLite, generic, the node-file adapter), three small ones, about 150 lines in all, of which the node-file one goes with node files; and the `NodeTimes` interpreters, of which the node-file one (today's `Graph/Time.hs` and `fetchTimestamps`) goes with node files.
- What the two models cost while both exist: the adapter, the import's text-to-node mapping, and a test matrix that runs commands on both stores (the matrix exists already). The node-file interpreters themselves do not change.
- What disappears with node files: `TextLabels.hs`, `NodeDTO Text`, the virtual ids and the date tree. Nothing above the interface changes.

### Alternative A: generic in `t`, a class per label model

Every command, the matcher and the renderers are polymorphic in `t` with a class `LabelModel t` (literal matching, regex text, rendering, making the plain label for a text), instantiated at `Text` for node files and `Label LabelInfo` for SQLite. This is what the parameter seems to invite. Lasting concepts: a class with half a dozen methods that every module above the interface depends on, and two instances whose behaviour must be kept equal by tests. Maintenance: the `@Text` type applications that already burden the code (the comment at `Graph/GraphMetadataEditing.hs:21-24` on giving up enforcing read-only for type inference's sake) would become `forall t. LabelModel t =>` on everything, and features that only one model has (semantic labels, the index, stubs, `*@N`) need class methods that the other instance refuses. When node files go the class remains, with one instance, unless removed by touching every signature. Implementation effort: about the same as the proposal.

### Alternative B: one label type with a text case

`data LabelRef = NodeLabel NID | TextLabel Text` everywhere. No adapter and no virtual ids. Lasting concepts: a case every consumer handles, which a SQLite graph must never contain but the type allows; matching, rendering, construction, `mg` and `rmnf` each have a text branch. Removing node files means removing the constructor and every branch. Implementation effort: least.

### Comparison

| | lasting concepts above the interface | removed with node files | invalid states |
| --- | --- | --- | --- |
| proposal | `Label a`, `LabelInfo`, `LabelReading` | one module | none above the interface |
| A: class | the above plus `LabelModel t` and two instances | an instance; the class unless refactored | none |
| B: sum | the above plus `TextLabel` branches | a constructor and its branches | text labels in SQLite |

The proposal has the fewest lasting concepts and keeps all knowledge of the old model behind the interface. Its one oddity is the virtual id, which lives only in the adapter.

## 4. Open questions for the owner

Re-derived on 2026-11-03 from the ten questions of the earlier version. Status: **settled** (a recorded decision answers it), **changed** (decisions moved it; what remains is asked), **still open**, or **new** (created by the decisions since). The recommendations are mine and not decided. Costs are given as lasting complexity (concepts, rules, exceptions that stay in the code and the behaviour) separately from implementation effort.

### Settled

**6. A bare text in a construction that names a system label.** Settled by the label index (2026-10-30): a bare text matches a semantic or system label only through an index entry, and system labels get index entries that every program ensures. With answer 3 (a bare text that finds a non-plain label uses it, in constructions too) and its follow-up (several are refused as ambiguous), `mk x/description` uses the description system label, by the same rule as any indexed label; a plain `description` is chosen with `description@P`. No separate rule for system labels remains.

### Changed

**4. Which labels are system labels, and does `LabelInfo` need a case for them?** The original question (how an older program recognises and names a system label a newer program made) is answered by the index: the newer program writes the label's entry, keyed by a plain label, so the older program finds it by typing that text and shows it by that key, as ordinary data. The kind now matters for nothing but the text a known system label is shown by. What remains:
- (a) No case of its own (this draft): `OtherLabel {names, keys}` for every non-plain label; display consults the program's table by id. Lasting: one fewer case in every function over `LabelInfo`; "system" stays a property of ids, as it is for every other system node. Effort: least.
- (b) Keep `SystemLabel (Set LabelText)`, filled for ids in the table. Lasting: a third case that behaves as `OtherLabel` everywhere except display, and that cannot cover unknown system labels anyway. Effort: small.
- (c) As (a), and also name a label with no shown text by a hierarchy edge pointing to it (answer 16's mechanism, kept as a fallback in the label-index draft). Lasting: one more lookup and display rule, for a case that arises only when a user removes a system label's entry and no newer program has reopened the graph since. Effort: small.

Recommend (a). Note that it retires answer 16's naming by hierarchy edge in favour of the index key, which the index decision implies but does not state; please confirm.

**5. What node-file graphs write for system labels they have no text for.** The earlier question covered only the member label. Decisions since add two more: `merged-into` (3.3), which `mg` writes, and `name`, which naming a semantic label writes. Index and membership edges are refused on node files in any case. Per label:
- Member: (a) write `""`, read `""` back as a plain label, as the import does (on node files a tag just written is an old-style tag, `x/.` finds nothing, and `fetchTags` reads both kinds); or (b) read `""` back as the member label on node files only, which makes `.` work there but makes the adapter and the import disagree about the same data. Recommend (a): one rule for both readings of node files.
- `merged-into`: (a) write `"merged-into"` and read it back plain, so `mg` works on node files and leaves an inert node with a plain edge (no redirect; today's `mg` deletes the node instead); (b) map it both ways like `favorites`, which makes stubs work on node files but means the adapter and the import would read any existing user edge labelled `merged-into` as a redirect; (c) refuse `mg` on node files. Lasting: (a) none beyond one mapping entry; (b) a collision risk with old data, kept as long as the import exists; (c) a command that works on one store only. Recommend (a).
- `name`: refuse with the node-file refusal (semantic labels do not exist there). Recommend refusing.

### Still open

**1. The interface's label: `LabelRef` (= `Label ()`) or a bare `NID`.** `Label ()` reads as "a label, nothing resolved", parallel to `Node t ()`, and keeps a label id from being passed where a node is meant by accident, at the cost of `.node` where a label is used as a node (`cd` to it, `mg`, `rmnf`, keys and sinks of index entries, the self-labelled membership edge). A bare `NID` is lighter, and labels are ordinary nodes, which "any node may be a semantic label" makes more so. Since the first version, more code turns labels into nodes (`mg` moving uses, index entries keyed by labels), which raises the cost of `Label ()` a little. Lasting: `Label ()` adds one wrapper type; a bare `NID` adds none but loses the marking. Effort: equal. Recommend `Label ()`: the places that turn a label into a node are still few, and worth marking.

**2. Is `LabelInfo` enough detail, or should `a` be an open bundle like `Bundled`?** A bundle would let a listing or the app add a label's description or language without a new type. Lasting: the closed type is one sum type; a bundle brings the type-level list machinery to every label consumer. Recommend the closed `LabelInfo` now; `a` is a parameter, so `Label (Bundled '[LabelInfo, Description])` can come when something needs it.

**3. Virtual ids on node-file graphs.** `cd @N` to a virtual label finds no node, and neither do `rmnf`, `mg` or `GetLabelledEdges` of one; `*@N` is never shown, since texts are always present. The options: refuse virtual ids wherever a node is meant, with a note "this graph stores labels as text" (lasting: one refusal in the adapter, gone with node files); or give up virtual ids and use alternative B (lasting: a text case everywhere). Recommend the refusal with a note: it is the adapter's concern only.

**7. `GetNodeEdges` with a set of labels or one.** A set keeps a literal step at one store call (SQLite `l IN (…)`); one label per call keeps the effect as it is, with a loop in the matcher. A typed text now finds several labels whenever plain twins exist (the normal state after concurrent creation or a union of logs) or a label is indexed under the same text as a plain label. Lasting: a set changes one constructor's type; one label keeps the effect and moves a loop into the matcher. Effort: equal. Recommend a set.

**8. When to resolve labels.** Literal steps no longer need any label detail (they resolve to ids before matching); regex, wild, display and `mg` do. Resolving every node the matcher reads (0.1 to 10 ms per 3,000 edges in the drafts, plus about 5 µs per distinct non-plain label for its keys) is simplest; resolving only for regex, wild and display steps saves that for literal-only paths at the cost of two kinds of `Lookup`. Recommend resolving every read now, and measuring before splitting `Lookup` in two.

**9. Should the generic `LabelReading` interpreter also serve SQLite, until measured?** One interpreter less, but its `LabelsForText` walks `@plain-labels/t` and `@labels/t` by path. Recommend SQLite's own `LabelsForText` (the three-index query is already measured at about 15 µs) and the generic `LabelInfos` until a listing shows it slow.

**10. How long node files stay editable.** Answer 10 left this open, and T9 ("while they stay editable") assumes it is not yet fixed. The adapter keeps node files cheap, but each label feature since the first version has added a refusal or mapping there (question 5's three labels, the index, stubs), and the date tree now needs its own node-file interpreter (2.7). Options: editable indefinitely (lasting: every new label, time or merge feature needs a node-file answer); import only from a fixed date or release (lasting: none after that date; effort: none, the import already exists). Recommend fixing a date or release after which node files are import only.

### New

**11. A typed `*@N` or `t@N` naming a `merged-into` stub.** Decision 3.3 says a typed id of a stub resolves to its survivor with a note, and its original bullet said the stub redirects uses by id (`*@a`); but with no read-through (2026-11-02), edges still labelled by the stub (uses that arrived concurrently with the merge) stay on it and are listed as `*@a`. If `*@a` resolves to `b`, that output does not type back, and `rm x/*@a` would remove `x -b-> …` rather than the stray `x -a-> …`. Options:
- (a) Resolve in every position, as 3.3 reads literally. Lasting: none new; stray uses can only be fixed by finishing the merge. Effort: least.
- (b) Resolve ids in node positions only; in a label position `*@a` means the stub exactly in a query (so output types back and `rm` removes the stray use), and a construction naming a stub as label is refused with a note pointing to the survivor (so no new use lands on a stub). Lasting: one refusal and one sentence of rule. Effort: small.
- (c) A query matches both the stub and its survivor; a construction uses the survivor. Lasting: a read-through for typed label ids only, which is the shape the owner rejected for stored uses. Effort: small.

Recommend (b).

**12. Index entries whose sink is a stub.** An entry added concurrently with `mg S T` lands on the stub `S`. Taken literally, typing the key finds both `T` (whose entry `mg` moved) and the stub, so a construction is refused as ambiguous between `author@T` and `author@S` until the merge is finished. Options: (a) `LabelsForText` resolves entry sinks through `merged-into` edges with the same read-time function that resolves typed ids (refusing at cycles and forks), while the stub still counts as reappeared; (b) take entries literally. Lasting: (a) one call to an existing function; (b) none, but a confusing ambiguity naming a stub. Recommend (a). The label-index draft assumed (a); no decision records it.

**13. `rmnf` of a plain label that keys index entries.** Answer 4 removes every edge the label labels, which includes the entries it keys; but plain twins count as one label, so the user cannot see which twin keys which entry, and deleting one twin can un-index a label the other twin still spells. Options: (a) remove them and list them in the output (`un-indexed @S from author`), answer 4 as it stands; (b) re-key each to a same-text twin where one exists, removing only the rest (the label-index draft's recommendation, not recorded as decided). Lasting: (a) none; (b) one more rule in `rmnf`. Effort: both small. Recommend (a): `rmnf` is meant only when certain, the listing shows what changed, and re-indexing is one `mk`.

**14. A plain label beside an indexed label of the same text in one listing.** The decided display rule makes the indexed one `text@S`; the plain one, written bare, would type back in a query (which matches both) but not in a construction (which takes the indexed label). Options: (a) write the plain one `text@P` in that case (2.5); (b) write it bare, as the label-index draft did. Lasting: (a) one more case in `renderLabels`; (b) output that does not always type back into constructions. Recommend (a).

**15. Times as an effect.** With no date tree in SQLite, either commands state what happened to a node's time through a small `NodeTimes` effect whose node-file interpreter keeps the date tree below the interface (2.7), or `Graph/Time.hs` stays above the interface and is skipped on SQLite by a store check. Lasting: the effect is one small concept with an interpreter per store, and the date tree's labels never reach the label types; the check leaves a store test in the commands and keeps date-tree texts flowing through the adapter and `plainLabelFor` until node files go. Effort: the effect is somewhat more now. Recommend the effect, with its exact shape left to the time work.

## Changes against the 2026-10-29 version

The earlier version (2026-10-29, revised 2026-10-30) was written before the label index, the editable plain label texts, the `mg` answers of 2026-11-01/02, the date tree's removal and the operation log decision, and its questions were never presented.

- **Plain labels are marked by `plain-labels -P-> P`** (2026-10-30), and plainness is exactly that edge being live; `plainLabelFor` writes it. Previously only "a member of `plain-labels`".
- **The label index.** A typed text finds plain labels by hash plus the labels indexed under them, and names never find a label (2026-10-30). `LabelsNamed` is renamed `LabelsForText` and its definition changed; it no longer finds semantic labels by name or system labels by hierarchy name. A literal in a query and a bare text in a construction follow from it. The SQLite interpreter is the index query.
- **`LabelInfo`:** `SemanticLabel (Set LabelText)` and `SystemLabel (Set LabelText)` are replaced by one `OtherLabel {names, keys}`; system labels are ids in the table, typed through ensured index entries (question 4). `PlainLabel` holds a set of texts, since a plain label's text can now be edited and edits can conflict. `labelNames` is `labelTexts` and includes keys.
- **System parts:** `systemEdges` splits into `hierarchyEdges` and `labelSystemEdges` (membership and index entries, SQLite only); `merged-into`, `labels` and `plain-labels` join the table; `import-dates` leaves the SQLite hierarchy. The earlier proposal to hang system labels from a `labels` node is gone: `labels` is now the index.
- **Construction:** the rule for steps out of `labels` (plain labels only), refusals of other writes under `labels` and `plain-labels`, and `plainLabelFor` reporting creation for the "created 1 plain label" line.
- **Display:** a non-plain label is bare only when its shown text is one of its keys and unique in the listing, so unindexed semantic labels are always `text@L`; known system labels are shown by the table's text; a plain label beside a same-text indexed label is `text@P` (question 14).
- **`GetLabelledEdges`** stays, now also for `mg` moving uses; `isUse` added (membership and index entries are not uses).
- **New section 2.6** on `mg` and `rmnf`: plain labels only into same-text twins, uses moved as explicit adds with no read-through, membership dropped, keyed entries moved, the large-merge count, times carried.
- **New section 2.7:** the date tree is no longer a label consumer; times are a small effect, and the tree lives below the node-file interpreter. The "tags, timestamps" consumer row is split; the claim that date-tree labels are inline and always present is gone with them.
- **Adapter:** answers `LabelsForText`; no index on node files; system labels without node-file texts are question 5; `GetLabelledEdges` of a virtual id is refused rather than scanning node files.
- **Import:** writes membership edges and the label system edges, converts the date tree into add-node times with the import flag instead of importing it, and gives edges and data no time.
- **Questions:** 6 settled; 4 and 5 changed; 1 to 3 and 7 to 10 still open, reworded where decisions touched them; 11 to 15 new. Question numbers of the earlier version are kept.
- **Code references** re-checked on 2026-11-03; line numbers updated where they had moved (`ls` listing at `Graph/Command.hs:1512`, `printTransitions` at `:106`, schema at `Database.hs:159-163`); `Graph/Time.hs` added as a text-label consumer.
- Unchanged: `Label a`, `LabelRef`, `LabelText`, the layers, `LabelReading`'s shape with `Fetching`, `resolveLabels`, `LabelById` and the matchers, `PatchLabel`, the adapter with virtual ids and its use for test fixtures, the duplication analysis and the alternatives.

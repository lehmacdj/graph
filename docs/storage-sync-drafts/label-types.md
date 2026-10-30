# Label types in the CLI: labels on edges as augmentations

Status: design note for the owner, 2026-10-29, revised 2026-10-30 for the owner's later answers (see "Changes in this revision" at the end). Nothing is built. It answers question 10 of the decision log's "Labels as nodes" section as the owner answered it ("we need two label models in the CLI while migrating anyways … having edges be things other than strings … like augmentations"): what the label types look like at each layer, and how much is duplicated. It assumes the labels design of [labels-fable-v2.md](labels-fable-v2.md), [labels-opus-v2.md](labels-opus-v2.md) and their v3 addenda as the decision log summarises them, with the owner's answers of 2026-10-29 and 2026-10-30 where they differ (no special syntax for system labels, `.` for the member relation, any node usable as a semantic label, the 1 KiB inline limit). File references are to `cli/src` unless they say otherwise. The data types of section 2 were type-checked in a scratch module (simplified `NID`, no `MyPrelude`); nothing in the repository was built.

## 0. Summary

- The label type parameter `t` of `Edge' n t`, `Connect' n t`, `Node' n ti to a` and `GraphMetadataEditing' t` already exists, but every layer that does real work fixes it to `Text`. Only the model modules, a few utilities and two interposers are generic in it.
- Proposal: one label type, `Label a = Label {node :: NID, info :: a}`, whose `a` says how much of the label a layer knows, as `Node t a`'s augmentation does for nodes. The store and the effect interface know only the id (`Label ()`); path matching, construction and display know the label's kind (plain, semantic or system) and its texts (`Label LabelInfo`); a missing text is a `LabelText` with a hash and no text. System labels are not an enumerated type: they are node ids in the program's table of system nodes, named in paths by their names in the system node hierarchy, as every other system node is. One function per step turns a node's labels from one detail to the next.
- Node-file graphs keep `Text` labels below the effect interface only: their interpreter stays at `GraphMetadataEditing' Text`, and one adapter module presents them above it as a graph of plain labels with virtual label ids. Nothing above the interface knows that text labels exist, so the second model costs one module that is deleted with node files.
- The same adapter builds the in-memory test fixtures from `Edge Text` literals, so the many specs written with text labels keep their form.

## 1. How the label parameter is used today

### Generic in `t`

- The model types: `Edge' n t` (`Models/Edge.hs:10`), `Connect' n t` (`Models/Connect.hs:19`), `Node' n ti to a` (`Models/Node.hs:61`, with separate incoming and outgoing label types "to allow separately mapping over the incoming and outgoing edges in a type changing way"), `Graph' n t a` (`Models/Graph.hs:29`), with their operations (`matchConnect`, `edgesOfNode` at `Models/Node.hs:169`, `insertEdge`, `mergeNodeInto`, ...). The only constraint is `ValidTransition t = (Eq, Ord, Show, NFData)` (`Models/Common.hs:11`).
- The effect `GraphMetadataEditing' t` (`Graph/GraphMetadataEditing.hs:29`), including `GetNodeEdges :: NID -> Direction -> Maybe t -> …`, and its in-memory interpreters and `cachingReadingInMemory` in the same module.
- `Graph/Utils.hs` (`getNodes`, `transitionsVia`, `mergeNode`, `cloneNode`, …: every function is `forall t`), `Graph/Dualizeable.hs:51` (`dualizingGraphMetadataEditing`), `HasGraph t` (`Graph/GraphEditing.hs:22`).
- `NodeEdits t` (`Models/Augmentation/NodeEdits.hs`), the node-file write log, and `NodeDTO t` / `ConnectDTO t` (`DAL/DTO.hs:14,40`).
- The construction machinery: `Patch' l` and `Residual' l` (`Models/PathPattern/Residuate.hs:99-121`), already instantiated at two label types, `Text` and `PatchLabel = Known Text | Missing Matcher` (`:136`).
- The pattern graph `Graph' PVertex PEdge PAug` (`Models/PathPattern.hs:235`): the one place where the model is already used with labels that aren't text (`PEdge`, an edge id and a matcher) and with an augmentation (`PAug`, a node test). This is the existence proof of what the owner asks for.

### Fixed to `Text`

- The aliases everything else uses: `type GraphMetadataEditing = GraphMetadataEditing' Text` (`Graph/GraphMetadataEditing.hs:69`), `GraphMetadataReading` (`:27`); about 35 modules use them, and about 50 name `Node Text`, `Edge Text`, `Connect Text` or `@Text` (most of them specs: `DAL/Interpreters/GraphEditingSpec.hs` alone has 117).
- Both store interpreters. Node files: `runGraphMetadataEditing` and `cachingGraphMetadataEditingInState` (`DAL/Interpreters/GraphMetadataEditing.hs:28,117`), `GraphWithEdits = Graph Text (Bundled [NodeEdits Text, IsThin])` (`:79`). SQLite: `Store.toEdge`/`edgeRow`/`toConnect` read and write the label column as text (`DAL/SQLite/Store.hs:71-82`), `nodeWithEdges … Maybe Text` (`:128`), the schema's `l TEXT` with indexes `edge_slo`, `edge_los`, `edge_ols` (`DAL/SQLite/Database.hs:157-163`), and the operation format `AddEdge (Edge Text)` (`DAL/SQLite/Operation.hs:72-75`, decoder `label :: CBOR -> Either Text Text` at `:329`). `runScopedGraphEditing` instantiates both at `@Text` (`Graph/AppInterpreters.hs:117-122`). The import from node files copies `c.transition` straight across (`DAL/SQLite/Import.hs:112-117`).
- The path language. Syntax: `Literal Text` (`Models/Path.hs:67`), `RegexMatch`, `Wild`. Patterns: `Matcher = MLiteral Text | MWild | MRegex CheckedRegex` (`Models/PathPattern.hs:101`), `matcherAccepts :: Matcher -> Text -> Bool` (`:161`). Matching: `Lookup = NID -> Maybe (Node Text ())` (`Models/PathPattern/Match.hs:93`), `NodeReader` (`:213-223`, the label filter passed to `GetNodeEdges` is the literal's text), `Partial.labels`, `Witness.labels :: Map EdgeId Text` (`:61,77`), `ConcreteHop.label :: Text` (`:84`). `stepEdges` (`:341-355`) finds a literal by a range in `Set (Connect Text)`, which works because `Connect`'s derived `Ord` sorts by label first. Construction: `LabelChooser m = Matcher -> m (Maybe Text)` (`Residuate.hs:185`), `lastEdgeOf :: … Maybe (Edge Text, ConcreteHop)` and `relabelPath` (`Graph/PathPattern/Execution.hs:858,868`).
- Completion: `CompletionLookups.labelsAfter :: Path -> m [Text]` (`Models/Completion.hs:82`), implemented by `completionTransitions :: … -> Eff r (Set Text)` (`Graph/PathPattern/Execution.hs:1079`), which collects `(.transition)` of the reached nodes' outgoing edges and keeps those for which `prefix :/ Literal l` resolves.
- Display: `renderLabel`/`quoteLabel :: Text -> Text` (`Models/Path/Parse.hs:30,41`), `docTransition`, `docTransitions :: [Text]`, `docNodeListing … [Text] … Node Text PreviewAugmentation` (`Models/Augmentation/Preview.hs:43-67`), `printTransitions` (`Graph/Command.hs:110`), and `ls`'s listing of `([Text], NID, Maybe (Node Text PreviewAugmentation))` (`Graph/Command.hs:1466-1475`).
- The augmentations: `Tags {tags :: Set Text}` takes the tag names from the labels of the last edges of a path (`Models/Augmentation/Tags.hs:15-35`); `fetchTimestamps` matches the date tree's labels by regex and parses `(.label)` of each hop (`Models/Augmentation/Timestamps.hs`); `getNodeWith :: … -> Eff r (Maybe (Node Text a))` (`Graph/Augmentation.hs:8`). System node edges are written with text labels (`Graph/SystemNodes/Init.hs:19-27`).

### What each consumer needs from a label

| consumer | needs |
| --- | --- |
| store (operation, schema, indexes) | an id; equality and order for set semantics |
| effect interface | an id; filtering a node's edges by a label or by a set of labels |
| literal step (`foo`) | the set of labels whose text, name or hierarchy name hashes to `foo`'s hash, of every kind; no text needed (v3: matching by hash) |
| label by id (`foo@N`, `*@N`, `.`) | the id; for `foo@N`, whether `N` has that text or name |
| regex and wild steps, completion | the text where it is on the device, and knowing which labels lack it (to skip and count them) |
| construction (`mk`, `rn`, `tag`) | the one semantic or system label a text names (several: refuse as ambiguous), else "the plain label for this text", made at apply time |
| display (`ls`, previews, residuals, errors) | text or names, the kind (to add `@N` only for homonyms), the member label (shown `.`), and the id where the text is missing (`*@N`) |
| tags, timestamps | label text (tag names; date tree labels, which are short and so inline and always here); the member label, to recognise new tag edges |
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
  = -- | a member of @plain-labels@; plain labels with one hash are one label
    PlainLabel LabelText
  | -- | any other node used as a label: its names (the data of its name
    -- nodes); none for a nameless one, and for a label whose creating
    -- operations have not arrived
    SemanticLabel (Set LabelText)
  | -- | a system node used as a label: its names in the system node
    -- hierarchy (the texts of the plain labels of the hierarchy edges to it)
    SystemLabel (Set LabelText)

-- | The texts a label answers to in a path, of whichever kind.
labelNames :: LabelInfo -> [LabelText]
```

The derived order puts `node` first, so a set of `Connect' NID (Label a)` is still ordered by label id, and the order of `info` never matters (it is a function of the id within one read). A missing text is `LabelText h Nothing`; a label with no known kind (its creating operation not here) is `SemanticLabel mempty`. Both degrade to `*@N` as v3 specifies, and the first still matches typed text by hash. Nothing else represents absence.

What makes a label semantic is only that it is used as one: any node may label an edge, even one without a name, and the kind is decided at each read, in this order: a member of `plain-labels` is plain; a system label (below) is system; anything else is semantic.

**System labels** are no longer a closed enum. They are system nodes like `tagsNID`: constants in `Graph/SystemNodes.hs` (`memberLabelNID`, `nameLabelNID`, `descriptionLabelNID`, `favoritesLabelNID`, `worseLabelNID`, and `labelsNID` and `plainLabelsNID` for the nodes they hang from), entries in the program's table of system nodes, which `ge` and the app need to create them and the app localizes from. Code that needs one compares ids (`l.node == memberLabelNID`); nothing pattern-matches on a kind of system label. In paths they have no syntax of their own: they are named by their hierarchy names, as all system nodes are, and the member label is also written `.`. The hierarchy keeps today's shape (`Graph/SystemNodes/Init.hs`), gaining the nodes for labels; its edges use plain labels whose plain label nodes have hard-coded ids and count as system nodes, so `systemEdges` becomes:

```haskell
-- | The plain labels of the hierarchy's edges: fixed ids, created with
-- their texts by every program.
hierarchyLabels :: Map NID Text
systemEdges :: [Edge LabelRef]  -- each label one of 'hierarchyLabels'
```

A hierarchy label is a `PlainLabel` like any other (it matches by text and is under `plain-labels`); being a system node only means every program creates it with that id. Which labels are system labels, including those a newer program made, is question 4.

The layers, by what they put in `t`:

| layer | edge type | why that much |
| --- | --- | --- |
| operation format, schema, `Store` | `Edge LabelRef` | three ids, as the format says |
| `GraphMetadataEditing' LabelRef` | `Node LabelRef ()` | what every store can give cheaply |
| path matching, construction, completion | `Node (Label LabelInfo) ()` | regex, wild and residuals need text |
| display, augmentations | `Label LabelInfo` | text, kind, id for homonyms and missing texts |
| node files, below the interface only | `Edge Text`, `NodeDTO Text` | the stored format; unchanged |

### 2.2 The effect interface

`GraphMetadataEditing` becomes `GraphMetadataEditing' LabelRef`, with two changes. `GetNodeEdges` filters by a set of labels, because a typed text names every plain label node with its hash, every semantic label with that name, and every system label with that hierarchy name. And the edges a node labels become readable, because `rmnf` of a label node removes them too (owner, 2026-10-29), `mg` moves them, and a node used as a label exists:

```haskell
GetNodeEdges ::
  NID -> Direction -> Maybe (Set t) -> GraphMetadataEditing' t m (Maybe (Node t ()))
-- | the edges labelled by this node (SQLite: the @edge_los@ index)
GetLabelledEdges :: NID -> GraphMetadataEditing' t m (Set (Edge t))
```

`DeleteNode` keeps its meaning at the interface (the node and its edges); `rmnf` is written as `GetLabelledEdges` and deleting each, then `DeleteNode`, so no interpreter needs to know of labels.

Resolving labels is a separate reading effect, as fetching an augmentation is a separate function from `getNodeMetadata` (`getNodeWith`):

```haskell
-- Graph/LabelReading.hs
data LabelReading :: Effect where
  -- | what is known of each label; every label asked for is in the result.
  -- 'LocalOnly' answers at once from what is on the device; 'FetchAndWait'
  -- (the @ls@ option, also used by regex steps when asked) downloads the
  -- missing texts first.
  LabelInfos :: Fetching -> Set NID -> LabelReading m (Map NID LabelInfo)
  -- | the labels this text names, of every kind: plain labels with its
  -- hash, semantic labels with a name of its hash, system labels with a
  -- hierarchy name of its hash
  LabelsNamed :: Text -> LabelReading m (Set NID)

data Fetching = LocalOnly | FetchAndWait

-- | Give a node's labels their detail, as 'getNodeWith' gives a node its
-- augmentation: one 'LabelInfos' for all of the node's labels.
resolveLabels ::
  (LabelReading :> r) =>
  Fetching -> Node LabelRef a -> Eff r (Node (Label LabelInfo) a)

-- | The plain label for a text: the first in code point order of those with
-- its hash, or a new node with a random id (membership edge and inline
-- data in one write). Written in terms of the two effects; no store
-- implements it.
plainLabelFor ::
  (Members [LabelReading, FreshNID] r, HasGraph LabelRef r) => Text -> Eff r LabelRef
```

Label texts are fetched on use (answer 13): `LocalOnly` never waits, and a missing text is requested as node data is, so whether a later read has it is the sync engine's concern. Interpreters of `LabelReading`: SQLite (indexed: `data_hash`, the membership edge through `edge_ols`, the program's table of system nodes and the hierarchy edges to them), and one generic interpreter in terms of `GraphMetadataEditing' LabelRef` and `GraphDataEditing`, used by in-memory graphs. `LabelsNamed` is in the effect, not derived, because the generic way scans `@plain-labels`; the generic interpreter may do exactly that, since it only serves tests.

### 2.3 Path matching and construction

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

The pattern's matcher gains the resolved form, and resolution is one effectful pass before matching (the literal texts of a pattern, each looked up once per query). In a query a literal resolves to `SLabels` of everything `LabelsNamed` gives (every label with that text or name, of every kind, owner answer 3); `MLabel t n` to `SLabels {n}`, refused if `t` is given and is not one of `n`'s texts or names. `SLabels` keeps `stepEdges`' range lookup (one range per id, in a set ordered by id), and is what `GetNodeEdges` is given. `SRegex` tests the present texts of `labelNames` (a plain label's text, a semantic label's names, a system label's hierarchy names) and counts labels whose texts are all missing, for the "skipped N labels" note, unless the query asked to fetch and wait. `Partial`, `Witness`, `ConcreteHop` and `lastEdgeOf` carry `Label LabelInfo`. Construction:

```haskell
data PatchLabel = Existing (Label LabelInfo) | NewPlain Text | Missing Matcher
type Residual = Residual' PatchLabel          -- already generic in its label
type LabelChooser m = Matcher -> m (Maybe PatchLabel)
applyResidual :: … -> Residual -> Eff r ()     -- NewPlain t ↦ plainLabelFor t
```

A literal step that must create an edge, where the walk did not follow an existing edge, chooses among what `LabelsNamed t` gives: exactly one semantic or system label is `Existing` (answer 3: a bare text that matches a semantic label uses it, in constructions too); several are refused as ambiguous, listing each as `t@N` to choose from; none gives `NewPlain t`. `t@N` and `*@N` give `Existing` of that label, which is how a plain label is chosen where the bare text would mean a semantic one. Making a plain label node waits until the residual is chosen, so a refused or ambiguous construction creates nothing. Nothing makes semantic labels: they are made by hand with ordinary commands (`mk` a node, give it a name node, use it with `t@N` or `*@N`), and there are no `label new`, `label rename` or `label promote` commands.

Completion: `completionTransitions` returns `Set (Label LabelInfo)`; `labelsAfter` renders them, leaving out labels without text (owner, 2026-10-29). Its check that `prefix :/ Literal l` resolves becomes a check with `SLabels {l.node}`, which is cheaper than today's.

### 2.4 Display

```haskell
-- Models/Path/Parse.hs: as now, for a text
renderLabel :: Text -> Text
-- | How a listing writes each of its labels: the member label as @.@, a
-- plain label by its text (quoted where it would not read back as that
-- text, so a plain "." is @"."@), a semantic or system label by its name,
-- with @N where two labels in the listing share a text and one is semantic
-- or system, *@N where the text is missing. A function of the whole
-- listing.
renderLabels :: Foldable f => f (Label LabelInfo) -> Label LabelInfo -> Text
```

`docTransitions`, `docNodeListing`, `Tags` (`Set (Label LabelInfo)`) and the residual renderers take resolved labels and a renderer from `renderLabels`. Output stays typeable back (`author@S`, `*@N`, `.`), as the drafts require. `ge` writes a missing text as `*@NID`; the app shows the full id in grey (answer 19), which is the app's concern, not this type's.

### 2.5 Node-file graphs during migration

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

It keeps the texts it has handed out in a `State (Map NID Text)` (an id is handed out only by a read or by `LabelsNamed`, so every id it is given back is in the map). `LabelInfos` answers `PlainLabel` with the text, always present; `LabelsNamed t` answers `{virtualLabel t}`, plus a system label whose hierarchy name is `t` among those the adapter maps (below), so constructions on node files behave as on SQLite.

A few system labels map to the texts node files use today, so `tag`, `desc` and the favourite commands keep writing what they write now. The adapter reads a node-file graph exactly as the import does (R4, and "existing `""` edges are not migrated"): `"favorites"`, `"worse"` and `"description"` read as `favoritesLabelNID`, `worseLabelNID` and `descriptionLabelNID` and write back as those texts; the member label writes as `""` but `""` reads back as a plain label, as at import. So a tag written on a node-file graph reads back as an old-style tag, which `fetchTags` reads anyway; `x/.` there finds no edge (question 5). The hierarchy edges are written with their texts, as `systemEdges` writes them today. Writing an edge with any other label (a semantic label, or a system label without a text) is refused: "node-file graphs have only plain labels (no-semantic-labels-in-node-files)". `GetLabelledEdges` of a virtual id scans the node files' edges for its text, and of anything else is empty. `plainLabelFor` works unchanged, since `LabelsNamed` always finds the virtual label and no node is created. Virtual ids never reach storage; the "new nodes get random ids" rule is about stored nodes and is not affected, but `cd @virtual` finds no node (section 4, question 3).

The SQLite import (`DAL/SQLite/Import.hs`) reads `Edge Text` from node files and makes one plain label node per distinct text, with `favorites`, `worse` and `description` moved onto system labels (R4). That function, `labelNodesForImport :: Set Text -> IO (Map Text LabelRef, [Action])`, is the other place text labels exist, and it stays while node files are an import source.

Test fixtures: `graphWithEdges [Edge tagsNID "foo" n2, …]` builds a `Graph Text ()` today. Run through the adapter, the same fixtures serve as `GraphMetadataEditing' LabelRef` graphs, so the specs keep their text literals. Specs that need semantic labels or missing texts build a `LabelRef` graph with data directly.

## 3. Duplication and alternatives

### Under this proposal

- Written once and shared by both stores: everything above the interface (commands, path compile/match/residuate, completion, display, augmentations, `Graph/Utils.hs`), `resolveLabels`, `plainLabelFor`, `renderLabels`, the rules for system labels.
- Per layer, one conversion each: rows to `LabelRef` (`Store`), `LabelRef` to `Label LabelInfo` (`resolveLabels`), `Label LabelInfo` to text (`renderLabels`). These are not duplication: each adds the detail its layer needs, as `getNodeWith` does for nodes.
- Per store: the `LabelReading` interpreters (SQLite, generic, the node-file adapter): three small ones, about 150 lines in all, of which the node-file one goes with node files.
- What the two models cost while both exist: the adapter, the import's text-to-node mapping, and a test matrix that runs commands on both stores (the matrix exists already). The node-file interpreters themselves do not change.
- What disappears with node files: `TextLabels.hs`, `NodeDTO Text` and the virtual ids. Nothing above the interface changes.

### Alternative A: generic in `t`, a class per label model

Every command, the matcher and the renderers are polymorphic in `t` with a class `LabelModel t` (literal matching, regex text, rendering, making the plain label for a text), instantiated at `Text` for node files and `Label LabelInfo` for SQLite. This is what the parameter seems to invite. Lasting concepts: a class with half a dozen methods that every module above the interface depends on, and two instances whose behaviour must be kept equal by tests. Maintenance: the `@Text` type applications that already burden the code (the comment at `Graph/GraphMetadataEditing.hs:21-24` on giving up enforcing read-only for type inference's sake) would become `forall t. LabelModel t =>` on everything, and features that only one model has (semantic labels, `*@N`, homonym ids) need class methods that the other instance refuses. When node files go the class remains, with one instance, unless removed by touching every signature. Implementation effort: about the same as the proposal.

### Alternative B: one label type with a text case

`data LabelRef = NodeLabel NID | TextLabel Text` everywhere. No adapter and no virtual ids. Lasting concepts: a case every consumer handles, which a SQLite graph must never contain but the type allows; matching, rendering and construction each have a text branch. Removing node files means removing the constructor and every branch. Implementation effort: least.

### Comparison

| | lasting concepts above the interface | removed with node files | invalid states |
| --- | --- | --- | --- |
| proposal | `Label a`, `LabelInfo`, `LabelReading` | one module | none above the interface |
| A: class | the above plus `LabelModel t` and two instances | an instance; the class unless refactored | none |
| B: sum | the above plus `TextLabel` branches | a constructor and its branches | text labels in SQLite |

The proposal has the fewest lasting concepts and keeps all knowledge of the old model behind the interface. Its one oddity is the virtual id, which lives only in the adapter.

## 4. Open questions for the owner

1. **The interface's label: `LabelRef` (= `Label ()`) or a bare `NID`.** `Label ()` reads as "a label, nothing resolved", parallel to `Node t ()`, and keeps a label id from being passed where a node is meant by accident, at the cost of `.node` where a label is used as a node (`cd` to it, `mg`, `rmnf`). A bare `NID` is lighter, and labels are ordinary nodes, which "any node may be a semantic label" makes more so. Recommend `Label ()`: the places that turn a label into a node are few and worth marking.
2. **Is `LabelInfo` enough detail, or should `a` be an open bundle like `Bundled`?** A bundle would let a listing or the app add a label's description or language without a new type. Recommend the closed `LabelInfo` now; `a` is a parameter, so `Label (Bundled '[LabelInfo, Description])` can come when something needs it.
3. **Virtual ids on node-file graphs.** `cd @N` to a virtual label finds no node, and neither does `rmnf` of one; `*@N` is never shown, since texts are always present. The alternatives: refuse virtual ids in paths with a note "this graph stores labels as text", or give up virtual ids and use alternative B. Recommend the refusal with a note: it is the adapter's concern only.
4. **Which labels are system labels, including ones a newer program made.** The kind decides display (`@N` for homonyms) and construction (question 6), and answer 16 says a system label the program doesn't know is named by its hierarchy edge. A known one is in the program's table; an unknown one can't be recognised by its hard-coded hierarchy label, whose id the older program doesn't know either, nor by being the sink of a plain-labelled edge from a system node, since tag nodes are that too (`tags -name-> tag`). Recommend that every system label hang from one system node, `labels` (beside `plain-labels`), which only programs write: a label is a system label if it is in the table or the sink of an edge from `labels`, and its names are those edges' texts.
5. **What node-file graphs store for the member label.** The adapter writes it as `""` and reads `""` back as plain, as the import does, so on node files a tag just written is an old-style tag and `x/.` finds nothing. The alternative, reading `""` back as the member label on node files only, makes `.` work there but makes the adapter and the import disagree about the same data. Recommend reading as the import does: one rule for both readings of node files, and `fetchTags` reads both kinds of tag anyway.
6. **A bare text in a construction that names a system label.** Answer 3 covers semantic labels; system labels are not plain either, so `mk x/description` would use the description label, as R4's migration of `description` edges suggests, and the member label's hierarchy name would be another spelling of `.`. Recommend treating system labels as semantic ones here (one rule: a bare text prefers the non-plain label it names), with `description@N` for a plain one; the hierarchy names of labels should be chosen with this in mind.
7. **`GetNodeEdges` with a set of labels or one.** A set keeps a literal step at one store call (SQLite `l IN (…)`); one label per call keeps the effect as it is, with a loop in the matcher. Recommend a set: a text with several plain label nodes is the normal state after concurrent creation, and a bare text in a query now names labels of every kind.
8. **When to resolve labels.** Resolving every node the matcher reads (measured 0.1 to 10 ms per 3,000 edges in the drafts) is simplest; resolving only for regex, wild and display steps saves that for literal-only paths. Recommend resolving every read now, and measuring before splitting `Lookup` in two.
9. **Should the generic `LabelReading` interpreter be the SQLite one too, until measured?** One interpreter less, but `LabelsNamed` scans `@plain-labels`. Recommend SQLite's own for `LabelsNamed` (the `data_hash` index is there already) and the generic `LabelInfos` until a listing shows it slow.
10. **How long node files stay editable.** The adapter makes keeping them cheap, but each new label feature needs a refusal or a mapping there (5 is one). Recommend fixing a date or a release after which node files are import only, so the adapter's refusals don't grow.

## Changes in this revision

Revised 2026-10-30 against the decision log's answers of 2026-10-29 (questions 2, 3, 4, 6 to 10, and their follow-ups) and of 2026-10-30.

- **The closed `SystemLabel` enum is gone**; `LabelInfo`'s third case is `SystemLabel (Set LabelText)`, the label's hierarchy names. Answer 7 gives system labels no syntax of their own and names them by the system node hierarchy, and the follow-up keeps the program's table of ids, so system labels are id constants like `tagsNID`, and a label the program doesn't know still has a kind and a name (new question 4). The hierarchy's plain labels with hard-coded ids (answer 8) are shown as `hierarchyLabels` and `systemEdges :: [Edge LabelRef]`.
- **`.` and labels by id in paths:** `text@N`, `*@N` and `.` parse to one `LabelById` step, rendered back by `renderLabels` (member as `.`, a plain `.` as `"."`). Answer 7 and the follow-ups on `*@N` and `text@N`.
- **Matching and construction:** a bare text in a query matches labels of every kind, including system labels by hierarchy name; in a construction it uses the one semantic label it names and refuses several as ambiguous, listing `text@N` (answer 3 and its follow-up). New question 6 asks whether system labels count as semantic there.
- **Any node may be a semantic label**, decided at read time: plain, then system, else semantic (follow-up to answer 2). No `label new`, `label rename` or `label promote` (answers 2, 6, 18).
- **`GetLabelledEdges`** added to the interface, because `rmnf` of a label node removes the edges it labels (answer 4) and `mg` moves them.
- **Node files no longer read `""` back as the tag label**: the adapter reads node files as the import does, since existing `""` edges are not migrated and new tags use the member label. Old question 4 is replaced by new question 5.
- **Fetching:** `LabelInfos` and `resolveLabels` take `LocalOnly` or `FetchAndWait`, for the `ls` option that downloads missing texts and waits; the default never waits and texts are fetched on use (answers 13, 15). The inline limit in `LabelText`'s comment is 1 KiB (answer 5). `ge` shows a missing text as `*@NID` (answer 19 concerns the app).
- Unchanged: `Label a`, `LabelRef`, `LabelText`, the layers, `plainLabelFor`, the adapter with virtual ids, and the comparison of alternatives. Questions 1 to 3 and 7 to 10 are the old 1 to 3 and 5 to 8, reworded where the answers touched them.

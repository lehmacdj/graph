{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE TemplateHaskell #-}

-- | The effect of reading and changing the nodes and edges of a graph (its
-- metadata), and the interpreters of it that keep the graph in memory.
--
-- What stores the graph interprets this effect elsewhere: the node files
-- in "DAL.Interpreters.GraphMetadataEditing". This module, and what is
-- built on it, depends on no storage.
module Graph.GraphMetadataEditing where

import Effectful.State.Dynamic
import Models.Augmentation.IsThin
import Models.Edge
import Models.Graph (Graph, emptyGraph)
import Models.Graph qualified
import Models.Label (LabelRef)
import Models.NID
import Models.Node
import MyPrelude

-- | Marker indicating that something promises to only read the graph metadata.
-- I gave up on trying to enforce this at the type level because it ended up
-- being really hard to get type inference to infer all the things I wanted it
-- to.
type GraphMetadataReading' t = GraphMetadataEditing' t

type GraphMetadataReading = GraphMetadataReading' LabelRef

data GraphMetadataEditing' t :: Effect where
  GetNodeMetadata :: NID -> GraphMetadataEditing' t m (Maybe (Node t ()))
  -- | The node with only some of its edges ('edgesOfNode'): those in the
  -- direction, and of those only the ones with one of the labels if labels
  -- are given (a typed text can find several labels).
  -- What looks up a few edges of a node with many takes this: a store that
  -- finds edges by their ends and labels (a SQLite graph) reads no other
  -- edge of the node.
  GetNodeEdges ::
    NID ->
    Direction ->
    Maybe (Set t) ->
    GraphMetadataEditing' t m (Maybe (Node t ()))
  -- This barely needs to exist because InsertEdge can also be used to create
  -- a node if it doesn't exist. The only reason you would want to use this
  -- is if you need to create a disconnected node for some reason, or if we
  -- intercept touch node to provide some other functionality (e.g. to update a
  -- timestamp on the node, without needing to know an edge that points to the
  -- node, but you'd probably want to build that by intercepting
  -- GraphMetadataFilesystemOperations to only update when the FS is actually
  -- updated)
  -- I may want to turn this into an assertion that the node needs to be created
  -- and allow nodes to not be created if we insert an edge to a non-existing
  -- node and then later remove that same edge without committing the changes to
  -- the disk inbetween. If we do this, it would be essential to actually create
  -- edges.
  --
  -- It only makes sure that the node is there: of a node that is there it
  -- changes nothing.
  TouchNode :: NID -> GraphMetadataEditing' t m ()
  DeleteNode :: NID -> GraphMetadataEditing' t m ()
  -- | An add of the edge that is asked for: where adds are recorded (a
  -- synced SQLite graph, docs/storage-sync.md at 809106c0), it is recorded also when
  -- the edge is there, so that it survives a concurrent removal that did
  -- not see it. What only makes sure that an edge is there tests for it
  -- first ('edgeExists').
  InsertEdge :: Edge t -> GraphMetadataEditing' t m ()
  DeleteEdge :: Edge t -> GraphMetadataEditing' t m ()
  -- | Every node in the graph. This is expensive for large graphs; it is
  -- meant for whole-graph operations like consistency checks.
  ListNodes :: GraphMetadataEditing' t m (Set NID)

makeEffect ''GraphMetadataEditing'

-- | Editing a graph as commands see it: its labels are nodes. A store whose
-- labels are texts is edited through "Graph.TextLabels".
type GraphMetadataEditing = GraphMetadataEditing' LabelRef

-- | Whether the edge is there
edgeExists ::
  forall t effs.
  (GraphMetadataEditing' t :> effs, ValidTransition t) =>
  Edge t ->
  Eff effs Bool
edgeExists e =
  maybe False (member (outConnect e) . (.outgoing))
    <$> getNodeEdges @t e.source Out (Just (singletonSet e.transition))

-- | 'GetNodeEdges' of a store that reads a node with all of its edges
edgesOfNodeRead ::
  (Functor f, ValidTransition t) =>
  (NID -> f (Maybe (Node t ()))) ->
  NID ->
  Direction ->
  Maybe (Set t) ->
  f (Maybe (Node t ()))
edgesOfNodeRead readNode nid direction labels =
  fmap (edgesOfNode direction labels) <$> readNode nid

-- | Makes it so all reads to a node will return the same result within the
-- action by caching fetched nodes in memory
cachingReadingInMemory ::
  forall t a r.
  ( GraphMetadataReading' t :> r,
    ValidTransition t,
    HasCallStack
  ) =>
  Eff (GraphMetadataReading' t : r) a ->
  Eff r a
cachingReadingInMemory =
  evalStateLocal @(Set NID) mempty
    . evalStateLocal @(Graph t IsThin) emptyGraph
    . cachingReadingInState @t
    . inject

cachingReadingInState ::
  forall t a r.
  ( GraphMetadataReading' t :> r,
    Members
      [ -- the graph as it's been fetched so far
        State (Graph t IsThin),
        -- the set of nodes we tried to fetch but did not exist
        State (Set NID)
      ]
      r,
    ValidTransition t,
    HasCallStack
  ) =>
  Eff (GraphMetadataReading' t : r) a ->
  Eff r a
cachingReadingInState = interpret \_ -> \case
  GetNodeMetadata nid -> withEarlyReturn do
    whenM (gets @(Set NID) (member nid)) (returnEarly @(Maybe (Node t ())) Nothing)
    cached <-
      gets @(Graph t IsThin) $
        preview (ix nid . asideMetadata (only Fetched))
    withJust cached (returnEarly . Just)
    n <-
      getNodeMetadata nid `onNothingM` do
        modify @(Set NID) $ insertSet nid
        returnEarly @(Maybe (Node t ())) Nothing
    -- stored as it was read: storing it with @at@ would rewrite the nodes
    -- read before it to agree with it about the edges between them
    modify @(Graph t IsThin) $ #nodeMap . at nid ?~ (Fetched <$ n)
    pure $ Just n
  -- of a node that was read, what was read; and a node that isn't there is
  -- remembered so, as when it is read
  GetNodeEdges nid direction labels -> withEarlyReturn do
    whenM (gets @(Set NID) (member nid)) (returnEarly @(Maybe (Node t ())) Nothing)
    cached <-
      gets @(Graph t IsThin) $
        preview (ix nid . asideMetadata (only Fetched))
    withJust cached (returnEarly . Just . edgesOfNode direction labels)
    n <- getNodeEdges nid direction labels
    when (isNothing n) $ modify @(Set NID) (insertSet nid)
    pure n
  TouchNode _ -> error "TouchNode is unsafe while caching reading"
  DeleteNode _ -> error "DeleteNode is unsafe while caching reading"
  InsertEdge _ -> error "InsertEdge is unsafe while caching reading"
  DeleteEdge _ -> error "DeleteEdge is unsafe while caching reading"
  ListNodes -> listNodes @t

runInMemoryGraphMetadataEditing ::
  forall t r a.
  (State (Graph t ()) :> r, ValidTransition t) =>
  Eff (GraphMetadataEditing' t : r) a ->
  Eff r a
runInMemoryGraphMetadataEditing = interpret \_ -> \case
  GetNodeMetadata nid -> gets @(Graph t ()) $ view (at nid)
  GetNodeEdges nid direction labels ->
    edgesOfNodeRead (\n -> gets @(Graph t ()) $ view (at n)) nid direction labels
  TouchNode nid ->
    modify @(Graph t ()) $
      -- it is important that we only write emptyNode if the node does not exist
      -- otherwise we will overwrite the node with an empty node
      at nid %~ Just . fromMaybe (emptyNode nid)
  DeleteNode nid -> modify @(Graph t ()) $ at nid .~ Nothing
  InsertEdge edge -> modify @(Graph t ()) $ Models.Graph.insertEdge edge
  DeleteEdge edge -> modify @(Graph t ()) $ Models.Graph.deleteEdge edge
  ListNodes -> gets @(Graph t ()) $ keysSet . view #nodeMap

graphFromGraphMetadataEditing ::
  forall t a.
  ( ValidTransition t,
    HasCallStack
  ) =>
  Eff '[GraphMetadataEditing' t] a ->
  Graph t ()
graphFromGraphMetadataEditing =
  runPureEff
    . execStateLocal emptyGraph
    . runInMemoryGraphMetadataEditing @t
    . inject

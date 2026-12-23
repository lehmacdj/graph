{-# LANGUAGE AllowAmbiguousTypes #-}

module Graph.Utils where

import Control.Lens
import Error.Missing
import Graph.FreshNID
import Graph.GraphDataEditing
import Graph.GraphEditing (HasGraph)
import Graph.GraphMetadataEditing
import Graph.NodeLocated
import Models.Connect
import Models.Edge
import Models.NID
import Models.Node
import MyPrelude
import Witherable

getNodes ::
  forall t effs.
  (GraphMetadataEditing' t :> effs) =>
  [NID] ->
  Eff effs [Node t ()]
getNodes = wither (getNodeMetadata @t)

getNodeSem ::
  forall t effs.
  (Members [GraphMetadataEditing' t, Error Missing] effs) =>
  NID ->
  Eff effs (Node t ())
getNodeSem nid =
  getNodeMetadata @t nid >>= \case
    Nothing -> throwMissing nid
    Just n -> pure n

-- | Like 'getNodeSem' but also fetch the node's data
getNodeWithDataSem ::
  forall t effs.
  (Members [GraphMetadataEditing' t, GraphDataEditing, Error Missing] effs) =>
  NID ->
  Eff effs (Node t (Maybe ByteString))
getNodeWithDataSem nid = do
  n <- getNodeSem @t nid
  d <- getRawData nid
  pure (n $> d)

-- | Make it so that the node in the graph with n ^. #nid, has supersets of
-- in and out transitions present in n.
-- Also sets the data to the data in n.
-- We can't delete edges, because in some implementations that requires
-- mapping over every other node, which might be too expensive.
insertNode ::
  forall t effs.
  (Error Missing :> effs, HasGraph t effs) =>
  Node t (Maybe ByteString) ->
  Eff effs ()
insertNode n = do
  let nid = n ^. #nid
  touchNode @t nid
  setRawData nid n.rawData
  let esOut = toListOf (#outgoing . folded . to (outgoingEdge nid)) n
      esIn = toListOf (#incoming . folded . to (`incomingEdge` nid)) n
  forM_ esIn insertEdge
  forM_ esOut insertEdge

currentNode ::
  forall t effs.
  (Members [GraphMetadataEditing' t, GraphDataEditing, GetLocation, Error Missing] effs) =>
  Eff effs (Node t (Maybe ByteString))
currentNode = currentLocation >>= getNodeWithDataSem

-- | nid `transitionsVia` t finds a node that can be transitioned to via the
-- transition t from the node at nid. ThrowMissing if nid not in graph
transitionsVia ::
  (Members [FreshNID, Error Missing] effs, HasGraph t effs) =>
  NID ->
  t ->
  Eff effs NID
transitionsVia nid t = do
  -- only its edges with the label: a node may have many others
  n <- getNodeEdges nid Out (Just (singletonSet t)) `onNothingM` throwMissing nid
  case matchConnect t n.outgoing of
    [] -> nid `transitionsFreshVia` t
    -- generalize the choice of node here to an parameter?
    -- makes sense if we run into trouble with this choosing an arbitrary trans
    n' : _ -> pure n'

-- | nid `transitionsFreshVia` t creates a new transition t from the node at nid
-- and returns the error, or throws if something went wrong
transitionsFreshVia ::
  forall t effs.
  (Members [FreshNID, Error Missing] effs, HasGraph t effs) =>
  NID ->
  t ->
  Eff effs NID
transitionsFreshVia nid t = do
  -- only whether it is there, which its edges with the label (none, or
  -- few) tell, of a node that may have many others
  _ <- getNodeEdges @t nid Out (Just (singletonSet t)) `onNothingM` throwMissing nid
  nid' <- freshNID
  touchNode @t nid'
  insertEdge (Edge nid t nid')
  pure nid'

-- | The list of nodes are taken in the graph, unless they don't exist or
-- except for the last edge which is always unique
transitionsViaManyFresh ::
  forall t effs.
  (Members [FreshNID, Error Missing] effs, HasGraph t effs) =>
  NID ->
  [t] ->
  Eff effs NID
transitionsViaManyFresh nid = \case
  [] -> pure nid
  [x] -> transitionsFreshVia nid x
  x : xs -> transitionsVia nid x >>= (`transitionsViaManyFresh` xs)

transitionsViaMany ::
  forall t effs.
  (Members [FreshNID, Error Missing] effs, HasGraph t effs) =>
  NID ->
  [t] ->
  Eff effs NID
transitionsViaMany nid = \case
  [] -> pure nid
  x : xs -> transitionsVia nid x >>= (`transitionsViaMany` xs)

transitionsViaManyTo ::
  forall t effs seq.
  ( Members [FreshNID, Error Missing] effs,
    HasGraph t effs,
    IsSequence seq,
    Element seq ~ t
  ) =>
  NID ->
  NonNull seq ->
  NID ->
  Eff effs ()
transitionsViaManyTo s transitions t = do
  secondToLast <- transitionsViaMany s (toList (init transitions))
  insertEdge (Edge secondToLast (last transitions) t)

-- | Merge @other@ into @survivor@: @survivor@ keeps its NID and its data
-- and gains those of @other@'s edges that it lacks (edges between the two
-- become self loops); @other@ and its data are deleted. Nothing that stays
-- is removed and added again: on a synced graph that would undo concurrent
-- removals of the survivor's edges and changes of its data elsewhere
-- (docs/storage-sync-next/merge-semantics.md, "Commands change only what changes"). Merging a
-- node into itself does nothing.
mergeNode ::
  forall t effs.
  (Members [FreshNID, Error Missing] effs, HasGraph t effs) =>
  NID ->
  NID ->
  Eff effs ()
mergeNode survivor other
  | survivor == other = pure ()
  | otherwise = do
      n1 <- getNodeSem @t survivor
      n2 <- getNodeSem @t other
      let renamed n = if n == other then survivor else n
          moved e = Edge (renamed e.source) e.transition (renamed e.sink)
          gained = mapSet moved (nodeEdges n2) `difference` nodeEdges n1
      traverse_ insertEdge gained
      deleteNode @t other

-- | Merge each of @others@ into @survivor@ (see 'mergeNode'): it keeps its
-- NID and its data, and the data of the others is discarded.
mergeNodes ::
  forall t effs mono.
  ( Members [FreshNID, Error Missing] effs,
    HasGraph t effs,
    MonoFoldable mono,
    Element mono ~ NID
  ) =>
  NID ->
  mono ->
  Eff effs ()
mergeNodes survivor = mapM_ (mergeNode @t survivor)

-- | Create a node with the same transitions as the original node.
-- Self loops are preserved as self loops on the new node.
cloneNode ::
  forall t effs.
  (Members [FreshNID, Error Missing] effs, HasGraph t effs) =>
  NID ->
  Eff effs NID
cloneNode nid = do
  nid' <- freshNID
  n <- getNodeWithDataSem @t nid
  let i = selfLoopify nid nid' n.incoming
      o = selfLoopify nid nid' n.outgoing
  insertNode @t (Node nid' i o n.rawData)
  pure nid'

-- | Caution: using this function is unsafe if the number re-written to is
-- defined in the graph. It will probably overwrite stuff in unpredictable
-- ways in that case.
unsafeRenumberNode ::
  (Error Missing :> effs, HasGraph Text effs) =>
  -- | Node to rewrite on left, number to be rewritten to on right
  (NID, NID) ->
  Eff effs ()
unsafeRenumberNode (nid, nid') = do
  n <- getNodeWithDataSem @Text nid
  let i = selfLoopify nid nid' n.incoming
      o = selfLoopify nid nid' n.outgoing
  insertNode @Text (Node nid' i o n.rawData)
  deleteNode @Text nid

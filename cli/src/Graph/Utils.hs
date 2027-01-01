{-# LANGUAGE AllowAmbiguousTypes #-}

module Graph.Utils where

import Error.Missing
import Graph.FreshNID
import Graph.GraphEditing (HasGraph)
import Graph.GraphMetadataEditing
import Models.Connect
import Models.Edge
import Models.NID
import Models.Node
import MyPrelude

getNodeSem ::
  forall t effs.
  (Members [GraphMetadataEditing' t, Error Missing] effs) =>
  NID ->
  Eff effs (Node t ())
getNodeSem nid =
  getNodeMetadata @t nid >>= \case
    Nothing -> throwMissing nid
    Just n -> pure n

-- | Fail if the node isn't there, without reading its edges, which can be very
-- many
checkNodeThere ::
  forall t effs.
  (Members [GraphMetadataEditing' t, Error Missing] effs, Ord t) =>
  NID ->
  Eff effs ()
checkNodeThere nid = void $ getNodeEdges @t nid Out (Just mempty) `onNothingM` throwMissing nid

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
-- (docs/storage-sync/merge-semantics.md, "Commands change only what changes"). Merging a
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
      void $ deleteNode @t other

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

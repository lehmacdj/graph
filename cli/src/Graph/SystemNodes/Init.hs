-- | The system nodes of a graph whose labels are texts ("Graph.TextLabels")
module Graph.SystemNodes.Init
  ( createSystemNodes,
    lacksSystemParts,
    systemEdges,
    SystemParts (..),
  )
where

import Graph.GraphMetadataEditing
import Graph.SystemNodes
import Models.Edge
import Models.Label
import Models.NID
import Models.Node
import MyPrelude

-- | The edges that every graph has between its system nodes
systemEdges :: [Edge Text]
systemEdges =
  [ Edge systemNodeNID "origin" nilNID,
    Edge systemNodeNID "tags" tagsNID,
    Edge systemNodeNID "import-dates" importDatesNID,
    Edge systemNodeNID "file-hashes" fileHashesNID,
    Edge systemNodeNID "import-urls" importUrlsNID,
    Edge systemNodeNID "historical-special-nodes" historicalSystemNodesNID,
    Edge historicalSystemNodesNID "sequence-ids" sequenceIDsNID,
    Edge systemNodeNID "mime-types" mimeTypesNID,
    Edge systemNodeNID "file-extensions" fileExtensionsNID
  ]

-- | Make sure that the system nodes and the edges to them exist. What is
-- there already is left alone, so on a graph that has them all this only
-- reads: an edit there would be refused for damage that it has nothing to do
-- with (an edge counts as there if either of its two nodes records it;
-- whether both do is for fsck to say).
--
-- Returns what it added to a graph that was there already: the nodes that it
-- created, whose files were lost or which the version of @ge@ that made the
-- graph didn't have, and the edges that it added between nodes that were both
-- there. Nothing is returned for a new graph, which has no node file but
-- perhaps that of the origin: there creating them is no news.
createSystemNodes ::
  forall effs. (GraphMetadataEditing :> effs) => Eff effs SystemParts
createSystemNodes = do
  hadSystemNodes <- isJust <$> getNodeMetadata @LabelRef systemNodeNID
  -- only listed for a graph without the system node, so not on every start
  isNew <-
    if hadSystemNodes
      then pure False
      else all (== nilNID) <$> listNodes @LabelRef
  created <- catMaybes <$> traverse ensureNode systemNodes
  inserted <- catMaybes <$> traverse ensureEdge systemEdges
  pure
    if isNew
      then SystemParts [] []
      else
        SystemParts
          { nodes = created,
            -- the edge to a node that was created says nothing more
            edges =
              filter
                (\e -> e.source `notElem` created && e.sink `notElem` created)
                inserted
          }
  where
    ensureNode nid =
      getNodeMetadata @LabelRef nid >>= \case
        Just _ -> pure Nothing
        Nothing -> touchNode @LabelRef nid $> Just nid
    ensureEdge :: Edge Text -> Eff effs (Maybe (Edge Text))
    ensureEdge e = do
      source <- getNodeMetadata e.source
      sink <- getNodeMetadata e.sink
      let labelled = textLabelRef <$> e
          recorded =
            maybe False (member (outConnect labelled) . (.outgoing)) source
              || maybe False (member (inConnect labelled) . (.incoming)) sink
      if recorded then pure Nothing else insertEdge labelled $> Just e

-- | Whether 'createSystemNodes' would add something: whether a system node
-- or an edge between them is missing. It only reads.
lacksSystemParts :: (GraphMetadataEditing :> effs) => Eff effs Bool
lacksSystemParts = do
  nodes <- traverse (getNodeMetadata @LabelRef) systemNodes
  let recorded e =
        any (maybe False (member (outConnect e) . (.outgoing))) (lookupNode e.source)
          || any (maybe False (member (inConnect e) . (.incoming))) (lookupNode e.sink)
      lookupNode n = lookup n (zip systemNodes nodes)
  pure (any isNothing nodes || not (all (recorded . fmap textLabelRef) systemEdges))

-- | The system nodes, which every graph has
systemNodes :: [NID]
systemNodes =
  [ systemNodeNID,
    nilNID,
    tagsNID,
    importDatesNID,
    fileHashesNID,
    importUrlsNID,
    historicalSystemNodesNID,
    sequenceIDsNID,
    mimeTypesNID,
    fileExtensionsNID
  ]

-- | System nodes and edges between them
data SystemParts = SystemParts
  { nodes :: [NID],
    edges :: [Edge Text]
  }
  deriving stock (Eq, Show, Generic)

{-# LANGUAGE TemplateHaskell #-}

-- | The effect of finding out about the labels of a graph, which are nodes
-- (docs/storage-sync-next/labels-and-system-nodes.md), and about what only a
-- graph whose labels are nodes keeps: the times of its nodes, and which nodes
-- have some content. What stores the graph interprets it, with the effects of
-- editing the graph.
module Graph.Labels where

import Graph.GraphMetadataEditing
import Models.Augmentation.Fetcher
import Models.Label
import Models.NID
import Models.Node
import Models.Path (TypedLabel)
import MyPrelude

data Labels :: Effect where
  -- | What is known of each of the labels
  GetLabelInfos :: Set NID -> Labels m (Map NID LabelInfo)
  -- | The labels that something typed finds. A text finds the plain labels that
  -- have it, and those that the index has under it. An id finds that label if
  -- it exists; it is refused if the label doesn't have the text typed with it.
  FindLabels :: TypedLabel -> Labels m (Set NID)
  -- | The plain label for a new edge, which is created if there is none: to
  -- be asked for only when the edge is certain to be written
  PlainLabelFor :: Text -> Labels m LabelRef
  -- | How many plain labels the transaction has created
  CreatedPlainLabels :: Labels m Int
  -- | Whether the graph's labels are nodes, and not texts ("Graph.TextLabels").
  -- Such a graph has no tree of dates and no index of file hashes: it keeps
  -- the times and the hashes itself, for 'GetNodeTimes' and
  -- 'NodesWithContent', which know nothing in other graphs.
  LabelsAreNodes :: Labels m Bool
  GetNodeTimes :: NID -> Labels m NodeTimes
  -- | The nodes that have the data with this SHA-256 hash
  NodesWithContent :: ByteString -> Labels m (Set NID)

-- | When a node was created and last changed, as far as that is known
data NodeTimes = NodeTimes {created :: Maybe UTCTime, modified :: Maybe UTCTime}
  deriving stock (Eq, Show, Generic)

makeEffect ''Labels

fetchLabelInfo :: (Labels :> r) => Fetcher (Eff r) LabelInfo
fetchLabelInfo = fetcher (OtherLabel mempty mempty) getLabelInfos

-- | The node with what is known of its labels
knowingLabels ::
  (Labels :> r) => Maybe (Node LabelRef a) -> Eff r (Maybe (Node KnownLabel a))
knowingLabels = traverse (labelsWith fetchLabelInfo)

-- | 'FindLabels', with what is known of each
labelsNamed :: (Labels :> r) => TypedLabel -> Eff r (Set KnownLabel)
labelsNamed typed = do
  found <- findLabels typed
  setFromList . map (uncurry Label) . mapToList
    <$> fetchAll fetchLabelInfo found

-- | What a path is matched against needs both
type LabelledReading r = (GraphMetadataReading :> r, Labels :> r)

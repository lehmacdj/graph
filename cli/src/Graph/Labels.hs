{-# LANGUAGE TemplateHaskell #-}

-- | The effect of finding out about the labels of a graph, which are nodes
-- (docs/storage-sync-next/labels-and-system-nodes.md). What stores the graph
-- interprets it, with the effects of editing the graph.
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

module Graph.Augmentation where

import Data.Map.Strict qualified as Map
import Graph.GraphMetadataEditing
import Models.Augmentation.Fetcher
import Models.Label
import Models.NID
import Models.Node
import MyPrelude

-- | The nodes that are there of these, with what the fetcher finds out, but
-- without their edges: a node that is listed can have any number of them
getNodesWith ::
  (Members '[GraphMetadataReading] r) =>
  Fetcher (Eff r) a ->
  Set NID ->
  Eff r (Map NID (Node LabelRef a))
getNodesWith augmentation nids
  | null nids = pure mempty
  | otherwise = do
      nodes <- catMaybes <$> traverse alone (toList nids)
      augmentations <- fetchAll augmentation nids
      pure $ Map.intersectionWith ($>) (mapFromList [(n.nid, n) | n <- nodes]) augmentations
  where
    alone n = getNodeEdges n Out (Just mempty)

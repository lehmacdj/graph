module Graph.Augmentation where

import Data.Map.Strict qualified as Map
import Graph.GraphMetadataEditing
import Models.Augmentation.Fetcher
import Models.Label
import Models.NID
import Models.Node
import MyPrelude

-- | The nodes that are there of these, with what the fetcher finds out
getNodesWith ::
  (Members '[GraphMetadataReading] r) =>
  Fetcher (Eff r) a ->
  Set NID ->
  Eff r (Map NID (Node LabelRef a))
getNodesWith augmentation nids
  | null nids = pure mempty
  | otherwise = do
      nodes <- catMaybes <$> traverse getNodeMetadata (toList nids)
      augmentations <- fetchAll augmentation nids
      pure $ Map.intersectionWith ($>) (mapFromList [(n.nid, n) | n <- nodes]) augmentations

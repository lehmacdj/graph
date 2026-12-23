module Graph.Augmentation where

import Graph.GraphMetadataEditing
import Models.Augmentation.Fetcher
import Models.Label
import Models.NID
import Models.Node
import MyPrelude

getNodeWith ::
  (Members '[GraphMetadataReading] r) =>
  Fetcher (Eff r) a ->
  NID ->
  Eff r (Maybe (Node LabelRef a))
getNodeWith augmentation nid = do
  n <- getNodeMetadata nid
  a <- fetchOne augmentation nid
  pure $ fmap ($> a) n

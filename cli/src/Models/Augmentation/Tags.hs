module Models.Augmentation.Tags where

import Graph.GraphMetadataEditing
import Graph.Labels
import Graph.PathPattern.Resolve
import Graph.Paths
import Graph.SystemNodes
import Models.Common
import Models.Edge
import Models.Label
import Models.NID
import Models.Path.Simple
import Models.Path.TH
import Models.PathPattern.Match (routeLastEdges)
import MyPrelude

newtype Tags = Tags {tags :: Set Text}
  deriving (Eq, Show, Ord, Generic)

instance ShowableAugmentation Tags where
  augmentationProperties (Tags ts) =
    [(Just "tags", ("[" ++) . (++ "]") $ intercalate ", " (toList ts))]

fetchTags ::
  (LabelledReading r) =>
  NID ->
  Eff r Tags
fetchTags nid = do
  mp <-
    resolvePath
      nid
      [path| ~*/%{excludedLargeSystemNodes}/~*/%{Absolute tagsNID} |]
  let tags =
        setFromList
          [ labelAsTyped e.transition
          | r <- mp.resolutions,
            es <- toList (routeLastEdges r),
            e <- toList es
          ]
  pure $ Tags tags

writeTags ::
  (Members '[GraphMetadataEditing] r) =>
  NID ->
  Tags ->
  Eff r ()
writeTags _ _ = error "unimplemented"

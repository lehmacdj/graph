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
  -- edges with other labels out of a tag say something about the tag; in
  -- node files, whose labels are texts, every edge counts
  onlyMembers <- labelsAreNodes
  let tagged
        | onlyMembers = [path| ~./%{excludedLargeSystemNodes}/~*/%{Absolute tagsNID} |]
        | otherwise = [path| ~*/%{excludedLargeSystemNodes}/~*/%{Absolute tagsNID} |]
  mp <- resolvePath nid tagged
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

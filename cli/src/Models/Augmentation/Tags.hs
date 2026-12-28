module Models.Augmentation.Tags where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Graph.GraphMetadataEditing
import Graph.Labels
import Graph.PathPattern.Resolve
import Graph.Paths
import Graph.SystemNodes
import Models.Augmentation.Fetcher
import Models.Common
import Models.Connect
import Models.Edge
import Models.Label
import Models.NID
import Models.Node
import Models.Path (memberLabel)
import Models.Path.Simple
import Models.Path.TH
import Models.PathPattern.Match (routeLastEdges)
import MyPrelude

newtype Tags = Tags {tags :: Set Text}
  deriving (Eq, Show, Ord, Generic)

instance ShowableAugmentation Tags where
  augmentationProperties (Tags ts) =
    [(Just "tags", ("[" ++) . (++ "]") $ intercalate ", " (toList ts))]

-- | The tags of nodes. In a graph whose labels are nodes, the edges to all tags
-- are read once, and of each node only the edges from what it is a member of: a
-- listing can have thousands of nodes, and a graph hundreds of tags. Only the
-- names of tags that one of the nodes has are read, which takes longest.
fetchTags :: (LabelledReading r) => Fetcher (Eff r) Tags
fetchTags = fetcher (Tags mempty) \nids ->
  labelsAreNodes >>= \case
    False -> sequenceA (Map.fromSet tagsByPath nids)
    -- edges with other labels out of a tag say something about the tag; in
    -- node files, whose labels are texts, every edge counts
    True -> do
      member' <- Set.map withoutInfo <$> labelsNamed memberLabel
      memberOf <-
        sequenceA . flip Map.fromSet nids $ \n ->
          foldMap (Set.map (.node) . (.incoming)) <$> getNodeEdges n In (Just member')
      let used = fold memberOf :: Set NID
          onlyUsed n = n {outgoing = filterSet ((`member` used) . (.node)) n.outgoing}
      named <-
        foldMap (.outgoing)
          <$> (getNodeEdges tagsNID Out Nothing >>= knowingLabels . fmap onlyUsed)
      let names =
            Map.fromListWith
              (<>)
              [ (c.node, singletonSet (labelAsTyped c.transition))
              | c <- toList named,
                c.node `notMember` excludedLargeSystemNodeNIDs
              ]
      pure $ map (Tags . foldMap (\n -> findWithDefault mempty n names)) memberOf

-- | The tags of a node of a graph of node files
tagsByPath :: (LabelledReading r) => NID -> Eff r Tags
tagsByPath nid = do
  mp <- resolvePath nid [path| ~*/%{excludedLargeSystemNodes}/~*/%{Absolute tagsNID} |]
  pure . Tags . setFromList $
    [ labelAsTyped e.transition
    | r <- mp.resolutions,
      es <- toList (routeLastEdges r),
      e <- toList es
    ]

writeTags ::
  (Members '[GraphMetadataEditing] r) =>
  NID ->
  Tags ->
  Eff r ()
writeTags _ _ = error "unimplemented"

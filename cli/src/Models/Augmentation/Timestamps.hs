module Models.Augmentation.Timestamps where

import Graph.GraphMetadataEditing
import Graph.Labels
import Graph.PathPattern.Resolve
import Graph.Paths
import Graph.SystemNodes
import Models.Common
import Models.Label
import Models.NID
import Models.Path.Simple
import Models.Path.TH
import Models.PathPattern.Match (ConcreteHop (..), ConcreteRoute (..), selectedRoutes)
import MyPrelude

data Timestamps = Timestamps
  { timestamps :: Set UTCTime,
    -- | whether they are all of the node's times, or only when it was created
    -- and when it was last changed
    areAll :: Bool
  }
  deriving (Eq, Show, Ord, Generic)

instance ShowableAugmentation Timestamps where
  augmentationProperties (Timestamps ts _) = case fromNullable ts of
    Nothing -> []
    Just ts' ->
      [ ( Just "timestamp",
          pack $ formatTime defaultTimeLocale "%Y-%m-%d %H:%M" (maximum ts')
        )
      ]

fetchTimestamps ::
  (LabelledReading r) =>
  NID ->
  Eff r Timestamps
fetchTimestamps nid =
  labelsAreNodes >>= \case
    True -> do
      times <- getNodeTimes nid
      pure $ Timestamps (setFromList (catMaybes [times.created, times.modified])) False
    False -> timestampsInTree nid

-- | The times at which the node is in the tree of dates
timestampsInTree :: (LabelledReading r) => NID -> Eff r Timestamps
timestampsInTree nid = do
  mp <-
    resolvePath
      nid
      [path|
        ~regex:"[0-9]{2}:[0-9]{2}:[0-9]{2}\.[0-9]{12}"/%{excludedLargeSystemNodes}
        /~regex:"[0-9]{2}"/%{excludedLargeSystemNodes}
        /~regex:"[0-9]{2}"/%{excludedLargeSystemNodes}
        /~regex:"[0-9]{4}"/%{Absolute importDatesNID}
      |]
  let listUncurry4 f = \case
        [a, b, c, d] -> f a b c d
        _ -> error "Expected exactly four elements"
  concatMap selectedRoutes mp.resolutions
    & mapMaybe
      ( listUncurry4 timeFromDateStrings
          . reverse
          . map (unpack . labelAsTyped . (.label))
          . (.hops)
      )
    & setFromList
    & (`Timestamps` True)
    & pure

writeTimestamps ::
  (Members '[GraphMetadataEditing] r) =>
  NID ->
  Timestamps ->
  Eff r ()
writeTimestamps _ _ = error "unimplemented"

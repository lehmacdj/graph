module Models.Augmentation.Timestamps where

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

-- | When a node was created and last changed, as far as that is known
data Timestamps = Timestamps
  { created :: Maybe UTCTime,
    modified :: Maybe UTCTime,
    -- | how many times the tree of dates has for the node; none in a graph
    -- without one
    inTree :: Int
  }
  deriving (Eq, Show, Ord, Generic)

instance ShowableAugmentation Timestamps where
  augmentationProperties ts =
    [ (Just "timestamp", pack $ formatTime defaultTimeLocale "%Y-%m-%d %H:%M" t)
    | t <- toList ts.modified
    ]

fetchTimestamps ::
  (LabelledReading r) =>
  NID ->
  Eff r Timestamps
fetchTimestamps nid =
  labelsAreNodes >>= \case
    True -> do
      times <- getNodeTimes nid
      pure $ Timestamps times.created times.modified 0
    False -> timestampsInTree nid

-- | The times at which the node is in the tree of dates: the earliest is when it
-- was created, as an import reads it too, and the latest when it was last changed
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
    & (setFromList :: [UTCTime] -> Set UTCTime)
    & (\times -> Timestamps (minimumMay times) (maximumMay times) (length times))
    & pure

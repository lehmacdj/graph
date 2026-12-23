module Graph.Time where

import Data.Set qualified as Set
import Effect.IOWrapper.GetTime
import Effectful.State.Dynamic
import Error.Missing
import Graph.FreshNID
import Graph.GraphEditing (HasGraph)
import Graph.Labels
import Graph.SystemNodes
import Graph.Utils
import Models.Label
import Models.NID
import MyPrelude

-- | Tag the current node with a path to it that represents the current time
tagWithTime ::
  (Members [FreshNID, Error Missing, GetTime, Labels] effs, HasGraph LabelRef effs) =>
  NID ->
  Eff effs ()
tagWithTime targetNID = tagNodesWithTime (singletonSet targetNID)

-- | Tag several nodes with one instant.
tagNodesWithTime ::
  (Members [FreshNID, Error Missing, GetTime, Labels] effs, HasGraph LabelRef effs) =>
  Set NID ->
  Eff effs ()
tagNodesWithTime nodes = do
  time <- currentTime
  tagWith time nodes

-- | Link the nodes to the instant in the tree of dates, if the graph has one
tagWith ::
  (Members [FreshNID, Error Missing, Labels] effs, HasGraph LabelRef effs) =>
  UTCTime ->
  Set NID ->
  Eff effs ()
tagWith time nodes = unlessM ((null nodes ||) <$> labelsAreNodes) do
  labels <- traverse plainLabelFor (toNullable (timeToDateStrings time))
  traverse_ (transitionsViaManyTo importDatesNID (impureNonNull labels)) nodes

-- | Intercept FreshNID effects & tag all fresh NIDs created with the date
taggingFreshNodesWithTime ::
  forall a effs.
  (Members [FreshNID, Error Missing, GetTime, Labels] effs, HasGraph LabelRef effs) =>
  Eff effs a ->
  Eff effs a
taggingFreshNodesWithTime action = evalStateLocal @(Set NID) mempty $ do
  let interceptor = interpose \_ -> \case
        FreshNID -> do
          newNID <- freshNID
          modify @(Set NID) $ Set.insert newNID
          pure newNID
  result <- interceptor (raise action)
  -- though you could achieve the same effect of all of the nodes having the
  -- same time by using `collapsingTimeToInstant` that would require mutating
  -- the graph during the interceptor & would lead to weird ordering problems
  -- where for example the node created `importData` might be created before
  -- it compares with the hash of the data.
  time <- currentTime
  get @(Set NID) >>= tagWith time
  pure result

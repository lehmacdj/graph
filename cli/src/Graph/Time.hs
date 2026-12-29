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
  -- Giving each node the time of the start as it is made would also give all
  -- the same time. But it would mutate the graph during the interceptor, and
  -- lead to weird ordering problems: `importData` might, for example, create
  -- its node before it compares with the hash of the data.
  time <- currentTime
  get @(Set NID) >>= tagWith time
  pure result

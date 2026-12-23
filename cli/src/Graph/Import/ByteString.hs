module Graph.Import.ByteString where

import DAL.Log.Operation (contentHash)
import Data.Digest.Pure.SHA
import Effect.IOWrapper.GetTime
import Effectful.State.Dynamic
import Error.Missing
import Graph.FreshNID
import Graph.GraphDataEditing
import Graph.GraphEditing (HasGraph)
import Graph.GraphMetadataEditing
import Graph.Labels
import Graph.SystemNodes
import Graph.TextLabels
import Graph.Time
import Graph.Types
import Graph.Utils
import Models.Augmentation.Standing (Standing (..))
import Models.Edge (Edge' (..))
import Models.FileDates
import Models.Graph (Graph, emptyGraph)
import Models.Label
import Models.MimeType
import Models.NID
import Models.Node
import MyPrelude
import System.Random (mkStdGen)
import Utils.Testing

computeSHA :: ByteString -> Text
computeSHA = pack . showDigest . sha512 . fromStrict

-- | Data to import, with the hash that the graph finds it by (its edge
-- from the system node of hashes), which is computed once the data is,
-- before the transaction that imports it; and the hash that a SQLite graph
-- knows content by, which is computed when it is first needed: before that
-- transaction too ('Graph.Command.storingBlobsFirst'), and never for node
-- files.
data Imported = Imported
  { content :: ByteString,
    sha :: !Text,
    digest :: ByteString,
    -- | found before that transaction, and only for a SQLite graph
    mimeType :: Maybe MimeType
  }

imported :: ByteString -> Imported
imported content = Imported content (computeSHA content) (contentHash content) Nothing

-- | Import what was fetched from the URL (fetched before the transaction
-- that this runs in, which may not wait for the network), under the system
-- node of imported URLs
importUrl ::
  (Members [FreshNID, Error Missing, GetTime, Labels] effs, HasGraph LabelRef effs) =>
  HttpUrl ->
  Imported ->
  Eff effs NID
importUrl url = importUnder importUrlsNID (httpUrlText url) noFileDates

-- | Import data to a node that an edge with the text leads to from the given
-- one. What was imported there already changes nothing: the edge is only made
-- sure of. A new node gets the dates of the file that it is imported from.
--
-- Where labels are texts, data has one node, which its hash finds. Otherwise
-- it goes to a node that has the data already
-- (docs/storage-sync-next/imports-types-and-migration.md, "Reusing a node with
-- the same content"): one that such an edge leads to, or else the first by id
-- that has the type found for it too and whose data isn't in conflict. If there
-- is none, a new node gets the data and its type.
importUnder ::
  (Members [FreshNID, Error Missing, GetTime, Labels] effs, HasGraph LabelRef effs) =>
  NID ->
  Text ->
  FileDates ->
  Imported ->
  Eff effs NID
importUnder parent text dates d =
  labelsAreNodes >>= \case
    False -> do
      n <- importData d
      label <- plainLabelFor text
      let edge = Edge parent label n
      unlessM (edgeExists edge) (insertEdge edge)
      pure n
    True -> do
      same <- nodesWithContent d.digest
      children <- childrenNamed parent text
      case filter (`member` same) children of
        n : _ -> pure n
        [] ->
          foldr (\n next -> isSameFile d n >>= bool next (pure (Just n))) (pure Nothing) (toList same) >>= \case
            Just n -> do
              label <- plainLabelFor text
              insertEdge (Edge parent label n)
              pure n
            Nothing -> do
              n <- newChild parent text dates
              writeHashedData n d.digest d.content
              traverse_ (writeType n) d.mimeType
              pure n

-- | Whether a node with the data has the type found for it too, which a label
-- never has, and isn't in conflict
isSameFile :: (LabelledReading r) => Imported -> NID -> Eff r Bool
isSameFile d n = do
  types <- typesOf n
  standing <- getStanding n
  pure (standing.contents < 2 && any ((== d.mimeType) . Just . (.name)) types)

-- | Find the node for the data by its hash, or create one tagged with the
-- current time; data already in the graph keeps the time it was first
-- imported.
importData ::
  (Members [FreshNID, Error Missing, GetTime, Labels] effs, HasGraph LabelRef effs) =>
  Imported ->
  Eff effs NID
importData d = do
  label <- plainLabelFor d.sha
  nnid <- taggingFreshNodesWithTime $ fileHashesNID `transitionsVia` label
  writeHashedData nnid d.digest d.content
  pure nnid

test_importData :: TestTree
test_importData =
  testGroup
    "importData"
    [ testCase "importing data again leaves the graph unchanged" $
        importing ["a", "a"] @?= importing ["a"],
      testCase "different data is imported separately" $
        assertBool "graphs differ" (importing ["a", "b"] /= importing ["a"])
    ]
  where
    -- the metadata after importing each of the data at increasing times
    importing :: [ByteString] -> Either Missing (Graph Text ())
    importing ds =
      runPureEff
        . evalStateLocal (mkStdGen 0)
        . evalStateLocal (emptyGraph @Text @(Maybe ByteString) @NID)
        . runInMemoryGraphDataEditing @Text
        . runErrorNoCallStack @Missing
        . execStateLocal (emptyGraph @Text @())
        . runInMemoryGraphMetadataEditing @Text
        . textLabelsEx
        . runFreshNIDRandom
        . interpretTimeAsMonotonicIncreasingUnixTime
        $ do
          traverse_ (touchNode @LabelRef) [fileHashesNID, importDatesNID]
          traverse_ (importData . imported) ds

module Graph.Import.ByteString where

import DAL.SQLite.Blobs (BlobHash, blobHash)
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
import Graph.Utils
import Models.Edge (Edge' (..))
import Models.Graph (Graph, emptyGraph)
import Models.Label
import Models.NID
import MyPrelude
import System.Random (mkStdGen)
import Utils.Testing

computeSHA :: ByteString -> Text
computeSHA = pack . showDigest . sha512 . fromStrict

-- | Data to import, with the hash that the graph finds it by (its edge
-- from the system node of hashes), which is computed once the data is,
-- before the transaction that imports it; and the hash that a SQLite graph
-- names its blob by, which is computed when it is first needed: when the
-- blob is stored, before that transaction too
-- ('Graph.Command.storingBlobsFirst'), and never for node files.
data Imported = Imported
  { content :: ByteString,
    sha :: !Text,
    blob :: BlobHash
  }

imported :: ByteString -> Imported
imported content = Imported content (computeSHA content) (blobHash content)

-- | Import what was fetched from the URL (fetched before the transaction
-- that this runs in, which may not wait for the network). What was
-- imported already, from this URL, changes nothing: the edge from the
-- system node of imported URLs is only made sure of.
importUrl ::
  (Members [FreshNID, Error Missing, GetTime, Labels] effs, HasGraph LabelRef effs) =>
  URI ->
  Imported ->
  Eff effs NID
importUrl url d = do
  nnid <- importData d
  label <- plainLabelFor (renderURI url)
  let imported = Edge importUrlsNID label nnid
  unlessM (edgeExists imported) (insertEdge imported)
  pure nnid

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
  writeHashedData nnid d.blob d.content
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

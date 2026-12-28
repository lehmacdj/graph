module Graph.Import.ByteString where

import DAL.Log.Operation (contentHash)
import Data.Digest.Pure.SHA
import Effect.IOWrapper.GetTime
import Effectful.State.Dynamic
import Error.Missing
import Error.UserError
import Error.Warn
import Graph.FreshNID
import Graph.GraphDataEditing
import Graph.GraphEditing (HasGraph)
import Graph.GraphMetadataEditing
import Graph.Labels
import Graph.SystemNodes
import Graph.SystemNodes.Shared (systemNodeNamed)
import Graph.TextLabels
import Graph.Time
import Graph.TypeTree
import Graph.Types
import Graph.Utils
import Models.Augmentation.Standing (Standing (..))
import Models.ContentType (Evidence)
import Models.Edge (Edge' (..))
import Models.FileDates
import Models.Graph (Graph, emptyGraph)
import Models.Label
import Models.NID
import MyPrelude
import System.Random (mkStdGen)
import Utils.Testing hiding (edge)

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
    -- | of its type, found before that transaction, and only for a SQLite graph
    evidence :: Maybe Evidence
  }

imported :: ByteString -> Imported
imported content = Imported content (computeSHA content) (contentHash content) Nothing

-- | Import what was fetched from the URL (fetched before the transaction
-- that this runs in, which may not wait for the network), under the system
-- node of imported URLs. Where labels are nodes, that is by the URL's domain
-- (@import-urls -https-> H -example.com-> D -the/rest-> node@).
importUrl ::
  (Members [FreshNID, Error Missing, GetTime, Labels, Warn UserError] effs, HasGraph LabelRef effs) =>
  HttpUrl ->
  Imported ->
  Eff effs NID
importUrl url d =
  withTypeTree $
    labelsAreNodes >>= \case
      False -> importUnder importUrlsNID (httpUrlText url) noFileDates d
      True -> do
        let (domain, rest) = httpUrlParts url
            https = systemNodeNamed "https"
        -- two devices that each import a first URL of a domain make twins
        domains <- childrenNamed https domain
        importInto domains (newChild https domain noFileDates) rest noFileDates d

-- | Import data to a node that an edge with the text leads to from the given
-- one. What was imported there already changes nothing: the edge is only made
-- sure of. A new node gets the dates of the file that it is imported from.
--
-- Where labels are texts, data has one node, which its hash finds.
importUnder ::
  (Members [FreshNID, Error Missing, GetTime, Labels, State TypeTree, Warn UserError] effs, HasGraph LabelRef effs) =>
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
    True -> importInto [parent] (pure parent) text dates d

-- | 'importUnder' where labels are nodes, for a node that has twins or isn't
-- there yet: the first of these nodes gets the edge, or else a new one.
--
-- The data goes to a node that has it already
-- (docs/storage-sync-next/imports-types-and-migration.md, "Reusing a node with
-- the same content"): one that such an edge leads to, or else the first by id
-- that has the type found for it too and whose data isn't in conflict. If there
-- is none, a new node gets the data and its type.
importInto ::
  (Members [FreshNID, Labels, State TypeTree, Warn UserError] effs, HasGraph LabelRef effs) =>
  [NID] ->
  Eff effs NID ->
  Text ->
  FileDates ->
  Imported ->
  Eff effs NID
importInto parents newParent text dates d = do
  same <- nodesWithContent d.digest
  children <- concat <$> traverse (`childrenNamed` text) parents
  case filter (`member` same) children of
    n : _ -> pure n
    [] -> do
      let firstSame = foldr (\n next -> isSameFile d n >>= bool next (pure (Just n)))
      parent <- maybe newParent pure (headMay parents)
      firstSame (pure Nothing) (toList same) >>= \case
        Just n -> do
          label <- plainLabelFor text
          insertEdge (Edge parent label n)
          pure n
        Nothing -> do
          n <- newChild parent text dates
          writeHashedData n d.digest d.content
          traverse_ (writeType n) d.evidence
          pure n

-- | Whether a node with the data has the type found for it too, which a label
-- never has, and isn't in conflict
isSameFile :: (LabelledReading r, State TypeTree :> r) => Imported -> NID -> Eff r Bool
isSameFile d n = do
  tree <- get
  types <- typesOf tree n
  standing <- getStanding n
  let hasIt evidence = hasFoundType tree (fst (findType tree evidence)) types
  pure (standing.contents < 2 && maybe False hasIt d.evidence)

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

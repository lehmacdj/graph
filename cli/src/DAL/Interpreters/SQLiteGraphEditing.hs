-- | The interpreters of 'GraphEditing' that keep the graph in a SQLite
-- graph's log and tables (docs/storage-sync-next/local-database.md), and what
-- runs the transactions of commands.
--
-- What commands may not write by path into the system nodes is refused here,
-- which they all go through; what the store writes there itself does not.
module DAL.Interpreters.SQLiteGraphEditing
  ( runGraphEditingSQLite,
    inOneTransaction,
    retryingForBlobs,
    readingSQLiteGraph,
  )
where

import Control.Exception (fromException)
import DAL.Log.Blobs
import DAL.Log.Database
import DAL.Log.Labels hiding (plainLabelFor)
import DAL.Log.Labels qualified as Labels
import DAL.Log.Merge qualified as Merge
import DAL.Log.Operation (Content (..))
import DAL.Log.Store qualified as Store
import DAL.Log.Unreached (unreachedNodes)
import DAL.Log.Versions qualified as Versions
import DAL.RawGraph
import DAL.SQLite.Database
  ( Hlc (..),
    Tag (..),
    catchingDatabaseErrors,
    databaseFailure,
    metaCount,
  )
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text.Normalize qualified as Normalize
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Effect.IOWrapper.Echo
import Effectful.State.Dynamic (State, state)
import Error.UserError
import Error.Warn
import Graph.GraphDataEditing
import Graph.GraphEditing (GraphEditing)
import Graph.GraphMetadataEditing
import Graph.Labels
import Graph.SystemNodes.Shared (fixedNodes, labelsNID, plainLabelsNID)
import Graph.Versions (SeenVersions (..))
import Models.Augmentation.Standing (Standing (..))
import Models.Edge
import Models.FileDates
import Models.Label
import Models.NID
import Models.Path (TypedLabel, TypedLabel' (..))
import MyPrelude
import System.Directory (doesFileExist)
import System.Random (StdGen, uniform)

-- | Run the action as one transaction of the database, which only reads or
-- may write: what it changes is committed when it returns, and nothing if
-- it fails. What it reads is the graph as the transaction has changed it
-- so far. A node's data is deleted with the node. An action that reads
-- data whose blob is not on this device fails with 'BlobNotDownloaded',
-- for 'retryingForBlobs'.
runGraphEditingSQLite ::
  (Members [RawGraph, State StdGen, IOE, Error UserError] r) =>
  LogGraph ->
  Access ->
  Eff (Concat GraphEditing r) a ->
  Eff r a
runGraphEditingSQLite g access action = do
  writes <- getGraphWrites
  created <- newIORef (0 :: Int)
  -- what the transaction itself fails with (checking the database's
  -- identity, finishing the operation) is the command's error, as what
  -- its steps fail with is
  (`catch` (throwError . databaseFailure))
    . (`catch` \(e :: UserError) -> throwError e)
    $ withTransaction g access (changingGraphFile writes) \tx -> do
      let conn = connection tx
      action
        & interpret
          ( \_ -> \case
              GetNodeMetadata n -> db (Store.nodeWithEdges conn n)
              GetNodeEdges n direction labels ->
                db (Store.nodeConnects conn n direction labels)
              TouchNode n -> db (Store.ensureNode tx n)
              DeleteNode n -> db (Store.deleteNode tx n)
              InsertEdge e -> db (checkWritten tx e >> Store.insertEdge tx (ofIds e))
              DeleteEdge e -> db (checkNotMembership e >> Store.removeEdge tx (ofIds e))
              ListNodes -> db (Store.allNodes conn)
          )
        & interpret
          ( \_ -> \case
              GetLabelInfos ns ->
                db $ mapFromList <$> for (toList ns) \n -> (n,) <$> labelInfo tx n
              FindLabels typed -> db (labelsTyped tx typed)
              PlainLabelFor t -> do
                (n, isNew) <- withRunInIO \run ->
                  run . db . Labels.plainLabelFor tx (run (state @StdGen uniform)) $ t
                when isNew $ modifyIORef' created (+ 1)
                pure (labelRef n)
              CreatedPlainLabels -> readIORef created
              LabelsAreNodes -> pure True
              GetNodeTimes n -> db $ maybe (NodeTimes Nothing Nothing) toTimes <$> Store.nodeTimes conn n
              AddImportedNode n dates ->
                db $ Store.addImportedNode tx n (ofTime <$> dates.created) (ofTime <$> dates.modified)
              NodesWithContent digest -> db (Store.nodesWithContent conn digest)
              GetLabelUses n ->
                db $ setFromList . map (fmap labelRef) <$> Store.edgesOf conn Store.AsLabel n
              GetRedirects n -> db (redirectsOf conn n)
              GetUnreached -> db (unreachedNodes tx)
              GetStanding n ->
                db $ Standing <$> Versions.contentsInConflict conn n <*> Merge.isReappeared conn n
              GetDataContents n -> db (Versions.dataContents tx n)
              GetSeenVersions n -> db do
                versions <- Store.dataVersions conn n
                let tags = [(device, i, j) | Tag device i j <- map (.tag) versions]
                SeenVersions tags <$> metaCount conn "tag_generation"
              ReadContent n digest ->
                db (Versions.versionContent tx n digest >>= Versions.bytesOf tx n)
              CopyContent n digest target -> db do
                checkData target
                Versions.versionContent tx n digest >>= Store.setData tx target
              WriteDataOver n seen bytes -> db do
                checkData n
                generation <- metaCount conn "tag_generation"
                when (generation /= seen.generation) . throwIO . OtherError $
                  "the graph was rebuilt after you opened the data of "
                    <> tshow n
                    <> ", so ge can't tell any more which versions your edit"
                    <> " replaces; open it again to edit it (versions-renamed)"
                let tags = [Tag device i j | (device, i, j) <- seen.tags]
                maybe
                  (Store.setDataReplacing tx n tags Deleted)
                  (Store.setBytesReplacing tx n tags)
                  bytes
              PlanMerge merging -> db (Merge.planMerge tx merging)
              MergeAsPlanned plan -> db (Merge.mergeNodes tx plan)
          )
        & interpret
          ( \_ -> \case
              GetRawData n -> db (Versions.nodeBytes tx n)
              WriteRawData n d -> db (checkData n >> Store.setBytes tx n d)
              WriteHashedData n digest d ->
                db (checkData n >> Store.setHashedBytes tx n digest d)
              DeleteRawData n -> db (checkData n >> Store.setData tx n Deleted)
              GetRawDataSize n ->
                db $
                  Versions.nodeContent tx n <&> \case
                    Deleted -> Nothing
                    Content _ size _ -> Just (fromIntegral size)
              -- only to a node that is there, as in every store
              CopyRawData source target -> db do
                checkData target
                whenM (Store.nodeExists conn target) $
                  Versions.nodeContent tx source >>= Store.setData tx target
              SwapRawData a b -> db do
                checkData a >> checkData b
                whenM ((&&) <$> Store.nodeExists conn a <*> Store.nodeExists conn b) do
                  ofA <- Versions.nodeContent tx a
                  ofB <- Versions.nodeContent tx b
                  Store.setData tx a ofB
                  Store.setData tx b ofA
              -- vi edits a copy of the data, which it then sets
              -- through this effect
              EditingDataOutside n -> db (checkData n)
              PendingDataChanges -> db (nodesWithNewData tx)
          )
  where
    db :: (Members [IOE, Error UserError] es) => IO a -> Eff es a
    db = catchingDatabaseErrors
    ofIds = fmap (.nid) :: Edge LabelRef -> Edge NID
    toTimes times = NodeTimes (toTime <$> times.created) (toTime <$> times.modified)
    toTime (Hlc wall _) = posixSecondsToUTCTime (fromIntegral wall / 1000)
    ofTime time = floor (utcTimeToPOSIXSeconds time * 1000)

-- | The labels that something typed finds ('FindLabels')
labelsTyped :: Transaction -> TypedLabel -> IO (Set NID)
labelsTyped tx = \case
  ByText t -> do
    found <- labelsWithText conn t
    pure (setFromList (found.plain <> found.indexed))
  ById text n ->
    Store.nodeExists conn n >>= \case
      False -> pure mempty
      True -> do
        for_ text \t -> do
          label <- Label n <$> labelInfo tx n
          unless (Normalize.normalize Normalize.NFC t `elem` labelTexts label)
            . throwIO
            . OtherError
            $ "the label "
              <> tshow n
              <> " doesn't have the text "
              <> tshow t
              <> maybe "" (("; its text is " <>) . tshow) (shownText label)
              <> " (label-has-other-text)"
        pure (singletonSet n)
  where
    conn = connection tx

-- | Refuse what may not be written by path under the system nodes of labels: an
-- index entry that readers would not count, and the membership edges of plain
-- labels
checkWritten :: Transaction -> Edge LabelRef -> IO ()
checkWritten tx e = do
  checkNotMembership e
  redirectsOf conn e.transition.nid >>= traverse_ (throwIO . mergedLabel) . NonEmpty.nonEmpty
  when (e.source == labelsNID) do
    unlessM (isPlainLabel conn e.transition.nid) . throwIO . OtherError $
      "an entry of the label index must have a plain label as its key, and "
        <> tshow e.transition.nid
        <> " isn't one (index-key-not-plain)"
    whenM (isPlainLabel conn e.sink) . throwIO . OtherError $
      tshow e.sink
        <> " is a plain label, which its text finds already; the label index"
        <> " is for other labels (index-plain-sink)"
  where
    conn = connection tx
    mergedLabel survivors =
      OtherError $
        "the label "
          <> tshow e.transition.nid
          <> " was merged into "
          <> intercalate " and " (map tshow (toList survivors))
          <> "; label the edge with that (label-is-merged)"

checkNotMembership :: Edge LabelRef -> IO ()
checkNotMembership e =
  when (e.source == plainLabelsNID) . throwIO . OtherError $
    "the edges out of plain-labels ("
      <> tshow plainLabelsNID
      <> ") say which nodes are plain labels, and only creating or deleting"
      <> " a label changes them (plain-labels-by-path)"

-- | Refuse to change the data of a system node, the origin included
checkData :: NID -> IO ()
checkData n =
  when (n `member` fixedNodes) . throwIO . OtherError $
    tshow n
      <> " is a system node, and its data can't be changed"
      <> " (system-node-data)"

-- | Run an action that is an outermost transaction of the graph the way a
-- command's transaction runs (docs/storage-sync-next/local-database.md):
-- what it prints ('Echo', 'Warn') is written once the transaction has
-- ended, since a slow reader of the output would otherwise hold up every
-- writer of the database; and it is run again for a blob that it is to
-- store ('retryingForBlobs'), printing only what the run
-- that ends prints.
inOneTransaction ::
  (Members [Echo, Warn UserError, IOE, Error UserError] r) =>
  LogGraph ->
  Eff r a ->
  Eff r a
inOneTransaction g = retryingForBlobs g . holdingOutput

-- | Run an action that is an outermost transaction of the graph, which is
-- rolled back when it set data whose blobs are not stored
-- ('BlobsNotStored'), and runs again from the start once they are: each is
-- written and flushed to stable storage (which takes a while, with many), so
-- that they are durable before the transaction that refers to them commits,
-- and no transaction waits for that. One that reads data whose blob is not on
-- this device ('BlobNotDownloaded') fails.
retryingForBlobs ::
  (Members [IOE, Error UserError] r) =>
  LogGraph ->
  Eff r a ->
  Eff r a
retryingForBlobs g action = attempt mempty
  where
    attempt stored =
      tryJust runsAgain action >>= \case
        Right result -> pure result
        Left (Left missing@(BlobNotDownloaded _ digest)) -> do
          damaged <- liftIO (doesFileExist (blobPath g.directory digest))
          throwError $
            if damaged
              then blobDamaged g.directory missing
              else blobNotOnDevice missing
        Left (Right (BlobsNotStored blobs)) -> do
          -- one that was stored already and is gone again is not stored
          -- for good
          for_ (find (`member` stored) (keys blobs)) \digest ->
            throwError . OtherError $
              "a blob that was stored in "
                <> pack (blobsDirectory g.directory)
                <> " is gone again; try again (blob-gone "
                <> hashHex digest
                <> ")"
          for_ (toList blobs) store
          -- only their hashes are kept: the run again has the blobs anew
          attempt $! keysSet blobs <> stored
    runsAgain e = (Left <$> fromException e) <|> (Right <$> fromException e)
    store content =
      void (liftIO (storeBlob g.directory (fromStrict content))) `catch` \(e :: IOException) ->
        throwError . OtherError $
          "the data can't be stored in "
            <> pack (blobsDirectory g.directory)
            <> " (blob-write-failed: "
            <> tshow e
            <> ")"

-- | What an action prints, kept until it ends, and then printed: also when
-- it fails, but not when it fails for blobs, since it then runs again
-- ('retryingForBlobs').
holdingOutput ::
  (Members [Echo, Warn UserError, IOE] r) => Eff r a -> Eff r a
holdingOutput action = do
  held <- newIORef ([] :: [Either String UserError])
  let keep :: (IOE :> es) => Either String UserError -> Eff es ()
      keep x = modifyIORef' held (x :)
      replay =
        readIORef held >>= traverse_ (either echo warn) . reverse
  result <-
    tryJust
      runsAgain
      ( action
          & interpose @Echo (\_ (Echo s) -> keep (Left s))
          & interpose @(Warn UserError) (\_ (Warn e) -> keep (Right e))
      )
      `onException` replay
  case result of
    Left e -> throwIO e
    Right a -> replay $> a
  where
    runsAgain :: SomeException -> Maybe SomeException
    runsAgain e
      | isJust (fromException @BlobNotDownloaded e)
          || isJust (fromException @BlobsNotStored e) =
          Just e
      | otherwise = Nothing

-- | Read the graph in one transaction, outside of the effects: for what
-- reads it in bulk (completion, the dump of the tests).
readingSQLiteGraph :: LogGraph -> (Transaction -> IO a) -> IO a
readingSQLiteGraph g = withTransaction g Reading id

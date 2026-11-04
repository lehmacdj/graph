-- | The interpreters of 'GraphEditing' that keep the graph in a SQLite
-- graph's database (docs/storage-sync.md), and what runs the transactions
-- of commands.
module DAL.Interpreters.SQLiteGraphEditing
  ( runGraphEditingSQLite,
    inOneTransaction,
    retryingForBlobs,
    readingSQLiteGraph,
  )
where

import Control.Exception (fromException)
import DAL.RawGraph
import DAL.SQLite.Blobs (blobPath, blobsDirectory, hashHex)
import DAL.SQLite.Database
import DAL.SQLite.Store (BlobNotDownloaded (..), blobDamaged, blobNotOnDevice)
import DAL.SQLite.Store qualified as Store
import DAL.SQLite.Sync (fetchBlob)
import Effect.IOWrapper.Echo
import Error.UserError
import Error.Warn
import Graph.GraphDataEditing
import Graph.GraphMetadataEditing
import MyPrelude
import System.Directory (doesFileExist)

-- | Run the action as one transaction of the database, which only reads or
-- may write: what it changes is committed when it returns, and nothing if
-- it fails. What it reads is the graph as the transaction has changed it
-- so far. A node's data is deleted with the node. An action that reads
-- data whose blob is not on this device fails with 'BlobNotDownloaded',
-- for 'retryingForBlobs'.
runGraphEditingSQLite ::
  (Members [RawGraph, IOE, Error UserError] r) =>
  SQLiteGraph ->
  Access ->
  Eff (GraphMetadataEditing : GraphDataEditing : r) a ->
  Eff r a
runGraphEditingSQLite g access action = do
  writes <- getGraphWrites
  -- what the transaction itself fails with (checking the database's
  -- identity, finishing the operation) is the command's error, as what
  -- its steps fail with is
  (`catch` (throwError . databaseFailure))
    . (`catch` \(e :: UserError) -> throwError e)
    $ withTransaction g access (changingGraphFile writes) \tx ->
      action
        & interpret
          ( \_ -> \case
              GetNodeMetadata nid -> db (Store.nodeMetadata tx nid)
              GetNodeEdges nid direction label ->
                db (Store.nodeWithEdges tx nid direction label)
              TouchNode nid -> db (Store.touchNode tx nid)
              DeleteNode nid -> db (Store.deleteNode tx nid)
              InsertEdge e -> db (Store.insertEdge tx e)
              DeleteEdge e -> db (Store.deleteEdge tx e)
              ListNodes -> db (Store.allNodes tx)
          )
        & interpret
          ( \_ -> \case
              GetRawData nid -> db (Store.nodeData tx nid)
              WriteRawData nid d -> db (Store.setNodeData tx nid (Just d))
              WriteHashedData nid digest d ->
                db (Store.setHashedData tx nid digest d)
              DeleteRawData nid -> db (Store.setNodeData tx nid Nothing)
              GetRawDataSize nid ->
                db (fmap (fromIntegral . snd) <$> Store.storedData tx nid)
              -- only to a node that is there, as in every store
              CopyRawData source target ->
                db . whenM (Store.nodeExists tx target) $
                  Store.storedData tx source >>= Store.setStoredData tx target
              SwapRawData a b ->
                db . whenM ((&&) <$> Store.nodeExists tx a <*> Store.nodeExists tx b) $ do
                  da <- Store.storedData tx a
                  db' <- Store.storedData tx b
                  Store.setStoredData tx a db'
                  Store.setStoredData tx b da
              -- vi edits a copy of the data, which it then sets
              -- through this effect
              EditingDataOutside _ -> pure ()
              PendingDataChanges ->
                db $
                  pendingActions tx
                    <&> \actions -> setFromList [n | SetData n _ <- actions]
          )
  where
    db :: (Members [IOE, Error UserError] es) => IO a -> Eff es a
    db = catchingDatabaseErrors

-- | Run an action that is an outermost transaction of the graph the way a
-- command's transaction runs (docs/storage-sync.md, "Local database"):
-- what it prints ('Echo', 'Warn') is written once the transaction has
-- ended, since a slow reader of the output would otherwise hold up every
-- writer of the database; and it is run again for a blob that it lacks or
-- that it is to store ('retryingForBlobs'), printing only what the run
-- that ends prints.
inOneTransaction ::
  (Members [Echo, Warn UserError, IOE, Error UserError] r) =>
  SQLiteGraph ->
  Eff r a ->
  Eff r a
inOneTransaction g = retryingForBlobs g . holdingOutput

-- | Run an action that is an outermost transaction of the graph, which is
-- rolled back and runs again from the start for blobs, which no
-- transaction may wait for:
--
-- * One that set data whose blobs are not stored ('BlobsNotStored'): they
--   are stored, each written and flushed to stable storage (which takes
--   a while, with many), so that they are durable before the transaction
--   that refers to them commits.
-- * On a synced graph, one that reads data whose blob is not on this
--   device: the sync engine is asked for the blob, and the action runs
--   again once it is there. On a local graph that is an error.
retryingForBlobs ::
  (Members [IOE, Error UserError] r) =>
  SQLiteGraph ->
  Eff r a ->
  Eff r a
retryingForBlobs g action = attempt [] mempty
  where
    attempt fetched stored =
      tryJust runsAgain action >>= \case
        Right result -> pure result
        Left (Left missing@(BlobNotDownloaded nid digest)) -> do
          mode <- catchingDatabaseErrors (graphMode g.connection)
          -- one that was fetched already and is gone again is not fetched
          -- for good
          when (mode == Local || digest `elem` fetched) do
            damaged <- liftIO (doesFileExist (blobPath g.directory digest))
            throwError $
              if damaged
                then blobDamaged g.directory missing
                else blobNotOnDevice missing
          catchingDatabaseErrors (fetchBlob g nid digest)
          attempt (digest : fetched) stored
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
          for_ (mapToList blobs) (uncurry storeBlob)
          -- only their hashes are kept: the run again has the blobs anew
          attempt fetched $! keysSet blobs <> stored
    runsAgain e = (Left <$> fromException e) <|> (Right <$> fromException e)
    storeBlob digest content =
      liftIO (Store.storeBlob g digest content) `catch` \(e :: IOException) ->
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
readingSQLiteGraph :: SQLiteGraph -> (Transaction -> IO a) -> IO a
readingSQLiteGraph g = withTransaction g Reading id

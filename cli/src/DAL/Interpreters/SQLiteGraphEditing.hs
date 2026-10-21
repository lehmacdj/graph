-- | The interpreters of 'GraphEditing' that keep the graph in a SQLite
-- graph's database (docs/storage-sync.md).
module DAL.Interpreters.SQLiteGraphEditing
  ( runGraphEditingSQLite,
    readingSQLiteGraph,
  )
where

import DAL.RawGraph
import DAL.SQLite.Database
import DAL.SQLite.Store (BlobNotDownloaded (..), blobNotOnDevice)
import DAL.SQLite.Store qualified as Store
import DAL.SQLite.Sync (fetchBlob)
import Error.UserError
import Graph.GraphDataEditing
import Graph.GraphMetadataEditing
import MyPrelude

-- | Run the action as one transaction of the database: what it changes is
-- committed when it returns, and nothing if it fails. What it reads is the
-- graph as the transaction has changed it so far. A node's data is deleted
-- with the node.
--
-- On a synced graph, an action that reads data whose blob is not on this
-- device is rolled back, the sync engine is asked for the blob (which no
-- transaction may wait for), and the action runs again from the start once
-- it is there. (A transaction inside another one leaves that to the
-- outermost one.)
runGraphEditingSQLite ::
  (Members [RawGraph, IOE, Error UserError] r) =>
  SQLiteGraph ->
  Eff (GraphMetadataEditing : GraphDataEditing : r) a ->
  Eff r a
runGraphEditingSQLite g action =
  liftIO (inTransaction g) >>= \case
    True -> runTransaction g action
    False -> fetchingBlobs []
  where
    fetchingBlobs fetched =
      try (runTransaction g action) >>= \case
        Right result -> pure result
        Left missing@(BlobNotDownloaded nid digest) -> do
          mode <- catchingDatabaseErrors (graphMode g.connection)
          -- one that was fetched already and is gone again is not fetched
          -- for good
          when (mode == Local || digest `elem` fetched) $
            throwError (blobNotOnDevice missing)
          catchingDatabaseErrors (fetchBlob g nid digest)
          fetchingBlobs (digest : fetched)

-- | 'runGraphEditingSQLite' without fetching blobs
runTransaction ::
  (Members [RawGraph, IOE, Error UserError] r) =>
  SQLiteGraph ->
  Eff (GraphMetadataEditing : GraphDataEditing : r) a ->
  Eff r a
runTransaction g action = do
  writes <- getGraphWrites
  -- what the transaction itself fails with (checking the database's
  -- identity, finishing the operation) is the command's error, as what
  -- its steps fail with is
  (`catch` (throwError . databaseFailure))
    . (`catch` \(e :: UserError) -> throwError e)
    $ withTransaction g (changingGraphFile writes) \tx ->
      action
        & interpret
          ( \_ -> \case
              GetNodeMetadata nid -> db (Store.nodeMetadata tx nid)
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
              DeleteRawData nid -> db (Store.setNodeData tx nid Nothing)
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

-- | Read the graph in one transaction, outside of the effects: for what
-- reads it in bulk (completion, the dump of the tests).
readingSQLiteGraph :: SQLiteGraph -> (Transaction -> IO a) -> IO a
readingSQLiteGraph g = withTransaction g id

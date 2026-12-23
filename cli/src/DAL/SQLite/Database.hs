{-# LANGUAGE CPP #-}

-- | What "DAL.Log.Database" builds on: statements, the values that every
-- database of a graph has, and what the errors of SQLite are to the user.
module DAL.SQLite.Database
  ( -- * The database
    databaseFileName,
    isSQLiteGraph,
    currentCopyMarker,
    ownDevice,
    advanceOwnVersion,
    checkVersion,
    checkWritable,

    -- * The database's state
    Mode (..),
    graphMode,
    graphMaintenance,
    inMaintenance,
    metaValue,
    metaCount,
    metaInteger,
    setMetaValue,
    setMetaInteger,
    syncInteger,

    -- * Tags and clocks
    Tag (..),
    tagValues,
    tagFromValues,
    Hlc (..),

    -- * Statements
    Connection,
    SQLData (..),
    query,
    execute,
    executeScript,

    -- * Errors
    databaseFailure,
    invalidDatabase,
    catchingDatabaseErrors,
  )
where

import DAL.SQLite.Operation (Hlc (..), Tag (..))
import Data.ByteString qualified as B
import Data.ByteString.Builder (toLazyByteString, word64BE)
import Database.SQLite3
  ( SQLData (..),
    SQLError (..),
    StepResult (..),
  )
import Database.SQLite3 qualified as Direct
import Error.Interrupt (fromExceptionVia)
import Error.UserError
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (Ptr, castPtr)
import MyPrelude
import System.Directory (doesFileExist)
import System.Posix.Files (fileID, getFileStatus)

-- | The name of the database in the directory of a SQLite graph
databaseFileName :: FilePath
databaseFileName = "graph.sqlite3"

-- | Whether the directory is a SQLite graph: it has a database. Any other
-- directory is a graph of node files.
isSQLiteGraph :: FilePath -> IO Bool
isSQLiteGraph dir = doesFileExist (dir </> databaseFileName)

-- | A connection to a database
type Connection = Direct.Database

-- | Run a statement with these parameters; its rows
query :: Connection -> Text -> [SQLData] -> IO [[SQLData]]
query conn sql parameters =
  bracket (Direct.prepare conn sql) Direct.finalize \statement -> do
    Direct.bind statement parameters
    let rows sofar =
          Direct.step statement >>= \case
            Row -> Direct.columns statement >>= rows . (: sofar)
            Done -> pure (reverse sofar)
    rows []

-- | Run a statement with these parameters
execute :: Connection -> Text -> [SQLData] -> IO ()
execute conn sql = void . query conn sql

-- | Run statements that take no parameters
executeScript :: Connection -> Text -> IO ()
executeScript = Direct.exec

-- | Refuse a database whose schema is newer than the version given, which is
-- the one that this program knows
checkVersion :: Int64 -> Connection -> IO ()
checkVersion known conn =
  query conn "PRAGMA user_version" [] >>= \case
    [[SQLInteger v]]
      | v == known -> pure ()
      | v > known ->
          throwIO . OtherError $
            "the graph's database has version "
              <> tshow v
              <> " of the schema, which is newer than this ge knows"
              <> " (version "
              <> tshow known
              <> "); use a newer ge (newer-database)"
    _ -> throwIO (invalidDatabase "it has no schema of a graph")

-- | Whether the graph is synced (docs/storage-sync-next/local-database.md): whether
-- every operation is kept for the sync engine to upload
data Mode = Local | Synced
  deriving stock (Eq, Show, Generic)

graphMode :: Connection -> IO Mode
graphMode conn =
  metaValue conn "mode" >>= \case
    SQLText "local" -> pure Local
    SQLText "synced" -> pure Synced
    other -> throwIO . invalidDatabase $ "its mode is " <> tshow other

-- | The maintenance in progress (@meta.maintenance@), if any: the sync
-- engine rebuilds the database, migrates it or gives it a new identity. A
-- database without the row (made before it existed) has none.
graphMaintenance :: Connection -> IO (Maybe Text)
graphMaintenance conn =
  query conn "SELECT value FROM meta WHERE key = 'maintenance'" [] >>= \case
    [] -> pure Nothing
    [[SQLNull]] -> pure Nothing
    [[SQLText what]] -> pure (Just what)
    other -> throwIO . invalidDatabase $ "its maintenance is " <> tshow other

-- | Refuse to write while the sync engine maintains the database
checkNoMaintenance :: Connection -> IO ()
checkNoMaintenance conn =
  graphMaintenance conn >>= traverse_ (throwIO . inMaintenance)

-- | What every transaction that may write checks first, after @BEGIN
-- IMMEDIATE@: that the schema is not newer, that the mode is one this
-- program knows, and that the sync engine doesn't maintain the database,
-- since another process may have changed any of them since it was opened
checkWritable :: Int64 -> Connection -> IO ()
checkWritable known conn = do
  checkVersion known conn
  _ <- graphMode conn
  checkNoMaintenance conn

-- | Why a write is refused while the database is maintained
inMaintenance :: Text -> UserError
inMaintenance = \case
  "rebuilding" ->
    OtherError $
      "the graph is being rebuilt; try again shortly"
        <> " (graph-in-maintenance: rebuilding)"
  what ->
    OtherError $
      "the graph is being changed by the sync service ("
        <> what
        <> "); try again shortly (graph-in-maintenance: "
        <> what
        <> ")"

-- | The database's device id
ownDevice :: Connection -> IO ByteString
ownDevice conn =
  metaValue conn "device_id" >>= \case
    SQLBlob bytes | length bytes == 16 -> pure bytes
    _ -> throwIO (invalidDatabase "its device id is not 16 bytes")

-- | What @meta.copy_marker@ holds for the database in this directory, which
-- is there: the 16 bytes of the machine's id
-- (@gethostuuid()@ on macOS; none elsewhere, which is 16 zero bytes) and the
-- inode number of @graph.sqlite3@, 8 bytes big-endian. A database whose
-- marker differs was copied, restored or moved.
currentCopyMarker :: FilePath -> IO ByteString
currentCopyMarker dir = do
  machine <- machineId
  inode <- fileID <$> getFileStatus (dir </> databaseFileName)
  pure $ machine <> toStrict (toLazyByteString (word64BE (fromIntegral inode)))

-- | The machine's id: 16 bytes
machineId :: IO ByteString
#if defined(darwin_HOST_OS)
machineId = allocaBytes 16 \uuid -> allocaBytes 16 \noLimit -> do
  -- a timeout of zero waits for as long as the id takes (it is there once
  -- the system is up); GraphKit asks the same way
  fillBytes noLimit 0 16
  result <- c_gethostuuid uuid noLimit
  if result == 0
    then B.packCStringLen (castPtr uuid, 16)
    else pure (B.replicate 16 0)

foreign import capi unsafe "unistd.h gethostuuid"
  c_gethostuuid :: Ptr Word8 -> Ptr () -> IO CInt
#else
machineId = pure (B.replicate 16 0)
#endif

metaValue :: Connection -> Text -> IO SQLData
metaValue conn key =
  query conn "SELECT value FROM meta WHERE key = ?" [SQLText key] >>= \case
    [[value]] -> pure value
    _ -> throwIO . invalidDatabase $ "it has no " <> key

-- | A value of @meta@ that counts from 0 and may be absent
metaCount :: Connection -> Text -> IO Int64
metaCount conn key =
  query conn "SELECT value FROM meta WHERE key = ?" [SQLText key] <&> \case
    [[SQLInteger i]] -> i
    _ -> 0

metaInteger :: Connection -> Text -> IO Int64
metaInteger conn key =
  metaValue conn key >>= \case
    SQLInteger i -> pure i
    _ -> throwIO . invalidDatabase $ "its " <> key <> " is not an integer"

-- | Set a value of @meta@, also one that a database made before it existed
-- lacks
setMetaValue :: Connection -> Text -> SQLData -> IO ()
setMetaValue conn key value =
  execute conn "INSERT OR REPLACE INTO meta (key, value) VALUES (?, ?)" [SQLText key, value]

setMetaInteger :: Connection -> Text -> Int64 -> IO ()
setMetaInteger conn key = setMetaValue conn key . SQLInteger

-- | An integer of the sync engine's state, if it has recorded one
syncInteger :: Connection -> Text -> IO (Maybe Int64)
syncInteger conn key =
  query conn "SELECT value FROM sync_state WHERE key = ?" [SQLText key] >>= \case
    [[SQLInteger i]] -> pure (Just i)
    [[SQLNull]] -> pure Nothing
    [] -> pure Nothing
    _ -> throwIO . invalidDatabase $ "its sync state " <> key <> " is not an integer"

-- | A tag as a row of the database holds it
tagValues :: Tag -> [SQLData]
tagValues (Tag device seqNumber position) =
  [SQLBlob device, SQLInteger seqNumber, SQLInteger position]

tagFromValues :: [SQLData] -> IO Tag
tagFromValues = \case
  [SQLBlob device, SQLInteger seqNumber, SQLInteger position] ->
    pure (Tag device seqNumber position)
  other -> throwIO . invalidDatabase $ "it has an invalid tag " <> tshow other

-- | Count the device's operation with this seq in the version vector, if
-- the one before it is counted there: always, but while a rebuild has yet
-- to download the device's earlier operations, which this must not hide.
advanceOwnVersion :: Connection -> ByteString -> Int64 -> IO ()
advanceOwnVersion conn device seqNumber = do
  counted <-
    query conn "SELECT seq FROM version_vector WHERE device = ?" [SQLBlob device]
      <&> \case
        [[SQLInteger s]] -> s
        _ -> 0
  when (counted == seqNumber - 1) $
    execute
      conn
      "INSERT OR REPLACE INTO version_vector (device, seq) VALUES (?, ?)"
      [SQLBlob device, SQLInteger seqNumber]

-- | What a failure of SQLite is to the user: what it means, with SQLite's
-- own code and message.
databaseFailure :: SQLError -> UserError
databaseFailure e =
  OtherError $
    meaning
      <> " (sqlite-error "
      <> tshow e.sqlError
      <> ": "
      <> e.sqlErrorDetails
      <> (if null e.sqlErrorContext then "" else "; in " <> e.sqlErrorContext)
      <> ")"
  where
    meaning = case e.sqlError of
      Direct.ErrorBusy ->
        "the graph's database was in use by another program for more than"
          <> " 5 seconds; try again"
      Direct.ErrorLocked -> "the graph's database was in use; try again"
      Direct.ErrorReadOnly -> "the graph's database can't be written"
      Direct.ErrorPermission ->
        "there is no permission to use the graph's database"
      Direct.ErrorCan'tOpen -> "the graph's database could not be opened"
      Direct.ErrorIO -> "reading or writing the graph's database failed"
      Direct.ErrorCorrupt -> "the graph's database is damaged"
      Direct.ErrorNotADatabase ->
        "the graph's " <> pack databaseFileName <> " is not a database"
      Direct.ErrorFull -> "the disk with the graph's database is full"
      _ -> "the graph's database failed"

-- | A database that holds what no graph does
invalidDatabase :: Text -> UserError
invalidDatabase what =
  OtherError $
    "the graph's database can't be used: "
      <> what
      <> " (invalid-database)"

-- | Run an action on the database, making a user error of a failure of
-- SQLite, and passing on the user errors that it throws itself.
catchingDatabaseErrors :: (Members [IOE, Error UserError] es) => IO a -> Eff es a
catchingDatabaseErrors action =
  fromExceptionVia @UserError id (action `catch` (throwIO . databaseFailure))

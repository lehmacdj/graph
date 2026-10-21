{-# LANGUAGE CPP #-}

-- | The database of a SQLite graph (docs/storage-sync.md): creating and
-- opening it, and its transactions.
--
-- Every change that a transaction makes is an action of the transaction's
-- operation, recorded with 'recordAction', which is also what gives it its
-- tag: the database's device, the operation's sequence number (taken from
-- @next_seq@ when the operation makes its first change) and the action's
-- index in the operation. When the outermost transaction commits, the
-- operation is finished ('finishOperation'): in local mode that only moves
-- @next_seq@ and the clock on; synced mode adds the operation's row there.
module DAL.SQLite.Database
  ( -- * The database
    SQLiteGraph (..),
    databaseFileName,
    isSQLiteGraph,
    schemaVersion,
    createSQLiteGraph,
    openSQLiteGraph,
    closeSQLiteGraph,
    withSQLiteGraph,
    currentCopyMarker,

    -- * Operations and their actions
    Tag (..),
    tagValues,
    tagFromValues,
    Hlc (..),
    Action (..),
    describeAction,
    nextHlc,

    -- * Transactions
    Transaction (..),
    withTransaction,
    inTransaction,
    recordAction,
    pendingActions,
    pendingBlob,
    keepPendingBlob,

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

    -- * Tests
    spec_nextHlc,
  )
where

import Control.Concurrent (ThreadId, myThreadId)
import Crypto.Random (getRandomBytes)
import DAL.SQLite.Blobs
import Data.ByteString qualified as B
import Data.ByteString.Builder (toLazyByteString, word64BE)
import Data.Time.Clock.POSIX (getPOSIXTime)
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
import Models.Damage (describeEdge)
import Models.Edge
import Models.NID
import MyPrelude
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Posix.Files (fileID, getFileStatus)
import Utils.Testing.External

-- | A SQLite graph that is open.
data SQLiteGraph = SQLiteGraph
  { -- | the graph's directory
    directory :: FilePath,
    connection :: Connection,
    -- | the 16 bytes that identify the database's device
    deviceId :: ByteString,
    -- | whether transactions only say what they would change, and change
    -- nothing (@ge --dry-run@)
    dryRun :: Bool,
    -- | held while a transaction is in progress
    lock :: MVar (),
    -- | the transaction in progress and the thread that runs it, which may
    -- start a transaction inside of it
    current :: IORef (Maybe (ThreadId, Transaction))
  }

-- | The name of the database in the directory of a SQLite graph
databaseFileName :: FilePath
databaseFileName = "graph.sqlite3"

-- | Whether the directory is a SQLite graph: it has a database. Any other
-- directory is a graph of node files.
isSQLiteGraph :: FilePath -> IO Bool
isSQLiteGraph dir = doesFileExist (dir </> databaseFileName)

-- | The version of the schema ('schema'), @PRAGMA user_version@
schemaVersion :: Int64
schemaVersion = 1

-- | Version 1 of the schema, as docs/storage-sync.md has it
schema :: Text
schema =
  [rq|CREATE TABLE meta (key TEXT PRIMARY KEY, value ANY) STRICT, WITHOUT ROWID;

CREATE TABLE op (
  device BLOB NOT NULL, seq INTEGER NOT NULL,
  hlc_wall INTEGER NOT NULL, hlc_counter INTEGER NOT NULL,
  bytes BLOB NOT NULL,
  fully_decoded INTEGER NOT NULL,
  PRIMARY KEY (device, seq)) STRICT, WITHOUT ROWID;

CREATE TABLE version_vector (
  device BLOB PRIMARY KEY, seq INTEGER NOT NULL) STRICT, WITHOUT ROWID;

CREATE TABLE edge (
  device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
  s TEXT NOT NULL, l TEXT NOT NULL, o TEXT NOT NULL,
  PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;
CREATE INDEX edge_slo ON edge (s, l, o);
CREATE INDEX edge_los ON edge (l, o, s);
CREATE INDEX edge_ols ON edge (o, l, s);

CREATE TABLE node (
  device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
  n TEXT NOT NULL,
  PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;
CREATE INDEX node_n ON node (n);

CREATE TABLE tombstone (
  device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
  PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;

CREATE TABLE data (
  n TEXT PRIMARY KEY, hash BLOB, size INTEGER,
  hlc_wall INTEGER NOT NULL, hlc_counter INTEGER NOT NULL,
  device BLOB NOT NULL, idx INTEGER NOT NULL) STRICT, WITHOUT ROWID;
CREATE INDEX data_hash ON data (hash);

CREATE TABLE deferred (
  device BLOB NOT NULL, seq INTEGER NOT NULL, bytes BLOB NOT NULL,
  reason TEXT NOT NULL,
  PRIMARY KEY (device, seq)) STRICT, WITHOUT ROWID;

CREATE TABLE sync_state (key TEXT PRIMARY KEY, value ANY) STRICT, WITHOUT ROWID;
|]

-- | Set what every connection sets: waiting for another writer instead of
-- failing, for 5 seconds, and what the spec asks of the journal.
configureConnection :: Connection -> IO ()
configureConnection conn = do
  executeScript conn "PRAGMA busy_timeout = 5000"
  -- the mode is the database's and stays; asking for it is cheap
  executeScript conn "PRAGMA journal_mode = WAL"
  executeScript conn "PRAGMA synchronous = NORMAL"
  executeScript conn "PRAGMA foreign_keys = OFF"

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

-- | Create a SQLite graph in local mode in this directory, which must not
-- have a database: with the schema, and the graph's and the device's ids
-- picked at random. It has no nodes but the origin (which every graph has).
createSQLiteGraph :: FilePath -> IO ()
createSQLiteGraph dir = do
  createDirectoryIfMissing True (blobsDirectory dir)
  whenM (isSQLiteGraph dir) . throwIO . OtherError $
    "there is a SQLite graph at " <> pack dir <> " already (graph-exists)"
  graphId :: ByteString <- getRandomBytes 16
  deviceId :: ByteString <- getRandomBytes 16
  let file = pack (dir </> databaseFileName)
  bracket (Direct.open file) Direct.close \conn -> do
    marker <- currentCopyMarker dir
    configureConnection conn
    executeScript conn "BEGIN IMMEDIATE"
    executeScript conn schema
    executeScript conn $ "PRAGMA user_version = " <> tshow schemaVersion
    for_
      [ ("graph_id", SQLBlob graphId),
        ("device_id", SQLBlob deviceId),
        ("mode", SQLText "local"),
        ("hlc_wall", SQLInteger 0),
        ("hlc_counter", SQLInteger 0),
        ("next_seq", SQLInteger 1),
        ("maintenance", SQLNull),
        ("copy_marker", SQLBlob marker)
      ]
      \(key, value) ->
        execute conn "INSERT INTO meta (key, value) VALUES (?, ?)" [SQLText key, value]
    executeScript conn "COMMIT"

-- | Open the SQLite graph in this directory, which has a database
-- ('isSQLiteGraph'). Fails, with a 'UserError', for a database that this
-- program can't use: one with a newer schema, one that is not a graph, and
-- one that is synced, which it can't write yet.
openSQLiteGraph ::
  -- | whether transactions change nothing ('dryRun')
  Bool ->
  FilePath ->
  IO SQLiteGraph
openSQLiteGraph dry dir = do
  conn <-
    Direct.open (pack (dir </> databaseFileName))
      `catch` (throwIO . databaseFailure)
  flip onException (Direct.close conn) . handle (throwIO . databaseFailure) $ do
    executeScript conn "PRAGMA busy_timeout = 5000"
    checkVersion conn
    configureConnection conn
    checkMode conn
    deviceId <-
      metaValue conn "device_id" >>= \case
        SQLBlob bytes | length bytes == 16 -> pure bytes
        _ -> throwIO (invalidDatabase "its device id is not 16 bytes")
    -- (In synced mode, this is where the copy marker is compared with
    -- 'currentCopyMarker', and a copy takes a new identity before it
    -- writes: "Copies of a database". A local graph writes no operations,
    -- so a copy of it needs none.)
    SQLiteGraph dir conn deviceId dry
      <$> newMVar ()
      <*> newIORef Nothing

-- | Refuse a database whose schema is newer than this program knows
checkVersion :: Connection -> IO ()
checkVersion conn =
  query conn "PRAGMA user_version" [] >>= \case
    [[SQLInteger v]]
      | v == schemaVersion -> pure ()
      | v > schemaVersion ->
          throwIO . OtherError $
            "the graph's database has version "
              <> tshow v
              <> " of the schema, which is newer than this ge knows"
              <> " (version "
              <> tshow schemaVersion
              <> "); use a newer ge (newer-database)"
    _ -> throwIO (invalidDatabase "it has no schema of a graph")

-- | Refuse a database that isn't in local mode, the only one this program
-- can write yet
checkMode :: Connection -> IO ()
checkMode conn =
  metaValue conn "mode" >>= \case
    SQLText "local" -> pure ()
    SQLText "synced" ->
      throwIO . OtherError $
        "the graph is synced, which this ge can't write yet"
          <> " (synced-graph-unsupported)"
    other -> throwIO . invalidDatabase $ "its mode is " <> tshow other

-- | Refuse to write while the sync engine rebuilds the database, migrates it
-- or gives it a new identity
checkNoMaintenance :: Connection -> IO ()
checkNoMaintenance conn =
  metaValue conn "maintenance" >>= \case
    SQLNull -> pure ()
    SQLText "rebuilding" ->
      throwIO . OtherError $
        "the graph is being rebuilt from the remote; try again shortly"
          <> " (graph-in-maintenance: rebuilding)"
    SQLText what ->
      throwIO . OtherError $
        "the graph is being changed by the sync service ("
          <> what
          <> "); try again shortly (graph-in-maintenance: "
          <> what
          <> ")"
    other -> throwIO . invalidDatabase $ "its maintenance is " <> tshow other

-- | What @meta.copy_marker@ holds for the database in this directory, which
-- is there ("Copies of a database"): the 16 bytes of the machine's id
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
machineId = allocaBytes 16 \uuid -> allocaBytes 16 \noTime -> do
  -- waiting no time for it
  fillBytes noTime 0 16
  result <- c_gethostuuid uuid noTime
  if result == 0
    then B.packCStringLen (castPtr uuid, 16)
    else pure (B.replicate 16 0)

foreign import capi unsafe "unistd.h gethostuuid"
  c_gethostuuid :: Ptr Word8 -> Ptr () -> IO CInt
#else
machineId = pure (B.replicate 16 0)
#endif

closeSQLiteGraph :: SQLiteGraph -> IO ()
closeSQLiteGraph g = Direct.close g.connection

-- | Run an action with the SQLite graph in this directory open
withSQLiteGraph :: Bool -> FilePath -> (SQLiteGraph -> IO a) -> IO a
withSQLiteGraph dry dir = bracket (openSQLiteGraph dry dir) closeSQLiteGraph

metaValue :: Connection -> Text -> IO SQLData
metaValue conn key =
  query conn "SELECT value FROM meta WHERE key = ?" [SQLText key] >>= \case
    [[value]] -> pure value
    _ -> throwIO . invalidDatabase $ "it has no " <> key

metaInteger :: Connection -> Text -> IO Int64
metaInteger conn key =
  metaValue conn key >>= \case
    SQLInteger i -> pure i
    _ -> throwIO . invalidDatabase $ "its " <> key <> " is not an integer"

setMetaInteger :: Connection -> Text -> Int64 -> IO ()
setMetaInteger conn key value =
  execute conn "UPDATE meta SET value = ? WHERE key = ?" [SQLInteger value, SQLText key]

-- | What identifies an add action: the operation's device and sequence
-- number, and the action's index in it
data Tag = Tag ByteString Int64 Int64
  deriving stock (Eq, Ord, Show, Generic)

-- | A tag as a row of the database holds it
tagValues :: Tag -> [SQLData]
tagValues (Tag device seqNumber position) =
  [SQLBlob device, SQLInteger seqNumber, SQLInteger position]

tagFromValues :: [SQLData] -> IO Tag
tagFromValues = \case
  [SQLBlob device, SQLInteger seqNumber, SQLInteger position] ->
    pure (Tag device seqNumber position)
  other -> throwIO . invalidDatabase $ "it has an invalid tag " <> tshow other

-- | A timestamp of the hybrid logical clock: milliseconds since the epoch,
-- and a counter
data Hlc = Hlc Int64 Int64
  deriving stock (Eq, Ord, Show, Generic)

-- | The timestamp of a local event, given the physical clock, after the
-- given one
nextHlc :: Int64 -> Hlc -> Hlc
nextHlc now (Hlc wall counter)
  | now > wall = Hlc now 0
  | counter >= 0xffffffff = Hlc (wall + 1) 0
  | otherwise = Hlc wall (counter + 1)

-- | A change, as an action of an operation (docs/storage-sync.md)
data Action
  = AddEdge (Edge Text)
  | -- | with the tags of the edge that it removes
    RemoveEdge (Edge Text) [Tag]
  | AddNode NID
  | -- | with the node's tags that it removes
    RemoveNode NID [Tag]
  | -- | the hash and the size of the node's new data, or none
    SetData NID (Maybe (BlobHash, Int64))
  deriving stock (Eq, Show, Generic)

-- | What @--dry-run@ says of an action that it would take
describeAction :: Action -> Text
describeAction = \case
  AddEdge e -> "would add the edge " <> pack (describeEdge e)
  RemoveEdge e _ -> "would remove the edge " <> pack (describeEdge e)
  AddNode n -> "would add the node " <> tshow n
  RemoveNode n _ -> "would remove the node " <> tshow n
  SetData n (Just (_, size)) ->
    "would set the data of " <> tshow n <> " (" <> tshow size <> " bytes)"
  SetData n Nothing -> "would delete the data of " <> tshow n

-- | A transaction in progress, with what it has changed: the operation
data Transaction = Transaction
  { graph :: SQLiteGraph,
    pending :: IORef Pending
  }

data Pending = Pending
  { -- | the operation's sequence number and timestamp, once it has an action
    operation :: Maybe (Int64, Hlc),
    -- | its actions, the last one first
    actions :: [Action],
    -- | how many it has
    count :: Int64,
    -- | the blobs that it wrote in a dry run, which are not stored
    blobs :: Map BlobHash ByteString
  }

noChanges :: Pending
noChanges = Pending Nothing [] 0 mempty

-- | Run an action in a transaction: the outermost one of a thread starts
-- with @BEGIN IMMEDIATE@, so that a writer waits for another one instead of
-- failing when it is about to write, and commits when the action returns;
-- one inside it is a savepoint, so that it changes nothing if it fails, and
-- its actions are part of the outer one's operation. If the action fails,
-- what it changed is rolled back. Other threads wait for the transaction.
--
-- What commits a change that wrote anything is given as the second
-- argument (to count it among the changes to the graph). In a dry run, the
-- outermost transaction says what it would have changed and rolls back.
withTransaction ::
  (MonadUnliftIO m) =>
  SQLiteGraph ->
  (IO () -> IO ()) ->
  (Transaction -> m a) ->
  m a
withTransaction g committing action = do
  me <- liftIO myThreadId
  readIORef g.current >>= \case
    Just (owner, tx) | owner == me -> nested tx
    _ -> outermost me
  where
    conn = g.connection
    nested tx = mask \restore -> do
      saved <- readIORef tx.pending
      liftIO $ executeScript conn "SAVEPOINT scope"
      result <-
        restore (action tx) `onException` liftIO do
          ignoringFailure $ executeScript conn "ROLLBACK TO scope"
          ignoringFailure $ executeScript conn "RELEASE scope"
          writeIORef tx.pending saved
      liftIO $ executeScript conn "RELEASE scope"
      pure result
    outermost me = mask \restore -> do
      -- interruptible while it waits, and not once it has the lock
      liftIO (takeMVar g.lock)
      let done = writeIORef g.current Nothing >> putMVar g.lock ()
          rollBack = ignoringFailure (executeScript conn "ROLLBACK")
      flip finally (liftIO done) do
        liftIO $ executeScript conn "BEGIN IMMEDIATE"
        tx <- Transaction g <$> newIORef noChanges
        writeIORef g.current (Just (me, tx))
        result <- restore (action tx) `onException` liftIO rollBack
        liftIO (finish tx `onException` rollBack)
        pure result
    finish tx = do
      p <- readIORef tx.pending
      if g.dryRun
        then do
          for_ (reverse p.actions) (say . describeAction)
          executeScript conn "ROLLBACK"
        else do
          for_ p.operation (finishOperation conn)
          (if null p.actions then id else committing) $
            executeScript conn "COMMIT"
    ignoringFailure x = void x `catch` \(_ :: SQLError) -> pure ()

-- | Whether the thread runs a transaction of the graph: nothing that waits
-- for the user may run in one, since it holds the database for every other
-- writer
inTransaction :: SQLiteGraph -> IO Bool
inTransaction g = do
  me <- myThreadId
  readIORef g.current <&> \case
    Just (owner, _) -> owner == me
    Nothing -> False

-- | Record an action of the transaction's operation. Every change goes
-- through this, which gives the action its tag, and the operation its
-- sequence number and timestamp when it is its first one.
recordAction :: Transaction -> Action -> IO (Tag, Hlc)
recordAction tx action = do
  p <- readIORef tx.pending
  (seqNumber, hlc) <- maybe startOperation pure p.operation
  writeIORef tx.pending $
    p
      { operation = Just (seqNumber, hlc),
        actions = action : p.actions,
        count = p.count + 1
      }
  pure (Tag tx.graph.deviceId seqNumber p.count, hlc)
  where
    conn = tx.graph.connection
    -- another process may have migrated the database, or started to
    -- maintain it, since it was opened
    startOperation = do
      checkVersion conn
      checkMode conn
      checkNoMaintenance conn
      seqNumber <- metaInteger conn "next_seq"
      clock <- Hlc <$> metaInteger conn "hlc_wall" <*> metaInteger conn "hlc_counter"
      now <- floor . (* 1000) <$> getPOSIXTime
      pure (seqNumber, nextHlc now clock)

-- | Finish the operation of the outermost transaction, which has actions,
-- before it commits: the next one gets the next sequence number, and the
-- clock is where the operation left it.
--
-- (In synced mode, this is where the operation's row is added, with its
-- encoding, and the device's entry in the version vector moves on.)
finishOperation :: Connection -> (Int64, Hlc) -> IO ()
finishOperation conn (seqNumber, Hlc wall counter) = do
  setMetaInteger conn "next_seq" (seqNumber + 1)
  setMetaInteger conn "hlc_wall" wall
  setMetaInteger conn "hlc_counter" counter

-- | The actions of the transaction's operation so far, in order
pendingActions :: Transaction -> IO [Action]
pendingActions tx = reverse . (.actions) <$> readIORef tx.pending

-- | A blob that the transaction wrote in a dry run
pendingBlob :: Transaction -> BlobHash -> IO (Maybe ByteString)
pendingBlob tx digest = lookup digest . (.blobs) <$> readIORef tx.pending

-- | Keep a blob that the transaction wrote in a dry run, which stores none
keepPendingBlob :: Transaction -> BlobHash -> ByteString -> IO ()
keepPendingBlob tx digest content =
  modifyIORef' tx.pending \p -> p {blobs = insertMap digest content p.blobs}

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
          <> " 5 seconds"
      Direct.ErrorLocked -> "the graph's database was in use"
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

spec_nextHlc :: Spec
spec_nextHlc = do
  it "takes the physical clock when it is ahead" $
    nextHlc 10 (Hlc 5 3) `shouldBe` Hlc 10 0
  it "counts on when the physical clock is behind or the same" do
    nextHlc 5 (Hlc 5 3) `shouldBe` Hlc 5 4
    nextHlc 4 (Hlc 5 3) `shouldBe` Hlc 5 4
  it "moves the wall clock on when the counter would overflow" $
    nextHlc 4 (Hlc 5 0xffffffff) `shouldBe` Hlc 6 0

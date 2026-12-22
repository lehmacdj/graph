{-# LANGUAGE CPP #-}

-- | The database of a SQLite graph (docs/storage-sync.md): creating and
-- opening it, and its transactions.
--
-- Every change that a transaction makes is an action of the transaction's
-- operation, recorded with 'recordAction', which is also what gives it its
-- tag: the database's device, the operation's sequence number (taken from
-- @next_seq@ when the operation makes its first change) and the action's
-- index in the operation. When the outermost transaction commits, the
-- operation is finished ('finishOperation'): it moves @next_seq@ and the
-- clock on, and in synced mode it adds the operation's row, with its
-- encoding, for the sync engine to upload. After a commit that changed
-- something, the change notification is posted
-- ("DAL.SQLite.ChangeNotification"). A transaction that writes seed
-- operations ('writeSeedOperations') is several operations instead, each
-- finished when the next action would make it too large.
--
-- A database that was copied (or restored, or moved) takes a new identity
-- before the first transaction of a program that opened it writes anything
-- ('takeNewIdentity').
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
    ownDevice,
    advanceOwnVersion,
    checkVersion,
    isNewDesign,
    blobWantSchema,

    -- * The database's state
    Mode (..),
    graphMode,
    graphMaintenance,
    inMaintenance,
    metaValue,
    metaInteger,
    setMetaValue,
    setMetaInteger,
    syncInteger,

    -- * Operations and their actions
    Tag (..),
    tagValues,
    tagFromValues,
    Hlc (..),
    Action (..),
    describeAction,

    -- * Transactions
    Access (..),
    Transaction (..),
    withTransaction,
    inTransaction,
    recordAction,
    writeSeedOperations,
    pendingActions,
    pendingBlob,
    keepPendingBlob,
    BlobsNotStored (..),
    withEngineRequest,
    checkCanWrite,
    checkWritable,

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

import Control.Concurrent (ThreadId, myThreadId)
import Crypto.Random (getRandomBytes)
import DAL.SQLite.Blobs
import DAL.SQLite.ChangeNotification (postChange)
import DAL.SQLite.Operation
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
import MyPrelude
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Posix.Files (fileID, getFileStatus)

-- | A SQLite graph that is open.
data SQLiteGraph = SQLiteGraph
  { -- | the graph's directory
    directory :: FilePath,
    connection :: Connection,
    -- | whether transactions only say what they would change, and change
    -- nothing (@ge --dry-run@)
    dryRun :: Bool,
    -- | held while a transaction is in progress
    lock :: MVar (),
    -- | the transaction in progress and the thread that runs it, which may
    -- start a transaction inside of it
    current :: IORef (Maybe (ThreadId, Transaction)),
    -- | whether the copy marker was found to be the database's own, so
    -- that it needs no new identity ('takeNewIdentity')
    identityChecked :: IORef Bool,
    -- | the blobs that this program stored, or found stored, in the
    -- graph's directory, which it doesn't read again to know that they are
    -- ("DAL.SQLite.Store")
    storedBlobs :: IORef (Set BlobHash)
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
    <> blobWantSchema

-- | The table of the blobs that the device wants, which is part of version
-- 1 of the schema. (The databases that ge made before it had synced mode
-- don't have it: switching one to synced adds it.)
blobWantSchema :: Text
blobWantSchema =
  [rq|
CREATE TABLE IF NOT EXISTS blob_want (
  hash BLOB PRIMARY KEY,
  wanted_at INTEGER NOT NULL,
  pinned INTEGER NOT NULL,
  present_at INTEGER,
  error TEXT,
  attempts INTEGER NOT NULL) STRICT, WITHOUT ROWID;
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
-- program can't use: one with a newer schema, and one that is not a graph.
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
    whenM (isNewDesign conn) . throwIO . OtherError $
      "the graph at "
        <> pack dir
        <> " uses the new storage format, which this ge can't open yet"
        <> " (new-storage-format)"
    configureConnection conn
    _ <- graphMode conn
    _ <- ownDevice conn
    SQLiteGraph dir conn dry
      <$> newMVar ()
      <*> newIORef Nothing
      <*> newIORef False
      <*> newIORef mempty

-- | Whether the database is one of docs/storage-sync-next
-- ("DAL.Log.Database"), whose schema has the same version number as the
-- prototype's
isNewDesign :: Connection -> IO Bool
isNewDesign conn =
  not . null <$> query conn "SELECT 1 FROM sqlite_master WHERE name = 'op_chunk'" []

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

-- | Whether the graph is synced (docs/storage-sync.md, "Modes"): whether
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
-- IMMEDIATE@ (docs/storage-sync.md, "Every write transaction checks the
-- database first"): that the schema is not newer, that the mode is one this
-- program knows, and that the sync engine doesn't maintain the database,
-- since another process may have changed any of them since it was opened
checkWritable :: Connection -> IO ()
checkWritable conn = do
  checkVersion conn
  _ <- graphMode conn
  checkNoMaintenance conn

-- | Why a write is refused while the database is maintained
inMaintenance :: Text -> UserError
inMaintenance = \case
  "rebuilding" ->
    OtherError $
      "the graph is being rebuilt from the remote; try again shortly"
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

-- | What a transaction does: whether it only reads, or may write
-- (docs/storage-sync.md, "Local database")
data Access
  = -- | starts with a deferred @BEGIN@, which waits for no writer; it may
    -- change nothing
    Reading
  | -- | starts with @BEGIN IMMEDIATE@, which waits for another writer to
    -- finish rather than failing when it is about to write
    Writing
  deriving stock (Eq, Show, Generic)

-- | A transaction in progress, with what it has changed: the operation
data Transaction = Transaction
  { graph :: SQLiteGraph,
    -- | what the outermost transaction does
    access :: Access,
    pending :: IORef Pending
  }

data Pending = Pending
  { -- | the operation, once it has an action
    operation :: Maybe Started,
    -- | its actions, the last one first
    actions :: [Action],
    -- | how many it has
    count :: Int64,
    -- | how many bytes their encodings take, while the transaction writes
    -- seed operations, which are at most this large unless one action
    -- alone is larger ('writeSeedOperations')
    seedSize :: Maybe (Int, Int),
    -- | the actions of the operations of the transaction that were
    -- finished before this one, the last one first
    finished :: [Action],
    -- | the blobs of the data that it set that are not stored: they are
    -- stored outside of the transaction, which then runs again
    -- ('BlobsNotStored'), and a dry run stores none
    blobs :: Map BlobHash ByteString,
    -- | whether the transaction changed what other processes may care
    -- about besides its actions (the database took a new identity)
    changedOtherwise :: Bool
  }

-- | What an operation is given when it makes its first change
data Started = Started
  { device :: ByteString,
    seqNumber :: Int64,
    hlc :: Hlc,
    mode :: Mode
  }

noChanges :: Pending
noChanges = Pending Nothing [] 0 Nothing [] mempty False

-- | Run an action in a transaction: the outermost one of a thread starts
-- with a deferred @BEGIN@ if it only reads ('Reading'), and with @BEGIN
-- IMMEDIATE@ if it may write ('Writing'), so that a writer waits for another
-- one instead of failing when it is about to write; it commits when the
-- action returns. One inside it is a savepoint, so that it changes nothing
-- if it fails, and its actions are part of the outer one's operation. If
-- the action fails, what it changed is rolled back. Other threads wait for
-- the transaction. An outermost one that may write is refused at once if
-- the database can't be written ('checkWritable'), also in a dry run and
-- also if it would change nothing, and checks the database's identity
-- ('ensureOwnIdentity'). One that only reads checks neither, and can't
-- change anything ('recordAction' fails).
--
-- What commits a change that wrote anything is given as the third
-- argument (to count it among the changes to the graph). In a dry run, the
-- outermost transaction rolls back, and then says what it would have
-- changed: nothing is written to the output while the transaction holds
-- the database. One that set data whose blobs are not stored rolls back
-- and fails with 'BlobsNotStored', so that they are stored, which takes a
-- while, without holding the database, and it runs again.
withTransaction ::
  (MonadUnliftIO m) =>
  SQLiteGraph ->
  Access ->
  (IO () -> IO ()) ->
  (Transaction -> m a) ->
  m a
withTransaction g access committing action = do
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
    outermost me = do
      (result, described) <- mask \restore -> do
        -- interruptible while it waits, and not once it has the lock
        liftIO (takeMVar g.lock)
        let done = writeIORef g.current Nothing >> putMVar g.lock ()
            rollBack = ignoringFailure (executeScript conn "ROLLBACK")
        flip finally (liftIO done) do
          liftIO . executeScript conn $ case access of
            Reading -> "BEGIN"
            Writing -> "BEGIN IMMEDIATE"
          tx <- Transaction g access <$> newIORef noChanges
          writeIORef g.current (Just (me, tx))
          result <-
            restore (liftIO (checkIdentity tx) >> action tx)
              `onException` liftIO rollBack
          described <- liftIO (finish tx `onException` rollBack)
          pure (result, described)
      liftIO $ traverse_ (say . describeAction) described
      pure result
    checkIdentity tx = when (access == Writing) do
      checkWritable conn
      ensureOwnIdentity tx
    -- what a dry run would have changed
    finish tx = do
      p <- readIORef tx.pending
      let changes = p.actions <> p.finished
      if g.dryRun
        then executeScript conn "ROLLBACK" $> reverse changes
        else do
          -- rolled back, as for any failure
          unless (null p.blobs) $ throwIO (BlobsNotStored p.blobs)
          for_ p.operation (finishOperation conn (reverse p.actions))
          (if null changes then id else committing) $
            executeScript conn "COMMIT"
          when (not (null changes) || p.changedOtherwise) postChange
          pure []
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
  when (tx.access == Reading) . throwIO . OtherError $
    "a change was made in a transaction that only reads, which must not"
      <> " happen (change-in-reading-transaction: "
      <> tshow action
      <> ")"
  p <- startNextIfFull =<< readIORef tx.pending
  started <- maybe startOperation pure p.operation
  writeIORef tx.pending $
    p
      { operation = Just started,
        actions = action : p.actions,
        count = p.count + 1,
        seedSize = p.seedSize <&> \(limit, size) -> (limit, size + actionSize)
      }
  pure (Tag started.device started.seqNumber p.count, started.hlc)
  where
    conn = tx.graph.connection
    actionSize = encodedActionSize action
    -- a seed operation that this action would make too large is finished
    -- first, and the action starts the next one
    startNextIfFull p = case (p.operation, p.seedSize) of
      (Just started, Just (limit, size))
        | p.count > 0,
          encodedSizeWith
            (emptyOperation started)
            (fromIntegral p.count + 1)
            (size + actionSize)
            > limit -> do
            finishOperation conn (reverse p.actions) started
            pure
              p
                { operation = Nothing,
                  actions = [],
                  count = 0,
                  seedSize = Just (limit, 0),
                  finished = p.actions <> p.finished
                }
      _ -> pure p
    emptyOperation started =
      Operation
        { device = started.device,
          seqNumber = started.seqNumber,
          hlc = started.hlc,
          actions = [],
          unknownKeys = mempty
        }
    -- another process may have switched the database to synced or given it
    -- a new identity since it was opened (what keeps it from being written
    -- was checked when the transaction began: 'checkWritable')
    startOperation = do
      mode <- graphMode conn
      device <- ownDevice conn
      seqNumber <- metaInteger conn "next_seq"
      clock <- Hlc <$> metaInteger conn "hlc_wall" <*> metaInteger conn "hlc_counter"
      now <- floor . (* 1000) <$> getPOSIXTime
      pure Started {device, seqNumber, hlc = nextHlc now clock, mode}

-- | From now on, the transaction writes seed operations (docs/storage-sync.md,
-- "Seed operations"): as many consecutive operations as its actions need,
-- each at most 'seedOperationSize' encoded unless one action alone is
-- larger. Each one is finished as the next action would make it larger, so
-- that the next one gets the next sequence number and a later timestamp.
writeSeedOperations :: Transaction -> IO ()
writeSeedOperations tx = modifyIORef' tx.pending \p ->
  p {seedSize = Just (seedOperationSize, sum (map encodedActionSize p.actions))}

-- | Finish the operation of the outermost transaction, which has these
-- actions, before it commits: the next one gets the next sequence number,
-- and the clock is where the operation left it. In synced mode the
-- operation is kept, encoded, for the sync engine to upload, and the
-- device's entry in the version vector counts it.
finishOperation :: Connection -> [Action] -> Started -> IO ()
finishOperation conn actions started = do
  setMetaInteger conn "next_seq" (started.seqNumber + 1)
  setMetaInteger conn "hlc_wall" wall
  setMetaInteger conn "hlc_counter" counter
  when (started.mode == Synced) do
    let op =
          Operation
            { device = started.device,
              seqNumber = started.seqNumber,
              hlc = started.hlc,
              actions = map (`KnownAction` mempty) actions,
              unknownKeys = mempty
            }
        bytes = encodeOperation op
    when (length bytes > maximumOperationSize) . throwIO . OtherError $
      "the change is too large to sync: its operation would take "
        <> tshow (length bytes `div` (1024 * 1024))
        <> " MiB, and one may take at most 64 MiB; make it in smaller"
        <> " changes, for example by removing some of a node's edges with rm"
        <> " before removing the node (operation-too-large)"
    insertOperation conn op bytes True
    advanceOwnVersion conn started.device started.seqNumber
  where
    Hlc wall counter = started.hlc

-- | Keep an operation in @op@
insertOperation :: Connection -> Operation -> ByteString -> Bool -> IO ()
insertOperation conn op bytes decoded =
  execute
    conn
    ( "INSERT INTO op (device, seq, hlc_wall, hlc_counter, bytes, fully_decoded)"
        <> " VALUES (?, ?, ?, ?, ?, ?)"
    )
    [ SQLBlob op.device,
      SQLInteger op.seqNumber,
      SQLInteger wall,
      SQLInteger counter,
      SQLBlob bytes,
      SQLInteger (if decoded then 1 else 0)
    ]
  where
    Hlc wall counter = op.hlc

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

-- | Before the first transaction of the program writes anything, make sure
-- that the database is not a copy of another one, whose operations would
-- otherwise be written under the same device and seqs. Nothing is checked
-- in a dry run, which writes nothing. (A transaction that may write gets
-- here only if the database can be written: not while it is maintained.)
ensureOwnIdentity :: Transaction -> IO ()
ensureOwnIdentity tx = do
  checked <- readIORef g.identityChecked
  unless (checked || g.dryRun) do
    stored <-
      query conn "SELECT value FROM meta WHERE key = 'copy_marker'" []
    marker <- currentCopyMarker g.directory
    case stored of
      [[SQLBlob bytes]]
        | bytes == marker -> writeIORef g.identityChecked True
        | otherwise -> do
            -- checked again by the next transaction, after this one
            -- committed
            takeNewIdentity conn marker
            modifyIORef' tx.pending \p -> p {changedOtherwise = True}
      -- made before databases had a marker (no row, or one that holds no
      -- marker): it records the current one, as GraphKit does
      _ -> do
        setMetaValue conn "copy_marker" (SQLBlob marker)
        writeIORef g.identityChecked True
  where
    g = tx.graph
    conn = g.connection

-- | Give the database a new device id, and record the given copy marker
-- (docs/storage-sync.md, "Taking a new identity"), in the transaction in
-- progress. In synced mode the own operations that were not uploaded are
-- renumbered by position under the new device id, with the tags that they
-- created ('renumberOwnOperations'), and the old device id's
-- operations from @uploaded_seq@ on are left to download: the other copy
-- may have uploaded them. A local graph has no operations; its tags stay.
takeNewIdentity :: Connection -> ByteString -> IO ()
takeNewIdentity conn marker = do
  setMetaValue conn "maintenance" (SQLText "new-identity")
  old <- ownDevice conn
  new <- getRandomBytes 16
  graphMode conn >>= \case
    Local -> pure ()
    Synced -> renumberOwnOperations conn old new
  setMetaValue conn "device_id" (SQLBlob new)
  setMetaValue conn "copy_marker" (SQLBlob marker)
  setMetaValue conn "maintenance" SQLNull

-- | Renumber the own operations of the old device id that were not uploaded
-- and are in @op@ by position, in seq order, as 1, 2, … under the new one
-- (their old seqs need not be contiguous, nor start after @uploaded_seq@),
-- with every reference to a tag that one of them created: in their own
-- encodings and in the tables. Tags of the old device id that they did not
-- create are left alone: other devices may have the operations that did.
-- The rows of those that were uploaded stay, as in GraphKit.
renumberOwnOperations :: Connection -> ByteString -> ByteString -> IO ()
renumberOwnOperations conn old new = do
  uploaded <- fromMaybe 0 <$> syncInteger conn "uploaded_seq"
  own <-
    query
      conn
      "SELECT seq, bytes, fully_decoded FROM op WHERE device = ? AND seq > ? ORDER BY seq"
      [SQLBlob old, SQLInteger uploaded]
  decoded <- for own \case
    [SQLInteger s, SQLBlob bytes, SQLInteger full] ->
      case decodeOperation bytes of
        Version1 op -> pure (s, op, full /= 0)
        other ->
          throwIO . invalidDatabase $
            "its own operation " <> tshow s <> " can't be read: " <> tshow other
    row -> throwIO . invalidDatabase $ "it has an invalid operation " <> tshow row
  let positions :: Map Int64 Int64
      positions = mapFromList (zip [s | (s, _, _) <- decoded] [1 ..])
      renumber t@(Tag d s i)
        | d == old, Just s' <- lookup s positions = Tag new s' i
        | otherwise = t
      renumberAction = \case
        KnownAction (RemoveEdge e tags) unknown ->
          KnownAction (RemoveEdge e (map renumber tags)) unknown
        KnownAction (RemoveNode n tags) unknown ->
          KnownAction (RemoveNode n (map renumber tags)) unknown
        other -> other
  -- those that were uploaded stay: the engine keeps the row of one that
  -- it decoded only in part, to apply it again after an upgrade
  execute
    conn
    "DELETE FROM op WHERE device = ? AND seq > ?"
    [SQLBlob old, SQLInteger uploaded]
  for_ decoded \(s, op, full) -> do
    let renumbered =
          op
            { device = new,
              seqNumber = findWithDefault s s positions,
              actions = map renumberAction op.actions
            }
    insertOperation conn renumbered (encodeOperation renumbered) full
  for_ (mapToList positions) \(s, s') ->
    for_ ["edge", "node", "tombstone"] \table ->
      execute
        conn
        ("UPDATE " <> table <> " SET device = ?, seq = ? WHERE device = ? AND seq = ?")
        [SQLBlob new, SQLInteger s', SQLBlob old, SQLInteger s]
  -- the data of a node says which operation set it by its timestamp, which
  -- is the device's own
  execute
    conn
    ( "UPDATE data SET device = ?1 WHERE device = ?2 AND (hlc_wall, hlc_counter)"
        <> " IN (SELECT hlc_wall, hlc_counter FROM op WHERE device = ?1)"
    )
    [SQLBlob new, SQLBlob old]
  execute conn "DELETE FROM version_vector WHERE device = ?" [SQLBlob old]
  let count = fromIntegral (length decoded)
      versions = [(old, uploaded) | uploaded > 0] <> [(new, count) | count > 0]
  for_ versions \(device, s) ->
    execute
      conn
      "INSERT INTO version_vector (device, seq) VALUES (?, ?)"
      [SQLBlob device, SQLInteger s]
  setMetaInteger conn "next_seq" (count + 1)
  -- what the engine recorded of its uploads counts the old device's
  -- operations; none of the new one's are uploaded
  execute
    conn
    "UPDATE sync_state SET value = 0 WHERE key IN ('uploaded_seq', 'cut_seq')"
    []

-- | The actions of the transaction's operations so far, in order
pendingActions :: Transaction -> IO [Action]
pendingActions tx =
  readIORef tx.pending <&> \p -> reverse (p.actions <> p.finished)

-- | A blob of data that the transaction set that is not stored
pendingBlob :: Transaction -> BlobHash -> IO (Maybe ByteString)
pendingBlob tx digest = lookup digest . (.blobs) <$> readIORef tx.pending

-- | Keep a blob of data that the transaction set that is not stored: the
-- transaction then fails with 'BlobsNotStored' instead of committing
-- (unless it is a dry run, which stores nothing)
keepPendingBlob :: Transaction -> BlobHash -> ByteString -> IO ()
keepPendingBlob tx digest content =
  modifyIORef' tx.pending \p -> p {blobs = insertMap digest content p.blobs}

-- | An outermost transaction set data whose blobs are not stored, and was
-- rolled back: it is to run again once they are stored. A blob is written
-- and flushed to stable storage before the transaction that refers to it
-- commits (docs/storage-sync.md, "Blobs"), and so that no transaction
-- holds the database while that is done, it is done between two runs of
-- the transaction ("DAL.Interpreters.SQLiteGraphEditing").
newtype BlobsNotStored = BlobsNotStored (Map BlobHash ByteString)
  deriving stock (Show)

instance Exception BlobsNotStored where
  displayException (BlobsNotStored blobs) =
    "a transaction set data that is not stored, which must be stored"
      <> " before it runs again (blobs-not-stored: "
      <> show (length blobs)
      <> " blobs)"

-- | Write a request to the sync engine (a wanted blob, say) in a
-- transaction of its own, which is no operation, and post the change
-- notification after it commits. Also in a dry run: it doesn't change the
-- graph. Refused, as every write is, while the database is maintained. It
-- can't run inside another transaction of the thread.
withEngineRequest :: SQLiteGraph -> (Connection -> IO a) -> IO a
withEngineRequest g request = do
  whenM (inTransaction g) . throwIO . OtherError $
    "a request to the sync service can't be made inside of a transaction"
      <> " (request-in-transaction)"
  result <- withMVar g.lock \() -> mask \restore -> do
    executeScript conn "BEGIN IMMEDIATE"
    let rollBack =
          void (executeScript conn "ROLLBACK")
            `catch` \(_ :: SQLError) -> pure ()
    result <-
      restore (checkWritable conn >> request conn)
        `onException` rollBack
    executeScript conn "COMMIT" `onException` rollBack
    pure result
  postChange
  pure result
  where
    conn = g.connection

-- | Refuse at once, as a transaction that may write is refused when it
-- begins ('checkWritable'), while the database can't be written: for what
-- does work before such a transaction that would then be for nothing
-- (reading, hashing and storing the files that @:import@ imports, fetching
-- a URL). It waits for no writer.
checkCanWrite :: SQLiteGraph -> IO ()
checkCanWrite g = withTransaction g Reading id \_ -> checkWritable g.connection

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

-- | The database of a graph of the design to build
-- (docs/storage-sync-next/local-database.md): creating and opening it, and
-- its transactions. It holds the graph's log, in which every change is one
-- operation, and the tables that are made from the log. No command uses it
-- yet: SQLite graphs still have the prototype's ("DAL.SQLite.Database").
--
-- The CLI is a client: only the sync engine applies other devices' changes.
module DAL.Log.Database
  ( -- * The database
    LogGraph (..),
    createLogGraph,
    openLogGraph,
    closeLogGraph,
    withLogGraph,
    schema,

    -- * Transactions
    Change (..),
    connection,
    withChange,
    withReading,
    record,
    changeSize,
    storedOperation,

    -- * Tests
    longWriteLockFile,
  )
where

import Crypto.Random (getRandomBytes)
import DAL.Log.Items (itemCap)
import DAL.Log.Operation
import DAL.SQLite.Blobs (blobsDirectory)
import DAL.SQLite.ChangeNotification (postChange)
import DAL.SQLite.Database hiding
  ( Action (..),
    connection,
    lock,
    schemaVersion,
  )
import DAL.SQLite.Operation (nextHlc)
import Data.ByteString.Lazy qualified as L
import Data.Time.Clock.POSIX (getPOSIXTime)
import Database.SQLite3 (SQLError (..))
import Database.SQLite3 qualified as Direct
import Error.UserError
import MyPrelude
import System.Directory (createDirectoryIfMissing)
import System.Flock
import System.IO.Unsafe (unsafeInterleaveIO)
import System.Info (os)
import System.Posix.IO
  ( OpenFileFlags (..),
    OpenMode (ReadWrite),
    closeFd,
    defaultFileFlags,
    openFd,
  )
import System.Posix.Types (Fd)

-- | A graph that is open
data LogGraph = LogGraph
  { -- | the graph's directory
    directory :: FilePath,
    database :: Connection,
    -- | what to do when a write has to wait for another program's large
    -- change, which can take minutes: tell the user
    onLongWait :: IO (),
    -- | the most bytes in a row (only tests choose another than 'itemCap')
    rowSize :: Int,
    -- | held while a transaction is in progress
    lock :: MVar (),
    -- | whether the copy marker was found to be the database's own
    isKnownNotToBeACopy :: IORef Bool
  }

-- | The version of the schema ('schema'), @PRAGMA user_version@. The
-- prototype's is 1.
schemaVersion :: Int64
schemaVersion = 2

-- | Version 2 of the schema, as docs/storage-sync-next/local-database.md has
-- it, without its comments (a test compares the two)
schema :: Text
schema =
  [rq|CREATE TABLE meta (key TEXT PRIMARY KEY, value ANY) STRICT, WITHOUT ROWID;
CREATE TABLE op (
  device BLOB NOT NULL, seq INTEGER NOT NULL,
  hlc_wall INTEGER, hlc_counter INTEGER,
  length INTEGER NOT NULL,
  bytes BLOB,
  PRIMARY KEY (device, seq)) STRICT, WITHOUT ROWID;
CREATE TABLE op_chunk (
  device BLOB NOT NULL,
  seq INTEGER NOT NULL,
  n INTEGER NOT NULL,
  bytes BLOB NOT NULL,
  PRIMARY KEY (device, seq, n)) STRICT, WITHOUT ROWID;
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
CREATE TABLE node_time (
  n TEXT PRIMARY KEY,
  created_wall INTEGER, created_counter INTEGER,
  modified_wall INTEGER, modified_counter INTEGER
) STRICT, WITHOUT ROWID;
CREATE TABLE tombstone (
  device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
  PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;
CREATE TABLE data (
  device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
  n TEXT NOT NULL,
  hash BLOB,
  size INTEGER,
  inline BLOB,
  hlc_wall INTEGER NOT NULL, hlc_counter INTEGER NOT NULL,
  PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;
CREATE INDEX data_n ON data (n, hash);
CREATE INDEX data_hash ON data (hash);
CREATE TABLE deferred (
  device BLOB NOT NULL, seq INTEGER NOT NULL,
  length INTEGER NOT NULL,
  bytes BLOB,
  reason TEXT NOT NULL,
  hlc_wall INTEGER, hlc_counter INTEGER,
  PRIMARY KEY (device, seq)) STRICT, WITHOUT ROWID;
CREATE TABLE deferred_chunk (
  device BLOB NOT NULL, seq INTEGER NOT NULL, n INTEGER NOT NULL,
  bytes BLOB NOT NULL,
  PRIMARY KEY (device, seq, n)) STRICT, WITHOUT ROWID;
CREATE TABLE device (
  device BLOB PRIMARY KEY,
  name TEXT, program TEXT,
  head INTEGER NOT NULL,
  vector BLOB,
  seen_ms INTEGER,
  etag TEXT,
  retired_ms INTEGER, retired_by BLOB,
  retire_requested_ms INTEGER,
  retire_error TEXT
) STRICT, WITHOUT ROWID;
CREATE TABLE blob_want (
  hash BLOB PRIMARY KEY,
  wanted_at INTEGER NOT NULL,
  pinned INTEGER NOT NULL,
  present_at INTEGER,
  error TEXT,
  attempts INTEGER NOT NULL) STRICT, WITHOUT ROWID;
CREATE TABLE sync_state (key TEXT PRIMARY KEY, value ANY) STRICT, WITHOUT ROWID;
|]

-- | Create a local graph in this directory, which must not have a database.
-- It has no nodes but the origin.
createLogGraph :: FilePath -> IO ()
createLogGraph dir = do
  createDirectoryIfMissing True (blobsDirectory dir)
  whenM (isSQLiteGraph dir) . throwIO . OtherError $
    "there is a SQLite graph at " <> pack dir <> " already (graph-exists)"
  graphId :: ByteString <- getRandomBytes 16
  deviceId :: ByteString <- getRandomBytes 16
  bracket (Direct.open (pack (dir </> databaseFileName))) Direct.close \conn -> do
    marker <- currentCopyMarker dir
    executeScript conn "PRAGMA journal_mode = WAL; BEGIN IMMEDIATE"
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
        ("copy_marker", SQLBlob marker),
        ("pin_all", SQLInteger 0),
        -- by default, a Mac keeps the full log once the graph is synced
        ("full_log", SQLInteger (if os == "darwin" then 1 else 0))
      ]
      (uncurry (setMetaValue conn))
    executeScript conn "COMMIT"

-- | Open the graph in this directory, which has a database. This writes
-- nothing. The action is run when a write has to wait for another program's
-- large change.
openLogGraph :: IO () -> FilePath -> IO LogGraph
openLogGraph onLongWait directory = do
  database <-
    Direct.open (pack (directory </> databaseFileName))
      `catch` (throwIO . databaseFailure)
  flip onException (Direct.close database) . handle (throwIO . databaseFailure) $ do
    -- checkpoints reach stable storage whichever program runs them, and the
    -- WAL shrinks again after a long transaction
    executeScript database $
      "PRAGMA busy_timeout = 5000; PRAGMA foreign_keys = OFF;"
        <> " PRAGMA synchronous = NORMAL; PRAGMA checkpoint_fullfsync = 1;"
        <> " PRAGMA journal_size_limit = 67108864"
    version <- query database "PRAGMA user_version" []
    when (version == [[SQLInteger 1]]) . throwIO . OtherError $
      "the graph at "
        <> pack directory
        <> " was made by the prototype of synced graphs, whose format is no"
        <> " longer used (prototype-database)"
    checkVersion schemaVersion database
    lock <- newMVar ()
    isKnownNotToBeACopy <- newIORef False
    pure LogGraph {rowSize = itemCap, ..}

closeLogGraph :: LogGraph -> IO ()
closeLogGraph g = Direct.close g.database

-- | Run an action with the graph in this directory open
withLogGraph :: IO () -> FilePath -> (LogGraph -> IO a) -> IO a
withLogGraph onLongWait dir = bracket (openLogGraph onLongWait dir) closeLogGraph

-- * Transactions

-- | Run an action in a transaction that only reads: it sees one state of the
-- graph, and waits for no writer
withReading :: LogGraph -> (Connection -> IO a) -> IO a
withReading g action =
  withMVar g.lock \() ->
    bracket_
      (executeScript g.database "BEGIN")
      (executeScript g.database "ROLLBACK")
      (action g.database)

-- | A change that is being written: a transaction that becomes one operation
-- (docs/storage-sync-next/writing-and-applying-changes.md, "Writing a
-- change")
data Change = Change
  { graph :: LogGraph,
    device :: ByteString,
    seqNumber :: Int64,
    hlc :: Hlc,
    isImport :: Bool,
    written :: IORef Written,
    longWrite :: IORef (Maybe Fd)
  }

-- | The actions of the operation so far
data Written = Written
  { count :: Int,
    -- | the bytes of their encodings
    size :: Int64,
    -- | the encodings that aren't in a row yet, the last one first, and
    -- their bytes
    buffer :: [ByteString],
    buffered :: Int,
    -- | how many rows have the others
    rows :: Int64
  }

connection :: Change -> Connection
connection c = c.graph.database

-- | How many bytes the change's actions take so far. Past 64 MiB, tell the
-- user that the change is large.
changeSize :: Change -> IO Int64
changeSize c = (.size) <$> readIORef c.written

-- | Write one change: what one command does. If the action fails, nothing is
-- written, and if it records nothing, no operation is.
withChange ::
  LogGraph ->
  -- | whether this imports node files, whose nodes get only the times that
  -- the actions give
  Bool ->
  (Change -> IO a) ->
  IO a
withChange g isImport action = do
  (result, changed) <- withMVar g.lock \() -> do
    takeNewIdentityIfCopied g
    bracket (newIORef Nothing) (readIORef >=> traverse_ closeFd) \longWrite ->
      writing g do
        device <- ownDevice conn
        seqNumber <- metaInteger conn "next_seq"
        clock <- Hlc <$> metaInteger conn "hlc_wall" <*> metaInteger conn "hlc_counter"
        now <- floor . (* 1000) <$> getPOSIXTime
        written <- newIORef (Written 0 0 [] 0 0)
        let change = Change {graph = g, hlc = nextHlc now clock, ..}
        result <- action change
        (result,) <$> finish change
  when changed postChange
  pure result
  where
    conn = g.database

-- | Run an action in a write transaction, after the checks that each one
-- makes. If the database stays locked, this fails after 5 seconds, unless
-- another program announced a long write, which it waits for.
writing :: LogGraph -> IO a -> IO a
writing g action = mask \restore -> do
  restore begin
  let rollBack =
        executeScript conn "ROLLBACK" `catch` \(_ :: SQLError) -> pure ()
  flip onException rollBack do
    result <- restore (checkWritable schemaVersion conn >> action)
    executeScript conn "COMMIT"
    pure result
  where
    conn = g.database
    begin =
      try (executeScript conn "BEGIN IMMEDIATE") >>= \case
        Right () -> pure ()
        Left (e :: SQLError)
          | e.sqlError == Direct.ErrorBusy -> do
              withLongWriteLockFile g.directory \fd ->
                tryLock Shared fd >>= \case
                  True -> unlock fd >> throwIO e
                  False -> do
                    g.onLongWait
                    waitForLock Shared fd
                    unlock fd
              begin
          | otherwise -> throwIO e

-- | The file that a program locks while it writes a large change, so that
-- waiting writers know to wait on
longWriteLockFile :: FilePath -> FilePath
longWriteLockFile dir = dir </> "long-write.lock"

openLongWriteLockFile :: FilePath -> IO Fd
openLongWriteLockFile dir =
  openFd
    (longWriteLockFile dir)
    ReadWrite
    defaultFileFlags {creat = Just 0o644, cloexec = True}

withLongWriteLockFile :: FilePath -> (Fd -> IO a) -> IO a
withLongWriteLockFile dir = bracket (openLongWriteLockFile dir) closeFd

-- | Add an action to the change's operation. It is given its tag, with which
-- the caller applies it to the tables.
record :: Change -> Action -> IO Tag
record c action = do
  encoded <- either (throwIO . limitFailure) pure (encodeAction action)
  before <- readIORef c.written
  let size = before.size + fromIntegral (length encoded)
  when (size > maximumWrittenSize) . throwIO $ limitFailure (ChangeTooLarge size)
  when (before.buffered + length encoded > c.graph.rowSize) $ writeRow c
  modifyIORef' c.written \w ->
    w
      { count = w.count + 1,
        size,
        buffer = encoded : w.buffer,
        buffered = w.buffered + length encoded
      }
  pure (Tag c.device c.seqNumber (fromIntegral before.count))

limitFailure :: LimitError -> UserError
limitFailure =
  OtherError . \case
    ActionTooLarge size ->
      "one action of this change takes "
        <> tshow size
        <> " bytes, and an action can take at most "
        <> tshow itemCap
        <> " (action-too-large)"
    ChangeTooLarge size ->
      "this change takes "
        <> tshow size
        <> " bytes, and a change can take at most "
        <> tshow maximumWrittenSize
        <> "; make it in several steps (change-too-large)"

-- | Move the actions in the buffer to a row. Row 0 is for what comes before
-- the actions, which has their number.
writeRow :: Change -> IO ()
writeRow c = do
  w <- readIORef c.written
  unless (null w.buffer) do
    -- the change is large
    whenM (isNothing <$> readIORef c.longWrite) $ mask_ do
      fd <- openLongWriteLockFile c.graph.directory
      -- (only waiting writers may hold it, for an instant)
      waitForLock Exclusive fd `onException` closeFd fd
      writeIORef c.longWrite (Just fd)
    storeRow c (w.rows + 1) (concat (reverse w.buffer))
    writeIORef c.written w {buffer = [], buffered = 0, rows = w.rows + 1}

storeRow :: Change -> Int64 -> ByteString -> IO ()
storeRow c n bytes =
  execute
    (connection c)
    "INSERT INTO op_chunk (device, seq, n, bytes) VALUES (?, ?, ?, ?)"
    [SQLBlob c.device, SQLInteger c.seqNumber, SQLInteger n, SQLBlob bytes]

-- | Write the change's operation, unless it has no actions; whether it has
finish :: Change -> IO Bool
finish c = do
  w <- readIORef c.written
  let Hlc wall counter = c.hlc
      header =
        Header
          { device = c.device,
            seqNumber = c.seqNumber,
            hlc = c.hlc,
            isImport = c.isImport,
            actionCount = w.count
          }
      (before, after) = encodeAroundActions header
      size = w.size + fromIntegral (length before + length after)
      fits = size <= fromIntegral c.graph.rowSize
  if w.count == 0
    then pure False
    else do
      when (size > maximumWrittenSize) . throwIO $ limitFailure (ChangeTooLarge size)
      unless fits do
        writeRow c
        actionRows <- (.rows) <$> readIORef c.written
        storeRow c 0 before
        unless (null after) $ storeRow c (actionRows + 1) after
      execute
        conn
        "INSERT INTO op (device, seq, hlc_wall, hlc_counter, length, bytes)\
        \ VALUES (?, ?, ?, ?, ?, ?)"
        [ SQLBlob c.device,
          SQLInteger c.seqNumber,
          SQLInteger wall,
          SQLInteger counter,
          SQLInteger size,
          if fits
            then SQLBlob (before <> concat (reverse w.buffer) <> after)
            else SQLNull
        ]
      -- a change that readers would refuse must not get into the log
      verdict <-
        storedOperation conn c.device c.seqNumber
          >>= evaluate . maybe (NoIdentity "it isn't there") checkOperation
      when (verdict /= Valid header) . throwIO . OtherError $
        "ge encoded this change wrongly, so it wasn't saved; this is a bug"
          <> " (wrote-invalid-change: "
          <> tshow verdict
          <> ")"
      setMetaInteger conn "next_seq" (c.seqNumber + 1)
      setMetaInteger conn "hlc_wall" wall
      setMetaInteger conn "hlc_counter" counter
      advanceOwnVersion conn c.device c.seqNumber
      pure True
  where
    conn = connection c

-- | The bytes of an operation in the log. A large one is read as it is
-- needed, which must be before the transaction ends.
storedOperation :: Connection -> ByteString -> Int64 -> IO (Maybe LByteString)
storedOperation conn device seqNumber =
  query conn "SELECT length, bytes FROM op WHERE device = ? AND seq = ?" key >>= \case
    [] -> pure Nothing
    [[SQLInteger size, SQLBlob bytes]]
      | fromIntegral (length bytes) == size -> pure (Just (L.fromStrict bytes))
    [[SQLInteger size, SQLNull]] ->
      query
        conn
        "SELECT n, length(bytes) FROM op_chunk WHERE device = ? AND seq = ? ORDER BY n"
        key
        >>= \rows -> do
          chunks <- for rows \case
            [SQLInteger n, SQLInteger chunkSize] -> pure (n, chunkSize)
            _ -> damaged
          when (sum (map snd chunks) /= size) damaged
          Just . L.fromChunks <$> readChunks (map fst chunks)
    _ -> damaged
  where
    key = [SQLBlob device, SQLInteger seqNumber]
    readChunks = \case
      [] -> pure []
      n : ns -> unsafeInterleaveIO do
        chunk <-
          query
            conn
            "SELECT bytes FROM op_chunk WHERE device = ? AND seq = ? AND n = ?"
            (key <> [SQLInteger n])
            >>= \case
              [[SQLBlob bytes]] -> pure bytes
              _ -> damaged
        (chunk :) <$> readChunks ns
    damaged :: IO a
    damaged =
      throwIO . invalidDatabase $ "its change " <> tshow seqNumber <> " is incomplete"

-- * Copies

-- | Give a database that was copied, restored or moved to another volume a
-- new device id before it writes: two databases must never write under one
-- id (docs/storage-sync-next/copies-and-device-identity.md)
takeNewIdentityIfCopied :: LogGraph -> IO ()
takeNewIdentityIfCopied g =
  unlessM (readIORef g.isKnownNotToBeACopy) do
    marker <- currentCopyMarker g.directory
    let isCopy = (/= SQLBlob marker) <$> metaValue conn "copy_marker"
    whenM isCopy . writing g . whenM isCopy $ takeNewIdentity conn marker
    writeIORef g.isKnownNotToBeACopy True
  where
    conn = g.database

-- | The old id's operations stay, as history that both copies share. In a
-- synced graph, those that weren't announced would have to move to the new
-- id, for which questions are open.
takeNewIdentity :: Connection -> ByteString -> IO ()
takeNewIdentity conn marker = do
  old <- ownDevice conn
  mode <- graphMode conn
  when (mode == Synced) do
    uploaded <- fromMaybe 0 <$> syncInteger conn "uploaded_seq"
    pending <-
      query
        conn
        "SELECT seq FROM op WHERE device = ? AND seq > ?"
        [SQLBlob old, SQLInteger uploaded]
    unless (null pending) . throwIO . OtherError $
      "the graph is a copy of a synced graph and must take a new device id"
        <> " before it is written to, but it has "
        <> tshow (length pending)
        <> " changes that were never uploaded, and this ge can't move them to"
        <> " a new id (copy-with-pending-changes)"
    execute conn "DELETE FROM version_vector WHERE device = ?" [SQLBlob old]
    when (uploaded > 0) $
      execute
        conn
        "INSERT INTO version_vector (device, seq) VALUES (?, ?)"
        [SQLBlob old, SQLInteger uploaded]
  new :: ByteString <- getRandomBytes 16
  setMetaValue conn "device_id" (SQLBlob new)
  setMetaValue conn "copy_marker" (SQLBlob marker)
  setMetaInteger conn "next_seq" 1
  executeScript conn $
    "UPDATE sync_state SET value = 0 WHERE key IN ('uploaded_seq', 'cut_seq');"
      <> " DELETE FROM sync_state"
      <> " WHERE key IN ('uploaded_key', 'uploaded_etag', 'status_etag')"

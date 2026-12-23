-- | The database of a graph of the design to build
-- (docs/storage-sync-next/local-database.md): creating and opening it, and
-- its transactions. It holds the graph's log, in which every change is one
-- operation, and the tables that are made from the log.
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
    Access (..),
    Transaction,
    withTransaction,
    inTransaction,
    checkCanWrite,
    writing,
    writingIfFree,
    connection,
    graphDirectory,
    isDryRun,
    isImporting,
    record,
    nodesWithNewData,
    storedOperation,

    -- * Blobs that a transaction needs
    blobIsStored,
    pendingBlob,
    keepPendingBlob,
    BlobsNotStored (..),

    -- * Tests
    longWriteLockFile,
  )
where

import Control.Concurrent (ThreadId, myThreadId)
import Crypto.Random (getRandomBytes)
import DAL.Log.Blobs (blobPath, blobsDirectory, readBlob)
import DAL.Log.Items (itemCap)
import DAL.Log.Operation
import DAL.SQLite.ChangeNotification (postChange)
import DAL.SQLite.Database
import DAL.SQLite.Operation (nextHlc)
import Data.Aeson (encode)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString.Lazy qualified as L
import Data.Time.Clock.POSIX (getPOSIXTime)
import Database.SQLite3 (SQLError (..))
import Database.SQLite3 qualified as Direct
import Error.UserError
import Models.NID
import MyPrelude
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Flock
import System.IO.Unsafe (unsafeInterleaveIO)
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
    -- | what to do when a change grows beyond 'largeChangeSize': tell the user
    onLargeChange :: IO (),
    -- | the most bytes in a row (only tests choose another than 'itemCap')
    rowSize :: Int,
    -- | in a dry run, what says what an action would change: transactions
    -- then change nothing, and print that instead
    dryRun :: Maybe (Transaction -> Action -> IO Text),
    -- | held while a transaction is in progress
    lock :: MVar (),
    -- | the transaction in progress, and the thread that runs it, which may
    -- start transactions inside it
    current :: IORef (Maybe (ThreadId, Transaction)),
    -- | the blobs that this program found stored, which it doesn't read again
    -- to know that they are
    storedBlobs :: IORef (Set ByteString),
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
        ("pin_all", SQLInteger 0)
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
    -- every commit is on stable storage before the command returns (only
    -- plain fsync would not get it there on Apple platforms), and so are
    -- checkpoints; the WAL shrinks again after a long transaction
    executeScript database $
      "PRAGMA busy_timeout = 5000; PRAGMA foreign_keys = OFF;"
        <> " PRAGMA synchronous = FULL; PRAGMA fullfsync = 1;"
        <> " PRAGMA checkpoint_fullfsync = 1;"
        <> " PRAGMA journal_size_limit = 67108864"
    version <- query database "PRAGMA user_version" []
    when (version == [[SQLInteger 1]]) . throwIO . OtherError $
      "the graph at "
        <> pack directory
        <> " was made by the prototype of synced graphs, whose format is no"
        <> " longer used (prototype-database)"
    checkVersion schemaVersion database
    lock <- newMVar ()
    current <- newIORef Nothing
    storedBlobs <- newIORef mempty
    isKnownNotToBeACopy <- newIORef False
    pure LogGraph {rowSize = itemCap, dryRun = Nothing, onLargeChange = pure (), ..}

closeLogGraph :: LogGraph -> IO ()
closeLogGraph g = Direct.close g.database

-- | Run an action with the graph in this directory open
withLogGraph :: IO () -> FilePath -> (LogGraph -> IO a) -> IO a
withLogGraph onLongWait dir = bracket (openLogGraph onLongWait dir) closeLogGraph

-- * Transactions

-- | What a transaction does
data Access
  = -- | it only reads: it sees one state of the graph, and waits for no writer
    Reading
  | -- | it may write a change
    Writing
  | -- | it may write a change that imports node files, whose nodes get only
    -- the times that its actions give
    Importing
  deriving stock (Eq, Show, Generic)

-- | A transaction in progress. What it changes becomes one operation
-- (docs/storage-sync-next/writing-and-applying-changes.md, "Writing a
-- change").
data Transaction = Transaction
  { graph :: LogGraph,
    access :: Access,
    pending :: IORef Pending,
    longWrite :: IORef (Maybe Fd)
  }

-- | What a transaction has changed so far
data Pending = Pending
  { -- | the operation, once it has an action; 'actionCount' says how many
    operation :: Maybe Header,
    -- | the bytes of the actions' encodings
    size :: Int64,
    -- | the encodings that aren't in a row yet, the last one first, and
    -- their bytes
    buffer :: [ByteString],
    buffered :: Int,
    -- | how many rows have the others
    rows :: Int64,
    -- | the nodes whose data it set or deleted
    dataChanges :: Set NID,
    -- | in a dry run, the actions, the last one first
    actions :: [Action],
    -- | the content that it refers to and that isn't stored ('BlobsNotStored')
    blobs :: Map ByteString ByteString
  }

connection :: Transaction -> Connection
connection tx = tx.graph.database

graphDirectory :: Transaction -> FilePath
graphDirectory tx = tx.graph.directory

isDryRun :: Transaction -> Bool
isDryRun tx = isJust tx.graph.dryRun

isImporting :: Transaction -> Bool
isImporting tx = tx.access == Importing

-- | The user is told of a change whose actions take more bytes: 64 MiB
largeChangeSize :: Int64
largeChangeSize = 64 * 1024 * 1024

-- | The nodes whose data the transaction has set or deleted so far
nodesWithNewData :: Transaction -> IO (Set NID)
nodesWithNewData tx = (.dataChanges) <$> readIORef tx.pending

-- | Run an action in a transaction. The outermost one of a thread is what one
-- command does: when the action returns, its changes are committed as one
-- operation, or nothing if it changed nothing. One inside it is a part of it.
-- If an action fails, what it changed is undone.
--
-- What commits a change is given as the third argument, to count it among the
-- changes to the graph. A dry run is rolled back, and then prints what it
-- would have changed. A transaction that refers to content that isn't stored
-- ('keepPendingBlob') is rolled back and fails with 'BlobsNotStored': it is to
-- run again once that is stored, which no transaction waits for.
withTransaction ::
  (MonadUnliftIO m) =>
  LogGraph ->
  Access ->
  (IO () -> IO ()) ->
  (Transaction -> m a) ->
  m a
withTransaction g access committing action = withRunInIO \run -> do
  me <- myThreadId
  readIORef g.current >>= \case
    Just (owner, tx) | owner == me -> nested tx (run (action tx))
    _ -> outermost me (run . action)
  where
    conn = g.database
    ignoringFailure statement =
      executeScript conn statement `catch` \(_ :: SQLError) -> pure ()
    nested tx body = mask \restore -> do
      before <- readIORef tx.pending
      executeScript conn "SAVEPOINT scope"
      result <-
        restore body `onException` do
          ignoringFailure "ROLLBACK TO scope"
          ignoringFailure "RELEASE scope"
          writeIORef tx.pending before
      executeScript conn "RELEASE scope"
      pure result
    outermost me body = do
      (result, wouldChange, changed) <- mask \restore -> do
        takeMVar g.lock
        flip finally (putMVar g.lock ()) do
          when (access /= Reading && isNothing g.dryRun) $
            restore (takeNewIdentityIfCopied g)
          tx <- Transaction g access <$> newIORef nothingYet <*> newIORef Nothing
          flip finally (readIORef tx.longWrite >>= traverse_ closeFd) do
            if access == Reading
              then executeScript conn "BEGIN"
              else beginWriting restore g
            flip onException (ignoringFailure "ROLLBACK") do
              writeIORef g.current (Just (me, tx))
              when (access /= Reading) $ checkWritable schemaVersion conn
              result <- restore (body tx) `finally` writeIORef g.current Nothing
              p <- readIORef tx.pending
              case g.dryRun of
                Just describe -> do
                  wouldChange <- traverse (describe tx) (reverse p.actions)
                  executeScript conn "ROLLBACK"
                  pure (result, wouldChange, False)
                Nothing -> do
                  unless (null p.blobs) $ throwIO (BlobsNotStored p.blobs)
                  changed <- finish tx
                  (if changed then committing else id) $
                    executeScript conn "COMMIT"
                  pure (result, [], changed)
      traverse_ say wouldChange
      when changed postChange
      pure result
    nothingYet = Pending Nothing 0 [] 0 0 mempty [] mempty

-- | Whether this thread has a transaction of the graph in progress
inTransaction :: LogGraph -> IO Bool
inTransaction g = do
  me <- myThreadId
  maybe False ((== me) . fst) <$> readIORef g.current

-- | Refuse, as a transaction that may write would, while the graph can't be
-- written: for what comes before that transaction
checkCanWrite :: LogGraph -> IO ()
checkCanWrite g =
  withTransaction g Reading id \_ -> checkWritable schemaVersion g.database

-- | Run an action in a write transaction that is no operation
writing :: LogGraph -> IO a -> IO a
writing g action = mask \restore -> do
  beginWriting restore g
  finishWriting restore g action

-- | 'writing', but nothing happens if another program is writing, which this
-- doesn't wait for
writingIfFree :: LogGraph -> IO a -> IO (Maybe a)
writingIfFree g action = mask \restore ->
  bracket
    (query conn "PRAGMA busy_timeout" [])
    (traverse_ (traverse_ setTimeout) . headMay)
    (\_ -> setTimeout (SQLInteger 0) >> try (executeScript conn "BEGIN IMMEDIATE"))
    >>= \case
      Right () -> Just <$> finishWriting restore g action
      Left (e :: SQLError)
        | e.sqlError == Direct.ErrorBusy -> pure Nothing
        | otherwise -> throwIO e
  where
    conn = g.database
    setTimeout = \case
      SQLInteger ms -> executeScript conn ("PRAGMA busy_timeout = " <> tshow ms)
      _ -> pure ()

-- | The rest of a write transaction that is no operation, once it has begun
finishWriting :: (forall x. IO x -> IO x) -> LogGraph -> IO a -> IO a
finishWriting restore g action = do
  let rollBack =
        executeScript conn "ROLLBACK" `catch` \(_ :: SQLError) -> pure ()
  flip onException rollBack do
    result <- restore (checkWritable schemaVersion conn >> action)
    executeScript conn "COMMIT"
    pure result
  where
    conn = g.database

-- | Begin a transaction that may write, with exceptions masked, so that none
-- leaves it open. If the database stays locked, this fails after 5 seconds,
-- unless another program announced a long write, which it waits for.
beginWriting :: (forall a. IO a -> IO a) -> LogGraph -> IO ()
beginWriting restore g =
  try (executeScript g.database "BEGIN IMMEDIATE") >>= \case
    Right () -> pure ()
    Left (e :: SQLError)
      | e.sqlError == Direct.ErrorBusy -> do
          restore . withLongWriteLockFile g.directory $ \fd ->
            tryLock Shared fd >>= \case
              True -> unlock fd >> throwIO e
              False -> do
                g.onLongWait
                waitForLock Shared fd
                unlock fd
          beginWriting restore g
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

-- | Add an action to the transaction's operation. It is given its tag and its
-- time, with which the caller applies it to the tables.
record :: Transaction -> Action -> IO (Tag, Hlc)
record tx action = do
  when (tx.access == Reading) . throwIO . OtherError $
    "a change was made in a transaction that only reads; this is a bug in ge"
      <> " (change-in-reading-transaction: "
      <> tshow action
      <> ")"
  encoded <- either (throwIO . limitFailure) pure (encodeAction action)
  before <- readIORef tx.pending
  header <- maybe (startOperation tx) pure before.operation
  let size = before.size + fromIntegral (length encoded)
  when (size > maximumWrittenSize) . throwIO $ limitFailure (ChangeTooLarge size)
  when (before.size <= largeChangeSize && size > largeChangeSize) tx.graph.onLargeChange
  when (before.buffered + length encoded > tx.graph.rowSize) $ writeRow tx header
  modifyIORef' tx.pending \p ->
    p
      { operation = Just header {actionCount = header.actionCount + 1},
        size,
        buffer = encoded : p.buffer,
        buffered = p.buffered + length encoded,
        dataChanges = case action of
          SetData n _ _ -> insertSet n p.dataChanges
          _ -> p.dataChanges,
        actions = if isDryRun tx then action : p.actions else []
      }
  pure
    ( Tag header.device header.seqNumber (fromIntegral header.actionCount),
      header.hlc
    )

startOperation :: Transaction -> IO Header
startOperation tx = do
  device <- ownDevice conn
  seqNumber <- metaInteger conn "next_seq"
  clock <- Hlc <$> metaInteger conn "hlc_wall" <*> metaInteger conn "hlc_counter"
  now <- floor . (* 1000) <$> getPOSIXTime
  pure
    Header
      { device,
        seqNumber,
        hlc = nextHlc now clock,
        isImport = tx.access == Importing,
        actionCount = 0
      }
  where
    conn = connection tx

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
writeRow :: Transaction -> Header -> IO ()
writeRow tx header = do
  p <- readIORef tx.pending
  unless (null p.buffer) do
    -- the change is large
    whenM (isNothing <$> readIORef tx.longWrite) $ mask_ do
      fd <- openLongWriteLockFile tx.graph.directory
      -- (only waiting writers may hold it, for an instant)
      waitForLock Exclusive fd `onException` closeFd fd
      writeIORef tx.longWrite (Just fd)
    storeRow (connection tx) header (p.rows + 1) (concat (reverse p.buffer))
    writeIORef tx.pending p {buffer = [], buffered = 0, rows = p.rows + 1}

storeRow :: Connection -> Header -> Int64 -> ByteString -> IO ()
storeRow conn header n bytes =
  execute
    conn
    "INSERT INTO op_chunk (device, seq, n, bytes) VALUES (?, ?, ?, ?)"
    [SQLBlob header.device, SQLInteger header.seqNumber, SQLInteger n, SQLBlob bytes]

-- | Write the transaction's operation, if it has one; whether it has
finish :: Transaction -> IO Bool
finish tx = do
  p <- readIORef tx.pending
  for_ p.operation \header -> do
    let Hlc wall counter = header.hlc
        (before, after) = encodeAroundActions header
        size = p.size + fromIntegral (length before + length after)
        fits = size <= fromIntegral tx.graph.rowSize
    when (size > maximumWrittenSize) . throwIO $ limitFailure (ChangeTooLarge size)
    unless fits do
      writeRow tx header
      actionRows <- (.rows) <$> readIORef tx.pending
      storeRow conn header 0 before
      unless (null after) $ storeRow conn header (actionRows + 1) after
    execute
      conn
      "INSERT INTO op (device, seq, hlc_wall, hlc_counter, length, bytes)\
      \ VALUES (?, ?, ?, ?, ?, ?)"
      [ SQLBlob header.device,
        SQLInteger header.seqNumber,
        SQLInteger wall,
        SQLInteger counter,
        SQLInteger size,
        if fits
          then SQLBlob (before <> concat (reverse p.buffer) <> after)
          else SQLNull
      ]
    -- a change that readers would refuse must not get into the log
    verdict <-
      storedOperation conn header.device header.seqNumber
        >>= evaluate . maybe (NoIdentity "it isn't there") checkOperation
    when (verdict /= Valid header) . throwIO . OtherError $
      "ge encoded this change wrongly, so it wasn't saved; this is a bug"
        <> " (wrote-invalid-change: "
        <> tshow verdict
        <> ")"
    setMetaInteger conn "next_seq" (header.seqNumber + 1)
    setMetaInteger conn "hlc_wall" wall
    setMetaInteger conn "hlc_counter" counter
    advanceOwnVersion conn header.device header.seqNumber
  pure (isJust p.operation)
  where
    conn = connection tx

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

-- * Blobs that a transaction needs

-- | Whether the graph has the blob, intact. One that this program found
-- before is only looked for, not read again.
blobIsStored :: LogGraph -> ByteString -> IO Bool
blobIsStored g digest = do
  isKnown <- member digest <$> readIORef g.storedBlobs
  if isKnown
    then doesFileExist (blobPath g.directory digest)
    else do
      isStored <- isJust <$> readBlob g.directory digest
      when isStored $ modifyIORef' g.storedBlobs (insertSet digest)
      pure isStored

-- | Content that the transaction refers to and that isn't stored
pendingBlob :: Transaction -> ByteString -> IO (Maybe ByteString)
pendingBlob tx digest = lookup digest . (.blobs) <$> readIORef tx.pending

-- | Have the transaction refer to this content, given with its hash. Unless
-- it is stored, the transaction fails with 'BlobsNotStored' at its end.
keepPendingBlob :: Transaction -> ByteString -> ByteString -> IO ()
keepPendingBlob tx digest content = do
  isStored <- blobIsStored tx.graph digest
  unless isStored $
    modifyIORef' tx.pending \p -> p {blobs = insertMap digest content p.blobs}

-- | An outermost transaction set data whose blobs are not stored, and was
-- rolled back: it is to run again once they are stored. A blob is written
-- and flushed to stable storage before the transaction that refers to it
-- commits, and so that no transaction
-- holds the database while that is done, it is done between two runs of
-- the transaction ("DAL.Interpreters.SQLiteGraphEditing").
newtype BlobsNotStored = BlobsNotStored (Map ByteString ByteString)
  deriving stock (Show)

instance Exception BlobsNotStored where
  displayException (BlobsNotStored blobs) =
    "a transaction set data that is not stored, which must be stored"
      <> " before it runs again (blobs-not-stored: "
      <> show (length blobs)
      <> " blobs)"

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
-- synced graph, those that weren't announced keep their id and wait under it
-- for the sync engine to send them.
takeNewIdentity :: Connection -> ByteString -> IO ()
takeNewIdentity conn marker = do
  old <- ownDevice conn
  mode <- graphMode conn
  when (mode == Synced) do
    uploaded <- fromMaybe 0 <$> syncInteger conn "uploaded_seq"
    query
      conn
      "SELECT max(seq) FROM op WHERE device = ? AND seq > ?"
      [SQLBlob old, SQLInteger uploaded]
      >>= \case
        [[SQLInteger final]] -> recordDeviceSeq conn "waiting_ids" old final
        _ -> pure ()
    when (uploaded > 0) $ recordDeviceSeq conn "former_ids" old uploaded
  new :: ByteString <- getRandomBytes 16
  setMetaValue conn "device_id" (SQLBlob new)
  setMetaValue conn "copy_marker" (SQLBlob marker)
  setMetaInteger conn "next_seq" 1
  executeScript conn $
    "UPDATE sync_state SET value = 0 WHERE key IN ('uploaded_seq', 'cut_seq');"
      <> " DELETE FROM sync_state"
      <> " WHERE key IN ('uploaded_key', 'uploaded_etag')"

-- | Record a seq of a device in a value of the sync state that holds seqs by
-- device, as a JSON object with the devices in hex
recordDeviceSeq :: Connection -> Text -> ByteString -> Int64 -> IO ()
recordDeviceSeq conn key device seqNumber = do
  recorded :: Map Text Int64 <-
    query conn "SELECT value FROM sync_state WHERE key = ?" [SQLText key] >>= \case
      [[SQLText json]] -> eitherDecodeStrict (encodeUtf8 json) `onLeft` const damaged
      [[SQLNull]] -> pure mempty
      [] -> pure mempty
      _ -> damaged
  let hex = decodeUtf8 (convertToBase Base16 device :: ByteString)
      json = decodeUtf8 . toStrict . encode $ insertMap hex seqNumber recorded
  execute
    conn
    "INSERT OR REPLACE INTO sync_state (key, value) VALUES (?, ?)"
    [SQLText key, SQLText json]
  where
    damaged =
      throwIO . invalidDatabase $
        "its sync state " <> key <> " can't be read (damaged-sync-state)"

-- | The database of a graph of the design to build
-- (docs/storage-sync/local-database.md): creating and opening it, and
-- its transactions. It holds the graph's log, which is its set of changes, each
-- one operation, and the tables that are made from the log. The tables name a
-- change by the number that it has in this database, and the log by its id.
--
-- The CLI is a client: only the sync engine applies other devices' changes.
module DAL.Log.Database
  ( -- * The database
    LogGraph (..),
    createLogGraph,
    besidesUnfinishedGraph,
    openLogGraph,
    checkGraph,
    databaseFileIn,
    closeLogGraph,
    withLogGraph,
    schema,

    -- * Transactions
    Access (..),
    Transaction,
    withTransaction,
    inTransaction,
    checkCanWrite,
    checkNotMoved,
    writing,
    writingIfFree,
    connection,
    graphDirectory,
    isDryRun,
    isImporting,
    record,
    rememberingLabels,
    rememberedMode,
    nodesWithNewData,
    storedOperation,
    keepsNumbers,
    lostNumbers,

    -- * Blobs that a transaction needs
    storeBlobsFor,
    filesToImport,
    blobBatches,
    pendingBlob,
    keepPendingBlob,
    isStoredBlob,
    BlobsNotStored (..),

    -- * Large changes
    largeChangeWarning,

    -- * Tests
    largeChangeSize,
    longWriteLockFile,
    waitingEditLockFile,
  )
where

import Control.Concurrent (ThreadId, myThreadId, threadDelay)
import Control.Exception qualified as E
import Crypto.Random (getRandomBytes)
import DAL.Log.Blobs (blobPath, blobsDirectory, hashFile, storeBlobs, storeFiles, syncDirectory)
import DAL.Log.Items (itemCap)
import DAL.Log.Operation
import DAL.Log.Places (refuseUnfitPlace)
import DAL.SQLite.ChangeNotification (postChange)
import DAL.SQLite.Database
import DAL.SQLite.Operation (nextHlc)
import Data.ByteString.Lazy qualified as L
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Time (getTimeZone)
import Data.Time.Clock.POSIX (getPOSIXTime, posixSecondsToUTCTime)
import Database.SQLite3 (SQLError (..))
import Database.SQLite3 qualified as Direct
import Error.UserError
import Models.FileData
import Models.Label (LabelInfo)
import Models.NID
import MyPrelude hiding (index)
import System.Directory
  ( createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    listDirectory,
    makeAbsolute,
  )
import System.FilePath (dropTrailingPathSeparator, takeDirectory)
import System.Flock
import System.IO.Unsafe (unsafeInterleaveIO)
import System.Posix.Files (deviceID, fileID, fileSize, getFileStatus)
import System.Posix.IO
  ( OpenFileFlags (..),
    OpenMode (ReadOnly),
    defaultFileFlags,
    openFd,
  )
import System.Posix.Types (DeviceID, Fd, FileID)
import Utils.PrintedCommand (shellCommand, shellWord)

-- | A graph that is open
data LogGraph = LogGraph
  { -- | the graph's directory
    directory :: FilePath,
    database :: Connection,
    -- | which file that is, if it was there
    databaseFile :: Maybe (DeviceID, FileID),
    -- | which files SQLite has open, which nothing else may open: closing one
    -- drops SQLite's locks on it, as all that this process has
    openFiles :: [(DeviceID, FileID)],
    -- | what the changes that this writes say of the program
    program :: Text,
    -- | what to do when a write has to wait for another program's large
    -- change, which can take minutes: tell the user
    onLongWait :: IO (),
    -- | what to do when a write has waited for 5 seconds for others that aren't
    -- known to be large: tell the user
    onWait :: IO (),
    -- | how a write waits between two tries to begin, given the microseconds
    betweenTries :: Int -> IO (),
    -- | what to do after a transaction whose change is larger than
    -- 'largeChangeSize': tell the user
    onLargeChange :: IO (),
    -- | the most bytes in a row (only tests choose another than 'itemCap')
    rowSize :: Int,
    -- | the most bytes in a change (only tests choose another than
    -- 'maximumWrittenSize')
    changeLimit :: Int64,
    -- | in a dry run, what says what an action would change: transactions
    -- then change nothing, and print that instead
    dryRun :: Maybe (Transaction -> Action Tag -> IO Text),
    -- | held while a transaction is in progress
    lock :: MVar (),
    -- | the transaction in progress, and the thread that runs it, which may
    -- start transactions inside it
    current :: IORef (Maybe (ThreadId, Transaction)),
    -- | the blobs that this program has stored ('storeBlobsFor'), to which a
    -- transaction may refer
    storedBlobs :: IORef (Set ByteString)
  }

-- | The version of the schema ('schema'), @PRAGMA user_version@. Versions 1 to
-- 3 are those of prototypes.
schemaVersion :: Int64
schemaVersion = 4

-- | Version 4 of the schema, as docs/storage-sync/local-database.md has
-- it, without its comments (a test compares the two)
schema :: Text
schema =
  [rq|CREATE TABLE meta (key TEXT PRIMARY KEY, value ANY) STRICT, WITHOUT ROWID;
CREATE TABLE change (
  n INTEGER PRIMARY KEY AUTOINCREMENT,
  id BLOB UNIQUE,
  state INTEGER NOT NULL,
  not_sent INTEGER NOT NULL,
  previous INTEGER,
  device BLOB,
  hlc_wall INTEGER, hlc_counter INTEGER,
  length INTEGER,
  bytes BLOB
) STRICT;
CREATE INDEX change_open ON change (state) WHERE state IN (1, 2);
CREATE INDEX change_not_sent ON change (n) WHERE not_sent = 1;
CREATE TABLE change_part (
  change INTEGER NOT NULL,
  part INTEGER NOT NULL,
  bytes BLOB NOT NULL,
  PRIMARY KEY (change, part)) STRICT, WITHOUT ROWID;
CREATE TABLE edge (
  change INTEGER NOT NULL, idx INTEGER NOT NULL,
  s TEXT NOT NULL, l TEXT NOT NULL, o TEXT NOT NULL,
  PRIMARY KEY (change, idx)) STRICT, WITHOUT ROWID;
CREATE INDEX edge_slo ON edge (s, l, o);
CREATE INDEX edge_los ON edge (l, o, s);
CREATE INDEX edge_ols ON edge (o, l, s);
CREATE TABLE node (
  change INTEGER NOT NULL, idx INTEGER NOT NULL,
  n TEXT NOT NULL,
  PRIMARY KEY (change, idx)) STRICT, WITHOUT ROWID;
CREATE INDEX node_n ON node (n);
CREATE TABLE node_time (
  n TEXT PRIMARY KEY,
  created_wall INTEGER, created_counter INTEGER,
  modified_wall INTEGER, modified_counter INTEGER
) STRICT, WITHOUT ROWID;
CREATE TABLE tombstone (
  change INTEGER NOT NULL, idx INTEGER NOT NULL,
  PRIMARY KEY (change, idx)) STRICT, WITHOUT ROWID;
CREATE TABLE data (
  change INTEGER NOT NULL, idx INTEGER NOT NULL,
  n TEXT NOT NULL,
  hash BLOB,
  size INTEGER,
  inline BLOB,
  PRIMARY KEY (change, idx)) STRICT, WITHOUT ROWID;
CREATE INDEX data_n ON data (n, hash);
CREATE INDEX data_hash ON data (hash);
CREATE TABLE segment (
  n INTEGER PRIMARY KEY AUTOINCREMENT,
  device BLOB NOT NULL,
  first INTEGER NOT NULL, last INTEGER NOT NULL,
  tag BLOB NOT NULL,
  UNIQUE (device, last, first, tag)) STRICT;
CREATE TABLE segment_change (
  segment INTEGER NOT NULL, change INTEGER NOT NULL,
  PRIMARY KEY (segment, change)) STRICT, WITHOUT ROWID;
CREATE TABLE device (
  device BLOB PRIMARY KEY,
  name TEXT, program TEXT,
  count INTEGER NOT NULL,
  last_ids BLOB,
  read_to INTEGER NOT NULL,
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

-- | Create a local graph in this directory, which must not have one and can't be in
-- iCloud Drive. It has no nodes but the origin.
--
-- If this is interrupted, it leaves a database without tables, and the next
-- creation goes on with that. If several programs create a graph here at once,
-- the first to get the write lock does, and the others fail.
createLogGraph :: FilePath -> IO ()
createLogGraph dir = handle (throwIO . databaseFailure) do
  absolute <- dropTrailingPathSeparator <$> makeAbsolute dir
  refuseUnfitPlace absolute
  made <- takeWhileM (fmap not . doesDirectoryExist) (iterate takeDirectory absolute)
  createDirectoryIfMissing True dir
  graphId :: ByteString <- getRandomBytes 16
  deviceId :: ByteString <- getRandomBytes 16
  -- the file of the database is there first: without it, what an interruption
  -- leaves would not be told from a directory of something else
  bracket (openDatabase dir) closeDatabase \conn -> do
    createDirectoryIfMissing False (blobsDirectory dir)
    let checkUnfinished =
          unlessM (isUnfinished conn) . throwIO . OtherError $
            "there is a SQLite graph at " <> pack dir <> " already (graph-exists)"
    -- once before anything is written, and once under the lock
    checkUnfinished
    useWAL conn (100 :: Int)
    executeScript conn "BEGIN IMMEDIATE"
    checkUnfinished
    executeScript conn schema
    executeScript conn $ "PRAGMA user_version = " <> tshow schemaVersion
    for_
      [ ("graph_id", SQLBlob graphId),
        ("device_id", SQLBlob deviceId),
        ("mode", SQLText "local"),
        ("hlc_wall", SQLInteger 0),
        ("hlc_counter", SQLInteger 0),
        ("pin_all", SQLInteger 0)
      ]
      (uncurry (setMetaValue conn))
    executeScript conn "COMMIT"
  -- the names of what was made last as long as the changes to the graph
  traverse_ syncDirectory (dir : map takeDirectory made)
  where
    takeWhileM isWanted = \case
      x : xs -> isWanted x >>= bool (pure []) ((x :) <$> takeWhileM isWanted xs)
      [] -> pure []
    -- SQLite's busy timeout doesn't count for this, which fails at once while
    -- another program does the same, so this tries again for 5 seconds
    useWAL conn attempts =
      executeScript conn "PRAGMA journal_mode = WAL" `catch` \(e :: SQLError) ->
        if e.sqlError == Direct.ErrorBusy && attempts > 0
          then threadDelay 50000 >> useWAL conn (attempts - 1)
          else throwIO e

-- | What is in this directory besides what an interrupted 'createLogGraph'
-- leaves, unless a graph is there
besidesUnfinishedGraph :: FilePath -> IO (Maybe [FilePath])
besidesUnfinishedGraph dir =
  isSQLiteGraph dir >>= \case
    True -> do
      unfinished <-
        bracket (openDatabase dir) closeDatabase isUnfinished
          `catch` \(_ :: SQLError) -> pure False
      if unfinished
        then Just <$> (listDirectory dir >>= filterM (fmap not . isOfCreation) . sort)
        else pure Nothing
    False ->
      doesDirectoryExist dir >>= \case
        True -> Just <$> (listDirectory dir >>= filterM (fmap not . isFinderFile) . sort)
        False -> pure (Just [])
  where
    isOfCreation name
      | dir </> name == blobsDirectory dir = null <$> listDirectory (dir </> name)
      | name `elem` map (databaseFileName <>) ["", "-wal", "-shm", "-journal"] = pure True
      | otherwise = isFinderFile name
    -- which macOS adds to a directory that the user looks at
    isFinderFile name
      | name == ".DS_Store" = doesFileExist (dir </> name)
      | otherwise = pure False

-- | Open the graph in this directory, which has a database. This writes
-- nothing. The text is this program and its version, for the changes that it
-- writes. The action is run when a write has to wait for another program's
-- large change.
openLogGraph :: Text -> IO () -> FilePath -> IO LogGraph
openLogGraph program onLongWait directory = do
  -- before it is opened: if it is replaced in between, nothing can be written
  databaseFile <- databaseFileIn directory
  database <- openDatabase directory `catch` (throwIO . databaseFailure)
  flip onException (closeDatabase database) . handle (throwIO . databaseFailure) $ do
    checkGraph directory database
    checkNotRemoved database
    -- now that it was read, all of them are there
    openFiles <-
      catMaybes <$> for ["", "-wal", "-shm"] \suffix ->
        whichFile (directory </> databaseFileName <> suffix)
    lock <- newMVar ()
    current <- newIORef Nothing
    storedBlobs <- newIORef mempty
    pure
      LogGraph
        { rowSize = itemCap,
          changeLimit = maximumWrittenSize,
          dryRun = Nothing,
          onLargeChange = pure (),
          onWait = pure (),
          betweenTries = threadDelay,
          ..
        }

-- | Refuse the database of this directory if it has no graph that this program
-- can read
checkGraph :: FilePath -> Connection -> IO ()
checkGraph directory database = do
  whenM (isUnfinished database) do
    path <- makeAbsolute directory
    throwIO . OtherError $
      "there is no graph at "
        <> pack directory
        <> ": creating one there was interrupted, or is still going on"
        <> " (no-graph-directory); "
        <> shellCommand ("ge --new --sqlite " <> shellWord (pack path))
        <> " goes on with it"
  version <- query database "PRAGMA user_version" []
  when (version `elem` map (pure . pure . SQLInteger) [1 .. 3]) . throwIO . OtherError $
    "the graph at "
      <> pack directory
      <> " was made by a prototype of SQLite graphs, whose format is no"
      <> " longer used (prototype-database)"
  checkVersion schemaVersion database

-- | Which file is at the path of the database of the graph in this directory
databaseFileIn :: FilePath -> IO (Maybe (DeviceID, FileID))
databaseFileIn dir = whichFile (dir </> databaseFileName)

-- | Which file is at this path, whatever other paths and links lead to it
whichFile :: FilePath -> IO (Maybe (DeviceID, FileID))
whichFile path =
  try (getFileStatus path) >>= \case
    Right status -> pure (Just (deviceID status, fileID status))
    Left e
      | isDoesNotExistError e -> pure Nothing
      | otherwise -> throwIO e

-- | Refuse to commit if the graph's directory was moved away while it was open.
-- Blob files are stored by path, so in a directory that has taken its place they
-- would be lost to this graph.
checkNotMoved :: LogGraph -> IO ()
checkNotMoved g = do
  now <- databaseFileIn g.directory
  unless (now == g.databaseFile) . throwIO . OtherError $
    "the graph that was opened at "
      <> pack g.directory
      <> " was moved away from there, so nothing was saved; open it again where it is now"
      <> " (graph-moved)"

closeLogGraph :: LogGraph -> IO ()
closeLogGraph g = closeDatabase g.database

-- | Run an action with the graph in this directory open
withLogGraph :: Text -> IO () -> FilePath -> (LogGraph -> IO a) -> IO a
withLogGraph program onLongWait dir =
  bracket (openLogGraph program onLongWait dir) closeLogGraph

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
-- (docs/storage-sync/writing-and-applying-changes.md, "Writing a
-- change").
data Transaction = Transaction
  { graph :: LogGraph,
    access :: Access,
    pending :: IORef Pending,
    longWrite :: IORef (Maybe Fd)
  }

-- | The change that a transaction writes. Its row is in the database, without
-- an id, and has all but what is known only at the end.
data Change = Change
  { -- | what the tables name it by
    number :: Int64,
    -- | 'actionCount' says how many actions it has so far
    header :: Header,
    actionsHash :: ActionsHash
  }

-- | What a transaction has changed so far. A transaction inside it that fails
-- puts back what this was before it.
data Pending = Pending
  { -- | the change, once the first action needs its number
    change :: Maybe Change,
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
    actions :: [Action Tag],
    -- | the content that it refers to and that isn't stored ('BlobsNotStored')
    blobs :: Map ByteString ByteString,
    -- | what is known of the labels that were read since the last action
    -- ('rememberingLabels')
    labels :: Map NID LabelInfo,
    -- | 'rememberedMode'
    mode :: Maybe Mode
  }

connection :: Transaction -> Connection
connection tx = tx.graph.database

graphDirectory :: Transaction -> FilePath
graphDirectory tx = tx.graph.directory

isDryRun :: Transaction -> Bool
isDryRun tx = isJust tx.graph.dryRun

isImporting :: Transaction -> Bool
isImporting tx = tx.access == Importing

-- | The user is told of a change that takes more bytes: 64 MiB
largeChangeSize :: Int64
largeChangeSize = 64 * 1024 * 1024

largeChangeWarning :: Text
largeChangeWarning = "this change takes more than 64 MB to sync (large-change)"

-- | What is known of the labels, of which only those are read that weren't
-- since the last action of the transaction: most edges that a command meets
-- have few different labels
rememberingLabels ::
  Transaction ->
  Set NID ->
  (Set NID -> IO (Map NID LabelInfo)) ->
  IO (Map NID LabelInfo)
rememberingLabels tx ns readThem = do
  known <- (`Map.restrictKeys` ns) . (.labels) <$> readIORef tx.pending
  let new = ns `difference` Map.keysSet known
  if null new
    then pure known
    else do
      found <- readThem new
      modifyIORef' tx.pending \p -> p {labels = found <> p.labels}
      pure (known <> found)

-- | 'graphMode', read once in the transaction
rememberedMode :: Transaction -> IO Mode
rememberedMode tx =
  (.mode) <$> readIORef tx.pending >>= \case
    Just mode -> pure mode
    Nothing -> do
      mode <- graphMode (connection tx)
      modifyIORef' tx.pending \p -> p {mode = Just mode}
      pure mode

-- | The nodes whose data the transaction has set or deleted so far
nodesWithNewData :: Transaction -> IO (Set NID)
nodesWithNewData tx = (.dataChanges) <$> readIORef tx.pending

-- | Run an action in a transaction. The outermost one of a thread is what one
-- command does: when the action returns, its changes are committed as one
-- operation, or nothing if it changed nothing. One inside it is a part of it.
-- If an action fails, what it changed is undone. If SQLite has ended the whole
-- transaction by then, as it can when the disk is full, the outermost one fails
-- with that error, whoever catches it: anything written after it would be
-- committed at once, without its change in the log.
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
      (restore body <* executeScript conn "RELEASE scope")
        `E.catch` \(e :: SomeException) -> do
          executeScript conn "ROLLBACK TO scope; RELEASE scope"
            `catch` \(_ :: SQLError) -> E.throwIO (TransactionEnded e)
          writeIORef tx.pending before
          E.throwIO e
    outermost me body = E.handle endedBy do
      (result, wouldChange, isLarge) <- mask \restore -> do
        takeMVar g.lock
        flip finally (putMVar g.lock ()) do
          tx <- Transaction g access <$> newIORef nothingYet <*> newIORef Nothing
          flip finally (readIORef tx.longWrite >>= traverse_ closeLocked) do
            if access == Reading
              then executeScript conn "BEGIN"
              else beginWriting restore g
            flip onException (ignoringFailure "ROLLBACK") do
              (if access == Reading then checkVersion else checkWritable) schemaVersion conn
              -- (once it isn't refused: what sets this back comes next)
              writeIORef g.current (Just (me, tx))
              result <- restore (body tx) `finally` writeIORef g.current Nothing
              p <- readIORef tx.pending
              let isLarge = changeSize p > largeChangeSize
              case g.dryRun of
                Just describe -> do
                  wouldChange <- traverse (describe tx) (reverse p.actions)
                  executeScript conn "ROLLBACK"
                  pure (result, wouldChange, isLarge)
                Nothing -> do
                  unless (access == Reading) $ checkNotMoved g
                  unless (null p.blobs) $ throwIO (BlobsNotStored p.blobs)
                  changed <- finish tx
                  if changed
                    -- (an interrupt waits until others know of the change)
                    then committing (executeScript conn "COMMIT") >> postChange
                    else executeScript conn "ROLLBACK"
                  pure (result, [], isLarge)
      traverse_ say wouldChange
      when isLarge g.onLargeChange
      pure result
    nothingYet = Pending Nothing 0 [] 0 0 mempty [] mempty mempty Nothing
    endedBy (TransactionEnded e) = maybe (E.throwIO e) endedBy (E.fromException e)

-- | Why a transaction ended before its outermost action did
newtype TransactionEnded = TransactionEnded SomeException
  deriving stock (Show)

-- | Asynchronous, so that what handles the failures of a part leaves it alone
-- ('Error.Interrupt.isAsyncOrInterrupt')
instance Exception TransactionEnded where
  toException = E.asyncExceptionToException
  fromException = E.asyncExceptionFromException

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
  tryToBegin g.database >>= \case
    Nothing -> Just <$> finishWriting restore g action
    Just _ -> pure Nothing

-- | Begin a transaction that may write, with exceptions masked, unless another
-- program is writing, which this doesn't wait for: then it is SQLite's error
tryToBegin :: Connection -> IO (Maybe SQLError)
tryToBegin conn =
  bracket
    (query conn "PRAGMA busy_timeout" [])
    (traverse_ (traverse_ setTimeout) . headMay)
    (\_ -> setTimeout (SQLInteger 0) >> try (executeScript conn "BEGIN IMMEDIATE"))
    >>= \case
      Right () -> pure Nothing
      Left (e :: SQLError)
        | e.sqlError == Direct.ErrorBusy -> pure (Just e)
        | otherwise -> throwIO e
  where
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
    checkNotMoved g
    executeScript conn "COMMIT"
    pure result
  where
    conn = g.database

-- | Begin a transaction that may write, with exceptions masked, so that none
-- leaves it open. While this waits, it holds the lock that lets it write before
-- the engine stores more changes. If the database stays locked, this fails after
-- about 30 seconds, but it goes on for as long as another program announces a
-- long write. SQLite's own wait would take no interrupt, so this tries again and
-- again instead.
beginWriting :: (forall a. IO a -> IO a) -> LogGraph -> IO ()
beginWriting restore g =
  whenM (isJust <$> tryToBegin g.database) $
    withLockFile True (waitingEditLockFile g.directory) \waiting -> begin waiting Nothing 1
  where
    -- @told@ is whether the user was last told of a long write
    begin waiting told tries = do
      -- (each time, since who looks for it has the lock for an instant)
      traverse_ (ifPossible False . tryLock Shared) waiting
      tryToBegin g.database >>= traverse_ \busy -> do
        (told', tries') <-
          if tries `mod` triesOfRound /= 0
            then pure (told, tries)
            else do
              isLong <- isLongWriteAnnounced
              when (not isLong && tries >= 6 * triesOfRound) $ throwIO busy
              when (told /= Just isLong) . restore $
                if isLong then g.onLongWait else g.onWait
              pure (Just isLong, if isLong then 0 else tries)
        restore (g.betweenTries triesDelay)
        begin waiting told' (tries' + 1)
    -- (they take 5 seconds)
    triesOfRound = 500 :: Int
    -- microseconds
    triesDelay = 10000 :: Int
    isLongWriteAnnounced =
      withLockFile False (longWriteLockFile g.directory) $
        maybe (pure False) (ifPossible False . fmap not . tryLock Shared)

-- | The file that a program locks while it writes a large change, so that
-- waiting writers don't give up
longWriteLockFile :: FilePath -> FilePath
longWriteLockFile dir = dir </> "long-write.lock"

-- | The file that a program locks while it waits to write, so that the engine
-- lets it go first. SQLite's waiting writers have no queue: they sleep between
-- their tries, so one can miss each moment between two transactions.
waitingEditLockFile :: FilePath -> FilePath
waitingEditLockFile dir = dir </> "waiting-edit.lock"

-- | Open one of the files by which programs tell each other what they do, if
-- that is possible. The locks are only advice, so everything goes on without
-- them. Nobody waits for one, since a program that was stopped can hold it for
-- good.
openLockFile :: Bool -> FilePath -> IO (Maybe Fd)
openLockFile isMade file =
  -- (reading is enough for a lock)
  ifPossible Nothing . fmap Just $
    openFd file ReadOnly defaultFileFlags {creat = 0o644 <$ guard isMade, cloexec = True}

withLockFile :: Bool -> FilePath -> (Maybe Fd -> IO a) -> IO a
withLockFile isMade file = bracket (openLockFile isMade file) (traverse_ closeLocked)

ifPossible :: a -> IO a -> IO a
ifPossible otherwise' action = action `catch` \(_ :: IOException) -> pure otherwise'

-- | Add an action to the transaction's change. It becomes several if its list
-- of tags is too long for one. Each is given with its tag and its time, with
-- which the caller applies it to the tables.
record :: Transaction -> Action Tag -> IO [(Tag, Hlc, Action Tag)]
record tx whole = do
  when (tx.access == Reading) . throwIO . OtherError $
    "a change was made in a transaction that only reads; this is a bug in ge"
      <> " (change-in-reading-transaction: "
      <> tshow whole
      <> ")"
  change <- ownChange tx
  named <- for whole \tag -> (tag,) <$> logTag (connection tx) change.number tag
  traverse (recordOne tx) (divideAction snd named)

-- | Add an action that fits, whose tags are given as the tables and as the log
-- have them
recordOne :: Transaction -> Action (Tag, LogTag) -> IO (Tag, Hlc, Action Tag)
recordOne tx named = do
  (encoded, hashed) <- either (throwIO . limitFailure) pure (encodeAction (snd <$> named))
  change <- ownChange tx
  before <- readIORef tx.pending
  let action = fst <$> named
      header = change.header
      size = before.size + fromIntegral (length encoded)
  when (size > tx.graph.changeLimit) . throwIO $ limitFailure (ChangeTooLarge size)
  when (before.buffered + length encoded > tx.graph.rowSize) $ writeRow tx change.number
  modifyIORef' tx.pending \p ->
    p
      { change =
          Just
            change
              { header = header {actionCount = header.actionCount + 1},
                actionsHash = hashAction change.actionsHash hashed
              },
        size,
        buffer = encoded : p.buffer,
        buffered = p.buffered + length encoded,
        dataChanges = case action of
          SetData n _ _ -> insertSet n p.dataChanges
          _ -> p.dataChanges,
        actions = if isDryRun tx then action : p.actions else [],
        labels = mempty
      }
  pure (Tag change.number (fromIntegral header.actionCount), header.hlc, action)

-- | The transaction's change, which it gets now if it has none
ownChange :: Transaction -> IO Change
ownChange tx = readIORef tx.pending >>= maybe (startChange tx) pure . (.change)

-- | Give the transaction a change, whose row says that it is applied: what it
-- kills of its own needs no tombstone
startChange :: Transaction -> IO Change
startChange tx = do
  device <- ownDevice conn
  previousNumber <- optionalMetaInteger conn "previous"
  previous <- traverse (idOfChange conn) previousNumber
  random <- getRandomBytes 8
  clock <- Hlc <$> metaInteger conn "hlc_wall" <*> metaInteger conn "hlc_counter"
  -- (the write lock is held, so no other program's change comes in between)
  time <- getPOSIXTime
  let now = floor (time * 1000)
  zone <- timeZoneMinutes <$> getTimeZone (posixSecondsToUTCTime time)
  hlc@(Hlc wall counter) <- maybe (throwIO clockAtItsEnd) pure (nextHlc now clock)
  let program = tx.graph.program
      header = Header {isImport = tx.access == Importing, actionCount = 0, ..}
  number <-
    query
      conn
      "INSERT INTO change (state, not_sent, previous, device, hlc_wall, hlc_counter)\
      \ VALUES (3, 1, ?, ?, ?, ?) RETURNING n"
      [ maybe SQLNull SQLInteger previousNumber,
        SQLBlob device,
        SQLInteger wall,
        SQLInteger counter
      ]
      >>= \case
        [[SQLInteger n]] -> pure n
        other -> throwIO . invalidDatabase $ "a new change has the number " <> intercalate ", " (map shownValue (concat other))
  let change = Change {number, header, actionsHash = noActionsHash}
  modifyIORef' tx.pending \p -> p {change = Just change}
  pure change
  where
    conn = connection tx
    clockAtItsEnd =
      OtherError
        "this graph's clock is at the latest time that it can hold, so no change can be written\
        \ after it. Its database is probably damaged (clock-at-its-end)"

-- | What a tag of the tables is in the log, for the change with this number
logTag :: Connection -> Int64 -> Tag -> IO LogTag
logTag conn own (Tag number index)
  | number == own = pure (OwnTag index)
  | otherwise = (`TagOf` index) <$> idOfChange conn number

idOfChange :: Connection -> Int64 -> IO ByteString
idOfChange conn number =
  query conn "SELECT id FROM change WHERE n = ?" [SQLInteger number] >>= \case
    [[SQLBlob name]] -> pure name
    _ -> throwIO . invalidDatabase $ "its change " <> tshow number <> " has no id"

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
writeRow :: Transaction -> Int64 -> IO ()
writeRow tx number = do
  p <- readIORef tx.pending
  unless (null p.buffer) do
    -- the change is large
    whenM (isNothing <$> readIORef tx.longWrite) . mask_ $
      openLockFile True (longWriteLockFile tx.graph.directory)
        >>= writeIORef tx.longWrite
    -- (each time, since who looks for it has the lock for an instant)
    readIORef tx.longWrite >>= traverse_ (ifPossible False . tryLock Exclusive)
    storeRow (connection tx) number (p.rows + 1) (concat (reverse p.buffer))
    writeIORef tx.pending p {buffer = [], buffered = 0, rows = p.rows + 1}

storeRow :: Connection -> Int64 -> Int64 -> ByteString -> IO ()
storeRow conn number part bytes =
  execute
    conn
    "INSERT INTO change_part (change, part, bytes) VALUES (?, ?, ?)"
    [SQLInteger number, SQLInteger part, SQLBlob bytes]

-- | The bytes that the change takes with the actions so far
changeSize :: Pending -> Int64
changeSize p = p.size + maybe 0 (around . (.header)) p.change
  where
    around header =
      let (before, after) = encodeAroundActions header
       in fromIntegral (length before + length after)

-- | Complete the transaction's change, if it has an action; whether it has
finish :: Transaction -> IO Bool
finish tx = do
  p <- readIORef tx.pending
  let written = do
        change <- p.change
        change <$ guard (change.header.actionCount > 0)
  for_ written \Change {number, header, actionsHash} -> do
    let Hlc wall counter = header.hlc
        (before, after) = encodeAroundActions header
        name = changeId header actionsHash
        size = changeSize p
        fits = size <= fromIntegral tx.graph.rowSize
    when (size > tx.graph.changeLimit) . throwIO $ limitFailure (ChangeTooLarge size)
    unless fits do
      writeRow tx number
      actionRows <- (.rows) <$> readIORef tx.pending
      storeRow conn number 0 before
      storeRow conn number (actionRows + 1) after
    execute
      conn
      "UPDATE change SET id = ?, length = ?, bytes = ? WHERE n = ?"
      [ SQLBlob name,
        SQLInteger size,
        if fits
          then SQLBlob (before <> concat (reverse p.buffer) <> after)
          else SQLNull,
        SQLInteger number
      ]
    -- a change that readers would refuse, or name otherwise, must not get into
    -- the log
    verdict <-
      storedOperation conn number
        >>= evaluate . maybe (NoId "it isn't there") checkOperation
    when (verdict /= Valid name header) . throwIO . OtherError $
      "ge encoded this change wrongly, so it wasn't saved; this is a bug"
        <> " (wrote-invalid-change: "
        <> tshow verdict
        <> ")"
    setMetaInteger conn "previous" number
    setMetaInteger conn "hlc_wall" wall
    setMetaInteger conn "hlc_counter" counter
  pure (isJust written)
  where
    conn = connection tx

-- | Whether the numbers of changes are never given twice, so that one that is gone shows.
-- The definition in older graphs doesn't say so, and nothing can be compared there. Once
-- no such graph is left, this can go, and with it what 'DAL.Log.Check' leaves out.
keepsNumbers :: Connection -> IO Bool
keepsNumbers conn =
  (not . null) <$> query conn "SELECT 1 FROM sqlite_schema WHERE type = 'table' AND name = 'change' AND sql LIKE '%AUTOINCREMENT%'" []

-- | By how much the changes in the log (the second argument is their table, and
-- can say by which index to count them) differ from the numbers that were given
-- to changes, without those that a rebuild has given up, if they do
lostNumbers :: Connection -> Text -> IO (Maybe Int64)
lostNumbers conn changes =
  query
    conn
    -- the count by itself, since SQLite then counts whole pages
    ( "SELECT gone FROM (SELECT max(coalesce((SELECT max(CAST(seq AS INTEGER)) FROM sqlite_sequence WHERE name = 'change'), 0),\
      \ coalesce((SELECT max(n) FROM change), 0)) - (SELECT count(*) FROM "
        <> changes
        <> ") - coalesce((SELECT value FROM meta WHERE key = 'given_up'), 0) AS gone) WHERE gone <> 0"
    )
    []
    <&> \rows -> headMay [gone | [SQLInteger gone] <- rows]

-- | The bytes of the change with this number, unless it is only named here. A
-- large one is read as it is needed, which must be before the transaction ends.
storedOperation :: Connection -> Int64 -> IO (Maybe LByteString)
storedOperation conn number =
  query conn "SELECT length, bytes FROM change WHERE n = ?" [SQLInteger number] >>= \case
    [] -> pure Nothing
    [[SQLNull, SQLNull]] -> pure Nothing
    [[SQLInteger size, SQLBlob bytes]]
      | fromIntegral (length bytes) == size -> pure (Just (L.fromStrict bytes))
    [[SQLInteger size, SQLNull]] ->
      query
        conn
        "SELECT part, length(bytes) FROM change_part WHERE change = ? ORDER BY part"
        [SQLInteger number]
        >>= \rows -> do
          parts <- for rows \case
            [SQLInteger part, SQLInteger partSize] -> pure (part, partSize)
            _ -> damaged
          when (sum (map snd parts) /= size) damaged
          Just . L.fromChunks <$> readParts (map fst parts)
    _ -> damaged
  where
    readParts = \case
      [] -> pure []
      part : later -> unsafeInterleaveIO do
        chunk <-
          query
            conn
            "SELECT bytes FROM change_part WHERE change = ? AND part = ?"
            [SQLInteger number, SQLInteger part]
            >>= \case
              [[SQLBlob bytes]] -> pure bytes
              _ -> damaged
        (chunk :) <$> readParts later
    damaged :: IO a
    damaged =
      throwIO . invalidDatabase $ "its change " <> tshow number <> " is incomplete"

-- * Blobs that a transaction needs

-- | Store contents of more than 1 KiB for transactions to refer to
-- ('keepPendingBlob'). Not in a transaction, which would hold up other writers.
storeBlobsFor :: LogGraph -> [ByteString] -> IO ()
storeBlobsFor g contents =
  for_ (blobBatches length contents) \batch -> do
    stored <- storeBlobs g.directory (map L.fromStrict batch)
    noteStored g [digest | Content digest _ _ <- stored]

noteStored :: LogGraph -> [ByteString] -> IO ()
noteStored g digests = modifyIORef' g.storedBlobs (setFromList digests <>)

-- | What each of the files holds, for transactions of the graph to set, or why
-- it can't be read. Blobs are stored, as by 'storeBlobsFor', but not in a dry
-- run.
filesToImport :: LogGraph -> [FilePath] -> IO [Either IOException (Either ByteString FileData)]
filesToImport g files
  | isJust g.dryRun = traverse hashFile files
  | otherwise = do
      sized <- for files \file ->
        (file,) . either (\(_ :: IOException) -> 0) (fromIntegral . fileSize)
          <$> try (getFileStatus file)
      concat <$> for (blobBatches snd sized) \batch -> do
        contents <- storeFiles g.directory (map fst batch)
        noteStored g [stored.digest | Right (Right stored) <- contents]
        pure contents

-- | What is stored at once: up to 256 contents and 64 MiB, or one that is larger
blobBatches :: (a -> Int) -> [a] -> [[a]]
blobBatches sizeOf = \case
  [] -> []
  content : others ->
    let sizes = drop 1 (List.scanl (+) (sizeOf content) (map sizeOf others))
        fitting = length (takeWhile (<= 64 * 1024 * 1024) (take 255 sizes))
        (batch, later) = splitAt fitting others
     in (content : batch) : blobBatches sizeOf later

-- | Content that the transaction refers to and that isn't stored
pendingBlob :: Transaction -> ByteString -> IO (Maybe ByteString)
pendingBlob tx digest = lookup digest . (.blobs) <$> readIORef tx.pending

-- | Have the transaction refer to this content, given with its hash. Unless
-- this program has stored it, the transaction fails with 'BlobsNotStored' at
-- its end. A file that is there from before isn't enough: whether it is intact
-- takes reading it, which 'storeBlobsFor' does outside of the transaction.
keepPendingBlob :: Transaction -> ByteString -> ByteString -> IO ()
keepPendingBlob tx digest content = do
  isStored <- isStoredBlob tx digest
  unless isStored $
    modifyIORef' tx.pending \p -> p {blobs = insertMap digest content p.blobs}

-- | Whether this program has stored the blob, and it is still there
isStoredBlob :: Transaction -> ByteString -> IO Bool
isStoredBlob tx digest =
  (member digest <$> readIORef tx.graph.storedBlobs)
    <&&> doesFileExist (blobPath tx.graph.directory digest)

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

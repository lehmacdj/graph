-- | What "DAL.Log.Database" builds on: statements, the values that every
-- database of a graph has, and what the errors of SQLite are to the user.
module DAL.SQLite.Database
  ( -- * The database
    databaseFileName,
    isSQLiteGraph,
    refuseMissingDatabase,
    openDatabase,
    openDatabaseReadOnly,
    openConnection,
    connectionSettings,
    closeDatabase,
    isUnfinished,
    ownDevice,
    checkVersion,
    checkWritable,

    -- * The database's state
    Mode (..),
    graphMode,
    graphMaintenance,
    inMaintenance,
    readOfHistory,
    stillReading,
    checkNotRemoved,
    metaInteger,
    optionalMetaInteger,
    setMetaValue,
    setMetaInteger,

    -- * Tags and clocks
    Tag (..),
    tagValues,
    tagFromValues,
    Hlc (..),

    -- * Statements
    Connection (..),
    SQLData (..),
    query,
    execute,
    executeScript,
    inTransactionBody,
    undoPart,

    -- * Errors
    SQLError,
    databaseFailure,
    databaseCode,
    shownValue,
    invalidDatabase,
    catchingDatabaseErrors,
  )
where

import Control.Exception qualified as E
import DAL.SQLite.Operation (Hlc (..), Tag (..))
import Database.SQLite3
  ( SQLData (..),
    SQLError (..),
    StepResult (..),
  )
import Database.SQLite3 qualified as Direct
import Database.SQLite3.Bindings.Types (CError (..), encodeError)
import Database.SQLite3.Direct (getAutoCommit)
import Error.Interrupt (fromExceptionVia, isAsyncOrInterrupt)
import Error.UserError
import GHC.IO.Exception (IOException (ioe_filename))
import Models.NID
import MyPrelude
import System.Directory (doesPathExist, listDirectory)
import System.Posix.Files (getFileStatus, isRegularFile)

-- | The name of the database in the directory of a SQLite graph
databaseFileName :: FilePath
databaseFileName = "graph.sqlite3"

-- | Whether the directory is a SQLite graph: it has a database, though maybe an
-- unfinished one ('isUnfinished'). Any other directory is a graph of node files.
-- This fails if there is no permission to look, since the graph would seem to be
-- a damaged one of node files.
isSQLiteGraph :: FilePath -> IO Bool
isSQLiteGraph dir =
  (isRegularFile <$> getFileStatus (dir </> databaseFileName)) `catch` \e ->
    if isPermissionError e then throwIO e {ioe_filename = Just dir} else pure False

-- | Refuse a directory that is a SQLite graph whose database is gone, and no
-- graph of node files: it has what only a SQLite graph has beside its database.
-- An empty @blobs@ doesn't count, since an interrupted creation can leave one
-- without a database. GraphKit decides and says the same
-- (GraphLogStore/LogStore.swift, GraphStore/GraphStoreError.swift).
refuseMissingDatabase :: FilePath -> IO ()
refuseMissingDatabase dir = do
  let blobs = dir </> "blobs"
      hasBlob folder = any (isBlobIn folder) <$> namesIn (blobs </> folder)
      isOfGraph =
        anyM (doesPathExist . (dir </>)) own
          <||> (namesIn blobs >>= anyM hasBlob . filter ((== 2) . length))
  -- The database is looked for after that, since another program can be creating
  -- the graph, and node files last, since listing many takes long.
  whenM (isOfGraph <&&> (not <$> isSQLiteGraph dir) <&&> (not . any isOfNode <$> namesIn dir))
    $ throwIO . OtherError
    $ "the graph at "
      <> pack dir
      <> " can't be opened: its database, "
      <> pack databaseFileName
      <> ", is missing (database-missing). Nothing was written. Put the whole"
      <> " directory back from a backup, not only that file. Or, if the graph is"
      <> " synced, join it again in a new directory. Keep this one until all is there"
      <> " again, since it can hold files that are nowhere else"
  where
    namesIn folder = listDirectory folder `catch` \(_ :: IOException) -> pure []
    own =
      map (databaseFileName <>) ["-wal", "-shm", "-journal"]
        <> ["sync.lock", "long-write.lock", "waiting-edit.lock"]
    isBlobIn folder name =
      length name == 64 && folder `isPrefixOf` name && all (`elem` ("0123456789abcdef" :: String)) name
    isOfNode name =
      let (stem, extension) = break (== '.') name
       in extension `elem` [".json", ".data"] && isJust (readMay ('@' : stem) :: Maybe NID)

-- | A connection to the database of the graph in this directory, with the
-- 'connectionSettings'
openDatabase :: FilePath -> IO Connection
openDatabase dir = do
  conn <- openConnection (dir </> databaseFileName)
  executeScript conn connectionSettings `onException` closeDatabase conn
  pure conn

-- | What every connection that can write sets: every commit is on stable
-- storage before the command returns (only plain fsync would not get it there
-- on Apple platforms), and so are checkpoints; the WAL shrinks again after a
-- long transaction
connectionSettings :: Text
connectionSettings =
  "PRAGMA busy_timeout = 5000; PRAGMA foreign_keys = OFF;"
    -- before synchronous, which reads the database, and so finishes what a
    -- program left that was cut short
    <> " PRAGMA fullfsync = 1; PRAGMA checkpoint_fullfsync = 1;"
    <> " PRAGMA synchronous = FULL;"
    <> " PRAGMA journal_size_limit = 67108864"

-- | A connection that can't change the database, not even by a checkpoint when
-- it is closed
openDatabaseReadOnly :: FilePath -> IO Connection
openDatabaseReadOnly dir = do
  conn <-
    connectionTo
      =<< Direct.open2
        (pack (dir </> databaseFileName))
        [Direct.SQLOpenReadOnly, Direct.SQLOpenFullMutex]
        Direct.SQLVFSDefault
  flip onException (closeDatabase conn) $ executeScript conn "PRAGMA busy_timeout = 5000"
  pure conn

-- | A connection to the database in this file, with none of the settings of
-- 'openDatabase'
openConnection :: FilePath -> IO Connection
openConnection = connectionTo <=< Direct.open . pack

connectionTo :: Direct.Database -> IO Connection
connectionTo database = Connection database <$> newIORef mempty <*> newIORef Nowhere

closeDatabase :: Connection -> IO ()
closeDatabase conn = do
  atomicModifyIORef' conn.statements (mempty,) >>= traverse_ Direct.finalize
  Direct.close conn.database

-- | Whether the database is one whose creation was interrupted, or is still
-- going on, which counts as no graph
isUnfinished :: Connection -> IO Bool
isUnfinished conn =
  not . null
    <$> query
      conn
      "SELECT 1 FROM pragma_user_version WHERE user_version = 0\
      \ AND NOT EXISTS (SELECT 1 FROM sqlite_schema)"
      []

-- | A connection to a database
data Connection = Connection
  { database :: Direct.Database,
    -- | the statements that were run and are free to run again, by their text:
    -- preparing one takes longer than most of them run. They are kept until the
    -- connection is closed, so a text must not have values in it, which are
    -- parameters.
    statements :: IORef (Map Text Direct.Statement),
    place :: IORef Place
  }

-- | Where a statement runs
data Place
  = -- | in no 'inTransactionBody'
    Nowhere
  | -- | in one, with the last error of a statement in it
    InBody (Maybe SQLError)
  | -- | in one of which a part that failed couldn't be undone
    HalfUndone SQLError

-- | Run the body of a transaction that has begun. SQLite can end the whole
-- transaction by itself, when the disk is full, say. What ran after that would
-- be committed at once, without the rest, so no later statement runs, and the
-- body fails with SQLite's error, whoever catches it. What stops the body from
-- outside goes on as it is.
inTransactionBody :: Connection -> IO a -> IO a
inTransactionBody conn body =
  bracket_ (writeIORef conn.place (InBody Nothing)) (writeIORef conn.place Nowhere) do
    result <- E.try body
    whyEnded conn >>= \case
      Just e | not (either isStop (const False) result) -> throwIO e
      _ -> either (E.throwIO @SomeException) pure result
  where
    isStop e = isAsyncOrInterrupt e && isNothing (E.fromException @TransactionEnded e)

-- | Undo a part of the body of a transaction, with these statements. If one
-- fails, the whole body does.
undoPart :: Connection -> Text -> IO ()
undoPart conn sql =
  whenM (isNothing <$> whyEnded conn) $
    executeScript conn sql `catch` \(e :: SQLError) ->
      writeIORef conn.place (HalfUndone e)

-- | Why no more statements may run in the body of a transaction, if so
whyEnded :: Connection -> IO (Maybe SQLError)
whyEnded conn =
  readIORef conn.place >>= \case
    Nowhere -> pure Nothing
    HalfUndone e -> pure (Just e)
    InBody known -> do
      hasEnded <- getAutoCommit conn.database
      pure $ guard hasEnded $> fromMaybe unknown known
  where
    unknown = Direct.SQLError Direct.ErrorAbort "abort due to ROLLBACK" "the body of a transaction"

-- | Why the transaction of an 'inTransactionBody' has ended
newtype TransactionEnded = TransactionEnded SQLError
  deriving stock (Show)

-- | Asynchronous, so that what handles the failures of a part leaves it alone
-- ('Error.Interrupt.isAsyncOrInterrupt')
instance Exception TransactionEnded where
  toException = E.asyncExceptionToException
  fromException = E.asyncExceptionFromException

-- | Run a statement where it may run
inPlace :: Connection -> IO a -> IO a
inPlace conn statement = do
  whyEnded conn >>= traverse_ (E.throwIO . TransactionEnded)
  statement `catch` \(e :: SQLError) -> do
    modifyIORef' conn.place \case
      InBody _ -> InBody (Just e)
      place -> place
    throwIO e

-- | Run a statement with these parameters; its rows
query :: Connection -> Text -> [SQLData] -> IO [[SQLData]]
query conn sql parameters =
  inPlace conn . mask $ \restore -> do
    statement <-
      atomicModifyIORef' conn.statements (\free -> (deleteMap sql free, lookup sql free))
        >>= maybe (Direct.prepare conn.database sql) pure
    result <-
      -- (the reset ends its read of the database)
      (restore (run statement) <* Direct.reset statement <* Direct.clearBindings statement)
        `onException` Direct.finalize statement
    -- another one is there if this was run by two threads at once
    atomicModifyIORef' conn.statements (\free -> (insertMap sql statement free, lookup sql free))
      >>= traverse_ Direct.finalize
    pure result
  where
    run statement = do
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
executeScript conn = inPlace conn . Direct.exec conn.database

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

-- | Whether a sync engine syncs the graph
-- (docs/storage-sync/local-database.md)
data Mode = Local | Synced
  deriving stock (Eq, Show, Generic)

graphMode :: Connection -> IO Mode
graphMode conn =
  metaValue conn "mode" >>= \case
    SQLText "local" -> pure Local
    SQLText "synced" -> pure Synced
    other -> throwIO . invalidDatabase $ "its mode is " <> shownValue other

-- | The maintenance in progress (@meta.maintenance@), if any: the sync
-- engine rebuilds the database, migrates it or gives it a new identity, or the
-- app removes the graph from this device. There is no row when there is none.
graphMaintenance :: Connection -> IO (Maybe Text)
graphMaintenance conn =
  optionalMetaValue conn "maintenance" >>= traverse \case
    SQLText what -> pure what
    other -> throwIO . invalidDatabase $ "its maintenance is " <> shownValue other

-- | Refuse to open a graph that the app removes from this device, also to read
-- it
checkNotRemoved :: Connection -> IO ()
checkNotRemoved conn =
  graphMaintenance conn >>= \case
    Just "removing" -> throwIO (inMaintenance "removing" Nothing)
    _ -> pure ()

-- | Refuse to write while the sync engine maintains the database
checkNoMaintenance :: Connection -> IO ()
checkNoMaintenance conn =
  graphMaintenance conn >>= traverse_ \what ->
    readOfHistory conn what >>= throwIO . inMaintenance what

-- | How many percent of the segments in the bucket a new device has read, once
-- it has listed them. The app and @ge sync status@ count the same
-- (GraphLogStore/EnteringABucket.swift).
readOfHistory :: Connection -> Text -> IO (Maybe Int64)
readOfHistory conn what
  | what /= "joining" = pure Nothing
  | otherwise =
      query
        conn
        "SELECT 100 * done / max(value, done) FROM sync_state, (SELECT count(*) AS done FROM segment)\
        \ WHERE key = 'joining_total' AND typeof(value) = 'integer' AND max(value, done) > 0"
        []
        <&> \rows -> headMay [percent | [SQLInteger percent] <- rows]

-- | That a device still reads the history, given 'readOfHistory'
stillReading :: Maybe Int64 -> Text
stillReading percent =
  "this device is still reading the graph's history"
    <> maybe "" (\p -> " (" <> tshow p <> "% read)") percent

-- | What every transaction that may write checks first, after @BEGIN
-- IMMEDIATE@: that the schema is not newer, that the mode is one this
-- program knows, and that the sync engine doesn't maintain the database,
-- since another process may have changed any of them since it was opened
checkWritable :: Int64 -> Connection -> IO ()
checkWritable known conn = do
  checkVersion known conn
  _ <- graphMode conn
  checkNoMaintenance conn

-- | Why a write is refused while the database is maintained in this way, given
-- 'readOfHistory'
inMaintenance :: Text -> Maybe Int64 -> UserError
inMaintenance maintenance percent = case maintenance of
  "joining" ->
    OtherError $
      stillReading percent
        <> ", and can change it when that is done (graph-in-maintenance: joining)"
  "rebuilding" ->
    OtherError $
      "the graph is being rebuilt; try again shortly"
        <> " (graph-in-maintenance: rebuilding)"
  "removing" ->
    OtherError $
      "the graph is being removed from this device. The app that does this finishes it, or takes it"
        <> " back, when it starts next (graph-in-maintenance: removing)"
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

metaValue :: Connection -> Text -> IO SQLData
metaValue conn key =
  optionalMetaValue conn key
    >>= maybe (throwIO . invalidDatabase $ "it has no " <> key) pure

optionalMetaValue :: Connection -> Text -> IO (Maybe SQLData)
optionalMetaValue conn key =
  headMay . concat <$> query conn "SELECT value FROM meta WHERE key = ?" [SQLText key]

metaInteger :: Connection -> Text -> IO Int64
metaInteger conn key = metaValue conn key >>= integerOf key

optionalMetaInteger :: Connection -> Text -> IO (Maybe Int64)
optionalMetaInteger conn key = optionalMetaValue conn key >>= traverse (integerOf key)

integerOf :: Text -> SQLData -> IO Int64
integerOf key = \case
  SQLInteger i -> pure i
  _ -> throwIO . invalidDatabase $ "its " <> key <> " is not an integer"

-- | Set a value of @meta@, also one that isn't there
setMetaValue :: Connection -> Text -> SQLData -> IO ()
setMetaValue conn key value =
  execute conn "INSERT OR REPLACE INTO meta (key, value) VALUES (?, ?)" [SQLText key, value]

setMetaInteger :: Connection -> Text -> Int64 -> IO ()
setMetaInteger conn key = setMetaValue conn key . SQLInteger

-- | A tag as a row of the database holds it
tagValues :: Tag -> [SQLData]
tagValues (Tag change position) = [SQLInteger change, SQLInteger position]

tagFromValues :: [SQLData] -> IO Tag
tagFromValues = \case
  [SQLInteger change, SQLInteger position] -> pure (Tag change position)
  other -> throwIO . invalidDatabase $ "it has an invalid tag " <> unwords (map shownValue other)

-- | What a failure of SQLite is to the user: what it means and what to do, with
-- SQLite's own code and message. The statement is left out. GraphKit says the
-- same (GraphStore/GraphStoreError.swift).
databaseFailure :: SQLError -> UserError
databaseFailure e = OtherError $ meaning <> " (" <> databaseCode e <> ": " <> e.sqlErrorDetails <> ")"
  where
    meaning = case e.sqlError of
      Direct.ErrorBusy ->
        "the graph's database was in use by another program for too long; try again"
      Direct.ErrorLocked -> "the graph's database was in use; try again"
      Direct.ErrorReadOnly ->
        "the graph's database can't be written: its disk, its directory or its file can only be read"
      Direct.ErrorPermission ->
        "there is no permission to use the graph's database"
      Direct.ErrorCan'tOpen ->
        "the graph's database could not be opened: its disk may be gone, or its"
          <> " directory or file may not be read and written"
      Direct.ErrorIO ->
        "reading or writing the graph's database failed, as it does when the disk"
          <> " is full, failing or gone"
      Direct.ErrorCorrupt -> damaged
      -- No program stores a value that SQLite finds too long to read.
      Direct.ErrorTooBig -> damaged
      Direct.ErrorNotADatabase ->
        "the graph's "
          <> pack databaseFileName
          <> " is not a database; keep it. "
          <> adviceOnDamage
      Direct.ErrorFull ->
        "the disk with the graph's database is full, so this wasn't saved; free"
          <> " some space and try again"
      _ -> "the graph's database failed"
    damaged = "the graph's database is damaged; keep it. " <> adviceOnDamage
    adviceOnDamage =
      "ge <dir> -e fsck says what helps, such as ge sync rebuild <dir>, which keeps what was"
        <> " edited since the last backup"

-- | SQLite's code of the error, for parentheses
databaseCode :: SQLError -> Text
databaseCode e =
  (if e.sqlError == Direct.ErrorFull then "disk-full, " else "") <> "sqlite-error " <> tshow code
  where
    CError code = encodeError e.sqlError

-- | A database that holds what no graph does
invalidDatabase :: Text -> UserError
invalidDatabase what =
  OtherError $
    "the graph's database can't be used: "
      <> what
      <> " (invalid-database)"

-- | A value of the database in an error
shownValue :: SQLData -> Text
shownValue = \case
  SQLInteger i -> tshow i
  SQLFloat x -> tshow x
  SQLText t -> tshow t
  SQLBlob bytes -> tshow (length bytes) <> " bytes"
  SQLNull -> "nothing"

-- | Run an action on the database, making a user error of a failure of
-- SQLite, and passing on the user errors that it throws itself.
catchingDatabaseErrors :: (Members [IOE, Error UserError] es) => IO a -> Eff es a
catchingDatabaseErrors action =
  fromExceptionVia @UserError id (action `catch` (throwIO . databaseFailure))

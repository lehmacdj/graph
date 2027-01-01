-- | Asking the sync engine for blobs that are not on this device
-- (docs/storage-sync/blobs.md, "Wants and pins"). A want is a row of
-- @blob_want@. This only waits for what tells it of a change, the
-- notification or the engine's lock, and doesn't look again by itself.
module DAL.Log.Wants
  ( fetchBlob,
    wantIfFree,
    engineRuns,

    -- * Tests
    asEngine,
    spec_wants,
  )
where

import Control.Concurrent (threadDelay)
import DAL.Log.Blobs
import DAL.Log.Database
import DAL.Log.Operation (contentHash)
import DAL.SQLite.ChangeNotification
import DAL.SQLite.Database
import Data.ByteString.Lazy qualified as L
import Data.Time.Clock.POSIX (getPOSIXTime)
import Database.SQLite3 (createFunction, funcResultNull)
import Database.SQLite3.Direct (Utf8 (..), setTrace)
import Error.UserError
import Models.NID
import MyPrelude
import System.Directory (makeAbsolute, removeFile)
import System.Flock
import System.Posix.IO
  ( OpenFileFlags (..),
    OpenMode (ReadOnly, ReadWrite),
    defaultFileFlags,
    openFd,
  )
import System.Posix.Types (Fd)
import Utils.PrintedCommand (shellCommand, shellWord)
import Utils.Testing.External

-- | Have the engine download the blob, and wait until it is stored. This
-- fails if it isn't after 30 seconds, or can't be. On a graph that isn't
-- synced, a blob that isn't there is damage, and there is nothing to wait for.
-- Not in a transaction, which would keep the engine from storing it.
fetchBlob :: LogGraph -> BlobNotDownloaded -> IO ()
fetchBlob = fetchBlobWithin 30

fetchBlobWithin :: Int -> LogGraph -> BlobNotDownloaded -> IO ()
fetchBlobWithin seconds g missing@(BlobNotDownloaded nid digest) =
  withMVar g.lock (\_ -> graphMode g.database) >>= \case
    Local -> blobLost g.directory missing >>= throwIO
    -- listening begins before the want is written, so that no change after
    -- that is missed
    Synced -> listeningForChanges \nextChange -> do
      -- one that stops right after this may have a successor (below)
      isRunning <- engineRuns g.directory
      withMVar g.lock \_ -> writing g (recordWants g [digest])
      postChange
      unlessM ((isRunning ||) <$> isStored) do
        dir <- makeAbsolute g.directory
        refuse $
          "the sync service isn't running. "
            <> shellCommand ("ge sync status " <> shellWord (pack dir))
            <> " says more (sync-service-not-running)"
      timeout (seconds * 1000000) (untilStored nextChange) >>= maybe giveUp pure
  where
    isStored = blobIsIntact g.directory digest
    -- fails with what the engine recorded
    isStoredOrFailed = do
      stored <- isStored
      unless stored do
        failure <- withMVar g.lock \_ ->
          query g.database "SELECT error FROM blob_want WHERE hash = ?" [SQLBlob digest]
        case failure of
          [[SQLText e]] -> refuse (e <> " (blob-download-failed)")
          _ -> pure ()
      pure stored
    untilStored nextChange = unlessM isStoredOrFailed do
      race_ nextChange (untilEngineStops g.directory)
      checkEngine
      untilStored nextChange
    checkEngine = unlessM (engineRuns g.directory) do
      -- the time that another engine has to take over
      threadDelay 1000000
      unlessM ((||) <$> isStoredOrFailed <*> engineRuns g.directory) $
        refuse
          "the sync service stopped before it downloaded it (sync-service-stopped)"
    -- The time may have ended while the blob was being checked, or another engine
    -- waited for, or before a late notification came.
    giveUp = do
      checkEngine
      unlessM isStoredOrFailed (throwIO stillDownloading)
    refuse :: Text -> IO a
    refuse why =
      throwIO . OtherError $ "can't download the data of " <> tshow nid <> ": " <> why
    stillDownloading =
      OtherError $
        "the data of "
          <> tshow nid
          <> " hasn't arrived after "
          <> tshow seconds
          <> " seconds; the sync service goes on downloading it, so try again"
          <> " later (blob-download-timeout)"

-- | Want blobs without waiting for them, or for another program that writes
-- the graph: for the texts of labels, which are shown without. Whether an
-- engine runs that downloads them; nothing if they could not be wanted.
wantIfFree :: LogGraph -> Set ByteString -> IO (Maybe Bool)
wantIfFree g digests
  | null digests = pure Nothing
  | otherwise =
      withMVar g.lock (\_ -> wanted) >>= \case
        Just True -> do
          postChange
          Just <$> engineRuns g.directory
        _ -> pure Nothing
  where
    wanted =
      graphMode g.database >>= \case
        Local -> pure Nothing
        Synced ->
          -- also while the graph can't be written ('checkWritable')
          (writingIfFree g (recordWants g (toList digests) $> True))
            `catch` \(_ :: UserError) -> pure Nothing

recordWants :: LogGraph -> [ByteString] -> IO ()
recordWants g digests = do
  now <- floor . (* 1000) <$> getPOSIXTime
  for_ digests \digest ->
    execute
      g.database
      "INSERT INTO blob_want (hash, wanted_at, pinned, attempts) VALUES (?1, ?2, 4, 0) \
      \ON CONFLICT (hash) DO UPDATE SET \
      \  pinned = pinned | 4, wanted_at = ?2, error = NULL, attempts = 0"
      [SQLBlob digest, SQLInteger now]

-- * The engine's lock

-- | The file that the process which is the engine holds a lock on
engineLockFile :: FilePath -> FilePath
engineLockFile dir = dir </> "sync.lock"

withEngineLockFile :: FilePath -> a -> (Fd -> IO a) -> IO a
withEngineLockFile dir absent action =
  bracket open (traverse_ closeLocked) (maybe (pure absent) action)
  where
    open =
      (Just <$> openFd (engineLockFile dir) ReadOnly defaultFileFlags {cloexec = True})
        `catch` \e -> if isDoesNotExistError e then pure Nothing else throwIO e

-- | Whether a process is the engine of the graph in this directory. The test
-- takes a shared lock, so that two tests at once don't take each other for
-- an engine.
engineRuns :: FilePath -> IO Bool
engineRuns dir = withEngineLockFile dir False \fd ->
  not <$> tryLock Shared fd

untilEngineStops :: FilePath -> IO ()
untilEngineStops dir = withEngineLockFile dir () \fd ->
  waitForLock Shared fd

-- | Hold the lock as an engine of the graph in this directory does, while the
-- action runs
asEngine :: FilePath -> IO a -> IO a
asEngine dir action =
  bracket open closeLocked \fd -> do
    tryLock Exclusive fd `shouldReturn` True
    action
  where
    open =
      openFd
        (engineLockFile dir)
        ReadWrite
        defaultFileFlags {creat = Just 0o644, cloexec = True}

spec_wants :: Spec
spec_wants = do
  let content = replicate 3000 7 :: ByteString
      digest = contentHash content
      missing = BlobNotDownloaded (smallNID 5) digest
      inGraph mode test = withSystemTempDirectory "wants" \dir -> do
        createLogGraph dir
        withLogGraph "ge test" (pure ()) dir \g -> do
          execute g.database "UPDATE meta SET value = ? WHERE key = 'mode'" [SQLText mode]
          test g
      wants g =
        query g.database "SELECT hash, pinned, error, attempts FROM blob_want" []
      -- once the blob is wanted, do this to the database as the engine does
      whenWanted g act = withLogGraph "ge test" (pure ()) g.directory \engine ->
        listeningForChanges \nextChange -> do
          let go =
                wants engine >>= \case
                  [SQLBlob _, _, SQLNull, _] : _ -> act engine >> postChange
                  _ -> nextChange >> go
          go
      -- what fetchBlob does when its time is over, if this has happened since
      -- the blob was wanted
      givingUpAfter g act = do
        createFunction g.database.database "wanted" (Just 0) False \context _ ->
          act >> funcResultNull context
        executeScript
          g.database
          "CREATE TEMP TRIGGER wanted AFTER INSERT ON blob_want BEGIN SELECT wanted(); END"
        fetchBlobWithin 0 g missing
      failsWith :: Text -> IO () -> Expectation
      failsWith code action =
        try action >>= \case
          Left (e :: UserError) -> tshow e `shouldSatisfy` (code `isInfixOf`)
          Right () -> expectationFailure ("didn't fail with " <> unpack code)
  -- (needs change notifications)
  onMacOS . it "waits until the engine has stored the blob" $ inGraph "synced" \g ->
    asEngine g.directory
      . withAsync
        ( whenWanted g \engine -> do
            _ <- storeBlob engine.directory (L.fromStrict content)
            execute engine.database "DELETE FROM blob_want" []
        )
      $ \engine -> do
        fetchBlob g missing
        readBlob g.directory digest `shouldReturn` Just content
        wait engine
        wants g `shouldReturn` []
  -- (any other program that changes a graph ends the wait too, so this tells
  -- nothing while one does)
  -- (needs change notifications)
  onMacOS . it "hears of a blob that is stored right after it looked" $
    inGraph "synced" \g -> asEngine g.directory do
      hasLooked <- newIORef False
      -- it reads this once it has found no blob
      setTrace g.database.database . Just $ \(Utf8 sql) ->
        when ("SELECT error FROM blob_want" `isInfixOf` sql) do
          looked <- atomicModifyIORef' hasLooked (True,)
          unless looked do
            _ <- storeBlob g.directory (L.fromStrict content)
            postChange
      -- without the notification, it would look again only as it gives up
      timeout 15000000 (fetchBlob g missing) `shouldReturn` Just ()
      readIORef hasLooked `shouldReturn` True
  -- (needs change notifications)
  onMacOS . it "fails with what the engine recorded, and asks again" $ inGraph "synced" \g ->
    asEngine g.directory do
      let failing = whenWanted g \engine ->
            execute engine.database "UPDATE blob_want SET error = 'no such file', attempts = 1" []
      for_ [1 :: Int, 2] \_ -> withAsync failing \engine -> do
        failsWith "no such file (blob-download-failed)" (fetchBlob g missing)
        wait engine
  it "fails at once if no engine runs, and leaves the want for the next" $
    inGraph "synced" \g -> do
      failsWith "sync-service-not-running" (fetchBlob g missing)
      -- nor if one ran before
      asEngine g.directory (pure ())
      failsWith "sync-service-not-running" (fetchBlob g missing)
      wants g `shouldReturn` [[SQLBlob digest, SQLInteger 4, SQLNull, SQLInteger 0]]
  -- (needs change notifications)
  onMacOS . it "notices that the engine stops, and goes on with another" $ inGraph "synced" \g -> do
    stop <- newEmptyMVar
    let running = asEngine g.directory (putMVar stop () >> whenWanted g \_ -> pure ())
    withAsync running \_ -> do
      takeMVar stop
      failsWith "sync-service-stopped" (fetchBlob g missing)
    execute g.database "DELETE FROM blob_want" []
    withAsync
      ( running >> threadDelay 200000 >> asEngine g.directory do
          _ <- storeBlob g.directory (L.fromStrict content)
          postChange
          threadDelay 500000
      )
      \_ -> do
        takeMVar stop
        fetchBlob g missing
  it "gives up after a while, but leaves the want" $ inGraph "synced" \g -> asEngine g.directory do
    failsWith "blob-download-timeout" (fetchBlobWithin 1 g missing)
    length <$> wants g `shouldReturn` 1
  it "takes a blob that arrived just before it gives up" $
    inGraph "synced" \g -> asEngine g.directory do
      givingUpAfter g . void $ storeBlob g.directory (L.fromStrict content)
  it "says what the engine recorded just before it gives up" $
    inGraph "synced" \g -> asEngine g.directory do
      executeScript
        g.database
        "CREATE TEMP TRIGGER failing AFTER INSERT ON blob_want\
        \ BEGIN UPDATE blob_want SET error = 'no such file'; END"
      failsWith "no such file (blob-download-failed)" (fetchBlobWithin 0 g missing)
  it "says that the engine stopped just before it gives up" $ inGraph "synced" \g -> do
    running <- newEmptyMVar
    stop <- newEmptyMVar
    withAsync (asEngine g.directory (putMVar running () >> takeMVar stop)) \engine -> do
      takeMVar running
      failsWith "sync-service-stopped" . givingUpAfter g $
        putMVar stop () >> wait engine
  it "keeps the pins of a blob" $ inGraph "synced" \g -> do
    execute
      g.database
      "INSERT INTO blob_want (hash, wanted_at, pinned, attempts, error) VALUES (?, 1, 2, 3, 'x')"
      [SQLBlob digest]
    wantIfFree g (singletonSet digest) `shouldReturn` Just False
    wants g `shouldReturn` [[SQLBlob digest, SQLInteger 6, SQLNull, SQLInteger 0]]
    asEngine g.directory (wantIfFree g (singletonSet digest)) `shouldReturn` Just True
  it "wants nothing without waiting while another program writes" $
    inGraph "synced" \g -> withLogGraph "ge test" (pure ()) g.directory \other -> do
      executeScript other.database "BEGIN IMMEDIATE"
      timeout 1000000 (wantIfFree g (singletonSet digest)) `shouldReturn` Just Nothing
      executeScript other.database "ROLLBACK"
      query g.database "PRAGMA busy_timeout" [] `shouldReturn` [[SQLInteger 5000]]
  it "wants nothing while the graph is maintained" $ inGraph "synced" \g -> do
    execute g.database "INSERT INTO meta VALUES ('maintenance', 'rebuilding')" []
    failsWith "graph-in-maintenance" (fetchBlob g missing)
    wantIfFree g (singletonSet digest) `shouldReturn` Nothing
    wants g `shouldReturn` []
  it "takes a missing blob of a graph that isn't synced for damage" $ inGraph "local" \g -> do
    failsWith "blob-missing" (fetchBlob g missing)
    _ <- storeBlob g.directory (L.fromStrict content)
    writeFile (blobPath g.directory digest) ("wrong" :: ByteString)
    failsWith "blob-damaged" (fetchBlob g missing)
    removeFile (blobPath g.directory digest)
    wantIfFree g (singletonSet digest) `shouldReturn` Nothing
    wants g `shouldReturn` []

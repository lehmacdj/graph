-- | A stand-in for the sync engine of a SQLite graph (docs/storage-sync.md),
-- for tests of what the CLI does as its client: it holds the engine lock,
-- and it serves wanted blobs the way the engine does, through a connection
-- of its own, answering with the change notification.
module Utils.Testing.SyncEngine
  ( holdingEngineLock,
    sharingEngineLock,
    servingBlobs,
  )
where

import DAL.SQLite.Blobs
import DAL.SQLite.ChangeNotification
import DAL.SQLite.Database
import Data.Time.Clock.POSIX (getPOSIXTime)
import Foreign.C.Error (throwErrnoIfMinus1_)
import Foreign.C.Types (CInt (..))
import MyPrelude
import System.Posix.IO
  ( OpenFileFlags (..),
    OpenMode (ReadWrite),
    closeFd,
    defaultFileFlags,
    openFd,
  )
import System.Posix.Types (Fd (..))

-- | Run an action while this process holds the engine lock of the graph in
-- this directory, as a running sync engine does
holdingEngineLock :: FilePath -> IO a -> IO a
holdingEngineLock = lockingWith lockExclusive

-- | Run an action while this process shares the engine lock of the graph
-- in this directory, as a client that tests whether an engine runs, or
-- waits for it to stop, does for an instant
sharingEngineLock :: FilePath -> IO a -> IO a
sharingEngineLock = lockingWith lockShared

lockingWith :: CInt -> FilePath -> IO a -> IO a
lockingWith operation dir action = bracket lock closeFd (const action)
  where
    lock = do
      fd <-
        openFd
          (dir </> "sync.lock")
          ReadWrite
          -- not inherited by the programs that other tests start, which
          -- would hold the lock until they exit
          defaultFileFlags {creat = Just 0o644, cloexec = True}
      throwErrnoIfMinus1_ "flock" (c_flock fd operation)
        `onException` closeFd fd
      pure fd

foreign import capi unsafe "sys/file.h flock" c_flock :: Fd -> CInt -> IO CInt

foreign import capi "sys/file.h value LOCK_EX" lockExclusive :: CInt

foreign import capi "sys/file.h value LOCK_SH" lockShared :: CInt

-- | Run an action while a sync engine runs for the graph in this directory
-- that keeps every wanted blob in @blobs/@ as the engine does: a want whose
-- blob's file is there with the right content is removed, and one whose
-- file is not (or holds something else, which counts as absent) is
-- answered from the given map: with the blob's content, which it stores
-- (replacing what is there) and then removes the want, or with an error,
-- which it records on the want. Wants of other blobs it leaves alone. A
-- want that is pinned stays once its blob is stored (docs/storage-sync.md,
-- "Blobs"): it loses only the bit of a client's want (4), and records when
-- the blob was there.
servingBlobs :: FilePath -> Map BlobHash (Either Text ByteString) -> IO a -> IO a
servingBlobs dir answers action =
  holdingEngineLock dir . withSQLiteGraph False dir $ \engine -> do
    ready <- newEmptyMVar
    withAsync (serve engine.connection ready) \_ -> readMVar ready >> action
  where
    serve conn ready = withChangeNotifications \waitForChange -> do
      putMVar ready ()
      forever do
        wanted <-
          query conn "SELECT hash FROM blob_want WHERE error IS NULL" []
        for_ wanted \case
          [SQLBlob digest] -> do
            present <- isJust <$> readBlob dir digest
            -- a want with a reason to keep the blob (pinned singly, 1,
            -- or by the rule "all", 2) stays, without the client's (4);
            -- recorded after the blob is stored, as GraphKit's engine
            -- does, so that a client may find the blob before the want
            -- is as the engine leaves it
            now <- floor . (* 1000) <$> getPOSIXTime
            let recordStored = do
                  execute
                    conn
                    "UPDATE blob_want SET pinned = pinned & 3, present_at = ?\
                    \ WHERE hash = ?"
                    [SQLInteger now, SQLBlob digest]
                  execute
                    conn
                    "DELETE FROM blob_want WHERE hash = ? AND pinned = 0"
                    [SQLBlob digest]
            if present
              then recordStored >> postChange
              else for_ (lookup digest answers) \case
                Right content -> do
                  _ <- writeBlob dir digest content
                  recordStored
                  postChange
                Left e -> do
                  execute
                    conn
                    "UPDATE blob_want SET error = ?, attempts = attempts + 1\
                    \ WHERE hash = ?"
                    [SQLText e, SQLBlob digest]
                  postChange
          _ -> pure ()
        -- each want is announced; the limit is only for a test that would
        -- otherwise hang
        waitForChange 5000000

{-# LANGUAGE InterruptibleFFI #-}

-- | What the CLI does for a synced graph (docs/storage-sync.md), as a client
-- of the sync engine, which runs in another process: switching a graph to
-- synced, telling whether the engine runs and what it reported, and asking
-- it for blobs that are not on this device.
--
-- The CLI never talks to object storage. Everything it tells the engine is
-- in the database: its operations, and the blobs it wants ('blob_want'),
-- each followed by the change notification.
module DAL.SQLite.Sync
  ( -- * Switching to synced
    Enabled (..),
    enableSync,
    describeEnabled,

    -- * The sync engine
    engineIsRunning,
    syncWarnings,

    -- * Blobs from the engine
    fetchBlob,
    fetchBlobWithin,
    blobFetchTimeout,
    handOverTime,
  )
where

import DAL.SQLite.Blobs
import DAL.SQLite.ChangeNotification
import DAL.SQLite.Database
import DAL.SQLite.Store (reAddEverything)
import Data.Bits ((.|.))
import Data.Time.Clock.POSIX (getPOSIXTime)
import Error.UserError
import Foreign.C.Error
  ( eWOULDBLOCK,
    getErrno,
    throwErrno,
    throwErrnoIfMinus1Retry_,
  )
import Foreign.C.Types (CInt (..))
import GHC.Clock (getMonotonicTimeNSec)
import Models.NID
import MyPrelude
import System.Posix.IO
  ( OpenFileFlags (..),
    OpenMode (ReadOnly),
    closeFd,
    defaultFileFlags,
    openFd,
  )
import System.Posix.Types (Fd (..))

-- | What switching a graph to synced re-added, in its first operations
data Enabled = Enabled {nodes :: Int, edges :: Int, withData :: Int}
  deriving stock (Eq, Show, Generic)

-- | Switch the local graph to synced (docs/storage-sync.md, "Modes"), in one
-- transaction: the device's first operations, seed operations of at most
-- 4 MiB each (as many as the graph needs), add every node, edge and data
-- value again under new tags, and the local tags and tombstones are
-- dropped, so that every fact is backed by an operation that the sync
-- engine uploads. Refuses a graph that is synced already.
enableSync :: SQLiteGraph -> IO Enabled
enableSync g = withTransaction g Writing id \tx -> do
  let conn = g.connection
  whenM ((== Synced) <$> graphMode conn) . throwIO . OtherError $
    "the graph at " <> pack g.directory <> " is synced already (already-synced)"
  executeScript conn blobWantSchema
  setMetaValue conn "mode" (SQLText "synced")
  setMetaInteger conn "next_seq" 1
  writeSeedOperations tx
  (nodes, edges, withData) <- reAddEverything tx
  pure Enabled {nodes, edges, withData}

describeEnabled :: FilePath -> Enabled -> Text
describeEnabled dir enabled =
  "the graph at "
    <> pack dir
    <> " is synced now: the sync service uploads its changes"
    <> ( if enabled == Enabled 0 0 0
           then ""
           else
             ", starting with "
               <> counted enabled.nodes "node"
               <> ", "
               <> counted enabled.edges "edge"
               <> " and the data of "
               <> counted enabled.withData "node"
       )
    <> " once it syncs the graph"
  where
    counted n what = tshow n <> " " <> what <> (if n == 1 then "" else "s")

-- | The lock that the sync engine of the graph in this directory holds
-- while it runs
engineLockFile :: FilePath -> FilePath
engineLockFile dir = dir </> "sync.lock"

-- | Whether a sync engine runs for the graph in this directory: whether a
-- process holds the lock on its @sync.lock@ (docs/storage-sync.md, "Is the
-- engine running?"). Tested without waiting, by sharing the lock, which
-- only the engine's exclusive one keeps this from (another client that
-- tests it at the same time doesn't); a lock that this takes is let go at
-- once.
engineIsRunning :: FilePath -> IO Bool
engineIsRunning dir =
  try (openFd (engineLockFile dir) ReadOnly defaultFileFlags {cloexec = True})
    >>= \case
      Left (e :: IOException)
        -- no engine has ever run for it
        | isDoesNotExistError e -> pure False
        | otherwise -> lockFailed e
      Right fd -> flip finally (closeFd fd) do
        taken <- c_flock fd (lockShared .|. lockNonBlocking)
        if taken == 0
          then c_flock fd lockUnlock $> False
          else do
            errno <- getErrno
            if errno == eWOULDBLOCK
              then pure True
              else throwErrno "flock" `catch` lockFailed
  where
    lockFailed :: IOException -> IO a
    lockFailed e =
      throwIO . OtherError $
        "can't tell whether the sync service is running: "
          <> pack (engineLockFile dir)
          <> " can't be locked (sync-lock-failed: "
          <> tshow e
          <> ")"

foreign import capi unsafe "sys/file.h flock" c_flock :: Fd -> CInt -> IO CInt

-- | Return once no sync engine runs for the graph in this directory: once
-- this can share the lock on its @sync.lock@, which the kernel lets go when
-- the engine exits, also when it crashes (docs/storage-sync.md, "Is the
-- engine running?"). The lock is let go at once, so that an engine that
-- starts then can take it. It waits in the kernel, in a call that is
-- interrupted when the thread is killed.
waitForEngineToStop :: FilePath -> IO ()
waitForEngineToStop dir =
  try (openFd (engineLockFile dir) ReadOnly defaultFileFlags {cloexec = True})
    >>= \case
      Left (e :: IOException)
        | isDoesNotExistError e -> pure ()
        | otherwise -> throwIO e
      Right fd -> flip finally (closeFd fd) do
        throwErrnoIfMinus1Retry_ "flock" (c_flockWaiting fd lockShared)
        void (c_flock fd lockUnlock)

-- | 'c_flock' for a lock that may have to be waited for: a thread that is
-- killed while it waits gets out of it (EINTR)
foreign import capi interruptible "sys/file.h flock"
  c_flockWaiting :: Fd -> CInt -> IO CInt

foreign import capi "sys/file.h value LOCK_SH" lockShared :: CInt

foreign import capi "sys/file.h value LOCK_NB" lockNonBlocking :: CInt

foreign import capi "sys/file.h value LOCK_UN" lockUnlock :: CInt

-- | What the user of a synced graph should know when they start using it:
-- that the sync engine is not running, so that their changes are not
-- uploaded; that this device's clock is far from the object storage's; what
-- the engine reported as failed; and the engine's notices
-- (@sync_state.notices@: one-off diagnostics, such as an operation it
-- received and couldn't read, which it keeps until the user dismisses them
-- with @graph-syncd dismiss@ or in the app). Operations that it couldn't
-- read are warned of while there is a notice of one, with how many it has
-- counted. Nothing for a local graph.
syncWarnings :: SQLiteGraph -> IO [Text]
syncWarnings g =
  graphMode conn >>= \case
    Local -> pure []
    Synced -> do
      running <- engineIsRunning g.directory
      -- the own operations that are kept and not uploaded: as many as
      -- there are once a copy has taken a new identity, which renumbers
      -- them (and which the first write of the program does, after this)
      pending <- do
        device <- metaValue conn "device_id"
        uploaded <- fromMaybe 0 <$> syncInteger conn "uploaded_seq"
        query
          conn
          "SELECT count(*) FROM op WHERE device = ? AND seq > ?"
          [device, SQLInteger uploaded]
          <&> \case
            [[SQLInteger n]] -> n
            _ -> 0
      offset <- syncInteger conn "clock_offset_ms"
      invalid <- fromMaybe 0 <$> syncInteger conn "invalid_ops"
      lastError <- syncText "last_error"
      notices <-
        filter (not . null) . lines . fromMaybe "" <$> syncText "notices"
      let invalidNotices =
            length (filter ("invalid operation:" `isPrefixOf`) notices)
      pure $
        [notRunning pending | not running]
          <> [ skewed ms
             | Just ms <- [offset],
               abs ms > maxDriftMilliseconds `div` 2
             ]
          <> [ skipped (max invalid (fromIntegral invalidNotices))
             | invalidNotices > 0
             ]
          <> [failed e | Just e <- [lastError]]
          <> map noticed notices
          <> [dismissing | not (null notices)]
  where
    conn = g.connection
    syncText key =
      query conn "SELECT value FROM sync_state WHERE key = ?" [SQLText key]
        <&> \case
          [[SQLText t]] -> Just t
          _ -> Nothing
    notRunning pending =
      "warning: the sync service isn't running, so changes to this graph"
        <> " aren't uploaded (sync-service-not-running); "
        <> case pending of
          0 -> "none is waiting to be uploaded yet"
          1 -> "1 change is waiting to be uploaded"
          n -> tshow n <> " changes are waiting to be uploaded"
    skewed ms =
      "warning: this device's clock is "
        <> tshow (abs ms `div` 1000)
        <> " seconds "
        <> (if ms > 0 then "ahead of" else "behind")
        <> " the sync storage's, so changes made here and elsewhere may be"
        <> " ordered wrongly or wait until the clocks agree; check the"
        <> " date and time settings (clock-offset "
        <> tshow ms
        <> " ms)"
    skipped n =
      "warning: the sync service received "
        <> (if n == 1 then "1 change" else tshow n <> " changes")
        <> " from other devices that it couldn't read and skipped"
        <> " (invalid-operations "
        <> tshow n
        <> ")"
    failed e = "warning: the sync service failed: " <> e <> " (sync-error)"
    noticed notice =
      "warning: the sync service noted: " <> notice <> " (sync-notice)"
    dismissing =
      "warning: graph-syncd dismiss "
        <> pack g.directory
        <> " dismisses the notes of the sync service"

-- | How far ahead of this device's clock another device's timestamps may
-- be: the spec's maxDrift
maxDriftMilliseconds :: Int64
maxDriftMilliseconds = 60000

-- | For how long a command waits for the sync engine to download a blob:
-- 30 seconds
blobFetchTimeout :: Int
blobFetchTimeout = 30000000

-- | 'fetchBlobWithin' 'blobFetchTimeout'
fetchBlob :: SQLiteGraph -> NID -> BlobHash -> IO ()
fetchBlob = fetchBlobWithin blobFetchTimeout

-- | Have the sync engine download the blob that is the data of the node,
-- unless it is on this device: want it ('blob_want'), and wait, for at
-- most the given number of microseconds, until its file is there, or the
-- engine recorded that it failed (docs/storage-sync.md, "Processes on one
-- device"). Fails at once if no engine runs, and once it stops
-- ('waitForEngineToStop') unless another one takes over within a moment
-- ('handOverTime'). Not in a transaction, which would keep the engine
-- from writing what it is waited for.
fetchBlobWithin :: Int -> SQLiteGraph -> NID -> BlobHash -> IO ()
fetchBlobWithin limit g nid digest = unlessM present do
  unlessM (engineIsRunning g.directory) . throwIO . OtherError $
    "can't download the data of "
      <> tshow nid
      <> ": the sync service isn't running (sync-service-not-running "
      <> hashHex digest
      <> ")"
  start <- getMonotonicTimeNSec
  -- registered before the want is written, so that the engine's answer
  -- can't be missed
  withChangeNotifications \waitForChange -> do
    now <- floor . (* 1000) <$> getPOSIXTime
    withEngineRequest g \conn ->
      execute
        conn
        -- bit 4 of pinned: a client waits for it, which an unpin of the
        -- same blob leaves (the engine clears it once it is stored)
        "INSERT INTO blob_want (hash, wanted_at, pinned, error, attempts)\
        \ VALUES (?1, ?2, 4, NULL, 0)\
        \ ON CONFLICT (hash) DO UPDATE\
        \ SET wanted_at = ?2, pinned = pinned | 4, error = NULL, attempts = 0"
        [SQLBlob digest, SQLInteger now]
    let -- whether the blob is there; failing with the error that the
        -- engine recorded
        downloaded = do
          done <- present
          unless done do
            failure <-
              query
                g.connection
                "SELECT error FROM blob_want WHERE hash = ?"
                [SQLBlob digest]
            case failure of
              [[SQLText e]] -> cantDownload (e <> " (blob-download-failed ")
              _ -> pure ()
          pure done
        -- the time left to wait, failing once there is none
        remainingTime = do
          elapsed <- (`div` 1000) . subtract start <$> getMonotonicTimeNSec
          let remaining = limit - fromIntegral elapsed
          when (remaining <= 0) . throwIO . OtherError $
            "the sync service didn't download the data of "
              <> tshow nid
              <> " within "
              <> tshow (limit `div` 1000000)
              <> " seconds; try again later (blob-download-timeout "
              <> hashHex digest
              <> ")"
          pure remaining
        -- while an engine runs, watching the engine lock, which tells when
        -- it stops: whether the blob came before it stopped
        whileRunning =
          withAsync (waitForEngineToStop g.directory) \engineStopped ->
            let waiting =
                  downloaded >>= \case
                    True -> pure True
                    False -> do
                      remaining <- remainingTime
                      race (waitForChange remaining) (wait engineStopped)
                        >>= either (const waiting) (const (pure False))
             in waiting
        -- once the engine stopped (at the time given): another one may
        -- take over, which is known when the next change is announced (the
        -- blob, say), or else at the end of the moment that that takes
        afterStop stopped =
          downloaded >>= \done -> unless done do
            engineIsRunning g.directory >>= \case
              True -> whileRunning >>= \done' -> unless done' stopping
              False -> do
                now' <- getMonotonicTimeNSec
                let moment = handOverTime - fromIntegral ((now' - stopped) `div` 1000)
                when (moment <= 0) $
                  cantDownload
                    "the sync service stopped before it downloaded it\
                    \ (sync-service-stopped "
                remaining <- remainingTime
                waitForChange (min moment remaining)
                afterStop stopped
        stopping = getMonotonicTimeNSec >>= afterStop
    whileRunning >>= \done -> unless done stopping
  where
    present = isJust <$> readBlob g.directory digest
    -- given why, with the code and the opening parenthesis
    cantDownload why =
      throwIO . OtherError $
        "can't download the data of "
          <> tshow nid
          <> ": "
          <> why
          <> hashHex digest
          <> ")"

-- | For how long a client waits, once the engine has stopped, for another
-- one to take over before it takes it to have stopped (in microseconds): a
-- second. A service that waits for the engine lock takes it as soon as the
-- kernel lets it go, within milliseconds; but a client that waits to share
-- it may be let have it first, an instant before. (A service that launchd
-- starts again only later has stopped.)
handOverTime :: Int
handOverTime = 1000000

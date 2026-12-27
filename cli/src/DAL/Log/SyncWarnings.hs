{-# LANGUAGE MultiWayIf #-}

-- | What @ge@ warns of when it opens a synced graph
-- (docs/storage-sync-next/commands-and-configuration.md)
module DAL.Log.SyncWarnings
  ( syncWarnings,
    SyncState (..),
    warningsOf,
    serviceFile,
    configuredRegion,
    shellWord,
  )
where

import DAL.Log.Database
import DAL.Log.Wants (engineRuns)
import DAL.SQLite.Database
import DAL.SQLite.Operation (maxDrift)
import Data.Text qualified as T
import Data.Time (LocalTime, utcToLocalZonedTime, zonedTimeToLocalTime)
import MyPrelude
import System.Directory (canonicalizePath, getHomeDirectory)

syncWarnings :: LogGraph -> IO [Text]
syncWarnings g = warningsOf (pack g.directory) <$> syncState g

-- | What the warnings are about
data SyncState = SyncState
  { isSynced :: Bool,
    -- | whether an engine syncs the graph
    runs :: Bool,
    isRetired :: Bool,
    isMerging :: Bool,
    -- | also if the configuration can't be read
    isConfigured :: Bool,
    pausedSince :: Maybe LocalTime,
    -- | the kind of the first recovery that waits, and since when it does
    recovery :: Maybe (Text, LocalTime),
    -- | how many changes aren't sent, up to 'mostUnsentCounted'
    unsent :: Int64,
    -- | by how many ms this device's clock is ahead of the object storage's
    clockOffset :: Maybe Int64,
    lastError :: Maybe Text,
    notices :: [Text],
    -- | only counted if a notice is about one
    invalidChanges :: Int64
  }

-- | The warnings of a graph in this directory. The app and `ge sync status`
-- have the same (GraphSync/SyncProblem.swift), and shared/sync-problems.json
-- checks both.
warningsOf :: Text -> SyncState -> [Text]
warningsOf dir s
  | not s.isSynced = [merging | s.isMerging]
  | otherwise = concat [notRunning, clock, lastError, map notice s.notices]
  where
    notRunning
      | s.runs = []
      | s.isRetired =
          [ "this device is retired from the graph, so changes made here reach no other device; "
              <> command "rejoin"
              <> " makes it a new device (device-retired)"
          ]
      | s.isMerging = [merging]
      | Just since <- s.pausedSince =
          [ "syncing this graph is paused since "
              <> day since
              <> waiting
              <> command "resume"
              <> " starts it again (graph-paused)"
          ]
      | Just (kind, since) <- s.recovery =
          [ "syncing this graph waits for the end of a "
              <> kind
              <> " that began on "
              <> day since
              <> waiting
              <> "If the "
              <> kind
              <> " was interrupted, "
              <> command "resume"
              <> " starts syncing again (recovery-unfinished)"
          ]
      | not s.isConfigured =
          [ "this graph is synced, but syncing isn't set up for it on this device"
              <> waiting
              <> command "add"
              <> " configures it (not-configured)"
          ]
      | otherwise =
          [ "nothing syncs this graph now"
              <> waiting
              <> command "status"
              <> " says more (sync-service-not-running)"
          ]
    merging =
      "a merge of this graph into another one was begun and isn't finished; "
        <> command "resume"
        <> " goes on with it (merge-pending)"
    waiting = "; " <> counted s.unsent "waits" "wait" <> " to be sent. "
    clock =
      [ "this device's clock is "
          <> tshow (abs ms `div` 1000)
          <> (if ms > 0 then " s ahead of" else " s behind")
          <> " the object storage's, so edits made here will show a wrong time (clock-offset)"
      | Just ms <- [s.clockOffset],
        abs ms > maxDrift `div` 2
      ]
    lastError = ["syncing the graph failed: " <> e <> " (sync-error)" | Just e <- [s.lastError]]
    notice text =
      text
        <> ( if isInvalid text
               then "; " <> counted s.invalidChanges "is" "are" <> " invalid (invalid-changes)"
               else ""
           )
        <> ". "
        <> command "dismiss"
        <> " dismisses the notices (sync-notice)"
    day = pack . formatTime defaultTimeLocale "%Y-%m-%d %H:%M"
    command name = "`ge sync " <> name <> " " <> shellWord dir <> "`"
    counted n one several =
      (if n == mostUnsentCounted then "at least " else "")
        <> tshow n
        <> (if n == 1 then " change " <> one else " changes " <> several)

-- | Counting more changes takes too long.
mostUnsentCounted :: Int64
mostUnsentCounted = 100000

isInvalid :: Text -> Bool
isInvalid = ("invalid change: " `isPrefixOf`)

-- | The sync engine records most of it in the database.
syncState :: LogGraph -> IO SyncState
syncState g = handle (throwIO . databaseFailure) do
  isSynced <- (== Synced) <$> graphMode g.database
  runs <- if isSynced then engineRuns g.directory else pure False
  entry <- if isSynced && not runs then configured g.directory else pure Nothing
  retired <-
    rows
      "SELECT 1 FROM device WHERE retired_ms IS NOT NULL \
      \  AND device = (SELECT value FROM meta WHERE key = 'device_id')"
  unsent <-
    number
      <$> rows
        ( "SELECT count(*) FROM (SELECT 1 FROM change WHERE not_sent = 1 LIMIT "
            <> tshow mostUnsentCounted
            <> ")"
        )
  merging <- state "merge_remote"
  offset <- state "clock_offset_ms"
  failure <- state "last_error"
  notices <- concatMap lines . text <$> state "notices"
  -- a scan of the log, so only for such a notice
  invalid <-
    if any isInvalid notices
      then number <$> rows "SELECT count(*) FROM change WHERE state = 4"
      else pure Nothing
  pausedSince <- traverse local (join entry >>= (.pausedSince))
  recovery <-
    for (join entry >>= (.recoveries) >>= headMay) \mark -> (mark.kind,) <$> local mark.since
  pure
    SyncState
      { isRetired = not (null retired),
        isMerging = not (null merging),
        isConfigured = maybe True isJust entry,
        unsent = fromMaybe 0 unsent,
        clockOffset = number offset,
        lastError = headMay (text failure),
        invalidChanges = fromMaybe 0 invalid,
        ..
      }
  where
    state key = rows ("SELECT value FROM sync_state WHERE key = '" <> key <> "'")
    rows sql = query g.database sql []
    number found = headMay [n | [SQLInteger n] <- found]
    text found = [t | [SQLText t] <- found]
    local = fmap zonedTimeToLocalTime . utcToLocalZonedTime

-- | What the sync service's configuration has of a graph
-- (docs/storage-sync-next/commands-and-configuration.md, Sync configuration)
data Entry = Entry
  { directory :: FilePath,
    region :: Maybe Text,
    pausedSince :: Maybe UTCTime,
    recoveries :: Maybe [Mark]
  }
  deriving stock (Generic)
  deriving anyclass (FromJSON)

-- | A recovery that waits, runs, or was interrupted. Nothing syncs the graph
-- until it ends.
data Mark = Mark {kind :: Text, since :: UTCTime}
  deriving stock (Generic)
  deriving anyclass (FromJSON)

newtype Configuration = Configuration {graphs :: [Entry]}
  deriving stock (Generic)
  deriving anyclass (FromJSON)

-- | The entry of the graph in this directory, if there is one. Nothing if the
-- configuration can't be read.
configured :: FilePath -> IO (Maybe (Maybe Entry))
configured dir = handle (\(_ :: IOException) -> pure Nothing) do
  content <- readFile =<< serviceFile "config.json"
  case eitherDecodeStrict content of
    Left _ -> pure Nothing
    Right (Configuration entries) -> do
      place <- canonicalizePath dir
      found <- filterM (fmap (== place) . canonicalizePath . (.directory)) entries
      pure (Just (listToMaybe found))

-- | The region of the bucket of the graph in this directory, if it is configured.
-- The database doesn't know it.
configuredRegion :: FilePath -> IO (Maybe Text)
configuredRegion dir = (join >=> (.region)) <$> configured dir

-- | A file of the sync service, which can be missing
serviceFile :: FilePath -> IO FilePath
serviceFile name =
  (</> "Library/Application Support/graph-syncd" </> name) <$> getHomeDirectory

-- | A word as a shell takes it, in quotes if it needs any
shellWord :: Text -> Text
shellWord word
  | not (null word) && all (`elem` plain) word = word
  | otherwise = "'" <> T.replace "'" "'\\''" word <> "'"
  where
    plain = ['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'] <> "-_./:=@%+," :: String

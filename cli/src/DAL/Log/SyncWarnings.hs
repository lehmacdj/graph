{-# LANGUAGE MultiWayIf #-}

-- | What @ge@ warns of when it opens a synced graph
-- (docs/storage-sync-next/commands-and-configuration.md)
module DAL.Log.SyncWarnings
  ( syncWarnings,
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
import Data.Time (utcToLocalZonedTime)
import MyPrelude
import System.Directory (canonicalizePath, getHomeDirectory)

-- | The warnings, none for a local graph. The sync engine records what they
-- are about in the database.
syncWarnings :: LogGraph -> IO [Text]
syncWarnings g =
  handle (throwIO . databaseFailure) $
    graphMode g.database >>= \case
      Local -> pure []
      Synced -> concat <$> sequence [notRunning, clock, lastError, notices]
  where
    notRunning = do
      runs <- engineRuns g.directory
      retired <-
        rows
          "SELECT 1 FROM device WHERE retired_ms IS NOT NULL \
          \  AND device = (SELECT value FROM meta WHERE key = 'device_id')"
      unsent <- number <$> rows "SELECT count(*) FROM change WHERE not_sent = 1"
      merging <- not . null <$> state "merge_remote"
      let waiting = counted (fromMaybe 0 unsent) "change" "waits" "wait" <> " to be sent. "
          day date = pack . formatTime defaultTimeLocale "%Y-%m-%d %H:%M" <$> utcToLocalZonedTime date
      if
        | runs -> pure []
        | not (null retired) ->
            pure
              [ "this device is retired from the graph, so changes made here reach no other device; "
                  <> command "rejoin"
                  <> " makes it a new device (device-retired)"
              ]
        | merging ->
            pure
              [ "a merge of this graph into another one was begun and isn't finished; "
                  <> command "resume"
                  <> " goes on with it (merge-pending)"
              ]
        | otherwise ->
            configured g.directory >>= \case
              Just (Just Entry {pausedSince = Just date}) -> do
                since <- day date
                pure
                  [ "syncing this graph is paused since "
                      <> since
                      <> "; "
                      <> waiting
                      <> command "resume"
                      <> " starts it again (graph-paused)"
                  ]
              Just (Just Entry {recoveries = Just (mark : _)}) -> do
                since <- day mark.since
                pure
                  [ "syncing this graph waits for the end of a "
                      <> mark.kind
                      <> " that began on "
                      <> since
                      <> "; "
                      <> waiting
                      <> "If the "
                      <> mark.kind
                      <> " was interrupted, "
                      <> command "resume"
                      <> " starts syncing again (recovery-unfinished)"
                  ]
              Just Nothing ->
                pure
                  [ "this graph is synced, and the sync service of this Mac has no configuration for it; "
                      <> waiting
                      <> command "add"
                      <> " configures it (not-configured)"
                  ]
              _ ->
                pure
                  [ "the sync service isn't syncing this graph; "
                      <> waiting
                      <> command "status"
                      <> " says more (sync-service-not-running)"
                  ]
    clock = do
      offset <- number <$> state "clock_offset_ms"
      pure
        [ "this device's clock is "
            <> seconds
            <> (if ms > 0 then " ahead of" else " behind")
            <> " the object storage's, so edits made here will show a wrong time (clock-offset)"
        | Just ms <- [offset],
          abs ms > maxDrift `div` 2,
          let seconds = tshow (abs ms `div` 1000) <> " s"
        ]
    lastError =
      map (\e -> "syncing the graph failed: " <> e <> " (sync-error)") . text
        <$> state "last_error"
    notices = do
      found <- concatMap lines . text <$> state "notices"
      -- a scan of the log, so only for such a notice
      invalid <-
        if any isInvalid found
          then number <$> rows "SELECT count(*) FROM change WHERE state = 4"
          else pure Nothing
      pure
        [ notice
            <> maybe
              ""
              (\n -> "; " <> counted n "change" "is" "are" <> " invalid (invalid-changes)")
              (guard (isInvalid notice) *> invalid)
            <> ". "
            <> command "dismiss"
            <> " dismisses the notices (sync-notice)"
        | notice <- found
        ]
    isInvalid = ("invalid change: " `isPrefixOf`)
    state key = rows ("SELECT value FROM sync_state WHERE key = '" <> key <> "'")
    rows sql = query g.database sql []
    number found = headMay [n | [SQLInteger n] <- found]
    text found = [t | [SQLText t] <- found]
    command name = "`ge sync " <> name <> " " <> shellWord (pack g.directory) <> "`"
    counted :: Int64 -> Text -> Text -> Text -> Text
    counted n thing one several =
      tshow n <> " " <> thing <> (if n == 1 then " " <> one else "s " <> several)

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

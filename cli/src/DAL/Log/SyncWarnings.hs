{-# LANGUAGE MultiWayIf #-}

-- | What @ge@ warns of when it opens a synced graph
-- (docs/storage-sync-next/commands-and-configuration.md)
module DAL.Log.SyncWarnings
  ( syncWarnings,
    SyncState (..),
    warningsOf,
    shellWord,
  )
where

import DAL.Log.Database
import DAL.Log.ServiceConfiguration
import DAL.Log.Wants (engineRuns)
import DAL.SQLite.Database
import DAL.SQLite.Operation (maxDrift)
import Data.Text qualified as T
import Data.Time (getCurrentTime, nominalDay, utcToLocalZonedTime, zonedTimeToUTC)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import MyPrelude

syncWarnings :: LogGraph -> IO [Text]
syncWarnings g = warningsOf (pack g.directory) <$> getCurrentTime <*> syncState g

-- | What the warnings are about
data SyncState = SyncState
  { isSynced :: Bool,
    -- | whether an engine syncs the graph
    runs :: Bool,
    isRetired :: Bool,
    isMerging :: Bool,
    -- | also if the configuration can't be read
    isConfigured :: Bool,
    -- | why the graph's entry in the configuration can't be read
    unreadableEntry :: Maybe Text,
    -- | whether the database says which bucket the graph syncs with
    isBucketKnown :: Bool,
    pausedSince :: Maybe LocalTime,
    -- | the kinds of the recoveries that wait, and since when they do
    recoveries :: [(Text, LocalTime)],
    -- | how many changes aren't sent, up to 'mostUnsentCounted'
    unsent :: Int64,
    -- | by how many ms this device's clock is ahead of the object storage's
    clockOffset :: Maybe Int64,
    lastErrors :: [Text],
    -- | since when there has always been one
    failingSince :: Maybe ZonedTime,
    notices :: [Text],
    -- | only counted if a notice is about one
    invalidChanges :: Int64
  }

-- | The warnings of a graph in this directory. The app and `ge sync status`
-- have the same (GraphSync/SyncProblem.swift), and shared/sync-problems.json
-- checks both.
warningsOf :: Text -> UTCTime -> SyncState -> [Text]
warningsOf dir now s
  | not s.isSynced = [merging | s.isMerging] <> map (unreadable ". ") (toList s.unreadableEntry)
  | otherwise = concat [notRunning, clock, failed, map notice s.notices]
  where
    notRunning
      -- its engine runs only to wait for a rejoin
      | s.isRetired =
          [ "this device is retired from the graph, so changes made here reach no other device; "
              <> command "rejoin"
              <> " makes it a new device (device-retired)"
          ]
      | s.runs = []
      | not (null reasons) = reasons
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
    -- each of them alone keeps the graph from syncing
    reasons =
      [merging | s.isMerging]
        <> map paused (toList s.pausedSince)
        <> map unfinished s.recoveries
        <> map (unreadable waiting) (toList s.unreadableEntry)
    unreadable end reason =
      "the sync configuration has an entry for this graph that can't be read, since "
        <> reason
        <> end
        <> ( if s.isBucketKnown
               then command "add"
               else
                 commandWith " --endpoint <url> --bucket <bucket> --prefix <prefix>" "add"
                   <> " (and --region if the bucket needs another one than auto)"
           )
        <> " replaces it (unreadable-entry)"
    paused since =
      "syncing this graph is paused since "
        <> day since
        <> waiting
        <> command "resume"
        <> " starts it again (graph-paused)"
    unfinished (kind, since) =
      "syncing this graph waits for the end of a "
        <> kind
        <> " that began on "
        <> day since
        <> waiting
        <> "If the "
        <> kind
        <> " was interrupted, "
        <> command "resume"
        <> " starts syncing again (recovery-unfinished)"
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
    failed =
      [ maybe
          "syncing the graph failed"
          ("syncing the graph has failed for more than a day, since " <>)
          failingForADay
          <> ": "
          <> intercalate "; " errors
          <> " (sync-error)"
      | not (null errors)
      ]
    -- an address with a mistake looks like a lost connection too, but doesn't
    -- get better
    failingForADay = do
      since <- s.failingSince
      -- while nothing tries, the time doesn't count
      guard (s.runs || isNothing s.pausedSince && null s.recoveries)
      guard (diffUTCTime now (zonedTimeToUTC since) >= nominalDay)
      pure (day (zonedTimeToLocalTime since))
    -- the engine records the retirement too
    errors = filter (\e -> not (s.isRetired && "(device-retired)" `isSuffixOf` e)) s.lastErrors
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
    command = commandWith ""
    commandWith options name = "`ge sync " <> name <> " " <> shellWord dir <> options <> "`"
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
  -- a local graph can have an entry that can't be read too
  configuration <- if runs then pure Unknown else configured g.directory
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
  remotes <- (<>) <$> state "repair_remote" <*> state "remote"
  offset <- state "clock_offset_ms"
  failure <- state "last_error"
  failingSince <- traverse (utcToLocalZonedTime . fromMilliseconds) . number =<< state "failing_since_ms"
  notices <- concatMap lines . text <$> state "notices"
  -- a scan of the log, so only for such a notice
  invalid <-
    if any isInvalid notices
      then number <$> rows "SELECT count(*) FROM change WHERE state = 4"
      else pure Nothing
  let entry = case configuration of
        Configured found -> Just found
        _ -> Nothing
  pausedSince <- traverse local (entry >>= (.pausedSince))
  recoveries <- for (maybe [] (.recoveries) entry) \mark -> (mark.kind,) <$> local mark.since
  pure
    SyncState
      { isRetired = not (null retired),
        isMerging = not (null merging),
        isBucketKnown = isSynced && not (null remotes),
        isConfigured = configuration /= NotConfigured,
        unreadableEntry = case configuration of
          Unreadable reason -> Just reason
          _ -> Nothing,
        unsent = fromMaybe 0 unsent,
        clockOffset = number offset,
        lastErrors = concatMap lines (text failure),
        invalidChanges = fromMaybe 0 invalid,
        ..
      }
  where
    state key = rows ("SELECT value FROM sync_state WHERE key = '" <> key <> "'")
    rows sql = query g.database sql []
    number found = headMay [n | [SQLInteger n] <- found]
    text found = [t | [SQLText t] <- found]
    local = fmap zonedTimeToLocalTime . utcToLocalZonedTime
    fromMilliseconds ms = posixSecondsToUTCTime (fromIntegral ms / 1000)

-- | A word as a shell takes it, in quotes if it needs any
shellWord :: Text -> Text
shellWord word
  | not (null word) && all (`elem` plain) word = word
  | otherwise = "'" <> T.replace "'" "'\\''" word <> "'"
  where
    plain = ['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'] <> "-_./:=@%+," :: String

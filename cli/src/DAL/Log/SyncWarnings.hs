{-# LANGUAGE MultiWayIf #-}

-- | What @ge@ warns of when it opens a synced graph
-- (docs/storage-sync/commands-and-configuration.md)
module DAL.Log.SyncWarnings
  ( syncWarnings,
    SyncState (..),
    warningsOf,
    waitingRequest,
    leastFreeSpace,
  )
where

import DAL.Log.Database
import DAL.Log.ServiceConfiguration
import DAL.Log.Wants (engineRuns)
import DAL.SQLite.Database
import DAL.SQLite.Operation (maxDrift)
import Data.Time (getCurrentTime, nominalDay, utcToLocalZonedTime, zonedTimeToUTC)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import MyPrelude
import System.Directory (makeAbsolute)
import System.Directory.LocalDisk (freeSpace)
import Utils.PrintedCommand (shellCommand, shellWord)

syncWarnings :: LogGraph -> IO [Text]
-- (its commands must work in any directory)
syncWarnings g = warningsOf . pack <$> makeAbsolute g.directory <*> getCurrentTime <*> syncState g

-- | What the warnings are about
data SyncState = SyncState
  { isSynced :: Bool,
    -- | whether an engine syncs the graph
    runs :: Bool,
    isRetired :: Bool,
    -- | whether the disk is full, which an engine can't record then
    isDiskFull :: Bool,
    -- | whether damage took changes out of the log
    hasLostChanges :: Bool,
    -- | a move or a merge that waits for the next engine
    origin :: Maybe Origin,
    -- | where the graph is by its database, and by its configuration, which
    -- matters only without such a request
    place :: Maybe Place,
    configuredPlace :: Maybe Place,
    -- | whether it is a new device that still reads the graph's history
    isJoining :: Bool,
    -- | whether the engine has yet to find the graph's place in the bucket empty
    isFirstSyncPending :: Bool,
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
  | not s.isSynced = places "" <> map (unreadable ". ") (toList s.unreadableEntry) <> lost
  | otherwise = concat [notRunning, lost, clock, failed, map notice (filter isNew s.notices)]
  where
    notRunning
      -- a rejoin is refused until the graph is where its configuration names it
      | s.isRetired,
        null (places waiting'),
        not (s.runs && any isRemoteChanged s.lastErrors) =
          -- a rejoin needs an engine
          let stops = if s.runs then [] else stopped
              before
                | not (null stops) = Just "resume"
                | not (s.runs || s.isConfigured) = Just "add"
                | otherwise = Nothing
           in ( "this device is retired from the graph, so changes made here reach no other device; "
                  <> foldMap (\name -> "after " <> command name <> ", ") before
                  <> command "rejoin"
                  <> " makes it a new device (device-retired)"
              )
                : stops
      | s.runs = places waiting'
      | not (null reasons) = reasons
      | not s.isConfigured =
          [ "this graph is synced, but syncing isn't set up for it on this device"
              <> waiting
              <> command "add"
              <> " configures it (not-configured)"
          ]
      | otherwise =
          [ "sync isn't running"
              <> waiting
              <> "Turn on “Sync service” in the sync settings of Nodal, or off and on again if it is on. "
              <> command "status"
              <> " says more (sync-service-not-running)"
          ]
    -- each of them alone keeps the graph from syncing
    reasons =
      places waiting'
        <> stopped
        <> map (unreadable waiting) (toList s.unreadableEntry)
    stopped = map paused (toList s.pausedSince) <> map unfinished s.recoveries
    lost =
      [ "damage took changes out of the log. "
          <> command "rebuild"
          <> ( if s.isSynced
                 then " gets back what the bucket has of them, or says what helps"
                 else " goes on without them if nothing of them shows in the graph, or says what helps"
             )
          <> " (log-incomplete)"
      | s.hasLostChanges
      ]
    unreadable end reason =
      "the sync configuration has an entry for this graph that can't be read, since "
        <> reason
        <> end
        <> ( if s.isBucketKnown
               then command "add"
               else
                 -- no command to run as it is, so not marked as one
                 "ge sync add "
                   <> shellWord dir
                   <> " --endpoint <url> --bucket <bucket> --prefix <prefix> (and --region if the bucket needs another one than auto)"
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
    -- both need no engine to be known, and so a local graph has them too
    places unsentToo =
      [ waitingRequest dir isStopped request <> unsentToo <> " (move-pending)"
      | Just request <- [s.origin]
      ]
        <> [ remoteChanged dir s recorded wanted unsentToo <> " (remote-changed)"
           | isNothing s.origin,
             -- an engine records it itself
             not s.runs,
             Just recorded <- [s.place],
             Just wanted <- [s.configuredPlace],
             recorded /= wanted
           ]
    isStopped = isJust s.pausedSince || not (null s.recoveries)
    waiting = waiting' <> ". "
    waiting'
      -- it isn't known then (see 'syncState')
      | s.unsent == 0 = ""
      | otherwise = "; " <> counted s.unsent "unsynced "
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
          <> intercalate "; " (ordNub errors)
          <> " (sync-error)"
      | not (null errors)
      ]
    -- an address with a mistake looks like a lost connection too, but doesn't
    -- get better
    failingForADay = do
      since <- s.failingSince
      -- while nothing tries, the time doesn't count
      guard (s.runs || not isStopped)
      guard (diffUTCTime now (zonedTimeToUTC since) >= nominalDay)
      pure (day (zonedTimeToLocalTime since))
    -- the engine records the retirement too, and that the places differ, which
    -- can be over since
    errors = [fullDisk | isNewlyFull] <> engineErrors
    engineErrors = filter (not . isSaidAlready) s.lastErrors
    fullDisk = "the disk with the graph is full; free some space, and syncing goes on by itself (disk-full)"
    isNewlyFull =
      s.isDiskFull
        -- without an engine, room alone doesn't help
        && s.runs
        && not s.isRetired
        -- a small write can still succeed
        && not (any ("(disk-full" `isInfixOf`) engineErrors)
    isSaidAlready e =
      s.isRetired && "(device-retired)" `isSuffixOf` e
        || not s.runs && isRemoteChanged e
    isRemoteChanged = isSuffixOf "(remote-changed)"
    -- an engine without the key records that as both, and would add a dismissed
    -- notice again
    isNew text = not (any ((`isSuffixOf` text) . (": " <>)) errors)
    notice text =
      text
        <> ( if isInvalid text
               then
                 "; "
                   <> counted s.invalidChanges ""
                   <> (if s.invalidChanges == 1 then " is" else " are")
                   <> " invalid (invalid-changes)"
               else ""
           )
        <> ". "
        <> command "dismiss"
        <> " dismisses the notices (sync-notice)"
    day = pack . formatTime defaultTimeLocale "%Y-%m-%d %H:%M"
    command = commandWith ""
    commandWith options name = commandOf name dir options
    counted n kind =
      (if n == mostUnsentCounted then "at least " else "")
        <> tshow n
        <> " "
        <> kind
        <> (if n == 1 then "change" else "changes")

commandOf :: Text -> Text -> Text -> Text
commandOf name dir options = shellCommand ("ge sync " <> name <> " " <> shellWord dir <> options)

-- | The move or merge that isn't finished, and what finishes it. It is also
-- true once the graph is at its new place and only the request is left, which
-- nobody but the service can tell why.
waitingRequest :: Text -> Bool -> Origin -> Text
waitingRequest dir isStopped o =
  what
    <> " isn't finished yet. "
    <> if isStopped
      then commandOf "resume" dir "" <> " starts syncing again, which finishes it"
      else "The sync service finishes it, and its log has the reason if that takes long"
  where
    what
      | o.kind == "move" =
          "a move of this graph from " <> bucketOf o.from <> " to " <> bucketOf o.to
      | otherwise =
          "a merge of this graph, "
            <> o.from.graph
            <> ", which "
            <> maybe "isn't synced" (("syncs with " <>) . shownRemote) o.from.remote
            <> ", into "
            <> shownPlace o.to
    bucketOf = maybe "no bucket" shownRemote . (.remote)

-- | The configuration names another place than the database, so nothing is sent.
-- The sync service says the same (RemoteHasChanged in GraphSync/PlaceOfAGraph.swift).
remoteChanged :: Text -> SyncState -> Place -> Place -> Text -> Text
remoteChanged dir s recorded wanted waiting =
  subject
    <> now
    <> (if isSame then maybe (shownPlace wanted) shownRemote wanted.remote else shownPlace wanted)
    <> ". Nothing is sent or received"
    <> waiting
    <> ". "
    <> waysOut
  where
    isSame = recorded.graph == wanted.graph
    subject = if isSame then "this graph" else "this graph, " <> recorded.graph <> ","
    now
      | not s.isSynced = " isn't synced, but its configuration names "
      | otherwise = case recorded.remote of
          Just remote -> " syncs with " <> shownRemote remote <> ", but its configuration names "
          Nothing -> " doesn't say which bucket it syncs with, and its configuration names "
    waysOut
      | s.isJoining =
          "This device hasn't read the whole history of its graph yet, so the graph can't go there. \
          \If the configuration is wrong, "
            <> add
            <> " corrects it. Otherwise stop its syncing with "
            <> commandOf "pause" dir ""
            <> ", quit the programs that have it open, move the directory away, and join the other\
               \ one again. Nothing is lost then, since nothing was written here"
      | isSame && s.isSynced && not s.isRetired && not isRefused =
          "If the graph was moved there, "
            <> commandOf "repair" dir ""
            <> " moves this copy too"
            <> if isNothing recorded.remote
              then ""
              else ". If it is to stay where it is, " <> add <> " corrects the configuration"
      | isSame && s.isRetired =
          "This device is retired, so it can go there only as a new device. If the graph was moved there, "
            <> merge
            <> " does that"
            <> if isNothing recorded.remote
              then ""
              else
                ". If it is to stay where it is, "
                  <> add
                  <> " corrects the configuration, and then "
                  <> commandOf "rejoin" dir ""
                  <> " makes it a new device"
      | otherwise =
          "If it was merged into the graph there, "
            <> merge
            <> " merges this copy too"
            <> if isSame then "" else ". If it is to sync as a graph of its own, " <> add <> " does that"
    -- another copy of the graph was in the bucket first
    isRefused = s.isFirstSyncPending && any ("(graph-already-exists)" `isInfixOf`) s.lastErrors
    add = withRemote "add" "" recorded.remote
    merge = withRemote "join --merge" (" " <> wanted.graph) wanted.remote
    withRemote name more = \case
      Nothing -> commandOf name dir more
      Just remote ->
        commandOf
          name
          dir
          ( more
              <> " --endpoint "
              <> shellWord remote.endpoint
              <> " --bucket "
              <> shellWord remote.bucket
              <> " --prefix "
              <> shellWord remote.prefix
          )
          <> " (and --region if the bucket needs another one than auto)"

shownRemote :: Remote -> Text
shownRemote remote =
  remote.endpoint
    <> " bucket "
    <> remote.bucket
    <> (if null remote.prefix then "" else " prefix " <> remote.prefix)

shownPlace :: Place -> Text
shownPlace place =
  "graph " <> place.graph <> maybe ", which no bucket holds" ((" with " <>) . shownRemote) place.remote

-- | Counting more changes takes too long.
mostUnsentCounted :: Int64
mostUnsentCounted = 100000

-- | With less free than this, in bytes, the disk counts as full, by the same
-- number in the app, where the reason stands (GraphLogStore/AllFiles.swift)
leastFreeSpace :: Int64
leastFreeSpace = 50000000

isInvalid :: Text -> Bool
isInvalid = ("invalid change: " `isPrefixOf`)

-- | The sync engine records most of it in the database.
syncState :: LogGraph -> IO SyncState
syncState g = handle (throwIO . databaseFailure) do
  isSynced <- (== Synced) <$> graphMode g.database
  runs <- if isSynced then engineRuns g.directory else pure False
  isDiskFull <- maybe False (< leastFreeSpace) <$> freeSpace g.directory
  -- a local graph can have an entry too
  configuration <- if runs then pure Unknown else configured g.directory
  retired <-
    rows
      "SELECT 1 FROM device WHERE retired_ms IS NOT NULL \
      \  AND device = (SELECT value FROM meta WHERE key = 'device_id')"
  -- The index change_not_sent, which this counts by, can lack changes without a
  -- word, or can be missing. So with 0, no warning says that nothing waits:
  -- somebody could give up the directory by that. An exact count reads the
  -- whole table, too much for each start. ge sync status counts exactly.
  unsent <-
    number
      <$> rows
        ( "SELECT count(*) FROM (SELECT 1 FROM change WHERE not_sent = 1 LIMIT "
            <> tshow mostUnsentCounted
            <> ")"
        )
  -- By the index of the changes' names first, for the same reason, which can still
  -- have a change that its table has lost. ge sync status finds that too.
  hasLostChanges <-
    let lacks = fmap isJust . lostNumbers g.database
     in keepsNumbers g.database <&&> lacks "change" <&&> lacks "change NOT INDEXED"
  graph <- rows "SELECT lower(hex(value)) FROM meta WHERE key = 'graph_id'"
  remote <- state "remote"
  firstSync <- state "first_sync_pending"
  maintenance <- graphMaintenance g.database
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
      place = do
        id' <- headMay (text graph)
        pure Place {graph = id', remote = either (const Nothing) Just . eitherDecodeStrict . encodeUtf8 =<< headMay (text remote)}
  pausedSince <- traverse local (entry >>= (.pausedSince))
  recoveries <- for (maybe [] (.recoveries) entry) \mark -> (mark.kind,) <$> local mark.since
  pure
    SyncState
      { isRetired = not (null retired),
        origin = entry >>= (.origin),
        configuredPlace = (.place) <$> entry,
        hasLostChanges,
        isJoining = maintenance == Just "joining",
        isFirstSyncPending = not (null firstSync),
        isBucketKnown = isJust (place >>= (.remote)),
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

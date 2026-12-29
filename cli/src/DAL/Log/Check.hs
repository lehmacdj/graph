{-# LANGUAGE MultiWayIf #-}

-- | Checking a SQLite graph, for @fsck@: its database, its log, the tables that
-- the log gives (docs/storage-sync-next/local-database.md, "The log"), and its
-- files.
--
-- All but the files is checked on a copy of the database in a temporary
-- directory. So the graph is held in one read transaction only for as long as
-- copying its pages takes: a longer one would keep the WAL from being reset, and
-- it would grow with all that other programs write meanwhile.
--
-- Nothing that the database holds is taken to be what it should be. A value is
-- read only once SQL has said that it isn't too long ('cell'), lists are read
-- piece by piece or up to a limit, and what is printed is escaped.
module DAL.Log.Check
  ( checkSQLiteGraph,
    applyStored,

    -- * Tests
    Trial (..),
    checkSQLiteGraphWith,
  )
where

import DAL.Log.Backup (copyDatabase, counted, damageOf, needingFiles)
import DAL.Log.Blobs
import DAL.Log.Database
import DAL.Log.Items (itemCap)
import DAL.Log.Operation
import DAL.Log.Places (isInICloudDrive, isWithin)
import DAL.Log.ServiceConfiguration (Configured (Configured), Entry (..), Place (..), configured)
import DAL.Log.ServiceConfiguration qualified as Service
import DAL.Log.Store (applyAction, nidValue, toNID)
import DAL.SQLite.Database
import Data.ByteString qualified as B
import Data.Char (isControl)
import Data.Foldable qualified as Foldable
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding (decodeLatin1, decodeUtf8')
import Data.Text.Encoding.Error (UnicodeException)
import Database.SQLite3 (SQLError (..))
import Database.SQLite3 qualified as Direct
import Error.SystemFailure (systemReason)
import Error.UserError
import Models.NID
import MyPrelude hiding (index, say)
import System.Directory hiding (isSymbolicLink)
import System.FilePath (takeDirectory)
import System.Posix.Files (FileStatus, getSymbolicLinkStatus, isDirectory, isRegularFile, isSymbolicLink)
import System.Posix.Types (DeviceID, FileID)
import Utils.PrintedCommand (shellCommand, shellWord)

-- | What helps against a problem
data Cure
  = -- | making the tables again from the log
    Rebuild
  | -- | nothing in place: the log or the database itself is damaged
    Replace
  | -- | getting the file again
    GetFile
  | -- | that too, once what is in its place has been moved away
    MoveAway
  | -- | making the directory of files again
    MakeDirectory
  | -- | that too, once what is in its place has been moved away
    ReplaceDirectory
  | -- | nothing of ours: another program made an index or a trigger. Whether a
    -- rebuild refuses because of it
    Foreign Bool
  | -- | It is no damage, but something that couldn't be checked.
    Unchecked
  deriving stock (Eq, Ord, Show)

-- | What was found so far, and how it is said
data Report = Report
  { say :: Text -> IO (),
    trial :: Trial,
    -- | where the copy is made
    temporary :: FilePath,
    -- | how many problems there are of each kind, which its code names
    problems :: IORef (Map (Cure, Text) Int)
  }

-- | What tests do to a check
data Trial = Trial
  { -- | run when a part begins, given what it is
    onPart :: Text -> IO (),
    -- | the most pages that the copy may have, as on a disk with too little space
    maxPages :: Maybe Int64
  }

-- | Of each kind of problem, so many are described
mostDescribed :: Int
mostDescribed = 10

-- | Problems of one kind: how many there are, and descriptions of the first
found :: Report -> Cure -> Text -> Int -> [Text] -> IO ()
found report cure code count descriptions = do
  before <- findWithDefault 0 (cure, code) <$> readIORef report.problems
  for_ (take (mostDescribed - before) descriptions) \description ->
    report.say (shortened 3000 description <> " (" <> code <> ")")
  modifyIORef' report.problems (Map.insertWith (+) (cure, code) count)

foundOne :: Report -> Cure -> Text -> Text -> IO ()
foundOne report cure code description = found report cure code 1 [description]

-- | What is no damage, and should have been checked
notChecked :: Report -> Text -> Text -> IO ()
notChecked report code what = foundOne report Unchecked code ("could not check " <> what)

shortened :: Int -> Text -> Text
shortened most t = if T.compareLength t most == GT then T.take most t <> "…" else t

-- | Do a part of the check, named as in "… can't be read". If the database can't
-- be read in it, that is damage, and the other parts go on.
part :: Report -> Text -> IO a -> IO (Maybe a)
part report = partCuredBy report Replace

-- | The same, given what helps if the database can't be read in this part
partCuredBy :: Report -> Cure -> Text -> IO a -> IO (Maybe a)
partCuredBy report cure what action = do
  report.trial.onPart what
  (Just <$> action)
    `catches` [ Handler \(e :: SQLError) ->
                  if
                    | isDamage e -> unreadable (reasonOf e)
                    | e.sqlError == Direct.ErrorFull -> Nothing <$ noSpace report what
                    | otherwise -> Nothing <$ notChecked report "check-incomplete" (what <> ": " <> reasonOf e),
                Handler \(_ :: UnicodeException) -> unreadable "it has text that is no UTF-8",
                Handler \(e :: UserError) -> unreadable (tshow e)
              ]
  where
    unreadable why = do
      foundOne report cure "database-damaged" (what <> " can't be read: " <> why)
      Nothing <$ notChecked report "check-incomplete" ("the rest of " <> what)

isDamage :: SQLError -> Bool
isDamage e = e.sqlError `elem` [Direct.ErrorCorrupt, Direct.ErrorNotADatabase]

-- | (This has none of the advice of 'databaseFailure', which is given at the end.)
reasonOf :: SQLError -> Text
reasonOf e = shortened 300 e.sqlErrorDetails <> " (" <> databaseCode e <> ")"

noSpace :: Report -> Text -> IO ()
noSpace report what =
  notChecked report "disk-full" $
    what
      <> ": fsck checks a copy of the graph's database, for which there is too little space in "
      <> pack report.temporary
      <> ". Free some, or set TMPDIR to a directory with more"

-- | Check the graph in this directory, and say what is found and what couldn't be
-- checked. Fails if there is either. The graph is only read. Which file its database
-- is can be given, if it is open.
checkSQLiteGraph :: (Text -> IO ()) -> Maybe (DeviceID, FileID) -> FilePath -> IO ()
checkSQLiteGraph = checkSQLiteGraphWith Trial {onPart = const (pure ()), maxPages = Nothing}

checkSQLiteGraphWith :: Trial -> (Text -> IO ()) -> Maybe (DeviceID, FileID) -> FilePath -> IO ()
checkSQLiteGraphWith trial say' opened directory = do
  source <- makeAbsolute directory
  temporary <- placeForCopy source
  report <- Report (say' . printable) trial temporary <$> newIORef mempty
  file <- databaseFileIn source
  let checkThere = do
        now <- databaseFileIn source
        unless (now == fromMaybe file (Just <$> opened)) . throwIO . OtherError $
          "the graph at "
            <> pack source
            <> " was moved away or replaced, so fsck stopped; run it again where the graph is"
            <> " now (graph-moved)"
  checkThere
  outcome <- withTempDirectory temporary "ge-fsck" \scratch -> do
    isCopied <- copyForCheck report checkThere source scratch
    if isCopied
      then bracket (openDatabaseReadOnly scratch) closeDatabase (checkCopy report source scratch)
      else pure noOutcome
  checkThere
  problems <- readIORef report.problems
  for_ (mapToList problems) \((_, code), count) ->
    when (count > mostDescribed) . report.say $
      "… and " <> tshow (count - mostDescribed) <> " more like these (" <> code <> ")"
  -- (a command in it is escaped already)
  traverse_ report.say (advice (pack source) outcome (keys problems))
  let (unchecked, damage) = partition ((== Unchecked) . fst . fst) (mapToList problems)
  if null problems
    then report.say $ "no damage found in " <> counted outcome.changes "change" <> " and " <> counted outcome.files "file"
    else throwIO (SQLiteCheckFailed (sum (map snd damage)) (sum (map snd unchecked)))

-- | Without what a terminal would do something for
printable :: Text -> Text
printable = concatMap \c -> if isControl c then T.dropEnd 1 (T.drop 1 (tshow (singleton c :: Text))) else singleton c

-- | The directory for temporary files, unless the copy would be synced from there
-- or be a part of the graph
placeForCopy :: FilePath -> IO FilePath
placeForCopy source = do
  temporary <- getTemporaryDirectory >>= makeAbsolute
  let refuse why =
        throwIO . OtherError $
          "fsck checks a copy of the graph's database in the directory for temporary files, and "
            <> pack temporary
            <> why
            <> ". Set TMPDIR to another directory"
  unlessM (doesDirectoryExist temporary) $ refuse " isn't there (no-temporary-directory)"
  whenM (isInICloudDrive temporary) $ refuse " is in iCloud Drive, which would upload it (target-in-icloud)"
  whenM (temporary `isWithin` source) $ refuse " is in the graph's own directory (target-in-graph)"
  pure temporary

-- | What the advice and the last line go by
data Outcome = Outcome
  { -- | how many changes of the log, and how many files, were checked
    changes :: Int,
    files :: Int,
    mode :: Maybe Mode,
    -- | whether a rebuild can read all that it has to, and isn't refused
    canRebuild :: Bool,
    -- | whether a newer program wrote what a rebuild has to read
    needsNewer :: Bool,
    maintenance :: Maybe Text,
    -- | how many changes aren't uploaded. Nothing if that isn't certain
    unsent :: Maybe Int,
    -- | whether the changes seem to be there, so that the damage is in what is beside
    -- them
    hasLog :: Bool,
    -- | whether SQLite's check found damage, which emptying the tables cures
    isCured :: Bool,
    -- | why @ge sync repair@ would be refused, if it would
    noRepair :: Maybe Text,
    -- | what has to come before it: commands, and what each does
    beforeRepair :: [(Text, Text)],
    -- | why a rebuild can't get from the bucket now what the log has lost, and what
    -- helps against that
    unreachable :: Maybe Text
  }

noOutcome :: Outcome
noOutcome = Outcome {changes = 0, files = 0, mode = Nothing, canRebuild = False, needsNewer = False, maintenance = Nothing, unsent = Nothing, hasLog = False, isCured = False, noRepair = Just "its database can't be read", beforeRepair = [], unreachable = Nothing}

-- | What helps against these problems, for the graph in this directory. A command is
-- named only if it isn't refused. The files come first: ge backup, which is named
-- before a rebuild, refuses a graph whose directory of files is gone.
advice :: Text -> Outcome -> [(Cure, Text)] -> [Text]
advice dir outcome problems =
  [ shellCommand ("mkdir " <> shellWord (dir <> "/blobs"))
      <> " makes the directory of files again. The files that were in it have to come from a backup"
  | helps MakeDirectory
  ]
    <> [ "What is in the place of a file, or of a directory of them, has to be moved away first. Copy"
           <> " nothing onto it: that could overwrite what it leads to. Then what is missing can be"
           <> " copied there from a backup of the graph"
       | helps MoveAway
       ]
    <> [ "What is in the place of the directory of files, "
           <> dir
           <> "/blobs, has to be moved away first. Only then "
           <> shellCommand ("mkdir " <> shellWord (dir <> "/blobs"))
           <> " makes the directory again. After that, the files that were in it have to come from a backup"
       | helps ReplaceDirectory
       ]
    <> [ "What no graph has was made by another program. Whoever made it has to remove it there. Then run"
           <> " fsck again"
       | helps (Foreign True) || helps (Foreign False)
       ]
    <> [ "A file that is missing or damaged here can be copied from a backup of the graph, to the"
           <> " same place in blobs/"
           <> if outcome.mode == Just Synced
             then ". If the bucket has it, the sync service also downloads it when something reads that data"
             else ""
       | helps GetFile || (Unchecked, "blob-missing") `elem` problems
       ]
    <> [ if outcome.canRebuild && not (helps Replace)
           then
             "The tables can be made again from the log. That "
               <> keepsTheLog outcome.mode
               <> ". But something can come back whose removal the log has lost, or has in a change that waits. "
               <> (if outcome.isCured then "What only the damaged tables still say of changes that the log has lost would go. " else "")
               <> (if any ((== "log-incomplete") . snd) problems then "What the log has lost comes back only as far as the bucket has it. " else "")
               <> "So"
               <> " make a backup of the graph with ge backup first, and then run "
               <> shellCommand ("ge sync rebuild " <> shellWord dir)
               <> ". It needs the sync service of the Nodal app, also for a graph that isn't synced"
           else "The tables could be made again from the log, but " <> refusal
       | helps Rebuild
       ]
    <> [ "Nothing repairs in place a damaged log, or anything else that a rebuild doesn't make again."
           <> " Keep the graph's directory"
           <> ( if
                  | (Replace, "log-incomplete") `elem` problems -> ": it may still show what its log has lost. "
                  | outcome.hasLog -> ": the newest edits are most likely still in it. "
                  | otherwise -> ". "
              )
           <> case outcome.mode of
             Just Synced -> joinAgain
             Just Local -> useBackup
             Nothing -> useBackup <> ". If the graph is synced: " <> joinAgain
       | helps Replace
       ]
  where
    helps cure = cure `elem` map fst problems
    refusal
      | helps Replace = "more than those tables is damaged. What helps against that is said below"
      | otherwise = "a rebuild refuses now, since " <> reason
    reason
      | helps (Foreign True) = "the database has what no graph has. It can run once that is removed"
      | Just why <- outcome.unreachable = "the changes that the log has lost are in the bucket, which can't be read now: " <> why <> ". Run fsck again after that"
      | outcome.needsNewer = "a newer program wrote some changes. Update the Nodal app and ge, and run fsck again"
      | Just what <- outcome.maintenance, what /= "rebuilding" = "the graph is being changed (" <> what <> "). Run fsck again when that is done"
      | otherwise = "not all of the log could be read, as said above. Run fsck again when it can be"
    useBackup = "A backup lacks what was edited since it was made"
    joinAgain =
      sendUnsent <> ". Then move the directory away as a whole and join the graph again with ge sync join. Keep the old one, since a new join lacks what isn't uploaded"
    sendUnsent = case outcome.noRepair of
      Nothing ->
        concat [shellCommand (command <> shellWord dir) <> " " <> does <> ". " | (command, does) <- outcome.beforeRepair]
          <> (if null outcome.beforeRepair then "While" else "After that, while")
          <> " the sync service runs, "
          <> shellCommand ("ge sync repair " <> shellWord dir)
          <> " sends what only this device has, as far as it finds it and can read it"
      -- (the sync service goes on with a rebuild before it sends anything)
      Just why -> case outcome.unsent of
        Just 0 -> "Every change is uploaded"
        unsent ->
          let them = if unsent == Just 1 then "it" else "them"
           in maybe "Changes may not be uploaded" (\n -> counted n "change" <> (if n == 1 then " isn't uploaded" else " aren't uploaded")) unsent
                <> if outcome.maintenance == Just "rebuilding"
                  then ", and no command can send " <> them <> " from there, since the rebuild can't go on"
                  else ". ge sync repair could send " <> them <> ", but not now, since " <> why

-- | What a rebuild promises
keepsTheLog :: Maybe Mode -> Text
keepsTheLog mode =
  "keeps every change that the log holds"
    <> if mode == Just Synced then ", also those that aren't uploaded yet" else ""

-- | Copy the graph's database to this directory, in one read transaction. Whether
-- that worked. The action fails if the graph isn't at its place any more.
--
-- A connection that only reads leaves an empty WAL and its index where there were
-- none. They stay: only a connection that can write could remove them, and that
-- could change the graph, or make one where it was moved away.
copyForCheck :: Report -> IO () -> FilePath -> FilePath -> IO Bool
copyForCheck report checkThere source scratch = do
  report.trial.onPart "the copy"
  copied <- try $ bracket (needingFiles source (openDatabaseReadOnly source)) closeDatabase \conn -> do
    -- (before the copy is opened, whose errors have other reasons)
    _ <- needingFiles source (query conn "SELECT count(*) FROM sqlite_schema" [])
    bracket (openConnection (scratch </> databaseFileName)) closeDatabase \copy -> do
      for_ report.trial.maxPages \most -> executeScript copy ("PRAGMA max_page_count = " <> tshow most)
      copyDatabase conn copy
  checkThere
  case copied of
    Right () -> pure True
    Left (e :: SQLError) ->
      False
        <$ if
          | isDamage e -> do
              foundOne report Replace "database-damaged" ("the graph's database can't be read: " <> reasonOf e)
              notChecked report "check-incomplete" "the rest of the graph, since nothing of its database can be read"
          | e.sqlError == Direct.ErrorFull -> noSpace report "the graph"
          | otherwise ->
              notChecked report "check-incomplete" $
                "the graph: reading its database, or writing a copy in "
                  <> pack report.temporary
                  <> ", failed: "
                  <> reasonOf e

-- | Check the graph by the copy of its database, given the graph's directory, the
-- scratch directory and the copy in it
checkCopy :: Report -> FilePath -> FilePath -> Connection -> IO Outcome
checkCopy report source scratch copy = do
  isCured <- fromMaybe False <$> part report "SQLite's own check" (checkDatabase report scratch copy)
  -- for the tables that a rebuild empties
  let partOfTables = partCuredBy report (if isCured then Rebuild else Replace)
  try (handle (throwIO . databaseFailure) (checkGraph source copy)) >>= \case
    Left (e :: UserError) -> noOutcome <$ notChecked report "check-incomplete" ("what the database holds: " <> tshow e)
    Right () -> withReplay scratch \replay -> do
      _ <- part report "the schema of the database" (checkSchema report copy)
      (mode, maintenance, isRetired, graph) <- fromMaybe (Nothing, Nothing, False, Nothing) <$> part report "the table meta" (stateOf copy)
      let isRebuilding = maintenance == Just "rebuilding"
      _ <- part report "the tables beside the log" (checkRows report copy)
      when isRebuilding . void $ part report "what is still to be applied" (checkPending report copy)
      entry <- configured source
      losses <-
        part report "what the log has lost" $
          checkLosses report copy isCured isRebuilding (bucketReading (shellWord (pack source)) isRetired mode entry <$> placeOf copy)
      logged <- part report "the log" (checkLog report copy replay isRebuilding (maybe Replace (.cure) losses))
      isDamaged <- any ((`elem` [Replace, Foreign True]) . fst) . keys <$> readIORef report.problems
      let readsAll = maybe False (\l -> l.unread == 0 && l.newer == 0) logged
          unreachable = (.unreachable) =<< losses
          canRebuild = readsAll && not isDamaged && isNothing unreachable && (isNothing maintenance || isRebuilding)
          isWhole = maybe False (not . (.hasLost)) losses && maybe False (not . (.lacksChanges)) logged
          tables = "whether the tables have what the log gives, since "
      if
        | Just what <- maintenance ->
            notChecked report ("graph-in-maintenance: " <> what) $
              tables
                <> "the graph is being changed"
                <> if canRebuild && isRebuilding
                  then
                    ". If that was interrupted, it can go on. That "
                      <> keepsTheLog mode
                      <> ": "
                      <> shellCommand ("ge sync rebuild " <> shellWord (pack source))
                  else ""
        | not readsAll -> notChecked report "check-incomplete" (tables <> "not all of the log can be read")
        | not isWhole -> notChecked report "check-incomplete" (tables <> "the log isn't whole")
        | otherwise -> void $ part report "what the log gives" do
            replayLog copy replay
            for_ comparedTables \table ->
              partOfTables ("the table " <> table.name) (compareTable report replay table)
            differs <- any (("tables-differ: " `isPrefixOf`) . snd) . keys <$> readIORef report.problems
            for_ logged \l ->
              when (differs && l.needlesslyWaiting > 0) . report.say $
                (if l.needlesslyWaiting == 1 then "1 change that this ge can read waits" else tshow l.needlesslyWaiting <> " changes that this ge can read wait")
                  <> " for an update of the sync service, without effect until then. If it can read "
                  <> (if l.needlesslyWaiting == 1 then "it" else "them")
                  <> " by now, a rebuild is enough"
      unless readsAll $ notChecked report "check-incomplete" "files that only the changes name which can't be read"
      -- (whatever is wrong with them is found above)
      let quietly = handle (\(_ :: SQLError) -> pure Nothing)
          isOK check = (== [[SQLText "ok"]]) <$> query copy ("PRAGMA " <> check) []
          number statement = query copy statement [] <&> \rows -> headMay [fromIntegral n | [SQLInteger n] <- rows]
      -- SQLite's check doesn't report a row that only the index names. The bucket may
      -- lack what was sent if a repair hasn't ended, or if a listing showed it
      unsent <-
        quietly $
          ((&&) (maybe False (not . (.hasLost)) losses) <$> isOK "integrity_check(change)") >>= bool (pure Nothing) do
            number
              "SELECT CASE WHEN EXISTS (SELECT 1 FROM sync_state WHERE key = 'repair')\
              \ OR EXISTS (SELECT 1 FROM sync_state s, json_each(s.value) r JOIN change c\
              \ ON c.n BETWEEN json_extract(r.value, '$[0]') AND json_extract(r.value, '$[1]')\
              \ WHERE s.key = 'missing_changes' AND c.state <> 0) THEN NULL ELSE\
              \ (SELECT count(*) FROM (SELECT n FROM change NOT INDEXED WHERE not_sent <> 0\
              \ UNION SELECT n FROM change INDEXED BY change_not_sent WHERE not_sent = 1)) END"
      hasRows <-
        quietly $
          (and <$> traverse isOK ["quick_check(change)", "quick_check(change_part)"]) >>= bool (pure Nothing) do
            number
              "SELECT (SELECT count(*) FROM change NOT INDEXED)\
              \ >= (SELECT count(*) FROM change INDEXED BY sqlite_autoindex_change_1)"
      files <- fromMaybe 0 <$> part report "the names of files" (checkFiles report source mode replay)
      pure
        Outcome
          { changes = maybe 0 (.count) logged,
            files,
            mode,
            canRebuild,
            needsNewer = maybe False ((> 0) . (.newer)) logged,
            maintenance,
            unsent,
            hasLog = maybe False ((== 0) . (.unread)) logged && hasRows == Just (1 :: Int),
            isCured,
            noRepair =
              if
                | isNothing mode || isNothing graph -> Just "its mode, its graph id or its device id can't be read"
                | isJust maintenance -> Just "the graph is being changed"
                | Configured e <- entry ->
                    if
                      | Just e.place.graph /= graph ->
                          Just "the sync service is set up for another graph in this directory"
                      | isJust e.origin || not (null e.recoveries) -> Just "a move or a merge of it isn't finished"
                      | otherwise -> Nothing
                | Service.Unreadable why <- entry -> Just ("its entry in the configuration of the sync service can't be read: " <> why)
                | otherwise -> Nothing,
            beforeRepair =
              case entry of
                Configured e -> [("ge sync resume ", "starts its syncing again") | isJust e.pausedSince]
                _ -> [("ge sync add ", "sets it up to sync on this device again")]
                <> [("ge sync rejoin ", "makes this retired device a new one") | isRetired],
            unreachable
          }

-- | The graph's mode, its maintenance, whether its device is retired, and its id, if
-- that of its device is valid too. What isn't valid of them is found by 'checkRows'.
stateOf :: Connection -> IO (Maybe Mode, Maybe Text, Bool, Maybe Text)
stateOf copy = do
  mode <- one "SELECT value FROM meta WHERE key = 'mode' AND value IN ('local', 'synced')"
  maintenance <-
    one $
      "SELECT CASE WHEN value IN ("
        <> maintenances
        <> ") THEN value ELSE 'unknown' END FROM meta WHERE key = 'maintenance'"
  retired <-
    one
      "SELECT 'retired' FROM device WHERE retired_ms IS NOT NULL\
      \ AND device = (SELECT value FROM meta WHERE key = 'device_id')"
  graph <-
    one
      "SELECT lower(hex(value)) FROM meta WHERE key = 'graph_id' AND (SELECT count(*) FROM meta\
      \ WHERE key IN ('graph_id', 'device_id') AND typeof(value) = 'blob' AND octet_length(value) = 16) = 2"
  pure (mode <&> \m -> if m == "local" then Local else Synced, maintenance, isJust retired, graph)
  where
    one statement = (\rows -> headMay [t | [SQLText t] <- rows]) <$> query copy statement []

maintenances :: Text
maintenances = "'joining', 'rebuilding', 'migrating', 'removing'"

-- | SQLite's own check, of its pages and of what it knows of the rows and indexes.
-- Whether it finds damage that is cured by emptying the tables that a rebuild makes
-- again. This is tried on the copy, in this directory, as the rebuild does it.
checkDatabase :: Report -> FilePath -> Connection -> IO Bool
checkDatabase report scratch copy = do
  damage <- damageOf most copy
  isCured <-
    if null damage
      then pure False
      else handle (\(_ :: SQLError) -> pure False) $
        bracket (openConnection (scratch </> databaseFileName)) closeDatabase \conn -> do
          executeScript conn $
            "BEGIN IMMEDIATE; " <> concat ["DELETE FROM " <> table.name <> "; " | table <- comparedTables]
          null <$> damageOf 1 conn
  for_ damage \problem ->
    foundOne
      report
      (if isCured then Rebuild else Replace)
      "database-damaged"
      ("SQLite's check of the database found: " <> shortened 300 (intercalate ", " (T.lines problem)))
  when (length damage >= most) $
    report.say "SQLite's check stopped there, and there may be more"
  pure isCured
  where
    most = 20

-- | Compare the tables and indexes with those that every graph has. SQLite's check
-- doesn't miss one that is gone. One that is too much, such as a unique index or a
-- trigger, can stop edits, and the sync service refuses to rebuild the tables with it.
checkSchema :: Report -> Connection -> IO ()
checkSchema report copy = do
  isKept <- keepsNumbers copy
  let -- see 'keepsNumbers'
      inWords = \case
        SQLBlob sql -> Just (words ((if isKept then id else T.replace " AUTOINCREMENT" "") (decodeLatin1 sql)))
        _ -> Nothing
  expected <- bracket (openConnection ":memory:") closeDatabase \conn -> do
    executeScript conn schema
    query conn "SELECT name, CAST(sql AS BLOB) FROM sqlite_schema WHERE sql IS NOT NULL AND (name <> 'sqlite_sequence' OR ?)" [SQLInteger (bool 0 1 isKept)]
  names <- for [(name, sql) | [SQLText name, SQLBlob sql] <- expected] \(name, sql) -> do
    actual <-
      query
        copy
        "SELECT CASE WHEN octet_length(sql) <= 10000 THEN CAST(sql AS BLOB) END FROM sqlite_schema WHERE name = ?"
        [SQLText name]
    unless (map (map inWords) actual == [[inWords (SQLBlob sql)]]) . foundOne report Replace "schema-damaged" $
      "the table or index " <> name <> " of the database is missing, or isn't as every graph has it"
    pure name
  -- SQLite makes tables whose names nobody else can give, and indexes without a
  -- definition. The name alone says nothing: writable_schema allows any.
  let others =
        " FROM sqlite_schema WHERE sql IS NOT NULL AND NOT (type = 'table' AND name LIKE 'sqlite\\_%' ESCAPE '\\')\
        \ AND name NOT IN ("
          <> intercalate ", " (map (const "?") names)
          <> ")"
      ofRebuild =
        "type IN ('index', 'trigger') AND tbl_name COLLATE NOCASE IN ('meta', 'change', 'change_part', 'edge', 'node',\
        \ 'node_time', 'tombstone', 'data', 'sync_state', 'segment', 'segment_change', 'device')"
  for_ [(True, ofRebuild), (False, "NOT (" <> ofRebuild <> ")")] \(isRefused, condition) -> do
    count <- query copy ("SELECT count(*)" <> others <> " AND " <> condition) (map SQLText names)
    examples <- query copy ("SELECT type, " <> cell "name" <> others <> " AND " <> condition <> " LIMIT " <> tshow mostDescribed) (map SQLText names)
    unless (null examples) $
      found
        report
        (Foreign isRefused)
        "schema-damaged"
        (sum [fromIntegral n | [SQLInteger n] <- count])
        [ "the database has something that no graph has: "
            <> unwords (map shownCell row)
            <> (if isRefused then ". A rebuild refuses because of it" else "")
        | row <- examples
        ]

-- | Check what other tables than those that the log gives have, as far as
-- docs/storage-sync-next/local-database.md says what it must be
checkRows :: Report -> Connection -> IO ()
checkRows report copy = checkConditions report copy Replace checks
  where
    metaRow key valid =
      ( "invalid-row",
        "the table meta lacks a valid " <> key,
        "(SELECT 1) WHERE NOT EXISTS (SELECT 1 FROM meta WHERE key = '" <> key <> "' AND " <> valid <> ")"
      )
    invalid table condition =
      ("invalid-row", "a row of the table " <> table <> " is invalid", table <> " WHERE " <> condition)
    checks :: [(Text, Text, Text)]
    checks =
      [ metaRow "graph_id" "typeof(value) = 'blob' AND octet_length(value) = 16",
        metaRow "device_id" "typeof(value) = 'blob' AND octet_length(value) = 16",
        metaRow "mode" "value IN ('local', 'synced')",
        metaRow "hlc_wall" "typeof(value) = 'integer'",
        metaRow "hlc_counter" "typeof(value) = 'integer' AND value BETWEEN 0 AND 4294967295",
        metaRow "pin_all" "typeof(value) = 'integer' AND value IN (0, 1)",
        ( "invalid-row",
          "the table meta has a maintenance that there isn't",
          "meta WHERE key = 'maintenance' AND (value IS NULL OR value NOT IN (" <> maintenances <> "))"
        ),
        -- (the uploads begin after 0, and after the largest, no edit gets a number)
        invalid "change" "n < 1 OR n = 9223372036854775807",
        invalid "change" "state = 4 AND octet_length(device) <> 16",
        ( "invalid-row",
          "a part of a large change is there without its change",
          "change_part p LEFT JOIN change c ON c.n = p.change WHERE c.state <> 0 AND (c.length IS NULL OR c.bytes IS NOT NULL)"
        ),
        ( "invalid-row",
          "the parts of a large change aren't numbered from 0 on",
          "(SELECT min(part) AS first, max(part) AS last, count(*) AS count FROM change_part GROUP BY change)\
          \ WHERE first <> 0 OR last <> count - 1"
        ),
        invalid "segment" "octet_length(device) <> 16 OR octet_length(tag) <> 16 OR first < 1 OR first > last",
        invalid
          "device"
          "octet_length(device) <> 16 OR (retired_ms IS NULL) <> (retired_by IS NULL) OR octet_length(retired_by) <> 16",
        invalid "blob_want" "octet_length(hash) <> 32 OR pinned NOT IN (2, 4, 6) OR attempts < 0"
      ]

-- | Check that the tables have nothing of a change that is still to be applied, while a
-- rebuild is going on. A change is applied whole or not at all, and never twice, so a
-- rebuild that meets this empties the tables again.
checkPending :: Report -> Connection -> IO ()
checkPending report copy =
  checkConditions report copy Rebuild $
    ["edge", "node", "data"] <&> \table ->
      ( "invalid-row",
        "the table " <> table <> " has something of a change that is still to be applied",
        table <> " t JOIN change c ON c.n = t.change WHERE c.state = 1"
      )

-- | Whether the numbers of changes are never given twice, so that one that is gone shows.
-- The definition in older graphs doesn't say so, and nothing can be compared there. Once
-- no such graph is left, this can go, and with it what 'checkSchema' leaves out.
keepsNumbers :: Connection -> IO Bool
keepsNumbers copy =
  (not . null) <$> query copy "SELECT 1 FROM sqlite_schema WHERE type = 'table' AND name = 'change' AND sql LIKE '%AUTOINCREMENT%'" []

-- | What the log has lost, and what a rebuild does about it
data Losses = Losses
  { hasLost :: Bool,
    -- | whether a rebuild refuses because of it
    cure :: Cure,
    unreachable :: Maybe Text
  }

-- | Whether a rebuild can have the bucket read again
data BucketReading
  = Reads
  | -- | Not before something else is done, which this says
    NotNow Text
  | -- | Not as this device of this graph
    Never

-- | Whether an engine can read the bucket for the graph, given its directory as a word of a
-- command, whether its device is retired, its mode, its entry, and where the database
-- says that it is. A rebuild goes by the same (GraphSync/GraphRecovery.swift).
bucketReading :: Text -> Bool -> Maybe Mode -> Configured -> Maybe Place -> BucketReading
bucketReading dir isRetired mode entry place
  | isRetired || mode /= Just Synced || isNothing place = Never
  | otherwise = case entry of
      Configured e
        | isJust e.pausedSince || not (null e.recoveries) -> NotNow $ "its syncing is stopped, and " <> starts "resume"
        | isJust e.origin -> NotNow "a move or a merge of the graph has to end first, for which the sync service has to run"
        | Just e.place /= place -> NotNow $ "the configuration names another place than the graph. " <> shellCommand ("ge sync status " <> dir) <> " says what helps"
        | otherwise -> Reads
      Service.NotConfigured -> NotNow $ "the graph isn't set up to sync on this device, and " <> starts "add"
      Service.Unreadable why -> NotNow $ "its entry in the configuration of the sync service can't be read: " <> why
      Service.Unknown -> NotNow $ "the configuration of the sync service can't be read. If there is none, " <> starts "add"
  where
    starts command = shellCommand ("ge sync " <> command <> " " <> dir) <> " starts it"

-- | The graph and the bucket that the database names. Nothing also if they can't be read,
-- or while it isn't known whether the graph may be there.
placeOf :: Connection -> IO (Maybe Place)
placeOf copy = do
  rows <-
    query
      copy
      "SELECT lower(hex(m.value)), CAST(s.value AS TEXT) FROM meta m LEFT JOIN sync_state s ON s.key = 'remote'\
      \ AND octet_length(s.value) <= 10000 WHERE m.key = 'graph_id' AND octet_length(m.value) = 16\
      \ AND NOT EXISTS (SELECT 1 FROM sync_state WHERE key = 'first_sync_pending' AND value = 1)"
      []
  pure case rows of
    [[SQLText graph, SQLText remote]] -> Just Place {remote = either (const Nothing) Just (eitherDecodeStrict (encodeUtf8 remote)), ..}
    [[SQLText graph, _]] -> Just Place {remote = Nothing, ..}
    _ -> Nothing

-- | Look for changes that the log has lost, which no program deletes, given whether
-- emptying the tables cures damage in them, and whether a rebuild is going on. A rebuild
-- decides by the same whether it goes on (GraphLogStore/LostChanges.swift).
checkLosses :: Report -> Connection -> Bool -> Bool -> IO BucketReading -> IO Losses
checkLosses report copy isCured isRebuilding getReading = do
  isKept <- keepsNumbers copy
  gone <-
    if isKept
      then
        integers $
          "SELECT gone FROM (SELECT max(coalesce((SELECT max(CAST(seq AS INTEGER)) FROM sqlite_sequence WHERE name = 'change'), 0),\
          \ coalesce(max(n), 0)) - count(*) - coalesce((SELECT value FROM meta WHERE key = 'given_up'), 0) AS gone\
          \ FROM change NOT INDEXED) WHERE gone <> 0"
      else pure []
  hasBadPrevious <- (not . null) <$> query copy ("SELECT 1 FROM meta WHERE key = 'previous' AND (typeof(value) <> 'integer' OR " <> isLost "value" <> ")") []
  own <- integers ("SELECT value FROM meta WHERE key = 'previous' AND " <> isLost "value")
  previous <-
    query copy "SELECT n, previous FROM change c WHERE previous IS NOT NULL AND NOT EXISTS (SELECT 1 FROM change WHERE n = c.previous)" []
      >>= filterM isMissed . mapMaybe \case
        [SQLInteger n, SQLInteger number] -> Just (n, number)
        _ -> Nothing
  -- (what damaged tables name says nothing of the log)
  shown <-
    if isCured
      then pure []
      else for ["edge", "node", "data"] \table -> (table,) <$> named table
  -- (it is there while its change isn't applied, and the removal makes it again)
  tombstones <- integers "SELECT DISTINCT change FROM tombstone t WHERE NOT EXISTS (SELECT 1 FROM change WHERE n = t.change)"
  parts <- named "change_part"
  inBucket <- setFromList <$> named "segment_change" :: IO (Set Int64)
  reading <- getReading
  let needed = own <> map snd previous <> concatMap snd shown
      isRefused = hasBadPrevious && null own || not (all (`member` inBucket) needed)
      (cure, unreachable)
        | isRebuilding || null needed && null inBucket && not hasBadPrevious = (Rebuild, Nothing)
        | isRefused = (Replace, Nothing)
        | otherwise = case reading of
            Reads -> (Rebuild, Nothing)
            NotNow why -> (Rebuild, Just why)
            Never -> (Replace, Nothing)
      say what numbers = unless (null numbers) $ foundOne report cure "log-incomplete" (what <> ": " <> counted (length numbers) "time")
  for_ gone \count ->
    foundOne report cure "log-incomplete" $
      "the log lacks changes that were in it, by the highest number that one had: " <> tshow (abs count)
  when hasBadPrevious $
    foundOne report cure "log-incomplete" "the previous change that the table meta names isn't in the log, which may have lost its last changes"
  say "a change names a previous one that the log doesn't have" (map snd previous)
  for_ (("segment_change", setToList inBucket) : ("tombstone", tombstones) : shown) \(table, numbers) ->
    say ("the table " <> table <> " names a change that the log doesn't have") numbers
  say "a part of a large change is there without its change" parts
  checkConditions
    report
    copy
    Rebuild
    [ ( "invalid-row",
        "a change is in a segment that isn't there",
        "segment_change x LEFT JOIN segment s ON s.n = x.segment WHERE s.n IS NULL"
      )
    ]
  when isKept . checkConditions report copy Rebuild $
    [("change", namesOfChanges), ("segment", ["SELECT max(segment) FROM segment_change"])] <&> \(table, names) ->
      ( "invalid-row",
        "the last number that the table sqlite_sequence has for the table " <> table <> " is below one that was given",
        "(SELECT max(coalesce((SELECT max(n) FROM "
          <> table
          <> "), 0), "
          <> intercalate ", " ["coalesce((" <> name <> "), 0)" | name <- names]
          <> ") AS given) WHERE given > coalesce((SELECT CAST(seq AS INTEGER) FROM sqlite_sequence WHERE name = '"
          <> table
          <> "'), 0)"
      )
  pure
    Losses
      { hasLost = hasBadPrevious || not (null inBucket && all null ([gone, map snd previous, parts, tombstones] <> map snd shown)),
        cure,
        unreachable
      }
  where
    integers statement = (\rows -> [n | [SQLInteger n] <- rows]) <$> query copy statement []
    isLost n = "NOT EXISTS (SELECT 1 FROM change WHERE n = " <> n <> " AND state <> 0)"
    named table = integers ("SELECT DISTINCT change FROM " <> table <> " t WHERE " <> isLost "t.change")
    -- one that has come again has another number
    isMissed (n, _) =
      (try (storedOperation copy n) :: IO (Either UserError (Maybe LByteString))) >>= \case
        Right (Just operation)
          | Valid _ header <- checkOperation operation,
            Just name <- header.previous ->
              null <$> query copy "SELECT 1 FROM change WHERE id = ? AND state <> 0" [SQLBlob name]
        _ -> pure False
    namesOfChanges =
      [ "SELECT max(change) FROM segment_change",
        "SELECT max(change) FROM change_part",
        "SELECT max(previous) FROM change",
        "SELECT max(json_extract(r.value, '$[1]')) FROM sync_state s, json_each(s.value) r WHERE s.key = 'missing_changes'"
      ]

-- | Look for rows that must not be, given their code, what they are, and where to look
checkConditions :: Report -> Connection -> Cure -> [(Text, Text, Text)] -> IO ()
checkConditions report copy cure conditions =
  for_ conditions \(code, what, condition) ->
    query copy ("SELECT count(*) FROM " <> condition) [] >>= \case
      [[SQLInteger 0]] -> pure ()
      rows ->
        foundOne report cure code $
          what <> ": " <> intercalate ", " [counted (fromIntegral count) "time" | [SQLInteger count] <- rows]

-- * The log

-- | What the log has
data Logged = Logged
  { -- | the changes that aren't only named
    count :: Int,
    -- | those whose bytes couldn't be read, each of which stops a rebuild
    unread :: Int,
    -- | applied ones, and ones to be applied, that only a newer program can read
    newer :: Int,
    -- | those that wait for an update and that this program can read
    needlesslyWaiting :: Int,
    -- | whether an applied one names a change that has no row
    lacksChanges :: Bool
  }

-- | What a valid change names
data Named = Named
  { -- | files, each with a node whose data is in it
    files :: !(Map ByteString NID),
    -- | other changes, by their tags
    changes :: !(Set ByteString)
  }

namedIn :: Named -> Action LogTag -> Named
namedIn named action =
  Named
    { files = case action of
        SetData n (Content digest _ Nothing) _ -> insertMap (B.copy digest) n named.files
        _ -> named.files,
      changes = Foldable.foldl' add named.changes action
    }
  where
    add names = \case
      TagOf name _ | name `notMember` names -> insertSet (B.copy name) names
      _ -> names

-- | Check each change: that its bytes give its id, that its row says what they do,
-- and that the log knows what it names. The files that a valid one names are noted
-- in the second database. The last arguments are whether a rebuild is going on, and what
-- helps if the log has lost changes.
checkLog :: Report -> Connection -> Connection -> Bool -> Cure -> IO Logged
checkLog report copy replay isRebuilding ofLoss = do
  counts <- newIORef (mempty :: Map Text Int)
  let count key = modifyIORef' counts (Map.insertWith (+) key 1)
      noted n notSent verdict named = do
        for_ (mapToList named.files) \(digest, node) ->
          execute
            replay
            "INSERT INTO named VALUES (?, ?, ?) ON CONFLICT (hash) DO UPDATE SET not_sent = max(not_sent, excluded.not_sent)"
            [SQLBlob digest, nidValue node, SQLInteger notSent]
        for_ (setToList (maybe id insertSet verdict named.changes)) \name -> do
          rows <- query copy "SELECT 1 FROM change WHERE id = ?" [SQLBlob name]
          when (null rows) do
            count "lacking"
            foundOne report ofLoss "log-incomplete" $
              "the change " <> tshow n <> " of the log names the change " <> hashHex name <> ", which the log doesn't know"
      go after = do
        rows <- query copy rowsOfChanges [SQLInteger after]
        for_ rows \case
          SQLInteger n : SQLInteger pieces : name : SQLInteger state : SQLInteger notSent : size : columns ->
            checkChange report copy isRebuilding count (noted n notSent) n pieces name state notSent size columns
          row -> throwIO . invalidDatabase $ "a change has the row " <> intercalate ", " (map shownValue row)
        case lastMay rows of
          Just (SQLInteger n : _) -> go n
          _ -> pure ()
  go minBound
  have <- readIORef counts
  let number key = findWithDefault 0 key have
      note key singular plural =
        when (number key > 0) . report.say $
          (if number key == 1 then "1 change " <> singular else tshow (number key) <> " changes " <> plural)
  note
    "waiting"
    "waits for an update of the program, as it should, so what it does wasn't checked (upgrade-needed)"
    "wait for an update of the program, as they should, so what they do wasn't checked (upgrade-needed)"
  note
    "pending"
    "is still to be applied by the sync service"
    "are still to be applied by the sync service"
  note
    "invalid"
    "is invalid, and is kept without an effect, as it should be"
    "are invalid, and are kept without an effect, as they should be"
  note
    "unjudged"
    "is kept as an invalid one, which only a newer ge can judge (upgrade-needed)"
    "are kept as invalid ones, which only a newer ge can judge (upgrade-needed)"
  when (number "newer" > 0) . notChecked report "upgrade-needed" $
    counted (number "newer") "change" <> " that this ge can't read, since a newer program wrote " <> (if number "newer" == 1 then "it" else "them") <> "; use a newer ge"
  pure
    Logged
      { count = number "all",
        unread = number "unread",
        needlesslyWaiting = number "needlessly waiting",
        newer = number "newer",
        lacksChanges = number "lacking" > 0
      }
  where
    -- whether its bytes are in pieces that are too large (1), or in more than are
    -- read (2); ids come shorter if they are too long
    rowsOfChanges =
      "SELECT c.n, CASE WHEN coalesce(octet_length(c.bytes), 0) > "
        <> cap
        <> " OR EXISTS (SELECT 1 FROM change_part WHERE change = c.n AND octet_length(bytes) > "
        <> cap
        <> ") THEN 1 WHEN (SELECT count(*) FROM (SELECT 1 FROM change_part WHERE change = c.n LIMIT 100001)) > 100000\
           \ THEN 2 ELSE 0 END, "
        <> shortName "c.id"
        <> ", c.state, c.not_sent, c.length, c.previous, "
        <> shortName "p.id"
        <> ", "
        <> shortName "c.device"
        <> ", c.hlc_wall, c.hlc_counter\
           \ FROM change c LEFT JOIN change p ON p.n = c.previous WHERE c.n > ? ORDER BY c.n LIMIT 256"
    cap = tshow itemCap
    shortName column = "CASE WHEN octet_length(" <> column <> ") > 16 THEN x'' ELSE " <> column <> " END"

-- | Check a change by its row: its number, what is wrong with the pieces of its bytes,
-- its id, state, whether it isn't sent, its length, and the columns that its bytes
-- give. The first actions count it as something, and note what it names, given the one
-- before.
checkChange ::
  Report ->
  Connection ->
  Bool ->
  (Text -> IO ()) ->
  (Maybe ByteString -> Named -> IO ()) ->
  Int64 ->
  Int64 ->
  SQLData ->
  Int64 ->
  Int64 ->
  SQLData ->
  [SQLData] ->
  IO ()
checkChange report copy isRebuilding count noted n pieces name state notSent size columns = do
  unless (state `elem` [0 .. 4] && notSent `elem` [0, 1] && isId) $
    damaged Replace "invalid-row" "has a row that no change has"
  if state == 0
    then do
      hasBytes <- query copy "SELECT 1 FROM change WHERE n = ? AND bytes IS NOT NULL" [SQLInteger n]
      unless (size == SQLNull && null hasBytes && all (== SQLNull) columns && notSent == 0) $
        damaged Replace "invalid-row" "is only named, and its row says more"
    else
      count "all"
        >> if pieces == 2
          then tooMany
          else do
            read' <-
              if pieces == 1
                then pure (Left "its bytes are in pieces that are too large")
                else
                  (Right <$> (storedOperation copy n >>= evaluate . maybe (nothing, NoId "it has no bytes") (foldOperation namedIn nothing)))
                    `catches` [ Handler \(e :: SQLError) -> if isDamage e then pure (Left (reasonOf e)) else throwIO e,
                                Handler \(e :: UserError) -> pure (Left (tshow e))
                              ]
            case read' of
              Left why -> unusable why
              Right (_, NoId why) -> unusable ("its bytes are no change: " <> why)
              Right (named, v)
                | (SQLBlob <$> verdictId v) /= Just name -> unusable "its bytes don't give its id"
                | otherwise -> do
                    case v of
                      -- (only what was applied has given rows to what it names)
                      Valid _ header
                        | state == 3 -> noted header.previous named
                        | otherwise -> noted Nothing (Named named.files mempty)
                      _ -> pure ()
                    judged v
  where
    nothing = Named mempty mempty
    isId = case name of
      SQLBlob bytes -> length bytes == 16
      _ -> False
    damaged cure code what = foundOne report cure code ("the change " <> shownChange name n <> " " <> what)
    -- (which the format allows)
    tooMany = do
      count "unread"
      notChecked report "check-incomplete" $
        "the change " <> shownChange name n <> ", whose bytes are in more than 100,000 pieces"
    unusable why = do
      count "unread"
      damaged Replace "damaged-change" ("in the log is damaged: " <> why)
    judged v = case (state, v) of
      (2, Valid _ _) -> count "waiting" >> count "needlessly waiting" >> fits Rebuild []
      (2, _) -> count "waiting" >> fits Replace []
      (4, Invalid _ _) -> count "invalid" >> fits Replace []
      (4, Waits _ _) -> count "unjudged" >> fits Replace []
      (4, _) -> damaged Rebuild "change-not-applied" "is kept as an invalid one, and isn't one"
      (_, Waits _ _) -> count "newer"
      (3, Invalid _ why) -> damaged Rebuild "invalid-change-applied" ("is invalid, and was applied: " <> why)
      (_, Valid _ header) -> do
        when (state == 1) (count "pending")
        -- (a rebuild makes changes pending without looking at their columns)
        unless (state == 1 && isRebuilding && all (== SQLNull) columns) $ fits Rebuild (columnsOf header)
      _ -> count "pending"
    columnsOf header =
      let Hlc wall counter = header.hlc
       in [maybe SQLNull SQLBlob header.previous, SQLBlob header.device, SQLInteger wall, SQLInteger counter]
    -- (what comes first is the number of the previous one, whose id is next. An
    -- invalid change may have its device.)
    fits cure expected = unless ok $ damaged cure "invalid-row" "has a row that doesn't say what its bytes do"
      where
        ok = case (expected, columns) of
          ([], number : previous : device : clock) ->
            all (== SQLNull) (number : previous : clock) && (state == 4 || device == SQLNull)
          (_, number : actual) -> actual == expected && (number == SQLNull) == (take 1 expected == [SQLNull])
          _ -> False

shownChange :: SQLData -> Int64 -> Text
shownChange name n = case name of
  SQLBlob bytes | length bytes == 16 -> hashHex bytes
  _ -> "number " <> tshow n

-- * The tables

-- | A table that the log gives: the columns of its key, the others, and those that
-- say what a row is, with how
data ComparedTable = ComparedTable
  { name :: Text,
    key :: [Text],
    others :: [Text],
    shown :: [Text],
    describe :: [Text] -> Text
  }

comparedTables :: [ComparedTable]
comparedTables =
  [ ofTags "edge" ["s", "l", "o"] ["s", "l", "o"] \case
      [s, l, o] -> "the edge from " <> s <> " to " <> o <> " with the label " <> l
      other -> unwords other,
    ofTags "node" ["n"] ["n"] \shown -> "that " <> unwords shown <> " was added",
    ofTags "data" ["n", "hash", "size", "inline"] ["n"] \shown -> "a version of the data of " <> unwords shown,
    ComparedTable
      { name = "node_time",
        key = ["n"],
        others = ["created_wall", "created_counter", "modified_wall", "modified_counter"],
        shown = ["n"],
        describe = \shown -> "the times of " <> unwords shown
      },
    ofTags "tombstone" [] ["change", "idx"] \shown ->
      "the note that something was removed before it arrived, by its change and action: " <> unwords shown
  ]
  where
    ofTags name others shown describe = ComparedTable {key = ["change", "idx"], ..}

-- | Run an action with a second database in this directory, for the tables that the
-- log gives. The copy of the graph's is attached to it as @graph@.
withReplay :: FilePath -> (Connection -> IO a) -> IO a
withReplay scratch action =
  bracket (openConnection (scratch </> "replay.sqlite3")) closeDatabase \replay -> do
    executeScript replay "PRAGMA journal_mode = OFF; PRAGMA synchronous = OFF"
    execute replay "ATTACH ? AS graph" [SQLText (pack (scratch </> databaseFileName))]
    -- without the indexes, which only take time
    for_ (T.splitOn ";\n" schema) \statement ->
      when (any (\t -> ("CREATE TABLE " <> t <> " ") `isPrefixOf` statement) made) $
        executeScript replay statement
    executeScript
      replay
      "CREATE TABLE named (hash BLOB PRIMARY KEY, node TEXT NOT NULL, not_sent INTEGER NOT NULL) WITHOUT ROWID"
    action replay
  where
    made = "change" : map (.name) comparedTables

-- | Apply all that the graph has applied to the empty tables of the second
-- database
replayLog :: Connection -> Connection -> IO ()
replayLog copy replay = do
  executeScript replay "BEGIN"
  -- those that the graph hasn't applied stay in state 0, in which a removal of what
  -- they add leaves a tombstone too
  execute
    replay
    "INSERT INTO main.change (n, id, state, not_sent)\
    \ SELECT n, id, CASE state WHEN 3 THEN 1 WHEN 1 THEN 0 ELSE state END, 0 FROM graph.change"
    []
  let go after =
        query replay "SELECT n FROM main.change WHERE state = 1 AND n > ? ORDER BY n LIMIT 1000" [SQLInteger after] >>= \case
          [] -> pure ()
          rows -> do
            let numbers = [n | [SQLInteger n] <- rows]
            for_ numbers (applyStored copy replay)
            traverse_ go (lastMay numbers)
  go minBound
  executeScript replay "COMMIT"

-- | Settle a change that this program can read, as the sync engine does: apply it
-- to the tables, or if it is invalid, note that it has no effect. The first
-- database has the log, and the second the tables, with a row for each change, also
-- those that this one names.
applyStored :: Connection -> Connection -> Int64 -> IO ()
applyStored stored tables n = do
  -- (read twice, so that a large change isn't kept in memory between)
  verdict <- maybe (NoId "it has no bytes") checkOperation <$> storedOperation stored n
  state <- case verdict of
    Valid _ header -> do
      actions <- maybe [] operationActions <$> storedOperation stored n
      for_ (zip [0 ..] actions) \(index, action) -> do
        action' <- traverse local action
        applyAction tables header.isImport (Tag n index) header.hlc action'
      pure 3
    Invalid _ _ -> pure 4
    other -> throwIO . invalidDatabase $ "its change " <> tshow n <> " can't be applied: " <> tshow other
  execute tables "DELETE FROM tombstone WHERE change = ?" [SQLInteger n]
  execute tables "UPDATE change SET state = ? WHERE n = ?" [SQLInteger state, SQLInteger n]
  where
    local = \case
      OwnTag index -> pure (Tag n index)
      TagOf name index ->
        query tables "SELECT n FROM change WHERE id = ?" [SQLBlob name] >>= \case
          [[SQLInteger number]] -> pure (Tag number index)
          _ -> throwIO . invalidDatabase $ "its change " <> tshow n <> " names one that has no row: " <> hashHex name

-- | Compare a table of the graph with what the log gives
compareTable :: Report -> Connection -> ComparedTable -> IO ()
compareTable report replay table = do
  let columns = table.key <> table.others
      sameKey = intercalate " AND " ["r." <> k <> " = g." <> k | k <- table.key]
      -- not by an index of the table, which can be damaged by itself
      ofGraph = "graph." <> table.name <> " g NOT INDEXED LEFT JOIN main." <> table.name <> " r ON " <> sameKey
      ofLog = "main." <> table.name <> " r LEFT JOIN graph." <> table.name <> " g ON " <> sameKey
      noKey side = side <> "." <> headEx table.key <> " IS NULL"
      differs = intercalate " OR " ["r." <> c <> " IS NOT g." <> c | c <- columns]
      look side rows condition says = do
        count <-
          query replay ("SELECT count(*) FROM " <> rows <> " WHERE " <> condition) [] >>= \case
            [[SQLInteger count]] -> pure (fromIntegral count)
            _ -> pure 0
        when (count > 0) do
          first' <-
            query
              replay
              ( "SELECT "
                  <> intercalate ", " [cell (side <> "." <> c) | c <- table.shown]
                  <> " FROM "
                  <> rows
                  <> " WHERE "
                  <> condition
                  <> " LIMIT "
                  <> tshow mostDescribed
              )
              []
          found report Rebuild ("tables-differ: " <> table.name) count (map (says . table.describe . map shownCell) first')
  look "g" ofGraph (noKey "r") \what -> "the tables have something that the log doesn't give: " <> what
  look "g" ofGraph ("NOT (" <> noKey "r" <> ") AND (" <> differs <> ")") \what ->
    "the tables have something else than the log gives: " <> what
  look "r" ofLog (noKey "g") \what -> "the tables lack something that the log gives: " <> what

-- | A column of a statement's result: a text or bytes as they are, which can be
-- anything, unless they are too long to be read
cell :: Text -> Text
cell column =
  "CASE WHEN typeof(@) NOT IN ('text', 'blob') THEN @ WHEN octet_length(@) <= 100 THEN CAST(@ AS BLOB)\
  \ ELSE '(' || octet_length(@) || ' bytes)' END"
    & T.replace "@" column

-- | A 'cell': an id as it is written, and other texts and bytes quoted
shownCell :: SQLData -> Text
shownCell = \case
  SQLBlob bytes -> case decodeUtf8' bytes of
    Right t
      | length t == 12, all (`elem` (['0' .. '9'] <> ['A' .. 'Z'] <> ['a' .. 'z'] :: String)) t -> "@" <> t
      | otherwise -> tshow t
    Left _ -> tshow bytes
  SQLText t -> t
  value -> shownValue value

-- * Files

-- | What there is in the place of a file
data FileState
  = Intact
  | Absent
  | Damaged
  | -- | there is something else at this path
    NoFile FilePath
  | Unreadable Text

-- | What there is itself, and not what a link leads to, which could be the database,
-- that only SQLite may open
statusOf :: FilePath -> IO (Either IOException FileStatus)
statusOf = try . getSymbolicLinkStatus

behindLink :: Text
behindLink = "it is behind a link, which fsck doesn't follow"

-- | Read the files that are noted, and check that each holds what its name says.
-- How many do.
checkFiles :: Report -> FilePath -> Maybe Mode -> Connection -> IO Int
checkFiles report source mode replay = do
  let directory = pack (blobsDirectory source)
      noneRead what = 0 <$ what
  statusOf (blobsDirectory source) >>= \case
    Right status
      | isDirectory status -> checkEach
      | isSymbolicLink status ->
          noneRead $ notChecked report "blob-not-readable" ("the files in " <> directory <> ": " <> behindLink)
      | otherwise ->
          noneRead . foundOne report ReplaceDirectory "blobs-not-a-directory" $
            "in the place of the directory of files is something else: " <> directory
    Left e
      | not (isDoesNotExistError e) ->
          noneRead $ notChecked report "blob-not-readable" ("the files in " <> directory <> ": " <> systemReason e)
    Left _ -> noneRead do
      named <- query replay "SELECT count(*) FROM named" []
      foundOne report MakeDirectory "blobs-directory-missing" $
        "the directory of files, "
          <> directory
          <> ", is missing, and with it "
          <> intercalate ", " [counted (fromIntegral count) "file" | [SQLInteger count] <- named]
          <> " that the log names"
  where
    checkEach = do
      intact <- newIORef 0
      absent <- newIORef 0
      let go after =
            query replay "SELECT hash, node, not_sent FROM named WHERE hash > ? ORDER BY hash LIMIT 1000" [SQLBlob after] >>= \case
              [] -> pure ()
              rows -> do
                files <- sequence [(digest,,notSent == SQLInteger 1) <$> toNID node | [SQLBlob digest, node, notSent] <- rows]
                states <- pooledForConcurrentlyN 8 files \(digest, _, _) -> fileState digest
                for_ (zip files states) \((digest, n, isUnsent), state) -> do
                  let which = BlobNotDownloaded n digest
                      path = pack (blobPath source digest)
                  case state of
                    Intact -> modifyIORef' intact (+ 1)
                    Absent
                      | mode == Just Local -> foundOne report GetFile "blob-missing" (without (blobMissing source which))
                      -- (also ge backup calls that a loss)
                      | isUnsent ->
                          notChecked report "blob-missing" $
                            "the data of "
                              <> tshow n
                              <> ", whose file isn't here. This device hasn't sent the change that names it, so it may"
                              <> " have had the only copy: "
                              <> path
                      -- a synced graph has only the files that were wanted here
                      | otherwise -> modifyIORef' absent (+ 1)
                    Damaged -> foundOne report GetFile "blob-damaged" (without (blobDamaged source which))
                    NoFile place ->
                      foundOne report MoveAway "blob-not-a-file" $
                        "in the place of the file with the data of "
                          <> tshow n
                          <> ", or of its directory, is something else: "
                          <> pack place
                    Unreadable why -> notChecked report "blob-not-readable" (path <> ": " <> why)
                traverse_ (\(digest, _, _) -> go digest) (lastMay files)
      go ""
      absent' <- readIORef absent
      let notHere =
            counted absent' "file" <> " that " <> (if absent' == 1 then "isn't" else "aren't") <> " on this device"
      when (absent' > 0) case mode of
        Nothing ->
          notChecked report "files-not-on-device" $
            notHere <> ". Whether that is normal isn't known without the graph's mode"
        _ ->
          report.say $
            "not checked: "
              <> notHere
              <> ", as is normal for a synced graph (files-not-on-device). "
              <> shellCommand ("ge sync status " <> shellWord (pack source))
              <> " shows those that are known to be missing in the bucket"
      readIORef intact
    -- ('foundOne' adds the code)
    without = fst . T.breakOn " (blob-" . tshow
    fileState digest = do
      let path = blobPath source digest
          failed e
            | isDoesNotExistError e = Absent
            | otherwise = Unreadable (systemReason e)
      statusOf (takeDirectory path) >>= \case
        Left e -> pure (failed e)
        Right status
          | isSymbolicLink status -> pure (Unreadable behindLink)
          | not (isDirectory status) -> pure (NoFile (takeDirectory path))
        Right _ ->
          statusOf path >>= \case
            Left e -> pure (failed e)
            -- (reading a pipe could wait for ever)
            Right status | not (isRegularFile status) -> pure (NoFile path)
            Right _ ->
              try (blobIsIntact source digest) <&> \case
                Right isIntact -> if isIntact then Intact else Damaged
                Left (e :: UserError) -> Unreadable (tshow e)

{-# LANGUAGE MultiWayIf #-}

-- | Checking a SQLite graph, for @fsck@: its database, its log, the tables that
-- the log gives (docs/storage-sync-next/local-database.md, "The log"), and its
-- files.
--
-- All but the files is checked on a copy of the database in a temporary
-- directory. So the graph is held in one read transaction only for as long as
-- copying its pages takes: a longer one would keep the WAL from being reset, and
-- it would grow with all that other programs write meanwhile. What is read of the
-- copy is read piece by piece, so that memory doesn't grow with the graph.
module DAL.Log.Check
  ( checkSQLiteGraph,
    applyStored,
  )
where

import DAL.Log.Backup (copyDatabase, counted, damageOf, needingFiles)
import DAL.Log.Blobs
import DAL.Log.Database
import DAL.Log.Operation
import DAL.Log.Store (applyAction, nidValue, toNID)
import DAL.SQLite.Database
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Database.SQLite3 (SQLError (..))
import Database.SQLite3 qualified as Direct
import Error.SystemFailure (systemReason)
import Error.UserError
import MyPrelude hiding (index, say)
import System.Directory
import System.FilePath (takeDirectory)
import System.Posix.Files (getFileStatus, isRegularFile)
import System.Posix.Types (DeviceID, FileID)
import Utils.PrintedCommand (shellCommand, shellWord)

-- | What helps against a kind of damage
data Cure
  = -- | making the tables again from the log
    Rebuild
  | -- | nothing in place: the log or the database itself is damaged
    Replace
  | -- | getting the file again
    GetFile
  deriving stock (Eq, Ord, Show)

-- | What was found so far, and how it is said
data Report = Report
  { say :: Text -> IO (),
    -- | how many problems there are of each kind, which its code names
    problems :: IORef (Map (Cure, Text) Int),
    -- | how many parts couldn't be checked, but for what is normal
    unchecked :: IORef Int
  }

-- | Of each kind of problem, so many are described
mostDescribed :: Int
mostDescribed = 10

-- | Problems of one kind: how many there are, and descriptions of the first
found :: Report -> Cure -> Text -> Int -> [Text] -> IO ()
found report cure code count descriptions = do
  before <- findWithDefault 0 (cure, code) <$> readIORef report.problems
  for_ (take (mostDescribed - before) descriptions) \description ->
    report.say (description <> " (" <> code <> ")")
  modifyIORef' report.problems (Map.insertWith (+) (cure, code) count)

foundOne :: Report -> Cure -> Text -> Text -> IO ()
foundOne report cure code description = found report cure code 1 [description]

notChecked :: Report -> Text -> IO ()
notChecked report what = do
  report.say ("not checked: " <> what)
  modifyIORef' report.unchecked (+ 1)

-- | Do a part of the check, named as in "… can't be read further". If the
-- database can't be read in it, that is damage, and the other parts go on.
part :: Report -> Text -> IO a -> IO (Maybe a)
part report what action =
  (Just <$> action)
    `catches` [ Handler \(e :: SQLError) ->
                  if e.sqlError `elem` [Direct.ErrorCorrupt, Direct.ErrorNotADatabase]
                    then unreadable (tshow (databaseFailure e))
                    else Nothing <$ notChecked report (what <> ": " <> tshow (databaseFailure e)),
                Handler \(e :: UserError) -> unreadable (tshow e)
              ]
  where
    unreadable why = do
      foundOne report Replace "database-damaged" (what <> " can't be read: " <> why)
      Nothing <$ notChecked report ("the rest of " <> what)

-- | Check the graph in this directory, and say what is found and what couldn't be
-- checked. Fails if there is either. The graph is only read. Which file its database
-- is can be given, if it is open.
checkSQLiteGraph :: (Text -> IO ()) -> Maybe (DeviceID, FileID) -> FilePath -> IO ()
checkSQLiteGraph say opened directory = do
  source <- makeAbsolute directory
  report <- Report say <$> newIORef mempty <*> newIORef 0
  file <- databaseFileIn source
  let checkThere = do
        now <- databaseFileIn source
        unless (now == fromMaybe file (Just <$> opened)) . throwIO . OtherError $
          "the graph at "
            <> pack source
            <> " was moved away or replaced, so fsck stopped; run it again where the graph is"
            <> " now (graph-moved)"
  checkThere
  outcome <- withSystemTempDirectory "ge-fsck" \scratch -> do
    isCopied <- copyForCheck report source scratch
    if isCopied
      then bracket (openDatabaseReadOnly scratch) closeDatabase (checkCopy report source scratch)
      else pure noOutcome
  checkThere
  problems <- readIORef report.problems
  unchecked <- readIORef report.unchecked
  for_ (mapToList problems) \((_, code), count) ->
    when (count > mostDescribed) . say $
      "… and " <> tshow (count - mostDescribed) <> " more problems like these (" <> code <> ")"
  traverse_ say (advice (pack source) outcome (map fst (keys problems)))
  if null problems && unchecked == 0
    then say $ "no damage found in " <> counted outcome.changes "change" <> " and " <> counted outcome.files "file"
    else throwIO (SQLiteCheckFailed (sum (toList problems)) unchecked)

-- | What the advice and the last line go by
data Outcome = Outcome
  { mode :: Maybe Mode,
    -- | how many changes of the log, and how many files, were checked
    changes :: Int,
    files :: Int,
    -- | whether a rebuild can read all that it has to
    canRebuild :: Bool
  }

noOutcome :: Outcome
noOutcome = Outcome {mode = Nothing, changes = 0, files = 0, canRebuild = False}

-- | What helps against these kinds of damage, for the graph in this directory
advice :: Text -> Outcome -> [Cure] -> [Text]
advice dir outcome cures =
  [ if outcome.canRebuild && Replace `notElem` cures
      then
        "What the tables have wrong is cured by "
          <> shellCommand ("ge sync rebuild " <> shellWord dir)
          <> ", which makes them again from the log. It needs the sync service of the Nodal app,"
          <> " also for a graph that isn't synced"
      else
        "What the tables have wrong could be made again from the log, but not in this database,"
          <> " where more is damaged or can't be read"
  | Rebuild `elem` cures
  ]
    <> [ "Nothing repairs a damaged log or database file, and ge sync rebuild can't either. Keep the"
           <> " graph's directory as it is, and "
           <> case outcome.mode of
             Just Synced -> joinAgain
             Just Local -> useBackup
             Nothing -> useBackup <> ". If the graph is synced, " <> joinAgain
       | Replace `elem` cures
       ]
    <> [ "A file that is missing or damaged here can be copied from a backup of the graph, to the"
           <> " same place in blobs/"
           <> case outcome.mode of
             Just Synced -> ". The sync service also downloads it again when something reads that data"
             _ -> ""
       | GetFile `elem` cures
       ]
  where
    useBackup = "use a backup if you have one"
    joinAgain =
      "run "
        <> shellCommand ("ge sync repair " <> shellWord dir)
        <> ", which sends what only this device has, as far as it can be read. Then move the directory"
        <> " away as a whole and join the graph again with ge sync join"

-- | Copy the graph's database to this directory, in one read transaction. Whether
-- that worked.
copyForCheck :: Report -> FilePath -> FilePath -> IO Bool
copyForCheck report source scratch = do
  hadWAL <- doesFileExist (source </> databaseFileName <> "-wal")
  let look conn = query conn "SELECT count(*) FROM sqlite_schema" []
      copyIt = bracket (needingFiles source (openDatabaseReadOnly source)) closeDatabase \conn -> do
        -- (before the copy is opened, whose errors have other reasons)
        _ <- needingFiles source (look conn)
        bracket (openConnection (scratch </> databaseFileName)) closeDatabase (copyDatabase conn)
      -- a connection that only reads leaves an empty WAL and its index where
      -- there were none, and the last one that can write removes them
      tidy = unless hadWAL . void . tryAny $ bracket (openDatabase source) closeDatabase look
  copied <- try (copyIt `finally` tidy)
  case copied of
    Right () -> pure True
    Left (e :: SQLError)
      | e.sqlError `elem` [Direct.ErrorCorrupt, Direct.ErrorNotADatabase] -> do
          foundOne report Replace "database-damaged" (tshow (databaseFailure e))
          False <$ notChecked report "all the rest of the graph, since nothing of its database can be read"
      | e.sqlError == Direct.ErrorFull ->
          throwIO . OtherError $
            "fsck checks a copy of the graph's database, for which there is too little space in "
              <> pack (takeDirectory scratch)
              <> ". Free some, or set TMPDIR to a directory with more (disk-full)"
      | otherwise -> throwIO (databaseFailure e)

-- | Check the graph by the copy of its database, given the graph's directory, the
-- scratch directory and the copy in it
checkCopy :: Report -> FilePath -> FilePath -> Connection -> IO Outcome
checkCopy report source scratch copy = do
  checkDatabase report copy
  try (handle (throwIO . databaseFailure) (checkGraph source copy)) >>= \case
    Left (e :: UserError) -> noOutcome <$ notChecked report ("what the database holds: " <> tshow e)
    Right () -> do
      _ <- part report "the schema of the database" (checkSchema report copy)
      (mode, maintenance) <-
        fromMaybe (Nothing, Nothing)
          <$> part report "the table meta" ((,) . Just <$> graphMode copy <*> graphMaintenance copy)
      _ <- part report "the tables beside the log" (checkRows report copy)
      logged <- part report "the log" (checkLog report copy)
      damagedBefore <- any ((== Replace) . fst) . keys <$> readIORef report.problems
      let readsAll = maybe False (\l -> l.unusable == 0 && l.newer == 0) logged
      withReplay scratch \replay -> do
        _ <- part report "the names of files in the data of the graph" (currentFiles replay)
        isReplayed <-
          if
            | Just what <- maintenance -> do
                notChecked report $
                  "whether the tables have what the log gives, since the graph is being changed"
                    <> " (graph-in-maintenance: "
                    <> what
                    <> ")"
                    <> if what == "rebuilding"
                      then
                        ". If that was interrupted, "
                          <> shellCommand ("ge sync rebuild " <> shellWord (pack source))
                          <> " goes on with it"
                      else ""
                pure False
            | not readsAll -> do
                notChecked report "whether the tables have what the log gives, since not all of the log can be read"
                pure False
            | otherwise ->
                isJust <$> part report "what the log gives" do
                  replayLog copy replay
                  for_ comparedTables \table ->
                    part report ("the table " <> table.name) (compareTable report replay table)
        unless isReplayed $
          report.say "not checked: files that only replaced versions of data have"
        files <- fromMaybe 0 <$> part report "the names of files" (checkFiles report source mode replay)
        pure
          Outcome
            { mode,
              changes = maybe 0 (.count) logged,
              files,
              canRebuild = readsAll && not damagedBefore
            }

-- | SQLite's own check, of its pages and of what it knows of the rows and indexes
checkDatabase :: Report -> Connection -> IO ()
checkDatabase report copy = do
  damage <- damageOf most copy
  for_ damage \problem ->
    foundOne
      report
      (if any (`isSuffixOf` problem) curedIndexes then Rebuild else Replace)
      "database-damaged"
      ("SQLite's check of the database found: " <> intercalate ", " (T.lines problem))
  when (length damage >= most) $
    report.say "SQLite's check stopped there, and there may be more"
  where
    most = 20
    -- the indexes that are emptied with the tables that a rebuild makes again. (It
    -- says "row 3 missing from index edge_slo" and "wrong # of entries in index
    -- edge_slo".)
    curedIndexes =
      [" index " <> index | index <- ["edge_slo", "edge_los", "edge_ols", "node_n", "data_n", "data_hash"]]

-- | Compare the tables and indexes with those that every graph has. SQLite's check
-- doesn't miss one that is gone.
checkSchema :: Report -> Connection -> IO ()
checkSchema report copy = do
  expected <- bracket (openConnection ":memory:") closeDatabase \conn ->
    executeScript conn schema >> definitions conn
  actual <- definitions copy
  for_ (mapToList expected) \(name, definition) ->
    when (lookup name actual /= Just definition) . foundOne report Replace "schema-damaged" $
      "the table or index " <> name <> " of the database is missing, or isn't as every graph has it"
  where
    definitions :: Connection -> IO (Map Text Text)
    definitions conn =
      query conn "SELECT name, sql FROM sqlite_schema WHERE sql IS NOT NULL" [] <&> \rows ->
        mapFromList [(name, unwords (T.words sql)) | [SQLText name, SQLText sql] <- rows]

-- | Check what other tables than those that the log gives have, as far as
-- docs/storage-sync-next/local-database.md says what it must be
checkRows :: Report -> Connection -> IO ()
checkRows report copy =
  for_ checks \(what, condition) ->
    query copy ("SELECT count(*) FROM " <> condition) [] >>= \case
      [[SQLInteger 0]] -> pure ()
      [[SQLInteger count]] ->
        found report Replace "invalid-row" (fromIntegral count) [what <> ": " <> counted (fromIntegral count) "time"]
      rows -> throwIO . invalidDatabase $ "a count is " <> intercalate ", " (map shownValue (concat rows))
  where
    metaRow key valid =
      ( "the table meta lacks a valid " <> key,
        "(SELECT 1) WHERE NOT EXISTS (SELECT 1 FROM meta WHERE key = '" <> key <> "' AND " <> valid <> ")"
      )
    -- a rebuild would drop these
    ofLostChange table =
      ( "the table " <> table <> " has something of a change that isn't in the log",
        table <> " t LEFT JOIN change c ON c.n = t.change WHERE c.n IS NULL OR c.state IN (0, 2)"
      )
    checks :: [(Text, Text)]
    checks =
      [ metaRow "graph_id" "typeof(value) = 'blob' AND length(value) = 16",
        metaRow "device_id" "typeof(value) = 'blob' AND length(value) = 16",
        metaRow "hlc_wall" "typeof(value) = 'integer'",
        metaRow "hlc_counter" "typeof(value) = 'integer' AND value BETWEEN 0 AND 4294967295",
        ( "the previous change that the table meta names isn't in the log",
          "meta WHERE key = 'previous' AND NOT EXISTS (SELECT 1 FROM change WHERE n = value AND state <> 0)"
        ),
        -- (nor does any program delete a change, or write one with another number
        -- than the next)
        ( "the log lacks changes that were in it, by their numbers",
          "(SELECT max(n) AS last, count(*) AS count FROM change) WHERE last <> count"
        ),
        ( "a change names a previous one that isn't there",
          "change c LEFT JOIN change p ON p.n = c.previous WHERE c.previous IS NOT NULL AND p.n IS NULL"
        ),
        ofLostChange "edge",
        ofLostChange "node",
        ofLostChange "data",
        ( "a part of a large change is there without its change",
          "change_part p LEFT JOIN change c ON c.n = p.change WHERE c.length IS NULL OR c.bytes IS NOT NULL"
        ),
        ( "a row of the table segment is invalid",
          "segment WHERE length(device) <> 16 OR length(tag) <> 16 OR first > last"
        ),
        ( "a segment that was read names a change that isn't there, or a change a segment",
          "segment_change x LEFT JOIN segment s ON s.n = x.segment LEFT JOIN change c ON c.n = x.change\
          \ WHERE s.n IS NULL OR c.n IS NULL OR c.state = 0"
        ),
        ("a row of the table device is invalid", "device WHERE length(device) <> 16"),
        ( "a row of the table blob_want is invalid",
          "blob_want WHERE length(hash) <> 32 OR pinned NOT BETWEEN 1 AND 7"
        )
      ]

-- * The log

-- | What the log has
data Logged = Logged
  { -- | the changes that aren't only named
    count :: Int,
    -- | the damaged ones that a rebuild needs
    unusable :: Int,
    -- | applied ones that only a newer program can read
    newer :: Int
  }

-- | Check each change: that its bytes give its id, and that its row says what they
-- do
checkLog :: Report -> Connection -> IO Logged
checkLog report copy = do
  counts <- newIORef (mempty :: Map Text Int)
  let count key = modifyIORef' counts (Map.insertWith (+) key 1)
      go after = do
        rows <-
          query
            copy
            "SELECT c.n, c.id, c.state, c.not_sent, c.length, c.previous, p.id, c.device, c.hlc_wall, c.hlc_counter\
            \ FROM change c LEFT JOIN change p ON p.n = c.previous WHERE c.n > ? ORDER BY c.n LIMIT 256"
            [SQLInteger after]
        for_ rows \case
          SQLInteger n : name : SQLInteger state : SQLInteger notSent : size : columns ->
            checkChange report copy count n name state notSent size columns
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
  when (number "newer" > 0) . notChecked report $
    counted (number "newer") "change"
      <> " that a newer program applied, which this ge can't read; use a newer ge (upgrade-needed)"
  pure Logged {count = number "all", unusable = number "unusable", newer = number "newer"}

-- | Check a change by its row: its number, id, state, whether it isn't sent, its
-- length, and the columns that its bytes give
checkChange ::
  Report -> Connection -> (Text -> IO ()) -> Int64 -> SQLData -> Int64 -> Int64 -> SQLData -> [SQLData] -> IO ()
checkChange report copy count n name state notSent size columns = do
  unless (state `elem` [0 .. 4] && notSent `elem` [0, 1] && isId) $
    damaged Replace "invalid-row" "has a row that no change has"
  if state == 0
    then
      unless (size == SQLNull && all (== SQLNull) columns && notSent == 0) $
        damaged Replace "invalid-row" "is only named, and its row says more"
    else do
      count "all"
      verdict <-
        try (storedOperation copy n >>= evaluate . maybe (NoId "it has no bytes") checkOperation)
          `catch` \(e :: SQLError) ->
            if e.sqlError == Direct.ErrorCorrupt then pure (Left (databaseFailure e)) else throwIO e
      case verdict of
        Left why -> unusable (tshow why)
        Right (NoId why) -> unusable ("its bytes are no change: " <> why)
        Right v
          | (SQLBlob <$> verdictId v) /= Just name -> unusable "its bytes don't give its id"
          | otherwise -> judged v
  where
    isId = case name of
      SQLBlob bytes -> length bytes == 16
      _ -> False
    damaged cure code what = foundOne report cure code ("the change " <> shownChange name n <> " " <> what)
    -- a rebuild stops at one that was applied, or is to be
    unusable why = do
      when (state `notElem` [2, 4]) (count "unusable")
      damaged Replace "damaged-change" ("in the log is damaged: " <> why)
    judged v = case (state, v) of
      (2, _) -> count "waiting" >> fits []
      (4, Invalid _ _) -> count "invalid" >> fits []
      (4, _) -> damaged Rebuild "change-not-applied" "is kept as an invalid one, and isn't one"
      (_, Waits _ _) -> count "newer"
      (3, Invalid _ why) -> damaged Rebuild "invalid-change-applied" ("is invalid, and was applied: " <> why)
      (3, Valid _ header) -> fits (columnsOf header)
      _ -> count "pending"
    columnsOf header =
      let Hlc wall counter = header.hlc
       in [maybe SQLNull SQLBlob header.previous, SQLBlob header.device, SQLInteger wall, SQLInteger counter]
    -- (what comes first is the number of the previous one, whose id is next. An
    -- invalid change may have its device.)
    fits expected = unless ok $ damaged cure "invalid-row" "has a row that doesn't say what its bytes do"
      where
        (ok, cure) = case (expected, columns) of
          ([], number : previous : device : clock) ->
            (all (== SQLNull) (number : previous : clock) && (state == 4 || device == SQLNull), Replace)
          (_, number : actual) -> (actual == expected && (number == SQLNull) == (take 1 expected == [SQLNull]), Rebuild)
          _ -> (False, Replace)

shownChange :: SQLData -> Int64 -> Text
shownChange name n = case name of
  SQLBlob bytes -> hashHex bytes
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
      "CREATE TABLE named (hash BLOB PRIMARY KEY, node TEXT NOT NULL, current INTEGER NOT NULL) WITHOUT ROWID"
    action replay
  where
    made = "change" : map (.name) comparedTables

-- | Apply all that the graph has applied to the empty tables of the second
-- database, and note which files it names
replayLog :: Connection -> Connection -> IO ()
replayLog copy replay = do
  executeScript replay "BEGIN"
  -- those that aren't applied yet when a removal names them leave a tombstone
  execute
    replay
    "INSERT INTO main.change (n, id, state, not_sent)\
    \ SELECT n, id, CASE state WHEN 3 THEN 1 ELSE state END, 0 FROM graph.change"
    []
  let go after =
        query replay "SELECT n FROM main.change WHERE state = 1 AND n > ? ORDER BY n LIMIT 1000" [SQLInteger after] >>= \case
          [] -> pure ()
          rows -> do
            let numbers = [n | [SQLInteger n] <- rows]
            for_ numbers \n ->
              whenM (isApplied n) $ applyStored copy replay noteFile n
            traverse_ go (lastMay numbers)
      isApplied n = (== [[SQLInteger 3]]) <$> query copy "SELECT state FROM change WHERE n = ?" [SQLInteger n]
      noteFile = \case
        SetData n (Content digest _ Nothing) _ ->
          execute replay "INSERT OR IGNORE INTO named VALUES (?, ?, 0)" [SQLBlob digest, nidValue n]
        _ -> pure ()
  go minBound
  executeScript replay "COMMIT"

-- | Settle a change that this program can read, as the sync engine does: apply it
-- to the tables, or if it is invalid, note that it has no effect. The first
-- database has the log, and the second the tables, with a row for each change. The
-- action is run for each of the change's actions.
applyStored :: Connection -> Connection -> (Action Tag -> IO ()) -> Int64 -> IO ()
applyStored stored tables onAction n = do
  -- (read twice, so that a large change isn't kept in memory between)
  verdict <- maybe (NoId "it has no bytes") checkOperation <$> storedOperation stored n
  state <- case verdict of
    Valid _ header -> do
      actions <- maybe [] operationActions <$> storedOperation stored n
      for_ (zip [0 ..] actions) \(index, action) -> do
        action' <- traverse local action
        onAction action'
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
          _ ->
            -- the graph lacks the row of a change that this one names
            query tables "INSERT INTO change (id, state, not_sent) VALUES (?, 0, 0) RETURNING n" [SQLBlob name] >>= \case
              [[SQLInteger number]] -> pure (Tag number index)
              other -> throwIO . invalidDatabase $ "a new change has the number " <> intercalate ", " (map shownValue (concat other))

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
                  <> intercalate ", " [side <> "." <> c | c <- table.shown]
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

-- | An id as it is written, and anything else so that it can't harm a terminal
shownCell :: SQLData -> Text
shownCell value = case value of
  SQLText t | length t == 12, all (`elem` (['0' .. '9'] <> ['A' .. 'Z'] <> ['a' .. 'z'] :: String)) t -> "@" <> t
  _ -> shownValue value

-- * Files

-- | Note the files of the current versions of data, as the graph's table has them
currentFiles :: Connection -> IO ()
currentFiles replay =
  execute
    replay
    "INSERT OR IGNORE INTO named SELECT hash, n, 1 FROM graph.data NOT INDEXED\
    \ WHERE length(hash) = 32 AND inline IS NULL AND length(n) = 12 AND n NOT GLOB '*[^0-9A-Za-z]*'"
    []

-- | What there is of a file
data FileState = Intact | Absent | Damaged | Unreadable Text

-- | Read the files that are noted, and check that each holds what its name says.
-- How many do.
checkFiles :: Report -> FilePath -> Maybe Mode -> Connection -> IO Int
checkFiles report source mode replay = do
  counts <- newIORef (0 :: Int, 0 :: Int, 0 :: Int)
  let go after =
        query replay "SELECT hash, node, current FROM named WHERE hash > ? ORDER BY hash LIMIT 1000" [SQLBlob after] >>= \case
          [] -> pure ()
          rows -> do
            files <- for rows \case
              [SQLBlob digest, node, current] -> (digest,,current == SQLInteger 1) <$> toNID node
              row -> throwIO . invalidDatabase $ "a file is " <> intercalate ", " (map shownValue row)
            states <- pooledForConcurrentlyN 8 files \(digest, _, _) -> fileState digest
            for_ (zip files states) \((digest, n, isCurrent), state) -> do
              let which = BlobNotDownloaded n digest
              case state of
                Intact -> modifyIORef' counts \(a, b, c) -> (a + 1, b, c)
                -- a synced graph has only the files that were wanted here
                Absent
                  | mode == Just Local -> foundOne report GetFile "blob-missing" (without (blobMissing source which))
                  | otherwise -> modifyIORef' counts \(a, b, c) -> (a, b + 1, if isCurrent then c else c + 1)
                Damaged -> foundOne report GetFile "blob-damaged" (without (blobDamaged source which))
                Unreadable why ->
                  notChecked report (pack (blobPath source digest) <> ": " <> why <> " (blob-not-readable)")
            traverse_ (\(digest, _, _) -> go digest) (lastMay files)
  go ""
  (intact, absent, replaced) <- readIORef counts
  when (absent > 0) . report.say $
    "not checked: "
      <> counted absent "file"
      <> " that "
      <> (if absent == 1 then "isn't" else "aren't")
      <> " on this device, as is normal for a synced graph"
      <> (if replaced > 0 then ", " <> tshow replaced <> " of them only of replaced versions" else "")
      <> " (files-not-on-device). "
      <> shellCommand ("ge sync status " <> shellWord (pack source))
      <> " shows whether the bucket lacks any"
  pure intact
  where
    -- ('foundOne' adds the code)
    without = fst . T.breakOn " (blob-" . tshow
    fileState digest = do
      let path = blobPath source digest
      -- (reading a pipe could wait for ever)
      try (isRegularFile <$> getFileStatus path) >>= \case
        Left e
          | isDoesNotExistError e -> pure Absent
          | otherwise -> pure (Unreadable (systemReason e))
        Right False -> pure Damaged
        Right True ->
          try (blobIsIntact source digest) <&> \case
            Right isIntact -> if isIntact then Intact else Damaged
            Left (e :: UserError) -> Unreadable (tshow e)

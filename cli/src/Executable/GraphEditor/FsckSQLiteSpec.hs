-- | @fsck@ on a SQLite graph, run as a program on graphs that are really damaged
module Executable.GraphEditor.FsckSQLiteSpec where

import Control.Concurrent (threadDelay)
import DAL.Log.Blobs
import DAL.Log.Check (Trial (..), checkSQLiteGraphWith)
import DAL.Log.Database
import DAL.Log.Labels (ensureSystemNodes)
import DAL.Log.Operation
import DAL.Log.ReplaySpec (applyStored)
import DAL.Log.Store qualified as Store
import DAL.SQLite.Database
import Data.Bits (xor)
import Data.Bits qualified as Bits
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as L
import Data.Text qualified as T
import Error.UserError
import Executable.GraphEditor.SQLiteGraphSpec (big, eventuallyWithin, geWith, link)
import Models.NID
import MyPrelude hiding (link)
import System.Directory
import System.Environment (getEnvironment, lookupEnv)
import System.FilePath (takeDirectory)
import System.IO (openBinaryFile)
import System.Posix.Files (createNamedPipe, fileMode, getFileStatus, setFileMode)
import System.Posix.Signals (sigINT, sigTERM, signalProcess)
import System.Process.Typed
import Utils.Testing hiding (edge)

-- | What helps against the damage of a case
data Helps = Rebuilding | NoRebuild
  deriving stock (Eq, Show)

spec_fsckSQLite :: Spec
spec_fsckSQLite = do
  let opened :: FilePath -> (LogGraph -> IO a) -> IO a
      opened = withLogGraph "ge test" (pure ())
      change dir action = opened dir \g -> withTransaction g Writing id action
      n1 = smallNID 1
      n2 = smallNID 2
      n3 = smallNID 3
      text = big "a long text"
      file dir = blobPath dir (contentHash text)
      -- changes 1 to 5: the system nodes, two edges and data, a file, a removal,
      -- and other data
      inGraph :: (FilePath -> IO a) -> IO a
      inGraph action = withSystemTempDirectory "ge-check" \scratch -> do
        let dir = scratch </> "g"
        createLogGraph dir
        change dir ensureSystemNodes
        change dir \tx -> do
          for_ [n1, n2, n3] (link tx nilNID "a")
          Store.setBytes tx n1 "one"
        opened dir \g -> do
          storeBlobsFor g [text]
          withTransaction g Writing id \tx -> Store.setBytes tx n2 text
        change dir (`Store.deleteNode` n3)
        change dir \tx -> Store.setBytes tx n1 "two"
        action dir
      -- on the database itself, which nothing has open
      sql dir statements = bracket (openConnection (dir </> databaseFileName)) closeDatabase (`executeScript` statements)
      select dir statement = bracket (openDatabaseReadOnly dir) closeDatabase \conn -> query conn statement []
      fsck = fsckWith (const [])
      -- with these variables, given the home directory. The temporary directory is
      -- one of its own, where nothing may stay
      fsckWith variables dir = withSystemTempDirectory "ge-home" \home -> do
        createDirectory (home </> "tmp")
        (code, out, err) <- geWith (variables home <> [("HOME", home), ("TMPDIR", home </> "tmp")]) dir ["-e", "fsck"]
        listDirectory (home </> "tmp") `shouldReturn` []
        pure (code, decodeUtf8 out :: Text, decodeUtf8 err :: Text)
      -- in this process: what it says, and what it fails with
      checked trial dir = do
        said <- newIORef []
        result <- try (checkSQLiteGraphWith trial (\line -> modifyIORef said (line :)) Nothing dir)
        (,either (\(e :: UserError) -> tshow e) (const "") result) . reverse <$> readIORef said
      untouched = Trial {onPart = const (pure ()), maxPages = Nothing}
      saysAll texts printed = for_ texts \t -> printed `shouldSatisfy` (t `isInfixOf`)
      quoted t = "'" <> t <> "'"
      rebuildCommand dir = "`ge sync rebuild " <> pack dir <> "`"
      intoCommand dir = "`ge sync rebuild " <> pack dir <> " --into " <> pack dir <> "-rebuilt`"
      isDamaged helps texts dir = isDamagedWith (const (pure [])) helps texts dir
      isDamagedWith prepareHome helps texts dir = do
        path <- canonicalizePath dir
        before <- contentsOf dir
        (code, out, err) <- withSystemTempDirectory "ge-home" \home -> do
          variables <- prepareHome home
          fsckWith (const variables) path
        (code, out) `shouldSatisfy` ((== 1) . fst)
        saysAll texts out
        err `shouldSatisfy` ("the graph is damaged (damage-found): fsck found " `isPrefixOf`)
        out `shouldNotSatisfy` ("no damage" `isInfixOf`)
        ("That keeps every change that the log holds" `isInfixOf` out) `shouldBe` (helps == Rebuilding)
        (rebuildCommand path `isInfixOf` out) `shouldBe` (helps == Rebuilding)
        contentsOf dir `shouldReturn` before
      synced = "UPDATE meta SET value = 'synced' WHERE key = 'mode';"
      -- the want of the file, up to when it arrived
      wanted presentAt = "INSERT INTO blob_want SELECT hash, 1, 2, " <> presentAt <> ", NULL, 0 FROM data WHERE hash IS NOT NULL AND inline IS NULL;"
      -- given what the entry says besides
      entryIn more dir home = do
        graph <- select dir "SELECT lower(hex(value)) FROM meta WHERE key = 'graph_id'"
        entryOf (concat [t | [SQLText t] <- graph]) more dir home
      entryOf graph more dir home = do
        let service = home </> "Library/Application Support/graph-syncd"
        createDirectoryIfMissing True service
        writeFile (service </> "config.json") . encodeUtf8 $
          "{\"graphs\": [{\"directory\": "
            <> tshow dir
            <> ", \"region\": \"auto\", \"graph\": \""
            <> graph
            <> "\", \"endpoint\": \"https://e\", \"bucket\": \"b\", \"prefix\": \"p\""
            <> more
            <> "}]}"
        pure [("HOME", home)]
      -- that the cure works and loses no change, or that a rebuild leaves the same
      -- damage and the way into another directory makes a graph without any, if there
      -- is a program to try it with
      tryRebuild = tryRebuildWith (const (pure []))
      tryRebuildWith prepareHome helps texts dir =
        lookupEnv "GRAPH_SYNCD_FOR_TESTS" >>= traverse_ \program -> withSystemTempDirectory "ge-rebuild" \home -> do
          let log' = select dir "SELECT n, id, not_sent, length, bytes FROM change WHERE state <> 0 ORDER BY n"
          before <- if helps == Rebuilding then log' else pure []
          _ <- prepareHome home
          let config = home </> "Library/Application Support/graph-syncd/config.json"
          for_ ["keys.json", "credentials.json"] \name -> writeFile (home </> name) ("{}" :: ByteString)
          let rebuild arguments =
                geWith [("GRAPH_SYNCD", program)] "sync" $
                  ["rebuild", dir, "--no-launchctl", "--config", config]
                    <> ["--keys-file", home </> "keys.json", "--credentials-file", home </> "credentials.json"]
                    <> arguments
          (code, _, err) <- rebuild []
          (codeAfter, out, _) <- fsck dir
          when (" --into " `isInfixOf` out) do
            let new = dir <> "-rebuilt"
            (_, _, reason) <- rebuild ["--into", new]
            isMade <- doesDirectoryExist new
            -- (if nothing of the log can be read, there is no graph)
            isMade `shouldBe` not ("(log-unreadable)" `isInfixOf` (decodeUtf8 reason :: Text))
            when isMade do
              (codeOfNew, found, _) <- fsck new
              (codeOfNew, found) `shouldSatisfy` ((== 0) . fst)
              removeDirectoryRecursive new
          (helps, code, codeAfter, err, out) `shouldSatisfy` \_ -> case helps of
            Rebuilding -> (code, codeAfter) == (0, 0)
            NoRebuild -> codeAfter == 1 && all (`isInfixOf` out) (take 1 texts)
          when (helps == Rebuilding) $ log' `shouldReturn` before
      damagedBy title statements helps texts =
        it title $ inGraph \dir -> do
          () <- sql dir statements
          isDamaged helps texts dir
          tryRebuild helps texts dir
      contentsOf dir = do
        -- (SQLite leaves an empty WAL and its index, also when it only reads)
        names <- filter (not . ("-shm" `isSuffixOf`)) . sort <$> listDirectory dir
        concat <$> for names \name -> do
          isDirectory <- doesDirectoryExist (dir </> name)
          if isDirectory
            then ((name, "") :) <$> contentsOf (dir </> name)
            else (\bytes -> [(name, contentHash bytes) | not ("-wal" `isSuffixOf` name && null bytes)]) <$> readFile (dir </> name)
      -- write over the file of the database from this place on
      overwrite dir place bytes =
        bracket (openBinaryFile (dir </> databaseFileName) ReadWriteMode) hClose \h -> do
          hSeek h AbsoluteSeek place
          hPut h (bytes :: ByteString)
      rootOf dir name =
        select dir ("SELECT rootpage FROM sqlite_schema WHERE name = '" <> name <> "'") >>= \case
          [[SQLInteger page]] -> pure (toInteger page)
          rows -> fail (show rows)

  describe "finds no damage where there is none" do
    it "after edits, and leaves the directory as it is" $ inGraph \dir -> do
      before <- contentsOf dir
      fsck dir `shouldReturn` (0, "no damage found in 5 changes and 1 file\n", "")
      contentsOf dir `shouldReturn` before
      -- also in a line with others, and in a dry run
      for_ [["--dry-run", "-e", "fsck"], ["-e", "fsck; nid"]] \arguments -> do
        (code, out, err) <- geWith [] dir arguments
        (code, err) `shouldBe` (0, "")
        out `shouldSatisfy` ("no damage found in 5 changes and 1 file\n" `isPrefixOf`)
    it "in a new graph, to which it adds no system nodes" $ withSystemTempDirectory "ge-check" \scratch -> do
      let dir = scratch </> "g"
      createLogGraph dir
      fsck dir `shouldReturn` (0, "no damage found in 0 changes and 0 files\n", "")
      select dir "SELECT count(*) FROM change" `shouldReturn` [[SQLInteger 0]]
    it "after an import of node files" $ withSystemTempDirectory "ge-check" \scratch -> do
      let source = scratch </> "source"
          dir = scratch </> "g"
      (0, _, _) <- geWith [] source ["--new", "-e", "mk a; mk a/b; text t \"x\"; rm a/b"]
      (0, _, _) <- geWith [] dir ["--import-node-files", source, "-e", "nid"]
      (code, _, err) <- fsck dir
      (code, err) `shouldBe` (0, "")
    it "while another program writes, for which it doesn't wait" $ inGraph \dir ->
      change dir \tx -> do
        Store.addNode tx (smallNID 7) Nothing
        fsck dir `shouldReturn` (0, "no damage found in 5 changes and 1 file\n", "")
    it "in changes that wait, are only named, or are invalid" $ inGraph \dir -> do
      let (named, _) = received 16 [AddNode n1 Nothing Nothing]
      opened dir \g -> do
        store g 2 waiting
        store g 4 (invalid 15)
        store g 4 (invalid 0)
        -- which a newer program can judge
        store g 4 otherWaiting
        execute g.database "INSERT INTO change (id, state, not_sent) VALUES (?, 0, 0)" [SQLBlob named]
        -- a removal of what only that one adds
        execute g.database "INSERT INTO tombstone SELECT max(n), 3 FROM change" []
        n <- arrived g 1 [RemoveNode n1 [TagOf named 3]]
        applyStored g.database n
        n `shouldBe` 11
      (code, out, err) <- fsck dir
      (code, err) `shouldBe` (0, "")
      saysAll ["1 change waits for an update", "(upgrade-needed)", "2 changes are invalid, and are kept", "1 change is kept as an invalid one, which only a newer ge"] out
    it "where a synced graph lacks files" $ inGraph \dir -> do
      sql dir "UPDATE meta SET value = 'synced' WHERE key = 'mode'; UPDATE change SET not_sent = 0"
      removeFile (file dir)
      (code, out, err) <- fsck dir
      (code, err) `shouldBe` (0, "")
      saysAll ["not checked: 1 file that isn't on this device, as is normal", "`ge sync status ", "in 5 changes and 0 files"] out
      -- as while the first files arrive
      sql dir "UPDATE meta SET value = 1 WHERE key = 'pin_all'"
      for_ ["", wanted "NULL"] \row -> do
        sql dir row
        (codeOfAll, outOfAll, errOfAll) <- fsck dir
        (codeOfAll, errOfAll) `shouldBe` (0, "")
        saysAll ["This device is set to keep all files, but not all have arrived yet (files-not-on-device)"] outOfAll

  describe "finds tables that aren't what the log gives:" do
    let rebuilt title statements = damagedBy title statements Rebuilding
        removedEdge = "DELETE FROM edge WHERE s = '000000000000' AND o = '000000000002'"
        differs = "(tables-differ: "
    rebuilt "an edge that is missing" removedEdge ["lack something", "@000000000000 to @000000000002", differs <> "edge)"]
    rebuilt
      "an edge that is another"
      "UPDATE edge SET o = '000000000009' WHERE o = '000000000001'"
      ["something else than the log gives: the edge from @000000000000 to @000000000009"]
    rebuilt
      "an edge that is too much"
      "INSERT INTO edge VALUES (2, 999, '000000000001', '000000000002', '000000000003')"
      ["have something that the log doesn't give: the edge from @000000000001 to @000000000003"]
    rebuilt "an edge with what is no id" "UPDATE edge SET o = 'no' || char(27) WHERE o = '000000000001'" ["to \"no\\ESC\" with"]
    rebuilt "a node that is missing" "DELETE FROM node WHERE n = '000000000001'" ["that @000000000001 was added", differs <> "node)"]
    rebuilt "data that is an old version" "UPDATE data SET change = 2 WHERE n = '000000000001'" ["the data of @000000000001", differs <> "data)"]
    rebuilt "data with another content inline" "UPDATE data SET inline = x'00' WHERE n = '000000000001'" [differs <> "data)"]
    rebuilt "a wrong time" "UPDATE node_time SET modified_wall = 5 WHERE n = '000000000001'" ["the times of @000000000001", differs <> "node_time)"]
    rebuilt "a note of a removal that wasn't" "INSERT INTO tombstone VALUES (2, 1)" [differs <> "tombstone)"]
    rebuilt "a change in a segment that isn't there" "INSERT INTO segment_change VALUES (1, 2)" ["a change is in a segment that isn't there", "(invalid-row)"]
    rebuilt "a change whose row says another time" "UPDATE change SET hlc_wall = 5 WHERE n = 2" ["the change", "(invalid-row)"]
    rebuilt "a valid change that is kept as an invalid one" "UPDATE change SET state = 4 WHERE n = 5" ["(change-not-applied)"]
    it "an invalid change that was applied" $ inGraph \dir -> do
      opened dir \g -> store g 3 (invalid 15)
      isDamaged Rebuilding ["(invalid-change-applied)"] dir
      tryRebuild Rebuilding [] dir
    it "an index that lacks a row" $ inGraph \dir -> do
      -- an edge is removed with its rows of the indexes, and added again while the
      -- database doesn't know of this index
      [[SQLInteger page, SQLText definition]] <- select dir "SELECT rootpage, sql FROM sqlite_schema WHERE name = 'edge_slo'"
      [[SQLInteger change', SQLInteger index', SQLText s, SQLText l, SQLText o]] <-
        select dir "SELECT change, idx, s, l, o FROM edge WHERE o = '000000000001'"
      sql dir "DELETE FROM edge WHERE o = '000000000001'"
      sql dir "PRAGMA writable_schema = ON; DELETE FROM sqlite_schema WHERE name = 'edge_slo'"
      sql dir $
        "INSERT INTO edge VALUES (" <> intercalate ", " [tshow change', tshow index', quoted s, quoted l, quoted o] <> ")"
      sql dir $
        "PRAGMA writable_schema = ON; INSERT INTO sqlite_schema VALUES ('index', 'edge_slo', 'edge', "
          <> tshow page
          <> ", "
          <> quoted definition
          <> ")"
      (_, out, _) <- fsck dir
      out `shouldNotSatisfy` ("tables-differ" `isInfixOf`)
      isDamaged Rebuilding ["index edge_slo", "(database-damaged)"] dir
      tryRebuild Rebuilding [] dir
    for_ [("NULL", "no value"), ("x'00ff'", "bytes")] \(value, title) ->
      rebuilt
        ("an edge from " <> title <> ", which SQLite's own check finds")
        ( "PRAGMA writable_schema = ON; UPDATE sqlite_schema SET sql = replace(replace(sql, 'STRICT, ', ''), 's TEXT NOT NULL', 's TEXT')\
          \ WHERE name = 'edge'; PRAGMA writable_schema = RESET; UPDATE edge SET s = "
            <> value
            <> " WHERE change = 2; PRAGMA writable_schema = ON; UPDATE sqlite_schema SET sql = replace(replace(sql,\
               \ 's TEXT', 's TEXT NOT NULL'), 'WITHOUT', 'STRICT, WITHOUT') WHERE name = 'edge'; PRAGMA writable_schema = RESET"
        )
        ["SQLite's check of the database found: ", "(database-damaged)", "The tables can be made again from the log"]
    it "many, of which it names a few" $ inGraph \dir -> do
      sql
        dir
        "WITH RECURSIVE i(k) AS (SELECT 1 UNION ALL SELECT k + 1 FROM i WHERE k < 5000)\
        \ INSERT INTO node SELECT 2, 1000 + k, '000000000001' FROM i"
      isDamaged Rebuilding ["… and 4990 more like these (tables-differ: node)"] dir
      (_, out, err) <- fsck dir
      length (T.lines out) `shouldSatisfy` (< 20)
      err `shouldSatisfy` ("found 5000 problems" `isInfixOf`)

  describe "finds damage that no rebuild cures:" do
    let lost title statements = damagedBy title statements NoRebuild
        skipsTables = "could not check whether the tables have what the log gives"
        saved = "Keep the graph's directory. `ge sync rebuild "
    lost
      "a change with another byte"
      "UPDATE change SET bytes = CAST(substr(bytes, 1, 20) || CASE substr(bytes, 21, 1) WHEN x'ff' THEN x'00' ELSE x'ff' END || substr(bytes, 22) AS BLOB) WHERE n = 2"
      ["the change ", " in the log is damaged", "(damaged-change)", skipsTables, saved]
    lost
      "a change, and the row of another, which a rebuild would write again"
      "UPDATE change SET bytes = substr(bytes, 1, 30) WHERE n = 2; UPDATE change SET hlc_wall = 5 WHERE n = 3"
      ["more than those tables is damaged. What helps against that is said below", saved]
    lost "a change that is cut off" "UPDATE change SET bytes = substr(bytes, 1, 30) WHERE n = 2" ["(damaged-change)", skipsTables]
    lost "a change that is gone" "DELETE FROM change WHERE n = 2" ["the log lacks changes that were in it", "names a previous one that the log doesn't have", "names a change that the log doesn't have", "(log-incomplete)"]
    lost "a graph without a clock" "DELETE FROM meta WHERE key = 'hlc_wall'; DELETE FROM node WHERE n = '000000000001'" ["lacks a valid hlc_wall", "(tables-differ: node)"]
    lost "a state that there isn't" "UPDATE change SET state = 9 WHERE n = 2" ["(invalid-row)"]
    lost "a graph without a mode" "DELETE FROM meta WHERE key = 'mode'" ["lacks a valid mode", "(invalid-row)", saved]
    lost "a graph without a device" "DELETE FROM meta WHERE key = 'device_id'" ["device_id", "(invalid-row)", saved]
    lost "a graph without an id" "DELETE FROM meta WHERE key = 'graph_id'" ["graph_id", "(invalid-row)", saved]
    lost "an index that is gone" "DROP INDEX edge_slo" ["edge_slo", "(schema-damaged)"]
    lost "a table that is gone" "DROP TABLE edge" ["edge", "(schema-damaged)"]
    lost
      "a change with the number 0"
      "UPDATE change SET n = 0 WHERE n = 1; UPDATE change SET previous = 0 WHERE previous = 1;\
      \ UPDATE node SET change = 0 WHERE change = 1; UPDATE edge SET change = 0 WHERE change = 1;\
      \ UPDATE data SET change = 0 WHERE change = 1; UPDATE change SET hlc_wall = 5 WHERE n = 3"
      ["the table change is invalid"]
    for_
      [ ("a unique index that no graph has", "UNIQUE INDEX one ON node (change) WHERE change = 2", "index \"one\""),
        ("a trigger", "TRIGGER t AFTER INSERT ON node BEGIN SELECT RAISE(ABORT, 'no'); END", "trigger \"t\"")
      ]
      \(title, definition, shown) -> for_ [False, True] \isInterrupted ->
        it (title <> ", which has to go before a rebuild" <> (if isInterrupted then " can go on" else "")) $ inGraph \dir' -> do
          dir <- canonicalizePath dir'
          sql dir "DELETE FROM node WHERE change = 2"
          when isInterrupted $
            sql dir "INSERT INTO meta VALUES ('maintenance', 'rebuilding'); DELETE FROM edge; DELETE FROM node; DELETE FROM data; DELETE FROM node_time; UPDATE change SET state = 1"
          () <- sql dir ("CREATE " <> definition)
          let texts =
                [ "the database has something that no graph has: " <> shown <> ". A rebuild refuses because of it (schema-damaged)",
                  "Whoever made it has to remove it there. Then run fsck again"
                ]
          isDamaged NoRebuild texts dir
          (_, out, _) <- fsck dir
          for_ ["Nothing repairs", "sqlite3", "DROP"] \t -> out `shouldNotSatisfy` (t `isInfixOf`)
          let database = lookup databaseFileName <$> contentsOf dir
          before <- database
          tryRebuild NoRebuild texts dir
          database `shouldReturn` before
          -- as whoever made it does
          sql dir ("DROP " <> T.replace "\"" "" shown)
          (_, after, _) <- fsck dir
          after `shouldSatisfy` (rebuildCommand dir `isInfixOf`)
          tryRebuild Rebuilding [] dir
    for_ ["UNIQUE INDEX sqlite_extra ON node (change) WHERE change = 99", "TRIGGER sqlite_extra AFTER DELETE ON edge BEGIN SELECT 1; END"] \extra ->
      lost
        ("what has a name like SQLite's own: " <> unpack (concat (take 1 (T.words extra))))
        ("PRAGMA writable_schema = ON; CREATE " <> extra)
        ["the database has something that no graph has: "]
    it "many indexes, of which it names a few" $ inGraph \dir -> do
      sql dir $ concat ["CREATE INDEX extra" <> tshow i <> " ON node (n);" | i <- [1 .. 20 :: Int]]
      isDamaged NoRebuild ["… and 10 more like these (schema-damaged)"] dir
    lost "a previous change that is a text" "UPDATE meta SET value = '5' WHERE key = 'previous'" ["the previous change that the table meta names"]
    lost "a graph without pin_all" "DELETE FROM meta WHERE key = 'pin_all'" ["lacks a valid pin_all"]
    lost "a change that is only named and has bytes" "INSERT INTO change (id, state, not_sent, bytes) VALUES (zeroblob(16), 0, 0, x'00')" ["is only named, and its row says more"]
    lost
      "parts that aren't numbered from 0"
      "INSERT INTO change_part SELECT n, 1, bytes FROM change WHERE n = 5; UPDATE change SET bytes = NULL WHERE n = 5"
      ["the parts of a large change aren't numbered from 0 on"]
    it "an invalid change with a device id that is too short" $ inGraph \dir -> do
      opened dir \g -> store g 4 (invalid 15)
      sql dir "UPDATE change SET device = x'01' WHERE n = 6"
      isDamaged NoRebuild ["a row of the table change is invalid"] dir
      tryRebuild NoRebuild ["a row of the table change is invalid"] dir
    lost "a segment before the first position" "INSERT INTO segment VALUES (1, zeroblob(16), 0, 1, zeroblob(16))" ["the table segment is invalid"]
    lost "a wanted file with fewer than no attempts" "INSERT INTO blob_want VALUES (zeroblob(32), 1, 2, NULL, NULL, -1)" ["the table blob_want is invalid"]
    for_ [0, 1, 3, 8 :: Int] \reasons ->
      lost
        ("a wanted file with the reasons " <> show reasons)
        ("INSERT INTO blob_want VALUES (zeroblob(32), 1, " <> tshow reasons <> ", NULL, NULL, 0)")
        ["the table blob_want is invalid"]
    it "no damage in files wanted for each valid reason" $ inGraph \dir -> do
      for_ [2, 4, 6 :: Int] \reasons ->
        sql dir $ "INSERT INTO blob_want VALUES (randomblob(32), 1, " <> tshow reasons <> ", NULL, NULL, 0)"
      (code, _, err) <- fsck dir
      (code, err) `shouldBe` (0, "")
    lost
      "half a retirement"
      "INSERT INTO device (device, count, read_to, retired_ms) VALUES (zeroblob(16), 1, 0, 4)"
      ["the table device is invalid"]
    -- (a rebuild would make fsck content, and drop what the lost change did)
    it "a row of a change after the last" $ inGraph \dir -> do
      sql dir "INSERT INTO node VALUES (99, 0, '000000000001')"
      isDamaged NoRebuild ["the table node names a change that the log doesn't have"] dir
    it "a change that another one names, and that the log doesn't know, which was never there" $ inGraph \dir -> do
      let (ghost, _) = received 17 [AddNode n1 Nothing Nothing]
      opened dir \g -> do
        n <- arrived g 1 [RemoveNode n1 [TagOf ghost 3]]
        execute g.database "INSERT INTO change (id, state, not_sent) VALUES (?, 0, 0)" [SQLBlob ghost]
        applyStored g.database n
      (code, _, err) <- fsck dir
      (code, err) `shouldBe` (0, "")
      sql dir "DELETE FROM change WHERE n = 7"
      isDamaged Rebuilding ["the change 6 of the log names the change " <> hashHex ghost, "(log-incomplete)", "the table tombstone names a change"] dir
      tryRebuild Rebuilding [] dir
    it "the file of a change that isn't applied yet" $ inGraph \dir -> do
      let other = big "another text"
      opened dir \g -> do
        storeBlobsFor g [other]
        void $ arrived g 1 [SetData n1 (Content (contentHash other) (fromIntegral (length other)) Nothing) []]
      (0, out, "") <- fsck dir
      saysAll ["1 change is still to be applied", "in 6 changes and 2 files"] out
      writeFile (blobPath dir (contentHash other)) ("damaged" :: ByteString)
      isDamaged NoRebuild ["(blob-damaged)"] dir
    it "what is no file in the place of one, which it doesn't follow or read" $ inGraph \dir -> do
      let database = dir </> databaseFileName
          places =
            [ createFileLink database,
              createFileLink (dir </> "text"),
              createDirectory,
              (`createNamedPipe` 0o600)
            ]
      writeFile (dir </> "text") text
      before <- readFile database
      for_ places \place -> do
        removePathForcibly (file dir)
        place (file dir)
        (code, out, _) <- fsck dir
        code `shouldBe` 1
        saysAll ["(blob-not-a-file)", "has to be moved away first. Copy nothing onto it"] out
        out `shouldNotSatisfy` ("can be copied from a backup" `isInfixOf`)
      readFile database `shouldReturn` before
    it "a file in the place of a directory of files" $ inGraph \dir -> do
      let shard = takeDirectory (file dir)
      removeDirectoryRecursive shard
      writeFile shard ("x" :: ByteString)
      isDamaged NoRebuild ["(blob-not-a-file)", "has to be moved away first"] dir
      removeDirectoryRecursive (dir </> "blobs")
      writeFile (dir </> "blobs") ("x" :: ByteString)
      isDamaged NoRebuild ["(blobs-not-a-directory)"] dir
      -- all steps at once, in their order
      (_, out, _) <- fsck dir
      path <- canonicalizePath dir
      let command = "mkdir " <> pack path <> "/blobs"
          steps = [pack path <> "/blobs, has to be moved away first. Only then ", "`" <> command <> "` makes the directory again", "have to come from a backup"]
      saysAll steps out
      [length (fst (T.breakOn step out)) | step <- steps] `shouldSatisfy` \places -> places == sort places
      renamePath (dir </> "blobs") (dir <> ".blobs")
      runProcess_ (shell (unpack command))
      isDamaged NoRebuild ["(blob-missing)", "can be copied from a backup"] dir
      createDirectoryIfMissing True shard
      writeFile (file dir) text
      (code, _, _) <- fsck dir
      code `shouldBe` 0
    it "a pending change whose row says nothing of it" $ inGraph \dir -> do
      void . opened dir $ \g -> arrived g 1 [AddNode n1 Nothing Nothing]
      sql dir "UPDATE change SET device = NULL, hlc_wall = NULL, hlc_counter = NULL WHERE n = 6; INSERT INTO meta VALUES ('maintenance', 'rebuilding')"
      (_, out, err) <- fsck dir
      out `shouldNotSatisfy` ("(invalid-row)" `isInfixOf`)
      err `shouldNotSatisfy` ("(damage-found)" `isInfixOf`)
      sql dir "DELETE FROM meta WHERE key = 'maintenance'"
      isDamaged Rebuilding ["has a row that doesn't say what its bytes do"] dir
      tryRebuild Rebuilding [] dir
    it "an invalid change whose bytes are damaged, which could name files" $ inGraph \dir -> do
      opened dir \g -> store g 4 (invalid 15)
      sql dir "UPDATE change SET bytes = substr(bytes, 1, 5), length = 5 WHERE n = 6"
      isDamaged NoRebuild ["(damaged-change)", "could not check files that only the changes name"] dir
      tryRebuild NoRebuild ["(damaged-change)"] dir
    it "a file that has disappeared from a device that keeps all files" $ inGraph \dir -> do
      sql dir (synced <> "UPDATE change SET not_sent = 0; UPDATE meta SET value = 1 WHERE key = 'pin_all'; " <> wanted "1")
      (code, _, _) <- fsck dir
      code `shouldBe` 0
      removeFile (file dir)
      isDamaged NoRebuild ["(blob-disappeared)", "the data of @000000000002", pack (file dir), "`ge sync all-files "] dir
      -- (nobody else has it if the change that names it wasn't sent)
      sql dir "UPDATE change SET not_sent = 1"
      (_, unsent, _) <- fsck dir
      saysAll ["(blob-missing)"] unsent
      unsent `shouldNotSatisfy` ("(blob-disappeared)" `isInfixOf`)
    it "that the directory of files is missing" $ inGraph \dir -> do
      removeDirectoryRecursive (dir </> "blobs")
      isDamaged NoRebuild ["(blobs-directory-missing)", "with it 1 file", "`mkdir "] dir
      -- ge backup refuses until the directory is there
      sql dir "DELETE FROM node WHERE n = '000000000001'"
      (_, out, _) <- fsck dir
      let (before, after) = T.breakOn "ge backup first" out
      before `shouldSatisfy` ("`mkdir " `isInfixOf`)
      after `shouldSatisfy` ("`ge sync rebuild " `isInfixOf`)
    it "how the files of a missing directory come back in a synced graph" $ inGraph \dir -> do
      sql dir (synced <> "UPDATE change SET not_sent = 0")
      removeDirectoryRecursive (dir </> "blobs")
      let everywhere texts = do
            isDamaged NoRebuild ("(blobs-directory-missing)" : texts) dir
            writeFile (dir </> "blobs") ("x" :: ByteString)
            isDamaged NoRebuild ("(blobs-not-a-directory)" : texts) dir
            removeFile (dir </> "blobs")
      everywhere ["can be copied from a backup", "downloads it when something reads that data"]
      sql dir "UPDATE meta SET value = 1 WHERE key = 'pin_all'"
      everywhere ["downloads again the files that were in it", "`ge sync all-files ", "Only the others have to come from a backup"]
    it "damaged pages of a WAL that another program uses" $ inGraph \dir -> do
      -- (closing it would write them into the database)
      opened dir \g -> do
        for_ [n1, n2, n3] \n -> withTransaction g Writing id \tx -> Store.setBytes tx n "three"
        size <- length <$> readFile (dir </> databaseFileName <> "-wal")
        bracket (openBinaryFile (dir </> databaseFileName <> "-wal") ReadWriteMode) hClose \h ->
          for_ [0 .. (size - 32) `div` 4120 - 1] \frame -> do
            hSeek h AbsoluteSeek (toInteger (32 + frame * 4120 + 24 + 200))
            hPut h (B.replicate 3800 0x5a)
        (code, out, _) <- fsck dir
        (code, out) `shouldSatisfy` ((== 1) . fst)
        saysAll ["(database-damaged)"] out

  -- fsck and a rebuild go by the same
  describe "finds what the log has lost:" do
    let place = "INSERT INTO sync_state VALUES ('remote', '{\"endpoint\":\"https://e\",\"bucket\":\"b\",\"prefix\":\"p\"}');"
        -- a change of another device, which nothing names but what follows
        given = "UPDATE sqlite_sequence SET seq = 9 WHERE name = 'change';"
        inSegment = given <> "INSERT INTO segment VALUES (1, zeroblob(16), 1, 1, zeroblob(16)); INSERT INTO segment_change VALUES (1, 9);"
        inTables = "INSERT INTO node VALUES (9, 0, '000000000009');"
        begun = "INSERT INTO meta VALUES ('maintenance', 'rebuilding'); DELETE FROM edge; DELETE FROM node; DELETE FROM data; DELETE FROM node_time; UPDATE change SET state = 1;"
        paused = ", \"pausedSince\": \"2027-01-15T08:00:00Z\""
        lacks = "the log lacks changes that were in it"
        inSegments = "the table segment_change names a change that the log doesn't have"
        notNow = "a rebuild refuses now, since the changes that the log has lost are in the bucket, which can't be read now: "
        finds title statements entry helps texts = it title $ inGraph \dir' -> do
          dir <- canonicalizePath dir'
          () <- sql dir statements
          isDamagedWith (entry dir) helps texts dir
          tryRebuildWith (entry dir) helps texts dir
          -- named only where nothing cures it in place
          (_, out, _) <- withSystemTempDirectory "ge-home" \home -> do
            variables <- entry dir home
            fsckWith (const variables) dir
          (intoCommand dir `isInfixOf` out) `shouldBe` (helps == NoRebuild && notNow `notElem` texts)
        local _ _ = pure []
    finds "one that nothing names" given local Rebuilding [lacks]
    finds "one that a segment names" (synced <> place <> inSegment) (entryIn "") Rebuilding [lacks, inSegments]
    finds "one that a segment and the tables name" (synced <> place <> inSegment <> inTables) (entryIn "") Rebuilding [lacks, inSegments]
    finds "one that only the tables name" (synced <> place <> given <> inTables) (entryIn "") NoRebuild [lacks]
    finds "this device's last one" (synced <> place <> "DELETE FROM change WHERE n = 5") (entryIn "") NoRebuild [lacks]
    finds "one that a segment names, of a local graph" inSegment local NoRebuild [lacks, inSegments]
    finds "one that a segment names, of a paused graph" (synced <> place <> inSegment) (entryIn paused) NoRebuild [lacks, notNow, "`ge sync resume "]
    finds "one that a segment names, of a graph without an entry" (synced <> place <> inSegment) local NoRebuild [lacks, notNow, "`ge sync add "]
    finds "one that a segment names, of a graph whose entry names another place" (synced <> inSegment) (entryIn "") NoRebuild [lacks, notNow, "names another place"]
    finds
      "one that a segment names, of a retired device"
      (synced <> place <> inSegment <> "INSERT INTO device (device, count, read_to, retired_ms, retired_by) SELECT value, 1, 0, 4, value FROM meta WHERE key = 'device_id'")
      (entryIn "")
      NoRebuild
      [lacks, "`ge sync rejoin "]
    for_ ["DELETE FROM change WHERE n = 5", "DELETE FROM change WHERE n = 3", inSegment] \loss ->
      finds ("in a rebuild that has begun, whatever it is: " <> unpack loss) (begun <> loss) local Rebuilding ["(log-incomplete)", "it can go on"]
    finds
      "one whose segment is gone too"
      (synced <> place <> given <> inTables <> "INSERT INTO segment_change VALUES (1, 9)")
      (entryIn "")
      Rebuilding
      [lacks, inSegments, "a change is in a segment that isn't there"]
    finds "a part of a large one" "INSERT INTO change_part VALUES (9, 0, x'00')" local Rebuilding ["a part of a large change is there without its change"]
    finds "the last numbers" "DELETE FROM sqlite_sequence" local Rebuilding ["sqlite_sequence has for the table change is below"]
    finds
      "the last number of a segment"
      (synced <> place <> "INSERT INTO segment VALUES (4, zeroblob(16), 1, 1, zeroblob(16)); UPDATE sqlite_sequence SET seq = 3 WHERE name = 'segment'")
      (entryIn "")
      Rebuilding
      ["sqlite_sequence has for the table segment is below"]
    it "nothing where a rebuild gave it up already" $ inGraph \dir -> do
      sql dir (given <> "INSERT INTO meta VALUES ('given_up', 4)")
      (code, _, err) <- fsck dir
      (code, err) `shouldBe` (0, "")
    it "nothing after an edit that follows, and that names what it did itself" $ inGraph \dir -> do
      sql dir (given <> "INSERT INTO meta VALUES ('given_up', 4)")
      opened dir \g -> withTransaction g Writing id \tx ->
        for_ ["first", "second"] (Store.setBytes tx n1)
      select dir "SELECT max(n), count(*) FROM change" `shouldReturn` [[SQLInteger 10, SQLInteger 6]]
      (code, _, err) <- fsck dir
      (code, err) `shouldBe` (0, "")
    it "in an older graph what something names, and no damage in the definition" $ inGraph \dir -> do
      sql
        dir
        "PRAGMA writable_schema = ON; UPDATE sqlite_schema SET sql = replace(sql, ' AUTOINCREMENT', '');\
        \ DELETE FROM sqlite_schema WHERE name = 'sqlite_sequence'; PRAGMA writable_schema = RESET; VACUUM"
      select dir "SELECT count(*) FROM sqlite_schema WHERE sql LIKE '%AUTOINCREMENT%' OR name = 'sqlite_sequence'" `shouldReturn` [[SQLInteger 0]]
      (code, _, err) <- fsck dir
      (code, err) `shouldBe` (0, "")
      sql dir "DELETE FROM node WHERE change = 2"
      isDamaged Rebuilding ["(tables-differ: node)"] dir
      tryRebuild Rebuilding [] dir
      sql dir "DELETE FROM change WHERE n = 5"
      isDamaged NoRebuild ["the previous change that the table meta names isn't in the log"] dir
      tryRebuild NoRebuild ["the previous change that the table meta names isn't in the log"] dir

  describe "loses sight of the last changes," do
    -- as after a crash, SQLite drops what follows the first invalid frame of a
    -- WAL that nobody has open
    let crashed damage =
          inGraph \dir -> do
            let copy = dir <> ".copy"
                wal = databaseFileName <> "-wal"
            createDirectory copy
            createDirectoryIfMissing True (takeDirectory (file copy))
            writeFile (file copy) text
            opened dir \g -> do
              for_ ["three", "four"] \t -> withTransaction g Writing id \tx -> Store.setBytes tx n1 t
              for_ [databaseFileName, wal] \name -> readFile (dir </> name) >>= writeFile (copy </> name)
            bytes <- readFile (copy </> wal)
            writeFile (copy </> wal) (damage bytes)
            fsck copy
        flipped place bytes = take place bytes <> B.map (xor 255) (take 1 (drop place bytes)) <> drop (place + 1) bytes
        sees count = (0, "no damage found in " <> tshow (count :: Int) <> " changes and 1 file\n", "")
    it "but not where the WAL is as it was" $ crashed id `shouldReturn` sees 7
    it "if the last frame of the WAL was changed" $ crashed (\b -> flipped (length b - 100) b) `shouldReturn` sees 6
    it "if the WAL was cut off" $ crashed (\b -> take (length b - 5000) b) `shouldReturn` sees 6
    it "if the first frame of the WAL was changed" $ crashed (flipped 1000) `shouldReturn` sees 5

  describe "names only what isn't refused:" do
    let damagedChange = "UPDATE change SET bytes = substr(bytes, 1, 30) WHERE n = 2;"
        repairCommand dir = "`ge sync repair " <> pack dir <> "`"
        joinedAgain = "The graph can also be joined again beside it, under another name, but that lacks what isn't uploaded"
        -- run this while SQLite doesn't know this index of the changes
        without name statements dir = do
          [[SQLInteger page, SQLText definition]] <- select dir ("SELECT rootpage, sql FROM sqlite_schema WHERE name = '" <> name <> "'")
          sql dir ("PRAGMA writable_schema = ON; DELETE FROM sqlite_schema WHERE name = '" <> name <> "'")
          sql dir statements
          sql dir $
            "PRAGMA writable_schema = ON; INSERT INTO sqlite_schema VALUES ('index', '"
              <> name
              <> "', 'change', "
              <> tshow page
              <> ", "
              <> quoted definition
              <> ")"
        refused title statements entry = it title $ inGraph \dir' -> do
          dir <- canonicalizePath dir'
          sql dir (synced <> damagedChange <> statements)
          isDamagedWith (entry dir) NoRebuild [intoCommand dir] dir
          (_, out, _) <- withSystemTempDirectory "ge-home" \home -> do
            variables <- entry dir home
            fsckWith (const variables) dir
          out `shouldNotSatisfy` (repairCommand dir `isInfixOf`)
    it "a repair of a graph that syncs" $ inGraph \dir' -> do
      dir <- canonicalizePath dir'
      sql dir (synced <> damagedChange)
      isDamagedWith (entryIn "" dir) NoRebuild ["A shorter way: while the sync service runs, " <> repairCommand dir, intoCommand dir, joinedAgain] dir
    it "the same place for the new graph, also if the directory is given with a slash" $ inGraph \dir' -> do
      dir <- canonicalizePath dir'
      sql dir damagedChange
      (_, out, _) <- fsck (dir <> "/")
      out `shouldSatisfy` (intoCommand dir `isInfixOf`)
    it "what comes before the repair of a graph that doesn't sync here" $ do
      for_
        [ ("add", "sets it up to sync on this device again", \_ _ -> pure []),
          ("resume", "starts its syncing again", entryIn ", \"pausedSince\": \"2027-01-15T08:00:00Z\"")
        ]
        \(command, does, entry) -> inGraph \dir' -> do
          dir <- canonicalizePath dir'
          sql dir (synced <> damagedChange)
          isDamagedWith
            (entry dir)
            NoRebuild
            ["A shorter way: `ge sync " <> command <> " " <> pack dir <> "` " <> does <> ". After that, while the sync service runs, " <> repairCommand dir]
            dir
          sql dir "INSERT INTO device (device, count, read_to, retired_ms, retired_by) SELECT value, 1, 0, 4, value FROM meta WHERE key = 'device_id'"
          isDamagedWith (entry dir) NoRebuild [does <> ". `ge sync rejoin " <> pack dir <> "` makes this retired device a new one. After that, while "] dir
    refused "no repair of one whose entry is for another graph" "" (entryOf (pack (replicate 32 'a')) "")
    for_ ["mode", "device_id", "graph_id"] \key ->
      refused ("no repair of one without its " <> unpack key) ("DELETE FROM meta WHERE key = '" <> key <> "'") (entryIn "")
    refused "no repair of one that is being joined" "INSERT INTO meta VALUES ('maintenance', 'joining')" (entryIn "")
    refused "no repair of one without a table of the engine" "DROP TABLE sync_state" (entryIn "")
    it "no repair of one with a damaged change and a damaged page of the tables" $ inGraph \dir' -> do
      dir <- canonicalizePath dir'
      sql dir (synced <> damagedChange)
      page <- rootOf dir "node"
      overwrite dir ((page - 1) * 4096) (B.replicate 4096 0x5a)
      isDamagedWith (entryIn "" dir) NoRebuild ["(database-damaged)", "(damaged-change)", intoCommand dir, joinedAgain] dir
      (_, out, _) <- withSystemTempDirectory "ge-home" \home -> do
        variables <- entryIn "" dir home
        fsckWith (const variables) dir
      out `shouldNotSatisfy` (repairCommand dir `isInfixOf`)
    -- its engine would stop at the damage
    it "no repair of one with a damaged index" $ inGraph \dir' -> do
      dir <- canonicalizePath dir'
      sql dir (synced <> "UPDATE change SET not_sent = 0")
      without "change_not_sent" "UPDATE change SET not_sent = 1" dir
      isDamagedWith (entryIn "" dir) NoRebuild ["(database-damaged)", intoCommand dir, joinedAgain] dir
      (_, out, _) <- withSystemTempDirectory "ge-home" \home -> do
        variables <- entryIn "" dir home
        fsckWith (const variables) dir
      out `shouldNotSatisfy` (repairCommand dir `isInfixOf`)
    it "no rebuild that can't go on" $ inGraph \dir -> do
      sql dir ("INSERT INTO meta VALUES ('maintenance', 'rebuilding'); UPDATE change SET state = 1;" <> damagedChange)
      isDamaged NoRebuild ["(graph-in-maintenance: rebuilding)", "(damaged-change)"] dir
      tryRebuild NoRebuild ["(damaged-change)"] dir
    it "no rebuild while the log has a change that this ge can't read" $ inGraph \dir -> do
      opened dir \g -> store g 3 waiting
      sql dir "UPDATE change SET state = 2 WHERE n = 2"
      isDamaged NoRebuild ["a rebuild refuses now, since a newer program wrote some changes"] dir
    it "no repair of a synced graph whose rebuild can't go on" $ inGraph \dir' -> do
      dir <- canonicalizePath dir'
      sql dir (synced <> "INSERT INTO meta VALUES ('maintenance', 'rebuilding'); UPDATE change SET state = 1;" <> damagedChange)
      isDamagedWith (entryIn "" dir) NoRebuild [intoCommand dir, joinedAgain] dir
      (_, out, _) <- fsck dir
      out `shouldNotSatisfy` (repairCommand dir `isInfixOf`)
    -- the damage, whether a rebuild cures it
    for_
      [ ("an index of what isn't uploaded that lacks changes", \dir -> sql dir "UPDATE change SET not_sent = 0" >> without "change_not_sent" "UPDATE change SET not_sent = 1" dir, NoRebuild),
        ("an applied change that seems to wait", without "change_open" "UPDATE change SET state = 2 WHERE n = 2", NoRebuild),
        ("the same without the index", \dir -> sql dir "DROP INDEX change_open; UPDATE change SET state = 2 WHERE n = 2", NoRebuild),
        ("the same with it", (`sql` "UPDATE change SET state = 2 WHERE n = 2"), Rebuilding),
        ("a missing index of the tables", (`sql` "DROP INDEX edge_slo"), NoRebuild),
        ("a missing index of what isn't uploaded", (`sql` "DROP INDEX change_not_sent"), NoRebuild),
        ("a change that waits and is damaged", (`sql` "UPDATE change SET state = 2, previous = NULL, device = NULL, hlc_wall = NULL, hlc_counter = NULL, bytes = zeroblob(length) WHERE n = 5"), NoRebuild),
        ("a lost change", (`sql` "DELETE FROM change WHERE n = 5"), NoRebuild),
        ("a lost change in the middle", (`sql` "DELETE FROM change WHERE n = 3"), NoRebuild),
        ("a lost change that is still named", (`sql` "UPDATE change SET state = 0, not_sent = 0, previous = NULL, device = NULL, hlc_wall = NULL, hlc_counter = NULL, length = NULL, bytes = NULL WHERE n = 5"), NoRebuild),
        ("a page of the index of the ids", \dir -> rootOf dir "sqlite_autoindex_change_1" >>= \page -> overwrite dir ((page - 1) * 4096) (B.replicate 4096 0x5a), NoRebuild)
      ]
      \(title, damage, helps) -> it ("what a rebuild does with " <> title) $ inGraph \dir -> do
        () <- damage dir
        isDamaged helps [] dir
        tryRebuild helps [] dir
    it "a rebuild that meets what it applied already, and begins again" $ inGraph \dir -> do
      sql dir "INSERT INTO meta VALUES ('maintenance', 'rebuilding'); UPDATE change SET state = 1 WHERE n = 2"
      isDamaged Rebuilding ["the table node has something of a change that is still to be applied"] dir
      tryRebuild Rebuilding [] dir
    it "a rebuild that applies what waits needlessly" $ inGraph \dir -> do
      sql dir (synced <> "UPDATE change SET state = 2, previous = NULL, device = NULL, hlc_wall = NULL, hlc_counter = NULL WHERE n = 4")
      isDamaged Rebuilding ["1 change that this ge can read waits for an update of the sync service, without effect until then. If it can read it by now, a rebuild is enough"] dir
      tryRebuild Rebuilding [] dir
    it "a rebuild of a synced graph, which keeps what wasn't sent" $ inGraph \dir -> do
      sql dir (synced <> "UPDATE change SET not_sent = 0 WHERE n < 4; DELETE FROM edge; DELETE FROM data")
      isDamaged Rebuilding ["That keeps every change that the log holds, also those that aren't uploaded yet. But something can come back whose removal the log has lost", "make a backup of the graph with ge backup first, and then run `ge sync rebuild "] dir
      tryRebuild Rebuilding [] dir
      select dir "SELECT count(*) FROM change WHERE not_sent = 1" `shouldReturn` [[SQLInteger 2]]

  describe "is not misled by what the database holds:" do
    it "control characters, invalid UTF-8 and a maintenance that there isn't" $ inGraph \dir -> do
      sql dir "INSERT INTO meta VALUES ('maintenance', char(27) || '[31m' || char(10) || 'no damage found')"
      isDamaged NoRebuild ["a maintenance that there isn't", "(graph-in-maintenance: unknown)"] dir
      sql dir "DELETE FROM meta WHERE key = 'maintenance'; UPDATE node SET n = CAST(x'ff1b' AS TEXT) WHERE n = '000000000001'; DELETE FROM edge WHERE o = '000000000001'"
      isDamaged Rebuilding ["that \"\\255\\ESC\" was added", "(tables-differ: edge)"] dir
      tryRebuild Rebuilding [] dir
    it "values that are too long" $ inGraph \dir -> do
      sql dir "UPDATE node SET n = hex(zeroblob(1000000)) WHERE n = '000000000001'"
      isDamaged Rebuilding ["that (2000000 bytes) was added"] dir
      sql dir "UPDATE change SET id = zeroblob(3000000) WHERE n = 2; CREATE TABLE t (c DEFAULT 'x' /* long */)"
      (1, out, _) <- fsck dir
      length out `shouldSatisfy` (< 5000)
    it "a wrong hash in the tables, for which it asks for no file" $ inGraph \dir -> do
      sql dir "UPDATE data SET hash = zeroblob(32) WHERE inline IS NULL"
      isDamaged Rebuilding ["(tables-differ: data)"] dir
      (_, out, _) <- fsck dir
      out `shouldNotSatisfy` ("(blob-" `isInfixOf`)
    it "in a line with others, of which it stops none" $ inGraph \dir -> do
      removeFile (file dir)
      (code, out, err) <- geWith [] dir ["-e", "fsck; nid"]
      (code, "(damage-found)" `isInfixOf` (decodeUtf8 err :: Text)) `shouldBe` (1, True)
      saysAll ["(blob-missing)", "\n@000000000000"] (decodeUtf8 out)

  describe "holds up no other program, and stays in its place:" do
    it "a writer that commits during the copy and the check" $ inGraph \dir -> do
      sql dir "INSERT INTO sync_state VALUES ('test', zeroblob(150000000))"
      commits <- newIORef (0 :: Int)
      counted' <- newIORef []
      let trial =
            untouched
              { onPart = \what -> do
                  -- the first commit can take longer than the copy, since the
                  -- log of SQLite is long after the insert
                  when (what == "the copy") $
                    eventuallyWithin 60 ((> 0) <$> readIORef commits) `shouldReturn` True
                  when (what `elem` ["the copy", "SQLite's own check"]) $
                    readIORef commits >>= \n -> modifyIORef counted' (n :)
                  when (what == "what the log gives") $ change dir \tx -> Store.setBytes tx n1 "three"
              }
          write' conn = forever do
            execute conn "INSERT OR REPLACE INTO sync_state VALUES ('commits', 1)" []
            atomicModifyIORef' commits \n -> (n + 1, ())
      (said, err) <-
        bracket (openConnection (dir </> databaseFileName)) closeDatabase \conn -> do
          executeScript conn "PRAGMA synchronous = OFF; PRAGMA busy_timeout = 5000"
          withAsync (write' conn) \writer -> do
            result <- checked untouched {onPart = trial.onPart} dir
            result <$ cancel writer
      (said, err) `shouldBe` (["no damage found in 5 changes and 1 file"], "")
      [afterCopy, beforeCopy] <- readIORef counted'
      afterCopy - beforeCopy `shouldSatisfy` (> 0)
      (0, out, _) <- fsck dir
      out `shouldBe` "no damage found in 6 changes and 1 file\n"
    it "says nothing of another graph that took the place, and makes none there" $ inGraph \dir -> do
      let moving takes = untouched {onPart = \what -> when (what == "the copy") $ renameDirectory dir (dir <> ".old") >> takes}
          back = removeDirectoryRecursive dir >> renameDirectory (dir <> ".old") dir
      (said, err) <- checked (moving (createLogGraph dir)) dir
      (said, "(graph-moved)" `isInfixOf` err) `shouldBe` ([], True)
      back
      _ <- try (checked (moving (createDirectory dir)) dir) :: IO (Either SomeException ([Text], Text))
      listDirectory dir `shouldReturn` []
      back
    it "a full disk" $ inGraph \dir -> do
      (said, err) <- checked untouched {maxPages = Just 10} dir
      saysAll ["could not check the graph: ", "too little space in ", "set TMPDIR", "(disk-full)"] (unlines said)
      err `shouldSatisfy` ("(check-incomplete)" `isInfixOf`)
    it "a temporary directory where the copy can't be" $ inGraph \dir -> withSystemTempDirectory "ge-home" \home -> do
      let drive = home </> "Library/Mobile Documents/folder"
      createDirectoryIfMissing True drive
      for_ [(drive, "(target-in-icloud)"), (dir </> "blobs", "(target-in-graph)"), (home </> "none", "(no-temporary-directory)")] \(place, code) -> do
        (1, "", err) <- geWith [("HOME", home), ("TMPDIR", place)] dir ["-e", "fsck"]
        saysAll [code, "Set TMPDIR to another directory"] (decodeUtf8 err)
    it "a signal, after which the copy is gone" $ inGraph \dir -> do
      sql dir "WITH RECURSIVE i(k) AS (SELECT 1 UNION ALL SELECT k + 1 FROM i WHERE k < 400000) INSERT INTO node SELECT 2, 1000 + k, '000000000001' FROM i"
      for_ [sigINT, sigTERM] \signal -> withSystemTempDirectory "ge-home" \home -> do
        environment <- filter ((`notElem` ["TMPDIR", "XDG_DATA_HOME"]) . fst) <$> getEnvironment
        let ge =
              proc "ge" [dir, "-e", "fsck"]
                & setEnv ([("TMPDIR", home), ("XDG_DATA_HOME", home </> "data")] <> environment)
                & setStdout nullStream
                & setStderr nullStream
            appears =
              filter ("ge-fsck" `isPrefixOf`) <$> listDirectory home >>= \case
                name : _ -> pure (home </> name)
                [] -> threadDelay 1000 >> appears
        withProcessWait ge \running -> do
          Just copy <- timeout 20000000 appears
          mode <- fileMode <$> getFileStatus copy
          mode Bits..&. 0o77 `shouldBe` 0
          threadDelay 20000
          getPid running >>= traverse_ (signalProcess signal)
          waitExitCode running >>= (`shouldNotBe` ExitFailure 1)
        filter ("ge-fsck" `isPrefixOf`) <$> listDirectory home `shouldReturn` []
    it "a page of a table" $ for_ ["edge", "change", "node_time", "meta"] \table -> inGraph \dir -> do
      page <- rootOf dir table
      overwrite dir ((page - 1) * 4096) (B.replicate 4096 0x5a)
      isDamaged NoRebuild ["(database-damaged)", "could not check "] dir
      tryRebuild NoRebuild ["(database-damaged)"] dir
    -- Then the index is out of order, and a search that begins in the middle misses what follows.
    it "an id in the index of the ids, and no loss of the changes that it hides" $ inGraph \dir -> do
      sql dir "UPDATE change SET previous = 99 WHERE previous IS NOT NULL"
      [[SQLBlob middle]] <-
        select dir "SELECT id FROM change INDEXED BY sqlite_autoindex_change_1 WHERE id IS NOT NULL ORDER BY id LIMIT 1 OFFSET 2"
      page <- rootOf dir "sqlite_autoindex_change_1"
      bytes <- readFile (dir </> databaseFileName)
      let start = (page - 1) * 4096
          (before, _) = B.breakSubstring middle (B.take 4096 (B.drop (fromInteger start) bytes))
      overwrite dir (start + toInteger (length before)) (B.replicate 16 0xff)
      isDamaged NoRebuild ["(database-damaged)", "(invalid-row)"] dir
      (_, out, _) <- fsck dir
      out `shouldNotSatisfy` ("(log-incomplete)" `isInfixOf`)
    it "the beginning of the file" $ inGraph \dir -> do
      overwrite dir 0 (B.replicate 4096 0x5a)
      isDamaged NoRebuild ["is not a database", "could not check the rest of the graph"] dir
    it "a file that is cut off" $ inGraph \dir -> do
      bytes <- readFile (dir </> databaseFileName)
      for_ [length bytes `div` 2, length bytes - 2000] \size -> do
        writeFile (dir </> databaseFileName) (take size bytes)
        isDamaged NoRebuild ["(database-damaged)"] dir
    it "a file that is missing or damaged, which a copy of it cures" $ inGraph \dir -> do
      for_ [(removeFile, "(blob-missing)"), ((`writeFile` ("other" :: ByteString)), "(blob-damaged)")] \(damage, code) -> do
        damage (file dir)
        isDamaged NoRebuild ["the data of @000000000002 is ", code, "copied from a backup"] dir
        writeFile (file dir) text
        fsck dir `shouldReturn` (0, "no damage found in 5 changes and 1 file\n", "")

  describe "says what it can't check:" do
    let incomplete title prepare texts = it title $ inGraph \dir -> do
          () <- prepare dir
          (code, out, err) <- fsck dir
          (code, out) `shouldSatisfy` ((== 1) . fst)
          saysAll texts out
          out `shouldNotSatisfy` ("no damage" `isInfixOf`)
          err `shouldSatisfy` ("(check-incomplete)" `isInfixOf`)
          err `shouldSatisfy` ("fsck could not check all of the graph" `isPrefixOf`)
          err `shouldNotSatisfy` ("(damage-found)" `isInfixOf`)
        maintained what = incomplete ("a graph in maintenance: " <> unpack what) \dir ->
          sql dir ("INSERT INTO meta VALUES ('maintenance', '" <> what <> "')")
    incomplete "a newer schema" (`sql` "PRAGMA user_version = 5") ["(newer-database)"]
    incomplete
      "changes that a newer program applied"
      (`opened` \g -> store g 3 waiting)
      ["could not check 1 change that this ge can't read, since a newer program wrote it", "whether the tables have what the log gives", "files that only the changes name"]
    maintained "joining" ["(graph-in-maintenance: joining)"]
    maintained "rebuilding" ["(graph-in-maintenance: rebuilding)", "it can go on. That keeps every change that the log holds: ", "`ge sync rebuild "]
    incomplete
      "a missing file that only this device may have had"
      (\dir -> sql dir "UPDATE meta SET value = 'synced' WHERE key = 'mode'" >> removeFile (file dir))
      ["may have had the only copy", "(blob-missing)", "can be copied from a backup"]
    incomplete
      "a change in more pieces than it reads"
      ( `sql`
          "INSERT INTO change_part SELECT n, 0, bytes FROM change WHERE n = 5; UPDATE change SET bytes = NULL WHERE n = 5;\
          \ WITH RECURSIVE i(k) AS (SELECT 1 UNION ALL SELECT k + 1 FROM i WHERE k < 100000) INSERT INTO change_part SELECT 5, k, x'' FROM i"
      )
      ["whose bytes are in more than 100,000 pieces", "whether the tables have what the log gives"]
    incomplete
      "a change to be applied that needs a newer ge"
      (`opened` \g -> store g 1 waiting)
      ["could not check 1 change that this ge can't read"]
    for_ [("the directory of files", (</> "blobs")), ("a directory of files in it", takeDirectory . file)] \(what, place) ->
      it ("files behind a link: " <> what) $ inGraph \dir -> do
        let moved = dir <> ".moved"
        renameDirectory (place dir) moved
        createDirectoryLink moved (place dir)
        writeFile (file dir) ("other" :: ByteString)
        (code, out, err) <- fsck dir
        (code, "(damage-found)" `isInfixOf` err) `shouldBe` (1, False)
        saysAll ["could not check ", "it is behind a link, which fsck doesn't follow (blob-not-readable)"] out
        out `shouldNotSatisfy` ("backup" `isInfixOf`)
    incomplete
      "many files, of which it names a few"
      ( \dir -> do
          let texts = [big (encodeUtf8 (tshow n)) | n <- [1 .. 15 :: Int]]
          opened dir \g -> do
            storeBlobsFor g texts
            withTransaction g Writing id \tx -> for_ (zip [10 ..] texts) \(n, t) -> Store.setBytes tx (smallNID n) t
          for_ texts \t -> setFileMode (blobPath dir (contentHash t)) 0
      )
      ["… and 5 more like these (blob-not-readable)"]
    maintained "removing" ["(graph-in-maintenance: removing)"]
    incomplete "a file that can't be read" (\dir -> setFileMode (file dir) 0) ["could not check ", "(blob-not-readable)"]
  where
    received device actions = encoded (operationOf device actions)
    encoded op = either (error . show) id (encodeOperation op)
    operationOf device actions =
      Operation
        { device = replicate device 8,
          previous = Nothing,
          hlc = Hlc 5 0,
          isImport = False,
          actions,
          random = replicate 8 0,
          program = "test",
          zone = 0
        }
    -- of format version 2
    waiting = "\xa3\x00\x02\x05\x80\x07\x48\&12345678" :: LByteString
    otherWaiting = "\xa3\x00\x02\x05\x80\x07\x48\&87654321" :: LByteString
    -- with a device that is too short
    invalid device = snd (received device [])
    -- keep a change, in this state
    store :: LogGraph -> Int64 -> LByteString -> IO ()
    store g state bytes =
      execute
        g.database
        "INSERT INTO change (id, state, not_sent, length, bytes) VALUES (?, ?, 0, ?, ?)"
        [ maybe SQLNull SQLBlob (verdictId (checkOperation bytes)),
          SQLInteger state,
          SQLInteger (L.length bytes),
          SQLBlob (toStrict bytes)
        ]
    -- store a change of another device, which is still to be applied; its number
    arrived g state actions = do
      let (name, bytes) = received 16 actions
      store g state bytes
      execute
        g.database
        "UPDATE change SET device = ?, hlc_wall = 5, hlc_counter = 0 WHERE id = ?"
        [SQLBlob (replicate 16 8), SQLBlob name]
      query g.database "SELECT n FROM change WHERE id = ?" [SQLBlob name] >>= \case
        [[SQLInteger n]] -> pure n
        rows -> fail (show rows)

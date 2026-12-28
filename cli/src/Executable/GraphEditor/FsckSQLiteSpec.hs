-- | @fsck@ on a SQLite graph, run as a program on graphs that are really damaged
module Executable.GraphEditor.FsckSQLiteSpec where

import DAL.Log.Blobs
import DAL.Log.Database
import DAL.Log.Labels (ensureSystemNodes)
import DAL.Log.Operation
import DAL.Log.ReplaySpec (applyStored)
import DAL.Log.Store qualified as Store
import DAL.SQLite.Database
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as L
import Data.Text qualified as T
import Executable.GraphEditor.SQLiteGraphSpec (big, geWith, link)
import Models.NID
import MyPrelude hiding (link)
import System.Directory
import System.Environment (lookupEnv)
import System.IO (openBinaryFile)
import System.Posix.Files (setFileMode)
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
      fsck dir = do
        (code, out, err) <- geWith [] dir ["-e", "fsck"]
        pure (code, decodeUtf8 out :: Text, decodeUtf8 err :: Text)
      saysAll texts printed = for_ texts \t -> printed `shouldSatisfy` (t `isInfixOf`)
      rebuildCommand dir = "`ge sync rebuild " <> pack dir <> "`"
      isDamaged helps texts dir = do
        path <- canonicalizePath dir
        before <- contentsOf dir
        (code, out, err) <- fsck path
        (code, out) `shouldSatisfy` ((== 1) . fst)
        saysAll texts out
        err `shouldSatisfy` ("the graph is damaged (damage-found): fsck found " `isPrefixOf`)
        out `shouldNotSatisfy` ("no damage" `isInfixOf`)
        (rebuildCommand path `isInfixOf` out) `shouldBe` (helps == Rebuilding)
        contentsOf dir `shouldReturn` before
      -- that the cure works, or that no rebuild is one, if there is a program to
      -- try it with
      tryRebuild helps dir =
        lookupEnv "GRAPH_SYNCD_FOR_TESTS" >>= traverse_ \program -> withSystemTempDirectory "ge-rebuild" \home -> do
          for_ ["keys.json", "credentials.json"] \name -> writeFile (home </> name) ("{}" :: ByteString)
          (code, _, err) <-
            geWith [("GRAPH_SYNCD", program)] "sync" $
              ["rebuild", dir, "--no-launchctl", "--config", home </> "config.json"]
                <> ["--keys-file", home </> "keys.json", "--credentials-file", home </> "credentials.json"]
          (codeAfter, out, _) <- fsck dir
          (helps, code, codeAfter, err, out) `shouldSatisfy` \_ -> case helps of
            Rebuilding -> (code, codeAfter) == (0, 0)
            NoRebuild -> codeAfter == 1
      damagedBy title statements helps texts =
        it title $ inGraph \dir -> do
          () <- sql dir statements
          isDamaged helps texts dir
          tryRebuild helps dir
      contentsOf dir = do
        names <- sort <$> listDirectory dir
        concat <$> for names \name -> do
          isDirectory <- doesDirectoryExist (dir </> name)
          if isDirectory
            then ((name, "") :) <$> contentsOf (dir </> name)
            else (\bytes -> [(name, contentHash bytes)]) <$> readFile (dir </> name)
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
        execute g.database "INSERT INTO change (id, state, not_sent) VALUES (?, 0, 0)" [SQLBlob named]
        -- a removal of what only that one adds
        execute g.database "INSERT INTO tombstone SELECT max(n), 3 FROM change" []
        (n, _) <- receive g [RemoveNode n1 [TagOf named 3]]
        n `shouldBe` 10
      (code, out, err) <- fsck dir
      (code, err) `shouldBe` (0, "")
      saysAll ["1 change waits for an update", "(upgrade-needed)", "2 changes are invalid, and are kept"] out
    it "where a synced graph lacks files" $ inGraph \dir -> do
      sql dir "UPDATE meta SET value = 'synced' WHERE key = 'mode'"
      removeFile (file dir)
      (code, out, err) <- fsck dir
      (code, err) `shouldBe` (0, "")
      saysAll ["not checked: 1 file that isn't on this device", "`ge sync status ", "in 5 changes and 0 files"] out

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
    rebuilt "a change whose row says another time" "UPDATE change SET hlc_wall = 5 WHERE n = 2" ["the change", "(invalid-row)"]
    rebuilt "a valid change that is kept as an invalid one" "UPDATE change SET state = 4 WHERE n = 5" ["(change-not-applied)"]
    it "an invalid change that was applied" $ inGraph \dir -> do
      opened dir \g -> store g 3 (invalid 15)
      isDamaged Rebuilding ["(invalid-change-applied)"] dir
      tryRebuild Rebuilding dir
    it "an index that lacks a row" $ inGraph \dir -> do
      -- the row is removed while the database doesn't know of the index
      [[SQLInteger page, SQLText definition]] <- select dir "SELECT rootpage, sql FROM sqlite_schema WHERE name = 'edge_slo'"
      sql dir "PRAGMA writable_schema = ON; DELETE FROM sqlite_schema WHERE name = 'edge_slo'"
      sql dir "INSERT INTO edge VALUES (2, 999, '000000000001', '000000000002', '000000000003')"
      sql dir $
        "PRAGMA writable_schema = ON; INSERT INTO sqlite_schema VALUES ('index', 'edge_slo', 'edge', "
          <> tshow page
          <> ", '"
          <> definition
          <> "')"
      sql dir "DELETE FROM edge WHERE change = 2 AND idx = 999 AND 0"
      isDamaged Rebuilding ["index edge_slo", "(database-damaged)"] dir
      tryRebuild Rebuilding dir
    it "many, of which it names a few" $ inGraph \dir -> do
      sql
        dir
        "WITH RECURSIVE i(k) AS (SELECT 1 UNION ALL SELECT k + 1 FROM i WHERE k < 5000)\
        \ INSERT INTO node SELECT 2, 1000 + k, '000000000001' FROM i"
      isDamaged Rebuilding ["… and 4990 more problems like these (tables-differ: node)"] dir
      (_, out, err) <- fsck dir
      length (T.lines out) `shouldSatisfy` (< 20)
      err `shouldSatisfy` ("found 5000 problems" `isInfixOf`)

  describe "finds damage that no rebuild cures:" do
    let lost title statements = damagedBy title statements NoRebuild
        skipsTables = "not checked: whether the tables have what the log gives"
        backup = "use a backup if you have one"
    lost
      "a change with another byte"
      "UPDATE change SET bytes = CAST(substr(bytes, 1, 20) || x'ff' || substr(bytes, 22) AS BLOB) WHERE n = 2"
      ["the change ", " in the log is damaged", "(damaged-change)", skipsTables, backup]
    lost "a change that is cut off" "UPDATE change SET bytes = substr(bytes, 1, 30) WHERE n = 2" ["(damaged-change)", skipsTables]
    lost "a change that is gone" "DELETE FROM change WHERE n = 2" ["(tables-differ: ", "the log lacks changes that were in it", "names a previous one that isn't there"]
    lost "a state that there isn't" "UPDATE change SET state = 9 WHERE n = 2" ["(invalid-row)"]
    lost "a graph without a mode" "DELETE FROM meta WHERE key = 'mode'" ["it has no mode", "(database-damaged)"]
    lost "a graph without a device" "DELETE FROM meta WHERE key = 'device_id'" ["device_id", "(invalid-row)"]
    lost "an index that is gone" "DROP INDEX edge_slo" ["edge_slo", "(schema-damaged)"]
    lost "a table that is gone" "DROP TABLE edge" ["edge", "(schema-damaged)"]
    lost "a segment with a change that isn't there" "INSERT INTO segment_change VALUES (1, 99)" ["(invalid-row)"]
    it "a page of a table" $ for_ ["edge", "change", "node_time", "meta"] \table -> inGraph \dir -> do
      page <- rootOf dir table
      overwrite dir ((page - 1) * 4096) (B.replicate 4096 0x5a)
      isDamaged NoRebuild ["(database-damaged)", "not checked: "] dir
      tryRebuild NoRebuild dir
    it "the beginning of the file" $ inGraph \dir -> do
      overwrite dir 0 (B.replicate 4096 0x5a)
      isDamaged NoRebuild ["is not a database", "not checked: all the rest"] dir
    it "a file that is cut off" $ inGraph \dir -> do
      bytes <- readFile (dir </> databaseFileName)
      writeFile (dir </> databaseFileName) (take (length bytes `div` 2) bytes)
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
          err `shouldNotSatisfy` ("(damage-found)" `isInfixOf`)
        maintained what = incomplete ("a graph in maintenance: " <> unpack what) \dir ->
          sql dir ("INSERT INTO meta VALUES ('maintenance', '" <> what <> "')")
    incomplete "a newer schema" (`sql` "PRAGMA user_version = 5") ["(newer-database)"]
    incomplete
      "changes that a newer program applied"
      (`opened` \g -> store g 3 waiting)
      ["1 change that a newer program applied", "whether the tables have what the log gives"]
    maintained "joining" ["(graph-in-maintenance: joining)"]
    maintained "rebuilding" ["(graph-in-maintenance: rebuilding)", "`ge sync rebuild "]
    maintained "removing" ["(graph-in-maintenance: removing)"]
    incomplete "a file that can't be read" (\dir -> setFileMode (file dir) 0) ["not checked: ", "(blob-not-readable)"]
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
    -- apply a change of another device
    receive g actions = do
      let (name, bytes) = received 16 actions
      store g 1 bytes
      execute
        g.database
        "UPDATE change SET device = ?, hlc_wall = 5, hlc_counter = 0 WHERE id = ?"
        [SQLBlob (replicate 16 8), SQLBlob name]
      query g.database "SELECT n FROM change WHERE id = ?" [SQLBlob name] >>= \case
        [[SQLInteger n]] -> applyStored g.database n $> (n, name)
        rows -> fail (show rows)

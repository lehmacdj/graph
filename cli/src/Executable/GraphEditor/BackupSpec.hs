-- | @ge backup@, run as a program
module Executable.GraphEditor.BackupSpec where

import Control.Concurrent (threadDelay)
import DAL.Log.Backup (copyDatabase)
import DAL.Log.Blobs
import DAL.Log.Database
import DAL.Log.Labels (ensureSystemNodes)
import DAL.Log.Operation (Action (..), Content (..), Verdict (..), checkOperation, contentHash, verdictId)
import DAL.Log.ReplaySpec (encoded, logGivesTables, operationBy)
import DAL.Log.Store qualified as Store
import DAL.Log.Wants (asEngine)
import DAL.SQLite.Database (Connection, SQLData (..), closeDatabase, execute, executeScript, openDatabase, openDatabaseReadOnly, query)
import DAL.SQLite.Operation (Hlc (..))
import Data.Bits ((.|.))
import Data.Text qualified as T
import Database.SQLite3 qualified as Direct
import Executable.GraphEditor.GoldenSpec (againIfKilled, geEnvironment)
import Executable.GraphEditor.SQLiteGraphSpec (big, geWith, link)
import Models.NID
import MyPrelude hiding (at, from, is, link, second, send, to)
import System.Directory
import System.Environment (getEnvironment, lookupEnv)
import System.FilePath.Glob (glob)
import System.Posix.Files
  ( createNamedPipe,
    directoryMode,
    fileMode,
    getFileStatus,
    setFdSize,
    setFileMode,
    setFileSize,
  )
import System.Posix.IO
  ( OpenFileFlags (..),
    OpenMode (ReadWrite, WriteOnly),
    closeFd,
    defaultFileFlags,
    openFd,
  )
import System.Posix.Signals qualified as Signals
import System.Process.Typed
import Utils.Testing

spec_backup :: Spec
spec_backup = do
  let inScratch :: (FilePath -> IO a) -> IO a
      inScratch = withSystemTempDirectory "ge-backup"
      opened :: FilePath -> (LogGraph -> IO a) -> IO a
      opened = withLogGraph "ge test" (pure ())
      backup = backupAt []
      backupAt environment graph target = do
        (code, out, err) <- geWith environment "backup" [graph, target]
        pure (code, decodeUtf8 out :: Text, decodeUtf8 err :: Text)
      -- a graph whose nodes 1 to n have data in blobs
      graphWith n dir = do
        createLogGraph dir
        opened dir \g -> do
          withTransaction g Writing id ensureSystemNodes
          for_ [1 .. n] (addData g)
      addData g i = do
        let bytes = dataOf i
        storeBlobsFor g [bytes]
        withTransaction g Writing id \tx -> do
          link tx nilNID (tshow i) (smallNID i)
          Store.setBytes tx (smallNID i) bytes
      dataOf :: Int -> ByteString
      dataOf i = big (encodeUtf8 (tshow i))
      pathOf dir i = blobPath dir (contentHash (dataOf i))
      setMeta dir key value = opened dir \g ->
        execute
          g.database
          "INSERT OR REPLACE INTO meta (key, value) VALUES (?, ?)"
          [SQLText key, SQLText value]
      -- add a change of another device to the log, in this state
      keep :: FilePath -> Int -> LByteString -> IO ()
      keep dir state' bytes = opened dir \g ->
        execute
          g.database
          "INSERT INTO change (id, state, not_sent, length, bytes) VALUES (?, ?, 0, ?, ?)"
          [ maybe SQLNull SQLBlob (verdictId (checkOperation bytes)),
            SQLInteger (fromIntegral state'),
            SQLInteger (fromIntegral (length (toStrict bytes))),
            SQLBlob (toStrict bytes)
          ]
      named :: Connection -> IO [ByteString]
      named conn =
        query conn "SELECT DISTINCT hash FROM data WHERE hash IS NOT NULL AND inline IS NULL" []
          <&> \rows -> [digest | [SQLBlob digest] <- rows]
      -- a graph that opens and holds each file that it names
      isWhole dir = do
        listDirectory dir >>= (`shouldMatchList` ["graph.sqlite3", "blobs"])
        opened dir \g -> do
          query g.database "PRAGMA integrity_check" [] `shouldReturn` [[SQLText "ok"]]
          named g.database >>= traverse_ \digest ->
            blobIsIntact dir digest `shouldReturn` True
        logGivesTables dir
        (code, _, err) <- geWith [] dir ["-e", "fsck; ls"]
        (code, err) `shouldBe` (0, "")
      filesIn dir = do
        names <- sort <$> listDirectory dir
        concat <$> for names \name -> do
          let path = dir </> name
          isDirectory <- doesDirectoryExist path
          if isDirectory then filesIn path else (\bytes -> [(path, contentHash bytes)]) <$> readFile path
      says code text = text `shouldSatisfy` (("(" <> code <> ")") `isInfixOf`)
      saysNothingOf code text = text `shouldSatisfy` (not . (code `isInfixOf`))
  it "copies a graph while another program goes on writing it" $ inScratch \dir -> do
    let graph = dir </> "g"
    graphWith 20 graph
    written <- newIORef (20 :: Int)
    environment <- geEnvironment dir <$> getEnvironment
    let writer = opened graph \g -> forever do
          i <- (+ 1) <$> readIORef written
          addData g i
          writeIORef written i
        waitForWriter writing' since = do
          now <- readIORef written
          stopped <- isJust <$> poll writing'
          unless (now > since || stopped) $ threadDelay 500 >> waitForWriter writing' since
        -- until the backup has begun to copy the database or the blobs
        untilCopying p = do
          copied <-
            concat <$> for ["graph.sqlite3", "blobs/*/*"] \file ->
              glob (dir </> ".copy*.backing-up*" </> "graph" </> file)
          ended <- getExitCode p
          when (null copied && isNothing ended) $ threadDelay 500 >> untilCopying p
    copies <- withAsync writer \writing' -> do
      copies <- for [1 .. 5 :: Int] \n -> do
        let copy = dir </> ("copy" <> show n)
            config = proc "ge" ["backup", graph, copy] & setEnv environment & setStdin nullStream
        before <- readIORef written
        withProcessTerm (config & setStdout nullStream & setStderr byteStringOutput) \p -> do
          Just pid <- getPid p
          untilCopying p
          -- it waits there while the graph changes
          let send signal = void . tryAny $ Signals.signalProcess signal pid
          bracket_ (send Signals.sigSTOP) (send Signals.sigCONT) $
            readIORef written >>= waitForWriter writing'
          code <- waitExitCode p
          err <- atomically (getStderr p)
          (code, err) `shouldBe` (ExitSuccess, "")
        later <- readIORef written
        pure (copy, before, later)
      poll writing' >>= \case
        Nothing -> pure ()
        Just _ -> expectationFailure "the writer stopped"
      pure copies
    for_ copies \(copy, before, later) -> do
      isWhole copy
      count <- length <$> opened copy (named . (.database))
      count `shouldSatisfy` (\c -> c >= before && c <= later + 1)
    listDirectory dir >>= (`shouldMatchList` ("g" : map (\n -> "copy" <> show n) [1 .. 5 :: Int]))
  it "says that a backup is complete if a signal ends it then" $ inScratch \dir -> do
    let (graph, copy) = (dir </> "g", dir </> "copy")
    graphWith 1 graph
    for_ [Signals.sigINT, Signals.sigTERM, Signals.sigHUP] \signal -> do
      environment <- geEnvironment dir <$> getEnvironment
      let config = proc "ge" ["backup", graph, copy] & setEnv environment & setStdin nullStream
      out <- withProcessTerm (config & setStdout byteStringOutput & setStderr nullStream) \p -> do
        let waitForCopy = doesPathExist copy >>= \is -> unless is waitForCopy
        timeout 30000000 waitForCopy `shouldReturn` Just ()
        -- It has no id any more if it has ended by now.
        getPid p >>= traverse_ (void . tryAny . Signals.signalProcess signal)
        _ <- waitExitCode p
        atomically (getStdout p)
      decodeUtf8 (toStrict out) `shouldSatisfy` (("copied the graph to " :: Text) `isInfixOf`)
      removePathForcibly copy
  it "takes a copy that can't go on for a failure" $ inScratch \dir -> do
    let connected name = bracket (openDatabase (dir </> name)) closeDatabase
        failsWith code (e :: Direct.SQLError) = e.sqlError == code
        rows conn = query conn "SELECT count(*) FROM t" []
    for_ ["from", "to"] (createDirectory . (dir </>))
    connected "from" \from -> connected "from" \other -> connected "to" \to -> do
      -- not in WAL mode, in which no writer is in the way
      executeScript from "CREATE TABLE t (x); INSERT INTO t VALUES (zeroblob(100000)), (1)"
      for_ [from, to] (`executeScript` "PRAGMA busy_timeout = 0")
      executeScript other "BEGIN EXCLUSIVE"
      copyDatabase from to `shouldThrow` failsWith Direct.ErrorBusy
      executeScript other "ROLLBACK"
      connected "to" \holding -> do
        executeScript holding "BEGIN EXCLUSIVE"
        copyDatabase from to `shouldThrow` failsWith Direct.ErrorBusy
        executeScript holding "ROLLBACK"
      bracket (openDatabaseReadOnly (dir </> "to")) closeDatabase \readOnly ->
        copyDatabase from readOnly `shouldThrow` failsWith Direct.ErrorReadOnly
      copyDatabase from to
      rows to `shouldReturn` [[SQLInteger 2]]
  it "takes no lock, changes nothing, and leaves other files out" $ inScratch \dir -> do
    let (graph, copy) = (dir </> "g", dir </> "copy")
        digits = replicate 64 'a'
    graphWith 3 graph
    writeFile (graph </> "notes.txt") ("x" :: ByteString)
    writeFile (graph </> "blobs" </> "blob.tmp123") ("x" :: ByteString)
    writeFile (graph </> "blobs" </> digits) ("x" :: ByteString)
    createDirectory (graph </> "blobs" </> "bb")
    -- not where its name says, and not in the digits that names have
    writeFile (graph </> "blobs" </> "bb" </> digits) ("x" :: ByteString)
    writeFile (graph </> "blobs" </> "bb" </> replicate 64 'B') ("x" :: ByteString)
    writeFile (longWriteLockFile graph) ("" :: ByteString)
    setFileMode graph 0o700
    asEngine graph $ opened graph \g -> do
      -- so that the WAL has changes that the database file doesn't
      addData g 4
      executeScript g.database "BEGIN IMMEDIATE"
      let content = filter ((/= graph </> "graph.sqlite3-shm") . fst) <$> filesIn graph
      before <- content
      (code, out, err) <- backup graph copy
      (code, err) `shouldBe` (0, "")
      out `shouldSatisfy` ("with 4 files\n" `isInfixOf`)
      content `shouldReturn` before
      executeScript g.database "ROLLBACK"
    isWhole copy
    sort . map fst
      <$> filesIn copy
        `shouldReturn` sort ((copy </> "graph.sqlite3") : [pathOf copy i | i <- [1 .. 4]])
    fileMode <$> getFileStatus copy `shouldReturn` directoryMode .|. 0o700
    -- also if no other program has it open, and with a relative path and a
    -- slash at the end
    before <- filesIn graph
    (code, _, _) <- geWith [] "backup" [graph <> "/", copy <> "2/"]
    code `shouldBe` 0
    later <- filesIn graph
    later `shouldSatisfy` \files -> all (`elem` files) before
    isWhole (copy <> "2")
    -- a backup of a backup
    (second, _, _) <- backup copy (dir </> "copy3")
    second `shouldBe` 0
    isWhole (dir </> "copy3")
  it "leaves out damaged and unreadable files, and copies the rest" $ inScratch \dir -> do
    let (graph, copy) = (dir </> "g", dir </> "copy")
    graphWith 6 graph
    writeFile (pathOf graph 1) ("wrong" :: ByteString)
    setFileMode (pathOf graph 2) 0
    removeFile (pathOf graph 3)
    (code, out, err) <- backup graph copy
    code `shouldBe` 1
    -- a graph that isn't synced can't get the missing one from anywhere
    length (filter ("(file-not-copied)" `isInfixOf`) (lines err)) `shouldBe` 3
    for_ [1, 2, 3] \i -> err `shouldSatisfy` (pack (pathOf graph i) `isInfixOf`)
    for_ ["blob-damaged", "blob-missing"] (`says` err)
    take 1 (lines err) `shouldBe` ["the backup was made, but it is incomplete, so ge backup counts as failed"]
    saysNothingOf "files-not-on-device" out
    out `shouldSatisfy` ("with 3 files" `isInfixOf`)
    for_ [1 .. 6] \i ->
      doesFileExist (pathOf copy i) `shouldReturn` (i > 3)
    logGivesTables copy
    -- a directory that can't be listed: its files are not said to be absent
    let directory = take (length (graph </> "blobs/aa")) (pathOf graph 4)
    flip finally (setFileMode directory 0o755) do
      setFileMode directory 0
      (code', out', err') <- backup graph (copy <> "2")
      code' `shouldBe` 1
      err' `shouldSatisfy` ((pack directory <> " couldn't be read") `isInfixOf`)
      map (\i -> pack (pathOf graph i) `isInfixOf` err') [3, 4] `shouldBe` [True, False]
      saysNothingOf "files-not-on-device" out'
  it "misses a file of replaced data too, in a graph that isn't synced" $ inScratch \dir -> do
    let graph = dir </> "g"
    graphWith 2 graph
    opened graph \g -> withTransaction g Writing id \tx -> Store.setBytes tx (smallNID 1) "small"
    removeFile (pathOf graph 1)
    (code, _, err) <- backup graph (dir </> "copy")
    code `shouldBe` 1
    for_ [pack (pathOf graph 1), "(blob-missing)"] \part -> err `shouldSatisfy` (part `isInfixOf`)
  it "says once that the files can't be read if it may only list their directories" $ inScratch \dir -> do
    let (graph, copy) = (dir </> "g", dir </> "copy")
        blobs = graph </> "blobs"
    graphWith 6 graph
    flip finally (setFileMode blobs 0o755) do
      setFileMode blobs 0o444
      (code, out, err) <- backup graph copy
      code `shouldBe` 1
      map ((pack blobs <> " couldn't be read") `isPrefixOf`) (lines err) `shouldBe` [False, True]
      out `shouldSatisfy` ("with 0 files" `isInfixOf`)
      out `shouldNotSatisfy` ("isn't on this device" `isInfixOf`)
      out `shouldNotSatisfy` ("aren't on this device" `isInfixOf`)
  it "doesn't wait for a pipe that has the name of a file" $ inScratch \dir -> do
    let (graph, copy) = (dir </> "g", dir </> "copy")
    graphWith 3 graph
    removeFile (pathOf graph 1)
    createNamedPipe (pathOf graph 1) 0o644
    -- a program that has it open and writes nothing
    bracket (openFd (pathOf graph 1) ReadWrite defaultFileFlags) closeFd \_ -> do
      Just (code, out, err) <- timeout 30000000 (backup graph copy)
      code `shouldBe` 1
      says "file-not-copied" err
      err `shouldSatisfy` (pack (pathOf graph 1) `isInfixOf`)
      out `shouldSatisfy` ("with 2 files" `isInfixOf`)
  it "names the graph's real directory in the steps of a backup through a link" $ inScratch \scratch -> do
    dir <- canonicalizePath scratch
    let graph = pack (dir </> "g")
    graphWith 1 (dir </> "g")
    createDirectoryLink "g" (dir </> "link")
    (code, out, _) <- backup (dir </> "link") (dir </> "copy")
    code `shouldBe` 0
    -- a pause follows the link, and mv would move the link itself: the graph would
    -- stay where it is, paused
    let steps = filter ("  " `isPrefixOf`) (lines out)
    length steps `shouldBe` 6
    for_ steps (saysNothingOf (pack (dir </> "link")))
    out `shouldSatisfy` (("`ge sync pause " <> graph <> "`") `isInfixOf`)
    out `shouldSatisfy` (("mv " <> graph <> " " <> graph <> ".old-") `isInfixOf`)
    out `shouldSatisfy` ((" " <> graph <> "`, or to keep the backup") `isInfixOf`)
    -- on a Mac without the sync service, step 1 fails with the other code that it names
    environment <- filter ((/= "GRAPH_SYNCD") . fst) . geEnvironment dir <$> getEnvironment
    (pausing, _, err) <-
      readProcess (shell (unpack ("ge sync pause " <> graph)) & setStdin nullStream & setEnv environment)
    pausing `shouldBe` ExitFailure 1
    err `shouldSatisfy` ("(sync-service-not-found)" `isInfixOf`)
  it "says what a backup lacks" $ inScratch \scratch -> do
    -- the steps name the real directory
    dir <- canonicalizePath scratch
    let graph = dir </> "g"
        run name = do
          (code, out, err) <- backup graph (dir </> name)
          (code, err) `shouldBe` (0, "")
          pure out
        incomplete = "the backup was made, but it is incomplete, so ge backup counts as failed"
        -- the backup is there, but doesn't count as one
        lacking = lackingIn []
        lackingIn environment name = do
          (code, out, err) <- backupAt environment graph (dir </> name)
          code `shouldBe` 1
          out `shouldSatisfy` ("copied the graph to " `isPrefixOf`)
          err `shouldSatisfy` ((incomplete <> "\n") `isPrefixOf`)
          says "files-not-on-device" err
          doesDirectoryExist (dir </> name) `shouldReturn` True
          pure (out <> err)
    graphWith 2 graph
    local <- run "local"
    for_ ["files-not-on-device", "graph-in-maintenance", "key", "--bucket"] (`saysNothingOf` local)
    local `shouldSatisfy` ("To put the backup back" `isInfixOf`)
    local `shouldSatisfy` ("Keep the old directory" `isInfixOf`)
    local `shouldSatisfy` ("ge sync add refuses the backup and names the merge" `isInfixOf`)
    setMeta graph "mode" "synced"
    opened graph \g -> execute g.database "UPDATE change SET not_sent = 0" []
    for_ [1, 2] (removeFile . pathOf graph)
    synced <- lacking "synced"
    synced `shouldSatisfy` ("2 files of the graph aren't on this device" `isInfixOf`)
    synced `shouldSatisfy` (("`ge sync all-files " <> pack graph <> " on`") `isInfixOf`)
    saysNothingOf "replaced versions" synced
    -- a file that only a replaced version has
    opened graph \g -> withTransaction g Writing id \tx -> Store.setBytes tx (smallNID 1) "small"
    replaced <- lacking "replaced"
    replaced `shouldSatisfy` ("2 files of the graph aren't on this device" `isInfixOf`)
    replaced `shouldSatisfy` ("1 of them only for replaced versions" `isInfixOf`)
    opened graph \g -> execute g.database "UPDATE meta SET value = 1 WHERE key = 'pin_all'" []
    kept <- lacking "kept"
    saysNothingOf "all-files" kept
    kept `shouldSatisfy` (("haven't arrived yet. `ge sync status " <> pack graph <> "`") `isInfixOf`)
    -- what the device had, which the sync service doesn't notice while it runs
    let wants i presentAt =
          opened graph \g -> execute g.database "INSERT INTO blob_want VALUES (?, 1, 2, ?, NULL, 0)" [SQLBlob (contentHash (dataOf i)), presentAt]
        keeping = "`ge sync all-files " <> pack graph <> " on`"
    wants 1 SQLNull
    wants 2 (SQLInteger 1)
    gone <- lacking "one-gone"
    gone `shouldSatisfy` (("1 of them were here and have disappeared (blob-disappeared). " <> keeping) `isInfixOf`)
    gone `shouldSatisfy` ("The others haven't arrived yet. `ge sync status " `isInfixOf`)
    opened graph \g -> execute g.database "UPDATE blob_want SET present_at = 1" []
    allGone <- lacking "all-gone"
    allGone `shouldSatisfy` (("all files, but these were here and have disappeared (blob-disappeared). " <> keeping) `isInfixOf`)
    saysNothingOf "arrived yet" allGone
    synced `shouldSatisfy` ("key isn't in the backup" `isInfixOf`)
    -- a restore is no undo
    synced `shouldSatisfy` ("undoes nothing that was synced since" `isInfixOf`)
    synced `shouldSatisfy` (("`ge " <> pack (dir </> "synced") <> "`") `isInfixOf`)
    saysNothingOf "undoes nothing" local
    -- (the directory's name for the old graph has the date)
    synced `shouldSatisfy` (("`ge sync add " <> pack graph <> "`") `isInfixOf`)
    synced `shouldSatisfy` (("`ge sync add " <> pack graph <> ".old-") `isInfixOf`)
    synced `shouldSatisfy` (("`ge sync forget " <> pack graph <> ".old-") `isInfixOf`)
    -- a change that wasn't sent names a file that nobody else has
    opened graph \g -> execute g.database "UPDATE change SET not_sent = 1" []
    (unsentCode, _, unsentErr) <- backup graph (dir </> "unsent")
    unsentCode `shouldBe` 1
    says "blob-missing" unsentErr
    (take 1 (lines unsentErr), length (lines unsentErr)) `shouldBe` ([incomplete], 3)
    -- (a move and a merge mark every change so until the repair has read the bucket)
    opened graph \g -> execute g.database "INSERT INTO sync_state (key, value) VALUES ('repair', 1)" []
    unknown <- lacking "unknown"
    unknown `shouldSatisfy` ("Whether the bucket has 2 of them isn't known yet" `isInfixOf`)
    unknown `shouldSatisfy` (("`ge sync status " <> pack graph <> "` no longer shows a repair") `isInfixOf`)
    -- then the marks are right again
    opened graph \g -> execute g.database "UPDATE sync_state SET value = 2 WHERE key = 'repair'" []
    (sendingCode, _, sendingErr) <- backup graph (dir </> "sending")
    (sendingCode, length (lines sendingErr)) `shouldBe` (1, 3)
    opened graph \g -> do
      execute g.database "DELETE FROM sync_state" []
      execute g.database "UPDATE change SET not_sent = 0" []
    let setState key value = opened graph \g ->
          execute g.database "INSERT INTO sync_state (key, value) VALUES (?, ?)" [SQLText key, SQLText value]
    -- each directory goes on with its own bucket
    setState "remote" "{\"bucket\":\"b\",\"endpoint\":\"https://x.example\",\"prefix\":\"\"}"
    placed <- lacking "placed"
    saysNothingOf "x.example" placed
    -- what waits is in the configuration, and names the path that the backup is to take
    let place id' prefix = "{\"graph\": \"" <> replicate 32 id' <> "\", \"endpoint\": \"https://e\", \"bucket\": \"b\", \"prefix\": \"" <> prefix <> "\"}" :: String
        service = dir </> "Library/Application Support/graph-syncd"
    createDirectoryIfMissing True service
    let configure more =
          writeFile (service </> "config.json") . encodeUtf8 . pack $
            "{\"graphs\": [{\"directory\": \""
              <> graph
              <> "\", \"region\": \"auto\", "
              <> drop 1 (place 'b' "q" & initEx)
              <> more
              <> ", \"origin\": {\"kind\": \"merge\", \"key\": \""
              <> replicate 32 'c'
              <> "\", \"device\": \""
              <> replicate 32 'd'
              <> "\", \"from\": "
              <> place 'a' "p"
              <> ", \"to\": "
              <> place 'b' "q"
              <> "}}]}"
        pausing =
          "1. Run `ge sync pause "
            <> pack graph
            <> "`, so that the sync service lets go of the graph. If it answers that the sync service isn't"
            <> " installed (sync-service-not-found), or has no configuration for the directory"
            <> " (not-configured), nothing syncs the graph: go on\n"
        resuming =
          ". Run `ge sync resume "
            <> pack graph
            <> "`, which starts its syncing again. Leave this out if step 1 answered that the graph was"
            <> " paused already, or if nothing syncs the graph\n"
    configure ""
    waiting <- lackingIn [("HOME", dir)] "waiting"
    configure ", \"pausedSince\": \"2027-01-01T00:00:00Z\""
    paused <- lackingIn [("HOME", dir)] "paused"
    -- Whatever the entry says, and without one: the steps are followed later, when
    -- it can say something else. So a pause that ends for a move that waits is
    -- asked for again.
    let before =
          "To put the backup back, take these steps in order, and stop at an error that a step doesn't"
            <> " name. If `ge sync status "
            <> pack graph
            <> "` shows a move or a merge that isn't finished (move-pending), let it end before the"
            <> " first step:\n  "
    for_ [local, synced, waiting, paused] \out ->
      for_ [before <> pausing, resuming] \step -> out `shouldSatisfy` (step `isInfixOf`)
    paused `shouldSatisfy` (("`ge sync resume " <> pack graph <> "` starts syncing again, which finishes it") `isInfixOf`)
    configure ""
    says "move-pending" waiting
    waiting `shouldSatisfy` ("let this end: a merge of this graph, aaaa" `isInfixOf`)
    waiting `shouldSatisfy` ("isn't finished yet. The sync service finishes it" `isInfixOf`)
    waiting `shouldSatisfy` (("`ge sync add " <> pack graph <> "`") `isInfixOf`)
    for_ [("joining", "goes on syncing"), ("rebuilding", "`ge sync rebuild " <> pack graph <> "`"), ("migrating", "may be")] \(what, hint) -> do
      setMeta graph "maintenance" what
      out <- lacking (unpack what)
      says ("graph-in-maintenance: " <> what) out
      out `shouldSatisfy` (hint `isInfixOf`)
  it "fails until it has every file that the log names, and names 20 that it lacks" $ inScratch \dir -> do
    let graph = dir </> "g"
        missing err = filter ("  missing: " `isPrefixOf`) (lines err)
        arrive numbers = opened graph \g -> storeBlobsFor g (map dataOf numbers)
    graphWith 26 graph
    setMeta graph "mode" "synced"
    opened graph \g -> do
      withTransaction g Writing id \tx -> Store.setBytes tx (smallNID 1) "small"
      execute g.database "UPDATE change SET not_sent = 0" []
    for_ [1 .. 25] (removeFile . pathOf graph)
    (first', _, firstErr) <- backup graph (dir </> "first")
    first' `shouldBe` 1
    missing firstErr
      `shouldBe` ["  missing: the data of " <> tshow (smallNID i) <> ", " <> pack (pathOf graph i) | i <- [2 .. 21]]
    lines firstErr `shouldSatisfy` elem "  and 5 other files"
    -- replaced versions count too
    arrive [2 .. 25]
    (old, _, oldErr) <- backup graph (dir </> "old")
    (old, missing oldErr) `shouldBe` (1, ["  missing: replaced data, " <> pack (pathOf graph 1)])
    arrive [1]
    (whole, _, wholeErr) <- backup graph (dir </> "whole")
    (whole, wholeErr) `shouldBe` (0, "")
  it "fails if there may be files that it can't know of, also if all that it knows are here" $ inScratch \dir -> do
    let graph = dir </> "g"
        change sql = opened graph \g -> execute g.database sql []
        backedUp name = do
          (code, _, err) <- backup graph (dir </> name)
          doesDirectoryExist (dir </> name) `shouldReturn` True
          pure (code, drop 1 (lines err))
        -- of format version 2
        newer = "\xa3\x00\x02\x05\x80\x07\x48\&12345678" :: LByteString
    graphWith 3 graph
    setMeta graph "mode" "synced"
    change "UPDATE change SET not_sent = 0"
    -- this ge can read what an older program left waiting
    change "UPDATE change SET state = 2 WHERE n = 2"
    backedUp "readable" `shouldReturn` (0, [])
    keep graph 2 newer
    -- a newer program may also have applied it, or kept it as invalid, before the
    -- user went back to this one
    for_ [2, 3, 4 :: Int] \state' -> do
      change ("UPDATE change SET state = " <> tshow state' <> " WHERE n = (SELECT max(n) FROM change)")
      backedUp ("waiting-" <> show state')
        `shouldReturn` (1, ["1 change waits for an update of this program, which can't tell yet which files it names (upgrade-needed)"])
    change "DELETE FROM change WHERE n = (SELECT max(n) FROM change)"
    setMeta graph "maintenance" "joining"
    (joining, why) <- backedUp "joining"
    (joining, length why) `shouldBe` (1, 1)
    says "graph-in-maintenance: joining" (unlines why)
    -- the whole log is there
    setMeta graph "maintenance" "rebuilding"
    backedUp "rebuilding" `shouldReturn` (0, [])
  it "takes the files of a change from its bytes, whatever its state" $ inScratch \dir -> do
    let graph = dir </> "g"
        lacked = SetData (smallNID 1) (Content (contentHash (dataOf 9)) (fromIntegral (length (dataOf 9))) Nothing) []
        bytesOf = snd . encoded . operationBy (replicate 16 7) (Hlc 5 0)
        valid = bytesOf [lacked]
        -- the second hash is too short
        invalid = bytesOf [lacked, SetData (smallNID 1) (Content "short" 5 Nothing) []]
        backedUpWith state' bytes name = do
          keep graph state' bytes
          (code, _, err) <- backup graph (dir </> (name <> show state'))
          opened graph \g -> execute g.database "DELETE FROM change WHERE n = (SELECT max(n) FROM change)" []
          pure (code, filter ("  missing: " `isPrefixOf`) (lines err), "(database-damaged)" `isInfixOf` err)
    graphWith 2 graph
    setMeta graph "mode" "synced"
    opened graph \g -> execute g.database "UPDATE change SET not_sent = 0" []
    checkOperation valid `shouldSatisfy` \case Valid _ _ -> True; _ -> False
    checkOperation invalid `shouldSatisfy` \case Invalid _ _ -> True; _ -> False
    for_ [2, 4] \state' -> do
      backedUpWith state' invalid "invalid" `shouldReturn` (0, [], False)
      -- a rebuild applies what was kept as invalid by mistake
      backedUpWith state' valid "valid"
        `shouldReturn` (1, ["  missing: replaced data, " <> pack (pathOf graph 9)], False)
  it "takes a file that the bucket is known to lack for lost" $ inScratch \dir -> do
    let graph = dir </> "g"
        hashOf = hashHex . contentHash . dataOf
    graphWith 3 graph
    setMeta graph "mode" "synced"
    opened graph \g -> do
      execute g.database "UPDATE change SET not_sent = 0" []
      -- the third is here again
      execute
        g.database
        "INSERT INTO sync_state (key, value) VALUES ('missing_files', json_array(?, ?))"
        [SQLText (hashOf 1), SQLText (hashOf 3)]
    for_ [1, 2] (removeFile . pathOf graph)
    (code, _, err) <- backup graph (dir </> "copy")
    code `shouldBe` 1
    [line] <- pure (filter ("(blob-missing)" `isInfixOf`) (lines err))
    for_ [pack (pathOf graph 1), "the bucket lacked it too"] \part ->
      line `shouldSatisfy` (part `isInfixOf`)
    err `shouldSatisfy` ("1 file of the graph isn't on this device" `isInfixOf`)
  it "copies a graph that the app removes, without the mark that says so" $ inScratch \dir -> do
    let (graph, copy) = (dir </> "g", dir </> "copy")
    graphWith 2 graph
    setMeta graph "maintenance" "removing"
    (code, out, err) <- backup graph copy
    (code, err) `shouldBe` (0, "")
    saysNothingOf "graph-in-maintenance" out
    isWhole copy
    -- the graph itself keeps it
    (refused, _, why) <- geWith [] graph ["-e", "ls"]
    refused `shouldBe` 1
    says "graph-in-maintenance: removing" (decodeUtf8 why)
  it "prints commands that put a backup back twice" $ inScratch \dir -> do
    let graph = dir </> "g"
        -- the commands that move directories, as they are printed
        moves out = [command | line <- lines out, "`[ ! -e" `isInfixOf` line, command <- take 1 (drop 1 (T.splitOn "`" line))]
        run command = (== ExitSuccess) <$> runProcess (shell (unpack command))
        names = length <$> opened' graph
        opened' at = opened at (named . (.database))
    graphWith 1 graph
    (_, first', _) <- backup graph (dir </> "one")
    traverse run (moves first') `shouldReturn` [True, True]
    opened graph (`addData` 2)
    -- the name for the old directory is one that is free, not the one of before
    (_, second', _) <- backup graph (dir </> "two")
    opened graph (`addData` 3)
    traverse run (moves second') `shouldReturn` [True, True]
    names `shouldReturn` 2
    old <- sort . filter ("g.old-" `isPrefixOf`) <$> listDirectory dir
    length old `shouldBe` 2
    listDirectory dir >>= (`shouldMatchList` ("g" : old))
    sort <$> traverse (fmap length . opened' . (dir </>)) old `shouldReturn` [1, 3]
    -- the same commands again move nothing into another graph
    before <- traverse (listDirectory . (dir </>)) old
    traverse run (moves second') `shouldReturn` [False, False]
    traverse (listDirectory . (dir </>)) old `shouldReturn` before
    -- the backup can have the name that the old directory would get
    (_, third, _) <- backup graph (dir </> "g.old")
    traverse run (moves third) `shouldReturn` [True, True]
    names `shouldReturn` 2
  it "puts a synced backup back by the steps that it prints" $
    -- with a sync service that keeps its keys in files, if there is one
    lookupEnv "GRAPH_SYNCD_FOR_TESTS" >>= traverse_ \program -> inScratch \scratch -> do
      dir <- canonicalizePath scratch
      let graph = dir </> "g"
          home = dir </> "home"
          config = home </> "Library/Application Support/graph-syncd/config.json"
          -- (not in a .app, for the reason in SQLiteGraphSpec)
          service = dir </> "service" </> "graph-syncd"
          word w = "'" <> w <> "'"
          names at = length <$> opened at (named . (.database))
      for_ [home, dir </> "service"] (createDirectoryIfMissing True)
      for_ ["keys.json", "credentials.json"] \name -> writeFile (home </> name) ("{}" :: ByteString)
      -- the printed commands name nothing of what keeps this service away from
      -- the Keychain and from launchd
      writeFile service . encodeUtf8 . pack $
        "#!/bin/sh\nexec "
          <> word program
          <> " \"$@\" --no-launchctl --config "
          <> word config
          <> " --keys-file "
          <> word (home </> "keys.json")
          <> " --credentials-file "
          <> word (home </> "credentials.json")
          <> "\n"
      setFileMode service 0o755
      environment <- (("GRAPH_SYNCD", service) :) . geEnvironment home <$> getEnvironment
      let run command = do
            (code, out, err) <- readProcess (shell (unpack command) & setStdin nullStream & setEnv environment)
            (command, code, out <> err) `shouldSatisfy` \(_, code', _) -> code' == ExitSuccess
      graphWith 1 graph
      run . pack $ "ge sync add " <> graph <> " --endpoint file://" <> dir <> "/remote/ --bucket b --prefix p"
      -- through a link, which the steps don't name
      createDirectoryLink "g" (dir </> "link")
      (_, out, _) <- backupAt [("HOME", home)] (dir </> "link") (dir </> "one")
      -- the first command of each step: the second of a step is another way, or comes later
      let commands = [command | line <- lines out, "  " `isPrefixOf` line, _ : command : _ <- [T.splitOn "`" line]]
      map (unwords . take 3 . words) commands
        `shouldBe` ["ge sync pause", "[ ! -e", "[ ! -e", "ge sync add", "ge sync resume", "ge sync add"]
      -- what is edited after the backup is only in the old directory
      opened graph (`addData` 2)
      traverse_ run commands
      names graph `shouldReturn` 1
      [old] <- filter ("g.old-" `isPrefixOf`) <$> listDirectory dir
      names (dir </> old) `shouldReturn` 2
      -- both sync, and the pause is over
      configuration <- decodeUtf8 <$> readFile config :: IO Text
      length (T.splitOn "\"directory\"" configuration) `shouldBe` 3
      configuration `shouldSatisfy` (not . ("pausedSince" `isInfixOf`))
  it "makes no backup of a graph that was moved or replaced meanwhile" $ inScratch \dir -> do
    let graph = dir </> "g"
        -- so long that the backup is still copying it when the graph is moved,
        -- and cut off then
        long in' = blobPath in' (replicate 32 0)
        untilCopying = whenM (null <$> glob (long (dir </> ".copy*.backing-up*" </> "graph"))) (threadDelay 500 >> untilCopying)
    graphWith 2 graph
    graphWith 2 (dir </> "other")
    createDirectoryIfMissing True (graph </> "blobs" </> "00")
    writeFile (long graph) ("" :: ByteString)
    for_ [False, True] \isReplaced -> do
      let copy = dir </> ("copy" <> show isReplaced)
      setFileSize (long graph) 60000000000
      (code, out, err) <- withAsync (backup graph copy) \running -> do
        timeout 30000000 untilCopying `shouldReturn` Just ()
        renameDirectory graph (dir </> "away")
        when isReplaced (renameDirectory (dir </> "other") graph)
        setFileSize (long (dir </> "away")) 0
        wait running
      (code, out) `shouldBe` (1, "")
      says "graph-moved" err
      doesPathExist copy `shouldReturn` False
      when isReplaced (removeDirectoryRecursive graph)
      renameDirectory (dir </> "away") graph
    renameDirectory (graph </> "blobs") (dir </> "blobs")
    (code, _, err) <- backup graph (dir </> "copy")
    code `shouldBe` 1
    says "blobs-directory-missing" err
    doesPathExist (dir </> "copy") `shouldReturn` False
  it "keeps a copy of a damaged database, and says so" $ inScratch \dir -> do
    let (graph, copy) = (dir </> "g", dir </> "copy")
        database = graph </> "graph.sqlite3"
    graphWith 40 graph
    -- the page at the root of the table that has the log, which a copy doesn't read
    [[SQLInteger page, SQLInteger size]] <- opened graph \g ->
      query g.database "SELECT rootpage, page_size FROM sqlite_schema, pragma_page_size WHERE name = 'change'" []
    bytes <- readFile database
    let (before, after) = splitAt (fromIntegral ((page - 1) * size)) bytes
    writeFile database (before <> replicate (fromIntegral size) 255 <> drop (fromIntegral size) after)
    (code, out, err) <- backup graph copy
    code `shouldBe` 1
    says "database-damaged" err
    out `shouldSatisfy` ("with 40 files" `isInfixOf`)
    doesDirectoryExist copy `shouldReturn` True
  it "reports changes of the log that can't be read, and keeps the copy" $ inScratch \dir -> do
    let graph = dir </> "g"
        afterwards statement name = do
          bracket (openDatabase graph) closeDatabase (`executeScript` statement)
          backup graph (dir </> name)
    graphWith 3 graph
    removeFile (pathOf graph 1)
    -- what waits for an update of the program is no damage
    (_, _, waiting) <- afterwards "UPDATE change SET state = 2 WHERE n = 2" "waiting"
    saysNothingOf "database-damaged" waiting
    for_
      [ ("UPDATE change SET length = length + 1 WHERE n = 2", "length", "1 change of its log"),
        -- it still has the form of a change, but isn't the one that was stored
        ("UPDATE change SET bytes = CAST(replace(CAST(bytes AS TEXT), 'ge test', 'ge tesT') AS BLOB) WHERE n = 3", "bytes", "2 changes of its log"),
        ("UPDATE change SET state = 3, length = length - 1, bytes = zeroblob(length - 1) WHERE n = 2", "zeros", "2 changes of its log"),
        -- the state may be what is damaged
        ("UPDATE change SET state = 4 WHERE n = 2", "kept-as-invalid", "2 changes of its log")
      ]
      \(statement, name, expected) -> do
        (code, _, err) <- afterwards statement name
        code `shouldBe` 1
        says "database-damaged" err
        err `shouldSatisfy` (expected `isInfixOf`)
        doesDirectoryExist (dir </> name) `shouldReturn` True
  it "copies one graph if a link to it is changed meanwhile" $ inScratch \dir -> do
    let link' = dir </> "link"
        leadTo graph = do
          createDirectoryLink graph (dir </> "next")
          renameFile (dir </> "next") link'
    graphWith 40 (dir </> "one")
    runProcess_ (proc "cp" ["-R", dir </> "one", dir </> "two"])
    -- which would be missing among the files of the first
    opened (dir </> "two") (`addData` 41)
    leadTo "one"
    -- Changed all the time, so that no moment of the backup has to be caught. A
    -- ge that followed the link again could still find the same graph by chance
    withAsync (forever (leadTo "two" >> leadTo "one")) \_ ->
      for_ ["copy1", "copy2", "copy3"] \name -> do
        let copy = dir </> name
        (code, _, err) <- backup link' copy
        (code, err) `shouldBe` (0, "")
        for_ [1 .. 40] \i -> doesFileExist (pathOf copy i) `shouldReturn` True
  it "says what it needs if SQLite can't make its files" $ inScratch \dir -> do
    let graph = dir </> "g"
    graphWith 1 graph
    flip finally (setFileMode graph 0o755) do
      setFileMode graph 0o555
      (code, _, err) <- backup graph (dir </> "copy")
      code `shouldBe` 1
      says "graph-not-readable" err
      for_ ["directory", "writable", "free space"] \part ->
        err `shouldSatisfy` (part `isInfixOf`)
  it "refuses what is no SQLite graph, and places that can't be used" $ againIfKilled $ inScratch \dir -> do
    let graph = dir </> "g"
        refused code source target = do
          (exit, out, err) <- backup source target
          (exit, out) `shouldBe` (1, "")
          says code err
        new = dir </> "new"
    graphWith 1 graph
    createDirectory (dir </> "empty")
    writeFile (dir </> "file") ("x" :: ByteString)
    createFileLink "nowhere" (dir </> "broken")
    _ <- geWith [] "--new" [dir </> "files.g", "-e", "nid"]
    createDirectory (dir </> "unfinished")
    writeFile (dir </> "unfinished" </> "graph.sqlite3") ("" :: ByteString)
    createDirectory (dir </> "other")
    writeFile (dir </> "other" </> "graph.sqlite3") (replicate 5000 120 :: ByteString)
    createDirectoryLink "g" (dir </> "link")
    there <- listDirectory dir
    for_ ["empty", "file", "broken", "g"] \name -> refused "target-exists" graph (dir </> name)
    refused "no-parent-directory" graph (dir </> "missing" </> "new")
    refused "target-inside-source" graph (graph </> "new")
    refused "target-inside-source" graph (dir </> "link" </> "new")
    for_ ["missing", "empty", "file", "unfinished"] \name ->
      refused "no-graph-directory" (dir </> name) new
    refused "backup-on-node-files" (dir </> "files.g") new
    (code, _, err) <- backup (dir </> "other") new
    (code, "is not a database" `isInfixOf` err) `shouldBe` (1, True)
    for_ [("prototype-database", 1), ("newer-database", 99 :: Int)] \(refusal, version) -> do
      bracket (openDatabase graph) closeDatabase \conn ->
        executeScript conn ("PRAGMA user_version = " <> tshow version)
      refused refusal graph new
    listDirectory dir >>= (`shouldMatchList` there)
    (reserved, _, why) <- geWith [] "-e" ["nid", "backup"]
    reserved `shouldBe` 1
    says "graph-named-backup" (decodeUtf8 why)
  it "leaves nothing when it is interrupted, and names what a killed one left" $ inScratch \dir -> do
    let graph = dir </> "g"
        copy = dir </> "copy"
        -- all zeros, so that it takes no space, and long to read
        slow = blobPath graph (replicate 32 0)
        hidden = filter (".copy.backing-up" `isPrefixOf`) <$> listDirectory dir
        until' :: IO Bool -> IO ()
        until' condition = unlessM condition (threadDelay 5000 >> until' condition)
        copyingSlow =
          hidden >>= \case
            [name] -> doesFileExist (blobPath (dir </> name </> "graph") (replicate 32 0))
            _ -> pure False
        stoppedBy signal = do
          environment <- geEnvironment dir <$> getEnvironment
          let config = proc "ge" ["backup", graph, copy] & setEnv environment & setStdin nullStream
          withProcessTerm (config & setStdout nullStream & setStderr nullStream) \p -> do
            timeout 30000000 (until' copyingSlow) `shouldReturn` Just ()
            getPid p >>= traverse_ (Signals.signalProcess signal)
            timeout 30000000 (waitExitCode p)
              `shouldReturn` Just (ExitFailure (negate (fromIntegral signal)))
    graphWith 3 graph
    createDirectoryIfMissing True (graph </> "blobs" </> "00")
    bracket (openFd slow WriteOnly defaultFileFlags {creat = Just 0o644}) closeFd (`setFdSize` 60000000000)
    for_ [Signals.sigTERM, Signals.sigHUP, Signals.sigINT] \signal -> do
      stoppedBy signal
      listDirectory dir `shouldReturn` ["g"]
    stoppedBy Signals.sigKILL
    [left'] <- hidden
    doesPathExist copy `shouldReturn` False
    removeFile slow
    -- whatever the next one is called
    for_ [copy, dir </> "other"] \new -> do
      (code, _, err) <- backup graph new
      code `shouldBe` 0
      says "unfinished-backup" err
      err `shouldSatisfy` (pack left' `isInfixOf`)
      isWhole new
    doesDirectoryExist (dir </> left') `shouldReturn` True

module DAL.Log.StoreSpec where

import Control.Concurrent (forkIO, myThreadId, threadDelay, yield)
import Control.Exception qualified as E
import DAL.Log.Blobs
import DAL.Log.Database
import DAL.Log.Items (itemCap)
import DAL.Log.Operation hiding (changeId)
import DAL.Log.ReplaySpec (applyStored, encoded, logGivesTables, operationBy, storeReceived)
import DAL.Log.Store
import DAL.Log.Versions
import DAL.SQLite.ChangeNotification (changeNotificationName, listeningForChanges)
import DAL.SQLite.Database
  ( Connection (..),
    Hlc (..),
    SQLData (..),
    SQLError,
    closeDatabase,
    connectionSettings,
    databaseFileName,
    execute,
    executeScript,
    openConnection,
    openDatabase,
    openDatabaseReadOnly,
    ownDevice,
    query,
  )
import Data.ByteString.Lazy qualified as L
import Data.Text qualified as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import Database.SQLite3 qualified as Direct
import Graph.Versions (DataContent (..))
import Models.Edge
import Models.NID
import MyPrelude
import System.Directory
  ( copyFile,
    createDirectory,
    doesDirectoryExist,
    doesFileExist,
    renameDirectory,
  )
import System.Flock
import System.Posix.Files (setFileMode)
import System.Posix.IO
  ( OpenFileFlags (cloexec, creat),
    OpenMode (ReadWrite),
    defaultFileFlags,
    openFd,
  )
import Utils.Testing hiding (edge)

spec_logStore :: Spec
spec_logStore = do
  it "has the schema of the specification" do
    chapter <- decodeUtf8 <$> readFile "../docs/storage-sync/local-database.md"
    let specified = T.takeWhile (/= '`') . T.drop 7 . snd $ T.breakOn "```sql\n" chapter
        wordsOf = concatMap (T.words . fst . T.breakOn "--") . T.lines
    wordsOf specified `shouldBe` wordsOf schema

  -- (GraphKit has the same test. With another name in one of them, neither
  -- program would hear of the other's changes.)
  it "posts the notification of the specification" do
    chapter <-
      decodeUtf8 <$> readFile "../docs/storage-sync/processes-on-one-device.md"
    let (_, rest) = T.breakOnEnd "**Notifications.** The Darwin notification `" chapter
    T.takeWhile (/= '`') rest `shouldBe` pack changeNotificationName

  it "writes a change as one operation" $ inGraph \g -> do
    withChange g False \c -> do
      insertEdge c (Edge n1 n2 n3)
      setData c n1 (inlineContent "hi")
    (added, op) <- operationOf g 1
    op.actions
      `shouldBe` [ AddNode n1 Nothing Nothing,
                   AddNode n3 Nothing Nothing,
                   AddEdge (Edge n1 n2 n3),
                   SetData n1 (inlineContent "hi") []
                 ]
    ownDevice g.database `shouldReturn` op.device
    op.previous `shouldBe` Nothing
    reading g allNodes `shouldReturn` setFromList [nilNID, n1, n2, n3]
    withChange g False \c -> removeEdge c (Edge n1 n2 n3)
    -- the label was there only as a label
    reading g allNodes `shouldReturn` setFromList [nilNID, n1, n3]
    (removed, removal) <- operationOf g 2
    removal.actions `shouldBe` [RemoveEdge (Edge n1 n2 n3) [TagOf added 2]]
    removal.previous `shouldBe` Just added
    removal.hlc `shouldSatisfy` (> op.hlc)
    rows g "SELECT n, id, state, not_sent, previous, device, hlc_wall, hlc_counter FROM change"
      `shouldReturn` [ [SQLInteger n, SQLBlob name, SQLInteger 3, SQLInteger 1, previous, SQLBlob o.device, SQLInteger wall, SQLInteger counter]
                     | (n, name, previous, o) <- [(1, added, SQLNull, op), (2, removed, SQLInteger 1, removal)],
                       let Hlc wall counter = o.hlc
                     ]
    -- The next change comes after this one even if the system's clock is set back.
    let Hlc lastWall lastCounter = removal.hlc
    rows g "SELECT value FROM meta WHERE key IN ('hlc_wall', 'hlc_counter') ORDER BY key DESC"
      `shouldReturn` [[SQLInteger lastWall], [SQLInteger lastCounter]]

  it "reads the time only when it holds the write lock" $ inGraph \g -> do
    done <- newEmptyMVar
    released <-
      withLogGraph "ge test" (pure ()) g.directory \other -> writing other do
        void . forkIO $
          E.try (withChange g False \c -> addNode c n1 Nothing) >>= putMVar done
        threadDelay 300000
        getPOSIXTime
    takeMVar done >>= either (throwIO @IO @SomeException) pure
    (_, op) <- operationOf g 1
    let Hlc wall _ = op.hlc
    wall `shouldSatisfy` (>= floor (released * 1000))

  -- (the sync service can do both while this program has the graph open, and what
  -- is written under the old id may never reach the bucket)
  it "writes as the device that the graph has now, after another program's change" $
    inGraph \g -> do
      withChange g False \c -> addNode c n1 Nothing
      withLogGraph "ge test" (pure ()) g.directory \other -> do
        withChange other False \c -> addNode c n2 Nothing
        -- as a rejoin does
        execute
          other.database
          "UPDATE meta SET value = ? WHERE key = 'device_id'"
          [SQLBlob (replicate 16 7)]
      (before, _) <- operationOf g 2
      withChange g False \c -> addNode c n3 Nothing
      (_, op) <- operationOf g 3
      (op.device, op.previous) `shouldBe` (replicate 16 7, Just before)

  it "names what the same change created by its index, and leaves no tombstone" $
    inGraph \g -> do
      withChange g False \c -> do
        insertEdge c (Edge nilNID n2 n3)
        setData c n1 (inlineContent "1")
        setData c n1 (inlineContent "2")
        removeEdge c (Edge nilNID n2 n3)
      (_, op) <- operationOf g 1
      op.actions
        `shouldBe` [ AddNode n3 Nothing Nothing,
                     AddEdge (Edge nilNID n2 n3),
                     AddNode n1 Nothing Nothing,
                     SetData n1 (inlineContent "1") [],
                     SetData n1 (inlineContent "2") [OwnTag 3],
                     RemoveEdge (Edge nilNID n2 n3) [OwnTag 1]
                   ]
      reading g allEdges `shouldReturn` mempty
      rows g "SELECT * FROM tombstone" `shouldReturn` []

  it "writes nothing when nothing changes, or when the change fails" $ inGraph \g -> do
    withChange g False \c -> insertEdge c (Edge n1 n2 n3)
    withChange g False \c -> do
      ensureEdge c (Edge n1 n2 n3)
      ensureNode c n2
      removeEdge c (Edge n3 n2 n1)
      setData c n1 Deleted
      void $ deleteNode c (smallNID 9)
    withChange g False (\c -> deleteNode c n1 >> void (fail "no"))
      `shouldThrow` \(_ :: IOException) -> True
    rows g "SELECT n FROM change" `shouldReturn` [[SQLInteger 1]]
    reading g allEdges `shouldReturn` setFromList [Edge n1 n2 n3]
    -- an add that the user asks for is written again, but not its nodes
    withChange g False \c -> do
      insertEdge c (Edge n1 n2 n3)
      setData c n1 (inlineContent "hi")
    rows g "SELECT count(*) FROM edge" `shouldReturn` [[SQLInteger 2]]
    (_, op) <- operationOf g 2
    op.actions
      `shouldBe` [AddEdge (Edge n1 n2 n3), SetData n1 (inlineContent "hi") []]

  it "removes an edge with every tag that it has" $ inGraph \g -> do
    let edge = Edge n1 n2 n3
        other = Edge n3 n2 n1
    withChange g False \c -> insertEdge c edge
    withChange g False \c -> traverse_ (insertEdge c) [other, edge]
    tags <- fmap concat . for [1, 2] $ \n -> do
      (name, op) <- operationOf g n
      pure [TagOf name i | (i, AddEdge e) <- zip [0 ..] op.actions, e == edge]
    length tags `shouldBe` 2
    withChange g False (`removeEdge` edge)
    (_, op) <- operationOf g 3
    [(e, sort removed) | RemoveEdge e removed <- op.actions] `shouldBe` [(edge, sort tags)]
    length op.actions `shouldBe` 1
    reading g allEdges `shouldReturn` setFromList [other]

  it "doesn't take a damaged edge as proof that a node is there" $ inGraph \g -> do
    withChange g False \c -> insertEdge c (Edge n1 n2 n3)
    let edgeIs s l = execute g.database "UPDATE edge SET s = ?, l = ?" [s, l]
        elsewhere = smallNID 9
    edgeIs (nidValue elsewhere) (nidValue n2)
    reading g (`nodeExists` elsewhere) `shouldReturn` True
    edgeIs (nidValue elsewhere) (SQLText "bad")
    reading g (`nodeExists` elsewhere)
      `shouldThrow` \(e :: SomeException) -> "(invalid-database)" `isInfixOf` show e
    -- what is known of these otherwise needs no edge
    reading g (`nodeExists` n1) `shouldReturn` True
    reading g (`nodeExists` n2) `shouldReturn` False
    edgeIs (nidValue n1) (nidValue n2)

  it "deletes a node with every edge that it is part of" $ inGraph \g -> do
    let kept = Edge n3 n2 (smallNID 4)
    withChange g False \c ->
      traverse_
        (insertEdge c)
        [Edge n1 n2 n3, Edge n3 n1 (smallNID 4), Edge n3 n2 n1, kept]
    void $ withChange g False (`deleteNode` n1)
    reading g allEdges `shouldReturn` setFromList [kept]
    reading g (`nodeExists` n1) `shouldReturn` False
    reading g (`dataVersions` n1) `shouldReturn` []

  it "deletes a node's data with it, if it has any" $ inGraph \g -> do
    withChange g False \c -> setData c n1 (inlineContent "1")
    void $ withChange g False (`deleteNode` n1)
    map (.content) <$> reading g (`dataVersions` n1) `shouldReturn` [Deleted]
    reading g (`nodeData` n1) `shouldReturn` NoData
    -- a version that deletes it is enough
    withChange g False \c -> addNode c n1 Nothing
    void $ withChange g False (`deleteNode` n1)
    (_, op) <- operationOf g 4
    [() | SetData {} <- op.actions] `shouldBe` []

  it "keeps every change under its number, whatever is deleted or fails" $ inGraph \g -> do
    let changes = rows g "SELECT n, id, state, length, bytes FROM change ORDER BY n"
        step action = do
          before <- changes
          () <- action
          after <- changes
          take (length before) after `shouldBe` before
        edit = step . withChange g False
    edit \c -> insertEdge c (Edge n1 n2 n3) >> setData c n1 (inlineContent "1")
    -- the last row is one that a removal of another device only named
    step $ execute g.database "INSERT INTO change (id, state, not_sent) VALUES (?, 0, 0)" [SQLBlob (replicate 16 9)]
    edit \c -> setData c n1 (inlineContent "2")
    -- nothing is left of what the first ones added
    edit \c -> traverse_ (deleteNode c) [n1, n3]
    step $
      withChange g False (\c -> addNode c n2 Nothing >> void (fail "no"))
        `shouldThrow` \(_ :: IOException) -> True
    edit \c -> addNode c n2 Nothing
    rows g "SELECT n FROM change ORDER BY n" `shouldReturn` map (pure . SQLInteger) [1 .. 5]

  it "writes no change that a reader would refuse" $ inGraph \g -> do
    withChange g False \c -> addNode c n1 Nothing
    let state = for ["change", "node", "data", "node_time", "meta"] \table -> rows g ("SELECT * FROM " <> table)
    before <- state
    withChange g False (\c -> addNode c n2 Nothing >> act c (SetData n1 (Content "no hash" 7 Nothing) []))
      `shouldThrow` \(e :: SomeException) -> "(wrote-invalid-change: " `isInfixOf` show e
    state `shouldReturn` before

  it "has versions that saw nothing of each other in conflict" $ inGraph \g -> do
    withChange g False \c -> setData c n1 (inlineContent "1")
    seen <- map (.tag) <$> reading g (`dataVersions` n1)
    withChange g False \c -> setData c n1 (inlineContent "2")
    withChange g False \c -> setDataReplacing c n1 seen (inlineContent "3")
    reading g (`nodeData` n1) >>= \case
      Conflict versions ->
        map (.content) versions `shouldBe` map inlineContent ["2", "3"]
      other -> expectationFailure (show other)
    -- choosing a version that is there writes one that replaces both
    withChange g False \c -> setData c n1 (inlineContent "3")
    length <$> reading g (`dataVersions` n1) `shouldReturn` 1
    -- the same content twice is one value
    withChange g False \c ->
      act c (SetData n1 (Content (contentHash "3") 1 Nothing) [])
    reading g (`nodeData` n1) `shouldReturn` HasData (inlineContent "3")

  it "knows when nodes were created and changed" $ inGraph \g -> do
    withChange g True \c -> do
      addNode c n1 (Just (Hlc 1000 0))
      addNode c n2 Nothing
      -- later than the import, so it counts as the import's time
      addNode c n3 (Just (Hlc maxBound 0))
    (_, op) <- operationOf g 1
    op.isImport `shouldBe` True
    reading g (`nodeTimes` n1)
      `shouldReturn` Just (NodeTimes (Just (Hlc 1000 0)) (Just (Hlc 1000 0)))
    reading g (`nodeTimes` n2) `shouldReturn` Just (NodeTimes Nothing Nothing)
    reading g (`nodeTimes` n3)
      `shouldReturn` Just (NodeTimes (Just op.hlc) (Just op.hlc))
    withChange g False \c -> insertEdge c (Edge n1 n2 n3)
    (_, edit) <- operationOf g 2
    reading g (`nodeTimes` n1)
      `shouldReturn` Just (NodeTimes (Just (Hlc 1000 0)) (Just edit.hlc))
    -- a label isn't touched
    reading g (`nodeTimes` n2) `shouldReturn` Just (NodeTimes Nothing Nothing)
    -- the times outlive the node
    void $ withChange g False (`deleteNode` n3)
    (_, deletion) <- operationOf g 3
    reading g (`nodeExists` n3) `shouldReturn` False
    reading g (`nodeTimes` n3)
      `shouldReturn` Just (NodeTimes (Just op.hlc) (Just deletion.hlc))

  it "keeps a large change in rows, which hold the operation's bytes" $ inGraph \g -> do
    let actions c = do
          addNode c n1 (Just (Hlc 1 0))
          for_ [n1, n2, n3] \n -> setData c n (inlineContent (replicate 400 7))
    withChange g {rowSize = 500} True actions
    rows g "SELECT bytes FROM change" `shouldReturn` [[SQLNull]]
    rows g "SELECT count(*) > 3, max(length(bytes)) <= 500 FROM change_part"
      `shouldReturn` [[SQLInteger 1, SQLInteger 1]]
    (_, op) <- operationOf g 1
    length op.actions `shouldBe` 6
    (withChange g False \c -> setData c n1 (inlineContent (replicate itemCap 0)))
      `shouldThrow` \(e :: SomeException) -> "action-too-large" `isInfixOf` show e

  it "refuses a change over 512 MiB, and writes nothing of it" $ inGraph \g -> do
    g.changeLimit `shouldBe` 512 * 1024 * 1024
    let fill first' c = for_ [first', first' + 1] \i ->
          setData c (smallNID i) (inlineContent (replicate 400 7))
        written = for ["change", "change_part", "node", "data"] \table ->
          rows g ("SELECT count(*) FROM " <> table)
        sizes = rows g "SELECT length FROM change WHERE n > 1"
    withChange g False \c -> addNode c n1 Nothing
    withChange g False (fill 2)
    size <-
      sizes >>= \case
        [[SQLInteger size]] -> pure size
        other -> fail (show other)
    before <- written
    -- another such change has as many bytes. The refusal comes with the action that
    -- is too much, or at the end for what a change has besides its actions.
    for_ [(500, False), (size - 1, True)] \(changeLimit, isFilled) -> do
      filled <- newIORef False
      withChange g {changeLimit, rowSize = 500} False (\c -> fill 4 c >> writeIORef filled True)
        `shouldThrow` \(e :: SomeException) -> "(change-too-large)" `isInfixOf` show e
      readIORef filled `shouldReturn` isFilled
      written `shouldReturn` before
    withChange g {changeLimit = size} False (fill 4)
    sizes `shouldReturn` [[SQLInteger size], [SQLInteger size]]

  it "announces a large change of its own until it has committed" $ inGraph \g -> do
    let file = longWriteLockFile g.directory
        isAnnounced =
          bracket (openFd file ReadWrite defaultFileFlags {cloexec = True}) closeLocked \fd ->
            not <$> tryLock Shared fd
        writes size = do
          seen <- newIORef []
          let committing commit = do
                commit
                isThere <- doesFileExist file
                announced <- if isThere then isAnnounced else pure False
                modifyIORef' seen (announced :)
          withTransaction g {rowSize = 500} Writing committing \c ->
            setData c n1 (inlineContent (replicate size 7))
          readIORef seen
    file `shouldBe` g.directory </> "long-write.lock"
    writes 100 `shouldReturn` [False]
    writes 600 `shouldReturn` [True]
    isAnnounced `shouldReturn` False
    writes 200 `shouldReturn` [False]

  it "waits for a large change of another program, and for no other" $ inGraph \g -> do
    let file = g.directory </> databaseFileName
    waits <- newEmptyMVar
    bracket (openConnection file) closeDatabase \holder -> do
      executeScript holder "BEGIN IMMEDIATE"
      told <- newIORef (0 :: Int)
      tries <- newIORef (0 :: Int)
      delays <- newIORef ([] :: [Int])
      let quick =
            g
              { onLongWait = putMVar waits (),
                onWait = modifyIORef' told (+ 1),
                betweenTries = \delay -> do
                  modifyIORef' tries (+ 1)
                  modifyIORef' delays (ordNub . (delay :))
                  yield
              }
          write = withChange quick False \c -> addNode c n1 Nothing
      write `shouldThrow` \(e :: Direct.SQLError) -> e.sqlError == Direct.ErrorBusy
      -- about 30 seconds: so many waits, each of 10 ms
      readIORef tries `shouldReturn` 2999
      readIORef delays `shouldReturn` [10000]
      readIORef told `shouldReturn` 1
      let lockFile = openFd (longWriteLockFile g.directory) ReadWrite defaultFileFlags {creat = Just 0o644, cloexec = True}
      bracket lockFile closeLocked \fd -> do
        tryLock Exclusive fd `shouldReturn` True
        withAsync write \writer -> do
          takeMVar waits
          let untilTried n = unlessM ((>= n) <$> readIORef tries) (yield >> untilTried n)
          timeout 60000000 (untilTried 10000) `shouldReturn` Just ()
          poll writer >>= (`shouldSatisfy` isNothing)
          executeScript holder "ROLLBACK"
          -- (it waits for the database, not for the lock)
          wait writer
      readIORef told `shouldReturn` 1
    reading g (`nodeExists` n1) `shouldReturn` True

  it "says that it waits, so that the engine lets it write first" $ inGraph \g -> do
    let file = waitingEditLockFile g.directory
        write h = withChange h False \c -> addNode c n1 Nothing
        someoneWaits = bracket (openFd file ReadWrite defaultFileFlags {cloexec = True}) closeLocked \fd ->
          not <$> tryLock Exclusive fd
    file `shouldBe` g.directory </> "waiting-edit.lock"
    withChange g False \c -> addNode c n2 Nothing
    doesFileExist file `shouldReturn` False
    bracket (openConnection (g.directory </> databaseFileName)) closeDatabase \holder -> do
      executeScript holder "BEGIN IMMEDIATE"
      write g {betweenTries = \_ -> pure ()}
        `shouldThrow` \(e :: Direct.SQLError) -> e.sqlError == Direct.ErrorBusy
      someoneWaits `shouldReturn` False
      -- an interrupt ends the wait at once
      waiting <- newEmptyMVar
      withAsync (write g {betweenTries = \_ -> putMVar waiting () >> forever (threadDelay 1000000)}) \writer -> do
        takeMVar waiting
        someoneWaits `shouldReturn` True
        timeout 10000000 (cancel writer) `shouldReturn` Just ()
      someoneWaits `shouldReturn` False
      withAsync (write g) \writer -> do
        let untilWaiting = unlessM someoneWaits (yield >> untilWaiting)
        timeout 10000000 untilWaiting `shouldReturn` Just ()
        executeScript holder "ROLLBACK"
        wait writer
      someoneWaits `shouldReturn` False
    reading g (`nodeExists` n1) `shouldReturn` True

  for_ [True, False] \isLocked ->
    it ("writes though it can't say that it waits: " <> if isLocked then "locked" else "read-only") $
      inGraph \g -> do
        let open = openFd (waitingEditLockFile g.directory) ReadWrite defaultFileFlags {creat = Just 0o644, cloexec = True}
            unannounced action
              | isLocked = bracket open closeLocked \fd -> do
                  tryLock Exclusive fd `shouldReturn` True
                  action
              | otherwise =
                  bracket_ (setFileMode g.directory 0o500) (setFileMode g.directory 0o700) action
        bracket (openConnection (g.directory </> databaseFileName)) closeDatabase \holder -> do
          executeScript holder "BEGIN IMMEDIATE"
          isFree <- newIORef False
          let free = unlessM (readIORef isFree) do
                executeScript holder "ROLLBACK"
                writeIORef isFree True
          let write = withChange g {betweenTries = const free} False \c -> addNode c n1 Nothing
          unannounced (timeout 10000000 write) `shouldReturn` Just ()
          readIORef isFree `shouldReturn` True
        reading g (`nodeExists` n1) `shouldReturn` True

  it "makes a transaction inside another one a part of it" $ inGraph \g -> do
    withChange g False \c -> do
      addNode c n1 Nothing
      withChange g False (\inner -> addNode inner n2 Nothing >> void (fail "no"))
        `catch` \(_ :: IOException) -> pure ()
      withChange g False \inner -> setData inner n3 (inlineContent "3")
    (_, op) <- operationOf g 1
    op.actions
      `shouldBe` [ AddNode n1 Nothing Nothing,
                   AddNode n3 Nothing Nothing,
                   SetData n3 (inlineContent "3") []
                 ]
    rows g "SELECT count(*) FROM change" `shouldReturn` [[SQLInteger 1]]

  -- SQLite ends the whole transaction by itself there, in any statement
  let ways = ["stops", "goes on", "goes on in inner ones", "fails in another way"]
  for_ ((,) <$> [500, itemCap] <*> ways) \(size, way) ->
    it ("writes all of a change or nothing on a full disk: " <> show size <> ", " <> way) $
      inGraph \g' -> do
        let g = g' {rowSize = size}
            contents =
              traverse (rows g . ("SELECT * FROM " <>)) ["change", "edge", "node", "change_part"]
            goingOn step = void (E.try @SomeException step)
            write = withChange g False \c -> for_ [10 .. 149] \n -> do
              let edge = Edge (smallNID n) n2 n3
              case way of
                "stops" -> insertEdge c edge
                "goes on" -> goingOn (insertEdge c edge)
                "goes on in inner ones" -> goingOn (withChange g False (`insertEdge` edge))
                _ -> insertEdge c edge `E.catch` \(_ :: SomeException) -> fail "another error"
            withRoomFor pages failures = do
              before <- contents
              _ <- rows g ("PRAGMA max_page_count = " <> tshow (pages + failures))
              try write >>= \case
                Right () -> pure failures
                Left (e :: SQLError) -> do
                  Direct.sqlError e `shouldBe` Direct.ErrorFull
                  contents `shouldReturn` before
                  withRoomFor pages (failures + 1)
        withChange g False \c -> insertEdge c (Edge n1 n2 n3)
        pages <-
          rows g "PRAGMA page_count" >>= \case
            [[SQLInteger n]] -> pure n
            other -> fail (show other)
        failures <- withRoomFor pages 0
        failures `shouldSatisfy` (> 5)
        withChange g False \c -> addNode c n1 Nothing

  it "writes nothing if it can't undo an inner transaction" $ inGraph \g -> do
    -- (without the savepoint, as if there were no memory to undo it)
    let inner c = addNode c n1 Nothing >> executeScript (connection c) "RELEASE scope" >> fail "no"
    withChange g False (\c -> tryAny (withChange g False inner) >> addNode c n2 Nothing)
      `shouldThrow` \(_ :: SQLError) -> True
    withChange g False (\_ -> void . tryAny $ withChange g False inner)
      `shouldThrow` \(_ :: SQLError) -> True
    reading g allNodes `shouldReturn` setFromList [nilNID]
    withChange g False \c -> addNode c n2 Nothing
    reading g allNodes `shouldReturn` setFromList [nilNID, n2]

  it "writes nothing after an interrupt that hid the end of the transaction" $ inGraph \g -> do
    let ending c = executeScript (connection c) "ROLLBACK" >> E.throwIO E.UserInterrupt
    withChange g False (\_ -> withChange g False ending) `shouldThrow` (== E.UserInterrupt)
    withChange g False (\c -> withChange g False ending `onException` addNode c n1 Nothing)
      `shouldThrow` \(_ :: SomeException) -> True
    reading g allNodes `shouldReturn` setFromList [nilNID]

  it "begins the change again after an inner transaction that began it failed" $
    inGraph \g -> do
      let failing outer =
            withChange g False (\inner -> addNode inner n2 Nothing >> void (fail "no"))
              `catch` \(_ :: IOException) -> addNode outer n1 Nothing
      withChange g False failing
      (_, op) <- operationOf g 1
      op.actions `shouldBe` [AddNode n1 Nothing Nothing]
      reading g allNodes `shouldReturn` setFromList [nilNID, n1]

  it "undoes the rows of a large change that an inner transaction wrote" $
    inGraph \g' -> do
      let g = g' {rowSize = 500}
          large c n = setData c n (inlineContent (replicate 400 7))
      withChange g False \c -> do
        large c n1
        withChange g False (\inner -> traverse_ (large inner) [n2, n3] >> void (fail "no"))
          `catch` \(_ :: IOException) -> pure ()
        large c n2
      (_, op) <- operationOf g 1
      [n | SetData n _ _ <- op.actions] `shouldBe` [n1, n2]

  it "changes nothing in a transaction that only reads" $ inGraph \g ->
    withTransaction g Reading id (\c -> addNode c n1 Nothing)
      `shouldThrow` \(e :: SomeException) ->
        "change-in-reading-transaction" `isInfixOf` show e

  it "says what a dry run would change, and changes nothing" $ inGraph \g' -> do
    described <- newIORef []
    let say' _ action = modifyIORef' described (action :) $> "would change a test"
        g = g' {dryRun = Just say'}
        big = replicate 2000 7
    withChange g False \c -> do
      setBytes c n1 big
      nodeBytes c n1 `shouldReturn` Just big
    length <$> readIORef described `shouldReturn` 2
    rows g "SELECT * FROM change" `shouldReturn` []
    reading g (`nodeExists` n1) `shouldReturn` False
    readBlob g.directory (contentHash big) `shouldReturn` Nothing

  it "has the blobs stored before the change that refers to them" $ inGraph \g -> do
    let big = replicate 2000 7
        write = withChange g False \c -> setBytes c n1 big
    try write >>= \case
      Left (BlobsNotStored blobs) -> do
        rows g "SELECT * FROM change" `shouldReturn` []
        storeBlobsFor g (toList blobs)
      Right () -> expectationFailure "it was written"
    -- which the transaction then doesn't read, however large it is
    let path = blobPath g.directory (contentHash big)
    bracket_ (setFileMode path 0) (setFileMode path 0o644) write
    withTransaction g Reading id (`nodeBytes` n1) `shouldReturn` Just big

  it "stores blobs in batches limited by their number and size" do
    let mebibytes n = replicate (n * 1024 * 1024) 7
        sizes = map (map length) . blobBatches length
        contents = [mebibytes 30, mebibytes 34, "a", mebibytes 65, "b", "c"] :: [ByteString]
    concat (blobBatches length contents) `shouldBe` contents
    sizes contents `shouldBe` map (map length) [take 2 contents, ["a"], [mebibytes 65], ["b", "c"]]
    map length (blobBatches length (replicate 600 ("x" :: ByteString))) `shouldBe` [256, 256, 88]
    blobBatches length ([] :: [ByteString]) `shouldBe` []

  it "gives the changes of two copies different ids" $ inGraph \g -> do
    withChange g False \c -> addNode c n1 Nothing
    (shared, _) <- operationOf g 1
    executeScript g.database "PRAGMA wal_checkpoint(TRUNCATE)"
    let dir = g.directory </> "copy"
        edit graph = withChange graph False \c -> addNode c n2 Nothing
    createDirectory dir
    copyFile (g.directory </> databaseFileName) (dir </> databaseFileName)
    withLogGraph "ge test" (pure ()) dir \copy -> do
      traverse_ edit [g, copy]
      (name, op) <- operationOf g 2
      (name', op') <- operationOf copy 2
      name `shouldNotBe` name'
      op.random `shouldNotBe` op'.random
      (op.device, op.previous) `shouldBe` (op'.device, Just shared)
      op'.previous `shouldBe` Just shared

  it "uses a graph that has changes in every state" $ inGraph \g -> do
    withChange g False \c -> setData c n1 (inlineContent "own")
    let later = operationBy (replicate 16 7) (Hlc maxBound 0) [AddNode n2 Nothing Nothing, SetData n1 (inlineContent "later") []]
        -- of format version 2, and with a device that is one byte short
        newer = "\xa3\x00\x02\x05\x80\x07\x48\&12345678"
        invalid = snd (encoded (operationBy (replicate 15 7) (Hlc maxBound 0) []))
        named = replicate 16 9 :: ByteString
        store state name bytes =
          execute
            g.database
            "INSERT INTO change (id, state, not_sent, length, bytes) VALUES (?, ?, 0, ?, ?)"
            [SQLBlob name, SQLInteger state, SQLInteger (fromIntegral (length bytes)), SQLBlob bytes]
        idOf = fromMaybe "" . verdictId . checkOperation
    execute g.database "INSERT INTO change (id, state, not_sent) VALUES (?, 0, 0)" [SQLBlob named]
    (laterId, _) <- storeReceived g.database later
    store 2 (idOf newer) (toStrict newer)
    store 4 (idOf invalid) (toStrict invalid)
    reading g allNodes `shouldReturn` setFromList [nilNID, n1]
    reading g (`nodeData` n1) `shouldReturn` HasData (inlineContent "own")
    reading g (`storedOperation` 2) `shouldReturn` Nothing
    -- another device kills tags of the one that is only named and of the later
    -- one, which only a received change can
    (own, _) <- operationOf g 1
    let receiving wall content tags =
          fmap fst . storeReceived g.database $
            operationBy (replicate 16 8) (Hlc wall 0) [SetData n1 (inlineContent content) tags]
    new <- receiving 5 "new" [TagOf own 1, TagOf named 0, TagOf laterId 1]
    applyStored g.database 6
    rows g "SELECT * FROM tombstone"
      `shouldReturn` [[SQLInteger 2, SQLInteger 0], [SQLInteger 3, SQLInteger 1]]
    -- the later one adds only what wasn't killed
    applyStored g.database 3
    reading g allNodes `shouldReturn` setFromList [nilNID, n1, n2]
    reading g (`nodeData` n1) `shouldReturn` HasData (inlineContent "new")
    rows g "SELECT * FROM tombstone" `shouldReturn` [[SQLInteger 2, SQLInteger 0]]
    -- an invalid one never adds anything, so killing its tag leaves nothing
    void $ receiving 6 "newer" [TagOf new 0, TagOf (idOf invalid) 0]
    applyStored g.database 7
    rows g "SELECT * FROM tombstone" `shouldReturn` [[SQLInteger 2, SQLInteger 0]]
    -- a change of this device goes on from its own last one
    withChange g False \c -> setData c n1 (inlineContent "newest")
    (_, op) <- operationOf g 8
    op.previous `shouldBe` Just own
    reading g (`nodeData` n1) `shouldReturn` HasData (inlineContent "newest")

  it "orders versions by time, then by id, then by index" $ inGraph \g -> do
    let version wall contents =
          operationBy (replicate 16 7) (Hlc wall 0) [SetData n1 (inlineContent c) [] | c <- contents]
        sameTime = sortOn (fst . encoded) [version 5 ["a", "b"], version 5 ["c", "d"]]
        contentsOf op = [content | SetData _ content _ <- op.actions]
        early = version 4 ["e"]
    -- stored in another order than theirs
    for_ (reverse sameTime <> [early]) $
      storeReceived g.database >=> applyStored g.database . snd
    versions <- reading g (`dataVersions` n1)
    map (.content) versions
      `shouldBe` concatMap contentsOf (early : sameTime)
    ordNub (map (.device) versions) `shouldBe` [replicate 16 7]

  it "tells devices apart whose names look the same" $ inGraph \g -> do
    for_ [(1, "Caf\233"), (2, " Cafe\769\n"), (3, "Cafe"), (4, " ")] \(i, name) -> do
      let device = replicate 16 i
      execute
        g.database
        "INSERT INTO device (device, name, count, read_to) VALUES (?, ?, 0, 0)"
        [SQLBlob device, SQLText name]
      (_, n) <-
        storeReceived g.database $
          operationBy device (Hlc (fromIntegral i) 0) [SetData n1 (inlineContent (singleton i)) []]
      applyStored g.database n
    -- a retired device keeps its name, and its changes show it
    execute
      g.database
      "UPDATE device SET retired_ms = 1, retired_by = device WHERE device = ?"
      [SQLBlob (replicate 16 2)]
    contents <- withTransaction g Reading id (`dataContents` n1)
    map (.device) contents
      `shouldBe` ["Caf\233 (010101)", "Cafe\769 (020202)", "Cafe", "040404"]

  it "creates a graph once, when several programs do it at once" $
    for_ [1 .. 20 :: Int] \_ -> withSystemTempDirectory "log-store" \dir -> do
      results <- replicateConcurrently 8 (try (createLogGraph dir))
      [e | Left (e :: SomeException) <- results, not ("(graph-exists)" `isInfixOf` show e)]
        `shouldSatisfy` null
      length [() | Right () <- results] `shouldBe` 1
      withLogGraph "ge test" (pure ()) dir \g -> withChange g False \c -> addNode c n1 Nothing

  it "goes on with a creation that was interrupted" $
    for_ ["", "PRAGMA journal_mode = WAL", "PRAGMA journal_mode = WAL; BEGIN IMMEDIATE; CREATE TABLE meta (key)"] \before ->
      withSystemTempDirectory "log-store" \dir -> do
        bracket (openConnection (dir </> databaseFileName)) closeDatabase (`executeScript` before)
        openLogGraph "ge test" (pure ()) dir
          `shouldThrow` \(e :: SomeException) -> "no-graph-directory" `isInfixOf` show e
        besidesUnfinishedGraph dir `shouldReturn` Just []
        createLogGraph dir
        besidesUnfinishedGraph dir `shouldReturn` Nothing
        withLogGraph "ge test" (pure ()) dir \g -> do
          withChange g False \c -> addNode c n1 Nothing
          -- and never replaces it
          createLogGraph dir
            `shouldThrow` \(e :: SomeException) -> "graph-exists" `isInfixOf` show e
          reading g (`nodeExists` n1) `shouldReturn` True

  it "leaves the database first when creating a graph is cut short" $
    withSystemTempDirectory "log-store" \dir -> do
      writeFile (blobsDirectory dir) ""
      createLogGraph dir `shouldThrow` \(_ :: IOException) -> True
      doesFileExist (dir </> databaseFileName) `shouldReturn` True

  -- Else a loss of power could take a new graph with the edits in it. Here the
  -- first directory that is there can't be opened for a flush, while others can be
  -- made and found in it.
  it "flushes the names of the directories that it makes, and no others" $
    withSystemTempDirectory "log-store" \root -> do
      let parent = root </> "p"
          there = parent </> "there"
      traverse_ createDirectory [parent, there]
      bracket_ (setFileMode parent 0o300) (setFileMode parent 0o700) do
        for_ ["g", "a/b/g"] \name ->
          createLogGraph (parent </> name)
            `shouldThrow` \(e :: IOException) -> isPermissionError e
        createLogGraph there

  it "sets on every connection what makes commits durable" $
    withSystemTempDirectory "log-store" \dir -> do
      let names = ["busy_timeout", "synchronous", "fullfsync", "checkpoint_fullfsync", "journal_size_limit", "wal_autocheckpoint", "foreign_keys"]
          settings conn = concat <$> for names \name -> query conn ("PRAGMA " <> name) []
          durable = map (pure . SQLInteger) [5000, 2, 1, 1, 67108864, 1000, 0]
      createLogGraph dir
      -- those that create a graph, write a backup or look at a graph are made
      -- by this function too
      bracket (openDatabase dir) closeDatabase \conn -> do
        settings conn `shouldReturn` durable
        query conn "PRAGMA journal_mode" [] `shouldReturn` [[SQLText "wal"]]
      withLogGraph "ge test" (pure ()) dir \g -> do
        settings g.database `shouldReturn` durable
        withTransaction g Writing id \_ -> pure ()
        settings g.database `shouldReturn` durable
      -- the source of a backup is never written, so it only has to wait
      bracket (openDatabaseReadOnly dir) closeDatabase \conn -> do
        query conn "PRAGMA busy_timeout" [] `shouldReturn` [[SQLInteger 5000]]
        executeScript conn "CREATE TABLE t (a)"
          `shouldThrow` \(e :: Direct.SQLError) -> e.sqlError == Direct.ErrorReadOnly

  -- That statement can already recover what an interrupted program left. It
  -- fails here, and ends the script.
  it "sets both flushes before the first statement that reads the database" $
    withSystemTempDirectory "log-store" \dir -> do
      writeFile (dir </> "no database") (replicate 4096 1)
      bracket (openConnection (dir </> "no database")) closeDatabase \conn -> do
        executeScript conn connectionSettings
          `shouldThrow` \(e :: Direct.SQLError) -> e.sqlError == Direct.ErrorNotADatabase
        for_ ["fullfsync", "checkpoint_fullfsync"] \name ->
          query conn ("PRAGMA " <> name) [] `shouldReturn` [[SQLInteger 1]]

  it "keeps one prepared statement for a text, also if it failed or the tables changed" $
    bracket (openConnection ":memory:") closeDatabase \conn -> do
      let add = execute conn "INSERT INTO t VALUES (?)" . pure . SQLInteger
          inserted = query conn "SELECT * FROM t" []
          prepared = length <$> readIORef conn.statements
      execute conn "CREATE TABLE t (a INTEGER UNIQUE)" []
      traverse_ add [1, 2]
      add 2 `shouldThrow` \(e :: Direct.SQLError) -> e.sqlError == Direct.ErrorConstraint
      add 3
      inserted `shouldReturn` [[SQLInteger n] | n <- [1 .. 3]]
      prepared `shouldReturn` 3
      executeScript conn "ALTER TABLE t ADD COLUMN b"
      inserted `shouldReturn` [[SQLInteger n, SQLNull] | n <- [1 .. 3]]
      prepared `shouldReturn` 3

  it "writes nothing while another graph is at its path, where a file would go" $
    withSystemTempDirectory "log-store" \root -> do
      let dir = root </> "g"
          content = replicate 3000 7
          write g = do
            storeBlobsFor g [content]
            withChange g False \c -> do
              keepPendingBlob c (contentHash content) content
              setData c n1 (Content (contentHash content) 3000 Nothing)
          refused action =
            action `shouldThrow` \(e :: SomeException) -> "(graph-moved)" `isInfixOf` show e
      createLogGraph dir
      withLogGraph "ge test" (pure ()) dir \g -> do
        renameDirectory dir (root </> "away")
        refused $ withChange g False \c -> addNode c n1 Nothing
        createLogGraph dir
        refused $ write g
        refused $ writing g (pure ())
        rows g "SELECT n FROM change" `shouldReturn` []
        renameDirectory dir (root </> "other")
        renameDirectory (root </> "away") dir
        write g
        readBlob dir (contentHash content) `shouldReturn` Just content

  it "refuses databases of the prototypes and of newer programs" $
    for_ ([(v, "prototype-database") | v <- [1 .. 3 :: Int]] <> [(5, "newer-database")]) \(version, code) ->
      inGraph \g -> do
        executeScript g.database ("PRAGMA user_version = " <> tshow version)
        openLogGraph "ge test" (pure ()) g.directory
          `shouldThrow` \(e :: SomeException) -> code `isInfixOf` show e

  it "doesn't open a graph that is being removed" $ inGraph \g -> do
    executeScript g.database "INSERT INTO meta VALUES ('maintenance', 'removing')"
    openLogGraph "ge test" (pure ()) g.directory
      `shouldThrow` \(e :: SomeException) -> "graph-in-maintenance: removing" `isInfixOf` show e

  it "refuses to write once a newer program has raised the version" $ inGraph \g -> do
    executeScript g.database "PRAGMA user_version = 5"
    withChange g False (\c -> addNode c n1 Nothing)
      `shouldThrow` \(e :: SomeException) -> "newer-database" `isInfixOf` show e
    -- or to read, which could misread what that wrote
    reading g allNodes
      `shouldThrow` \(e :: SomeException) -> "newer-database" `isInfixOf` show e

  it "leaves a time that is far ahead, even the last one" $ inGraph \g -> do
    executeScript g.database "UPDATE meta SET value = 9223372036854775807 WHERE key = 'hlc_wall'"
    executeScript g.database "UPDATE meta SET value = 4294967295 WHERE key = 'hlc_counter'"
    before <- milliseconds
    withChange g False (\c -> addNode c n1 Nothing)
    after <- milliseconds
    (_, op) <- operationOf g 1
    let Hlc wall counter = op.hlc
    counter `shouldBe` 0
    wall `shouldSatisfy` \w -> before <= w && w <= after

  it "gives two changes different times when the system's clock hasn't moved on" $ inGraph \g -> do
    ahead <- (+ 30000) <$> milliseconds
    execute g.database "UPDATE meta SET value = ? WHERE key = 'hlc_wall'" [SQLInteger ahead]
    executeScript g.database "UPDATE meta SET value = 7 WHERE key = 'hlc_counter'"
    for_ [n1, n2] \n -> withChange g False \c -> addNode c n Nothing
    times <- for [1, 2] \n -> (.hlc) . snd <$> operationOf g n
    times `shouldBe` [Hlc ahead 8, Hlc ahead 9]

  it "names the program in every change, imports included" $ inGraph \g -> do
    withChange g False \c -> addNode c n1 Nothing
    withChange g True \c -> addNode c n2 Nothing
    for_ [1, 2] \n -> do
      (_, op) <- operationOf g n
      op.program `shouldBe` "ge test"

  it "goes on as usual after a transaction that was refused" $ inGraph \g -> do
    executeScript g.database "INSERT INTO meta VALUES ('maintenance', 'rebuilding')"
    withChange g False (\c -> addNode c n1 Nothing)
      `shouldThrow` \(e :: SomeException) -> "graph-in-maintenance" `isInfixOf` show e
    inTransaction g `shouldReturn` False
    executeScript g.database "DELETE FROM meta WHERE key = 'maintenance'"
    withChange g False (\c -> addNode c n1 Nothing)
    length <$> rows g "SELECT * FROM change" `shouldReturn` 1

  -- (any other program that changes a graph posts it too, so this tells nothing
  -- while one does)
  -- (needs change notifications)
  onMacOS . it "posts the notification also when it is interrupted as it commits" $ inGraph \g ->
    listeningForChanges \nextChange -> do
      me <- myThreadId
      let interrupted commit = do
            commit
            -- it arrives once the transaction no longer holds it off
            void . forkIO $ E.throwTo me E.UserInterrupt
            threadDelay' 100000
      E.try (withTransaction g Writing interrupted \c -> addNode c n1 Nothing)
        `shouldReturn` Left E.UserInterrupt
      timeout 5000000 nextChange `shouldReturn` Just ()
      reading g (`nodeExists` n1) `shouldReturn` True

  it "says that a change is over 64 MiB once its transaction has ended" do
    let whole = 4000000
        dataOf = inlineContent . (`replicate` 7)
        action i size = either (error . show) fst (encodeAction (SetData (smallNID i) (dataOf size) []))
        besides = length (action 1 whole) - whole
        -- the actions of 17 nodes whose data these sizes make take so many bytes
        sizes total = replicate 16 whole <> [total - 16 * whole - 17 * besides]
        warns total expected = inGraph \g -> do
          said <- newIORef []
          let onLargeChange = inTransaction g >>= \inside -> modifyIORef' said (inside :)
          withChange g False \c -> for_ [1 .. 17] \i -> addNode c (smallNID i) Nothing
          withChange g {onLargeChange} False \c ->
            for_ (zip [1 ..] (sizes total)) \(i, size) -> setData c (smallNID i) (dataOf size)
          readIORef said `shouldReturn` expected
        limit = fromIntegral largeChangeSize
    sum (zipWith (\i -> length . action i) [1 ..] (sizes limit)) `shouldBe` limit
    -- what the change has besides its actions brings it over the limit
    warns limit [False]
    warns (limit - 1000) []
  where
    -- a wait that an exception doesn't end
    threadDelay' = E.uninterruptibleMask_ . threadDelay
    n1 = smallNID 1
    n2 = smallNID 2
    n3 = smallNID 3
    inGraph test = withSystemTempDirectory "log-store" \dir -> do
      createLogGraph dir
      doesDirectoryExist (blobsDirectory dir) `shouldReturn` True
      () <- withLogGraph "ge test" (pure ()) dir test
      logGivesTables dir
    withChange g isImport = withTransaction g (if isImport then Importing else Writing) id
    reading g action = withTransaction g Reading id (action . connection)
    rows g sql = query g.database sql []
    milliseconds = floor . (* 1000) <$> getPOSIXTime :: IO Int64
    -- the change with this number, and its id
    operationOf g n = reading g \conn ->
      storedOperation conn n >>= \case
        Just bytes -> case decodeOperation (L.fromStrict (toStrict bytes)) of
          (Valid name _, Just op) -> pure (name, op)
          (verdict, _) -> fail (show verdict)
        Nothing -> fail "no operation"

module DAL.Log.StoreSpec where

import DAL.Log.Blobs
import DAL.Log.Database
import DAL.Log.Items (itemCap)
import DAL.Log.Operation
import DAL.Log.ReplaySpec (logGivesTables)
import DAL.Log.Store
import DAL.Log.Versions
import DAL.SQLite.Database
  ( Hlc (..),
    SQLData (..),
    Tag (..),
    databaseFileName,
    execute,
    executeScript,
    ownDevice,
    query,
  )
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString.Lazy qualified as L
import Data.Text qualified as T
import Database.SQLite3 qualified as Direct
import Models.Edge
import Models.NID
import MyPrelude
import System.Directory (copyFile, createDirectory, doesDirectoryExist)
import System.Flock
import System.Posix.IO (OpenMode (ReadWrite), closeFd, defaultFileFlags, openFd)
import Utils.Testing

spec_logStore :: Spec
spec_logStore = do
  it "has the schema of the specification" do
    chapter <- decodeUtf8 <$> readFile "../docs/storage-sync-next/local-database.md"
    let specified = T.takeWhile (/= '`') . T.drop 7 . snd $ T.breakOn "```sql\n" chapter
        wordsOf = concatMap (T.words . fst . T.breakOn "--") . T.lines
    wordsOf specified `shouldBe` wordsOf schema

  it "writes a change as one operation" $ inGraph \g -> do
    withChange g False \c -> do
      insertEdge c (Edge n1 n2 n3)
      setData c n1 (inlineContent "hi")
    (device, op) <- lastOperation g 1
    op.actions
      `shouldBe` [ AddNode n1 Nothing Nothing,
                   AddNode n3 Nothing Nothing,
                   AddEdge (Edge n1 n2 n3),
                   SetData n1 (inlineContent "hi") []
                 ]
    op.device `shouldBe` device
    reading g allNodes `shouldReturn` setFromList [nilNID, n1, n2, n3]
    withChange g False \c -> removeEdge c (Edge n1 n2 n3)
    -- the label was there only as a label
    reading g allNodes `shouldReturn` setFromList [nilNID, n1, n3]
    (_, removal) <- lastOperation g 2
    removal.actions `shouldBe` [RemoveEdge (Edge n1 n2 n3) [Tag device 1 2]]
    removal.hlc `shouldSatisfy` (> op.hlc)
    rows g "SELECT seq FROM version_vector" `shouldReturn` [[SQLInteger 2]]

  it "writes nothing when nothing changes, or when the change fails" $ inGraph \g -> do
    withChange g False \c -> insertEdge c (Edge n1 n2 n3)
    withChange g False \c -> do
      ensureEdge c (Edge n1 n2 n3)
      ensureNode c n2
      removeEdge c (Edge n3 n2 n1)
      setData c n1 Deleted
      deleteNode c (smallNID 9)
    withChange g False (\c -> deleteNode c n1 >> void (fail "no"))
      `shouldThrow` \(_ :: IOException) -> True
    rows g "SELECT seq FROM op" `shouldReturn` [[SQLInteger 1]]
    reading g allEdges `shouldReturn` setFromList [Edge n1 n2 n3]
    -- an add that the user asks for is written again
    withChange g False \c -> insertEdge c (Edge n1 n2 n3)
    rows g "SELECT count(*) FROM edge" `shouldReturn` [[SQLInteger 2]]

  it "deletes a node with every edge that it is part of" $ inGraph \g -> do
    let kept = Edge n3 n2 (smallNID 4)
    withChange g False \c ->
      traverse_
        (insertEdge c)
        [Edge n1 n2 n3, Edge n3 n1 (smallNID 4), Edge n3 n2 n1, kept]
    withChange g False (`deleteNode` n1)
    reading g allEdges `shouldReturn` setFromList [kept]
    reading g (`nodeExists` n1) `shouldReturn` False
    reading g (`dataVersions` n1) `shouldReturn` []

  it "deletes a node's data with it, if it has any" $ inGraph \g -> do
    withChange g False \c -> setData c n1 (inlineContent "1")
    withChange g False (`deleteNode` n1)
    map (.content) <$> reading g (`dataVersions` n1) `shouldReturn` [Deleted]
    reading g (`nodeData` n1) `shouldReturn` NoData
    -- a version that deletes it is enough
    withChange g False \c -> addNode c n1 Nothing
    withChange g False (`deleteNode` n1)
    (_, op) <- lastOperation g 4
    [() | SetData {} <- op.actions] `shouldBe` []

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
      act' c (SetData n1 (Content (contentHash "3") 1 Nothing) [])
    reading g (`nodeData` n1) `shouldReturn` HasData (inlineContent "3")

  it "knows when nodes were created and changed" $ inGraph \g -> do
    withChange g True \c -> do
      addNode c n1 (Just (Hlc 1000 0))
      addNode c n2 Nothing
      -- later than the import, so it counts as the import's time
      addNode c n3 (Just (Hlc maxBound 0))
    (_, op) <- lastOperation g 1
    op.isImport `shouldBe` True
    reading g (`nodeTimes` n1)
      `shouldReturn` Just (NodeTimes (Just (Hlc 1000 0)) (Just (Hlc 1000 0)))
    reading g (`nodeTimes` n2) `shouldReturn` Just (NodeTimes Nothing Nothing)
    reading g (`nodeTimes` n3)
      `shouldReturn` Just (NodeTimes (Just op.hlc) (Just op.hlc))
    withChange g False \c -> insertEdge c (Edge n1 n2 n3)
    (_, edit) <- lastOperation g 2
    reading g (`nodeTimes` n1)
      `shouldReturn` Just (NodeTimes (Just (Hlc 1000 0)) (Just edit.hlc))
    -- a label isn't touched
    reading g (`nodeTimes` n2) `shouldReturn` Just (NodeTimes Nothing Nothing)

  it "keeps a large change in rows, which hold the operation's bytes" $ inGraph \g -> do
    let actions c = do
          addNode c n1 (Just (Hlc 1 0))
          for_ [n1, n2, n3] \n -> setData c n (inlineContent (replicate 400 7))
    withChange g {rowSize = 500} True actions
    rows g "SELECT bytes FROM op" `shouldReturn` [[SQLNull]]
    rows g "SELECT count(*) > 3, max(length(bytes)) <= 500 FROM op_chunk"
      `shouldReturn` [[SQLInteger 1, SQLInteger 1]]
    (_, op) <- lastOperation g 1
    length op.actions `shouldBe` 6
    (withChange g False \c -> setData c n1 (inlineContent (replicate itemCap 0)))
      `shouldThrow` \(e :: SomeException) -> "action-too-large" `isInfixOf` show e

  it "waits for a large change of another program, and for no other" $ inGraph \g -> do
    let file = g.directory </> databaseFileName
    waits <- newEmptyMVar
    bracket (Direct.open (pack file)) Direct.close \holder -> do
      executeScript g.database "PRAGMA busy_timeout = 100"
      executeScript holder "BEGIN IMMEDIATE"
      let write = withChange g {onLongWait = putMVar waits ()} False \c -> addNode c n1 Nothing
      write `shouldThrow` \(e :: Direct.SQLError) -> e.sqlError == Direct.ErrorBusy
      fd <- openFd (longWriteLockFile g.directory) ReadWrite defaultFileFlags
      waitForLock Exclusive fd
      withAsync write \writer -> do
        takeMVar waits
        executeScript holder "ROLLBACK"
        poll writer >>= (`shouldSatisfy` isNothing)
        closeFd fd
        wait writer
    reading g (`nodeExists` n1) `shouldReturn` True

  it "makes a transaction inside another one a part of it" $ inGraph \g -> do
    withChange g False \c -> do
      addNode c n1 Nothing
      withChange g False (\inner -> addNode inner n2 Nothing >> void (fail "no"))
        `catch` \(_ :: IOException) -> pure ()
      withChange g False \inner -> setData inner n3 (inlineContent "3")
    (_, op) <- lastOperation g 1
    op.actions
      `shouldBe` [ AddNode n1 Nothing Nothing,
                   AddNode n3 Nothing Nothing,
                   SetData n3 (inlineContent "3") []
                 ]
    rows g "SELECT count(*) FROM op" `shouldReturn` [[SQLInteger 1]]

  it "undoes the rows of a large change that an inner transaction wrote" $
    inGraph \g' -> do
      let g = g' {rowSize = 500}
          large c n = setData c n (inlineContent (replicate 400 7))
      withChange g False \c -> do
        large c n1
        withChange g False (\inner -> traverse_ (large inner) [n2, n3] >> void (fail "no"))
          `catch` \(_ :: IOException) -> pure ()
        large c n2
      (_, op) <- lastOperation g 1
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
    rows g "SELECT * FROM op" `shouldReturn` []
    reading g (`nodeExists` n1) `shouldReturn` False
    readBlob g.directory (contentHash big) `shouldReturn` Nothing

  it "has the blobs stored before the change that refers to them" $ inGraph \g -> do
    let big = replicate 2000 7
        write = withChange g False \c -> setBytes c n1 big
    try write >>= \case
      Left (BlobsNotStored blobs) -> do
        rows g "SELECT * FROM op" `shouldReturn` []
        for_ blobs (storeBlob g.directory . L.fromStrict)
      Right () -> expectationFailure "it was written"
    write
    withTransaction g Reading id (`nodeBytes` n1) `shouldReturn` Just big

  it "gives a copy a new device id, and keeps the shared history" $ inGraph \g -> do
    withChange g False \c -> addNode c n1 Nothing
    executeScript g.database "PRAGMA wal_checkpoint(TRUNCATE)"
    old <- ownDevice g.database
    let dir = g.directory </> "copy"
    createDirectory dir
    copyFile (g.directory </> databaseFileName) (dir </> databaseFileName)
    withLogGraph (pure ()) dir \copy -> do
      ownDevice copy.database `shouldReturn` old
      withChange copy False \c -> addNode c n2 Nothing
      new <- ownDevice copy.database
      new `shouldNotBe` old
      versions <- rows copy "SELECT device, seq FROM version_vector"
      versions
        `shouldMatchList` [[SQLBlob old, SQLInteger 1], [SQLBlob new, SQLInteger 1]]

  it "keeps what waits in a copy of a synced graph under the old id" $ inGraph \g -> do
    for_ [n1, n3] \n -> withChange g False \c -> addNode c n Nothing
    old <- ownDevice g.database
    executeScript g.database $
      "UPDATE meta SET value = 'synced' WHERE key = 'mode';"
        <> " UPDATE meta SET value = zeroblob(24) WHERE key = 'copy_marker'"
    withLogGraph (pure ()) g.directory \copy -> do
      execute copy.database "INSERT INTO sync_state VALUES ('waiting_ids', '{')" []
      withChange copy False (\c -> addNode c n2 Nothing)
        `shouldThrow` \(e :: SomeException) -> "damaged-sync-state" `isInfixOf` show e
      ownDevice copy.database `shouldReturn` old
      executeScript copy.database $
        "DELETE FROM sync_state; INSERT INTO sync_state VALUES ('uploaded_seq', 1)"
      withChange copy False \c -> addNode c n2 Nothing
      new <- ownDevice copy.database
      versions <- rows copy "SELECT device, seq FROM version_vector"
      versions
        `shouldMatchList` [[SQLBlob old, SQLInteger 2], [SQLBlob new, SQLInteger 1]]
      let seqOfOld n =
            SQLText ("{\"" <> decodeUtf8 (convertToBase Base16 old :: ByteString) <> "\":" <> n <> "}")
      rows copy "SELECT key, value FROM sync_state ORDER BY key"
        `shouldReturn` [ [SQLText "former_ids", seqOfOld "1"],
                         [SQLText "uploaded_seq", SQLInteger 0],
                         [SQLText "waiting_ids", seqOfOld "2"]
                       ]

  it "refuses databases of the prototype and of newer programs" $
    for_ [(1 :: Int, "prototype-database"), (3, "newer-database")] \(version, code) ->
      inGraph \g -> do
        executeScript g.database ("PRAGMA user_version = " <> tshow version)
        openLogGraph (pure ()) g.directory
          `shouldThrow` \(e :: SomeException) -> code `isInfixOf` show e

  it "refuses to write once a newer program has raised the version" $ inGraph \g -> do
    executeScript g.database "PRAGMA user_version = 3"
    withChange g False (\c -> addNode c n1 Nothing)
      `shouldThrow` \(e :: SomeException) -> "newer-database" `isInfixOf` show e
  where
    n1 = smallNID 1
    n2 = smallNID 2
    n3 = smallNID 3
    inGraph test = withSystemTempDirectory "log-store" \dir -> do
      createLogGraph dir
      doesDirectoryExist (blobsDirectory dir) `shouldReturn` True
      withLogGraph (pure ()) dir test
      logGivesTables dir
    withChange g isImport = withTransaction g (if isImport then Importing else Writing) id
    reading g action = withTransaction g Reading id (action . connection)
    rows g sql = query g.database sql []
    act' c action = do
      (tag, hlc) <- record c action
      applyAction (connection c) False tag hlc action
    lastOperation g s = reading g \conn -> do
      device <- ownDevice conn
      storedOperation conn device s >>= \case
        Just bytes -> case decodeOperation (L.fromStrict (toStrict bytes)) of
          (_, Just op) -> pure (device, op)
          (verdict, _) -> fail (show verdict)
        Nothing -> fail "no operation"

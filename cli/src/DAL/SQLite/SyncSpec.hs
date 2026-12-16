-- | Synced mode of SQLite graphs (docs/storage-sync.md): the operations
-- that transactions write, switching a graph to synced, taking a new
-- identity, and what the CLI does as a client of the sync engine.
module DAL.SQLite.SyncSpec where

import Control.Concurrent (threadDelay)
import DAL.Interpreters.SQLiteGraphEditing
import DAL.Interpreters.SQLiteGraphEditingSpec
  ( OnSQLite,
    graphState,
    n1,
    n2,
    n3,
    readOnSQLiteEither,
    runOnSQLite,
    runOnSQLiteEither,
    withGraph,
  )
import DAL.RawGraph
import DAL.SQLite.Blobs
import DAL.SQLite.ChangeNotification (withChangeNotifications)
import DAL.SQLite.Database
import DAL.SQLite.Operation
import DAL.SQLite.Store qualified as Store
import DAL.SQLite.Sync
import Effect.IOWrapper.Echo
import Effectful.State.Dynamic
import Error.Missing
import Error.UserError
import Error.Warn (ignoreWarnings)
import GHC.Clock (getMonotonicTimeNSec)
import Graph.FreshNID
import Graph.GraphDataEditing
import Graph.GraphMetadataEditing
import Graph.Utils (mergeNode)
import Models.Edge
import Models.NID (nilNID)
import MyPrelude
import System.Directory (renameFile)
import System.Process.Typed (proc, startProcess, stopProcess)
import System.Random (StdGen, mkStdGen)
import Utils.Testing
import Utils.Testing.SyncEngine
import Utils.Testing.TempGraph

-- | The device id of the database
deviceOf :: SQLiteGraph -> IO ByteString
deviceOf g =
  query g.connection "SELECT value FROM meta WHERE key = 'device_id'" [] >>= \case
    [[SQLBlob d]] -> pure d
    other -> fail ("no device id: " <> show other)

metaOf :: SQLiteGraph -> Text -> IO SQLData
metaOf g key =
  query g.connection "SELECT value FROM meta WHERE key = ?" [SQLText key] >>= \case
    [[value]] -> pure value
    other -> fail ("no " <> unpack key <> ": " <> show other)

-- | The operations kept in @op@, in order, decoded
operations :: SQLiteGraph -> IO [Operation]
operations g =
  query g.connection "SELECT bytes, device, seq FROM op ORDER BY device, seq" []
    >>= traverse \case
      [SQLBlob bytes, SQLBlob d, SQLInteger s] -> case decodeOperation bytes of
        Version1 op
          | op.device == d && op.seqNumber == s -> pure op
        other -> fail ("an operation that is not its row's: " <> show other)
      row -> fail ("an invalid row of op: " <> show row)

versionVector :: SQLiteGraph -> IO [(ByteString, Int64)]
versionVector g =
  query g.connection "SELECT device, seq FROM version_vector ORDER BY device" []
    >>= traverse \case
      [SQLBlob d, SQLInteger s] -> pure (d, s)
      row -> fail ("an invalid row of version_vector: " <> show row)

-- | The actions of an operation that format version 1 knows
knownActions :: Operation -> [Action]
knownActions op = [a | KnownAction a _ <- op.actions]

-- | The tags in the table, in order
tagsOf :: SQLiteGraph -> Text -> IO [Tag]
tagsOf g table =
  query g.connection ("SELECT device, seq, idx FROM " <> table) []
    >>= fmap sort . traverse tagFromValues

-- | 'Tags.interpret' in verification/lean/Tags.lean, for a complete log
-- of local writes. Data in this prototype has no tags. Count its actions
-- in the index anyway, as well as actions that only remove tags.
checkTagReplay :: SQLiteGraph -> IO ()
checkTagReplay g = do
  ops <- operations g
  ops `shouldSatisfy` all fullyDecoded
  let actions =
        [ (Tag op.device op.seqNumber i, action)
        | op <- ops,
          (i, action) <- zip [0 ..] (knownActions op)
        ]
      dead = setFromList @(Set Tag) $ concatMap removed actions
      removed = \case
        (_, RemoveEdge _ tags) -> tags
        (_, RemoveNode _ tags) -> tags
        _ -> []
      live = sort . filter (`notMember` dead)
  tagsOf g "node" `shouldReturn` live [t | (t, AddNode _) <- actions]
  tagsOf g "edge" `shouldReturn` live [t | (t, AddEdge _) <- actions]
  tagsOf g "tombstone" `shouldReturn` toList dead

-- | Run an action with a new graph that was switched to synced, and has
-- seen these changes before
withSyncedGraph :: (SQLiteGraph -> IO a) -> IO a
withSyncedGraph action = withGraph \g -> enableSync g >> action g

setSyncState :: SQLiteGraph -> Text -> SQLData -> IO ()
setSyncState g key value =
  execute
    g.connection
    "INSERT OR REPLACE INTO sync_state (key, value) VALUES (?, ?)"
    [SQLText key, value]

-- | That the query comes to give these rows within 10 seconds: what the
-- sync engine records once it has stored a blob, which it does after it
-- stores it (as GraphKit's does), so that a client that has found the blob
-- may read the row before. The engine announces it with the change
-- notification, which this waits for.
settlesTo :: SQLiteGraph -> Text -> [[SQLData]] -> IO ()
settlesTo g sql expected = withChangeNotifications \waitForChange -> do
  deadline <- (+ 10000000000) <$> getMonotonicTimeNSec
  let checking = do
        rows <- query g.connection sql []
        now <- getMonotonicTimeNSec
        if rows == expected || now >= deadline
          then rows `shouldBe` expected
          else do
            waitForChange (fromIntegral ((deadline - now) `div` 1000))
            checking
  checking

spec_enableSync :: Spec
spec_enableSync = do
  it "re-adds everything in the device's first operation, and drops the local tags" $
    withGraph \g -> do
      runOnSQLite g do
        insertEdge @Text (Edge n1 "x" n2)
        insertEdge @Text (Edge n2 "y" n3)
        writeRawData n2 "data"
      runOnSQLite g (deleteEdge @Text (Edge n2 "y" n3))
      before <- runOnSQLite g graphState
      enableSync g `shouldReturn` Enabled {nodes = 3, edges = 1, withData = 1}
      metaOf g "mode" `shouldReturn` SQLText "synced"
      runOnSQLite g graphState `shouldReturn` before
      device <- deviceOf g
      [op] <- operations g
      op.seqNumber `shouldBe` 1
      knownActions op
        `shouldBe` [ AddNode n1,
                     AddNode n2,
                     AddNode n3,
                     AddEdge (Edge n1 "x" n2),
                     SetData n2 (Just (blobHash "data", 4))
                   ]
      -- every fact is backed by the operation, and nothing else is left
      tagsOf g "node" `shouldReturn` [Tag device 1 i | i <- [0 .. 2]]
      tagsOf g "edge" `shouldReturn` [Tag device 1 3]
      query g.connection "SELECT device, idx FROM data" []
        `shouldReturn` [[SQLBlob device, SQLInteger 4]]
      tagsOf g "tombstone" `shouldReturn` []
      versionVector g `shouldReturn` [(device, 1)]
      metaOf g "next_seq" `shouldReturn` SQLInteger 2
  it "splits a graph too large for one operation into seed operations" $
    withGraph \g -> do
      -- about 6 MiB of labels
      let labels = [tshow i <> replicate 4000 'l' | i <- [1 .. 1500 :: Int]]
      runOnSQLite g $ for_ labels \l -> insertEdge (Edge n1 l n2)
      before <- runOnSQLite g graphState
      enableSync g `shouldReturn` Enabled {nodes = 2, edges = 1500, withData = 0}
      runOnSQLite g graphState `shouldReturn` before
      device <- deviceOf g
      ops <- operations g
      map (.seqNumber) ops `shouldBe` [1, 2]
      map (.hlc) ops
        `shouldSatisfy` \hlcs -> and (zipWith (<) hlcs (drop 1 hlcs))
      sizes <-
        query g.connection "SELECT length(bytes) FROM op ORDER BY seq" []
          <&> map \case [SQLInteger n] -> fromIntegral n; _ -> 0 :: Int
      sizes `shouldSatisfy` all (<= seedOperationSize)
      -- the first one is as full as the limit lets it be
      sizes `shouldSatisfy` any (> seedOperationSize - 5000)
      concatMap knownActions ops
        `shouldBe` [AddNode n1, AddNode n2]
        <> [AddEdge (Edge n1 l n2) | l <- sort labels]
      tagsOf g "edge"
        `shouldReturn` sort
          [ Tag device op.seqNumber i
          | op <- ops,
            (i, KnownAction (AddEdge _) _) <- zip [0 ..] op.actions
          ]
      versionVector g `shouldReturn` [(device, 2)]
      metaOf g "next_seq" `shouldReturn` SQLInteger 3
      -- the clock is where the last one left it
      clock <-
        Hlc
          <$> metaInteger g.connection "hlc_wall"
          <*> metaInteger g.connection "hlc_counter"
      Just clock `shouldBe` (lastMay ops <&> (.hlc))
  it "gives an action larger than a seed operation an operation of its own" $
    withGraph \g -> do
      let big = replicate (5 * 1024 * 1024) 'b'
          labels = ["small1", big, "small2"]
      runOnSQLite g $ for_ labels \l -> insertEdge (Edge n1 l n2)
      before <- runOnSQLite g graphState
      _ <- enableSync g
      runOnSQLite g graphState `shouldReturn` before
      ops <- operations g
      sizes <-
        query g.connection "SELECT length(bytes) FROM op ORDER BY seq" []
          <&> map \case [SQLInteger n] -> fromIntegral n; _ -> 0 :: Int
      -- each at most 4 MiB, but for the one of the large action alone
      [ length (knownActions op)
        | (op, size) <- zip ops sizes,
          size > seedOperationSize
        ]
        `shouldBe` [1]
      map knownActions ops
        `shouldBe` [ [AddNode n1, AddNode n2],
                     [AddEdge (Edge n1 big n2)],
                     [AddEdge (Edge n1 "small1" n2), AddEdge (Edge n1 "small2" n2)]
                   ]
  it "is refused while the database is maintained, also for an empty graph" $
    withGraph \g -> do
      execute
        g.connection
        "UPDATE meta SET value = 'migrating' WHERE key = 'maintenance'"
        []
      result <- try (enableSync g)
      left show (void result :: Either UserError ())
        `shouldBe` Left
          ( "the graph is being changed by the sync service (migrating); try"
              <> " again shortly (graph-in-maintenance: migrating)"
          )
      metaOf g "mode" `shouldReturn` SQLText "local"
  it "refuses a graph that is synced already" $ withSyncedGraph \g -> do
    result <- try (enableSync g)
    left show (void result :: Either UserError ())
      `shouldBe` Left ("the graph at " <> g.directory <> " is synced already (already-synced)")
  it "adds the table of wanted blobs to a database that lacks it" $ withGraph \g -> do
    executeScript g.connection "DROP TABLE blob_want"
    _ <- enableSync g
    query g.connection "SELECT count(*) FROM blob_want" [] `shouldReturn` [[SQLInteger 0]]

spec_syncedWrites :: Spec
spec_syncedWrites = do
  it "keeps one operation for each transaction that changes something" $
    withSyncedGraph \g -> do
      device <- deviceOf g
      runOnSQLite g do
        insertEdge @Text (Edge n1 "x" n2)
        writeRawData n2 "two"
      runOnSQLite g (deleteEdge @Text (Edge n1 "x" n2))
      ops <- operations g
      map (.seqNumber) ops `shouldBe` [1, 2]
      map knownActions ops
        `shouldBe` [ [ AddNode n1,
                       AddNode n2,
                       AddEdge (Edge n1 "x" n2),
                       SetData n2 (Just (blobHash "two", 3))
                     ],
                     [RemoveEdge (Edge n1 "x" n2) [Tag device 1 2]]
                   ]
      versionVector g `shouldReturn` [(device, 2)]
      metaOf g "next_seq" `shouldReturn` SQLInteger 3
      tagsOf g "tombstone" `shouldReturn` [Tag device 1 2]
      -- each operation with a later timestamp than the one before, and the
      -- clock where the last one left it
      [first', second'] <- pure ops
      first'.hlc `shouldSatisfy` (< second'.hlc)
      let Hlc wall counter = second'.hlc
      clock <- (,) <$> metaOf g "hlc_wall" <*> metaOf g "hlc_counter"
      clock `shouldBe` (SQLInteger wall, SQLInteger counter)
  it "keeps no operation for a transaction that changes nothing" $
    withSyncedGraph \g -> do
      runOnSQLite g (insertEdge @Text (Edge n1 "x" n2) >> writeRawData n1 "one")
      before <- operations g
      _ <- runOnSQLite g do
        touchNode @Text n1
        deleteEdge @Text (Edge n2 "x" n1)
        writeRawData n1 "one"
        deleteRawData n3
        listNodes @Text
      operations g `shouldReturn` before
      metaOf g "next_seq" `shouldReturn` SQLInteger 2
  it "adds a tag of its own for an insert of an edge that is there" $
    withSyncedGraph \g -> do
      device <- deviceOf g
      runOnSQLite g (insertEdge @Text (Edge n1 "x" n2))
      runOnSQLite g (insertEdge @Text (Edge n1 "x" n2))
      -- its endpoints are there, and are not added again
      map knownActions
        <$> operations g
          `shouldReturn` [ [AddNode n1, AddNode n2, AddEdge (Edge n1 "x" n2)],
                           [AddEdge (Edge n1 "x" n2)]
                         ]
      tagsOf g "edge" `shouldReturn` [Tag device 1 2, Tag device 2 0]
  it "keeps no operation for a transaction that fails" $
    withSyncedGraph \g -> do
      result <- runOnSQLiteEither g do
        insertEdge @Text (Edge n1 "x" n2)
        throwText "failed"
      left show (void result) `shouldBe` Left "failed"
      operations g `shouldReturn` []
  it "makes a transaction inside another one part of its operation" $
    withSyncedGraph \g -> do
      runOnSQLite g do
        insertEdge @Text (Edge n1 "x" n2)
        runGraphEditingSQLite g Writing (insertEdge @Text (Edge n2 "y" n3))
      map (.seqNumber) <$> operations g `shouldReturn` [1]
  it "counts an operation in the version vector only after the one before it" $
    withSyncedGraph \g -> do
      runOnSQLite g (touchNode @Text n1)
      -- as while a rebuild has yet to download the device's operations
      execute g.connection "DELETE FROM version_vector" []
      runOnSQLite g (touchNode @Text n2)
      versionVector g `shouldReturn` []
      map (.seqNumber) <$> operations g `shouldReturn` [1, 2]
  it "refuses a change whose operation would take more than 64 MiB" $
    withSyncedGraph \g -> do
      -- 14 edges of 5 MiB each, added one at a time
      let edges =
            [ Edge n1 (tshow i <> replicate (5 * 1024 * 1024) 'l') n2
            | i <- [10 .. 23 :: Int]
            ]
          snapshot = (,) <$> operations g <*> runOnSQLite g graphState
      for_ edges (runOnSQLite g . insertEdge)
      before <- snapshot
      result <- runOnSQLiteEither g (deleteNode @Text n2)
      left show (void result)
        `shouldSatisfy` either
          ( isInfixOf
              ( "its operation would take 70 MiB, and one may take at most"
                  <> " 64 MiB; make it in smaller changes, for example by"
                  <> " removing some of a node's edges with rm before removing"
                  <> " the node (operation-too-large)"
              )
          )
          (const False)
      snapshot `shouldReturn` before
      -- which works
      let (first', second') = splitAt 7 edges
      runOnSQLite g (traverse_ deleteEdge first')
      runOnSQLite g (traverse_ deleteEdge second')
      runOnSQLite g (deleteNode @Text n2)
      runOnSQLite g (listNodes @Text) `shouldReturn` setFromList [nilNID, n1]
  it "writes no operation in local mode" $ withGraph \g -> do
    runOnSQLite g (insertEdge @Text (Edge n1 "x" n2))
    operations g `shouldReturn` []
    versionVector g `shouldReturn` []

-- | Run an action that may create nodes and fail for a missing one, as
-- the commands' helpers do, as one transaction of the graph
runEditing ::
  SQLiteGraph ->
  Eff (FreshNID : Error Missing : State StdGen : OnSQLite) a ->
  IO a
runEditing g action =
  runOnSQLite
    g
    (evalStateLocal (mkStdGen 0) . runErrorNoCallStack @Missing . runFreshNIDRandom $ action)
    >>= either (fail . show) pure

spec_mergeNode :: Spec
spec_mergeNode =
  it "adds only the edges that the survivor lacks, and leaves its data" $
    withSyncedGraph \g -> do
      let n4 = smallNID 4
      runOnSQLite g do
        insertEdge @Text (Edge n1 "x" n3)
        insertEdge @Text (Edge n1 "s" n4)
        insertEdge @Text (Edge n2 "s" n4)
        insertEdge @Text (Edge n2 "y" n3)
        insertEdge @Text (Edge n1 "to" n2)
        insertEdge @Text (Edge n3 "in" n2)
        writeRawData n1 "kept"
      before <- length <$> operations g
      runEditing g (mergeNode @Text n1 n2)
      ops <- operations g
      length ops `shouldBe` before + 1
      device <- deviceOf g
      -- the edge between the two becomes a self loop; those that n1 has
      -- (to n4 by s) are neither removed nor added
      lastMay (map knownActions ops)
        `shouldBe` Just
          [ AddEdge (Edge n1 "to" n1),
            AddEdge (Edge n1 "y" n3),
            AddEdge (Edge n3 "in" n1),
            RemoveEdge (Edge n1 "to" n2) [Tag device 1 8],
            RemoveEdge (Edge n2 "s" n4) [Tag device 1 6],
            RemoveEdge (Edge n2 "y" n3) [Tag device 1 7],
            RemoveEdge (Edge n3 "in" n2) [Tag device 1 9],
            RemoveNode n2 [Tag device 1 5]
          ]
      runOnSQLite g (getRawData n1) `shouldReturn` Just "kept"

spec_takeNewIdentity :: Spec
spec_takeNewIdentity = do
  let -- a copy: what it records as its copy marker is not its own
      copied dir =
        withSQLiteGraph False dir \g ->
          execute
            g.connection
            "UPDATE meta SET value = zeroblob(24) WHERE key = 'copy_marker'"
            []
      reading g = readingSQLiteGraph g Store.allNodes
  it "agrees with tag replay before and after renumbering a complete log" $
    withEmptySQLiteGraph \dir -> do
      let e = Edge n1 "x" n2 :: Edge Text
      old <- withSQLiteGraph False dir \g -> do
        _ <- enableSync g
        runOnSQLite g (insertEdge e)
        setSyncState g "uploaded_seq" (SQLInteger 1)
        runOnSQLite g (insertEdge e)
        checkTagReplay g
        -- One removal spans the announced prefix and the pending suffix.
        runOnSQLite g do
          deleteEdge e
          writeRawData n1 "one"
          insertEdge e
        checkTagReplay g
        runOnSQLite g (deleteNode @Text n2)
        checkTagReplay g
        deviceOf g
      copied dir
      withSQLiteGraph False dir \g -> do
        runOnSQLite g (insertEdge e)
        new <- deviceOf g
        new `shouldNotBe` old
        checkTagReplay g
  it "renumbers the own operations that were not uploaded, under a new device id" $
    withEmptySQLiteGraph \dir -> do
      old <- withSQLiteGraph False dir \g -> do
        runOnSQLite g (writeRawData n1 "one")
        _ <- enableSync g
        runOnSQLite g (insertEdge @Text (Edge n1 "x" n2))
        runOnSQLite g (deleteEdge @Text (Edge n1 "x" n2) >> insertEdge @Text (Edge n2 "y" n3))
        runOnSQLite g (writeRawData n3 "three")
        -- the engine uploaded the first one, and deleted its row
        setSyncState g "uploaded_seq" (SQLInteger 1)
        setSyncState g "cut_seq" (SQLInteger 1)
        execute g.connection "DELETE FROM op WHERE seq = 1" []
        deviceOf g
      copied dir
      withSQLiteGraph False dir \g -> do
        runOnSQLite g (pure ())
        new <- deviceOf g
        new `shouldNotBe` old
        ops <- operations g
        map (\op -> (op.device, op.seqNumber)) ops
          `shouldBe` [(new, 1), (new, 2), (new, 3)]
        map knownActions ops
          `shouldBe` [ [AddNode n2, AddEdge (Edge n1 "x" n2)],
                       [ RemoveEdge (Edge n1 "x" n2) [Tag new 1 1],
                         AddNode n3,
                         AddEdge (Edge n2 "y" n3)
                       ],
                       [SetData n3 (Just (blobHash "three", 5))]
                     ]
        -- the switch's tags stay the old device's, uploaded as they are
        tagsOf g "node"
          `shouldReturn` sort [Tag old 1 0, Tag new 1 0, Tag new 2 1]
        tagsOf g "edge" `shouldReturn` [Tag new 2 2]
        tagsOf g "tombstone" `shouldReturn` [Tag new 1 1]
        query g.connection "SELECT n, device FROM data ORDER BY n" []
          `shouldReturn` [ [SQLText "000000000001", SQLBlob old],
                           [SQLText "000000000003", SQLBlob new]
                         ]
        versionVector g `shouldReturn` sortOn fst [(old, 1), (new, 3)]
        metaOf g "next_seq" `shouldReturn` SQLInteger 4
        query g.connection "SELECT key, value FROM sync_state ORDER BY key" []
          `shouldReturn` [ [SQLText "cut_seq", SQLInteger 0],
                           [SQLText "uploaded_seq", SQLInteger 0]
                         ]
        marker <- currentCopyMarker dir
        metaOf g "copy_marker" `shouldReturn` SQLBlob marker
        metaOf g "maintenance" `shouldReturn` SQLNull
        -- and it writes on under the new one
        runOnSQLite g (touchNode @Text (smallNID 4))
        map (\op -> (op.device, op.seqNumber))
          <$> operations g
            `shouldReturn` [(new, s) | s <- [1 .. 4]]
  it "keeps the old device's rows up to uploaded_seq, as GraphKit does" $
    withEmptySQLiteGraph \dir -> do
      let ownRows g =
            query
              g.connection
              "SELECT device, seq, bytes, fully_decoded FROM op ORDER BY seq"
              []
      (old, kept) <- withSQLiteGraph False dir \g -> do
        _ <- enableSync g
        runOnSQLite g (insertEdge @Text (Edge n1 "x" n2))
        runOnSQLite g (insertEdge @Text (Edge n2 "y" n3))
        -- the engine uploaded the first two, and keeps the second's row
        -- as one that it decoded only in part (with an action kind that a
        -- later version knows), to apply it again after an upgrade
        setSyncState g "uploaded_seq" (SQLInteger 2)
        execute g.connection "DELETE FROM op WHERE seq = 1" []
        execute g.connection "UPDATE op SET fully_decoded = 0 WHERE seq = 2" []
        (,) <$> deviceOf g <*> ownRows g
      copied dir
      withSQLiteGraph False dir \g -> do
        runOnSQLite g (insertEdge @Text (Edge n3 "z" n1))
        new <- deviceOf g
        new `shouldNotBe` old
        rows <- ownRows g
        filter ((== [SQLBlob old]) . take 1) rows `shouldBe` kept
        map (take 2) rows
          `shouldBe` [[SQLBlob new, SQLInteger 1], [SQLBlob old, SQLInteger 2]]
  it "renumbers by position, and rewrites only the tags that those operations created" $
    withEmptySQLiteGraph \dir -> do
      let n4 = smallNID 4
          n5 = smallNID 5
      old <- withSQLiteGraph False dir \g -> do
        runOnSQLite g (writeRawData n1 "one")
        _ <- enableSync g
        runOnSQLite g (insertEdge @Text (Edge n1 "x" n2))
        runOnSQLite g (insertEdge @Text (Edge n2 "y" n3))
        runOnSQLite g (touchNode @Text n5)
        runOnSQLite g do
          deleteEdge @Text (Edge n2 "y" n3)
          deleteEdge @Text (Edge n1 "x" n2)
        runOnSQLite g (writeRawData n4 "four")
        -- the first two were uploaded and forgotten, and the fourth is
        -- not in op: the own seqs left are 3, 5 and 6
        setSyncState g "uploaded_seq" (SQLInteger 2)
        execute g.connection "DELETE FROM op WHERE seq IN (1, 2, 4)" []
        deviceOf g
      copied dir
      withSQLiteGraph False dir \g -> do
        runOnSQLite g (pure ())
        new <- deviceOf g
        new `shouldNotBe` old
        ops <- operations g
        map (\op -> (op.device, op.seqNumber)) ops
          `shouldBe` [(new, 1), (new, 2), (new, 3)]
        map knownActions ops
          `shouldBe` [ [AddNode n3, AddEdge (Edge n2 "y" n3)],
                       -- the second edge's tag is the uploaded operation's
                       [ RemoveEdge (Edge n2 "y" n3) [Tag new 1 1],
                         RemoveEdge (Edge n1 "x" n2) [Tag old 2 1]
                       ],
                       [AddNode n4, SetData n4 (Just (blobHash "four", 4))]
                     ]
        -- the tag of n5 is the old device's fourth operation's, which was
        -- not renumbered
        tagsOf g "node"
          `shouldReturn` sort
            [Tag old 1 0, Tag old 2 0, Tag new 1 0, Tag old 4 0, Tag new 3 0]
        tagsOf g "edge" `shouldReturn` []
        tagsOf g "tombstone" `shouldReturn` sort [Tag old 2 1, Tag new 1 1]
        query g.connection "SELECT n, device FROM data ORDER BY n" []
          `shouldReturn` [ [SQLText "000000000001", SQLBlob old],
                           [SQLText "000000000004", SQLBlob new]
                         ]
        versionVector g `shouldReturn` sortOn fst [(old, 2), (new, 3)]
        metaOf g "next_seq" `shouldReturn` SQLInteger 4
  -- Handoff in verification/lean/Tags.lean
  for_ [0 .. 4 :: Int64] \b ->
    it ("hands off four adds, acknowledged through " <> show b) $
      withEmptySQLiteGraph \dir -> do
        let numbered = zip [1 ..] (map smallNID [1 .. 4])
        (old, originals) <- withSQLiteGraph False dir \g -> do
          _ <- enableSync g
          for_ numbered \(_, n) -> runOnSQLite g (touchNode @Text n)
          originals <- operations g
          map (\op -> (op.seqNumber, knownActions op)) originals
            `shouldBe` [(i, [AddNode n]) | (i, n) <- numbered]
          -- the engine has the first b acknowledged, and forgot their rows
          setSyncState g "uploaded_seq" (SQLInteger b)
          setSyncState g "cut_seq" (SQLInteger b)
          execute g.connection "DELETE FROM op WHERE seq <= ?" [SQLInteger b]
          (,) <$> deviceOf g <*> pure originals
        copied dir
        withSQLiteGraph False dir \g -> do
          runOnSQLite g (pure ())
          new <- deviceOf g
          new `shouldNotBe` old
          -- the tag that the add of the i-th node has after the change
          let tagOf i = if i <= b then Tag old i 0 else Tag new (i - b) 0
          adds <- operations g
          map (\op -> (Tag op.device op.seqNumber 0, knownActions op)) adds
            `shouldBe` [(tagOf i, [AddNode n]) | (i, n) <- numbered, i > b]
          tagsOf g "node" `shouldReturn` sort (map (tagOf . fst) numbered)
          runOnSQLite g (for_ numbered \(_, n) -> deleteNode @Text n)
          removes <- filter ((> 4 - b) . (.seqNumber)) <$> operations g
          map (\op -> (op.device, op.seqNumber, knownActions op)) removes
            `shouldBe` [(new, 5 - b, [RemoveNode n [tagOf i] | (i, n) <- numbered])]
          -- A peer also offered the old operations through h keeps exactly
          -- the old adds beyond b in that prefix.
          let addTags ops =
                [ Tag op.device op.seqNumber i
                | op <- ops,
                  (i, AddNode _) <- zip [0 ..] (knownActions op)
                ]
              removed =
                setFromList @(Set Tag)
                  [t | op <- removes, RemoveNode _ ts <- knownActions op, t <- ts]
              live h =
                setFromList (addTags (take (fromIntegral h) originals <> adds))
                  `difference` removed
              survivors h = setFromList [Tag old i 0 | i <- [b + 1 .. h]]
          [(h, live h) | h <- [0 .. 4]]
            `shouldBe` [(h, survivors h) | h <- [0 .. 4]]
  it "records the marker of a database made before markers, and keeps its id" $
    withEmptySQLiteGraph \dir -> do
      old <- withSQLiteGraph False dir \g -> do
        execute
          g.connection
          "DELETE FROM meta WHERE key IN ('copy_marker', 'maintenance')"
          []
        deviceOf g
      withSQLiteGraph False dir \g -> do
        runOnSQLite g (touchNode @Text n1)
        deviceOf g `shouldReturn` old
        marker <- currentCopyMarker dir
        metaOf g "copy_marker" `shouldReturn` SQLBlob marker
  it "takes a marker that is NULL for none, as GraphKit does" $
    withEmptySQLiteGraph \dir -> do
      old <- withSQLiteGraph False dir \g -> do
        execute g.connection "UPDATE meta SET value = NULL WHERE key = 'copy_marker'" []
        deviceOf g
      withSQLiteGraph False dir \g -> do
        runOnSQLite g (touchNode @Text n1)
        deviceOf g `shouldReturn` old
        marker <- currentCopyMarker dir
        metaOf g "copy_marker" `shouldReturn` SQLBlob marker
  it "fails a transaction whose identity can't be checked with a user error" $
    withEmptySQLiteGraph \dir -> do
      withSQLiteGraph False dir \g -> do
        _ <- enableSync g
        runOnSQLite g (touchNode @Text n1)
        execute g.connection "UPDATE op SET bytes = x'00'" []
      copied dir
      withSQLiteGraph False dir \g -> do
        result <- runOnSQLiteEither g (touchNode @Text n2)
        left show result
          `shouldSatisfy` either ("(invalid-database)" `isSuffixOf`) (const False)
  it "gives a local graph a new device id, and keeps its tags" $
    withEmptySQLiteGraph \dir -> do
      (old, tags) <- withSQLiteGraph False dir \g -> do
        runOnSQLite g (insertEdge @Text (Edge n1 "x" n2))
        (,) <$> deviceOf g <*> tagsOf g "edge"
      copied dir
      withSQLiteGraph False dir \g -> do
        runOnSQLite g (pure ())
        deviceOf g `shouldNotReturn` old
        tagsOf g "edge" `shouldReturn` tags
        metaOf g "next_seq" `shouldReturn` SQLInteger 2
        operations g `shouldReturn` []
  it "keeps its identity when it is not a copy" $ withEmptySQLiteGraph \dir -> do
    old <- withSQLiteGraph False dir deviceOf
    withSQLiteGraph False dir \g -> do
      runOnSQLite g (pure ())
      deviceOf g `shouldReturn` old
  it "takes none in a transaction that only reads, but before the first write" $
    withEmptySQLiteGraph \dir -> do
      old <- withSQLiteGraph False dir deviceOf
      copied dir
      withSQLiteGraph False dir \g -> do
        _ <- reading g
        deviceOf g `shouldReturn` old
        runOnSQLite g (pure ())
        deviceOf g `shouldNotReturn` old
  it "checks a copy only once its maintenance is done" $
    withEmptySQLiteGraph \dir -> do
      old <- withSQLiteGraph False dir deviceOf
      copied dir
      withSQLiteGraph False dir \g -> do
        let setMaintenance value =
              execute g.connection "UPDATE meta SET value = ? WHERE key = 'maintenance'" [value]
        setMaintenance (SQLText "rebuilding")
        _ <- runOnSQLiteEither g (touchNode @Text n1)
        deviceOf g `shouldReturn` old
        setMaintenance SQLNull
        runOnSQLite g (touchNode @Text n1)
        deviceOf g `shouldNotReturn` old
  it "takes none in a dry run, which writes nothing" $ withEmptySQLiteGraph \dir -> do
    old <- withSQLiteGraph False dir deviceOf
    copied dir
    withSQLiteGraph True dir \g -> do
      runOnSQLite g (pure ())
      deviceOf g `shouldReturn` old

spec_syncWarnings :: Spec
spec_syncWarnings = do
  let warningsOf = syncWarnings
  it "says nothing of a local graph" $ withGraph \g ->
    warningsOf g `shouldReturn` []
  it "warns that changes aren't uploaded while no sync service runs" $
    withSyncedGraph \g -> do
      runOnSQLite g (touchNode @Text n1)
      runOnSQLite g (touchNode @Text n2)
      let warning waiting =
            "warning: the sync service isn't running, so changes to this"
              <> " graph aren't uploaded (sync-service-not-running); "
              <> waiting
              <> "; ge sync status says why"
      warningsOf g `shouldReturn` [warning "2 changes are waiting to be uploaded"]
      setSyncState g "uploaded_seq" (SQLInteger 1)
      warningsOf g `shouldReturn` [warning "1 change is waiting to be uploaded"]
      setSyncState g "uploaded_seq" (SQLInteger 2)
      warningsOf g `shouldReturn` [warning "none is waiting to be uploaded yet"]
      holdingEngineLock g.directory (warningsOf g) `shouldReturn` []
      -- and the lock is free again
      warningsOf g `shouldNotReturn` []
  it "counts the changes waiting as they are once a copy has a new identity" $
    withEmptySQLiteGraph \dir -> do
      withSQLiteGraph False dir \g -> do
        _ <- enableSync g
        for_ (map smallNID [1 .. 6]) (runOnSQLite g . touchNode @Text)
        -- the first two were uploaded and forgotten, and the fourth is not
        -- in op: the own seqs left are 3, 5 and 6 (as after a rebuild)
        setSyncState g "uploaded_seq" (SQLInteger 2)
        execute g.connection "DELETE FROM op WHERE seq IN (1, 2, 4)" []
        -- and the database is a copy
        execute g.connection "UPDATE meta SET value = zeroblob(24) WHERE key = 'copy_marker'" []
      withSQLiteGraph False dir \g -> do
        let waiting =
              [ "warning: the sync service isn't running, so changes to this"
                  <> " graph aren't uploaded (sync-service-not-running); 3"
                  <> " changes are waiting to be uploaded; ge sync status"
                  <> " says why"
              ]
        warningsOf g `shouldReturn` waiting
        old <- deviceOf g
        runOnSQLite g (pure ())
        deviceOf g `shouldNotReturn` old
        warningsOf g `shouldReturn` waiting
  it "has the engine lock let go by a holder whose programs still run" $
    withSyncedGraph \g -> do
      -- other tests start programs while one holds the lock
      child <- holdingEngineLock g.directory (startProcess (proc "sleep" ["5"]))
      (engineIsRunning g.directory `shouldReturn` False)
        `finally` stopProcess child
  it "takes a lock that another client tests at the same time for no engine" $
    withSyncedGraph \g -> do
      sharingEngineLock g.directory (engineIsRunning g.directory)
        `shouldReturn` False
      holdingEngineLock g.directory (engineIsRunning g.directory)
        `shouldReturn` True
  it "warns of a clock far off, and of what the sync service reported" $
    withSyncedGraph \g -> holdingEngineLock g.directory do
      setSyncState g "clock_offset_ms" (SQLInteger 30000)
      warningsOf g `shouldReturn` []
      setSyncState g "clock_offset_ms" (SQLInteger (-45000))
      setSyncState g "invalid_ops" (SQLInteger 2)
      setSyncState g "last_error" (SQLText "the bucket is gone (http 404)")
      setSyncState g "notices" (SQLText "invalid operation: seq 5 of a device is no map (invalid-operation)\n")
      warningsOf g
        `shouldReturn` [ "warning: this device's clock is 45 seconds behind the"
                           <> " sync storage's, so changes made here and"
                           <> " elsewhere may be ordered wrongly or wait until"
                           <> " the clocks agree; check the date and time"
                           <> " settings (clock-offset -45000 ms)",
                         "warning: the sync service received 2 changes from"
                           <> " other devices that it couldn't read and skipped"
                           <> " (invalid-operations 2)",
                         "warning: the sync service failed: the bucket is gone"
                           <> " (http 404) (sync-error)",
                         "warning: the sync service noted: invalid operation:"
                           <> " seq 5 of a device is no map (invalid-operation)"
                           <> " (sync-notice)",
                         "warning: ge sync dismiss "
                           <> pack g.directory
                           <> " dismisses the notes of the sync service"
                       ]
  it "warns of operations it couldn't read only while the sync service notes one" $
    withSyncedGraph \g -> holdingEngineLock g.directory do
      setSyncState g "invalid_ops" (SQLInteger 3)
      -- the notices were dismissed: nothing new to say
      warningsOf g `shouldReturn` []
      setSyncState g "notices" (SQLText "copy detected: took a new device id (copy-detected)")
      warningsOf g
        `shouldReturn` [ "warning: the sync service noted: copy detected: took a"
                           <> " new device id (copy-detected) (sync-notice)",
                         "warning: ge sync dismiss "
                           <> pack g.directory
                           <> " dismisses the notes of the sync service"
                       ]
      setSyncState g "notices" (SQLText "invalid operation: one (x)\ninvalid operation: two (x)")
      take 1
        <$> warningsOf g
          `shouldReturn` [ "warning: the sync service received 3 changes from other"
                             <> " devices that it couldn't read and skipped"
                             <> " (invalid-operations 3)"
                         ]

-- | Return once the blob is wanted (which is announced), and so the fetch
-- that wants it waits
untilWanted :: SQLiteGraph -> IO ()
untilWanted g = settlesTo g "SELECT count(*) FROM blob_want" [[SQLInteger 1]]

spec_fetchBlob :: Spec
spec_fetchBlob = do
  let -- a synced graph where n1 has data whose blob isn't on this device
      withMissingBlob action = withSyncedGraph \g -> do
        runOnSQLite g (writeRawData n1 "remote")
        renameFile (blobPath g.directory (blobHash "remote")) (g.directory </> "elsewhere")
        action g
      missing = unpack (hashHex (blobHash "remote"))
  it "downloads the data through the sync service, and runs the transaction again" $
    withMissingBlob \g -> do
      before <- operations g
      servingBlobs g.directory (singletonMap (blobHash "remote") (Right "remote")) do
        -- what the transaction did before it read the data is done once
        runOnSQLite g (insertEdge @Text (Edge n2 "x" n3) >> getRawData n1)
          `shouldReturn` Just "remote"
        settlesTo g "SELECT count(*) FROM blob_want" [[SQLInteger 0]]
      ops <- operations g
      length ops `shouldBe` length before + 1
  it "wants a pinned blob as a client, which leaves the pin once it is stored" $
    withMissingBlob \g -> do
      -- pinned singly (1), as the app pins a blob
      execute
        g.connection
        "INSERT INTO blob_want (hash, wanted_at, pinned, error, attempts)\
        \ VALUES (?, 0, 1, NULL, 0)"
        [SQLBlob (blobHash "remote")]
      -- while it waits, the want has the bit of a client's want (4) too
      _ <-
        holdingEngineLock g.directory . try @_ @UserError $
          fetchBlobWithin 300000 g n1 (blobHash "remote")
      query g.connection "SELECT pinned FROM blob_want" []
        `shouldReturn` [[SQLInteger 5]]
      servingBlobs g.directory (singletonMap (blobHash "remote") (Right "remote")) do
        runOnSQLite g (getRawData n1) `shouldReturn` Just "remote"
        settlesTo
          g
          "SELECT pinned, present_at IS NOT NULL FROM blob_want"
          [[SQLInteger 1, SQLInteger 1]]
  it "takes a blob file that doesn't hold the blob for none, and has it replaced" $
    withSyncedGraph \g -> do
      runOnSQLite g (writeRawData n1 "remote")
      writeFile (blobPath g.directory (blobHash "remote")) ("damaged" :: ByteString)
      servingBlobs g.directory (singletonMap (blobHash "remote") (Right "remote")) do
        runOnSQLite g (getRawData n1) `shouldReturn` Just "remote"
      readBlob g.directory (blobHash "remote") `shouldReturn` Just "remote"
  it "prints what a transaction that ran again printed once, after it ended" $
    withMissingBlob \g -> do
      printed <- newIORef ([] :: [(String, Bool)])
      writes <- newGraphWrites
      let collecting = interpret \_ (Echo s) -> do
            during <- liftIO (inTransaction g)
            modifyIORef printed ((s, during) :)
      servingBlobs g.directory (singletonMap (blobHash "remote") (Right "remote")) do
        result <-
          runEff
            . runErrorNoCallStack @UserError
            . runRawGraphWith (pure g.directory) (SQLiteStore g) writes
            . ignoreWarnings @UserError
            . collecting
            . inOneTransaction g
            $ runGraphEditingSQLite g Writing (echo "reading" >> getRawData n1)
        left show result `shouldBe` Right (Just "remote")
      readIORef printed `shouldReturn` [("reading", False)]
  it "wants no blob while the database is maintained" $ withMissingBlob \g ->
    holdingEngineLock g.directory do
      execute
        g.connection
        "UPDATE meta SET value = 'rebuilding' WHERE key = 'maintenance'"
        []
      -- read in a transaction that only reads, which goes on during
      -- maintenance: the want is what is refused
      result <- readOnSQLiteEither g (getRawData n1)
      left show (void result)
        `shouldBe` Left
          ( "the graph is being rebuilt from the remote; try again shortly"
              <> " (graph-in-maintenance: rebuilding)"
          )
      query g.connection "SELECT count(*) FROM blob_want" [] `shouldReturn` [[SQLInteger 0]]
  it "fails at once when no sync service runs" $ withMissingBlob \g -> do
    result <- runOnSQLiteEither g (getRawData n1)
    left show (void result)
      `shouldBe` Left
        ( "can't download the data of @000000000001: the sync service isn't"
            <> " running (sync-service-not-running "
            <> missing
            <> ")"
        )
  it "fails with the error that the sync service recorded" $ withMissingBlob \g -> do
    result <-
      servingBlobs g.directory (singletonMap (blobHash "remote") (Left "lost before it was uploaded (blob-lost)")) $
        runOnSQLiteEither g (getRawData n1)
    left show (void result)
      `shouldBe` Left
        ( "can't download the data of @000000000001: lost before it was"
            <> " uploaded (blob-lost) (blob-download-failed "
            <> missing
            <> ")"
        )
  it "fails once the sync service stops, after the hand-over time" $
    withMissingBlob \g -> do
      locked <- newEmptyMVar
      stop <- newEmptyMVar
      -- a sync service that wants nothing and stops while it is waited for
      withAsync (holdingEngineLock g.directory (putMVar locked () >> takeMVar stop)) \engine -> do
        readMVar locked
        (result, waited) <-
          withAsync (try (fetchBlobWithin 60000000 g n1 (blobHash "remote"))) \fetching -> do
            untilWanted g
            putMVar stop ()
            wait engine
            stopped <- getMonotonicTimeNSec
            result <- timeout 10000000 (wait fetching)
            failed <- getMonotonicTimeNSec
            pure (result, fromIntegral ((failed - stopped) `div` 1000) :: Int)
        -- a moment for another service to take over, and not much more
        -- (the fetch may see the stop a little before this does)
        waited
          `shouldSatisfy` \w -> w >= handOverTime - 100000 && w < handOverTime + 1000000
        fmap (left show) (result :: Maybe (Either UserError ()))
          `shouldBe` Just
            ( Left
                ( "can't download the data of @000000000001: the sync service"
                    <> " stopped before it downloaded it (sync-service-stopped "
                    <> missing
                    <> ")"
                )
            )
  it "waits for a sync service that takes over from one that stops" $
    withMissingBlob \g -> do
      locked <- newEmptyMVar
      stop <- newEmptyMVar
      withAsync (holdingEngineLock g.directory (putMVar locked () >> takeMVar stop)) \engine -> do
        readMVar locked
        result <-
          withAsync (try (fetchBlobWithin 60000000 g n1 (blobHash "remote"))) \fetching -> do
            untilWanted g
            putMVar stop ()
            wait engine
            -- another one takes over a moment later, as a service that
            -- waited for the lock does: after the fetch was let share it
            -- (the moment only orders the two)
            threadDelay 200000
            servingBlobs g.directory (singletonMap (blobHash "remote") (Right "remote")) $
              timeout 10000000 (wait fetching)
        fmap (left show) (result :: Maybe (Either UserError ()))
          `shouldBe` Just (Right ())
  it "gives up when the sync service doesn't download it in time" $
    withMissingBlob \g -> do
      result <-
        holdingEngineLock g.directory . try $
          fetchBlobWithin 300000 g n1 (blobHash "remote")
      left show (result :: Either UserError ())
        `shouldBe` Left
          ( "the sync service didn't download the data of @000000000001 within"
              <> " 0 seconds; try again later (blob-download-timeout "
              <> missing
              <> ")"
          )
      -- the want stays for the engine, without an error, as a client's
      query g.connection "SELECT error, attempts, pinned FROM blob_want" []
        `shouldReturn` [[SQLNull, SQLInteger 0, SQLInteger 4]]
  it "says that the data is not on this device in local mode" $ withGraph \g -> do
    runOnSQLite g (writeRawData n1 "local")
    renameFile (blobPath g.directory (blobHash "local")) (g.directory </> "elsewhere")
    result <- runOnSQLiteEither g (getRawData n1)
    left show (void result)
      `shouldBe` Left
        ( "the data of @000000000001 is not on this device (blob-not-downloaded "
            <> unpack (hashHex (blobHash "local"))
            <> ")"
        )

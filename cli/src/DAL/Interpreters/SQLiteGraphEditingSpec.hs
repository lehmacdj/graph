module DAL.Interpreters.SQLiteGraphEditingSpec where

import Control.Concurrent (threadDelay)
import DAL.Interpreters.SQLiteGraphEditing
import DAL.RawGraph
import DAL.SQLite.Blobs (blobHash, blobPath, blobsDirectory, hashHex, readBlob)
import DAL.SQLite.Database
import DAL.SQLite.Store qualified as Store
import Data.Map.Strict qualified as Map
import Effect.IOWrapper.GetTime (interpretTimeAsMonotonicIncreasingUnixTime)
import Effectful.State.Dynamic
import Error.Missing
import Error.UserError
import Graph.Command (listingOf)
import Graph.Dualizeable (IsDual (..), dualizingGraphMetadataEditing)
import Graph.FreshNID
import Graph.GraphDataEditing
import Graph.GraphMetadataEditing
import Graph.Import.ByteString (importData, imported)
import Graph.SystemNodes (fileHashesNID, importDatesNID)
import Graph.TextLabels
import Models.Augmentation.Bundled (lookupA)
import Models.Augmentation.Timestamps (Timestamps (..))
import Models.Connect
import Models.Edge
import Models.Graph (Graph, Graph' (..), emptyGraph, insertNode)
import Models.NID
import Models.Node
import Models.Path.TH (path)
import MyPrelude
import System.Directory (removeFile)
import System.Posix.Files (setFileMode)
import System.Random (mkStdGen)
import Utils.Testing
import Utils.Testing.TempGraph

n1, n2, n3 :: NID
n1 = smallNID 1
n2 = smallNID 2
n3 = smallNID 3

type OnSQLite =
  [GraphMetadataEditing' Text, GraphDataEditing, RawGraph, Error UserError, IOE]

-- | Run an action as one transaction of the graph that may write
runOnSQLiteEither :: SQLiteGraph -> Eff OnSQLite a -> IO (Either UserError a)
runOnSQLiteEither g = runWithAccess g Writing

runOnSQLite :: SQLiteGraph -> Eff OnSQLite a -> IO a
runOnSQLite g = runOnSQLiteEither g >=> either (fail . show) pure

-- | Run an action as one transaction of the graph that only reads
readOnSQLiteEither :: SQLiteGraph -> Eff OnSQLite a -> IO (Either UserError a)
readOnSQLiteEither g = runWithAccess g Reading

readOnSQLite :: SQLiteGraph -> Eff OnSQLite a -> IO a
readOnSQLite g = readOnSQLiteEither g >=> either (fail . show) pure

runWithAccess ::
  SQLiteGraph -> Access -> Eff OnSQLite a -> IO (Either UserError a)
runWithAccess g access action = do
  writes <- newGraphWrites
  runEff
    . runErrorNoCallStack @UserError
    . runRawGraphWith (pure g.directory) (SQLiteStore g) writes
    . retryingForBlobs g
    $ runGraphEditingSQLite g access action

-- | Run an action with a new SQLite graph open
withGraph :: (SQLiteGraph -> IO a) -> IO a
withGraph action = withEmptySQLiteGraph \dir -> withSQLiteGraph False dir action

-- | Every node of the graph with its edges and its data, as the effects
-- read them
type GraphState = Map NID (Set (Connect Text), Set (Connect Text), Maybe ByteString)

graphState :: (Members [GraphMetadataEditing' Text, GraphDataEditing] es) => Eff es GraphState
graphState = do
  nids <- listNodes @Text
  mapFromList <$> for (toList nids) \nid -> do
    n <- getNodeMetadata @Text nid
    d <- getRawData nid
    pure (nid, (maybe mempty (.incoming) n, maybe mempty (.outgoing) n, d))

-- | The next sequence number of the database's device
nextSeq :: SQLiteGraph -> IO [[SQLData]]
nextSeq g = query g.connection "SELECT value FROM meta WHERE key = 'next_seq'" []

rowCount :: SQLiteGraph -> Text -> IO [[SQLData]]
rowCount g table = query g.connection ("SELECT count(*) FROM " <> table) []

-- * Against the graph in memory

-- | A step of a random change to a graph, on a few nodes (0 is the origin,
-- which is never deleted) and labels
data Step
  = Touch Int
  | Delete Int
  | Insert Int Text Int
  | Remove Int Text Int
  | -- | of a node that is there
    Write Int ByteString
  | -- | of a node that is there
    DeleteData Int
  | -- | from a node to another, which need not be there
    Copy Int Int
  | -- | between two nodes, which need not be there
    Swap Int Int
  | Read Int
  | -- | of a node's edges in a direction, with one of the labels if labels are given
    ReadEdges Int Direction (Maybe [Text])
  | ReadSize Int
  deriving stock (Eq, Show)

-- | What a step read
data Seen = SeenNode (Maybe (Node Text ())) | SeenSize (Maybe Int)
  deriving stock (Eq, Show)

genStep :: Gen Step
genStep =
  frequency
    [ (2, Touch <$> nodeNumber),
      (2, Delete <$> choose (1, 5)),
      (5, Insert <$> nodeNumber <*> label <*> nodeNumber),
      (3, Remove <$> nodeNumber <*> label <*> nodeNumber),
      (2, Write <$> nodeNumber <*> elements ["", "x", "hello", "\0\255"]),
      (1, DeleteData <$> nodeNumber),
      (2, Copy <$> nodeNumber <*> nodeNumber),
      (2, Swap <$> nodeNumber <*> nodeNumber),
      (2, Read <$> nodeNumber),
      (3, ReadEdges <$> nodeNumber <*> elements [Out, In] <*> maybeOf (sublistOf ["a", "b", "a b"])),
      (1, ReadSize <$> nodeNumber)
    ]
  where
    maybeOf g = frequency [(1, pure Nothing), (2, Just <$> g)]
    nodeNumber = choose (0, 5)
    label = elements ["a", "b", "a b"]

-- | Run a step; what it read
runStep :: (Members [GraphMetadataEditing' Text, GraphDataEditing] es) => Step -> Eff es [Seen]
runStep = \case
  Touch n -> touchNode @Text (smallNID n) $> []
  Delete n -> deleteNode @Text (smallNID n) $> []
  Insert a l b -> insertEdge (Edge (smallNID a) l (smallNID b)) $> []
  Remove a l b -> deleteEdge (Edge (smallNID a) l (smallNID b)) $> []
  Write n d -> ifThere n (writeRawData (smallNID n) d) $> []
  DeleteData n -> ifThere n (deleteRawData (smallNID n)) $> []
  Copy a b -> copyRawData (smallNID a) (smallNID b) $> []
  Swap a b -> swapRawData (smallNID a) (smallNID b) $> []
  Read n -> pure . SeenNode <$> getNodeMetadata @Text (smallNID n)
  ReadEdges n direction labels ->
    pure . SeenNode <$> getNodeEdges @Text (smallNID n) direction (setFromList <$> labels)
  ReadSize n -> pure . SeenSize <$> getRawDataSize (smallNID n)
  where
    ifThere n = whenM (isJust <$> getNodeMetadata @Text (smallNID n))

-- | The metadata of a graph with data, as 'runInMemoryGraphMetadataEditing'
-- keeps it: a node that it adds has no data, and one that it deletes has
-- none left.
metadataOfGraphWithData ::
  (State (Graph Text (Maybe ByteString)) :> r) =>
  Eff (State (Graph Text ()) : r) a ->
  Eff r a
metadataOfGraphWithData = interpret \env -> \case
  Get -> gets @(Graph Text (Maybe ByteString)) withoutData
  Put g -> modify (withDataOf g)
  State f -> state \old ->
    let (a, g) = f (withoutData old) in (a, withDataOf g old)
  StateM f -> localSeqUnlift env \unlift -> do
    old <- get
    (a, g) <- unlift (f (withoutData old))
    put (withDataOf g old)
    pure a
  where
    withoutData :: Graph Text (Maybe ByteString) -> Graph Text ()
    withoutData = fmap (const ())
    withDataOf :: Graph Text () -> Graph Text (Maybe ByteString) -> Graph Text (Maybe ByteString)
    withDataOf g old =
      Graph $
        Map.mapWithKey
          (\nid n -> n $> join (old ^? #nodeMap . ix nid . #augmentation))
          g.nodeMap

-- | The steps run in memory: what they read, and the graph that they leave
inMemory :: [Step] -> ([[Seen]], GraphState)
inMemory steps =
  runPureEff
    . evalStateLocal (insertNode (emptyNode nilNID) emptyGraph :: Graph Text (Maybe ByteString))
    . runInMemoryGraphDataEditing @Text
    . metadataOfGraphWithData
    . runInMemoryGraphMetadataEditing @Text
    $ inject run'
  where
    run' :: Eff '[GraphMetadataEditing' Text, GraphDataEditing] ([[Seen]], GraphState)
    run' = (,) <$> traverse runStep steps <*> graphState

test_againstInMemory :: TestTree
test_againstInMemory =
  testGroup
    "the SQLite interpreter and the one in memory"
    [ testProperty "read and leave the same graph, in one transaction" $
        forAll (listOf genStep) \steps -> ioProperty do
          result <- withGraph \g ->
            runOnSQLite g ((,) <$> traverse runStep steps <*> graphState)
          pure (result === inMemory steps),
      testProperty "read and leave the same graph, in several" $
        forAll (listOf (listOf genStep)) \transactions -> ioProperty do
          result <- withGraph \g -> do
            reads <- for transactions (runOnSQLite g . traverse runStep)
            (concat reads,) <$> runOnSQLite g graphState
          pure (result === inMemory (concat transactions))
    ]

spec_readEdgesAgainstInMemory :: Spec
spec_readEdgesAgainstInMemory =
  describe "the edges of a node in a direction, on SQLite and in memory" do
    let same steps = withGraph \g -> do
          result <- runOnSQLite g ((,) <$> traverse runStep steps <*> graphState)
          result `shouldBe` inMemory steps
    it "are those with the label, and none in the other direction" $
      same
        [ Insert 1 "a" 2,
          Insert 1 "b" 2,
          Insert 3 "a" 1,
          ReadEdges 1 Out (Just ["a"]),
          ReadEdges 1 Out (Just ["a", "b", "c"]),
          ReadEdges 1 Out (Just []),
          ReadEdges 1 Out Nothing,
          ReadEdges 1 In (Just ["a"]),
          ReadEdges 1 In (Just ["b"]),
          ReadEdges 1 In Nothing
        ]
    it "are none of a node that has edges only in the other direction" $
      same
        [ Insert 1 "a" 2,
          ReadEdges 2 Out Nothing,
          ReadEdges 2 Out (Just ["a"]),
          ReadEdges 1 In Nothing,
          ReadEdges 1 In (Just ["a"])
        ]
    it "are nothing of a node that isn't there" $
      same [ReadEdges 4 Out Nothing, ReadEdges 4 In (Just ["a"])]
    it "are what is there after a change" $
      same
        [ Insert 1 "a" 2,
          Delete 2,
          ReadEdges 1 Out (Just ["a"]),
          ReadEdges 2 In Nothing,
          Touch 2,
          ReadEdges 2 In Nothing
        ]

spec_dualizedOnSQLite :: Spec
spec_dualizedOnSQLite =
  it "reads a dualized node's edges in a direction as the reversed graph has them" $
    withGraph \g -> do
      runOnSQLite g do
        insertEdge @Text (Edge n1 "a" n2)
        insertEdge @Text (Edge n3 "b" n1)
        insertEdge @Text (Edge n1 "b" n3)
      let reads =
            [ (n, direction, setFromList <$> (labels :: Maybe [Text]))
            | n <- [n1, n2, n3, smallNID 4],
              direction <- [Out, In],
              labels <- [Nothing, Just [], Just ["a"], Just ["b"], Just ["a", "b"]]
            ]
          dualized :: Eff (State IsDual : OnSQLite) a -> IO a
          dualized =
            runOnSQLite g
              . evalStateLocal (IsDual True)
              . dualizingGraphMetadataEditing @Text
      seen <- dualized $ for reads \(n, direction, labels) ->
        (,)
          <$> getNodeEdges @Text n direction labels
          <*> (fmap (edgesOfNode direction labels) <$> getNodeMetadata @Text n)
      -- the same as the node read whole, dualized, has
      filter (uncurry (/=)) seen `shouldBe` []
      dualized (getNodeEdges @Text n2 Out (Just (singletonSet "a")))
        `shouldReturn` Just (Node n2 mempty (singletonSet (Connect "a" n1)) ())
      dualized (getNodeEdges @Text n1 Out Nothing)
        `shouldReturn` Just (Node n1 mempty (singletonSet (Connect "b" n3)) ())

-- * Work that grows with a node's degree

-- | Count the edges of the nodes that are read
countingEdgesRead ::
  (Members [GraphMetadataEditing' Text, IOE] es) => IORef Int -> Eff es a -> Eff es a
countingEdgesRead count = interpose @(GraphMetadataEditing' Text) \_ -> \case
  GetNodeMetadata nid -> getNodeMetadata nid >>= counted
  GetNodeEdges nid direction labels -> getNodeEdges nid direction labels >>= counted
  TouchNode nid -> touchNode @Text nid
  DeleteNode nid -> deleteNode @Text nid
  InsertEdge e -> insertEdge e
  DeleteEdge e -> deleteEdge e
  ListNodes -> listNodes @Text
  where
    counted ::
      (IOE :> es') => Maybe (Node Text ()) -> Eff es' (Maybe (Node Text ()))
    counted n =
      n <$ modifyIORef' count (+ maybe 0 (\x -> length x.incoming + length x.outgoing) n)

-- | How many edges the action reads, on a new graph made by the first one
-- for a size
edgesReadFor ::
  (Int -> Eff OnSQLite ()) -> (Int -> Eff OnSQLite a) -> Int -> IO Int
edgesReadFor make action size = withGraph \g -> do
  runOnSQLite g (make size)
  count <- newIORef 0
  _ <- runOnSQLite g (countingEdgesRead count (action size))
  readIORef count

-- | What a size takes twice as much of when it is doubled
doublingSize :: (Int -> IO Int) -> IO Double
doublingSize work = do
  small <- work 100
  large <- work 200
  pure (fromIntegral large / fromIntegral small)

spec_degree :: Spec
spec_degree = describe "reading a node with many edges" do
  it "lists a node's children with their dates in work that grows linearly" do
    -- children of the origin, which mk dates by the day of the system node
    -- of dates (with an edge from the day to each, its time the label)
    let children size = do
          let day = smallNID 3
          insertEdge @Text (Edge importDatesNID "2026" (smallNID 1))
          insertEdge @Text (Edge (smallNID 1) "10" (smallNID 2))
          insertEdge @Text (Edge (smallNID 2) "22" day)
          for_ [1 .. size] \i -> do
            let child = smallNID (100 + i)
                time = "12:00:00." <> replicate 9 '0' <> tshow (100 + i)
            insertEdge @Text (Edge nilNID ("c" <> tshow i) child)
            insertEdge @Text (Edge day time child)
        -- each target, with its date
        listing (_ :: Int) = textLabelsEx do
          (_, listed) <- listingOf nilNID [path|*|]
          let dated = \case
                (_, _, Just n) ->
                  not (null (lookupA @Timestamps n.augmentation).timestamps)
                _ -> False
          pure (length (filter dated listed))
    withGraph \g -> runOnSQLite g (children 3 >> listing 3) `shouldReturn` 3
    growth <- doublingSize (edgesReadFor children listing)
    growth `shouldSatisfy` (< 3)
  it "imports data, found by its hash, in work that grows linearly" do
    let systemNodes _ = traverse_ (touchNode @Text) [fileHashesNID, importDatesNID]
        importing size =
          textLabelsEx
            . evalStateLocal (mkStdGen 0)
            . runErrorNoCallStack @Missing
            . runFreshNIDRandom
            . interpretTimeAsMonotonicIncreasingUnixTime
            $ for_ [1 .. size] \i -> importData (imported (encodeUtf8 (tshow i)))
    growth <- doublingSize (edgesReadFor systemNodes importing)
    growth `shouldSatisfy` (< 3)

-- * Transactions

spec_runGraphEditingSQLite :: Spec
spec_runGraphEditingSQLite = do
  it "has only the origin in a new graph" $ withGraph \g ->
    runOnSQLite g graphState
      `shouldReturn` singletonMap nilNID (mempty, mempty, Nothing)
  it "writes metadata and data when the action finishes" $ withGraph \g -> do
    runOnSQLite g do
      insertEdge @Text (Edge n1 "x" n2)
      writeRawData n2 "hello"
    result <- runOnSQLite g $ (,) <$> getNodeMetadata @Text n1 <*> getRawData n2
    fmap (.outgoing) (fst result) `shouldBe` Just (singletonSet (Connect "x" n2))
    snd result `shouldBe` Just "hello"
  it "reads its own writes" $ withGraph \g -> do
    result <- runOnSQLite g do
      insertEdge @Text (Edge n1 "x" n2)
      writeRawData n2 "pending"
      (,) <$> getRawData n2 <*> listNodes @Text
    result `shouldBe` (Just "pending", setFromList [nilNID, n1, n2])
  it "keeps the nodes of an edge that is removed, as node files do" $ withGraph \g -> do
    runOnSQLite g (insertEdge @Text (Edge n1 "x" n2))
    runOnSQLite g (deleteEdge @Text (Edge n1 "x" n2))
    runOnSQLite g (listNodes @Text) `shouldReturn` setFromList [nilNID, n1, n2]
  it "deletes a node's edges, data and tags with it" $ withGraph \g -> do
    runOnSQLite g do
      insertEdge @Text (Edge n1 "x" n2)
      insertEdge @Text (Edge n2 "y" n2)
      insertEdge @Text (Edge n3 "z" n2)
      writeRawData n2 "data"
    runOnSQLite g (deleteNode @Text n2)
    runOnSQLite g graphState
      `shouldReturn` mapFromList
        [ (nilNID, (mempty, mempty, Nothing)),
          (n1, (mempty, mempty, Nothing)),
          (n3, (mempty, mempty, Nothing))
        ]
    -- what was removed is kept as tombstones: three edges and a node
    rowCount g "tombstone" `shouldReturn` [[SQLInteger 4]]
  it "changes nothing when the action fails" $ withGraph \g -> do
    runOnSQLite g do
      insertEdge @Text (Edge n1 "x" n2)
      writeRawData n1 "before"
    before <- runOnSQLite g graphState
    seqBefore <- nextSeq g
    result <- runOnSQLiteEither g do
      insertEdge @Text (Edge n2 "y" n3)
      writeRawData n1 "after"
      deleteNode @Text n2
      throwText "failed part way"
    left show (void result) `shouldBe` Left "failed part way"
    runOnSQLite g graphState `shouldReturn` before
    nextSeq g `shouldReturn` seqBefore
  it "takes the next sequence number for a change, and none for a read" $ withGraph \g -> do
    nextSeq g `shouldReturn` [[SQLInteger 1]]
    runOnSQLite g (insertEdge @Text (Edge n1 "x" n2) >> insertEdge @Text (Edge n2 "x" n1))
    nextSeq g `shouldReturn` [[SQLInteger 2]]
    _ <- runOnSQLite g graphState
    nextSeq g `shouldReturn` [[SQLInteger 2]]
    -- a node that is there is not added again, nor data that is there
    runOnSQLite g do
      touchNode @Text n1
      writeRawData n2 "two"
    nextSeq g `shouldReturn` [[SQLInteger 3]]
    runOnSQLite g do
      touchNode @Text n2
      writeRawData n2 "two"
    nextSeq g `shouldReturn` [[SQLInteger 3]]
    -- the tags of the operation: its sequence number and the index of each
    -- action (two nodes, an edge, then another edge)
    query g.connection "SELECT seq, idx FROM edge ORDER BY idx" []
      `shouldReturn` [[SQLInteger 1, SQLInteger 2], [SQLInteger 1, SQLInteger 3]]
  it "stores a blob between two runs of the transaction, holding no database" $
    withGraph \g -> do
      -- whether the blob was stored, after the data was set, in each run
      runs <- newIORef []
      runOnSQLite g do
        writeRawData n1 "stored outside"
        stored <- liftIO (isJust <$> readBlob g.directory (blobHash "stored outside"))
        modifyIORef runs (stored :)
      reverse <$> readIORef runs `shouldReturn` [False, True]
      runOnSQLite g (getRawData n1) `shouldReturn` Just "stored outside"
  it "stores a blob again that was stored before and is gone" $ withGraph \g -> do
    let digest = blobHash "stored before"
    -- as what a command imports is stored before its transaction
    Store.storeBlob g digest "stored before"
    removeFile (blobPath g.directory digest)
    runOnSQLite g (writeRawData n1 "stored before")
    readBlob g.directory digest `shouldReturn` Just "stored before"
    runOnSQLite g (getRawData n1) `shouldReturn` Just "stored before"
  it "fails, changing nothing, when a blob that it stored is gone again" $
    withGraph \g -> do
      let digest = blobHash "gone again"
      runs <- newIORef (0 :: Int)
      result <- runOnSQLiteEither g do
        run <- liftIO (atomicModifyIORef' runs \n -> (n + 1, n))
        -- after the blob was stored for the second run, it is gone
        when (run == 1) $ liftIO (removeFile (blobPath g.directory digest))
        writeRawData n1 "gone again"
      left show (void result)
        `shouldSatisfy` either ("(blob-gone " `isInfixOf`) (const False)
      runOnSQLite g (listNodes @Text) `shouldReturn` singletonSet nilNID
  it "changes nothing when the blob can't be stored" $ withGraph \g -> do
    let blobs = blobsDirectory g.directory
    setFileMode blobs 0o555
    result <-
      runOnSQLiteEither g (writeRawData n1 "unstorable")
        `finally` setFileMode blobs 0o755
    left show (void result)
      `shouldSatisfy` either ("(blob-write-failed: " `isInfixOf`) (const False)
    runOnSQLite g (listNodes @Text) `shouldReturn` singletonSet nilNID
    nextSeq g `shouldReturn` [[SQLInteger 1]]
  it "stores the same data once, by its hash" $ withGraph \g -> do
    runOnSQLite g do
      touchNode @Text n1
      touchNode @Text n2
      writeRawData n1 "same"
      writeRawData n2 "same"
    query g.connection "SELECT count(DISTINCT hash) FROM data" []
      `shouldReturn` [[SQLInteger 1]]
  it "makes a transaction inside another one part of it" $ withGraph \g -> do
    result <- runOnSQLite g do
      insertEdge @Text (Edge n1 "x" n2)
      _ <-
        tryError @UserError . runGraphEditingSQLite g Writing $ do
          insertEdge @Text (Edge n2 "y" n3)
          throwText "the inner one fails"
      runGraphEditingSQLite g Writing (insertEdge @Text (Edge n1 "z" n3))
      listNodes @Text
    -- what the failed one did is gone, what the other one did is there
    result `shouldBe` setFromList [nilNID, n1, n2, n3]
    edges <- readingSQLiteGraph g Store.allEdges
    edges `shouldBe` setFromList [Edge n1 "x" n2, Edge n1 "z" n3]
    nextSeq g `shouldReturn` [[SQLInteger 2]]
  it "says that a node's data is not on this device when its blob is not" $
    withGraph \g -> do
      runOnSQLite g (touchNode @Text n1 >> writeRawData n1 "elsewhere")
      _ <- execute g.connection "UPDATE data SET hash = zeroblob(32)" []
      result <- runOnSQLiteEither g (getRawData n1)
      left show (void result)
        `shouldBe` Left
          ( "the data of @000000000001 is not on this device"
              <> " (blob-not-downloaded "
              <> replicate 64 '0'
              <> ")"
          )
  it "says that a node's data is damaged when its blob file doesn't hold it" $
    withGraph \g -> do
      runOnSQLite g (writeRawData n1 "right")
      let file = blobPath g.directory (blobHash "right")
      writeFile file ("wrong" :: ByteString)
      result <- runOnSQLiteEither g (getRawData n1)
      left show (void result)
        `shouldBe` Left
          ( "the data of @000000000001 is damaged on this device: "
              <> file
              <> " doesn't hold what its name says (blob-damaged "
              <> unpack (hashHex (blobHash "right"))
              <> ")"
          )
  it "adds a node whose data it sets, and keeps it for its data" $
    withGraph \g -> do
      runOnSQLite g (writeRawData n1 "data")
      runOnSQLite g (listNodes @Text) `shouldReturn` setFromList [nilNID, n1]
      -- also once its node tag is gone: a node with data is there
      _ <- execute g.connection "DELETE FROM node" []
      runOnSQLite g (getNodeMetadata @Text n1)
        `shouldReturn` Just (emptyNode n1)
      runOnSQLite g (deleteNode @Text n1)
      runOnSQLite g (listNodes @Text) `shouldReturn` singletonSet nilNID
  it "refuses a label with U+0000 in it" $ withGraph \g -> do
    result <- runOnSQLiteEither g (insertEdge @Text (Edge n1 "a\0b" n2))
    left show (void result)
      `shouldBe` Left
        "a label can't have the character U+0000 in it (label-with-nul): \"a\\NULb\""
  it "refuses to write while the database is maintained, but reads" $
    withGraph \g -> do
      _ <-
        execute
          g.connection
          "UPDATE meta SET value = 'rebuilding' WHERE key = 'maintenance'"
          []
      readOnSQLite g (listNodes @Text) `shouldReturn` singletonSet nilNID
      let refusal =
            Left
              ( "the graph is being rebuilt from the remote; try again shortly"
                  <> " (graph-in-maintenance: rebuilding)"
              )
      result <- runOnSQLiteEither g (touchNode @Text n1)
      left show (void result) `shouldBe` refusal
      -- every transaction that may write is refused when it begins, also
      -- one that changes nothing
      unchanged <- runOnSQLiteEither g (touchNode @Text nilNID)
      left show (void unchanged) `shouldBe` refusal
  it "refuses to write once another program has made the schema newer" $
    withGraph \g -> do
      executeScript g.connection "PRAGMA user_version = 2"
      for_ [n1, nilNID] \n -> do
        result <- runOnSQLiteEither g (touchNode @Text n)
        left show (void result)
          `shouldSatisfy` either ("(newer-database)" `isInfixOf`) (const False)
  it "lets a writer wait for another one" $ withEmptySQLiteGraph \dir ->
    withSQLiteGraph False dir \one -> withSQLiteGraph False dir \other -> do
      started <- newEmptyMVar
      writer <- async . runOnSQLite one $ do
        insertEdge @Text (Edge n1 "first" n2)
        putMVar started ()
        liftIO (threadDelay 300000)
      readMVar started
      runOnSQLite other (insertEdge @Text (Edge n1 "second" n2))
      wait writer
      edges <- readingSQLiteGraph one Store.allEdges
      edges `shouldBe` setFromList [Edge n1 "first" n2, Edge n1 "second" n2]
  it "reads without waiting for another program's write" $
    withEmptySQLiteGraph \dir ->
      withSQLiteGraph False dir \g -> withSQLiteGraph False dir \other -> do
        runOnSQLite g (insertEdge @Text (Edge n1 "x" n2))
        -- the other program's write transaction stays open while this
        -- reads: one that began with BEGIN IMMEDIATE would wait for it, and
        -- fail after the 5 seconds of the busy timeout
        executeScript other.connection "BEGIN IMMEDIATE"
        execute other.connection "DELETE FROM edge" []
        edges <-
          readingSQLiteGraph g Store.allEdges
            `finally` executeScript other.connection "ROLLBACK"
        edges `shouldBe` singletonSet (Edge n1 "x" n2)
  it "makes no change in a transaction that only reads" $ withGraph \g -> do
    writes <- newGraphWrites
    result <-
      runEff
        . runErrorNoCallStack @UserError
        . runRawGraphWith (pure g.directory) (SQLiteStore g) writes
        $ runGraphEditingSQLite g Reading (touchNode @Text n1)
    left show result
      `shouldSatisfy` either ("(change-in-reading-transaction: " `isInfixOf`) (const False)
    nextSeq g `shouldReturn` [[SQLInteger 1]]
  it "changes nothing in a dry run" $ withEmptySQLiteGraph \dir -> do
    withSQLiteGraph True dir \g -> do
      result <- runOnSQLite g do
        insertEdge @Text (Edge n1 "x" n2)
        writeRawData n1 "dry"
        (,) <$> listNodes @Text <*> getRawData n1
      -- the transaction reads what it would have written
      result `shouldBe` (setFromList [nilNID, n1, n2], Just "dry")
    withSQLiteGraph False dir \g -> do
      runOnSQLite g graphState
        `shouldReturn` singletonMap nilNID (mempty, mempty, Nothing)
      nextSeq g `shouldReturn` [[SQLInteger 1]]

spec_openSQLiteGraph :: Spec
spec_openSQLiteGraph = do
  it "refuses a database with a newer schema" $ withEmptySQLiteGraph \dir -> do
    withSQLiteGraph False dir \g ->
      executeScript g.connection "PRAGMA user_version = 2"
    result <- try (withSQLiteGraph False dir (const (pure ())))
    left show (result :: Either UserError ())
      `shouldBe` Left
        ( "the graph's database has version 2 of the schema, which is newer"
            <> " than this ge knows (version 1); use a newer ge (newer-database)"
        )
  it "creates the schema, in WAL mode, and the copy marker" $ withEmptySQLiteGraph \dir ->
    withSQLiteGraph False dir \g -> do
      query g.connection "PRAGMA journal_mode" []
        `shouldReturn` [[SQLText "wal"]]
      query g.connection "PRAGMA user_version" [] `shouldReturn` [[SQLInteger 1]]
      tables <- query g.connection "SELECT name FROM sqlite_schema ORDER BY name" []
      tables
        `shouldBe` map
          (pure . SQLText)
          [ "blob_want",
            "data",
            "data_hash",
            "deferred",
            "edge",
            "edge_los",
            "edge_ols",
            "edge_slo",
            "meta",
            "node",
            "node_n",
            "op",
            "sync_state",
            "tombstone",
            "version_vector"
          ]
      meta <- query g.connection "SELECT key, typeof(value) FROM meta ORDER BY key" []
      meta
        `shouldBe` [ [SQLText "copy_marker", SQLText "blob"],
                     [SQLText "device_id", SQLText "blob"],
                     [SQLText "graph_id", SQLText "blob"],
                     [SQLText "hlc_counter", SQLText "integer"],
                     [SQLText "hlc_wall", SQLText "integer"],
                     [SQLText "maintenance", SQLText "null"],
                     [SQLText "mode", SQLText "text"],
                     [SQLText "next_seq", SQLText "integer"]
                   ]
      -- the machine and the database file
      marker <- currentCopyMarker dir
      query g.connection "SELECT value FROM meta WHERE key = 'copy_marker'" []
        `shouldReturn` [[SQLBlob marker]]
      length marker `shouldBe` 24

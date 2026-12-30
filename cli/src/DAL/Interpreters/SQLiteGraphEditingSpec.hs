module DAL.Interpreters.SQLiteGraphEditingSpec where

import DAL.Interpreters.SQLiteGraphEditing
import DAL.Log.Blobs (blobPath, hashHex, readBlob)
import DAL.Log.Database
import DAL.Log.Labels (ensureSystemNodes)
import DAL.Log.Operation (Action (..), Content (..), contentHash)
import DAL.Log.Store (act, ensureNode, nidValue)
import DAL.RawGraph
import DAL.SQLite.Database (Connection (..), SQLData (..), execute, query)
import Data.ByteString.Char8 qualified as Char8
import Data.Map.Strict qualified as Map
import Data.Time (getCurrentTime)
import Database.SQLite3.Direct (setTrace)
import Effect.IOWrapper.GetTime
import Effectful.State.Dynamic
import Error.Missing
import Error.UserError
import Error.Warn
import Graph.Dualizeable (IsDual (..), dualizingGraphMetadataEditing)
import Graph.FreshNID
import Graph.GraphDataEditing
import Graph.GraphMetadataEditing
import Graph.Import.ByteString (imported)
import Graph.Import.FileSystem (ImportTree (..), addDirectories)
import Graph.Labels
import Graph.PathPattern.Execution
import Graph.PathPattern.ForOne (expandedForOne)
import Graph.SystemNodes (memberLabelNID, tagsNID)
import Graph.SystemNodes.Shared (hierarchyLabels, labelsNID, plainLabelsNID)
import Graph.Types (withTypeTree)
import Graph.Versions
import Models.Connect
import Models.Edge
import Models.FileDates
import Models.Graph (Graph, Graph' (..), emptyGraph, insertNode)
import Models.Label
import Models.NID
import Models.Node
import Models.Path (TypedLabel' (..))
import Models.Path.TH (path)
import MyPrelude
import System.Random (StdGen, mkStdGen)
import Utils.Testing

n1, n2, n3 :: NID
n1 = smallNID 1
n2 = smallNID 2
n3 = smallNID 3

-- | Nodes that the tests use as labels
la, lb :: LabelRef
la = labelRef (smallNID 11)
lb = labelRef (smallNID 12)

type OnSQLite =
  [ GraphMetadataEditing,
    Labels,
    GraphDataEditing,
    RawGraph,
    State StdGen,
    Warn UserError,
    Error UserError,
    IOE
  ]

-- | Run an action as one transaction of the graph that may write
runOnSQLiteEither :: LogGraph -> Eff OnSQLite a -> IO (Either UserError a)
runOnSQLiteEither g = runWithAccess g Writing

runOnSQLite :: LogGraph -> Eff OnSQLite a -> IO a
runOnSQLite g = runOnSQLiteEither g >=> either (fail . show) pure

runWithAccess ::
  LogGraph -> Access -> Eff OnSQLite a -> IO (Either UserError a)
runWithAccess g access action = do
  writes <- newGraphWrites
  runEff
    . runErrorNoCallStack @UserError
    . ignoreWarnings @UserError
    . evalStateLocal (mkStdGen 0)
    . runRawGraphWith (pure g.directory) (SQLiteStore g) writes
    . retryingForBlobs g
    $ runGraphEditingSQLite g access action

-- | Run an action with a new SQLite graph open, which has its system nodes
withGraph :: (LogGraph -> IO a) -> IO a
withGraph action = withSystemTempDirectory "sqlite-graph" \dir -> do
  createLogGraph dir
  withLogGraph "ge test" (pure ()) dir \g -> do
    withTransaction g Writing id ensureSystemNodes
    action g

-- | What a refused action fails with
refusedWith :: LogGraph -> Eff OnSQLite a -> Text -> IO ()
refusedWith g action code = do
  result <- runOnSQLiteEither g action
  either (pack . show) (const "nothing") result
    `shouldSatisfy` (("(" <> code <> ")") `isSuffixOf`)

-- | How many operations the log has
operations :: LogGraph -> IO Int
operations g =
  query g.database "SELECT count(*) FROM change" [] >>= \case
    [[SQLInteger n]] -> pure (fromIntegral n)
    other -> fail (show other)

-- | The nodes 0 to 5 with their edges and data, as the effects read them
type GraphState =
  Map NID (Set (Connect LabelRef), Set (Connect LabelRef), Maybe ByteString)

graphState :: (Members [GraphMetadataEditing, GraphDataEditing] es) => Eff es GraphState
graphState = do
  nids <- filter (`elem` map smallNID [0 .. 5]) . toList <$> listNodes @LabelRef
  mapFromList <$> for nids \nid -> do
    n <- getNodeEdges @LabelRef nid Out Nothing
    m <- getNodeEdges @LabelRef nid In Nothing
    d <- getRawData nid
    pure (nid, (withoutSystem (maybe mempty (.incoming) m), maybe mempty (.outgoing) n, d))

-- | The edges that aren't the one to the origin in the hierarchy
withoutSystem :: Set (Connect LabelRef) -> Set (Connect LabelRef)
withoutSystem = setFromList . filter ((`elem` [la, lb]) . (.transition)) . toList

-- * Against the graph in memory

-- | A step of a random change to a graph, on a few nodes (0 is the origin,
-- which is never deleted) and labels
data Step
  = Touch Int
  | Delete Int
  | Insert Int LabelRef Int
  | Remove Int LabelRef Int
  | -- | of a node that is there and isn't the origin, as below
    Write Int ByteString
  | -- | of a node that is there
    DeleteData Int
  | -- | from a node to another, which need not be there
    Copy Int Int
  | -- | between two nodes, which need not be there
    Swap Int Int
  | Read Int
  | -- | of a node's edges in a direction, with one of the labels if labels are given
    ReadEdges Int Direction (Maybe [LabelRef])
  | ReadSize Int
  deriving stock (Eq, Show)

-- | What a step read
data Seen = SeenNode (Maybe (Node LabelRef ())) | SeenSize (Maybe Int)
  deriving stock (Eq, Show)

genStep :: Gen Step
genStep =
  frequency
    [ (2, Touch <$> nodeNumber),
      (2, Delete <$> choose (1, 5)),
      (5, Insert <$> nodeNumber <*> label <*> nodeNumber),
      (3, Remove <$> nodeNumber <*> label <*> nodeNumber),
      (2, Write <$> choose (1, 5) <*> elements ["", "x", "hello", "\0\255"]),
      (1, DeleteData <$> choose (1, 5)),
      (2, Copy <$> nodeNumber <*> choose (1, 5)),
      (2, Swap <$> choose (1, 5) <*> choose (1, 5)),
      (2, Read <$> nodeNumber),
      (3, ReadEdges <$> nodeNumber <*> elements [Out, In] <*> maybeOf (sublistOf [la, lb])),
      (1, ReadSize <$> nodeNumber)
    ]
  where
    maybeOf g = frequency [(1, pure Nothing), (2, Just <$> g)]
    nodeNumber = choose (0, 5)
    label = elements [la, lb]

-- | Run a step; what it read
runStep :: (Members [GraphMetadataEditing, GraphDataEditing] es) => Step -> Eff es [Seen]
runStep = \case
  Touch n -> touchNode @LabelRef (smallNID n) $> []
  Delete n -> deleteNode @LabelRef (smallNID n) $> []
  Insert a l b -> insertEdge (Edge (smallNID a) l (smallNID b)) $> []
  Remove a l b -> deleteEdge (Edge (smallNID a) l (smallNID b)) $> []
  Write n d -> ifThere n (writeRawData (smallNID n) d) $> []
  DeleteData n -> ifThere n (deleteRawData (smallNID n)) $> []
  Copy a b -> copyRawData (smallNID a) (smallNID b) $> []
  Swap a b -> swapRawData (smallNID a) (smallNID b) $> []
  Read n -> readEdges n Out Nothing
  ReadEdges n direction labels ->
    readEdges n direction (setFromList <$> labels)
  ReadSize n -> pure . SeenSize <$> getRawDataSize (smallNID n)
  where
    readEdges n direction labels =
      pure . SeenNode . fmap (\x -> x {incoming = withoutSystem x.incoming})
        <$> getNodeEdges @LabelRef (smallNID n) direction labels
    ifThere n = whenM (isJust <$> getNodeMetadata @LabelRef (smallNID n))

-- | The metadata of a graph with data, as 'runInMemoryGraphMetadataEditing'
-- keeps it: a node that it adds has no data, and one that it deletes has
-- none left.
metadataOfGraphWithData ::
  (State (Graph LabelRef (Maybe ByteString)) :> r) =>
  Eff (State (Graph LabelRef ()) : r) a ->
  Eff r a
metadataOfGraphWithData = interpret \_ -> \case
  Get -> gets @(Graph LabelRef (Maybe ByteString)) withoutData
  Put g -> modify (withDataOf g)
  State f -> state \old ->
    let (a, g) = f (withoutData old) in (a, withDataOf g old)
  -- only the deprecated StateM, as in runStateIORef
  _ -> error "metadataOfGraphWithData: use get and put instead of stateM"
  where
    withoutData :: Graph LabelRef (Maybe ByteString) -> Graph LabelRef ()
    withoutData = fmap (const ())
    withDataOf :: Graph LabelRef () -> Graph LabelRef (Maybe ByteString) -> Graph LabelRef (Maybe ByteString)
    withDataOf g old =
      Graph $
        Map.mapWithKey
          (\nid n -> n $> join (old ^? #nodeMap . ix nid . #augmentation))
          g.nodeMap

-- | The steps run in memory: what they read, and the graph that they leave
inMemory :: [Step] -> ([[Seen]], GraphState)
inMemory steps =
  runPureEff
    . evalStateLocal (insertNode (emptyNode nilNID) emptyGraph :: Graph LabelRef (Maybe ByteString))
    . runInMemoryGraphDataEditing @LabelRef
    . metadataOfGraphWithData
    . runInMemoryGraphMetadataEditing @LabelRef
    $ inject run'
  where
    run' :: Eff '[GraphMetadataEditing, GraphDataEditing] ([[Seen]], GraphState)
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
        [ Insert 1 la 2,
          Insert 1 lb 2,
          Insert 3 la 1,
          ReadEdges 1 Out (Just [la]),
          ReadEdges 1 Out (Just [la, lb]),
          ReadEdges 1 Out (Just []),
          ReadEdges 1 Out Nothing,
          ReadEdges 1 In (Just [la]),
          ReadEdges 1 In (Just [lb]),
          ReadEdges 1 In Nothing
        ]
    it "are none of a node that has edges only in the other direction" $
      same
        [ Insert 1 la 2,
          ReadEdges 2 Out Nothing,
          ReadEdges 2 Out (Just [la]),
          ReadEdges 1 In Nothing,
          ReadEdges 1 In (Just [la])
        ]
    it "are nothing of a node that isn't there" $
      same [ReadEdges 4 Out Nothing, ReadEdges 4 In (Just [la])]
    it "are what is there after a change" $
      same
        [ Insert 1 la 2,
          Delete 2,
          ReadEdges 1 Out (Just [la]),
          ReadEdges 2 In Nothing,
          Touch 2,
          ReadEdges 2 In Nothing
        ]

spec_dualizedOnSQLite :: Spec
spec_dualizedOnSQLite =
  it "reads a dualized node's edges in a direction as the reversed graph has them" $
    withGraph \g -> do
      runOnSQLite g do
        insertEdge @LabelRef (Edge n1 la n2)
        insertEdge @LabelRef (Edge n3 lb n1)
        insertEdge @LabelRef (Edge n1 lb n3)
      let reads =
            [ (n, direction, setFromList <$> (labels :: Maybe [LabelRef]))
            | n <- [n1, n2, n3, smallNID 4],
              direction <- [Out, In],
              labels <- [Nothing, Just [], Just [la], Just [lb], Just [la, lb]]
            ]
          dualized :: Eff (State IsDual : OnSQLite) a -> IO a
          dualized =
            runOnSQLite g
              . evalStateLocal (IsDual True)
              . dualizingGraphMetadataEditing @LabelRef
      seen <- dualized $ for reads \(n, direction, labels) ->
        (,)
          <$> getNodeEdges @LabelRef n direction labels
          <*> (fmap (edgesOfNode direction labels) <$> getNodeMetadata @LabelRef n)
      -- the same as the node read whole, dualized, has
      filter (uncurry (/=)) seen `shouldBe` []
      dualized (getNodeEdges @LabelRef n2 Out (Just (singletonSet la)))
        `shouldReturn` Just (Node n2 mempty (singletonSet (Connect la n1)) ())
      dualized (getNodeEdges @LabelRef n1 Out Nothing)
        `shouldReturn` Just (Node n1 mempty (singletonSet (Connect lb n3)) ())

-- * Transactions

spec_transactions :: Spec
spec_transactions = do
  it "deletes a node's edges and data with it" $ withGraph \g -> do
    runOnSQLite g do
      insertEdge (Edge n1 la n2)
      insertEdge (Edge n2 lb n2)
      insertEdge (Edge n3 lb n2)
      writeRawData n2 "data"
    runOnSQLite g (deleteNode @LabelRef n2)
    Map.delete nilNID
      <$> runOnSQLite g graphState
        `shouldReturn` mapFromList
          [(n1, (mempty, mempty, Nothing)), (n3, (mempty, mempty, Nothing))]
  it "is one operation, or none when it fails or only reads" $ withGraph \g -> do
    operations g `shouldReturn` 1
    runOnSQLite g do
      insertEdge (Edge n1 la n2)
      writeRawData n1 "before"
    operations g `shouldReturn` 2
    before <- runOnSQLite g graphState
    operations g `shouldReturn` 2
    result <- runOnSQLiteEither g do
      insertEdge (Edge n2 la n3)
      writeRawData n1 "after"
      throwText "failed part way"
    left show (void result) `shouldBe` Left "failed part way"
    runOnSQLite g graphState `shouldReturn` before
    operations g `shouldReturn` 2
  it "stores a blob between two runs of the transaction" $ withGraph \g -> do
    let big = Char8.replicate 2000 'b'
        stored = isJust <$> readBlob g.directory (contentHash big)
    runs <- newIORef []
    runOnSQLite g do
      writeRawData n1 big
      liftIO stored >>= \s -> modifyIORef runs (s :)
    reverse <$> readIORef runs `shouldReturn` [False, True]
    runOnSQLite g (getRawData n1) `shouldReturn` Just big
    runOnSQLite g (getRawDataSize n1) `shouldReturn` Just 2000
  it "copies and swaps data without reading blobs" $ withGraph \g -> do
    let big = Char8.replicate 2000 'b'
    runOnSQLite g do
      writeRawData n1 big
      writeRawData n2 "two"
      copyRawData n1 n3
      touchNode @LabelRef n3
      copyRawData n1 n3
      swapRawData n1 n2
    runOnSQLite g (traverse getRawData [n1, n2, n3])
      `shouldReturn` [Just "two", Just big, Just big]
  it "tells the contents of data apart without reading blobs" $ withGraph \g -> do
    let size = 20 * 1000 * 1000
        big = Char8.replicate size 'b'
        digest = contentHash big
    runOnSQLite g (writeRawData n1 big)
    allocated <- allocatedBy do
      contents <- runOnSQLite g (getDataContents n1)
      [(c.hash, c.size) | c <- contents] `shouldBe` [(Just digest, size)]
    allocated `shouldSatisfy` (< 5 * 1000 * 1000)
  it "quotes the start of a large text, which it reads to its end" $ withGraph \g -> do
    let -- characters of three bytes, which pieces of any even size cut
        euros = encodeUtf8 (replicate 100000 '€' :: Text)
        quoteOf bytes = do
          runOnSQLite g (writeRawData n1 bytes)
          quoted <- runOnSQLite g (getQuotedContents n1)
          pure [(q.start, q.isReadable) | q <- quoted]
    quoteOf euros `shouldReturn` [(Just (replicate 24 '€' <> "…"), True)]
    quoteOf ("a\n" <> euros) `shouldReturn` [(Just "a…", True)]
    -- a file with the line ends of Windows, a tab, and what would clear a terminal
    quoteOf "one\r\ntwo\r\n" `shouldReturn` [(Just "one…", True)]
    quoteOf "a\tb" `shouldReturn` [(Just "a b", True)]
    quoteOf "\ESC[2Ja" `shouldReturn` [(Just "\65533[2Ja", True)]
    quoteOf "a\0b" `shouldReturn` [(Nothing, True)]
    for_ ["\255", take 1 euros] \notText ->
      quoteOf (euros <> notText) `shouldReturn` [(Nothing, True)]
    writeFile (blobPath g.directory (contentHash (euros <> take 1 euros))) ("wrong" :: ByteString)
    map (.isReadable) <$> runOnSQLite g (getQuotedContents n1) `shouldReturn` [False]
  it "says that a node's data is damaged when its blob doesn't hold it" $ withGraph \g -> do
    let big = Char8.replicate 2000 'b'
        digest = contentHash big
    runOnSQLite g (writeRawData n1 big)
    writeFile (blobPath g.directory digest) ("wrong" :: ByteString)
    refusedWith g (getRawData n1) ("blob-damaged " <> hashHex digest)
    -- setting it again, by another run of the program, repairs the file
    withLogGraph "ge test" (pure ()) g.directory \again -> runOnSQLite again (writeRawData n1 big)
    runOnSQLite g (getRawData n1) `shouldReturn` Just big
  it "says that a node's data is damaged when the database has other bytes" $ withGraph \g -> do
    let digest = contentHash "right"
        bytesAre bytes = execute g.database "UPDATE data SET inline = ? WHERE hash = ?" [SQLBlob bytes, SQLBlob digest]
    runOnSQLite g (writeRawData n1 "right")
    bytesAre "wrong"
    refusedWith g (getRawData n1) ("inline-data-damaged " <> hashHex digest)
    bytesAre "right"
    runOnSQLite g (getRawData n1) `shouldReturn` Just "right"
  it "reads and copies a good version of a content when another one is damaged" $ withGraph \g -> do
    let digest = contentHash "right"
        addVersion inline = withTransaction g Writing id \tx -> do
          ensureNode tx n1
          act tx (SetData n1 (Content digest 5 inline) [])
    addVersion (Just "right")
    execute g.database "UPDATE data SET inline = ? WHERE n = ?" [SQLBlob "wrong", nidValue n1]
    addVersion (Just "right")
    runOnSQLite g (touchNode @LabelRef n2 >> copyRawData n1 n2)
    runOnSQLite g (traverse getRawData [n1, n2]) `shouldReturn` [Just "right", Just "right"]
  it "doesn't take a file for damaged data, since the file may be missing" $ withGraph \g -> do
    let digest = contentHash "right"
    withTransaction g Writing id \tx -> do
      ensureNode tx n1
      act tx (SetData n1 (Content digest 5 (Just "right")) [])
    execute g.database "UPDATE data SET inline = ? WHERE n = ?" [SQLBlob "wrong", nidValue n1]
    execute
      g.database
      "INSERT INTO data SELECT change, idx + 1, n, hash, size, NULL FROM data WHERE n = ?"
      [nidValue n1]
    refusedWith g (touchNode @LabelRef n2 >> copyRawData n1 n2) ("inline-data-damaged " <> hashHex digest)
  it "imports a folder in work that grows linearly" do
    -- the first import, and one that finds everything there
    let folder size =
          ImportedDirectory "f" noFileDates $
            [ImportedFile (tshow i) noFileDates (imported (encodeUtf8 (tshow i))) | i <- [1 .. size]]
        importing size =
          evalStateLocal (mkStdGen 0)
            . runErrorNoCallStack @Missing
            . runFreshNIDRandom
            . interpretTimeAsMonotonicIncreasingUnixTime
            . ignoreWarnings @UserError
            . withTypeTree
            $ addDirectories (folder size) nilNID
        work size = withGraph \g -> do
          first' <- allocatedBy (runOnSQLite g (importing size))
          again <- allocatedBy (runOnSQLite g (importing size))
          pure [first', again]
    small <- work (100 :: Int)
    large <- work (200 :: Int)
    zipWith (\s l -> fromIntegral l / fromIntegral s) small large
      `shouldSatisfy` all (< (3 :: Double))
  it "makes no change in a transaction that only reads" $ withGraph \g -> do
    result <- runWithAccess g Reading (touchNode @LabelRef n1)
    either show (const "nothing") result
      `shouldSatisfy` ("change-in-reading-transaction" `isInfixOf`)

-- * Labels

spec_labelsOnSQLite :: Spec
spec_labelsOnSQLite = do
  it "creates a plain label once, and counts those that it created" $ withGraph \g -> do
    (one, two, created) <- runOnSQLite g do
      one <- plainLabelFor "new"
      two <- plainLabelFor "new"
      _ <- plainLabelFor "tags"
      (one,two,) <$> createdPlainLabels
    (one == two, created) `shouldBe` (True, 1)
    runOnSQLite g (findLabels (ByText "new")) `shouldReturn` singletonSet one.nid
    runOnSQLite g createdPlainLabels `shouldReturn` 0
  it "asks the database for many labels at once" $ withGraph \g -> do
    labels <- runOnSQLite g $ for [1 .. 1000 :: Int] (fmap (.nid) . plainLabelFor . tshow)
    let tracing = setTrace g.database.database
        statementsFor reads = do
          count <- newIORef (0 :: Int)
          tracing (Just \_ -> modifyIORef' count (+ 1))
          runOnSQLite g (traverse_ (getLabelInfos . setFromList) reads) `finally` tracing Nothing
          readIORef count
    none <- statementsFor [[]]
    -- two for each 100, and none for what the transaction knows
    for_
      [ ([take 1 labels], 2),
        ([take 100 labels], 2),
        ([labels], 20),
        ([take 9 labels, take 10 labels, take 10 labels], 4)
      ]
      \(reads, more) -> statementsFor reads `shouldReturn` none + more
  it "finds a label by its id, and refuses another text with it" $ withGraph \g -> do
    label <- runOnSQLite g (plainLabelFor "caf\233")
    let found text n = runOnSQLite g (findLabels (ById text n))
    found Nothing label.nid `shouldReturn` singletonSet label.nid
    -- texts are compared in NFC
    found (Just "cafe\769") label.nid `shouldReturn` singletonSet label.nid
    found Nothing (smallNID 99) `shouldReturn` mempty
    refusedWith g (findLabels (ById (Just "tea") label.nid)) "label-has-other-text"
  it "finds what the index has under a text, beside the plain label" $ withGraph \g -> do
    key <- runOnSQLite g do
      key <- plainLabelFor "author"
      touchNode @LabelRef n1
      insertEdge (Edge labelsNID key n1)
      pure key
    runOnSQLite g (findLabels (ByText "author")) `shouldReturn` setFromList [key.nid, n1]
  it "knows when a node was created and changed" $ withGraph \g -> do
    runOnSQLite g (touchNode @LabelRef n1)
    before <- runOnSQLite g (getNodeTimes n1)
    before.created `shouldSatisfy` isJust
    -- two changes in one millisecond differ only in the counter of the clock,
    -- which these times leave out
    let laterThanBefore = do
          now <- getCurrentTime
          unless (Just now > (addUTCTime 0.001 <$> before.modified)) laterThanBefore
    laterThanBefore
    runOnSQLite g (writeRawData n1 "changed")
    after <- runOnSQLite g (getNodeTimes n1)
    after.created `shouldBe` before.created
    after.modified `shouldSatisfy` (> before.modified)

-- | A command notices a damaged row if it reads it, and then changes nothing.
-- One beside what it reads doesn't stop it.
spec_damagedRows :: Spec
spec_damagedRows = for_ edits \(name, edit) -> describe name do
  let withDamaged label sink check = withGraph \g -> do
        runOnSQLite g do
          a <- plainLabelFor "a"
          insertEdge (Edge nilNID a n1)
          touchNode @LabelRef n2
        [[SQLText a]] <- query g.database "SELECT l FROM edge WHERE o = ?" [nidValue n1]
        execute
          g.database
          "INSERT INTO edge VALUES (1, 999999, ?, ?, ?)"
          [nidValue nilNID, SQLText (fromMaybe a label), SQLText sink]
        before <- tables g
        result <- runOnSQLiteEither g (runFreshNIDRandom edit)
        isSame <- (== before) <$> tables g
        check result isSame
  it "is refused by a damaged row that it reads, and changes nothing" $
    withDamaged Nothing "damaged" \result isSame -> do
      either tshow (const "nothing") result `shouldSatisfy` ("invalid-database" `isInfixOf`)
      isSame `shouldBe` True
  it "isn't stopped by a damaged edge with another label" $
    withDamaged (Just "damaged") (nidRepresentation n1) \result isSame ->
      (either tshow (const "changed") result, isSame) `shouldBe` ("changed", False)
  where
    edits :: [(String, Eff (FreshNID : OnSQLite) ())]
    edits =
      [ ("rm", void (removeSelectedEdges nilNID [path| a/@000000000001 |])),
        ("mv", void (moveSelectedEdges nilNID n2 [path| a |])),
        ( "rn",
          do
            source <- expandedForOne (const (pure [path| a |]))
            destination <- expandedForOne (const (pure [path| b |]))
            relabelPath True nilNID source (UnderOne destination)
        ),
        ("mk", void (constructPath Nothing nilNID nilNID plainlyTyped [path| a/c |]))
      ]
    tables g =
      for ["edge", "node", "data", "change", "tombstone"] \table ->
        query g.database ("SELECT * FROM " <> table <> " ORDER BY 1, 2") []

spec_refusedOnSQLite :: Spec
spec_refusedOnSQLite = do
  it "refuses to change the data of system nodes, the origin included" $ withGraph \g -> do
    runOnSQLite g (touchNode @LabelRef n1)
    for_ [nilNID, tagsNID, memberLabelNID] \n -> do
      refusedWith g (writeRawData n "x") "system-node-data"
      refusedWith g (deleteRawData n) "system-node-data"
      refusedWith g (copyRawData n1 n) "system-node-data"
      refusedWith g (swapRawData n1 n) "system-node-data"
      refusedWith g (editingDataOutside n) "system-node-data"
    -- but the text of a label
    for_ (lookup "description" hierarchyLabels) \n ->
      runOnSQLite g (editingDataOutside n >> writeRawData n "note")
  it "refuses index entries that readers would not count" $ withGraph \g -> do
    plain <- runOnSQLite g do
      traverse_ (touchNode @LabelRef) [n1, n2]
      plainLabelFor "plain"
    refusedWith g (insertEdge (Edge labelsNID (labelRef n1) n2)) "index-key-not-plain"
    refusedWith g (insertEdge (Edge labelsNID plain plain.nid)) "index-plain-sink"
  it "refuses to change which nodes are plain labels by path" $ withGraph \g -> do
    plain <- runOnSQLite g (plainLabelFor "plain")
    refusedWith g (insertEdge (Edge plainLabelsNID la n1)) "plain-labels-by-path"
    refusedWith g (deleteEdge (Edge plainLabelsNID plain plain.nid)) "plain-labels-by-path"

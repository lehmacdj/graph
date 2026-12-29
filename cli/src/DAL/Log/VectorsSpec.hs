-- | The shared test vectors of the design to build, in
-- docs/storage-sync-vectors: the CLI must encode, decode and name operations,
-- read segments, merge changes and make new graphs exactly as GraphKit does.
module DAL.Log.VectorsSpec where

import DAL.Log.Database
  ( Access (..),
    LogGraph (..),
    connection,
    createLogGraph,
    schema,
    withLogGraph,
    withTransaction,
  )
import DAL.Log.Items
import DAL.Log.Labels (ensureSystemNodes, toNFC)
import DAL.Log.Operation
import DAL.Log.ReplaySpec (applyStored, logGivesTables)
import DAL.Log.Segment
import DAL.Log.Store
import DAL.Log.Versions (dataContents)
import DAL.SQLite.CBOR (decodeCBOR, encodeCBOR, encodeHead)
import DAL.SQLite.Database
  ( Connection,
    SQLData (..),
    Tag (..),
    closeDatabase,
    execute,
    executeScript,
    openConnection,
    query,
    tagValues,
  )
import DAL.SQLite.Operation (Hlc (..), nextHlc)
import Data.Aeson (Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteArray.Encoding (Base (Base16), convertFromBase)
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as L
import Data.Char (chr, ord)
import Data.Foldable qualified as Foldable
import Error.UserError
import Graph.Versions (DataContent (..))
import Models.Edge
import Models.NID
import MyPrelude hiding (at, bool, group, is, point)
import Numeric (readHex, showHex)
import System.Mem (getAllocationCounter)
import Utils.Testing hiding (edge, listOf)

-- | Operations and segments, docs/storage-sync-vectors/operations.json
test_logVectors :: IO TestTree
test_logVectors = do
  let vectorsFile = "../docs/storage-sync-vectors/operations.json"
      named o = testCase (either (const "?") unpack (at "name" o >>= text))
      group vectors name toTest = do
        found <- at (pack name) vectors >>= list >>= traverse object
        pure $ testGroup name [named o (either assertFailure id (toTest o)) | o <- found]
  readFile vectorsFile
    >>= either (fail . ((vectorsFile <> ": ") <>)) pure . \json -> do
      vectors <- eitherDecodeStrict json >>= object
      graph <- at "graph" vectors >>= object >>= at "id" >>= hex
      cap <- at "itemCap" vectors >>= integer
      testGroup "log vectors"
        <$> sequence
          [ pure (testCase "item cap" (toInteger itemCap @?= cap)),
            group vectors "operations" operationVector,
            group vectors "segments" (segmentVector graph)
          ]

spec_newerSegment :: Spec
spec_newerSegment = do
  let verdictOn = readSegment (replicate 16 1) (SegmentName (replicate 16 2) 1 1)
  it "reads only the version of a segment of another version" do
    verdictOn "\x82\x02\xff" `shouldBe` NewerSegment 2
    verdictOn "\x81\x00" `shouldBe` NewerSegment 0
    verdictOn "\x82\x1b\xff\xff\xff\xff\xff\xff\xff\xff" `shouldBe` NewerSegment maxBound
  it "takes a version only in its shortest form, in an array of a definite length" $
    for_ ["\x82\x18\x02\xff", "\x98\x02\x02\xff", "\x9f\x02\xff", "\x80", "\x82\x20\x00", ""] \bytes ->
      verdictOn bytes `shouldSatisfy` \case InvalidSegment _ -> True; _ -> False

spec_segmentSize :: Spec
spec_segmentSize =
  it "takes a segment of 4 GiB, and none that is larger" do
    let graph = replicate 16 1
        name = SegmentName (replicate 16 2) 1 1
        -- one operation, of zeros that share their memory
        holding size = encodeSegment graph name [L.take size (L.cycle (L.replicate 65536 0))]
        ofSize size = holding (size - (L.length (holding 65536) - 65536))
        limit = 4294967296
        -- (without the bytes, which a failure would print)
        verdictOn bytes = case readSegment graph name bytes of
          ValidSegment operations -> Right (map (verdictId . fst) operations)
          NewerSegment version -> Left (tshow version)
          InvalidSegment e -> Left e
    L.length (ofSize limit) `shouldBe` limit
    verdictOn (ofSize limit) `shouldBe` Right [Nothing]
    verdictOn (ofSize (limit + 1)) `shouldBe` Left "it is larger than 4 GiB"

spec_changesInAWindow :: Spec
spec_changesInAWindow =
  it "copies no window for each change of a segment" do
    let count = 2000
        items = mconcat (replicate count (Builder.toLazyByteString (encodeHead 2 10 <> Builder.byteString (replicate 10 0))))
        -- as readSegment takes its changes
        taken i
          | atEnd i = Just (0 :: Int)
          | otherwise = do
              (size, afterHead) <- join (either (const Nothing) Just (takeHead 2 i))
              (_, afterChange) <- takeSlice size afterHead
              (+ 1) <$> taken afterChange
    before <- evaluate (L.length items) >> getAllocationCounter
    evaluate (taken (input 10000 items)) `shouldReturn` Just count
    after <- getAllocationCounter
    -- a window for each would be 20 MB
    before - after `shouldSatisfy` (< 10000000)

-- | The ids of changes, docs/storage-sync-vectors/change-ids.json
test_changeIdVectors :: IO TestTree
test_changeIdVectors = do
  let vectorsFile = "../docs/storage-sync-vectors/change-ids.json"
      group vectors key toTest = do
        found <- at key vectors >>= list >>= traverse object
        testGroup (unpack key) <$> for found \o ->
          testCase <$> (unpack <$> (at "name" o >>= text)) <*> (at "change" o >>= hex >>= toTest o)
      idOf = verdictId . checkOperation
  readFile vectorsFile
    >>= either (fail . ((vectorsFile <> ": ") <>)) pure . \json -> do
      vectors <- eitherDecodeStrict json >>= object
      testGroup "change id vectors"
        <$> sequence
          [ group vectors "changeIds" \o change -> do
              expected <- at "id" o >>= hex
              pure do
                idOf (L.fromStrict change) @?= Just expected
                -- also where the bytes come in chunks
                idOf (L.fromChunks (map singleton (unpack change))) @?= Just expected
                -- and as a writer computes it
                for_ (snd (decodeOperation (L.fromStrict change))) \op ->
                  encodeOperation op @?= Right (expected, L.fromStrict change),
            group vectors "noId" \_ change ->
              pure $ idOf (L.fromStrict change) @?= Nothing,
            do
              segment <- at "changesOfASegment" vectors >>= object
              items <- at "items" segment >>= hex
              ids <- at "ids" segment >>= list >>= traverse optionalHex
              let device = replicate 16 1
                  graph = replicate 16 2
                  name = SegmentName device 1 1
                  -- the same segment with these changes
                  bytes = L.dropEnd 1 (encodeSegment graph name []) <> L.fromStrict items
              pure . testCase "changesOfASegment" $ case readSegment graph name bytes of
                ValidSegment changes -> map (verdictId . fst) changes @?= ids
                other -> assertFailure (show other)
          ]

-- | The deterministic CBOR and the clock,
-- docs/storage-sync-vectors/cbor-and-clocks.json. The CLI receives no
-- operations, so it has no rule for receiving a clock.
test_cborAndClockVectors :: IO TestTree
test_cborAndClockVectors = do
  let vectorsFile = "../docs/storage-sync-vectors/cbor-and-clocks.json"
      name o = either (const "?") unpack (at "name" o >>= text)
      group vectors key toTest = do
        found <- at key vectors >>= list >>= traverse object
        pure $
          testGroup
            (unpack key)
            [testCase (name o) (either assertFailure id t) | o <- found, Just t <- [toTest o]]
      isLocal o = (at "event" o >>= text) == Right "local"
  readFile vectorsFile
    >>= either (fail . ((vectorsFile <> ": ") <>)) pure . \json -> do
      vectors <- eitherDecodeStrict json >>= object
      testGroup "CBOR and clock vectors"
        <$> sequence
          [ group vectors "wellFormedCBOR" \o -> Just do
              bytes <- at "cbor" o >>= hex
              pure $ (encodeCBOR <$> decodeCBOR bytes) @?= Right bytes,
            group vectors "invalidCBOR" \o -> Just do
              bytes <- at "cbor" o >>= hex
              pure $ isLeft (decodeCBOR bytes) @? "decoded",
            group vectors "hlc" \o ->
              if isLocal o
                then Just do
                  state <- at "state" o >>= clock
                  now <- at "now" o >>= integer
                  expected <-
                    at "result" o >>= \case
                      String "refused" -> pure Nothing
                      v -> Just <$> clock v
                  pure $ nextHlc (fromInteger now) state @?= expected
                else Nothing
          ]

type JSONObject = KeyMap Value

operationVector :: JSONObject -> Reading Assertion
operationVector o = do
  (bytes, checkBytes) <- vectorBytes o
  outcome <- at "outcome" o >>= text
  name <- traverse hex (optionalAt "id" o)
  let verdict = checkOperation bytes
      unexpected = assertFailure ("expected " <> unpack outcome <> ", got " <> show verdict)
  ((checkBytes >> (verdictId verdict @?= name)) >>) <$> case (outcome, optionalAt "operation" o) of
    ("valid", Just structured) -> do
      op <- operation structured
      pure do
        snd (decodeOperation bytes) @?= Just op
        second Just <$> (swap <$> encodeOperation op) @?= Right (bytes, name)
    ("waits", _) -> do
      version <- at "version" o >>= integer
      pure case verdict of
        Waits _ (UnknownVersion v) -> toInteger v @?= version
        Waits {} -> version @?= 1
        _ -> unexpected
    ("invalid", _) -> pure case verdict of
      Invalid _ _ -> pure ()
      _ -> unexpected
    ("no-id", _) -> pure case verdict of
      NoId _ -> pure ()
      _ -> unexpected
    _ -> Left ("an unknown outcome: " <> unpack outcome)

segmentVector :: ByteString -> JSONObject -> Reading Assertion
segmentVector graph o = do
  (bytes, checkBytes) <- vectorBytes o
  outcome <- at "outcome" o >>= text
  name <-
    SegmentName <$> (at "device" o >>= hex) <*> (at "first" o >>= int64) <*> (at "last" o >>= int64)
  let verdict = readSegment graph name bytes
      unexpected = assertFailure ("expected " <> unpack outcome <> ", got " <> show verdict)
  (checkBytes >>) <$> case outcome of
    "valid" -> do
      checkOperations <- case optionalAt "manyOperations" o of
        Just v -> do
          many' <- object v
          expected <-
            (,,) <$> (at "count" many' >>= int64) <*> (at "length" many' >>= int64) <*> (at "idsSha256" many' >>= hex)
          pure \operations -> do
            let (count, size, _) = expected
                ids = concat (mapMaybe (verdictId . fst) operations)
            (fromIntegral (length operations), size, contentHash ids) @?= expected
            all ((== size) . L.length . snd) operations @? "not " <> show count <> " of the same length"
        Nothing -> do
          expected <-
            at "operations" o >>= list >>= traverse \v -> do
              op <- object v
              (,,) <$> (at "length" op >>= int64) <*> (at "sha256" op >>= hex) <*> (at "id" op >>= optionalHex)
          pure \operations ->
            [(L.length op, contentHash (toStrict op), verdictId v) | (v, op) <- operations] @?= expected
      pure case verdict of
        ValidSegment operations -> do
          checkOperations operations
          encodeSegment graph name (map snd operations) @?= bytes
        _ -> unexpected
    "invalid" -> pure case verdict of
      InvalidSegment _ -> pure ()
      _ -> unexpected
    "newer-version" -> pure case verdict of
      NewerSegment _ -> pure ()
      _ -> unexpected
    _ -> Left ("an unknown outcome: " <> unpack outcome)

-- | The normalization of label texts, docs/storage-sync-vectors/label-texts.json
test_labelTextVectors :: IO TestTree
test_labelTextVectors = do
  let vectorsFile = "../docs/storage-sync-vectors/label-texts.json"
      points :: Text -> Text
      points = unwords . map (\c -> pack (showHex (ord c) "")) . unpack
      check o = do
        name <- at "name" o >>= text
        given <- at "text" o >>= text
        nfc <- at "nfc" o >>= text
        characters <- for (words given) \point -> case readHex (unpack point) of
          [(n, "")] -> Right (chr n)
          _ -> Left ("not a code point: " <> unpack point)
        pure $ testCase (unpack name) do
          let normalized = toNFC (pack characters)
          points normalized @?= nfc
          points (toNFC normalized) @?= nfc
  readFile vectorsFile
    >>= either (fail . ((vectorsFile <> ": ") <>)) (pure . testGroup "label text vectors")
      . \json ->
        eitherDecodeStrict json >>= object >>= at "normalization" >>= list >>= traverse (object >=> check)

-- | What sets of changes amount to, docs/storage-sync-vectors/merge.json
test_mergeVectors :: IO TestTree
test_mergeVectors = do
  let vectorsFile = "../docs/storage-sync-vectors/merge.json"
  readFile vectorsFile
    >>= either (fail . ((vectorsFile <> ": ") <>)) (pure . testGroup "merge vectors")
      . \json -> do
        vectors <- eitherDecodeStrict json >>= object >>= at "vectors" >>= list >>= traverse object
        (<>) <$> traverse mergeVector vectors <*> (catMaybes <$> traverse conflictOrder vectors)

mergeVector :: JSONObject -> Reading TestTree
mergeVector o = do
  name <- at "name" o >>= text
  changes <- listOf "changes" changeIn
  edges <- listOf "edges" \e -> (,) <$> tagIn e <*> edgeIn e
  nodeTags <- listOf "nodeTags" \n -> (,) <$> tagIn n <*> nidIn "node" n
  versions <- listOf "versions" \v -> do
    digest <- at "hash" v >>= optionalHex
    size <- traverse int64 (optionalAt "size" v >>= \s -> s <$ guard (s /= Null))
    (,) <$> nidIn "node" v <*> ((,digest,size) <$> tagIn v)
  values <- byNode "values" (list >=> fmap (setOf . map Just) . traverse optionalHex)
  nodes <- at "nodes" o >>= list >>= fmap setOf . traverse (fmap unsafeNID . text)
  tombstones <- at "tombstones" o >>= list >>= traverse otherTag
  times <- byNode "times" $ object >=> \t -> NodeTimes <$> timeIn "created" t <*> timeIn "modified" t
  -- what each set-data says, by its tag
  let contents =
        mapFromList
          [ (TagOf change i, content)
          | (change, _, bytes) <- changes,
            (i, SetData _ content _) <- zip [0 ..] (operationActions bytes)
          ] ::
          Map LogTag Content
  pure . testCase (unpack name) $ for_ (ordersOf changes) \order ->
    bracket (openConnection ":memory:") closeDatabase \conn -> do
      executeScript conn schema
      traverse_ (receive conn) order
      ids <- mapFromList <$> (query conn "SELECT n, id FROM change" [] >>= traverse numbered)
      let tagOf (Tag n i) = maybe (fail "a tag of no change") (pure . (`TagOf` i)) (lookup n (ids :: Map Int64 ByteString))
          -- the rows of a table, after the tag
          rowsOf table columns =
            query conn ("SELECT change, idx" <> columns <> " FROM " <> table) [] >>= traverse \case
              SQLInteger n : SQLInteger i : row -> (,) <$> tagOf (Tag n i) <*> traverse toNID row
              row -> fail (show row)
          is :: (Eq a, Show a) => String -> a -> IO a -> Assertion
          is what expected found = found >>= assertEqual what expected
          touched = setOf (keys times)
      is "edges" (setOf [(t, [e.source, e.transition, e.sink]) | (t, e) <- edges]) $
        setOf <$> rowsOf "edge" ", s, l, o"
      is "node tags" (setOf [(t, [n]) | (t, n) <- nodeTags]) $ setOf <$> rowsOf "node" ", n"
      is "tombstones" (setOf [(t, []) | t <- tombstones]) $ setOf <$> rowsOf "tombstone" ""
      is "nodes" nodes $ allNodes conn
      is "nodes with times" touched $
        query conn "SELECT n FROM node_time" [] >>= fmap setOf . traverse toNID . concat
      is "number of versions" (length versions) $ length <$> rowsOf "data" ", n"
      for_ (nodes <> touched) \n -> do
        let about what = what <> " of " <> show n
        is (about "existence") (n `member` nodes) $ nodeExists conn n
        -- in their order, which is the same on every device
        is (about "versions") [v | (n', v) <- versions, n' == n] $
          dataVersions conn n >>= traverse \v ->
            (,contentDigest v.content,contentSize v.content) <$> tagOf v.tag
        -- also the bytes that a version carries, which only some do
        is (about "contents") [lookup t contents | (n', (t, _, _)) <- versions, n' == n] $
          map (Just . (.content)) <$> dataVersions conn n
        is (about "values") (lookup n values) $
          nodeData conn n <&> \case
            NoData -> Nothing
            HasData content -> Just (setOf [Just (contentDigest content)])
            Conflict vs -> Just (setOf (map (Just . contentDigest . (.content)) vs))
        is (about "times") (lookup n times) $ nodeTimes conn n
  where
    listOf :: Text -> (JSONObject -> Reading a) -> Reading [a]
    listOf key f = at key o >>= list >>= traverse (object >=> f)
    byNode :: Text -> (Value -> Reading a) -> Reading (Map NID a)
    byNode key f =
      at key o >>= object >>= \m ->
        mapFromList <$> for (KeyMap.toList m) \(n, v) -> (unsafeNID (Key.toText n),) <$> f v
    tagIn = at "tag" >=> otherTag
    otherTag =
      list >=> \case
        [change, i] -> TagOf <$> hex change <*> int64 i
        other -> Left ("not a tag: " <> show other)
    timeIn key t =
      at key t >>= \case
        Null -> Right Nothing
        v -> Just <$> clock v
    contentSize = \case
      Deleted -> Nothing
      Content _ size _ -> Just size
    numbered = \case
      [SQLInteger n, SQLBlob name] -> pure (n, name)
      row -> fail (show row)
    setOf :: (Ord a) => [a] -> Set a
    setOf = setFromList

-- | In which order a command lists the contents of nodes in conflict, if there
-- are any
conflictOrder :: JSONObject -> Reading (Maybe TestTree)
conflictOrder o = do
  name <- at "name" o >>= text
  changes <- at "changes" o >>= list >>= traverse (object >=> changeIn)
  values <- at "values" o >>= contentsByNode
  conflicts <- maybe (pure mempty) contentsByNode (optionalAt "conflicts" o)
  unless (keys conflicts == [n | (n, contents) <- mapToList values, length contents > 1]) $
    Left (unpack name <> " doesn't give the order of each conflict")
  pure . (<$ guard (not (null conflicts))) . testCase (unpack name <> " in order") . for_ (ordersOf changes) $ \order ->
    withSystemTempDirectory "conflict-order" \dir -> do
      createLogGraph dir
      withLogGraph "ge test" (pure ()) dir \g -> do
        executeScript g.database "BEGIN"
        traverse_ (receive g.database) order
        executeScript g.database "COMMIT"
        for_ (mapToList conflicts) \(n, expected) -> do
          contents <- withTransaction g Reading id \tx -> dataContents tx (unsafeNID n)
          [c.hash | c <- contents] @?= expected
      logGivesTables dir
  where
    contentsByNode = object >=> traverse (list >=> traverse optionalHex) . KeyMap.toMapText

-- | Which tags a writer may list, docs/storage-sync-vectors/writer-tags.json
test_writerTagVectors :: IO TestTree
test_writerTagVectors = do
  let vectorsFile = "../docs/storage-sync-vectors/writer-tags.json"
  readFile vectorsFile
    >>= either (fail . ((vectorsFile <> ": ") <>)) (pure . testGroup "writer tag vectors")
      . \json -> do
        vectors <- eitherDecodeStrict json >>= object
        changes <- at "changes" vectors >>= list >>= traverse (object >=> changeIn)
        at "cases" vectors >>= list >>= traverse (object >=> writerTagVector changes)

writerTagVector :: [(ByteString, Text, LByteString)] -> JSONObject -> Reading TestTree
writerTagVector changes o = do
  name <- at "name" o >>= text
  outcome <- at "outcome" o >>= text
  change@(_, _, bytes) <- at "change" o >>= object >>= changeIn
  pure . testCase (unpack name) . withSystemTempDirectory "writer-tags" $ \dir -> do
    createLogGraph dir
    withLogGraph "ge test" (pure ()) dir \g -> do
      let conn = g.database
          tables =
            for ["change", "edge", "node", "data", "tombstone", "node_time", "meta"] \table ->
              query conn ("SELECT * FROM " <> table) []
          actions = operationActions bytes
      executeScript conn "BEGIN"
      traverse_ (receive conn) changes
      others <- for [name' | action' <- actions, TagOf name' _ <- Foldable.toList action'] \name' ->
        (name',) <$> numberOf conn name'
      executeScript conn "COMMIT"
      before <- tables
      let own = fromIntegral (length (headEx before)) + 1
          local = \case
            OwnTag i -> Tag own i
            TagOf name' i -> Tag (fromMaybe 0 (lookup name' others)) i
      written <- try . withTransaction g Writing id $ \tx ->
        traverse_ (act tx . fmap local) actions
      case (outcome, written) of
        ("refused", Left (e :: UserError)) -> do
          show e `shouldSatisfy` ("(wrote-wrong-tag: " `isInfixOf`)
          tables `shouldReturn` before
        ("written", Right ()) ->
          length . headEx <$> tables `shouldReturn` fromIntegral own
        _ -> assertFailure ("expected " <> unpack outcome <> ", got " <> show written)
      -- another device's change isn't checked
      receive conn change
      for_ [local t | action' <- actions, t@TagOf {} <- Foldable.toList action'] \t ->
        for_ ["edge", "node", "data"] \table ->
          query conn ("SELECT 1 FROM " <> table <> " WHERE change = ? AND idx = ?") (tagValues t)
            `shouldReturn` []

-- | A change of the vectors: its id, what a reader must make of it, and its
-- bytes
changeIn :: JSONObject -> Reading (ByteString, Text, LByteString)
changeIn c =
  (,,) <$> (at "id" c >>= hex) <*> (at "outcome" c >>= text) <*> (L.fromStrict <$> (at "cbor" c >>= hex))

-- | The order given, reversed, by id, turned by half, and every other one
-- first
ordersOf :: (Ord a) => [(a, b, c)] -> [[(a, b, c)]]
ordersOf changes =
  [ changes,
    reverse changes,
    sortOn (\(name, _, _) -> name) changes,
    uncurry (flip (<>)) (splitAt (length changes `div` 2) changes),
    [c | (i, c) <- numbered, odd i] <> [c | (i, c) <- numbered, even i]
  ]
  where
    numbered = zip [0 :: Int ..] changes

-- | Store a change and apply it, as the sync engine does with one that it
-- receives, given its id and what a reader must make of it
receive :: Connection -> (ByteString, Text, LByteString) -> IO ()
receive conn (name, outcome, bytes) = do
  number <- numberOf conn name
  let settle :: Int64 -> IO ()
      settle state =
        execute
          conn
          "UPDATE change SET state = ?, length = ?, bytes = ? WHERE n = ?"
          [SQLInteger state, SQLInteger (L.length bytes), SQLBlob (toStrict bytes), SQLInteger number]
  case (outcome, checkOperation bytes) of
    ("valid", Valid found Header {device, previous, hlc = Hlc wall counter}) | found == name -> do
      for_ (operationActions bytes) . traverse $ \case
        TagOf other _ -> void (numberOf conn other)
        OwnTag _ -> pure ()
      previousNumber <- traverse (numberOf conn) previous
      execute
        conn
        "UPDATE change SET previous = ?, device = ?, hlc_wall = ?, hlc_counter = ? WHERE n = ?"
        [maybe SQLNull SQLInteger previousNumber, SQLBlob device, SQLInteger wall, SQLInteger counter, SQLInteger number]
      settle 1
      applyStored conn number
    ("waits", Waits found _) | found == name -> settle 2
    ("invalid", Invalid found _) | found == name -> do
      settle 4
      -- its tags never exist
      execute conn "DELETE FROM tombstone WHERE change = ?" [SQLInteger number]
    (_, verdict) -> assertFailure ("expected " <> unpack outcome <> ", got " <> show verdict)

-- | The number of the change with this id. One that isn't known yet gets a row
-- that only names it, by a plain INSERT, since an upsert would use up a number.
numberOf :: Connection -> ByteString -> IO Int64
numberOf conn name =
  query conn "SELECT n FROM change WHERE id = ?" [SQLBlob name] >>= \case
    [] -> query conn "INSERT INTO change (id, state, not_sent) VALUES (?, 0, 0) RETURNING n" [SQLBlob name] >>= one
    rows -> one rows
  where
    one = \case
      [[SQLInteger n]] -> pure n
      rows -> fail (show rows)

-- | What a new graph holds, docs/storage-sync-vectors/system-nodes.json, which
-- doesn't come from the table that ge reads
test_systemNodeVectors :: IO TestTree
test_systemNodeVectors = do
  let vectorsFile = "../docs/storage-sync-vectors/system-nodes.json"
  readFile vectorsFile
    >>= either (fail . ((vectorsFile <> ": ") <>)) pure . \json -> do
      vectors <- eitherDecodeStrict json >>= object
      nodes <- at "nodes" vectors >>= list >>= traverse (fmap unsafeNID . text)
      edges <- at "edges" vectors >>= list >>= traverse (object >=> edgeIn)
      texts <- at "texts" vectors >>= object >>= traverse text . KeyMap.toMapText
      pure . testCase "system nodes of a new graph" $
        withSystemTempDirectory "system-nodes" \dir -> do
          createLogGraph dir
          withLogGraph "ge test" (pure ()) dir \g -> withTransaction g Writing id \tx -> do
            ensureSystemNodes tx
            let conn = connection tx
            found <- allNodes conn
            found @?= setFromList nodes
            allEdges conn >>= (@?= setFromList edges)
            withText <- for (toList found) \n -> (nidRepresentation n,) <$> nodeData conn n
            [(n, content) | (n, content) <- withText, content /= NoData]
              @?= [(n, HasData (inlineContent (encodeUtf8 t))) | (n, t) <- mapToList texts]

-- * Reading the vectors

-- | The bytes of a vector, and a check of their length and hash if they are
-- given in pieces
vectorBytes :: JSONObject -> Reading (LByteString, Assertion)
vectorBytes o = case optionalAt "cbor" o of
  Just v -> (,pure ()) . L.fromStrict <$> hex v
  Nothing -> do
    bytes <- mconcat <$> (at "pieces" o >>= list >>= traverse (object >=> piece))
    size <- at "length" o >>= int64
    digest <- at "sha256" o >>= hex
    -- in one chunk: millions of small ones make every garbage collection slow
    pure (L.fromStrict (toStrict bytes), (L.length bytes, contentHash (toStrict bytes)) @?= (size, digest))
  where
    piece p
      | Just v <- optionalAt "hex" p = L.fromStrict <$> hex v
      | Just v <- optionalAt "patternLength" p = L.fromStrict . patternOf <$> int64 v
      | Just v <- optionalAt "numbersBelow" p = do
          below <- int64 v
          before <- Builder.byteString <$> (at "before" p >>= hex)
          after <- Builder.byteString <$> (at "after" p >>= hex)
          pure . Builder.toLazyByteString $
            foldMap (\n -> before <> Builder.int64BE n <> after) [0 .. below - 1]
      | otherwise = do
          unit <- at "repeat" p >>= hex
          count <- at "count" p >>= int64
          pure (L.take (fromIntegral (length unit) * count) (L.cycle (L.fromStrict unit)))

-- | Bytes of which byte i is i mod 251
patternOf :: Int64 -> ByteString
patternOf size = toStrict (L.take size (L.cycle (L.pack [0 .. 250])))

operation :: Value -> Reading Operation
operation v = do
  o <- object v
  device <- at "device" o >>= hex
  previous <- at "previous" o >>= optionalHex
  random <- at "random" o >>= hex
  program <- at "program" o >>= text
  zone <- fromInteger <$> (at "zone" o >>= integer)
  hlc <- Hlc <$> (at "wall" o >>= int64) <*> (at "counter" o >>= int64)
  isImport <- at "import" o >>= bool
  actions <- at "actions" o >>= list >>= traverse (object >=> action)
  pure Operation {..}

action :: JSONObject -> Reading (Action LogTag)
action o =
  at "kind" o >>= integer >>= \case
    1 -> AddEdge <$> edge
    2 -> RemoveEdge <$> edge <*> tags "removed"
    3 ->
      AddNode
        <$> nid "node"
        <*> traverse clock (optionalAt "created" o)
        <*> traverse int64 (optionalAt "fileModified" o)
    4 -> RemoveNode <$> nid "node" <*> tags "removed"
    5 -> SetData <$> nid "node" <*> content <*> tags "replaces"
    kind -> Left ("an unknown kind: " <> show kind)
  where
    nid key = nidIn key o
    edge = edgeIn o
    tags key = at key o >>= list >>= traverse tag
    tag = \case
      Array a | [change, i] <- toList a -> TagOf <$> hex change <*> int64 i
      i -> OwnTag <$> int64 i
    content =
      at "hash" o >>= \case
        Null -> Right Deleted
        digest -> Content <$> hex digest <*> (at "size" o >>= int64) <*> inline
    inline = case (optionalAt "inline" o, optionalAt "inlinePatternLength" o) of
      (Just v, _) -> Just <$> hex v
      (_, Just v) -> Just . patternOf <$> int64 v
      _ -> Right Nothing

nidIn :: Text -> JSONObject -> Reading NID
nidIn key o = unsafeNID <$> (at key o >>= text)

edgeIn :: JSONObject -> Reading (Edge NID)
edgeIn o = Edge <$> nidIn "source" o <*> nidIn "label" o <*> nidIn "sink" o

-- * Reading JSON

type Reading = Either String

object :: Value -> Reading (KeyMap.KeyMap Value)
object = \case
  Object o -> Right o
  other -> Left ("not an object: " <> show other)

at :: Text -> KeyMap.KeyMap Value -> Reading Value
at key o = KeyMap.lookup (Key.fromText key) o `onNothing` Left ("no " <> unpack key)

optionalAt :: Text -> KeyMap.KeyMap Value -> Maybe Value
optionalAt key = KeyMap.lookup (Key.fromText key)

list :: Value -> Reading [Value]
list = \case
  Array a -> Right (toList a)
  other -> Left ("not an array: " <> show other)

text :: Value -> Reading Text
text = \case
  String t -> Right t
  other -> Left ("not a string: " <> show other)

bool :: Value -> Reading Bool
bool = \case
  Bool b -> Right b
  other -> Left ("not a boolean: " <> show other)

-- | An integer, read exactly
integer :: Value -> Reading Integer
integer = \case
  Number n
    | (i, 0) <- properFraction n -> Right i
  other -> Left ("not an integer: " <> show other)

int64 :: Value -> Reading Int64
int64 v = do
  i <- integer v
  unless (toInteger (fromInteger i :: Int64) == i) $
    Left ("an integer that doesn't fit 64 bits: " <> show i)
  pure (fromInteger i)

hex :: Value -> Reading ByteString
hex = text >=> convertFromBase Base16 . encodeUtf8

optionalHex :: Value -> Reading (Maybe ByteString)
optionalHex = \case
  Null -> Right Nothing
  v -> Just <$> hex v

clock :: Value -> Reading Hlc
clock =
  list >=> \case
    [wall, counter] -> Hlc <$> int64 wall <*> int64 counter
    other -> Left ("not a clock: " <> show other)

-- | The CLI opens databases that GraphKit wrote: the fixtures in
-- docs/storage-sync-vectors/fixtures/graphkit (see its README), made by
-- generate-graphkit.sh. @graphkit/synced@ is a device A whose sync engine
-- applied operations of devices B, C, D and E (some deferred, one kept as
-- decoded in part, one invalid), uploaded A's first operations (recording
-- @uploaded_key@), keeps every blob downloaded (@pin_all@) and pinned one,
-- and has three operations of A to upload; @graphkit/new-identity@ is a
-- copy of it in which GraphKit took a new identity. These check what ge
-- reads of them, warns of, writes to them, and how it takes a new identity
-- in a copy.
module DAL.SQLite.FixturesSpec where

import DAL.Interpreters.SQLiteGraphEditing (readingSQLiteGraph)
import DAL.Interpreters.SQLiteGraphEditingSpec
  ( readOnSQLite,
    readOnSQLiteEither,
    runOnSQLite,
  )
import DAL.SQLite.Blobs
import DAL.SQLite.Database
import DAL.SQLite.Operation
import DAL.SQLite.Store qualified as Store
import DAL.SQLite.Sync
import DAL.SQLite.SyncSpec (settlesTo)
import Data.ByteString.Builder (byteStringHex, toLazyByteString)
import Error.UserError
import Graph.GraphDataEditing
import Graph.GraphMetadataEditing
import Models.Connect
import Models.Edge
import Models.NID (NID, nilNID, unsafeNID)
import Models.Node
import MyPrelude
import Utils.Testing
import Utils.Testing.SyncEngine
import Utils.Testing.TempGraph

-- | Where the fixtures are, from the directory the tests run in (@cli@)
fixturesDirectory :: FilePath
fixturesDirectory = "../docs/storage-sync-vectors/fixtures"

-- | Run an action with a copy of the fixture's graph directory: opening a
-- database writes (the WAL, the copy marker), and the fixture must stay as
-- it is. The copy's database has another inode than its copy marker
-- records, so it is a copy, which takes a new identity before it writes.
withFixtureCopy :: FilePath -> (FilePath -> IO a) -> IO a
withFixtureCopy name action = do
  let source = fixturesDirectory </> name
  present <- isSQLiteGraph source
  unless present . fail $
    "the fixture "
      <> source
      <> " is missing (see docs/storage-sync-vectors/fixtures/README.md)"
  withTempGraph (Just source) action

-- | 'withFixtureCopy' of the original database: its copy marker is the
-- copy's, as if the program that wrote it had written it there
withFixtureOriginal :: FilePath -> (SQLiteGraph -> IO a) -> IO a
withFixtureOriginal name action = withFixtureCopy name \dir -> do
  marker <- currentCopyMarker dir
  withSQLiteGraph False dir \g -> do
    execute
      g.connection
      "UPDATE meta SET value = ? WHERE key = 'copy_marker'"
      [SQLBlob marker]
    action g

-- | The rows of a query, each value as text: integers in decimal, text as it
-- is, blobs as @x'<hex>'@ and NULL as @NULL@
queryText :: SQLiteGraph -> Text -> IO [[Text]]
queryText g sql = map (map render) <$> query g.connection sql []
  where
    render = \case
      SQLInteger i -> tshow i
      SQLText t -> t
      SQLBlob b -> "x'" <> hex b <> "'"
      SQLNull -> "NULL"
      SQLFloat d -> tshow d

hex :: ByteString -> Text
hex = decodeUtf8 . toStrict . toLazyByteString . byteStringHex

-- | Every row of every table of schema version 1, as @table|value|…@
-- lines (values as 'queryText' gives them), sorted, without the @meta@
-- rows named; each device given is written as its name wherever it occurs
-- (in id columns and inside encodings), so that databases that differ only
-- in a random device id dump the same.
dumpDatabase :: SQLiteGraph -> [Text] -> [(ByteString, Text)] -> IO [Text]
dumpDatabase g exceptMeta devices = fmap (sort . concat) . for tables $ \table -> do
  rows <- queryText g ("SELECT * FROM " <> table)
  pure
    [ foldr (\(d, name) -> replaceSeq (hex d) name) line devices
    | row <- rows,
      table /= "meta" || all (`notElem` exceptMeta) (take 1 row),
      let line = intercalate "|" (table : row)
    ]
  where
    tables =
      [ "meta",
        "op",
        "version_vector",
        "edge",
        "node",
        "tombstone",
        "data",
        "deferred",
        "sync_state",
        "blob_want"
      ]

deviceOf :: SQLiteGraph -> IO ByteString
deviceOf g =
  metaValue g.connection "device_id" >>= \case
    SQLBlob d -> pure d
    other -> fail ("no device id: " <> show other)

-- | The node that the edge from the origin with this label leads to (the
-- fixture's scenario makes each such label once)
target :: SQLiteGraph -> Text -> IO NID
target g label = do
  origin <- readOnSQLite g (getNodeMetadata @Text nilNID)
  case [c.node | Just n <- [origin], c <- toList n.outgoing, c.transition == label] of
    [nid] -> pure nid
    other -> fail ("the origin's edges " <> show label <> ": " <> show other)

-- | The NID of the fixture's scenario named so: the name padded with zeros
-- to 12 characters, as GraphKit's tests make them
named :: Text -> NID
named name = unsafeNID (name <> replicate (12 - length name) '0')

-- | The operations in @op@ of the device, each decoded, with its row's seq
-- and whether the row says it was decoded fully
opRows :: SQLiteGraph -> ByteString -> IO [(Int64, Decoded, ByteString, Int64)]
opRows g device =
  query
    g.connection
    "SELECT seq, bytes, fully_decoded FROM op WHERE device = ? ORDER BY seq"
    [SQLBlob device]
    >>= traverse \case
      [SQLInteger s, SQLBlob b, SQLInteger f] -> pure (s, decodeOperation b, b, f)
      row -> fail ("a row of op: " <> show row)

syncValue :: SQLiteGraph -> Text -> IO [[Text]]
syncValue g key =
  queryText g ("SELECT value FROM sync_state WHERE key = '" <> key <> "'")

spec_graphKitSynced :: Spec
spec_graphKitSynced = do
  let origin = nilNID
  it "reads the edges, nodes and data that the engine applied" $
    withFixtureOriginal "graphkit/synced" \g -> do
      Just originNode <- readOnSQLite g (getNodeMetadata @Text origin)
      setFromList (toList originNode.outgoing)
        `shouldBe` setFromList @(Set (Connect Text))
          [ Connect "caf\x00E9" (named "cafeNFC"),
            Connect "cafe\x0301" (named "cafeNFD"),
            Connect "lost" (named "lost"),
            Connect "from-a" (named "nodeA"),
            -- deferred for clock drift, then applied
            Connect "from-d" (named "nodeD"),
            -- not uploaded yet; A removed B's from-b, and C's from-c is
            -- deferred
            Connect "pending" (named "pending")
          ]
      nodes <- readingSQLiteGraph g Store.allNodes
      -- the known action of E's operation that was decoded in part applies
      named "nodeE" `member` nodes `shouldBe` True
      -- what waits in deferred is not applied
      named "nodeC" `member` nodes `shouldBe` False
      named "behind" `member` nodes `shouldBe` False
      -- deleted by B, with its data
      named "deleted" `member` nodes `shouldBe` False
      readOnSQLite g (getRawData (named "shared")) `shouldReturn` Just "A's version"
      readOnSQLite g (getRawData (named "nodeB")) `shouldReturn` Just "written by B"
      readOnSQLite g (getRawData (named "pending")) `shouldReturn` Just "not uploaded"
      -- the lost blob isn't on the device, and no sync service runs
      result <- readOnSQLiteEither g (getRawData (named "lost"))
      left show result
        `shouldSatisfy` either ("(sync-service-not-running " `isInfixOf`) (const False)

  it "decodes every operation it kept or deferred, and encodes it to its bytes" $
    withFixtureOriginal "graphkit/synced" \g -> do
      rows <-
        query
          g.connection
          "SELECT device, seq, bytes FROM op UNION ALL\
          \ SELECT device, seq, bytes FROM deferred"
          []
      length rows `shouldBe` 7
      for_ rows \case
        [SQLBlob d, SQLInteger s, SQLBlob b] -> case decodeOperation b of
          Version1 op -> do
            (op.device, op.seqNumber) `shouldBe` (d, s)
            encodeOperation op `shouldBe` b
          OtherVersion v d' s' -> (v, d', s') `shouldBe` (2, d, s)
          other -> expectationFailure ("not an operation: " <> show other)
        row -> expectationFailure ("a row: " <> show row)
      device <- deviceOf g
      own <- opRows g device
      map (\(s, _, _, f) -> (s, f)) own `shouldBe` [(3, 1), (4, 1), (5, 1)]
      kept <- query g.connection "SELECT seq FROM op WHERE fully_decoded = 0" []
      kept `shouldBe` [[SQLInteger 1]]

  it "warns that changes wait, of the clock and of the engine's notices" $
    withFixtureOriginal "graphkit/synced" \g -> do
      warnings <- syncWarnings g
      take 3 warnings
        `shouldBe` [ "warning: the sync service isn't running, so changes to this"
                       <> " graph aren't uploaded (sync-service-not-running); 3"
                       <> " changes are waiting to be uploaded; ge sync status"
                       <> " says why",
                     "warning: this device's clock is 45 seconds ahead of the sync"
                       <> " storage's, so changes made here and elsewhere may be"
                       <> " ordered wrongly or wait until the clocks agree; check"
                       <> " the date and time settings (clock-offset 45000 ms)",
                     "warning: the sync service received 1 change from other"
                       <> " devices that it couldn't read and skipped"
                       <> " (invalid-operations 1)"
                   ]
      drop 3 warnings `shouldSatisfy` \case
        [notice, dismiss] ->
          "warning: the sync service noted: invalid operation: " `isPrefixOf` notice
            && "is not a NID; it was applied as an empty operation (sync-notice)"
              `isSuffixOf` notice
            && "warning: ge sync dismiss " `isPrefixOf` dismiss
        _ -> False

  it "writes its operations after the engine's, under the device's id" $
    withFixtureOriginal "graphkit/synced" \g -> do
      device <- deviceOf g
      [[SQLInteger wall, SQLInteger counter]] <-
        query
          g.connection
          "SELECT (SELECT value FROM meta WHERE key = 'hlc_wall'),\
          \ (SELECT value FROM meta WHERE key = 'hlc_counter')"
          []
      let engineRows =
            (<>)
              <$> queryText g "SELECT * FROM deferred"
              <*> queryText g "SELECT * FROM sync_state"
      kept <- engineRows
      cafe <- target g "caf\x00E9"
      tags <-
        query
          g.connection
          "SELECT device, seq, idx FROM edge WHERE l = ?"
          [SQLText "caf\x00E9"]
          >>= traverse tagFromValues
      runOnSQLite g do
        -- only the precomposed one of the two cafés
        deleteEdge @Text (Edge origin "caf\x00E9" cafe)
        writeRawData (named "shared") "ge's version"
      own <- opRows g device
      map (\(s, _, _, _) -> s) own `shouldBe` [3, 4, 5, 6]
      Just (_, Version1 op, _, 1) <- pure (lastMay own)
      [a | KnownAction a _ <- op.actions]
        `shouldBe` [ RemoveEdge (Edge origin "caf\x00E9" cafe) tags,
                     SetData (named "shared") (Just (blobHash "ge's version", 12))
                   ]
      op.hlc `shouldSatisfy` (> Hlc wall counter)
      query
        g.connection
        "SELECT seq FROM version_vector WHERE device = ?"
        [SQLBlob device]
        `shouldReturn` [[SQLInteger 6]]
      readOnSQLite g (getRawData (named "shared")) `shouldReturn` Just "ge's version"
      target g "cafe\x0301" `shouldNotReturn` cafe
      engineRows `shouldReturn` kept

  it "wants a blob that the engine pinned and failed to download, as a client" $
    withFixtureOriginal "graphkit/synced" \g -> do
      lost <- target g "lost"
      let content = "lost in the remote"
          want =
            "SELECT pinned, present_at IS NOT NULL, error IS NULL, attempts > 0\
            \ FROM blob_want WHERE hash = ?"
      query g.connection want [SQLBlob (blobHash content)]
        `shouldReturn` [[SQLInteger 6, SQLInteger 0, SQLInteger 0, SQLInteger 1]]
      -- while ge waits, its want is a client's too, and clears the error
      _ <-
        holdingEngineLock g.directory . try @_ @UserError $
          fetchBlobWithin 300000 g lost (blobHash content)
      query g.connection want [SQLBlob (blobHash content)]
        `shouldReturn` [[SQLInteger 6, SQLInteger 0, SQLInteger 1, SQLInteger 0]]
      servingBlobs g.directory (singletonMap (blobHash content) (Right content)) do
        runOnSQLite g (getRawData lost) `shouldReturn` Just content
        -- the engine keeps the rule's pin, without the client's bit
        settlesTo
          g
          ( "SELECT pinned, present_at IS NOT NULL FROM blob_want WHERE hash = x'"
              <> hashHex (blobHash content)
              <> "'"
          )
          [[SQLInteger 2, SQLInteger 1]]

spec_graphKitNewIdentity :: Spec
spec_graphKitNewIdentity = do
  it "takes a new identity in a copy as GraphKit does" $
    withFixtureCopy "graphkit/new-identity" \byGraphKitDir ->
      withSQLiteGraph False byGraphKitDir \byGraphKit ->
        withFixtureCopy "graphkit/synced" \dir -> withSQLiteGraph False dir \g -> do
          old <- deviceOf g
          runOnSQLite g (pure ())
          new <- deviceOf g
          new `shouldNotBe` old
          graphKitDevice <- deviceOf byGraphKit
          graphKitDevice `shouldNotBe` old
          expected <- dumpDatabase byGraphKit ["copy_marker"] [(graphKitDevice, "NEW")]
          actual <- dumpDatabase g ["copy_marker"] [(new, "NEW")]
          -- what differs, for a readable failure
          let missing = filter (`notElem` expected) actual
              extra = filter (`notElem` actual) expected
          (missing, extra) `shouldBe` ([], [])
          actual `shouldBe` expected

  it "keeps the engine's rows, and the key of its last upload" $
    withFixtureCopy "graphkit/synced" \dir -> withSQLiteGraph False dir \g -> do
      old <- deviceOf g
      uploadedKey <- syncValue g "uploaded_key"
      let othersRows =
            (<>)
              <$> queryText g "SELECT * FROM deferred"
              <*> queryText g "SELECT * FROM op WHERE fully_decoded = 0"
      others <- othersRows
      runOnSQLite g (pure ())
      new <- deviceOf g
      own <- opRows g new
      map (\(s, _, _, _) -> s) own `shouldBe` [1, 2, 3]
      opRows g old `shouldReturn` []
      query g.connection "SELECT seq FROM version_vector WHERE device = ?" [SQLBlob old]
        `shouldReturn` [[SQLInteger 2]]
      syncValue g "uploaded_seq" `shouldReturn` [["0"]]
      syncValue g "cut_seq" `shouldReturn` [["0"]]
      syncValue g "uploaded_key" `shouldReturn` uploadedKey
      othersRows `shouldReturn` others

  it "writes on under the identity that GraphKit took" $
    withFixtureOriginal "graphkit/new-identity" \g -> do
      device <- deviceOf g
      runOnSQLite g (insertEdge @Text (Edge nilNID "from-ge" (named "fromGe")))
      deviceOf g `shouldReturn` device
      (map (\(s, _, _, _) -> s) <$> opRows g device) `shouldReturn` [1, 2, 3, 4]

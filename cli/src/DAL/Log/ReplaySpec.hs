-- | The tables of a graph are a function of its log
-- (docs/storage-sync-next/local-database.md, "The log"), which the tests of
-- what writes to a graph check at their end. Rebuilding a graph from its log
-- is GraphLogStore's part (in Nodal/GraphKit).
module DAL.Log.ReplaySpec
  ( logGivesTables,
    applyStored,
    operationBy,
    encoded,
    storeReceived,
    test_graphToCheck,
  )
where

import DAL.Log.Check qualified as Check
import DAL.Log.Database
import DAL.Log.Operation
import DAL.SQLite.Database
  ( Connection,
    Hlc (..),
    SQLData (..),
    closeDatabase,
    execute,
    executeScript,
    openConnection,
    openDatabaseReadOnly,
    query,
  )
import Data.ByteString.Lazy qualified as L
import Error.UserError
import MyPrelude
import System.Environment (lookupEnv)
import Utils.Testing

-- | The same check on a graph that another program wrote, whose directory
-- @GRAPH_TO_CHECK@ names. It reads the database as a backup does, and works on
-- a copy.
test_graphToCheck :: TestTree
test_graphToCheck =
  testCaseInfo "the log of the graph in GRAPH_TO_CHECK gives its tables" $
    lookupEnv "GRAPH_TO_CHECK" >>= \case
      Nothing -> pure "skipped: GRAPH_TO_CHECK names no graph"
      Just dir -> do
        counts <- changesGivingTables dir
        pure . unpack $
          "changes of "
            <> pack dir
            <> " in each state: "
            <> intercalate ", " [tshow state <> ": " <> tshow count | (state, count) <- counts]

-- | Check that a copy of the graph in this directory has the same tables once
-- they are emptied and its log is applied to them again, and that the row of
-- each of its changes says what its bytes do, the id included
logGivesTables :: FilePath -> Expectation
logGivesTables dir = do
  void (changesGivingTables dir)
  -- and fsck raises no false alarm (some tests take files away)
  said <- newIORef []
  parts <- newIORef []
  let trial = Check.Trial {onPart = \what -> modifyIORef parts (what :), maxPages = Nothing}
      isExpected line =
        any (`isInfixOf` line) (uncompared <> ["(blob-", "(files-not-on-device)", "copied from a backup"])
          || any (`isPrefixOf` line) (["1 change ", "… and "] <> map tshow [2 .. 9 :: Int])
  result <- try (Check.checkSQLiteGraphWith trial (\line -> modifyIORef said (line :)) Nothing dir)
  lines' <- readIORef said
  case (result, lines') of
    (Right (), final : others) -> do
      final `shouldSatisfy` ("no damage found in " `isPrefixOf`)
      others `shouldSatisfy` all isExpected
    (Left (_ :: UserError), _) -> lines' `shouldSatisfy` all isExpected
    _ -> expectationFailure "fsck said nothing"
  -- it checked them all, up to the last of the tables, unless a test has given the
  -- database another version, or a maintenance
  unless (any (\line -> any (`isInfixOf` line) uncompared) lines') $
    readIORef parts >>= (`shouldSatisfy` ("the table tombstone" `elem`))
  where
    uncompared = ["(newer-database)", "(prototype-database)", "(graph-in-maintenance: "]

-- | 'logGivesTables', which gives the number of the changes in each state
changesGivingTables :: FilePath -> IO [(Int64, Int64)]
changesGivingTables dir = withSystemTempDirectory "log-replay" \scratch -> do
  let copy = scratch </> "copy"
  bracket (openDatabaseReadOnly dir) closeDatabase \conn ->
    execute conn "VACUUM INTO ?" [SQLText (pack copy)]
  bracket (openConnection copy) closeDatabase \conn -> do
    -- each statement below is a transaction, and nobody needs this copy on disk
    executeScript conn "PRAGMA synchronous = OFF; PRAGMA journal_mode = MEMORY"
    let contents =
          for tables \table -> (table,) <$> query conn ("SELECT * FROM " <> table) []
        tables = ["edge", "node", "node_time", "tombstone", "data"]
    before <- contents
    changes <- query conn "SELECT n FROM change WHERE state <> 0 ORDER BY n" []
    for_ changes \case
      [SQLInteger n] -> rowFitsBytes conn n
      row -> fail (show row)
    counts <-
      query conn "SELECT state, count(*) FROM change GROUP BY state ORDER BY state" []
        >>= traverse \case
          [SQLInteger state, SQLInteger count] -> pure (state, count)
          row -> fail (show row)
    for_ tables \table -> execute conn ("DELETE FROM " <> table) []
    -- (the tables don't have those that were still to be applied)
    applied <- query conn "SELECT n FROM change WHERE state = 3 ORDER BY n" []
    execute conn "UPDATE change SET state = 1 WHERE state = 3" []
    for_ applied \case
      [SQLInteger n] -> applyStored conn n
      row -> fail (show row)
    contents `shouldReturn` before
    pure counts

-- | Check the row of a change that the graph holds against its bytes
rowFitsBytes :: Connection -> Int64 -> Expectation
rowFitsBytes conn n = do
  row <-
    query
      conn
      "SELECT c.id, c.state, p.id, c.device, c.hlc_wall, c.hlc_counter\
      \ FROM change c LEFT JOIN change p ON p.n = c.previous WHERE c.n = ?"
      [SQLInteger n]
  bytes <- storedOperation conn n
  case (checkOperation <$> bytes, row) of
    (Just (Valid name header), [stored : state : columns]) -> do
      let Hlc wall counter = header.hlc
      (n, state) `shouldSatisfy` ((`elem` [SQLInteger 1, SQLInteger 3]) . snd)
      (n, stored, columns)
        `shouldBe` ( n,
                     SQLBlob name,
                     [ maybe SQLNull SQLBlob header.previous,
                       SQLBlob header.device,
                       SQLInteger wall,
                       SQLInteger counter
                     ]
                   )
    (Just (Waits name _), [stored : state : _]) ->
      (n, stored, state) `shouldBe` (n, SQLBlob name, SQLInteger 2)
    (Just (Invalid name _), [stored : state : _]) ->
      (n, stored, state) `shouldBe` (n, SQLBlob name, SQLInteger 4)
    other -> fail ("change " <> show n <> " has no id, or no bytes: " <> show other)

-- | An operation of the given device, at the given time
operationBy :: ByteString -> Hlc -> [Action LogTag] -> Operation
operationBy device hlc actions =
  Operation
    { device,
      previous = Nothing,
      hlc,
      isImport = False,
      actions,
      random = replicate 8 0,
      program = "test",
      zone = 0
    }

-- | The id and the bytes of an operation
encoded :: Operation -> (ByteString, LByteString)
encoded = either (error . show) id . encodeOperation

-- | Store an operation of another device, which is still to be applied; its id
-- and its number
storeReceived :: Connection -> Operation -> IO (ByteString, Int64)
storeReceived conn op =
  query
    conn
    "INSERT INTO change (id, state, not_sent, device, hlc_wall, hlc_counter, length, bytes)\
    \ VALUES (?, 1, 0, ?, ?, ?, ?, ?) RETURNING n"
    [ SQLBlob name,
      SQLBlob op.device,
      SQLInteger wall,
      SQLInteger counter,
      SQLInteger (L.length bytes),
      SQLBlob (toStrict bytes)
    ]
    >>= \case
      [[SQLInteger n]] -> pure (name, n)
      rows -> fail (show rows)
  where
    (name, bytes) = encoded op
    Hlc wall counter = op.hlc

-- | Apply a valid change of the log to the tables, as the sync engine does
applyStored :: Connection -> Int64 -> IO ()
applyStored conn = Check.applyStored conn conn

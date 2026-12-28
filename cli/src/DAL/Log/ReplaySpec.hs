-- | The tables of a graph are a function of its log
-- (docs/storage-sync-next/local-database.md, "The log"), which the tests of
-- what writes to a graph check at their end. Rebuilding a graph from its log
-- is GraphLogStore's part (in Nodal/GraphKit).
module DAL.Log.ReplaySpec
  ( logGivesTables,
    applyStored,
    test_graphToCheck,
  )
where

import DAL.Log.Database
import DAL.Log.Operation
import DAL.Log.Store
import DAL.SQLite.Database
  ( Connection,
    Hlc (..),
    SQLData (..),
    Tag (..),
    closeDatabase,
    execute,
    openConnection,
    openDatabaseReadOnly,
    query,
  )
import MyPrelude hiding (index)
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
logGivesTables = void . changesGivingTables

-- | 'logGivesTables', which gives the number of the changes in each state
changesGivingTables :: FilePath -> IO [(Int64, Int64)]
changesGivingTables dir = withSystemTempDirectory "log-replay" \scratch -> do
  let copy = scratch </> "copy"
  bracket (openDatabaseReadOnly dir) closeDatabase \conn ->
    execute conn "VACUUM INTO ?" [SQLText (pack copy)]
  bracket (openConnection copy) closeDatabase \conn -> do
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

-- | Apply a valid change of the log to the tables, as the sync engine does
applyStored :: Connection -> Int64 -> IO ()
applyStored conn n = do
  bytes <- storedOperation conn n
  (header, actions) <- case bytes of
    Just b | Valid _ header <- checkOperation b -> pure (header, operationActions b)
    _ -> fail ("change " <> show n <> " of the log is invalid")
  for_ (zip [0 ..] actions) \(index, action) ->
    traverse local action >>= applyAction conn header.isImport (Tag n index) header.hlc
  execute conn "DELETE FROM tombstone WHERE change = ?" [SQLInteger n]
  execute conn "UPDATE change SET state = 3 WHERE n = ?" [SQLInteger n]
  where
    local = \case
      OwnTag index -> pure (Tag n index)
      TagOf name index ->
        query conn "SELECT n FROM change WHERE id = ?" [SQLBlob name] >>= \case
          [[SQLInteger number]] -> pure (Tag number index)
          other -> fail ("a tag names a change that has no row: " <> show other)

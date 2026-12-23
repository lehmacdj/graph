-- | The tables of a graph are a function of its log
-- (docs/storage-sync-next/local-database.md, "The log"), which the tests of
-- what writes to a graph check at their end. Rebuilding a graph from its log
-- is GraphLogStore's part (in Nodal/GraphKit).
module DAL.Log.ReplaySpec (logGivesTables) where

import DAL.Log.Database
import DAL.Log.Operation
import DAL.Log.Store
import DAL.SQLite.Database
  ( SQLData (..),
    Tag (..),
    execute,
    query,
  )
import Database.SQLite3 qualified as Direct
import MyPrelude
import Utils.Testing

-- | Check that a copy of the graph in this directory has the same tables once
-- they are emptied and its log is applied to them again
logGivesTables :: FilePath -> Expectation
logGivesTables dir = withSystemTempDirectory "log-replay" \scratch -> do
  let copy = scratch </> "copy"
      open path = bracket (Direct.open (pack path)) Direct.close
  open (dir </> "graph.sqlite3") \conn ->
    execute conn "VACUUM INTO ?" [SQLText (pack copy)]
  open copy \conn -> do
    let contents =
          for tables \table -> (table,) <$> query conn ("SELECT * FROM " <> table) []
        tables = ["edge", "node", "node_time", "tombstone", "data", "version_vector"]
    before <- contents
    for_ tables \table -> execute conn ("DELETE FROM " <> table) []
    log <- query conn "SELECT device, seq FROM op ORDER BY device, seq" []
    for_ log \case
      [SQLBlob device, SQLInteger seqNumber] -> do
        bytes <- storedOperation conn device seqNumber
        op <- maybe (fail "a change of the log is invalid") pure (bytes >>= snd . decodeOperation)
        for_ (zip [0 ..] op.actions) \(index, action) ->
          applyAction conn op.isImport (Tag device seqNumber index) op.hlc action
        execute
          conn
          "INSERT OR REPLACE INTO version_vector VALUES (?, ?)"
          [SQLBlob device, SQLInteger seqNumber]
      row -> fail (show row)
    contents `shouldReturn` before

{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the modules of ge make of operations and of a log. See drivers.py.
--
-- "verdicts" reads operations in hex, one in each line of standard input, and
-- prints a verdict for each. "replay <database>" empties the tables of a
-- database and applies its log to them, in the order of the rows.
module Main (main) where

import Control.Monad
import DAL.Log.Operation
import DAL.Log.Store (applyAction)
import DAL.Log.Database (storedOperation)
import DAL.SQLite.Database (SQLData (..), Tag (..), execute, query)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as C
import Data.ByteString.Lazy qualified as L
import Data.Char (digitToInt)
import Data.Text qualified as T
import Database.SQLite3 qualified as Direct
import System.Environment (getArgs)

main :: IO ()
main =
  getArgs >>= \case
    ["verdicts"] -> C.interact (C.unlines . map (name . checkOperation . L.fromStrict . bytes) . C.lines)
    ["replay", path] -> replay path
    _ -> fail "verdicts, or replay <database>"

bytes :: B.ByteString -> B.ByteString
bytes hex =
  B.pack
    [ fromIntegral (16 * digitToInt (C.index hex i) + digitToInt (C.index hex (i + 1)))
      | i <- [0, 2 .. C.length hex - 2]
    ]

name :: Verdict -> B.ByteString
name = \case
  Valid _ -> "valid"
  Waits {} -> "waits"
  Invalid {} -> "invalid"
  NoIdentity _ -> "no-identity"

replay :: FilePath -> IO ()
replay path = do
  conn <- Direct.open (T.pack path)
  Direct.exec conn "BEGIN IMMEDIATE"
  applied <- query conn "SELECT device, seq FROM version_vector" []
  forM_ ["edge", "node", "node_time", "tombstone", "data"] \table ->
    execute conn ("DELETE FROM " <> table) []
  forM_ applied \case
    [SQLBlob device, SQLInteger end] -> forM_ [1 .. end] \s -> do
      stored <- storedOperation conn device s
      whole <- maybe (fail "an operation is missing") pure stored
      case decodeOperation (L.fromStrict (L.toStrict whole)) of
        (_, Just op) -> forM_ (zip [0 ..] op.actions) \(index, action) ->
          applyAction conn op.isImport (Tag device s index) op.hlc action
        (Invalid {}, _) -> pure ()
        (verdict, _) -> fail (show verdict)
    row -> fail (show row)
  Direct.exec conn "COMMIT"
  Direct.close conn

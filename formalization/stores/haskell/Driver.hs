{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | What the modules of ge make of changes and of a log. See drivers.py.
--
-- "verdicts" reads changes in hex, one in each line of standard input, and
-- prints a verdict and the id for each. "replay <database>" empties the tables
-- of a database and applies its log to them, in the order of the ids, which
-- has nothing to do with the order in which the changes came.
module Main (main) where

import Control.Monad
import DAL.Log.Operation
import DAL.Log.ReplaySpec (applyStored)
import DAL.SQLite.Database
  ( SQLData (..),
    closeDatabase,
    execute,
    executeScript,
    openConnection,
    query,
  )
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as C
import Data.ByteString.Lazy qualified as L
import System.Environment (getArgs)
-- The package memory, which others need, has this module too.
import "ram" Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)

main :: IO ()
main =
  getArgs >>= \case
    ["verdicts"] ->
      C.interact (C.unlines . map (name . checkOperation . bytes) . C.lines)
    ["replay", path] -> replay path
    _ -> fail "verdicts, or replay <database>"

bytes :: B.ByteString -> L.ByteString
bytes = either error L.fromStrict . convertFromBase Base16

name :: Verdict -> B.ByteString
name = \case
  Valid n _ -> "valid:" <> convertToBase Base16 n
  Waits n _ -> "waits:" <> convertToBase Base16 n
  Invalid n _ -> "invalid:" <> convertToBase Base16 n
  NoId _ -> "no-id:"

replay :: FilePath -> IO ()
replay path = do
  conn <- openConnection path
  executeScript conn "BEGIN IMMEDIATE"
  forM_ ["edge", "node", "node_time", "tombstone", "data"] \table ->
    execute conn ("DELETE FROM " <> table) []
  applied <- query conn "SELECT n FROM change WHERE state = 3 ORDER BY id" []
  execute conn "UPDATE change SET state = 1 WHERE state = 3" []
  forM_ applied \case
    [SQLInteger n] -> applyStored conn n
    row -> fail (show row)
  executeScript conn "COMMIT"
  closeDatabase conn

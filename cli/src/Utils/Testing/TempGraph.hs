-- | Test helpers that make a graph on disk. Kept apart from 'Utils.Testing'
-- because they need the storage layer ('DAL.Serialization'), which the
-- modules that only test pure code (and are to build for WebAssembly) must
-- not reach.
module Utils.Testing.TempGraph
  ( withEmptyTempGraph,
  )
where

import DAL.Serialization (initializeGraph)
import MyPrelude

withEmptyTempGraph :: (FilePath -> IO a) -> IO a
withEmptyTempGraph action =
  withSystemTempDirectory "test.g" \directory -> do
    initializeGraph directory
    action directory

-- | Where a SQLite graph can't be (docs/storage-sync-next/local-database.md). The
-- app and @ge sync@ have the same rule and text (GraphPlaces.swift).
module DAL.Log.Places
  ( refuseICloudDrive,
    isWithin,

    -- * Tests
    inICloudDrive,
  )
where

import Data.List (scanl1)
import Error.UserError
import MyPrelude
import System.Directory (canonicalizePath, getHomeDirectory)
import System.FilePath (splitDirectories)
import System.Posix.Files (deviceID, fileID, getFileStatus)

-- | Refuse to make a graph in iCloud Drive, by whatever name. Nothing has to be
-- at the path yet.
refuseICloudDrive :: FilePath -> IO ()
refuseICloudDrive target = do
  drive <- (</> "Library/Mobile Documents") <$> getHomeDirectory
  whenM (target `isWithin` drive) . throwIO . OtherError $ inICloudDrive target

inICloudDrive :: FilePath -> Text
inICloudDrive target =
  pack target
    <> " is in iCloud Drive, which would damage the graph's database (target-in-icloud):"
    <> " choose another place"

-- | Whether the first path is the directory at the second one or somewhere in it,
-- by what they are and not by their names, which can be written in several ways.
-- What isn't there is in the directory that it would be made in, and nothing is
-- in a directory that isn't there.
isWithin :: FilePath -> FilePath -> IO Bool
isWithin path directory = do
  outer <- identity directory
  above <- scanl1 (</>) . splitDirectories <$> canonicalizePath path
  if isNothing outer then pure False else elem outer <$> traverse identity above
  where
    identity p =
      (Just . (\s -> (deviceID s, fileID s)) <$> getFileStatus p)
        `catch` \(_ :: IOException) -> pure Nothing

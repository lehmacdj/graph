-- | Where a SQLite graph can't be, or not well
-- (docs/storage-sync-next/local-database.md and processes-on-one-device.md). The
-- app and @ge sync@ have the same rules and texts (GraphPlaces.swift).
module DAL.Log.Places
  ( refuseUnfitPlace,
    warnOfProtectedFolder,
    isWithin,
    isInICloudDrive,
    isInSyncedFolder,

    -- * Tests
    inICloudDrive,
    onNetworkDrive,
    inProtectedFolder,
  )
where

import Data.List (scanl1)
import Error.UserError
import MyPrelude
import System.Directory (canonicalizePath, getHomeDirectory, makeAbsolute)
import System.Directory.LocalDisk (isOnLocalDisk)
import System.FilePath (splitDirectories)
import System.Info (os)
import System.Posix.Files (deviceID, fileID, getFileStatus)

-- | Refuse to make a graph in iCloud Drive or on a network drive, by whatever
-- name. Nothing has to be at the path yet.
refuseUnfitPlace :: FilePath -> IO ()
refuseUnfitPlace target = do
  whenM (isInICloudDrive target) . throwIO . OtherError $ inICloudDrive target
  -- what isn't there yet will be on the disk of the directory it is made in
  known <- traverse isOnLocalDisk . reverse =<< withParents target
  when (headMay (catMaybes known) == Just False) . throwIO . OtherError $ onNetworkDrive target

isInICloudDrive :: FilePath -> IO Bool
isInICloudDrive target = isWithin target . (</> "Library/Mobile Documents") =<< getHomeDirectory

-- | Whether iCloud Drive or the program of another cloud service has the path
isInSyncedFolder :: FilePath -> IO Bool
isInSyncedFolder target = do
  home <- getHomeDirectory
  (||) <$> isInICloudDrive target <*> (target `isWithin` (home </> "Library/CloudStorage"))

inICloudDrive :: FilePath -> Text
inICloudDrive target =
  pack target
    <> " is in iCloud Drive, which would damage the graph's database (target-in-icloud):"
    <> " choose another place"

onNetworkDrive :: FilePath -> Text
onNetworkDrive target =
  pack target
    <> " is on a network drive, which could damage the graph's database"
    <> " (target-on-network-drive): choose another place"

-- | Warn on a Mac if macOS may sync a graph at this path with iCloud, or keep the
-- sync service from it
warnOfProtectedFolder :: FilePath -> IO ()
warnOfProtectedFolder target = when (os == "darwin") do
  home <- getHomeDirectory
  let isIn = fmap or . traverse (\folder -> target `isWithin` (home </> folder))
      warn mayBeSynced = do
        absolute <- makeAbsolute target
        sayErr $ "warning: " <> inProtectedFolder mayBeSynced absolute
  isIn ["Documents", "Desktop"] >>= \case
    True -> warn True
    False -> whenM (isIn ["Downloads"]) (warn False)

-- | Given whether macOS may sync the folder with iCloud
inProtectedFolder :: Bool -> FilePath -> Text
inProtectedFolder mayBeSynced target =
  pack target
    <> ( if mayBeSynced
           then
             " is in Documents or on the Desktop, which macOS may sync with iCloud. That can\
             \ damage the graph's database. macOS also protects these folders from background\
             \ programs, so the sync service may get no access to the graph."
           else
             " is in a folder that macOS protects from background programs, so the sync service\
             \ may get no access to it."
       )
    <> " Keep graphs elsewhere, such as in ~/Graphs (protected-folder)"

-- | Whether the first path is the directory at the second one or somewhere in it,
-- by what they are and not by their names, which can be written in several ways.
-- What isn't there is in the directory that it would be made in, and nothing is
-- in a directory that isn't there.
isWithin :: FilePath -> FilePath -> IO Bool
isWithin path directory = do
  outer <- identity directory
  above <- withParents path
  if isNothing outer then pure False else elem outer <$> traverse identity above
  where
    identity p =
      (Just . (\s -> (deviceID s, fileID s)) <$> getFileStatus p)
        `catch` \(_ :: IOException) -> pure Nothing

-- | The directories that lead to the path, from the root on, and it, with links
-- resolved
withParents :: FilePath -> IO [FilePath]
withParents path = scanl1 (</>) . splitDirectories <$> canonicalizePath path

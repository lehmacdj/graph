{-# LANGUAGE MultiWayIf #-}

-- | Making a whole graph where nothing is: an import of node files and a backup
-- (docs/storage-sync-next/imports-types-and-migration.md, "Importing node
-- files", and rebuilding-and-recovery.md, "Backups")
module DAL.Log.NewGraph
  ( Making (..),
    checkPlaces,
    buildInPlace,

    -- * Failures
    readably,
    noticingFullDisk,
    isFullDisk,
    reasonOf,
  )
where

import DAL.FileSystemOperations.Metadata (isNameTaken)
import DAL.Log.Blobs (syncDirectory)
import DAL.SQLite.Database (databaseFailure)
import Data.Char (isDigit)
import Data.List (scanl1)
import Database.SQLite3 (SQLError (..))
import Database.SQLite3 qualified as Direct
import Error.UserError
import Foreign.C.Error (Errno (..), eNOSPC)
import GHC.IO.Exception (IOException (..))
import MyPrelude
import System.Directory
  ( canonicalizePath,
    doesDirectoryExist,
    getHomeDirectory,
    listDirectory,
    renameDirectory,
  )
import System.FilePath (splitDirectories, takeDirectory, takeFileName)
import System.Posix.Files (deviceID, fileID, getFileStatus)

-- | What makes the graph
data Making = Import | Backup
  deriving stock (Eq, Show)

name' :: Making -> Text
name' = \case
  Import -> "import"
  Backup -> "backup"

failWith :: Text -> IO a
failWith = throwIO . OtherError

-- | Make a user error of what the system or the database fails with while a
-- graph is made
readably :: Making -> IO a -> IO a
readably making action =
  action
    `catches` [ Handler \(e :: SQLError) ->
                  if e.sqlError == Direct.ErrorFull
                    then fullDisk (tshow e)
                    else throwIO (databaseFailure e),
                Handler \(e :: IOException) ->
                  if
                    -- the graph is there, but nobody hears of it
                    | ioe_handle e `elem` map Just [stdout, stderr] -> throwIO e
                    | isFullDisk e -> fullDisk (tshow e)
                    | otherwise ->
                        failWith $
                          "the "
                            <> name' making
                            <> " failed ("
                            <> name' making
                            <> "-failed): "
                            <> tshow e
              ]

fullDisk :: Text -> IO a
fullDisk reason =
  failWith $ "the disk with the new graph is full (disk-full): " <> reason

-- | Not 'isFullError', which is also true for too many open files
isFullDisk :: IOException -> Bool
isFullDisk e = (Errno <$> ioe_errno e) == Just eNOSPC

-- | Say so if the disk is full when writing the graph in this directory, which
-- 'buildInPlace' gave, fails: SQLite often says only that writing failed. To be
-- used inside 'buildInPlace', which removes what was written.
noticingFullDisk :: FilePath -> IO a -> IO a
noticingFullDisk new action =
  action `catchAny` \e -> do
    isFull <-
      (writeFile (takeDirectory new </> "room") (replicate 1048576 0) $> False)
        `catch` (pure . isFullDisk)
    if isFull then fullDisk (reasonOf e) else throwIO e

-- | An exception without the call stack that 'displayException' adds
reasonOf :: SomeException -> Text
reasonOf (SomeException e) = pack (displayException e)

checkNothingAt :: Making -> FilePath -> IO ()
checkNothingAt making target =
  whenM (isNameTaken target) . failWith $
    "there is something at "
      <> pack target
      <> " already (target-exists): the new graph of an import or a backup can only be"
      <> " where nothing is, not even an empty directory"
      <> (if making == Backup then ". Give each backup a name of its own" else "")

-- | The name of the directory in which a graph is built, up to a number: whoever
-- finds it after a loss of power knows from it what it is
buildPrefix :: Making -> FilePath -> FilePath
buildPrefix making target =
  "." <> takeFileName target <> case making of
    Import -> ".importing"
    Backup -> ".backing-up"

-- | Refuse a place for the new graph that can't be used, before any work, and
-- name what a killed import or backup to the same place left. Both paths are
-- absolute, and there is a directory at the source.
checkPlaces :: Making -> FilePath -> FilePath -> IO ()
checkPlaces making source target = do
  checkNothingAt making target
  unlessM (doesDirectoryExist parent) . failWith $
    "there is no directory "
      <> pack parent
      <> " to make the graph in (no-parent-directory)"
  whenM (parent `isWithin` source) . failWith $
    pack target
      <> " is inside the graph at "
      <> pack source
      <> ", which "
      <> article
      <> " doesn't change (target-inside-source): choose another place"
  iCloud <- (</> "Library/Mobile Documents") <$> getHomeDirectory
  whenM (doesDirectoryExist iCloud) . whenM (parent `isWithin` iCloud) . failWith $
    pack target
      <> " is in iCloud Drive, which would damage the graph's database (target-in-icloud):"
      <> " choose another place"
  left <-
    ( do
        withTempDirectory parent (buildPrefix making target) \_ -> pure ()
        filter isLeft . sort <$> listDirectory parent
    )
      `catch` \e ->
        if isFullDisk e
          then throwIO e
          else
            failWith $
              "the graph can't be made at "
                <> pack target
                <> " (target-not-writable): "
                <> pack (ioe_description e)
  for_ left \name ->
    sayErr $
      "warning: "
        <> pack (parent </> name)
        <> " is left from "
        <> article
        <> " that was killed, unless one to the same place is running now (unfinished-"
        <> name' making
        <> "). Nothing uses it, so you can delete it"
  where
    parent = takeDirectory target
    article = (if making == Import then "an " else "a ") <> name' making
    isLeft name = maybe False (all isDigit) (stripPrefix (buildPrefix making target) name)

-- | Whether the first directory is the second one or somewhere in it, by what
-- they are and not by their names, which can be written in several ways
isWithin :: FilePath -> FilePath -> IO Bool
isWithin path directory = do
  outer <- identity directory
  above <- scanl1 (</>) . splitDirectories <$> canonicalizePath path
  elem outer <$> traverse identity above
  where
    identity p = (\s -> (deviceID s, fileID s)) <$> getFileStatus p

-- | Have the action make the graph in the directory that it is given, which
-- isn't there yet, and move that to the target once it is complete. The action
-- flushes what it writes. If it fails or is interrupted, nothing is left. The
-- last action says that the graph is there, which neither an interrupt nor a
-- failure to flush the move hides.
buildInPlace :: Making -> FilePath -> (FilePath -> IO a) -> (a -> IO ()) -> IO a
buildInPlace making target build announce =
  withTempDirectory parent (buildPrefix making target) \temporary -> do
    let new = temporary </> "graph"
    result <- build new
    checkNothingAt making target
    mask_ do
      renameDirectory new target
        `catch` \(e :: IOException) -> checkNothingAt making target >> throwIO e
      announce result `finally` uninterruptibleMask_ (syncDirectory parent)
    pure result
  where
    parent = takeDirectory target

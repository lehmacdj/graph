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
    isOfFullDisk,
  )
where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception qualified as E
import DAL.FileSystemOperations.Metadata (isNameTaken)
import DAL.Log.Blobs (syncDirectory)
import DAL.Log.Places
import DAL.SQLite.Database (databaseFailure)
import Data.Char (isDigit)
import Database.SQLite3 (SQLError (..))
import Database.SQLite3 qualified as Direct
import Error.SystemFailure
import Error.UserError
import GHC.IO.Exception (IOException (..))
import MyPrelude hiding (isLeft)
import System.Directory
  ( doesDirectoryExist,
    listDirectory,
    renameDirectory,
  )
import System.FilePath (takeDirectory, takeExtension, takeFileName)
import System.Posix.Files (getSymbolicLinkStatus, isDirectory)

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
                    then fullDisk
                    else throwIO (databaseFailure e),
                Handler \(e :: IOException) ->
                  if
                    -- the graph is there, but nobody hears of it
                    | ioe_handle e `elem` map Just [stdout, stderr] -> throwIO e
                    | isFullDisk e -> fullDisk
                    | otherwise ->
                        failWith $
                          "the "
                            <> name' making
                            <> " failed ("
                            <> name' making
                            <> "-failed): "
                            <> systemFailure e
              ]

-- | What found the disk full doesn't matter to the user: 'buildInPlace' removes
-- all that was written
fullDisk :: IO a
fullDisk = failWith fullDiskText

fullDiskText :: Text
fullDiskText =
  "the disk with the new graph is full, so no graph was made; free some space and try again\
  \ (disk-full)"

-- | Whether 'readably' or 'noticingFullDisk' says this of a full disk
isOfFullDisk :: UserError -> Bool
isOfFullDisk = \case
  OtherError text -> fullDiskText `isPrefixOf` text
  _ -> False

-- | Say so if the disk is full when writing the graph in this directory, which
-- 'buildInPlace' gave, fails: SQLite often says only that writing failed. What
-- has words already can be something else, so it is said too. To be used inside
-- 'buildInPlace', which removes what was written.
noticingFullDisk :: FilePath -> IO a -> IO a
noticingFullDisk new action =
  action `catchAny` \e -> do
    isFull <-
      (writeFile (takeDirectory new </> "room") (replicate 1048576 0) $> False)
        `catch` (pure . isFullDisk)
    if
      | not isFull -> throwIO e
      | Just (reason :: UserError) <- E.fromException e ->
          failWith (fullDiskText <> ". What failed: " <> tshow reason)
      | otherwise -> fullDisk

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
buildPrefix making target = "." <> takeFileName target <> extension making

extension :: Making -> FilePath
extension = \case
  Import -> ".importing"
  Backup -> ".backing-up"

-- | Refuse a place for the new graph that can't be used, before any work, and
-- name what killed imports or backups left beside it, under any name, since
-- somebody who tries again may choose another one. Both paths are
-- absolute, and there is a directory at the source. Warn of a place that isn't a
-- good one.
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
  refuseUnfitPlace target
  leftovers <-
    ( do
        withTempDirectory parent (buildPrefix making target) \_ -> pure ()
        filterM isDirectoryItself . filter isLeft . sort =<< listDirectory parent
    )
      `catch` \e ->
        if isFullDisk e
          then throwIO e
          else
            failWith $
              "the graph can't be made at "
                <> pack target
                <> " (target-not-writable): "
                <> systemReason e
  for_ leftovers \name ->
    sayErr $
      "warning: "
        <> pack (parent </> name)
        <> " is left from "
        <> article
        <> " that was killed, unless one is running now (unfinished-"
        <> name' making
        <> "). Nothing uses it, so you can delete it"
  warnOfProtectedFolder target
  where
    parent = takeDirectory target
    article = (if making == Import then "an " else "a ") <> name' making
    -- (a running import can remove it meanwhile)
    isDirectoryItself name = either (const False) isDirectory <$> tryIO (getSymbolicLinkStatus (parent </> name))
    isLeft name =
      "." `isPrefixOf` name
        && any
          (\number -> not (null number) && all isDigit number)
          (stripPrefix (extension making) (takeExtension name))

-- | Have the action make the graph in the directory that it is given, which
-- isn't there yet, and move that to the target once it is complete. The action
-- flushes what it writes. If it fails or is interrupted, nothing is left, or
-- what can't be removed is named, such as when the parent became read-only. The
-- last action says that the graph is there, which neither an interrupt nor a
-- failure to flush the move hides ('finishingAtInterrupt').
buildInPlace :: Making -> FilePath -> (FilePath -> IO a) -> (a -> IO ()) -> IO a
buildInPlace making target build announce = do
  made <- newIORef Nothing
  let building = withTempDirectory parent (buildPrefix making target) \temporary -> do
        writeIORef made (Just temporary)
        let new = temporary </> "graph"
        result <- build new
        checkNothingAt making target
        mask_ do
          renameDirectory new target
            `catch` \(e :: IOException) -> checkNothingAt making target >> throwIO e
          finishingAtInterrupt (announce result) `finally` uninterruptibleMask_ (syncDirectory parent)
        pure result
  building `finally` (readIORef made >>= traverse_ nameIfLeft)
  where
    nameIfLeft temporary =
      whenM (doesDirectoryExist temporary) . sayErr $
        "warning: "
          <> pack temporary
          <> " couldn't be removed (unfinished-"
          <> name' making
          <> "). Nothing uses it, so you can delete it"
    parent = takeDirectory target

-- | Run the action, which writes to the terminal, to its end also if an
-- interrupt arrives: writing can wait for whoever reads it, and masking doesn't
-- keep an interrupt out then. It gets 10 seconds more, since a terminal that
-- takes nothing would wait for good.
finishingAtInterrupt :: IO () -> IO ()
finishingAtInterrupt action = do
  ended <- newEmptyMVar
  _ <- forkIO (tryAny action >>= putMVar ended)
  outcome <-
    takeMVar ended `E.catch` \(interrupt :: SomeException) -> uninterruptibleMask_ do
      _ <- forkIO (threadDelay 10000000 >> void (tryPutMVar ended (Right ())))
      _ <- takeMVar ended
      E.throwIO interrupt
  either throwIO pure outcome

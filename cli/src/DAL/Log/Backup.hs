-- | Copying a graph that other programs may be using
-- (docs/storage-sync-next/rebuilding-and-recovery.md, "Backups")
module DAL.Log.Backup
  ( backUpGraph,

    -- * Tests
    copyDatabase,
  )
where

import DAL.Log.Blobs
import DAL.Log.Database (checkGraph)
import DAL.Log.NewGraph
import DAL.Log.SyncWarnings (shellWord)
import DAL.SQLite.Database
import DAL.Serialization (doesNodeExist)
import Data.Bits ((.&.), (.|.))
import Database.SQLite3 qualified as Direct
import Error.UserError
import Models.NID
import MyPrelude
import System.Directory (createDirectory, doesDirectoryExist, makeAbsolute)
import System.FilePath (dropTrailingPathSeparator, takeDirectory)
import System.Posix.Files (accessModes, fileMode, getFileStatus, ownerModes, setFileMode)

-- | What a backup has, as its own database says
data Copied = Copied
  { mode :: Mode,
    maintenance :: Maybe Text,
    files :: Int,
    -- | the files that couldn't be read, and directories of them, with the
    -- reasons
    unreadable :: [(FilePath, Text)],
    -- | how many files the graph names that aren't on this device
    absent :: Int
  }

-- | Copy the graph in the first directory to the second, where nothing may be,
-- and say what the copy has. Whether every file could be read.
--
-- This takes none of the locks of a graph's directory. The database is copied in
-- one read transaction, which sees one state and holds up no writer. A blob is
-- stored before the change that names it, never changes and isn't deleted, so
-- those that are there afterwards include all that this state has.
backUpGraph :: FilePath -> FilePath -> IO Bool
backUpGraph source' target' = readably Backup do
  source <- absolute source'
  target <- absolute target'
  unlessM (isSQLiteGraph source) $ refuseOther source
  checkPlaces Backup source target
  copied <-
    bracket (openDatabaseReadOnly source) Direct.close \conn -> do
      checkGraph source conn
      buildInPlace Backup target (copyGraph source conn) (describe source target)
  pure (null copied.unreadable)
  where
    absolute = fmap dropTrailingPathSeparator . makeAbsolute
    refuseOther source = do
      isDirectory <- doesDirectoryExist source
      isNodeFiles <- if isDirectory then doesNodeExist source nilNID else pure False
      throwIO . OtherError $
        if isNodeFiles
          then
            "the graph at "
              <> pack source
              <> " is stored in node files, and ge backup copies only SQLite graphs"
              <> " (backup-on-node-files). Copy its directory instead, while nothing edits"
              <> " or syncs it"
          else "there is no graph at " <> pack source <> " (no-graph-directory)"

copyGraph :: FilePath -> Connection -> FilePath -> IO Copied
copyGraph source conn new = noticingFullDisk new do
  createDirectory new
  -- a private graph's backup is private too
  getFileStatus source >>= setFileMode new . (ownerModes .|.) . (accessModes .&.) . fileMode
  createDirectory (blobsDirectory new)
  (mode, maintenance, named) <- bracket (openDatabase new) Direct.close \copy -> do
    copyDatabase conn copy
    rows <- query copy "SELECT DISTINCT hash FROM data WHERE hash IS NOT NULL AND inline IS NULL" []
    (,,[digest | [SQLBlob digest] <- rows]) <$> graphMode copy <*> graphMaintenance copy
  (unlisted, blobs) <- listBlobs source
  failures <-
    pooledForConcurrentlyN 8 blobs \digest ->
      fmap (blobPath source digest,) <$> copyBlob source new digest
  let copied = [blobPath new digest | (digest, Nothing) <- zip blobs failures]
  -- (which gets the files onto stable storage too)
  traverse_ syncDirectory (ordNub (map takeDirectory copied) <> [blobsDirectory new, new])
  let unreadable = unlisted <> catMaybes failures
      isUnreadable path = any ((`elem` [path, takeDirectory path, blobsDirectory source]) . fst) unreadable
      there = setFromList blobs :: Set ByteString
      isAbsent digest = digest `notMember` there && not (isUnreadable (blobPath source digest))
  pure
    Copied
      { files = length copied,
        absent = length (filter isAbsent named),
        ..
      }

-- | Copy all of the first database to the second. If this returns, the copy is
-- complete: a step that can't go on, such as one that waits too long for a lock,
-- throws.
copyDatabase :: Connection -> Connection -> IO ()
copyDatabase from to =
  bracket (Direct.backupInit to "main" from "main") Direct.backupFinish go
  where
    -- all pages in one step: other programs' changes would make a later step
    -- begin again
    go backup =
      Direct.backupStep backup (-1) >>= \case
        Direct.BackupDone -> pure ()
        Direct.BackupOK -> go backup

describe :: FilePath -> FilePath -> Copied -> IO ()
describe source target copied = do
  say $ "copied the graph to " <> pack target <> ", with " <> counted copied.files "file"
  for_ copied.unreadable \(path, why) ->
    sayErr $
      pack path <> " couldn't be read, so it isn't in the backup (file-not-copied): " <> why
  when (copied.absent > 0) . say $
    counted copied.absent "file"
      <> " of the graph "
      <> (if copied.absent == 1 then "isn't" else "aren't")
      <> " on this device, and so not in the backup either (files-not-on-device)"
  for_ copied.maintenance \what ->
    say $ case what of
      "joining" ->
        "The graph is still being read from its bucket, so the backup is incomplete until it goes on\
        \ syncing (graph-in-maintenance: joining)"
      "rebuilding" ->
        "The graph is being rebuilt, so the backup is incomplete until `ge sync rebuild` has run on\
        \ it (graph-in-maintenance: rebuilding)"
      _ ->
        "The graph is being changed by the sync service, so the backup may be incomplete\
        \ (graph-in-maintenance: "
          <> what
          <> ")"
  when (copied.mode == Synced) $
    say "The graph's key isn't in the backup, which needs it to sync"
  say $
    "To put the backup back: quit all programs that use the graph, move the graph's old directory\
    \ away as a whole, and move or copy the backup to its place"
      <> ( if copied.mode == Synced
             then
               ". Then run `ge sync add "
                 <> shellWord (pack source)
                 <> "`, also if it was added before"
             else ""
         )
      <> ". Copy nothing into the old directory: that can damage the database"
  where
    counted :: Int -> Text -> Text
    counted 1 what = "1 " <> what
    counted count what = tshow count <> " " <> what <> "s"

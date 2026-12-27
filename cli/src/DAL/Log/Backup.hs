-- | Copying a graph that other programs may be using
-- (docs/storage-sync-next/rebuilding-and-recovery.md, "Backups")
module DAL.Log.Backup
  ( backUpGraph,

    -- * Tests
    copyDatabase,
  )
where

import DAL.Log.Blobs
import DAL.Log.Database (checkGraph, storedOperation)
import DAL.Log.NewGraph
import DAL.Log.Operation
import DAL.Log.SyncWarnings (configuredRegion, shellWord)
import DAL.SQLite.Database
import DAL.Serialization (doesNodeExist)
import Data.Aeson (FromJSON, eitherDecodeStrict)
import Data.Bits ((.&.), (.|.))
import Data.ByteString qualified as B
import Database.SQLite3 (SQLError (..))
import Database.SQLite3 qualified as Direct
import Error.UserError
import Models.NID
import MyPrelude
import System.Directory (canonicalizePath, createDirectory, doesDirectoryExist, makeAbsolute)
import System.FilePath (dropTrailingPathSeparator, takeDirectory)
import System.Posix.Files (accessModes, fileMode, getFileStatus, ownerModes, setFileMode)

-- | What a backup has
data Copied = Copied
  { -- | nothing if the database is too damaged to say
    facts :: Maybe Facts,
    -- | what is wrong with its database, its log included
    damage :: [Text],
    files :: Int,
    -- | the files that couldn't be read, and directories of them, with the
    -- reasons
    unreadable :: [(FilePath, Text)],
    -- | how many files the graph names that aren't on this device, but maybe
    -- on others
    absent :: Int,
    -- | those of them that only replaced versions have
    absentReplaced :: Int
  }

-- | What the database of a backup says of the graph
data Facts = Facts
  { mode :: Mode,
    maintenance :: Maybe Text,
    -- | where it syncs
    remote :: Maybe Remote,
    -- | whether a merge into another graph has begun
    isMerging :: Bool,
    -- | whether every file is to be kept on this device
    keepsAll :: Bool,
    -- | the files that current versions need
    current :: Set ByteString,
    -- | those that the log names, replaced versions included
    named :: Set ByteString,
    -- | how many changes of the log can't be read
    unreadChanges :: Int
  }

data Remote = Remote {endpoint :: Text, bucket :: Text, prefix :: Text}
  deriving stock (Generic)
  deriving anyclass (FromJSON)

-- | Copy the graph in the first directory to the second, where nothing may be,
-- and say what the copy has. Whether it is whole: its database isn't damaged, and
-- every file could be read.
--
-- This takes none of the locks of a graph's directory. The database is copied in
-- one read transaction, which sees one state and holds up no writer. A blob is
-- stored before the change that names it, never changes and isn't deleted, so
-- those that are there afterwards include all that this state has.
backUpGraph :: FilePath -> FilePath -> IO Bool
backUpGraph source' target' = readably Backup do
  given <- absolute source'
  -- from here on this directory, also if a link in the path is changed
  source <- canonicalizePath given
  target <- absolute target'
  unlessM (isSQLiteGraph source) $ refuseOther source
  checkPlaces Backup source target
  copied <-
    bracket (needingFiles source (openDatabaseReadOnly source)) Direct.close \conn -> do
      needingFiles source (checkGraph source conn)
      region <- configuredRegion source
      buildInPlace Backup target (copyGraph source conn) (describe given target region)
  pure (null copied.unreadable && null copied.damage)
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

-- | SQLite makes files beside a database that nobody has open, also to read it
needingFiles :: FilePath -> IO a -> IO a
needingFiles source action =
  action `catch` \(e :: SQLError) ->
    if e.sqlError `elem` [Direct.ErrorCan'tOpen, Direct.ErrorReadOnly, Direct.ErrorFull, Direct.ErrorIO]
      then
        throwIO . OtherError $
          "the graph can't be read: unless another program has it open, its directory "
            <> pack source
            <> " has to be writable, and its disk needs some free space, since SQLite"
            <> " makes files there (graph-not-readable): "
            <> tshow e
      else throwIO e

copyGraph :: FilePath -> Connection -> FilePath -> IO Copied
copyGraph source conn new = noticingFullDisk new do
  createDirectory new
  -- a private graph's backup is private too
  getFileStatus source >>= setFileMode new . (ownerModes .|.) . (accessModes .&.) . fileMode
  createDirectory (blobsDirectory new)
  (damage, facts) <- bracket (openDatabase new) Direct.close \copy -> do
    copyDatabase conn copy
    damage <- damageOf copy
    -- a damaged copy is better than none
    facts <-
      if null damage
        then Just <$> factsOf copy
        else either (const Nothing) Just <$> tryAny (factsOf copy)
    let unread = maybe 0 (.unreadChanges) facts
    pure
      ( damage
          <> [ counted unread "change" <> " of its log can't be read, so the files that only they name aren't known"
             | unread > 0
             ],
        facts
      )
  (unlisted, blobs) <- listBlobs source
  failures <-
    pooledForConcurrentlyN 8 blobs \digest ->
      fmap (blobPath source digest,) <$> copyBlob source new digest
  let copied = [blobPath new digest | (digest, Nothing) <- zip blobs failures]
  -- (which gets the files onto stable storage too)
  traverse_ syncDirectory (ordNub (map takeDirectory copied) <> [blobsDirectory new, new])
  let failed = unlisted <> catMaybes failures
      isUnreadable path = any ((`elem` [path, takeDirectory path, blobsDirectory source]) . fst) failed
      there = setFromList blobs :: Set ByteString
      isAbsent digest = digest `notMember` there && not (isUnreadable (blobPath source digest))
      missing = filter isAbsent (maybe [] (toList . (.named)) facts)
      isLocal = maybe False ((== Local) . (.mode)) facts
      lost =
        [ ( blobPath source digest,
            "it is missing, and a graph that isn't synced can't get it from anywhere (blob-missing)"
          )
        | isLocal,
          digest <- missing
        ]
  pure
    Copied
      { files = length copied,
        unreadable = failed <> lost,
        absent = if isLocal then 0 else length missing,
        absentReplaced =
          length [() | Just known <- [facts], digest <- missing, digest `notMember` known.current],
        ..
      }

-- | What is wrong with the database, by SQLite's own check
damageOf :: Connection -> IO [Text]
damageOf copy =
  handle (\(e :: SQLError) -> pure [tshow e]) $
    query copy "PRAGMA integrity_check(5)" [] <&> \case
      [[SQLText "ok"]] -> []
      rows -> [problem | [SQLText problem] <- rows]

factsOf :: Connection -> IO Facts
factsOf copy = do
  mode <- graphMode copy
  maintenance <- graphMaintenance copy
  remote <- state "remote"
  isMerging <- not . null <$> state "merge_remote"
  keepsAll <- (== [[SQLInteger 1]]) <$> query copy "SELECT value FROM meta WHERE key = 'pin_all'" []
  rows <- query copy "SELECT DISTINCT hash FROM data WHERE hash IS NOT NULL AND inline IS NULL" []
  changes <- query copy "SELECT n, id, state FROM change WHERE state IN (1, 2, 3) ORDER BY n" []
  let current = setFromList [digest | [SQLBlob digest] <- rows]
      add (!names, !unread) (n, name, state') =
        tryAny (filesOf copy n names) <&> \case
          Right (names', verdict) | isIntact name state' verdict -> (names', unread)
          -- the tables know the files of current versions
          _ -> (names, unread + 1)
  (named, unreadChanges) <-
    foldM add (current, 0) [(n, name, s) | [SQLInteger n, name, SQLInteger s] <- changes]
  pure
    Facts
      { remote = listToMaybe [r | [SQLText t] <- remote, Right r <- [eitherDecodeStrict (encodeUtf8 t)]],
        ..
      }
  where
    state key = query copy "SELECT value FROM sync_state WHERE key = ?" [SQLText key]
    -- a change in state 2 waits for an update of the program, so what this one
    -- makes of it doesn't matter, as long as it is the change that was stored
    isIntact name state' verdict =
      (SQLBlob <$> verdictId verdict) == Just name && case verdict of
        Valid _ _ -> True
        _ -> state' == 2

-- | These files with those that a change names, and what the change is. It is
-- read now, so that its damage can be caught.
filesOf :: Connection -> Int64 -> Set ByteString -> IO (Set ByteString, Verdict)
filesOf copy n names = do
  bytes <- storedOperation copy n
  evaluate (maybe (names, NoId "it isn't there") (foldOperation add names) bytes)
  where
    add found = \case
      -- (without keeping the bytes of the change)
      SetData _ (Content digest _ Nothing) _ -> insertSet (B.copy digest) found
      _ -> found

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

-- | Say what the copy has, and how to use it. The region is that of the bucket,
-- if the graph is configured.
describe :: FilePath -> FilePath -> Maybe Text -> Copied -> IO ()
describe source target region copied = do
  say $ "copied the graph to " <> pack target <> ", with " <> counted copied.files "file"
  unless (null copied.damage) do
    sayErr $
      "the copy of the graph's database is damaged, and so, probably, is the graph's own"
        <> " (database-damaged). It is kept, but keep older backups too: "
        <> intercalate "; " copied.damage
  for_ copied.unreadable \(path, why) ->
    sayErr $
      pack path <> " couldn't be read, so it isn't in the backup (file-not-copied): " <> why
  when (copied.absent > 0) . say $
    counted copied.absent "file"
      <> " of the graph "
      <> (if copied.absent == 1 then "isn't" else "aren't")
      <> " on this device, and so not in the backup either (files-not-on-device). "
      <> ( if copied.absentReplaced == 0
             then ""
             else tshow copied.absentReplaced <> " of them only for replaced versions. "
         )
      <> if maybe False (.keepsAll) copied.facts
        then
          "This device is set to keep all files, but these haven't arrived yet. `ge sync status "
            <> shellWord (pack source)
            <> "` shows whether the bucket lacks them"
        else "`ge sync all-files " <> shellWord (pack source) <> " on` keeps all of them on this device"
  for_ (copied.facts >>= (.maintenance)) \what ->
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
  when isSynced $
    say "The graph's key isn't in the backup, which needs it to sync"
  when isMerging $
    say "A merge of the graph into another one has begun, which `ge sync resume` goes on with (merge-pending)"
  say "To put the backup back:"
  for_ (zip [1 :: Int ..] steps) \(n, step) -> say $ "  " <> tshow n <> ". " <> step
  when (isSynced && not isMerging && isNothing region) $
    say "Add --region to `ge sync add` if the bucket needs another region than auto"
  where
    isSynced = maybe False ((== Synced) . (.mode)) copied.facts
    isMerging = maybe False (.isMerging) copied.facts
    old = pack source <> ".old"
    steps =
      [ "Quit all programs that use the graph",
        "Move the graph's old directory away as a whole, for example to "
          <> old
          <> ". Copy nothing into it: that can damage its database",
        "Move or copy the backup to " <> pack source
      ]
        <> if isSynced
          then
            [ "Run " <> syncing (pack source) <> ", also if the graph was synced there before",
              "Run "
                <> syncing old
                <> " too, for the newest edits: those that weren't sent are only there. Delete it once"
                <> " `ge sync status "
                <> shellWord old
                <> "` shows that nothing in it waits"
            ]
          else
            [ "Keep the old directory: what was edited since the backup is only there. If the graph"
                <> " was synced since then, `ge sync add` refuses the backup and names the merge that"
                <> " brings it in"
            ]
    syncing directory
      | isMerging = "`ge sync resume " <> shellWord directory <> "`"
      | otherwise = "`ge sync add " <> unwords (shellWord directory : options) <> "`"
    options = case copied.facts >>= (.remote) of
      Nothing -> []
      Just r ->
        ["--endpoint", shellWord r.endpoint, "--bucket", shellWord r.bucket, "--prefix", shellWord r.prefix]
          <> concat [["--region", shellWord name] | Just name <- [region], name /= "auto"]

counted :: Int -> Text -> Text
counted 1 what = "1 " <> what
counted count what = tshow count <> " " <> what <> "s"

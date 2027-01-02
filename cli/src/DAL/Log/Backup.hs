-- | Copying a graph that other programs may be using
-- (docs/storage-sync/rebuilding-and-recovery.md, "Backups")
module DAL.Log.Backup
  ( backUpGraph,
    counted,

    -- * Reading a graph that other programs may be using
    copyDatabase,
    damageOf,
    needingFiles,
  )
where

import DAL.FileSystemOperations.Metadata (isNameTaken)
import DAL.Log.Blobs
import DAL.Log.Database (checkGraph, databaseFileIn, storedOperation)
import DAL.Log.NewGraph
import DAL.Log.Operation
import DAL.Log.ServiceConfiguration
import DAL.Log.SyncWarnings (waitingRequest)
import DAL.SQLite.Database
import DAL.Serialization (doesNodeExist)
import Data.Bits ((.&.), (.|.))
import Data.ByteString qualified as B
import Data.Time (getZonedTime)
import Database.SQLite3 (SQLError (..))
import Database.SQLite3 qualified as Direct
import Error.UserError
import Models.NID
import MyPrelude hiding (from, to)
import System.Directory (canonicalizePath, createDirectory, doesDirectoryExist, makeAbsolute)
import System.FilePath (dropTrailingPathSeparator, takeDirectory)
import System.Posix.Files (accessModes, fileMode, getFileStatus, ownerModes, setFileMode)
import Utils.PrintedCommand (shellCommand, shellWord)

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
    -- | the files that the graph names that aren't on this device, but are on
    -- others or in the bucket, each with a node whose data it is now, unless only
    -- replaced versions have it
    absent :: [(FilePath, Maybe NID)],
    -- | how many of them were here, on a device that keeps every file
    disappeared :: Int,
    -- | of how many of them only the sync service will know whether the bucket has
    -- them
    absentUnknown :: Int
  }

-- | What the database of a backup says of the graph
data Facts = Facts
  { mode :: Mode,
    maintenance :: Maybe Text,
    -- | whether every file is to be kept on this device
    keepsAll :: Bool,
    -- | those that were here since it is so
    hadArrived :: Set ByteString,
    -- | the files that current versions need, each with a node
    current :: Map ByteString NID,
    -- | those that the log names, replaced versions included
    named :: Set ByteString,
    -- | those that changes name which this device hasn't sent
    unsent :: Set ByteString,
    -- | whether that isn't known: a move or a merge marks all changes as not sent
    -- until the repair has compared them with the bucket
    isComparing :: Bool,
    -- | those that the bucket lacked when this device last looked, in hex
    notInBucket :: Set Text,
    -- | how many changes of the log can't be read
    unreadChanges :: Int,
    -- | how many wait for an update of this program, which can't tell what they name
    waitingChanges :: Int
  }

-- | Whether files of the graph aren't in the backup, or may not be. A rebuild has
-- the whole log, so it knows them all. A device that joins gets more changes.
lacksFiles :: Copied -> Bool
lacksFiles copied =
  not (null copied.unreadable && null copied.absent)
    || any (\known -> known.waitingChanges > 0 || known.maintenance == Just "joining") copied.facts

-- | Copy the graph in the first directory to the second, where nothing may be,
-- and say what the copy has. Whether it is whole: its database isn't damaged, and
-- it has every file of the graph, as far as this can know them all.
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
  opened <- databaseFileIn source
  let -- the database is read from the open file and the blobs by their path, so
      -- those would be another graph's, or seem to be missing
      staysThere = do
        now <- databaseFileIn source
        unless (now == opened) . throwIO . OtherError $
          "the graph at "
            <> pack source
            <> " was moved away or replaced while it was copied, so there is no backup"
            <> " (graph-moved). Leave it in its place until ge backup has ended"
  copied <-
    bracket (needingFiles source (openDatabaseReadOnly source)) closeDatabase \conn -> do
      staysThere
      needingFiles source (checkGraph source conn)
      buildInPlace
        Backup
        target
        (copyGraph source conn staysThere)
        \copied -> do
          -- the steps name the real directory: mv would move a link that leads
          -- to it, and the graph would stay where it is, paused
          old <- nameForOld source
          entry <- configured source
          describe source old target copied case entry of
            Configured found -> (isJust found.pausedSince || not (null found.recoveries),) <$> found.origin
            _ -> Nothing
  pure (null copied.damage && not (lacksFiles copied))
  where
    absolute = fmap dropTrailingPathSeparator . makeAbsolute
    refuseOther source = do
      refuseMissingDatabase source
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
            <> " makes files there ("
            <> databaseCode e
            <> ") (graph-not-readable)"
      else throwIO e

-- | The action, run once all is copied, throws if that was in part of another graph.
copyGraph :: FilePath -> Connection -> IO () -> FilePath -> IO Copied
copyGraph source conn staysThere new = noticingFullDisk new do
  createDirectory new
  -- a private graph's backup is private too
  getFileStatus source >>= setFileMode new . (ownerModes .|.) . (accessModes .&.) . fileMode
  createDirectory (blobsDirectory new)
  (damage, facts) <- bracket (openDatabase new) closeDatabase \copy -> do
    copyDatabase conn copy
    -- the app removes the graph from this device, and not the backup
    cleared <-
      tryAny $
        execute copy "DELETE FROM meta WHERE key = 'maintenance' AND value = 'removing'" []
    damage <- damageOf 5 copy
    when (null damage) $ either throwIO pure cleared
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
  flushNewBlobs new
  let failed = unlisted <> catMaybes failures
      isUnreadable path = any ((`elem` [path, takeDirectory path, blobsDirectory source]) . fst) failed
      there = setFromList blobs :: Set ByteString
      isAbsent digest = digest `notMember` there && not (isUnreadable (blobPath source digest))
      missing = filter isAbsent (maybe [] (toList . (.named)) facts)
      isLocal = maybe False ((== Local) . (.mode)) facts
      -- why a file can't come from anywhere, unless it may
      whyLost digest
        | isLocal = Just "a graph that isn't synced can't get it from anywhere"
        | isUnsent digest,
          not (any (.isComparing) facts) =
            Just "this device hasn't sent the change that names it"
        | any ((hashHex digest `member`) . (.notInBucket)) facts =
            Just "the bucket lacked it too when this device last looked"
        | otherwise = Nothing
      isUnsent digest = any ((digest `member`) . (.unsent)) facts
      elsewhere = filter (isNothing . whyLost) missing
  staysThere
  hasDirectory <- doesDirectoryExist (blobsDirectory source)
  unless (hasDirectory || maybe True (null . (.named)) facts) . throwIO . OtherError $
    "the graph has files, but their directory "
      <> pack (blobsDirectory source)
      <> " is gone, so there is no backup (blobs-directory-missing)"
  pure
    Copied
      { files = length (filter isNothing failures),
        unreadable =
          failed
            <> [ (blobPath source digest, "it is missing, and " <> why <> " (blob-missing)")
               | digest <- missing,
                 Just why <- [whyLost digest]
               ],
        -- current data first
        absent =
          sortOn
            (\(_, node) -> (isNothing node, node))
            [(blobPath source digest, facts >>= lookup digest . (.current)) | digest <- elsewhere],
        disappeared =
          length [() | Just known <- [facts], digest <- elsewhere, digest `member` known.hadArrived],
        absentUnknown = length (filter isUnsent elsewhere),
        ..
      }

-- | What is wrong with the database, by SQLite's own check, which stops after so
-- many problems. A full disk isn't.
damageOf :: Int -> Connection -> IO [Text]
damageOf most copy =
  handleJust (\e -> databaseFailure e <$ guard (e.sqlError /= Direct.ErrorFull)) (pure . pure . tshow) $
    query copy ("PRAGMA integrity_check(" <> tshow most <> ")") [] <&> \case
      [[SQLText "ok"]] -> []
      rows -> [problem | [SQLText problem] <- rows]

factsOf :: Connection -> IO Facts
factsOf copy = do
  mode <- graphMode copy
  maintenance <- graphMaintenance copy
  keepsAll <- (== [[SQLInteger 1]]) <$> query copy "SELECT value FROM meta WHERE key = 'pin_all'" []
  arrived <- query copy "SELECT hash FROM blob_want WHERE present_at IS NOT NULL" []
  let hadArrived = setFromList [digest | [SQLBlob digest] <- arrived]
  notInBucket <-
    query copy "SELECT f.value FROM sync_state s, json_each(s.value) f WHERE s.key = 'missing_files'" []
      <&> \found -> setFromList [digits | [SQLText digits] <- found]
  isComparing <- (== [[SQLInteger 1]]) <$> query copy "SELECT value FROM sync_state WHERE key = 'repair'" []
  rows <- query copy "SELECT hash, min(n) FROM data WHERE hash IS NOT NULL AND inline IS NULL GROUP BY hash" []
  changes <- query copy "SELECT n, id, not_sent FROM change WHERE state IN (1, 2, 3, 4) ORDER BY n" []
  let current = mapFromList [(digest, nid) | [SQLBlob digest, SQLText n] <- rows, Just nid <- [readMay ("@" <> n)]]
      -- What a change is depends only on its bytes. Its state can come from a program
      -- that took it for something else, or be damaged itself.
      add (!names, !unsent', !unread, !waiting) (n, name, notSent) =
        tryAny (filesOf copy n) <&> \case
          Right (found, verdict)
            | (SQLBlob <$> verdictId verdict) == Just name ->
                ( names <> found,
                  if notSent == 1 then unsent' <> found else unsent',
                  unread,
                  case verdict of Waits _ _ -> waiting + 1; _ -> waiting
                )
          -- the tables know the files of current versions
          _ -> (names, unsent', unread + 1, waiting)
  (named, unsent, unreadChanges, waitingChanges) <-
    foldM
      add
      (setFromList [digest | [SQLBlob digest, _] <- rows], mempty, 0, 0)
      [(n, name, notSent) | [SQLInteger n, name, SQLInteger notSent] <- changes]
  pure Facts {..}

-- | The files that a change names, and what the change is. An invalid one names
-- none, whatever it says before its fault. It is read now, so that its damage can
-- be caught.
filesOf :: Connection -> Int64 -> IO (Set ByteString, Verdict)
filesOf copy n = do
  bytes <- storedOperation copy n
  evaluate (maybe (mempty, NoId "it isn't there") (foldOperation add mempty) bytes) <&> \case
    (_, verdict@(Invalid _ _)) -> (mempty, verdict)
    found -> found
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
  bracket (Direct.backupInit to.database "main" from.database "main") Direct.backupFinish go
  where
    -- all pages in one step: other programs' changes would make a later step
    -- begin again
    go backup =
      Direct.backupStep backup (-1) >>= \case
        Direct.BackupDone -> pure ()
        Direct.BackupOK -> go backup

-- | Where the graph can be moved to when the backup takes its place. Nothing is
-- there now. The name has the date, since a directory from an earlier time would
-- get the graph inside it.
nameForOld :: FilePath -> IO FilePath
nameForOld source = do
  today <- formatTime defaultTimeLocale "%F" <$> getZonedTime
  let name = source <> ".old-" <> today
      go (candidate : others) = isNameTaken candidate >>= bool (pure candidate) (go others)
      go [] = pure name
  go (name : [name <> "-" <> show n | n <- [2 :: Int ..]])

-- | Say what the copy has, and how to use it: the graph's directory, where to
-- move it, and that of the backup. The last is a move or a merge that waits, and
-- whether for the user.
describe :: FilePath -> FilePath -> FilePath -> Copied -> Maybe (Bool, Origin) -> IO ()
describe source old' target copied request = do
  say $ "copied the graph to " <> pack target <> ", with " <> counted copied.files "file"
  unless (null copied.damage) do
    sayErr $
      "the copy of the graph's database is damaged, and so, probably, is the graph's own"
        <> " (database-damaged). "
        <> shellCommand ("ge " <> shellWord (pack source) <> " -e fsck")
        <> " says what helps. The copy is kept, but keep older backups too: "
        <> intercalate "; " copied.damage
  when (lacksFiles copied) $
    sayErr "the backup was made, but it is incomplete, so ge backup counts as failed"
  for_ copied.unreadable \(path, why) ->
    sayErr $
      pack path <> " couldn't be read, so it isn't in the backup (file-not-copied): " <> why
  unless (null copied.absent) . sayErr $
    counted absent "file"
      <> " of the graph "
      <> (if absent == 1 then "isn't" else "aren't")
      <> " on this device (files-not-on-device). "
      <> (if replaced == 0 then "" else tshow replaced <> " of them only for replaced versions. ")
      <> if maybe False (.keepsAll) copied.facts
        then
          "This device is set to keep all files, but "
            <> intercalate
              ". "
              ( [ (if copied.disappeared == absent then "these" else tshow copied.disappeared <> " of them")
                    <> " were here and have disappeared (blob-disappeared). "
                    <> keepingAll
                    <> " has the sync service download them again"
                | copied.disappeared > 0
                ]
                  <> [ (if copied.disappeared == 0 then "these" else "The others")
                         <> " haven't arrived yet. "
                         <> shellCommand ("ge sync status " <> shellWord (pack source))
                         <> " shows whether the bucket lacks them"
                     | copied.disappeared < absent
                     ]
              )
        else keepingAll <> " keeps all of them on this device. Make another backup once they are here"
  let (shown, others) = splitAt 20 copied.absent
  for_ shown \(path, node) ->
    sayErr $ "  missing: " <> maybe "replaced data" (("the data of " <>) . tshow) node <> ", " <> pack path
  unless (null others) . sayErr $ "  and " <> counted (length others) "other file"
  when (copied.absentUnknown > 0) . sayErr $
    "Whether the bucket has "
      <> tshow copied.absentUnknown
      <> " of them isn't known yet, since the graph is still being compared with it, as after a move"
      <> " or a merge. Make another backup once "
      <> shellCommand ("ge sync status " <> shellWord (pack source))
      <> " no longer shows a repair"
  for_ copied.facts \known ->
    when (known.waitingChanges > 0) . sayErr $
      counted known.waitingChanges "change"
        <> (if known.waitingChanges == 1 then " waits" else " wait")
        <> " for an update of this program, which can't tell yet which files "
        <> (if known.waitingChanges == 1 then "it names" else "they name")
        <> " (upgrade-needed)"
  for_ (copied.facts >>= (.maintenance)) \what ->
    (if what == "joining" then sayErr else say) $ case what of
      "joining" ->
        "The graph is still being read from its bucket, so the backup lacks what hasn't arrived, until\
        \ it goes on syncing (graph-in-maintenance: joining)"
      "rebuilding" ->
        "The graph is being rebuilt, so the backup's tables are incomplete. Once it is put back, "
          <> shellCommand ("ge sync rebuild " <> shellWord (pack source))
          <> " completes it (graph-in-maintenance: rebuilding)"
      _ ->
        "The graph is being changed by the sync service, so the backup may be incomplete\
        \ (graph-in-maintenance: "
          <> what
          <> ")"
  when isSynced $
    say "The graph's key isn't in the backup, which needs it to sync"
  -- the request stays with the path, and not with the old directory
  for_ request \(isStopped, origin) ->
    say $
      "Before the backup takes the graph's place, let this end: "
        <> waitingRequest (pack source) isStopped origin
        <> " (move-pending)"
  when isSynced . say $
    "Putting the backup back undoes nothing that was synced since, such as a deletion: it gets"
      <> " that from the bucket too. To take something out of the backup, leave it where it is, don't"
      <> " run ge sync add on it, and open it with "
      <> shellCommand ("ge " <> shellWord (pack target))
  -- a move or a merge that is asked for after this backup gets no warning here
  say $
    "To put the backup back, take these steps in order, and stop at an error that a step doesn't"
      <> " name. If "
      <> shellCommand ("ge sync status " <> shellWord (pack source))
      <> " shows a move or a merge that isn't finished (move-pending), let it end before the first step:"
  for_ (zip [1 :: Int ..] steps) \(n, step) -> say $ "  " <> tshow n <> ". " <> step
  where
    absent = length copied.absent
    replaced = length (filter (isNothing . snd) copied.absent)
    keepingAll = shellCommand ("ge sync all-files " <> shellWord (pack source) <> " on")
    isSynced = maybe False ((== Synced) . (.mode)) copied.facts
    old = pack old'
    -- The sync service has the graph open while it syncs it, and a program that
    -- still has a directory open when it is moved away can remove files of
    -- whatever takes its place. The steps are followed later, when the graph's
    -- entry can be another one than now, so they don't depend on it.
    steps =
      [ "Run "
          <> shellCommand ("ge sync pause " <> shellWord (pack source))
          <> ", so that the sync service lets go of the graph. If it answers that the sync service"
          <> " isn't installed (sync-service-not-found), or has no configuration for the directory"
          <> " (not-configured), nothing syncs the graph: go on"
      ]
        <> directories
        <> ["Run " <> syncing (pack source) <> ", also if the graph was synced there before" | isSynced]
        <> [ "Run "
               <> shellCommand ("ge sync resume " <> shellWord (pack source))
               <> ", which starts its syncing again. Leave this out if step 1 answered that the graph"
               <> " was paused already, or if nothing syncs the graph"
           ]
        <> rest
    directories =
      [ "Quit all programs that use the graph",
        "Move the graph's old directory away as a whole: "
          <> moving (pack source) old
          <> ". If that does nothing, something is at its new place already: use another name, here"
          <> " and below. Copy nothing into the old directory: that can damage its database",
        "Move the backup to its place: "
          <> moving (pack target) (pack source)
          <> ", or to keep the backup, copy it there: "
          <> copying (pack target) (pack source)
      ]
    rest =
      if isSynced
        then
          [ "Run "
              <> syncing old
              <> " too, for the newest edits: those that weren't sent are only there. Delete it once"
              <> " "
              <> shellCommand ("ge sync status " <> shellWord old)
              <> " shows that nothing in it waits, and then run "
              <> shellCommand ("ge sync forget " <> shellWord old)
              <> ". Otherwise ge sync status goes on saying that the graph is gone"
          ]
        else
          [ "Keep the old directory: what was edited since the backup is only there. If the graph"
              <> " was synced since then, ge sync add refuses the backup and names the merge that"
              <> " brings it in"
          ]
    -- mv would put it into a directory that is there
    moving = ifFree "mv"
    copying = ifFree "cp -R"
    ifFree program from to =
      shellCommand ("[ ! -e " <> shellWord to <> " ] && " <> program <> " " <> unwords (map shellWord [from, to]))
    -- without a bucket: add takes the one of the directory's entry, if that is of
    -- this graph, and else the one that the directory's database names
    syncing directory = shellCommand ("ge sync add " <> shellWord directory)

counted :: Int -> Text -> Text
counted 1 what = "1 " <> what
counted count what = tshow count <> " " <> what <> "s"

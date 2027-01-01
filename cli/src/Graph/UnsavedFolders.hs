-- | The folders in which @vi@ gives an editor its file, and what removes them: each is
-- in @unsaved/@ in ge's data directory. An editor's window can still save there after
-- its command has ended, so a folder stays for a day when its text is in a graph. One
-- whose text isn't stays until the user removes it.
module Graph.UnsavedFolders
  ( unsavedDirectory,
    newUnsavedFolder,
    markStored,
    removeStoredFolders,
    spec_unsavedFolders,
  )
where

import DAL.Log.Blobs (dataDigest, hashFile, hashHex)
import Data.Char (isAlphaNum, isAscii)
import Data.Time (getCurrentTime, nominalDay)
import Data.Time.Clock.POSIX (POSIXTime, utcTimeToPOSIXSeconds)
import MyPrelude
import System.Directory (createDirectoryIfMissing, doesPathExist, listDirectory, removeDirectory, removeFile, renameDirectory, setModificationTime)
import System.Environment.XDG.BaseDir (getUserDataDir)
import System.Posix.Files (createSymbolicLink, getSymbolicLinkStatus, isDirectory, isRegularFile, modificationTimeHiRes, setFileMode)
import System.Posix.Temp (mkdtemp)
import Utils.Testing

unsavedDirectory :: IO FilePath
unsavedDirectory = (</> "unsaved") <$> getUserDataDir "ge"

-- | A new folder for what an editor saves, which only the user can read
newUnsavedFolder :: IO FilePath
newUnsavedFolder = do
  unsaved <- unsavedDirectory
  createDirectoryIfMissing True unsaved
  -- (the error doesn't say where)
  modifyIOError (`ioeSetFileName` unsaved) $ mkdtemp (unsaved </> "vi-")

-- | The file in a folder that says when what vi read was in a graph. Each of its lines
-- is the hash of a content that the graph has, or has as vi stores it (composed, say).
storedMark :: FilePath
storedMark = "stored-in-graph"

-- | Let the folder be removed in a day, given the hashes of such contents: only once
-- the change is committed. If this fails, the folder stays.
markStored :: FilePath -> [ByteString] -> IO ()
markStored folder digests =
  writeFile (folder </> storedMark) (encodeUtf8 (unlines (map hashHex digests)))
    `catchAny` \_ -> pure ()

-- | Remove the folders in this directory that were marked more than a day before the
-- given time, and that hold only what the mark names. What can't be removed stays, and
-- other processes can do the same meanwhile.
--
-- A window can save while this looks. So the folder gets another name first, and this
-- looks again. A program that opens the file by its path doesn't find it then. One that
-- had the file or the folder open before that can still write there, and would lose what
-- it writes after the second look.
removeStoredFolders :: FilePath -> UTCTime -> IO ()
removeStoredFolders unsaved now = ignoring do
  names <- listDirectory unsaved
  for_ names \name -> for_ (ownPart name) \part -> ignoring do
    let folder = unsaved </> name
        hidden = unsaved </> "removing-" <> part
    whenM (isJust <$> removable folder) do
      renameDirectory folder hidden
      removable hidden >>= \case
        -- (the mark goes last: without it, what is left would stay)
        Just files -> do
          for_ files \file -> removeFile (hidden </> file)
          removeFile (hidden </> storedMark)
          removeDirectory hidden
        -- (one that another process didn't finish has that name already)
        Nothing -> when (hidden /= folder) $ renameDirectory hidden folder
  where
    ignoring action = action `catchAny` \_ -> pure ()
    -- what 'mkdtemp' chose, so that no folder of anyone else is meant
    ownPart name = do
      part <- stripPrefix "vi-" name <|> stripPrefix "removing-" name
      guard (length part == 6 && all (\c -> isAscii c && isAlphaNum c) part)
      pure part
    -- the files beside the mark, if the folder can go (no symlink is followed, and a
    -- guard that is false is an exception)
    removable folder =
      flip catchAny (\_ -> pure Nothing) $
        Just <$> do
          guard . isDirectory =<< getSymbolicLinkStatus folder
          marked <- changedAt (folder </> storedMark)
          guard (utcTimeToPOSIXSeconds now - marked > nominalDay)
          stored <- lines . decodeUtf8 <$> readFile (folder </> storedMark)
          files <- filter (/= storedMark) <$> listDirectory folder
          -- (the times first: they spare reading a large file)
          for_ files $ changedAt . (folder </>) >=> guard . (<= marked)
          for_ files \file ->
            hashFile (folder </> file)
              >>= guard . either (const False) ((`elem` stored) . hashHex . dataDigest)
          pure files
    changedAt :: FilePath -> IO POSIXTime
    changedAt path = do
      status <- getSymbolicLinkStatus path
      guard (isRegularFile status)
      pure (modificationTimeHiRes status)

spec_unsavedFolders :: Spec
spec_unsavedFolders = do
  let digestOf text = dataDigest (Left text)
      -- a folder as vi leaves it
      folderIn unsaved name = do
        let folder = unsaved </> name
        createDirectoryIfMissing True folder
        writeFile (folder </> "1.txt") ("edited" :: ByteString)
        markStored folder (map digestOf ["edited", "before"])
        pure folder
      inDays days = addUTCTime (days * nominalDay) <$> getCurrentTime
      add name text folder = writeFile (folder </> name) (text :: ByteString)
      removing name days change = withSystemTempDirectory "ge-unsaved" \unsaved -> do
        folder <- folderIn unsaved name
        () <- change folder
        before <- listDirectory folder
        inDays days >>= removeStoredFolders unsaved
        isThere <- doesPathExist folder
        when isThere $ listDirectory folder `shouldReturn` before
        length <$> listDirectory unsaved `shouldReturn` (if isThere then 1 else 0)
        pure (not isThere)
  for_
    [ ("one that was marked more than a day ago", "vi-aB3xyz", 1.1, const (pure ())),
      ("one with a backup of the text before", "vi-aB3xyz", 1.1, \folder -> add "1.txt~" "before" folder >> markStored folder (map digestOf ["edited", "before"])),
      ("one that another process didn't finish", "removing-aB3xyz", 1.1, \folder -> removeFile (folder </> "1.txt"))
    ]
    \(what, name, days, change) ->
      it ("removes " <> what) $ removing name days change `shouldReturn` True
  for_
    [ ("one that was marked within a day", "vi-aB3xyz", 0.9, const (pure ())),
      ("one that was marked in the future", "vi-aB3xyz", -3, const (pure ())),
      ("an old one without a mark", "vi-aB3xyz", 400, \folder -> removeFile (folder </> storedMark)),
      ("one whose mark was cut off", "vi-aB3xyz", 2, add storedMark (take 60 (encodeUtf8 (hashHex (digestOf "edited"))))),
      ("one whose file has changed", "vi-aB3xyz", 2, add "1.txt" "edited again"),
      ( "one whose file had changed before the mark",
        "vi-aB3xyz",
        2,
        \folder -> do
          add "1.txt" "edited again" folder
          setModificationTime (folder </> "1.txt") =<< inDays (-1)
      ),
      ("one whose file was saved again as it was", "vi-aB3xyz", 2, \folder -> setModificationTime (folder </> "1.txt") =<< inDays 1),
      ( "one with another file",
        "vi-aB3xyz",
        2,
        \folder -> do
          add "1.txt.save" "unsaved" folder
          markStored folder [digestOf "edited"]
      ),
      ("one with a symlink", "vi-aB3xyz", 2, \folder -> createSymbolicLink "1.txt" (folder </> "link")),
      ("one with a folder", "vi-aB3xyz", 2, createDirectoryIfMissing True . (</> "more")),
      ("a folder of another name", "vi-aB3xyz copy", 2, const (pure ()))
    ]
    \(what, name, days, change) ->
      it ("leaves " <> what) $ removing name days change `shouldReturn` False
  it "follows no symlink to a folder or a mark" $ withSystemTempDirectory "ge-unsaved" \scratch -> do
    let unsaved = scratch </> "unsaved"
    other <- folderIn scratch "vi-other1"
    folder <- folderIn unsaved "vi-marked"
    createSymbolicLink other (unsaved </> "vi-linked")
    removeFile (folder </> storedMark)
    createSymbolicLink (other </> storedMark) (folder </> storedMark)
    inDays 2 >>= removeStoredFolders unsaved
    sort <$> listDirectory unsaved `shouldReturn` ["vi-linked", "vi-marked"]
    for_ [other, folder] \dir -> length <$> listDirectory dir `shouldReturn` 2
  it "does nothing if it can't remove a folder, or if there is none" $
    withSystemTempDirectory "ge-unsaved" \unsaved -> do
      folder <- folderIn unsaved "vi-aB3xyz"
      now <- inDays 2
      removeStoredFolders (unsaved </> "missing") now
      bracket_ (setFileMode unsaved 0o500) (setFileMode unsaved 0o700) $ removeStoredFolders unsaved now
      length <$> listDirectory folder `shouldReturn` 2
  it "removes each folder once when several processes do it" $
    withSystemTempDirectory "ge-unsaved" \unsaved -> do
      for_ [100 .. 149 :: Int] \n -> folderIn unsaved ("vi-abc" <> show n)
      now <- inDays 2
      replicateConcurrently_ 8 (removeStoredFolders unsaved now)
      listDirectory unsaved `shouldReturn` []

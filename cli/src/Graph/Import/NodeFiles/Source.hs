{-# LANGUAGE MultiWayIf #-}

-- | The files in the directory of a graph of node files, as its import checks
-- them (docs/storage-sync-next/imports-types-and-migration.md, "Importing node
-- files"): whether one changed meanwhile, which can't be read, and what the
-- conflict copies are, which it leaves out
module Graph.Import.NodeFiles.Source
  ( SourceFiles,
    SourceFile (..),
    Kind (..),
    sourceFiles,
    otherFiles,
    changesBetween,
    isNodeFile,
    isDataFile,
    isAway,
    besideMissingNodeFiles,
    copiesOfMissing,
    withConflictCopies,
    notDownloaded,
    notFiles,
    describeConflictCopies,
    downloadCommand,
    shownTime,
    userAttributes,
    shownName,
    counted,
    upToThree,
    spec_sourceFiles,
  )
where

import DAL.DirectoryFormat (legacyNodeDataFile)
import Data.ByteString.Lazy qualified as L
import Data.Char (isDigit)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time (utcToLocalZonedTime)
import Data.Time.Clock.POSIX (POSIXTime, posixSecondsToUTCTime)
import Graph.Fsck (classifyFileName, isKeptFileOf)
import Models.NID
import Models.Path.Parse (quoteLabel)
import MyPrelude
import System.Directory
  ( createDirectory,
    createFileLink,
    listDirectory,
    removeFile,
    removePathForcibly,
  )
import System.Directory.ExtendedAttributes (extendedAttributes)
import System.FilePath (splitExtension, takeFileName)
import System.Posix.Files
  ( FileStatus,
    createNamedPipe,
    fileID,
    fileSize,
    getFileStatus,
    getSymbolicLinkStatus,
    isDirectory,
    isRegularFile,
    isSymbolicLink,
    modificationTimeHiRes,
  )
import System.Posix.Types (FileID)
import System.Process.Typed (proc, readProcess_)
import Utils.PrintedCommand (shellCommand, shellWord)
import Utils.Testing

-- | What tells whether a file has changed
data SourceFile = SourceFile
  { kind :: !Kind,
    size :: !Int64,
    modified :: !POSIXTime,
    inode :: !FileID
  }
  deriving stock (Eq, Show, Generic)

data Kind
  = File
  | -- | a file whose content iCloud has taken off this device
    Evicted
  | -- | a file of which iCloud has a newer version than the one on this device
    Outdated
  | -- | a pipe, a socket or a device, which reading would wait for
    Waiting
  | Directory
  | -- | a link that leads to nothing
    BrokenLink
  deriving stock (Eq, Ord, Show, Generic)

type SourceFiles = Map FilePath SourceFile

-- | The node files and data files that are in the directory now, by name, with
-- iCloud's placeholders and conflict copies of them. None if it is gone. The
-- first argument says of a file whether it is 'Evicted' or 'Outdated'.
sourceFiles :: (FilePath -> IO (Maybe Kind)) -> FilePath -> IO SourceFiles
sourceFiles lacking dir = do
  names <- fromMaybe [] <$> unlessMissing (listDirectory dir)
  mapFromList . catMaybes <$> for (filter isOfNode names) \name ->
    fmap (name,) <$> look (dir </> name)
  where
    -- a link counts as the file that it leads to, if it does
    look path =
      try (getFileStatus path) >>= \case
        Right status -> unlessMissing (look' path status)
        Left (_ :: IOError) -> unlessMissing (fileOf Nothing <$> getSymbolicLinkStatus path)
    look' path status = do
      lacks <- if isRegularFile status then lacking path else pure Nothing
      pure (fileOf lacks status)
    unlessMissing action =
      (Just <$> action) `catch` \e ->
        if isDoesNotExistError e then pure Nothing else throwIO e

isOfNode :: FilePath -> Bool
isOfNode name = isJust (nodeOfFile name <|> placeholderOf name <|> (nodeOfFile =<< originalOf name))

-- | What else is in the directory, but for what macOS puts there: the copies
-- that `fix` kept of node files, and what ge doesn't know. A file that iCloud
-- hasn't downloaded has its own name here, and is said to be that.
otherFiles :: FilePath -> IO ([Text], [Text])
otherFiles dir = do
  names <- filter (not . isOfNode) <$> listDirectory dir
  pure . bimap (map shown) (map shown) . partition (isKept . fst) $
    sort [(file, file /= name) | name <- names, let file = fromMaybe name (stoodFor name), not (isOfMacOS file)]
  where
    shown (file, isPlaceholder) = shownName file <> (if isPlaceholder then ", not downloaded from iCloud" else "")
    isKept file = any ((`isKeptFileOf` file) . fst) (classifyFileName file)
    isOfMacOS file =
      "._" `isPrefixOf` file
        || file `elem` [".DS_Store", ".localized", "Icon\r", ".Spotlight-V100", ".Trashes", ".fseventsd", ".TemporaryItems", ".DocumentRevisions-V100"]

-- | Given the kind, if its status doesn't show that
fileOf :: Maybe Kind -> FileStatus -> SourceFile
fileOf known s =
  SourceFile
    { kind =
        if
          | Just kind <- known -> kind
          | isRegularFile s -> File
          | isDirectory s -> Directory
          | isSymbolicLink s -> BrokenLink
          | otherwise -> Waiting,
      size = fromIntegral (fileSize s),
      modified = modificationTimeHiRes s,
      inode = fileID s
    }

-- | In local time
shownTime :: POSIXTime -> IO Text
shownTime t =
  pack . formatTime defaultTimeLocale "%Y-%m-%d %H:%M" <$> utcToLocalZonedTime (posixSecondsToUTCTime t)

-- | The files that differ, each with how. The system can take the content of a
-- file away or bring it back at any time, which is no change. To hear of a newer
-- version is one.
changesBetween :: SourceFiles -> SourceFiles -> [Text]
changesBetween old new =
  [ quoteLabel (pack name) <> how
  | name <- toList (keysSet old <> keysSet new),
    how <- case (lookup name old, lookup name new) of
      (Nothing, _) -> [" was added"]
      (_, Nothing) -> [" was removed"]
      (before, now) -> [" was changed" | fmap downloaded before /= fmap downloaded now]
  ]
  where
    downloaded f = f {kind = if f.kind == Evicted then File else f.kind}

-- | Whether this is the name of a node file
isNodeFile :: FilePath -> Bool
isNodeFile name = maybe False snd (classifyFileName name)

-- | Whether this is the name of a data file
isDataFile :: FilePath -> Bool
isDataFile name =
  any ((== name) . takeFileName . legacyNodeDataFile "" . fst) (classifyFileName name)

-- | The node whose node file or data file has this name
nodeOfFile :: FilePath -> Maybe NID
nodeOfFile name = guard (isNodeFile name || isDataFile name) *> (fst <$> classifyFileName name)

-- | The node whose file iCloud hasn't downloaded, if this is the name of what
-- stands for that file
placeholderOf :: FilePath -> Maybe NID
placeholderOf = stoodFor >=> nodeOfFile

-- | The name of the file that iCloud hasn't downloaded, if this is that of what
-- stands for one
stoodFor :: FilePath -> Maybe FilePath
stoodFor = stripPrefix "." >=> stripSuffix ".icloud"

-- | The name without the number that iCloud puts before the extension of a
-- second version of a file, a conflict copy
originalOf :: FilePath -> Maybe FilePath
originalOf name = do
  let (stem, extension) = splitExtension name
      (first', rest) = break (== ' ') stem
  number <- stripPrefix " " rest
  guard (not (null number) && all isDigit number)
  pure (first' <> extension)

-- | The names of the files that have conflict copies here
withConflictCopies :: SourceFiles -> Set FilePath
withConflictCopies files =
  setFromList [original | (name, f) <- mapToList files, isNothing (insteadOfFile f.kind), Just original <- [originalOf name]]

-- | Whether the newest content that this device knows of isn't on it
isAway :: Kind -> Bool
isAway kind = kind `elem` [Evicted, Outdated]

-- | The nodes whose files iCloud hasn't downloaded, whether that is the node
-- file, whether it is 'Evicted' or 'Outdated', and the name of the file or of
-- what stands for it, as in versions of macOS before 14
notDownloaded :: SourceFiles -> [(NID, Bool, Kind, FilePath)]
notDownloaded files =
  [ (n, isNodeFile file, kind, name)
  | (name, f) <- mapToList files,
    (kind, file) <- [(f.kind, name) | isAway f.kind] <> [(Evicted, file) | file <- toList (stoodFor name)],
    Just n <- [nodeOfFile file]
  ]

-- | What may hold nodes whose files are missing: placeholders, all in one
-- line, and conflict copies, a line for each file. Both with commands for a
-- shell. The first argument is the directory.
besideMissingNodeFiles :: FilePath -> SourceFiles -> (Maybe Text, [Text])
besideMissingNodeFiles dir files =
  ( justIfTrue (not (null missing)) $
      counted (length missing) "node file" <> " not downloaded from iCloud. To download: " <> downloadCommand dir missing,
    toList (Map.filterWithKey (\original _ -> isNodeFile original) (copiesOfMissing dir files))
  )
  where
    missing = [(kind, name) | (_, True, kind, name) <- notDownloaded files]

-- | By the names of the files that aren't there but have conflict copies, which
-- these are, with a command for a shell
copiesOfMissing :: FilePath -> SourceFiles -> Map FilePath Text
copiesOfMissing dir files = Map.mapWithKey copied copies
  where
    copies =
      Map.fromListWith
        (flip (<>))
        [ (original, [name])
        | (name, f) <- mapToList files,
          isNothing (insteadOfFile f.kind),
          Just original <- [originalOf name],
          isJust (nodeOfFile original),
          original `notMember` files
        ]
    copied original names =
      intercalate " and " (map shownName names)
        <> " may be the missing "
        <> pack original
        <> case names of
          [name]
            | ("." <> original <> ".icloud") `notMember` files ->
                ". To use it: " <> command ["mv -n", dir </> name, dir </> original]
          _ -> ". To use one, take the number out of its name"
    command = \case
      program : paths -> shellCommand (unwords (pack program : map (shellWord . pack) paths))
      [] -> ""

-- | A command for a shell that has iCloud download these files of the directory.
-- It names each file, since brctl(1) promises nothing for a directory. Many are
-- found by what they are, but nothing that a shell can ask shows that a file is
-- 'Outdated', so if one is, this goes through all files of nodes.
downloadCommand :: FilePath -> [(Kind, FilePath)] -> Text
downloadCommand dir files =
  shellCommand
    if length files > 5
      then "find -H " <> word dir <> " -maxdepth 1 \\( " <> among <> " -o -name '.*.icloud' \\) -exec brctl download {} \\;"
      else intercalate "; " ["brctl download " <> word (dir </> name) | (_, name) <- files]
  where
    among
      | Outdated `elem` map fst files = "-name '*.json' -o -name '*.data'"
      | otherwise = "-flags +dataless"
    word = shellWord . pack

-- | The nodes of which something else has the name of the data file, and what
notFiles :: SourceFiles -> [(NID, Text)]
notFiles files =
  [ (n, what)
  | (name, f) <- mapToList files,
    isDataFile name,
    Just n <- [nodeOfFile name],
    Just what <- [insteadOfFile f.kind]
  ]

-- | What it is, if it isn't a file
insteadOfFile :: Kind -> Maybe Text
insteadOfFile = \case
  File -> Nothing
  Evicted -> Nothing
  Outdated -> Nothing
  Waiting -> Just "a pipe, a socket or a device"
  Directory -> Just "a directory"
  BrokenLink -> Just "a link that leads to no file"

counted :: Int -> Text -> Text
counted 1 what = "1 " <> what
counted count what = tshow count <> " " <> what <> "s"

-- | The first three of these lines, and how many more there are
upToThree :: [Text] -> [Text]
upToThree ls = take 3 ls <> ["and " <> tshow (length ls - 3) <> " more" | length ls > 3]

-- | What each conflict copy is, with whether the original has all of it
describeConflictCopies :: FilePath -> SourceFiles -> IO [(Bool, Text)]
describeConflictCopies dir files =
  for
    [(name, f, original) | (name, f) <- mapToList files, isNothing (insteadOfFile f.kind), Just original <- [originalOf name]]
    \(name, f, original) ->
      second (shownName name <>) <$> case lookup original files of
        Nothing -> pure (False, " is the only one, since there is no " <> pack original)
        Just o
          | Just what <- insteadOfFile o.kind ->
              pure (False, " is the only one, since " <> pack original <> " is " <> what)
        Just o
          | any isAway [f.kind, o.kind] ->
              pure (False, " can't be compared with " <> pack original <> ", since not both are downloaded")
        Just o ->
          try (if o.size == f.size then sameBytes (dir </> name) (dir </> original) else pure False) <&> \case
            Right True -> (True, " has the same content as " <> pack original)
            Right False -> (False, " differs from " <> pack original)
            Left (e :: IOException) -> (False, " can't be compared with " <> pack original <> " (" <> tshow e <> ")")
  where
    sameBytes a b = withBinaryFile a ReadMode \h -> withBinaryFile b ReadMode \h' ->
      evaluate =<< (==) <$> L.hGetContents h <*> L.hGetContents h'

shownName :: FilePath -> Text
shownName = quoteLabel . pack

-- | The extended attributes of the file that a user sets: Finder's tags and
-- comments, and all that aren't Apple's, which programs may have set too. The
-- system sets the others. Named as the user knows them.
userAttributes :: FilePath -> IO [Text]
userAttributes = fmap (mapMaybe attributeOfUser) . extendedAttributes

-- | What to call the attribute, if a user sets it
attributeOfUser :: Text -> Maybe Text
attributeOfUser = \case
  "com.apple.metadata:_kMDItemUserTags" -> Just "Finder tags"
  "com.apple.metadata:kMDItemFinderComment" -> Just "Finder comments"
  name
    | "com.apple." `isPrefixOf` name -> Nothing
    | otherwise -> Just name

spec_sourceFiles :: Spec
spec_sourceFiles = do
  let id' = "zzzzzzzzzzzz"
      n = unsafeNID "zzzzzzzzzzzz"
  it "knows node files and data files under their exact names only" do
    for_ [".json", ".data"] \extension -> nodeOfFile (id' <> extension) `shouldBe` Just n
    for_ [id' <> ".DATA", id' <> ".png", id' <> ".data.tmp", id' <> " .json", id' <> ".json.unparsable", id', "notes.txt"] \name -> do
      nodeOfFile name `shouldBe` Nothing
      placeholderOf name `shouldBe` Nothing
      (nodeOfFile =<< originalOf name) `shouldBe` Nothing
  it "knows what iCloud makes of them" do
    placeholderOf ("." <> id' <> ".data.icloud") `shouldBe` Just n
    placeholderOf ("." <> id' <> ".json.icloud") `shouldBe` Just n
    for_ ["." <> id' <> ".png.icloud", id' <> ".data.icloud", "." <> id' <> ".data"] \name ->
      placeholderOf name `shouldBe` Nothing
    originalOf (id' <> " 12.json") `shouldBe` Just (id' <> ".json")
    for_ [id' <> " x.data", id' <> " .data", "notes 2.data", id' <> " 2.png"] \name ->
      (nodeOfFile =<< originalOf name) `shouldBe` Nothing
  it "says that a conflict copy is the only one if its original is no file" $
    withSystemTempDirectory "conflict-copies" \dir -> do
      let original = dir </> id' <> ".data"
          copy = id' <> " 2.data"
          said = map snd <$> (describeConflictCopies dir =<< sourceFiles (\_ -> pure Nothing) dir)
          onlyOne why = [shownName copy <> " is the only one, since " <> why]
      writeFile (dir </> copy) "x"
      said `shouldReturn` onlyOne ("there is no " <> pack id' <> ".data")
      createFileLink "nowhere" original
      said `shouldReturn` onlyOne (pack id' <> ".data is a link that leads to no file")
      removeFile original
      createDirectory original
      said `shouldReturn` onlyOne (pack id' <> ".data is a directory")
      removePathForcibly original
      createNamedPipe original 0o600
      said `shouldReturn` onlyOne (pack id' <> ".data is a pipe, a socket or a device")
      -- a link to a file is one
      removeFile original
      createFileLink copy original
      said `shouldReturn` [shownName copy <> " has the same content as " <> pack id' <> ".data"]
  it "names a conflict copy of a missing node file also if iCloud has its content" $
    withSystemTempDirectory "conflict-copies" \dir -> do
      writeFile (dir </> id' <> " 2.json") "x"
      files <- sourceFiles (\_ -> pure (Just Evicted)) dir
      let (_, copies) = besideMissingNodeFiles dir files
      [(shownName (id' <> " 2.json") <> " may be the missing ") `isPrefixOf` copy | copy <- copies] `shouldBe` [True]
  it "names each file to download, or has the shell find them if they are many" do
    downloadCommand "/g" [(Evicted, "a"), (Outdated, "b")] `shouldBe` "`brctl download /g/a; brctl download /g/b`"
    downloadCommand "/a b" (replicate 6 (Evicted, "a"))
      `shouldBe` "`find -H '/a b' -maxdepth 1 \\( -flags +dataless -o -name '.*.icloud' \\) -exec brctl download {} \\;`"
  it "has the shell find outdated files too, if they are many" $
    withSystemTempDirectory "a b" \dir -> do
      let names = [show i <> id' <> extension | i <- [1 .. 3 :: Int], extension <- [".json", ".data"]] <> ["." <> id' <> ".json.icloud"]
      for_ ("notes.md" : names) \name -> writeFile (dir </> name) "x"
      -- what would be downloaded, instead of a download
      let said = downloadCommand dir ((Outdated, "a") : replicate 5 (Evicted, "a"))
          command = T.replace "brctl download" "/bin/echo" (T.dropAround (== '`') said)
      (out, _) <- readProcess_ (proc "/bin/sh" ["-c", unpack command])
      lines (decodeUtf8 (toStrict out)) `shouldMatchList` map (pack . (dir </>)) names
  it "reads no conflict copy to compare it if iCloud has its content or that of the original" $
    withSystemTempDirectory "conflict-copies" \dir -> do
      let (original, copy) = (id' <> ".data", id' <> " 2.data")
      for_ [original, copy] \name -> writeFile (dir </> name) "x"
      for_ [(name, kind) | name <- [original, copy], kind <- [Evicted, Outdated]] \(name, kind) -> do
        files <- sourceFiles (\file -> pure (justIfTrue (file == dir </> name) kind)) dir
        describeConflictCopies dir files
          `shouldReturn` [(False, shownName copy <> " can't be compared with " <> pack original <> ", since not both are downloaded")]
  it "counts all else but what macOS puts there, and the copies that fix kept apart" $
    withSystemTempDirectory "other-files" \dir -> do
      for_
        ( [id' <> ".json", id' <> ".data", "." <> id' <> ".data.icloud", id' <> " 2.data"]
            <> [".DS_Store", "._" <> id' <> ".data", ".localized", ".gitignore", "notes.txt", ".photo.jpg.icloud", "." <> id' <> " 3.data.icloud"]
            <> [id' <> ".json.unparsable", "." <> id' <> ".json.unparsable-2.icloud"]
        )
        \name -> writeFile (dir </> name) ""
      otherFiles dir
        `shouldReturn` ( [shownName (id' <> ".json.unparsable"), shownName (id' <> ".json.unparsable-2") <> ", not downloaded from iCloud"],
                         ["\".gitignore\"", "\"notes.txt\"", "\"photo.jpg\", not downloaded from iCloud", shownName (id' <> " 3.data") <> ", not downloaded from iCloud"]
                       )

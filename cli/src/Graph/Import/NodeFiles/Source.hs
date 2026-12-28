{-# LANGUAGE MultiWayIf #-}

-- | The files in the directory of a graph of node files, as its import checks
-- them (docs/storage-sync-next/imports-types-and-migration.md, "Importing node
-- files"): whether one changed meanwhile, and which it doesn't know
module Graph.Import.NodeFiles.Source
  ( SourceFiles,
    SourceFile (..),
    Kind (..),
    sourceFiles,
    changesBetween,
    isNodeFile,
    isDataFile,
    unknownFiles,
    describeUnknown,
    describeUnknownIn,
    shownTime,
    userAttributes,
    spec_unknownFiles,
  )
where

import DAL.DirectoryFormat (legacyNodeDataFile, metadataFile)
import Data.ByteString.Lazy qualified as L
import Data.Char (isDigit)
import Data.Text qualified as T
import Data.Time (utcToLocalZonedTime)
import Data.Time.Clock.POSIX (POSIXTime, posixSecondsToUTCTime)
import Graph.Fsck (classifyFileName)
import Models.NID
import Models.Path.Parse (quoteLabel)
import MyPrelude hiding (aside)
import System.Directory (listDirectory, pathIsSymbolicLink)
import System.Directory.ExtendedAttributes (extendedAttributes)
import System.FilePath (takeFileName)
import System.Posix.Files
  ( FileStatus,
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
import Utils.Base62 (isBase62Char)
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
  | -- | a pipe or a device, which reading would wait for
    Waiting
  | Directory
  | -- | a link that leads to nothing
    BrokenLink
  deriving stock (Eq, Show, Generic)

type SourceFiles = Map FilePath SourceFile

-- | What is in the directory now, by name. None if it is gone.
sourceFiles :: FilePath -> IO SourceFiles
sourceFiles dir = do
  names <- fromMaybe [] <$> unlessMissing (listDirectory dir)
  -- which Finder adds
  mapFromList . catMaybes <$> for (filter (/= ".DS_Store") names) \name ->
    fmap (name,) <$> look (dir </> name)
  where
    -- a link counts as the file that it leads to, if it does
    look path =
      (Just . fileOf <$> getFileStatus path) `catch` \(_ :: IOError) ->
        unlessMissing (fileOf <$> getSymbolicLinkStatus path)
    unlessMissing action =
      (Just <$> action) `catch` \e ->
        if isDoesNotExistError e then pure Nothing else throwIO e

fileOf :: FileStatus -> SourceFile
fileOf s =
  SourceFile
    { kind =
        if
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

-- | The files that differ, each with how
changesBetween :: SourceFiles -> SourceFiles -> [Text]
changesBetween old new =
  [ quoteLabel (pack name) <> how
  | name <- toList (keysSet old <> keysSet new),
    how <- case (lookup name old, lookup name new) of
      (Nothing, _) -> [" was added"]
      (_, Nothing) -> [" was removed"]
      (before, now) -> [" was changed" | before /= now]
  ]

-- | Whether this is the name of a node file
isNodeFile :: FilePath -> Bool
isNodeFile name = maybe False snd (classifyFileName name)

-- | Whether this is the name of a data file
isDataFile :: FilePath -> Bool
isDataFile name =
  any ((== name) . takeFileName . legacyNodeDataFile "" . fst) (classifyFileName name)

-- | What is neither a node file nor a data file
unknownFiles :: SourceFiles -> SourceFiles
unknownFiles = filterWithKey \name f -> not (f.kind == File && (isNodeFile name || isDataFile name))

-- | What the file with this name is, as far as that can be told, and what to do
-- about it. Of the files' contents, only a conflict copy is read, and what it is
-- a copy of.
--
-- Given the command that moves the file with this name aside: none here may
-- delete or overwrite a file.
describeUnknownIn :: (FilePath -> Text) -> FilePath -> SourceFiles -> FilePath -> SourceFile -> IO Text
describeUnknownIn aside dir files name f = case conflictCopyOf name of
  Just (original, n) | f.kind == File -> (shownName name <>) <$> compared original n
  _
    | ".icloud" `isSuffixOf` name || isNodeFile name -> pure (describeUnknown name f.kind)
    | otherwise -> pure (describeUnknown name f.kind <> ". This moves it aside, in a shell: " <> aside name)
  where
    compared original n
      | Just o <- lookup original files,
        o.kind == File = do
          isLink <- pathIsSymbolicLink (dir </> original)
          if isLink
            then pure (" may be what " <> pack original <> " leads to, which is only a link. Make that a file of its own first")
            else comparedWith original o
      | ("." <> original <> ".icloud") `member` files =
          pure (" is a copy of " <> pack original <> ", which iCloud hasn't downloaded: download that first")
      | original `member` files =
          pure (" is a copy of " <> pack original <> ", which is no file itself. See to that first")
      | isNodeFile original = pure $ case otherCopies original of
          [] -> " is all that there is of the file of " <> tshow n <> ". This makes it that file, in a shell: " <> putting original
          others -> oneOf original others
      | isFile (nodeFile n) = pure $ case otherCopies original of
          [] -> " is the only data of " <> tshow n <> ", which has none now. This makes it its data, in a shell: " <> putting original
          others -> oneOf original others
      | (_ : _) <- nodeCopies =
          pure (" is data of " <> tshow n <> ", whose own file " <> nodeFile' <> " isn't there, but only " <> quoted nodeCopies <> ". See to that first, and then import again to see what to do with the data")
      | otherwise =
          pure (" is data of " <> tshow n <> ", but there is no such node, so nothing in the graph uses it. This moves it aside, in a shell: " <> aside name)
      where
        nodeFile' = pack (nodeFile n)
        nodeCopies =
          otherCopies (nodeFile n) <> filter (`member` files) [nodeFile n, "." <> nodeFile n <> ".icloud"]
    isFile other = maybe False ((== File) . (.kind)) (lookup other files)
    otherCopies original = [other | other <- keys files, other /= name, (fst <$> conflictCopyOf other) == Just original]
    quoted = intercalate " and " . map shownName
    oneOf original others =
      " and "
        <> quoted others
        <> " are copies of "
        <> pack original
        <> ", which isn't there. Look at them, and make only the right one that file, in a shell: "
        <> putting original
    comparedWith original o = do
      same <-
        if o.size == f.size
          then try (sameBytes (dir </> name) (dir </> original))
          else pure (Right False)
      case same of
        Right True ->
          pure (" has the same bytes as " <> pack original <> ", so it isn't needed. This moves it aside, in a shell: " <> aside name)
        Right False -> do
          (copy, first') <- (,) <$> sizeAndDate f <*> sizeAndDate o
          pure $
            " differs from "
              <> pack original
              <> ". It has "
              <> copy
              <> ", and "
              <> pack original
              <> " has "
              <> first'
              <> (if isNodeFile original then ". An edge may be only in the copy, so read both (that they differ is no error): " else ". Compare them, such as with this (that they differ is no error): ")
              <> shellCommand (unwords [if isNodeFile original then "diff" else "cmp", path name, path original])
              <> ". If the copy isn't needed, this moves it aside, in a shell: "
              <> aside name
        Left (e :: IOException) ->
          pure (" can't be compared with " <> pack original <> " (" <> tshow e <> "). Compare them yourself")
    putting original = shellCommand (unwords ["mv -n", path name, path original])
    path = shellWord . pack . (dir </>)
    nodeFile = takeFileName . metadataFile dir
    sizeAndDate file = do
      date <- shownTime file.modified
      pure (tshow file.size <> " bytes of " <> date)
    sameBytes a b = withBinaryFile a ReadMode \h -> withBinaryFile b ReadMode \h' ->
      evaluate =<< (==) <$> L.hGetContents h <*> L.hGetContents h'

-- | What iCloud calls a second version of a file: a number before the
-- extension. With the name of the first, and its node.
conflictCopyOf :: FilePath -> Maybe (FilePath, NID)
conflictCopyOf name = listToMaybe do
  extension <- [".data", ".json"]
  stem <- maybeToList (stripSuffix extension name)
  (digits, ' ' : number) <- [break (== ' ') stem]
  guard (not (null number) && all isDigit number)
  let original = digits <> extension
  guard (isNodeFile original || isDataFile original)
  (n, _) <- maybeToList (classifyFileName original)
  pure (original, n)

-- | The name of a file in quotes. A backtick would begin or end a command
-- ('shellCommand') that stands on the same line.
shownName :: FilePath -> Text
shownName = T.replace "`" "\\96" . quoteLabel . pack

describeUnknown :: FilePath -> Kind -> Text
describeUnknown name kind
  | isNodeFile name || isDataFile name = shown <> " is no file but " <> what
  | kind == Directory = shown <> " is a directory, and what is in it isn't listed"
  | Just n <- nodeInName =
      shown
        <> " may be the "
        <> (if ".json" `isInfixOf` name then "node file" else "data")
        <> " of "
        <> tshow n
        <> ( if ".icloud" `isSuffixOf` name
               then ", which iCloud hasn't downloaded: download it first"
               else ": compare it with the file of that node, if there is one"
           )
  | otherwise = shown
  where
    shown = shownName name
    what = case kind of
      File -> "a file"
      Waiting -> "a pipe or a device"
      Directory -> "a directory"
      BrokenLink -> "a link that leads to no file"
    nodeInName =
      headMay
        [ n
        | word <- T.split (not . isBase62Char) (pack name),
          Just n <- [readMay ('@' : unpack word) :: Maybe NID]
        ]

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

spec_unknownFiles :: Spec
spec_unknownFiles = do
  let file = SourceFile {kind = File, size = 1, modified = 0, inode = 1}
      id' = "zzzzzzzzzzzz"
  it "knows node files and data files under their exact names only" do
    let known = [id' <> ".json", id' <> ".data"]
        others =
          [id' <> ".DATA", id' <> ".png", id' <> ".data.tmp", id' <> " 2.data", id' <> " .json"]
            <> [id' <> ".json.unparsable", "." <> id' <> ".data.icloud", id', "notes.txt"]
    keys (unknownFiles (mapFromList (map (,file) (known <> others)))) `shouldMatchList` others
    keys (unknownFiles (mapFromList (map (,file {kind = Directory}) known))) `shouldMatchList` known
  it "says whose data a file may be, and shows characters that can't be seen" do
    describeUnknown ("." <> id' <> ".data.icloud") File
      `shouldBe` "\".zzzzzzzzzzzz.data.icloud\" may be the data of @zzzzzzzzzzzz, which iCloud hasn't downloaded: download it first"
    describeUnknown (id' <> " 2.json") File `shouldSatisfy` isInfixOf "may be the node file of @zzzzzzzzzzzz: compare"
    conflictCopyOf (id' <> " 12.json") `shouldBe` Just (id' <> ".json", unsafeNID "zzzzzzzzzzzz")
    for_ [id' <> " x.data", id' <> " .data", "notes 2.data", id' <> " 2.png"] \name ->
      conflictCopyOf name `shouldBe` Nothing
    describeUnknown "caf\233" File `shouldBe` "\"caf\233\""
    describeUnknown "Icon\r" File `shouldBe` "\"Icon\\r\""
    describeUnknown "old" Directory `shouldBe` "\"old\" is a directory, and what is in it isn't listed"
    describeUnknown (id' <> ".data") BrokenLink
      `shouldBe` "\"zzzzzzzzzzzz.data\" is no file but a link that leads to no file"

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
    userAttributes,
    spec_unknownFiles,
  )
where

import DAL.DirectoryFormat (legacyNodeDataFile)
import Data.Text qualified as T
import Data.Time.Clock.POSIX (POSIXTime)
import Graph.Fsck (classifyFileName)
import Models.NID
import Models.Path.Parse (quoteLabel)
import MyPrelude
import System.Directory (listDirectory)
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
    shown = quoteLabel (pack name)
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
    describeUnknown "caf\233" File `shouldBe` "\"caf\233\""
    describeUnknown "Icon\r" File `shouldBe` "\"Icon\\r\""
    describeUnknown "old" Directory `shouldBe` "\"old\" is a directory, and what is in it isn't listed"
    describeUnknown (id' <> ".data") BrokenLink
      `shouldBe` "\"zzzzzzzzzzzz.data\" is no file but a link that leads to no file"

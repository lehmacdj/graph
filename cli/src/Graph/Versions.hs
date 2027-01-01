-- | The contents of a node's data as the user sees them: one, or several that
-- different devices wrote at the same time, which are in conflict
-- (docs/storage-sync/data-conflicts-in-use.md)
module Graph.Versions
  ( DataContent (..),
    SeenVersions (..),
    QuotedContent (..),
    ContentHere (..),
    ifHere,
    versionName,
    contentNamed,
    listContents,
    describeContent,
    conflictError,
    nameConflictNote,
    commandAt,
    renderSize,
    spec_versions,
  )
where

import Data.ByteString.Builder (byteStringHex, toLazyByteString)
import Data.Text qualified as T
import Error.UserError
import Models.Command (VersionName (..))
import Models.NID
import MyPrelude hiding (at)
import Text.Printf (printf)
import Utils.PrintedCommand (geCommand)
import Utils.Testing

-- | One of the contents, with who wrote it first and when
data DataContent = DataContent
  { -- | its SHA-256 hash, or none for a deletion
    hash :: Maybe ByteString,
    size :: Int,
    device :: Text,
    -- | in the user's local time, by the offset from UTC of that moment
    writtenAt :: LocalTime
  }
  deriving stock (Eq, Show, Generic)

-- | One of the contents as a list shows it, for which it has to be read to its
-- end
data QuotedContent = QuotedContent
  { content :: DataContent,
    -- | the start of its first line, if it is text on this device
    start :: Maybe Text,
    -- | not if it is on this device, but damaged or in a file that can't be read
    isReadable :: Bool
  }
  deriving stock (Eq, Show, Generic)

-- | The writes that a node's data was from when a user saw it, for a later
-- transaction to replace: for each the number that its change has in the
-- database, which never changes, and its place in the change
newtype SeenVersions = SeenVersions [(Int64, Int64)]
  deriving stock (Eq, Show, Generic)

-- | What this device has of a content
data ContentHere a
  = Here a
  | NotHere
  | -- | its file doesn't hold it, which counts as absent, or can't be read, with
    -- what to tell the user
    Damaged UserError
  | NotReadable UserError

ifHere :: ContentHere a -> Maybe a
ifHere = \case
  Here found -> Just found
  _ -> Nothing

hex :: DataContent -> Maybe Text
hex c = decodeUtf8 . toStrict . toLazyByteString . byteStringHex <$> c.hash

-- | How the user names one of the contents: by the first digits of its hash, at
-- least 6 and as many as tell it from the others
versionName :: [DataContent] -> DataContent -> Text
versionName contents c = case hex c of
  Nothing -> "^deleted"
  Just digits ->
    let others = [d | Just d <- map hex contents, d /= digits]
        tellsApart k = not (any (take k digits `isPrefixOf`) others)
        enough = fromMaybe (length digits) (find tellsApart [6 .. length digits])
     in "^" <> take enough digits

-- | The content that the user named, or what the error is, which lists them
contentNamed ::
  LocalTime ->
  NID ->
  [DataContent] ->
  VersionName ->
  Either ([QuotedContent] -> UserError) DataContent
contentNamed now n contents name = case filter isNamed contents of
  [c] -> Right c
  [] -> refuse "none" "no-such-version"
  _ -> refuse "more than one" "ambiguous-version"
  where
    isNamed c = case (name, hex c) of
      (DeletedVersion, digits) -> isNothing digits
      (VersionPrefix prefix, digits) -> maybe False (toLower prefix `isPrefixOf`) digits
    typed = case name of
      DeletedVersion -> "^deleted"
      VersionPrefix prefix -> "^" <> prefix
    refuse howMany code = Left \quoted ->
      OtherError . intercalate "\n" $
        ( howMany
            <> " of the versions of the data of "
            <> tshow n
            <> " is "
            <> typed
            <> " ("
            <> code
            <> ")"
            <> if null contents then "; it has no data" else ":"
        )
          : listContents now quoted

-- | A line for each of the contents
listContents :: LocalTime -> [QuotedContent] -> [Text]
listContents now quotedContents =
  [ T.stripEnd ("  " <> intercalate "  " (zipWith (`T.justifyLeft` ' ') widths row))
  | row <- rows
  ]
  where
    rows =
      [ [ versionName contents c,
          if isNothing c.hash then "no data" else renderSize c.size,
          c.device,
          timeOf now contents c,
          if q.isReadable then maybe "" quoted q.start else "can't be read"
        ]
      | q <- quotedContents,
        let c = q.content
      ]
    contents = map (.content) quotedContents
    widths = [maximumOr0 [length (cell i row) | row <- rows] | i <- [0 .. 4]]
    maximumOr0 = foldr max 0
    cell i row = fromMaybe "" (index row i)
    quoted t = "\"" <> t <> "\""

-- | One of the contents in a sentence: @^3fa2c1 (iPhone, Oct 28 14:05)@
describeContent :: LocalTime -> [DataContent] -> DataContent -> Text
describeContent now contents c =
  versionName contents c <> " (" <> c.device <> ", " <> timeOf now contents c <> ")"

-- | When it was written: with seconds if another of the contents was written
-- in the same minute, and with the year if that is not the current one
timeOf :: LocalTime -> [DataContent] -> DataContent -> Text
timeOf now contents c = pack (format (day <> " %H:%M" <> seconds) c.writtenAt)
  where
    format = formatTime defaultTimeLocale
    day = if format "%Y" now == format "%Y" c.writtenAt then "%b %-d" else "%b %-d %Y"
    minute = format "%Y-%m-%d %H:%M" . (.writtenAt)
    isAmbiguous = length (filter ((== minute c) . minute) contents) > 1
    seconds = if isAmbiguous then ":%S" else ""

renderSize :: Int -> Text
renderSize bytes
  | bytes < 1000 = tshow bytes <> if bytes == 1 then " byte" else " bytes"
  | otherwise = go (fromIntegral bytes / 1000) ["KB", "MB", "GB"]
  where
    go :: Double -> [Text] -> Text
    go x units = case units of
      _ : rest@(_ : _) | x >= 999.95 -> go (x / 1000) rest
      unit : _ -> pack (printf "%.1f" x) <> " " <> unit
      [] -> tshow bytes <> " bytes"

-- | Why a command that needs the data of the node did nothing
conflictError :: LocalTime -> NID -> [QuotedContent] -> UserError
conflictError now n contents =
  OtherError . intercalate "\n" $
    [ "the data of "
        <> tshow n
        <> " is in conflict between "
        <> tshow (length contents)
        <> " versions (data-conflict):"
    ]
      <> listContents now contents
      <> [ "open one with "
             <> commandAt n ("vi " <> example)
             <> ", keep one with "
             <> commandAt n ("sd " <> example)
             <> ", or give each its own node with "
             <> commandAt n "split"
         ]
  where
    example = anExample contents

-- | What a listing says of a label, as the user sees it, whose name is in
-- conflict: the data of this node
nameConflictNote :: LocalTime -> Text -> NID -> [QuotedContent] -> Text
nameConflictNote now label n contents =
  intercalate "\n" $
    [ "the name of the label "
        <> label
        <> " is in conflict between "
        <> tshow (length contents)
        <> " versions (label-name-conflict):"
    ]
      <> listContents now contents
      <> ["keep one with " <> commandAt n ("sd " <> anExample contents)]

-- | A command of @ge@ for the node, as a message gives it to the user. The
-- prompt is often elsewhere: the message can be of a command inside of @at@, of
-- one that reads several nodes, or of @ge -e@.
commandAt :: NID -> Text -> Text
commandAt n command = geCommand ("at " <> tshow n <> " " <> command)

-- | How to name one of the contents that has data, and that can be kept if there
-- is one
anExample :: [QuotedContent] -> Text
anExample contents =
  maybe "^deleted" (versionName (map (.content) contents) . (.content)) $
    find (.isReadable) written <|> headMay written
  where
    written = filter (isJust . (.content.hash)) contents

spec_versions :: Spec
spec_versions = do
  let time = parseTimeOrError True defaultTimeLocale "%Y-%m-%d %H:%M:%S" :: String -> LocalTime
      now = time "2026-12-01 00:00:00"
      content h at = DataContent (Just h) 1234 "iPhone" (time at)
      quoted c = QuotedContent c ("text" <$ c.hash) True
      a = content "\x3f\xa2\xc1\x11" "2026-10-28 14:03:01"
      b = content "\x9b\x07\xe2\x11" "2026-10-28 14:05:00"
      almostA = content "\x3f\xa2\xc1\x12" "2025-10-28 14:03:01"
      deleted = DataContent Nothing 0 "Mac (this device)" (time "2026-10-28 14:03:59")
      named contents =
        bimap (\refuse -> show (refuse (map quoted contents))) (versionName contents)
          . contentNamed now (smallNID 1) contents
  it "names a content by as many digits as it needs" do
    map (versionName [a, b, deleted]) [a, b, deleted]
      `shouldBe` ["^3fa2c1", "^9b07e2", "^deleted"]
    versionName [a, almostA] a `shouldBe` "^3fa2c111"
  it "finds a content by any digits that only it begins with" do
    named [a, b] (VersionPrefix "3") `shouldBe` Right "^3fa2c1"
    named [a, b] (VersionPrefix "9B07") `shouldBe` Right "^9b07e2"
    let refusedListing parts = either (\e -> all (`isInfixOf` e) parts) (const False)
    named [a, almostA] (VersionPrefix "3f")
      `shouldSatisfy` refusedListing ["(ambiguous-version)", "^3fa2c111 ", "^3fa2c112 "]
    for_ [DeletedVersion, VersionPrefix "4"] \name ->
      named [a, b] name `shouldSatisfy` refusedListing ["(no-such-version)", "^3fa2c1 ", "^9b07e2 "]
  it "lists the contents in columns" $
    lines (tshow (conflictError now (smallNID 1) (map quoted [a, deleted, b, almostA {hash = Just "x"}])))
      `shouldBe` [ "the data of @000000000001 is in conflict between 4 versions (data-conflict):",
                   "  ^3fa2c1   1.2 KB   iPhone             Oct 28 14:03:01    \"text\"",
                   "  ^deleted  no data  Mac (this device)  Oct 28 14:03:59",
                   "  ^9b07e2   1.2 KB   iPhone             Oct 28 14:05       \"text\"",
                   "  ^78       1.2 KB   iPhone             Oct 28 2025 14:03  \"text\"",
                   "open one with `at @000000000001 vi ^3fa2c1`, keep one with `at @000000000001 sd ^3fa2c1`, or give each its own node with `at @000000000001 split`"
                 ]
  it "says which contents can't be read, and doesn't suggest them" do
    let shown = lines (tshow (conflictError now (smallNID 1) [QuotedContent a Nothing False, quoted b]))
    take 1 (drop 1 shown) `shouldBe` ["  ^3fa2c1  1.2 KB  iPhone  Oct 28 14:03  can't be read"]
    drop 3 shown `shouldBe` ["open one with `at @000000000001 vi ^9b07e2`, keep one with `at @000000000001 sd ^9b07e2`, or give each its own node with `at @000000000001 split`"]
  it "writes sizes with a unit" $
    map renderSize [0, 1, 999, 1000, 999950, 5000000]
      `shouldBe` ["0 bytes", "1 byte", "999 bytes", "1.0 KB", "1.0 MB", "5.0 MB"]

-- | How the media type of a content is found
-- (docs/storage-sync-next/imports-types-and-migration.md, "How a type is
-- found"): from what file(1) says of it and, if that only is that it is text or
-- data, from the text. "Effect.IOWrapper.FileTypeOracle" asks file(1).
module Models.ContentType
  ( refinedType,
    isUnspecific,
    usualExtension,
    spec_usualExtension,
    test_typeVectors,
  )
where

import Data.Aeson
import Data.ByteArray.Encoding (Base (Base16), convertFromBase)
import Data.Char (isAsciiLower, isDigit, isSpace)
import Data.Set qualified as Set
import Data.Text qualified as T
import Models.MimeType
import MyPrelude
import Utils.Testing

-- | The type of a content, given what file(1) says of it and the names or URLs
-- that it is imported from
refinedType :: MimeType -> [Text] -> ByteString -> MimeType
refinedType answer names content
  | isUnspecific answer, Right text <- eitherDecodeUtf8 content, not (T.any (== '\0') text) = textType names text
  | otherwise = answer

-- | Whether an answer of file(1) says no more than that it is text or data
isUnspecific :: MimeType -> Bool
isUnspecific =
  (
    `elem`
      [ MimeType "text" "plain",
        MimeType "application" "octet-stream",
        -- of an empty file, and of empty input
        MimeType "inode" "x-empty",
        MimeType "application" "x-empty"
      ]
  )

textType :: [Text] -> Text -> MimeType
textType names text
  | not (null filled) && all isURL filled = MimeType "text" "uri-list"
  | any (isMarkdownName . pathOf) names || Set.size (markdownSigns ls) >= 2 =
      MimeType "text" "markdown"
  | otherwise = MimeType "text" "plain"
  where
    ls = [fromMaybe l (T.stripSuffix "\r" l) | l <- T.splitOn "\n" text]
    filled = filter (not . isBlank) ls
    isMarkdownName name = any (`T.isSuffixOf` toLower name) [".md", ".markdown"]
    -- a file's name, or the path of a URL
    pathOf name
      | "://" `T.isInfixOf` name = T.takeWhile (`notElem` ['?', '#']) name
      | otherwise = name

isBlank :: Text -> Bool
isBlank = T.all isSpace

isURL :: Text -> Bool
isURL l = case T.uncons scheme of
  Just (c, cs) ->
    isAsciiLower (charToLower c)
      && T.all (\d -> isAsciiLower (charToLower d) || isDigit d || d `elem` ['+', '.', '-']) cs
      && T.length rest > 3
      && not (T.any isSpace rest)
  Nothing -> False
  where
    (scheme, rest) = T.breakOn "://" l

data MarkdownSign = Heading | Link | Fence | Task | List | Bold | TableLine
  deriving stock (Eq, Ord)

-- | The different signs of Markdown outside of fenced code
markdownSigns :: [Text] -> Set MarkdownSign
markdownSigns = go Nothing
  where
    -- the first argument is the kind of the list item that a list would go on
    -- from
    go _ [] = mempty
    go lastItem (l : ls)
      | opensFence l,
        (_, _ : after) <- break closesFence ls =
          insertSet Fence (go Nothing after)
      | otherwise =
          setFromList [sign | (sign, isIn) <- signsOfLine, isIn l]
            <> (if isJust item && item == lastItem then singletonSet List else mempty)
            <> go (item <|> guard (isBlank l || startsWithSpace l) *> lastItem) ls
      where
        item = listItem l
    signsOfLine =
      [(Heading, isHeading), (Link, hasLink), (Task, isTask), (Bold, hasBold), (TableLine, isTableLine)]
    startsWithSpace = maybe False (isSpace . fst) . T.uncons

opensFence, closesFence :: Text -> Bool
opensFence = maybe False (T.all (/= '`')) . afterFence
closesFence = maybe False isBlank . afterFence

afterFence :: Text -> Maybe Text
afterFence l = guard (T.length spaces <= 3) *> T.stripPrefix "```" rest
  where
    (spaces, rest) = T.span (== ' ') l

-- | What marks the line as an item of a list
listItem :: Text -> Maybe Char
listItem l = case T.uncons start of
  Just (c, rest) | c `elem` ['-', '*', '+'], isFollowed rest -> Just c
  _ -> case T.uncons afterDigits of
    Just (c, rest)
      | not (null digits), T.length digits <= 9, c `elem` ['.', ')'], isFollowed rest -> Just c
    _ -> Nothing
  where
    start = T.stripStart l
    (digits, afterDigits) = T.span isDigit start

-- | Whether spaces and then something else come next
isFollowed :: Text -> Bool
isFollowed rest =
  not (null spaces) && maybe False (not . isSpace . fst) (T.uncons after)
  where
    (spaces, after) = T.span (== ' ') rest

isHeading, hasLink, isTask, hasBold, isTableLine :: Text -> Bool
isHeading l = T.length signs `elem` [1 .. 6] && isFollowed rest
  where
    (signs, rest) = T.span (== '#') l
hasLink l = any isLink (T.breakOnAll "](" l)
  where
    isLink (before, after) =
      T.any (== '[') (T.takeWhileEnd (/= ']') before)
        && not (null target)
        && ")" `T.isPrefixOf` end
      where
        (target, end) = T.span (\c -> c `notElem` ['(', ')'] && not (isSpace c)) (drop 2 after)
isTask l = case unpack (take 6 (T.stripStart l)) of
  [bullet, ' ', '[', mark, ']', ' '] -> bullet `elem` ['-', '*', '+'] && mark `elem` [' ', 'x', 'X']
  _ -> False
hasBold l = or (zipWith3 isBold parts (drop 1 parts) (drop 2 parts))
  where
    parts = T.groupBy (\a b -> (a == '*') == (b == '*')) l
    isBold before text after =
      all ("**" `T.isPrefixOf`) [before, after]
        && not (T.any (== '*') text)
        && T.strip text == text
isTableLine l = length cells >= 2 && all isRule cells
  where
    inner = T.strip l
    cells =
      map T.strip . T.splitOn "|" $
        let start = fromMaybe inner (T.stripPrefix "|" inner)
         in fromMaybe start (T.stripSuffix "|" start)
    isRule cell =
      let start = fromMaybe cell (T.stripPrefix ":" cell)
          dashes = fromMaybe start (T.stripSuffix ":" start)
       in not (null dashes) && T.all (== '-') dashes

-- | The extension that files of the type usually have
usualExtension :: MimeType -> Maybe Text
usualExtension mime = lookup (tshow mime) table
  where
    table :: Map Text Text
    table =
      mapFromList
        [ ("application/gzip", "gz"),
          ("application/json", "json"),
          ("application/pdf", "pdf"),
          ("application/xml", "xml"),
          ("application/zip", "zip"),
          ("audio/mpeg", "mp3"),
          ("audio/x-m4a", "m4a"),
          ("audio/x-wav", "wav"),
          ("image/bmp", "bmp"),
          ("image/gif", "gif"),
          ("image/heic", "heic"),
          ("image/jpeg", "jpg"),
          ("image/png", "png"),
          ("image/svg+xml", "svg"),
          ("image/tiff", "tiff"),
          ("image/webp", "webp"),
          ("text/css", "css"),
          ("text/csv", "csv"),
          ("text/html", "html"),
          ("text/javascript", "js"),
          ("text/markdown", "md"),
          ("text/plain", "txt"),
          ("text/rtf", "rtf"),
          ("text/uri-list", "uri"),
          ("text/x-c", "c"),
          ("text/x-python", "py"),
          ("text/x-script.python", "py"),
          ("text/x-shellscript", "sh"),
          ("text/xml", "xml"),
          ("video/mp4", "mp4"),
          ("video/quicktime", "mov"),
          ("video/webm", "webm"),
          ("video/x-matroska", "mkv")
        ]

spec_usualExtension :: Spec
spec_usualExtension =
  it "is known of some types" do
    usualExtension (MimeType "text" "markdown") `shouldBe` Just "md"
    usualExtension (MimeType "text" "unheard-of") `shouldBe` Nothing

data Case = Case
  { note :: Text,
    hex :: Text,
    file :: Text,
    name :: Maybe Text,
    type' :: Text
  }

instance FromJSON Case where
  parseJSON = withObject "case" \o ->
    Case <$> o .: "note" <*> o .: "hex" <*> o .: "file" <*> o .:? "name" <*> o .: "type"

newtype Cases = Cases [Case]

instance FromJSON Cases where
  parseJSON = withObject "vectors" \o -> Cases <$> o .: "cases"

-- | The shared vectors, docs/storage-sync-vectors/types.json
test_typeVectors :: IO TestTree
test_typeVectors = do
  let vectorsFile = "../docs/storage-sync-vectors/types.json"
  Cases cases <- readFile vectorsFile >>= either fail pure . eitherDecodeStrict
  pure $
    testGroup
      "type vectors"
      [ testCase (unpack c.note) do
          content <- either fail pure (convertFromBase Base16 (encodeUtf8 c.hex))
          answer <- maybe (fail "no type") pure (parseMimeType c.file)
          tshow (refinedType answer (toList c.name) content) @?= c.type'
      | c <- cases
      ]

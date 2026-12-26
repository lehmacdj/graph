-- | What the content of a file shows of its type
-- (docs/storage-sync-next/imports-types-and-migration.md, "How a type is
-- found"). "Effect.IOWrapper.FileTypeOracle" asks file(1), and "Graph.TypeTree"
-- finds the type from this and the graph's types.
module Models.ContentType
  ( Evidence (..),
    Shown (..),
    examine,
    pdf,
    isWebPage,
    extensionOf,
    spec_extensionOf,
  )
where

import Data.Char (isAsciiLower, isDigit, isSpace)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Models.MimeType
import MyPrelude
import Utils.Testing

-- | What is known of a content before the transaction that writes it. It
-- doesn't hold on to the content once it is evaluated.
data Evidence = Evidence
  { shown :: !Shown,
    -- | what file(1) says
    answer :: MimeType,
    -- | whether it has two signs of Markdown, if it is text
    looksLikeMarkdown :: !Bool,
    -- | the names or URLs that it is imported from, the first one first
    names :: [Text]
  }
  deriving stock (Eq, Show, Generic)

data Shown
  = -- | nothing but URLs
    Bookmark
  | OtherText
  | -- | a kind that file(1) recognizes, and that isn't text
    Kind MimeType
  | Unrecognized
  | Empty
  deriving stock (Eq, Show, Generic)

-- | What a content shows, given what file(1) says of it and the names or URLs
-- that it is imported from
examine :: MimeType -> [Text] -> ByteString -> Evidence
examine answer names content = Evidence {..}
  where
    shown = case eitherDecodeUtf8 content of
      _ | null content -> Empty
      Right text
        | answer /= pdf,
          not (T.any (== '\0') text) ->
            if isBookmark (linesOf text) then Bookmark else OtherText
      _
        | answer.type' == "text" -> OtherText
        | answer == MimeType "application" "octet-stream" -> Unrecognized
        | otherwise -> Kind answer
    looksLikeMarkdown =
      shown == OtherText && Set.size (markdownSigns (linesOf (T.decodeUtf8Lenient content))) >= 2

-- | which can be all text, but isn't for people to read as one
pdf :: MimeType
pdf = MimeType "application" "pdf"

linesOf :: Text -> [Text]
linesOf text = [fromMaybe l (T.stripSuffix "\r" l) | l <- T.splitOn "\n" text]

isBookmark :: [Text] -> Bool
isBookmark ls = not (null filled) && all isURL filled
  where
    filled = filter (not . isBlank) ls

-- | Whether the content is a web page and the name a URL. A page about
-- @README.md@ has such an address and isn't Markdown.
isWebPage :: Evidence -> Text -> Bool
isWebPage e name = isUrlName name && e.answer == MimeType "text" "html"

isUrlName :: Text -> Bool
isUrlName = ("://" `T.isInfixOf`)

-- | The extension of a file's name, or of the path of a URL, in lowercase
extensionOf :: Text -> Maybe Text
extensionOf name = do
  (before, e) <- pure (T.breakOnEnd "." file)
  guard (not (null before || null e))
  pure (toLower e)
  where
    file
      | isUrlName name = T.takeWhileEnd (/= '/') path
      | otherwise = name
    -- without the domain, which has dots too
    path = T.dropWhile (/= '/') . T.takeWhile (`notElem` ['?', '#']) . drop 3 . snd $ T.breakOn "://" name

spec_extensionOf :: Spec
spec_extensionOf = do
  it "is what follows the last dot of a name, in lowercase" do
    map extensionOf ["a.tar.GZ", ".profile", "a.", "a", ""]
      `shouldBe` [Just "gz", Just "profile", Nothing, Nothing, Nothing]
  it "is that of the last part of a URL's path" do
    map extensionOf ["https://a.com/x.d/y.PNG?z=1.md#a.b", "https://a.com", "https://a.com?x=y.md", "https://a.com/x.d/y"]
      `shouldBe` [Just "png", Nothing, Nothing, Nothing]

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

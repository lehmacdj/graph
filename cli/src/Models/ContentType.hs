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
    spec_examine,
  )
where

import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as L
import Data.Char (isAsciiLower, isDigit, isSpace)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TL
import Data.Text.Normalize qualified as Normalize
import Models.MimeType
import MyPrelude hiding (is, shows)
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
-- that it is imported from. The content is read once, in pieces that aren't
-- kept, however long it or its lines are, and only as far as it may be text.
examine :: MimeType -> [Text] -> LByteString -> Evidence
examine answer names content = Evidence {..}
  where
    (shown, looksLikeMarkdown)
      | L.null content = (Empty, False)
      -- (U+0000 stands for what isn't UTF-8, since text has neither)
      | otherwise = go True atStart (TL.toChunks (TL.decodeUtf8With (\_ _ -> Just '\0') pieces))
    -- Decoding takes time that grows with the square of a piece's size if much
    -- of it isn't UTF-8.
    pieces = L.fromChunks (concatMap split (L.toChunks content))
    split bytes
      | null bytes = []
      | (piece, others) <- B.splitAt 4096 bytes = piece : split others
    go isClean !found = \case
      []
        | isClean && isBookmark lastFound -> (Bookmark, False)
        | otherwise -> (OtherText, Set.size lastFound.signs >= 2)
      chunk : later
        | isClean' || answer.type' == "text" -> go isClean' (T.foldl' readChar found chunk) later
        | answer == MimeType "application" "octet-stream" -> (Unrecognized, False)
        | otherwise -> (Kind answer, False)
        where
          isClean' = isClean && answer /= pdf && not (T.elem '\0' chunk)
      where
        lastFound = endLine found

-- | which can be all text, but isn't for people to read as one
pdf :: MimeType
pdf = MimeType "application" "pdf"

-- | Whether the content is a web page and the name a URL. A page about
-- @README.md@ has such an address and isn't Markdown.
isWebPage :: Evidence -> Text -> Bool
isWebPage e name = isUrlName name && e.answer == MimeType "text" "html"

isUrlName :: Text -> Bool
isUrlName = ("://" `T.isInfixOf`)

-- | The extension of a file's name, or of the path of a URL, in lowercase and in
-- NFC, as labels are: names of files on a Mac are often in NFD
extensionOf :: Text -> Maybe Text
extensionOf name = do
  (before, e) <- pure (T.breakOnEnd "." file)
  guard (not (null before || null e))
  pure (Normalize.normalize Normalize.NFC (toLower e))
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
  it "is in NFC" do
    extensionOf "a.E\x301" `shouldBe` Just "\233"
  it "is that of the last part of a URL's path" do
    map extensionOf ["https://a.com/x.d/y.PNG?z=1.md#a.b", "https://a.com", "https://a.com?x=y.md", "https://a.com/x.d/y"]
      `shouldBe` [Just "png", Nothing, Nothing, Nothing]

-- * Lines

-- | What the lines so far show
data Found = Found
  { -- | what the line that is being read can still be
    line :: [(Fact, Check)],
    hasURL :: Bool,
    -- | whether each line is a URL or blank
    onlyURLs :: Bool,
    -- | the different signs of Markdown outside of fenced code
    signs :: Set MarkdownSign,
    -- | the kind of the list item that a list would go on from
    lastItem :: Maybe Char,
    -- | the signs before a line that opens a fence. Only a line that closes it
    -- makes what is between them code: until then, 'signs' has theirs too.
    beforeFence :: Maybe (Set MarkdownSign)
  }

data MarkdownSign = Heading | Link | Fence | Task | List | Bold | TableLine
  deriving stock (Eq, Ord, Show)

-- | What a line can be
data Fact
  = Blank
  | URL
  | StartsWithSpace
  | OpensFence
  | ClosesFence
  | -- | an item of a list, with what marks it
    Item Char
  | Shows MarkdownSign
  deriving stock (Eq, Show)

atStart :: Found
atStart = Found facts False True mempty Nothing Nothing

isBookmark :: Found -> Bool
isBookmark found = found.hasURL && found.onlyURLs

readChar :: Found -> Char -> Found
readChar found = \case
  '\n' -> endLine found
  c -> found {line = feedAll (Just c) found.line}

endLine :: Found -> Found
endLine found
  | Just before <- found.beforeFence,
    is ClosesFence =
      next {signs = insertSet Fence before, lastItem = Nothing, beforeFence = Nothing}
  | otherwise =
      next
        { signs =
            found.signs
              <> setFromList [sign | Shows sign <- true]
              <> setFromList [List | isJust item, item == found.lastItem],
          lastItem = item <|> guard (is Blank || is StartsWithSpace) *> found.lastItem,
          beforeFence = found.beforeFence <|> guard (is OpensFence) $> found.signs
        }
  where
    true = [fact | (fact, Done True) <- feedAll Nothing found.line]
    is = (`elem` true)
    item = headMay [c | Item c <- true]
    next =
      found
        { line = facts,
          hasURL = found.hasURL || is URL,
          onlyURLs = found.onlyURLs && (is URL || is Blank)
        }

-- | What tells whether a line is something, given its characters one by one and
-- then nothing. It keeps none of them, since a line can be as long as the text.
data Check
  = Done Bool
  | More (Maybe Char -> Check)

feed :: Maybe Char -> Check -> Check
feed c = \case
  More next -> next c
  done -> done

-- | Without those that turn out false
feedAll :: Maybe Char -> [(Fact, Check)] -> [(Fact, Check)]
feedAll c = \case
  [] -> []
  (fact, check) : others -> case feed c check of
    Done False -> feedAll c others
    check' -> let !others' = feedAll c others in (fact, check') : others'

-- | One character like this, and then the rest
one :: (Char -> Bool) -> Check -> Check
one p next = More \case
  Just c | p c -> next
  _ -> Done False

-- | At most so many characters like this, and then the rest
upTo :: Int -> (Char -> Bool) -> Check -> Check
upTo n p next = More \case
  Just c | n > 0, p c -> upTo (n - 1) p next
  c -> feed c next

-- | All characters like this that come next, and then the rest
skipping :: (Char -> Bool) -> Check -> Check
skipping p next = loop
  where
    loop = More \case
      Just c | p c -> loop
      c -> feed c next

string :: String -> Check -> Check
string s next = foldr (one . (==)) next s

toEnd :: (Char -> Bool) -> Check
toEnd p = skipping p (More (Done . isNothing))

facts :: [(Fact, Check)]
facts =
  [ (Blank, toEnd isSpace),
    (URL, isURL),
    (StartsWithSpace, one isSpace (Done True)),
    (OpensFence, fence (toEnd (/= '`'))),
    (ClosesFence, fence (toEnd isSpace)),
    (Shows Heading, one (== '#') (upTo 5 (== '#') followed)),
    (Shows Link, hasLink),
    (Shows Task, skipping isSpace . one isBullet . string " [" . one (`elem` [' ', 'x', 'X']) $ string "] " (Done True)),
    (Shows Bold, hasBold),
    (Shows TableLine, isTableLine)
  ]
    <> [(Item c, skipping isSpace (one (== c) followed)) | c <- bullets]
    <> [(Item c, skipping isSpace (one isDigit (upTo 8 isDigit (one (== c) followed)))) | c <- ['.', ')']]
  where
    bullets = ['-', '*', '+']
    isBullet = (`elem` bullets)
    fence = upTo 3 (== ' ') . string "```"
    -- spaces and then something else
    followed = one (== ' ') (skipping (== ' ') (one (not . isSpace) (Done True)))

isURL :: Check
isURL =
  one isLetter . skipping isSchemeChar . string "://" . one (not . isSpace) $
    skipping (not . isSpace) (upTo 1 (== '\r') (toEnd (const False)))
  where
    isLetter = isAsciiLower . charToLower
    isSchemeChar c = isLetter c || isDigit c || c `elem` ['+', '.', '-']

-- | Text in square brackets, with a target in parentheses right after it
hasLink :: Check
hasLink = go False False Nothing
  where
    -- (forced for each character, or a long line would take gigabytes)
    -- whether a bracket is open, whether the last character closed one, and
    -- whether the target has something, if this is in one
    go !isOpen !hasClosed !target = More \case
      Nothing -> Done False
      Just '(' -> go isOpen False (justIfTrue hasClosed False)
      Just ')' | target == Just True -> Done True
      Just c ->
        go
          (c == '[' || isOpen && c /= ']')
          (c == ']' && isOpen)
          (guard (c /= ')' && not (isSpace c)) *> target $> True)

-- | Text between two stars or more, without spaces at its ends
hasBold :: Check
hasBold = skipping (/= '*') (one (== '*') (stars False))
  where
    stars areTwo = More \case
      Nothing -> Done False
      Just '*' -> stars True
      Just c
        | areTwo, not (isSpace c) -> text False
        | otherwise -> hasBold
    text !endsInSpace = More \case
      Nothing -> Done False
      Just '*'
        | endsInSpace -> stars False
        | otherwise -> afterText
      Just c -> text (isSpace c)
    -- after the first star that follows the text
    afterText = More \case
      Nothing -> Done False
      Just '*' -> Done True
      Just _ -> hasBold

-- | The line between a table's heading and its rows, of two cells or more
isTableLine :: Check
isTableLine = skipping isSpace (upTo 1 (== '|') (cell False))
  where
    cell hasOther =
      skipping isSpace . upTo 1 (== ':') . one (== '-') . skipping (== '-') . upTo 1 (== ':') . skipping isSpace $
        More \case
          Nothing -> Done hasOther
          Just '|' -> skipping isSpace $ More \case
            Nothing -> Done hasOther
            c -> feed c (cell True)
          _ -> Done False

spec_examine :: Spec
spec_examine = do
  let text `shows` expected = do
        let content = encodeUtf8 text
            inPieces = L.fromChunks (map B.singleton (B.unpack content))
        for_ [L.fromStrict content, inPieces] \bytes -> do
          let e = examine (MimeType "text" "plain") [] bytes
          (text, e.shown, e.looksLikeMarkdown) `shouldBe` (text, fst expected, snd expected)
      words' = replicate 100000 'x' <> " "
  it "reads content in pieces, also within a line and a character" do
    ("https://a.com/\233\r\n\r\nHTTP://b" `shows` (Bookmark, False))
    ("https://a.com\r\r\n" `shows` (OtherText, False))
    ((words' <> "[\233](a) " <> words' <> "**\233**") `shows` (OtherText, True))
    ((words' <> "[a] (a) " <> words' <> "** a**") `shows` (OtherText, False))
  it "takes work in proportion to the size for what isn't UTF-8" do
    -- Decoded at once, this takes minutes, which allocations don't show. In
    -- pieces it takes a second.
    let content = L.fromStrict (B.replicate 1500000 255)
    e <- timeout 30000000 (evaluate (examine (MimeType "text" "plain") [] content))
    fmap (.shown) e `shouldBe` Just OtherText
  it "reads what isn't text only up to the piece that shows it" do
    let zip' = MimeType "application" "zip"
        text = B.replicate 4096 97
    for_ [0, 1, 200] \before -> do
      let content = L.fromChunks (replicate before text <> [B.cons 255 text, error "read on"])
      (examine zip' [] content).shown `shouldBe` Kind zip'
  it "takes only a fence that is closed for code" do
    ("# a\n```\n**b**" `shows` (OtherText, True))
    ("```\n# a\n**b**\n[c](d)\n```" `shows` (OtherText, False))
    ("- a\n```\nb\n```\n- c" `shows` (OtherText, False))
  it "takes what isn't UTF-8 or has U+0000 for text only if file(1) does" do
    let shownFor answer bytes = (examine answer [] bytes).shown
        zip' = MimeType "application" "zip"
    for_ ["a\0", "https://a\0", "a\255", "\195"] \bytes -> do
      shownFor zip' bytes `shouldBe` Kind zip'
      shownFor (MimeType "application" "octet-stream") bytes `shouldBe` Unrecognized
      shownFor (MimeType "text" "plain") bytes `shouldBe` OtherText
    shownFor pdf "a" `shouldBe` Kind pdf
    shownFor zip' "a" `shouldBe` OtherText

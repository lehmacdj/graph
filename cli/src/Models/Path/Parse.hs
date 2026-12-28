-- | Megaparsec support for parsing strings that make up paths.
-- Generic over the custom error type, it doesn't throw any.
module Models.Path.Parse where

import Control.Monad.Reader (local)
import Data.Char (isDigit, isPrint, ord)
import Data.Functor
import Graph.SystemNodes (originNID, systemNodeNID, tagsNID)
import Models.NID
import Models.Path.Here
import Models.Path.ParsedPath
import MyPrelude hiding (many, try)
import Text.Megaparsec (try)
import Text.Megaparsec.Char (char)
import Utils.Base62 (isBase62Char)
import Utils.Parsing
import Utils.Testing

-- | The text of a label
pTransition :: Parser Text
pTransition = expectingLabel TextOnly (lexeme pLabelText) <?> "<transition>"

-- | A label that stands here
expectingLabel :: LabelForm -> Parser a -> Parser a
expectingLabel form p = do
  h <- asks (.here)
  -- what is beside it in a wrong line isn't what will be there
  drop' <- bool id alone <$> isWrong
  expecting (ALabel form (drop' <$> h)) p

-- | Read what stands in this too
standing :: Around ParsedPath -> Parser a -> Parser a
standing a = local \o -> o {here = (\h -> h {around = h.around <> [a]}) <$> o.here}

pLabelText :: Parser Text
pLabelText = try pWord <|> unlexedStringLiteral
  where
    pWord = do
      word <- takeWhile1P Nothing isIdentChar
      when (word == ".") $
        fail "a label with the text . is written \".\""
      pure word

-- | A label as a path writes it ('TypedLabel'''). No space separates its text
-- from its id, since @a \@N@ can be two arguments of a command.
pTypedLabel :: Parser NID -> Parser TypedLabel
pTypedLabel = pTypedLabelAs TextOrId

-- | 'pTypedLabel' where a parser beside it reads the other labels
pTypedLabelAs :: LabelForm -> Parser NID -> Parser TypedLabel
pTypedLabelAs form pNID =
  expectingLabel form (lexeme member <|> withText) <?> "<transition>"
  where
    member =
      memberLabel
        <$ try (char '.' *> notFollowedBy (satisfy isIdentChar))
    withText = do
      text <- pLabelText
      (ById (Just text) <$> (lookAhead (char '@') *> pNID))
        <|> (ByText text <$ whitespace)

-- | Whether a label is written as a plain word, without quotes: one that
-- 'pTransition' reads whole. The word @.@ is the member label.
isPlainLabel :: Text -> Bool
isPlainLabel t = not (null t) && all isIdentChar t && t /= "."

renderTypedLabel :: TypedLabel -> Text
renderTypedLabel = renderTypedLabelWith renderLabel

-- | 'renderTypedLabel', given how a text is written
renderTypedLabelWith :: (Text -> Text) -> TypedLabel -> Text
renderTypedLabelWith written = \case
  ByText t -> written t
  l | l == memberLabel -> "."
  ById t n -> maybe "*" written t <> tshow n

-- | A label as a path writes it, which 'pTransition' reads back: as a
-- plain word when it is one ('isPlainLabel'), otherwise quoted
-- ('quoteLabel').
renderLabel :: Text -> Text
renderLabel t
  | isPlainLabel t = t
  | otherwise = quoteLabel t

-- | A label between double quotes, which 'unlexedStringLiteral reads back.
-- Printable characters are written as they are, others as escapes: the
-- quote and the backslash as @\\\"@ and @\\\\@, a newline, tab or
-- carriage return as @\\n@, @\\t@ and @\\r@, anything else by its decimal
-- code. A digit right after a decimal code is written as one too, since
-- the parser does not take the @\\&@ that would separate them.
quoteLabel :: Text -> Text
quoteLabel t = "\"" <> pack (go False (unpack t)) <> "\""
  where
    -- whether the character before was written as a decimal code
    go :: Bool -> String -> String
    go _ [] = []
    go afterCode (c : cs) = case c of
      '"' -> '\\' : '"' : go False cs
      '\\' -> '\\' : '\\' : go False cs
      '\n' -> '\\' : 'n' : go False cs
      '\t' -> '\\' : 't' : go False cs
      '\r' -> '\\' : 'r' : go False cs
      _
        | isPrint c && not (afterCode && isDigit c) -> c : go False cs
        | otherwise -> '\\' : show (ord c) <> go True cs

test_renderLabel :: TestTree
test_renderLabel =
  testGroup
    "renderLabel"
    [ "a" `rendersAs` "a",
      "it's-a_b.c" `rendersAs` "it's-a_b.c",
      "\233t\233" `rendersAs` "\233t\233",
      "" `rendersAs` "\"\"",
      "." `rendersAs` "\".\"",
      ".." `rendersAs` "..",
      "a b" `rendersAs` "\"a b\"",
      "a!b" `rendersAs` "\"a!b\"",
      "a/b" `rendersAs` "\"a/b\"",
      "\x1F600" `rendersAs` "\"\x1F600\"",
      "say \"hi\"" `rendersAs` "\"say \\\"hi\\\"\"",
      "a\\b" `rendersAs` "\"a\\\\b\"",
      "a\nb\tc" `rendersAs` "\"a\\nb\\tc\"",
      "\1\&2" `rendersAs` "\"\\1\\50\"",
      "\SO\&H" `rendersAs` "\"\\14H\"",
      testProperty "reads back as the label" \(pack -> l) ->
        let read' = runParser (pTransition <* eof) ""
         in either (const Nothing) Just (read' (renderLabel l)) === Just l,
      testProperty "quotes only a label that is not a plain word" $
        \(pack -> l) ->
          ("\"" `isPrefixOf` renderLabel l) === not (isPlainLabel l),
      testProperty "reads back as a path of one label" \(pack -> l) ->
        either (const Nothing) Just (parsePath (renderLabel l))
          === Just (Literal (ByText l))
    ]
  where
    rendersAs l e = testCase (show l) $ renderLabel l @?= e

-- | An id. One that is too short is refused, and the text read on with the last
-- of all ids, which no node has: a new node's is random. So completion finds
-- nothing after it, and after a @!{…}@ with it what there is without that.
pFullNID :: Parser NID
pFullNID = expecting ANodeId (lexeme p) <?> "@<nid>"
  where
    p = do
      offset <- getOffset
      (sourceRange, base62Chars) <- withSourceRange do
        _ <- char '@'
        takeWhile1P Nothing isBase62Char
      when (length base62Chars > nidDigits) $
        fail "too many base62 characters in NID"
      if length base62Chars == nidDigits
        then pure (unsafeNID base62Chars)
        else
          unsafeNID (replicate nidDigits 'z')
            <$ refuse offset IncompleteFullNID {..}

-- | Parse a small integer and convert to NID
pSmallNID :: Parser NID
pSmallNID = lexeme $ smallNID <$> (char '@' *> positiveNumber)

pathTerm :: Parser NID -> Parser ParsedPath
pathTerm pNID =
  try (Absolute <$> pNID)
    <|> try pTag
    <|> (symbol "@" $> One)
    <|> (Literal . ById Nothing <$> (try (char '*' *> lookAhead (char '@')) *> pNID))
    <|> (symbol "*" $> Wild)
    <|> expecting
      (AWord Signed percentNames)
      (choice [symbol ("%" <> name) $> p | (name, p) <- namedPaths])
    <|> between
      (symbol "!{")
      (symbol "}")
      (ExcludingNIDs . setFromList <$> pNID `sepEndBy1` symbol ",")
    <|> (RegexMatch <$> try pRegex)
    <|> (uncurry Directive <$> withSourceRange pDirective)
    <|> (Literal <$> pTypedLabelAs AnyLabel pNID)
    <|> parens (standing InGroup (endingAt ")" (pPath' pNID)))
  where
    pTag :: Parser ParsedPath
    pTag =
      (Absolute tagsNID :/) . Literal
        <$> (char '#' *> standing (After (Absolute tagsNID)) (pTypedLabel pNID))

pDirective :: Parser (Directive 'WithDirectives)
pDirective =
  try (HttpResource <$> lexeme (pHttpUrl <* expecting MoreOfIt (pure ())))
    <|> choice (map (uncurry pNamedDirective) namedDirectives)
    <|> do
      offset <- getOffset
      (sourceRange, expr) <-
        withSourceRange $
          between (symbol "%{") (symbol "}") (many (noneOf ['}']))
      asks (.refusesSplices)
        >>= flip when (refuse offset (SpliceInCommand sourceRange expr))
      pure (Splice expr)

-- | How a directive that is a name after @%@ is written after its name.
data DirectiveForm
  = -- | Nothing follows the name: it stands for this directive.
    BareDirective (Directive 'WithDirectives)
  | -- | Arguments follow in parentheses, which this parses.
    DirectiveArguments (Parser (Directive 'WithDirectives))

-- | The directives that are a name after @%@: what 'pDirective' parses
-- besides URLs and splices, and what completion offers ('percentNames').
namedDirectives :: [(Text, DirectiveForm)]
namedDirectives =
  [ ("history", DirectiveArguments (LocationFromHistory <$> number)),
    ("last", BareDirective (LocationFromHistory 1)),
    ("targets", DirectiveArguments (Targets <$> fromStart pPath)),
    ("all", DirectiveArguments (AllOf <$> asQuery pPath)),
    ("override", DirectiveArguments pOverride)
  ]

-- | Read a path that starts where the command runs, wherever it is written
fromStart :: Parser a -> Parser a
fromStart = asQuery . local (\o -> o {here = (\h -> h {around = []}) <$> o.here})

-- | Read a path that is looked up by itself, also in one that a command makes
asQuery :: Parser a -> Parser a
asQuery = local \o -> o {here = alone <$> o.here, isMade = False}

pNamedDirective :: Text -> DirectiveForm -> Parser (Directive 'WithDirectives)
pNamedDirective name = \case
  BareDirective d -> d <$ symbol ("%" <> name)
  DirectiveArguments p -> pDirectiveNamed name p

-- | The names after @%@ that always mean the same path, so that they are
-- replaced when the path is parsed.
namedPaths :: [(Text, ParsedPath)]
namedPaths =
  [ ("never", Zero),
    ("origin", Absolute originNID),
    ("system-nodes", Absolute systemNodeNID)
  ]

-- | Every name that a path can have after a @%@: 'namedPaths' and
-- 'namedDirectives'. Each is written with its @%@ and the @(@ of its arguments.
percentNames :: [Text]
percentNames =
  ["%" <> n | (n, _) <- namedPaths]
    <> ["%" <> n <> opening f | (n, f) <- namedDirectives]
  where
    opening = \case
      BareDirective _ -> ""
      DirectiveArguments _ -> "("

-- | @{plus = shared}, p@: settings, then the path they apply to.
pOverride :: Parser (Directive 'WithDirectives)
pOverride = do
  settings <-
    between (symbol "{") (symbol "}") $
      option [] (pSettings ["plus", "label-texts"])
  settings' <- foldM addSetting (OverrideSettings Nothing Nothing) settings
  _ <- symbol ","
  Override settings' <$> pPath
  where
    -- the names are those that aren't given yet
    pSettings names = do
      setting@(_, (key, _)) <- pSetting names
      (setting :)
        <$> option [] (symbol "," *> pSettings (filter (/= key) names))
    pSetting names = do
      offset <- getOffset
      (range, setting) <- withSourceRange do
        key <- valueAmong names
        _ <- symbol "="
        value <- valueAmong case key of
          "plus" -> ["shared", "relational"]
          "label-texts" -> ["skip", "wait"]
          _ -> []
        pure (key, value)
      pure ((offset, range), setting)
    addSetting s ((offset, range), (key, value)) = case key of
      "plus" -> case s.plus of
        Just _ -> wrong "The setting plus is given twice"
        Nothing -> case value of
          "shared" -> pure s {plus = Just Shared}
          "relational" -> pure s {plus = Just Relational}
          _ ->
            wrong $
              "Unknown value "
                <> value
                <> " for plus; it accepts shared or relational"
      "label-texts" -> case s.labelTexts of
        Just _ -> wrong "The setting label-texts is given twice"
        Nothing -> case value of
          "skip" -> pure s {labelTexts = Just SkipLabels}
          "wait" -> pure s {labelTexts = Just WaitForTexts}
          _ ->
            wrong $
              "Unknown value "
                <> value
                <> " for label-texts; it accepts skip or wait"
      -- it was a setting once; it limits the walks of the whole path
      "max-repairs" ->
        wrong $
          "max-repairs is not a setting of %override any more: it is an "
            <> "option of mk and tag, written before the path "
            <> "(mk --max-repairs N <path>, with N a positive number or "
            <> "unlimited), since it limits the walks of the whole path; "
            <> "remove the setting max-repairs = "
            <> value
      _ ->
        wrong $
          "Unknown setting "
            <> key
            <> " in %override; the settings are plus and label-texts"
      where
        wrong = (s <$) . refuse offset . InvalidOverrideSetting range

pDirectiveNamed :: Text -> Parser a -> Parser a
pDirectiveNamed name p =
  between (symbol ("%" <> name <> "(")) (symbol ")") $
    endingAt ")" p

-- | Terms joined by @/@, and those joined by @&@, which binds less tightly.
-- Both associate to the left. A @~@ belongs to one term.
pIntersection :: Parser NID -> Parser ParsedPath
pIntersection pNID = chain (:&) (symbol "&") beside steps
  where
    beside l p = asks (.isMade) >>= bool (standing (Beside l) p) p
    steps = chain (:/) (expecting (AWord Operator ["/"]) (symbol "/")) (standing . After) step
    step =
      option False (True <$ symbol "~") >>= \case
        True -> Backwards <$> standing InReverse term
        False -> term
    term = recovering unknownStep (pathTerm pNID)
    -- the reading of an operand is told the ones before it
    chain join operator reading p = p >>= more
      where
        more l =
          ((operator *> (join l <$> reading l p)) >>= more) <|> pure l

-- | When reading on after an error: a step that is wrong, or none where one is
-- missing
unknownStep :: Parser ParsedPath
unknownStep =
  optional (char '%' *> takeWhileP Nothing isIdentChar *> expecting MoreOfIt (pure ()))
    *> whitespace
    $> unknown

-- | A path of which can't be told where it leads, as of a splice
unknown :: ParsedPath
unknown = Directive testRange (Splice "")

-- | Read what one of these characters ends. When reading on after an error,
-- what is left before it is read too, where nothing more can come.
endingAt :: [Char] -> Parser a -> Parser a
endingAt ends p =
  local (\o -> o {ends = ends <> o.ends}) $
    p <* whenReadingOn (skipMany (misplaced anyPath))

-- | Read something that has no place here. If the text ends in its first word,
-- that is not a word to complete.
misplaced :: Parser () -> Parser ()
misplaced p = do
  rest <- getInput
  if any (`begins` rest) [ALabel AnyLabel Nothing, ANodeId, AWord Signed percentNames]
    then takeWhile1P Nothing (const True) *> expecting MoreOfIt (pure ())
    else p

-- | A path, after a character that begins none if there is one, but not after
-- one at which something else goes on ('ends')
anyPath :: Parser ()
anyPath = do
  notFollowedBy . oneOf =<< asks (.ends)
  void p <|> (lexeme anySingle *> void (optional p))
  where
    p = consuming pPath

-- | What this reads, unless that is nothing, as a path can be after an error
consuming :: Parser a -> Parser a
consuming p = match p >>= \(t, x) -> bool (pure x) empty (null t)

-- | The union operators, which share the lowest precedence. A chain of one
-- of them associates to the left; two different ones need parentheses.
pUnionOperator ::
  Parser (SourceRange, Text, ParsedPath -> ParsedPath -> ParsedPath)
pUnionOperator = do
  (range, (op, f)) <-
    withSourceRange $
      (("++", (:++)) <$ string "++")
        <|> (("+", (:+)) <$ string "+")
        <|> (("|", (:||)) <$ string "|")
  whitespace
  pure (range, op, f)

-- | A path, given how an id is written
pPath' :: Parser NID -> Parser ParsedPath
pPath' pNID = do
  first <- operand
  rest <- many do
    offset <- getOffset
    (range, op, f) <- pUnionOperator
    r <- operand
    pure ((offset, range, op), f, r)
  case rest of
    ((_, _, op), _, _) : more
      | (offset, range, op') : _ <-
          [o | (o@(_, _, op'), _, _) <- more, op' /= op] ->
          refuse offset (MixedUnionOperators range op op')
    _ -> pure ()
  pure (foldl' (\l (_, f, r) -> f l r) first rest)
  where
    operand = pIntersection pNID

pPath :: Parser ParsedPath
pPath = pPath' pFullNID

-- | A whole path, with its directives and with space around it: what the
-- path quasiquoter reads, and what a caller that only has a path parses.
parsePath :: Text -> Either ParseErrorBundle' ParsedPath
parsePath = runParser (whitespace *> pPath <* eof) ""

test_pPath :: TestTree
test_pPath =
  testGroup
    "pPath"
    [ "#foo" `parsesTo` (mkAbsolute tagsNID :/ Literal "foo"),
      "@" `parsesTo` One,
      "*" `parsesTo` Wild,
      "%never" `parsesTo` Zero,
      "%origin" `parsesTo` mkAbsolute originNID,
      "%system-nodes/labels"
        `parsesTo` (mkAbsolute systemNodeNID :/ Literal "labels"),
      "~a/%origin" `parsesTo` (Backwards (Literal "a") :/ mkAbsolute originNID),
      -- a path, where these take only ids
      parseFails "!{%origin}",
      parseFails "a%origin",
      parseFails "*%origin",
      parseFails "%origin()",
      "foo" `parsesTo` Literal "foo",
      "@000000000002" `parsesTo` mkAbsolute (smallNID 2),
      parseFails "@asdf",
      "!{ @000000000001, } " `parsesTo` mkExcludingNIDs (setFromList [smallNID 1]),
      "!{@000000000001, @000000000002}" `parsesTo` mkExcludingNIDs (setFromList [smallNID 1, smallNID 2]),
      parseFails "!{@000000000001, @asdf,}",
      "foo/@000000000002" `parsesTo` (Literal "foo" :/ mkAbsolute (smallNID 2)),
      "foo/bar" `parsesTo` (Literal "foo" :/ Literal "bar"),
      "foo@000000000002/bar"
        `parsesTo` (Literal (ById (Just "foo") (smallNID 2)) :/ Literal "bar"),
      "\"a b\"@000000000002"
        `parsesTo` Literal (ById (Just "a b") (smallNID 2)),
      "~*@000000000002"
        `parsesTo` Backwards (Literal (ById Nothing (smallNID 2))),
      "*/@000000000002" `parsesTo` (Wild :/ mkAbsolute (smallNID 2)),
      parseFails "foo@asdf",
      "x/." `parsesTo` (Literal "x" :/ Literal memberLabel),
      ". & y" `parsesTo` (Literal memberLabel :& Literal "y"),
      "x/\".\"" `parsesTo` (Literal "x" :/ Literal "."),
      "..a" `parsesTo` Literal "..a",
      parseFails "foo @000000000002",
      parseFails "* @000000000002",
      parseFails "foo@",
      "regex:\"^foo.*bar$\"" `parsesTo` RegexMatch [re|^foo.*bar$|],
      "~foo/bar" `parsesTo` (Backwards (Literal "foo") :/ Literal "bar"),
      "~foo/~bar" `parsesTo` (Backwards (Literal "foo") :/ Backwards (Literal "bar")),
      "~(foo/~bar)" `parsesTo` Backwards (Literal "foo" :/ Backwards (Literal "bar")),
      "~@" `parsesTo` Backwards One,
      "foo + ~@" `parsesTo` (Literal "foo" :+ Backwards One),
      "~@ & ~@000000000001" `parsesTo` (Backwards One :& Backwards (mkAbsolute (smallNID 1))),
      "(foo/bar)/baz" `parsesTo` (Literal "foo" :/ Literal "bar" :/ Literal "baz"),
      "foo/(bar/baz)" `parsesTo` (Literal "foo" :/ (Literal "bar" :/ Literal "baz")),
      "foo / bar & baz" `parsesTo` (Literal "foo" :/ Literal "bar" :& Literal "baz"),
      "foo/bar&baz+qux"
        `parsesTo` (Literal "foo" :/ Literal "bar" :& Literal "baz" :+ Literal "qux"),
      "foo/bar&baz+qux/%never" `parsesTo` (Literal "foo" :/ Literal "bar" :& Literal "baz" :+ Literal "qux" :/ Zero),
      "foo/bar&(baz+qux)"
        `parsesTo` (Literal "foo" :/ Literal "bar" :& (Literal "baz" :+ Literal "qux")),
      "foo/(bar&baz+qux)/%never" `parsesTo` (Literal "foo" :/ (Literal "bar" :& Literal "baz" :+ Literal "qux") :/ Zero),
      "foo/%targets(@000000000002 + regex:\"^foo$\")/%never"
        `parsesTo` ( Literal "foo"
                       :/ Directive
                         testRange
                         ( Targets
                             (mkAbsolute (smallNID 2) :+ RegexMatch [re|^foo$|])
                         )
                       :/ Zero
                   ),
      "foo/%history(2)/bar"
        `parsesTo` ( Literal "foo"
                       :/ Directive testRange (LocationFromHistory 2)
                       :/ Literal "bar"
                   ),
      -- approximation of the pattern we use to detect paths
      "~*/%{mkAbsolute nid}"
        `parsesTo` (Backwards Wild :/ Directive testRange (Splice "mkAbsolute nid")),
      "regex:\"asdf\"" `parsesTo` RegexMatch [re|asdf|],
      "regex:'asdf'" `parsesTo` RegexMatch [re|asdf|],
      "regex:'\\.'" `parsesTo` RegexMatch [re|\.|],
      "~regex:\"asdf\"" `parsesTo` Backwards (RegexMatch [re|asdf|]),
      "regex:\"x\" & a" `parsesTo` (RegexMatch [re|x|] :& Literal "a"),
      "regex:'x' / a" `parsesTo` (RegexMatch [re|x|] :/ Literal "a"),
      -- escape sequences need to not be interpreted in regexes
      [rq|~regex:"\."|] `parsesTo` Backwards (RegexMatch [re|\.|]),
      -- regression: caught this as an error while working on Graph.Timestamps
      [rq|~regex:"[0-9]{2}:[0-9]{2}:[0-9]{2}\.[0-9]{12}"|]
        `parsesTo` Backwards
          (RegexMatch [re|[0-9]{2}:[0-9]{2}:[0-9]{2}\.[0-9]{12}|]),
      [rq|%{excludedLargeSystemNodes}|]
        `parsesTo` Directive testRange (Splice "excludedLargeSystemNodes"),
      "foo/https://example.com/resource"
        `parsesTo` ( Literal "foo"
                       :/ Directive
                         testRange
                         (HttpResource [qurl|https://example.com/resource|])
                   ),
      "https://example.com/resource / foo"
        `parsesTo` ( Directive
                       testRange
                       (HttpResource [qurl|https://example.com/resource|])
                       :/ Literal "foo"
                   ),
      [rq|"https://example.com/resource"|]
        `parsesTo` Literal "https://example.com/resource",
      parseFails "foo/bar&",
      parseFails "foo/bar&+qux",
      parseFails "foo+",
      parseFails "+foo",
      parseFails "~",
      parseFails "foo~bar",
      parseFails "%last()",
      parseFails "regex:\"",
      -- we could allow this, but seems wise to exclude for ambiguity reasons
      parseFails "!@000000000001",
      parseFails "!{}",
      "a | b" `parsesTo` (Literal "a" :|| Literal "b"),
      "a ++ b" `parsesTo` (Literal "a" :++ Literal "b"),
      "a|b|c" `parsesTo` (Literal "a" :|| Literal "b" :|| Literal "c"),
      "a ++ b/c & d"
        `parsesTo` (Literal "a" :++ Literal "b" :/ Literal "c" :& Literal "d"),
      "(a + b) | c" `parsesTo` ((Literal "a" :+ Literal "b") :|| Literal "c"),
      "a ++ (b | c)" `parsesTo` (Literal "a" :++ (Literal "b" :|| Literal "c")),
      parseFails "a + b | c",
      parseFails "a | b ++ c",
      parseFails "a ++ b + c",
      parseFails "a |",
      parseFails "a +++ b"
    ]
  where
    parsesTo :: Text -> ParsedPath -> TestTree
    parsesTo input =
      testCase ("parse: " ++ show input)
        . testParserParses pPath input
    parseFails :: Text -> TestTree
    parseFails input =
      testCase ("parse fails: " ++ show input) $
        testParserFails (pPath <* eof) input
    mkAbsolute :: NID -> ParsedPath
    mkAbsolute nid = Absolute nid
    mkExcludingNIDs :: Set NID -> ParsedPath
    mkExcludingNIDs nids = ExcludingNIDs nids

test_pDirective :: TestTree
test_pDirective =
  testGroup
    "pDirective"
    [ "%history(23)" `parsesTo` LocationFromHistory 23,
      "%history(-5)" `parsesTo` LocationFromHistory -5,
      "%last" `parsesTo` LocationFromHistory 1,
      "%targets(@000000000002)" `parsesTo` Targets (mkAbsolute (smallNID 2)),
      "%targets(@/foo + #bar)"
        `parsesTo` Targets
          ( (One :/ Literal "foo")
              :+ (mkAbsolute tagsNID :/ Literal "bar")
          ),
      -- this needs to be Haskell code to actually work, but we just want to
      -- parse anything here
      "%override({plus = shared}, a + b)"
        `parsesTo` Override
          (OverrideSettings (Just Shared) Nothing)
          (Literal "a" :+ Literal "b"),
      "%override({label-texts = wait, plus = shared}, a)"
        `parsesTo` Override
          (OverrideSettings (Just Shared) (Just WaitForTexts))
          (Literal "a"),
      "%override({ plus=relational }, %targets(a) + b)"
        `parsesTo` Override
          (OverrideSettings (Just Relational) Nothing)
          (Directive testRange (Targets (Literal "a")) :+ Literal "b"),
      "%override({}, a)"
        `parsesTo` Override
          (OverrideSettings Nothing Nothing)
          (Literal "a"),
      "%{some text here}" `parsesTo` Splice "some text here",
      "%{Absolute nid}" `parsesTo` Splice "Absolute nid",
      "https://example.com/resource"
        `parsesTo` HttpResource [qurl|https://example.com/resource|],
      -- a URL stays as it was typed, also when it is printed and parsed again
      testGroup
        "keeps the text of a URL"
        [ testCase (unpack url) do
            let parsed = runParser (pDirective <* eof) "" url
            first errorBundlePretty (tshow <$> parsed) @?= Right url
            first errorBundlePretty (runParser (pDirective <* eof) "" . tshow =<< parsed)
              @?= first errorBundlePretty parsed
        | url <- typedUrls
        ],
      parseFails "%last()",
      parseFails "%history()",
      parseFails "%history(foo)",
      parseFails "%targets()",
      parseFails "%targets(foo",
      parseFails "%override({plus = shared}, )",
      parseFails "%override({plus = shared} a)",
      parseFails "%override({plus = both}, a)",
      parseFails "%override({minus = shared}, a)",
      parseFails "%override({plus = shared, plus = shared}, a)",
      parseFails "%override(a)",
      -- max-alternatives was a setting once; it is unknown like any other
      parseFails "%override({max-alternatives = 100000}, a)",
      parseFails "%override({max-alternatives = unlimited}, a)",
      -- so was max-repairs; it is an option of mk and tag now, and the
      -- error says so whatever its value
      "%override({max-repairs = 5000}, a)"
        `failsWith` "an option of mk and tag",
      "%override({max-repairs = unlimited}, a)"
        `failsWith` "mk --max-repairs N <path>",
      "%override({plus = shared, max-repairs = many}, a)"
        `failsWith` "remove the setting max-repairs = many",
      "%override({minus = shared}, a)"
        `failsWith` "the settings are plus and label-texts",
      -- these were old regex syntax
      parseFails "re\"asdf\"",
      parseFails "re'asdf'",
      -- don't want to parse things that are barely URIs as HttpResource
      parseFails "http",
      parseFails "https",
      parseFails "https:",
      parseFails "http:"
    ]
  where
    parsesTo :: Text -> Directive 'WithDirectives -> TestTree
    parsesTo input =
      testCase ("parse: " ++ show input)
        . testParserParses pDirective input
    parseFails :: Text -> TestTree
    parseFails input =
      testCase ("parse fails: " ++ show input) $
        testParserFails (pDirective <* eof) input
    failsWith :: Text -> String -> TestTree
    failsWith input expected =
      testCase ("parse fails saying " ++ show expected ++ ": " ++ show input) $
        case runParserTest (pDirective <* eof) input of
          Right x -> assertFailure ("parsed to " ++ show x)
          Left err ->
            let shown = errorBundlePretty err
             in expected
                  `isInfixOf` shown
                  @? ("expected " ++ show expected ++ " in:\n" ++ shown)
    mkAbsolute :: NID -> ParsedPath
    mkAbsolute nid = Absolute nid

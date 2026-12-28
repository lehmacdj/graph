-- | The type of the parsers of commands and paths: megaparsec, with marks in
-- the grammar that say what can come at a place, for completion.
--
-- A parser that reads a word which can be completed is marked with what the
-- word can be ('expecting'). A mark whose word the text ends in is noted, and
-- a run gives what was noted besides its result ('runMarked'), also when the
-- text does not parse. So completion knows of a place what the parser knows:
-- the parser gets to a mark only over text that it accepts, or that it refuses
-- and reads on after ('refuse'). A mark changes
-- nothing about what is parsed, and where one is forgotten nothing is offered.
--
-- For a text that is wrong before its end, the parsers can read on after what
-- is wrong ('readsOn'), so that the end can be completed. Only completion does
-- that: what a command line means is never read so.
module Utils.Parsing.Marks where

import Control.Monad.State.Strict qualified as S
import Data.Char (isAlphaNum)
import Models.NID (nidDigits)
import Models.Path
import Models.Path.Here
import MyPrelude hiding (many, try)
import Text.Megaparsec (try)
import Text.Megaparsec qualified as Megaparsec
import Text.Megaparsec.Char (char)
import Text.Megaparsec.Char.Lexer qualified as L
import Utils.Base62 (isBase62Char)
import Utils.Parsing.Common

type Parser =
  ReaderT ParserOptions (ParsecT CustomParseError Text (S.State [Expected]))

data ParserOptions = ParserOptions
  { useFakeSourceRanges :: Bool,
    -- | Where a label read next stands. Nothing where that can't be told.
    here :: ~(Maybe (Here (Path' 'WithDirectives))),
    -- | Whether the command makes what is missing of the path
    isMade :: Bool,
    -- | Whether this is run by an @at@, whose node no @cd@ or @back@ changes
    inAt :: Bool,
    -- | Whether a splice is refused, as in a command, where nothing can run it
    refusesSplices :: Bool,
    -- | Whether to read on after an error. Then only the marks mean something,
    -- not the result.
    readsOn :: Bool,
    -- | The characters at which something that is being read goes on: what is
    -- wrong is skipped up to one of them
    ends :: [Char]
  }

defaultParserOptions :: ParserOptions
defaultParserOptions =
  ParserOptions
    { useFakeSourceRanges = False,
      here = Just atStart,
      isMade = False,
      inAt = False,
      refusesSplices = False,
      readsOn = False,
      ends = []
    }

-- | A word that the text ends in, and what it can become
data Expected = Expected
  { -- | What is typed of it
    typed :: Text,
    wanted :: Wanted
  }
  deriving stock (Eq, Ord, Show)

data Wanted
  = -- | A label that stands here, if that can be told
    ALabel LabelForm ~(Maybe (Here (Path' 'WithDirectives)))
  | -- | A node's id with its @\@@
    ANodeId
  | AFilePath
  | AWord WordKind [Text]
  | -- | More of a word of which completion knows nothing, such as a URL
    MoreOfIt
  deriving stock (Eq, Ord, Show)

-- | Which labels are read
data LabelForm
  = -- | Those that only have a text
    TextOnly
  | -- | Also those with an id after the text, and the member label
    TextOrId
  | -- | Also those with only an id
    AnyLabel
  deriving stock (Eq, Ord, Show)

data WordKind
  = -- | A command, or one of the few values that can come here
    Keyword
  | -- | An option, for which a label can stand in most places: offered once
    -- it is begun
    Option
  | -- | A name with its sign, as @%last@: offered once it is begun
    Signed
  | -- | What can follow a word: offered where nothing else is
    Operator
  deriving stock (Eq, Ord, Show)

-- | Mark what a parser reads: if the text ends in the beginning of what is
-- wanted, that is noted. Backtracking doesn't undo it.
expecting :: Wanted -> Parser a -> Parser a
expecting wanted p = do
  typed <- getInput
  when (begins wanted typed) . lift . lift $ S.modify' (Expected {typed, wanted} :)
  p

-- | Say what is wrong at a place, and read on: the text is not accepted, but
-- what comes after it is read, so that more errors are found.
refuse :: Int -> CustomParseError -> Parser ()
refuse offset =
  registerParseError . FancyError offset . singletonSet . ErrorCustom

-- | Whether what is read so far is known to be wrong
isWrong :: Parser Bool
isWrong = (||) <$> asks (.readsOn) <*> (not . null . Megaparsec.stateParseErrors <$> Megaparsec.getParserState)

-- | Do this only when reading on after errors.
whenReadingOn :: Parser () -> Parser ()
whenReadingOn p = asks (.readsOn) >>= bool (pure ()) p

-- | When reading on after errors: where the parser fails, go on with the other
-- one, unless the text ends there.
recovering :: Parser a -> Parser a -> Parser a
recovering instead p =
  asks (.readsOn) >>= bool p (withRecovery readOn p)
  where
    readOn e = do
      offset <- Megaparsec.getOffset
      -- not zero, which counts as having read something
      when (errorOffset e > offset) . void $
        takeP Nothing (errorOffset e - offset)
      atEnd >>= bool instead (parseError e)

-- | Whether a text, as far as it goes, can be the beginning of what is wanted
begins :: Wanted -> Text -> Bool
begins = \case
  ALabel _ _ -> \t -> all isIdentChar t || isJust (openQuote t)
  ANodeId ->
    maybe False (\t -> all isBase62Char t && length t <= nidDigits)
      . stripPrefix "@"
  AFilePath -> all (`notElem` ['\n', '\r'])
  AWord _ ws -> \t -> any (t `isPrefixOf`) ws
  MoreOfIt -> null

-- | What a label says so far whose opening quote is typed, but not the closing
-- one, up to an escape that isn't finished. Nothing for other text.
openQuote :: Text -> Maybe Text
openQuote =
  either (const Nothing) (Just . pack)
    . Megaparsec.runParser @CustomParseError
      (char '"' *> many character <* optional unfinished <* eof)
      ""
  where
    character = try (notFollowedBy (char '"') *> L.charLiteral)
    unfinished = char '\\' *> takeWhileP Nothing (/= '"')

-- | Whether a label can have the character without quotes
isIdentChar :: Char -> Bool
isIdentChar c = isAlphaNum c || c `elem` extraIdentChars

-- | The characters besides letters and digits that a label can have without
-- quotes
extraIdentChars :: String
extraIdentChars = "-._'"

-- | The result of a parser, and what the text ends in the beginning of
runMarked ::
  ParserOptions ->
  Parser a ->
  -- | The file name used in error messages
  String ->
  -- | The input to parse
  Text ->
  (Either ParseErrorBundle' a, [Expected])
runMarked options p name input =
  second reverse $
    S.runState (Megaparsec.runParserT (runReaderT p options) name input) []

runParser' ::
  ParserOptions -> Parser a -> String -> Text -> Either ParseErrorBundle' a
runParser' options p name = fst . runMarked options p name

runParser :: Parser a -> String -> Text -> Either ParseErrorBundle' a
runParser = runParser' defaultParserOptions

runParserTest :: Parser a -> Text -> Either ParseErrorBundle' a
runParserTest p =
  runParser' (defaultParserOptions {useFakeSourceRanges = True}) p "<test>"

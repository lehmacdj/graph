-- | Commands that a message gives the user to run, in a shell or in @ge@
module Utils.PrintedCommand (shellCommand, shellWord, geCommand, spec_printedCommand) where

import Data.ByteString qualified as B
import Data.Char (isControl, isDigit, ord)
import Data.Text qualified as T
import MyPrelude
import System.Directory (findExecutable)
import System.Process.Typed (proc, readProcessStdout_)
import Text.Printf (printf)
import Utils.Testing

-- | A command that the user may run in a shell, as it stands in a message.
-- A key of the terminal can paste what is between two backticks at the prompt,
-- so a command that isn't complete, such as one with a placeholder, gets none.
-- The words that vary come from 'shellWord', which has no backtick and no line
-- break.
shellCommand :: Text -> Text
shellCommand command = "`" <> command <> "`"

-- | The same for a command that is typed in @ge@. A backtick in a label is
-- written as its decimal code, and a digit after it too, as
-- 'Models.Path.Parse.quoteLabel' does. A regex can't have one written so, and
-- then the command stands there without backticks.
geCommand :: Text -> Text
geCommand command
  | '`' `notElem` command = shellCommand command
  | "regex:" `isInfixOf` command = command
  | otherwise = shellCommand (pack (go False (unpack command)))
  where
    go afterCode = \case
      c : cs | c == '`' || afterCode && isDigit c -> '\\' : show (ord c) <> go True cs
      c : cs -> c : go False cs
      [] -> []

-- | A word as zsh and bash take it, in quotes if it needs any. Backticks and
-- control characters are written as the octal digits of their bytes.
shellWord :: Text -> Text
shellWord word
  | not (null word) && all (`elem` plain) word = word
  | any isEscaped word = "$'" <> concatMap escaped word <> "'"
  | otherwise = "'" <> T.replace "'" "'\\''" word <> "'"
  where
    plain = ['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'] <> "-_./:=@%+," :: String
    isEscaped c = c == '`' || isControl c
    escaped c
      | isEscaped c = concatMap (pack . printf "\\%03o") (B.unpack (encodeUtf8 (singleton c)))
      | c `elem` ("'\\" :: String) = pack ['\\', c]
      | otherwise = singleton c

spec_printedCommand :: Spec
spec_printedCommand = do
  it "quotes a word only if it needs that" do
    map shellWord ["/g/a.g", "/g/it's", ""] `shouldBe` ["/g/a.g", "'/g/it'\\''s'", "''"]
    shellWord "/a`b\n'\\" `shouldBe` "$'/a\\140b\\012\\'\\\\'"
  it "gives a shell the same word, without a backtick or a line break" $
    for_ ["a b", "it's", "a`b`1", "a\n1\r\t\ESC\DEL", "\x85\&1 caf\233 `", "$x \"y\" !z \\n`"] \word -> do
      let quoted = shellWord word
      quoted `shouldSatisfy` all (`notElem` ("`\n\r" :: String))
      for_ ["bash", "zsh"] \shell ->
        findExecutable shell >>= traverse_ \program ->
          readProcessStdout_ (proc program ["-c", unpack ("printf %s " <> quoted)])
            `shouldReturn` fromStrict (encodeUtf8 word)
  it "escapes a backtick in a label of a command for ge" do
    geCommand "mk \"a`12`b\"" `shouldBe` "`mk \"a\\96\\49\\50\\96b\"`"
    geCommand "ls regex:\"a`\"" `shouldBe` "ls regex:\"a`\""

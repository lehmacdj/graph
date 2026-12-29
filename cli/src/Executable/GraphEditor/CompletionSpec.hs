-- | What TAB does to a line at the prompt, and properties of completion.
module Executable.GraphEditor.CompletionSpec
  ( spec_completionCases,
    spec_completionInLines,
    spec_completionProperties,
  )
where

import DAL.RawGraph (GraphStore (..))
import DAL.Serialization (serializeNodeEx)
import Data.ByteString.Char8 qualified as B8
import Data.Char (isAlphaNum)
import Data.Text qualified as T
import Executable.GraphEditor.Completion
import Graph.AppInterpreters (initEnv)
import Models.Command.Parse (parseCommandLine)
import Models.Completion
  ( Candidate (..),
    CompletionLookups (..),
    Completions (..),
    complete,
    withoutGraph,
  )
import Models.Connect
import Models.NID
import Models.Node
import Models.Path (Path' (..), TypedLabel' (..))
import Models.Path.Here
import Models.Path.Parse (quoteLabel)
import MyPrelude hiding (at)
import System.Console.Haskeline (Completion (..), defaultSettings)
import System.Mem (getAllocationCounter, setAllocationCounter)
import System.Random (mkStdGen)
import Test.Hspec (runIO)
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)
import Utils.Parsing.Marks (openQuote)
import Utils.Testing
import Utils.Testing.TempGraph

-- | The line after TAB, up to the cursor, as haskeline leaves it, given what
-- stays of it and the candidates: with the only one, and a space if that is
-- finished, or with what all of several share.
afterTab :: Text -> (Text, [Completion]) -> Text
afterTab line (kept, candidates) = case candidates of
  [] -> line
  [c] -> kept <> pack (replacement c) <> bool "" " " (isFinished c)
  c : cs -> kept <> foldl' shared (pack (replacement c)) (map (pack . replacement) cs)
  where
    shared a b = maybe "" (\(common, _, _) -> common) (T.commonPrefixes a b)

-- | A line of test/completion-cases.jsonl.
data Case = Case
  { -- | the line up to the cursor
    before :: Text,
    -- | and after it
    after :: Text,
    -- | the whole line after TAB
    becomes :: Text,
    -- | what a list of the candidates shows, in any order
    offers :: [Text],
    -- | Why it isn't so yet, if it isn't. The test fails once it is, so
    -- that the mark is removed.
    fails :: Maybe Text
  }
  deriving stock (Show, Generic)
  deriving anyclass (FromJSON)

-- | The origin -x-> 1 and -bb-> 2 and ---dry-run-> 5; 1 -ab-> 3, -cat-> 4 and
-- -up-> 1; and from 2 a tab and a line break to 3 and 4.
edges :: [(NID, Text, NID)]
edges =
  [ (nilNID, "x", smallNID 1),
    (nilNID, "bb", smallNID 2),
    (nilNID, "--dry-run", smallNID 5),
    (smallNID 1, "ab", smallNID 3),
    (smallNID 1, "cat", smallNID 4),
    (smallNID 1, "up", smallNID 1),
    (smallNID 2, "\t", smallNID 3),
    (smallNID 2, "\n", smallNID 4)
  ]

spec_completionCases :: Spec
spec_completionCases = do
  contents <- runIO (readFile "test/completion-cases.jsonl")
  for_ (B8.lines contents) \line -> case eitherDecodeStrict line of
    Left e -> it (show line) (expectationFailure e)
    Right (c :: Case) ->
      it (unpack (name c)) $
        withEmptyTempGraph \dir -> do
          for_ (nilNID : map smallNID [1 .. 5]) \n ->
            serializeNodeEx
              ( Node
                  { nid = n,
                    incoming = setFromList [Connect l s | (s, l, t) <- edges, t == n],
                    outgoing = setFromList [Connect l t | (s, l, t) <- edges, s == n],
                    augmentation = Nothing
                  } ::
                  Node Text (Maybe ByteString)
              )
              dir
          env <- initEnv dir NodeFiles (mkStdGen 0) defaultSettings
          (kept, candidates) <-
            completeWith
              (graphLookups noCandidatesOnError env)
              (reverse (unpack c.before), unpack c.after)
          let got =
                ( afterTab c.before (pack (reverse kept), candidates) <> c.after,
                  sort [pack (display x) :: Text | x <- candidates]
                )
              should = (c.becomes, sort c.offers)
          case c.fails of
            Nothing -> got `shouldBe` should
            Just _
              | got == should ->
                  expectationFailure
                    "this works now: remove \"fails\" from its line in \
                    \test/completion-cases.jsonl"
              | otherwise -> pure ()
  where
    name c =
      tshow (c.before <> "|" <> c.after)
        <> foldMap (\why -> " (not yet: " <> why <> ")") c.fails

-- | Whole lines, which are cut and broken at every place
wholeLines :: [Text]
wholeLines =
  [ "ls a/(b & ~c)/@ & #tag/*",
    "ls (x/ab | \"a b\"/(c ++ d)) + %last",
    "mv \"a,b\"/x@000000000001 b/@000000000002; nid",
    "at a/b {fsck; ls e}; rm --dry-run %all(a | b)/c",
    "ls %override({plus = shared, label-texts = wait}, a + b)/c",
    "mk --max-repairs unlimited %targets(a/b)/c & !{@000000000001}",
    "resolve --mode raw regex:'a' & https://a.b/c",
    "mg --yes a --keep b/. c",
    "fix --dry-run @000000000001 @000000000002",
    "vi ^deleted\nls a"
  ]

spec_completionInLines :: Spec
spec_completionInLines = do
  let parses = isRight . parseCommandLine
      labels = map ByText ["", "a", "ab", "a b", "c\"", ".", "--keep", "%last", "x"]
      at labelsAfter before after = do
        let c = runIdentity (complete withoutGraph {labelsAt = \h _ -> pure (labelsAfter (walked h))} before after)
        [dropEnd c.replaced before <> x.text | x <- c.candidates]
      cuts l = [T.splitAt i l | i <- [0 .. length l]]
      -- each place where a word or an operator begins
      places l =
        [ (before, after)
        | (before, after) <- cuts l,
          (lastMay before >>= wordChar, headMay after >>= wordChar) /= (Just True, Just True)
        ]
      wordChar c = Just (isAlphaNum c || c `elem` ("-_.'%@" :: String))
  it "offers only what leaves a whole line whole" $
    for_ wholeLines \l -> do
      (l, parses l) `shouldBe` (l, True)
      for_ (cuts l) \(before, after) ->
        for_ (at (const labels) before after) \taken ->
          (taken <> "|" <> after, parses (taken <> after) || taken == before <> "/")
            `shouldBe` (taken <> "|" <> after, True)
  -- (after a merge the next command runs elsewhere)
  it "reads on after what is wrong" $
    for_ (filter (not . ("mg" `isPrefixOf`)) wholeLines) \l -> for_ (places l) \(before, after) ->
      for_ (["", "a ", "/", "&", "|", "(", ")", "~", "@1", "%foo", "%foo(", ";", "}", "--foo "] :: [Text]) \inserted -> do
        let line = before <> inserted <> after <> " & x/"
            -- where a group after a directive or a broken URL starts can't be told
            isTold = '(' `notElem` inserted || not (any (`elem` before) ['%', ':'])
            afterX = \case
              Literal "x" -> ["yes"]
              _ ::/ Literal "x" -> ["yes"]
              _ -> []
        when isTold $
          (line, at afterX line "") `shouldBe` (line, [line <> "yes"])
  it "ends on any text, with work that grows with its length" do
    -- of tokens in any order, with what completing it allocates
    let tokens = ["(", ")", "{", "}", ";", "&", "/", "~", "|", "a ", "ls ", "at ", "%foo(", "%targets(", "\"", "@", "#", "--b ", "\n", ","] :: [Text]
        junk = concat <$> vectorOf 400 (elements tokens)
        allocating line = do
          setAllocationCounter 0
          _ <- evaluate (length (runIdentity (complete withoutGraph line "")).candidates)
          negate <$> getAllocationCounter
    for_ [1 .. 200 :: Int] \seed -> do
      let line = unGen junk (mkQCGen seed) 30
      allocated <- allocating line
      when (allocated > 200000000) $ expectationFailure (show (allocated, line))

spec_completionProperties :: Spec
spec_completionProperties = do
  -- a graph with these labels after every path, and what is typed of one of
  -- them, quoted, up to somewhere before its closing quote
  let typing test = property \(map pack -> others) (pack -> label) (NonNegative cut) ->
        let written = quoteLabel label
            typed = take (1 + cut `mod` (length written - 1)) written
            labels = ordNub (label : others)
         in -- not in the middle of an escape
            maybe False (`isPrefixOf` label) (openQuote typed)
              ==> test label typed (completed labels)
      completed labels line =
        let offering ls = runIdentity (complete withoutGraph {labelsAt = \_ begun -> pure (map ByText (ls begun))} line "")
            c = offering (const labels)
            -- given only the labels that begin as it asks for
            fewer = offering \begun -> filter (begun `isPrefixOf`) labels
         in ( if fewer == c then dropEnd c.replaced line else "(other candidates)",
              [Completion (unpack x.text) (unpack x.listed) x.finished | x <- c.candidates]
            )
      heads = ["ls ", "mv x ", "ls x/", "ls (x & ", "ls x/(y | z/", "rm --dry-run "]
      closing h = if '(' `elem` unpack h then ")" else ""
      parsed = either (const Nothing) Just . parseCommandLine
  it "offers the label that is typed, and only labels that begin with that" $
    typing \label typed complete' ->
      conjoin
        [ counterexample (show (h, typed, map replacement cs)) $
            (unpack (quoteLabel label) `elem` map replacement cs)
              && all
                (begins typed . pack . replacement)
                cs
        | h <- heads,
          let cs = snd (complete' (h <> typed))
        ]
  it "offers labels that the command reads as themselves" $
    typing \label typed complete' ->
      conjoin
        [ counterexample (show line) $
            isJust (parsed line) && parsed line == parsed intended
        | h <- heads,
          let (kept, cs) = complete' (h <> typed),
          c <- cs,
          replacement c == unpack (quoteLabel label),
          let line = kept <> pack (replacement c) <> closing h
              intended = h <> quoteLabel label <> closing h
        ]
  it "keeps the line before what is typed" $
    typing \_ typed complete' ->
      conjoin
        [ counterexample (show line) (h `isPrefixOf` afterTab line (complete' line))
        | h <- heads,
          let line = h <> typed
        ]
  it "offers the same of the labels that begin as it asks for" $
    typing \_ typed complete' -> fst (complete' ("ls " <> typed)) === "ls "
  it "offers no candidate twice" $
    typing \_ typed complete' ->
      let cs = map replacement (snd (complete' ("ls " <> typed))) in cs === ordNub cs
  where
    said typed = fromMaybe "" (openQuote typed)
    -- (an escape that is typed can also be the beginning of a longer one)
    begins typed c =
      said typed `isPrefixOf` said (T.dropEnd 1 c) || typed `isPrefixOf` c

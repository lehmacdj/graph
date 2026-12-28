-- | Completion of a command line at the cursor: what can come there, looked up
-- in the graph and written so that the line around it stays what it is.
--
-- What can come there is what the parser of command lines expects where the
-- text before the cursor ends ('expectedAtEnd'). The nodes, labels and files
-- come from 'CompletionLookups', which the caller gives: the REPL reads them
-- from the graph it has open ("Executable.GraphEditor.Completion"), and
-- 'withoutGraph' has none of them, for a caller that has no graph.
module Models.Completion
  ( Completions (..),
    Candidate (..),
    candidate,
    CompletionLookups (..),
    complete,
    withoutGraph,
    spec_complete,
  )
where

import Control.Monad.State.Strict qualified as S
import Data.Char (isSpace)
import Data.Text qualified as T
import Graph.SystemNodes (originNID, systemNodeNID, tagsNID)
import Models.Command.Parse (commandNames, expectedAtEnd, parseCommandLine)
import Models.NID
import Models.Path
import Models.Path.Here
import Models.Path.Parse
import Models.Path.ParsedPath (ParsedPath)
import Models.Path.Simple
import Models.PathPattern.Compile (checkCopies)
import MyPrelude
import Text.Megaparsec (bundleErrors, errorBundlePretty, errorOffset, match)
import Utils.Parsing (unlexedStringLiteral)
import Utils.Parsing.Marks
import Utils.Testing

-- | What can replace the word before the cursor.
data Candidate = Candidate
  { text :: Text,
    -- | Whether the word is done with it: a caller may add a space after
    -- the only candidate that is (haskeline's @isFinished@).
    finished :: Bool,
    -- | What a list of the candidates shows for it: its text, or of a file
    -- path the last component.
    listed :: Text
  }
  deriving stock (Eq, Ord, Show, Generic)

-- | A candidate that a list shows as it is written.
candidate :: Text -> Bool -> Candidate
candidate text finished = Candidate {text, finished, listed = text}

-- | The candidates for the word before the cursor, each to replace the
-- characters of the word that are typed.
data Completions = Completions
  { -- | How many of the characters just before the cursor each candidate
    -- replaces.
    replaced :: Int,
    candidates :: [Candidate]
  }
  deriving stock (Eq, Ord, Show, Generic)

-- | What completion needs from a graph.
data CompletionLookups m = CompletionLookups
  { -- | The nodes whose id begins with these base62 characters.
    nodesWithPrefix :: Text -> m [NID],
    -- | The labels that a path can have here so that it matches something. The
    -- paths are ones that commands run ('checkCopies').
    labelsAt :: Here Path -> m [TypedLabel],
    -- | The text of a label that is typed, in the form that the graph
    -- compares and stores texts in.
    labelTextAsStored :: Text -> Text,
    -- | The paths of the files and directories that begin with this
    -- path, written as it is: in the directory that it names, those whose
    -- name begins with its last component, a directory's with a @/@ after
    -- it. A list of them shows each one's last component.
    filePathsWithPrefix :: Text -> m [Text]
  }

-- | Lookups for a caller without a graph: no nodes, no labels and no
-- files.
withoutGraph :: (Applicative m) => CompletionLookups m
withoutGraph =
  CompletionLookups
    { nodesWithPrefix = \_ -> pure [],
      labelsAt = \_ -> pure [],
      labelTextAsStored = id,
      filePathsWithPrefix = \_ -> pure []
    }

-- | The completions of the word at the cursor, given the text before and after
-- it. If the cursor is in a word, a candidate is one that ends as the word
-- does, and is given without that end.
--
-- Labels, ids, files and the words that can only come here are offered first,
-- then what is offered once it is begun (an option, a name after @%@), and
-- where there is none of them a @/@ after a path.
complete ::
  (Monad m) => CompletionLookups m -> Text -> Text -> m Completions
complete lookups before afterwards =
  fromMaybe (Completions 0 []) . find (not . null . (.candidates))
    <$> traverse completions [words, begunWords, operators]
  where
    expected = expectedAtEnd before
    kindOf e = case e.wanted of
      AWord k _ -> k
      _ -> Keyword
    words = [e | e <- expected, kindOf e == Keyword, startsWord e]
    begunWords =
      [e | e <- expected, kindOf e `elem` [Option, Signed], not (null e.typed)]
    operators =
      [e | e <- expected, kindOf e == Operator, null e.typed, not (any goesOn expected)]
    -- nothing typed is a word of its own only where one can start: `ls a` is
    -- followed by a space before the next one
    startsWord e =
      not (null e.typed)
        || maybe True (\c -> isSpace c || c `elem` ("({;/&|+~,=#" :: String)) (lastMay before)
    -- whether the text ends in a word that an operator would end
    goesOn e = case e.wanted of
      ALabel _ _ -> not (null e.typed)
      ANodeId -> length e.typed > 1 && length e.typed <= nidDigits
      MoreOfIt -> True
      _ -> False

    -- what is expected at one place, the first of these
    completions [] = pure (Completions 0 [])
    completions es@(e : _) = do
      cs <- concat <$> traverse candidates [x | x <- es, x.typed == e.typed]
      pure
        Completions
          { replaced = length e.typed,
            candidates =
              filter (fits e) . ordNub $
                mapMaybe (withoutEnd e) cs
          }

    candidates e@Expected {typed, wanted} = case wanted of
      ALabel form here
        | Just h <- plain =<< here -> do
            let rest = restOfWord e afterwards
                goesOnAfter = "/" `isPrefixOf` T.stripStart (drop (length rest) afterwards)
                labels =
                  fmap (labelCandidates lookups.labelTextAsStored typed (null rest) . filter (takes form))
                    . lookups.labelsAt
            ending <- if goesOnAfter then pure [] else labels h
            -- beside an & a label with which the path can't end may be one
            -- after which it goes on, which isn't looked up
            if goesOnAfter || null ending && isBeside h && meets h
              then labels (goingOn h)
              else pure ending
        | otherwise -> pure []
      ANodeId ->
        map (\n -> candidate (tshow n) False) <$> lookups.nodesWithPrefix (drop 1 typed)
      AFilePath -> map fileCandidate <$> lookups.filePathsWithPrefix typed
      AWord k ws ->
        pure [candidate w (k `elem` [Keyword, Option]) | w <- ws, typed `isPrefixOf` w]
      MoreOfIt -> pure []

    withoutEnd e c
      | null end = Just c {finished = c.finished && not (startsWithSpace afterwards)}
      | otherwise = do
          added <- T.stripSuffix end =<< T.stripPrefix e.typed c.text
          pure c {text = e.typed <> added, finished = False}
      where
        end = restOfWord e afterwards
        startsWithSpace = maybe False (isSpace . fst) . uncons

    -- What is after the cursor is still read as far as it was, also after the
    -- space that may be added. Where the line is wrong before the word, that
    -- can't be told.
    fits e c = T.all isSpace afterwards || all asFar ("" : [" " | c.finished])
      where
        kept = dropEnd (length e.typed) before
        asFar space =
          let line = kept <> c.text <> space <> afterwards
           in case wrongAt line of
                Nothing -> True
                Just at -> any (\u -> at < length kept || length line - at <= u) unread
        -- how much is left where the line is wrong now, if it is
        unread =
          (length before + length afterwards -) <$> wrongAt (before <> afterwards)

-- | What a command would look up as it is written: paths without a directive
-- that 'checkCopies' allows. What an @&@ joins with the label is left out where
-- it isn't so.
plain :: Here ParsedPath -> Maybe (Here Path)
plain here = asWritten here <|> asWritten (alone here)
  where
    asWritten there = do
      -- only looked up, so + is a query's union
      h <- traverse (handleDirectivesWith (pure Relational) (\_ _ -> Nothing)) there
      guard (all (isRight . checkCopies) (filled h Wild : h.moves))
      pure h

-- | Where a line is wrong, if it is
wrongAt :: Text -> Maybe Int
wrongAt line = case parseCommandLine line of
  Right _ -> Nothing
  Left e -> Just (minimumEx (map errorOffset (toList (bundleErrors e))))

-- | The part of a word that is after the cursor, given the part before it
restOfWord :: Expected -> Text -> Text
restOfWord Expected {typed, wanted} afterwards
  | AFilePath <- wanted = T.takeWhile (`notElem` ['\n', '\r']) afterwards
  | "\"" `isPrefixOf` typed =
      either (const "") (drop (length typed) . fst) $
        runParser (match unlexedStringLiteral) "" (typed <> afterwards)
  | otherwise =
      let word = T.takeWhile isIdentChar afterwards
          opening = "%" `isPrefixOf` typed && "(" `isPrefixOf` drop (length word) afterwards
       in word <> bool "" "(" opening

-- | A file path that a list shows as its last component, a directory's
-- with its @/@.
fileCandidate :: Text -> Candidate
fileCandidate p = Candidate p False (snd (T.breakOnEnd "/" name) <> slash)
  where
    (name, slash) = maybe (p, "") (,"/") (T.stripSuffix "/" p)

-- | The labels that begin with what is typed. All are in quotes when one of
-- them has to be, so that they share what is typed (haskeline puts what they
-- share in place of it), unless the word goes on after the cursor.
labelCandidates ::
  (Text -> Text) -> Text -> Bool -> [TypedLabel] -> [Candidate]
labelCandidates asStored typed isWhole labels =
  [candidate (renderTypedLabelWith written l) False | l <- matching]
  where
    -- a label without a text is offered where nothing is typed yet
    matching = filter (maybe (null typed) begun . textOf) labels
    begun = case openQuote typed of
      Just said -> \t ->
        (endsWhole && asStored said `isPrefixOf` t) || typed `isPrefixOf` quoteLabel t
      Nothing -> (asStored typed `isPrefixOf`)
    -- not in an escape that goes on
    endsWhole = isRight (runParser unlexedStringLiteral "" (typed <> "\""))
    written t
      | needsQuotes t || quotesAll = quoteLabel t
      | otherwise = t
    quotesAll = isWhole && not (null typed) && any needsQuotes (mapMaybe textOf matching)
    -- a label that a command may read as an option (@--dry-run@) is one in
    -- quotes only
    needsQuotes t =
      isQuoted || not (isPlainLabel t) || "--" `isPrefixOf` t
    isQuoted = isJust (openQuote typed)
    textOf = \case
      ByText t -> Just t
      ById t _ -> t

-- | Whether a label can be read where labels of this form are
takes :: LabelForm -> TypedLabel -> Bool
takes form = \case
  ByText _ -> True
  ById t _ | isJust t -> form /= TextOnly
  l -> form == AnyLabel || form == TextOrId && l == memberLabel

spec_complete :: Spec
spec_complete = do
  -- lookups that record what was looked up; the origin has the labels
  -- bar, baz and qux, and a has c
  let completeWithoutGraph before = runIdentity (complete withoutGraph before "")
      labels = \case
        One -> ["bar", "baz", "qux"]
        Literal "a" -> ["c"]
        _ -> []
      graph nids =
        CompletionLookups
          { nodesWithPrefix = \prefix -> do
              S.modify (<> ["nodes " <> prefix])
              pure (filter ((prefix `isPrefixOf`) . nidRepresentation) nids),
            labelsAt = \h -> do
              S.modify (<> ["labels " <> tshow (walked h)])
              pure (labels (walked h)),
            labelTextAsStored = id,
            filePathsWithPrefix = \typed -> do
              S.modify (<> ["files " <> typed])
              pure (filter (typed `isPrefixOf`) files)
          }
      files = ["a.txt", "dir/", "dir/b c", "dir/bin/"]
      completing nids before = S.runState (complete (graph nids) before "") []
      -- the text before the cursor after taking each candidate
      completedTo nids before =
        let c = fst (completing nids before)
         in [dropEnd c.replaced before <> x.text | x <- c.candidates]
      offers before replaced texts =
        it (show before) $
          fst (completing [] before)
            `shouldBe` Completions replaced [candidate t False | t <- texts]
      noCompletions = Completions 0 []
  describe "labels" do
    offers "ls " 0 ["bar", "baz", "qux"]
    offers "ls ba" 2 ["bar", "baz"]
    offers "ls a/" 0 ["c"]
    offers "ls a/c" 1 ["c"]
    offers "mv a q" 1 ["qux"]
    offers "mv a x" 0 []
    offers "ls x & ba" 2 ["bar", "baz"]
    -- a space ends the argument before it: a new path starts
    offers "mv a " 0 ["bar", "baz", "qux"]
    offers "mv q " 0 ["bar", "baz", "qux"]
    offers "mv a  " 0 ["bar", "baz", "qux"]
    offers "mv a\t" 0 ["bar", "baz", "qux"]
    -- where no other argument can come the path can go on
    offers "mv a b " 0 ["/"]
    offers "ls  " 0 ["bar", "baz", "qux"]
    -- but space can follow a /: the path goes on
    offers "mv a/ " 0 ["c"]
    offers "mv a / c" 1 ["c"]
    it "looks up the path before the label" $
      snd (completing [] "ls a/c")
        `shouldBe` ["labels " <> tshow (Literal "a" :: Path)]
    it "looks up the labels after a node that is written as a name" $
      for_ [("%origin", originNID), ("%system-nodes", systemNodeNID)] \(name, n) ->
        snd (completing [] ("ls " <> name <> "/t"))
          `shouldBe` ["labels " <> tshow (Absolute n :: Path)]
  describe "in an open group" do
    -- the sides before the last &, |, + or ++ of the group start where
    -- it does, as the last one does; the path before the group leads
    -- there
    offers "ls (ba" 2 ["bar", "baz"]
    offers "ls (" 0 ["bar", "baz", "qux"]
    offers "ls ( " 0 ["bar", "baz", "qux"]
    offers "ls (a & ba" 2 ["bar", "baz"]
    offers "ls (a & " 0 ["bar", "baz", "qux"]
    offers "ls (a | ba" 2 ["bar", "baz"]
    offers "ls (a ++ ba" 2 ["bar", "baz"]
    offers "ls (a + ba" 2 ["bar", "baz"]
    offers "ls (a/" 0 ["c"]
    offers "ls (a / " 0 ["c"]
    offers "ls (x & a/c" 1 ["c"]
    offers "ls ((a/" 0 ["c"]
    offers "ls (b & (q | a/" 0 ["c"]
    offers "ls a/(" 0 ["c"]
    offers "ls a/(x & " 0 ["c"]
    offers "ls a/(x | (y & c" 1 ["c"]
    offers "ls (a & b)/(x & (y | " 0 []
    -- a group that starts an argument after another
    offers "mv a (q" 1 ["qux"]
    offers "mv a (b & q" 1 ["qux"]
    -- the argument of a directive: %targets starts where the command runs
    offers "ls a/%targets(a & b" 1 ["bar", "baz"]
    offers "ls a/%all(" 0 ["c"]
    offers "ls %override({plus = shared}, a & b" 1 ["bar", "baz"]
    -- a closed group before is part of the path
    it "looks up the path through a closed group" $
      snd (completing [] "ls (a & b)/(x | c")
        `shouldBe` ["labels " <> tshow (Literal "a" :& Literal "b" :: Path)]
    -- a space does not end the argument in a group: a finished label is
    -- followed by an operator, of which / is offered as after any term
    -- that is finished
    it "offers / after a finished term" do
      completeWithoutGraph "ls (a "
        `shouldBe` Completions 0 [candidate "/" False]
      completeWithoutGraph "ls (x & a/b "
        `shouldBe` Completions 0 [candidate "/" False]
      completeWithoutGraph "ls ((a & b) "
        `shouldBe` Completions 0 [candidate "/" False]
    it "offers / after an empty label in quotes" $
      for_ ["ls \"\"", "ls a/\"\"", "ls (a & \"\"", "ls (a/\"\" "] \before ->
        completeWithoutGraph before
          `shouldBe` Completions 0 [candidate "/" False]
    let nothingIn before = it (show before) do
          let (completions, looked) = completing [] before
          completions `shouldBe` noCompletions
          looked `shouldBe` []
    -- two paths side by side in a group
    nothingIn "ls (a b"
    -- what is in a quote or a regex is no operator or parenthesis
    it "reads no operator in a quote or a regex" do
      snd (completing [] "ls \"(x & y\"/b")
        `shouldBe` ["labels " <> tshow (Literal "(x & y" :: Path)]
      fst (completing [] "ls regex:'(' & ba")
        `shouldBe` Completions 2 [candidate t False | t <- ["bar", "baz"]]
      fst (completing [] "ls regex:\"a(\" & (q")
        `shouldBe` Completions 1 [candidate "qux" False]
  describe "quoting" do
    -- labels from the origin and after "hello world" and after #
    let quotingLabels = \case
          One -> origin
          Literal "hello world" -> ["c d", "cd"]
          Absolute n | n == tagsNID -> ["to do", "todo"]
          _ -> []
        origin =
          [ "hello world",
            "help",
            "a!b",
            "a/b",
            "plain",
            "say \"hi\"",
            "back\\slash",
            "tab\there",
            "\x1F600 smile",
            "x\1\&5",
            "(x & y)",
            ""
          ]
        quoting =
          withoutGraph {labelsAt = pure . quotingLabels . walked}
        quotes before replaced texts =
          it (show before) $
            runIdentity (complete quoting before "")
              `shouldBe` Completions replaced [candidate t False | t <- texts]
    describe "quotes a label that is not a plain word" do
      quotes "ls hello" 5 ["\"hello world\""]
      quotes "ls pl" 2 ["plain"]
      quotes "ls x" 1 ["\"x\\1\\53\""]
      quotes "ls tab" 3 ["\"tab\\there\""]
      quotes "ls \"hello world\"/" 0 ["\"c d\"", "cd"]
      quotes "ls #to" 2 ["\"to do\"", "\"todo\""]
    -- so that they share the prefix that is typed, which haskeline puts
    -- in place of it
    describe "quotes all when one is quoted and something is typed" do
      quotes "ls hel" 3 ["\"hello world\"", "\"help\""]
      quotes "ls a" 1 ["\"a!b\"", "\"a/b\""]
      quotes "ls \"hello world\"/c" 1 ["\"c d\"", "\"cd\""]
    describe "completes a label in a quote, closing it" do
      -- the candidates replace the opening quote too
      quotes "ls \"he" 3 ["\"hello world\"", "\"help\""]
      quotes "ls \"" 1 (map (renderTypedLabelWith quoteLabel) origin)
      quotes "ls \"pl" 3 ["\"plain\""]
      quotes "ls \"a!" 3 ["\"a!b\""]
      quotes "ls \"say \\\"" 7 ["\"say \\\"hi\\\"\""]
      quotes "ls \"back\\\\" 7 ["\"back\\\\slash\""]
      quotes "ls \"\\116ab" 7 ["\"tab\\there\""]
      quotes "ls \"\x1F600" 2 ["\"\x1F600 smile\""]
      quotes "ls \"(x &" 5 ["\"(x & y)\""]
      quotes "ls \"hello world\"/\"c" 2 ["\"c d\"", "\"cd\""]
      quotes "ls #\"to" 3 ["\"to do\"", "\"todo\""]
      quotes "ls (\"he" 3 ["\"hello world\"", "\"help\""]
      quotes "ls (a & \"he" 3 ["\"hello world\"", "\"help\""]
      quotes "mv a \"he" 3 ["\"hello world\"", "\"help\""]
      quotes "ls \"x\" & \"he" 3 ["\"hello world\"", "\"help\""]
    it "offers / after a closed quote, which finishes the label" do
      completeWithoutGraph "ls \"a b\""
        `shouldBe` Completions 0 [candidate "/" False]
      completeWithoutGraph "ls #\"a b\""
        `shouldBe` Completions 0 [candidate "/" False]
      completeWithoutGraph "ls (x & \"a b\""
        `shouldBe` Completions 0 [candidate "/" False]
    -- every candidate, put in place of what it replaces, gives a path
    -- that parses (once its groups are closed) and has the label in it
    let paths =
          [ "",
            "h",
            "a",
            "x",
            "\"",
            "\"h",
            "\"a!",
            "#",
            "#t",
            "#\"",
            "\"hello world\"/",
            "\"hello world\"/\"",
            "(",
            "(\"",
            "(z & ",
            "(z & \"",
            "\"hello world\"/(y | \"c"
          ]
        literals :: Path' p -> [Text]
        literals = \case
          Literal (ByText t) -> [t]
          Backwards' p -> literals p
          l ::/ r -> literals l <> literals r
          l ::& r -> literals l <> literals r
          Union _ l r -> literals l <> literals r
          DefaultUnion _ l r -> literals l <> literals r
          _ -> []
        -- each candidate put in place, with the label it is for
        takenIn p = do
          let c = runIdentity (complete quoting ("ls " <> p) "")
              closing = replicate (length (filter (== '(') p)) ')'
          x <- c.candidates
          let taken = dropEnd c.replaced p <> x.text
          pure (taken <> pack closing, parsePath x.text)
    it "offers candidates for each of the paths" $
      for_ paths \p ->
        (p, null (takenIn p)) `shouldBe` (p, False)
    it "offers only candidates that parse in place, as the label" $
      for_ paths \p -> for_ (takenIn p) \(taken, candidate) ->
        case (parsePath taken, candidate) of
          (Right parsed, Right (Literal (ByText l))) ->
            (taken, l `elem` literals parsed) `shouldBe` (taken, True)
          (Left e, _) ->
            expectationFailure (unpack taken <> ": " <> errorBundlePretty e)
          (_, c) -> expectationFailure (unpack taken <> ": " <> show c)
    it "offers a label by its id, and one without a text before a text is typed" do
      let labels =
            withoutGraph
              { labelsAt = \_ ->
                  Identity [ById (Just "a b") (smallNID 1), ById Nothing (smallNID 2), memberLabel]
              }
          offered before = map (.text) (runIdentity (complete labels before "")).candidates
          at i = tshow (smallNID i)
      offered "ls " `shouldBe` ["\"a b\"" <> at 1, "*" <> at 2, "."]
      offered "ls a" `shouldBe` ["\"a b\"" <> at 1]
      -- which not every place for a label reads
      offered "ls #" `shouldBe` ["\"a b\"" <> at 1, "."]
      offered "text " `shouldBe` ["\"a b\"" <> at 1, "."]
      offered "dd " `shouldBe` []
    it "completes a word up to the cursor as it is written, though others need quotes" do
      let labels = withoutGraph {labelsAt = \_ -> Identity ["ab", "a b"]}
          offered before = map (.text) . (.candidates) . runIdentity . complete labels before
      offered "ls a" "b/c" `shouldBe` ["a"]
      for_ ["", "/c", " & b"] \rest ->
        offered "ls a" rest `shouldBe` ["\"ab\"", "\"a b\""]
    it "quotes a label that a command would read as an option" do
      let options =
            withoutGraph {labelsAt = \_ -> Identity ["--dry-run", "-x"]}
          offered before = map (.text) (runIdentity (complete options before "")).candidates
      offered "rm " `shouldBe` ["\"--dry-run\"", "-x"]
      offered "rm --d" `shouldBe` ["\"--dry-run\""]
      offered "rm \"--d" `shouldBe` ["\"--dry-run\""]
      offered "rm -" `shouldBe` ["\"--dry-run\"", "\"-x\""]
    it "offers a label that parses back, quoted or not" $
      property \(pack -> l) ->
        let single = withoutGraph {labelsAt = \_ -> Identity [ByText l]}
            parsed before =
              [ either (const Nothing) Just (parsePath x.text)
              | x <- (runIdentity (complete single before "")).candidates
              ]
         in (parsed "ls ", parsed "ls \"")
              === ([Just (Literal (ByText l))], [Just (Literal (ByText l))])
  describe "without a graph" do
    it "offers / after a term that is not a label" do
      completeWithoutGraph "ls (a & b)"
        `shouldBe` Completions 0 [candidate "/" False]
      completeWithoutGraph "ls @"
        `shouldBe` Completions 0 [candidate "/" False]
    it "offers no label" $
      completeWithoutGraph "ls a/b" `shouldBe` noCompletions
  describe "nothing to complete" do
    -- and no labels are looked up
    let nothing before = it (show before) do
          let (completions, looked) = completing [smallNID 1] before
          completions `shouldBe` noCompletions
          filter ("labels " `isPrefixOf`) looked `shouldBe` []
    -- a directive
    nothing "ls %last/a"
    nothing "ls %history(0)/"
    -- an incomplete id that no node has
    nothing "ls @x"
    -- a quote that does not start a label, a regex
    nothing "ls x\"a"
    nothing "ls regex:\"a"
    nothing "ls regex:'a"
    -- a prefix that no command runs: it would copy a meeting point
    nothing "ls (a & b)/(((c & y) | k)/@/e & d)/"
  describe "names of commands" do
    let names before = map (.text) (completeWithoutGraph before).candidates
    it "offers the names that begin with what is typed, finished" do
      completeWithoutGraph "rm"
        `shouldBe` Completions 2 [candidate t True | t <- ["rm", "rmnf"]]
      names ":" `shouldBe` [":debug", ":d", ":import", ":i"]
      names "" `shouldBe` commandNames
    it "offers them where a command begins" do
      names "nid; n" `shouldBe` ["nid"]
      names "{nid;n" `shouldBe` ["nid"]
      names "at (a & b) n" `shouldBe` ["nid"]
      names "at a {nid; fs" `shouldBe` ["fsck"]
    it "offers none where a command does not begin" do
      names "ls n" `shouldBe` []
      names "ls %override({p" `shouldBe` ["plus"]
    it "offers no path where a command begins" $
      fst (completing [] "x") `shouldBe` noCompletions
  describe "the path of :import" do
    -- the rest of the line after the name and its spaces
    let importing before replaced texts looked =
          it (show before) $
            completing [] before
              `shouldBe` ( Completions replaced (map fileCandidate texts),
                           ["files " <> t | t <- looked]
                         )
    importing ":i " 0 ["a.txt", "dir/", "dir/b c", "dir/bin/"] [""]
    importing ":import d" 1 ["dir/", "dir/b c", "dir/bin/"] ["d"]
    importing ":i  dir/b" 5 ["dir/b c", "dir/bin/"] ["dir/b"]
    importing ":i dir/b " 6 ["dir/b c"] ["dir/b "]
    importing "nid; :i a" 1 ["a.txt"] ["a"]
    importing "at a :i a" 1 ["a.txt"] ["a"]
    importing "{:i a" 1 ["a.txt"] ["a"]
    -- the path is the rest of the line: ; and :i are in it
    importing ":i x; :i a" 0 [] ["x; :i a"]
    it "completes the name, not a path, before a space" $
      fst (completing [] ":i")
        `shouldBe` Completions 2 [candidate ":import" True, candidate ":i" True]
    it "lists a path as its last component" $
      map (.listed) (fst (completing [] ":i dir/b")).candidates
        `shouldBe` ["b c", "bin/"]
    it "completes no path where no command begins" $
      for_ ["ls :i a", "desc :i a", "ls \":i a"] \before ->
        filter ("files " `isPrefixOf`) (snd (completing [] before))
          `shouldBe` []
  describe "names after %" do
    it "offers the names that begin with what is typed" do
      completeWithoutGraph "ls %"
        `shouldBe` Completions
          1
          [ candidate t False
          | t <-
              [ "%never",
                "%origin",
                "%system-nodes",
                "%history(",
                "%last",
                "%targets(",
                "%all(",
                "%override("
              ]
          ]
      completeWithoutGraph "ls a/%ta"
        `shouldBe` Completions 3 [candidate "%targets(" False]
      completeWithoutGraph "ls (b & %la"
        `shouldBe` Completions 3 [candidate "%last" False]
      completeWithoutGraph "ls %system-n"
        `shouldBe` Completions 9 [candidate "%system-nodes" False]
      completeWithoutGraph "ls %x" `shouldBe` noCompletions
    it "offers only names that the path parser takes after %" $
      -- a bare name parses as a path; one with arguments is read up to
      -- its end, where the arguments are missing
      for_ (completeWithoutGraph "ls %").candidates \c ->
        let accepted = case parsePath c.text of
              Right _ -> True
              Left e ->
                "(" `isSuffixOf` c.text
                  && map errorOffset (toList (bundleErrors e))
                    == [length c.text]
         in (c.text, accepted) `shouldBe` (c.text, True)
    it "offers no name in a label or a quote" do
      let offered before = map (.text) (completeWithoutGraph before).candidates
      offered "ls a%l" `shouldBe` []
      offered "ls \"%l" `shouldBe` []
      offered "ls \"foo %l" `shouldBe` []
    it "offers no name in a regex or a URL" do
      let offered before = map (.text) (completeWithoutGraph before).candidates
      offered "ls !{regex %l" `shouldBe` []
      offered "ls https://example.com/?q=%l" `shouldBe` []
    it "offers names in a path after another argument" $
      completeWithoutGraph "mv a %la"
        `shouldBe` Completions 3 [candidate "%last" False]
  describe "ids" do
    -- 000000000001, 000000000002 and 000000001000
    let n1 = smallNID 1
        n2 = smallNID 2
        far = smallNID (62 ^ (3 :: Int))
    -- the candidates are whole ids with their @, and replace the @ that
    -- is typed too
    it "offers the nodes whose id begins with what is typed" do
      completing [n1, n2, far] "ls @000000000"
        `shouldBe` ( Completions 10 [candidate (tshow n) False | n <- [n1, n2]],
                     ["nodes 000000000"]
                   )
      fst (completing [n1] "ls @")
        `shouldBe` Completions 1 [candidate (tshow n1) False]
    it "leaves one @ before the id it completes" do
      completedTo [n1] "ls @0" `shouldBe` ["ls @000000000001"]
      completedTo [n1] "ls a/@" `shouldBe` ["ls a/@000000000001"]
    it "completes a path when no node's id begins with it" $
      completing [far] "ls @0000000000"
        `shouldBe` (noCompletions, ["nodes 0000000000"])
    it "completes the @ of a path when there is no node" $
      completing [] "ls @"
        `shouldBe` (Completions 0 [candidate "/" False], ["nodes "])
    it "does not take more characters than an id has for one" $
      fst (completing [n1] "ls @0000000000001") `shouldBe` noCompletions

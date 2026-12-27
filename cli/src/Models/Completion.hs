-- | Completion of the word before the cursor, apart from the graph: what
-- is typed there and what can replace it.
--
-- The candidates that the graph decides, the nodes whose id begins with
-- what is typed and the labels that continue a path, come from
-- 'CompletionLookups', which the caller gives: the REPL reads them from
-- the graph it has open ("Executable.GraphEditor.Completion"), and
-- 'withoutGraph' has none of them, for a caller that has no graph. What
-- needs no graph is offered either way: the names of commands
-- ('commandNames'), the names after @%@ ('percentNames'), the @/@ that is
-- all that can follow a term that is not a label, and nothing for a path
-- that no command runs or that has a directive in it. The files that the
-- argument of @:import@ can name come from the lookups too, which the REPL
-- reads from the filesystem.
module Models.Completion
  ( Completions (..),
    Candidate (..),
    candidate,
    CompletionLookups (..),
    complete,
    completeCommandLine,
    withoutGraph,
    completeWithoutGraph,
    spec_complete,
  )
where

import Control.Monad.State.Strict qualified as S
import Data.Char (isAlpha, isSpace)
import Data.Text qualified as T
import Graph.SystemNodes (originNID, systemNodeNID, tagsNID)
import Models.Command.Parse (commandNames, importNames, startsCommand)
import Models.LegacyPartialPath
import Models.NID
import Models.Path.Parse
  ( isPlainLabel,
    parsePath,
    percentNames,
    quoteLabel,
    renderLabel,
    renderTypedLabelWith,
  )
import Models.Path.Simple
import Models.PathPattern.Compile (checkCopies)
import MyPrelude
import Text.Megaparsec (bundleErrors, errorBundlePretty, errorOffset)
import Utils.Base62 (isBase62Char)
import Utils.Parsing (openStringLiteral)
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
    -- | The labels that continue this path from the current node to at
    -- least one match. The path is one that commands run ('checkCopies').
    labelsAfter :: Path -> m [TypedLabel],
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
      labelsAfter = \_ -> pure [],
      labelTextAsStored = id,
      filePathsWithPrefix = \_ -> pure []
    }

-- | The completions that need no graph.
completeWithoutGraph :: Text -> Completions
completeWithoutGraph = runIdentity . complete withoutGraph

-- | The completions of the word before the cursor, given the text before
-- the cursor: a command line up to the cursor.
--
-- A word where a command begins ('startsCommand') is completed to the
-- names of commands that begin with it ('commandNames'), each finished.
-- A word that is @%@ and the start of a name after it is completed to the
-- names that begin with it ('percentNames'), each with the @(@ of its
-- arguments if it takes any. A word that is @\@@ and the start of an id
-- is completed to the nodes whose id begins with it, each written with
-- its @\@@, which replaces the one that is typed; when there are none, or
-- the word is not such a start, it is completed as the end of a path.
-- The argument of @:import@, the rest of the line, is completed to the
-- files and directories whose path begins with it ('importPathBefore').
complete :: (Monad m) => CompletionLookups m -> Text -> m Completions
complete = completeCommandLine commandNames

-- | 'complete' for a command line whose commands have these names: the
-- REPL's has @:q@ too.
completeCommandLine ::
  (Monad m) => [Text] -> CompletionLookups m -> Text -> m Completions
completeCommandLine names lookups before
  | Just typed <- importPathBefore before =
      lookups.filePathsWithPrefix typed <&> \paths ->
        Completions
          { replaced = length typed,
            -- not finished: a space after it would be in the path
            candidates = map fileCandidate paths
          }
  | Just word <- commandNameBefore before =
      pure
        Completions
          { replaced = length word,
            candidates = [candidate n True | n <- names, word `isPrefixOf` n]
          }
  | otherwise = case nidPrefixBefore before of
      Nothing
        | Just name <- percentNameBefore before ->
            pure
              Completions
                { replaced = length name + 1,
                  candidates =
                    [ candidate ("%" <> n <> bool "" "(" arguments) False
                    | (n, arguments) <- percentNames,
                      name `isPrefixOf` n
                    ]
                }
        | otherwise -> pathCompletions
      Just prefix ->
        lookups.nodesWithPrefix prefix >>= \case
          [] -> pathCompletions
          nids ->
            pure
              Completions
                { replaced = length prefix + 1,
                  candidates = [candidate (tshow n) False | n <- nids]
                }
  where
    pathCompletions = case pathSiteBefore before of
      NoPathSite -> pure noCompletions
      -- not finished: a label follows it, not a space
      AfterTerm -> pure (Completions 0 [candidate "/" False])
      LabelAfter p typed -> do
        labels <- lookups.labelsAfter p
        -- what is replaced is counted as it is typed. What is typed is
        -- taken for whole characters: where an accent is stored with its
        -- letter, a letter typed without it begins no label that has it
        let (prefix, replaced) = case typed of
              Unquoted partial -> (lookups.labelTextAsStored partial, length partial)
              InQuote l written -> (lookups.labelTextAsStored l, written)
            textOf = \case
              ByText t -> Just t
              ById t _ -> t
            -- a label without a text is offered where nothing is typed yet
            matching = case typed of
              Unquoted "" -> labels
              _ -> filter (maybe False (prefix `isPrefixOf`) . textOf) labels
            render = renderTypedLabelWith case typed of
              -- all quoted when one is, so that they share the prefix
              -- typed (haskeline puts what they share in place of it)
              Unquoted partial
                | not (null partial) && any needsQuotes (mapMaybe textOf matching) ->
                    quoteLabel
                | otherwise -> \t -> bool renderLabel quoteLabel (needsQuotes t) t
              InQuote {} -> quoteLabel
        pure
          Completions
            { replaced,
              candidates = [candidate (render l) False | l <- matching]
            }

-- | Whether a label is offered in quotes: when it is not a plain word, and
-- when it is one that a command may read as an option (@--dry-run@), which
-- no command does in quotes.
needsQuotes :: Text -> Bool
needsQuotes t = not (isPlainLabel t) || "--" `isPrefixOf` t

noCompletions :: Completions
noCompletions = Completions 0 []

-- | The base62 characters after an @\@@ at the end of the text, when they
-- are no more than an id has.
nidPrefixBefore :: Text -> Maybe Text
nidPrefixBefore before =
  case span isBase62Char (take (nidDigits + 1) (reverse (unpack before))) of
    (reversedPrefix, '@' : _) -> Just (pack (reverse reversedPrefix))
    _ -> Nothing

-- | What is typed of the argument of @:import@, when the text ends in it:
-- the rest of the line after the name and the spaces after it, as the
-- command parser reads it, where a command begins before the name
-- ('startsCommand').
importPathBefore :: Text -> Maybe Text
importPathBefore before =
  headMay
    [ typed
    | (start, rest) <- zip (T.inits before) (T.tails before),
      name <- importNames,
      Just afterName <- [T.stripPrefix name rest],
      let (spaces, typed) = T.span isSpace afterName,
      not (null spaces),
      startsCommand start
    ]

-- | A file path that a list shows as its last component, a directory's
-- with its @/@.
fileCandidate :: Text -> Candidate
fileCandidate path =
  Candidate
    { text = path,
      finished = False,
      listed = case T.stripSuffix "/" path of
        Just directory -> lastComponent directory <> "/"
        Nothing -> lastComponent path
    }
  where
    lastComponent = snd . T.breakOnEnd "/"

-- | The word at the end of the text, when a command begins where it
-- does.
commandNameBefore :: Text -> Maybe Text
commandNameBefore before =
  guard (startsCommand (pack (reverse reversedStart)))
    $> pack (reverse reversedWord)
  where
    (reversedWord, reversedStart) = break endsWord (reverse (unpack before))
    endsWord c = isSpace c || c `elem` (";{}" :: String)

-- | What is typed of a name after a @%@ at the end of the text, when the @%@
-- starts a term: where a label typed instead of it would be a label of its own, as
-- path completion reads the text ('pathSiteBefore'). So not in a label, a
-- quote, a regex or a URL, nor in a path with a directive (such as in a
-- directive's arguments).
percentNameBefore :: Text -> Maybe Text
percentNameBefore before =
  case span inName (reverse (unpack before)) of
    (reversedName, '%' : reversedStart)
      | startsTerm (pack (reverse reversedStart)) ->
          Just (pack (reverse reversedName))
    _ -> Nothing
  where
    inName c = isAlpha c || c == '-'
    startsTerm start
      | LabelAfter _ (Unquoted "x") <- pathSiteBefore (start <> "x") = True
      | otherwise = False

-- | What the end of the path before the cursor is, for completion.
data PathSite
  = -- | Nothing can be completed: no path, one that does not parse, has a
    -- directive in it or is one that no command runs.
    NoPathSite
  | -- | A term that is finished, which only an operator can follow: one
    -- that is not a label, a quoted label once its quote is closed, or in
    -- a group a label followed by a space. Of the operators @/@ is
    -- offered, which goes on along the path.
    AfterTerm
  | -- | A label that is typed after a path: labels that continue the path
    -- and begin with it.
    LabelAfter Path LabelTyped
  deriving stock (Eq, Show)

-- | What is typed of a label.
data LabelTyped
  = -- | A plain word, or nothing.
    Unquoted Text
  | -- | In a quote that is not closed: what it says so far, and how many
    -- characters it is written in, the opening quote included.
    InQuote Text Int
  deriving stock (Eq, Show)

-- | What is before the cursor, as 'pathEndBefore' reads it. Each side of
-- a group starts where the group does, so it continues the path that
-- leads to the group; a space in a group is in the path (the argument
-- goes on to the closing parenthesis), so after a label it ends the label
-- and not the argument. A group is opened where a term starts: at the
-- start of an argument, after a @/@ or in another group.
pathSiteBefore :: Text -> PathSite
pathSiteBefore before = fromMaybe NoPathSite do
  end <- pathEndBefore before
  case unsnoc end.groups of
    Nothing -> do
      partial <- getLegacyPartialPath end.outside
      site end.quoted [] partial (end.outside, False)
    Just (opened, current) -> do
      guard (startsTerm end.outside)
      LegacyPartialPath leading "" <- getLegacyPartialPath end.outside
      inner <- for opened \g -> do
        guard (startsTerm (T.stripEnd g))
        LegacyPartialPath segments "" <- getGroupPartialPath g
        pure segments
      partial <- getGroupPartialPath current
      site
        end.quoted
        (leading <> concat inner)
        partial
        (current, True)
  where
    -- the path before the label or term, the label or term, and the text
    -- that they end, with whether it is in a group
    site quoted leading partial text = case partial of
      MissingSlash _ -> guard (isNothing quoted) $> AfterTerm
      LegacyPartialPath segments label -> case quoted of
        Nothing
          | uncurry (finished label) text -> Just AfterTerm
          | otherwise -> labelAfter segments (Unquoted (pack label))
        Just written -> do
          guard (null label)
          l <- openStringLiteral written
          labelAfter segments (InQuote l (length written + 1))
      where
        labelAfter segments typed =
          let p = case leading <> segments of
                [] -> One
                p0 : rest -> foldl' (:/) p0 rest
           in -- a prefix that no command runs completes to nothing
              case checkCopies p of
                Right _ -> Just (LabelAfter p typed)
                Left _ -> Nothing
    -- a label is finished by its closing quote, also an empty one, and in
    -- a group by a space, where there is a label before the space
    finished label t inGroup =
      closed || (inGroup && not (null label) && maybe False isSpace (lastMay t))
      where
        closed = lastMay (if inGroup then T.stripEnd t else t) == Just '"'
    -- an argument starts after a space, a term after a /
    startsTerm t = maybe True (\c -> isSpace c || c == '/') (lastMay t)

spec_complete :: Spec
spec_complete = do
  -- lookups that record what was looked up; the origin has the labels
  -- bar, baz and qux, and a has c
  let labels = \case
        One -> ["bar", "baz", "qux"]
        Literal "a" -> ["c"]
        _ -> []
      graph nids =
        CompletionLookups
          { nodesWithPrefix = \prefix -> do
              S.modify (<> ["nodes " <> prefix])
              pure (filter ((prefix `isPrefixOf`) . nidRepresentation) nids),
            labelsAfter = \p -> do
              S.modify (<> ["labels " <> tshow p])
              pure (labels p),
            labelTextAsStored = id,
            filePathsWithPrefix = \typed -> do
              S.modify (<> ["files " <> typed])
              pure (filter (typed `isPrefixOf`) files)
          }
      files = ["a.txt", "dir/", "dir/b c", "dir/bin/"]
      completing nids before = S.runState (complete (graph nids) before) []
      -- the text before the cursor after taking each candidate
      completedTo nids before =
        let c = fst (completing nids before)
         in [dropEnd c.replaced before <> x.text | x <- c.candidates]
      offers before replaced texts =
        it (show before) $
          fst (completing [] before)
            `shouldBe` Completions replaced [candidate t False | t <- texts]
  describe "labels" do
    offers "ls " 0 ["bar", "baz", "qux"]
    offers "ls ba" 2 ["bar", "baz"]
    offers "ls a/" 0 ["c"]
    offers "ls a/c" 1 ["c"]
    offers "mv a q" 1 ["qux"]
    offers "mv a x" 1 []
    offers "ls x & ba" 2 ["bar", "baz"]
    -- a space ends the argument before it: a new path starts
    offers "mv a " 0 ["bar", "baz", "qux"]
    offers "mv q " 0 ["bar", "baz", "qux"]
    offers "mv a  " 0 ["bar", "baz", "qux"]
    offers "mv a\t" 0 ["bar", "baz", "qux"]
    offers "mv a b " 0 ["bar", "baz", "qux"]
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
    -- two paths side by side in a group, a group right after a label or
    -- a reversed group
    nothingIn "ls (a b"
    nothingIn "ls (a b/"
    nothingIn "ls x(a"
    nothingIn "ls (x(a"
    nothingIn "ls ~(a/"
    -- a directive's arguments
    nothingIn "ls %targets(a & b"
    nothingIn "ls %override({plus = shared}, a & b"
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
          withoutGraph {labelsAfter = pure . quotingLabels}
        quotes before replaced texts =
          it (show before) $
            runIdentity (complete quoting before)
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
    it "says what a quote replaces without a graph" $
      completeWithoutGraph "ls a/\"b c" `shouldBe` Completions 4 []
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
          let c = runIdentity (complete quoting ("ls " <> p))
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
              { labelsAfter = \_ ->
                  Identity [ById (Just "a b") (smallNID 1), ById Nothing (smallNID 2), memberLabel]
              }
          offered = map (.text) . (.candidates) . runIdentity . complete labels
          at i = tshow (smallNID i)
      offered "ls " `shouldBe` ["\"a b\"" <> at 1, "*" <> at 2, "."]
      offered "ls a" `shouldBe` ["\"a b\"" <> at 1]
    it "quotes a label that a command would read as an option" do
      let options =
            withoutGraph {labelsAfter = \_ -> Identity ["--dry-run", "-x"]}
          offered = map (.text) . (.candidates) . runIdentity . complete options
      offered "rm " `shouldBe` ["\"--dry-run\"", "-x"]
      offered "rm --d" `shouldBe` ["\"--dry-run\""]
      offered "rm \"--d" `shouldBe` ["\"--dry-run\""]
      offered "rm -" `shouldBe` ["\"--dry-run\"", "\"-x\""]
    it "offers a label that parses back, quoted or not" $
      property \(pack -> l) ->
        let single = withoutGraph {labelsAfter = \_ -> Identity [ByText l]}
            parsed before =
              [ either (const Nothing) Just (parsePath x.text)
              | x <- (runIdentity (complete single before)).candidates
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
      completeWithoutGraph "ls a/b" `shouldBe` Completions 1 []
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
    -- a quote that does not start a label, an escape not finished, a regex
    nothing "ls x\"a"
    nothing "ls \"a\\"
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
      names "ls %override({p" `shouldBe` []
    it "offers no path where a command begins" $
      fst (completing [] "x") `shouldBe` Completions 1 []
    it "offers the names that it is given" $
      runIdentity (completeCommandLine [":q", "nid"] withoutGraph ":")
        `shouldBe` Completions 1 [candidate ":q" True]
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
    importing ":i x; :i a" 7 [] ["x; :i a"]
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
      completeWithoutGraph "ls %x" `shouldBe` Completions 2 []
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
      completing [n1] "ls @0000000000001"
        `shouldBe` (noCompletions, [])

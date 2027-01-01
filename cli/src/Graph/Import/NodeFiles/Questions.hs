-- | What an import of a graph of node files asks the user, one question for each
-- kind of what has to be settled ("Graph.Import.NodeFiles.Fixes"), and what it
-- says of it
module Graph.Import.NodeFiles.Questions
  ( Ask,
    askTerminal,
    Answers (..),
    noAnswers,
    Outcome (..),
    settleAll,
    refusal,
    askToDownload,
    askOfDamage,
    askOfChanges,
    confirm,
    describeChanges,
    describeCase,
    short,
    isLong,
  )
where

import Data.ByteString.Char8 qualified as C
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Error.UserError
import Graph.Import.NodeFiles.Fixes
import Graph.Import.NodeFiles.Plan
import Graph.Import.NodeFiles.Source (Kind (Outdated), counted, downloadCommand, shownName, shownTime, upToThree)
import Graph.SystemNodes
import Models.Edge
import Models.NID
import Models.Path.Parse (quoteLabel)
import MyPrelude hiding (ask)
import System.Info (os)
import System.Posix.Files (getFdStatus, isNamedPipe, isSocket)
import System.Posix.IO (stdError)
import Utils.PrintedCommand (shellCommand, shellWord)

-- | Show this and read a line. There is none at the end of the input.
type Ask = Text -> IO (Maybe Text)

-- | Ask at the terminal, if the input comes from one. What is said may go
-- through a pipe, such as to tee, but not to a file, where nobody sees it.
askTerminal :: IO (Maybe Ask)
askTerminal = do
  canAnswer <- hIsTerminalDevice stdin
  canSee <-
    (||)
      <$> hIsTerminalDevice stderr
      <*> ((\s -> isNamedPipe s || isSocket s) <$> getFdStatus stdError)
  pure . justIfTrue (canAnswer && canSee) $ \text -> do
    hPut stderr (encodeUtf8 text)
    hFlush stderr
    (Just . decodeUtf8With lenientDecode <$> C.hGetLine stdin) `catch` \e ->
      if isEOFError e then pure Nothing else throwIO e

stopped :: IO a
stopped = throwIO (OtherError "nothing was imported, and nothing was changed (import-stopped)")

-- | At most a line or two of a text
short :: Text -> Text
short t
  | length t > 160 = take 160 t <> "…"
  | otherwise = t

isLong :: Text -> Bool
isLong t = short t /= t

-- | Up to two of these, on a line
suchAs :: [Text] -> [Text]
suchAs = \case
  [] -> []
  [a] -> ["  " <> short a]
  [a, b] -> ["  " <> short a, "  " <> short b]
  a : b : _ -> ["  such as " <> short a, "  and " <> short b]

-- | Those of the cases of a question that it shows, and whether that is all.
-- Where the newest are what matters, a list of all would put them far above the
-- prompt.
someOf :: Topic -> [Text] -> ([Text], Bool)
someOf t shown = case t of
  FileProgramMissing -> ([], True)
  DataFilesMissing ->
    ( map (("  " <>) . short) (take 10 shown) <> ["  and " <> tshow (length shown - 10) <> " more" | length shown > 10],
      length shown <= 10
    )
  _ -> (suchAs shown, length shown <= 2)

-- * Choices

-- | Show these lines and the choices, each with what is typed for it, until
-- one is made. The first is that of Enter.
choose :: Ask -> [Text] -> [(Text, Text, a)] -> [(Text, Text, Either [Text] a)] -> IO a
choose ask text choices others = asking (text <> map shown choices <> [others' | not (null others)] <> [prompt])
  where
    shown (key, what, _) = "  " <> take 7 (key' <> "       ") <> what
      where
        key' = if null key then "Enter" else key
    others' = "  (" <> intercalate ", " [key <> ": " <> what | (key, what, _) <- others] <> ")"
    prompt = "> "
    asking said =
      ask (intercalate "\n" said) >>= \case
        Nothing -> stopped
        Just line -> case find ((== toLower (T.strip line)) . fst) answers of
          Just (_, Right a) -> pure a
          Just (_, Left more) -> asking (more <> map shown choices <> [prompt])
          Nothing -> asking ["  please type one of these: " <> intercalate ", " [if null key then "Enter" else key | (key, _) <- answers], prompt]
    answers = [(key, Right a) | (key, _, a) <- choices] <> [(key, a) | (key, _, a) <- others]

data Choice = Again | All Decision | Singly | Stop

-- * Settling

data Answers = Answers
  { -- | By the cases of a question, what to do with each. If the user changes
    -- the graph or this device meanwhile, an answer holds only for a question
    -- with exactly the same cases, since the user has seen no others.
    given :: Map [Case] [(Case, Decision)],
    -- | how many questions were asked
    asked :: Int
  }

noAnswers :: Answers
noAnswers = Answers mempty 0

data Outcome
  = Settled Contents
  | -- | The user may have changed the graph or this device. Read it again.
    LookAgain

-- | The cases of each question, of one or more topics
questionsIn :: Map Topic [Case] -> [[(Topic, [Case])]]
questionsIn cases = map pure big <> [small | not (null small)]
  where
    (small, big) = partition (isSmall . fst) (mapToList cases)

-- | Settle all by the answers given so far, and ask for the others. Given are
-- the path of the graph and the clock.
settleAll :: Maybe Ask -> FilePath -> Text -> Contents -> Answers -> IO (Outcome, Answers)
settleAll ask' source clock = go True
  where
    go isFirst contents answers = case questionsIn cases of
      [] -> pure (Settled contents, answers)
      questions@(next : _)
        | Just decided <- lookup (allOf next) answers.given -> go isFirst (settle decided contents) answers
        | otherwise -> case ask' of
            Nothing -> throwIO . OtherError =<< refusal source cases
            Just ask -> do
              let open = length [() | x <- questions, allOf x `notMember` answers.given]
              when (isFirst && answers.asked == 0) . void $
                sayErr (counted open "question" <> " before the import. Your graph stays as it is, and ctrl-C stops.")
              question ask (called contents) (answers.asked + 1) (answers.asked + open) next >>= \case
                Nothing -> pure (LookAgain, answers)
                Just decided ->
                  go False (settle decided contents) $
                    Answers {given = insertMap (allOf next) decided answers.given, asked = answers.asked + 1}
      where
        cases = casesIn contents
    allOf = concatMap snd

    -- Nothing to look again
    question ask name number total topics = do
      shown <- traverse (describeCase name) cases
      choice <- choose ask (heading <> text shown) choices (others shown)
      case choice of
        Stop -> stopped
        Again -> pure Nothing
        All decision -> pure (Just [(x, decision) | x <- cases])
        Singly -> Just <$> singly ask name cases
      where
        cases = allOf topics
        heading = ["", "Question " <> tshow number <> " of " <> tshow total <> ": " <> title]
        (title, text) = case topics of
          [(t, xs)]
            | not (isSmall t) ->
                (withCode t (things t (length xs)), \shown -> fst (someOf t shown) <> map ("  " <>) (advice source clock t xs))
          _ -> ("small fixes, which lose nothing", const ["  " <> withCode t (doneWith t Keep (length xs)) | (t, xs) <- topics])
        choices = maybe [] (choicesOf . fst) (headMay topics)
        others shown =
          [("a", "list all", Left (map ("  " <>) shown)) | any (\(t, _) -> isSmall t || not (snd (someOf t shown))) topics || any isLong shown]
            <> [("?", "why", Left ["  " <> why]) | Just why <- [reason . fst =<< headMay topics]]
            <> [("q", "stop", Right Stop)]

    singly ask name cases = go' (zip [1 :: Int ..] cases)
      where
        go' = \case
          [] -> pure []
          (i, x) : rest -> do
            shown <- describeCase name x
            choose
              ask
              ["", tshow i <> " of " <> tshow (length cases) <> ": " <> shown]
              ( [("", "keep it", Just (Keep, False)) | isLossless x]
                  <> [("k", "keep it", Just (Keep, False)) | not (isLossless x)]
                  <> [("l", "leave it out", Just (LeaveOut, False))]
                  <> [("r", "keep this one and the rest", Just (Keep, True)) | isLossless x && not (null rest)]
              )
              [("q", "stop", Right Nothing)]
              >>= \case
                Nothing -> stopped
                Just (d, True) -> pure ((x, d) : [(y, d) | (_, y) <- rest])
                Just (d, False) -> ((x, d) :) <$> go' rest
        isLossless x = topicOf x /= CapitalsInDoubt

-- | What there is to choose. Enter drops nothing.
choicesOf :: Topic -> [(Text, Text, Choice)]
choicesOf = \case
  FilesNotDownloaded -> [lookAgain, ("w", "import without them", All LeaveOut)]
  FilesForbidden -> [lookAgain, withoutData]
  NoFiles -> [lookAgain, withoutData]
  DataFilesMissing -> [lookAgain, withoutData]
  FileProgramMissing -> [lookAgain]
  FutureTimes -> [lookAgain, ("c", "the clock is right: these nodes show the moment of the import", All LeaveOut)]
  DataTooLarge -> [stop, withoutData]
  FieldsUnknown -> [stop, ("l", "leave them out", All LeaveOut)]
  DatesWithTimesOfSystemNodes -> [stop, ("l", "leave out these times", All LeaveOut)]
  CapitalsInDoubt -> [stop, ("1", "decide one by one", Singly), ("l", "leave them out", All LeaveOut)]
  Capitals -> [("", "use them as the data of these nodes", All Keep), ("1", "decide one by one", Singly), ("l", "leave them out", All LeaveOut)]
  LeftOutInUse -> [("", "keep these edges and data, in new nodes under migrated-nodes", All Keep), ("1", "decide one by one", Singly), ("l", "leave them out", All LeaveOut)]
  _ -> [("", "do this", All Keep)]
  where
    lookAgain = ("", "look again", Again)
    withoutData = ("w", "import these nodes without data", All LeaveOut)
    stop = ("", "stop", Stop)

-- | What helps, with commands for a shell
advice :: FilePath -> Text -> Topic -> [Case] -> [Text]
advice source clock topic cases = case topic of
  FilesNotDownloaded ->
    [ "To download them: select them in Finder and choose Download Now in their menu, or with iCloud: "
        <> downloadCommand source [(kind, name) | NotDownloaded _ _ kind name <- cases],
      "Then wait until Finder shows no cloud beside them. That needs a connection, and room for them and for the new graph, which is about as large. If macOS takes them away again, turn off Optimize Mac Storage until the import is done."
    ]
      <> [ "If one never becomes the newest, compare it with iCloud.com. If it is the same there, import a copy of the graph outside of iCloud."
         | or [kind == Outdated | NotDownloaded _ _ kind _ <- cases]
         ]
  FilesForbidden -> ["To allow it: " <> shellCommand allowing]
  DataFilesMissing ->
    [ "If another device added them, the files may still be on their way: let it finish uploading, then look again.\
      \ A node whose data you removed, such as with sd ^deleted, is here too, and can go without. The newest are first."
    ]
      <> upToThree [copies | DataMissing _ _ _ (Just copies) <- cases]
  FileProgramMissing
    | os == "darwin" -> ["It is in /usr/bin, which isn't in your PATH."]
    | otherwise -> ["To install it: " <> shellCommand "sudo apt install file"]
  FutureTimes -> ["This device's clock shows " <> clock <> ". If that is wrong, set it."]
  _ -> []
  where
    word = shellWord . pack
    allowing
      | length cases > 5 = "find -L " <> word source <> " -maxdepth 1 -name '*.data' ! -perm -u=r -exec chmod u+r {} +"
      | otherwise = unwords ("chmod u+r" : [word path | Forbidden _ path <- cases])

reason :: Topic -> Maybe Text
reason = \case
  DataFilesMissing ->
    Just
      "file-hashes has a hash of each file that ge imported. It stays if the data is removed or moved to another node, or if that import was stopped before it wrote the file. So ge can't tell which of these nodes should have data."
  FutureTimes -> Just "No node can show a time later than the change that wrote it, here the import."
  FieldsUnknown -> Just "The new graph holds only what ge knows. The fields stay in your graph."
  Capitals -> Just capitals
  CapitalsInDoubt -> Just capitals
  LeftOutInUse -> Just "The new graph has times without nodes for days, months and years, and no file-hashes. Under import-urls, it has only http and https URLs without a user name."
  t | isSmall t -> Just "The new graph has system nodes with fixed ids, names and data, and no U+0000 in labels."
  _ -> Nothing
  where
    capitals = "On a disk that ignores capitals, ge shows such a file as the data of the node."

-- * Words

code :: Topic -> Text
code = \case
  FilesNotDownloaded -> "unreadable-files"
  FilesForbidden -> "data-not-imported"
  NoFiles -> "unreadable-files"
  DataFilesMissing -> "data-file-missing"
  FileProgramMissing -> "no-file-type"
  FutureTimes -> "times-in-the-future"
  DataTooLarge -> "blob-too-large"
  FieldsUnknown -> "unknown-fields"
  DatesWithTimesOfSystemNodes -> "nodes-left-out-in-use"
  CapitalsInDoubt -> "data-without-node"
  Capitals -> "data-without-node"
  LeftOutInUse -> "nodes-left-out-in-use"
  SystemNodeData -> "system-node-data"
  LabelsWithNul -> "label-with-nul"
  SystemNamesInUse -> "system-name-in-use"
  FixedIdsInUse -> "fixed-ids-in-use"
  DatesThatDoNotExist -> "nodes-left-out-in-use"
  DatesOfSystemNodes -> "nodes-left-out-in-use"

withCode :: Topic -> Text -> Text
withCode t text = text <> " (" <> code t <> ")"

-- | What the cases are
things :: Topic -> Int -> Text
things t n = case t of
  FilesNotDownloaded -> counted n "file" <> " whose newest version isn't downloaded from iCloud or another service"
  FilesForbidden -> counted n "data file" <> " without permission to read"
  NoFiles -> counted n "data file" <> (if n == 1 then " that is no file" else "s that are no files")
  DataFilesMissing -> counted n "node" <> " for which ge recorded data, but whose data " <> (if n == 1 then "file isn't here" else "files aren't here")
  FileProgramMissing -> "the program file, which finds the types of data, isn't there"
  FutureTimes -> counted n "node" <> " with times later than now"
  DataTooLarge -> counted n "data file" <> " larger than 4 GiB, the most that a node can hold"
  FieldsUnknown -> counted n "field" <> " that ge doesn't know"
  DatesWithTimesOfSystemNodes -> counted n "system node" <> " used as a date, by which other nodes have times"
  CapitalsInDoubt -> counted n "way" <> " to match data files to nodes, whose names differ in capitals"
  Capitals -> counted n "data file" <> " whose name differs from the node's in capitals"
  LeftOutInUse -> counted n "node" <> " with edges or data that the new graph has no place for"
  SystemNodeData -> counted n "system node" <> " with data"
  LabelsWithNul -> counted n "label" <> " with the character U+0000"
  SystemNamesInUse -> counted n "edge" <> " with the name of a system node"
  FixedIdsInUse -> counted n "node" <> " with the id of a system node"
  DatesThatDoNotExist -> counted n "day" <> " with a second date that doesn't exist"
  DatesOfSystemNodes -> counted n "system node" <> " used as a date"

-- | What is done with them
doneWith :: Topic -> Decision -> Int -> Text
doneWith t decision n =
  things t n <> ": " <> case (t, decision) of
    (Capitals, Keep) -> "used"
    (CapitalsInDoubt, Keep) -> "used"
    (LeftOutInUse, Keep) -> "kept in new nodes"
    (DataFilesMissing, _) -> "imported without data"
    (FutureTimes, _) -> "show the moment of the import"
    (DatesWithTimesOfSystemNodes, _) -> "these times are left out"
    (SystemNodeData, _) -> "moved to new nodes"
    (LabelsWithNul, _) -> "taken out"
    (SystemNamesInUse, _) -> "renamed"
    (FixedIdsInUse, _) -> "given new ids"
    (DatesThatDoNotExist, _) -> "taken off"
    (DatesOfSystemNodes, _) -> "no date any more"
    _ -> "left out"

-- | Given what to call its nodes
describeCase :: (NID -> Text) -> Case -> IO Text
describeCase name = \case
  LaterThanNow n times -> do
    shown <- traverse (shownTime . (/ 1000) . fromIntegral) (toList times)
    pure (name n <> ": " <> intercalate ", " (ordNub shown))
  DataMissing n time label _ -> do
    shown <- traverse (shownTime . (/ 1000) . fromIntegral) time
    pure ("the data of " <> name n <> foldMap (\t -> " (changed " <> t <> ")") shown <> foldMap ((", " <>) . quoteLabel) label)
  x -> pure (describe name x)

-- | Without the times, which are shown in local time
describe :: (NID -> Text) -> Case -> Text
describe name = \case
  NotDownloaded n isNode _ _ -> (if isNode then "the node file of " else "the data of ") <> name n
  Forbidden n _ -> "the data of " <> name n
  NoFile n what -> "the data of " <> name n <> " is " <> what
  DataMissing n _ _ _ -> "the data of " <> name n
  NoFileProgram -> "file"
  LaterThanNow n _ -> name n
  TooLarge n -> "the data of " <> name n
  UnknownField text -> text
  DatedSystemNode e date losing ->
    name e.sink
      <> " as "
      <> date
      <> (if null losing then "" else ", the time of " <> intercalate ", " (ordNub [name n | (n, _) <- losing]))
  OtherCapitals n s _ -> nidRepresentation s <> ".data for " <> name n
  UsedButLeftOut n date use ->
    nameOf n date
      <> ", "
      <> name n
      <> ": "
      <> intercalate ", " (["data" | use.hasData] <> map (edgeOf n) (toList use.edges))
  DataOnSystemNode n -> "the data of " <> name n
  NulInLabel e -> shownEdgeBy name e
  NameInUse e -> shownEdgeBy name e
  FixedIdInUse n -> name n
  NoSuchDate n date -> date <> " of " <> name n
  where
    edgeOf n e
      | e.source /= n = quoteLabel e.transition <> " from " <> name e.source
      | otherwise = quoteLabel e.transition <> " to " <> name e.sink <> (if n == importUrlsNID then " (no URL to import)" else "")

-- | What stops an import that can't ask
refusal :: FilePath -> Map Topic [Case] -> IO Text
refusal source cases = do
  found <- for (mapToList cases) \(t, xs) -> do
    example <- traverse (describeCase tshow) (guard (t /= FileProgramMissing) *> headMay xs)
    pure ("- " <> withCode t (things t (length xs)) <> maybe "" ((", such as " <>) . short) example)
  pure . intercalate "\n" $
    (pack source <> " wasn't imported. In a terminal, the import asks what to do about:") : found

-- | What was changed, each with whether something of the source is missing in
-- the new graph by it, all its cases, and where the new nodes are
describeChanges :: Contents -> IO [(Bool, Text, [Text])]
describeChanges c =
  for (mapToList byTopic) \((t, d), changes) ->
    -- (the times later than now are wrong)
    (d == LeaveOut && t /= FutureTimes,doneWith t d (length changes),) <$> traverse described changes
  where
    byTopic = Map.fromListWith (flip (<>)) [((topicOf x.about, x.decision), [x]) | x <- c.changes]
    described x = describeCase tshow x.about <&> (<> maybe "" ((" → " <>) . either quoteLabel tshow) x.new)

-- | The last question, if there were any others. Given are the repairs, in
-- short, and how many nodes there will be.
confirm :: Ask -> Contents -> Maybe Text -> Int -> IO ()
confirm ask contents repair nodes = do
  changes <- map (\(_, what, _) -> what) <$> describeChanges contents
  isYes <-
    choose
      ask
      ( ["", "Ready to import " <> counted nodes "node" <> " and " <> counted (length contents.dataFiles) "data file" <> ":"]
          <> ["- repair the damage: " <> what | what <- toList repair]
          <> map ("- " <>) changes
      )
      [("", "import", True)]
      [("q", "stop", Right False)]
  unless isYes stopped

-- | Whether to repair the damage in what was read, or to look again. Given are
-- the problems, the files among theirs that were changed on several devices at
-- once, what to look at first, and what the repairs do and all of them, if they
-- are enough.
askOfDamage :: Maybe Ask -> FilePath -> [Text] -> [FilePath] -> (Maybe Text, [Text]) -> Maybe (Text, [Text]) -> IO Bool
askOfDamage ask' source problems conflicts (placeholders, copies) repair = case ask' of
  Nothing ->
    throwIO . OtherError . intercalate "\n" $
      [pack source <> " wasn't imported, since it is damaged: " <> title <> maybe "" ((", such as " <>) . short) (headMay problems)]
        <> first'
        <> ["In a terminal, the import can list all of these files." | length copies > 3]
        <> ["In a terminal, the import offers to repair this in the new graph." | isJust repair]
  Just ask ->
    choose
      ask
      ( ["", "The graph is damaged: " <> title]
          <> ["  such as " <> short problem | problem <- take 1 problems]
          <> map ("  " <>) first'
          <> ["  Repair: " <> what | Just (what, _) <- [repair]]
      )
      ( case repair of
          Just _ -> [("", "stop", Nothing), ("r", "repair this in the new graph only", Just True), ("g", "look again", Just False)]
          Nothing -> [("", "look again", Just False)]
      )
      ( [("a", "list all", Left (map ("  " <>) (problems <> allCopies <> foldMap (("Repairs:" :) . snd) repair)))]
          <> [("q", "stop", Right Nothing)]
      )
      >>= maybe stopped pure
  where
    title = counted (length problems) "problem" <> " (damaged-graph)"
    -- the commands in these have to stay whole
    first' = stillComing : [likelyReason | not (null conflicts)] <> toList placeholders <> upToThree copies
    stillComing =
      "If iCloud or another program syncs this graph, what is missing may still be coming: let it finish on every device first."
    likelyReason =
      tshow (length conflicts)
        <> " of the files with these problems "
        <> (if length conflicts == 1 then "has" else "have")
        <> " other versions or conflict copies, so changes on several devices at once are the likely reason. What is missing may be in those (conflict-versions): "
        <> intercalate ", " (upToThree (map shownName conflicts))
    allCopies = if length copies > 3 then "Conflict copies of missing node files:" : copies else []

-- | Ask to look again once files are downloaded, among them node files: without
-- those, all that they are about would be damage
askToDownload :: Maybe Ask -> FilePath -> [Case] -> IO ()
askToDownload ask' source cases = case ask' of
  Nothing -> throwIO . OtherError =<< refusal source (singletonMap FilesNotDownloaded cases)
  Just ask ->
    askToLookAgain
      ask
      (withCode FilesNotDownloaded (things FilesNotDownloaded (length cases)))
      (map (describe tshow) cases)
      (advice source "" FilesNotDownloaded cases)

-- | Ask to look again after the graph changed
askOfChanges :: Ask -> [Text] -> IO ()
askOfChanges ask changes = askToLookAgain ask "The graph changed meanwhile (source-changed):" changes []

-- | Ask to look again, given what is wrong, all its cases and what helps
askToLookAgain :: Ask -> Text -> [Text] -> [Text] -> IO ()
askToLookAgain ask title cases help = do
  again <-
    choose
      ask
      (["", title] <> suchAs cases <> map ("  " <>) help)
      [("", "look again", True)]
      ([("a", "list all", Left (map ("  " <>) cases)) | length cases > 2 || any isLong cases] <> [("q", "stop", Right False)])
  unless again stopped

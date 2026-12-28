{-# LANGUAGE MultiWayIf #-}

-- | What an import of a graph of node files writes to a SQLite graph, and what
-- it can't carry over
-- (docs/storage-sync-next/imports-types-and-migration.md, "Importing node
-- files"). "Graph.Import.NodeFiles" does it.
module Graph.Import.NodeFiles.Plan
  ( Plan (..),
    PlannedLabel (..),
    planImport,
    Obstacles (..),
    InUse (..),
    Use (..),
    describeInUse,
    lostEdges,
    unusedLabel,
    labelsWithoutNul,
    newNode,
    making,
    lacking,
    labelsWanted,
    newLabels,
    laterThan,
    shownEdge,
    unknownFields,
    spec_planImport,
  )
where

import DAL.Log.Labels (toNFC)
import Data.Aeson.Decoding.ByteString (bsToTokens)
import Data.Aeson.Decoding.Tokens (TkArray (..), TkRecord (..), Tokens (..))
import Data.Aeson.Key qualified as Key
import Data.Char (isDigit, isHexDigit)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Time.Calendar (fromGregorianValid)
import Graph.Paths (excludedLargeSystemNodeNIDs)
import Graph.SystemNodes
import Graph.SystemNodes.Shared (SystemNode (..), descriptionLabelNID, systemNodeNamed, systemNodes)
import Graph.TypeTree
import Models.Connect
import Models.Edge
import Models.NID
import Models.Node
import Models.Path.Parse (quoteLabel)
import MyPrelude hiding (second)
import Utils.PrintedCommand (geCommand)
import Utils.Testing hiding (edge)

data Plan = Plan
  { nodes :: Set NID,
    -- | the times of nodes in the tree of dates, in milliseconds since 1970
    times :: Map NID (Set Int64),
    -- | with a member edge beside those with labels of their own that lead from
    -- a tag, or a list of favorites or worse nodes, to a node: node files count
    -- them as membership too
    edges :: Set (Edge PlannedLabel),
    -- | how many member edges that adds
    membersAdded :: Int,
    -- | the edges that give a node a tag or a place in a list in node files,
    -- which no planned edge gives it. With each, for every such tag and list,
    -- the nodes that stand for it.
    notMembers :: [(Edge Text, [Set NID])],
    -- | the domains and the rest of the imported URLs, and what they lead to
    urls :: Set (Text, Text, NID),
    -- | the labels of the edges into a node, in NFC, in which a file's name may
    -- be
    names :: Map NID (Set Text),
    -- | the nodes of dates that lead to no time of a node, which are left out
    -- like the others
    emptyDates :: Set NID,
    -- | the types that the graph has
    types :: TypeTree,
    -- | the nodes that have a type already, maybe one without a MIME type
    typed :: Set NID,
    -- | the tags without a name, if @tags@ is also a tag, a type or a list: the
    -- edges to them get the member label then
    namelessTags :: Set NID,
    -- | how many times the tree of dates gave to nodes that are left out
    timesLeftOut :: Int,
    -- | how many edges are the same as another in a SQLite graph
    linksInOne :: Int,
    -- | how many edges from @system-nodes@ and @sequence-ids@ lead to nodes of
    -- dates, to @import-dates@ and to @file-hashes@, and are left out
    linksLeftOut :: Int
  }
  deriving stock (Eq, Show, Generic)

data PlannedLabel
  = SystemLabel NID
  | -- | the plain label with this text, which is in NFC
    PlainText Text
  deriving stock (Eq, Ord, Show, Generic)

-- | What an import can't carry over
data Obstacles = Obstacles
  { inUse :: Set InUse,
    -- | the edges whose label has the character U+0000
    withNul :: Set (Edge Text),
    -- | the edges from `system-nodes` with the name of a system node that a
    -- SQLite graph has directly under it, which lead to another node
    namesInUse :: Set (Edge Text),
    -- | the nodes with times that are too late, with those
    tooLate :: Map NID (Set Int64)
  }
  deriving stock (Eq, Show, Generic)

-- | A use of what a SQLite graph has no place for
data InUse = InUse
  { -- | what is left out, or @import-urls@
    node :: NID,
    -- | the date that it stands for
    date :: Maybe Text,
    use :: Use
  }
  deriving stock (Eq, Ord, Show, Generic)

data Use
  = HasData
  | UsedByEdge (Edge Text)
  | -- | The day has times and also stands for this date, which doesn't exist.
    -- With the edge that makes it so, unless that also gives a date that exists.
    AlsoAtNoDate (Maybe (Edge Text))
  | NotAnImportableURL (Edge Text)
  | -- | The edge comes from a node that is left out too, or from itself. Its
    -- source has it as 'UsedByEdge'.
    FromLeftOut (Edge Text)
  | -- | A system node with uses, which only this edge makes a date
    -- With the nodes that have a time by this date, and that time.
    SystemNodeAsDate (Edge Text) [(NID, Text)]
  deriving stock (Eq, Ord, Show, Generic)

usesByNode :: Set InUse -> Map NID [InUse]
usesByNode found = Map.fromListWith (flip (<>)) [(u.node, [u]) | u <- toList found]

-- | What a node that is left out is called, given the dates that it stands for
nameOf :: NID -> [Text] -> Text
nameOf n = \case
  []
    | n == importDatesNID -> "import-dates"
    | n == fileHashesNID -> "file-hashes"
    | otherwise -> "import-urls"
  [d]
    | length d == 4 -> "the year " <> d
    | length d == 7 -> "the month " <> d
    | otherwise -> "the day " <> d
  days -> "the dates " <> intercalate " and " days

datesOf :: [InUse] -> [Text]
datesOf = ordNub . mapMaybe (.date)

-- | The labels that the new nodes for what is left out should have
labelsWanted :: Set InUse -> [(NID, Text)]
labelsWanted found =
  [ (n, fromMaybe ("from " <> nameOf n days) (headMay days))
  | (n, uses) <- mapToList (usesByNode found),
    let days = datesOf uses
  ]

-- | A label for each of these that differs from the ones in use and from the others
newLabels :: (Ord a) => Set Text -> [(a, Text)] -> Map a Text
newLabels used = \case
  [] -> mempty
  (n, wanted) : others ->
    let label = unusedLabel used wanted
     in insertMap n label (newLabels (insertSet label used) others)

-- | For each node, its uses and the commands that move or remove them. Given are
-- the shell command that moves its data file aside, the labels for the new nodes,
-- and what a user has set on data files, which their copies lack.
--
-- No line may lose anything if one before it failed or did nothing.
describeInUse :: (NID -> Text) -> Map NID Text -> Map NID [Text] -> Set InUse -> [Text]
describeInUse dataAside labels attributes found =
  [ intercalate "\n" $
      "edges that lead from one of these nodes to another, or to itself. To move such an edge, \
      \first move the end that it leads to, with these commands. The other end moves with its \
      \own node below:"
        : ["- " <> shownEdge e <> calledDate e.sink <> (if e.source == e.sink then "" else fromDate e.source) | e <- concat (toList between)]
          <> withHeading "to move the ends that they lead to:" (map geCommand (concat [[making (new n) Nothing, "mv " <> stepsOf n (map fromSource es) <> " " <> new n] | (n, es) <- mapToList between]))
  | not (null between)
  ]
    <> [ intercalate "\n" $
           (name <> ", " <> tshow n <> ":")
             : [ "- " <> quoteLabel label <> " to " <> intercalate ", " (map shownSink (toList sinks))
               | (label, sinks) <- mapToList out
               ]
               <> [ "- " <> quoteLabel e.transition <> " to " <> tshow e.sink <> ", which is no http or https URL, or has a user name"
                  | e <- noURLs
                  ]
               <> ["- " <> quoteLabel e.transition <> " from " <> tshow e.source | e <- into]
               <> ["- it has data" <> lacking (findWithDefault [] n attributes) | hasData]
               <> concat [wrongDate date edge | InUse _ date (AlsoAtNoDate edge) <- uses]
               <> asDate [(e, times) | SystemNodeAsDate e times <- map (.use) uses]
               <> if
                 | not (hasEdges || hasData) -> []
                 | isIndex && null out && not hasData ->
                     withHeading ("to remove " <> these <> ", since the new graph has no node here to lead to:") removing
                 | isIndex -> removal <> move
                 | otherwise -> move <> removal
       | (n, allUses) <- mapToList (usesByNode found),
         let uses = [u | u <- allUses, not (isBetween u.use)]
             days = datesOf uses
             isIndex = null days && n `elem` [importDatesNID, fileHashesNID]
             name = nameOf n days
             out = Map.fromListWith (<>) [(e.transition, singletonSet e.sink) | UsedByEdge e <- map (.use) uses, e.source == n] :: Map Text (Set NID)
             noURLs = [e | NotAnImportableURL e <- map (.use) uses]
             into = [e | UsedByEdge e <- map (.use) uses, e.source /= n]
             hasData = HasData `elem` map (.use) uses
             hasEdges = not (null out && null noURLs && null into)
             these = if length [() | u <- uses, not (isWrongDate u.use)] == 1 then "it" else "them"
             -- What a label out of a node means doesn't depend on where the edge
             -- leads. So the label tells an edge that is listed from the others
             -- out of the node, such as its times, but not from those into it.
             edges = stepsOf n (map quoteLabel (ordNub (keys out <> map (.transition) noURLs)) <> map fromSource into)
             removal = withHeading ("to remove " <> these <> (if hasData then ", with the data file moved aside:" else ":")) removing
             removing = [geCommand ("rm " <> edges) | hasEdges] <> ["in a shell: " <> dataAside n | hasData]
             move =
               withHeading ("to move " <> these <> " to a new node:") . map geCommand $
                 making (new n) (justIfTrue hasData n)
                   -- the edges into it lead to it then
                   : ["mv " <> edges <> " " <> new n <> (if null into then "" else "; rm " <> new n) | hasEdges],
         not (null uses)
       ]
  where
    between = Map.fromListWith (flip (<>)) [(u.node, [e]) | u@(InUse _ _ (FromLeftOut e)) <- toList found]
    shownSink n = tshow n <> calledDate n
    calledDate n = if n `member` between then " (" <> nameOf n (datesOf [u | u <- toList found, u.node == n]) <> ")" else ""
    -- the date of the node that the edge comes from
    fromDate n = case [d | u <- toList found, u.node == n, Just d <- [u.date]] of
      d : _ -> ", from the node of " <> d
      [] -> ""
    isBetween = \case FromLeftOut _ -> True; _ -> False
    new n = newNode (findWithDefault "" n labels)
    fromSource e = "~" <> quoteLabel e.transition <> "/" <> tshow e.source
    stepsOf n = \case
      [step] -> tshow n <> "/" <> step
      steps -> tshow n <> "/(" <> intercalate " | " steps <> ")"
    withHeading heading commands = heading : map ("  " <>) commands
    isWrongDate = \case AlsoAtNoDate _ -> True; _ -> False
    removingEdge e = "rm " <> tshow e.source <> "/" <> quoteLabel e.transition <> "/" <> tshow e.sink
    asDate = \case
      [] -> []
      es ->
        ["- it is a system node, which is a date only because of an edge that leads to it"]
          <> withHeading
            ( "to take the date from it, after which its other edges and data can stay"
                <> losing (ordNub (concatMap snd es))
                <> ":"
            )
            (map (geCommand . removingEdge . fst) es)
    losing = \case
      [] -> ""
      times -> ". These nodes then lose the time that the date gives them: " <> intercalate ", " [tshow n <> " (" <> time <> ")" | (n, time) <- times]
    wrongDate date edge =
      ("- it has times, and beside a date that exists it stands for " <> fromMaybe "" date <> ", which doesn't")
        : case edge of
          Just e ->
            withHeading
              "to take only that date from it, which leaves its times on the date that exists:"
              [geCommand (removingEdge e)]
          Nothing ->
            ["  (the same edges also give it a date that exists, so there is no command that takes away only the wrong one)"]

-- | What to say of these attributes of data that is moved to a new node
lacking :: [Text] -> Text
lacking = \case
  [] -> ""
  names -> " (the new node won't have what you set on its file: " <> intercalate ", " names <> ")"

-- | New labels without U+0000 for these edges. None is the label of another edge
-- between the same nodes, with which it would become one edge. Given are the
-- labels that an edge can't have, by its source and its sink.
labelsWithoutNul :: (NID -> NID -> Set Text) -> [Edge Text] -> [(Edge Text, Text)]
labelsWithoutNul used = go mempty
  where
    go _ [] = []
    go new (e : others) =
      let ends = (e.source, e.sink)
          taken = used e.source e.sink <> findWithDefault mempty ends new
          label = unusedLabel taken (filter (/= '\0') e.transition)
       in (e, label) : go (Map.insertWith (<>) ends (singletonSet label) new) others

-- | This label, or if it is one of those in use, the label with a number
unusedLabel :: Set Text -> Text -> Text
unusedLabel used label =
  fromMaybe label . find (`notMember` used) $
    label : [label <> " (" <> tshow i <> ")" | i <- [2 :: Int ..]]

-- | The path of a node to be made for what has to be moved
newNode :: Text -> Text
newNode label = tshow nilNID <> "/" <> quoteLabel label

-- | The commands that make a node at this path, with the data of the other if it
-- has any. They are one line, so that the data is only removed if both the node
-- and the copy were made: `at` a node that isn't there does nothing and is no
-- error.
making :: Text -> Maybe NID -> Text
making new = \case
  Nothing -> "mk " <> new
  Just n -> "mk " <> new <> "; at " <> new <> " sd " <> tshow n <> "; at " <> tshow n <> " sd ^deleted"

-- | The edges that gave a node a tag or a place in a list, which it doesn't have
-- in the new graph. Given are the types that the import gave files, since such a
-- node can also stand for a tag or be a list.
lostEdges :: Plan -> Map NID NID -> [Edge Text]
lostEdges plan typesGiven =
  [ e
  | (e, groups) <- plan.notMembers,
    any (\nodes -> maybe True (`notMember` nodes) (lookup e.sink typesGiven)) groups
  ]

-- | An edge with its label as the user wrote it, but for characters that can't
-- be seen
shownEdge :: Edge Text -> Text
shownEdge e = tshow e.source <> " -" <> quoteLabel e.transition <> "-> " <> tshow e.sink

-- | The fields in a node's file that @ge@ doesn't know, or that are there twice,
-- of which it reads only one, each with where it is
unknownFields :: NID -> ByteString -> [Text]
unknownFields n bytes = case fst <$> readJSON (bsToTokens bytes) of
  Just (Fields file) ->
    [tshow n <> " has the field " <> field | field <- besides ["id", "incoming", "outgoing"] file]
      <> [ shownEdge (edgeWith label other) <> " has the field " <> field <> " in the file of " <> tshow n
         | (side, edgeWith) <- [("incoming", \l s -> Edge s l n), ("outgoing", Edge n)],
           (side', Items connects) <- file,
           side' == side,
           Fields c <- connects,
           Just (Text' label) <- [List.lookup "t" c],
           Just (Text' other') <- [List.lookup "n" c],
           Just other <- [readMay ('@' : unpack other')],
           field <- besides ["t", "n"] c
         ]
  _ -> []
  where
    besides known object =
      let names = map fst object
       in [quoteLabel (Key.toText k) | k <- ordNub names, k `notElem` (known :: [Key.Key])]
            <> [quoteLabel (Key.toText k) <> " twice" | k : _ : _ <- List.group (sort names)]

-- | JSON with every field that an object has in the file. Aeson's own type keeps
-- only one of those with the same name.
data JSON
  = Fields [(Key.Key, JSON)]
  | Items [JSON]
  | Text' Text
  | OtherJSON

-- | A value, and what comes after it
readJSON :: Tokens k e -> Maybe (JSON, k)
readJSON = \case
  TkRecordOpen fields -> first Fields <$> readFields fields
  TkArrayOpen items -> first Items <$> readItems items
  TkText t rest -> Just (Text' t, rest)
  TkNumber _ rest -> Just (OtherJSON, rest)
  TkLit _ rest -> Just (OtherJSON, rest)
  TkErr _ -> Nothing

readFields :: TkRecord k e -> Maybe ([(Key.Key, JSON)], k)
readFields = \case
  TkPair key value -> do
    (v, others) <- readJSON value
    first ((key, v) :) <$> readFields others
  TkRecordEnd rest -> Just ([], rest)
  TkRecordErr _ -> Nothing

readItems :: TkArray k e -> Maybe ([JSON], k)
readItems = \case
  TkItem value -> do
    (v, others) <- readJSON value
    first (v :) <$> readItems others
  TkArrayEnd rest -> Just ([], rest)
  TkArrayErr _ -> Nothing

-- | Given every node of an undamaged graph, those that have data, and the
-- latest time that a node may have, if there is one, in milliseconds
planImport :: Map NID (Node Text ()) -> Set NID -> Maybe Int64 -> Either Obstacles Plan
planImport graph withData latest
  -- Without these edges, the nodes are ordinary ones, and so may be what is below
  -- them. What else stops the import then is what remains to be settled.
  | not (null systemNodesAsDates) =
      let without = map (\n -> n & #outgoing %~ filterSet (\c -> Edge n.nid c.transition c.node `notElem` map fst systemNodesAsDates)) graph
          found = either id (const (Obstacles mempty mempty mempty mempty)) (planImport without withData latest)
       in Left found {inUse = found.inUse <> setFromList [InUse e.sink (Just d) (SystemNodeAsDate e (timesBy e)) | (e, d) <- systemNodesAsDates]}
  | null inUse && null withNul && null namesInUse && null tooLate = Right plan
  | otherwise = Left Obstacles {inUse, withNul, namesInUse, tooLate}
  where
    allEdges = [Edge n.nid c.transition c.node | n <- toList graph, c <- toList n.outgoing]
    outOf n = maybe [] (\found -> [(c.transition, c.node) | c <- toList found.outgoing]) (lookup n graph)

    -- the tree of dates, each level with the edge that leads to it. An empty
    -- date, whose nodes were deleted, is a part of it too, also one that doesn't
    -- exist.
    years =
      [ (Edge importDatesNID l y, l, year)
      | (l, y) <- outOf importDatesNID,
        Just year <- [digits 4 l]
      ]
    months =
      [ (Edge y l m, date <> "-" <> l, (year, month))
      | (e, date, year) <- years,
        let y = e.sink,
        (l, m) <- outOf y,
        Just month <- [digits 2 l]
      ]
    days =
      [ (Edge m l d, date <> "-" <> l, fromGregorianValid (fromIntegral year) month day)
      | (e, date, (year, month)) <- months,
        let m = e.sink,
        (l, d) <- outOf m,
        Just day <- [digits 2 l]
      ]
    moments =
      [ (Edge d l n, millisecondsOf day time)
      | (e, _, Just day) <- days,
        let d = e.sink,
        (l, n) <- outOf d,
        Just time <- [timeOfDay l]
      ]
    ofDates = setFromList (map edgeOf years <> map edgeOf months <> map edgeOf days <> map fst moments)
    edgeOf (e, _, _) = e
    ofDatesThatExist = setFromList [e | (e, _, Just _) <- days] :: Set (Edge Text)
    dates :: Map NID Text
    dates =
      Map.fromListWith min [(e.sink, d) | (e, d) <- dateEdges]
    dateEdges =
      [(e, d) | (e, d, _) <- years]
        <> [(e, d) | (e, d, _) <- months]
        <> [(e, d) | (e, d, _) <- days]
    leftOut = setFromList [importDatesNID, fileHashesNID] <> Map.keysSet dates :: Set NID
    isLeftOut e = any (`member` leftOut) [e.source, e.sink]
    -- of these, the ones that the new graph doesn't have: it has the system
    -- nodes, also one that is used as a date
    gone = leftOut `difference` (systemNodeNIDs `difference` setFromList [importDatesNID, fileHashesNID])

    -- the nodes that have a time on a day to which this edge of the tree leads
    timesBy e =
      [ (n, date <> " " <> l)
      | (day, date, Just _) <- days,
        e == day || or [e == month || e `elem` yearsOf month m | (month, m, _) <- months, month.sink == day.source, m == take 7 date],
        (l, n) <- outOf day.sink,
        isJust (timeOfDay l)
      ]
    yearsOf month m = [year | (year, y, _) <- years, year.sink == month.source, y == take 4 m]
    -- the edges that make a system node with uses a date
    systemNodesAsDates =
      [ (e, d)
      | (e, d) <- dateEdges,
        e.sink `member` systemNodeNIDs,
        any ((== e.sink) . (.node)) inUse
      ]
    inUse :: Set InUse
    inUse =
      setFromList [InUse n (lookup n dates) HasData | n <- toList (leftOut `Set.intersection` withData)]
        <> setFromList
          [ InUse n (lookup n dates) (UsedByEdge e)
          | e <- allEdges,
            isLeftOut e,
            e `notMember` (ofDates :: Set (Edge Text)),
            not (e.source == fileHashesNID && isHash e.transition),
            -- (unless these are used as dates themselves)
            e.source `member` leftOut || e.source `notElem` [systemNodeNID, sequenceIDsNID],
            let n = if e.source `member` leftOut then e.source else e.sink
          ]
        <> setFromList
          [ InUse e.sink (lookup e.sink dates) (FromLeftOut e)
          | e <- allEdges,
            e.source `member` leftOut,
            e.sink `member` leftOut,
            e.sink `notElem` [importDatesNID, fileHashesNID],
            e `notMember` ofDates,
            not (e.source == fileHashesNID && isHash e.transition)
          ]
        <> setFromList
          [ InUse e.sink (Just date) (AlsoAtNoDate (justIfTrue (e `notMember` ofDatesThatExist) e))
          | (e, date, Nothing) <- days,
            any (\(l, n) -> Edge e.sink l n `member` ofDates) (outOf e.sink)
          ]
        <> setFromList
          [ InUse importUrlsNID Nothing (NotAnImportableURL e)
          | (e, Nothing) <- urlEdges
          ]
    withNul = setFromList (filter (T.any (== '\0') . (.transition)) kept)
    namesInUse =
      setFromList
        [ e
        | e <- allEdges,
          e.source == systemNodeNID,
          s <- systemNodes,
          s.parent == Just "system-nodes",
          s.name == e.transition,
          s.nid /= e.sink
        ]
    tooLate = maybe mempty (`laterThan` times) latest
    times =
      Map.fromListWith (<>) [(e.sink, singletonSet t) | (e, t) <- moments, e.sink `notMember` gone] ::
        Map NID (Set Int64)

    kept = filter (not . isLeftOut) allEdges
    (fromUrls, others) = partition ((== importUrlsNID) . (.source)) kept
    urlEdges = [(e, partsOf e.transition) | e <- fromUrls]
    partsOf t = do
      url <- httpUrl t
      guard (not (hasUserName url))
      pure (httpUrlParts url)
    carriedOver = setFromList [e $> planned e | e <- others] :: Set (Edge PlannedLabel)
    membersAdded =
      setFromList
        [ e $> SystemLabel memberLabelNID
        | e@(Edge source (PlainText _) _) <- toList carriedOver,
          source `member` membersByAnyLabel
        ]
        `difference` carriedOver
    edges = carriedOver <> membersAdded
    urls = setFromList [(toNFC domain, toNFC rest, e.sink) | (e, Just (domain, rest)) <- urlEdges]

    plan =
      Plan
        { nodes = Map.keysSet graph `difference` gone,
          times,
          edges,
          membersAdded = length membersAdded,
          notMembers =
            [ (e, without)
            | e <- allEdges,
              e.sink `notMember` gone,
              let hasMember m = Edge m (SystemLabel memberLabelNID) e.sink `member` edges
                  without = filter (not . any hasMember) (findWithDefault [] e.source groupsOf),
              not (null without)
            ],
          urls,
          names = Map.fromListWith (<>) [(e.sink, singletonSet (toNFC e.transition)) | e <- kept],
          emptyDates = (Map.keysSet dates `Set.intersection` gone) `difference` (usedDays <> usedMonths <> usedYears),
          types,
          typed = setFromList [e.sink | e <- others, e.transition == "", e.source `member` allTypes types],
          namelessTags = setFromList [e.sink | e <- others, e.source == tagsNID, e.transition == "", planned e == SystemLabel memberLabelNID],
          timesLeftOut = Set.size (setFromList [(e.sink, t) | (e, t) <- moments, e.sink `member` gone]),
          linksInOne = length kept - length carriedOver - length urls,
          linksLeftOut =
            length [() | e <- allEdges, e.source `elem` [systemNodeNID, sequenceIDsNID], e.sink `member` leftOut]
        }
    usedDays = setFromList [e.source | (e, _) <- moments]
    usedMonths = leadingTo usedDays days
    usedYears = leadingTo usedMonths months
    leadingTo :: Set NID -> [(Edge Text, a, b)] -> Set NID
    leadingTo used below = setFromList [e.source | (e, _, _) <- below, e.sink `member` used]
    planned e
      | e.transition == "", any (e.source `member`) [tags, lists, allTypes types] = SystemLabel memberLabelNID
      | otherwise = named e
    named e = maybe (PlainText (toNFC e.transition)) SystemLabel (lookup e.transition systemLabels)
    systemLabels :: Map Text NID
    systemLabels =
      mapFromList
        [ ("favorites", systemNodeNamed "favorites"),
          ("worse", systemNodeNamed "worse"),
          ("description", descriptionLabelNID)
        ]
    tags = setFromList [e.sink | e <- kept, e.source == tagsNID] :: Set NID
    -- of favorites and of worse nodes
    lists = setFromList [e.sink | e <- kept, e.transition `elem` ["favorites", "worse"]] :: Set NID
    -- for each tag that ge shows, and each list of a node, the nodes that stand
    -- for it
    groups :: [Set NID]
    groups =
      toList . Map.fromListWith (<>) $
        [ (Left (toNFC e.transition), singletonSet e.sink)
        | e <- kept,
          e.source == tagsNID,
          e.sink `notMember` excludedLargeSystemNodeNIDs
        ]
          <> [(Right (e.source, e.transition), singletonSet e.sink) | e <- kept, e.transition `elem` ["favorites", "worse"]]
    groupsOf = Map.fromListWith (<>) [(m, [ms]) | ms <- groups, m <- toList ms]
    -- not tags itself, whose edges have the names of the tags
    membersByAnyLabel = Set.delete tagsNID (Map.keysSet groupsOf)
    types = treeOf [Edge e.source (Named t) e.sink | e <- others, PlainText t <- [named e]]

-- | The nodes with times later than this one, with those
laterThan :: Int64 -> Map NID (Set Int64) -> Map NID (Set Int64)
laterThan latest = Map.filter (not . null) . map (filterSet (> latest))

-- | The label of an edge of the index of file hashes: a SHA-512 hash
isHash :: Text -> Bool
isHash l = length l == 128 && T.all isHexDigit l

-- | A number with exactly this many digits
digits :: Int -> Text -> Maybe Int
digits count t = guard (length t == count && T.all isAsciiDigit t) *> readMay t
  where
    isAsciiDigit c = c <= '9' && isDigit c

-- | Whole milliseconds, rounded down, of a time with 12 digits after the point
timeOfDay :: Text -> Maybe Int64
timeOfDay t = case T.splitOn ":" t of
  [h, m, s] | [whole, fraction] <- T.splitOn "." s -> do
    hours <- digits 2 h
    minutes <- digits 2 m
    seconds <- digits 2 whole
    picoseconds <- digits 12 fraction
    guard (hours < 24 && minutes < 60 && seconds < 60)
    pure . fromIntegral $
      ((hours * 60 + minutes) * 60 + seconds) * 1000 + picoseconds `div` 1000000000
  _ -> Nothing

millisecondsOf :: Day -> Int64 -> Int64
millisecondsOf day time =
  (fromIntegral (toModifiedJulianDay day) - 40587) * 86400000 + time

spec_planImport :: Spec
spec_planImport = do
  it "takes times from the tree of dates, which it leaves out" do
    p <- planned (dated <> [Edge importDatesNID "1969" (n 5), Edge (n 5) "12" (n 6), Edge (n 6) "31" (n 7), Edge (n 7) "23:59:59.999999999999" (n 9)])
    p.times `shouldBe` mapFromList [(n 9, setFromList [-1, 1740873600123])]
    p.nodes `shouldBe` setFromList [n 9]
    p.emptyDates `shouldBe` mempty
    p.edges `shouldBe` mempty
  it "leaves out empty dates, and names of what it leaves out" do
    p <-
      planned
        [ Edge importDatesNID "2025" (n 1),
          Edge (n 1) "03" (n 2),
          Edge systemNodeNID "import-dates" importDatesNID,
          Edge sequenceIDsNID "7" (n 2),
          Edge fileHashesNID (replicate 128 'a') (n 9)
        ]
    p.nodes `shouldBe` setFromList [systemNodeNID, sequenceIDsNID, n 9]
    p.emptyDates `shouldBe` setFromList [n 1, n 2]
    p.edges `shouldBe` mempty
  it "lists every other use of what it leaves out" do
    let wrong =
          [ Edge (n 3) "note" (n 9),
            Edge (n 9) "day" (n 3),
            Edge (n 2) "30x" (n 8),
            Edge (n 3) "24:00:00.000000000000" (n 8),
            Edge (n 3) "12:00:00.123" (n 8),
            Edge importDatesNID "25" (n 8),
            Edge fileHashesNID "x" (n 8)
          ]
    case planImport (graphOf (dated <> wrong)) (setFromList [n 2, n 9]) Nothing of
      Right p -> expectationFailure (show p)
      Left obstacles -> do
        let uses = toList obstacles.inUse
        setFromList [e | InUse _ _ (UsedByEdge e) <- uses] `shouldBe` asSet (setFromList wrong)
        [(u.node, u.date) | u <- uses, u.use == HasData] `shouldBe` [(n 2, Just "2025-03")]
        ordNub [u.date | u <- uses, u.node == n 3] `shouldBe` [Just "2025-03-02"]
  it "says for each node how to move or remove its uses" do
    let used date = InUse (n 3) (Just date)
        described uses =
          let found = setFromList uses
           in describeInUse (\m -> "mv " <> tshow m) (newLabels (setFromList ["2025", "2025 (2)"]) (labelsWanted found)) (mapFromList [(n 3, ["Finder tags"])]) found
    described
      [ used "2025-03-02" (UsedByEdge (Edge (n 3) "a \"b\"" (n 7))),
        used "2025-03-02" (UsedByEdge (Edge (n 3) "caf\233" (n 8))),
        used "2025-03-02" (UsedByEdge (Edge (n 7) "caf\233" (n 3))),
        used "2025-03-02" HasData
      ]
      `shouldBe` [ intercalate
                     "\n"
                     [ "the day 2025-03-02, @000000000003:",
                       "- \"a \\\"b\\\"\" to @000000000007",
                       "- \"caf\233\" to @000000000008",
                       "- \"caf\233\" from @000000000007",
                       "- it has data (the new node won't have what you set on its file: Finder tags)",
                       "to move them to a new node:",
                       "  `mk @000000000000/\"2025-03-02\"; at @000000000000/\"2025-03-02\" sd @000000000003; at @000000000003 sd ^deleted`",
                       "  `mv @000000000003/(\"a \\\"b\\\"\" | \"caf\233\" | ~\"caf\233\"/@000000000007) @000000000000/\"2025-03-02\"; rm @000000000000/\"2025-03-02\"`",
                       "to remove them, with the data file moved aside:",
                       "  `rm @000000000003/(\"a \\\"b\\\"\" | \"caf\233\" | ~\"caf\233\"/@000000000007)`",
                       "  in a shell: mv @000000000003"
                     ]
                 ]
    described [InUse fileHashesNID Nothing (UsedByEdge (Edge (n 7) "x" fileHashesNID)), used "2025" HasData]
      `shouldBe` [ intercalate
                     "\n"
                     [ "the year 2025, @000000000003:",
                       "- it has data (the new node won't have what you set on its file: Finder tags)",
                       "to move it to a new node:",
                       "  `mk @000000000000/\"2025 (3)\"; at @000000000000/\"2025 (3)\" sd @000000000003; at @000000000003 sd ^deleted`",
                       "to remove it, with the data file moved aside:",
                       "  in a shell: mv @000000000003"
                     ],
                   intercalate
                     "\n"
                     [ "file-hashes, @AhQufiPzgyRf:",
                       "- \"x\" from @000000000007",
                       "to remove it, since the new graph has no node here to lead to:",
                       "  `rm @AhQufiPzgyRf/~\"x\"/@000000000007`"
                     ]
                 ]
    -- the members of a list, and an index that leads somewhere
    described
      [ used "2025-03-02" (UsedByEdge (Edge (n 3) "" (n 7))),
        used "2025-03-02" (UsedByEdge (Edge (n 3) "" (n 8))),
        InUse fileHashesNID Nothing (UsedByEdge (Edge fileHashesNID "x" (n 7)))
      ]
      `shouldBe` [ intercalate
                     "\n"
                     [ "the day 2025-03-02, @000000000003:",
                       "- \"\" to @000000000007, @000000000008",
                       "to move them to a new node:",
                       "  `mk @000000000000/\"2025-03-02\"`",
                       "  `mv @000000000003/\"\" @000000000000/\"2025-03-02\"`",
                       "to remove them:",
                       "  `rm @000000000003/\"\"`"
                     ],
                   intercalate
                     "\n"
                     [ "file-hashes, @AhQufiPzgyRf:",
                       "- \"x\" to @000000000007",
                       "to remove it:",
                       "  `rm @AhQufiPzgyRf/\"x\"`",
                       "to move it to a new node:",
                       "  `mk @000000000000/\"from file-hashes\"`",
                       "  `mv @AhQufiPzgyRf/\"x\" @000000000000/\"from file-hashes\"`"
                     ]
                 ]
  it "moves both ends of an edge between two nodes that are left out" do
    let e = Edge importDatesNID "03" (n 1)
        self = Edge (n 1) "self" (n 1)
        found =
          setFromList
            [ InUse importDatesNID Nothing (UsedByEdge e),
              InUse (n 1) (Just "2024") (FromLeftOut e),
              InUse (n 1) (Just "2024") (UsedByEdge self),
              InUse (n 1) (Just "2024") (FromLeftOut self)
            ]
        described = describeInUse (const "") (newLabels mempty (labelsWanted found)) mempty found
        moving = [line | block <- described, line <- lines block, any (`isPrefixOf` line) ["  `mk", "  `mv"]]
    first (.inUse) (planImport (graphOf [Edge importDatesNID "2024" (n 1), e, self]) mempty Nothing) `shouldBe` Left found
    moving
      `shouldBe` [ "  `mk @000000000000/\"2024\"`",
                   "  `mv @000000000001/(~\"self\"/@000000000001 | ~\"03\"/@S00KkOYoVpFu) @000000000000/\"2024\"`",
                   "  `mk @000000000000/\"2024\"`",
                   "  `mv @000000000001/\"self\" @000000000000/\"2024\"`",
                   "  `mk @000000000000/\"from import-dates\"`",
                   "  `mv @S00KkOYoVpFu/\"03\" @000000000000/\"from import-dates\"`"
                 ]
    described `shouldSatisfy` any (isInfixOf "- @S00KkOYoVpFu -\"03\"-> @000000000001 (the year 2024)")
  it "gives the new nodes of one message different labels" $
    newLabels (setFromList ["2025", "x"]) [(n 1, "2025"), (n 2, "2025"), (n 3, "x"), (n 4, "2025 (2)")]
      `shouldBe` mapFromList [(n 1, "2025 (2)"), (n 2, "2025 (3)"), (n 3, "x (2)"), (n 4, "2025 (2) (2)")]
  it "takes a date that doesn't exist from a day without its times" do
    let at' = describeInUse (const "") mempty mempty . singletonSet . InUse (n 3) (Just "2023-02-30") . AlsoAtNoDate
    at' (Just (Edge (n 2) "30" (n 3)))
      `shouldBe` [ intercalate
                     "\n"
                     [ "the day 2023-02-30, @000000000003:",
                       "- it has times, and beside a date that exists it stands for 2023-02-30, which doesn't",
                       "to take only that date from it, which leaves its times on the date that exists:",
                       "  `rm @000000000002/\"30\"/@000000000003`"
                     ]
                 ]
    at' Nothing `shouldSatisfy` all (not . isInfixOf "rm ")
  it "leaves out a date that doesn't exist only if it leads to no node" do
    let impossible =
          [ Edge importDatesNID "2023" (n 1),
            Edge (n 1) "02" (n 2),
            Edge (n 2) "30" (n 3),
            Edge (n 1) "13" (n 4)
          ]
        used = Edge (n 3) "00:00:00.123999999999" (n 9)
    p <- planned impossible
    p.emptyDates `shouldBe` setFromList [n 1, n 2, n 3, n 4]
    first (.inUse) (planImport (graphOf (used : impossible)) mempty Nothing)
      `shouldBe` Left (singletonSet (InUse (n 3) (Just "2023-02-30") (UsedByEdge used)))
    -- also if the same day has a date that exists
    let shared = [Edge (n 2) "28" (n 3), used]
    first (.inUse) (planImport (graphOf (shared <> impossible)) mempty Nothing)
      `shouldBe` Left (singletonSet (InUse (n 3) (Just "2023-02-30") (AlsoAtNoDate (Just (Edge (n 2) "30" (n 3))))))
    -- and if the wrong date shares its edges with one that exists
    let leap = [Edge (n 2) "29" (n 3), Edge importDatesNID "2024" (n 1), used]
    first (.inUse) (planImport (graphOf (leap <> take 2 impossible)) mempty Nothing)
      `shouldBe` Left (singletonSet (InUse (n 3) (Just "2023-02-29") (AlsoAtNoDate Nothing)))
  it "names the edge that makes a system node with other uses a date" do
    let note = Edge systemNodeNID "note" (n 9)
    first (.inUse) (planImport (graphOf [Edge importDatesNID "2025" systemNodeNID, note]) mempty Nothing)
      `shouldBe` Left (singletonSet (InUse systemNodeNID (Just "2025") (SystemNodeAsDate (Edge importDatesNID "2025" systemNodeNID) [])))
  it "names the times that go with the date of a system node" do
    let dating = Edge (n 2) "02" nilNID
        time = "12:34:56.123456789012"
        tree = [Edge importDatesNID "2021" (n 1), Edge (n 1) "04" (n 2), dating, Edge nilNID time (n 5), Edge nilNID "a" (n 5)]
        found = singletonSet (InUse nilNID (Just "2021-04-02") (SystemNodeAsDate dating [(n 5, "2021-04-02 " <> time)]))
    first (.inUse) (planImport (graphOf tree) mempty Nothing) `shouldBe` Left found
    describeInUse (const "") mempty mempty found
      `shouldSatisfy` any (isInfixOf ("lose the time that the date gives them: @000000000005 (2021-04-02 " <> time <> "):\n  `rm @000000000002/\"02\"/@000000000000"))
  it "names what else is wrong with a system node that an edge makes a date" do
    let dating = Edge importDatesNID "2025" importUrlsNID
        wrong = Edge importUrlsNID "ftp://a.com" (n 1)
        below = Edge importUrlsNID "03" (n 2)
    first (.inUse) (planImport (graphOf [dating, wrong, below, Edge (n 2) "a" (n 3)]) mempty Nothing)
      `shouldBe` Left
        ( setFromList
            [ InUse importUrlsNID (Just "2025") (SystemNodeAsDate dating []),
              InUse importUrlsNID Nothing (NotAnImportableURL wrong),
              InUse importUrlsNID Nothing (NotAnImportableURL below)
            ]
        )
  it "splits URLs, and refuses labels that aren't URLs" do
    let url t = Edge importUrlsNID t (n 1)
    p <- planned [url "http://A.com:80/B?c", url "https://a.com:80/B?c", url "https://a.com"]
    p.urls `shouldBe` setFromList [("a.com:80", "B?c", n 1), ("a.com", "", n 1)]
    p.edges `shouldBe` mempty
    p.linksInOne `shouldBe` 1
    strange <- planned [url "HTTPS://b\252cher.de/caf\233 [x]{y}|%zz#a#b"]
    strange.urls `shouldBe` setFromList [("b\252cher.de", "caf\233 [x]{y}|%zz#a#b", n 1)]
    let wrong = [url "ftp://a.com/x", url "", url "https://me@a.com/x", url "https:///x"]
    first (map (.use) . toList . (.inUse)) (planImport (graphOf wrong) mempty Nothing)
      `shouldBe` Left (map NotAnImportableURL (sort wrong))
  it "makes no two edges one when it takes U+0000 out of labels" do
    let e label sink = Edge (n 1) label (n sink)
        used _ sink = if sink == n 2 then setFromList ["a", "b"] else mempty
    map snd (labelsWithoutNul used [e "a\0" 2, e "\0a" 2, e "\0" 2, e "a\0" 3])
      `shouldBe` ["a (2)", "a (3)", "", "a"]
  it "names every edge whose label has U+0000" do
    let wrong = [Edge (n 1) "a\0" (n 2), Edge (n 2) "\0" (n 3)]
    first (.withNul) (planImport (graphOf (Edge (n 1) "a" (n 3) : wrong)) mempty Nothing)
      `shouldBe` Left (setFromList wrong)
    shownEdge (Edge (n 1) "caf\233\0" (n 2))
      `shouldBe` "@000000000001 -\"caf\233\\0\"-> @000000000002"
  it "keeps types and extensions given by hand, and counts what differs" do
    p <-
      planned
        [ Edge mimeTypesNID "text" (n 1),
          Edge (n 1) "markdown" (n 2),
          Edge (n 2) "" (n 9),
          Edge (n 1) "" (n 8),
          Edge fileExtensionsNID "md" (n 3),
          Edge (n 3) "" (n 9),
          Edge (n 3) "" (n 7),
          Edge tagsNID "book" (n 4),
          Edge (n 4) "first" (n 9),
          Edge (n 4) "" (n 8),
          Edge importDatesNID "2025" (n 5),
          Edge systemNodeNID "best year" (n 5),
          Edge sequenceIDsNID "7" (n 5),
          Edge systemNodeNID "import-dates" importDatesNID
        ]
    p.typed `shouldBe` setFromList [n 7, n 9]
    setFromList [(e.source, e.sink) | e <- toList p.edges, e.transition == SystemLabel memberLabelNID]
      `shouldBe` asSet (setFromList [(n 2, n 9), (n 3, n 9), (n 3, n 7), (n 4, n 8), (n 4, n 9)])
    p.linksLeftOut `shouldBe` 3
  it "adds one member edge where a tag or a list has only edges with labels of their own" do
    let given =
          [ Edge tagsNID "book" (n 1),
            Edge tagsNID "book" (n 2),
            Edge (n 1) "first" (n 5),
            Edge (n 1) "e\x301" (n 5),
            Edge (n 1) "\xe9" (n 5),
            Edge (n 1) "second" (n 6),
            Edge (n 1) "" (n 6),
            -- another node of the tag has it as a member
            Edge (n 1) "third" (n 7),
            Edge (n 2) "" (n 7),
            Edge (n 4) "favorites" (n 3),
            Edge (n 3) "best" (n 8),
            Edge (n 4) "worse" (n 9),
            Edge (n 9) "worst" (n 8),
            -- neither a tag nor a list
            Edge (n 4) "x" (n 8)
          ]
    p <- planned given
    membersOf p `shouldBe` [(n 1, n 5), (n 1, n 6), (n 1, n 7), (n 2, n 7), (n 3, n 8), (n 9, n 8)]
    p.membersAdded `shouldBe` 4
    -- the named edges stay, and only the two that are the same after NFC are one
    [(e.source, t, e.sink) | e@(Edge _ (PlainText t) _) <- toList p.edges, e.source == n 1]
      `shouldBe` [(n 1, "first", n 5), (n 1, "second", n 6), (n 1, "third", n 7), (n 1, "\xe9", n 5)]
    p.linksInOne `shouldBe` 1
  it "adds no member edge for an edge that gets a system label" do
    p <-
      planned
        ( Edge tagsNID "book" (n 1)
            : [Edge (n 1) l (n i) | (l, i) <- [("description", 5), ("favorites", 6), ("worse", 7), ("description", 8), ("x", 8)]]
        )
    membersOf p `shouldBe` [(n 1, n 8)]
    lostEdges p mempty
      `shouldBe` [Edge (n 1) l (n i) | (l, i) <- [("description", 5), ("favorites", 6), ("worse", 7)]]
    -- the node of the type is the tag
    lostEdges p (singletonMap (n 5) (n 1))
      `shouldBe` [Edge (n 1) l (n i) | (l, i) <- [("favorites", 6), ("worse", 7)]]
  it "names no edge if another gives the same tag or place in a list" do
    let note i m = Edge (n i) "description" (n m)
        given =
          [ Edge tagsNID "red" (n 1),
            Edge tagsNID "red" (n 2),
            note 1 5,
            Edge (n 2) "" (n 5),
            Edge (n 3) "favorites" (n 7),
            Edge (n 3) "favorites" (n 8),
            note 7 5,
            Edge (n 8) "x" (n 5)
          ]
    p <- planned given
    lostEdges p mempty `shouldBe` []
    -- another tag, and another list of the same node
    another <- planned (Edge tagsNID "blue" (n 1) : Edge (n 3) "worse" (n 7) : given)
    lostEdges another mempty `shouldBe` [note 1 5, note 7 5]
  it "adds no member edge out of import-urls, and names those that gave a place in a list" do
    let tag = [Edge tagsNID "url" importUrlsNID, Edge importUrlsNID "https://a.com/x" (n 2)]
    -- ge doesn't count import-urls as a tag
    p <- planned tag
    (p.membersAdded, lostEdges p mempty) `shouldBe` (0, [])
    p' <- planned (Edge (n 1) "favorites" importUrlsNID : tag)
    (p'.membersAdded, lostEdges p' mempty) `shouldBe` (0, [Edge importUrlsNID "https://a.com/x" (n 2)])
  it "adds no member edge out of tags, also if that is a tag or a list" do
    p <-
      planned
        [ Edge tagsNID "tag" tagsNID,
          Edge (n 1) "favorites" tagsNID,
          Edge tagsNID "book" (n 2),
          Edge (n 2) "first" (n 3)
        ]
    membersOf p `shouldBe` [(n 2, n 3)]
    lostEdges p mempty `shouldBe` [Edge tagsNID "book" (n 2), Edge tagsNID "tag" tagsNID]
  it "doesn't count sequence-ids as a tag, as ge doesn't, but as a list" do
    let tag = [Edge tagsNID "red" sequenceIDsNID, Edge sequenceIDsNID "" (n 2), Edge sequenceIDsNID "7" (n 3)]
    p <- planned tag
    membersOf p `shouldBe` [(sequenceIDsNID, n 2)]
    lostEdges p mempty `shouldBe` []
    p' <- planned (Edge (n 1) "favorites" sequenceIDsNID : tag)
    membersOf p' `shouldBe` [(sequenceIDsNID, n 2), (sequenceIDsNID, n 3)]
  it "finds times later than the latest that a node may have" do
    let late l = first (.tooLate) (planImport (graphOf dated) mempty l) $> ()
    late (Just 1740873600122) `shouldBe` Left (mapFromList [(n 9, singletonSet 1740873600123)])
    late (Just 1740873600123) `shouldBe` Right ()
    late Nothing `shouldBe` Right ()
  it "finds fields that ge doesn't know" do
    let withNote = "{\"t\":\"x\",\"n\":\"000000000002\",\"note\":\"why\"}"
    unknownFields (n 1) ("{\"id\":\"000000000001\",\"incoming\":[],\"outgoing\":[" <> withNote <> "],\"title\":1}")
      `shouldBe` [ "@000000000001 has the field \"title\"",
                   "@000000000001 -\"x\"-> @000000000002 has the field \"note\" in the file of @000000000001"
                 ]
    unknownFields (n 1) "{\"id\":\"000000000001\",\"incoming\":[],\"outgoing\":[]}" `shouldBe` []
  it "finds fields that are there twice, of which ge reads one" do
    unknownFields
      (n 1)
      "{\"id\":\"000000000001\",\"incoming\":[],\"outgoing\":[{\"t\":\"x\",\"n\":\"000000000002\",\"\\u006e\":\"000000000002\"}],\"incoming\":[]}"
      `shouldBe` [ "@000000000001 has the field \"incoming\" twice",
                   "@000000000001 -\"x\"-> @000000000002 has the field \"n\" twice in the file of @000000000001"
                 ]
  it "finds tags whose empty name becomes the member label" do
    let nameless = Edge tagsNID "" (n 1)
        listed = Edge (n 4) "favorites" tagsNID
    alone <- planned [nameless]
    alone.namelessTags `shouldBe` mempty
    alone.edges `shouldBe` singletonSet (Edge tagsNID (PlainText "") (n 1))
    p <- planned [nameless, listed]
    p.namelessTags `shouldBe` singletonSet (n 1)
  it "keeps the times of a system node that is used as a date" do
    p <-
      planned
        [ Edge importDatesNID "2025" tagsNID,
          Edge importDatesNID "2024" (n 1),
          Edge (n 1) "01" (n 2),
          Edge (n 2) "02" (n 3),
          Edge (n 3) "12:00:00.000000000000" tagsNID
        ]
    p.times `shouldBe` mapFromList [(tagsNID, singletonSet 1704196800000)]
    p.nodes `shouldBe` singletonSet tagsNID
    p.emptyDates `shouldBe` mempty
  it "counts the times of nodes that are left out" do
    let second = Edge (n 3) "13:00:00.000000000000"
    p <-
      planned
        [ Edge importDatesNID "2024" (n 1),
          Edge (n 1) "01" (n 2),
          Edge (n 2) "02" (n 3),
          Edge (n 3) "12:00:00.000000000000" (n 2),
          second (n 3),
          second importDatesNID,
          second (n 4)
        ]
    p.timesLeftOut `shouldBe` 3
    p.times `shouldBe` mapFromList [(n 4, singletonSet 1704200400000)]
  it "takes no imported URLs for types" do
    p <-
      planned
        [ Edge mimeTypesNID "text" importUrlsNID,
          Edge importUrlsNID "https://a.com/x" (n 1),
          Edge (n 1) "" (n 2)
        ]
    p.typed `shouldBe` mempty
    p.edges `shouldSatisfy` member (Edge (n 1) (PlainText "") (n 2))
  it "gives edges the labels that they have in a SQLite graph" do
    p <-
      planned
        [ Edge tagsNID "red" (n 1),
          Edge (n 1) "" (n 2),
          Edge (n 1) "e\x301" (n 2),
          Edge (n 1) "\xe9" (n 2),
          Edge (n 2) "favorites" (n 3),
          Edge (n 3) "" (n 4),
          Edge (n 4) "" (n 5),
          Edge (n 4) "merged-into" (n 5),
          Edge (n 4) "description" (n 6)
        ]
    p.edges
      `shouldBe` setFromList
        [ Edge tagsNID (PlainText "red") (n 1),
          Edge (n 1) (SystemLabel memberLabelNID) (n 2),
          Edge (n 1) (PlainText "\xe9") (n 2),
          Edge (n 2) (SystemLabel (systemNodeNamed "favorites")) (n 3),
          Edge (n 3) (SystemLabel memberLabelNID) (n 4),
          Edge (n 4) (PlainText "") (n 5),
          Edge (n 4) (PlainText "merged-into") (n 5),
          Edge (n 4) (SystemLabel descriptionLabelNID) (n 6)
        ]
  where
    n = smallNID
    graphOf :: [Edge Text] -> Map NID (Node Text ())
    graphOf es =
      mapFromList
        [ ( m,
            Node
              { nid = m,
                augmentation = (),
                incoming = setFromList [Connect e.transition e.source | e <- es, e.sink == m],
                outgoing = setFromList [Connect e.transition e.sink | e <- es, e.source == m]
              }
          )
        | m <- concat [[e.source, e.sink] | e <- es]
        ]
    membersOf p = sort [(e.source, e.sink) | e <- toList p.edges, e.transition == SystemLabel memberLabelNID]
    planned es = either (fail . show) pure (planImport (graphOf es) mempty Nothing)
    dated =
      [ Edge importDatesNID "2025" (n 1),
        Edge (n 1) "03" (n 2),
        Edge (n 2) "02" (n 3),
        Edge (n 3) "00:00:00.123999999999" (n 9)
      ]

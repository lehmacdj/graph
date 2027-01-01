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
    lostEdges,
    systemLabels,
    laterThan,
    shownEdge,
    shownEdgeBy,
    unknownFields,
    spec_planImport,
  )
where

import DAL.Log.Labels (toNFC)
import Data.Aeson.Decoding.ByteString (bsToTokens)
import Data.Aeson.Decoding.Tokens (TkArray (..), TkRecord (..), Tokens (..))
import Data.Aeson.Key qualified as Key
import Data.Char (isAscii, isDigit, isHexDigit)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Time.Calendar (fromGregorianValid)
import Graph.Paths (excludedLargeSystemNodeNIDs)
import Graph.SystemNodes
import Graph.SystemNodes.Init (systemEdges)
import Graph.SystemNodes.Shared (SystemNode (..), descriptionLabelNID, systemNodeNamed, systemNodes)
import Graph.TypeTree
import Models.Connect
import Models.Edge
import Models.NID
import Models.Path.Parse (quoteLabel)
import MyPrelude hiding (second)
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
    -- | the nodes for whose data @file-hashes@ has a hash. It may be that of older
    -- data, or of data that was removed.
    hashed :: Set NID,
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
  { -- | by the node that is left out, or @import-urls@
    inUse :: Map NID InUse,
    -- | all that is left out, with the date that each stands for
    leftOut :: Map NID (Maybe Text),
    -- | the days that have times and also stand for a date that doesn't exist
    noSuchDates :: Set (NID, Text),
    -- | the edges of the tree of dates that give a node a time that is left
    -- out itself
    timesOfLeftOut :: [Edge Text],
    -- | the edges that make a system node with uses a date, with that date, and
    -- the nodes that have a time by it, and that time
    datedSystemNodes :: [(Edge Text, Text, [(NID, Text)])],
    -- | the edges whose label has the character U+0000
    withNul :: Set (Edge Text),
    -- | the edges from `system-nodes` with the name of a system node that a
    -- SQLite graph has directly under it, which lead to another node
    namesInUse :: Set (Edge Text)
  }
  deriving stock (Eq, Show, Generic)

-- | How something that a SQLite graph has no place for is used
data InUse = InUse
  { hasData :: Bool,
    -- | For @import-urls@, those whose label is no URL to import. An edge from
    -- one node that is left out to another is listed at its source.
    edges :: Set (Edge Text)
  }
  deriving stock (Eq, Ord, Show, Generic)

instance Semigroup InUse where
  a <> b = InUse (a.hasData || b.hasData) (a.edges <> b.edges)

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
shownEdge = shownEdgeBy tshow

-- | Given what to call its nodes
shownEdgeBy :: (NID -> Text) -> Edge Text -> Text
shownEdgeBy called e = called e.source <> " -" <> quoteLabel e.transition <> "-> " <> called e.sink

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

-- | What stops the import of an undamaged graph, and what it writes once nothing
-- does. Given are the edges out of every node, and the nodes that have data.
planImport :: Map NID (Set (Connect Text)) -> Set NID -> (Obstacles, Plan)
planImport graph withData
  -- Without these edges, the nodes are ordinary ones, and so may be what is below
  -- them. What else stops the import then is what remains to be settled.
  | not (null datedSystemNodes) =
      let dating = setFromList [e | (e, _, _) <- datedSystemNodes] :: Set (Edge Text)
          isOther n c = Edge n c.transition c.node `notMember` dating
       in first (\others' -> others' {datedSystemNodes}) $
            planImport (Map.mapWithKey (filterSet . isOther) graph) withData
  | otherwise = (Obstacles {inUse, leftOut = Map.fromSet (`lookup` dates) leftOut, noSuchDates, timesOfLeftOut = [e | (e, _) <- moments, e.sink `member` gone], datedSystemNodes, withNul, namesInUse}, plan)
  where
    allEdges = [Edge n c.transition c.node | (n, cs) <- mapToList graph, c <- toList cs]
    outOf n = [(c.transition, c.node) | c <- toList (findWithDefault mempty n graph)]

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
    datedSystemNodes =
      [ (e, d, timesBy e)
      | (e, d) <- dateEdges,
        e.sink `member` systemNodeNIDs,
        e.sink `member` inUse || e.sink `member` ledToByLeftOut || any ((== e.sink) . fst) noSuchDates
      ]
    inUse =
      Map.fromListWith
        (<>)
        ( [(n, InUse True mempty) | n <- toList (leftOut `Set.intersection` withData)]
            <> [ (n, InUse False (singletonSet e))
               | e <- otherUses,
                 -- (unless these are used as dates themselves)
                 e.source `member` leftOut || not (isOwn e),
                 let n = if e.source `member` leftOut then e.source else e.sink
               ]
            <> [(importUrlsNID, InUse False (singletonSet e)) | (e, Nothing) <- urlEdges]
        )
    -- the edges that ge made itself: the names of the system nodes, and the
    -- numbers that nodes had before they had ids. The user's own may come from
    -- the same nodes.
    isOwn e
      | e.source == systemNodeNID = e `elem` systemEdges
      | otherwise = e.source == sequenceIDsNID && not (null e.transition) && T.all (\c -> isAscii c && isDigit c) e.transition
    otherUses =
      [ e
      | e <- allEdges,
        isLeftOut e,
        e `notMember` (ofDates :: Set (Edge Text)),
        not (e.source == fileHashesNID && isHash e.transition)
      ]
    ledToByLeftOut =
      setFromList [e.sink | e <- otherUses, e.source `member` leftOut, e.sink `notElem` [importDatesNID, fileHashesNID]] :: Set NID
    noSuchDates =
      setFromList
        [ (e.sink, date)
        | (e, date, Nothing) <- days,
          any (\(l, n) -> Edge e.sink l n `member` ofDates) (outOf e.sink)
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
          hashed = setFromList [e.sink | e <- allEdges, e.source == fileHashesNID, isHash e.transition] `difference` gone,
          namelessTags = setFromList [e.sink | e <- others, e.source == tagsNID, e.transition == "", planned e == SystemLabel memberLabelNID],
          timesLeftOut = Set.size (setFromList [(e.sink, t) | (e, t) <- moments, e.sink `member` gone]),
          linksInOne = length kept - length carriedOver - length urls,
          linksLeftOut =
            length [() | e <- allEdges, isOwn e, e.sink `member` leftOut]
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

-- | The labels of node files that are system labels in the new graph
systemLabels :: Map Text NID
systemLabels =
  mapFromList
    [ ("favorites", systemNodeNamed "favorites"),
      ("worse", systemNodeNamed "worse"),
      ("description", descriptionLabelNID)
    ]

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
    let (obstacles, _) = planImport (graphOf (dated <> wrong)) (setFromList [n 2, n 9])
    foldMap (.edges) obstacles.inUse `shouldBe` setFromList wrong
    keys (Map.filter (.hasData) obstacles.inUse) `shouldBe` [n 2]
    lookup (n 2) obstacles.leftOut `shouldBe` Just (Just "2025-03")
    lookup (n 3) obstacles.leftOut `shouldBe` Just (Just "2025-03-02")
  it "lists the user's edges out of system nodes, but not those of ge" do
    let own = [Edge systemNodeNID "file-hashes" fileHashesNID, Edge systemNodeNID "import-dates" importDatesNID, Edge sequenceIDsNID "12" (n 3)]
        users = [Edge systemNodeNID "my-day" (n 3), Edge systemNodeNID "file-hashes" (n 2), Edge sequenceIDsNID "x1" (n 2), Edge sequenceIDsNID "" (n 3)]
    foldMap (.edges) (usesIn (dated <> own <> users)) `shouldBe` setFromList users
    p <- planned (dated <> own)
    p.linksLeftOut `shouldBe` 3
  it "lists an edge between two nodes that are left out at its source" do
    let e = Edge importDatesNID "03" (n 1)
        self = Edge (n 1) "self" (n 1)
    usesIn [Edge importDatesNID "2024" (n 1), e, self]
      `shouldBe` mapFromList [(importDatesNID, usedBy [e]), (n 1, usedBy [self])]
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
    usesIn (used : impossible) `shouldBe` singletonMap (n 3) (usedBy [used])
    -- also if the same day has a date that exists
    let shared = [Edge (n 2) "28" (n 3), used]
        noSuchDatesIn es = (.noSuchDates) (fst (planImport (graphOf es) mempty))
    usesIn (shared <> impossible) `shouldBe` mempty
    noSuchDatesIn (shared <> impossible) `shouldBe` singletonSet (n 3, "2023-02-30")
    -- and if the wrong date shares its edges with one that exists
    let leap = [Edge (n 2) "29" (n 3), Edge importDatesNID "2024" (n 1), used]
    noSuchDatesIn (leap <> take 2 impossible) `shouldBe` singletonSet (n 3, "2023-02-29")
  it "names the edge that makes a system node with other uses a date" do
    let dating = Edge importDatesNID "2025" systemNodeNID
    datedIn [dating, Edge systemNodeNID "note" (n 9)] `shouldBe` [(dating, "2025", [])]
  it "names the times that go with the date of a system node" do
    let dating = Edge (n 2) "02" nilNID
        time = "12:34:56.123456789012"
    datedIn [Edge importDatesNID "2021" (n 1), Edge (n 1) "04" (n 2), dating, Edge nilNID time (n 5), Edge nilNID "a" (n 5)]
      `shouldBe` [(dating, "2021-04-02", [(n 5, "2021-04-02 " <> time)])]
  it "names what else is wrong with a system node that an edge makes a date" do
    let dating = Edge importDatesNID "2025" importUrlsNID
        wrong = Edge importUrlsNID "ftp://a.com" (n 1)
        below = Edge importUrlsNID "03" (n 2)
        given = [dating, wrong, below, Edge (n 2) "a" (n 3)]
    datedIn given `shouldBe` [(dating, "2025", [])]
    usesIn given `shouldBe` singletonMap importUrlsNID (usedBy [wrong, below])
  it "splits URLs, and refuses labels that aren't URLs" do
    let url t = Edge importUrlsNID t (n 1)
    p <- planned [url "http://A.com:80/B?c", url "https://a.com:80/B?c", url "https://a.com"]
    p.urls `shouldBe` setFromList [("a.com:80", "B?c", n 1), ("a.com", "", n 1)]
    p.edges `shouldBe` mempty
    p.linksInOne `shouldBe` 1
    strange <- planned [url "HTTPS://b\252cher.de/caf\233 [x]{y}|%zz#a#b"]
    strange.urls `shouldBe` setFromList [("b\252cher.de", "caf\233 [x]{y}|%zz#a#b", n 1)]
    let wrong = [url "ftp://a.com/x", url "", url "https://me@a.com/x", url "https:///x"]
    usesIn wrong `shouldBe` singletonMap importUrlsNID (usedBy wrong)
  it "names every edge whose label has U+0000" do
    let wrong = [Edge (n 1) "a\0" (n 2), Edge (n 2) "\0" (n 3)]
    (.withNul) (fst (planImport (graphOf (Edge (n 1) "a" (n 3) : wrong)) mempty)) `shouldBe` setFromList wrong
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
          Edge sequenceIDsNID "7" (n 5),
          Edge systemNodeNID "import-dates" importDatesNID
        ]
    p.typed `shouldBe` setFromList [n 7, n 9]
    setFromList [(e.source, e.sink) | e <- toList p.edges, e.transition == SystemLabel memberLabelNID]
      `shouldBe` asSet (setFromList [(n 2, n 9), (n 3, n 9), (n 3, n 7), (n 4, n 8), (n 4, n 9)])
    p.linksLeftOut `shouldBe` 2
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
    p <- planned dated
    laterThan 1740873600122 p.times `shouldBe` singletonMap (n 9) (singletonSet 1740873600123)
    laterThan 1740873600123 p.times `shouldBe` mempty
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
    graphOf :: [Edge Text] -> Map NID (Set (Connect Text))
    graphOf es =
      Map.fromListWith (<>) $
        [(e.source, singletonSet (Connect e.transition e.sink)) | e <- es] <> [(e.sink, mempty) | e <- es]
    usesIn es = (.inUse) (fst (planImport (graphOf es) mempty))
    datedIn es = (.datedSystemNodes) (fst (planImport (graphOf es) mempty))
    usedBy = InUse False . setFromList
    membersOf p = sort [(e.source, e.sink) | e <- toList p.edges, e.transition == SystemLabel memberLabelNID]
    planned :: [Edge Text] -> IO Plan
    planned es = case planImport (graphOf es) mempty of
      (Obstacles {inUse, noSuchDates, datedSystemNodes = [], withNul, namesInUse}, p)
        | null inUse && null noSuchDates && null withNul && null namesInUse -> pure p
      (obstacles, _) -> fail (show obstacles)
    dated =
      [ Edge importDatesNID "2025" (n 1),
        Edge (n 1) "03" (n 2),
        Edge (n 2) "02" (n 3),
        Edge (n 3) "00:00:00.123999999999" (n 9)
      ]

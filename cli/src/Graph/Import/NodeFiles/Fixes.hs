-- | What keeps a graph of node files from being imported as it is, and how the
-- import settles it: only in what it read, never in the graph's files
-- (docs/storage-sync-next/imports-types-and-migration.md, "Importing node
-- files"). "Graph.Import.NodeFiles.Questions" asks the user what to do.
module Graph.Import.NodeFiles.Fixes
  ( Contents (..),
    planOf,
    Case (..),
    Decision (..),
    Change (..),
    Topic (..),
    topicOf,
    isSmall,
    casesIn,
    withMissingData,
    settle,
    nameOf,
    called,
    spec_fixes,
  )
where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Graph.Import.NodeFiles.Plan
import Graph.Import.NodeFiles.Source (Kind)
import Graph.SystemNodes
import Graph.SystemNodes.Shared (SystemNode (..), fixedNodes, nodesWithFixedData, systemNodes)
import Models.Connect
import Models.Edge
import Models.NID
import MyPrelude hiding (at, from, to)
import System.FilePath (takeExtension)
import System.Random (StdGen, mkStdGen, uniform)
import Utils.Testing hiding (edge)

-- | What was read of the graph, as the fixes leave it
data Contents = Contents
  { -- | the edges out of every node
    outgoing :: Map NID (Set (Connect Text)),
    -- | the paths of the files with the data of the nodes
    dataFiles :: Map NID FilePath,
    -- | those of data files that belong to no node, by the node that they are
    -- named after
    strays :: Map NID FilePath,
    -- | the data files that there is no permission to read
    forbidden :: Set FilePath,
    -- | the data files that are too large
    tooLarge :: Set FilePath,
    hasFileProgram :: Bool,
    -- | what else was found in the files
    found :: [Case],
    -- | the latest time that a node may have, in milliseconds, if there is one
    latest :: Maybe Int64,
    -- | what stays in the contents and is settled all the same
    settled :: Set Case,
    -- | what was changed, in this order
    changes :: [Change],
    -- | the node that leads to all that the fixes make, once there is one
    migrated :: Maybe NID,
    -- | that one and those
    made :: Set NID,
    -- | for the ids of new nodes
    random :: StdGen
  }

planOf :: Contents -> (Obstacles, Plan)
planOf c = planImport c.outgoing (keysSet c.dataFiles)

-- | One thing that has to be settled before an import
data Case
  = -- | the file with this name stands for one of the node that iCloud hasn't
    -- downloaded, whether that is its node file, and whether it is 'Evicted' or
    -- 'Outdated'
    NotDownloaded NID Bool Kind FilePath
  | Forbidden NID FilePath
  | -- | what has the name of a data file, and what it is
    NoFile NID Text
  | -- | The data file of this node isn't there, but the graph has a hash of its
    -- data. With the latest time of the node, in milliseconds, a label that
    -- leads to it, and the conflict copies of the file, with how to use them.
    DataMissing NID (Maybe Int64) (Maybe Text) (Maybe Text)
  | NoFileProgram
  | -- | with the times
    LaterThanNow NID (Set Int64)
  | TooLarge NID
  | -- | what `ge` would lose of a node file, and where that is
    UnknownField Text
  | -- | an edge that makes a system node a date, that date, and the nodes that
    -- have a time by it, with that time
    DatedSystemNode (Edge Text) Text [(NID, Text)]
  | -- | The node without data, and the one that the data file is named after,
    -- whose id differs only in capitals. And whether there are several nodes or
    -- files with such names.
    OtherCapitals NID NID Bool
  | -- | with the date that the node stands for
    UsedButLeftOut NID (Maybe Text) InUse
  | DataOnSystemNode NID
  | NulInLabel (Edge Text)
  | NameInUse (Edge Text)
  | FixedIdInUse NID
  | NoSuchDate NID Text
  deriving stock (Eq, Ord, Show, Generic)

-- | The cases that one question is about, or a line of one, in the order in
-- which they are asked
data Topic
  = FilesNotDownloaded
  | FilesForbidden
  | NoFiles
  | DataFilesMissing
  | FileProgramMissing
  | FutureTimes
  | DataTooLarge
  | FieldsUnknown
  | DatesWithTimesOfSystemNodes
  | CapitalsInDoubt
  | Capitals
  | LeftOutInUse
  | -- | From here on there is only one thing to do, which loses nothing
    SystemNodeData
  | LabelsWithNul
  | SystemNamesInUse
  | FixedIdsInUse
  | DatesThatDoNotExist
  | DatesOfSystemNodes
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Whether there is only one thing to do, which loses nothing
isSmall :: Topic -> Bool
isSmall = (>= SystemNodeData)

topicOf :: Case -> Topic
topicOf = \case
  NotDownloaded {} -> FilesNotDownloaded
  Forbidden {} -> FilesForbidden
  NoFile {} -> NoFiles
  DataMissing {} -> DataFilesMissing
  NoFileProgram -> FileProgramMissing
  LaterThanNow {} -> FutureTimes
  TooLarge _ -> DataTooLarge
  UnknownField _ -> FieldsUnknown
  DatedSystemNode _ _ losing
    | null losing -> DatesOfSystemNodes
    | otherwise -> DatesWithTimesOfSystemNodes
  OtherCapitals _ _ inDoubt
    | inDoubt -> CapitalsInDoubt
    | otherwise -> Capitals
  UsedButLeftOut {} -> LeftOutInUse
  DataOnSystemNode _ -> SystemNodeData
  NulInLabel _ -> LabelsWithNul
  NameInUse _ -> SystemNamesInUse
  FixedIdInUse _ -> FixedIdsInUse
  NoSuchDate {} -> DatesThatDoNotExist

-- | All that has to be settled, by what it is about
casesIn :: Contents -> Map Topic [Case]
casesIn c =
  Map.fromListWith (flip (<>)) . map (\x -> (topicOf x, [x])) . filter (`notMember` c.settled) $
    c.found
      <> [Forbidden n path | (n, path) <- mapToList c.dataFiles, path `member` c.forbidden]
      <> [NoFileProgram | not (c.hasFileProgram || null c.dataFiles)]
      <> [LaterThanNow n times | latest <- toList c.latest, (n, times) <- mapToList (laterThan latest plan.times)]
      <> [TooLarge n | (n, path) <- mapToList c.dataFiles, path `member` c.tooLarge]
      <> [DatedSystemNode e date losing | (e, date, losing) <- o.datedSystemNodes]
      <> [OtherCapitals n s (length (filter (\(m, r) -> m == n || r == s) pairs) > 1) | (n, s) <- pairs]
      <> [UsedButLeftOut n (join (lookup n o.leftOut)) use | (n, use) <- mapToList o.inUse, n `notMember` ownIds]
      <> map DataOnSystemNode (toList ((keysSet c.dataFiles `Set.intersection` nodesWithFixedData) `difference` ownIds))
      <> map NulInLabel (toList o.withNul)
      <> map NameInUse (toList o.namesInUse)
      <> map FixedIdInUse (toList ownIds)
      <> map (uncurry NoSuchDate) (toList o.noSuchDates)
  where
    (o, plan) = planOf c
    ownIds = (fixedNodes `difference` systemNodeNIDs) `Set.intersection` keysSet c.outgoing
    -- where the file system ignores capitals, the old ge reads these files
    -- as the data of such nodes
    pairs = [(n, s) | not (null c.strays), n <- keys c.outgoing, n `notMember` c.dataFiles, n `notMember` awaited, s <- findWithDefault [] (ignoringCapitals n) byName]
    -- the nodes that have data, which iCloud hasn't downloaded
    awaited = setFromList [n | NotDownloaded n False _ _ <- c.found] :: Set NID
    byName = Map.fromListWith (flip (<>)) [(ignoringCapitals s, [s]) | s <- keys c.strays]

ignoringCapitals :: NID -> Text
ignoringCapitals = toLower . nidRepresentation

-- | With the nodes of which the graph has a hash of their data but no data file,
-- and for which there is no other case. Given is what was read, before anything
-- is settled. The file may still be on its way from another device. But what
-- removes data leaves the hash too, and so may an import that was stopped. So
-- the newest come first: among many whose data was removed long ago, those are
-- the ones that may be missing. Given is also what there is to say of conflict
-- copies of a node's data file.
withMissingData :: (NID -> Maybe Text) -> Contents -> Contents
withMissingData copiesOf c = c {found = c.found <> [DataMissing n time (labelOf n) (copiesOf n) | (n, time) <- sortOn (Down . snd) missing]}
  where
    missing =
      [ (n, maximumMay =<< lookup n plan.times)
      | n <- toList plan.hashed,
        n `notMember` c.dataFiles,
        n `notMember` others,
        ignoringCapitals n `notMember` strays
      ]
    (_, plan) = planOf c
    -- the name of a file, if there is one
    labelOf n = headMay (sortOn (null . takeExtension . unpack) (filter (not . null) (toList (findWithDefault mempty n plan.names))))
    others = setFromList (concatMap about' c.found) :: Set NID
    about' = \case
      NotDownloaded n False _ _ -> [n]
      NoFile n _ -> [n]
      _ -> []
    strays = setFromList (map ignoringCapitals (keys c.strays)) :: Set Text

data Decision
  = -- | keep all that the case is about, in the way that there is for it
    Keep
  | LeaveOut
  deriving stock (Eq, Ord, Show)

-- | What was done with a case, with the new label or node for it if there is one
data Change = Change
  { about :: Case,
    decision :: Decision,
    new :: Maybe (Either Text NID)
  }
  deriving stock (Eq, Show)

-- | Settle these cases, which 'casesIn' gave for one question
settle :: [(Case, Decision)] -> Contents -> Contents
settle decided start =
  moveIds . settleUses . foldl' one start $ decided
  where
    one c (x, decision) = case x of
      NotDownloaded {} -> accepted
      NoFile {} -> accepted
      DataMissing {} -> accepted
      UnknownField _ -> accepted
      NoSuchDate {} -> accepted
      NoFileProgram -> c
      Forbidden n _ -> done (withoutData n c)
      TooLarge n -> done (withoutData n c)
      LaterThanNow {} -> accepted
      DatedSystemNode e _ _ -> done (withoutEdge e c)
      OtherCapitals n s _
        | decision == Keep,
          Just path <- lookup s c.strays,
          n `notMember` c.dataFiles ->
            done c {strays = deleteMap s c.strays, dataFiles = insertMap n path c.dataFiles}
        -- maybe because another file is the node's data by now
        | otherwise -> record x LeaveOut Nothing (accept c)
      DataOnSystemNode n ->
        let (new, c') = newNode ("data of " <> nidRepresentation n) c
         in record x decision (Just (Right new)) (moveData n new c')
      NulInLabel e ->
        let -- the names of system nodes are theirs alone
            taken
              | e.source == systemNodeNID = labelsFrom e.source c <> setFromList (map (.name) systemNodes)
              | otherwise = setFromList [l.transition | l <- toList (outOf e.source c), l.node == e.sink]
         in relabel e (unusedLabel taken (filter (/= '\0') e.transition))
      NameInUse e -> relabel e (unusedLabel (labelsFrom systemNodeNID start) e.transition)
      -- these are settled together
      UsedButLeftOut {} -> c
      FixedIdInUse _ -> c
      where
        done = record x decision Nothing
        accept c' = c' {settled = insertSet x c'.settled}
        accepted = done (accept c)
        relabel e label = record x decision (Just (Left label)) (withEdge (e $> label) (withoutEdge e c))

    settleUses c
      | null uses = c
      | otherwise =
          foldl'
            (\c'' (x, n, use, decision) -> record x decision (guard (decision == Keep) *> (Right <$> lookup n new)) (settleData n use decision c''))
            (foldl' (flip withEdge) (foldl' (flip withoutEdge) c' (listed <> map fst times)) (map (uncurry moved) kept <> map snd times))
            (uses <> alsoMade)
      where
        uses = [(x, n, use, decision) | (x@(UsedButLeftOut n _ use), decision) <- decided]
        listed = [e | (_, _, use, _) <- uses, e <- toList use.edges]
        kept = [(n, e) | (_, n, use, Keep) <- uses, e <- toList use.edges]
        obstacles = fst (planOf c)
        leftOut = obstacles.leftOut
        replaced n end = end == n || end `member` leftOut
        -- also the nodes that an edge that is kept leads to and that are left
        -- out themselves
        toMake =
          setFromList [n | (_, n, _, Keep) <- uses]
            <> setFromList [e.sink | (_, e) <- kept, e.sink `member` leftOut] ::
            Set NID
        -- these have no case of their own, or one of what is left out, and are
        -- said like the others
        alsoMade =
          [ (UsedButLeftOut n (join (lookup n leftOut)) use, n, use, Keep)
          | n <- toList (toMake `difference` setFromList [m | (_, m, _, Keep) <- uses]),
            let use = InUse False (setFromList [e | (_, e) <- kept, e.sink == n])
          ]
        -- a new node was created when the one that it stands for was
        times = [(e, e {sink = m}) | e <- obstacles.timesOfLeftOut, Just m <- [lookup e.sink new]]
        (c', new) = foldl' make (c, mempty) (toList toMake)
        make (c'', news) n =
          let (m, c''') = newNode ("from " <> nameOf n (join (lookup n leftOut))) c''
           in (c''', Map.insert n m news)
        newFor n = findWithDefault n n new
        moved n e
          -- its imported URLs stay
          | n == importUrlsNID = e {source = newFor n, sink = if e.sink `member` leftOut then newFor e.sink else e.sink}
          | otherwise = e {source = to e.source, sink = to e.sink}
          where
            to end = if replaced n end then newFor end else end
        settleData n use decision
          | not use.hasData = id
          | decision == Keep = moveData n (newFor n)
          | otherwise = withoutData n

    moveIds c
      | null ids = c
      | otherwise = foldl' (\c'' n -> record (FixedIdInUse n) Keep (Right <$> lookup n new) c'') moved ids
      where
        ids = [n | (FixedIdInUse n, _) <- decided]
        (withNew, new) = foldl' make (c, mempty) ids
        make (c', news) n =
          let (m, c'') = newNode ("instead of " <> nidRepresentation n) c'
           in (moveData n m c'', Map.insert n m news)
        to end = findWithDefault end end new
        moved =
          withNew
            { outgoing =
                Map.fromListWith
                  (<>)
                  [(to n, setFromList [Connect l.transition (to l.node) | l <- toList out]) | (n, out) <- mapToList withNew.outgoing]
            }

record :: Case -> Decision -> Maybe (Either Text NID) -> Contents -> Contents
record about decision new c = c {changes = c.changes <> [Change {about, decision, new}]}

outOf :: NID -> Contents -> Set (Connect Text)
outOf n c = findWithDefault mempty n c.outgoing

labelsFrom :: NID -> Contents -> Set Text
labelsFrom n c = Set.map (.transition) (outOf n c)

withEdge, withoutEdge :: Edge Text -> Contents -> Contents
withEdge e c = c {outgoing = Map.insertWith (<>) e.source (singletonSet (Connect e.transition e.sink)) c.outgoing}
withoutEdge e c = c {outgoing = Map.adjust (deleteSet (Connect e.transition e.sink)) e.source c.outgoing}

withoutData :: NID -> Contents -> Contents
withoutData n c = c {dataFiles = deleteMap n c.dataFiles}

moveData :: NID -> NID -> Contents -> Contents
moveData from to c = case lookup from c.dataFiles of
  Nothing -> c
  Just path -> c {dataFiles = insertMap to path (deleteMap from c.dataFiles)}

-- | Make a node with this label under the one for all that the fixes make, which
-- keeps them out of the origin. That one is always new, also if another edge has
-- its label, so nothing of the user's is mixed with them.
newNode :: Text -> Contents -> (NID, Contents)
newNode label c = case c.migrated of
  Just place -> withEdge (Edge place label n) <$> made
  Nothing -> newNode label (withEdge (Edge nilNID "migrated-nodes" n) (snd made)) {migrated = Just n}
  where
    made@(n, _) = freshNode c
    freshNode c'
      | m `member` c'.outgoing || m `member` c'.strays || m `member` fixedNodes = freshNode c' {random}
      | otherwise = (m, c' {random, made = insertSet m c'.made, outgoing = insertMap m mempty c'.outgoing})
      where
        (m, random) = uniform c'.random

-- | This label, or if it is one of those in use, the label with a number
unusedLabel :: Set Text -> Text -> Text
unusedLabel used label =
  fromMaybe label . find (`notMember` used) $
    label : [label <> " (" <> tshow i <> ")" | i <- [2 :: Int ..]]

-- | What a node that is left out is called, given the date that it stands for
nameOf :: NID -> Maybe Text -> Text
nameOf n = \case
  Nothing
    | n == importDatesNID -> "import-dates"
    | n == fileHashesNID -> "file-hashes"
    | otherwise -> "import-urls"
  Just d
    | length d == 4 -> "the year " <> d
    | length d == 7 -> "the month " <> d
    | otherwise -> "the day " <> d

-- | What to call a node while the import asks: the ids of the nodes that the
-- fixes made are nowhere yet
called :: Contents -> NID -> Text
called c n = maybe (tshow n) ("the new node for " <>) (lookup n new)
  where
    new =
      mapFromList
        [ (m, what)
        | Change {about, new = Just (Right m)} <- c.changes,
          let what = case about of
                UsedButLeftOut old date _ -> nameOf old date
                DataOnSystemNode old -> "the data of " <> tshow old
                FixedIdInUse old -> tshow old
                _ -> tshow m
        ] ::
        Map NID Text

spec_fixes :: Spec
spec_fixes = do
  let n = smallNID
      e a l b = Edge (n a) l (n b)
      contents es datas =
        Contents
          { outgoing = Map.fromListWith (<>) ([(x.source, singletonSet (Connect x.transition x.sink)) | x <- es] <> [(m, mempty) | x <- es, m <- [x.source, x.sink]] <> [(m, mempty) | m <- nilNID : datas]),
            dataFiles = mapFromList [(m, show m) | m <- datas],
            strays = mempty,
            forbidden = mempty,
            tooLarge = mempty,
            hasFileProgram = True,
            found = [],
            latest = Nothing,
            settled = mempty,
            changes = [],
            migrated = Nothing,
            made = mempty,
            random = mkStdGen 1
          }
      casesOf = concat . toList . casesIn
      edgesOf c = [Edge m l.transition l.node | (m, out) <- mapToList c.outgoing, l <- toList out] :: [Edge Text]
      settled c decision = settle [(x, decision) | x <- casesOf c] c
      -- the edges that differ
      added old c = filter (`notElem` edgesOf old) (edgesOf c)
      removed = flip added
      newOf c = [m | Change {new = Just (Right m)} <- c.changes]
      -- from the origin to the node with this new one, and from there to it
      at label new c = case c.migrated of
        Just place -> [Edge nilNID "migrated-nodes" place, Edge place label new]
        Nothing -> []
      day = [Edge importDatesNID "2025" (n 1), e 1 "03" 2, e 2 "02" 3]
  it "moves what a day has to a new node, or leaves it out" do
    let old = contents (day <> [e 3 "a" 7, e 3 "a" 8, e 3 "00:00:00.000000000000" 9]) [n 3, n 7]
        kept = settled old Keep
        out = settled old LeaveOut
    [new] <- pure (newOf kept)
    casesOf old `shouldBe` [UsedButLeftOut (n 3) (Just "2025-03-02") (InUse True (setFromList [e 3 "a" 7, e 3 "a" 8]))]
    added old kept `shouldMatchList` (at "from the day 2025-03-02" new kept <> [Edge new "a" (n 7), Edge new "a" (n 8)])
    removed old kept `shouldMatchList` [e 3 "a" 7, e 3 "a" 8]
    kept.dataFiles `shouldBe` mapFromList [(new, show (n 3)), (n 7, show (n 7))]
    -- the node for new nodes is there only if it is needed
    (added old out, removed old out) `shouldBe` ([], [e 3 "a" 7, e 3 "a" 8])
    keys out.dataFiles `shouldBe` [n 7]
    casesOf kept <> casesOf out `shouldBe` []
  it "keeps the edge that led to the old node" do
    let old = contents (day <> [e 7 "trip" 3]) []
        kept = settled old Keep
    [new] <- pure (newOf kept)
    added old kept `shouldMatchList` (at "from the day 2025-03-02" new kept <> [Edge (n 7) "trip" new])
  it "puts new nodes under a new node, also if its label is in use" do
    let mine = Edge nilNID "migrated-nodes" (n 8)
        old = contents (mine : day <> [e 3 "a" 7, e 2 "b" 7]) []
        kept = settled old Keep
    Just place <- pure kept.migrated
    place `shouldNotBe` n 8
    [x | x@(Edge s _ _) <- added old kept, s == nilNID] `shouldBe` [Edge nilNID "migrated-nodes" place]
    sort [l | Edge s l _ <- added old kept, s == place] `shouldBe` ["from the day 2025-03-02", "from the month 2025-03"]
  it "moves both ends of an edge between two nodes that are left out" do
    let old = contents (day <> [e 3 "x" 2, e 3 "self" 3]) []
        kept = settled old Keep
    [new, month] <- pure (newOf kept)
    added old kept
      `shouldMatchList` (at "from the day 2025-03-02" new kept <> drop 1 (at "from the month 2025-03" month kept) <> [Edge new "x" month, Edge new "self" new])
    casesOf kept `shouldBe` []
  it "names every new node, and keeps when a day was created" do
    let time = Edge (n 5) "10:20:30.000000000000" (n 3)
        tree = [Edge importDatesNID "2020" (n 4), e 4 "05" 6, e 6 "06" 5, time]
        old = contents (day <> tree <> [e 3 "next" 2]) [n 3]
        kept = settled old Keep
    -- the month has no other use than that the day leads to it
    [(new, month)] <- pure [(a, b) | Change {new = Just (Right a), about = UsedButLeftOut d _ _} <- kept.changes, d == n 3, Change {new = Just (Right b), about = UsedButLeftOut m _ _} <- kept.changes, m == n 2]
    kept.made `shouldBe` setFromList (toList kept.migrated <> [new, month])
    filter (`elem` [time, time {sink = new}]) (edgesOf kept) `shouldBe` [time {sink = new}]
    Map.lookup new (snd (planOf kept)).times `shouldBe` Just (setFromList [1588760430000])
    casesOf kept `shouldBe` []
    -- its time may be later than now, which then is a case of its own
    [x | x@(LaterThanNow _ _) <- casesOf (settled old {latest = Just 0} Keep)] `shouldBe` [LaterThanNow new (setFromList [1588760430000])]
  it "keeps an edge to an index, which the new graph doesn't have" do
    let old = contents [e 7 "x" 7, Edge (n 7) "hashes" fileHashesNID, Edge fileHashesNID "y" (n 7)] []
        kept = settled old Keep
    [new] <- pure (newOf kept)
    added old kept `shouldMatchList` (at "from file-hashes" new kept <> [Edge (n 7) "hashes" new, Edge new "y" (n 7)])
    casesOf kept `shouldBe` []
  it "decides on each node singly" do
    let old = contents (day <> [e 3 "a" 7, e 2 "b" 3]) [n 3]
    [monthUse, dayUse] <- pure (casesOf old)
    let c = settle [(dayUse, LeaveOut), (monthUse, Keep)] old
    topicOf dayUse `shouldBe` LeftOutInUse
    -- the edge is of the month, so the day that it leads to is made
    [l | Edge _ l _ <- added old c] `shouldMatchList` ["migrated-nodes", "from the month 2025-03", "from the day 2025-03-02", "b"]
    c.dataFiles `shouldBe` mempty
    -- and named, although what else it has is left out
    let made = [(about, new) | Change {about, new = Just (Right new)} <- c.changes]
    [x.about | x <- c.changes, x.decision == LeaveOut] `shouldBe` [dayUse]
    map fst made `shouldBe` [monthUse, UsedButLeftOut (n 3) (Just "2025-03-02") (InUse False (setFromList [e 2 "b" 3]))]
    map (called c . snd) made `shouldBe` ["the new node for the month 2025-03", "the new node for the day 2025-03-02"]
    called c (n 7) `shouldBe` tshow (n 7)
  it "moves only the source of an edge from import-urls that is no URL" do
    let old = contents [Edge importUrlsNID "ftp://a.com" (n 1), Edge importUrlsNID "x" importUrlsNID, Edge importUrlsNID "https://a.com" (n 1)] []
        kept = settled old Keep
    [new] <- pure (newOf kept)
    added old kept `shouldMatchList` (at "from import-urls" new kept <> [Edge new "ftp://a.com" (n 1), Edge new "x" importUrlsNID])
  it "makes no two edges one when it takes U+0000 out of labels" do
    let old = contents [e 1 l t | (l, t) <- [("a", 2), ("b", 2), ("a\0", 2), ("\0a", 2), ("\0", 2), ("a\0", 3)]] []
    added old (settled old Keep) `shouldMatchList` [e 1 "a (2)" 2, e 1 "a (3)" 2, e 1 "" 2, e 1 "a" 3]
  it "gives another name to an edge with the name of a system node" do
    let old = contents [Edge systemNodeNID "tags" (n 1), Edge systemNodeNID "tags (2)" (n 2)] []
    added old (settled old Keep) `shouldBe` [Edge systemNodeNID "tags (3)" (n 1)]
  it "moves the data of system nodes" do
    let old = contents [e 0 "a" 1] [nilNID]
        kept = settled old Keep
    [new] <- pure (newOf kept)
    added old kept `shouldMatchList` at "data of 000000000000" new kept
    kept.dataFiles `shouldBe` singletonMap new (show nilNID)
  it "gives another id to a node with one of a SQLite graph" do
    Just own <- pure (headMay (toList (fixedNodes `difference` systemNodeNIDs)))
    let old = contents [Edge nilNID "a" own, Edge own "self" own, Edge own "b" (n 1)] [own]
        kept = settled old Keep
    [new] <- pure (newOf kept)
    kept.outgoing `shouldNotSatisfy` member own
    edgesOf kept
      `shouldMatchList` (at ("instead of " <> nidRepresentation own) new kept <> [Edge nilNID "a" new, Edge new "self" new, Edge new "b" (n 1)])
    keys kept.dataFiles `shouldBe` [new]
  it "takes a date from a system node, with its times" do
    let time = "12:34:56.123456789012"
        dating = e 2 "02" 0
        old = contents (take 2 day <> [dating, Edge nilNID "a" (n 7)]) []
        timed = contents (take 2 day <> [dating, Edge nilNID "a" (n 7), Edge nilNID time (n 7)]) []
    map topicOf (casesOf old) `shouldBe` [DatesOfSystemNodes]
    map topicOf (casesOf timed) `shouldBe` [DatesWithTimesOfSystemNodes]
    removed timed (settled timed LeaveOut) `shouldBe` [dating]
  it "uses a data file whose name differs in capitals, but only one for a node" do
    let (lower, upper, other) = (unsafeNID "aaaaaaaaaaaa", unsafeNID "AAAAAAAAAAAA", unsafeNID "aAAAAAAAAAAA")
        with strays = (contents [Edge nilNID "a" lower] []) {strays}
        one = with (singletonMap upper "upper")
        two = with (mapFromList [(upper, "upper"), (other, "other")])
    map topicOf (casesOf one) `shouldBe` [Capitals]
    (settled one Keep).dataFiles `shouldBe` singletonMap lower "upper"
    casesOf (settled one LeaveOut) `shouldBe` []
    map topicOf (casesOf two) `shouldBe` [CapitalsInDoubt, CapitalsInDoubt]
    [x.decision | x <- (settled two Keep).changes] `shouldBe` [Keep, LeaveOut]
    (settled one Keep).strays `shouldBe` mempty
  it "leaves out data that can't be read or is too large, and times later than now" do
    let old = (contents (day <> [e 3 "00:00:00.000000000000" 9]) [n 7, n 8]) {forbidden = singletonSet (show (n 7)), tooLarge = singletonSet (show (n 8)), latest = Just 0}
        out = settled old LeaveOut
    map topicOf (casesOf old) `shouldBe` [FilesForbidden, FutureTimes, DataTooLarge]
    (null out.dataFiles, casesOf out) `shouldBe` (True, [])

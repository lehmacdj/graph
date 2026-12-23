-- | What an import of a graph of node files writes to a SQLite graph, and what
-- it can't carry over
-- (docs/storage-sync-next/imports-types-and-migration.md, "Importing node
-- files"). "Graph.Import.NodeFiles" does it.
module Graph.Import.NodeFiles.Plan
  ( Plan (..),
    PlannedLabel (..),
    planImport,
    InUse (..),
    Use (..),
    describeInUse,
    spec_planImport,
  )
where

import DAL.Log.Labels (toNFC)
import Data.Char (isDigit, isHexDigit)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Time.Calendar (fromGregorianValid)
import Graph.SystemNodes
import Graph.SystemNodes.Shared (descriptionLabelNID, systemNodeNamed)
import Models.Connect
import Models.Edge
import Models.NID
import Models.Node
import MyPrelude
import Text.Megaparsec (parseMaybe)
import Utils.Testing

data Plan = Plan
  { nodes :: Set NID,
    -- | the times of nodes in the tree of dates, in milliseconds since 1970
    times :: Map NID (Set Int64),
    edges :: Set (Edge PlannedLabel),
    -- | the domains and the rest of the imported URLs, and what they lead to
    urls :: Set (Text, Text, NID),
    -- | the labels of the edges into a node, in which a file's name may be
    names :: Map NID (Set Text),
    -- | the nodes of dates that lead to no time of a node, which are left out
    -- like the others
    emptyDates :: Set NID
  }
  deriving stock (Eq, Show, Generic)

data PlannedLabel
  = SystemLabel NID
  | -- | the plain label with this text, which is in NFC
    PlainText Text
  deriving stock (Eq, Ord, Show, Generic)

-- | What an import can't carry over
data InUse = InUse
  { -- | what is left out, or @import-urls@
    node :: NID,
    -- | the date that the node stands for in the tree of dates
    date :: Maybe Text,
    use :: Use
  }
  deriving stock (Eq, Ord, Show, Generic)

data Use
  = HasData
  | UsedByEdge (Edge Text)
  | NotAnImportableURL (Edge Text)
  deriving stock (Eq, Ord, Show, Generic)

describeInUse :: InUse -> Text
describeInUse u = case u.use of
  HasData -> name <> " has data"
  UsedByEdge e -> name <> " has the edge " <> shown e
  NotAnImportableURL e ->
    "the label of " <> shown e <> " is not an http or https URL without a user name"
  where
    name
      | u.node == importDatesNID = "import-dates"
      | u.node == fileHashesNID = "file-hashes"
      | otherwise = tshow u.node <> maybe "" (\d -> " (the date " <> d <> ")") u.date
    shown e = tshow e.source <> " -" <> tshow e.transition <> "-> " <> tshow e.sink

-- | Given every node of an undamaged graph, and those that have data
planImport :: Map NID (Node Text ()) -> Set NID -> Either (NonEmpty InUse) Plan
planImport graph withData = maybe (Right plan) Left (NonEmpty.nonEmpty (toList inUse))
  where
    allEdges = [Edge n.nid c.transition c.node | n <- toList graph, c <- toList n.outgoing]
    outOf n = maybe [] (\found -> [(c.transition, c.node) | c <- toList found.outgoing]) (lookup n graph)

    -- the tree of dates, each level with the edge that leads to it. An empty
    -- date, whose nodes were deleted, is a part of it too.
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
        Just month <- [digits 2 l],
        month >= 1 && month <= 12
      ]
    days =
      [ (Edge m l d, date <> "-" <> l, day)
      | (e, date, (year, month)) <- months,
        let m = e.sink,
        (l, d) <- outOf m,
        Just day <- [digits 2 l >>= fromGregorianValid (fromIntegral year) month]
      ]
    moments =
      [ (Edge d l n, millisecondsOf day time)
      | (e, _, day) <- days,
        let d = e.sink,
        (l, n) <- outOf d,
        Just time <- [timeOfDay l]
      ]
    ofDates = setFromList (map edgeOf years <> map edgeOf months <> map edgeOf days <> map fst moments)
    edgeOf (e, _, _) = e
    dates :: Map NID Text
    dates =
      Map.fromListWith min $
        [(e.sink, d) | (e, d, _) <- years]
          <> [(e.sink, d) | (e, d, _) <- months]
          <> [(e.sink, d) | (e, d, _) <- days]
    leftOut = setFromList [importDatesNID, fileHashesNID] <> Map.keysSet dates :: Set NID
    isLeftOut e = any (`member` leftOut) [e.source, e.sink]

    inUse :: Set InUse
    inUse =
      setFromList [InUse n (lookup n dates) HasData | n <- toList (leftOut `Set.intersection` withData)]
        <> setFromList
          [ InUse n (lookup n dates) (UsedByEdge e)
          | e <- allEdges,
            isLeftOut e,
            e `notMember` (ofDates :: Set (Edge Text)),
            not (e.source == fileHashesNID && isHash e.transition),
            e.source `notElem` [systemNodeNID, sequenceIDsNID],
            let n = if e.source `member` leftOut then e.source else e.sink
          ]
        <> setFromList
          [ InUse importUrlsNID Nothing (NotAnImportableURL e)
          | (e, Nothing) <- urlEdges
          ]

    kept = filter (not . isLeftOut) allEdges
    (fromUrls, others) = partition ((== importUrlsNID) . (.source)) kept
    urlEdges = [(e, partsOf e.transition) | e <- fromUrls]
    partsOf t = do
      url <- parseMaybe @Void pHttpUrl t
      guard (not (hasUserName url))
      pure (httpUrlParts url)

    plan =
      Plan
        { nodes = Map.keysSet graph `difference` leftOut,
          times =
            Map.fromListWith (<>) [(e.sink, singletonSet t) | (e, t) <- moments, e.sink `notMember` leftOut],
          edges = setFromList [e $> planned e | e <- others],
          urls = setFromList [(toNFC domain, toNFC rest, e.sink) | (e, Just (domain, rest)) <- urlEdges],
          names = Map.fromListWith (<>) [(e.sink, singletonSet e.transition) | e <- kept],
          emptyDates = Map.keysSet dates `difference` (usedDays <> usedMonths <> usedYears)
        }
    usedDays = setFromList [e.source | (e, _) <- moments]
    usedMonths = leadingTo usedDays days
    usedYears = leadingTo usedMonths months
    leadingTo :: Set NID -> [(Edge Text, a, b)] -> Set NID
    leadingTo used below = setFromList [e.source | (e, _, _) <- below, e.sink `member` used]
    planned e
      | Just l <- lookup e.transition systemLabels = SystemLabel l
      | e.transition == "", e.source `member` groups = SystemLabel memberLabelNID
      | otherwise = PlainText (toNFC e.transition)
    systemLabels :: Map Text NID
    systemLabels =
      mapFromList
        [ ("favorites", systemNodeNamed "favorites"),
          ("worse", systemNodeNamed "worse"),
          ("description", descriptionLabelNID)
        ]
    -- tags, and the lists of favorites and of worse nodes
    groups =
      setFromList [e.sink | e <- kept, e.source == tagsNID || e.transition `elem` ["favorites", "worse"]] ::
        Set NID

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
            Edge (n 1) "13" (n 8),
            Edge (n 2) "30x" (n 8),
            Edge (n 3) "24:00:00.000000000000" (n 8),
            Edge (n 3) "12:00:00.123" (n 8),
            Edge importDatesNID "25" (n 8),
            Edge fileHashesNID "x" (n 8)
          ]
    case planImport (graphOf (dated <> wrong)) (setFromList [n 2, n 9]) of
      Right p -> expectationFailure (show p)
      Left uses -> do
        setFromList [e | InUse _ _ (UsedByEdge e) <- toList uses] `shouldBe` asSet (setFromList wrong)
        [(u.node, u.date) | u <- toList uses, u.use == HasData] `shouldBe` [(n 2, Just "2025-03")]
        ordNub [u.date | u <- toList uses, u.node == n 3] `shouldBe` [Just "2025-03-02"]
  it "splits URLs, and refuses labels that aren't URLs" do
    let url t = Edge importUrlsNID t (n 1)
    p <- planned [url "http://A.com:80/B?c", url "https://a.com:80/B?c", url "https://a.com"]
    p.urls `shouldBe` setFromList [("a.com:80", "B?c", n 1), ("a.com", "", n 1)]
    p.edges `shouldBe` mempty
    let wrong = [url "ftp://a.com/x", url "", url "https://me@a.com/x"]
    first (map (.use) . toList) (planImport (graphOf wrong) mempty)
      `shouldBe` Left (map NotAnImportableURL (sort wrong))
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
    planned es = either (fail . show) pure (planImport (graphOf es) mempty)
    dated =
      [ Edge importDatesNID "2025" (n 1),
        Edge (n 1) "03" (n 2),
        Edge (n 2) "02" (n 3),
        Edge (n 3) "00:00:00.123999999999" (n 9)
      ]

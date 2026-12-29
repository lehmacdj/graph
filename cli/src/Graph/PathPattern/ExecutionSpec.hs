module Graph.PathPattern.ExecutionSpec where

import Effectful.State.Dynamic
import Error.UserError
import Error.Warn (Warn, ignoreWarnings)
import Graph.FreshNID
import Graph.GraphMetadataEditing
import Graph.Labels (Labels (..), getLabelInfos)
import Graph.PathPattern.Execution
import Graph.TextLabels
import Models.Edge (Edge' (..))
import Models.Graph (Graph)
import Models.Label (LabelRef, textLabelRef)
import Models.NID
import Models.Node (Direction (..))
import Models.Path.Here
import Models.Path.Simple qualified as P
import Models.Path.TH (path)
import Models.PathPattern (Hop (..), Matcher (..), PathQuery (..), PatternPath (..), Route (..))
import Models.PathPattern.Admit (checkExpansion)
import Models.PathPattern.Compile (compilePath)
import Models.PathPattern.CompileSpec (runs)
import Models.PathPattern.LawsSpec
  ( World (..),
    anything,
    asQuery,
    drawn,
    finds,
    genPath,
    shown,
    shownWorld,
    worldLabels,
    worldsFor,
  )
import Models.PathPattern.ResiduateSpec (Does (..), designExamples, graphOf, typed)
import Models.PathPattern.TestCorpus (fewAlternatives)
import Models.PathPattern.WalkSpec (withinAllocation)
import MyPrelude hiding (to)
import System.Random (StdGen, mkStdGen)
import Utils.Testing
import Utils.Testing.TextLabels ()

-- | Count every read of a node's metadata that reaches the graph.
countingReads ::
  (GraphMetadataEditing :> r, State (Map NID Int) :> r) =>
  Eff r a ->
  Eff r a
countingReads = interpose @GraphMetadataEditing \_ -> \case
  GetNodeMetadata nid -> do
    modify @(Map NID Int) (insertWith (+) nid 1)
    getNodeMetadata nid
  GetNodeEdges nid direction labels -> do
    modify @(Map NID Int) (insertWith (+) nid 1)
    getNodeEdges nid direction labels
  TouchNode nid -> touchNode @LabelRef nid
  DeleteNode nid -> deleteNode @LabelRef nid
  InsertEdge e -> insertEdge e
  DeleteEdge e -> deleteEdge e
  ListNodes -> listNodes @LabelRef

-- | Note every label that is asked about.
notingLabels :: (Labels :> r, State (Set NID) :> r) => Eff r a -> Eff r a
notingLabels = interpose \env -> \case
  GetLabelInfos ns -> modify (<> ns) >> getLabelInfos ns
  operation -> passthrough env operation

-- | Run @mk@ at node 1 of a graph in memory: its outcome, the graph
-- afterwards, and how many times each node was read from the graph.
constructing ::
  Graph Text () ->
  P.Path ->
  (Either UserError (Set NID), Graph Text (), Map NID Int)
constructing g p =
  let ((result, reads), g') =
        runPureEff
          . runStateLocal g
          . runInMemoryGraphMetadataEditing @Text
          . textLabelsEx
          . runStateLocal @(Map NID Int) mempty
          . evalStateLocal @StdGen (mkStdGen 0)
          . runFreshNIDRandom
          . runErrorNoCallStack @UserError
          . ignoreWarnings @UserError
          . countingReads
          $ constructPath Nothing (smallNID 1) (smallNID 1) plainlyTyped p
   in (fmap (.nodes) result, g', reads)

-- | While @mk@ works out what to create, it reads whether each node that the
-- path names is there, and of each node once the edges with each label that a
-- step needs, however often the walks of the path and of the lines it suggests
-- look at them.
spec_constructPathReads :: Spec
spec_constructPathReads = describe "mk reads nothing twice to plan" do
  let reads g p = let (_, _, counts) = constructing g p in counts
      expected = ["can be created in 2 ways", "use: mk a/"] :: [String]
  it "for a path that resolves: 28 routes of one node" do
    -- every step follows an edge back to the node, which the walk looks
    -- at for every step
    let g = graphWithEdges [edge' 1 l 1 | l <- ["a", "b", "c", "x"]]
        p = [path| x & (a & b & c)/(a & b & c)/(a & b & c) |]
        (result, g', counts) = constructing g p
    either (const Nothing) Just result `shouldBe` Just mempty
    g' `shouldBe` g
    counts `shouldBe` singletonMap (smallNID 1) 5
  it "for an ambiguous path, with its suggestions" do
    -- x after either a: the two possibilities are listed, each with its
    -- line, which is walked too
    let g = graphWithEdges [edge' 1 "a" 2, edge' 1 "a" 3, edge' 3 "b" 4]
        (result, g', counts) = constructing g [path| a/x |]
    either show (const "") result
      `shouldSatisfy` (\message -> all (`isInfixOf` message) expected)
    g' `shouldBe` g
    counts `shouldBe` mapFromList [(smallNID 1, 2), (smallNID 2, 1), (smallNID 3, 1)]
  it "for a path it then constructs" do
    -- writing the edges is not counted
    let g = graphWithEdges [edge' 1 "a" 2, edge' 2 "b" 3]
        counts = reads g [path| a/b/c & a/d |]
    counts `shouldBe` mapFromList [(smallNID 1, 2), (smallNID 2, 2), (smallNID 3, 1)]
  it "and asks only for what is known of the labels that its steps take" do
    -- at a node with many edges, as the node of all tags has
    let g = graphWithEdges [edge' 1 (tshow n) n | n <- [10 .. 99 :: Int]]
        asked =
          runPureEff
            . evalStateLocal @(Graph Text ()) g
            . runInMemoryGraphMetadataEditing @Text
            . textLabelsEx
            . execStateLocal @(Set NID) mempty
            . notingLabels
            . evalStateLocal @StdGen (mkStdGen 0)
            . runFreshNIDRandom
            . runErrorNoCallStack @UserError
            . ignoreWarnings @UserError
            $ constructPath Nothing (smallNID 1) (smallNID 1) plainlyTyped [path| "10"/new |]
    asked `shouldBe` setFromList (map textNID ["10", "new"])

-- | The reads of the graph that a query takes, in their order: the edges of a
-- node in a direction, with these labels or with any
spec_queryReads :: Spec
spec_queryReads = describe "a query reads" do
  let graph = graphWithEdges [edge' 1 "a" 2, edge' 1 "b" 3, edge' 2 "c" 3, edge' 3 "a" 1]
      reads p =
        runPureEff
          . evalStateLocal @(Graph Text ()) graph
          . runInMemoryGraphMetadataEditing @Text
          . textLabelsEx
          . execStateLocal @[(NID, Direction, Maybe [LabelRef])] []
          . notingReads
          $ queryTargets (smallNID 1) p
      notingReads = interpose @GraphMetadataEditing \env -> \case
        GetNodeEdges n direction labels -> do
          modify (<> [(n, direction, toList <$> labels)])
          getNodeEdges n direction labels
        GetNodeMetadata _ -> error "a query needs no whole node"
        operation -> passthrough env operation
      isThere n = (smallNID n, Out, Just [])
      out n labels = (smallNID n, Out, Just (map textLabelRef labels))
      into n labels = (smallNID n, In, Just (map textLabelRef labels))
      allOut n = (smallNID n, Out, Nothing)
  it "what an alternative needs and none before it read" do
    reads [path| a/c | a/b | b/a |]
      `shouldBe` [isThere 1, out 1 ["a"], out 2 ["b"], out 2 ["c"], out 1 ["b"], out 3 ["a"]]
    reads [path| regex:"^x" | regex:"^y" | regex:"^z" |] `shouldBe` [isThere 1, allOut 1]
  it "no label of a direction that it has" do
    reads [path| */c & a |] `shouldBe` [isThere 1, allOut 1, out 2 ["c"], out 3 ["c"]]
  it "every label after a single one, whose alternative comes first" do
    reads [path| * | a |] `shouldBe` [isThere 1, out 1 ["a"], allOut 1]
  it "a step backwards in the other direction" do
    reads [path| a/~a & ~a |] `shouldBe` [isThere 1, out 1 ["a"], into 2 ["a"], into 1 ["a"]]

-- | A path that starts or ends at a node with many edges asks only for the
-- labels that it takes edges with.
spec_queryLabels :: Spec
spec_queryLabels = describe "a query asks for what is known of" do
  let graph =
        graphWithEdges $
          [edge' 1 (tshow n) n | n <- [10 .. 99]] <> [edge' 10 "a" 1, edge' 10 "b" 11]
      askedBy p =
        runPureEff
          . evalStateLocal graph
          . runInMemoryGraphMetadataEditing @Text
          . textLabelsEx
          . runStateLocal @(Set NID) mempty
          . notingLabels
          $ queryTargets (smallNID 1) p
      asksFor p ends labels =
        askedBy p `shouldBe` (setFromList (map smallNID ends), setFromList (map textNID labels))
  it "the label that it takes from the current node, or a node by its id" do
    asksFor [path| "10" |] [10] ["10"]
    asksFor [path| "10"/a/@000000000001/"11" |] [11] ["10", "11", "a"]
    asksFor [path| "10"/b & @00000000000A/b |] [11] ["10", "b"]
  it "no label of a node that it only ends at" $
    asksFor [path| @00000000000A/a/@000000000001 |] [1] ["a"]
  it "every label where a step takes any" do
    asksFor [path| "10"/* |] [1, 11] ["10", "a", "b"]
    asksFor [path| regex:"^1.$" |] [10 .. 19] (map tshow [10 .. 99 :: Int])

-- | Walks up and down through a node multiply: n nodes with an edge to one node
-- have n * n walks there and back. What needs only where the walks end, or
-- their last edges, must not go through them.
spec_walksThroughAHub :: Spec
spec_walksThroughAHub = describe "allocation grows about as the nodes around a hub" do
  let around n =
        graphWithEdges . concat $
          [[edge' 1 "a" i, edge' i "b" 2, edge' i "c" 3] | i <- [4 .. n + 3]]
      p = [path| a/b/~b/c |]
      atHub n =
        first (first show)
          . runPureEff
          . runStateLocal @(Graph Text ()) (around n)
          . runInMemoryGraphMetadataEditing @Text
          . textLabelsEx
          . runErrorNoCallStack @UserError
      grows :: (Int -> IO ()) -> IO ()
      grows run = do
        lesser <- allocatedBy (run 50)
        greater <- allocatedBy (run 400)
        fromIntegral greater / fromIntegral lesser `shouldSatisfy` (< (20 :: Double))
  it "for the targets of a path" $ grows \n ->
    fst (atHub n (queryTargets (smallNID 1) p))
      `shouldBe` Right (singletonSet (smallNID 3))
  it "for the edges that rm deletes" $ grows \n -> do
    let (deleted, rest) = atHub n (removeSelectedEdges (smallNID 1) p)
    fmap (\es -> (length es, ordNub (map (.sink) es))) deleted
      `shouldBe` Right (n, [smallNID 3])
    rest `shouldNotBe` around n

-- | Completion finds all labels of a path with one search, where a query for each
-- would find the same.
spec_completionTransitions :: Spec
spec_completionTransitions = do
  let offers g p = offersAt g (Here [] [After p])
      offersAt g here = first (either show show) (beginningAt "" g here)
      beginningAt begun g here =
        runPureEff
          . evalStateLocal g
          . runInMemoryGraphMetadataEditing @Text
          . textLabelsEx
          . runStateLocal (mempty :: Map NID Int)
          . countingReads
          . runErrorNoCallStack @UserError
          $ completionTransitions completionReads (smallNID 0) here begun
      labels = map tshow [100 .. 199 :: Int]
      star = [edge' 0 "a" 1, edge' 0 "b" 2] <> [edge' n l 9 | n <- [1, 2], l <- labels]
      readsOf p = maximumMay (toList (snd (offers (graphWithEdges star) p)))
      -- What has to be offered at a place: a label with which the path matches
      -- something, also if some walks take another one. If the path has one walk,
      -- that is all.
      marked = P.Literal (P.ById (Just "marked") nilNID)
      setTo :: Text -> PatternPath -> PatternPath
      setTo l q = q & #routes . traverse . #hops . traverse . #matcher . filtered (== MLiteral (P.ById (Just "marked") nilNID)) .~ MLiteral (P.ByText l)
      isMarked :: PatternPath -> Bool
      isMarked q = any (any ((== MLiteral (P.ById (Just "marked") nilNID)) . (.matcher)) . (.hops)) q.routes
      checked :: World -> [Int] -> Here P.Path -> Expectation
      checked w ns h = do
        let offered = fst (offersAt w.graph h)
            -- given what the label begins with, only the others may be missing
            beginning l = filter (== P.ByText l) <$> fst (beginningAt l w.graph h)
            matches q = any (\n -> not (null (finds w n q))) ns
            alternatives' q = toList (compilePath (filled h q)).alternatives
            found =
              [ P.ByText l
              | l <- worldLabels,
                any
                  (\m -> matches (PathQuery (setFromList (map (setTo l) (filter isMarked (alternatives' (marked P.:|| P.Literal (P.ByText m))))))))
                  worldLabels
              ] ::
                [P.TypedLabel]
        for_ worldLabels \l ->
          (show h, shownWorld w, first show (beginning l))
            `shouldBe` (show h, shownWorld w, Right [P.ByText l | show (P.ByText l :: P.TypedLabel) `isInfixOf` offered])
        if all ((== 1) . length . (.routes)) (alternatives' marked)
          then (show h, shownWorld w, offered) `shouldBe` (show h, shownWorld w, show found)
          else (show h, shownWorld w, [l | l <- found, not (show l `isInfixOf` offered)]) `shouldBe` (show h, shownWorld w, [])
  it "reads a node once for all of its labels, and once for each that a step names" do
    fst (offers (graphWithEdges star) [path| * |]) `shouldBe` show (map P.ByText labels :: [P.TypedLabel])
    -- (and first whether the current node is there)
    readsOf [path| * |] `shouldBe` Just 2
    readsOf [path| a & b |] `shouldBe` Just 3
  it "asks what is known only of the labels that begin as is typed, unless another step takes any" do
    let asked begun p =
          runPureEff
            . evalStateLocal (graphWithEdges (star <> [edge' 9 "x" 1]))
            . runInMemoryGraphMetadataEditing @Text
            . textLabelsEx
            . execStateLocal @(Set NID) mempty
            . notingLabels
            . runErrorNoCallStack @UserError
            $ completionTransitions completionReads (smallNID 0) (Here [] [After p]) begun
        asksFor begun p ls = asked begun p `shouldBe` setFromList (map textNID ls)
    asksFor "10" [path| a |] ("a" : map tshow [100 .. 109 :: Int])
    asksFor "10" [path| a & b |] (["a", "b"] <> map tshow [100 .. 109 :: Int])
    asksFor "" [path| a |] ("a" : labels)
    asksFor "10" [path| regex:"^a" |] (["a", "b"] <> labels)
  it "reads some of the nodes of a path that reaches very many" do
    let wide =
          graphWithEdges $
            concat [[edge' 0 (tshow n) n, edge' n "c" (n + 5000), edge' (n + 5000) "d" 1] | n <- [1 .. 5000]]
    -- (one side of the last leads to node 1, which has a c)
    for_ [([path| * |], ["c"]), ([path| */* |], ["d"]), ([path| (*/c | *)/* & */* |], ["c", "d"])] \(p, ls) -> do
      let (offered, counts) = offers wide p
      (shown p, offered) `shouldBe` (shown p, show (map P.ByText ls :: [P.TypedLabel]))
      (shown p, length counts) `shouldSatisfy` ((<= completionReads) . snd)
      (shown p, maximumMay (toList counts)) `shouldSatisfy` ((<= Just 2) . snd)
  it "reads some of the nodes also when each label leads to many others" do
    -- 100 labels lead to the origin, each from 300 nodes
    let sources = [(l, l * 1000 + n) | l <- [1 .. 100], n <- [1 .. 300]]
        many' =
          graphWithEdges $
            concat [[edge' n (tshow l) 0, edge' (n + 500) "a" n] | (l, n) <- sources]
        (offered, counts) = offersAt many' (Here [] [InReverse, After [path| a |]])
    offered `shouldNotBe` "[]"
    sum (toList counts) `shouldSatisfy` (<= 3 * completionReads)
  it "offers a label also where others lead to nodes that a later step reads" do
    -- from node 2 the label leads to 500 nodes, and only half of them can be
    -- read. The ones with an a are the later half, but the other label leads to
    -- them from node 1, so they have been read.
    let g =
          graphWithEdges $
            [edge' 0 ("x" :: Text) 1, edge' 0 "y" 2]
              <> concat
                [ [edge' (n + 5000) "other" 1, edge' (n + 5000) "want" 2, edge' 9 "a" (n + 5000), edge' (n + 1000) "want" 2]
                | n <- [1 .. completionReads `div` 4]
                ]
        here = Here [] [After [path| x | y |], InReverse, After [path| a |]]
        want = P.ByText "want" :: P.TypedLabel
    fst (offersAt g here) `shouldSatisfy` (show want `isInfixOf`)
    first show (elem want <$> fst (beginningAt "want" g here)) `shouldBe` Right True
  it "tries a label at each of many nodes" do
    let starts =
          graphWithEdges $
            concat [[edge' 0 ("s" :: Text) n, edge' n "b" (n + 100), edge' n "c" (n + 100), edge' (n + 100) "d" 9] | n <- [10 .. 90]]
    fst (offersAt starts (Here [[path| s |]] [After [path| b & c |]]))
      `shouldBe` show [P.ByText "d" :: P.TypedLabel]
  it "completes a path with the labels with which it matches something" do
    let paths =
          filter runs . filter (fewAlternatives 100 . (P.:/ P.Wild)) $
            drawn 20261227 600 (choose (1, 5) >>= genPath anything)
    length paths `shouldSatisfy` (> 300)
    for_ (zip [0 ..] paths) \(i, p) -> for_ (worldsFor i) \w ->
      checked w [0] (Here [] [After p])
  it "offers after a group the labels that one of its sides has, and after a join those of the node where they meet" do
    let g = graphWithEdges [edge' 0 ("a" :: Text) 1, edge' 0 "b" 2, edge' 0 "b" 3, edge' 0 "c" 3, edge' 1 "x" 4, edge' 2 "x" 5, edge' 2 "y" 4, edge' 3 "z" 4, edge' 4 "w" 5]
        after' p = fst (offers g p)
        shows' ls = show (map P.ByText ls :: [P.TypedLabel])
    -- (a & b)/(x | z) finds 4, where only b has a z
    after' [path| a & b |] `shouldBe` shows' ["x", "y", "z"]
    -- no node that b leads to has both
    after' [path| b/(y & z) |] `shouldBe` shows' ["w"]
    after' [path| b/@/(y & z) |] `shouldBe` shows' []
    after' [path| (a & b)/@ |] `shouldBe` shows' []
    after' [path| (b & c)/@ |] `shouldBe` shows' ["z"]
  it "offers around a loop only the labels of a node that the loop returns to" do
    -- x leads from 1 to 1 and to 2, but from 2 only to 1
    let g = graphWithEdges [edge' 0 ("a" :: Text) 1, edge' 0 "a" 2, edge' 1 "x" 1, edge' 1 "x" 2, edge' 2 "x" 1, edge' 2 "y" 3]
    fst (offers g [path| a/@/(@ & x)/@ |]) `shouldBe` show [P.ByText "x" :: P.TypedLabel]
  it "doesn't go through all matches of a path" do
    -- each label leads from the origin to one node, so that 3 sides of an & have
    -- 300 ^ 3 matches
    let labels' = map tshow [1000 .. 1299 :: Int]
        one = graphWithEdges [edge' 0 l 1 | l <- labels']
        back = Here [] [After [path| * & * & * |], After P.One, InReverse]
    offered <- withinAllocation (256 * 1024 * 1024) (evaluate (force (fst (offersAt one back))))
    offered `shouldBe` Just (show (map P.ByText labels' :: [P.TypedLabel]))
  it "looks at all of a small graph, however many steps a path has" do
    let loops = graphWithEdges [edge' n l m | (n, l, m) <- [(0, "a" :: Text, 1), (1, "b", 0), (0, "b", 1), (1, "a", 2), (2, "c", 0)]]
        times n p = foldr (P.:/) P.One (replicate n p :: [P.Path])
        long = times 5 [path| @ | a | b |]
    fst (offers loops long) `shouldBe` show (map P.ByText ["a", "b", "c"] :: [P.TypedLabel])
    -- each step doubles the routes
    offered <-
      withinAllocation (256 * 1024 * 1024) . evaluate . force . fst $
        offers (graphWithEdges [edge' 0 ("a" :: Text) 0, edge' 0 "b" 0]) (times 6 [path| a & b |])
    offered `shouldBe` Just (show (map P.ByText ["a", "b"] :: [P.TypedLabel]))
  it "completes a label inside a ~ and at the nodes to which the command moves" do
    let paths = filter runs (drawn 20261228 200 (choose (1, 3) >>= genPath anything))
        places p q =
          [ Here [] [After p, InReverse],
            Here [] [After p, InReverse, After q],
            Here [] [InReverse, After p, InReverse, After q],
            Here [p] [],
            Here [p, q] [],
            Here [] [After p, After P.One],
            Here [p] [InReverse, After q]
          ]
        nodes w p n = [m | m <- [0 .. 3], smallNID m `member` finds w n (asQuery p)]
        starts w here = foldl' (\ns p -> concatMap (nodes w p) ns) [0] here.moves
    for_ (zip3 [0 ..] paths (drop 1 paths)) \(i, p, q) -> for_ (worldsFor i) \w ->
      for_ (filter (\h -> runs (filled h P.Wild)) (places p q)) \h ->
        checked w (starts w h) h

type Construction =
  forall r.
  ( GraphMetadataEditing :> r,
    Labels :> r,
    FreshNID :> r,
    Warn UserError :> r,
    Error UserError :> r
  ) =>
  Eff r ()

-- | What a construction command says when it fails at node 0 of a graph.
failure :: Graph Text () -> Construction -> Text
failure g command = runPureEff (failureIn g command)

-- | 'failure', run in the thread that asks for it: 'runPureEff' starts one of
-- its own, whose allocation 'withinAllocation' doesn't limit.
failureIn :: Graph Text () -> Construction -> Eff es Text
failureIn g command =
  map (either said (const "(nothing: the command did not fail)") . fst)
    . runStateLocal g
    . runInMemoryGraphMetadataEditing @Text
    . textLabelsEx
    . evalStateLocal @StdGen (mkStdGen 0)
    . runFreshNIDRandom
    . runErrorNoCallStack @UserError
    . ignoreWarnings @UserError
    $ command
  where
    said = \case
      OtherError message -> message
      other -> tshow other

mkFailure :: Graph Text () -> Text -> Text
mkFailure g p = failure g (mkAt0 p)

mkAt0 :: Text -> Construction
mkAt0 p = void (constructPath Nothing (smallNID 0) (smallNID 0) plainlyTyped (typed p))

-- | What @tag p \@0@ says on a graph.
tagFailure :: Graph Text () -> Text -> Text
tagFailure g p =
  failure
    g
    (void (constructTag Nothing (smallNID 0) (smallNID 0) plainlyTyped (typed p) (smallNID 0)))

-- | What @mk@ says on a graph of nodes 0 to 3 and no edges.
refusedWith :: Text -> Text
refusedWith = mkFailure (graphOf [1, 2, 3] [])

-- | What @mk@ says on a graph of nodes 0 to 3 and no edges, for a path
-- that had this as typed.
refusedAs :: AsTyped -> Text -> Text
refusedAs asTyped p =
  failure
    (graphOf [1, 2, 3] [])
    (void (constructPath Nothing (smallNID 0) (smallNID 0) asTyped (typed p)))

-- | A path typed with @%targets(…)@ that became the unions of nodes at
-- these places of the path.
withTargetsAt :: [P.Place] -> AsTyped
withTargetsAt places = AsTyped {override = False, targets = places, relationalPlus = False}

-- | The path with every @+@ or @++@ union written outside the rest of it:
-- the union of every choice of their sides. Written here again, apart
-- from what the message is made from.
unionsOutside :: P.Path -> P.Path
unionsOutside p = case choices p of
  c : rest -> foldl' (P.:++) c rest
  [] -> p
  where
    choices = \case
      P.Union P.Shared l r -> choices l <> choices r
      P.Union k l r -> P.Union k <$> choices l <*> choices r
      l P.:/ r -> (P.:/) <$> choices l <*> choices r
      l P.:& r -> (P.:&) <$> choices l <*> choices r
      P.Backwards q -> P.Backwards <$> choices q
      q -> [q]

-- | The path with one side of each union kept, in every way.
oneSides :: P.Path -> [P.Path]
oneSides = \case
  P.Union _ l r -> oneSides l <> oneSides r
  l P.:/ r -> (P.:/) <$> oneSides l <*> oneSides r
  l P.:& r -> (P.:&) <$> oneSides l <*> oneSides r
  P.Backwards q -> P.Backwards <$> oneSides q
  q -> [q]

spec_tagSize :: Spec
spec_tagSize = describe "tag estimates the size of the path typed, as mk does" do
  let tooLarge = isInfixOf "(ExpansionTooLarge)"
  it "does not refuse a path at the limit, though its edges to the target are more" do
    -- 256 route steps as typed; with the edges to the target there are 320
    tagFailure (graphOf [] []) "(a ++ b)/(c & d & e & f)/g/h"
      `shouldSatisfy` (not . tooLarge)
    mkFailure (graphOf [] []) "(a ++ b)/(c & d & e & f)/g/h/\"\"/@0"
      `shouldSatisfy` tooLarge
  it "refuses a path over the limit" $
    tagFailure (graphOf [] []) "(a ++ b)/(c & d & e & f & g)/h"
      `shouldSatisfy` tooLarge

-- | The messages of refused paths say only what holds of the path, and
-- each rewrite they advise does what they say it does.
spec_refusalAdvice :: Spec
spec_refusalAdvice = describe "what a refusal advises applies to the path" do
  let says t p = (p, t `isInfixOf` refusedWith p)
      notTooLarge q = isNothing (checkExpansion q)
  describe "a path that is too large (ExpansionTooLarge)" do
    let tooLarge =
          [ "(x ++ y)/(c & d)/(e & f)/(g & h)/(i & j)/(k & l)",
            "(a ++ b)/(" <> intercalate " & " ["c" <> tshow i | i <- [1 .. 65 :: Int]] <> ")",
            "(a & b)/(c & d)/(e & f)/(g & h)/(i & j)/(k & l)/(m & n)",
            "(a | b)/(c & d & e & f & g)",
            -- one side of the union leaves it too large
            "(a ++ b)/(c & d)/(e & f)/(g & h)/(i & j)/(k & l)/(m & n)",
            "(a ++ b)/(c & d & e & f & g)",
            "(a ++ b)/(c ++ d)/(e & f & g & h & i)",
            "(a ++ (b | c))/(d & e & f & g & h)",
            "(p & q)/(x/@ + w/@)/((c & y)/@/e & d)",
            "(a ++ b) & (c ++ d) & (e ++ f) & (g ++ h) & (i ++ j) & (k ++ l) & (m ++ n) & (o ++ p) & (q ++ r)",
            -- a union of nodes that was typed is a union
            "(@1 ++ @2)/(c & d & e & f & g & h & i & j & k)",
            "(%never ++ @1 ++ @2)/(c & d & e & f & g & h & i & j & k)",
            -- each side alone is within the limit, though the largest
            -- part of each side together is not
            "(" <> intercalate " & " (steps "a") <> ") | " <> intercalate "/" (steps "b"),
            "(" <> intercalate " & " (steps "a") <> ") ++ " <> intercalate "/" (steps "b")
          ]
        steps l = [l <> tshow i | i <- [1 .. 17 :: Int]]
    it "is refused" $
      [p | p <- tooLarge, not ("(ExpansionTooLarge)" `isInfixOf` refusedWith p)] `shouldBe` []
    it "advises moving its unions out exactly where that brings it within the limit" $
      map (says "Write it so") tooLarge
        `shouldBe` [(p, notTooLarge (unionsOutside (typed p))) | p <- tooLarge]
    it "advises keeping one side of each union exactly where every way to keep one is within the limit" $
      map (says "eep one side of each union") tooLarge
        `shouldBe` [ ( p,
                       oneSides (typed p) /= [typed p]
                         && all notTooLarge (oneSides (typed p))
                     )
                   | p <- tooLarge
                   ]
    it "does not say that it may come to fewer route steps than the limit" $
      filter (snd . says "may come to fewer") tooLarge `shouldBe` []
    it "speaks of no union for what a %targets(…) became, but of one typed beside it" do
      let p = "(%never ++ @1 ++ @2)/(c & d & e & f & g & h & i & j & k)"
      "union" `isInfixOf` refusedAs (withTargetsAt [[0]]) p `shouldBe` False
      let q = "(@1 ++ @2)/(c & d & e & f & g & h & i & j & k) & (%never ++ @1 ++ @2)"
      ("Write it so" `isInfixOf` refusedAs (withTargetsAt [[1]]) q, "Write it so" `isInfixOf` refusedWith q)
        `shouldBe` (True, True)
    it "tells what a %targets(…) became from a union typed beside it by where it is, not by its shape" do
      -- (%targets(a/b) | @1)/(c & … & k), where %targets(a/b) found @2:
      -- the | was typed, though it extends the union of nodes
      let nine = "/(c & d & e & f & g & h & i & j & k)"
          p = "((%never ++ @2) | @1)" <> nine
      refusedAs (withTargetsAt [[0, 0]]) p
        `shouldSatisfy` isInfixOf "Keep one side of each union or create the path with several commands."
      let q = "((%never ++ @2) ++ @1)" <> nine
      refusedAs (withTargetsAt [[0, 0]]) q
        `shouldSatisfy` isInfixOf "Write it so, keep one side of each union, or create the path with several commands."
      -- each side alone is built, and so are both sides moved out
      map refusedWith ["@2" <> nine, "@1" <> nine, "@2" <> nine <> " ++ @1" <> nine]
        `shouldSatisfy` all (not . ("(ExpansionTooLarge)" `isInfixOf`))
      -- (%never ++ @1 ++ @2)/(c & … & k) & %targets(a), where %targets(a)
      -- found @1: the typed union is one, though what %targets(a) became
      -- is the start of it
      let r = "(%never ++ @1 ++ @2)" <> nine <> " & (%never ++ @1)"
      refusedAs (withTargetsAt [[1]]) r
        `shouldSatisfy` isInfixOf "Write it so, keep one side of each union, or create the path with several commands."
      -- and what %targets became, alone, is no union typed
      let createOnly = "limit of 256 route steps over all its alternatives. Create the path with several commands."
      refusedAs (withTargetsAt [[0]]) ("(%never ++ @1 ++ @2)" <> nine)
        `shouldSatisfy` isInfixOf createOnly
      -- nor are the unions inside it, where it found more than two nodes:
      -- %targets(q)/(c & d & e), where %targets(q) found @1 to @5
      refusedAs (withTargetsAt [[0]]) "(%never ++ @1 ++ @2 ++ @3 ++ @4 ++ @5)/(c & d & e)"
        `shouldSatisfy` isInfixOf createOnly
      -- under ~ too: ~((%targets(p) | @1)/(c & … & k)), where %targets(p)
      -- found @1 and @2, is too large with the side %targets(p) alone
      refusedAs (withTargetsAt [[0, 0, 0]]) ("~(((%never ++ @1 ++ @2) | @1)" <> nine <> ")")
        `shouldSatisfy` isInfixOf createOnly
      refusedWith ("~((%never ++ @1 ++ @2)" <> nine <> ")")
        `shouldSatisfy` isInfixOf "(ExpansionTooLarge)"
    it "does not say that a + made | by an %override is moved out with the same meaning" do
      let p = "%override({plus = relational}, (a ++ b)/(c & d & e & f & g) & (x + y)/(p & q))"
          relational = AsTyped {override = True, targets = [], relationalPlus = True}
          said = refusedAs relational p
      ("Written with its + and ++ unions" `isInfixOf` said, "Write it so" `isInfixOf` said)
        `shouldBe` (False, True)
      said
        `shouldSatisfy` isInfixOf "Written with its ++ unions and the + that mk reads as ++ outside"
  describe "a circle of suppliers (CircularSuppliers)" do
    it "advises no !{…}, only the node to go to or separate commands" do
      let advice =
            "Write the node a step should go to (/@N after it), or create them "
              <> "with separate commands. Nothing was changed. (CircularSuppliers)"
          circles =
            [ "a & ~a",
              "a/!{@1}/b & a/c",
              "a/!{@2} & ~a/!{@2}",
              "a/~b & ~a/b",
              "a & ~a & c & ~c",
              "#a & ~a",
              "c/~c & a/c",
              "x/(a & ~a)",
              "(@1 | @)/(@/a & ~(a))/~((a ++ a))",
              "((@ + x) | ~d/d)/(#t & c & d)"
            ]
      map (says advice) circles `shouldBe` map (,True) circles
    it "is said without trying rewrites of the path for each node written" do
      -- a circle in each of 40 alternatives, and 200 nodes written: the
      -- message was once worked out from a rewrite of the path for each
      -- node written, which allocated more than 100 GB
      let p =
            "("
              <> intercalate " ++ " ["a" <> tshow i <> "/(b & ~b)" | i <- [1 .. 40 :: Int]]
              <> ") & !{"
              <> intercalate ", " ["@" <> tshow i | i <- [1 .. 200 :: Int]]
              <> "}"
      said <- withinAllocation (512 * 1024 * 1024) (evaluate . force =<< runEff (failureIn (graphOf [1, 2, 3] []) (mkAt0 p)))
      fmap ("(CircularSuppliers)" `isSuffixOf`) said `shouldBe` Just True
  describe "a join after a copied step" do
    it "is suggested where every copy comes the same way" $
      says "write a join after it: p/b/@/(c & !{@000000000000})" "p/b/(c & !{@0})"
        `shouldBe` ("p/b/(c & !{@0})", True)
    it "is not suggested where it would make walks meet that come different ways" $
      -- (p & q)/b/@/(c & !{@0}) would make the b after p and the b after q
      -- go into one node
      says "join" "(p & q)/b/(c & !{@0})" `shouldBe` ("(p & q)/b/(c & !{@0})", False)
    it "is suggested where the walks before the step meet at a join written before it" do
      says "write a join after it: (x & y)/@/b/@/(c & !{@000000000000})" "(x & y)/@/b/(c & !{@0})"
        `shouldBe` ("(x & y)/@/b/(c & !{@0})", True)
      -- and it is built
      refusedWith "(x & y)/@/b/@/(c & !{@0})" `shouldBe` "(nothing: the command did not fail)"
    it "is not suggested for a path typed inside an %override(…)" do
      -- %override({plus = shared}, */(a & b)), whose override leaves
      -- nothing in the path
      let overridden = AsTyped {override = True, targets = [], relationalPlus = False}
      ("join" `isInfixOf` refusedAs plainlyTyped "*/(a & b)", "join" `isInfixOf` refusedAs overridden "*/(a & b)")
        `shouldBe` (True, False)
  describe "the copies of a step" do
    it "are each quoted once, with how many copies a quote stands for" do
      refusedWith "b/(c & !{@0} & d)"
        `shouldSatisfy` isInfixOf "copies it into 3 walks, and its copies, `b` twice and `b/!{@000000000000}`, could"
      refusedWith "b/(c & !{@0} & d) & b/!{@0}"
        `shouldSatisfy` isInfixOf "copies it into 3 walks: `b` twice and `b/!{@000000000000}`)"
      refusedWith "((((@/((*/(@ & !{@1}))/!{@1})) ++ @) ++ a) + @1)"
        `shouldSatisfy` isInfixOf "its copies, `*/!{@000000000001}` twice, meet"
    it "say how many of the copies they list, where not all are in the circle" do
      -- the copy b/@0 is not in it
      refusedWith "b/(c & !{@1} & d & @0)"
        `shouldSatisfy` isInfixOf "copies it into 4 walks, and 3 of its copies, `b` twice and `b/!{@000000000001}`, could"
      -- the copy ~b/@0 is not in it
      refusedWith "(@0 & b) & ~b/(b & @0 & !{@1})"
        `shouldSatisfy` isInfixOf "copies it into 3 walks, among them `~b` and `~b/!{@000000000001}`)"
    it "say which of the steps typed the same the copied one is" do
      refusedWith "*/(a & b) ++ */(c & d)"
        `shouldSatisfy` isInfixOf "The step `*` is written twice in this path; the product rule copies the first of them into 2 walks"
      refusedWith "b/(c & !{@0}) & c/(b & !{@0})"
        `shouldSatisfy` isInfixOf "The step `c` is written twice in this path; the product rule copies the second of them into 2 walks"
      refusedWith "b/(c & !{@0} & d) & b/!{@0}"
        `shouldSatisfy` isInfixOf "`b` (the first of the 2 written, and the product rule"
    it "quote a step after # as it is typed" $
      refusedWith "#x/(!{@1} & f)"
        `shouldSatisfy` isInfixOf "The step `#x` is written once"
    it "quote a step under two ~ as it is typed" do
      refusedWith "~(~b)/(c & !{@0})"
        `shouldSatisfy` isInfixOf "The step `~(~b)` is written once"
      refusedWith "~(~(~b))/(c & !{@0})"
        `shouldSatisfy` isInfixOf "The step `~(~(~b))` is written once"

-- | What @mk@ says for each path of the design's examples whose shape it
-- refuses, for paths that are too large as written (with a union that a
-- product copies, with unions that none copies, with no union), for steps
-- that the product rule copies (one written step is named once, and a
-- join after it is suggested only where it is the whole path, is built
-- and holds together only copies that came the same way), for circles
-- of steps, for steps typed more than once, and what @tag@ says for a
-- refused path.
test_refusalMessages :: TestTree
test_refusalMessages =
  goldenTest "refusal-messages" . unlines $
    [ "$ " <> name <> ": mk " <> p <> "\n" <> mkFailure (graphOf nodes edges) p <> "\n"
    | (name, nodes, edges, p, Refuses _) <- designExamples
    ]
      <> [ "$ mk " <> p <> "\n" <> mkFailure (graphOf [] []) p <> "\n"
         | p <-
             [ "(a ++ b)/(c & d & e & f & g)",
               "(p & q)/(x/@ + w/@)/((c & y)/@/e & d)",
               "a & ~a",
               "*/a & */c",
               "*/(a & b)",
               "@1/a/@/(@ & b)/@",
               "(a & b)/(c & d)/(e & f)/(g & h)/(i & j)/(k & l)/(m & n)",
               "(a | b | c)/(d & e & f & g & h & i & j)",
               "(a ++ b) & (c ++ d) & (e ++ f) & (g ++ h) & (i ++ j) & (k ++ l) & (m ++ n) & (o ++ p) & (q ++ r)",
               "x/*/(a & b)",
               "(a & b)/*",
               "*/(a & b) & regex:\"^c$\"",
               "(x & y)/*/@",
               "((x & y)/* & z)/@",
               "i/(!{@1} & f)",
               "b/(c & !{@0})",
               "b/(c & !{@0}) ++ zz",
               "b/(c & !{@0}) & b/!{@0}",
               "a/b & (a & c)/@",
               "(a & b)/@ & (b & c)/@ & (c & a)/@",
               -- moving the union out does not bring it within the limit
               "(x ++ y)/(c & d)/(e & f)/(g & h)/(i & j)/(k & l)",
               "(a | b)/(c & d & e & f & g)",
               -- nor does keeping one side of the union
               "(a ++ b)/(c & d)/(e & f)/(g & h)/(i & j)/(k & l)/(m & n)",
               -- a union of nodes that was typed is a union (and one that a
               -- %targets(…) gave is not: below)
               "(%never ++ @1 ++ @2)/(c & d & e & f & g & h & i & j & k)",
               -- circles
               "c/~c & a/c",
               "x/(a & ~a)",
               -- the join would make the b after p and the one after q meet
               "(p & q)/b/(c & !{@0})",
               "p/b/(c & !{@0})",
               -- copies quoted alike
               "b/(c & !{@0} & d)",
               "b/(c & !{@0} & d) & b/!{@0}",
               "((((@/((*/(@ & !{@1}))/!{@1})) ++ @) ++ a) + @1)",
               -- steps typed more than once, and after #
               "*/(a & b) ++ */(c & d)",
               "c/(b & (!{@1, @3}/c))",
               "#x/(!{@1} & f)",
               -- a union of nodes that was typed
               "(@1 ++ @2)/(c & d & e & f & g & h & i & j & k)",
               -- each side alone is within the limit
               "(a1 & a2 & a3 & a4 & a5 & a6 & a7 & a8 & a9 & a10 & a11 & a12 & a13 & a14 & a15 & a16 & a17) | b1/b2/b3/b4/b5/b6/b7/b8/b9/b10/b11/b12/b13/b14/b15/b16/b17",
               -- a join after a join written before the copied step
               "(x & y)/@/b/(c & !{@0})",
               -- a step under two ~
               "~(~b)/(c & !{@0})",
               -- fewer copies in the circle than the product rule makes
               "b/(c & !{@1} & d & @0)",
               "(@0 & b) & ~b/(b & @0 & !{@1})"
             ]
         ]
      <> [ "$ mk %targets(…), which became " <> p <> "\n" <> refusedAs (withTargetsAt [[0]]) p <> "\n"
         | p <- ["(%never ++ @1 ++ @2)/(c & d & e & f & g & h & i & j & k)"]
         ]
      <> [ "$ tag " <> p <> " @0\n" <> tagFailure (graphOf [] []) p <> "\n"
         | -- the join that a refusal suggests is a path for tag to build
           p <- ["(a & b)/@ & a", "b/@7", "(* & a)/@", "*/(a & b)", "i/(!{@1} & f)"]
         ]

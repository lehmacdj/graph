module DAL.Log.MergeSpec where

import DAL.Log.Database hiding (writing)
import DAL.Log.Labels
import DAL.Log.LabelsSpec (labelFor)
import DAL.Log.Merge
import DAL.Log.Operation
import DAL.Log.ReplaySpec (logGivesTables)
import DAL.Log.Store
import DAL.SQLite.Database (Hlc (..), query, tagFromValues)
import Graph.Labels (MergePlan (..), Merging (..))
import Graph.SystemNodes.Shared
import Models.Edge
import Models.Label
import Models.NID
import MyPrelude hiding (empty, set)
import Utils.Testing

spec_merge :: Spec
spec_merge = do
  it "moves every edge to the first node by id, wherever the other one stood" $
    inGraph \g -> do
      writing g \tx ->
        traverse_
          (insertEdge tx)
          [Edge a l c, Edge c l b, Edge c b c, Edge a l b, Edge b b b]
      merge g [b, a]
      edgesNow g
        `shouldReturn` set [Edge a l c, Edge c l a, Edge c a c, Edge a l a, Edge a a a, redirect b a]
      -- so nothing is left of b but the stub
      reading g (`isReappeared` b) `shouldReturn` False
      -- capitals come before small letters: 35 ends in Z, and 36 in a
      (.survivor) <$> planned g [smallNID 36, smallNID 35] `shouldReturn` smallNID 35

  it "finds nothing new on a stub in a deletion of its data or a node tag" $ inGraph \g -> do
    writing g \tx -> setData tx b (inlineContent "b")
    merge g [a, b]
    map (.content) <$> reading g (`dataVersions` b) `shouldReturn` [Deleted]
    reading g (`isReappeared` b) `shouldReturn` False
    writing g \tx -> addNode tx b Nothing
    reading g (`isReappeared` b) `shouldReturn` False

  it "finds new data on a stub, a second redirect and a circle" $
    for_
      [ \tx -> setData tx b (inlineContent "new"),
        \tx -> insertEdge tx (redirect b c),
        \tx -> insertEdge tx (redirect a b)
      ]
      \edit' -> inGraph \g -> do
        merge g [a, b]
        reading g (`isReappeared` b) `shouldReturn` False
        writing g edit'
        reading g (`isReappeared` b) `shouldReturn` True

  it "makes a system node the survivor, and refuses two" $ inGraph \g -> do
    writing g \tx -> insertEdge tx (Edge nilNID l a)
    (.survivor) <$> planned g [a, mergedIntoNID] `shouldReturn` mergedIntoNID
    planned g [nilNID, labelsNID, a] `refusedAs` "(system-node)"
    writing g \tx -> setData tx a (inlineContent "x")
    planned g [nilNID, a] `refusedAs` "(system-node-data)"
    planning g (\m -> m {kept = Just a}) [nilNID, a] `refusedAs` "(system-node-data)"

  it "gives the survivor the data, or that of the node to keep" $ inGraph \g -> do
    writing g \tx -> do
      traverse_ (\n -> insertEdge tx (Edge n l c)) [a, b]
      setData tx b (inlineContent "b")
    merge g [a, b]
    reading g (`nodeData` a) `shouldReturn` HasData (inlineContent "b")
    reading g (`nodeData` b) `shouldReturn` NoData
    writing g \tx -> setData tx d (inlineContent "d")
    planned g [a, d] `refusedAs` "(merge-discards-data)"
    planning g (\m -> m {kept = Just c}) [a, c] `refusedAs` "(keep-without-data)"
    writing g \tx -> setData tx c (inlineContent "")
    writing g \tx -> setData tx c Deleted
    planning g (\m -> m {kept = Just c}) [a, c] `refusedAs` "(keep-without-data)"
    writing g \tx -> setData tx c (inlineContent "")
    empty <- planning g (\m -> m {kept = Just c}) [a, c]
    (empty.dataFrom, empty.discarded) `shouldBe` (Just c, [a])
    plan <- planning g (\m -> m {kept = Just d}) [a, d]
    (plan.survivor, plan.dataFrom, plan.discarded) `shouldBe` (a, Just d, [a])

  it "counts data as data whatever its size" $ inGraph \g -> do
    writing g \tx -> do
      setData tx a (inlineContent "a")
      setData tx b (inlineContent "")
      -- the size is wrong, and the file isn't on this device
      setData tx c (Content (contentHash "a file") 0 Nothing)
      setData tx d Deleted
      addNode tx l Nothing
    for_ [b, c] \n -> planned g [a, n] `refusedAs` "(merge-discards-data)"
    (.dataFrom) <$> planned g [b, l] `shouldReturn` Nothing
    (.dataFrom) <$> planned g [c, d, l] `shouldReturn` Nothing
    writing g \tx -> deleteNode tx a >> addNode tx a Nothing
    (.dataFrom) <$> planned g [a, b] `shouldReturn` Just b

  it "refuses data that is in conflict" $ inGraph \g -> do
    writing g \tx -> do
      setData tx a (inlineContent "1")
      setDataReplacing tx a [] (inlineContent "2")
      insertEdge tx (Edge b l b)
    planned g [a, b] `refusedAs` "(data-conflict)"
    for_ [a, b] \n -> planning g (\m -> m {kept = Just n}) [a, b] `refusedAs` "(data-conflict)"

  it "merges a plain label only into one with the same text" $ inGraph \g -> do
    label <- writing g \tx -> do
      label <- labelFor tx "label"
      for_ [a, b] \n -> insertEdge tx (membership n) >> setData tx n (inlineContent "twin")
      insertEdge tx (Edge c b c)
      insertEdge tx (Edge labelsNID b d)
      pure label
    planned g [a, label] `refusedAs` "(merge-plain-label)"
    planned g [a, c] `refusedAs` "(merge-plain-label)"
    planning g (\m -> m {kept = Just a}) [a, b] `refusedAs` "(keep-of-twins)"
    merge g [a, b]
    reading g (`labelsWithText` "twin") `shouldReturn` LabelsFound [a] [d]
    edges <- edgesNow g
    toList edges `shouldContain` [Edge c a c]
    toList edges `shouldNotContain` [membership b]
    -- a use that arrives later is moved by finishing the merge
    writing g \tx -> insertEdge tx (Edge d b d)
    reading g (`isReappeared` b) `shouldReturn` True
    merge g [a, b]
    reading g (`isReappeared` b) `shouldReturn` False
    toList <$> edgesNow g >>= (`shouldContain` [Edge d a d])

  it "gives the survivor what both semantic labels have" $ inGraph \g -> do
    let (nameOfA, nameOfB, description) = (smallNID 11, smallNID 12, smallNID 13)
    writing g \tx -> do
      for_ [(nameOfA, "Author"), (nameOfB, "Writer"), (description, "who wrote it")] \(n, text) ->
        setData tx n (inlineContent text)
      for_ [(a, "author"), (b, "writer")] \(n, text) -> do
        key <- labelFor tx text
        insertEdge tx (Edge labelsNID key n)
      traverse_
        (insertEdge tx)
        [ Edge a nameLabelNID nameOfA,
          Edge b nameLabelNID nameOfB,
          Edge b descriptionLabelNID description,
          Edge c a d,
          Edge d b c
        ]
    merge g [b, a]
    withTransaction g Reading id (`labelInfo` a)
      `shouldReturn` OtherLabel
        { names = setFromList [LabelText "Author", LabelText "Writer"],
          keys = setFromList [LabelText "author", LabelText "writer"],
          disputed = mempty
        }
    for_ ["author", "writer"] \text ->
      (.indexed) <$> reading g (`labelsWithText` text) `shouldReturn` [a]
    edges <- toList <$> edgesNow g
    [e.sink | e <- edges, e.source == a, e.transition == descriptionLabelNID] `shouldBe` [description]
    sort [(e.source, e.sink) | e <- edges, e.transition == a] `shouldBe` [(c, d), (d, c)]

  it "refuses a stub without what it was merged into, and settles a fork" $
    inGraph \g -> do
      writing g \tx -> do
        for_ [b, c] \n -> insertEdge tx (redirect d n)
        insertEdge tx (redirect c a)
        for_ [a, b] \n -> insertEdge tx (Edge n l n)
      planned g [d, l] `refusedAs` "(already-merged)"
      -- through c
      plan <- planned g [d, a]
      sort plan.dropped `shouldBe` [(d, b), (d, c)]
      merge g [d, a]
      reading g (`redirectsOf` d) `shouldReturn` [a]

  it "leads the stub of an earlier merge to the new survivor" $ inGraph \g -> do
    writing g \tx -> traverse_ (insertEdge tx) [Edge l l c, Edge l l b, Edge a l l]
    merge g [b, c]
    edgesNow g `shouldReturn` set [Edge l l b, Edge a l l, redirect c b]
    merge g [a, b]
    edgesNow g `shouldReturn` set [Edge l l a, Edge a l l, redirect c a, redirect b a]
    for_ [b, c] \n -> reading g (`isReappeared` n) `shouldReturn` False

  it "gives up a redirect of the survivor to a node outside the merge" $
    -- also where that leads back into the merge
    for_ [[], [redirect d b]] \more -> inGraph \g -> do
      writing g \tx -> traverse_ (insertEdge tx) ([redirect a b, redirect a d, Edge b l b] <> more)
      plan <- planned g [a, b]
      (plan.survivor, plan.dropped) `shouldBe` (a, [(a, d)])
      merge g [a, b]
      reading g (`redirectsOf` a) `shouldReturn` []
      reading g (`redirectsOf` b) `shouldReturn` [a]

  it "ends a circle at the node that survives" $ inGraph \g -> do
    writing g \tx -> traverse_ (insertEdge tx) [redirect a b, redirect b a, Edge b l b]
    merge g [a, b]
    edgesNow g `shouldReturn` set [redirect b a, Edge a l a]

  it "is as old as the oldest node" $ inGraph \g -> do
    let long = Hlc 1000 0
    writing g \tx -> addNode tx a Nothing >> addNode tx b (Just long)
    merge g [a, b]
    times <- reading g (`nodeTimes` a)
    (times >>= (.created)) `shouldBe` Just long

  it "takes the earliest time of several nodes, whether or not all have one" $ inGraph \g -> do
    withTransaction g Importing id \tx -> for_ [d, l] \n -> addNode tx n Nothing
    let createdOf n = (>>= (.created)) <$> reading g (`nodeTimes` n)
    merge g [d, l]
    createdOf d `shouldReturn` Nothing
    writing g \tx ->
      for_ [(a, 3000), (b, 2000), (c, 1000)] \(n, wall) -> addNode tx n (Just (Hlc wall 0))
    merge g [a, b, c, d]
    createdOf a `shouldReturn` Just (Hlc 1000 0)

  it "takes away every tag of an edge and of a node, as after the same edit on two devices" $
    inGraph \g -> do
      for_ [1, 2 :: Int] \_ -> writing g \tx -> do
        for_ [Edge b l c, Edge c b d] (insertEdge tx)
        addNode tx b Nothing
      merge g [a, b]
      edgesNow g `shouldReturn` set [Edge a l c, Edge c a d, redirect b a]
      reading g (\conn -> query conn "SELECT change FROM node WHERE n = ?" [nidValue b])
        `shouldReturn` []

  it "writes again what the survivor has, so that what another device does to it takes nothing away" $
    inGraph \g -> do
      let kept = Edge a l c
      writing g \tx -> do
        traverse_ (insertEdge tx) [kept, Edge b l c, redirect b a]
        for_ [(a, "a"), (b, "b")] \(n, bytes) -> setData tx n (inlineContent bytes)
      -- what the other device saw: nothing of the merge
      edgeSeen <- tagsOf g kept
      stubSeen <- tagsOf g (redirect b a)
      dataSeen <- map (.tag) <$> reading g (`dataVersions` a)
      plan <- planning g (\m -> m {kept = Just a}) [a, b]
      writing g (`mergeNodes` plan)
      writing g \tx -> do
        act tx (RemoveEdge kept edgeSeen)
        act tx (RemoveEdge (redirect b a) stubSeen)
        setDataReplacing tx a dataSeen (inlineContent "new")
      edgesNow g `shouldReturn` set [kept, redirect b a]
      reading g (`nodeData` a) >>= \case
        Conflict versions -> map (.content) versions `shouldBe` map inlineContent ["a", "new"]
        other -> expectationFailure (show other)

  it "finds a merged label by the index entries of its stub" $ inGraph \g -> do
    writing g \tx -> do
      insertEdge tx (Edge c a c)
      insertEdge tx (redirect b a)
      key <- labelFor tx "key"
      insertEdge tx (Edge labelsNID key b)
    (.indexed) <$> reading g (`labelsWithText` "key") `shouldReturn` [a]
  where
    (a, b, c, d, l) = (smallNID 1, smallNID 2, smallNID 3, smallNID 4, smallNID 9)
    set = setFromList :: [Edge NID] -> Set (Edge NID)
    redirect n = Edge n mergedIntoNID
    inGraph :: (LogGraph -> IO x) -> IO x
    inGraph test = withSystemTempDirectory "log-merge" \dir -> do
      createLogGraph dir
      withLogGraph "ge test" (pure ()) dir test <* logGivesTables dir
    writing g = withTransaction g Writing id
    reading g action = withTransaction g Reading id (action . connection)
    tagsOf g e = reading g \conn ->
      query
        conn
        "SELECT change, idx FROM edge WHERE s = ? AND l = ? AND o = ?"
        (map nidValue [e.source, e.transition, e.sink])
        >>= traverse tagFromValues
    planning g change nodes =
      withTransaction g Reading id \tx ->
        planMerge tx . change $
          Merging {nodes = setFromList nodes, kept = Nothing, describe = tshow, keeping = tshow}
    planned g = planning g id
    merge g nodes = planned g nodes >>= \plan -> writing g (`mergeNodes` plan)
    refusedAs action code =
      action `shouldThrow` \(e :: SomeException) -> code `isInfixOf` show e
    -- the edges that aren't between system nodes
    edgesNow g = reading g allEdges

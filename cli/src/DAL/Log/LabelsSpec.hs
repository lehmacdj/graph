module DAL.Log.LabelsSpec where

import DAL.Log.Blobs (blobPath)
import DAL.Log.Database hiding (writing)
import DAL.Log.Labels
import DAL.Log.Operation
import DAL.Log.ReplaySpec (logGivesTables)
import DAL.Log.Store
import DAL.Log.Versions (nodeContent)
import DAL.SQLite.Database (SQLData (..), execute, query)
import Graph.SystemNodes (memberLabelNID)
import Graph.SystemNodes.Shared
import Models.Edge
import Models.Label
import Models.NID
import MyPrelude hiding (over)
import System.Random (getStdRandom, uniform)
import Utils.Testing

spec_logLabels :: Spec
spec_logLabels = do
  it "adds the system nodes once" $ inGraph \g -> do
    reading g lacksSystemNodes `shouldReturn` True
    writing g ensureSystemNodes
    reading g lacksSystemNodes `shouldReturn` False
    writing g ensureSystemNodes
    operations g `shouldReturn` 1
    nodes <- reading g allNodes
    [n.name | n <- systemNodes, n.nid `notMember` nodes] `shouldBe` []
    -- a deleted one is repaired
    void $ writing g (`deleteNode` plainLabelsNID)
    reading g lacksSystemNodes `shouldReturn` True
    writing g ensureSystemNodes
    reading g lacksSystemNodes `shouldReturn` False

  it "leaves the text of a system node that has another one" $ inSystemGraph \g -> do
    tags <- maybe (fail "no label") pure (lookup "tags" hierarchyLabels)
    writing g \tx -> setData tx tags (inlineContent "edited")
    reading g lacksSystemNodes `shouldReturn` False
    writing g ensureSystemNodes
    reading g (`nodeData` tags) `shouldReturn` HasData (inlineContent "edited")

  it "creates a plain label once for a text, compared in NFC" $ inSystemGraph \g -> do
    n <- writing g (`labelFor` "caf\233")
    writing g (`labelFor` "cafe\769") `shouldReturn` n
    reading g (`labelsWithText` "cafe\769") `shouldReturn` LabelsFound [n] []
    info g n `shouldReturn` PlainLabel (setFromList [text "caf\233"])
    -- the creation of the system nodes, and one of the label
    operations g `shouldReturn` 2
    writing g (`labelFor` "a\0b")
      `shouldThrow` \(e :: SomeException) -> "label-with-nul" `isInfixOf` show e

  it "uses the plain labels of the hierarchy like any others" $ inSystemGraph \g -> do
    Just <$> writing g (`labelFor` "tags") `shouldReturn` lookup "tags" hierarchyLabels
    writing g \tx -> do
      insertEdge tx (Edge plainLabelsNID n1 n1)
      setData tx n1 (inlineContent "tags")
    writing g (`labelFor` "tags") `shouldReturn` n1

  it "knows a label as the transaction has changed it, or a part that failed" $ inSystemGraph \g ->
    writing g \tx -> do
      l <- labelFor tx "before"
      let known t = labelInfo tx l `shouldReturn` PlainLabel (setFromList [text t])
          change t = setData tx l (inlineContent t)
      known "before"
      change "after"
      known "after"
      withTransaction g Writing id (\_ -> change "undone" >> known "undone" >> fail "stop")
        `shouldThrow` \(_ :: IOException) -> True
      known "after"

  it "knows many labels as it knows each" $ inSystemGraph \g -> do
    plain <- writing g \tx -> for [1 .. 300 :: Int] (labelFor tx . tshow)
    storeBlobsFor g [encodeUtf8 (replicate 2000 'b' :: Text)]
    others <- writing g \tx -> do
      label : twice : lacking : long : _ <- pure plain
      insertEdge tx (Edge labelsNID label n1)
      insertEdge tx (Edge n1 nameLabelNID n2)
      setData tx n2 (inlineContent "a name")
      -- in conflict
      setDataReplacing tx twice [] (inlineContent "another text")
      setData tx lacking (Content (contentHash "missing") 2000 Nothing)
      setData tx long (Content (contentHash (replicate 2000 98)) 2000 Nothing)
      -- one without a text, a node that isn't a label, and none
      insertEdge tx (Edge plainLabelsNID n3 n3)
      addNode tx (smallNID 4) Nothing
      pure [n1, n3, smallNID 4, smallNID 5]
    let infos ns = withTransaction g Reading id (`labelInfos` setFromList ns)
    known <- infos (plain <> others)
    each <- for (plain <> others) \n -> (n,) <$> info g n
    known `shouldBe` mapFromList each
    let texts ns = [lookup n known | n <- ns]
        plainly = Just . PlainLabel . setFromList . map text
    texts (take 2 plain <> drop 298 plain)
      `shouldBe` map plainly [["1"], ["2", "another text"], ["299"], ["300"]]
    texts [n3, smallNID 5] `shouldBe` [plainly [], Just (OtherLabel mempty mempty mempty)]

  it "finds the labels of a node that may begin with a text, and few others" $ inSystemGraph \g -> do
    -- two texts that aren't in the database, and a label without one of its own
    let long = replicate 2000 'b' :: Text
        elsewhere text' = Content (contentHash (encodeUtf8 text')) 2000 Nothing
    storeBlobsFor g [encodeUtf8 long]
    unknown <- (n1 :) <$> writing g \tx -> for [long, "missing"] (labelWith tx . elsewhere)
    (items, accent, others) <- writing g \tx -> do
      items <- traverse (labelWith tx . inlineContent) ["item 1", "item 1", "a", "item 2"]
      for_ (drop 2 items & take 1) \l -> setDataReplacing tx l [] (inlineContent "item in conflict")
      accent <- labelFor tx "it\233"
      others <- (:) <$> labelFor tx "ite" <*> traverse (labelWith tx) [Deleted]
      for_ (unknown <> take 3 items <> [accent] <> others) \l -> insertEdge tx (Edge n3 l n2)
      for_ (drop 3 items) \l -> insertEdge tx (Edge n2 l n3)
      pure (items, accent, others)
    let beginning t = reading g \conn -> labelsBeginning conn t n3
    beginning "item" `shouldReturn` setFromList (unknown <> items)
    beginning "it\233" `shouldReturn` setFromList (accent : unknown)
    beginning "ite" `shouldReturn` setFromList (unknown <> items <> take 1 others)

  it "takes no text from bytes that aren't what their hash says" $ inSystemGraph \g -> do
    label <- writing g (`labelFor` "keep")
    let keep = contentHash "keep"
        bytesAre bytes = execute g.database "UPDATE data SET inline = ? WHERE hash = ?" [SQLBlob bytes, SQLBlob keep]
    bytesAre "drop"
    info g label >>= \case
      PlainLabel texts | [NotRead digest (AtFault why)] <- toList texts -> do
        digest `shouldBe` keep
        for_ ["`ge " <> pack g.directory <> " -e fsck`", "(inline-data-damaged "] \part ->
          why `shouldSatisfy` (part `isInfixOf`)
      other -> expectationFailure (show other)
    -- typed text finds it by its hash
    reading g (`labelsWithText` "keep") `shouldReturn` LabelsFound [label] []
    reading g (`labelsWithText` "drop") `shouldReturn` LabelsFound [] []
    bytesAre "keep"
    info g label `shouldReturn` PlainLabel (setFromList [text "keep"])

  it "reads a text that one version has here and another not" $ inSystemGraph \g -> do
    label <- writing g (`labelFor` "keep")
    let keep = contentHash "keep"
        bytesAre bytes =
          execute
            g.database
            "UPDATE data SET inline = ? WHERE hash = ? AND inline IS NOT NULL"
            [SQLBlob bytes, SQLBlob keep]
        isKnown = info g label `shouldReturn` PlainLabel (setFromList (map text ["keep", "other"]))
    writing g \tx -> do
      setDataReplacing tx label [] (inlineContent "other")
      setDataReplacing tx label [] (Content keep 4 Nothing)
    length <$> reading g (`dataVersions` label) `shouldReturn` 3
    isKnown
    -- the file gives it if the bytes in the database are damaged
    bytesAre "drop"
    unreadTexts . Label label <$> info g label >>= (`shouldSatisfy` (not . null))
    storeBlobsFor g ["keep"]
    isKnown
    bytesAre "keep"

  it "finds a label in conflict by either text" $ inSystemGraph \g -> do
    label <- writing g (`labelFor` "one")
    writing g \tx -> setDataReplacing tx label [] (inlineContent "other")
    for_ ["one", "other"] \t ->
      reading g (`labelsWithText` t) `shouldReturn` LabelsFound [label] []

  it "goes by the text that the user gives a system label" $ inSystemGraph \g -> do
    own <- maybe (fail "no label") pure (lookup "description" hierarchyLabels)
    let shown = shownText . Label descriptionLabelNID <$> info g descriptionLabelNID
    shown `shouldReturn` Just "description"
    writing g \tx -> setData tx own (inlineContent "note")
    shown `shouldReturn` Just "note"
    known <- info g descriptionLabelNID
    labelTexts (Label descriptionLabelNID known) `shouldBe` ["note", "note"]
    reading g (`labelsWithText` "note") `shouldReturn` LabelsFound [own] [descriptionLabelNID]
    -- the old text is one like any other, also once the graph is opened again
    writing g ensureSystemNodes
    reading g (`labelsWithText` "description") `shouldReturn` LabelsFound [] []
    new <- writing g (`labelFor` "description")
    new `shouldNotBe` own
    info g own `shouldReturn` PlainLabel (setFromList [text "note"])
    shown `shouldReturn` Just "note"
    -- with its own text among several, it goes by that
    writing g \tx -> insertEdge tx (Edge labelsNID new descriptionLabelNID)
    shown `shouldReturn` Just "description"

  it "uses the first of the plain labels with one text" $ inSystemGraph \g -> do
    writing g \tx -> for_ [n2, n1] \n -> do
      insertEdge tx (Edge plainLabelsNID n n)
      setData tx n (inlineContent "twin")
    -- data alone, or an edge to another node, makes no label
    writing g \tx -> do
      setData tx n3 (inlineContent "twin")
      insertEdge tx (Edge plainLabelsNID n3 n1)
    reading g (`labelsWithText` "twin") `shouldReturn` LabelsFound [n1, n2] []
    writing g (`labelFor` "twin") `shouldReturn` n1

  it "finds a label by its keys, and not by its names" $ inSystemGraph \g -> do
    key <- writing g \tx -> do
      insertEdge tx (Edge n1 nameLabelNID n2)
      setData tx n2 (inlineContent "Author")
      key <- labelFor tx "author"
      insertEdge tx (Edge labelsNID key n1)
      -- an entry for a plain label doesn't count
      other <- labelFor tx "other"
      insertEdge tx (Edge labelsNID key other)
      pure key
    reading g (`labelsWithText` "author") `shouldReturn` LabelsFound [key] [n1]
    reading g (`labelsWithText` "Author") `shouldReturn` LabelsFound [] []
    known <- info g n1
    known
      `shouldBe` OtherLabel
        { names = setFromList [text "Author"],
          keys = setFromList [text "author"],
          disputed = mempty
        }
    shownText (Label n1 known) `shouldBe` Just "Author"

  it "shows a label by its first name, or a renamed system label by its first key" $ inSystemGraph \g -> do
    own <- maybe (fail "no label") pure (lookup "description" hierarchyLabels)
    -- in code point order, which isn't that of UTF-16
    let (lower, higher) = ("\xfffd", "\x1f600")
        shown n = shownText . Label n <$> info g n
    writing g \tx -> do
      for_ [(n2, higher), (n3, lower)] \(n, t) -> do
        insertEdge tx (Edge n1 nameLabelNID n)
        setData tx n (inlineContent (encodeUtf8 t))
        key <- labelFor tx t
        insertEdge tx (Edge labelsNID key descriptionLabelNID)
      setData tx own (inlineContent (encodeUtf8 "\x1f601"))
    shown n1 `shouldReturn` Just lower
    shown descriptionLabelNID `shouldReturn` Just lower

  it "finds the system labels that are indexed" $ inSystemGraph \g -> do
    found <- reading g (`labelsWithText` "description")
    found.indexed `shouldBe` [descriptionLabelNID]
    (.indexed) <$> reading g (`labelsWithText` ".") `shouldReturn` []
    shownText . Label memberLabelNID <$> info g memberLabelNID `shouldReturn` Just "."

  it "tells a text that is missing from data that is no text" $ inSystemGraph \g -> do
    let missing = contentHash "missing"
    writing g \tx -> for_ [n1, n2, n3] \n -> insertEdge tx (Edge plainLabelsNID n n)
    writing g \tx -> do
      setData tx n1 (Content missing 2000 Nothing)
      setData tx n2 (inlineContent "\xff")
      setData tx n3 (inlineContent (encodeUtf8 "cafe\769"))
    info g n1
      `shouldReturn` PlainLabel
        ( singletonSet . NotRead missing . AtFault $
            "the data of "
              <> tshow n1
              <> " is missing: there is no file "
              <> pack (blobPath g.directory missing)
              <> " (blob-missing)"
        )
    -- the sync service can bring it
    execute g.database "UPDATE meta SET value = 'synced' WHERE key = 'mode'" []
    info g n1 `shouldReturn` PlainLabel (singletonSet (NotRead missing NotOnDevice))
    for_ [n2, n3] \n -> do
      info g n `shouldReturn` PlainLabel (singletonSet NotText)
    -- its hash is enough to find it
    reading g (`labelsWithText` "missing") `shouldReturn` LabelsFound [n1] []

  it "doesn't read a text over 64 KiB, and finds its label" $ inSystemGraph \g -> do
    let texts = [replicate size 'a' | size <- [65536, 65537]]
    storeBlobsFor g (map encodeUtf8 (toList texts))
    [longest, over] <- for texts \t -> writing g (`labelFor` t)
    shownText . Label longest <$> info g longest `shouldReturn` headMay texts
    known <- Label over <$> info g over
    shownText known `shouldBe` Nothing
    map snd (unreadTexts known) `shouldBe` [TooLong]
    (.plain) <$> reading g (`labelsWithText` replicate 65537 'a') `shouldReturn` [over]

  it "tells a long text from a damaged file that is long" $ inSystemGraph \g -> do
    let longText = replicate 70000 'a'
        ofSize size text' = Content (contentHash (encodeUtf8 text')) size Nothing
        reasons n = map snd . unreadTexts . Label n <$> info g n
        damage = replicate 70000 'b' :: Text
    storeBlobsFor g (map encodeUtf8 [longText, "short"])
    writing g \tx -> for_ [n1, n2] \n -> insertEdge tx (Edge plainLabelsNID n n)
    writing g \tx -> do
      -- also if the version gives a wrong size
      setData tx n1 (ofSize 2000 longText)
      setData tx n2 (ofSize 5 "short")
    writeFile (blobPath g.directory (contentHash "short")) (encodeUtf8 damage)
    reasons n1 `shouldReturn` [TooLong]
    reasons n2 >>= \case
      [AtFault why] -> why `shouldSatisfy` ("(blob-damaged " `isInfixOf`)
      other -> expectationFailure (show other)
    execute g.database "UPDATE meta SET value = 'synced' WHERE key = 'mode'" []
    reasons n1 `shouldReturn` [TooLong]
    reasons n2 `shouldReturn` [NotOnDevice]

  it "knows a long text that the transaction has set and that isn't stored yet" $ inSystemGraph \g -> do
    let long = replicate 2000 'a'
    known <- newIORef Nothing
    writing g (\tx -> labelFor tx long >>= labelInfo tx >>= writeIORef known . Just)
      `shouldThrow` \(BlobsNotStored blobs) -> toList blobs == [encodeUtf8 long]
    readIORef known `shouldReturn` Just (PlainLabel (singletonSet (text long)))

  it "goes by the hash of a file, also if its version gives another size" $ inSystemGraph \g -> do
    let long = replicate 2000 'a'
        content size = Content (contentHash (encodeUtf8 long)) size Nothing
    storeBlobsFor g [encodeUtf8 long]
    label <- writing g (`labelFor` "a label")
    writing g \tx -> setData tx label (content (2 ^ (40 :: Int)))
    shownText . Label label <$> info g label `shouldReturn` Just long
    withTransaction g Reading id (`nodeContent` label) `shouldReturn` content 2000

  it "says what a dry run would do, with the labels' texts" $ inSystemGraph \g -> do
    label <- writing g (`labelFor` "a label")
    withTransaction g Reading id (`describeAction` AddEdge (Edge n1 label n2))
      `shouldReturn` ("would add the edge " <> tshow n1 <> " -\"a label\"-> " <> tshow n2)

  it "counts the contents that a dry run would replace, as lists do" $ inSystemGraph \g -> do
    let alone content = writing g \tx -> ensureNode tx n1 >> act tx (SetData n1 content [])
        replacing = withTransaction g Reading id \tx -> do
          versions <- dataVersions (connection tx) n1
          describeAction tx (SetData n1 Deleted (map (.tag) versions))
    alone (inlineContent "a")
    alone (inlineContent "a")
    replacing `shouldReturn` ("would delete the data of " <> tshow n1)
    alone (inlineContent "b")
    replacing `shouldReturn` ("would delete the data of " <> tshow n1 <> ", replacing 2 versions")
  where
    n1 = smallNID 1
    n2 = smallNID 2
    n3 = smallNID 3
    text = LabelText
    inGraph test = withSystemTempDirectory "log-labels" \dir -> do
      createLogGraph dir
      withLogGraph "ge test" (pure ()) dir test <* logGivesTables dir
    inSystemGraph test = inGraph \g -> writing g ensureSystemNodes >> test g
    writing g = withTransaction g Writing id
    reading g action = withTransaction g Reading id (action . connection)
    info g n = withTransaction g Reading id (`labelInfo` n)
    operations g = reading g \conn ->
      query conn "SELECT count(*) FROM change" [] >>= \case
        [[SQLInteger count]] -> pure count
        other -> fail (show other)

-- | A new plain label with this for its text
labelWith :: Transaction -> Content -> IO NID
labelWith tx content = do
  n <- getStdRandom uniform
  insertEdge tx (Edge plainLabelsNID n n)
  n <$ setData tx n content

-- | 'plainLabelFor', with a random id if it is new
labelFor :: Transaction -> Text -> IO NID
labelFor tx = fmap fst . plainLabelFor tx (getStdRandom uniform)

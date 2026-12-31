-- | Labels as nodes, and the system nodes
-- (docs/storage-sync-next/labels-and-system-nodes.md), in a graph of the
-- design to build ("DAL.Log.Store").
--
-- What a label is, and its texts, are worked out from the graph at every
-- read. An index entry to a stub (a node that was merged into another) counts
-- for the node that survived.
module DAL.Log.Labels
  ( toNFC,

    -- * Finding labels
    LabelsFound (..),
    labelsWithText,
    labelsBeginning,

    -- * What is known of a label
    isPlainLabel,
    membership,
    labelInfo,
    labelInfos,
    labelsOfUnknownText,
    redirectsOf,

    -- * Writing
    plainLabelFor,
    composeLabelText,
    whyNoLabelText,
    longestShownText,
    ensureSystemNodes,
    lacksSystemNodes,

    -- * Dry runs
    describeAction,
  )
where

import DAL.Log.Blobs (BlobNotDownloaded (..), blobMissing, tryReadBlob)
import DAL.Log.Database
import DAL.Log.Operation
import DAL.Log.Store
import DAL.SQLite.Database (Connection, Mode (..), SQLData (..), Tag (..), query)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text.Normalize qualified as Normalize
import Error.UserError
import Graph.Stubs
import Graph.SystemNodes.Shared
import Graph.Versions (ContentHere (..))
import Models.Edge
import Models.Label
import Models.NID
import MyPrelude

-- | What typing a text finds
data LabelsFound = LabelsFound
  { -- | the plain labels with this text ("twins", which count as one label),
    -- by id
    plain :: [NID],
    -- | the other labels that the index has under it, by id
    indexed :: [NID]
  }
  deriving stock (Eq, Show, Generic)

-- | Every text of a label is written in NFC
toNFC :: Text -> Text
toNFC = Normalize.normalize Normalize.NFC

-- | The labels that this text finds. It is matched by its hash, so its labels
-- are found also when their text is not on this device.
labelsWithText :: Connection -> Text -> IO LabelsFound
labelsWithText conn text = do
  plain <-
    nids
      "SELECT DISTINCT d.n FROM data d WHERE d.hash = ?1 AND EXISTS\
      \ (SELECT 1 FROM edge e WHERE e.s = ?2 AND e.l = d.n AND e.o = d.n)"
      [SQLBlob (contentHash (encodeUtf8 (toNFC text))), nidValue plainLabelsNID]
  entries <- for plain \key ->
    nids
      "SELECT DISTINCT o FROM edge WHERE s = ? AND l = ?"
      [nidValue labelsNID, nidValue key]
  others <-
    traverse (survivingAs conn) (concat entries)
      >>= filterM (fmap not . isPlainLabel conn)
  pure LabelsFound {plain, indexed = toList (asSet (setFromList others))}
  where
    nids sql values = sort <$> (query conn sql values >>= traverse toNID . concat)

-- | The labels of the node's edges, without the plain ones of which every text
-- is in the database and begins otherwise ('LabelsBeginning'). Those are nearly
-- all of a node with many, so only SQLite looks at them.
labelsBeginning :: Connection -> Text -> NID -> IO (Set NID)
labelsBeginning conn text n =
  query
    conn
    "SELECT l FROM (SELECT DISTINCT l FROM edge WHERE s = ?1\
    \ UNION ALL SELECT DISTINCT l FROM edge WHERE o = ?1) w\
    \ WHERE NOT EXISTS (SELECT 1 FROM edge e WHERE e.s = ?2 AND e.l = w.l AND e.o = w.l)\
    \ OR EXISTS (SELECT 1 FROM data d WHERE d.n = w.l\
    \ AND ifnull(substr(d.inline, 1, length(?3)) = ?3, d.hash IS NOT NULL))"
    [nidValue n, nidValue plainLabelsNID, SQLBlob (encodeUtf8 text)]
    >>= fmap setFromList . traverse toNID . concat

-- | The nodes that this one was merged into
redirectsOf :: Connection -> NID -> IO [NID]
redirectsOf conn n =
  query
    conn
    "SELECT DISTINCT o FROM edge WHERE s = ?1 AND l = ?2 AND o <> ?1 ORDER BY o"
    [nidValue n, nidValue mergedIntoNID]
    >>= traverse toNID . concat

-- | The nodes that were merged into this one
redirectsTo :: Connection -> NID -> IO [NID]
redirectsTo conn n =
  query
    conn
    "SELECT DISTINCT s FROM edge WHERE o = ?1 AND l = ?2 AND s <> ?1"
    [nidValue n, nidValue mergedIntoNID]
    >>= traverse toNID . concat

-- | The node itself, or the survivor of a stub
survivingAs :: Connection -> NID -> IO NID
survivingAs conn n =
  survivorOf (redirectsOf conn) n >>= either throwIO pure . meantBy n

-- | Whether the node is a plain label: whether its membership edge is there
isPlainLabel :: Connection -> NID -> IO Bool
isPlainLabel conn n = member n <$> plainLabelsAmong conn (singletonSet n)

plainLabelsAmong :: Connection -> Set NID -> IO (Set NID)
plainLabelsAmong conn ns =
  query
    conn
    "SELECT e.l FROM json_each(?2) w\
    \ CROSS JOIN edge e ON e.s = ?1 AND e.l = w.value AND e.o = w.value"
    [nidValue plainLabelsNID, nidsValue ns]
    >>= fmap setFromList . traverse toNID . concat

membership :: NID -> Edge NID
membership n = Edge plainLabelsNID n n

-- | The bytes of the longest text that a label is shown by. A label's data can be
-- a file of any size.
longestShownText :: Int64
longestShownText = 64 * 1024

labelInfo :: Transaction -> NID -> IO LabelInfo
labelInfo tx n = (Map.! n) <$> labelInfos tx (singletonSet n)

-- | The labels of the node's edges for which 'hasUnknownText' holds, in a synced
-- graph: nothing can bring the text of another graph's label
labelsOfUnknownText :: Transaction -> NID -> IO (Set LabelRef)
labelsOfUnknownText tx n =
  rememberedMode tx >>= \case
    Local -> pure mempty
    Synced -> do
      withoutData <-
        query
          (connection tx)
          -- (several times faster for a node with many edges than one with OR)
          "SELECT l FROM edge WHERE s = ?1\
          \ AND NOT EXISTS (SELECT 1 FROM data d WHERE d.n = edge.l)\
          \ UNION SELECT l FROM edge WHERE o = ?1\
          \ AND NOT EXISTS (SELECT 1 FROM data d WHERE d.n = edge.l)"
          [nidValue n]
      -- (a damaged row beside what a command reads doesn't stop it)
      infos <- labelInfos tx (setFromList (mapMaybe validNID (concat withoutData)))
      pure $ setFromList [labelRef l | (l, info) <- mapToList infos, hasUnknownText (Label l info)]

-- | What is known of each of the labels. A node can have thousands, nearly all
-- of them plain, so what those need of the database is read for many at once.
-- Not for all: every version of their data is in memory then, and SQLite would
-- sort them in a file.
labelInfos :: Transaction -> Set NID -> IO (Map NID LabelInfo)
labelInfos tx ns =
  rememberingLabels tx ns \new ->
    fold <$> for (chunksOf 100 (toList new)) \chunk -> do
      plain <- plainLabelsAmong conn (setFromList chunk)
      versions <- dataVersionsOf conn plain
      fmap mapFromList . for chunk $ \n ->
        (n,)
          <$> if n `member` plain
            then PlainLabel <$> textsOf n (findWithDefault [] n versions)
            else otherLabel n
  where
    conn = connection tx
    otherLabel n = do
      nameNodes <-
        query
          conn
          "SELECT DISTINCT o FROM edge WHERE s = ? AND l = ?"
          [nidValue n, nidValue nameLabelNID]
          >>= traverse toNID . concat
      -- also the keys of what was merged into it
      stubs <- filterM (leadsTo n) . toList =<< everySurvivor (redirectsTo conn) n
      keyNodes <- foldMapM keysOf (n : stubs) >>= filterM (isPlainLabel conn)
      OtherLabel
        <$> foldMapM texts nameNodes
        <*> foldMapM texts keyNodes
        <*> (setFromList <$> filterM isDisputed nameNodes)
    foldMapM f = fmap concat . traverse f
    isDisputed node =
      nodeData conn node <&> \case
        Conflict _ -> True
        _ -> False
    leadsTo n stub = (== MergedInto n) <$> survivorOf (redirectsOf conn) stub
    keysOf node =
      query
        conn
        "SELECT DISTINCT l FROM edge WHERE o = ? AND s = ?"
        [nidValue node, nidValue labelsNID]
        >>= traverse toNID . concat
    texts node = dataVersions conn node >>= textsOf node
    textsOf node versions =
      -- (evaluated, so that no version is kept for it)
      (setFromList . catMaybes <$!!>)
        . traverse (textOf node)
        . NE.groupAllWith contentDigest
        $ bestFirst (map (.content) versions)
    -- of versions with the same content, one may have its text here, and
    -- another not
    textOf node (stored :| others) =
      readText node stored >>= \case
        Just (NotRead _ _) | next : rest <- others -> textOf node (next :| rest)
        text -> pure text
    readText node stored = do
      content <- withLengthOfIntactFile tx stored
      case content of
        Deleted -> pure Nothing
        Content digest size _
          | size > longestShownText -> pure (Just (NotRead digest TooLong))
          | otherwise ->
              contentHere (ContentReader id tryReadBlob) tx node content >>= \case
                Here bytes -> pure (Just (toText digest bytes))
                NotHere -> lost digest (blobMissing (graphDirectory tx) (BlobNotDownloaded node digest))
                Damaged e -> lost digest e
                NotReadable e -> pure (Just (NotRead digest (AtFault (tshow e))))
    -- the sync service can bring what a synced graph lacks
    lost digest e =
      rememberedMode tx <&> \mode ->
        Just . NotRead digest $ if mode == Synced then NotOnDevice else AtFault (tshow e)
    toText digest bytes
      | fromIntegral (length bytes) > longestShownText = NotRead digest TooLong
      | otherwise = case eitherDecodeUtf8 bytes of
          Right text | toNFC text == text -> LabelText text
          _ -> NotText

-- | The text of a label as it is stored: composed, as 'plainLabelFor' stores it.
-- Bytes that no composing makes a text that can be typed stay as they are.
composeLabelText :: ByteString -> ByteString
composeLabelText bytes = case eitherDecodeUtf8 bytes of
  Right text | '\0' `notElem` text -> encodeUtf8 (toNFC text)
  _ -> bytes

-- | Why no typed text finds a label with these bytes for its text, if none does
whyNoLabelText :: ByteString -> Maybe Text
whyNoLabelText bytes = case eitherDecodeUtf8 bytes of
  Left _ -> Just "it isn't UTF-8"
  Right text
    | '\0' `elem` text -> Just "it has the character U+0000 in it"
    | toNFC text /= text -> Just "its characters aren't composed as in typed text (NFC)"
    | otherwise -> Nothing

-- | The plain label for a text, for a new edge: the first one by id, and a new
-- one if there is none, whose id the action gives, and
-- whether it is new. To be called only when the edge is certain to be written.
plainLabelFor :: Transaction -> IO NID -> Text -> IO (NID, Bool)
plainLabelFor tx freshId typed = do
  when ('\0' `elem` text) . throwIO . OtherError $
    "a label can't have the character U+0000 in it (label-with-nul): "
      <> tshow text
  labelsWithText (connection tx) text >>= \found -> case found.plain of
    n : _ -> pure (n, False)
    [] -> do
      n <- newNode
      insertEdge tx (membership n)
      setBytes tx n (encodeUtf8 text)
      pure (n, True)
  where
    text = toNFC typed
    newNode = do
      n <- freshId
      taken <- nodeExists (connection tx) n
      if taken then newNode else pure n

-- | Make sure that the system nodes are there, with the edges, texts and index
-- entries that every graph has. What is there is left alone.
ensureSystemNodes :: Transaction -> IO ()
ensureSystemNodes tx = do
  for_ (mapToList hierarchyLabels) \(text, n) -> ensurePlainLabel tx n text
  traverse_ (ensureEdge tx) systemEdges
  for_ descriptions (uncurry (ensureText tx))

-- | Whether 'ensureSystemNodes' would add something
lacksSystemNodes :: Connection -> IO Bool
lacksSystemNodes conn =
  (||)
    <$> anyM (fmap not . edgeExists conn) (map membership labels <> systemEdges)
    <*> anyM (fmap null . dataVersions conn) (labels <> map fst descriptions)
  where
    labels = toList hierarchyLabels

ensurePlainLabel :: Transaction -> NID -> Text -> IO ()
ensurePlainLabel tx n text = ensureEdge tx (membership n) >> ensureText tx n text

-- | Set the node's data unless it has a version, also one that deletes it
ensureText :: Transaction -> NID -> Text -> IO ()
ensureText tx n text =
  whenM (null <$> dataVersions (connection tx) n) $
    setBytes tx n (encodeUtf8 text)

-- | The hierarchy, the index entries of the system labels, and their
-- descriptions
systemEdges :: [Edge NID]
systemEdges =
  [ Edge (systemNodeNamed parent) label n.nid
  | n <- systemNodes,
    Just parent <- [n.parent],
    Just label <- [lookup n.name hierarchyLabels]
  ]
    <> [ Edge labelsNID label n.nid
       | n <- systemNodes,
         n.isIndexed,
         Just label <- [lookup n.name hierarchyLabels]
       ]
    <> [ Edge n.nid descriptionLabelNID described
       | n <- systemNodes,
         Just (described, _) <- [n.description]
       ]

descriptions :: [(NID, Text)]
descriptions = mapMaybe (.description) systemNodes

-- | What a dry run says of an action that it would take
describeAction :: Transaction -> Action Tag -> IO Text
describeAction tx = \case
  AddEdge e -> ("would add the edge " <>) <$> describeEdge e
  RemoveEdge e _ -> ("would remove the edge " <>) <$> describeEdge e
  AddNode n _ _ -> pure $ "would add the node " <> tshow n
  RemoveNode n _ -> pure $ "would remove the node " <> tshow n
  SetData n (Content _ size _) replaced ->
    (("would set the data of " <> tshow n <> " (" <> tshow size <> " bytes)") <>)
      <$> replacing replaced
  SetData n Deleted replaced ->
    (("would delete the data of " <> tshow n) <>) <$> replacing replaced
  where
    -- versions with the same content are one to the user, as in a list
    replacing versions = do
      count <- if length versions > 1 then length . ordNub <$> traverse contentOf versions else pure 0
      pure if count > 1 then ", replacing " <> tshow count <> " versions" else ""
    -- by its hash. The tables have lost the version by now.
    contentOf tag@(Tag change i) =
      storedOperation (connection tx) change <&> \bytes ->
        case drop (fromIntegral i) . operationActions <$> bytes of
          Just (SetData _ content _ : _) -> Right (contentDigest content)
          -- this change wrote it
          _ -> Left tag
    describeEdge e = do
      label <- Label e.transition <$> labelInfo tx e.transition
      pure $
        tshow e.source
          <> " -"
          <> renderKnownLabel label
          <> "-> "
          <> tshow e.sink

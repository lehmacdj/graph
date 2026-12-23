-- | Labels as nodes, and the system nodes
-- (docs/storage-sync-next/labels-and-system-nodes.md), in a graph of the
-- design to build ("DAL.Log.Store").
--
-- What a label is, and its texts, are worked out from the graph at every
-- read. Stubs (nodes that were merged into another) aren't resolved yet.
module DAL.Log.Labels
  ( -- * Finding labels
    LabelsFound (..),
    labelsWithText,

    -- * What is known of a label
    LabelInfo (..),
    LabelText (..),
    TextContent (..),
    labelInfo,
    shownText,

    -- * Writing
    plainLabelFor,
    ensureSystemNodes,
    lacksSystemNodes,

    -- * Dry runs
    describeAction,
  )
where

import DAL.Log.Database
import DAL.Log.Operation
import DAL.Log.Store
import DAL.SQLite.Database (Connection, SQLData (..), query)
import Data.Text.Normalize qualified as Normalize
import Error.UserError
import Graph.SystemNodes.Shared
import Models.Edge
import Models.NID
import MyPrelude
import System.Random (getStdRandom, uniform)

-- | What typing a text finds
data LabelsFound = LabelsFound
  { -- | the plain labels with this text ("twins", which count as one label),
    -- by id
    plain :: [NID],
    -- | the other labels that the index has under it, by id
    indexed :: [NID]
  }
  deriving stock (Eq, Show, Generic)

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
  others <- filterM (fmap not . isPlainLabel conn) (concat entries)
  pure LabelsFound {plain, indexed = toList (asSet (setFromList others))}
  where
    nids sql values = sort <$> (query conn sql values >>= traverse toNID . concat)

-- | Whether the node is a plain label: whether its membership edge is there
isPlainLabel :: Connection -> NID -> IO Bool
isPlainLabel conn n = edgeExists conn (membership n)

membership :: NID -> Edge NID
membership n = Edge plainLabelsNID n n

data LabelInfo
  = -- | with its texts: several while its data is in conflict
    PlainLabel (Set LabelText)
  | -- | any other node, with its names, which are only for display, and its
    -- keys, by which the index finds it
    OtherLabel {names :: Set LabelText, keys :: Set LabelText}
  deriving stock (Eq, Ord, Show, Generic)

data LabelText = LabelText {hash :: ByteString, content :: TextContent}
  deriving stock (Eq, Ord, Show, Generic)

data TextContent
  = Text Text
  | -- | the data isn't UTF-8 in NFC, so it counts as no text
    NotText
  | -- | the data is a blob that is not on this device
    NotOnDevice
  deriving stock (Eq, Ord, Show, Generic)

labelInfo :: Transaction -> NID -> IO LabelInfo
labelInfo tx n =
  isPlainLabel conn n >>= \case
    True -> PlainLabel <$> texts n
    False -> do
      nameNodes <-
        query
          conn
          "SELECT DISTINCT o FROM edge WHERE s = ? AND l = ?"
          [nidValue n, nidValue nameLabelNID]
          >>= traverse toNID . concat
      keyNodes <-
        query
          conn
          "SELECT DISTINCT l FROM edge WHERE o = ? AND s = ?"
          [nidValue n, nidValue labelsNID]
          >>= traverse toNID . concat
          >>= filterM (isPlainLabel conn)
      OtherLabel <$> foldMapM texts nameNodes <*> foldMapM texts keyNodes
  where
    conn = connection tx
    foldMapM f = fmap concat . traverse f
    texts node = do
      versions <- dataVersions conn node
      setFromList . catMaybes <$> for versions \version ->
        case version.content of
          Deleted -> pure Nothing
          content@(Content digest _ _) ->
            Just . LabelText digest . maybe NotOnDevice toText
              <$> contentBytes tx content
    toText bytes = case eitherDecodeUtf8 bytes of
      Right text | toNFC text == text -> Text text
      _ -> NotText

-- | The text that a label is shown by, if one is known: of a system label the
-- one that this program has for it, of a plain label its text, and of any
-- other its first name, or else its first key
shownText :: NID -> LabelInfo -> Maybe Text
shownText n info = case info of
  PlainLabel texts -> firstText texts
  OtherLabel nameTexts keyTexts ->
    systemName <|> firstText nameTexts <|> firstText keyTexts
  where
    systemName = (.name) <$> find (\s -> s.isLabel && s.nid == n) systemNodes
    firstText texts = headMay (sort [text | LabelText _ (Text text) <- toList texts])

-- | The plain label for a text, for a new edge: the first one by id, and a new
-- one if there is none. To be called only when the edge is certain to be
-- written.
plainLabelFor :: Transaction -> Text -> IO NID
plainLabelFor tx typed = do
  when ('\0' `elem` text) . throwIO . OtherError $
    "a label can't have the character U+0000 in it (label-with-nul): "
      <> tshow text
  case lookup text hierarchyLabels of
    Just n -> ensurePlainLabel tx n text $> n
    Nothing ->
      labelsWithText (connection tx) text >>= \found -> case found.plain of
        n : _ -> pure n
        [] -> do
          n <- newNode
          insertEdge tx (membership n)
          setBytes tx n (encodeUtf8 text)
          pure n
  where
    text = toNFC typed
    newNode = do
      n <- getStdRandom uniform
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
    anyM f = fmap or . traverse f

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
describeAction :: Transaction -> Action -> IO Text
describeAction tx = \case
  AddEdge e -> ("would add the edge " <>) <$> describeEdge e
  RemoveEdge e _ -> ("would remove the edge " <>) <$> describeEdge e
  AddNode n _ -> pure $ "would add the node " <> tshow n
  RemoveNode n _ -> pure $ "would remove the node " <> tshow n
  SetData n (Content _ size _) _ ->
    pure $
      "would set the data of " <> tshow n <> " (" <> tshow size <> " bytes)"
  SetData n Deleted _ -> pure $ "would delete the data of " <> tshow n
  where
    describeEdge e = do
      text <- shownText e.transition <$> labelInfo tx e.transition
      pure $
        tshow e.source
          <> " -"
          <> maybe ("*@" <> tshow e.transition) tshow text
          <> "-> "
          <> tshow e.sink

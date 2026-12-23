-- | A graph of the design to build, read and changed in a transaction
-- ("DAL.Log.Database"), with the semantics of
-- docs/storage-sync-next/merge-semantics.md.
--
-- An add that the user asks for ('insertEdge', 'addNode') always adds, with a
-- fresh tag, so that it survives a concurrent removal. The other edits write
-- nothing when they would change nothing.
module DAL.Log.Store
  ( -- * Reading
    Place (..),
    NodeData (..),
    DataVersion (..),
    NodeTimes (..),
    nodeExists,
    nodeWithEdges,
    nodeConnects,
    nodesWithPrefix,
    nodesWithContent,
    allNodes,
    allEdges,
    edgesOf,
    edgeExists,
    dataVersions,
    nodeData,
    nodeContent,
    contentsInConflict,
    nodeTimes,
    contentBytes,
    nodeBytes,

    -- * Rows
    toNID,
    nidValue,

    -- * Changing
    insertEdge,
    ensureEdge,
    removeEdge,
    addNode,
    ensureNode,
    deleteNode,
    removeNodeTags,
    setData,
    restateData,
    setDataReplacing,
    setBytes,
    setHashedBytes,
  )
where

import DAL.Log.Blobs (BlobNotDownloaded (..), readBlob)
import DAL.Log.Database
import DAL.Log.Operation
import DAL.SQLite.CBOR (CBOR (CText))
import DAL.SQLite.Database
  ( Connection,
    Hlc (..),
    SQLData (..),
    Tag (..),
    execute,
    invalidDatabase,
    query,
    tagFromValues,
    tagValues,
  )
import DAL.SQLite.Operation (nid)
import Error.UserError
import Models.Connect
import Models.Edge
import Models.Label (Label (..), LabelRef, labelRef)
import Models.NID
import Models.Node
import MyPrelude
import Utils.Base62 (isBase62Char)

-- | The place of a node in an edge
data Place = AsSource | AsLabel | AsSink
  deriving stock (Eq, Show, Generic, Enum, Bounded)

-- | A current version of a node's data: one set-data that nothing replaced
data DataVersion = DataVersion
  { tag :: Tag,
    content :: Content,
    hlc :: Hlc
  }
  deriving stock (Eq, Show, Generic)

-- | What the current versions of a node's data amount to
data NodeData
  = NoData
  | -- | every current version has this content
    HasData Content
  | -- | the versions have different contents, and the user has to choose
    Conflict [DataVersion]
  deriving stock (Eq, Show, Generic)

-- | When a node was created and last changed, as far as the changes say
data NodeTimes = NodeTimes {created :: Maybe Hlc, modified :: Maybe Hlc}
  deriving stock (Eq, Show, Generic)

-- * Rows

nidValue :: NID -> SQLData
nidValue = SQLText . nidRepresentation

toNID :: SQLData -> IO NID
toNID = \case
  SQLText t | Right n <- nid (CText t) -> pure n
  other -> unexpected [other]

toEdge :: [SQLData] -> IO (Edge NID)
toEdge = \case
  [s, l, o] -> Edge <$> toNID s <*> toNID l <*> toNID o
  other -> unexpected other

edgeRow :: Edge NID -> [SQLData]
edgeRow e = map nidValue [e.source, e.transition, e.sink]

unexpected :: [SQLData] -> IO a
unexpected row = throwIO . invalidDatabase $ "it has an invalid row " <> tshow row

-- * Reading

nodeExists :: Connection -> NID -> IO Bool
nodeExists conn n
  | n == nilNID = pure True
  | otherwise =
      (== [[SQLInteger 1]])
        <$> query
          conn
          "SELECT EXISTS (SELECT 1 FROM node WHERE n = ?1)\
          \ OR EXISTS (SELECT 1 FROM edge WHERE s = ?1)\
          \ OR EXISTS (SELECT 1 FROM edge WHERE o = ?1)\
          \ OR EXISTS (SELECT 1 FROM edge WHERE l = ?1)\
          \ OR EXISTS (SELECT 1 FROM data WHERE n = ?1 AND hash IS NOT NULL)"
          [nidValue n]

-- | The node with all of its edges, if it is there
nodeWithEdges :: Connection -> NID -> IO (Maybe (Node LabelRef ()))
nodeWithEdges conn n = do
  incoming <- connects conn n In Nothing
  outgoing <- connects conn n Out Nothing
  exists <-
    if null incoming && null outgoing then nodeExists conn n else pure True
  pure $ justIfTrue exists (Node n incoming outgoing ())

-- | The node with only its edges in the direction, and of those only the ones
-- with one of the labels if labels are given, if it is there. No other edge of
-- the node is read.
nodeConnects ::
  Connection -> NID -> Direction -> Maybe (Set LabelRef) -> IO (Maybe (Node LabelRef ()))
nodeConnects conn n direction labels = do
  found <- connects conn n direction labels
  exists <- if null found then nodeExists conn n else pure True
  pure . justIfTrue exists $ case direction of
    Out -> Node n mempty found ()
    In -> Node n found mempty ()

connects ::
  Connection -> NID -> Direction -> Maybe (Set LabelRef) -> IO (Set (Connect LabelRef))
connects conn n direction = \case
  Nothing -> rows "" []
  Just labels -> concat <$> for (toList labels) \l -> rows " AND l = ?" [nidValue l.nid]
  where
    (near, far) = case direction of Out -> ("s", "o"); In -> ("o", "s")
    rows restriction values =
      query
        conn
        ("SELECT DISTINCT l, " <> far <> " FROM edge WHERE " <> near <> " = ?" <> restriction)
        (nidValue n : values)
        >>= fmap setFromList . traverse \case
          [l, other] -> Connect <$> (labelRef <$> toNID l) <*> toNID other
          other -> unexpected other

-- | The nodes whose id starts with these base 62 digits
nodesWithPrefix :: Connection -> Text -> IO [NID]
nodesWithPrefix conn prefix
  | not (all isBase62Char prefix) = pure []
  | otherwise = do
      found <-
        query
          conn
          "SELECT n FROM node WHERE n GLOB ?1\
          \ UNION SELECT s FROM edge WHERE s GLOB ?1\
          \ UNION SELECT o FROM edge WHERE o GLOB ?1\
          \ UNION SELECT l FROM edge WHERE l GLOB ?1\
          \ UNION SELECT n FROM data WHERE n GLOB ?1 AND hash IS NOT NULL"
          [SQLText (prefix <> "*")]
          >>= traverse toNID . concat
      pure . toList . asSet . setFromList $
        [nilNID | prefix `isPrefixOf` nidRepresentation nilNID] <> found

-- | The nodes whose data has a current version with this hash
nodesWithContent :: Connection -> ByteString -> IO (Set NID)
nodesWithContent conn digest =
  query conn "SELECT DISTINCT n FROM data WHERE hash = ?" [SQLBlob digest]
    >>= fmap setFromList . traverse toNID . concat

allNodes :: Connection -> IO (Set NID)
allNodes conn =
  query
    conn
    "SELECT n FROM node UNION SELECT s FROM edge UNION SELECT o FROM edge\
    \ UNION SELECT l FROM edge UNION SELECT n FROM data WHERE hash IS NOT NULL"
    []
    >>= fmap (insertSet nilNID . setFromList) . traverse toNID . concat

allEdges :: Connection -> IO (Set (Edge NID))
allEdges conn =
  query conn "SELECT DISTINCT s, l, o FROM edge" []
    >>= fmap setFromList . traverse toEdge

-- | The edges in which the node has this place
edgesOf :: Connection -> Place -> NID -> IO [Edge NID]
edgesOf conn place n =
  query conn ("SELECT DISTINCT s, l, o FROM edge WHERE " <> column <> " = ?") [nidValue n]
    >>= traverse toEdge
  where
    column = case place of
      AsSource -> "s"
      AsLabel -> "l"
      AsSink -> "o"

edgeExists :: Connection -> Edge NID -> IO Bool
edgeExists conn e = not . null <$> edgeTags conn e

edgeTags :: Connection -> Edge NID -> IO [Tag]
edgeTags conn e =
  query conn "SELECT device, seq, idx FROM edge WHERE s = ? AND l = ? AND o = ?" (edgeRow e)
    >>= traverse tagFromValues

dataVersions :: Connection -> NID -> IO [DataVersion]
dataVersions conn n =
  query
    conn
    "SELECT hash, size, inline, hlc_wall, hlc_counter, device, seq, idx\
    \ FROM data WHERE n = ? ORDER BY device, seq, idx"
    [nidValue n]
    >>= traverse \case
      digest : size : inline : SQLInteger wall : SQLInteger counter : tagRow -> do
        tag <- tagFromValues tagRow
        content <- case (digest, size, inline) of
          (SQLNull, _, _) -> pure Deleted
          (SQLBlob d, SQLInteger s, SQLNull) -> pure (Content d s Nothing)
          (SQLBlob d, SQLInteger s, SQLBlob bytes) -> pure (Content d s (Just bytes))
          _ -> unexpected [digest, size, inline]
        pure DataVersion {hlc = Hlc wall counter, ..}
      other -> unexpected other

nodeData :: Connection -> NID -> IO NodeData
nodeData conn n = valueOf <$> dataVersions conn n

-- | Versions with the same content are one value, and only one of them may
-- carry it
valueOf :: [DataVersion] -> NodeData
valueOf versions
  | length (asSet (setFromList (map (contentDigest . (.content)) versions))) > 1 =
      Conflict versions
  | otherwise = case sortOn (not . isInline) (map (.content) versions) of
      content@Content {} : _ -> HasData content
      _ -> NoData
  where
    isInline = \case
      Content _ _ (Just _) -> True
      _ -> False

contentDigest :: Content -> Maybe ByteString
contentDigest = \case
  Deleted -> Nothing
  Content digest _ _ -> Just digest

-- | The node's times, if a change touched it
nodeTimes :: Connection -> NID -> IO (Maybe NodeTimes)
nodeTimes conn n =
  query
    conn
    "SELECT created_wall, created_counter, modified_wall, modified_counter\
    \ FROM node_time WHERE n = ?"
    [nidValue n]
    >>= \case
      [] -> pure Nothing
      [[a, b, c, d]] -> Just <$> (NodeTimes <$> time a b <*> time c d)
      other -> unexpected (concat other)
  where
    time (SQLInteger wall) (SQLInteger counter) = pure (Just (Hlc wall counter))
    time SQLNull SQLNull = pure Nothing
    time a b = unexpected [a, b]

-- | The content, unless it is a blob that is not on this device
contentBytes :: Transaction -> Content -> IO (Maybe ByteString)
contentBytes tx = \case
  Deleted -> pure Nothing
  Content _ _ (Just bytes) -> pure (Just bytes)
  Content digest _ Nothing ->
    pendingBlob tx digest >>= \case
      Just bytes -> pure (Just bytes)
      Nothing -> readBlob (graphDirectory tx) digest

-- | The node's data, if it has data. This fails with 'BlobNotDownloaded' if
-- that is not on this device, and if the data is in conflict.
nodeBytes :: Transaction -> NID -> IO (Maybe ByteString)
nodeBytes tx n =
  nodeContent (connection tx) n >>= \case
    Deleted -> pure Nothing
    content -> do
      bytes <- contentBytes tx content
      Just <$> maybe (throwIO (notHere content)) pure bytes
  where
    notHere content = BlobNotDownloaded n (fromMaybe "" (contentDigest content))

-- | What the node's data is, which may not be on this device. This fails if
-- the data is in conflict.
nodeContent :: Connection -> NID -> IO Content
nodeContent conn n =
  nodeData conn n >>= \case
    NoData -> pure Deleted
    HasData content -> pure content
    Conflict versions ->
      throwIO . OtherError $
        "the data of "
          <> tshow n
          <> " has "
          <> tshow (length versions)
          <> " versions that were written at the same time; choose one of them"
          <> " (data-conflict)"

-- | How many different contents the node's data is in conflict between, 0 if it
-- is not in conflict
contentsInConflict :: Connection -> NID -> IO Int
contentsInConflict conn n =
  nodeData conn n <&> \case
    Conflict versions ->
      length . asSet . setFromList $ map (contentDigest . (.content)) versions
    _ -> 0

-- * Changing

-- | Add an action to the change and apply it to the tables, as every device
-- applies it
act :: Transaction -> Action -> IO ()
act tx whole = for_ (divideAction whole) \action -> do
  (tag, hlc@(Hlc wall counter)) <- record tx action
  let insert table columns values =
        unlessM (isKilled tag) $
          execute
            conn
            ( "INSERT INTO "
                <> table
                <> " (device, seq, idx, "
                <> columns
                <> ") VALUES ("
                <> intercalate ", " ("?" <$ (tagValues tag <> values))
                <> ")"
            )
            (tagValues tag <> values)
      -- the time of a change that isn't an import counts for its nodes
      time = justIfTrue (not (isImporting tx)) hlc
      -- not the label
      touchEnds e = for_ [e.source, e.sink] \n -> touch n Nothing time
  case action of
    AddEdge e -> do
      insert "edge" "s, l, o" (edgeRow e)
      touchEnds e
    RemoveEdge e removed -> do
      traverse_ kill removed
      touchEnds e
    AddNode n given -> do
      insert "node" "n" [nidValue n]
      let created = min hlc <$> given
      touch n (created <|> time) (time <|> created)
    RemoveNode n removed -> do
      traverse_ kill removed
      touch n Nothing time
    SetData n content replaces -> do
      traverse_ kill replaces
      insert "data" "n, hash, size, inline, hlc_wall, hlc_counter" $
        [nidValue n]
          <> case content of
            Deleted -> [SQLNull, SQLNull, SQLNull]
            Content digest size inline ->
              [SQLBlob digest, SQLInteger size, maybe SQLNull SQLBlob inline]
          <> [SQLInteger wall, SQLInteger counter]
      touch n Nothing time
  where
    conn = connection tx
    isKilled tag =
      not . null
        <$> query
          conn
          "SELECT 1 FROM tombstone WHERE device = ? AND seq = ? AND idx = ?"
          (tagValues tag)
    -- wherever the tag is
    kill tag = do
      for_ ["edge", "node", "data"] \table ->
        execute
          conn
          ("DELETE FROM " <> table <> " WHERE device = ? AND seq = ? AND idx = ?")
          (tagValues tag)
      execute
        conn
        "INSERT OR IGNORE INTO tombstone (device, seq, idx) VALUES (?, ?, ?)"
        (tagValues tag)
    -- move the creation time back and the modification time on, as far as
    -- these say; the node gets a row also when they say nothing
    touch n created modified = do
      old <- nodeTimes conn n
      let earlier = maybe id (\t -> Just . maybe t (min t)) created
          later = maybe id (\t -> Just . maybe t (max t)) modified
          new =
            NodeTimes
              { created = earlier (old >>= (.created)),
                modified = later (old >>= (.modified))
              }
      when (old /= Just new) $
        execute conn "INSERT OR REPLACE INTO node_time VALUES (?, ?, ?, ?, ?)" $
          nidValue n : concatMap timeValues [new.created, new.modified]
    timeValues = \case
      Nothing -> [SQLNull, SQLNull]
      Just (Hlc w k) -> [SQLInteger w, SQLInteger k]

-- | Add the edge, also if it is there. A source or sink that isn't there is
-- added too, so that it stays when the edge is removed.
insertEdge :: Transaction -> Edge NID -> IO ()
insertEdge tx e = do
  ensureNode tx e.source
  ensureNode tx e.sink
  act tx (AddEdge e)

-- | Make sure that the edge is there
ensureEdge :: Transaction -> Edge NID -> IO ()
ensureEdge tx e = whenM (null <$> edgeTags (connection tx) e) (insertEdge tx e)

removeEdge :: Transaction -> Edge NID -> IO ()
removeEdge tx e = do
  tags <- edgeTags (connection tx) e
  unless (null tags) $ act tx (RemoveEdge e tags)

-- | Add the node, also if it is there, with its creation time if it is older
-- than this change
addNode :: Transaction -> NID -> Maybe Hlc -> IO ()
addNode tx n created = act tx (AddNode n created)

-- | Make sure that the node is there
ensureNode :: Transaction -> NID -> IO ()
ensureNode tx n = unlessM (nodeExists (connection tx) n) (addNode tx n Nothing)

-- | Remove the node, if it is there, with every edge that it is part of, also
-- as the label. Data that it has is deleted with a version of its own, so
-- that a concurrent edit of it becomes a conflict.
deleteNode :: Transaction -> NID -> IO ()
deleteNode tx n = whenM (nodeExists conn n) do
  for_ [minBound .. maxBound] \place ->
    edgesOf conn place n >>= traverse_ (removeEdge tx)
  removeNodeTags tx n
  versions <- dataVersions conn n
  when (any ((/= Deleted) . (.content)) versions) $
    act tx (SetData n Deleted (map (.tag) versions))
  where
    conn = connection tx

-- | Remove what says that the node is there by itself. It stays as long as it
-- has an edge or data.
removeNodeTags :: Transaction -> NID -> IO ()
removeNodeTags tx n = do
  tags <-
    query (connection tx) "SELECT device, seq, idx FROM node WHERE n = ?" [nidValue n]
      >>= traverse tagFromValues
  unless (null tags) $ act tx (RemoveNode n tags)

-- | Set or delete the node's data, replacing every current version. A blob
-- must be stored already. Writes nothing if the node has this content and
-- isn't in conflict.
setData :: Transaction -> NID -> Content -> IO ()
setData tx n content = do
  versions <- dataVersions (connection tx) n
  setDataReplacing tx n (map (.tag) versions) content

-- | 'setData', but replacing only these versions, which the user saw before
-- the change began: a version that arrived since then stays, and the node is
-- in conflict
setDataReplacing :: Transaction -> NID -> [Tag] -> Content -> IO ()
setDataReplacing tx n seen content = do
  current <- nodeData (connection tx) n
  let isSame = case current of
        NoData -> content == Deleted
        HasData old -> contentDigest old == contentDigest content
        Conflict _ -> False
  unless isSame do
    when (content /= Deleted) $ ensureNode tx n
    act tx (SetData n content seen)

-- | 'setData', but written also if the node has this content, so that it is in
-- conflict with what another device sets at the same time
restateData :: Transaction -> NID -> Content -> IO ()
restateData tx n content = do
  versions <- dataVersions (connection tx) n
  act tx (SetData n content (map (.tag) versions))

-- | 'setData' to these bytes. More than 1 KiB are a blob: if it isn't stored,
-- the transaction fails with 'BlobsNotStored' at its end, to run again once
-- it is.
setBytes :: Transaction -> NID -> ByteString -> IO ()
setBytes tx n bytes = setHashedBytes tx n (contentHash bytes) bytes

-- | 'setBytes', given the hash of the bytes too
setHashedBytes :: Transaction -> NID -> ByteString -> ByteString -> IO ()
setHashedBytes tx n digest bytes
  | length bytes <= 1024 = setData tx n (inlineContent bytes)
  | otherwise = do
      keepPendingBlob tx digest bytes
      setData tx n (Content digest (fromIntegral (length bytes)) Nothing)

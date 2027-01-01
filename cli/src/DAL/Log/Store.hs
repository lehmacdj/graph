-- | A graph of the design to build, read and changed in a transaction
-- ("DAL.Log.Database"), with the semantics of
-- docs/storage-sync/merge-semantics.md.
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
    dataVersionsOf,
    nodeData,
    contentDigest,
    nodeTimes,
    ContentReader (..),
    tryContent,
    contentHere,
    bestFirst,
    withLengthOfIntactFile,

    -- * Rows
    toNID,
    validNID,
    nidValue,
    nidsValue,

    -- * Changing
    applyAction,
    insertEdge,
    ensureEdge,
    removeEdge,
    addNode,
    addImportedNode,
    ensureNode,
    deleteNode,
    removeNodeTags,
    setData,
    restateData,
    setDataReplacing,
    setBytes,
    setBytesOrFileReplacing,
    setHashedBytes,
    setStoredFile,

    -- * Tests
    act,
  )
where

import DAL.Log.Blobs (BlobNotDownloaded (..), blobDamaged, blobGone, blobLength, fileContent, hashHex, tryStreamBlob)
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
    shownValue,
    tagFromValues,
    tagValues,
  )
import DAL.SQLite.Operation (nid)
import Data.List.NonEmpty qualified as NE
import Error.UserError
import Graph.Versions (ContentHere (..))
import Models.Connect
import Models.Edge
import Models.FileData
import Models.Label (Label (..), LabelRef, labelRef)
import Models.NID
import Models.Node
import MyPrelude
import Utils.Base62 (isBase62Char)
import Utils.PrintedCommand (shellCommand, shellWord)

-- | The place of a node in an edge
data Place = AsSource | AsLabel | AsSink
  deriving stock (Eq, Show, Generic, Enum, Bounded)

-- | A current version of a node's data: one set-data that nothing replaced
data DataVersion = DataVersion
  { tag :: Tag,
    content :: Content,
    -- | when it was written, and by which device
    hlc :: Hlc,
    device :: ByteString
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

-- | Several nodes as one parameter, whose values @json_each@ gives. Ids have no
-- character that JSON escapes.
nidsValue :: Set NID -> SQLData
nidsValue ns =
  SQLText $ "[" <> intercalate "," ["\"" <> nidRepresentation n <> "\"" | n <- toList ns] <> "]"

toNID :: SQLData -> IO NID
toNID value = maybe (unexpected [value]) pure (validNID value)

validNID :: SQLData -> Maybe NID
validNID = \case
  SQLText t | Right n <- nid (CText t) -> Just n
  _ -> Nothing

toEdge :: [SQLData] -> IO (Edge NID)
toEdge = \case
  [s, l, o] -> Edge <$> toNID s <*> toNID l <*> toNID o
  other -> unexpected other

edgeRow :: Edge NID -> [SQLData]
edgeRow e = map nidValue [e.source, e.transition, e.sink]

unexpected :: [SQLData] -> IO a
unexpected row = throwIO . invalidDatabase $ "it has an invalid row: " <> intercalate ", " (map shownValue row)

-- * Reading

-- | Whether the node is there. If only an edge says so, that must be a valid
-- one, since commands go by the answer.
nodeExists :: Connection -> NID -> IO Bool
nodeExists conn n
  | n == nilNID = pure True
  | otherwise =
      query
        conn
        "SELECT EXISTS (SELECT 1 FROM node WHERE n = ?1)\
        \ OR EXISTS (SELECT 1 FROM data WHERE n = ?1 AND hash IS NOT NULL)"
        [nidValue n]
        >>= \case
          [[SQLInteger 1]] -> pure True
          _ ->
            query
              conn
              "SELECT s, l, o FROM edge WHERE s = ?1\
              \ UNION ALL SELECT s, l, o FROM edge WHERE o = ?1\
              \ UNION ALL SELECT s, l, o FROM edge WHERE l = ?1 LIMIT 1"
              [nidValue n]
              >>= fmap (not . null) . traverse toEdge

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
  Just labels
    | null labels -> pure mempty
    | otherwise ->
        rows " AND l IN (SELECT value FROM json_each(?))" [nidsValue (mapSet (.nid) labels)]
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
  query conn "SELECT change, idx FROM edge WHERE s = ? AND l = ? AND o = ?" (edgeRow e)
    >>= traverse tagFromValues

-- | The current versions of the node's data, in the order of their changes, which
-- is the same on every device
dataVersions :: Connection -> NID -> IO [DataVersion]
dataVersions conn n = findWithDefault [] n <$> dataVersionsOf conn (singletonSet n)

-- | 'dataVersions' of each of the nodes that has some, by one statement
dataVersionsOf :: Connection -> Set NID -> IO (Map NID [DataVersion])
dataVersionsOf conn ns =
  -- (a cross join keeps this order in every version of SQLite)
  query
    conn
    "SELECT d.n, d.hash, d.size, d.inline, c.hlc_wall, c.hlc_counter, c.device, d.change, d.idx\
    \ FROM json_each(?) w CROSS JOIN data d ON d.n = w.value CROSS JOIN change c ON c.n = d.change\
    \ ORDER BY d.n, c.hlc_wall, c.hlc_counter, c.id, d.idx"
    [nidsValue ns]
    >>= fmap mapFromList . traverse ofNode . NE.groupWith (take 1)
  where
    ofNode = \case
      rows@((node : _) :| _) -> (,) <$> toNID node <*> traverse version (toList rows)
      row :| _ -> unexpected row
    version = \case
      _ : digest : size : inline : SQLInteger wall : SQLInteger counter : SQLBlob device : tagRow -> do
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
  | otherwise = case bestFirst (map (.content) versions) of
      content@Content {} : _ -> HasData content
      _ -> NoData

-- | One version of a content may have it inline and another not, and the bytes of
-- one may be damaged ('tryContent'). Damaged ones come before a file, which
-- may be missing: a rebuild brings back the bytes, unless a version without them
-- replaced theirs.
bestFirst :: [Content] -> [Content]
bestFirst = \case
  contents@(_ : _ : _) -> sortOn rank contents
  -- (nothing to choose, so nothing to hash)
  contents -> contents
  where
    rank = \case
      Content digest _ (Just bytes)
        | contentHash bytes == digest -> 0 :: Int
        | otherwise -> 1
      _ -> 2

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

-- | What to make of a content that is on this device
data ContentReader a = ContentReader
  { ofBytes :: ByteString -> a,
    -- | given the graph's directory and the hash, as for 'tryReadBlob'
    ofBlob :: FilePath -> ByteString -> IO (Either UserError (Maybe a))
  }

-- | The content, unless it is a blob that is not on this device, or the error of
-- a file that can't be read or of bytes in the database that aren't the content
tryContent :: ContentReader a -> Transaction -> Content -> IO (Either UserError (Maybe a))
tryContent reader tx = \case
  Deleted -> pure (Right Nothing)
  Content digest _ (Just bytes)
    | contentHash bytes == digest -> pure (Right (Just (reader.ofBytes bytes)))
    | otherwise -> pure (Left (inlineDataDamaged tx digest))
  Content digest _ Nothing ->
    pendingBlob tx digest >>= \case
      Just bytes -> pure (Right (Just (reader.ofBytes bytes)))
      Nothing -> reader.ofBlob (graphDirectory tx) digest

inlineDataDamaged :: Transaction -> ByteString -> UserError
inlineDataDamaged tx digest =
  OtherError $
    "the graph's database has other bytes than their hash says; "
      <> shellCommand ("ge " <> shellWord (pack (graphDirectory tx)) <> " -e fsck")
      <> " checks the graph, and says what helps (inline-data-damaged "
      <> hashHex digest
      <> ")"

-- | What this device has of a content of the node's data. An error that isn't
-- about the file still fails ('tryReadBlob').
contentHere :: ContentReader a -> Transaction -> NID -> Content -> IO (ContentHere a)
contentHere reader tx n content =
  tryContent reader tx content >>= \case
    Left e -> pure (NotReadable (OtherError ("the data of " <> tshow n <> ": " <> tshow e)))
    Right (Just found) -> pure (Here found)
    Right Nothing -> case content of
      Content digest _ Nothing -> do
        isThere <- isJust <$> blobLength dir digest
        pure (if isThere then Damaged (blobDamaged dir (BlobNotDownloaded n digest)) else NotHere)
      _ -> pure NotHere
  where
    dir = graphDirectory tx

-- | The content with the length of its file, if that is here. The size that a
-- change gives can be wrong, and only the hash decides which file is right: so a
-- file of another length is read, since a damaged one would give a wrong size to
-- whatever copies the content.
withLengthOfIntactFile :: Transaction -> Content -> IO Content
withLengthOfIntactFile tx = \case
  Content digest size Nothing -> do
    -- (reading the content says why the file can't be read)
    actual <- lengthUnless size digest `catch` \(_ :: UserError) -> pure Nothing
    pure (Content digest (fromMaybe size actual) Nothing)
  content -> pure content
  where
    dir = graphDirectory tx
    lengthUnless size digest =
      blobLength dir digest >>= \case
        Just actual
          | actual /= size ->
              either throwIO (pure . fmap (.size)) =<< tryStreamBlob dir digest (\_ -> pure ())
        _ -> pure Nothing

-- * Changing

-- | Add an action to the change and apply it to the tables
act :: Transaction -> Action Tag -> IO ()
act tx whole = do
  checkTags (connection tx) whole
  case whole of
    -- of another node or version, whose data is damaged
    SetData _ (Content digest _ (Just bytes)) _
      | contentHash bytes /= digest -> throwIO (inlineDataDamaged tx digest)
    _ -> pure ()
  record tx whole >>= traverse_ \(tag, hlc, action) ->
    applyAction (connection tx) (isImporting tx) tag hlc action

-- | Refuse to write an action that lists a tag of another fact that is live, or
-- of a change that isn't applied here. Every device would kill that tag, so a
-- bug could delete something unrelated. A tag that is no longer live passes,
-- since a user may save over a version that was replaced meanwhile.
checkTags :: Connection -> Action Tag -> IO ()
checkTags conn action = void $ for action \tag ->
  query
    conn
    "SELECT EXISTS (SELECT 1 FROM edge\
    \     WHERE change = ?1 AND idx = ?2 AND (s, l, o) IS NOT (?3, ?4, ?5))\
    \   OR EXISTS (SELECT 1 FROM node WHERE change = ?1 AND idx = ?2 AND n IS NOT ?6)\
    \   OR EXISTS (SELECT 1 FROM data WHERE change = ?1 AND idx = ?2 AND n IS NOT ?7)\
    \ FROM change WHERE n = ?1 AND state = 3"
    (tagValues tag <> fact)
    >>= \case
      [[SQLInteger 0]] -> pure ()
      [] -> refuse tag "it lists a tag of a change that isn't applied here"
      _ -> refuse tag "it would remove something that it doesn't name"
  where
    -- the edge, the node or the node's data that the action names
    fact = case action of
      RemoveEdge e _ -> edgeRow e <> [SQLNull, SQLNull]
      RemoveNode n _ -> [SQLNull, SQLNull, SQLNull, nidValue n, SQLNull]
      SetData n _ _ -> [SQLNull, SQLNull, SQLNull, SQLNull, nidValue n]
      _ -> [] -- it lists no tags
    refuse :: Tag -> Text -> IO ()
    refuse tag why =
      throwIO . OtherError $
        "ge made this change wrongly, so it wasn't saved: "
          <> why
          <> "; this is a bug (wrote-wrong-tag: "
          <> tshow tag
          <> ")"

-- | Apply an action with this tag, of an operation with this time (which may
-- be an import), to the tables, as every device applies it
applyAction :: Connection -> Bool -> Tag -> Hlc -> Action Tag -> IO ()
applyAction conn isImport tag hlc action = do
  let insert table columns values =
        unlessM isKilled $
          execute
            conn
            ( "INSERT INTO "
                <> table
                <> " (change, idx, "
                <> columns
                <> ") VALUES ("
                <> intercalate ", " ("?" <$ (tagValues tag <> values))
                <> ")"
            )
            (tagValues tag <> values)
      -- the time of a change that isn't an import counts for its nodes
      time = justIfTrue (not isImport) hlc
      -- not the label
      touchEnds e = for_ [e.source, e.sink] \n -> touch n Nothing time
  case action of
    AddEdge e -> do
      insert "edge" "s, l, o" (edgeRow e)
      touchEnds e
    RemoveEdge e removed -> do
      traverse_ kill removed
      touchEnds e
    AddNode n given _ -> do
      insert "node" "n" [nidValue n]
      let created = min hlc <$> given
      touch n (created <|> time) (time <|> created)
    RemoveNode n removed -> do
      traverse_ kill removed
      touch n Nothing time
    SetData n content replaces -> do
      traverse_ kill replaces
      insert "data" "n, hash, size, inline" $
        [nidValue n]
          <> case content of
            Deleted -> [SQLNull, SQLNull, SQLNull]
            Content digest size inline ->
              [SQLBlob digest, SQLInteger size, maybe SQLNull SQLBlob inline]
      touch n Nothing time
  where
    isKilled =
      not . null
        <$> query
          conn
          "SELECT 1 FROM tombstone WHERE change = ? AND idx = ?"
          (tagValues tag)
    -- wherever the tag is. One of a change that isn't applied yet leaves a
    -- tombstone, which keeps it from being added later.
    kill killed = do
      for_ ["edge", "node", "data"] \table ->
        execute
          conn
          ("DELETE FROM " <> table <> " WHERE change = ? AND idx = ?")
          (tagValues killed)
      execute
        conn
        "INSERT OR IGNORE INTO tombstone (change, idx) SELECT ?1, ?2\
        \ WHERE NOT EXISTS (SELECT 1 FROM change WHERE n = ?1 AND state IN (3, 4))"
        (tagValues killed)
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
      when (old /= Just new)
        $ execute conn "INSERT OR REPLACE INTO node_time VALUES (?, ?, ?, ?, ?)"
        $ nidValue n : concatMap timeValues [new.created, new.modified]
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
addNode tx n created = act tx (AddNode n created Nothing)

-- | Add the node, with when the file or folder that it is imported from was
-- created and modified
addImportedNode :: Transaction -> NID -> Maybe Int64 -> Maybe Int64 -> IO ()
addImportedNode tx n created modified =
  act tx (AddNode n ((`Hlc` 0) <$> created) modified)

-- | Make sure that the node is there
ensureNode :: Transaction -> NID -> IO ()
ensureNode tx n = unlessM (nodeExists (connection tx) n) (addNode tx n Nothing)

-- | Remove the node, if it is there, with every edge that it is part of, also
-- as the label. Data that it has is deleted with a version of its own, so
-- that a concurrent edit of it becomes a conflict. Returns how many edges it
-- removed, or 'Nothing' if the node wasn't there.
deleteNode :: Transaction -> NID -> IO (Maybe Int)
deleteNode tx n =
  nodeExists conn n >>= \case
    False -> pure Nothing
    True -> do
      -- a loop is gone by the time that its second place is looked up
      removed <- for [minBound .. maxBound] \place -> do
        edges <- edgesOf conn place n
        length edges <$ traverse_ (removeEdge tx) edges
      removeNodeTags tx n
      versions <- dataVersions conn n
      when (any ((/= Deleted) . (.content)) versions) $
        act tx (SetData n Deleted (map (.tag) versions))
      pure (Just (sum removed))
  where
    conn = connection tx

-- | Remove what says that the node is there by itself. It stays as long as it
-- has an edge or data.
removeNodeTags :: Transaction -> NID -> IO ()
removeNodeTags tx n = do
  tags <-
    query (connection tx) "SELECT change, idx FROM node WHERE n = ?" [nidValue n]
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
setHashedBytes tx n digest bytes = contentOfBytes tx digest bytes >>= setData tx n

-- | 'setData' to a blob that was stored before the transaction ('filesToImport')
setStoredFile :: Transaction -> NID -> FileData -> IO ()
setStoredFile tx n file = contentOfStoredFile tx file >>= setData tx n

contentOfStoredFile :: Transaction -> FileData -> IO Content
contentOfStoredFile tx file = do
  isStored <- isStoredBlob tx file.digest
  unless (isStored || isDryRun tx)
    . throwIO
    $ blobGone (graphDirectory tx) file.digest
  pure (fileContent file)

-- | 'setBytes' or 'setStoredFile', but replacing only these versions, as
-- 'setDataReplacing' does
setBytesOrFileReplacing ::
  Transaction -> NID -> [Tag] -> Either ByteString FileData -> IO ()
setBytesOrFileReplacing tx n seen new =
  either (\bytes -> contentOfBytes tx (contentHash bytes) bytes) (contentOfStoredFile tx) new
    >>= setDataReplacing tx n seen

-- | Content for the transaction to set, of which it keeps the bytes if they are
-- a blob
contentOfBytes :: Transaction -> ByteString -> ByteString -> IO Content
contentOfBytes tx digest bytes
  | length bytes <= 1024 = pure (inlineContent bytes)
  | otherwise = do
      keepPendingBlob tx digest bytes
      pure (Content digest (fromIntegral (length bytes)) Nothing)

-- | The graph as a SQLite graph's tables hold it (docs/storage-sync.md),
-- read and changed in a transaction.
--
-- Edges and nodes are live tags: an edge is there while it has one, and a
-- node is there if it is the origin, has one, is an endpoint of an edge, or
-- has data. A node that a change needs (an endpoint of an edge that is
-- added, a node whose data is set) is added if it isn't there, so that it
-- stays, as the nodes of node files do.
-- Every change is an action of the transaction's operation
-- ('recordAction'). Inserting an edge is an add that the user asked for, so
-- it always adds a tag of its own, also of an edge that is there: the edge
-- then survives a concurrent removal that did not see this add
-- (docs/storage-sync.md, "Explicit adds always add"). What only makes sure
-- that something is there changes nothing that is: adding a node that is
-- there ('touchNode', which is also how an edge's endpoints and a node whose
-- data is set are added), setting the data that a node has, and removing
-- what isn't there.
module DAL.SQLite.Store
  ( nodeExists,
    nodeMetadata,
    nodeWithEdges,
    allNodes,
    touchNode,
    deleteNode,
    insertEdge,
    deleteEdge,
    nodeData,
    storedData,
    setNodeData,
    setHashedData,
    setStoredData,
    storeBlob,
    removeUnreferencedBlobs,
    nodesWithPrefix,
    allEdges,
    nodesWithData,
    BlobNotDownloaded (..),
    blobNotOnDevice,
    blobDamaged,
    reAddEverything,
  )
where

import DAL.SQLite.Blobs
import DAL.SQLite.Database
import Error.UserError
import Models.Connect
import Models.Edge
import Models.NID
import Models.Node
import MyPrelude
import System.Directory (doesFileExist, removeFile)
import Utils.Base62 (isBase62Char)

conn :: Transaction -> Connection
conn tx = tx.graph.connection

-- | A node id as the database holds it
toNID :: Text -> IO NID
toNID t
  | length t == nidDigits && all isBase62Char t = pure (unsafeNID t)
  | otherwise =
      throwIO . invalidDatabase $ "it has an invalid node id " <> tshow t

nidText :: NID -> Text
nidText = nidRepresentation

-- | The column of a row that holds a node id
nidValue :: NID -> SQLData
nidValue = SQLText . nidText

toEdge :: [SQLData] -> IO (Edge Text)
toEdge = \case
  [SQLText s, SQLText l, SQLText o] -> Edge <$> toNID s <*> pure l <*> toNID o
  other -> unexpected other

edgeRow :: Edge Text -> [SQLData]
edgeRow e = [nidValue e.source, SQLText e.transition, nidValue e.sink]

-- | A connection: a node id and a label
toConnect :: [SQLData] -> IO (Connect Text)
toConnect = \case
  [SQLText l, SQLText n] -> Connect l <$> toNID n
  other -> unexpected other

toNIDValue :: [SQLData] -> IO NID
toNIDValue = \case
  [SQLText n] -> toNID n
  other -> unexpected other

isTrue :: [[SQLData]] -> Bool
isTrue = (== [[SQLInteger 1]])

unexpected :: [SQLData] -> IO a
unexpected row = throwIO . invalidDatabase $ "it has an invalid row " <> tshow row

nodeExists :: Transaction -> NID -> IO Bool
nodeExists tx nid
  | nid == nilNID = pure True
  | otherwise =
      isTrue
        <$> query
          (conn tx)
          "SELECT EXISTS (SELECT 1 FROM node WHERE n = ?1)\
          \ OR EXISTS (SELECT 1 FROM edge WHERE s = ?1)\
          \ OR EXISTS (SELECT 1 FROM edge WHERE o = ?1)\
          \ OR EXISTS (SELECT 1 FROM data WHERE n = ?1 AND hash IS NOT NULL)"
          [nidValue nid]

-- | The node with its edges, if it is there
nodeMetadata :: Transaction -> NID -> IO (Maybe (Node Text ()))
nodeMetadata tx nid = do
  outgoing <-
    query (conn tx) "SELECT DISTINCT l, o FROM edge WHERE s = ?" [nidValue nid]
      >>= traverse toConnect
  -- through the index on (o, l, s)
  incoming <-
    query (conn tx) "SELECT DISTINCT l, s FROM edge WHERE o = ?" [nidValue nid]
      >>= traverse toConnect
  exists <-
    if null outgoing && null incoming then nodeExists tx nid else pure True
  pure $
    justIfTrue exists $
      Node nid (setFromList incoming) (setFromList outgoing) ()

-- | The node with only its edges in the direction, and of those only the
-- ones with the label if one is given, if it is there: through the indexes
-- on (s, l, o) and (o, l, s), reading no other edge of the node
nodeWithEdges :: Transaction -> NID -> Direction -> Maybe Text -> IO (Maybe (Node Text ()))
nodeWithEdges tx nid direction label = do
  connects <-
    setFromList <$> case (direction, label) of
      (Out, Nothing) ->
        query (conn tx) "SELECT DISTINCT l, o FROM edge WHERE s = ?" [nidValue nid]
          >>= traverse toConnect
      (In, Nothing) ->
        query (conn tx) "SELECT DISTINCT l, s FROM edge WHERE o = ?" [nidValue nid]
          >>= traverse toConnect
      (Out, Just l) ->
        query
          (conn tx)
          "SELECT DISTINCT o FROM edge WHERE s = ? AND l = ?"
          [nidValue nid, SQLText l]
          >>= traverse (fmap (Connect l) . toNIDValue)
      (In, Just l) ->
        query
          (conn tx)
          "SELECT DISTINCT s FROM edge WHERE o = ? AND l = ?"
          [nidValue nid, SQLText l]
          >>= traverse (fmap (Connect l) . toNIDValue)
  exists <- if null connects then nodeExists tx nid else pure True
  pure . justIfTrue exists $ case direction of
    Out -> Node nid mempty connects ()
    In -> Node nid connects mempty ()

allNodes :: Transaction -> IO (Set NID)
allNodes tx =
  query
    (conn tx)
    "SELECT n FROM node UNION SELECT s FROM edge UNION SELECT o FROM edge\
    \ UNION SELECT n FROM data WHERE hash IS NOT NULL"
    []
    >>= fmap (insertSet nilNID . setFromList) . traverse toNIDValue

-- | Every edge of the graph
allEdges :: Transaction -> IO (Set (Edge Text))
allEdges tx =
  query (conn tx) "SELECT DISTINCT s, l, o FROM edge" []
    >>= fmap setFromList . traverse toEdge

-- | The nodes whose id starts with these base 62 digits
nodesWithPrefix :: Transaction -> Text -> IO [NID]
nodesWithPrefix tx prefix
  | not (all isBase62Char prefix) = pure []
  | otherwise = do
      found <-
        query
          (conn tx)
          "SELECT n FROM node WHERE n GLOB ?1\
          \ UNION SELECT s FROM edge WHERE s GLOB ?1\
          \ UNION SELECT o FROM edge WHERE o GLOB ?1\
          \ UNION SELECT n FROM data WHERE n GLOB ?1 AND hash IS NOT NULL"
          [SQLText (prefix <> "*")]
          >>= traverse toNIDValue
      pure . toList . asSet . setFromList $
        [nilNID | prefix `isPrefixOf` nidText nilNID] <> found

-- | Add the node unless it is there
touchNode :: Transaction -> NID -> IO ()
touchNode tx nid = unlessM (nodeExists tx nid) (addNodeTag tx nid)

-- | Add a tag of the node
addNodeTag :: Transaction -> NID -> IO ()
addNodeTag tx nid = do
  (tag, _) <- recordAction tx (AddNode nid)
  execute (conn tx) "INSERT INTO node (device, seq, idx, n) VALUES (?, ?, ?, ?)" $
    tagValues tag <> [nidValue nid]

-- | Add a tag of the edge, also if it is there. Its endpoints are added
-- first if they aren't there, so that they stay when the edge is removed,
-- as the nodes of node files do.
insertEdge :: Transaction -> Edge Text -> IO ()
insertEdge tx e = do
  when ('\0' `elem` e.transition) . throwIO . OtherError $
    "a label can't have the character U+0000 in it (label-with-nul): "
      <> tshow e.transition
  touchNode tx e.source
  touchNode tx e.sink
  addEdgeTag tx e

-- | Add a tag of the edge
addEdgeTag :: Transaction -> Edge Text -> IO ()
addEdgeTag tx e = do
  (tag, _) <- recordAction tx (AddEdge e)
  execute
    (conn tx)
    "INSERT INTO edge (device, seq, idx, s, l, o) VALUES (?, ?, ?, ?, ?, ?)"
    (tagValues tag <> edgeRow e)

-- | Remove the edge: all of its tags, which are kept as tombstones
deleteEdge :: Transaction -> Edge Text -> IO ()
deleteEdge tx e = do
  tags <-
    query
      (conn tx)
      "SELECT device, seq, idx FROM edge WHERE s = ? AND l = ? AND o = ?"
      (edgeRow e)
      >>= traverse tagFromValues
  unless (null tags) do
    _ <- recordAction tx (RemoveEdge e tags)
    execute (conn tx) "DELETE FROM edge WHERE s = ? AND l = ? AND o = ?" (edgeRow e)
    tombstones tx tags

tombstones :: Transaction -> [Tag] -> IO ()
tombstones tx =
  traverse_ $
    execute
      (conn tx)
      "INSERT OR IGNORE INTO tombstone (device, seq, idx) VALUES (?, ?, ?)"
      . tagValues

-- | Remove the node: its edges, its tags and its data
deleteNode :: Transaction -> NID -> IO ()
deleteNode tx nid = do
  incident <-
    query
      (conn tx)
      "SELECT s, l, o FROM edge WHERE s = ?1 UNION SELECT s, l, o FROM edge WHERE o = ?1"
      [nidValue nid]
  traverse_ (deleteEdge tx <=< toEdge) incident
  tags <-
    query (conn tx) "SELECT device, seq, idx FROM node WHERE n = ?" [nidValue nid]
      >>= traverse tagFromValues
  unless (null tags) do
    _ <- recordAction tx (RemoveNode nid tags)
    execute (conn tx) "DELETE FROM node WHERE n = ?" [nidValue nid]
    tombstones tx tags
  setNodeData tx nid Nothing

-- | The hash and the size of the node's data, if it has data
storedData :: Transaction -> NID -> IO (Maybe (BlobHash, Int64))
storedData tx nid =
  query
    (conn tx)
    "SELECT hash, size FROM data WHERE n = ? AND hash IS NOT NULL"
    [nidValue nid]
    >>= \case
      [[SQLBlob digest, SQLInteger size]] -> pure (Just (digest, size))
      [] -> pure Nothing
      other -> unexpected (concat other)

-- | The node's data, if it has data. Fails with 'BlobNotDownloaded' if its
-- blob is not on this device.
nodeData :: Transaction -> NID -> IO (Maybe ByteString)
nodeData tx nid =
  storedData tx nid >>= traverse \(digest, _) -> do
    content <-
      pendingBlob tx digest >>= \case
        Just content -> pure (Just content)
        Nothing -> readBlob tx.graph.directory digest
    content `onNothing` throwIO (BlobNotDownloaded nid digest)

-- | The data of the node is a blob that is not on this device (a synced
-- device downloads it from the sync engine)
data BlobNotDownloaded = BlobNotDownloaded NID BlobHash
  deriving stock (Eq, Show, Generic)

instance Exception BlobNotDownloaded where
  displayException = show . blobNotOnDevice

blobNotOnDevice :: BlobNotDownloaded -> UserError
blobNotOnDevice (BlobNotDownloaded nid digest) =
  OtherError $
    "the data of "
      <> tshow nid
      <> " is not on this device (blob-not-downloaded "
      <> hashHex digest
      <> ")"

-- | What 'BlobNotDownloaded' is when the graph in this directory has a file
-- for the blob that doesn't hold it: damage, which only another device can
-- repair (a synced device has the sync engine download the blob again)
blobDamaged :: FilePath -> BlobNotDownloaded -> UserError
blobDamaged graphDir (BlobNotDownloaded nid digest) =
  OtherError $
    "the data of "
      <> tshow nid
      <> " is damaged on this device: "
      <> pack (blobPath graphDir digest)
      <> " doesn't hold what its name says (blob-damaged "
      <> hashHex digest
      <> ")"

-- | Store a blob of the graph, given with its hash, unless this program
-- stored it, or found it stored, and its file is there ('writeBlob').
-- Whether it wrote its file: false if the blob was there.
storeBlob :: SQLiteGraph -> BlobHash -> ByteString -> IO Bool
storeBlob g digest content =
  storedHere g digest >>= \case
    True -> pure False
    False -> do
      wrote <- writeBlob g.directory digest content
      modifyIORef' g.storedBlobs (insertSet digest)
      pure wrote

-- | Remove the files of the blobs with these hashes that no data refers
-- to: what a program stored for a transaction that then failed, which were
-- not there before. While this program holds the database for writing, so
-- that no other one commits data that refers to one of them meanwhile: one
-- that stored a blob, or found it stored, looks for its file in the
-- transaction that refers to it ('storedHere'), and stores it again if it
-- is gone.
removeUnreferencedBlobs :: SQLiteGraph -> [BlobHash] -> IO ()
removeUnreferencedBlobs g digests =
  unless (null digests) . holdingForWriting g $ \connection ->
    for_ digests \digest -> do
      referenced <-
        isTrue
          <$> query
            connection
            "SELECT EXISTS (SELECT 1 FROM data WHERE hash = ?)"
            [SQLBlob digest]
      unless referenced do
        modifyIORef' g.storedBlobs (deleteSet digest)
        removeFile (blobPath g.directory digest) `catch` \e ->
          unless (isDoesNotExistError e) (throwIO e)

-- | Whether the blob is stored in the graph's directory: one that this
-- program stored, or found stored, is if its file is there, and is not
-- read again; another one is if its file holds it
blobIsStored :: SQLiteGraph -> BlobHash -> IO Bool
blobIsStored g digest =
  storedHere g digest >>= \case
    True -> pure True
    False -> do
      found <- isJust <$> readBlob g.directory digest
      when found $ modifyIORef' g.storedBlobs (insertSet digest)
      pure found

storedHere :: SQLiteGraph -> BlobHash -> IO Bool
storedHere g digest =
  readIORef g.storedBlobs >>= \stored ->
    if digest `member` stored
      then doesFileExist (blobPath g.directory digest)
      else pure False

-- | Set the node's data, or remove it, unless that is what it has. A blob
-- that is not stored is kept with the transaction, which then stores it
-- before it commits ('BlobsNotStored').
setNodeData :: Transaction -> NID -> Maybe ByteString -> IO ()
setNodeData tx nid = \case
  Nothing -> setStoredData tx nid Nothing
  Just content -> setHashedData tx nid (blobHash content) content

-- | Set the node's data, given with its blob's hash (computed before the
-- transaction, which would hold up other writers while it hashes), unless
-- that is what it has ('setNodeData')
setHashedData :: Transaction -> NID -> BlobHash -> ByteString -> IO ()
setHashedData tx nid digest content = do
  old <- storedData tx nid
  unless (fmap fst old == Just digest) do
    stored <-
      if tx.graph.dryRun then pure False else blobIsStored tx.graph digest
    unless stored $ keepPendingBlob tx digest content
    setStoredData tx nid (Just (digest, fromIntegral (length content)))

-- | Set the node's data to the blob with this hash and size, which is
-- stored (or kept with the transaction), or remove it, unless that is what
-- it has
setStoredData :: Transaction -> NID -> Maybe (BlobHash, Int64) -> IO ()
setStoredData tx nid new = do
  old <- storedData tx nid
  case new of
    Nothing -> when (isJust old) (setDataRow tx nid Nothing)
    Just (digest, size) ->
      unless (fmap fst old == Just digest) do
        -- a node that has data is there, as one that was added
        touchNode tx nid
        setDataRow tx nid (Just (digest, size))

-- | Set the node's data to the blob with this hash and size, or to none
setDataRow :: Transaction -> NID -> Maybe (BlobHash, Int64) -> IO ()
setDataRow tx nid value = do
  (Tag device _ position, Hlc wall counter) <-
    recordAction tx (SetData nid value)
  execute
    (conn tx)
    "INSERT OR REPLACE INTO data\
    \ (n, hash, size, hlc_wall, hlc_counter, device, idx)\
    \ VALUES (?, ?, ?, ?, ?, ?, ?)"
    [ nidValue nid,
      maybe SQLNull (SQLBlob . fst) value,
      maybe SQLNull (SQLInteger . snd) value,
      SQLInteger wall,
      SQLInteger counter,
      SQLBlob device,
      SQLInteger position
    ]

-- | The nodes that have data, in order
nodesWithData :: Transaction -> IO [NID]
nodesWithData tx =
  query (conn tx) "SELECT n FROM data WHERE hash IS NOT NULL ORDER BY n" []
    >>= traverse toNIDValue

-- | Add every node, edge and data value again, as actions of the
-- transaction's operation, after removing every tag that they had and every
-- tombstone: what switching a graph to synced does (docs/storage-sync.md,
-- "Modes"), so that every fact is backed by an operation. How many nodes,
-- edges and data values it added.
reAddEverything :: Transaction -> IO (Int, Int, Int)
reAddEverything tx = do
  nodes <-
    query (conn tx) "SELECT DISTINCT n FROM node ORDER BY n" []
      >>= traverse toNIDValue
  edges <-
    query (conn tx) "SELECT DISTINCT s, l, o FROM edge ORDER BY s, l, o" []
      >>= traverse toEdge
  values <-
    query
      (conn tx)
      "SELECT n, hash, size FROM data WHERE hash IS NOT NULL ORDER BY n"
      []
      >>= traverse \case
        [SQLText n, SQLBlob digest, SQLInteger size] ->
          (,(digest, size)) <$> toNID n
        other -> unexpected other
  executeScript
    (conn tx)
    "DELETE FROM edge; DELETE FROM node; DELETE FROM tombstone; DELETE FROM data"
  for_ nodes (addNodeTag tx)
  for_ edges (addEdgeTag tx)
  for_ values \(nid, value) -> setDataRow tx nid (Just value)
  pure (length nodes, length edges, length values)

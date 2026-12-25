-- | What a graph holds, for tests: as text, for golden files, and as a value
-- in which a SQLite graph can be compared with a graph of node files.
module DAL.DumpGraph
  ( dumpGraph,
    Contents (..),
    nodeFilesContents,
    sqliteContents,
    sqliteGraphFromNodeFiles,
  )
where

import DAL.Log.Blobs
import DAL.Log.Database
import DAL.Log.Labels
import DAL.Log.Store qualified as Store
import DAL.Log.Versions (nodeBytes)
import DAL.Serialization
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Graph.SystemNodes
import Graph.SystemNodes.Shared
  ( descriptionLabelNID,
    fixedNodes,
    labelsNID,
    plainLabelsNID,
  )
import Models.Connect
import Models.Edge
import Models.Label
import Models.NID
import Models.Node
import MyPrelude
import System.Directory (createDirectoryIfMissing)
import System.Random (getStdRandom, uniform)

nodeDebugRepresentation :: FilePath -> NID -> IO ByteStringBuilder
nodeDebugRepresentation base nid = do
  result :: Either String (Node String (Maybe ByteString)) <- deserializeNode base nid
  case result of
    Right n ->
      pure $ toBuilder $ encodeUtf8 $ nshowSettings defaultCompactNodeShowSettings {showIncoming = True} n <> "\n"
    Left e ->
      pure $
        toBuilder $
          encodeUtf8 $
            "couldn't deserialize node "
              <> tshow nid
              <> "; failed with error "
              <> pack e
              <> "\n"

-- | Dumps all nodes in a graph directory to a ByteString Builder.
-- Nodes are sorted to ensure consistent ordering across different systems.
dumpGraph :: FilePath -> IO ByteStringBuilder
dumpGraph graphDir = do
  -- to guarantee that different ordering on different systems don't affect
  -- test results we sort the node ids so that we always dump the graph
  -- in a consistent order
  allNodes <- sort <$> getAllNodeIds graphDir
  mconcat <$> traverse (nodeDebugRepresentation graphDir) allNodes

-- | What a graph holds besides what its kind of store keeps in it for itself:
-- the system nodes and the edges between them; in node files the tree of dates
-- and the file hashes; in a SQLite graph the plain labels, the descriptions of
-- system nodes, and the types of data.
data Contents = Contents
  { nodes :: Set NID,
    -- | the member label as the empty text, which node files have for it
    edges :: Set (Edge Text),
    nodeData :: Map NID ByteString
  }
  deriving stock (Eq, Show, Generic)

-- | The contents without these nodes, and without the hierarchy of the system
-- nodes, in which the origin has no children
without :: Set NID -> Contents -> Contents
without own c =
  Contents
    { nodes = c.nodes `difference` (own <> fixedNodes),
      edges =
        Set.filter
          ( \e ->
              not (any (`member` own) [e.source, e.sink])
                && (e.source == originNID || not (all (`member` fixedNodes) [e.source, e.sink]))
          )
          c.edges,
      nodeData = c.nodeData `Map.withoutKeys` own
    }

nodeFilesContents :: FilePath -> IO Contents
nodeFilesContents graphDir = do
  ids <- getAllNodeIds graphDir
  read' <- for ids \n ->
    deserializeNode @Text graphDir n >>= either (fail . ((show n <> ": ") <>)) pure
  let edges = setFromList [Edge n.nid c.transition c.node | n <- read', c <- toList n.outgoing] :: Set (Edge Text)
      below ns = setFromList [e.sink | e <- toList edges, e.source `member` ns] :: Set NID
      dates = singletonSet importDatesNID
      years = below dates
      months = below years
  pure . without (dates <> years <> months <> below months <> singletonSet fileHashesNID) $
    Contents
      { nodes = setFromList ids,
        edges,
        nodeData = mapFromList [(n.nid, d) | n <- read', Just d <- [n.augmentation]]
      }

sqliteContents :: FilePath -> IO Contents
sqliteContents graphDir =
  withLogGraph "ge test" (pure ()) graphDir \g -> withTransaction g Reading id \tx -> do
    let conn = connection tx
    ids <- Store.allNodes conn
    plain <- setFromList <$> filterM (isPlainLabel conn) (toList ids)
    edges <- Store.allEdges conn
    named <- for (toList edges) . traverse $ \l ->
      textOf . Label l <$> labelInfo tx l
    datas <- for (toList ids) \n -> fmap (n,) <$> nodeBytes tx n
    let descriptions =
          setFromList
            [ e.sink
            | e <- toList edges,
              e.source /= originNID,
              e.source `member` fixedNodes,
              e.transition == descriptionLabelNID
            ]
        below ns = setFromList [e.sink | e <- toList edges, e.source `member` ns] :: Set NID
        kinds = below (singletonSet mimeTypesNID)
        types = kinds <> below kinds
    pure . without (setFromList [labelsNID, plainLabelsNID] <> plain <> descriptions <> types) $
      Contents
        { nodes = ids,
          edges = setFromList named,
          nodeData = mapFromList (catMaybes datas)
        }
  where
    textOf label
      | label.nid == memberLabelNID = ""
      | otherwise = labelAsTyped label

-- | Make a SQLite graph in the second directory with what the graph of node
-- files in the first holds, whose edges with the empty label become members.
-- (Tests need no more of an import than this. The nodes have no times.)
sqliteGraphFromNodeFiles :: FilePath -> FilePath -> IO ()
sqliteGraphFromNodeFiles source target = do
  contents <- nodeFilesContents source
  createLogGraph target
  createDirectoryIfMissing True (blobsDirectory target)
  withLogGraph "ge test" (pure ()) target \g -> withTransaction g Importing id \tx -> do
    ensureSystemNodes tx
    traverse_ (Store.ensureNode tx) contents.nodes
    for_ contents.edges \e -> do
      label <- case e.transition of
        "" -> pure memberLabelNID
        t -> fst <$> plainLabelFor tx (getStdRandom uniform) t
      Store.insertEdge tx (e $> label)
    for_ (mapToList contents.nodeData) (uncurry (Store.setBytes tx))

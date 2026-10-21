-- | Module for dumping a graph to a ByteString representation.
-- Used in GoldenTests for validation of the final graph.
module DAL.DumpGraph (dumpGraph, dumpSQLiteGraph, dumpSQLiteData) where

import DAL.SQLite.Database (Access (..), withSQLiteGraph, withTransaction)
import DAL.SQLite.Store qualified as Store
import DAL.Serialization
import Models.Connect
import Models.NID
import Models.Node
import MyPrelude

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

-- | 'dumpGraph' of the SQLite graph in this directory: the same lines for
-- the same graph.
dumpSQLiteGraph :: FilePath -> IO ByteStringBuilder
dumpSQLiteGraph graphDir =
  withSQLiteGraph False graphDir \g -> withTransaction g Reading id \tx -> do
    nids <- Store.allNodes tx
    fmap mconcat . for (toList nids) $ \nid -> do
      node <- Store.nodeMetadata tx nid
      d <- Store.nodeData tx nid
      pure . toBuilder . encodeUtf8 $ case node of
        Nothing -> "node " <> tshow nid <> " is not there\n"
        Just n ->
          nshowSettings
            defaultCompactNodeShowSettings {showIncoming = True}
            ( Node
                n.nid
                (mapSet withStringLabel n.incoming)
                (mapSet withStringLabel n.outgoing)
                d
            )
            <> "\n"
  where
    withStringLabel :: Connect Text -> Connect String
    withStringLabel c = Connect (unpack c.transition) c.node

-- | The data of the nodes of the SQLite graph in this directory, by node,
-- in order: the data of each one that has data
dumpSQLiteData :: FilePath -> IO [(NID, ByteString)]
dumpSQLiteData graphDir =
  withSQLiteGraph False graphDir \g -> withTransaction g Reading id \tx ->
    Store.nodesWithData tx
      >>= traverse \nid -> (nid,) . fromMaybe "" <$> Store.nodeData tx nid

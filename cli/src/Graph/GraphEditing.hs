-- | Editing both the metadata and the data of a graph together.
--
-- The interpreters that store the graph are elsewhere: the node files in
-- "DAL.Interpreters.GraphEditing".
module Graph.GraphEditing
  ( GraphEditing,
    TextGraphEditing,
    HasGraph,
    deletingDataWithNodes,
    copyingDataToNodesThatAreThere,
  )
where

import Graph.GraphDataEditing
import Graph.GraphMetadataEditing
import Graph.Labels (Labels)
import Models.Node (ValidTransition)
import MyPrelude

type GraphEditing :: [Effect]
type GraphEditing = '[GraphMetadataEditing, Labels, GraphDataEditing]

-- | Editing a graph in a store whose labels are texts
type TextGraphEditing :: [Effect]
type TextGraphEditing = '[GraphMetadataEditing' Text, GraphDataEditing]

-- | Editing a graph with transitions of type @t@: its metadata and its data
type HasGraph t effs =
  ( GraphMetadataEditing' t :> effs,
    GraphDataEditing :> effs,
    ValidTransition t
  )

-- | A node's data belongs to the node, so deleting the node deletes its data
-- too.
deletingDataWithNodes ::
  (Members TextGraphEditing r) =>
  Eff r a ->
  Eff r a
deletingDataWithNodes = interpose @(GraphMetadataEditing' Text) \_ -> \case
  GetNodeMetadata nid -> getNodeMetadata nid
  GetNodeEdges nid direction labels -> getNodeEdges nid direction labels
  TouchNode nid -> touchNode @Text nid
  DeleteNode nid -> deleteNode @Text nid <* deleteRawData nid
  InsertEdge e -> insertEdge e
  DeleteEdge e -> deleteEdge e
  ListNodes -> listNodes @Text

-- | Copy data only to a node that is there ('CopyRawData'), and swap it only
-- between nodes that are there ('SwapRawData'), for a store of
-- data that doesn't know which nodes are (the files of nodes' data)
copyingDataToNodesThatAreThere ::
  (Members TextGraphEditing r) =>
  Eff r a ->
  Eff r a
copyingDataToNodesThatAreThere = interpose @GraphDataEditing \_ -> \case
  CopyRawData source target ->
    whenM (isJust <$> getNodeMetadata @Text target) (copyRawData source target)
  SwapRawData a b -> do
    let there n = isJust <$> getNodeMetadata @Text n
    whenM ((&&) <$> there a <*> there b) (swapRawData a b)
  GetRawData nid -> getRawData nid
  WriteRawData nid d -> writeRawData nid d
  WriteHashedData nid digest d -> writeHashedData nid digest d
  WriteDataOfFile nid file -> writeDataOfFile nid file
  DeleteRawData nid -> deleteRawData nid
  GetRawDataSize nid -> getRawDataSize nid
  EditingDataOutside nid -> editingDataOutside nid
  PendingDataChanges -> pendingDataChanges

{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE TemplateHaskell #-}

-- | The effect of reading and changing the data of a graph's nodes, and the
-- interpreter of it that keeps the data in memory. What stores the data
-- interprets it elsewhere: the files of the nodes' data in
-- "DAL.Interpreters.GraphDataEditing".
module Graph.GraphDataEditing where

import Effectful.State.Dynamic
import Models.FileData
import Models.Graph
import Models.NID
import Models.Node
import MyPrelude

data GraphDataEditing :: Effect where
  -- | The node's data, a blob of a SQLite graph as its file, which was compared
  -- with its hash
  GetRawData :: NID -> GraphDataEditing m (Maybe (Either ByteString FileData))
  WriteRawData :: NID -> ByteString -> GraphDataEditing m ()
  -- | 'WriteRawData', given the hash that a SQLite graph names the data's
  -- blob by (its SHA-256 hash, "DAL.Log.Blobs"), computed before the
  -- transaction that this is part of, where hashing would hold up other
  -- writers: for data that is read before it (what @:import@ and a URL
  -- import). A store that names no blobs leaves the hash alone.
  WriteHashedData :: NID -> ByteString -> ByteString -> GraphDataEditing m ()
  -- | 'WriteRawData' with what the file holds, which is only copied. In a
  -- SQLite graph it is a blob that was stored before the transaction.
  WriteDataOfFile :: NID -> FileData -> GraphDataEditing m ()
  DeleteRawData :: NID -> GraphDataEditing m ()
  -- | The size of the node's data in bytes, if it has data, without reading the data where
  -- the store knows the size (a SQLite graph, where it may not be on this
  -- device)
  GetRawDataSize :: NID -> GraphDataEditing m (Maybe Int)
  -- | Make the data of the second node the first one's (none if it has
  -- none), without reading it where the store refers to it (by its hash, in
  -- a SQLite graph). A node that isn't there gets nothing, in every store.
  CopyRawData :: NID -> NID -> GraphDataEditing m ()
  -- | Exchange the data of two nodes (either may have none), without
  -- reading it where the store refers to it by its hash. Unless both nodes
  -- are there it does nothing, in every store.
  SwapRawData :: NID -> NID -> GraphDataEditing m ()
  -- | The data of the node is about to be changed by something that doesn't
  -- go through this effect: the editor of @vi@, which works on the file.
  -- Nothing is written for it, but it counts among the 'PendingDataChanges',
  -- so that what is refused for a change of data is refused for it.
  EditingDataOutside :: NID -> GraphDataEditing m ()
  -- | The nodes whose data was written or deleted and is not in the files
  -- yet, or is about to be changed outside: none unless the changes are held
  -- back to be written together ('runGraphDataEditingTransactionally')
  PendingDataChanges :: GraphDataEditing m (Set NID)

makeEffect ''GraphDataEditing

runInMemoryGraphDataEditing ::
  forall t r a.
  (ValidTransition t) =>
  (State (Graph t (Maybe ByteString)) :> r) =>
  Eff (GraphDataEditing : r) a ->
  Eff r a
runInMemoryGraphDataEditing = interpret \_ -> \case
  GetRawData nid ->
    gets @(Graph t (Maybe ByteString)) $
      fmap Left . view (at nid . _Just . #augmentation)
  WriteRawData nid bs ->
    modify @(Graph t (Maybe ByteString)) $ at nid . _Just . #augmentation ?~ bs
  WriteHashedData nid _ bs ->
    modify @(Graph t (Maybe ByteString)) $ at nid . _Just . #augmentation ?~ bs
  WriteDataOfFile _ file ->
    error ("a graph in memory can't take the data of a file: " <> file.path)
  DeleteRawData nid ->
    modify @(Graph t (Maybe ByteString)) $ at nid . _Just . #augmentation .~ Nothing
  GetRawDataSize nid ->
    gets @(Graph t (Maybe ByteString)) $
      fmap length . view (at nid . _Just . #augmentation)
  CopyRawData source target -> do
    d <- gets @(Graph t (Maybe ByteString)) $ view (at source . _Just . #augmentation)
    modify @(Graph t (Maybe ByteString)) $ at target . _Just . #augmentation .~ d
  SwapRawData a b -> do
    let dataOf n = preview (at n . _Just . #augmentation)
    g <- get @(Graph t (Maybe ByteString))
    for_ ((,) <$> dataOf a g <*> dataOf b g) \(da, db) ->
      put @(Graph t (Maybe ByteString)) $
        g
          & at a . _Just . #augmentation .~ db
          & at b . _Just . #augmentation .~ da
  EditingDataOutside _ -> pure ()
  PendingDataChanges -> pure mempty

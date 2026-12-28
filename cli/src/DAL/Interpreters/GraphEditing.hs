-- | The interpreters of 'GraphEditing' that keep the graph in its node files
-- and the files of the nodes' data.
module DAL.Interpreters.GraphEditing
  ( runGraphEditingTransactionally,
  )
where

import Control.Exception qualified as E
import DAL.FileSystemOperations.Data
import DAL.FileSystemOperations.Metadata
import DAL.FileSystemOperations.MetadataWriteDiff
import DAL.Interpreters.GraphDataEditing
import DAL.Interpreters.GraphMetadataEditing
import DAL.RawGraph
import Effectful.State.Dynamic (State)
import Error.UserError
import Error.Warn
import Graph.GraphDataEditing
import Graph.GraphEditing
import Graph.GraphMetadataEditing
import MyPrelude

-- | Build up every change in memory and then write them to the filesystem
-- once the action finishes: first the metadata, then the data. If the action
-- or writing the metadata fails, the data is not written. If writing the
-- data fails, the metadata stays written, and the error says so
-- ('DataNotWritten'). A change to data alone is refused like any other change
-- if the node files that the action read are damaged.
--
-- An interrupt or a signal that arrives once the node files are being written
-- waits until the data is written too: a node that @mg@ merged away would be
-- gone, and its data in a file that no node has. (It doesn't if all of the data
-- is new: 'writeDataChanges'.)
runGraphEditingTransactionally ::
  ( Members
      [ GraphMetadataFilesystemOperations,
        GraphMetadataFilesystemOperationsWriteDiff,
        GraphDataFilesystemOperations,
        Warn UserError,
        State DamageReadPast,
        Error UserError,
        RawGraph,
        IOE
      ]
      r
  ) =>
  Eff (GraphMetadataEditing' Text : GraphDataEditing : r) a ->
  Eff r a
runGraphEditingTransactionally action = do
  state <- liftIO E.getMaskingState
  let asBefore act
        | state == E.Unmasked = withRunInIO \run -> E.interruptible (run act)
        | otherwise = act
  writes <- getGraphWrites
  holding <- newIORef False
  let -- asked once the action is done, before its node files are written
      changesData = do
        changes <- not . null <$> pendingDataChanges
        when changes $ takeMVar writes.betweenFiles >> writeIORef holding True
        pure changes
  mask_ $
    ( runGraphDataEditingTransactionally
        . runGraphMetadataEditingTransactionally changesData
        . deletingDataWithNodes
        . copyingDataToNodesThatAreThere
        $ asBefore action
    )
      `finally` whenM (readIORef holding) (putMVar writes.betweenFiles ())

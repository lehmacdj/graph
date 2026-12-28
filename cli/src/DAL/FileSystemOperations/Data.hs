{-# LANGUAGE TemplateHaskell #-}

module DAL.FileSystemOperations.Data where

import DAL.DirectoryFormat
import DAL.Interpreters (withUnliftIORawGraphUserError)
import DAL.RawGraph
import DAL.Serialization (readFileIfThere)
import Error.Catching
import Error.UserError
import Models.NID
import MyPrelude
import System.Directory (removeFile)
import System.FileCoordination

data GraphDataFilesystemOperations :: Effect where
  ReadNodeData :: NID -> String -> GraphDataFilesystemOperations m (Maybe ByteString)
  WriteNodeData :: NID -> String -> ByteString -> GraphDataFilesystemOperations m ()
  -- | Give nodes that have data (the first of the two) other data (the
  -- second), all of them or none: see 'replaceNodeData_'
  ReplaceNodeData ::
    String ->
    [(NID, (ByteString, ByteString))] ->
    GraphDataFilesystemOperations m (Maybe NotReplaced)
  DeleteNodeData :: NID -> String -> GraphDataFilesystemOperations m ()

-- | Why data was not replaced
data NotReplaced = NotReplaced
  { -- | the node whose data could not be written, and why
    failed :: (NID, UserError),
    -- | the nodes whose data could not be put back either
    notPutBack :: [NID]
  }

makeEffect ''GraphDataFilesystemOperations

-- | The data of the node, or 'Nothing' if it has none: no file is there
-- ('readFileIfThere'). Data that is there and can't be read is an error, since
-- a command that took it for none would delete it (@swd@, @mg@).
readNodeData_ ::
  (Members [RawGraph, IOE, Error UserError] effs) =>
  NID ->
  -- | File extension for the node's data
  String ->
  Eff effs (Maybe ByteString)
readNodeData_ nid fileExtension = do
  path <- getNodeDataFile nid fileExtension
  embedCatchingErrors (coordinateReading path False defaultReadingOptions readFileIfThere)
    `catchError` \_ e -> throwError (UnreadableNodeData path e)

writeNodeData_ ::
  (Members [RawGraph, IOE, Error UserError] effs) =>
  NID ->
  -- | File extension for the node's data
  String ->
  ByteString ->
  Eff effs ()
writeNodeData_ nid extension rawData = do
  path <- getNodeDataFile nid extension
  writes <- getGraphWrites
  -- a change of its own, on record once it is made, whose data is computed
  -- before the file is opened: see 'writeNodeMetadata_'
  embedCatchingErrors do
    evaluated <- evaluate rawData
    coordinateWriting path False defaultWritingOptions $
      \path' ->
        changingGraphFile writes (writeFile path' evaluated)

-- | Replace the data of these nodes as one change: what a file held may be
-- nowhere else than in this change, which has it for another of the nodes
-- (@swd@). So nothing ends the program between two of the files, as with the
-- node files of a change, and if one can't be written, the others aren't, and
-- the ones that were get back what they held. The files that grow the most come
-- first: if the disk is full, that fails before another one is emptied. A file
-- that no longer holds what the change read counts as one that can't be written.
replaceNodeData_ ::
  (Members [RawGraph, IOE, Error UserError] effs) =>
  String ->
  [(NID, (ByteString, ByteString))] ->
  Eff effs (Maybe NotReplaced)
replaceNodeData_ extension nodes = do
  writes <- getGraphWrites
  let -- whether the file was as expected, and was written
      writeIf isExpected nid new = do
        path <- getNodeDataFile nid extension
        embedCatchingErrors . coordinateWriting path False defaultWritingOptions $
          \path' -> do
            asExpected <- maybe False isExpected <$> readFileIfThere path'
            when asExpected $ writeFile path' new >> graphFileChanged writes
            pure asExpected
      replacing written = \case
        [] -> pure Nothing
        change@(nid, (old, new)) : rest ->
          tryError @UserError (writeIf (== old) nid new) >>= \case
            Right True -> replacing (change : written) rest
            Right False -> notReplaced nid changedMeanwhile written
            Left (_, e) -> notReplaced nid e (change : written)
      notReplaced nid e attempted = do
        lost <- filterM (fmap not . putBack) attempted
        pure (Just NotReplaced {failed = (nid, e), notPutBack = map fst lost})
      -- whether the file holds it again (or still, if it could not be opened);
      -- what another program has put there since stays
      putBack (nid, (old, new)) = do
        _ <- tryError @UserError (writeIf (`isPrefixOf` new) nid old)
        either (const False) (== Just old)
          <$> tryError @UserError (readNodeData_ nid extension)
      changedMeanwhile =
        OtherError $
          "something else, another program or a sync, changed it after this"
            <> " change had read it (changed-meanwhile)"
      growth (_, (old, new)) = length new - length old
  -- (what runs in there has a lock of its own)
  withUnliftIORawGraphUserError \(UnliftIO run) ->
    changingGraphFiles writes . run $ replacing [] (sortOn (Down . growth) nodes)

deleteNodeData_ ::
  (Members [RawGraph, IOE, Error UserError] effs) =>
  NID ->
  -- | File extension for the node's data
  String ->
  Eff effs ()
deleteNodeData_ nid extension = do
  path <- getNodeDataFile nid extension
  writes <- getGraphWrites
  -- a node without data has nothing to delete, and then nothing is changed
  let removeIfPresent path' =
        changingGraphFile writes (removeFile path') `catch` \e ->
          unless (isDoesNotExistError e) (throwIO e)
  embedCatchingErrors $
    coordinateWriting
      path
      False
      defaultWritingOptions {forDeleting = True}
      removeIfPresent

runGraphDataFilesystemOperationsIO ::
  (Members [RawGraph, IOE, Error UserError] r) =>
  Eff (GraphDataFilesystemOperations : r) a ->
  Eff r a
runGraphDataFilesystemOperationsIO = interpret \_ -> \case
  ReadNodeData nid extension -> readNodeData_ nid extension
  WriteNodeData nid extension rawData -> writeNodeData_ nid extension rawData
  ReplaceNodeData extension nodes -> replaceNodeData_ extension nodes
  DeleteNodeData nid extension -> deleteNodeData_ nid extension

runGraphDataFilesystemOperationsDryRun ::
  (Members [RawGraph, IOE, Error UserError] r) =>
  Eff (GraphDataFilesystemOperations : r) a ->
  Eff r a
runGraphDataFilesystemOperationsDryRun = interpret \_ -> \case
  ReadNodeData nid extension -> readNodeData_ nid extension
  WriteNodeData nid extension rawData -> sayOverwriting nid extension rawData
  ReplaceNodeData extension nodes -> do
    for_ nodes \(nid, (_, new)) -> sayOverwriting nid extension new
    pure Nothing
  DeleteNodeData nid extension ->
    say $ "delete data for " <> tshow nid <> "." <> tshow extension
  where
    sayOverwriting :: (IOE :> es) => NID -> String -> ByteString -> Eff es ()
    sayOverwriting nid extension rawData =
      say $
        ("overwrite " <> tshow (length rawData) <> " bytes of data for ")
          <> (tshow nid <> "." <> tshow extension)

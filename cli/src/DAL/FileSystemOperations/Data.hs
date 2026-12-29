{-# LANGUAGE TemplateHaskell #-}

module DAL.FileSystemOperations.Data where

import DAL.DirectoryFormat
import DAL.Log.ContentHash (hashPieces)
import DAL.RawGraph
import DAL.Serialization (ifFileThere, readFileIfThere)
import Data.ByteString.Lazy qualified as L
import Error.Catching
import Error.Interrupt (fromExceptionVia)
import Error.UserError
import Models.FileData
import Models.NID
import MyPrelude
import System.Directory (removeFile, renameFile)
import System.FileCoordination
import System.FilePath (takeDirectory, takeFileName)
import System.IO (openBinaryTempFileWithDefaultPermissions)

data GraphDataFilesystemOperations :: Effect where
  ReadNodeData :: NID -> String -> GraphDataFilesystemOperations m (Maybe ByteString)
  -- | Whether the data of the node has the SHA-256 hash, or 'Nothing' if it has
  -- none: for data that is too large to hold
  NodeDataHasHash :: NID -> String -> ByteString -> GraphDataFilesystemOperations m (Maybe Bool)
  WriteNodeData :: NID -> String -> ByteString -> GraphDataFilesystemOperations m ()
  -- | Copy the file to a temporary one beside the data that the node is to get,
  -- which 'MoveToNodeData' puts in its place: copying can take minutes, and until
  -- it is done nothing of the graph is changed. The action learns of the temporary
  -- file as soon as it is there, and whoever gives it removes the file
  -- ('RemoveCopy') if the node doesn't get it. Fails if the file has changed since
  -- it was hashed.
  CopyForNodeData :: NID -> String -> FileData -> (FilePath -> IO ()) -> GraphDataFilesystemOperations m FileData
  -- | Give a node that has no data what 'CopyForNodeData' gave
  MoveToNodeData :: NID -> String -> FileData -> GraphDataFilesystemOperations m ()
  RemoveCopy :: FilePath -> GraphDataFilesystemOperations m ()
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
readNodeData_ = readingNodeData readFile

readingNodeData ::
  (Members [RawGraph, IOE, Error UserError] effs) =>
  (FilePath -> IO a) ->
  NID ->
  String ->
  Eff effs (Maybe a)
readingNodeData reading nid fileExtension = do
  path <- getNodeDataFile nid fileExtension
  embedCatchingErrors (coordinateReading path False defaultReadingOptions (ifFileThere reading))
    `catchError` \_ e -> throwError (UnreadableNodeData path e)

nodeDataHasHash_ ::
  (Members [RawGraph, IOE, Error UserError] effs) =>
  NID ->
  String ->
  ByteString ->
  Eff effs (Maybe Bool)
nodeDataHasHash_ nid fileExtension digest =
  readingNodeData hasHash nid fileExtension
  where
    hasHash path = withBinaryFile path ReadMode \h ->
      (== digest) . fst <$> (L.hGetContents h >>= hashPieces (\_ _ -> pure ()))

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

copyForNodeData_ ::
  (Members [RawGraph, IOE, Error UserError] effs) =>
  NID ->
  String ->
  FileData ->
  (FilePath -> IO ()) ->
  Eff effs FileData
copyForNodeData_ nid extension file created = do
  path <- getNodeDataFile nid extension
  fromExceptionVia exceptionAsUserError . withBinaryFile file.path ReadMode $ \source -> do
    (copy, target) <- mask_ do
      opened@(copy, _) <-
        openBinaryTempFileWithDefaultPermissions (takeDirectory path) (takeFileName path <> ".tmp")
      created copy $> opened
    flip finally (hClose target) do
      (digest, _) <- L.hGetContents source >>= hashPieces (\_ -> hPut target)
      when (digest /= file.digest) . throwIO $ fileChanged file
    pure file {path = copy}

-- | To be said only before anything is written
fileChanged :: FileData -> UserError
fileChanged file =
  OtherError $
    pack file.path
      <> " changed while it was imported, so nothing was; import it again (source-changed)"

moveToNodeData_ ::
  (Members [RawGraph, IOE, Error UserError] effs) => NID -> String -> FileData -> Eff effs ()
moveToNodeData_ nid extension copy = do
  path <- getNodeDataFile nid extension
  writes <- getGraphWrites
  embedCatchingErrors
    $ coordinateWriting path False defaultWritingOptions
    $ changingGraphFile writes . renameFile copy.path

removeCopy_ :: (IOE :> effs) => FilePath -> Eff effs ()
removeCopy_ copy =
  liftIO $
    removeFile copy `catch` \e -> unless (isDoesNotExistError e) (throwIO e)

-- | Replace the data of these nodes as one change: what a file held may be
-- nowhere else than in this change, which has it for another of the nodes
-- (@swd@). So if one can't be written, the others aren't, and the ones that
-- were get back what they held, and nothing ends the program between two of
-- them (that is for the caller to see to: 'holdingBetweenFiles'). The files that
-- grow the most come first: if the disk is full, that fails before another one
-- is emptied. A file that no longer holds what the change read counts as one
-- that can't be written.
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
            when asExpected $ changingGraphFile writes (writeFile path' new)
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
  uninterruptibleMask_ $ replacing [] (sortOn (Down . growth) nodes)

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
  NodeDataHasHash nid extension digest -> nodeDataHasHash_ nid extension digest
  WriteNodeData nid extension rawData -> writeNodeData_ nid extension rawData
  CopyForNodeData nid extension file created -> copyForNodeData_ nid extension file created
  MoveToNodeData nid extension copy -> moveToNodeData_ nid extension copy
  RemoveCopy copy -> removeCopy_ copy
  ReplaceNodeData extension nodes -> replaceNodeData_ extension nodes
  DeleteNodeData nid extension -> deleteNodeData_ nid extension

runGraphDataFilesystemOperationsDryRun ::
  (Members [RawGraph, IOE, Error UserError] r) =>
  Eff (GraphDataFilesystemOperations : r) a ->
  Eff r a
runGraphDataFilesystemOperationsDryRun = interpret \_ -> \case
  ReadNodeData nid extension -> readNodeData_ nid extension
  NodeDataHasHash nid extension digest -> nodeDataHasHash_ nid extension digest
  WriteNodeData nid extension rawData -> sayOverwriting nid extension (length rawData)
  CopyForNodeData _ _ file _ -> pure file
  MoveToNodeData nid extension file -> sayOverwriting nid extension (fromIntegral file.size)
  RemoveCopy _ -> pure ()
  ReplaceNodeData extension nodes -> do
    for_ nodes \(nid, (_, new)) -> sayOverwriting nid extension (length new)
    pure Nothing
  DeleteNodeData nid extension ->
    say $ "delete data for " <> tshow nid <> "." <> tshow extension
  where
    sayOverwriting :: (IOE :> es) => NID -> String -> Int -> Eff es ()
    sayOverwriting nid extension size =
      say $
        ("overwrite " <> tshow size <> " bytes of data for ")
          <> (tshow nid <> "." <> tshow extension)

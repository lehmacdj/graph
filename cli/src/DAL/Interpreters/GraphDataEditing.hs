-- | The interpreters of 'GraphDataEditing' that keep the data of the nodes
-- in files: through 'GraphDataFilesystemOperations'.
module DAL.Interpreters.GraphDataEditing where

import Control.Exception qualified as E
import DAL.DirectoryFormat (nodeDataFile)
import DAL.FileSystemOperations.Data
import DAL.Log.ContentHash (contentHash)
import Data.List.NonEmpty qualified as NonEmpty
import Effectful.State.Dynamic
import Error.Catching
import Error.Interrupt (fromExceptionVia)
import Error.UserError
import Graph.GraphDataEditing
import Models.FileData
import Models.NID
import MyPrelude

-- | The extension of the file storing a node's data. This is the only format
-- for node data at the moment.
legacyDataExtension :: String
legacyDataExtension = ".data"

-- | What a transaction does to the data of a node
data DataChange
  = -- | what it has now, if it has data, and what it gets
    WritingData (Maybe ByteString) ByteString
  | -- | what it gets, if it has no data now
    CopyingFile FileData
  | DeletingData

-- | To replace data takes holding the new data too ('replaceNodeData')
bytesOfFile :: (Members [IOE, Error UserError] r) => FileData -> Eff r ByteString
bytesOfFile file = fromExceptionVia exceptionAsUserError do
  bytes <- readFile file.path
  when (contentHash bytes /= file.digest) . throwIO $ fileChanged file
  pure bytes

-- | Hold all writes in memory until the action finishes and then write them
-- to the filesystem. Reads see the writes made so far. If the action throws,
-- nothing is written; it does if data that it replaces can't be read. If the
-- data of a node can't be written or removed, 'DataNotWritten' says so
-- ('writeDataChanges'): by then the rest of the change is written (the node
-- files, which the action writes when it finishes).
runGraphDataEditingTransactionally ::
  (Members [GraphDataFilesystemOperations, Error UserError, IOE] r) =>
  Eff (GraphDataEditing : r) a ->
  Eff r a
runGraphDataEditingTransactionally action = do
  ((result, pending), _) <-
    action
      & reinterpret
        ( runStateLocal @(Set NID) mempty
            . runStateLocal @(Map NID DataChange) mempty
        )
        \_ ->
          let current nid =
                gets @(Map NID DataChange) (lookup nid) >>= \case
                  Just (WritingData _ new) -> pure (Just new)
                  Just (CopyingFile file) -> Just <$> bytesOfFile file
                  Just DeletingData -> pure Nothing
                  Nothing -> readNodeData nid legacyDataExtension
              give nid = \case
                Nothing -> modify @(Map NID DataChange) $ insertMap nid DeletingData
                Just new -> do
                  held <-
                    gets @(Map NID DataChange) (lookup nid) >>= \case
                      Just (WritingData held _) -> pure held
                      Just (CopyingFile _) -> pure Nothing
                      _ -> readNodeData nid legacyDataExtension
                  modify @(Map NID DataChange) $ insertMap nid (WritingData held new)
              giveFile nid file =
                gets @(Map NID DataChange) (lookup nid) >>= \case
                  Nothing ->
                    nodeDataHasHash nid legacyDataExtension file.digest >>= \case
                      Nothing -> modify @(Map NID DataChange) $ insertMap nid (CopyingFile file)
                      Just True -> pure ()
                      Just False -> bytesOfFile file >>= give nid . Just
                  Just (CopyingFile other) | other.digest == file.digest -> pure ()
                  Just _ -> bytesOfFile file >>= give nid . Just
           in \case
                GetRawData nid -> current nid
                GetRawDataSize nid -> fmap length <$> current nid
                CopyRawData source target -> current source >>= give target
                SwapRawData a b -> do
                  da <- current a
                  db <- current b
                  give a db
                  give b da
                WriteRawData nid d -> give nid (Just d)
                WriteHashedData nid _ d -> give nid (Just d)
                WriteDataOfFile nid file -> giveFile nid file
                DeleteRawData nid -> give nid Nothing
                -- (an editor shows a file that it can't read as empty, and
                -- many save by putting a new file in its place)
                EditingDataOutside nid -> current nid >> modify @(Set NID) (insertSet nid)
                PendingDataChanges ->
                  (<>) <$> gets @(Map NID DataChange) keysSet <*> get @(Set NID)
  writeDataChanges pending
  pure result

-- | Write the data of the nodes that have none, each that can be written, then
-- replace data, and delete data last. What is replaced or deleted may be nowhere
-- else than in this change, which has it for another node (@swd@, @mg@), so that
-- is only done if all before it was. If all of the data is new, an interrupt can
-- stop this between two nodes: so @:i@ of a large directory can be stopped, whose
-- files are still there.
writeDataChanges ::
  (Members [GraphDataFilesystemOperations, Error UserError, IOE] r) =>
  Map NID DataChange ->
  Eff r ()
writeDataChanges changes = do
  notCreated <-
    failures ReplacingFile $
      [ (nid, unless isFirst betweenNew >> writing)
      | (isFirst, (nid, writing)) <- zip (True : repeat False) created
      ]
  notReplaced <-
    if null notCreated && not (null replaced)
      then replaceNodeData legacyDataExtension replaced
      else pure Nothing
  let failed = notCreated <> [(ReplacingFile, nid, e) | NotReplaced (nid, e) _ <- toList notReplaced]
      lost = foldMap (.notPutBack) notReplaced
  notDeleted <-
    if null failed
      then failures DeletingFile [(nid, deleteNodeData nid legacyDataExtension) | nid <- deleted]
      else pure []
  kept <- if null failed then pure [] else filterM hasData deleted
  for_ (NonEmpty.nonEmpty (failed <> [(ReplacingFile, nid, notPutBackEither) | nid <- lost] <> notDeleted)) \failed' ->
    throwError . DataNotWritten failed' $
      [ nodeDataFile "" nid legacyDataExtension
      | not (null failed),
        nid <- filter (`notElem` lost) (map fst replaced) <> kept
      ]
  where
    nodes = mapToList changes
    created = flip mapMaybe nodes \(nid, change) ->
      (nid,) <$> case change of
        WritingData Nothing new -> Just (create nid new)
        CopyingFile file -> Just (copyToNodeData nid legacyDataExtension file)
        _ -> Nothing
    -- (data that stays the same is not written)
    replaced = [(nid, (old, new)) | (nid, WritingData (Just old) new) <- nodes, old /= new]
    deleted = [nid | (nid, DeletingData) <- nodes]
    failures change attempts =
      fmap catMaybes . for attempts $ \(nid, attempt) ->
        either (\(_, e) -> Just (change, nid, e)) (const Nothing)
          <$> tryError @UserError attempt
    betweenNew = when (null replaced && null deleted) $ liftIO E.allowInterrupt
    -- a part of the data would count as data of the node
    create nid new =
      writeNodeData nid legacyDataExtension new `catchError` \_ e -> do
        written <- readAgain nid
        when (either (const False) (maybe False (`isPrefixOf` new)) written) $
          deleteNodeData nid legacyDataExtension `catchError` \_ (_ :: UserError) -> pure ()
        throwError (e :: UserError)
    readAgain nid = tryError @UserError (readNodeData nid legacyDataExtension)
    hasData nid = either (const True) isJust <$> readAgain nid
    notPutBackEither =
      OtherError "what it held could not be put back either (data-not-put-back)"

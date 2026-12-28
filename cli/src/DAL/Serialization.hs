-- |
--   This module introduces a serialization format for graphs that uses a
--   directory to store all of the data associated with the graph.
--   Every node's links are serialized into a json file, nid.json.
--   Every node may be associated with auxilliary binary data which is stored in,
--   nid.data where nid is the nid of the associated node.
--   The auxilliary data is available from the console, and should be thought of
--   as an unique edge to a file.
module DAL.Serialization
  ( -- * accessing metadata about the graph
    getAllNodeIds,

    -- * accessing nodes
    serializeNodeEx,
    deserializeNodeF,
    deserializeNodeWithoutDataF,
    deserializeNode,
    withSerializedNode,
    doesNodeExist,
    readFileIfThere,
    removeNode,
    readGraph,
    initializeGraph,
    nodesWithPrefix,
    spec_nodesWithPrefix,
  )
where

import Control.Lens
import DAL.DTO
import DAL.DirectoryFormat
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as BL
import Error.Catching
import Error.UserError
import Foreign.C.Error (Errno (..), eNOENT)
import GHC.IO.Exception (IOException (ioe_errno))
import Models.Connect
import Models.Graph
import Models.NID
import Models.Node
import MyPrelude
import System.Directory
import System.FilePath (dropExtension)
import Utils.Testing

-- | all of the nodes accessible under a given path
getAllNodeIds :: (MonadIO m) => FilePath -> m [NID]
getAllNodeIds base = do
  files <- liftIO $ listDirectory base
  let linkFiles = filter (".json" `isSuffixOf`) files
      nodes = mapMaybe (readMay . ("@" ++) . dropExtension) linkFiles
  pure nodes

serializeNodeEx ::
  (ToJSON (NodeDTO t), ValidTransition t) =>
  Node t (Maybe ByteString) ->
  FilePath ->
  IO ()
serializeNodeEx n base = do
  createDirectoryIfMissing True base
  -- opening a file empties it, so what is written is computed before that
  metadata <- evaluate . toStrict . Aeson.encode $ nodeToDTO n
  rawData <- traverse evaluate =<< evaluate n.rawData
  B.writeFile (metadataFile base (n ^. #nid)) metadata
  case rawData of
    Just d -> B.writeFile (legacyNodeDataFile base (n ^. #nid)) d
    Nothing ->
      removeFile (legacyNodeDataFile base (n ^. #nid)) `catch` \case
        e | isDoesNotExistError e -> pure ()
        e -> throwIO e

deserializeNodeF ::
  forall t effs.
  ( FromJSON t,
    ValidTransition t,
    Error UserError :> effs,
    IOE :> effs
  ) =>
  FilePath ->
  NID ->
  Eff effs (Node t (Maybe ByteString))
deserializeNodeF base nid = do
  node <- deserializeNodeWithoutDataF base nid
  d <- liftIO $ tryGetBinaryData base nid
  pure $ (#augmentation .~ d) node

-- | Like deserializeNodeF but the data associated with the node is always
-- Nothing. No attempt is made to read the data from the disk.
deserializeNodeWithoutDataF ::
  forall t effs.
  ( FromJSON t,
    ValidTransition t,
    Error UserError :> effs,
    IOE :> effs
  ) =>
  FilePath ->
  NID ->
  Eff effs (Node t (Maybe ByteString))
deserializeNodeWithoutDataF base nid = do
  fileContents <- embedCatchingErrors (B.readFile (metadataFile base nid))
  ($> Nothing) <$> decodeNode nid fileContents

deserializeNode ::
  forall t m.
  ( FromJSON (NodeDTO t),
    ValidTransition t,
    MonadIO m
  ) =>
  FilePath ->
  NID ->
  m (Either String (Node t (Maybe ByteString)))
deserializeNode base nid = do
  fileContents <- liftIO $ B.readFile (metadataFile base nid)
  let node :: Either String (Node t (Maybe ByteString))
      node = second (($> Nothing) . nodeFromDTO) . Aeson.eitherDecode $ fromStrict fileContents
  d <- liftIO $ tryGetBinaryData base nid
  pure $ fmap (#augmentation .~ d) node

-- | Whether there is anything under the name of the node's file. That may be
-- something that can't be used as a node (a directory of that name, a
-- symbolic link to a file that isn't there), which whoever reads the node
-- finds out: it is not a node that has no file.
doesNodeExist :: (MonadIO m) => FilePath -> NID -> m Bool
doesNodeExist base nid = liftIO $ do
  whenM (not <$> doesDirectoryExist base) $
    error "doesNodeExist: graph directory doesn't exist"
  let file = metadataFile base nid
  -- the first one follows a link, the second one doesn't
  doesPathExist file >>= \case
    True -> pure True
    False -> pathIsSymbolicLink file `catch` \(_ :: IOError) -> pure False

-- | initializes graph with a single node with id 0 with no edges, if the
-- directory doesn't exist, this creates one. Data that the node 0 has stays: a
-- directory that has lost only the node's own file is not empty.
initializeGraph :: (MonadIO m) => FilePath -> m ()
initializeGraph base = liftIO $ do
  createDirectoryIfMissing True base
  B.writeFile (metadataFile base nilNID) . toStrict . Aeson.encode $
    nodeToDTO (emptyNode @() @String nilNID)

removeNode :: (MonadIO m) => FilePath -> NID -> m ()
removeNode base nid = do
  liftIO . removeFile $ metadataFile base nid
  -- this file doesn't exist frequently so we want to ignore this error
  liftIO . ignoreIOError . removeFile $ legacyNodeDataFile base nid

-- | Execute a function on a node stored in the filesystem at a specified location
-- ignore nodes that don't exist or if an error occurs
withSerializedNode ::
  forall t.
  ( FromJSON t,
    ToJSON t,
    ValidTransition t
  ) =>
  (Node t (Maybe ByteString) -> Node t (Maybe ByteString)) ->
  FilePath ->
  NID ->
  IO ()
withSerializedNode f base nid =
  runEff . printErrors . withEffects @[Error UserError, IOE] $ do
    n <- deserializeNodeF @t @[Error UserError, IOE] base nid
    embedCatchingErrors $ serializeNodeEx (f n) base

readGraph :: (MonadIO m) => FilePath -> m (Either String (Graph String (Maybe ByteString)))
readGraph base = do
  nids <- getAllNodeIds base
  nodes <- traverse (deserializeNode base) nids
  pure $ insertNodes <$> sequence nodes <*> pure emptyGraph

-- | The nodes whose id begins with these characters
nodesWithPrefix :: FilePath -> Text -> IO [NID]
nodesWithPrefix base prefix =
  filter ((prefix `isPrefixOf`) . nidRepresentation) <$> getAllNodeIds base

spec_nodesWithPrefix :: Spec
spec_nodesWithPrefix =
  it "takes only files named after a whole id for nodes" $
    withSystemTempDirectory "listing" \dir -> do
      for_
        [ "000000000001.json",
          "0000000000Az.json",
          "n.json",
          ".json",
          "000000000002.data",
          "000000000003.old.json",
          "000000000004.json.unparsable",
          "000000000005 copy.json",
          "0000000000006.json"
        ]
        \name -> writeFile (dir </> name) "{}"
      let one = unsafeNID "000000000001"
          other = unsafeNID "0000000000Az"
          listed = fmap sort . nodesWithPrefix dir
      sort <$> getAllNodeIds dir `shouldReturn` [one, other]
      listed "" `shouldReturn` [one, other]
      listed "0000000000" `shouldReturn` [one, other]
      listed "0000000000A" `shouldReturn` [other]
      listed "n" `shouldReturn` []

tryGetBinaryData :: FilePath -> NID -> IO (Maybe ByteString)
tryGetBinaryData = (readFileIfThere .) . legacyNodeDataFile

-- | What a file of the graph holds, or 'Nothing' if there is none. Only that
-- the system knows no such file counts as that. Whatever else keeps the file
-- from being read is thrown (no permission, a disk that fails or is gone, a
-- file in iCloud that can't be downloaded, a symbolic link to a file that isn't
-- there): whoever took it for a missing file would write over what is there, or
-- delete it.
readFileIfThere :: FilePath -> IO (Maybe ByteString)
readFileIfThere path =
  (Just <$> B.readFile path) `catch` \e -> do
    -- (not 'isDoesNotExistError', which also holds for a disk that is gone)
    let noSuchFile = (Errno <$> ioe_errno e) == Just eNOENT
    isLink <- pathIsSymbolicLink path `catch` \(_ :: IOError) -> pure False
    if noSuchFile && not isLink then pure Nothing else throwIO e

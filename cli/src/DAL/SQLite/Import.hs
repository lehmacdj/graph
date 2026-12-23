-- | Importing a graph of node files into a new SQLite graph
-- (docs/storage-sync.md at 809106c0): @ge --import-node-files <src.g> <dir>@.
module DAL.SQLite.Import
  ( Imported (..),
    importNodeFiles,
    describeImported,
    spec_importNodeFiles,
  )
where

import DAL.DirectoryFormat (legacyNodeDataFile)
import DAL.RawGraph
import DAL.SQLite.Blobs (blobHash, writeBlob)
import DAL.SQLite.Database
import DAL.SQLite.Store qualified as Store
import DAL.Serialization (readGraph)
import Error.UserError
import Graph.Fsck (GraphScan (..), readableNodes, scanDamage, scanGraph)
import Models.Connect
import Models.Edge
import Models.Graph (nodesOf)
import Models.NID
import Models.Node
import MyPrelude
import System.Directory
  ( createDirectory,
    doesDirectoryExist,
    doesPathExist,
    listDirectory,
    removeDirectoryRecursive,
    renameDirectory,
  )
import System.FilePath (dropTrailingPathSeparator, takeDirectory, takeFileName)
import System.IO.Temp (createTempDirectory)
import Utils.Testing.External

-- | What an import brought over
data Imported = Imported
  { nodes :: Int,
    edges :: Int,
    -- | how many nodes have data
    withData :: Int
  }
  deriving stock (Eq, Show, Generic)

describeImported :: FilePath -> FilePath -> Imported -> Text
describeImported source target imported =
  "imported "
    <> counted imported.nodes "node"
    <> ", "
    <> counted imported.edges "edge"
    <> " and the data of "
    <> counted imported.withData "node"
    <> " from "
    <> pack source
    <> " into the SQLite graph "
    <> pack target
  where
    counted n what = tshow n <> " " <> what <> (if n == 1 then "" else "s")

-- | Create a SQLite graph in the second directory with the nodes, edges and
-- data of the graph of node files in the first, in one operation. The
-- second directory must not be there, or be empty. Fails with a 'UserError'
-- if the graph of node files is damaged ("Graph.Fsck"): what it holds is
-- then not one graph.
--
-- The graph is made beside the second directory and moved there when it is
-- complete, so that a failed import leaves nothing behind.
importNodeFiles :: FilePath -> FilePath -> IO Imported
importNodeFiles source given = do
  let target = dropTrailingPathSeparator given
  checkTarget target
  whenM (isSQLiteGraph source) . throwIO . OtherError $
    pack source <> " is a SQLite graph already, not a graph of node files"
  unlessM (doesDirectoryExist source) . throwIO . OtherError $
    "there is no graph at " <> pack source <> " (no-graph-directory)"
  scan <-
    either throwIO pure
      =<< runEff (runErrorNoCallStack @UserError (runRawGraphWithPath source scanGraph))
  let damage = scanDamage scan.files
      nodes = readableNodes scan.files
  unless (null damage) . throwIO . OtherError $
    "the graph of node files at "
      <> pack source
      <> " is damaged ("
      <> tshow (length damage)
      <> (if length damage == 1 then " problem" else " problems")
      <> ") and was not imported (damaged-graph); ge "
      <> pack source
      <> " -e fsck lists the damage and ge "
      <> pack source
      <> " -e fix repairs it"
  building <-
    createTempDirectory
      (takeDirectory target)
      (takeFileName target <> ".importing")
  flip onException (removeDirectoryRecursive building) do
    let graphDir = building </> "graph"
    createSQLiteGraph graphDir
    -- the blobs are stored before the transaction that refers to them, as
    -- every transaction's are
    values <-
      catMaybes <$> for (keys nodes) \nid ->
        readDataFile (legacyNodeDataFile source nid) >>= traverse \d -> do
          let digest = blobHash d
          writeBlob graphDir digest d
          pure (nid, (digest, fromIntegral (length d)))
    imported <- withSQLiteGraph False graphDir \g ->
      withTransaction g Writing id \tx -> do
        for_ (keys nodes) (Store.touchNode tx)
        let edges =
              [ Edge node.nid c.transition c.node
              | node <- toList nodes,
                c <- toList node.outgoing
              ]
        for_ edges (Store.insertEdge tx)
        for_ values \(nid, value) -> Store.setStoredData tx nid (Just value)
        pure (Imported (length nodes) (length edges) (length values))
    renameDirectory graphDir target
    removeDirectoryRecursive building
    pure imported
  where
    checkTarget target = do
      let parent = takeDirectory target
      unlessM (doesDirectoryExist parent) . throwIO . OtherError $
        "there is no directory "
          <> pack parent
          <> " to make the SQLite graph "
          <> pack target
          <> " in (no-parent-directory); create it first"
      whenM (doesPathExist target) (targetIsEmpty target)
    targetIsEmpty target = do
      isDirectory <- doesDirectoryExist target
      isEmpty <- if isDirectory then null <$> listDirectory target else pure False
      unless isEmpty . throwIO . OtherError $
        "there is something at "
          <> pack target
          <> " already (target-exists); give a directory that is not there,"
          <> " or an empty one, for the SQLite graph"
    readDataFile path =
      (Just <$> readFile path) `catch` \e ->
        if isDoesNotExistError e then pure Nothing else throwIO e

spec_importNodeFiles :: Spec
spec_importNodeFiles = do
  let simple = "../examples/simple.g"
      -- every node with its edges and data
      labelText :: Connect' NID String -> Connect Text
      labelText c = Connect (pack c.transition) c.node
      ofNodeFiles :: FilePath -> IO (Map NID (Set (Connect Text), Set (Connect Text), Maybe ByteString))
      ofNodeFiles dir =
        readGraph dir >>= either fail \graph ->
          pure . mapFromList $
            [ (n.nid, (mapSet labelText n.incoming, mapSet labelText n.outgoing, n.augmentation))
            | n <- nodesOf graph
            ]
      ofSQLite dir = withSQLiteGraph False dir \g -> withTransaction g Reading id \tx -> do
        nids <- Store.allNodes tx
        mapFromList <$> for (toList nids) \nid -> do
          n <- Store.nodeMetadata tx nid
          d <- Store.nodeData tx nid
          pure (nid, (maybe mempty (.incoming) n, maybe mempty (.outgoing) n, d))
      edgesOf dir = withSQLiteGraph False dir \g ->
        withTransaction g Reading id (fmap length . Store.allEdges)
  it "imports every node, edge and data of examples/simple.g" $
    withSystemTempDirectory "import" \dir -> do
      let target = dir </> "simple"
      imported <- importNodeFiles simple target
      expected <- ofNodeFiles simple
      ofSQLite target `shouldReturn` expected
      imported.nodes `shouldBe` length expected
      edgesOf target `shouldReturn` imported.edges
      imported.edges
        `shouldBe` sum [length outgoing | (_, outgoing, _) <- toList expected]
      imported.withData `shouldBe` length [() | (_, _, Just _) <- toList expected]
      -- and only the graph is left there
      listDirectory dir `shouldReturn` ["simple"]
  it "imports into an empty directory" $
    withSystemTempDirectory "import" \dir -> do
      let target = dir </> "empty"
      createDirectory target
      _ <- importNodeFiles simple target
      isSQLiteGraph target `shouldReturn` True
  it "refuses a directory that has something in it, and leaves it alone" $
    withSystemTempDirectory "import" \dir -> do
      let target = dir </> "full"
      createDirectory target
      writeFile (target </> "something") "of the user"
      result <- try (importNodeFiles simple target)
      left show (void result :: Either UserError ())
        `shouldBe` Left
          ( "there is something at "
              <> target
              <> " already (target-exists); give a directory that is not"
              <> " there, or an empty one, for the SQLite graph"
          )
      listDirectory target `shouldReturn` ["something"]
      listDirectory dir `shouldReturn` ["full"]
  it "refuses a directory whose parent is not there" $
    withSystemTempDirectory "import" \dir -> do
      let target = dir </> "missing" </> "g"
      result <- try (importNodeFiles simple target)
      left show (void result :: Either UserError ())
        `shouldBe` Left
          ( "there is no directory "
              <> (dir </> "missing")
              <> " to make the SQLite graph "
              <> target
              <> " in (no-parent-directory); create it first"
          )
      listDirectory dir `shouldReturn` []
  it "refuses a damaged graph of node files, and leaves nothing behind" $
    withSystemTempDirectory "import" \dir -> do
      let source = dir </> "damaged.g"
      createDirectory source
      writeFile (source </> "000000000000.json") "{not json"
      result <- try (importNodeFiles source (dir </> "target"))
      left show (void result :: Either UserError ())
        `shouldBe` Left
          ( "the graph of node files at "
              <> source
              <> " is damaged (1 problem) and was not imported"
              <> " (damaged-graph); ge "
              <> source
              <> " -e fsck lists the damage and ge "
              <> source
              <> " -e fix repairs it"
          )
      listDirectory dir `shouldReturn` ["damaged.g"]

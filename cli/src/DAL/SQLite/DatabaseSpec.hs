-- | The identity of a SQLite graph's database, and the actions that a
-- transaction makes.
module DAL.SQLite.DatabaseSpec where

import DAL.Interpreters.SQLiteGraphEditing
import DAL.Interpreters.SQLiteGraphEditingSpec
  ( n1,
    n2,
    n3,
    runOnSQLite,
    runOnSQLiteEither,
    withGraph,
  )
import DAL.RawGraph
import DAL.SQLite.Blobs
import DAL.SQLite.Database
import DAL.SQLite.Store qualified as Store
import Effect.IOWrapper.Echo
import Effectful.State.Dynamic
import Error.Missing
import Error.UserError
import Error.Warn (ignoreWarnings)
import Graph.FreshNID
import Graph.GraphDataEditing
import Graph.GraphMetadataEditing
import Graph.Utils (mergeNode)
import Models.Edge
import MyPrelude
import System.Directory (renameFile)
import System.Random (mkStdGen)
import Utils.Testing
import Utils.Testing.TempGraph

metaOf :: SQLiteGraph -> Text -> IO SQLData
metaOf g key =
  query g.connection "SELECT value FROM meta WHERE key = ?" [SQLText key] >>= \case
    [[value]] -> pure value
    other -> fail ("no " <> unpack key <> ": " <> show other)

deviceOf :: SQLiteGraph -> IO SQLData
deviceOf g = metaOf g "device_id"

edgeTags :: SQLiteGraph -> IO [[SQLData]]
edgeTags g =
  query g.connection "SELECT device, seq, idx FROM edge ORDER BY device, seq, idx" []

spec_mergeNode :: Spec
spec_mergeNode =
  it "adds only the edges that the survivor lacks, and leaves its data" $
    withGraph \g -> do
      let n4 = smallNID 4
      runOnSQLite g do
        insertEdge @Text (Edge n1 "x" n3)
        insertEdge @Text (Edge n1 "s" n4)
        insertEdge @Text (Edge n2 "s" n4)
        insertEdge @Text (Edge n2 "y" n3)
        insertEdge @Text (Edge n1 "to" n2)
        insertEdge @Text (Edge n3 "in" n2)
        writeRawData n1 "kept"
      SQLBlob device <- deviceOf g
      SQLInteger seqNumber <- subtractOne <$> metaOf g "next_seq"
      -- the edge between the two becomes a self loop; those that n1 has
      -- (to n4 by s) are neither removed nor added
      actionsOf g (mergeNode @Text n1 n2)
        `shouldReturn` [ AddEdge (Edge n1 "to" n1),
                         AddEdge (Edge n1 "y" n3),
                         AddEdge (Edge n3 "in" n1),
                         RemoveEdge (Edge n1 "to" n2) [Tag device seqNumber 8],
                         RemoveEdge (Edge n2 "s" n4) [Tag device seqNumber 6],
                         RemoveEdge (Edge n2 "y" n3) [Tag device seqNumber 7],
                         RemoveEdge (Edge n3 "in" n2) [Tag device seqNumber 9],
                         RemoveNode n2 [Tag device seqNumber 5]
                       ]
      runOnSQLite g (getRawData n1) `shouldReturn` Just "kept"
  where
    subtractOne = \case
      SQLInteger n -> SQLInteger (n - 1)
      other -> other
    -- run in one transaction, giving the actions that it made
    actionsOf g action =
      runOnSQLite g do
        () <-
          (evalStateLocal (mkStdGen 0) . runErrorNoCallStack @Missing . runFreshNIDRandom) action
            >>= either (throwText . tshow) pure
        liftIO (withTransaction g Writing id pendingActions)

spec_takeNewIdentity :: Spec
spec_takeNewIdentity = do
  let -- a copy: what it records as its copy marker is not its own
      copied dir =
        withSQLiteGraph False dir \g ->
          execute
            g.connection
            "UPDATE meta SET value = zeroblob(24) WHERE key = 'copy_marker'"
            []
      reading g = readingSQLiteGraph g Store.allNodes
  it "gives a copy a new device id, and keeps its tags" $
    withEmptySQLiteGraph \dir -> do
      (old, tags) <- withSQLiteGraph False dir \g -> do
        runOnSQLite g (insertEdge @Text (Edge n1 "x" n2))
        (,) <$> deviceOf g <*> edgeTags g
      copied dir
      withSQLiteGraph False dir \g -> do
        runOnSQLite g (pure ())
        deviceOf g `shouldNotReturn` old
        edgeTags g `shouldReturn` tags
        metaOf g "next_seq" `shouldReturn` SQLInteger 2
  it "keeps its identity when it is not a copy" $ withEmptySQLiteGraph \dir -> do
    old <- withSQLiteGraph False dir deviceOf
    withSQLiteGraph False dir \g -> do
      runOnSQLite g (pure ())
      deviceOf g `shouldReturn` old
  it "takes none in a transaction that only reads, but before the first write" $
    withEmptySQLiteGraph \dir -> do
      old <- withSQLiteGraph False dir deviceOf
      copied dir
      withSQLiteGraph False dir \g -> do
        _ <- reading g
        deviceOf g `shouldReturn` old
        runOnSQLite g (pure ())
        deviceOf g `shouldNotReturn` old
  it "checks a copy only once its maintenance is done" $
    withEmptySQLiteGraph \dir -> do
      old <- withSQLiteGraph False dir deviceOf
      copied dir
      withSQLiteGraph False dir \g -> do
        let setMaintenance value =
              execute g.connection "UPDATE meta SET value = ? WHERE key = 'maintenance'" [value]
        setMaintenance (SQLText "rebuilding")
        _ <- runOnSQLiteEither g (touchNode @Text n1)
        deviceOf g `shouldReturn` old
        setMaintenance SQLNull
        runOnSQLite g (touchNode @Text n1)
        deviceOf g `shouldNotReturn` old
  it "takes none in a dry run, which writes nothing" $ withEmptySQLiteGraph \dir -> do
    old <- withSQLiteGraph False dir deviceOf
    copied dir
    withSQLiteGraph True dir \g -> do
      runOnSQLite g (pure ())
      deviceOf g `shouldReturn` old

spec_inOneTransaction :: Spec
spec_inOneTransaction = do
  it "prints what a transaction that ran again printed once, after it ended" $
    withGraph \g -> do
      printed <- newIORef ([] :: [(String, Bool)])
      runs <- newIORef (0 :: Int)
      writes <- newGraphWrites
      let collecting = interpret \_ (Echo s) -> do
            during <- liftIO (inTransaction g)
            modifyIORef printed ((s, during) :)
      result <-
        runEff
          . runErrorNoCallStack @UserError
          . runRawGraphWith (pure g.directory) (SQLiteStore g) writes
          . ignoreWarnings @UserError
          . collecting
          . inOneTransaction g
          $ runGraphEditingSQLite g Writing do
            modifyIORef runs (+ 1)
            echo "writing"
            -- rolled back until the blob is stored
            writeRawData n1 "new"
      left show result `shouldBe` Right ()
      readIORef runs `shouldReturn` 2
      readIORef printed `shouldReturn` [("writing", False)]
  it "says that the data is not on this device in local mode" $ withGraph \g -> do
    runOnSQLite g (writeRawData n1 "local")
    renameFile (blobPath g.directory (blobHash "local")) (g.directory </> "elsewhere")
    result <- runOnSQLiteEither g (getRawData n1)
    left show (void result)
      `shouldBe` Left
        ( "the data of @000000000001 is not on this device (blob-not-downloaded "
            <> unpack (hashHex (blobHash "local"))
            <> ")"
        )

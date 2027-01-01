module DAL.Interpreters.GraphEditingSpec where

import Control.Concurrent (forkIO, myThreadId, threadDelay)
import Control.Exception qualified as E
import DAL.DTO (nodeToDTO)
import DAL.DirectoryFormat (legacyNodeDataFile, metadataFile)
import DAL.FileSystemOperations.Data
import DAL.FileSystemOperations.Metadata
import DAL.FileSystemOperations.MetadataWriteDiff
import DAL.Interpreters.GraphEditing
import DAL.Log.ContentHash (contentHash)
import DAL.RawGraph
import DAL.Serialization (doesNodeExist, serializeNodeEx)
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as B
import Effectful.State.Dynamic
import Error.UserError
import Error.Warn
import Graph.GraphDataEditing
import Graph.GraphMetadataEditing
import Models.Connect
import Models.Damage
import Models.Edge
import Models.FileData
import Models.NID
import Models.Node
import MyPrelude
import System.Directory
  ( createDirectory,
    createFileLink,
    doesDirectoryExist,
    doesFileExist,
    doesPathExist,
    emptyPermissions,
    getPermissions,
    listDirectory,
    pathIsSymbolicLink,
    removeFile,
    renameFile,
    setOwnerWritable,
    setPermissions,
  )
import System.FilePath (takeFileName)
import System.Posix.Files (createNamedPipe)
import System.Posix.IO (OpenMode (ReadWrite), closeFd, defaultFileFlags, openFd)
import System.Posix.IO.ByteString (fdWrite)
import Utils.Testing hiding (node)
import Utils.Testing.TempGraph

n1, n2 :: NID
n1 = smallNID 1
n2 = smallNID 2

-- | What a transaction on a graph on disk runs in
type OnDiskFiles =
  [ GraphMetadataFilesystemOperations,
    GraphMetadataFilesystemOperationsWriteDiff,
    GraphDataFilesystemOperations,
    RawGraph,
    State DamageReadPast,
    Warn UserError,
    Error UserError,
    IOE
  ]

type OnDisk = GraphMetadataEditing' Text : GraphDataEditing : OnDiskFiles

-- | Run something against a graph on disk as one command line does: its
-- result and the warnings it gave. With @dry@, as @--dry-run@ does it.
runCommandLine ::
  Bool -> FilePath -> Eff OnDiskFiles a -> IO (Either UserError a, [String])
runCommandLine dry dir action = do
  warnings <- newIORef []
  let collectWarnings = interpret \_ -> \case
        Warn e -> liftIO $ modifyIORef warnings (show (e :: UserError) :)
      files
        | dry =
            runGraphDataFilesystemOperationsDryRun
              . runGraphMetadataFilesystemOperationsWriteDiffDryRun
              . runGraphMetadataFilesystemOperationsDryRun True
        | otherwise =
            runGraphDataFilesystemOperationsIO
              . runGraphMetadataFilesystemOperationsWriteDiffIO
              . runGraphMetadataFilesystemOperationsIO True
  result <-
    runEff
      . runErrorNoCallStack @UserError
      . collectWarnings
      . evalStateLocal noDamageReadPast
      . runRawGraphWithPath dir
      . files
      $ warningOfDamageReadPast action
  (result,) . reverse <$> readIORef warnings

-- | Run an action as one transaction against a graph on disk.
runOnDiskEither :: FilePath -> Eff OnDisk a -> IO (Either UserError a)
runOnDiskEither dir =
  fmap fst . runCommandLine False dir . runGraphEditingTransactionally

-- | Like 'runOnDiskEither', but as @--dry-run@ does it.
runDryEither :: FilePath -> Eff OnDisk a -> IO (Either UserError a)
runDryEither dir =
  fmap fst . runCommandLine True dir . runGraphEditingTransactionally

runOnDisk :: FilePath -> Eff OnDisk a -> IO a
runOnDisk dir = runOnDiskEither dir >=> either (fail . show) pure

spec_runGraphEditingTransactionally :: Spec
spec_runGraphEditingTransactionally = do
  it "writes metadata and data when the action finishes" do
    withEmptyTempGraph \dir -> do
      _ <- runOnDisk dir do
        insertEdge @Text (Edge n1 "x" n2)
        writeRawData n2 "hello"
      result <- runOnDisk dir $ (,) <$> getNodeMetadata @Text n1 <*> getRawData n2
      fmap (.outgoing) (fst result)
        `shouldBe` Just (singletonSet (Connect "x" n2))
      snd result `shouldBe` Just (Left "hello")
  it "reads its own writes before they are written" do
    withEmptyTempGraph \dir -> do
      result <- runOnDisk dir do
        writeRawData n1 "pending"
        touchNode @Text n2
        (,) <$> getRawData n1 <*> listNodes @Text
      result `shouldBe` (Just (Left "pending"), setFromList [nilNID, n2])
  it "copies data only to a node that is there, as every store does" do
    withEmptyTempGraph \dir -> do
      _ <- runOnDisk dir do
        touchNode @Text n1
        writeRawData n1 "data"
      _ <- runOnDisk dir $ copyRawData n1 n2
      doesFileExist (legacyNodeDataFile dir n2) `shouldReturn` False
      runOnDisk dir (listNodes @Text) `shouldReturn` setFromList [nilNID, n1]
      _ <- runOnDisk dir $ touchNode @Text n2 >> copyRawData n1 n2
      runOnDisk dir (getRawData n2) `shouldReturn` Just (Left "data")
  it "swaps data only between nodes that are there, as every store does" do
    withEmptyTempGraph \dir -> do
      _ <- runOnDisk dir do
        touchNode @Text n1
        writeRawData n1 "data"
      _ <- runOnDisk dir $ swapRawData n1 n2
      runOnDisk dir (getRawData n1) `shouldReturn` Just (Left "data")
      doesFileExist (legacyNodeDataFile dir n2) `shouldReturn` False
      _ <- runOnDisk dir $ touchNode @Text n2 >> swapRawData n1 n2
      runOnDisk dir ((,) <$> getRawData n1 <*> getRawData n2)
        `shouldReturn` (Nothing, Just (Left "data"))
  it "deletes a node's data with the node" do
    withEmptyTempGraph \dir -> do
      _ <- runOnDisk dir do
        touchNode @Text n1
        writeRawData n1 "data"
      _ <- runOnDisk dir $ deleteNode @Text n1
      doesFileExist (legacyNodeDataFile dir n1) `shouldReturn` False
      runOnDisk dir (listNodes @Text) `shouldReturn` singletonSet nilNID
  it "removes a deleted node's edges from its neighbors" do
    withEmptyTempGraph \dir -> do
      runOnDisk dir $ insertEdge @Text (Edge n1 "x" n2)
      runOnDisk dir . void $ deleteNode @Text n2
      fmap (.outgoing)
        <$> runOnDisk dir (getNodeMetadata @Text n1)
          `shouldReturn` Just mempty
  it "creates a node again after deleting it" do
    withEmptyTempGraph \dir -> do
      runOnDisk dir $ insertEdge @Text (Edge n1 "x" n2)
      runOnDisk dir do
        void $ deleteNode @Text n1
        insertEdge @Text (Edge n2 "y" n1)
      node1 <- runOnDisk dir $ getNodeMetadata @Text n1
      fmap (.incoming) node1 `shouldBe` Just (singletonSet (Connect "y" n2))
      fmap (.outgoing) node1 `shouldBe` Just mempty
  it "deletes an edge between nodes it hasn't read" do
    withEmptyTempGraph \dir -> do
      runOnDisk dir $ insertEdge @Text (Edge n1 "x" n2)
      runOnDisk dir $ deleteEdge @Text (Edge n1 "x" n2)
      result <- runOnDisk dir $ traverse (getNodeMetadata @Text) [n1, n2]
      map (fmap (\n -> (n.incoming, n.outgoing))) result
        `shouldBe` [Just (mempty, mempty), Just (mempty, mempty)]
  it "doesn't create a node by deleting one of its edges" do
    withEmptyTempGraph \dir -> do
      result <- runOnDisk dir do
        deleteEdge @Text (Edge n1 "x" n2)
        (,) <$> listNodes @Text <*> getNodeMetadata @Text n1
      result `shouldBe` (singletonSet nilNID, Nothing)
      runOnDisk dir (listNodes @Text) `shouldReturn` singletonSet nilNID
  it "deletes an edge of a node that it read and found missing" do
    withEmptyTempGraph \dir -> do
      result <- runOnDisk dir do
        missing <- getNodeMetadata @Text n1
        deleteEdge @Text (Edge n1 "x" n2)
        (missing,) <$> getNodeMetadata @Text n1
      result `shouldBe` (Nothing, Nothing)
      runOnDisk dir (listNodes @Text) `shouldReturn` singletonSet nilNID
  it "doesn't take a node file that it can't read for a missing node" do
    withEmptyTempGraph \dir -> do
      runOnDisk dir $ insertEdge @Text (Edge nilNID "x" n1)
      let file = metadataFile dir n1
      readable <- getPermissions file
      before <- B.readFile file
      let unreadable :: IO a -> IO a
          unreadable action =
            bracket_
              (setPermissions file emptyPermissions)
              (setPermissions file readable)
              action
          refusedForIt = \case
            Left (DamagedGraph (UnparsableNodeFile nid reason :| [])) ->
              nid == n1 && "there is no permission to read it (" `isPrefixOf` reason
            _ -> False
      -- it is read as a node that is there, of which no edge is known
      unreadable (runOnDisk dir (getNodeMetadata @Text n1))
        `shouldReturn` Just (emptyNode n1)
      -- a change that read it is refused
      unreadable (runOnDiskEither dir (getNodeMetadata @Text n1 >> touchNode @Text n2))
        >>= (`shouldSatisfy` refusedForIt)
      -- and so is a change that writes it without having read it
      unreadable (runOnDiskEither dir (insertEdge @Text (Edge n2 "y" n1)))
        >>= (`shouldSatisfy` refusedForIt)
      B.readFile file `shouldReturn` before
      doesFileExist (metadataFile dir n2) `shouldReturn` False
  it "doesn't take a symbolic link that leads nowhere for a missing node" do
    withEmptyTempGraph \dir -> do
      let file = metadataFile dir n1
          target = dir </> "elsewhere"
          refusedForIt = \case
            Left (DamagedGraph (UnparsableNodeFile nid reason :| [])) ->
              nid == n1 && "symbolic link" `isInfixOf` reason
            _ -> False
      createFileLink target file
      doesNodeExist dir n1 `shouldReturn` True
      -- it is read as a node that is there, of which no edge is known
      runOnDisk dir (getNodeMetadata @Text n1) `shouldReturn` Just (emptyNode n1)
      -- nothing is written through it: neither by a change that read it
      runOnDiskEither dir (getNodeMetadata @Text n1 >> touchNode @Text n1)
        >>= (`shouldSatisfy` refusedForIt)
      -- nor by one that writes it without having read it
      runOnDiskEither dir (touchNode @Text n1) >>= (`shouldSatisfy` refusedForIt)
      runOnDiskEither dir (insertEdge @Text (Edge nilNID "y" n1))
        >>= (`shouldSatisfy` refusedForIt)
      doesPathExist target `shouldReturn` False
      pathIsSymbolicLink file `shouldReturn` True
      runOnDisk dir (getNodeMetadata @Text nilNID)
        `shouldReturn` Just (emptyNode nilNID)
  it "uses a symbolic link to a node file as that node file" do
    withEmptyTempGraph \dir -> do
      let target = dir </> "elsewhere"
      runOnDisk dir $ insertEdge @Text (Edge nilNID "x" n1)
      renameFile (metadataFile dir n1) target
      createFileLink target (metadataFile dir n1)
      runOnDisk dir $ insertEdge @Text (Edge n1 "y" n2)
      node1 <- runOnDisk dir (getNodeMetadata @Text n1)
      fmap (.outgoing) node1 `shouldBe` Just (singletonSet (Connect "y" n2))
      fmap (.incoming) node1 `shouldBe` Just (singletonSet (Connect "x" nilNID))
      pathIsSymbolicLink (metadataFile dir n1) `shouldReturn` True
  it "doesn't take a directory named like a node file for a missing node" do
    withEmptyTempGraph \dir -> do
      createDirectory (metadataFile dir n1)
      doesNodeExist dir n1 `shouldReturn` True
      doesNodeExist dir n2 `shouldReturn` False
      runOnDisk dir (getNodeMetadata @Text n1) `shouldReturn` Just (emptyNode n1)
      runOnDiskEither dir (touchNode @Text n1) >>= \case
        Left (DamagedGraph (UnparsableNodeFile nid reason :| [])) -> do
          nid `shouldBe` n1
          reason `shouldStartWith` "it is not a file but a directory ("
        _ -> expectationFailure "the change was not refused"
      doesDirectoryExist (metadataFile dir n1) `shouldReturn` True
  describe "the files that fix kept of a node's file" do
    let kept dir nid suffix = metadataFile dir nid <> ".unparsable" <> suffix
        hub dir = do
          runOnDisk dir do
            insertEdge @Text (Edge nilNID "x" n1)
            insertEdge @Text (Edge n1 "y" n2)
            writeRawData n1 "data"
    it "are deleted with the node, and no file that is only named like one" $
      withEmptyTempGraph \dir -> do
        hub dir
        for_ ["", "-2", "-3", "-5", ".txt", "-old"] \suffix ->
          B.writeFile (kept dir n1 suffix) "{not json"
        createDirectory (kept dir n1 "-4")
        (result, warnings) <-
          runCommandLine False dir (runGraphEditingTransactionally (deleteNode @Text n1))
        result `shouldSatisfy` isRight
        warnings `shouldBe` []
        -- their names are tried in order until one is no file, so the ones
        -- after that are left over (fsck reports those)
        (sort . filter ("000000000001." `isPrefixOf`) <$> listDirectory dir)
          `shouldReturn` [ "000000000001.json.unparsable-4",
                           "000000000001.json.unparsable-5",
                           "000000000001.json.unparsable-old",
                           "000000000001.json.unparsable.txt"
                         ]
    it "stay if the change is refused" $
      withEmptyTempGraph \dir -> do
        hub dir
        B.writeFile (kept dir n1 "") "{not json"
        B.writeFile (metadataFile dir n2) "{not json"
        runOnDiskEither dir (deleteNode @Text n1) >>= (`shouldSatisfy` isLeft)
        doesFileExist (kept dir n1 "") `shouldReturn` True
        doesFileExist (metadataFile dir n1) `shouldReturn` True
    it "don't undo the change if one of them can't be removed: it warns" $
      withEmptyTempGraph \dir -> do
        hub dir
        B.writeFile (kept dir n1 "") "{not json"
        B.writeFile (kept dir n1 "-2") "{nor this"
        warnings <- newIORef []
        let collectWarnings = interpret @(Warn UserError) \_ -> \case
              Warn e -> liftIO $ modifyIORef warnings (show (e :: UserError) :)
            -- the first one can't be removed
            removing file
              | ".unparsable" `isSuffixOf` file =
                  liftIO . ioError $
                    mkIOError permissionErrorType "removeLink" Nothing (Just file)
              | otherwise = liftIO (removeFile file)
        result <-
          runEff
            . runErrorNoCallStack @UserError
            . collectWarnings
            . evalStateLocal noDamageReadPast
            . runRawGraphWithPath dir
            . runGraphDataFilesystemOperationsIO
            . writingGraphDiffsRemovingKeptWith removing
            . runGraphMetadataFilesystemOperationsIO True
            $ runGraphEditingTransactionally (deleteNode @Text n1)
        result `shouldSatisfy` isRight
        -- the node, its data and its edges are gone
        (sort <$> listDirectory dir)
          `shouldReturn` [ "000000000000.json",
                           "000000000001.json.unparsable",
                           "000000000002.json"
                         ]
        runOnDisk dir (traverse (getNodeMetadata @Text) [nilNID, n2])
          `shouldReturn` [Just (emptyNode nilNID), Just (emptyNode n2)]
        readIORef warnings
          `shouldReturn` [ "warning: the node was deleted, but"
                             <> " 000000000001.json.unparsable, which fix had"
                             <> " kept of its file, could not be removed: there"
                             <> " is no permission to remove it ("
                             <> kept dir n1 ""
                             <> ": permission denied). It is left"
                             <> " over, and fsck will report it."
                         ]
  it "writes nothing if the action fails" do
    withEmptyTempGraph \dir -> do
      _ <- runOnDiskEither dir do
        touchNode @Text n1
        writeRawData n1 "data"
        throwText "failed"
      doesFileExist (legacyNodeDataFile dir n1) `shouldReturn` False
      runOnDisk dir (listNodes @Text) `shouldReturn` singletonSet nilNID
  describe "a change that can't write all of its files" do
    let -- the origin -a-> n1
        withOriginToN1 test = withEmptyTempGraph \dir -> do
          runOnDisk dir $ insertEdge @Text (Edge nilNID "a" n1)
          test dir
        -- the file or directory can't be written while the action runs
        readOnly :: FilePath -> IO a -> IO a
        readOnly path action = do
          was <- getPermissions path
          bracket_
            (setPermissions path (setOwnerWritable False was))
            (setPermissions path was)
            action
        endsWith result expected = case result of
          Left e -> expected e
          Right _ -> expectationFailure "the change was not refused"
    it "is refused before anything is written if a file to replace can't be" $
      withOriginToN1 \dir -> readOnly (metadataFile dir n1) do
        before <- directoryContents dir
        -- n2 can be created; n1 can't be replaced
        for_ [runOnDiskEither, runDryEither] \run -> do
          result <- run dir (insertEdge @Text (Edge n1 "b" n2))
          endsWith result \case
            UnwritableChange [(nid, e)] Nothing -> do
              nid `shouldBe` n1
              isPermissionError e `shouldBe` True
              ioeGetFileName e `shouldBe` Just (metadataFile dir n1)
            e -> expectationFailure ("refused with " <> show e)
          directoryContents dir `shouldReturn` before
    it "is refused before anything is written if a file is to be created or deleted in a directory that can't be written" $
      withOriginToN1 \dir -> readOnly dir do
        before <- directoryContents dir
        -- the files of n1 and of the origin can be replaced
        let refusedFor change result = endsWith result \case
              UnwritableChange [] (Just (e, changes)) -> do
                toList changes `shouldBe` change
                isPermissionError e `shouldBe` True
                ioeGetFileName e `shouldBe` Just dir
              e -> expectationFailure ("refused with " <> show e)
        runOnDiskEither dir (insertEdge @Text (Edge n1 "b" n2))
          >>= refusedFor [(CreatingFile, n2)]
        runOnDiskEither dir (void (deleteNode @Text n1)) >>= refusedFor [(DeletingFile, n1)]
        -- what replaces files only is written
        runOnDisk dir (insertEdge @Text (Edge n1 "b" nilNID))
        directoryContents dir `shouldNotReturn` before
        keys <$> directoryContents dir `shouldReturn` keys before
    let -- a file that fails to be written although it can be (no space is
        -- left, say)
        failingFor :: [NID] -> FilePath -> FilePath -> IO ()
        failingFor nids dir path =
          when (path `elem` map (metadataFile dir) nids) . ioError $
            mkIOError fullErrorType "writing" Nothing (Just path)
        runFailingFor :: [NID] -> FilePath -> Eff OnDisk a -> IO (Either UserError a)
        runFailingFor nids dir action =
          runEff
            . runErrorNoCallStack @UserError
            . runWarnings
            . evalStateLocal noDamageReadPast
            . runRawGraphWithPath dir
            . runGraphDataFilesystemOperationsIO
            . writingGraphDiffsWith
              ( \path n -> do
                  liftIO (failingFor nids dir path)
                  writeNodeMetadata_ False path n
              )
              ( \path -> do
                  liftIO (failingFor nids dir path)
                  deleteNodeMetadata_ False path
              )
              (liftIO . removeFile)
            . runGraphMetadataFilesystemOperationsIO True
            $ runGraphEditingTransactionally action
        runWarnings :: Eff (Warn UserError : es) b -> Eff es b
        runWarnings = interpret \_ -> \case Warn _ -> pure ()
    it "writes the files that it can, and says which were written and which not" $
      withOriginToN1 \dir -> do
        -- n1 is replaced, n2 created and the origin replaced
        result <- runFailingFor [n2] dir do
          insertEdge @Text (Edge n1 "b" n2)
          insertEdge @Text (Edge nilNID "c" n1)
        endsWith result \case
          e@(ChangeWrittenInPart written ((CreatingFile, nid, IOFail io) :| [])) -> do
            written `shouldBe` [(ReplacingFile, nilNID), (ReplacingFile, n1)]
            nid `shouldBe` n2
            isFullError io `shouldBe` True
            lines (show e)
              `shouldBe` [ "this change was written only in part: some of its"
                             <> " files could not be written, so the graph may be"
                             <> " damaged where it applies (change-written-in-part)",
                           "- 000000000002.json could not be created: there is no"
                             <> " space left for it ("
                             <> metadataFile dir n2
                             <> ": resource exhausted)",
                           "- written as the change has them: 000000000000.json,"
                             <> " 000000000001.json",
                           "fsck lists all such damage; fix repairs it, or says"
                             <> " why it can't"
                         ]
          e -> expectationFailure ("failed with " <> show e)
        fmap (.outgoing)
          <$> runOnDisk dir (getNodeMetadata @Text n1)
            `shouldReturn` Just (singletonSet (Connect "b" n2))
        doesFileExist (metadataFile dir n2) `shouldReturn` False
    it "says that it wrote nothing when no file could be written" $
      withOriginToN1 \dir -> do
        before <- directoryContents dir
        result <- runFailingFor [nilNID, n1] dir (deleteNode @Text n1)
        endsWith result \e -> case e of
          ChangeWrittenInPart [] failed -> do
            [(change, nid) | (change, nid, _) <- toList failed]
              `shouldBe` [(ReplacingFile, nilNID), (DeletingFile, n1)]
            lines (show e)
              `shouldBe` [ "this change was not written: writing its files"
                             <> " failed (change-not-written)",
                           "- 000000000000.json could not be written: there is no"
                             <> " space left for it ("
                             <> metadataFile dir nilNID
                             <> ": resource exhausted)",
                           "- 000000000001.json could not be deleted: there is no"
                             <> " space left for it ("
                             <> metadataFile dir n1
                             <> ": resource exhausted)"
                         ]
          _ -> expectationFailure ("failed with " <> show e)
        directoryContents dir `shouldReturn` before
    it "writes the data of the other nodes, and says whose it couldn't" $
      withOriginToN1 \dir -> do
        -- n1's data is a directory, which can't be removed
        createDirectory (legacyNodeDataFile dir n1)
        B.writeFile (legacyNodeDataFile dir n1 </> "inside") "kept"
        result <- runOnDiskEither dir do
          touchNode @Text n2
          writeRawData n2 "two"
          deleteNode @Text n1
        endsWith result \e -> case e of
          DataNotWritten ((DeletingFile, nid, IOFail io) :| []) [] -> do
            nid `shouldBe` n1
            ioeGetFileName io `shouldBe` Just (legacyNodeDataFile dir n1)
            lines (show e)
              `shouldSatisfy` \case
                [heading, finding] ->
                  heading
                    == "the data of a node could not be changed, though the"
                      <> " rest of the change was written (data-not-written)"
                    && "- the data of @000000000001 could not be removed: "
                      `isPrefixOf` finding
                    && ("(" <> legacyNodeDataFile dir n1 <> ": ") `isInfixOf` finding
                _ -> False
          _ -> expectationFailure ("failed with " <> show e)
        -- the node is deleted, and the other node's data is written
        doesFileExist (metadataFile dir n1) `shouldReturn` False
        runOnDisk dir (getRawData n2) `shouldReturn` Just (Left "two")
  describe "data that a change has for another node" do
    let n3 = smallNID 3
        -- n1 and n2 with data, n3 without
        withThree test = withEmptyTempGraph \dir -> do
          runOnDisk dir do
            for_ [n1, n2, n3] (touchNode @Text)
            writeRawData n1 "one"
            writeRawData n2 "two"
          test dir
        dataOf dir =
          for [n1, n2, n3] \n -> do
            let path = legacyNodeDataFile dir n
            doesFileExist path >>= bool (pure Nothing) (Just <$> B.readFile path)
        -- until it has arrived, which nothing but the change can end then
        interrupting main = do
          _ <- forkIO $ E.throwTo main E.UserInterrupt
          E.uninterruptibleMask_ $ threadDelay 100000
    it "is not deleted if the node that it is for could not get it" $
      withThree \dir -> do
        let -- the disk is full once a part is written
            writingAPart = interpose @GraphDataFilesystemOperations \_ -> \case
              ReadNodeData n extension -> readNodeData n extension
              ReplaceNodeData extension nodes -> replaceNodeData extension nodes
              DeleteNodeData n extension -> deleteNodeData n extension
              NodeDataHasHash n extension digest -> nodeDataHasHash n extension digest
              CopyForNodeData n extension file created -> copyForNodeData n extension file created
              MoveToNodeData n extension copy -> moveToNodeData n extension copy
              RemoveCopy copy -> removeCopy copy
              WriteNodeData n extension d -> do
                writeNodeData n extension (take 1 d)
                throwError . IOFail $
                  mkIOError fullErrorType "writing" Nothing (Just (show n <> extension))
            failsAt source action =
              runCommandLine False dir (writingAPart (runGraphEditingTransactionally action)) >>= \case
                (Left (DataNotWritten ((ReplacingFile, nid, _) :| []) kept), _) ->
                  (nid, kept) `shouldBe` (n3, [takeFileName (legacyNodeDataFile dir source)])
                (result, _) -> expectationFailure ("ended with " <> show result)
        failsAt n2 (swapRawData n2 n3)
        -- as mg does it
        failsAt n1 (copyRawData n1 n3 >> void (deleteNode @Text n1))
        dataOf dir `shouldReturn` [Just "one", Just "two", Nothing]
    it "is written for all of them before an interrupt ends the change" $
      withThree \dir -> do
        main <- myThreadId
        let interrupted = interpose @GraphDataFilesystemOperations \_ -> \case
              ReadNodeData n extension -> readNodeData n extension
              ReplaceNodeData extension nodes -> do
                liftIO (interrupting main)
                replaceNodeData extension nodes
              DeleteNodeData n extension -> deleteNodeData n extension
              NodeDataHasHash n extension digest -> nodeDataHasHash n extension digest
              CopyForNodeData n extension file created -> copyForNodeData n extension file created
              MoveToNodeData n extension copy -> moveToNodeData n extension copy
              RemoveCopy copy -> removeCopy copy
              WriteNodeData n extension d -> writeNodeData n extension d
        runCommandLine False dir (interrupted (runGraphEditingTransactionally (swapRawData n1 n2)))
          `shouldThrow` (== E.UserInterrupt)
        dataOf dir `shouldReturn` [Just "two", Just "one", Nothing]
    for_
      [ ("mg", copyRawData n1 n3 >> void (deleteNode @Text n1), [Nothing, Just "two", Just "one"]),
        -- its data is nowhere else
        ( "text",
          insertEdge (Edge n1 ("note" :: Text) n3) >> writeRawData n3 "typed",
          [Just "one", Just "two", Just "typed"]
        )
      ]
      \(command, action, expected) ->
        it ("is written if an interrupt arrives when the node files are, as by " <> command) $
          withThree \dir -> do
            main <- myThreadId
            sent <- newIORef False
            let interruptingOnce =
                  liftIO $ atomicModifyIORef' sent (True,) >>= (`unless` interrupting main)
            ( runEff
                . runErrorNoCallStack @UserError
                . interpret @(Warn UserError) (\_ (Warn _) -> pure ())
                . evalStateLocal noDamageReadPast
                . runRawGraphWithPath dir
                . runGraphDataFilesystemOperationsIO
                . writingGraphDiffsWith
                  (\path node -> interruptingOnce >> writeNodeMetadata_ False path node)
                  (\path -> interruptingOnce >> deleteNodeMetadata_ False path)
                  (liftIO . removeFile)
                . runGraphMetadataFilesystemOperationsIO True
                $ runGraphEditingTransactionally action
              )
              `shouldThrow` (== E.UserInterrupt)
            dataOf dir `shouldReturn` expected
  describe "the data of a file" do
    let ofFile dir content = do
          let path = dir </> "so\ESCurce"
          B.writeFile path content
          pure (FileData path (contentHash content) (fromIntegral (length content)))
    it "is copied to a node without data, and replaces other data" $
      withEmptyTempGraph \dir -> withSystemTempDirectory "source" \scratch -> do
        new <- ofFile scratch "new"
        runOnDisk dir do
          for_ [n1, n2] (touchNode @Text)
          writeRawData n1 "old"
        copied <- runOnDisk dir do
          -- twice, as of two files with the same content
          for_ [n1, n1, n2, n2] (`writeDataOfFile` new)
          traverse getRawData [n1, n2]
        copied `shouldBe` [Just (Left "new"), Just (Left "new")]
        runOnDisk dir (traverse getRawData [n1, n2]) `shouldReturn` copied
        -- that it is there already is seen without the file
        removeFile new.path
        runOnDisk dir (for_ [n1, n2] (`writeDataOfFile` new))
        runOnDisk dir (traverse getRawData [n1, n2]) `shouldReturn` copied
    it "isn't written if the file has changed since it was hashed" $
      withEmptyTempGraph \dir -> withSystemTempDirectory "source" \scratch -> do
        new <- ofFile scratch "new"
        _ <- ofFile scratch "newer"
        before <- directoryContents dir
        result <- runOnDiskEither dir (touchNode @Text n1 >> writeDataOfFile n1 new)
        either show (const "") result
          `shouldBe` map printableChar new.path
          <> " changed while it was imported, so nothing was; import it again (source-changed)"
        directoryContents dir `shouldReturn` before
    it "isn't written if a sync changes a node file during the copy" $
      withEmptyTempGraph \dir -> withSystemTempDirectory "source" \scratch -> do
        new <- ofFile scratch "new"
        synced <- newIORef mempty
        let syncing = interpose @GraphDataFilesystemOperations \env -> \case
              CopyForNodeData n extension f created -> do
                copy <- copyForNodeData n extension f created
                liftIO do
                  runOnDisk dir $ insertEdge @Text (Edge nilNID "synced" n2)
                  directoryContents dir >>= writeIORef synced . deleteMap (takeFileName copy.path)
                pure copy
              op -> passthrough env op
        (result, _) <-
          runCommandLine False dir . syncing $ runGraphEditingTransactionally do
            _ <- getNodeMetadata @Text nilNID
            insertEdge @Text (Edge nilNID "imported" n1)
            writeDataOfFile n1 new
        either show (const "") result `shouldContain` "(changed-meanwhile)"
        expected <- readIORef synced
        directoryContents dir `shouldReturn` expected
    it "is no longer copied after an interrupt, and then nothing is written" $
      withEmptyTempGraph \dir -> withSystemTempDirectory "source" \scratch -> do
        let path = scratch </> "pipe"
            part = B.replicate 1000 7
        before <- directoryContents dir
        createNamedPipe path 0o600
        -- (open for reading too, so that it waits for no reader)
        writer <- openFd path ReadWrite defaultFileFlags
        _ <- fdWrite writer part
        copying <-
          async . runOnDisk dir $
            touchNode @Text n1 >> writeDataOfFile n1 (FileData path (contentHash part) 1000)
        let began = (/= keysSet before) . setFromList <$> listDirectory dir
        waitUntil began
        -- the end of the pipe, for a copy that goes on, which only something to
        -- read wakes
        _ <- forkIO (threadDelay 2000000 >> void (fdWrite writer "x") >> closeFd writer)
        E.throwTo (asyncThreadId copying) E.UserInterrupt
        wait copying `shouldThrow` (== E.UserInterrupt)
        directoryContents dir `shouldReturn` before
  it "is refused when a file that it read was changed meanwhile, naming it" do
    withEmptyTempGraph \dir -> do
      runOnDisk dir $ insertEdge @Text (Edge nilNID "a" n1)
      result <- runOnDiskEither dir do
        _ <- getNodeMetadata @Text n1
        -- as another program does
        liftIO . runOnDisk dir $ insertEdge @Text (Edge n1 "z" n2)
        touchNode @Text (smallNID 3)
      case result of
        Left e@(ChangedMeanwhile (nid :| [])) -> do
          nid `shouldBe` n1
          show e
            `shouldBe` "this change was not written: 000000000001.json is no"
            <> " longer as the change read it: something else, another program"
            <> " or a sync, changed it meanwhile (changed-meanwhile). Nothing of"
            <> " the change was written; run the command again"
        _ -> expectationFailure ("ended with " <> show result)
      doesFileExist (metadataFile dir (smallNID 3)) `shouldReturn` False

-- | Wait until the condition holds
waitUntil :: IO Bool -> IO ()
waitUntil condition = unlessM condition (threadDelay 1000 >> waitUntil condition)

-- | Every file of a directory with its content
directoryContents :: FilePath -> IO (Map FilePath ByteString)
directoryContents dir = do
  files <- listDirectory dir
  mapFromList <$> for files \file -> (file,) <$> B.readFile (dir </> file)

spec_transactionOnDamagedGraph :: Spec
spec_transactionOnDamagedGraph = do
  let write :: FilePath -> Node Text () -> IO ()
      write dir n = serializeNodeEx (n $> Nothing) dir
      -- the origin -a-> n1, and an edge the origin -b-> n1 that only n1
      -- records
      withOneSidedEdge :: (FilePath -> IO ()) -> IO ()
      withOneSidedEdge test = withEmptyTempGraph \dir -> do
        write dir $
          emptyNode nilNID & #outgoing .~ setFromList [Connect "a" n1]
        write dir $
          emptyNode n1
            & #incoming .~ setFromList [Connect "a" nilNID, Connect "b" nilNID]
        test dir
      oneSided = OneSidedEdge IncomingRecord (Edge nilNID "b" n1)
      -- the origin -a-> n1 and the origin -c-> n2, and no file for n2
      withMissingFile :: (FilePath -> IO ()) -> IO ()
      withMissingFile test = withEmptyTempGraph \dir -> do
        write dir $
          emptyNode nilNID
            & #outgoing .~ setFromList [Connect "a" n1, Connect "c" n2]
        write dir $ emptyNode n1 & #incoming .~ setFromList [Connect "a" nilNID]
        test dir
      toMissing = EdgeToMissingNode OutgoingRecord (Edge nilNID "c" n2)
      -- the origin -a-> n1, whose file says it is n2
      withOtherId :: (FilePath -> IO ()) -> IO ()
      withOtherId test = withEmptyTempGraph \dir -> do
        write dir $
          emptyNode nilNID & #outgoing .~ setFromList [Connect "a" n1]
        let saysN2 :: Node Text ()
            saysN2 = emptyNode n2 & #incoming .~ setFromList [Connect "a" nilNID]
        B.writeFile (metadataFile dir n1) . toStrict . Aeson.encode $
          nodeToDTO saysN2
        test dir
      refusedWithoutWriting ::
        ((FilePath -> IO ()) -> IO ()) ->
        [Damage] ->
        Eff OnDisk () ->
        (FilePath -> Eff OnDisk () -> IO (Either UserError ())) ->
        IO ()
      refusedWithoutWriting withGraph damage change run = withGraph \dir -> do
        before <- directoryContents dir
        result <- run dir change
        case result of
          Left (DamagedGraph found) -> toList found `shouldBe` damage
          Left e -> expectationFailure $ "failed with another error: " <> show e
          Right () -> expectationFailure "the transaction didn't fail"
        directoryContents dir `shouldReturn` before
      editAfterReadingBoth :: Eff OnDisk ()
      editAfterReadingBoth = do
        _ <- getNodeMetadata @Text n1
        _ <- getNodeMetadata @Text nilNID
        insertEdge @Text (Edge n2 "x" (smallNID 3))
        writeRawData n2 "data"
      reading :: [NID] -> Eff OnDisk ()
      reading = traverse_ (getNodeMetadata @Text)
  describe "a change" do
    it "is refused when two nodes it read disagree about an edge" $
      refusedWithoutWriting
        withOneSidedEdge
        [oneSided]
        editAfterReadingBoth
        runOnDiskEither
    it "is refused in the same way in a dry run" $
      refusedWithoutWriting
        withOneSidedEdge
        [oneSided]
        editAfterReadingBoth
        runDryEither
    it "is refused whichever of the two nodes it read first" $
      refusedWithoutWriting
        withOneSidedEdge
        [oneSided]
        (reading [nilNID, n1] >> touchNode @Text n2)
        runOnDiskEither
    it "is refused when the nodes it writes without reading them disagree" $
      refusedWithoutWriting
        withOneSidedEdge
        [oneSided]
        (insertEdge @Text (Edge nilNID "x" n1))
        runOnDiskEither
    it "is refused when a node it read has an edge to a node without a file" $
      refusedWithoutWriting
        withMissingFile
        [toMissing]
        (reading [nilNID, n2] >> touchNode @Text (smallNID 3))
        runOnDiskEither
    it "is refused when it removes the record of an edge to a node without a file" $
      refusedWithoutWriting
        withMissingFile
        [toMissing]
        (reading [nilNID, n2] >> deleteEdge @Text (Edge nilNID "c" n2))
        runOnDiskEither
    it "is refused when it would create a node that a node it read refers to" $
      refusedWithoutWriting
        withMissingFile
        [toMissing]
        (reading [nilNID] >> insertEdge @Text (Edge n2 "x" (smallNID 3)))
        runOnDiskEither
    it "is refused when a file it read says it is another node" $
      refusedWithoutWriting
        withOtherId
        [FileSaysOtherId n1 n2]
        (reading [n1] >> touchNode @Text (smallNID 3))
        runOnDiskEither
    it "is refused when it only deletes the data of a node without a file" do
      -- as rmnf does through an edge to such a node
      let deleteMissing = reading [nilNID] >> void (deleteNode @Text n2)
          withItsData test = withMissingFile \dir ->
            B.writeFile (legacyNodeDataFile dir n2) "kept" >> test dir
      refusedWithoutWriting withItsData [toMissing] deleteMissing runOnDiskEither
      refusedWithoutWriting withItsData [toMissing] deleteMissing runDryEither
    it "is refused when it only writes data next to damage that it read" $
      refusedWithoutWriting
        withOneSidedEdge
        [oneSided]
        (reading [nilNID, n1] >> writeRawData n1 "new")
        runOnDiskEither
    it "is refused naming every file it can't read as a node, in id order" do
      -- the two nodes of the new edge are written without having been read,
      -- and their files are read together
      let withTwoUnparsable test = withOneSidedEdge \dir -> do
            for_ [smallNID 3, n2] \nid ->
              B.writeFile (metadataFile dir nid) "{not json"
            test dir
      replicateM_ 5 $ withTwoUnparsable \dir -> do
        before <- directoryContents dir
        result <- runOnDiskEither dir (insertEdge @Text (Edge (smallNID 3) "x" n2))
        case result of
          Left (DamagedGraph found) ->
            [nid | UnparsableNodeFile nid _ <- toList found]
              `shouldBe` [n2, smallNID 3]
          _ -> expectationFailure "the change was not refused for the damage"
        directoryContents dir `shouldReturn` before
    it "is refused when it read a file that can't be read as a node" do
      let withUnparsable test = withMissingFile \dir ->
            B.writeFile (metadataFile dir n2) "{not json" >> test dir
          change = reading [nilNID, n2] >> touchNode @Text (smallNID 3)
      for_ [runOnDiskEither, runDryEither] \run ->
        withUnparsable \dir -> do
          before <- directoryContents dir
          run dir change >>= \case
            Left (DamagedGraph (UnparsableNodeFile nid _ :| [])) ->
              nid `shouldBe` n2
            other -> expectationFailure ("ended with " <> show other)
          directoryContents dir `shouldReturn` before
    it "is refused when its data is about to be edited outside, as vi does" do
      -- nothing is written for such an edit, which the editor makes
      let outside nid = reading [nilNID, n1] >> editingDataOutside nid
      refusedWithoutWriting withOneSidedEdge [oneSided] (outside n1) runOnDiskEither
      refusedWithoutWriting withOneSidedEdge [oneSided] (outside n1) runDryEither
    it "writes nothing for data that is about to be edited outside" $
      withEmptyTempGraph \dir -> do
        runOnDisk dir (touchNode @Text n1)
        before <- directoryContents dir
        runOnDisk dir do
          _ <- getNodeMetadata @Text n1
          editingDataOutside n1
        directoryContents dir `shouldReturn` before
    it "is written when the other node of a damaged edge was not looked at" do
      withOneSidedEdge \dir -> do
        runOnDisk dir do
          _ <- getNodeMetadata @Text n1
          insertEdge @Text (Edge n1 "y" n2)
        fmap (.incoming)
          <$> runOnDisk dir (getNodeMetadata @Text n1)
            `shouldReturn` Just
              (setFromList [Connect "a" nilNID, Connect "b" nilNID])
  describe "a transaction that changes nothing" do
    let warning damage = show (DamagedGraphWarning (damage :| []))
    it "warns of the damage it read and answers by each node's own file" do
      withOneSidedEdge \dir -> do
        (result, warnings) <-
          runCommandLine False dir . runGraphEditingTransactionally $
            traverse (getNodeMetadata @Text) [nilNID, n1]
        fmap (map (fmap (\n -> (n.incoming, n.outgoing)))) result
          `shouldSatisfy` \case
            Right [Just (_, out0), Just (in1, _)] ->
              out0 == setFromList [Connect "a" n1]
                && in1 == setFromList [Connect "a" nilNID, Connect "b" nilNID]
            _ -> False
        warnings `shouldBe` [warning oneSided]
    it "warns once in a command line, however often the damage is read" do
      withOneSidedEdge \dir -> do
        (result, warnings) <- runCommandLine False dir do
          runGraphEditingTransactionally $ reading [nilNID, n1]
          runGraphEditingTransactionally $ reading [n1, nilNID]
        void result `shouldSatisfy` isRight
        warnings `shouldBe` [warning oneSided]
    it "doesn't warn when it read only one of the two nodes" do
      withOneSidedEdge \dir -> do
        (_, warnings) <-
          runCommandLine False dir . runGraphEditingTransactionally $
            reading [n1]
        warnings `shouldBe` []
    it "warns of an edge to a node without a file" do
      withMissingFile \dir -> do
        (_, warnings) <-
          runCommandLine False dir . runGraphEditingTransactionally $
            reading [nilNID, n2]
        warnings `shouldBe` [warning toMissing]
    it "reads a file that says it is another node as the node it is named for" do
      withOtherId \dir -> do
        (result, warnings) <-
          runCommandLine False dir . runGraphEditingTransactionally $
            getNodeMetadata @Text n1
        fmap (fmap (.nid)) result `shouldSatisfy` (== Right (Just n1)) . first (const ())
        warnings `shouldBe` [warning (FileSaysOtherId n1 n2)]
    it "reads a file that can't be read as a node as a node without edges" do
      -- and says nothing of the edges that other nodes record with it
      withMissingFile \dir -> do
        B.writeFile (metadataFile dir n2) "{not json"
        (result, warnings) <-
          runCommandLine False dir . runGraphEditingTransactionally $
            traverse (getNodeMetadata @Text) [nilNID, n2, n1]
        fmap (map (fmap (\n -> (n.nid, n.incoming, n.outgoing)))) result
          `shouldSatisfy` \case
            Right [Just (_, _, out0), Just unusable, Just (_, in1, _)] ->
              out0 == setFromList [Connect "a" n1, Connect "c" n2]
                && unusable == (n2, mempty, mempty)
                && in1 == setFromList [Connect "a" nilNID]
            _ -> False
        case warnings of
          [message] ->
            lines message
              `shouldBe` [ "warning: the graph is damaged where this command"
                             <> " read it (damaged-graph)",
                           "- 000000000002.json cannot be read as a node:"
                             <> " Unexpected \"not json\", expecting record key"
                             <> " literal or }",
                           "fsck lists all such damage; fix repairs it, or says"
                             <> " why it can't"
                         ]
          _ -> expectationFailure ("warned " <> show warnings)
    it "reads on past a file that there is no permission to read, and warns" do
      withMissingFile \dir -> do
        let file = metadataFile dir n2
        B.writeFile file "{}"
        readable <- getPermissions file
        (result, warnings) <-
          bracket_
            (setPermissions file emptyPermissions)
            (setPermissions file readable)
            ( runCommandLine False dir . runGraphEditingTransactionally $
                traverse (getNodeMetadata @Text) [nilNID, n2, n1]
            )
        -- the nodes around it are read as they are, and it as a node that
        -- is there and of which no edge is known
        fmap (map (fmap (\n -> (n.nid, n.incoming, n.outgoing)))) result
          `shouldSatisfy` \case
            Right [Just (_, _, out0), Just unusable, Just (_, in1, _)] ->
              out0 == setFromList [Connect "a" n1, Connect "c" n2]
                && unusable == (n2, mempty, mempty)
                && in1 == setFromList [Connect "a" nilNID]
            _ -> False
        case map lines warnings of
          [[heading, finding, _]] -> do
            heading
              `shouldBe` "warning: the graph is damaged where this command"
              <> " read it (damaged-graph)"
            finding
              `shouldStartWith` "- 000000000002.json cannot be read as a node:"
              <> " there is no permission to read it ("
          _ -> expectationFailure ("warned " <> show warnings)
    it "warns of the damage it read when it fails for another reason" do
      withOneSidedEdge \dir -> do
        (result, warnings) <-
          runCommandLine False dir . runGraphEditingTransactionally $ do
            reading [nilNID, n1]
            touchNode @Text n2
            throwText "(expected test output) failed"
        void result `shouldSatisfy` isLeft
        warnings `shouldBe` [warning oneSided]
    it "warns when the command line is done, and of all the damage at once" do
      let withBoth test = withOneSidedEdge \dir -> do
            let saysN3 :: Node Text ()
                saysN3 = emptyNode (smallNID 3)
            B.writeFile (metadataFile dir n2) . toStrict . Aeson.encode $
              nodeToDTO saysN3
            test dir
      withBoth \dir -> do
        seenInBetween <- newIORef []
        (_, warnings) <- runCommandLine False dir do
          runGraphEditingTransactionally $ reading [nilNID, n1]
          runGraphEditingTransactionally $ reading [n2]
          get >>= liftIO . writeIORef seenInBetween . pure
        warnings
          `shouldBe` [ show . DamagedGraphWarning $
                         oneSided :| [FileSaysOtherId n2 (smallNID 3)]
                     ]
        readIORef seenInBetween
          `shouldReturn` [ DamageReadPast
                             (setFromList [oneSided, FileSaysOtherId n2 (smallNID 3)])
                             Nothing
                         ]
    it "doesn't warn of the damage that the command line is refused for" do
      withOneSidedEdge \dir -> do
        (result, warnings) <- runCommandLine False dir do
          runGraphEditingTransactionally $ reading [nilNID, n1]
          runGraphEditingTransactionally $ reading [nilNID, n1] >> touchNode @Text n2
        case result of
          Left (DamagedGraph found) -> toList found `shouldBe` [oneSided]
          _ -> expectationFailure "the change was not refused"
        warnings `shouldBe` []
    it "warns of the damage it read however the command line ends" do
      -- with an exception that is no error of ge's own, as that of an editor
      -- that failed or of an interrupt
      withOneSidedEdge \dir -> do
        warnings <- newIORef []
        let collectWarnings = interpret \_ -> \case
              Warn e -> liftIO $ modifyIORef warnings (show (e :: UserError) :)
            line :: Eff OnDiskFiles ()
            line = do
              runGraphEditingTransactionally $ reading [nilNID, n1]
              throwIO (userError "(expected test output) the editor failed")
        ( runEff
            . runErrorNoCallStack @UserError
            . collectWarnings
            . evalStateLocal noDamageReadPast
            . runRawGraphWithPath dir
            . runGraphDataFilesystemOperationsIO
            . runGraphMetadataFilesystemOperationsWriteDiffIO
            . runGraphMetadataFilesystemOperationsIO True
            $ warningOfDamageReadPast line
          )
          `shouldThrow` \e -> isUserError (e :: IOError)
        readIORef warnings `shouldReturn` [warning oneSided]
    it "still warns of damage that a refusal doesn't name" do
      withOneSidedEdge \dir -> do
        (result, warnings) <- runCommandLine False dir do
          runGraphEditingTransactionally $ reading [nilNID, n1]
          throwText "(expected test output) failed" :: Eff OnDiskFiles ()
        void result `shouldSatisfy` isLeft
        warnings `shouldBe` [warning oneSided]
  describe "a command, which is one decision" do
    let n3 = smallNID 3
        warning damage = show (DamagedGraphWarning (damage :| []))
        -- as a command that resolves its arguments, or the targets of at,
        -- and then changes something somewhere else
        readThenChange :: [NID] -> Eff OnDiskFiles ()
        readThenChange nids = do
          runGraphEditingTransactionally $ reading nids
          runGraphEditingTransactionally $ touchNode @Text n3
        refusedWithoutWarning withGraph damage dry line = withGraph \dir -> do
          before <- directoryContents dir
          (result, warnings) <- runCommandLine dry dir line
          case result of
            Left (DamagedGraph found) -> toList found `shouldBe` damage
            Left e -> expectationFailure $ "failed with another error: " <> show e
            Right () -> expectationFailure "the change was not refused"
          -- the refusal names the damage, so no warning does as well
          warnings `shouldBe` []
          directoryContents dir `shouldReturn` before
        withUnusableFile test = withMissingFile \dir ->
          B.writeFile (metadataFile dir n2) "{not json" >> test dir
        isUnusable = \case
          Left (DamagedGraph (UnparsableNodeFile nid _ :| [])) -> nid == n2
          _ -> False
    it "writes nothing once one of its steps has read past a lone record"
      $ refusedWithoutWarning withOneSidedEdge [oneSided] False
      $ asOneDecision (readThenChange [nilNID, n1])
    it "writes nothing in a dry run either"
      $ refusedWithoutWarning withOneSidedEdge [oneSided] True
      $ asOneDecision (readThenChange [nilNID, n1])
    it "writes nothing once it has read past a node without a file"
      $ refusedWithoutWarning withMissingFile [toMissing] False
      $ asOneDecision (readThenChange [nilNID, n2])
    it "writes nothing once it has read past a file that can't be used" $
      withUnusableFile \dir -> do
        before <- directoryContents dir
        (result, warnings) <-
          runCommandLine False dir (asOneDecision (readThenChange [n2]))
        result `shouldSatisfy` isUnusable
        warnings `shouldBe` []
        directoryContents dir `shouldReturn` before
    it "takes what runs inside of it for part of its decision" $
      -- as the command that at runs at each of its targets
      refusedWithoutWarning withOneSidedEdge [oneSided] False . asOneDecision $ do
        asOneDecision . runGraphEditingTransactionally $ reading [nilNID, n1]
        asOneDecision . runGraphEditingTransactionally $ touchNode @Text n3
    it "decides nothing for the command after it" $
      -- as cd, which reads, and then a command that edits where it stands
      withOneSidedEdge \dir -> do
        (result, warnings) <- runCommandLine False dir do
          asOneDecision . runGraphEditingTransactionally $ reading [nilNID, n1]
          asOneDecision . runGraphEditingTransactionally $ touchNode @Text n3
        result `shouldSatisfy` isRight
        warnings `shouldBe` [warning oneSided]
        doesFileExist (metadataFile dir n3) `shouldReturn` True
    it "is not bound by what was read outside of every command" $
      -- as opening the graph, which reads the system nodes
      withOneSidedEdge \dir -> do
        (result, warnings) <- runCommandLine False dir do
          runGraphEditingTransactionally $ reading [nilNID, n1]
          asOneDecision (readThenChange [])
        result `shouldSatisfy` isRight
        warnings `shouldBe` [warning oneSided]
        doesFileExist (metadataFile dir n3) `shouldReturn` True
    it "is over when it fails, and binds no later command" $
      withOneSidedEdge \dir -> do
        (result, _) <- runCommandLine False dir do
          _ <- tryError @UserError (asOneDecision (readThenChange [nilNID, n1]))
          asOneDecision (readThenChange [])
        result `shouldSatisfy` isRight
        doesFileExist (metadataFile dir n3) `shouldReturn` True
    describe "compares the node files that its steps read with each other" do
      -- each transaction is a step of its own, as resolving the targets of at
      -- is one and the command that runs at a target another
      let steps :: [Eff OnDisk ()] -> Eff OnDiskFiles ()
          steps = traverse_ runGraphEditingTransactionally
      it "and writes nothing once two steps have read the files of a lone record" $
        for_ [False, True] \dry ->
          refusedWithoutWarning withOneSidedEdge [oneSided] dry . asOneDecision $
            steps [reading [nilNID], reading [n1] >> touchNode @Text n3]
      it "nor if writing is what reads the other file"
        $
        -- the origin is changed without having been read
        refusedWithoutWarning withOneSidedEdge [oneSided] False . asOneDecision
        $ steps [reading [n1], insertEdge @Text (Edge nilNID "y" n3)]
      it "nor if writing is what read the first of them, in a dry run either" $
        -- The first step changes the origin without reading it, so only
        -- writing reads its file, which has no record of the edge that the
        -- second step finds at n1. A dry run writes nothing and has read
        -- that file all the same.
        for_ [False, True] \dry -> withOneSidedEdge \dir -> do
          (result, warnings) <-
            runCommandLine dry dir . asOneDecision . steps $
              [insertEdge @Text (Edge nilNID "y" n3), reading [n1] >> touchNode @Text n2]
          case result of
            Left (DamagedGraph found) -> toList found `shouldBe` [oneSided]
            _ -> expectationFailure "the change was not refused"
          warnings `shouldBe` []
          -- what the first step did is written, unless it is a dry run
          doesFileExist (metadataFile dir n3) `shouldReturn` not dry
          doesFileExist (metadataFile dir n2) `shouldReturn` False
      it "and warns of it once if it only reads" $
        withOneSidedEdge \dir -> do
          (result, warnings) <-
            runCommandLine False dir . asOneDecision . steps $
              map reading [[nilNID], [n1], [nilNID], [n1]]
          result `shouldSatisfy` isRight
          warnings `shouldBe` [warning oneSided]
      it "and warns of it if writing read the first of them, in a dry run too" $
        for_ [False, True] \dry -> withOneSidedEdge \dir -> do
          (result, warnings) <-
            runCommandLine dry dir . asOneDecision . steps $
              [insertEdge @Text (Edge nilNID "y" n3), reading [n1]]
          result `shouldSatisfy` isRight
          warnings `shouldBe` [warning oneSided]
      it "and keeps none of them for the command after it" $
        withOneSidedEdge \dir -> do
          (result, warnings) <- runCommandLine False dir do
            asOneDecision (steps [reading [nilNID]])
            asOneDecision (steps [reading [n1] >> touchNode @Text n3])
          result `shouldSatisfy` isRight
          warnings `shouldBe` []
          doesFileExist (metadataFile dir n3) `shouldReturn` True
      it "nor any that were read outside of every command" $
        withOneSidedEdge \dir -> do
          (result, warnings) <- runCommandLine False dir do
            steps [reading [nilNID]]
            asOneDecision (steps [reading [n1] >> touchNode @Text n3])
          result `shouldSatisfy` isRight
          warnings `shouldBe` []
          doesFileExist (metadataFile dir n3) `shouldReturn` True
      -- What is kept of a file is what the command last read or wrote of it,
      -- so its own changes never look like damage: each of these steps reads
      -- one node of an edge that an earlier step changed at both of them.
      let n4 = smallNID 4
          writing =
            [ reading [nilNID, n1],
              -- changes both files without reading them
              insertEdge @Text (Edge nilNID "a" n1),
              reading [n1] >> insertEdge @Text (Edge n1 "b" n2),
              reading [nilNID],
              -- reads n1, and changes the origin and n2 without reading them
              void (deleteNode @Text n1),
              reading [nilNID] >> touchNode @Text n3,
              reading [n2] >> insertEdge @Text (Edge n2 "c" n1),
              reading [n1, nilNID, n2, n3] >> touchNode @Text n4
            ]
          allNodes = [nilNID, n1, n2, n3, n4]
      it "and is not refused for what its own steps wrote" $
        withEmptyTempGraph \dir -> do
          (result, warnings) <-
            runCommandLine False dir (asOneDecision (steps writing))
          result `shouldSatisfy` isRight
          warnings `shouldBe` []
          (final, damage) <-
            runCommandLine False dir . runGraphEditingTransactionally $
              traverse (getNodeMetadata @Text) allNodes
          damage `shouldBe` []
          fmap (map (fmap (\n -> (toList n.incoming, toList n.outgoing)))) final
            `shouldSatisfy` \case
              Right nodes ->
                nodes
                  == [ Just ([], []),
                       Just ([Connect "c" n2], []),
                       Just ([], [Connect "c" n1]),
                       Just ([], []),
                       Just ([], [])
                     ]
              Left _ -> False
      it "nor in a dry run, which leaves every file as the steps read it" $
        withEmptyTempGraph \dir -> do
          runOnDisk dir $ insertEdge @Text (Edge nilNID "a" n1)
          before <- directoryContents dir
          (result, warnings) <-
            runCommandLine True dir . asOneDecision . steps $
              [ reading [nilNID, n1],
                void (deleteNode @Text n1),
                -- the origin still has the edge, and n1 is still there
                reading [nilNID] >> touchNode @Text n3,
                insertEdge @Text (Edge n1 "b" n2),
                reading [n1] >> touchNode @Text n3,
                reading [n2] >> touchNode @Text n4
              ]
          result `shouldSatisfy` isRight
          warnings `shouldBe` []
          directoryContents dir `shouldReturn` before
      it "takes what another program wrote between two of its steps for damage" $
        -- The price of reading no file again: the origin is kept as the
        -- first step read it, without the edge that the second step finds
        -- at n1. Nothing is written, and the command goes through when it
        -- is run again.
        withEmptyTempGraph \dir -> do
          let added = Edge nilNID "z" n1
              command =
                asOneDecision $ steps [reading [nilNID], reading [n1] >> touchNode @Text n3]
          (result, warnings) <- runCommandLine False dir . asOneDecision $ do
            steps [reading [nilNID]]
            liftIO . runOnDisk dir $ insertEdge added
            steps [reading [n1] >> touchNode @Text n3]
          case result of
            Left (DamagedGraph found) ->
              toList found `shouldBe` [OneSidedEdge IncomingRecord added]
            _ -> expectationFailure "the change was not refused"
          warnings `shouldBe` []
          doesFileExist (metadataFile dir n3) `shouldReturn` False
          (again, _) <- runCommandLine False dir command
          again `shouldSatisfy` isRight
          doesFileExist (metadataFile dir n3) `shouldReturn` True
      it "and takes a file that it reads again and finds changed for newly read" $
        -- Since the first step read both files, another program has left a
        -- record at the origin that n1 doesn't have. The second step reads
        -- the origin again and not n1: the command has read both files of
        -- that edge, the origin's as it is now.
        withEmptyTempGraph \dir -> do
          runOnDisk dir $ insertEdge @Text (Edge nilNID "a" n1)
          let lone = Edge nilNID "z" n1
          (result, warnings) <- runCommandLine False dir . asOneDecision $ do
            steps [reading [nilNID, n1]]
            liftIO . write dir $
              emptyNode nilNID
                & #outgoing .~ setFromList [Connect "a" n1, Connect "z" n1]
            steps [reading [nilNID] >> touchNode @Text n3]
          case result of
            Left (DamagedGraph found) ->
              toList found `shouldBe` [OneSidedEdge OutgoingRecord lone]
            _ -> expectationFailure "the change was not refused"
          warnings `shouldBe` []
          doesFileExist (metadataFile dir n3) `shouldReturn` False
  it "says which files are damaged, how, and that the change was not written" do
    lines (show (DamagedGraph (oneSided :| [toMissing, FileSaysOtherId n1 n2])))
      `shouldBe` [ "this change was not written: the graph is damaged where it"
                     <> " applies (damaged-graph)",
                   "- the edge @000000000000 -\"b\"-> @000000000001 is among"
                     <> " the incoming edges in 000000000001.json but not among"
                     <> " the outgoing edges in 000000000000.json",
                   "- the edge @000000000000 -\"c\"-> @000000000002 is among"
                     <> " the outgoing edges in 000000000000.json but there is"
                     <> " no 000000000002.json",
                   "- 000000000001.json says it is the node @000000000002",
                   "fsck lists all such damage; fix repairs it, or says why it can't"
                 ]
  it "warns of damage in the same words" do
    lines (show (DamagedGraphWarning (oneSided :| [toMissing])))
      `shouldBe` [ "warning: the graph is damaged where this command read it"
                     <> " (damaged-graph)",
                   "- the edge @000000000000 -\"b\"-> @000000000001 is among"
                     <> " the incoming edges in 000000000001.json but not among"
                     <> " the outgoing edges in 000000000000.json",
                   "- the edge @000000000000 -\"c\"-> @000000000002 is among"
                     <> " the outgoing edges in 000000000000.json but there is"
                     <> " no 000000000002.json",
                   "fsck lists all such damage; fix repairs it, or says why it can't"
                 ]
  it "says which files of a change can't be written, and why" do
    let denied path = mkIOError permissionErrorType "access" Nothing (Just path)
        message =
          show $
            UnwritableChange
              [(n1, denied "/g/000000000001.json")]
              (Just (denied "/g", (CreatingFile, n2) :| [(DeletingFile, smallNID 3), (CreatingFile, smallNID 4)]))
    lines message
      `shouldBe` [ "this change was not written: files of it can't be written"
                     <> " (unwritable-graph-file)",
                   "- 000000000001.json can't be written: there is no permission"
                     <> " to write it (/g/000000000001.json: permission"
                     <> " denied)",
                   "- the graph's directory can't be written, so"
                     <> " 000000000002.json, 000000000004.json can't be created"
                     <> " and 000000000003.json can't be deleted: there is no"
                     <> " permission to write it (/g: permission denied)"
                 ]
  it "says which record contradicts a change that was miscomputed" do
    let message =
          show . InconsistentNodeRecords $
            RecordNotComputed n1 IncomingRecord "b" nilNID
              :| [FileOfOtherNode n1 n2]
    lines message
      `shouldBe` [ "this change was not written: the graph is damaged where it"
                     <> " applies (inconsistent-node-records)",
                   "- the file of @000000000001 has an incoming edge \"b\" from"
                     <> " @000000000000, but the other records say there is no"
                     <> " such edge",
                   "- the file of @000000000001 says it is the node"
                     <> " @000000000002"
                 ]

module Graph.Import.NodeFilesSpec where

import DAL.DirectoryFormat (legacyNodeDataFile, metadataFile)
import DAL.DumpGraph
import DAL.Interpreters.GraphEditingSpec (runOnDisk)
import DAL.Interpreters.SQLiteGraphEditingSpec (runWithAccess)
import DAL.Log.Database
import DAL.Log.Labels (toNFC)
import DAL.Log.Operation (Header (..), Verdict (..), checkOperation)
import DAL.Log.Store
import DAL.SQLite.Database (Hlc (..), query)
import DAL.Serialization (initializeGraph, serializeNodeEx)
import Data.ByteString qualified as B
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time (utcToLocalZonedTime)
import Data.Time.Clock.POSIX (getPOSIXTime, posixSecondsToUTCTime)
import Error.UserError
import GHC.IO.Exception (IOErrorType (ResourceBusy, ResourceExhausted, SystemError), IOException (IOError))
import Graph.Import.NodeFiles
import Graph.Labels (LabelledReading)
import Graph.PathPattern.Resolve
import Graph.Paths (excludedLargeSystemNodeNIDs)
import Graph.SystemNodes
import Graph.SystemNodes.Init (systemEdges)
import Graph.SystemNodes.Shared (SystemNode (..), hierarchyLabels, systemNodes)
import Graph.TextLabels (textLabels)
import Graph.TypeTree
import Graph.Types (typeTree)
import Models.Augmentation.Fetcher (fetchAll)
import Models.Augmentation.Tags
import Models.Connect
import Models.Edge
import Models.MimeType
import Models.NID
import Models.Node
import Models.Path.Simple (Path)
import Models.Path.TH
import Models.PathPattern.Match (targets)
import MyPrelude hiding (aside, ask, right, swap)
import System.Directory
  ( createDirectory,
    createDirectoryLink,
    createFileLink,
    doesPathExist,
    listDirectory,
    removeDirectory,
    removeFile,
    removePathForcibly,
    renameDirectory,
    renameFile,
  )
import System.Directory.ICloud (forbidsDownloads)
import System.FileCoordination (ReadingOptions (..))
import System.FilePath (takeFileName)
import System.Info (os)
import System.Posix.Files
  ( createNamedPipe,
    fileID,
    fileMode,
    fileSize,
    getSymbolicLinkStatus,
    modificationTimeHiRes,
    setFileMode,
    setFileSize,
  )
import System.Posix.IO
  ( OpenFileFlags (..),
    OpenMode (WriteOnly),
    closeFd,
    defaultFileFlags,
    fdWrite,
    openFd,
  )
import System.Process.Typed (proc, readProcess_)
import Utils.PrintedCommand (shellWord)
import Utils.Testing hiding (node)

spec_importNodeFiles :: Spec
spec_importNodeFiles = do
  it "carries over nodes, edges, data, times, types and URLs" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "target.g")
        long = replicate 3000 'x'
        rest = replicate 2000 'r'
    write
      source
      [ Edge nilNID "" (n 1),
        Edge nilNID "notes.md" (n 2),
        Edge nilNID long (n 1),
        Edge (n 1) "tags" (n 1),
        Edge tagsNID "red" (n 3),
        Edge (n 3) "" (n 2),
        Edge importUrlsNID "https://A.com/x" (n 2),
        Edge importUrlsNID "http://a.com/x" (n 2),
        Edge importUrlsNID ("https://a.com/" <> rest) (n 1),
        Edge importDatesNID "2025" (n 11),
        Edge (n 11) "03" (n 12),
        Edge (n 12) "02" (n 13),
        Edge (n 13) "00:00:00.123999999999" (n 2),
        Edge (n 13) "00:00:01.000000000000" (n 2),
        Edge fileHashesNID (replicate 128 'a') (n 2)
      ]
      [(n 1, ""), (n 2, "plain words"), (n 3, B.replicate 5000 0), (n 4, "without edges")]
    before <- filesOf source
    importing source target
    filesOf source `shouldReturn` before
    listDirectory dir >>= (`shouldMatchList` ["source.g", "target.g", "target.g.import.txt"])
    contents <- sqliteContents target
    contents.nodeData
      `shouldBe` mapFromList
        [(n 1, ""), (n 2, "plain words"), (n 3, B.replicate 5000 0), (n 4, "without edges")]
    let labels = [(e.source, e.transition) | e <- toList contents.edges, e.sink `elem` [n 1, n 2, n 3]]
        among = setFromList labels :: Set (NID, Text)
    for_ [(nilNID, ""), (nilNID, "notes.md"), (nilNID, long), (n 1, "tags"), (tagsNID, "red"), (n 3, "")] $
      (among `shouldSatisfy`) . member
    withLogGraph "ge test" (pure ()) target \g -> withTransaction g Reading id \tx -> do
      let conn = connection tx
      storedOperation conn 1 >>= \case
        Just bytes | Valid _ header <- checkOperation bytes -> do
          header.isImport `shouldBe` True
          header.program `shouldBe` "ge test"
        other -> fail (show other)
      nodeTimes conn (n 2)
        `shouldReturn` Just (NodeTimes (Just (Hlc 1740873600123 0)) (Just (Hlc 1740873601000 0)))
      nodeTimes conn (n 1) `shouldReturn` Just (NodeTimes Nothing Nothing)
      for_ [n 11, n 12, n 13, importDatesNID, fileHashesNID] \m ->
        nodeExists conn m `shouldReturn` False
      -- one operation
      length <$> query conn "SELECT n FROM change" [] `shouldReturn` 1
      into <- edgesOf conn AsSink (n 2)
      -- the notes, the tag, the type and the URL, whose schemes are one
      length into `shouldBe` 4
      into1 <- edgesOf conn AsSink (n 1)
      length into1 `shouldBe` 5
  it "refuses places that can't be used, without leaving anything" $ inDirectory \dir -> do
    let source = dir </> "source.g"
        refused code old new = importing old new `shouldThrow` says [code]
    refused "no-graph-directory" source (dir </> "new.g")
    simple source
    before <- filesOf source
    createDirectory (dir </> "empty")
    createDirectory (dir </> "full")
    writeFile (dir </> "full" </> "x") ""
    writeFile (dir </> "file") ""
    createFileLink "nowhere" (dir </> "broken")
    createFileLink "itself" (dir </> "itself")
    createDirectoryLink "empty" (dir </> "link")
    there <- listDirectory dir
    for_ ["full", "empty", "file", "broken", "itself", "link", "link/", "source.g", "full/."] \name ->
      refused "target-exists" source (dir </> name)
    -- the current directory
    refused "target-exists" source "."
    for_ ["missing/new.g", "file/new.g"] \name ->
      refused "no-parent-directory" source (dir </> name)
    refused "no-graph-directory" (dir </> "empty") (dir </> "new.g")
    createDirectory (dir </> "closed")
    setFileMode (dir </> "closed") 0
    refused "there is no permission" (dir </> "closed" </> "g") (dir </> "new.g")
      `finally` removeDirectory (dir </> "closed")
    refused "target-inside-source" source (source </> "new.g")
    createDirectoryLink "source.g" (dir </> "other-name")
    refused "target-inside-source" source (dir </> "other-name" </> "new.g")
    refused "target-not-writable" source (dir </> replicate 250 't')
    setFileMode (dir </> "empty") 0o555
    refused "target-not-writable" source (dir </> "empty" </> "new.g")
    listDirectory (dir </> "empty") `shouldReturn` []
    listDirectory dir >>= (`shouldMatchList` ("other-name" : there))
    filesOf source `shouldReturn` before
  it "lists all that stops an import at once, before it reads data" $ inDirectory \dir -> do
    let source = dir </> "source.g"
        stage = \case DataRead _ -> fail "read data"; _ -> pure ()
        importing' = importNodeFilesWith theSystem stage Nothing "ge test" False source (dir </> "new.g")
    write
      source
      [ Edge importUrlsNID "caf\233" (n 1),
        Edge fileHashesNID "x" (n 1),
        Edge nilNID "a\0" (n 2),
        Edge (n 2) "b\0" (n 3)
      ]
      [(nilNID, "text"), (tagsNID, "text"), (n 1, "secret")]
    setFileMode (legacyNodeDataFile source (n 1)) 0
    for_ ["." <> digits (n 2) <> ".data.icloud", "." <> digits (n 7) <> ".json.icloud", "notes.txt"] \name ->
      writeFile (source </> name) "x"
    createDirectory (legacyNodeDataFile source (n 3))
    node <- readFile (metadataFile source (n 3))
    writeFile (metadataFile source (n 3)) ("{\"title\":1," <> drop 1 node)
    message <- (importing' *> fail "imported") `catch` \(e :: UserError) -> pure (tshow e)
    lines message
      `shouldBe` [ pack source <> " wasn't imported. In a terminal, the import asks what to do about:",
                   "- 2 files whose newest version isn't downloaded from iCloud or another service (unreadable-files), such as the data of " <> tshow (n 2),
                   "- 1 data file without permission to read (data-not-imported), such as the data of " <> tshow (n 1),
                   "- 1 data file that is no file (unreadable-files), such as the data of " <> tshow (n 3) <> " is a directory",
                   "- 1 field that ge doesn't know (unknown-fields), such as " <> tshow (n 3) <> " has the field \"title\"",
                   "- 2 nodes with edges or data that the new graph has no place for (nodes-left-out-in-use), such as file-hashes, " <> tshow fileHashesNID <> ": \"x\" to " <> tshow (n 1),
                   "- 2 system nodes with data (system-node-data), such as the data of " <> tshow nilNID,
                   "- 2 labels with the character U+0000 (label-with-nul), such as " <> tshow nilNID <> " -\"a\\0\"-> " <> tshow (n 2)
                 ]
  it "asks about files whose content is only in iCloud before it reads any" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
        (nodeFile, dataFile) = (metadataFile source (n 1), legacyNodeDataFile source (n 1))
    simple source
    evicted <- newIORef []
    let -- reading one of these would fail in another way
        evict files = do
          for_ files (`setFileMode` 0)
          writeIORef evicted files
        download = do
          readIORef evicted >>= traverse_ (`setFileMode` 0o600)
          writeIORef evicted []
        system = theSystem {isEvicted = \file -> elem file <$> readIORef evicted}
        importing' stage ask = void (importNodeFilesWith system stage ask "ge test" False source target)
        noStage _ = pure ()
        whenRead stage = when (stage == NodeFilesRead) (fail "read node files")
    evict [nodeFile, dataFile]
    importing' whenRead Nothing
      `shouldThrow` says ["- 2 files whose newest version isn't downloaded from iCloud or another service (unreadable-files), such as the data of " <> show (n 1)]
    listDirectory dir `shouldReturn` ["source.g"]
    asked <- newIORef []
    let answer replies = Just \text -> do
          i <- length <$> readIORef asked
          modifyIORef' asked (<> [text])
          sequence (replies `index` i)
        questions = readIORef asked <* writeIORef asked []
        command files = "`" <> intercalate "; " ["brctl download " <> shellWord (pack file) | file <- files] <> "`"
    -- node files can't be left out
    importing' noStage (answer [pure "w", download $> ""])
    [question, _] <- questions
    lines question `shouldSatisfy` \ls -> all (`elem` ls) ["2 files whose newest version isn't downloaded from iCloud or another service (unreadable-files)", "  Enter  look again"]
    question `shouldSatisfy` isInfixOf (command [dataFile, nodeFile])
    question `shouldSatisfy` isInfixOf "wait until Finder shows no cloud beside them"
    question `shouldNotSatisfy` isInfixOf "never becomes the newest"
    removePathForcibly target
    evict [dataFile]
    importing' noStage (answer [pure "", download $> ""])
    said <- questions
    length said `shouldBe` 2
    for_ said (`shouldSatisfy` \q -> all (`isInfixOf` q) ["Question 1 of 1: 1 file whose newest version isn't downloaded from iCloud or another service (unreadable-files)", command [dataFile]])
    contents <- sqliteContents target
    lookup (n 1) contents.nodeData `shouldBe` Just "text"
  it "asks for the newest version of a file that iCloud has a newer one of" $ inDirectory \dir -> do
    let source = dir </> "source.g"
        (nodeFile, dataFile) = (metadataFile source (n 1), legacyNodeDataFile source (n 1))
        question = "1 file whose newest version isn't downloaded from iCloud or another service (unreadable-files)"
    simple source
    outdated <- newIORef []
    let importing' isSynced stage name =
          void $
            importNodeFilesWith
              theSystem {isInICloud = \_ -> pure isSynced, isOutdated = \file -> Just . elem file <$> readIORef outdated, say = \_ -> pure ()}
              stage
              Nothing
              "ge test"
              False
              source
              (dir </> name)
    for_ [nodeFile, dataFile] \file -> do
      writeIORef outdated [file]
      importing' True (\_ -> pure ()) "new.g" `shouldThrow` says [question]
      -- one that arrives, or is announced, while the import reads
      writeIORef outdated []
      importing' True (\stage -> when (stage == GraphBuilt) (writeIORef outdated [file])) "new.g"
        `shouldThrow` says ["(source-changed)"]
    listDirectory dir `shouldReturn` ["source.g"]
    -- it isn't asked elsewhere, where the answer is always the same
    importing' False (\_ -> pure ()) "new.g"
  it "never goes on without the newest version of a node file, and says how to download many" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
        nodes = map n [1 .. 3]
    write source [Edge nilNID (tshow i) i | i <- nodes] [(i, "text") | i <- nodes]
    outdated <- newIORef ([metadataFile source i | i <- nodes] <> [legacyNodeDataFile source i | i <- nodes])
    asked <- newIORef []
    let system = theSystem {isInICloud = \_ -> pure True, isOutdated = \file -> Just . elem file <$> readIORef outdated, say = \_ -> pure ()}
        ask question = do
          modifyIORef' asked (<> [question])
          count <- length <$> readIORef asked
          if count == 1 then pure (Just "w") else writeIORef outdated [] $> Just ""
        beforeAnswers stage = when (stage == NodeFilesRead) $ (length <$> readIORef asked) `shouldReturn` 2
    void (importNodeFilesWith system beforeAnswers (Just ask) "ge test" False source target)
    questions <- readIORef asked
    [ [part `isInfixOf` question | part <- ["import without", "-name '*.json' -o -name '*.data'", "never becomes the newest"]]
      | question <- take 1 questions
      ]
      `shouldBe` [[False, True, True]]
    contents <- sqliteContents target
    [lookup i contents.nodeData | i <- nodes] `shouldBe` map (const (Just "text")) nodes
  it "fails if the system can't say whether iCloud has a newer version of a file" $ inDirectory \dir -> do
    let source = dir </> "source.g"
        fails = throwIO . IOError Nothing SystemError "isOutdated" "no status" Nothing . Just
    simple source
    for_ [metadataFile source (n 1), legacyNodeDataFile source (n 1)] \file ->
      importNodeFilesWith
        theSystem {isInICloud = \_ -> pure True, isOutdated = \looked -> if looked == file then fails file else pure (Just False), say = \_ -> pure ()}
        (\_ -> pure ())
        Nothing
        "ge test"
        False
        source
        (dir </> "new.g")
        `shouldThrow` says ["(import-failed)", pack file, "no status"]
    listDirectory dir `shouldReturn` ["source.g"]
  it "names the files of a synced source for which the system doesn't say whether they are the newest" $ inDirectory \dir -> do
    let source = dir </> "source.g"
        (nodeFile, dataFile) = (metadataFile source (n 1), legacyNodeDataFile source (n 1))
        about = "- 2 files of which the system doesn't say whether there is a newer version than the one here, which was read (newest-unknown)"
        shown file = "  " <> tshow (takeFileName file)
        status file = if file `elem` [nodeFile, dataFile] then Nothing else Just False
    simple source
    for_ [True, False] \isSynced -> do
      (out, said) <- saying
      void $
        importNodeFilesWith
          theSystem {isInICloud = \_ -> pure isSynced, isOutdated = pure . status, say = out}
          (\_ -> pure ())
          Nothing
          "ge test"
          False
          source
          (dir </> show isSynced)
      (take 3 . dropWhile (/= about) <$> said)
        `shouldReturn` if isSynced then about : sort [shown nodeFile, shown dataFile] else []
  it "asks about a file that iCloud takes away while it is imported" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
        isAbout question = "newest version" `isInfixOf` question
    -- the label is asked about, so that there is a last question too
    write source [Edge nilNID "a\0" (n 1)] [(n 1, "text")]
    -- the node file before it is read, and the data at the last question
    for_ [(metadataFile source (n 1), 0), (legacyNodeDataFile source (n 1), 2)] \(file, before) -> do
      forbidden <- newIORef False
      evicted <- newIORef False
      asked <- newIORef []
      let -- the system then lets nobody read it
          evict = setFileMode file 0 *> writeIORef evicted True
          download = setFileMode file 0o600 *> writeIORef evicted False
          system =
            theSystem
              { forbidDownloads = writeIORef forbidden True,
                isEvicted = \looked -> do
                  readIORef forbidden `shouldReturn` True
                  (&& looked == file) <$> readIORef evicted
              }
          stage s = do
            count <- length <$> readIORef asked
            when (s == SourceNoted && (before, count) == (0, 0)) evict
          ask question = do
            modifyIORef' asked (<> [question])
            count <- length <$> readIORef asked
            when (count == before) evict
            when (isAbout question) download
            pure (Just "")
      void (importNodeFilesWith system stage (Just ask) "ge test" False source target)
      questions <- readIORef asked
      [i | (i, question) <- zip [0 :: Int ..] questions, isAbout question] `shouldBe` [before]
      contents <- sqliteContents target
      lookup (n 1) contents.nodeData `shouldBe` Just "text"
      removePathForcibly target
  it "lists what is missing in the new graph under what to look at" $ inDirectory \dir -> do
    let source = dir </> "source.g"
        system = theSystem {isEvicted = pure . (== legacyNodeDataFile source (n 1))}
        ends isSynced = do
          (out, said) <- saying
          answers <- newIORef [Just "w", Just ""]
          let ask _ = atomicModifyIORef' answers \case
                answer : rest -> (rest, answer)
                [] -> ([], Nothing)
          void $
            importNodeFilesWith
              system {isInICloud = \_ -> pure isSynced, isOutdated = \_ -> pure (Just False), say = out}
              (\_ -> pure ())
              (Just ask)
              "ge test"
              False
              source
              (dir </> show isSynced)
          dropWhile (not . ("imported " `isPrefixOf`)) <$> said
        leftOut =
          [ "- 1 file whose newest version isn't downloaded from iCloud or another service: left out",
            "  the data of " <> tshow (n 1)
          ]
    simple source
    drop 1 <$> ends False `shouldReturn` ("please look at:" : leftOut)
    synced <- ends True
    (drop 1 (take 2 synced), drop 3 synced) `shouldBe` (["please look at:"], leftOut)
    -- which says so also at the end, when the user puts the old graph away
    drop 2 (take 3 synced) `shouldSatisfy` any ("(source-synced)" `isInfixOf`)
  it "says that the disk is full, not that files have to be downloaded, if iCloud took some away for it" $ inDirectory \dir -> do
    let source = dir </> "source.g"
        diskFull = IOError Nothing ResourceExhausted "write" "" (Just 28) Nothing
    simple source
    for_ [True, False] \isSynced -> do
      evicted <- newIORef False
      let system = theSystem {isInICloud = \_ -> pure isSynced, isEvicted = \_ -> readIORef evicted, say = \_ -> pure ()}
          stage = \case
            DataRead _ -> writeIORef evicted True *> throwIO diskFull
            _ -> pure ()
          ask question = fail ("asked " <> show question)
      importNodeFilesWith system stage (Just ask) "ge test" False source (dir </> "new.g")
        `shouldThrow` \e -> says ["(disk-full)"] e && says ["Optimize Mac Storage"] e == isSynced
    listDirectory dir `shouldReturn` ["source.g"]
  it "asks about a file that iCloud takes away when that makes writing the new graph fail" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
        dataFile = legacyNodeDataFile source (n 1)
        downloadForbidden = IOError Nothing ResourceBusy "read" "" (Just 11) (Just dataFile)
    simple source
    evicted <- newIORef False
    asked <- newIORef []
    let system = theSystem {isEvicted = \file -> (&& file == dataFile) <$> readIORef evicted}
        stage = \case
          DataRead _ -> whenM (null <$> readIORef asked) $ writeIORef evicted True *> throwIO downloadForbidden
          _ -> pure ()
        ask question = modifyIORef' asked (<> [question]) *> writeIORef evicted False $> Just ""
    void (importNodeFilesWith system stage (Just ask) "ge test" False source target)
    map ("newest version isn't downloaded" `isInfixOf`) <$> readIORef asked `shouldReturn` [True]
    contents <- sqliteContents target
    lookup (n 1) contents.nodeData `shouldBe` Just "text"
  -- what iCloud does then shows only with files that it has
  it "tells the system to download no files" $ inDirectory \dir -> do
    let source = dir </> "source.g"
    simple source
    forbidsDownloads (void (importNodeFilesWith theSystem (\_ -> pure ()) Nothing "ge test" False source (dir </> "new.g")))
      `shouldReturn` True
    withoutDownloading.immediatelyAvailableMetadataOnly `shouldBe` True
  it "asks the system about each file, unless a test says something else" $ inDirectory \dir -> when (os == "darwin") do
    writeFile (dir </> "file") ("x" :: ByteString)
    -- what no constant answer would be
    theSystem.isOutdated (dir </> "file") `shouldReturn` Nothing
    theSystem.isEvicted (dir </> "file") `shouldReturn` False
    theSystem.isEvicted (dir </> "missing") `shouldThrow` anyIOException
    theSystem.conflictVersions (dir </> "file") `shouldReturn` Just 0
    theSystem.conflictVersions (dir </> "missing") `shouldReturn` Nothing
  it "takes it for no change if iCloud takes the content of a file away or brings it" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
    simple source
    evicted <- newIORef False
    let system = theSystem {isEvicted = \_ -> readIORef evicted}
        stage s = when (s == GraphBuilt) (writeIORef evicted True)
    void (importNodeFilesWith system stage Nothing "ge test" False source target)
    doesPathExist target `shouldReturn` True
  it "warns of a source that iCloud syncs, wherever it is" $ inDirectory \dir -> do
    let source = dir </> "source.g"
    simple source
    for_ [True, False] \isSynced -> do
      (out, said) <- saying
      let system = theSystem {isInICloud = pure . (&& isSynced) . (== source), say = out}
      importNodeFilesWith system (\_ -> pure ()) Nothing "ge test" False source (dir </> show isSynced)
        `shouldReturn` []
      any ("(source-synced)" `isInfixOf`) <$> said `shouldReturn` isSynced
  it "says beside damage that changes may still be coming" $ inDirectory \dir -> do
    let source = dir </> "source.g"
        importing' = importing source (dir </> "new.g")
    simple source
    removeFile (metadataFile source (n 1))
    importing' `shouldThrow` says ["what is missing may still be coming"]
    (_, [question]) <- answering source (dir </> "new.g") ["q"]
    lines question `shouldSatisfy` \ls ->
      all (\part -> any (part `isInfixOf`) ls) ["what is missing may still be coming", "repair this in the new graph only"]
  it "names the files of which iCloud keeps other versions" $ inDirectory \dir -> do
    let source = dir </> "source.g"
        about (count :: Int) = "- " <> tshow count <> " files of which iCloud keeps other versions, from changes on several devices at once, not imported (conflict-versions)"
        unanswered = "- 1 file of which the system can't say whether iCloud keeps other versions (conflict-versions)"
        shown file count = "  " <> tshow (takeFileName file) <> ": " <> count
        importing' target versions = do
          (out, said) <- saying
          void (importNodeFilesWith theSystem {conflictVersions = pure . versions, say = out} (\_ -> pure ()) Nothing "ge test" False source target)
          dropWhile (not . ("imported " `isPrefixOf`)) <$> said
        (nodeFile, dataFile) = (metadataFile source (n 1), legacyNodeDataFile source (n 2))
    write source [Edge nilNID (tshow i) (n i) | i <- [1 .. 22]] [(n 2, "text")]
    let answers = mapFromList [(nodeFile, Just 1), (dataFile, Just 2), (metadataFile source (n 3), Nothing)] :: Map FilePath (Maybe Int)
    few <- importing' (dir </> "few.g") \file -> findWithDefault (Just 0) file answers
    take 6 (drop 1 few)
      `shouldBe` ["please look at:", about 2, shown nodeFile "1 other version", shown dataFile "2 other versions", unanswered, "  " <> tshow (takeFileName (metadataFile source (n 3)))]
    -- all are in the file, since they are too many to show
    let files = [metadataFile source (n i) | i <- [1 .. 21]]
    longList <- importing' (dir </> "many.g") \file -> Just (if file `elem` files then 2 else 0)
    take 2 (drop 1 longList) `shouldBe` ["please look at:", about 21]
    written <- lines . decodeUtf8 <$> readFile (dir </> "many.g.import.txt")
    take 22 (dropWhile (/= about 21) written)
      `shouldMatchList` (about 21 : [shown file "2 other versions" | file <- files])
  it "names the placeholders of node files beside damage" $ inDirectory \dir -> do
    let source = dir </> "source.g"
        importing' = importing source (dir </> "new.g")
        placeholder = "." <> digits (n 1) <> ".json.icloud"
    simple source
    for_ ["notes.txt", "." <> digits (n 1) <> ".data.icloud", placeholder] \name ->
      writeFile (source </> name) "x"
    removeFile (metadataFile source (n 1))
    importing'
      `shouldThrow` says
        ["1 problem (damaged-graph)", "1 node file not downloaded from iCloud. To download: `brctl download " <> source </> placeholder <> "`"]
    importing' `shouldThrow` (not . says ["notes.txt"])
    importing' `shouldThrow` (not . says [".data.icloud"])
    listDirectory dir `shouldReturn` ["source.g"]
  it "names the conflict copies of a missing node file beside damage" $ inDirectory \dir -> do
    let source = dir </> "it's.g"
        importing' = importing source (dir </> "new.g")
        nodeFile = metadataFile source (n 1)
        copyOf m number = digits m <> " " <> number <> ".json"
        command = "mv -n " <> unwords [unpack (shellWord (pack file)) | file <- [source </> copyOf (n 1) "2", nodeFile]]
    write source [Edge nilNID "a" (n 1), Edge nilNID "b" (n 2)] []
    -- one of a file that is there says nothing about the damage
    writeFile (source </> copyOf (n 2) "2") "{}"
    renameFile nodeFile (source </> copyOf (n 1) "2")
    importing'
      `shouldThrow` says
        ["1 problem (damaged-graph)", show (copyOf (n 1) "2") <> " may be the missing " <> digits (n 1) <> ".json", "`" <> command <> "`"]
    importing' `shouldThrow` (not . says [copyOf (n 2) "2"])
    writeFile (source </> copyOf (n 1) "3") "{}"
    importing' `shouldThrow` says [show (copyOf (n 1) "2") <> " and " <> show (copyOf (n 1) "3") <> " may be the missing"]
    importing' `shouldThrow` (not . says ["mv -n"])
    removeFile (source </> copyOf (n 1) "3")
    void $ readProcess_ (proc "bash" ["-c", command])
    importing'
  it "names few of many conflict copies beside damage, and all in the list" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
        copyOf i = digits (n i) <> " 2.json"
        named text = [i | i <- [1 .. 5], pack (copyOf i) `isInfixOf` text]
        more = "and 2 more"
        inTerminal = "In a terminal, the import can list all of these files."
        rename i = renameFile (metadataFile source (n i)) (source </> copyOf i)
    write source [Edge nilNID (tshow i) (n i) | i <- [1 .. 5]] []
    traverse_ rename [1 .. 3]
    refused <- (importing source target *> fail "imported") `catch` \(e :: UserError) -> pure (tshow e)
    (named refused, inTerminal `isInfixOf` refused) `shouldBe` ([1, 2, 3], False)
    traverse_ rename [4, 5]
    refused' <- (importing source target *> fail "imported") `catch` \(e :: UserError) -> pure (tshow e)
    named refused' `shouldBe` [1, 2, 3]
    filter (`elem` [more, inTerminal]) (lines refused') `shouldBe` [more, inTerminal]
    (_, asked) <- answering source target ["a", "q"]
    map named asked `shouldBe` [[1, 2, 3], [1 .. 5]]
    map ((("  " <> more) `elem`) . lines) asked `shouldBe` [True, False]
  it "says beside damage how many of its files have other versions or conflict copies" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
        file i = digits (n i) <> ".json"
        versions nodeFile
          | takeFileName nodeFile `elem` [file 1, file 3] = Just 1
          | takeFileName nodeFile == file 4 = Nothing
          | otherwise = Just 0
        refused = do
          result <- try (importNodeFilesWith theSystem {conflictVersions = pure . versions} (\_ -> pure ()) Nothing "ge test" False source target)
          either (\(e :: UserError) -> pure (lines (tshow e))) (const (fail "imported")) result
        likely = "so changes on several devices at once are the likely reason. What is missing may be in those (conflict-versions): "
    write source [Edge nilNID (tshow i) (n i) | i <- [1 .. 4]] []
    -- a copy of a file without damage says nothing about the damage
    writeFile (source </> digits (n 2) <> " 2.json") "{}"
    writeFile (source </> file 4) "{\"id\":\"000000000004\",\"incoming\":[],\"outgoing\":[]}"
    filter ("conflict-versions" `isInfixOf`) <$> refused `shouldReturn` []
    for_ [1, 2] \i -> writeFile (source </> file i) (encodeUtf8 ("{\"id\":\"" <> pack (digits (n i)) <> "\",\"incoming\":[],\"outgoing\":[]}"))
    filter ("conflict-versions" `isInfixOf`)
      <$> refused
        `shouldReturn` ["2 of the files with these problems have other versions or conflict copies, " <> likely <> tshow (file 1) <> ", " <> tshow (file 2)]
    -- and of a file that can't be read
    writeFile (source </> file 3) "not a node"
    for_ [1, 2, 4] \i -> removeFile (source </> file i)
    removeFile (source </> digits (n 2) <> " 2.json")
    -- but not that of the same content
    writeFile (source </> file 2) "not a node"
    writeFile (source </> digits (n 2) <> " 2.json") "not a node"
    filter ("conflict-versions" `isInfixOf`)
      <$> refused
        `shouldReturn` ["1 of the files with these problems has other versions or conflict copies, " <> likely <> tshow (file 3)]
  it "takes a node file that is no file for damage" $ inDirectory \dir -> do
    let source = dir </> "source.g"
        nodeFile = metadataFile source (n 1)
        refusedWith problem make = do
          removePathForcibly nodeFile
          () <- make
          importing source (dir </> "new.g") `shouldThrow` says ["damaged-graph", problem]
    simple source
    refusedWith "1 problem" (writeFile nodeFile "not a node")
    refusedWith "1 problem" (createDirectory nodeFile)
    -- a pipe would never be read to its end
    refusedWith (digits (n 1) <> ".json is a pipe") (createNamedPipe nodeFile 0o600)
  it "asks nothing about a graph that it can import as it is" $ inDirectory \dir -> do
    let source = dir </> "source.g"
    simple source
    (result, asked) <- answering source (dir </> "new.g") []
    (result, asked) `shouldBe` (Right (), [])
    listDirectory dir >>= (`shouldMatchList` ["source.g", "new.g"])
  it "settles all at once that loses nothing, with Enter only" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
    write
      source
      ( day
          <> [ Edge (n 13) "trip" (n 1),
               Edge (n 2) "that day" (n 13),
               Edge nilNID "a\0" (n 1),
               Edge systemNodeNID "tags" (n 2),
               Edge nilNID "b" (n 2)
             ]
      )
      [(nilNID, "origin"), (n 13, "diary"), (n 1, "words")]
    before <- filesWithDates source
    (result, asked) <- answering source target ["", "", ""]
    result `shouldBe` Right ()
    map (take 2 . filter (not . null) . lines) asked
      `shouldBe` [ [ "Question 1 of 2: 1 node with edges or data that the new graph has no place for (nodes-left-out-in-use)",
                     "  the day 2025-03-02, " <> tshow (n 13) <> ": data, \"that day\" from " <> tshow (n 2) <> ", \"trip\" to " <> tshow (n 1)
                   ],
                   [ "Question 2 of 2: small fixes, which lose nothing",
                     "  1 system node with data: moved to new nodes (system-node-data)"
                   ],
                   [ "Ready to import 7 nodes and 3 data files:",
                     "- 1 node with edges or data that the new graph has no place for: kept in new nodes"
                   ]
                 ]
    filesWithDates source `shouldReturn` before
    contents <- sqliteContents target
    let to' label = [e.sink | e <- toList contents.edges, e.transition == label]
    [place] <- pure (to' "migrated-nodes")
    [new] <- pure (to' "from the day 2025-03-02")
    [origins] <- pure (to' "data of 000000000000")
    for_
      [ Edge nilNID "migrated-nodes" place,
        Edge new "trip" (n 1),
        Edge (n 2) "that day" new,
        Edge nilNID "a" (n 1),
        Edge systemNodeNID "tags (2)" (n 2)
      ]
      \e -> contents.edges `shouldSatisfy` member e
    contents.nodeData `shouldBe` mapFromList [(n 1, "words"), (new, "diary"), (origins, "origin")]
  it "has for each question the choices that it shows" $ inDirectory \dir -> do
    let source = dir </> "source.g"
        target = dir </> "new.g"
        dataFile = legacyNodeDataFile source (n 1)
        note = [Edge nilNID "a" (n 1)]
        future = [Edge importDatesNID "2999" (n 11), Edge (n 11) "03" (n 12), Edge (n 12) "02" (n 13), Edge (n 13) "00:00:01.000000000000" (n 1)]
        capitals = [(unsafeNID "AAAAAAAAAAAA", "big")]
        withStray = do
          write source [Edge nilNID "a" (unsafeNID "aaaaaaaaaaaa")] capitals
          removeFile (metadataFile source (unsafeNID "AAAAAAAAAAAA"))
          -- the node that has the data
          removePathForcibly (metadataFile source (unsafeNID "aaaaaaaaaaaa"))
          writeFile (metadataFile source (unsafeNID "aaaaaaaaaaaa")) "{\"id\":\"aaaaaaaaaaaa\",\"incoming\":[{\"t\":\"a\",\"n\":\"000000000000\"}],\"outgoing\":[]}"
        -- how the graph is made, what is answered, the code that the question
        -- has, and what data the new graph has if there is one
        cases :: [(IO (), [Text], String, Maybe [ByteString])]
        cases =
          [ (write source note [] >> writeFile (source </> "." <> digits (n 1) <> ".data.icloud") "x", ["", "w", ""], "unreadable-files", Just []),
            (write source note [(n 1, "x")] >> setFileMode dataFile 0, ["", "w", ""], "data-not-imported", Just []),
            (write source note [] >> createDirectory dataFile, ["w", ""], "unreadable-files", Just []),
            (write source future [(n 1, "x")], ["", "c", ""], "times-in-the-future", Just ["x"]),
            (write source note [(n 1, "x")] >> setFileSize dataFile 4294967297, [""], "blob-too-large", Nothing),
            (write source note [(n 1, "x")] >> setFileSize dataFile 4294967297, ["w", ""], "blob-too-large", Just []),
            (write source note [] >> addField source (n 1), [""], "unknown-fields", Nothing),
            (write source note [] >> addField source (n 1), ["l", ""], "unknown-fields", Just []),
            (write source (take 2 day <> [Edge (n 12) "02" nilNID, Edge nilNID "00:00:01.000000000000" (n 1), Edge nilNID "a" (n 1)]) [], [""], "nodes-left-out-in-use", Nothing),
            (write source (take 2 day <> [Edge (n 12) "02" nilNID, Edge nilNID "00:00:01.000000000000" (n 1), Edge nilNID "a" (n 1)]) [], ["l", ""], "nodes-left-out-in-use", Just []),
            (withStray, ["", ""], "data-without-node", Just ["big"]),
            (withStray, ["l", ""], "data-without-node", Just []),
            (withStray, ["1", "", ""], "data-without-node", Just ["big"]),
            (withStray, ["1", "l", ""], "data-without-node", Just []),
            (write source day [(n 13, "x"), (n 12, "y")], ["", ""], "nodes-left-out-in-use", Just ["x", "y"]),
            (write source day [(n 13, "x"), (n 12, "y")], ["l", ""], "nodes-left-out-in-use", Just []),
            (write source day [(n 13, "x"), (n 12, "y")], ["1", "l", "", ""], "nodes-left-out-in-use", Just ["x"]),
            (write source day [(n 13, "x"), (n 12, "y")], ["1", "r", ""], "nodes-left-out-in-use", Just ["x", "y"]),
            (write source note [(nilNID, "x")], ["", ""], "system-node-data", Just ["x"])
          ]
    for_ (zip [1 :: Int ..] cases) \(i, (make, answers, asksOf, expected)) -> do
      removePathForcibly source
      removePathForcibly target
      make
      before <- filesWithDates source
      (result, asked) <- answering source target answers
      let context = (i, asked, result)
      (context, length asked) `shouldBe` (context, length answers)
      unpack (headEx asked) `shouldSatisfy` isInfixOf ("(" <> asksOf <> ")")
      filesWithDates source `shouldReturn` before
      there <- doesPathExist target
      (context, there) `shouldBe` (context, isJust expected)
      when there do
        contents <- sqliteContents target
        (context, sort (toList contents.nodeData)) `shouldBe` (context, concat expected)
  it "leaves nothing behind and the source as it is if it is stopped at any question" $ inDirectory \dir -> do
    let source = dir </> "source.g"
    write source (Edge nilNID "a\0" (n 1) : day) [(n 13, "x")]
    before <- filesWithDates source
    for_ [[], [""], ["", ""], ["q"], ["", "q"], ["", "", "q"], ["1"], ["1", "q"], ["what?", "?", "a"]] \answers -> do
      (result, _) <- answering source (dir </> "new.g") answers
      result `shouldBe` Left "nothing was imported, and nothing was changed (import-stopped)"
      listDirectory dir `shouldReturn` ["source.g"]
      filesWithDates source `shouldReturn` before
  it "gives commands that a shell runs as they stand, looks again, and keeps the answers" $ inDirectory \dir -> do
    let (source, target) = (dir </> "it's `a` b.g", dir </> "new `.g")
        dataFile = legacyNodeDataFile source . n
        commands = spans . T.splitOn "`" . unlines . drop 1 . lines
        spans = \case
          _ : command : others -> command : spans others
          _ -> []
    for_ [2, 7] \count -> do
      removePathForcibly source
      removePathForcibly target
      write source [Edge nilNID "a" (n i) | i <- [1 .. count]] [(n i, "x") | i <- [1 .. count]]
      for_ [1 .. count] \i -> setFileMode (dataFile i) 0
      asked <- newIORef []
      let ask text = do
            modifyIORef' asked (text :)
            for_ (commands text) \command -> readProcess_ (proc "bash" ["-c", unpack command])
            pure (Just "")
      void (importNodeFilesWith theSystem (\_ -> pure ()) (Just ask) "ge test" False source target)
      -- one question, after which nothing is left to settle
      length <$> readIORef asked `shouldReturn` 1
      contents <- sqliteContents target
      length contents.nodeData `shouldBe` count
    -- the decision on the day is asked for once, also after a change
    removePathForcibly source
    removePathForcibly target
    write source (Edge (n 13) "trip" (n 1) : day) []
    asked <- newIORef []
    let ask text = do
          modifyIORef' asked (<> [text])
          count <- length <$> readIORef asked
          when (count == 1) $ write source (Edge nilNID "a" (n 5) : Edge (n 13) "trip" (n 1) : day) [(n 5, "new")]
          pure (Just "")
    void (importNodeFilesWith theSystem (\_ -> pure ()) (Just ask) "ge test" False source target)
    questions <- readIORef asked
    [any (`isInfixOf` q) ["Question", "source-changed", "Ready"] | q <- questions] `shouldBe` [True, True, True]
    contents <- sqliteContents target
    lookup (n 5) contents.nodeData `shouldBe` Just "new"
    [() | e <- toList contents.edges, e.transition == "trip"] `shouldBe` [()]
  it "repairs damage only in the new graph, and only if told to" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
    write source [Edge nilNID "a" (n 1), Edge (n 1) "b" (n 2), Edge nilNID "c" (n 2)] [(n 1, "x")]
    removeFile (metadataFile source (n 1))
    before <- filesWithDates source
    (stopping, asked) <- answering source target [""]
    stopping `shouldBe` Left "nothing was imported, and nothing was changed (import-stopped)"
    unpack (unlines asked)
      `shouldSatisfy` \said -> all (`isInfixOf` said) ["The graph is damaged: 2 problems (damaged-graph)", "Repair: rebuild 1 node from the edges of others"]
    doesPathExist target `shouldReturn` False
    (result, _) <- answering source target ["r", ""]
    result `shouldBe` Right ()
    filesWithDates source `shouldReturn` before
    contents <- sqliteContents target
    [e | e <- toList contents.edges, e.sink `elem` [n 1, n 2], e.source /= mimeTypesNID, e.transition /= "."]
      `shouldSatisfy` \es -> all (`elem` es) [Edge nilNID "a" (n 1), Edge (n 1) "b" (n 2), Edge nilNID "c" (n 2)]
    lookup (n 1) contents.nodeData `shouldBe` Just "x"
  it "asks again before it repairs damage that the question didn't have" $ inDirectory \dir -> do
    let source = dir </> "source.g"
        about = ["damaged-graph", "Ready", "source-changed"]
    write source [Edge nilNID "a" (n 1), Edge nilNID "b" (n 2)] []
    removeFile (metadataFile source (n 1))
    asked <- newIORef []
    let ask text = do
          before <- readIORef asked
          let topic = find (`isInfixOf` text) about
          writeIORef asked (before <> [topic])
          when (topic == Just "Ready" && topic `notElem` before) $
            removeFile (metadataFile source (n 2))
          pure (Just (if topic == Just "damaged-graph" then "r" else ""))
    void (importNodeFilesWith theSystem (\_ -> pure ()) (Just ask) "ge test" False source (dir </> "new.g"))
    readIORef asked
      `shouldReturn` map Just ["damaged-graph", "Ready", "source-changed", "damaged-graph", "Ready"]
  it "writes a long list to a file beside the new graph" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
    write source [Edge nilNID (tshow i <> "\0") (n 1) | i <- [1 .. 12 :: Int]] []
    writeFile (target <> ".import.txt") "mine"
    (result, _) <- answering source target ["", ""]
    result `shouldBe` Right ()
    listDirectory dir >>= (`shouldMatchList` ["source.g", "new.g", "new.g.import.txt", "new.g.import-2.txt"])
    written <- decodeUtf8 <$> readFile (target <> ".import-2.txt")
    length (filter ("\\0\"-> " `isInfixOf`) (lines written)) `shouldBe` 12
  it "writes the file with the details under the same headings as it says them" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
        headings = (`elem` ["nothing needs you", "please look at:", "what changed:"])
        written = filter (\l -> headings l || "- " `isPrefixOf` l) . lines . decodeUtf8 <$> readFile (target <> ".import.txt")
        withLinks = write source (Edge nilNID "e\x301" (n 1) : Edge nilNID "\xe9" (n 1) : [Edge nilNID (tshow i <> "\0") (n 1) | i <- [1 .. 12 :: Int]]) []
        changed = ["what changed:", "- 12 labels with the character U+0000: taken out", "- 1 link became one with another between the same nodes"]
    withLinks
    fst <$> answering source target ["", ""] `shouldReturn` Right ()
    written `shouldReturn` ("nothing needs you" : changed)
    removePathForcibly target
    removeFile (target <> ".import.txt")
    writeFile (source </> "zzzzzzzzzzzz.data") "x"
    fst <$> answering source target ["", ""] `shouldReturn` Right ()
    written `shouldReturn` (["please look at:", "- 1 data file of no node, not imported (data-without-node)"] <> changed)
  it "says which files with details are from earlier imports" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
        ends = do
          removePathForcibly target
          (out, said) <- saying
          void (importNodeFilesWith theSystem {say = out} (\_ -> pure ()) Nothing "ge test" False source target)
          filter (".txt" `isInfixOf`) <$> said
        details number = "details: " <> pack target <> ".import" <> number <> ".txt"
    write source [Edge nilNID "e\x301" (n 1), Edge nilNID "\xe9" (n 1)] []
    ends `shouldReturn` [details ""]
    ends `shouldReturn` [details "-2", "new.g.import.txt beside the new graph is from an earlier import"]
    ends `shouldReturn` [details "-3", "new.g.import.txt and new.g.import-2.txt beside the new graph are from earlier imports"]
    -- also if this one has no details, since the file would seem to be its own
    removePathForcibly source
    simple source
    removeFile (target <> ".import-2.txt")
    ends `shouldReturn` ["new.g.import.txt beside the new graph is from an earlier import"]
  it "refuses an edge from system-nodes that has the name of another system node" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
        names = [s.name | s <- systemNodes, s.parent == Just "system-nodes"]
        right = [Edge systemNodeNID "tags" tagsNID, Edge tagsNID "red" (n 2), Edge systemNodeNID "mine" (n 1)]
    length names `shouldSatisfy` (> 5)
    for_ names \name -> do
      removePathForcibly source
      write source (right <> [Edge systemNodeNID name (n 1)]) []
      importing source target `shouldThrow` says ["system-name-in-use", unpack name]
    removePathForcibly source
    write source right []
    importing source target
    contents <- sqliteContents target
    [e.transition | e <- toList contents.edges, e.source == systemNodeNID, e.sink == n 1] `shouldBe` ["mine"]
  it "takes a URL with a domain of any length" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
        domain = replicate 1025 'a'
    write source [Edge importUrlsNID ("https://" <> domain <> "/x") (n 1)] []
    importing source target
    contents <- sqliteContents target
    [e.transition | e <- toList contents.edges, length e.transition > 1000] `shouldBe` [domain]
  it "refuses ids that a SQLite graph gives to its own nodes" $ inDirectory \dir -> do
    let source = dir </> "source.g"
    Just label <- pure (lookup "tags" hierarchyLabels)
    write source [Edge nilNID "a" (n 1)] [(label, "strangers")]
    importing source (dir </> "new.g") `shouldThrow` says ["fixed-ids-in-use", show label]
    -- which is said once, also of a node with data that can't be changed
    Just name <- pure (find (\s -> s.nid `notMember` systemNodeNIDs) systemNodes)
    removePathForcibly source
    write source [Edge nilNID "a" name.nid] [(name.nid, "strange")]
    importing source (dir </> "new.g") `shouldThrow` (not . says ["system-node-data"])
  it "refuses data whose name differs from its node's only in capitals" $ inDirectory \dir -> do
    let source = dir </> "source.g"
        importing' = importing source (dir </> "new.g")
    write source [Edge nilNID "a" (unsafeNID "aBcDeFgHiJkL"), Edge nilNID "b" (n 1)] [(n 1, "text")]
    writeFile (source </> "AbCdEfGhIjKl.data") "x"
    importing' `shouldThrow` says ["data-without-node", "AbCdEfGhIjKl.data for @aBcDeFgHiJkL"]
    -- other data without a node is only named
    renameFile (source </> "AbCdEfGhIjKl.data") (source </> "zzzzzzzzzzzz.data")
    importing'
  it "gives a node no other data while its own isn't downloaded, and names what it doesn't import" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
        node = unsafeNID "aBcDeFgHiJkL"
    write source [Edge nilNID "a" node] []
    for_ [".aBcDeFgHiJkL.data.icloud", "AbCdEfGhIjKl.data", "aBcDeFgHiJkL.json.unparsable", ".gitignore", ".photo.jpg.icloud", "b", "c", ".DS_Store"] \name ->
      writeFile (source </> name) "x"
    importing source target `shouldThrow` \e -> says ["unreadable-files", "the data of @aBcDeFgHiJkL"] e && not (says ["data-without-node"] e)
    (result, asked) <- answering source target ["w", ""]
    (result, length asked) `shouldBe` (Right (), 2)
    contents <- sqliteContents target
    contents.nodeData `shouldBe` mempty
    written <- decodeUtf8 <$> readFile (target <> ".import.txt")
    for_
      [ ["- 1 data file of no node, not imported (data-without-node)", "  AbCdEfGhIjKl.data"],
        ["- 1 file that fix kept, since it couldn't read it, not imported: edges may be only there", "  \"aBcDeFgHiJkL.json.unparsable\""],
        ["- 4 files that ge doesn't know, not imported", "  \".gitignore\"", "  \"b\"", "  \"c\"", "  \"photo.jpg\", not downloaded from iCloud"],
        ["- 1 file whose newest version isn't downloaded from iCloud or another service: left out", "  the data of @aBcDeFgHiJkL"]
      ]
      \part -> written `shouldSatisfy` isInfixOf (unlines part :: Text)
  it "asks about nodes whose data file is gone, the newest first" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
        hashed i = Edge fileHashesNID (replicate 127 'a' <> tshow i) (n i)
        about = "3 nodes for which ge recorded data, but whose data files aren't here"
        time seconds = utcToLocalZonedTime (UTCTime (fromGregorian 2025 3 2) seconds) <&> pack . formatTime defaultTimeLocale "%Y-%m-%d %H:%M"
    write
      source
      ( [hashed i | i <- [1, 2, 3, 5]]
          <> day
          <> [Edge (n 13) "00:00:01.000000000000" (n 2), Edge (n 13) "00:05:00.000000000000" (n 3)]
          <> [Edge nilNID label (n 3) | label <- ["", "12", "photo.jpg"]]
          -- without a hash, nothing tells that it had data
          <> [Edge nilNID "a" (n 4)]
      )
      [(n 1, "text")]
    importing source target `shouldThrow` \e ->
      length (lines (tshow e)) == 2 && says ["- " <> unpack about <> " (data-file-missing), such as the data of " <> show (n 3)] e
    listDirectory dir `shouldReturn` ["source.g"]
    older <- time 1
    newer <- time 300
    let cases =
          [ "  the data of " <> tshow (n 3) <> " (changed " <> newer <> "), \"photo.jpg\"",
            "  the data of " <> tshow (n 2) <> " (changed " <> older <> ")",
            "  the data of " <> tshow (n 5)
          ]
        importing' ask = do
          (out, said) <- saying
          void (importNodeFilesWith theSystem {say = out} (\_ -> pure ()) (Just ask) "ge test" False source target)
          dropWhile (/= "please look at:") <$> said
    asked <- newIORef []
    said <- importing' \text -> do
      modifyIORef' asked (<> [text])
      count <- length <$> readIORef asked
      pure (headMay (drop (count - 1) ["w", ""]))
    take 5 said `shouldBe` ["please look at:", "- " <> about <> ": imported without data"] <> cases
    [question, _] <- readIORef asked
    take 3 (drop 2 (lines question)) `shouldBe` cases
    contents <- sqliteContents target
    contents.nodeData `shouldBe` singletonMap (n 1) "text"
    -- once the files have arrived, there is nothing to ask
    removePathForcibly target
    writeIORef asked []
    _ <- importing' \text -> do
      modifyIORef' asked (<> [text])
      for_ [2, 3, 5] \i -> writeFile (legacyNodeDataFile source (n i)) "late"
      pure (Just "")
    length <$> readIORef asked `shouldReturn` 1
    contents' <- sqliteContents target
    contents'.nodeData `shouldBe` mapFromList ((n 1, "text") : [(n i, "late") | i <- [2, 3, 5]])
  it "shows the ten newest of many nodes whose data file is gone" $ inDirectory \dir -> do
    let source = dir </> "source.g"
        times = [Edge (n 13) ("00:00:" <> T.justifyRight 2 '0' (tshow i) <> ".000000000000") (n i) | i <- [20 .. 31]]
    write source ([Edge fileHashesNID (replicate 125 'a' <> tshow (100 + i)) (n i) | i <- [20 .. 31]] <> day <> times) []
    (result, asked) <- answering source (dir </> "new.g") ["a", "w", ""]
    result `shouldBe` Right ()
    let named text = [i | line <- lines text, i <- [20 .. 31], ("  the data of " <> tshow (n i)) `isPrefixOf` line]
    map named asked `shouldBe` [[31, 30 .. 22], [31, 30 .. 20], []]
    map (("  and 2 more" `elem`) . lines) asked `shouldBe` [True, False, False]
  it "names the conflict copy of a data file that is gone" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
        copyOf i = source </> digits (n i) <> " 2.data"
    write source [Edge fileHashesNID (replicate 127 'a' <> tshow i) (n i) | i <- [1, 2, 3]] [(n 1, "text")]
    for_ [1, 2] \i -> writeFile (copyOf i) (encodeUtf8 (tshow i))
    asked <- newIORef []
    void $
      importNodeFilesWith
        theSystem
        (\_ -> pure ())
        ( Just \text -> do
            modifyIORef' asked (<> [text])
            count <- length <$> readIORef asked
            when (count == 1) $ renameFile (copyOf 2) (legacyNodeDataFile source (n 2))
            pure (headMay (drop (count - 1) ["", "w", ""]))
        )
        "ge test"
        False
        source
        target
    let about = filter (" 2.data" `isInfixOf`) . lines
    map about
      <$> readIORef asked
        `shouldReturn` [ [ "  \"" <> pack (digits (n 2)) <> " 2.data\" may be the missing " <> pack (digits (n 2)) <> ".data. To use it: `mv -n " <> shellWord (pack (copyOf 2)) <> " " <> pack (legacyNodeDataFile source (n 2)) <> "`"
                         ],
                         [],
                         []
                       ]
    contents <- sqliteContents target
    contents.nodeData `shouldBe` mapFromList [(n 1, "text"), (n 2, "2")]
  it "asks once about data that isn't usable, also if the node has a hash" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
        node = unsafeNID "aBcDeFgHiJkL"
        dataFile = legacyNodeDataFile source node
        cases =
          [ (writeFile (source </> ".aBcDeFgHiJkL.data.icloud") "x", "w"),
            (createDirectory dataFile, "w"),
            (writeFile dataFile "x" *> setFileMode dataFile 0, "w"),
            (writeFile dataFile "" *> setFileSize dataFile 4294967297, "w"),
            (writeFile (source </> "AbCdEfGhIjKl.data") "x", "l"),
            (writeFile (source </> "AbCdEfGhIjKl.data") "x", "")
          ] ::
            [(IO (), Text)]
    for_ cases \(make, answer) -> do
      removePathForcibly source
      removePathForcibly target
      write source [Edge fileHashesNID (replicate 128 'a') node, Edge nilNID "a" node] []
      make
      importing source target `shouldThrow` (not . says ["data-file-missing"])
      (result, asked) <- answering source target [answer, ""]
      (result, length asked) `shouldBe` (Right (), 2)
  it "calls a new node by what it stands for while it asks" $ inDirectory \dir -> do
    let source = dir </> "source.g"
        later = [Edge importDatesNID "2999" (n 21), Edge (n 21) "03" (n 22), Edge (n 22) "02" (n 23), Edge (n 23) "12:00:00.000000000000" (n 13)]
    write source (day <> later) [(n 13, "diary")]
    (result, asked) <- answering source (dir </> "new.g") ["", "c", ""]
    result `shouldBe` Right ()
    [_, clock, _] <- pure asked
    clock `shouldSatisfy` isInfixOf "\n  the new node for the day 2025-03-02: 2999-03-02 "
  it "refuses times later than now, unless they are to be cut" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
    write
      source
      [ Edge importDatesNID "2999" (n 11),
        Edge (n 11) "03" (n 12),
        Edge (n 12) "02" (n 13),
        Edge (n 13) "00:00:01.000000000000" (n 2),
        Edge nilNID "a\0" (n 2)
      ]
      []
    shown <-
      formatTime defaultTimeLocale "%Y-%m-%d %H:%M"
        <$> utcToLocalZonedTime (UTCTime (fromGregorian 2999 3 2) 1)
    -- with the other refusals
    importing source target
      `shouldThrow` says
        ["times-in-the-future", show (n 2) <> ": " <> shown, "label-with-nul"]
    removePathForcibly source
    write
      source
      [ Edge importDatesNID "2999" (n 11),
        Edge (n 11) "03" (n 12),
        Edge (n 12) "02" (n 13),
        Edge (n 13) "00:00:01.000000000000" (n 2)
      ]
      []
    importing source target `shouldThrow` says ["times-in-the-future"]
    before <- getPOSIXTime
    void (importNodeFilesWith theSystem (\_ -> pure ()) Nothing "ge test" True source target)
    withLogGraph "ge test" (pure ()) target \g -> withTransaction g Reading id \tx ->
      nodeTimes (connection tx) (n 2) >>= \case
        Just (NodeTimes (Just (Hlc created _)) (Just (Hlc modified _))) -> do
          created `shouldBe` modified
          fromIntegral created `shouldSatisfy` \t -> t >= before * 1000 - 1 && t < before * 1000 + 600000
        times -> expectationFailure (show times)
  it "refuses times that are later than the change since the clock was set back" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
        ahead = (+ 7200) <$> getPOSIXTime
        importing' = importNodeFilesWith theSystem {clock = ahead} (\_ -> pure ()) Nothing "ge test"
    soon <- posixSecondsToUTCTime . (+ 3600) <$> getPOSIXTime
    let part format = pack (formatTime defaultTimeLocale format soon)
    write
      source
      [ Edge importDatesNID (part "%Y") (n 11),
        Edge (n 11) (part "%m") (n 12),
        Edge (n 12) (part "%d") (n 13),
        Edge (n 13) (part "%H:%M:%S.000000000000") (n 2)
      ]
      []
    importing' False source target `shouldThrow` says ["times-in-the-future", show (n 2)]
    listDirectory dir `shouldReturn` ["source.g"]
    void (importing' True source target)
  it "refuses data that is no file, and takes links to files" $ inDirectory \dir -> do
    let source = dir </> "source.g"
        dataFile = legacyNodeDataFile source (n 1)
    simple source
    let refusedWith make = do
          removePathForcibly dataFile
          make
          importing source (dir </> "new.g") `shouldThrow` says ["unreadable-files", digits (n 1)]
    refusedWith (createDirectory dataFile)
    refusedWith (createNamedPipe dataFile 0o600)
    refusedWith (createFileLink "nowhere" dataFile)
    removePathForcibly dataFile
    writeFile (dir </> "elsewhere") "linked"
    createFileLink "../elsewhere" dataFile
    importing source (dir </> "new.g")
    contents <- sqliteContents (dir </> "new.g")
    lookup (n 1) contents.nodeData `shouldBe` Just "linked"
  it "stops if the source changes, whenever that is" $ inDirectory \dir -> do
    let source = dir </> "source.g"
        one = legacyNodeDataFile source (n 1)
        two = legacyNodeDataFile source (n 2)
        added = legacyNodeDataFile source (n 3)
        swap = do
          renameFile one (dir </> "aside")
          renameFile two one
          renameFile (dir </> "aside") two
        -- without a handle, since GHC refuses to write a file by one while
        -- another thread of the process, here one of the import, reads it
        overwrite file text =
          bracket (openFd file WriteOnly defaultFileFlags {trunc = True}) closeFd \fd ->
            void (fdWrite fd text)
        changes =
          [ ("swapped", swap, [digits (n 1) <> ".data\" was changed", digits (n 2) <> ".data\" was changed"]),
            ("replaced", writeFile (dir </> "aside") "1" >> renameFile (dir </> "aside") one, [digits (n 1) <> ".data\" was changed"]),
            ("written in place", overwrite one "2", [digits (n 1) <> ".data\" was changed"]),
            ("added", writeFile added "3", [digits (n 3) <> ".data\" was added"]),
            ("removed", removeFile two, [digits (n 2) <> ".data\" was removed"]),
            -- which looks like damage if it is noticed
            ("node removed", removeFile (metadataFile source (n 3)), [digits (n 3) <> ".json\" was removed"]),
            ("renamed", renameDirectory source (dir </> "moved.g"), ["was removed"])
          ]
        stages = [(== SourceNoted), (== NodeFilesRead), \case DataRead _ -> True; _ -> False, (== GraphBuilt)]
    for_ changes \(_ :: Text, change, named) -> for_ stages \isStage -> do
      removePathForcibly source
      removePathForcibly (dir </> "moved.g")
      write source [Edge nilNID "a" (n 1), Edge nilNID "b" (n 2), Edge nilNID "c" (n 3)] [(n 1, "1"), (n 2, "2")]
      changed <- newIORef False
      let stage s =
            when (isStage s) $
              atomicModifyIORef' changed (True,)
                -- to its end, also if another thread of the import fails at
                -- what is half done and has this one stopped
                >>= \was -> unless was (uninterruptibleMask_ change)
      importNodeFilesWith theSystem stage Nothing "ge test" False source (dir </> "new.g") `shouldThrow` says ("source-changed" : named)
      remaining <- filter (`notElem` ["source.g", "moved.g"]) <$> listDirectory dir
      remaining `shouldBe` []
  it "leaves alone what appears at the target during the import" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
        stage s = when (s == GraphBuilt) (createDirectory target)
    simple source
    importNodeFilesWith theSystem stage Nothing "ge test" False source target `shouldThrow` says ["target-exists"]
    listDirectory target `shouldReturn` []
    listDirectory dir >>= (`shouldMatchList` ["source.g", "new.g"])
  -- (hdiutil makes the disk)
  onMacOS . it "leaves nothing when the disk is full, at any point, and says so" $ inDirectory \dir -> do
    let (source, disk, image) = (dir </> "source.g", dir </> "disk", dir </> "disk.dmg")
        (ballast, target) = (disk </> "ballast", disk </> "new.g")
        hdiutil arguments = readProcess_ (proc "hdiutil" arguments)
    write
      source
      (Edge nilNID "" (n 1) : [Edge (n i) (tshow j) (n j) | i <- [1 .. 20], j <- [1 .. 20]])
      [(n 1, "text"), (n 2, B.replicate 300000 7)]
    createDirectory disk
    void $ hdiutil ["create", "-size", "8m", "-fs", "HFS+", "-volname", "full", image]
    let mounted =
          bracket_
            (hdiutil ["attach", "-nobrowse", "-mountpoint", disk, image])
            (hdiutil ["detach", "-force", disk])
    mounted do
      -- all that is free, of which each import gets a little more back
      size <-
        bracket (openFd ballast WriteOnly defaultFileFlags {creat = Just 0o600}) closeFd \fd -> do
          let fill written =
                tryIO (fdWrite fd (replicate 4096 'x'))
                  >>= either (const (pure written)) (fill . (+ written) . fromIntegral)
          fill 0
      before <- sort <$> listDirectory disk
      let failuresFrom free = do
            setFileSize ballast (size - free)
            try (importing source target) >>= \case
              Right () -> pure 0
              Left (e :: UserError) -> do
                show e `shouldSatisfy` isInfixOf "free some space and try again (disk-full)"
                (sort <$> listDirectory disk) `shouldReturn` before
                (+ 1) <$> failuresFrom (free + 65536)
      failures <- failuresFrom 0
      -- the database alone needs more than this
      failures `shouldSatisfy` (> (3 :: Int))
      contents <- sqliteContents target
      lookup (n 2) contents.nodeData `shouldBe` Just (B.replicate 300000 7)
  it "says that the new graph failed, not the data, when that can't be written" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
        files = [(n i, B.replicate 5000 (fromIntegral i)) | i <- [1 .. 20]]
        -- As when the target's disk is gone. Renamed, and only once, since the
        -- other threads of the import still write there, and can make it anew.
        stage s =
          when (s == DataRead (n 1)) $
            listDirectory dir >>= traverse_ \name ->
              when (".new.g.importing" `isPrefixOf` name) $
                renameDirectory (dir </> name </> "graph" </> "blobs") (dir </> name </> "gone")
    write source [Edge nilNID (tshow i) i | (i, _) <- files] files
    importNodeFilesWith theSystem stage Nothing "ge test" False source target
      `shouldThrow` \e -> says ["import-failed", ".new.g.importing"] e && not (says ["data-not-imported"] e)
    listDirectory dir `shouldReturn` ["source.g"]
  it "names what a killed import left, and leaves it alone" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
        leftovers = [".new.g.importing123", ".new.g.importing", ".new.g.importing1x"]
    simple source
    for_ leftovers (createDirectory . (dir </>))
    importing source target
    listDirectory dir >>= (`shouldMatchList` (["source.g", "new.g"] <> leftovers))
  it "uses the types given by hand, under any of several nodes" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
    write
      source
      [ Edge mimeTypesNID "text" (n 1),
        Edge mimeTypesNID "text" (n 2),
        Edge (n 2) "plain" (n 3),
        Edge (n 1) "markdown" (n 4),
        Edge (n 4) "" (n 5),
        Edge nilNID "a" (n 6)
      ]
      [(n 5, "hello"), (n 6, "words")]
    importing source target
    typesIn target [n 5, n 6] `shouldReturn` [(n 4, n 5), (n 3, n 6)]
  it "takes a member edge that it adds for no type of a file" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
    -- an extension that is also a list
    write
      source
      [ Edge fileExtensionsNID "jpeg" (n 1),
        Edge (n 2) "worse" (n 1),
        Edge (n 1) "31" (n 2)
      ]
      [(n 2, "words")]
    importing source target
    tree <-
      withLogGraph "ge test" (pure ()) target \g ->
        runWithAccess g Reading typeTree >>= either (fail . show) pure
    types <- map fst <$> typesIn target [n 2]
    [(t == n 1, mimeTypesOf tree t) | t <- types]
      `shouldMatchList` [(True, []), (False, [MimeType "text" "plain"])]
  it "finds the extension of a name after NFC" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
        separate = "e\x301"
    write
      source
      [ Edge mimeTypesNID "text" (n 1),
        Edge (n 1) "plain" (n 2),
        Edge (n 1) "markdown" (n 3),
        Edge (n 1) "x-custom" (n 4),
        Edge fileExtensionsNID "txt" (n 2),
        Edge fileExtensionsNID "md" (n 3),
        Edge fileExtensionsNID separate (n 4),
        -- the first in code point order is f.txt only after NFC
        Edge nilNID (separate <> ".md") (n 5),
        Edge nilNID "f.txt" (n 5),
        Edge nilNID ("doc." <> separate) (n 6)
      ]
      [(n 5, "words"), (n 6, "words")]
    importing source target
    typesIn target [n 5, n 6] `shouldReturn` [(n 2, n 5), (n 4, n 6)]
  it "takes every label of an edge into a file for a name, also a URL" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "new.g")
    write
      source
      [ Edge mimeTypesNID "text" (n 1),
        Edge (n 1) "markdown" (n 2),
        Edge fileExtensionsNID "md" (n 2),
        Edge nilNID "a" (n 5),
        Edge (n 6) "b.md" (n 5),
        Edge importUrlsNID "https://a.com/c.md" (n 6)
      ]
      [(n 5, "words"), (n 6, "words")]
    importing source target
    typesIn target [n 5, n 6] `shouldReturn` [(n 2, n 5), (n 2, n 6)]
  where
    n = smallNID
    -- by file
    typesIn target files = sortOn snd . filter ((`elem` files) . snd) <$> membersIn target
    digits = unpack . nidRepresentation
    -- a refusal with all of this in it
    says parts (e :: UserError) = all (`isInfixOf` show e) (parts :: [String])
    simple dir = write dir [Edge nilNID "a" (n 1)] [(n 1, "text")]
    day = [Edge importDatesNID "2025" (n 11), Edge (n 11) "03" (n 12), Edge (n 12) "02" (n 13)]
    importing source target =
      void (importNodeFilesWith theSystem (\_ -> pure ()) Nothing "ge test" False source target)
    -- import with these answers, then the end of the input. Also what was asked.
    answering source target answers = do
      left' <- newIORef answers
      asked <- newIORef []
      let ask text =
            readIORef left' >>= \case
              [] -> pure Nothing
              answer : rest -> do
                writeIORef left' rest
                modifyIORef' asked (<> [text])
                pure (Just answer)
      result <- try (importNodeFilesWith theSystem (\_ -> pure ()) (Just ask) "ge test" False source target)
      (bimap (\(e :: UserError) -> tshow e) (const ()) result,) <$> readIORef asked
    addField source m = do
      node <- readFile (metadataFile source m)
      writeFile (metadataFile source m) ("{\"title\":1," <> drop 1 node)
    -- names, content, modes and dates
    filesWithDates dir = do
      names <- sort <$> listDirectory dir
      for names \name -> do
        status <- getSymbolicLinkStatus (dir </> name)
        content <- tryIO (if fileSize status < 100000 then readFile (dir </> name) else pure "")
        pure (name, either (const "") id content, fileMode status, modificationTimeHiRes status, fileID status)
    filesOf dir = do
      names <- sort <$> listDirectory dir
      for names \name -> (name,) <$> readFile (dir </> name)

inDirectory :: (FilePath -> IO a) -> IO a
inDirectory = withSystemTempDirectory "import-node-files"

-- | What takes what an import says, and the lines that it was told so far
saying :: IO (Text -> IO (), IO [Text])
saying = do
  said <- newIORef []
  pure (\text -> modifyIORef' said (<> lines text), readIORef said)

-- | Make a graph of node files
write :: FilePath -> [Edge Text] -> [(NID, ByteString)] -> IO ()
write dir edges datas = do
  initializeGraph dir
  let ids = setFromList (nilNID : map fst datas <> concat [[e.source, e.sink] | e <- edges]) :: Set NID
  for_ ids \m ->
    serializeNodeEx
      ( Node
          { nid = m,
            augmentation = Nothing :: Maybe ByteString,
            incoming = setFromList [Connect e.transition e.source | e <- edges, e.sink == m],
            outgoing = setFromList [Connect e.transition e.sink | e <- edges, e.source == m]
          } ::
          Node Text (Maybe ByteString)
      )
      dir
  for_ datas \(m, bytes) -> writeFile (legacyNodeDataFile dir m) bytes

-- | The member edges of a SQLite graph: what has the member, and the member
membersIn :: FilePath -> IO [(NID, NID)]
membersIn target =
  withLogGraph "ge test" (pure ()) target \g -> withTransaction g Reading id \tx ->
    map (\e -> (e.source, e.sink)) . filter ((== memberLabelNID) . (.transition)) . toList
      <$> allEdges (connection tx)

-- * What nodes show

-- | What nodes show: the names of their tags, and the nodes in their lists of
-- favorites and worse nodes, by the label of the list
data Shown = Shown
  { tags :: Map NID (Set Text),
    lists :: Map (NID, Text) (Set NID)
  }
  deriving stock (Eq, Show)

-- | Read with the reader of tags that `ge` has, and with these paths from a
-- node to those in its lists
readShown :: (LabelledReading r) => [(Text, Path)] -> [NID] -> Eff r Shown
readShown listPaths ns = do
  tags <- map (.tags) <$> fetchAll fetchTags (setFromList ns)
  lists <- for [(m, l, p) | m <- ns, (l, p) <- listPaths] \(m, l, p) -> do
    found <- resolvePath m p
    pure ((m, l), foldMap targets found.resolutions)
  pure Shown {tags, lists = mapFromList lists}

-- | A small graph of node files: its edges, without those that every graph has,
-- and its nodes with data
genGraph :: Gen ([Edge Text], [NID])
genGraph = do
  edges <- resize 35 (listOf1 genEdge)
  datas <- sublistOf nodes
  pure (ordNub edges, datas)
  where
    nodes = map smallNID [1 .. 6]
    -- so few that they often are several of these at once
    special = elements (map smallNID [1 .. 3])
    systemNode = elements [tagsNID, tagsNID, tagsNID, tagsNID, importUrlsNID, importUrlsNID, sequenceIDsNID, sequenceIDsNID, mimeTypesNID, fileExtensionsNID, systemNodeNID, nilNID]
    node = elements nodes
    label = frequency [(3, pure ""), (6, elements ["x", "y", "e\x301", "\xe9"]), (3, elements ["description", "favorites", "worse"])]
    tag = frequency [(8, elements ["red", "blue", "green"]), (1, pure ""), (1, label)]
    list = elements ["favorites", "worse"]
    genEdge =
      frequency
        [ (5, Edge tagsNID <$> tag <*> special),
          (2, Edge tagsNID <$> tag <*> systemNode),
          (3, Edge <$> node <*> list <*> special),
          (2, Edge <$> node <*> list <*> systemNode),
          (10, Edge <$> special <*> label <*> node),
          (3, Edge <$> node <*> label <*> node),
          (2, Edge importUrlsNID <$> elements ["https://a.com/x", "http://b.com/y"] <*> node),
          (2, Edge sequenceIDsNID <$> elements ["7", ""] <*> node),
          (1, Edge mimeTypesNID <$> elements ["text", ""] <*> special),
          (2, Edge <$> special <*> pure "plain" <*> special),
          (2, Edge fileExtensionsNID <$> elements ["txt", "md", ""] <*> special)
        ]

test_importedTags :: TestTree
test_importedTags =
  testGroup
    "tags and lists in an import"
    [ testProperty "keep all but what the import names" . withMaxSuccess 50 $
        forAllShrink genGraph (liftShrink2 (shrinkList (const [])) (shrinkList (const []))) \(edges, datas) ->
          ioProperty (keepsShown (systemEdges <> edges) datas),
      testProperty "keep what the type that the import gives a file keeps" . once . ioProperty $
        let n = smallNID
            edges = [Edge mimeTypesNID "text" (n 2), Edge (n 2) "plain" (n 1), Edge (n 1) "favorites" (n 1)]
         in keepsShown (systemEdges <> edges) [n 1],
      -- without importing them, so many graphs are quick to look at
      testProperty "are tested in all of these cases" . checkCoverage $
        forAll genGraph \graph ->
          foldr (\(name, isCase) -> cover 5 isCase name) (property True) (casesIn graph)
    ]

-- | What makes the tags and lists of a graph hard to import, and whether the
-- graph has it
casesIn :: ([Edge Text], [NID]) -> [(String, Bool)]
casesIn (edges, datas) =
  [ ("tags is a tag", tagsNID `elem` tagNodes),
    ("tags is a list", tagsNID `elem` listNodes),
    ("a tag has a tag", any (\e -> e.source `elem` tagNodes && e.source /= tagsNID && e.sink `elem` tagNodes) edges),
    ("a tag has two names", length (ordNub redOrBlue) < length redOrBlue),
    ("a named edge beside a member edge", any (\(e, e') -> isNamed e && e'.transition == "") twoToOne),
    ("two named edges", any (\(e, e') -> isNamed e && isNamed e' && e /= e') twoToOne),
    ("only a tag's description", any (\e -> e.transition == "description" && e `notElem` map fst twoToOne) fromTags),
    ("a tag has a file by a named edge", any (\e -> isNamed e && e.sink `elem` datas) fromTags),
    ("imported URLs", any ((== importUrlsNID) . (.source)) edges),
    ("imported URLs in a list", importUrlsNID `elem` listNodes && any ((== importUrlsNID) . (.source)) edges),
    ("sequence-ids in a list", sequenceIDsNID `elem` listNodes && any ((== sequenceIDsNID) . (.source)) edges),
    ("sequence-ids is a tag", sequenceIDsNID `elem` tagNodes && any ((== sequenceIDsNID) . (.source)) edges),
    ("extensions", any ((== fileExtensionsNID) . (.source)) edges)
  ]
  where
    tagEdges = [e | e <- edges, e.source == tagsNID]
    tagNodes = map (.sink) tagEdges
    listNodes = [e.sink | e <- edges, e.transition `elem` ["favorites", "worse"]]
    redOrBlue = ordNub [e.sink | e <- tagEdges, e.transition == "red"] <> ordNub [e.sink | e <- tagEdges, e.transition == "blue"]
    fromTags = [e | e <- edges, e.source `elem` tagNodes]
    twoToOne = [(e, e') | e <- fromTags, e' <- edges, e' /= e, e'.source == e.source, e'.sink == e.sink]
    isNamed e = e.transition `notElem` ["", "description", "favorites", "worse"]

-- | Import a graph of node files with these edges and nodes with data. Every node
-- has the tags and lists that it had, but for the exceptions of
-- docs/storage-sync/imports-types-and-migration.md, "Tags through a named
-- edge", and those of the type that the import gives to a file that has none.
-- The import names exactly the edges that gave what is lost.
keepsShown :: [Edge Text] -> [NID] -> IO Property
keepsShown edges datas = inDirectory \dir -> do
  let (source, target) = (dir </> "source.g", dir </> "target.g")
      nodes = filter (`notElem` [importDatesNID, fileHashesNID]) (ordNub (concat [[e.source, e.sink] | e <- edges] <> datas))
  write source edges [(m, "words") | m <- datas]
  old <- runOnDisk source . textLabels $ readShown [("favorites", [path|favorites/*|]), ("worse", [path|worse/*|])] nodes
  named <- importNodeFilesWith theSystem (\_ -> pure ()) Nothing "ge test" False source target
  new <-
    withLogGraph "ge test" (pure ()) target \g ->
      runWithAccess g Reading (readShown [("favorites", [path|favorites/.|]), ("worse", [path|worse/.|])] nodes)
        >>= either (fail . show) pure
  let isException e =
        e.transition `elem` ["description", "favorites", "worse"]
          || (e.source `elem` [tagsNID, importUrlsNID] && e.transition /= "")
      tree = treeOf [Edge e.source (Named (toNFC e.transition)) e.sink | e <- edges, e.transition `notElem` ["description", "favorites", "worse"]]
      typed = [e.sink | e <- edges, e.transition == "", e.source `member` allTypes tree]
      -- what these lead to in the new graph, given what they led to in the old one
      expected ms before =
        setFromList
          ( [e.sink | e <- edges, e.source `elem` ms, e.sink `member` before, e.sink `elem` nodes, not (isException e)]
              <> [f | typeNamed tree (MimeType "text" "plain") `elem` map Right ms, f <- datas, f `notElem` typed]
          ) ::
          Set NID
      tagNodes = Map.fromListWith (<>) [(toNFC e.transition, [e.sink]) | e <- edges, e.source == tagsNID]
      having name shown = setFromList [n | (n, names) <- mapToList shown.tags, name `elem` map toNFC (toList names)] :: Set NID
      -- the member label is shown as .
      nameInNew name
        | name == "" && (tagsNID `member` allTypes tree || tagsNID `elem` [e.sink | e <- edges, e.source == tagsNID || e.transition `elem` ["favorites", "worse"]]) = "."
        | otherwise = name
      -- for each tag and list: its nodes, and what it had and has
      groups =
        [ ("the tag " <> show name, filter (`notMember` excludedLargeSystemNodeNIDs) ms, having name old, having (nameInNew name) new)
        | (name, ms) <- mapToList tagNodes
        ]
          <> [ (show key, [e.sink | e <- edges, e.source == m, e.transition == l], before, findWithDefault mempty key new.lists)
             | (key@(m, l), before) <- mapToList old.lists
             ]
      lost =
        [ e
        | (_, ms, had, kept) <- groups,
          e <- edges,
          e.source `elem` ms,
          e.sink `elem` nodes,
          e.sink `member` (had `difference` kept)
        ]
  pure . counterexample (show (old, new)) $
    conjoin [counterexample what (kept === expected ms had) | (what, ms, had, kept) <- groups]
      .&&. counterexample "names of tags" (filter (`notElem` map nameInNew (keys tagNodes)) (concatMap (map toNFC . toList) (toList new.tags)) === [])
      .&&. keys new.lists
      === keys old.lists
      .&&. counterexample "named by the import" (sort named === sort (ordNub lost))
      .&&. counterexample "no exception" (filter (not . isException) named === [])

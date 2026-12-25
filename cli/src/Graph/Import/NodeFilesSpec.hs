module Graph.Import.NodeFilesSpec where

import DAL.DirectoryFormat (legacyNodeDataFile, metadataFile)
import DAL.DumpGraph
import DAL.Log.Database
import DAL.Log.Operation (Header (..), Verdict (..), checkOperation)
import DAL.Log.Store
import DAL.SQLite.Database (Hlc (..), query)
import DAL.Serialization (initializeGraph, serializeNodeEx)
import Data.ByteString qualified as B
import Error.UserError
import Graph.Import.NodeFiles
import Graph.SystemNodes
import Models.Connect
import Models.Edge
import Models.NID
import Models.Node
import MyPrelude
import System.Directory (createDirectory, doesPathExist, listDirectory)
import Utils.Testing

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
    importNodeFiles "ge test" source target
    filesOf source `shouldReturn` before
    listDirectory dir >>= (`shouldMatchList` ["source.g", "target.g"])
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
  it "refuses without leaving anything" $ inDirectory \dir -> do
    let source = dir </> "source.g"
        refused code old new =
          importNodeFiles "ge test" old new `shouldThrow` \(e :: UserError) -> ("(" <> code <> ")") `isInfixOf` show e
    refused "no-graph-directory" source (dir </> "new.g")
    write source [Edge nilNID "a" (n 1)] []
    createDirectory (dir </> "full")
    writeFile (dir </> "full" </> "x") ""
    refused "target-exists" source (dir </> "full")
    refused "no-parent-directory" source (dir </> "missing" </> "new.g")
    write source [Edge importUrlsNID "nonsense" (n 1), Edge fileHashesNID "x" (n 1)] []
    refused "nodes-left-out-in-use" source (dir </> "new.g")
    -- data that could not be changed afterwards
    write (dir </> "data.g") [Edge nilNID "a" (n 1)] [(nilNID, "text"), (tagsNID, "text")]
    importNodeFiles "ge test" (dir </> "data.g") (dir </> "new.g") `shouldThrow` \(e :: UserError) ->
      all (`isInfixOf` show e) ["(system-node-data)", show nilNID, show tagsNID]
    writeFile (metadataFile source (n 5)) "not a node"
    refused "damaged-graph" source (dir </> "new.g")
    listDirectory dir >>= (`shouldMatchList` ["source.g", "data.g", "full"])
  it "leaves nothing when data can't be read, and takes an empty directory" $ inDirectory \dir -> do
    let (source, target) = (dir </> "source.g", dir </> "target.g")
    write source [Edge nilNID "a" (n 1)] []
    createDirectory target
    createDirectory (legacyNodeDataFile source (n 1))
    importNodeFiles "ge test" source target
      `shouldThrow` \(e :: UserError) -> "(data-not-imported)" `isInfixOf` show e
    listDirectory target `shouldReturn` []
    write (dir </> "other.g") [Edge nilNID "a" (n 1)] []
    importNodeFiles "ge test" (dir </> "other.g") target
    doesPathExist (target </> "blobs") `shouldReturn` True
  where
    n = smallNID
    inDirectory = withSystemTempDirectory "import-node-files"
    filesOf dir = do
      names <- sort <$> listDirectory dir
      for names \name -> (name,) <$> readFile (dir </> name)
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

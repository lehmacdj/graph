-- | The types of data on SQLite graphs, run through @ge@
module Executable.GraphEditor.SQLiteTypesSpec where

import DAL.Log.Blobs (blobPath, storeBlob)
import DAL.Log.Database
import DAL.Log.Labels
import DAL.Log.Operation
import DAL.Log.ReplaySpec (logGivesTables)
import DAL.Log.Store qualified as Store
import DAL.Log.Versions (contentsHere)
import DAL.SQLite.Database
import Data.Text qualified as T
import Executable.GraphEditor.GoldenSpec (againIfKilled)
import Executable.GraphEditor.SQLiteGraphSpec (changing, geWith, link, reading, servingHttp)
import Graph.SystemNodes (fileExtensionsNID, memberLabelNID, mimeTypesNID)
import Graph.SystemNodes.Shared (hierarchyLabels, kindOfNID, plainLabelsNID)
import Graph.Versions (ifHere)
import Models.Edge
import Models.FileData
import Models.NID
import MyPrelude hiding (from, link)
import System.Directory
import System.Posix.Files (setFileMode)
import Utils.Testing hiding (node, variant)

spec_typesOfData :: Spec
spec_typesOfData = do
  let ge dir line = geWith [] dir ["-e", line]
      vi dir script line = geWith [("EDITOR", "sh -c '" <> script <> "'"), ("VISUAL", "")] dir ["-e", line]
      inGraph action = withSystemTempDirectory "ge-types" \scratch -> do
        let dir = scratch </> "g"
        createLogGraph dir
        changing dir ensureSystemNodes
        result <- action scratch dir
        logGivesTables dir
        pure result
      done line dir = ge dir line >>= \(code, _, err) -> (code, err) `shouldBe` (0, "")
      -- the nodes with this content, each with its types
      typed :: FilePath -> ByteString -> IO [(NID, [Text])]
      typed dir content = do
        contents <- contentsIn dir
        edges <- reading dir (fmap toList . Store.allEdges . connection)
        let text n = maybe "?" decodeUtf8 (lookup n contents)
            into n = [e | e <- edges, e.sink == n]
        pure
          [ ( n,
              sort
                [ text k.transition <> "/" <> text t.transition
                | m <- into n,
                  m.transition == memberLabelNID,
                  t <- into m.source,
                  k <- into t.source,
                  k.source == mimeTypesNID
                ]
            )
          | (n, d) <- contents,
            d == content
          ]
      -- the edges with the texts of their labels
      textEdgesIn :: FilePath -> IO [Edge Text]
      textEdgesIn dir = do
        contents <- contentsIn dir
        edges <- reading dir (fmap toList . Store.allEdges . connection)
        let systemTexts = [(memberLabelNID, "."), (kindOfNID, "kind-of")]
            text n = fromMaybe (maybe "?" decodeUtf8 (lookup n contents)) (lookup n systemTexts)
        pure [text e.transition <$ e | e <- edges]
      -- the edges of the members of types
      typesByNode dir = sort . map show . filter ((== ".") . (.transition)) <$> textEdgesIn dir
      changed :: NID -> ByteString -> ByteString -> ByteString
      changed n old new = "type changed: " <> old <> encodeUtf8 " → " <> new <> " (" <> encodeUtf8 (tshow n) <> ")\n"
      -- the contents of every node, also the labels
      contentsIn :: FilePath -> IO [(NID, ByteString)]
      contentsIn dir = reading dir \tx -> do
        ids <- toList <$> Store.allNodes (connection tx)
        concat <$> for ids \n -> do
          found <- mapMaybe ifHere . toList <$> contentsHere tx n
          map (n,) <$> traverse (either pure (readFile . (.path))) found
  it "gives data its type when a node gets its first data" $ inGraph \_ dir -> do
    done "text a hello" dir
    done "text b **b** and [l](t)" dir
    done "at a desc https://example.com" dir
    map snd <$> typed dir "hello" `shouldReturn` [["text/plain"]]
    map snd <$> typed dir "**b** and [l](t)" `shouldReturn` [["text/markdown"]]
    map snd <$> typed dir "https://example.com" `shouldReturn` [["text/uri-list"]]
    -- the labels of the types have none
    map snd <$> typed dir "markdown" `shouldReturn` [[]]
    done "mk c" dir
    vi dir "echo new > $0" "at c vi" `shouldReturn` (0, "", "")
    map snd <$> typed dir "new\n" `shouldReturn` [["text/plain"]]
    -- one of each type
    contents <- contentsIn dir
    length (filter ((== "plain") . snd) contents) `shouldBe` 1
  it "gives none to what holds a label's name, or by sd or swd" $ inGraph \_ dir -> do
    changing dir \tx -> link tx nilNID "l" (smallNID 5)
    done "at @000000000005 text name a-name" dir
    map snd <$> typed dir "a-name" `shouldReturn` [[]]
    done "text a hello\nmk b; at b sd ~b/a" dir
    sort . map snd <$> typed dir "hello" `shouldReturn` [[], ["text/plain"]]
    done "mk c; at c swd ~c/a" dir
    map snd <$> typed dir "hello" `shouldReturn` [[], []]
    for_ (lookup "description" hierarchyLabels) \own -> do
      (code, _, err) <- vi dir "echo note > $0" ("at " <> show own <> " vi")
      (code, err) `shouldBe` (0, "")
    map snd <$> typed dir "note" `shouldReturn` [[]]
  it "makes one node for a type, with its names and what it is a kind of" $ inGraph \scratch dir -> do
    let files = scratch </> "files"
    createDirectoryIfMissing True files
    for_ ["a.JPEG", "b.jpg", "c"] \name -> writeFile (files </> name) jpeg
    writeFile (files </> "x.hs") ("main = 1\n" :: ByteString)
    done (":import " <> files) dir
    -- a type that is made later finds the ones that are there
    done "text a **b** and [l](t)" dir
    edges <- textEdgesIn dir
    let from n label = [e.sink | e <- edges, e.source == n, e.transition == label]
    [jpegType] <- pure (from mimeTypesNID "image" >>= (`from` "jpeg"))
    [plain] <- pure (from mimeTypesNID "text" >>= (`from` "plain"))
    [markdown] <- pure (from mimeTypesNID "text" >>= (`from` "markdown"))
    [haskell] <- pure (from mimeTypesNID "text" >>= (`from` "x-haskell"))
    for_ ["jpg", "jpeg"] \e -> (e, from fileExtensionsNID e) `shouldBe` (e, [jpegType])
    from fileExtensionsNID "hs" `shouldBe` [haskell]
    map (`from` "kind-of") [jpegType, plain, markdown, haskell] `shouldBe` [[], [], [plain], [plain]]
    -- the three pictures are one node, which is a member of its type only
    [(picture, _)] <- typed dir jpeg
    from jpegType "." `shouldBe` [picture]
    length (from plain ".") `shouldBe` 0
  it "looks for a type under every twin of its top-level type, and makes it under the first" $ inGraph \_ dir -> do
    let (first', second', plain) = (smallNID 7, smallNID 8, smallNID 9)
    changing dir \tx -> do
      for_ [second', first'] $ link tx mimeTypesNID "text"
      link tx second' "plain" plain
    done "text a hello\ntext b **b** and [l](t)" dir
    edges <- textEdgesIn dir
    [(e.source, e.sink == plain) | e <- edges, e.transition == "plain", e.source /= plainLabelsNID]
      `shouldBe` [(second', True)]
    [e.source | e <- edges, e.transition == "markdown", e.source `notElem` [plainLabelsNID, fileExtensionsNID]]
      `shouldBe` [first']
    map snd <$> typed dir "hello" `shouldReturn` [["text/plain"]]
  it "uses a variant that the user made for an extension" $ inGraph \scratch dir -> do
    let files = scratch </> "files"
        path root rest = show root <> rest
        variant = smallNID 7
    createDirectoryIfMissing True files
    writeFile (files </> "a.jpg") jpeg
    done (":import " <> files) dir
    [(picture, _)] <- typed dir jpeg
    done ("rm " <> path fileExtensionsNID "/jpeg") dir
    changing dir \tx -> do
      edges <- toList <$> Store.allEdges (connection tx)
      -- its type, under the node for image
      let types = [e.source | e <- edges, e.sink == picture, e.transition == memberLabelNID]
      for_ types \t -> do
        for_ [e.source | e <- edges, e.sink == t] \image ->
          when (image /= fileExtensionsNID) (link tx image "jpeg" variant)
        Store.insertEdge tx (Edge variant kindOfNID t)
      link tx fileExtensionsNID "jpeg" variant
    writeFile (files </> "b.jpeg") (jpeg <> "b")
    writeFile (files </> "c.jpg") (jpeg <> "c")
    done (":import " <> files) dir
    edges <- textEdgesIn dir
    let typesOf' content = do
          found <- typed dir content
          pure [e.source == variant | (n, _) <- found, e <- edges, e.sink == n, e.transition == "."]
    typesOf' (jpeg <> "b") `shouldReturn` [True]
    typesOf' (jpeg <> "c") `shouldReturn` [False]
    -- the variant isn't the type of the content, so this is another file
    writeFile (files </> "d") (jpeg <> "b")
    done (":import " <> files) dir
    length <$> typed dir (jpeg <> "b") `shouldReturn` 2
  it "says so if an extension has several types that fit" $ inGraph \scratch dir -> do
    let files = scratch </> "files"
    createDirectoryIfMissing True files
    writeFile (files </> "a.ts") ("" :: ByteString)
    (code, _, err) <- ge dir (":import " <> files)
    code `shouldBe` 0
    decodeUtf8 err
      `shouldSatisfy` (("the type of a.ts can be text/x-typescript or video/mp2t" :: Text) `isInfixOf`)
  it "gives the same types while the graph is dualized" $ inGraph \_ dir -> do
    done "d\ntext a hello" dir
    map snd <$> typed dir "hello" `shouldReturn` [["text/plain"]]
  it "leaves a type that the node has already" $ inGraph \_ dir -> do
    done ("mk a; tag " <> show mimeTypesNID <> "/text/x-mine a") dir
    vi dir "echo new > $0" "at a vi" >>= \(code, _, _) -> code `shouldBe` 0
    map snd <$> typed dir "new\n" `shouldReturn` [["text/x-mine"]]
  it "gives imports their types, and finds a node with the content and the type" $
    inGraph \scratch dir -> do
      let files = scratch </> "files"
      createDirectoryIfMissing True (files </> "below")
      for_ [("a.md", "hello"), ("b", "hello"), ("below/c", "hello"), ("d", "TODO"), ("p", png)] \(name, content) ->
        writeFile (files </> name) (content :: ByteString)
      -- the label's text is the content of a file
      done "mk TODO" dir
      done (":import " <> files) dir
      -- the two of one type are one node
      sort . map snd <$> typed dir "hello" `shouldReturn` [["text/markdown"], ["text/plain"]]
      map snd <$> typed dir png `shouldReturn` [["image/png"]]
      sort . map snd <$> typed dir "TODO" `shouldReturn` [[], ["text/plain"]]
      done (":import " <> files) dir
      length <$> typed dir "hello" `shouldReturn` 2
      -- a type set beside it is enough, one put in its place isn't
      (_, _, _) <- ge dir ("tag " <> show mimeTypesNID <> "/text/markdown files/b")
      writeFile (files </> "e.md") ("hello" :: ByteString)
      done (":import " <> files) dir
      length <$> typed dir "hello" `shouldReturn` 2
      servingHttp "hello" \port -> do
        let url = "http://127.0.0.1:" <> show port <> "/data"
        done ("mk x/" <> url) dir
        length <$> typed dir "hello" `shouldReturn` 2
  it "takes no label and no holder of a label's name for a file, also with a type" $
    inGraph \scratch dir -> do
      let memo = scratch </> "memo"
          nodeWith content =
            typed dir content >>= \case
              [(n, _)] -> pure n
              found -> fail ("not one node: " <> show found)
          giveType n = done ("tag " <> show mimeTypesNID <> "/text/plain " <> show n) dir
          imported content = do
            writeFile memo (content :: ByteString)
            done (":import " <> memo) dir
            length <$> typed dir content `shouldReturn` 2
      done "text first TODO" dir
      semantic <- nodeWith "TODO"
      done ("mk *" <> show semantic <> "/x") dir
      done "mk tagged" dir
      giveType =<< nodeWith "tagged"
      done "mk s; at s text name a-name" dir
      giveType =<< nodeWith "a-name"
      -- a URL that is downloaded takes it no more than a file
      servingHttp "TODO" \port -> do
        done ("mk y/http://127.0.0.1:" <> show port <> "/data") dir
        length <$> typed dir "TODO" `shouldReturn` 2
      imported "tagged"
      imported "a-name"
      -- another, since the download left a node that a file can share
      done "text l used" dir
      used <- nodeWith "used"
      done ("mk *" <> show used <> "/x") dir
      imported "used"
  it "uses the first of several nodes with the content and the type, and gives it no type" $
    inGraph \scratch dir -> do
      let files = scratch </> "files"
          sinksOf label = do
            edges <- textEdgesIn dir
            pure [e.sink | e <- edges, e.transition == label, e.source /= plainLabelsNID]
      createDirectoryIfMissing True files
      for_ [("a", "hello"), ("x", "other"), ("y", "other")] \(name, content) ->
        writeFile (files </> name) (content :: ByteString)
      for_ [9, 8] \k -> do
        changing dir \tx -> Store.setData tx (smallNID k) (inlineContent "hello")
        done ("tag " <> show mimeTypesNID <> "/text/plain " <> show (smallNID k)) dir
      done (":import " <> files) dir
      sinksOf "a" `shouldReturn` [smallNID 8]
      -- one that the import has made counts too
      map snd <$> typed dir "other" `shouldReturn` [["text/plain"]]
      -- types that the user removes don't come back
      done ("rm " <> show mimeTypesNID <> "/text/plain/.") dir
      done (":import " <> files) dir
      sinksOf "a" `shouldReturn` [smallNID 8]
      map snd <$> typed dir "hello" `shouldReturn` [[], []]
      map snd <$> typed dir "other" `shouldReturn` [[]]
  it "makes no node of one whose data is in conflict" $ inGraph \scratch dir -> do
    let files = scratch </> "files"
    createDirectoryIfMissing True files
    writeFile (files </> "a") ("hello" :: ByteString)
    done "text a hello" dir
    [(n, _)] <- typed dir "hello"
    changing dir \tx -> Store.setBytesOrFileReplacing tx n [] (Left "other")
    done (":import " <> files) dir
    found <- typed dir "hello"
    [t | (m, t) <- found, m /= n] `shouldBe` [["text/plain"]]
  it "corrects a type that fitted the old data and contradicts the new, in one change" $ inGraph \scratch dir -> do
    let files = scratch </> "files"
        changes = reading dir \tx -> query (connection tx) "SELECT count(*) FROM change" []
    createDirectoryIfMissing True files
    writeFile (files </> "p.png") png
    writeFile (files </> "song") mp3
    done (":import " <> files) dir
    [(p, _)] <- typed dir png
    done "rm files/song" dir
    [[SQLInteger before]] <- changes
    -- the name says png, but only the content counts
    vi dir ("cp " <> files <> "/song $0") "at files/p.png vi"
      `shouldReturn` (0, changed p "image/png" "audio/mpeg", "")
    changes `shouldReturn` [[SQLInteger (before + 1)]]
    lookup p <$> typed dir mp3 `shouldReturn` Just ["audio/mpeg"]
    -- a list of URLs that became a note is the one text that is corrected
    done "text c https://a.com" dir
    [(c, _)] <- typed dir "https://a.com"
    vi dir "echo https://b.com > $0" "at c vi" `shouldReturn` (0, "", "")
    vi dir "echo words > $0" "at c vi" `shouldReturn` (0, changed c "text/uri-list" "text/plain", "")
    lookup c <$> typed dir "words\n" `shouldReturn` Just ["text/plain"]
  it "uses the types of the node that sd or swd copies from, if they fit" $ inGraph \scratch dir -> do
    createDirectoryIfMissing True (scratch </> "files")
    writeFile (scratch </> "files" </> "p") png
    done (":import " <> (scratch </> "files")) dir
    done "text a hello\ntext b https://example.com" dir
    [(a, _)] <- typed dir "hello"
    done ("tag " <> show mimeTypesNID <> "/text/markdown a; rm " <> show mimeTypesNID <> "/text/plain/./" <> show a) dir
    [(b, _)] <- typed dir "https://example.com"
    [(p, _)] <- typed dir png
    ge dir "at b sd ~b/a" `shouldReturn` (0, changed b "text/uri-list" "text/markdown", "")
    sort . map snd <$> typed dir "hello" `shouldReturn` [["text/markdown"], ["text/markdown"]]
    -- both nodes, each with what the other had
    (code, out, err) <- ge dir "at b swd ~b/files/p"
    (code, err) `shouldBe` (0, "")
    sort (lines (decodeUtf8 out))
      `shouldBe` sort (lines (decodeUtf8 (changed b "text/markdown" "image/png" <> changed p "image/png" "text/markdown")))
    typed dir png `shouldReturn` [(b, ["image/png"])]
    -- a source without a type that fits says nothing, so the content does
    done ("text n note\nmk m; at m sd ~m/n") dir
    ge dir "at b sd ~b/m" `shouldReturn` (0, changed b "image/png" "text/plain", "")
  it "says what it would correct in a dry run, and corrects while the graph is dualized" $ inGraph \_ dir -> do
    done "text a hello\ntext b https://example.com" dir
    [(b, _)] <- typed dir "https://example.com"
    [(a, _)] <- typed dir "hello"
    (_, dry, _) <- geWith [] dir ["--dry-run", "-e", "at b sd ~b/a"]
    decodeUtf8 dry `shouldSatisfy` (decodeUtf8 (changed b "text/uri-list" "text/plain") `isInfixOf`)
    typed dir "https://example.com" `shouldReturn` [(b, ["text/uri-list"])]
    ge dir ("d; at " <> show b <> " sd " <> show a) `shouldReturn` (0, changed b "text/uri-list" "text/plain", "")
    lookup b <$> typed dir "hello" `shouldReturn` Just ["text/plain"]
  it "corrects nothing that the content leaves in doubt, or that the user set" $ inGraph \_ dir -> do
    let setType name n = void (ge dir ("tag " <> show mimeTypesNID <> "/" <> name <> " " <> show n))
        node = smallNID
        -- each: its type, its data and what it becomes
        cases =
          [ ("application/json", "{}", "no longer JSON"),
            ("text/markdown", "# a", "https://example.com"),
            ("image/png", "words", mp3),
            ("image/png", png, unknown),
            ("image/png", png, ""),
            ("application/vnd.oasis.opendocument.text", zipFile, zipFile <> "b"),
            ("image/png", png, png)
          ]
    for_ (zip [10 ..] cases) \(k, (name, old, new)) -> do
      changing dir \tx -> Store.setData tx (node k) (inlineContent old) >> Store.setData tx (node (k + 100)) (inlineContent new)
      setType name (node k)
      ge dir ("at " <> show (node k) <> " sd " <> show (node (k + 100))) `shouldReturn` (0, "", "")
      (name,) . lookup (node k) <$> typed dir new `shouldReturn` (name, Just [pack name])
    -- what file(1) doesn't know fitted every type
    changing dir \tx -> Store.setData tx (node 50) (inlineContent unknown) >> Store.setData tx (node 51) (inlineContent mp3)
    setType "image/png" (node 50)
    ge dir ("at " <> show (node 50) <> " sd " <> show (node 51))
      `shouldReturn` (0, changed (node 50) "image/png" "audio/mpeg", "")
    -- of two types, only the one that fitted is replaced
    changing dir \tx -> Store.setData tx (node 53) (inlineContent png)
    for_ ["image/png", "text/markdown"] \name -> setType name (node 53)
    ge dir ("at " <> show (node 53) <> " sd " <> show (node 51))
      `shouldReturn` (0, changed (node 53) "image/png" "audio/mpeg", "")
    lookup (node 53) <$> typed dir mp3 `shouldReturn` Just ["audio/mpeg", "text/markdown"]
    -- a type of extensions alone, and the text of a label
    changing dir \tx -> Store.setData tx (node 52) (inlineContent png)
    done ("tag " <> show fileExtensionsNID <> "/mine " <> show (node 52)) dir
    ge dir ("at " <> show (node 52) <> " sd " <> show (node 51)) `shouldReturn` (0, "", "")
    done "mk \"https://label.example\"" dir
    [(label, _)] <- typed dir "https://label.example"
    setType "text/uri-list" label
    vi dir "echo words > $0" ("at " <> show label <> " vi") `shouldReturn` (0, "", "")
    map snd <$> typed dir "words" `shouldReturn` [["text/uri-list"]]
  it "warns if the old data was not here, in conflict or none, with commands that correct the types" $ inGraph \_ dir -> do
    let n = smallNID 10
        absent = Content (contentHash "elsewhere") 2000 Nothing
        olds = [("not here", [absent]), ("in conflict", [inlineContent png, Deleted]), ("none", [])]
        warningOf line = do
          (code, out, err) <- ge dir line
          (code, "type changed" `isInfixOf` (decodeUtf8 out :: Text)) `shouldBe` (0, False)
          pure (lines (decodeUtf8 err))
    changing dir \tx -> Store.setData tx (smallNID 11) (inlineContent "hello")
    for_ olds \(name :: Text, contents) -> do
      changing dir \tx -> do
        Store.setData tx n Deleted
        -- each beside the others
        for_ (take 1 contents) (Store.setData tx n)
      for_ (drop 1 contents) \content -> changing dir \tx -> Store.setDataReplacing tx n [] content
      done ("tag " <> show mimeTypesNID <> "/image/png " <> show n) dir
      warning <- warningOf ("at " <> show n <> " sd " <> show (smallNID 11))
      (name, take 1 warning)
        `shouldBe` (name, ["the data of " <> tshow n <> " is now text/plain, but its type is image/png (type-changed)"])
      let commands = [drop 2 (snd (T.breakOn ": " l)) | l <- drop 1 warning]
      length commands `shouldBe` 2
      for_ commands \c -> done (unpack c) dir
      lookup n <$> typed dir "hello" `shouldReturn` Just ["text/plain"]
      done ("rm " <> show mimeTypesNID <> "/text/plain/./" <> show n) dir
    -- nothing is known of data that is not here
    changing dir \tx -> Store.setData tx (smallNID 12) (inlineContent "https://a.com") >> Store.setData tx (smallNID 13) absent
    done ("tag " <> show mimeTypesNID <> "/text/uri-list " <> show (smallNID 12)) dir
    ge dir ("at " <> show (smallNID 12) <> " sd " <> show (smallNID 13)) `shouldReturn` (0, "", "")
  it "knows what a URL has" $ inGraph \_ dir -> do
    done "text a https://b.com" dir
    [(a, _)] <- typed dir "https://b.com"
    servingHttp "words" \port -> do
      let line = "at a {sd http://127.0.0.1:" <> show port <> "/data}"
      (_, dry, _) <- geWith [] dir ["--dry-run", "-e", line]
      decodeUtf8 dry `shouldSatisfy` (decodeUtf8 (changed a "text/uri-list" "text/plain") `isInfixOf`)
      ge dir line `shouldReturn` (0, changed a "text/uri-list" "text/plain", "")
  it "knows what the node of a URL that the line has imported holds by then" $
    servingHttp "words" \port -> do
      let pdf = "%PDF-1.4\n1 0 obj\n" :: ByteString
          url = "http://127.0.0.1:" <> show port <> "/data"
          document = show nilNID <> "/files/doc.pdf"
          changing' = "at " <> url <> " {sd " <> document <> "} ; "
          child = "at " <> url <> " {mk child ; at child {sd " <> document <> "}} ; "
          withDocument line test = inGraph \scratch dir -> do
            let files = scratch </> "files"
            createDirectoryIfMissing True files
            writeFile (files </> "doc.pdf") pdf
            done (":import " <> files) dir
            done "text x some words" dir
            [(x, ["text/plain"])] <- typed dir "some words"
            (code, _, err) <- ge dir line
            (line, code) `shouldBe` (line, 0)
            test dir x (decodeUtf8 err :: Text)
      for_
        [ changing' <> "at x {sd " <> url <> "}",
          changing' <> "at x {swd " <> url <> "}",
          "mk q/" <> url <> " ; " <> changing' <> "at x {sd " <> url <> "}",
          child <> "at x {sd " <> url <> " /child}"
        ]
        \line -> withDocument line \dir x err -> do
          found <- lookup x <$> typed dir pdf
          (line, found, err) `shouldBe` (line, Just ["application/pdf"], "")
      -- and what a command puts under a type
      withDocument (changing' <> "tag " <> show mimeTypesNID <> "/image/png " <> url) \_ _ err ->
        err `shouldSatisfy` ("is application/pdf, which its new type image/png" `T.isInfixOf`)
  it "warns of files that are damaged or can't be read" $ inGraph \_ dir -> do
    let old = png <> replicate 2000 97
        fileOf content = blobPath dir (contentHash content)
        setLarge content k = do
          _ <- withLogGraph "ge test" (pure ()) dir \g -> storeBlob g.directory (fromStrict content)
          changing dir \tx -> Store.setData tx (smallNID k) (Content (contentHash content) (fromIntegral (length content)) Nothing)
          void (ge dir ("tag " <> show mimeTypesNID <> "/image/png " <> show (smallNID k)))
        says code text = decodeUtf8 text `shouldSatisfy` ((code :: Text) `isInfixOf`)
    done "text a hello" dir
    changing dir \tx -> Store.setData tx (smallNID 12) (inlineContent "hello")
    setLarge old 10
    setLarge (old <> "b") 11
    writeFile (fileOf (old <> "b")) "damaged"
    setFileMode (fileOf old) 0
    (code, out, err) <- ge dir "check-types"
    code `shouldBe` 0
    says "0 files couldn't be checked: their data isn't on this device" out
    for_ ["(blob-not-readable)", "(blob-damaged "] (`says` err)
    -- new data that can't be read is refused, and changes nothing
    (refused, _, why) <- ge dir ("at a {sd " <> show (smallNID 10) <> "}")
    refused `shouldBe` 1
    says "(blob-not-readable)" why
    ge dir "at a cat" `shouldReturn` (0, "hello", "")
    -- old data that can't be read can be replaced
    for_ [10, 11] \k -> do
      (replaced, _, warning) <- ge dir ("at " <> show (smallNID k) <> " {sd " <> show (smallNID 12) <> "}")
      replaced `shouldBe` 0
      says "(type-changed)" warning
      ge dir ("at " <> show (smallNID k) <> " cat") `shouldReturn` (0, "hello", "")
  it "lists the files whose types don't fit, with commands that correct them" $ againIfKilled $ inGraph \scratch dir -> do
    let node = smallNID
        setData k content = changing dir \tx -> Store.setData tx (node k) content
        setType name k = void (ge dir ("tag " <> show mimeTypesNID <> "/" <> name <> " " <> show (node k)))
        check = do
          (code, out, err) <- ge dir "check-types"
          (code, err) `shouldBe` (0, "")
          pure (lines (decodeUtf8 out))
    done "text a hello" dir
    check
      `shouldReturn` [ "0 files have types that their data contradicts",
                       "0 files couldn't be checked: their data isn't on this device",
                       "0 files couldn't be checked: their data is in conflict"
                     ]
    -- a type that a second node for image has too, and one that is in no table
    setData 10 (inlineContent "words")
    setType "image/x-mine" 10
    changing dir \tx -> link tx mimeTypesNID "audio" (node 30) >> link tx mimeTypesNID "audio" (node 31)
    setData 11 (inlineContent mp3)
    setType "text/markdown" 11
    -- one of its types fits
    setData 12 (inlineContent "# a note")
    setType "text/markdown" 12
    setType "image/png" 12
    -- not here, in conflict, without data, and without a type
    setData 13 (Content (contentHash "elsewhere") 2000 Nothing)
    setData 14 (inlineContent "one")
    changing dir \tx -> Store.setDataReplacing tx (node 14) [] (inlineContent "two")
    for_ [13, 14, 15] (setType "image/png")
    setData 16 (inlineContent png)
    -- of a type that is in no table
    setData 17 (inlineContent sound)
    setType "image/png" 17
    before <- typesByNode dir
    listed <- check
    [take 1 (words l) | l <- listed, "@" `isPrefixOf` l] `shouldBe` map (singleton . tshow . node) [10, 11, 12, 17]
    listed `shouldSatisfy` elem (tshow (node 10) <> " has the type image/x-mine, but its data is text/plain")
    listed `shouldSatisfy` elem (tshow (node 11) <> " has the type text/markdown, but its data is audio/mpeg")
    filter ("tag " `isInfixOf`) listed `shouldSatisfy` ((== 3) . length)
    drop (length listed - 3) listed
      `shouldBe` [ "4 files have types that their data contradicts",
                   "1 file couldn't be checked: its data isn't on this device",
                   "1 file couldn't be checked: its data is in conflict"
                 ]
    -- it writes nothing, and what it prints does what it says
    typesByNode dir `shouldReturn` before
    for_ [T.strip l | l <- listed, "  " `isPrefixOf` l] \command -> done (unpack command) dir
    fixed <- check
    take 1 fixed `shouldBe` ["0 files have types that their data contradicts"]
    lookup (node 11) <$> typed dir mp3 `shouldReturn` Just ["audio/mpeg"]
    lookup (node 17) <$> typed dir sound `shouldReturn` Just ["audio/basic"]
    -- the type of the table has all its names
    edges <- textEdgesIn dir
    [e.transition | e <- edges, e.source == fileExtensionsNID] `shouldSatisfy` elem "mp3"
    lookup (node 12) <$> typed dir "# a note" `shouldReturn` Just ["text/markdown"]
    -- not on node files
    (code, out, err) <- geWith [] (scratch </> "files") ["--new", "-e", "check-types"]
    (code, out) `shouldBe` (1, "")
    decodeUtf8 err `shouldSatisfy` (("(check-types-on-node-files)" :: Text) `isInfixOf`)
  it "says which types of discarded data mg --keep leaves" $ inGraph \_ dir -> do
    done "text a hello\ntext b https://example.com\ntext c more" dir
    (code, _, err) <- ge dir "mg --keep a b c"
    code `shouldBe` 0
    decodeUtf8 err `shouldSatisfy` \e ->
      ("the types of that data stay on " :: Text) `isInfixOf` e && ": text/uri-list\n" `isSuffixOf` e
  it "names the copy for vi by the extension, or the type" $ inGraph \_ dir -> do
    done "mk a; text b hello\ntext c **b** and [l](t)\nmk d/e" dir
    let nameFor at' = do
          (_, out, _) <- vi dir "echo \"${0##*/}\"" ("at " <> at' <> " vi")
          pure (drop 1 (T.dropWhile (/= '.') (T.strip (decodeUtf8 out))))
    nameFor "a" `shouldReturn` "data"
    nameFor "b" `shouldReturn` "txt"
    nameFor "c" `shouldReturn` "md"
    -- a type without a MIME type
    done "tag @zsBuPkn5mh8F/mine d; tag @zsBuPkn5mh8F/\"a/b\" d/e" dir
    done "at d desc x" dir
    nameFor "d" `shouldReturn` "mine"
    nameFor "d/e" `shouldReturn` "data"
  it "takes a file for untyped whose type another device deleted" $ inGraph \_ dir -> do
    done "text a hello\nmk b" dir
    edges <- textEdgesIn dir
    let from n label = [e.sink | e <- edges, e.source == n, e.transition == label]
    [plain] <- pure (from mimeTypesNID "text" >>= (`from` "plain"))
    let members = [Edge plain memberLabelNID n | label <- ["a", "b"], n <- from nilNID label]
    done ("rmnf " <> show plain) dir
    changing dir \tx -> traverse_ (Store.insertEdge tx) members
    -- the content says which type it is, and it gets one as if it had none
    (_, out, _) <- vi dir "echo \"${0##*/}\"" "at a vi"
    decodeUtf8 out `shouldSatisfy` ((".txt\n" :: Text) `isSuffixOf`)
    vi dir "echo new > $0" "at b vi" `shouldReturn` (0, "", "")
    map snd <$> typed dir "new\n" `shouldReturn` [["text/plain"]]
    map snd <$> typed dir "hello" `shouldReturn` [[]]
    after <- reading dir (Store.allEdges . connection)
    [e | e <- members, e `notElem` after] `shouldBe` []
  it "stores no type that it finds only to show the data" $ inGraph \_ dir -> do
    let changes = reading dir \tx -> query (connection tx) "SELECT count(*) FROM change" []
    changing dir \tx -> do
      link tx nilNID "a" (smallNID 5)
      Store.setData tx (smallNID 5) (inlineContent "hello")
    before <- changes
    for_ ["at a vi", "at a cat", "at a si", "ls", "check-types"] \line -> do
      _ <- vi dir "true" line
      (line,) <$> changes `shouldReturn` (line, before)
  it "makes a type of the table for a path that names it" $ inGraph \_ dir -> do
    done "text a hello\nmk b" dir
    done ("tag " <> show mimeTypesNID <> "/text/markdown a") dir
    done ("tag " <> show fileExtensionsNID <> "/docx b") dir
    edges <- textEdgesIn dir
    let from n label = [e.sink | e <- edges, e.source == n, e.transition == label]
    [markdown] <- pure (from mimeTypesNID "text" >>= (`from` "markdown"))
    [plain] <- pure (from mimeTypesNID "text" >>= (`from` "plain"))
    [word] <- pure (from fileExtensionsNID "docx")
    [zipped] <- pure (from mimeTypesNID "application" >>= (`from` "zip"))
    from fileExtensionsNID "md" `shouldBe` [markdown]
    from markdown "kind-of" `shouldBe` [plain]
    from word "kind-of" `shouldBe` [zipped]
    (from mimeTypesNID "application" >>= (`from` "vnd.openxmlformats-officedocument.wordprocessingml.document"))
      `shouldBe` [word]
    -- a command that only reads makes none
    (code, _, _) <- ge dir ("ls " <> show mimeTypesNID <> "/image/png")
    code `shouldBe` 0
    after <- textEdgesIn dir
    length after `shouldBe` length edges
  it "makes no type if the command changes nothing" $ againIfKilled $ inGraph \scratch dir -> do
    done "text a hello" dir
    let jar = show fileExtensionsNID <> "/jar"
        zipped = show mimeTypesNID <> "/application/zip"
        nothingDone files edgesIn' = do
          before <- edgesIn'
          for_ ["cp", "mv"] \command -> for_ [jar, zipped] \to' -> do
            (code, out, err) <- ge files (command <> " nothing " <> to')
            (command, out, code) `shouldBe` (command, "", if files == dir then 0 else 1)
            when (files == dir) $
              decodeUtf8 err
                `shouldBe` ("the first argument of " <> pack command <> " (\"nothing\") matched nothing; nothing was changed.\n" :: Text)
          -- those that fail
          for_ (["tag " <> to' <> " nothing" | to' <- [jar, zipped]] <> [c <> " nothing " <> jar <> "/./x" | c <- ["rn", "cl"]] <> ["cp @ " <> jar]) \line -> do
            (code, _, _) <- ge files line
            (line, code) `shouldBe` (line, 1)
          edgesIn' `shouldReturn` before
    nothingDone dir (sort . map show <$> textEdgesIn dir)
    -- one that has something to do makes it
    done ("cp a " <> jar) dir `shouldReturn` ()
    edges <- textEdgesIn dir
    map (.transition) edges `shouldSatisfy` elem "java-archive"
    let nodeFiles = scratch </> "files"
    _ <- geWith [] nodeFiles ["--new", "-e", "text a hello"]
    nothingDone nodeFiles (sort <$> listDirectory nodeFiles)
  it "moves a file to the type of another extension, and warns if it doesn't fit" $ inGraph \scratch dir -> do
    let files = scratch </> "files"
        extension e = show fileExtensionsNID <> "/" <> e
    createDirectoryIfMissing True files
    writeFile (files </> "a.zip") zipFile
    writeFile (files </> "p.png") png
    done (":import " <> files) dir
    done ("mv " <> extension "zip/." <> " " <> extension "docx") dir
    map snd
      <$> typed dir zipFile
        `shouldReturn` [["application/vnd.openxmlformats-officedocument.wordprocessingml.document"]]
    (code, _, err) <- ge dir ("mv " <> extension "png/." <> " " <> extension "docx")
    code `shouldBe` 0
    decodeUtf8 err `shouldSatisfy` \e ->
      all (`isInfixOf` e) ["is image/png, which its new type application/vnd.openxml" :: Text, "(type-contradicts-data)"]
  it "tells the types of one extension apart by the content, or refuses" $ inGraph \scratch dir -> do
    let files = scratch </> "files"
        ts = show fileExtensionsNID <> "/ts"
        refused line = do
          (code, _, err) <- ge dir line
          (line, code) `shouldBe` (line, 1)
          decodeUtf8 err `shouldSatisfy` \e ->
            all (`isInfixOf` e) ["(several-types)" :: Text, "text/x-typescript", "video/mp2t"]
    createDirectoryIfMissing True files
    writeFile (files </> "p.png") png
    done (":import " <> files) dir
    done "text a hello\nmk e" dir
    refused ("tag " <> ts <> " files/p.png")
    refused ("mk " <> ts)
    done ("tag " <> ts <> " a") dir
    map snd <$> typed dir "hello" `shouldReturn` [["text/plain", "text/x-typescript"]]
    servingHttp "let a = 1" \port -> do
      done ("tag " <> ts <> " http://127.0.0.1:" <> show port <> "/data") dir
      map snd <$> typed dir "let a = 1" `shouldReturn` [["text/plain", "text/x-typescript"]]
    -- in a group too, where each name is that of a type
    [(a, _)] <- typed dir "hello"
    done ("mk " <> show fileExtensionsNID <> "/(yaml & toml)/./" <> show a) dir
    map (length . snd) <$> typed dir "hello" `shouldReturn` [4]
    -- a new name for a type is no type for a file
    done ("rn " <> show fileExtensionsNID <> "/txt " <> ts) dir
    edges <- textEdgesIn dir
    length [() | e <- edges, e.source == fileExtensionsNID, e.transition == "ts"] `shouldBe` 2
  it "drops the newline that an editor adds to text/noeol" $ inGraph \_ dir -> do
    done "text a hello\ntext b hi" dir
    done ("tag " <> show mimeTypesNID <> "/text/noeol a") dir
    vi dir "echo new > $0" "at a vi" `shouldReturn` (0, "", "")
    length <$> typed dir "new" `shouldReturn` 1
    vi dir "echo old > $0" "at b vi" `shouldReturn` (0, "", "")
    length <$> typed dir "old\n" `shouldReturn` 1
    -- the last byte of what isn't text can belong to it
    _ <- vi dir "printf \"\\000\\n\" > $0" "at a vi"
    length <$> typed dir "\0\n" `shouldReturn` 1
  it "keeps a newline that text/noeol ended in before, and an empty last line" $ inGraph \_ dir -> do
    done "text a hello" dir
    done ("tag " <> show mimeTypesNID <> "/text/noeol a") dir
    for_ [("one\\n\\n", "one\n"), ("two\\n", "two\n"), ("three", "three")] \(saved, expected) -> do
      vi dir ("printf \"" <> saved <> "\" > $0") "at a vi" `shouldReturn` (0, "", "")
      (saved,) . length <$> typed dir expected `shouldReturn` (saved, 1)
  it "does so for the name of a label too, unless the new content isn't text" $ inGraph \_ dir -> do
    done "mk s/name/n" dir
    -- (file(1) takes the last two for JSON and for data)
    for_ ["Author", "{}", "x"] \name -> do
      vi dir ("echo \"" <> name <> "\" > $0") "at s/name vi" `shouldReturn` (0, "", "")
      (name,) . length <$> typed dir (encodeUtf8 (pack name)) `shouldReturn` (name, 1)
    _ <- vi dir "printf \"\\377\\000\\n\" > $0" "at s/name vi"
    length <$> typed dir "\255\0\n" `shouldReturn` 1
  it "drops no half of a character of UTF-16, which file(1) calls text" $ inGraph \_ dir -> do
    done "text a hello\nmk s/name/n" dir
    done ("tag " <> show mimeTypesNID <> "/text/noeol a") dir
    for_ [("a", 1), ("s/name", 2)] \(at', count) -> do
      _ <- vi dir "printf \"\\376\\377\\000a\\000\\n\" > $0" ("at " <> at' <> " vi")
      (at',) . length <$> typed dir "\xfe\xff\0a\0\n" `shouldReturn` (at', count)
  it "refuses to show what is no image" $ inGraph \_ dir -> do
    done "text a hello" dir
    (code, _, err) <- ge dir "at a si"
    code `shouldBe` 1
    decodeUtf8 err `shouldSatisfy` (("is text/plain, which si can't show as an image (not-an-image)" :: Text) `isInfixOf`)
  it "copies the types to the nodes that split makes" $ inGraph \_ dir -> do
    done "text a hello" dir
    (code, _, _) <- ge dir "at a split"
    code `shouldBe` 0
    map snd <$> typed dir "hello" `shouldReturn` [["text/plain"], ["text/plain"]]
  where
    jpeg = "\xff\xd8\xff\xe0\0\x10JFIF\0\1\1\0\0\1\0\1\0\0" :: ByteString
    mp3 = "\xff\xfb\x90\x64\0\0" :: ByteString
    sound = ".snd\0\0\0\x18\0\0\0\0\0\0\0\1\0\0\x1f\x40\0\0\0\1" :: ByteString
    unknown = "\1\2\3\4\0\xff" :: ByteString
    zipFile = "PK\3\4\x14\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\1\0\0\0a" :: ByteString
    png = "\x89PNG\r\n\x1a\n\0\0\0\rIHDR\0\0\0\1\0\0\0\1\8\6\0\0\0\x1f\x15\xc4\x89"

-- | The types of data on SQLite graphs, run through @ge@
module Executable.GraphEditor.SQLiteTypesSpec where

import DAL.Log.Database
import DAL.Log.Labels
import DAL.Log.ReplaySpec (logGivesTables)
import DAL.Log.Store qualified as Store
import DAL.Log.Versions (contentsHere)
import Data.Text qualified as T
import Executable.GraphEditor.SQLiteGraphSpec (geWith, link, servingHttp)
import Graph.SystemNodes (fileExtensionsNID, memberLabelNID, mimeTypesNID)
import Graph.SystemNodes.Shared (hierarchyLabels, kindOfNID)
import Models.Edge
import Models.NID
import MyPrelude hiding (link)
import System.Directory
import Utils.Testing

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
      changing dir action = withLogGraph "ge test" (pure ()) dir \g -> withTransaction g Writing id action
      done line dir = ge dir line >>= \(code, _, err) -> (code, err) `shouldBe` (0, "")
      -- the nodes with this content, each with its types
      typed :: FilePath -> ByteString -> IO [(NID, [Text])]
      typed dir content = do
        contents <- contentsIn dir
        edges <- withLogGraph "ge test" (pure ()) dir \g ->
          withTransaction g Reading id (fmap toList . Store.allEdges . connection)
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
        edges <- withLogGraph "ge test" (pure ()) dir \g ->
          withTransaction g Reading id (fmap toList . Store.allEdges . connection)
        let systemTexts = [(memberLabelNID, "."), (kindOfNID, "kind-of")]
            text n = fromMaybe (maybe "?" decodeUtf8 (lookup n contents)) (lookup n systemTexts)
        pure [text e.transition <$ e | e <- edges]
      -- the contents of every node, also the labels
      contentsIn :: FilePath -> IO [(NID, ByteString)]
      contentsIn dir = withLogGraph "ge test" (pure ()) dir \g -> withTransaction g Reading id \tx -> do
        ids <- toList <$> Store.allNodes (connection tx)
        concat <$> for ids \n -> map (n,) . catMaybes . toList <$> contentsHere tx n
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
  it "gives none to what holds a label's name, or by sd" $ inGraph \_ dir -> do
    changing dir \tx -> link tx nilNID "l" (smallNID 5)
    done "at @000000000005 text name a-name" dir
    map snd <$> typed dir "a-name" `shouldReturn` [[]]
    done "text a hello\nmk b; at b sd ~b/a" dir
    sort . map snd <$> typed dir "hello" `shouldReturn` [[], ["text/plain"]]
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
        [jpegType] = from mimeTypesNID "image" >>= (`from` "jpeg")
        [plain] = from mimeTypesNID "text" >>= (`from` "plain")
        [markdown] = from mimeTypesNID "text" >>= (`from` "markdown")
        [haskell] = from mimeTypesNID "text" >>= (`from` "x-haskell")
    for_ ["jpg", "jpeg"] \e -> (e, from fileExtensionsNID e) `shouldBe` (e, [jpegType])
    from fileExtensionsNID "hs" `shouldBe` [haskell]
    map (`from` "kind-of") [jpegType, plain, markdown, haskell] `shouldBe` [[], [], [plain], [plain]]
    -- the three pictures are one node, which is a member of its type only
    [(picture, _)] <- typed dir jpeg
    from jpegType "." `shouldBe` [picture]
    length (from plain ".") `shouldBe` 0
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
  it "makes no node of one whose data is in conflict" $ inGraph \scratch dir -> do
    let files = scratch </> "files"
    createDirectoryIfMissing True files
    writeFile (files </> "a") ("hello" :: ByteString)
    done "text a hello" dir
    [(n, _)] <- typed dir "hello"
    changing dir \tx -> Store.setBytesReplacing tx n [] "other"
    done (":import " <> files) dir
    found <- typed dir "hello"
    [t | (m, t) <- found, m /= n] `shouldBe` [["text/plain"]]
  it "warns when a type that fitted the data contradicts the new data" $ inGraph \_ dir -> do
    done "text a hello\ntext b https://example.com" dir
    [(b, _)] <- typed dir "https://example.com"
    (code, out, err) <- ge dir "at b sd ~b/a"
    (code, out) `shouldBe` (0, "")
    let warning = decodeUtf8 err
        commands = [T.drop 2 (snd (T.breakOn ": " l)) | l <- drop 1 (lines warning), ": " `isInfixOf` l]
    warning
      `shouldSatisfy` ( ("the data of " <> tshow b <> " is now text/plain, but its type is text/uri-list (type-changed)")
                          `isInfixOf`
                      )
    length commands `shouldBe` 2
    -- the commands do what they say
    for_ commands \c -> done (unpack c) dir
    lookup b <$> typed dir "hello" `shouldReturn` Just ["text/plain"]
  it "warns after swd and vi, in a dry run too, but not between texts or of a type set by hand" $ inGraph \_ dir -> do
    let warnings err = T.count "(type-changed)" (decodeUtf8 err)
    done "text a hello\ntext b https://example.com" dir
    -- every text fits plain text, but text is no bookmark
    (_, _, dry) <- geWith [] dir ["--dry-run", "-e", "at a swd ~a/b"]
    warnings dry `shouldBe` 1
    (_, _, swapped) <- ge dir "at a swd ~a/b"
    warnings swapped `shouldBe` 1
    done "text c https://a.com" dir
    vi dir "echo https://b.com > $0" "at c vi" `shouldReturn` (0, "", "")
    (code, _, err) <- vi dir "echo words > $0" "at c vi"
    (code, warnings err) `shouldBe` (0, 1)
    done "text e one\ntext f two" dir
    (_, _, contradicting) <- ge dir ("tag " <> show mimeTypesNID <> "/image/x-mine e")
    decodeUtf8 contradicting `shouldSatisfy` (("(type-contradicts-data)" :: Text) `isInfixOf`)
    ge dir "at e sd ~e/f" `shouldReturn` (0, "", "")
  it "compares with the types alone if the node had no data, and knows what a URL has" $ inGraph \_ dir -> do
    done ("text a https://b.com\ntext t hello\nmk b; tag " <> show mimeTypesNID <> "/image/x-mine b") dir
    let warns line = do
          (code, _, err) <- ge dir line
          (line, code, T.count "(type-changed)" (decodeUtf8 err)) `shouldBe` (line, 0, 1)
    warns "at b sd ~b/t"
    servingHttp "words" \port -> do
      let url = "http://127.0.0.1:" <> show port <> "/data"
      (_, _, dry) <- geWith [] dir ["--dry-run", "-e", "at a {sd " <> url <> "}"]
      T.count "(type-changed)" (decodeUtf8 dry) `shouldBe` 1
      warns ("at a {sd " <> url <> "}")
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
  it "makes a type of the table for a path that names it" $ inGraph \_ dir -> do
    done "text a hello\nmk b" dir
    done ("tag " <> show mimeTypesNID <> "/text/markdown a") dir
    done ("tag " <> show fileExtensionsNID <> "/docx b") dir
    edges <- textEdgesIn dir
    let from n label = [e.sink | e <- edges, e.source == n, e.transition == label]
        [markdown] = from mimeTypesNID "text" >>= (`from` "markdown")
        [plain] = from mimeTypesNID "text" >>= (`from` "plain")
        [word] = from fileExtensionsNID "docx"
        [zipped] = from mimeTypesNID "application" >>= (`from` "zip")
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
    zipFile = "PK\3\4\x14\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\1\0\0\0a" :: ByteString
    png = "\x89PNG\r\n\x1a\n\0\0\0\rIHDR\0\0\0\1\0\0\0\1\8\6\0\0\0\x1f\x15\xc4\x89"

-- | The types of data on SQLite graphs, run through @ge@
module Executable.GraphEditor.SQLiteTypesSpec where

import DAL.Log.Database
import DAL.Log.Labels
import DAL.Log.ReplaySpec (logGivesTables)
import DAL.Log.Store qualified as Store
import DAL.Log.Versions (contentsHere)
import Data.Text qualified as T
import Executable.GraphEditor.SQLiteGraphSpec (geWith, link, servingHttp)
import Graph.SystemNodes (memberLabelNID, mimeTypesNID)
import Graph.SystemNodes.Shared (hierarchyLabels)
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
  it "warns when a node's data is of another type than it was" $ inGraph \_ dir -> do
    done "text a hello\ntext b https://example.com" dir
    [(a, _)] <- typed dir "hello"
    (code, out, err) <- ge dir "at a sd ~a/b"
    (code, out) `shouldBe` (0, "")
    let warning = decodeUtf8 err
        commands = [T.drop 2 (snd (T.breakOn ": " l)) | l <- drop 1 (lines warning), ": " `isInfixOf` l]
    warning
      `shouldSatisfy` ( ("the data of " <> tshow a <> " is now text/uri-list, but its type is text/plain (type-changed)")
                          `isInfixOf`
                      )
    length commands `shouldBe` 2
    -- the commands do what they say
    for_ commands \c -> done (unpack c) dir
    lookup a <$> typed dir "https://example.com" `shouldReturn` Just ["text/uri-list"]
  it "warns after swd and vi, in a dry run too, but not of a type set by hand" $ inGraph \_ dir -> do
    done "text a hello\ntext b https://example.com" dir
    (_, _, swapped) <- ge dir "at a swd ~a/b"
    T.count "(type-changed)" (decodeUtf8 swapped) `shouldBe` 2
    done "text c text" dir
    (_, _, dry) <- geWith [] dir ["--dry-run", "-e", "at c sd ~c/a"]
    decodeUtf8 dry `shouldSatisfy` (("(type-changed)" :: Text) `isInfixOf`)
    vi dir "echo more > $0" "at c vi" `shouldReturn` (0, "", "")
    (code, _, err) <- vi dir "echo https://a.com > $0" "at c vi"
    code `shouldBe` 0
    decodeUtf8 err `shouldSatisfy` (("(type-changed)" :: Text) `isInfixOf`)
    done "mk d; text e one\ntext f two\nat d sd ~d/e" dir
    done ("tag " <> show mimeTypesNID <> "/text/x-mine d") dir
    ge dir "at d sd ~d/f" `shouldReturn` (0, "", "")
  it "compares with the types alone if the node had no data, and knows a URL's type" $ inGraph \_ dir -> do
    done ("text a hello\nmk b; tag " <> show mimeTypesNID <> "/text/x-mine b") dir
    let warns line = do
          (code, _, err) <- ge dir line
          (line, code, T.count "(type-changed)" (decodeUtf8 err)) `shouldBe` (line, 0, 1)
    warns "at b sd ~b/a"
    servingHttp "https://example.com" \port -> do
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
    done "tag @zsBuPkn5mh8F/rst c; tag @zsBuPkn5mh8F/\"a/b\" c" dir
    nameFor "c" `shouldReturn` "rst"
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
    png = "\x89PNG\r\n\x1a\n\0\0\0\rIHDR\0\0\0\1\0\0\0\1\8\6\0\0\0\x1f\x15\xc4\x89"

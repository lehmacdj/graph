module Executable.GraphEditor.GoldenSpec where

import Control.Concurrent (threadDelay)
import Control.Exception qualified as E
import DAL.DTO (nodeToDTO)
import DAL.DirectoryFormat (legacyNodeDataFile, metadataFile)
import DAL.DumpGraph
import DAL.SQLite.Blobs (blobHash, blobPath, blobsDirectory, hashHex)
import DAL.SQLite.Database
  ( Access (..),
    Connection,
    SQLData (..),
    SQLiteGraph (..),
    createSQLiteGraph,
    execute,
    executeScript,
    query,
    withSQLiteGraph,
    withTransaction,
  )
import DAL.SQLite.Import (importNodeFiles)
import DAL.SQLite.Operation
  ( Action (..),
    Decoded (..),
    Operation (..),
    OperationAction (..),
    decodeOperation,
  )
import DAL.SQLite.Store qualified as Store
import DAL.Serialization (serializeNodeEx)
import Data.Aeson qualified as Aeson
import Data.Attoparsec.ByteString
import Data.Attoparsec.ByteString.Char8 qualified as Char8
import Data.Attoparsec.Combinator (lookAhead)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as BL
import Data.Text qualified as T
import GHC.Clock qualified as Clock
import Graph.SystemNodes (importUrlsNID)
import Graph.SystemNodes.Init (systemEdges)
import Models.Connect
import Models.Edge
import Models.Graph
import Models.NID
import Models.Node (Node, Node' (..), emptyNode)
import MyPrelude
import Network.Socket qualified as Socket
import Network.Socket.ByteString qualified as Socket
import System.Directory
  ( canonicalizePath,
    createDirectory,
    createDirectoryIfMissing,
    createFileLink,
    doesDirectoryExist,
    doesFileExist,
    doesPathExist,
    getPermissions,
    listDirectory,
    removeFile,
    renameFile,
    setOwnerExecutable,
    setOwnerReadable,
    setOwnerWritable,
    setPermissions,
  )
import System.Environment (getEnvironment)
import System.FilePath
import System.FilePath.Glob
import System.Posix.Files (setFileMode)
import System.Posix.Signals (sigKILL, signalProcessGroup)
import System.Process.Typed
import Test.Tasty.Golden
import Utils.Testing
import Utils.Testing.SyncEngine
import Utils.Testing.TempGraph

data GoldenTest = GoldenTest
  { -- | An inline base graph, written as lines @0 -a-> 1@ (edges between
    -- @smallNID@s, node 0 being the origin) and @1 data "text"@ (node
    -- data, as a Haskell string literal); see 'writeBaseGraph' for the
    -- lines that damage the node files
    baseGraph :: Maybe ByteString,
    -- | Relative path (from the root of the project) to a graph to use as a
    -- template for the temporary graph that the test is run on.
    template :: Maybe ByteString,
    -- | Whether the input is one command line given to @ge -e@ (the section
    -- is then headed @expression@) instead of the REPL's standard input
    oneShot :: Bool,
    -- | input to be fed to @ge@ via stdin, or the command line for @-e@
    input :: ByteString,
    stdOut :: ByteString,
    stdErr :: ByteString,
    -- | The exit code of @ge@ (minus the signal number if a signal ended
    -- it). The section is left out when it is 0.
    exitCode :: Int,
    graphDump :: ByteString,
    -- | Node data after the run, only for tests with an inline base graph
    -- (the graph dump does not show data)
    dataDump :: Maybe ByteString
  }
  deriving (Eq, Show)

pathForTemplate :: ByteString -> FilePath
pathForTemplate = ("../examples" </>) . unpack . decodeUtf8

-- | Whether the test is one-shot and its template
pInputHeader :: Parser (Bool, Maybe ByteString)
pInputHeader = (<?> "input header") $ do
  oneShot <- (string "input" $> False) <|> (string "expression" $> True)
  (oneShot,) <$> optional (string "@example:" *> takeTill isEqualsSign)
  where
    isEqualsSign = (== 61)

pSectionHeader :: Parser a -> Parser a
pSectionHeader p =
  string "==========" *> p <* string "==========\n" <?> "section header"

-- | One line including its newline; the last line of a file may lack one.
pLine :: Parser ByteString
pLine = takeWhileIncluding (/= 10) <|> takeWhile1 (/= 10)

-- | The lines of the @section@ section up to (and consuming) @end@, named
-- @next@ in errors. There is no fallback: a missing or misspelled @end@
-- header is a parse error rather than an empty body. With @strict@, a line
-- that looks like a section header is an error too.
pBody :: Bool -> String -> String -> Parser () -> Parser ByteString
pBody strict section next end = go []
  where
    go acc =
      (end $> concat (reverse acc)) <|> do
        done <- atEnd
        when done . fail $
          "the " <> section <> " section is not followed by " <> next
        l <- pLine
        when (strict && "==========" `isPrefixOf` l) . fail $
          "unexpected header "
            <> show (T.strip (decodeUtf8 l))
            <> " in the "
            <> section
            <> " section"
        go (l : acc)

pGoldenTest :: Parser GoldenTest
pGoldenTest = (<?> "golden test") do
  baseGraph <-
    optional
      ( pSectionHeader (void $ string "graph")
          *> pBody
            False
            "graph"
            "an input header"
            (void . lookAhead $ pSectionHeader pInputHeader)
      )
  (oneShot, template) <- pSectionHeader pInputHeader <?> "input header"
  GoldenTest baseGraph template oneShot
    <$> body (if oneShot then "expression" else "input") "stdout"
    <*> (unterminated <$> body "stdout" "stderr")
    <*> ( unterminated
            <$> pBody
              False
              "stderr"
              "an exit-code or graph-dump header"
              (void . lookAhead $ exitCodeHeader <|> graphDumpHeader)
        )
    <*> Char8.option 0 (exitCodeHeader *> Char8.signed Char8.decimal <* "\n")
    <* (graphDumpHeader <?> "graph-dump header")
    <*> pBody
      True
      "graph-dump"
      "a data header or the end of the file"
      (lookAhead dataHeader <|> endOfInput)
    <*> optional (dataHeader *> takeByteString)
    <* endOfInput
  where
    dataHeader = pSectionHeader (void $ string "data")
    exitCodeHeader = pSectionHeader (void $ string "exit-code")
    graphDumpHeader = pSectionHeader (void $ string "graph-dump")
    body section next =
      pBody
        False
        section
        ("a " <> headerText next <> " header")
        (pSectionHeader (void $ string (fromString next)))
    headerText name = "==========" <> name <> "=========="

-- | Marks output that does not end with a newline (@ge@ ended in the middle
-- of a line), so that the next section header still starts a line.
noFinalNewline :: ByteString
noFinalNewline = "\n<no newline at the end>\n"

terminated :: ByteString -> ByteString
terminated output
  | null output || "\n" `isSuffixOf` output = output
  | otherwise = output <> noFinalNewline

unterminated :: ByteString -> ByteString
unterminated output = fromMaybe output (stripSuffix noFinalNewline output)

-- | Parse a golden test and check that it has something to run.
parseGoldenTest :: ByteString -> Either String GoldenTest
parseGoldenTest = parseOnly pGoldenTest >=> validateGoldenTest

validateGoldenTest :: GoldenTest -> Either String GoldenTest
validateGoldenTest golden
  | null (words (decodeUtf8 golden.input :: Text)) =
      Left "the golden test has no input"
  | otherwise = Right golden

sectionHeader :: ByteString -> LByteString
sectionHeader name = "==========" <> fromStrict name <> "==========\n"

renderGoldenTest :: GoldenTest -> LByteString
renderGoldenTest GoldenTest {..} =
  concat
    [ maybe "" ((sectionHeader "graph" <>) . fromStrict) baseGraph,
      sectionHeader
        ( (if oneShot then "expression" else "input")
            <> maybe "" ("@example:" <>) template
        ),
      fromStrict input,
      sectionHeader "stdout",
      fromStrict (terminated stdOut),
      sectionHeader "stderr",
      fromStrict (terminated stdErr),
      if exitCode == 0
        then ""
        else sectionHeader "exit-code" <> fromStrict (encodeUtf8 (tshow exitCode)) <> "\n",
      sectionHeader "graph-dump",
      fromStrict graphDump,
      maybe "" ((sectionHeader "data" <>) . fromStrict) dataDump
    ]

-- | Where a golden test keeps the graph that @ge@ runs on
data GoldenStore
  = -- | node files, as the base graph or the template is written
    InNodeFiles
  | -- | a SQLite graph imported from those node files
    -- (docs/storage-sync.md), which must give the same output and graph
    InSQLite
  deriving stock (Eq, Show)

-- | Runs `ge` with the input and produces a new `GoldenTest` containing the
-- actual output produced by running it.
--
-- @ge@ reads and rewrites the history file of the REPL in the user's data
-- directory on every run, so the run gets a data directory of its own.
runGraphEditor :: GoldenTest -> IO GoldenTest
runGraphEditor = runGraphEditorIn InNodeFiles

-- | 'runGraphEditor' on a graph kept in the store
runGraphEditorIn :: GoldenStore -> GoldenTest -> IO GoldenTest
runGraphEditorIn store test@GoldenTest {..} =
  withTempGraph (pathForTemplate <$> template) $ \nodeFiles ->
    withSystemTempDirectory "ge-data" $ \dataHome ->
      withSystemTempDirectory "ge-sqlite" $ \sqliteParent -> do
        for_ baseGraph (writeBaseGraph nodeFiles)
        tmpGraph <- case store of
          InNodeFiles -> pure nodeFiles
          InSQLite -> do
            let sqliteGraph = sqliteParent </> "graph"
            _ <- importNodeFiles nodeFiles sqliteGraph
            pure sqliteGraph
        environment <- getEnvironment
        (exitCode', stdOut', stdErr') <-
          readGeProcess $
            proc
              "ge"
              ( [ "--test-only-nid-generation-seed",
                  "0",
                  "--test-only-monotonic-increasing-deterministic-time",
                  tmpGraph
                ]
                  <> ( if oneShot
                         then ["-e", unpack (T.strip (decodeUtf8 input))]
                         else []
                     )
              )
              & setStdin
                (byteStringInput (if oneShot then "" else fromStrict input))
              & setEnv (geEnvironment dataHome environment)
        graphDump' <- case store of
          InNodeFiles -> dumpGraph tmpGraph
          InSQLite -> dumpSQLiteGraph tmpGraph
        dataDump' <- for baseGraph \_ -> do
          dataOfNodes <- case store of
            InNodeFiles -> do
              files <-
                sort . filter ((== ".data") . takeExtension)
                  <$> listDirectory tmpGraph
              for files \file -> (file,) <$> B.readFile (tmpGraph </> file)
            InSQLite ->
              map (\(nid, d) -> (unpack (nidRepresentation nid) <> ".data", d))
                <$> dumpSQLiteData tmpGraph
          pure . concat $
            [ encodeUtf8 $ pack file <> ": " <> tshow bytes <> "\n"
            | (file, bytes) <- dataOfNodes
            ]
        pure $
          test
            { stdOut = toStrict stdOut',
              stdErr = toStrict stdErr',
              exitCode = case exitCode' of
                ExitSuccess -> 0
                ExitFailure code -> code,
              graphDump = toStrict $ builderToLazy graphDump',
              dataDump = dataDump'
            }

-- | The environment that a test runs @ge@ in, given the one of the tests: a
-- data directory of its own, and an editor that does nothing and succeeds
-- instead of whatever the user has (@vi@ would start it; @VISUAL@, which
-- comes first, is left out).
geEnvironment :: FilePath -> [(String, String)] -> [(String, String)]
geEnvironment dataHome environment =
  [("XDG_DATA_HOME", dataHome), ("EDITOR", "true")]
    <> filter ((`notElem` set) . fst) environment
  where
    set = ["XDG_DATA_HOME", "EDITOR", "VISUAL"]

-- | 'readProcess' for a run of @ge@: its exit code, stdout and stderr. @ge@
-- runs in a process group of its own, and when this is stopped from outside
-- (by a 'timeout' around it) the whole group is killed first: @ge@ and
-- whatever it started.
--
-- 'readProcess' alone did not end a run at a timeout. Its cleanup closes
-- the pipes of stdout and stderr before it stops the process, and closing
-- one waits for the thread that reads it, which waits for the end of the
-- output: while @ge@ ran an editor that waited for input, that never came,
-- @ge@ was never sent its SIGTERM, and the test waited for good (once 11
-- hours, until the editors were killed).
readGeProcess ::
  ProcessConfig stdin stdout stderr ->
  IO (ExitCode, LByteString, LByteString)
readGeProcess config = E.mask \restore -> do
  running <-
    startProcess $
      config
        & setCreateGroup True
        & setStdout byteStringOutput
        & setStderr byteStringOutput
  -- the number of the group: the process's, which stays the group's while
  -- anything of the group is left, also once the process has ended
  group <- getPid running
  let killGroup = for_ group \pid ->
        signalProcessGroup sigKILL pid `E.catch` \(_ :: IOException) -> pure ()
  ran <-
    restore
      ( atomically $
          (,,)
            <$> waitExitCodeSTM running
            <*> getStdout running
            <*> getStderr running
      )
      `E.onException` do
        killGroup
        -- What stopped this comes out as itself, also when the stop fails,
        -- as it does when the process ends while it is stopped (see
        -- 'Effect.IOWrapper.Editor.runToEnd'): "waitForProcess: does not
        -- exist (No child processes)".
        stopProcess running `E.catch` \(_ :: IOException) -> pure ()
  stopProcess running
  pure ran

data BaseGraphLine
  = BaseEdge (Edge Text)
  | -- | An edge that only one of its two nodes records
    BaseHalfEdge RecordSide (Edge Text)
  | BaseData NID ByteString
  | BaseNode NID
  | BaseDamage Damage
  | -- | The graph has none of the system nodes that @ge@ gives every graph
    BaseNoSystemNodes

-- | Which node's record of an edge
data RecordSide = OutgoingRecord | IncomingRecord

-- | Something done to a node's file after the graph is written
data Damage
  = MissingFile NID
  | RawFile NID ByteString
  | -- | The file of the first node says it is the second node
    FileWithId NID NID

-- | Write the nodes of an inline base graph. Lines are @0 -a-> 1@ (an edge;
-- the label may be a quoted string such as @0 -"a b"-> 1@), @1 data "text"@
-- (node data) or @2@ (a node without edges).
--
-- The system nodes of @ge@ and the edges between them (the origin among
-- them) are written as well, as every graph has them, unless there is a line
-- @no system nodes@: then the graph is one that an old @ge@ made, or that
-- lost them, and @ge@ creates them when it opens the graph.
--
-- A graph that @ge@ cannot produce is written with: @0 -a-> 1 !out@ (only
-- node 0's outgoing record of the edge) and @0 -a-> 1 !in@ (only node 1's
-- incoming record), @missing 2@ (no file for node 2), @raw 2 "text"@ (the
-- file of node 2 holds exactly that text) and @id 2 3@ (the file of node 2
-- says its id is 3). The last three are applied in order once every node's
-- file is written. A node is a small number or a whole id (@\@pbYxBO6fzBQV@),
-- for damage to the system nodes.
writeBaseGraph :: FilePath -> ByteString -> IO ()
writeBaseGraph directory text = do
  items <-
    either (fail . ("invalid base graph: " <>)) pure $
      traverse parseLine (filter (not . null . words) (lines (decodeUtf8 text)))
  let systemParts
        | null [() | BaseNoSystemNodes <- items] = systemEdges
        | otherwise = []
      edges = systemParts <> [e | BaseEdge e <- items]
      halfEdges = [(side, e) | BaseHalfEdge side e <- items]
      damages = [d | BaseDamage d <- items]
      dataByNID = mapFromList [(n, d) | BaseData n d <- items] :: Map NID ByteString
      extraNodes =
        [n | BaseNode n <- items]
          <> keys dataByNID
          <> concat [[e.source, e.sink] | (_, e) <- halfEdges]
          <> map damagedNode damages
      graph :: Graph Text ()
      graph =
        foldl'
          (\g n -> if n `member` nidSet g then g else insertNode (emptyNode n) g)
          (insertEdges edges (insertNode (emptyNode nilNID) emptyGraph))
          extraNodes
      nodes :: Map NID (Node Text ())
      nodes =
        foldl'
          (flip addRecord)
          (mapFromList [(n.nid, n) | n <- nodesOf graph])
          halfEdges
  for_ nodes \n ->
    serializeNodeEx (n $> lookup n.nid dataByNID) directory
  for_ damages \case
    MissingFile n -> removeFile (metadataFile directory n)
    RawFile n content -> B.writeFile (metadataFile directory n) content
    FileWithId n claimed ->
      for_ (lookup n nodes) \original ->
        BL.writeFile
          (metadataFile directory n)
          (Aeson.encode (nodeToDTO (original & #nid .~ claimed)))
  where
    damagedNode = \case
      MissingFile n -> n
      RawFile n _ -> n
      FileWithId n _ -> n
    addRecord (side, Edge source label sink) = case side of
      OutgoingRecord ->
        ix source . #outgoing %~ insertSet (Connect label sink)
      IncomingRecord ->
        ix sink . #incoming %~ insertSet (Connect label source)
    parseLine :: Text -> Either String BaseGraphLine
    parseLine line = case words line of
      ["no", "system", "nodes"] -> Right BaseNoSystemNodes
      [n] -> BaseNode <$> nodeId n
      ["missing", n] -> BaseDamage . MissingFile <$> nodeId n
      ["id", n, claimed] ->
        BaseDamage <$> (FileWithId <$> nodeId n <*> nodeId claimed)
      ("raw" : n : _) ->
        (\n' -> BaseDamage . RawFile n') <$> nodeId n <*> literalAfter n
      (n : "data" : _) -> BaseData <$> nodeId n <*> literalAfter "data"
      _
        | Just line' <- stripSuffix "!out" (T.strip line) ->
            BaseHalfEdge OutgoingRecord <$> parseEdge line'
        | Just line' <- stripSuffix "!in" (T.strip line) ->
            BaseHalfEdge IncomingRecord <$> parseEdge line'
        | otherwise -> BaseEdge <$> parseEdge line
      where
        -- the Haskell string literal that follows the first @word@
        literalAfter word =
          let literal =
                T.strip (drop (length word) (snd (T.breakOn word line)))
           in case readMay (unpack literal) of
                Just (str :: String) -> Right (encodeUtf8 (pack str))
                Nothing -> Left ("invalid string literal in: " <> unpack line)
    parseEdge :: Text -> Either String (Edge Text)
    parseEdge line = do
      let (source, rest) = T.breakOn " -" line
          (labelArrow, sink) = T.breakOnEnd "-> " (drop 2 rest)
      rawLabel <-
        maybe (Left ("invalid line: " <> unpack line)) (Right . T.strip) $
          stripSuffix "-> " labelArrow
      label <-
        if "\"" `isPrefixOf` rawLabel
          then maybe (Left ("invalid label: " <> unpack rawLabel)) (Right . pack) (readMay (unpack rawLabel) :: Maybe String)
          else Right rawLabel
      (\a b -> Edge a label b) <$> nodeId (T.strip source) <*> nodeId (T.strip sink)
    -- a small number, or a whole id such as that of a system node
    nodeId t =
      maybe (Left ("invalid node: " <> unpack t)) Right $
        (smallNID <$> readMay t) <|> readMay t

-- | Run @ge@ on a graph with a data directory of its own (see
-- 'runGraphEditor'): its exit code, stdout and stderr.
runGe :: FilePath -> [String] -> ByteString -> IO (Int, ByteString, ByteString)
runGe = runGeWith []

-- | 'runGe' with these variables of the environment set as well (they
-- replace those that 'runGe' sets, such as @EDITOR@).
runGeWith ::
  [(String, String)] ->
  FilePath ->
  [String] ->
  ByteString ->
  IO (Int, ByteString, ByteString)
runGeWith variables graph arguments toStdin =
  withSystemTempDirectory "ge-data" $ \dataHome -> do
    environment <-
      filter ((`notElem` map fst variables) . fst)
        . geEnvironment dataHome
        <$> getEnvironment
    (exitCode, out, err) <-
      readGeProcess $
        proc
          "ge"
          ( [ "--test-only-nid-generation-seed",
              "0",
              "--test-only-monotonic-increasing-deterministic-time",
              graph
            ]
              <> arguments
          )
          & setStdin (byteStringInput (fromStrict toStdin))
          & setEnv (variables <> environment)
    pure
      ( case exitCode of
          ExitSuccess -> 0
          ExitFailure code -> code,
        toStrict out,
        toStrict err
      )

-- | Every message about damage ends by pointing to @fsck@ and @fix@. That
-- advice has to be true for every damaged graph that the goldens start
-- from: either @fix@ repairs the graph, after which @fsck@ finds nothing and
-- the golden's own commands meet no damage, or @fix@ itself says what it
-- did not repair.
mkAdviceTest :: FilePath -> TestTree
mkAdviceTest path = testCase (takeBaseName path) do
  golden <- either (assertFailure . ((path <> ": ") <>)) pure . parseGoldenTest =<< B.readFile path
  for_ golden.baseGraph \graph -> withTempGraph Nothing \directory -> do
    writeBaseGraph directory graph
    (fixed, fixOut, fixErr) <- runGe directory ["-e", "fix"] ""
    if fixed /= 0
      then do
        ("not repaired:" `isInfixOf` fixOut)
          @? ("fix failed without saying what it didn't repair: " <> show fixErr)
        ("damage-not-repaired" `isInfixOf` fixErr)
          @? ("fix failed for another reason: " <> show fixErr)
      else do
        (checked, fsckOut, fsckErr) <- runGe directory ["-e", "fsck"] ""
        (checked == 0)
          @? ("fsck still finds damage after fix: " <> show (fsckOut, fsckErr))
        (_, _, err) <-
          if golden.oneShot
            then runGe directory ["-e", unpack (T.strip (decodeUtf8 golden.input))] ""
            else runGe directory [] golden.input
        for_ ["damaged-graph", "unparsable-node-file", "cannot-open-graph", "inconsistent-node-records"] \code ->
          not ((code :: ByteString) `isInfixOf` err)
            @? ("the commands still meet damage after fix: " <> show err)

-- | In a regex of a path, @^@ and @$@ are the start and the very end of a
-- label, whatever the label holds.
spec_regexAnchors :: Spec
spec_regexAnchors = do
  let -- the origin's edges, each to a node of its own: 1 a, 2 a and a
      -- newline, 3 b, 4 and 5 with a newline in the middle, 6 with one at
      -- the start
      graph =
        "0 -a-> 1\n0 -\"a\\n\"-> 2\n0 -b-> 3\n0 -\"x\\na\"-> 4\n"
          <> "0 -\"a\\nx\"-> 5\n0 -\"\\na\"-> 6\n"
      -- the nodes that @ls@ lists
      listed out =
        [ T.take 12 afterAt
        | afterAt <- drop 1 (T.splitOn "@" (decodeUtf8 out))
        ]
      finds :: (HasCallStack) => String -> [Int] -> Spec
      finds path expected =
        it (path <> " finds " <> show expected) $
          withTempGraph Nothing \directory -> do
            writeBaseGraph directory graph
            (code, out, err) <- runGe directory ["-e", "ls " <> path] ""
            (code, err) `shouldBe` (0, "")
            sort (listed out)
              `shouldBe` sort [tshow n & drop 1 | n <- map smallNID expected]
  describe "$ is the very end of a label, not the place before a last newline" do
    "regex:\"^(a|b)$\"" `finds` [1, 3]
    "a | b" `finds` [1, 3]
    "regex:\"a$\"" `finds` [1, 4, 6]
    "regex:\"^a$\"" `finds` [1]
  describe "^ is the start of a label only" do
    "regex:\"^a\"" `finds` [1, 2, 5]
    "regex:\"^x\"" `finds` [4]
  describe "a newline in the middle of a label is no end and no start" do
    "regex:\"x$\"" `finds` [5]
    "regex:\"^a\\nx$\"" `finds` [5]
    "regex:\"^x\\na$\"" `finds` [4]
  describe "a regex that asks for lines itself gets them" do
    "regex:\"(?m)a$\"" `finds` [1, 2, 4, 5, 6]
    "regex:\"(?m)^a\"" `finds` [1, 2, 4, 5, 6]

spec_dryRun :: Spec
spec_dryRun = do
  it "says what a change would delete, then what it would write, by file name" $
    withTempGraph Nothing \directory -> do
      -- the origin -t-> each of sixty nodes -c-> a node of its own; deleting
      -- the sixty deletes their files and writes those of their neighbours.
      -- (No two of the ids differ only in the case of a letter: such file
      -- names are one file where the tests run.)
      let middle = [62 * tens + ones | tens <- [1 .. 6], ones <- [0 .. 9]] :: [Int]
          ownOf = (620 +)
          edges =
            ["0 -t-> " <> tshow n | n <- middle]
              <> [tshow n <> " -c-> " <> tshow (ownOf n) | n <- middle]
          fileOf = takeFileName . metadataFile directory . smallNID
          kept = map ((fileOf 70 <> ".unparsable") <>) ["", "-2"]
      writeBaseGraph directory (encodeUtf8 (unlines edges))
      for_ kept \name -> B.writeFile (directory </> name) "{not json"
      before <- directoryAsItIs directory
      let dryRun = runGe directory ["--dry-run", "-e", "rmnf t"] ""
          -- of each line that says what would become of a file, what would
          -- and the file's name
          changes out =
            [ (would, takeFileName (unpack file))
            | line <- lines (decodeUtf8 out),
              (would, said) <-
                [ ("delete" :: Text, "would delete at path: "),
                  ("write", "would write: ")
                ],
              said `isPrefixOf` line,
              -- a path is shown as a string is, in quotes
              _ : file : _ <- [reverse (T.splitOn "\"" line)]
            ]
      (code, out, err) <- dryRun
      (code, err) `shouldBe` (0, "")
      changes out
        `shouldBe` ( map ("delete",) (sort (map fileOf middle <> kept))
                       <> map ("write",) (sort (map fileOf (0 : map ownOf middle)))
                   )
      -- and the same text every time
      for_ [1 .. 5 :: Int] \_ -> dryRun `shouldReturn` (code, out, err)
      directoryAsItIs directory `shouldReturn` before
  it "says what opening the graph would add, and adds nothing" $
    withTempGraph Nothing \directory -> do
      -- a graph that has none of the system nodes, and a command that reads
      writeBaseGraph directory "no system nodes\n0 -a-> 1\n"
      before <- directoryAsItIs directory
      (code, _, err) <- runGe directory ["--dry-run", "-e", "nid"] ""
      code `shouldBe` 0
      unpack (decodeUtf8 err)
        `shouldContain` ( "warning: would create the system nodes that have no"
                            <> " file: @0daCJjMrQel8, "
                        )
      unpack (decodeUtf8 err) `shouldNotContain` "created the system nodes"
      directoryAsItIs directory `shouldReturn` before
      -- and what it says when it does add them
      (_, _, err') <- runGe directory ["-e", "nid"] ""
      unpack (decodeUtf8 err')
        `shouldContain` ( "warning: created the system nodes that had no file:"
                            <> " @0daCJjMrQel8, "
                        )
  it "says what mk would create, and creates nothing" $
    withTempGraph Nothing \directory -> do
      writeBaseGraph directory "0 -a-> 1\n"
      before <- directoryAsItIs directory
      (code, out, _) <- runGe directory ["--dry-run", "-e", "mk a/b"] ""
      code `shouldBe` 0
      unpack (decodeUtf8 out)
        `shouldContain` "would create 1 new node and 1 new edge"
      unpack (decodeUtf8 out) `shouldNotContain` "created 1 new node"
      directoryAsItIs directory `shouldReturn` before
      -- and what it says when it does create them
      (_, out', _) <- runGe directory ["-e", "mk a/b"] ""
      unpack (decodeUtf8 out') `shouldContain` "created 1 new node and 1 new edge"
      -- then the path resolves
      (_, out'', _) <- runGe directory ["-e", "mk a/b"] ""
      unpack (decodeUtf8 out'') `shouldContain` "created 0 new nodes and 0 new edges"

-- | A directory as it is: the name of everything in it, with what each file
-- holds (nothing for what can't be read as a file: a directory, a symbolic
-- link to a file that isn't there)
directoryAsItIs :: FilePath -> IO [(FilePath, Maybe ByteString)]
directoryAsItIs directory = do
  names <- sort <$> listDirectory directory
  for names \name ->
    (name,)
      <$> (Just <$> B.readFile (directory </> name))
        `catch` \(_ :: IOError) -> pure Nothing

spec_oneDecision :: Spec
spec_oneDecision = do
  -- A command that resolves something in one step and changes something in
  -- another one: the first step reads past the damage, and takes b/c + h for
  -- the one node that h leads to
  let graph =
        "0 -a-> 1\n0 -b-> 2\n2 -c-> 3\n4 -d-> 2\n0 -e-> 4\n1 -f-> 2\n"
          <> "0 -g-> 3\n0 -h-> 5\n0 -i-> 6\n1 data \"one\"\n2 data \"two\"\n"
      commands =
        [ "mg (b/c + h) i",
          "mg i (b/c + h)",
          "mg %targets(b/c + h) i",
          "at (b/c + h) rmnf @",
          "rmnf %targets(h + b/c)"
        ]
      damages =
        [ ("a file that can't be parsed", "raw 2 \"{not json\"\n"),
          ("a node without a file", "missing 2\n")
        ]
      writesNothing damaged command =
        for_ [[], ["--dry-run"]] \mode ->
          withTempGraph Nothing \directory -> do
            writeBaseGraph directory damaged
            before <- directoryAsItIs directory
            (code, out, err) <- runGe directory (mode <> ["-e", command]) ""
            code `shouldBe` 1
            unpack (decodeUtf8 err)
              `shouldStartWith` "this change was not written: the graph is damaged"
            -- the refusal names the damage, so no warning does as well
            unpack (decodeUtf8 err) `shouldNotContain` "warning:"
            -- a dry run says what it would write
            toLower (unpack (decodeUtf8 out)) `shouldNotContain` "would "
            directoryAsItIs directory `shouldReturn` before
  for_ damages \(name, damage) -> for_ commands \command ->
    it (command <> " writes nothing past " <> name <> ", also in a dry run") $
      writesNothing (graph <> damage) command
  -- A lone record of which one step of the command reads one file (to find
  -- the targets) and a later step the other one (at a target): the command
  -- has read both files, like the one that does the same in one step (the
  -- last of each)
  let lone :: [(Text, [String])]
      lone =
        [ ("0 -b-> 2", ["at b rmnf @", "rmnf %targets(b)", "at b mk x", "at b vi", "rmnf b"]),
          ( "2 -c-> 3",
            ["at (b/c + h) rmnf @", "rmnf %targets(h + b/c)", "rmnf (h + b/c)"]
          )
        ]
      -- the graph in which only the source of that edge records it
      withLone edge =
        encodeUtf8 $
          T.replace (edge <> "\n") (edge <> " !out\n") (decodeUtf8 graph)
  for_ lone \(edge, loneCommands) -> for_ loneCommands \command ->
    it
      ( command
          <> " writes nothing once it has read both files of the lone record "
          <> unpack edge
          <> ", also in a dry run"
      )
      $ writesNothing (withLone edge) command
  it "a command of several steps is not refused for what its own steps wrote" $
    -- on an undamaged graph; in a dry run every step finds the files as they
    -- were, so the commands there are ones whose steps don't build on each
    -- other
    for_ [False, True] \dry -> withTempGraph Nothing \directory -> do
      writeBaseGraph directory graph
      let several =
            [ ("at (a + h) mk z", True),
              ("at @ {mk x ; at x mk y ; mv x/y @ ; rmnf x}", False),
              ("at (a + h) {mk p ; rm p ; mk q}", False),
              ("at (a + h) {mk p ; mk q ; tag t @}", True),
              ("mg h i", True),
              ("at (b/c + h + e) rmnf @", True)
            ]
      for_ [command | (command, alsoDry) <- several, alsoDry || not dry] \command -> do
        (code, _, err) <-
          runGe directory (["--dry-run" | dry] <> ["-e", command]) ""
        (command, code, err) `shouldBe` (command, 0, "")
      (checked, _, _) <- runGe directory ["-e", "fsck"] ""
      checked `shouldBe` 0
  -- A lone record of which an earlier step reads one file only in writing
  -- (that of a neighbour of the node that it deletes or merges away) and a
  -- later step the other one. A dry run writes nothing and has read that
  -- file all the same, so it ends as the real run does.
  let neighbour = "0 -a-> 1\n0 -e-> 5\n5 -m-> 6\n6 -k-> 7 !out\n0 -d-> 4\n"
      n :: Int -> String
      n k = "@00000000000" <> show k
      afterWriting :: [(String, Int)]
      afterWriting =
        [ ("at " <> n 1 <> " {rmnf " <> n 5 <> " ; at " <> n 7 <> " mk z}", 1),
          ("at e {rmnf @ ; at " <> n 7 <> " mk z}", 1),
          ("at " <> n 1 <> " {mg " <> n 4 <> " " <> n 5 <> " ; at " <> n 7 <> " mk z}", 1),
          ("at " <> n 1 <> " {rmnf " <> n 5 <> " ; rmnf " <> n 7 <> "}", 1),
          ("at " <> n 1 <> " {rmnf " <> n 5 <> " ; at " <> n 7 <> " rmnf @}", 1),
          -- these only read after it, and warn
          ("at " <> n 1 <> " {rmnf " <> n 5 <> " ; ls " <> n 7 <> "}", 0),
          -- (mg writes 6.json as it merges 5, whose neighbour 6 is, away)
          ("at " <> n 1 <> " {mg " <> n 4 <> " " <> n 5 <> " ; ls " <> n 7 <> "}", 0)
        ]
  for_ afterWriting \(command, expected) ->
    it (command <> " ends in a dry run as it does in the real run") $
      for_ [False, True] \dry -> withTempGraph Nothing \directory -> do
        writeBaseGraph directory neighbour
        before <- directoryAsItIs directory
        (code, _, err) <-
          runGe directory (["--dry-run" | dry] <> ["-e", command]) ""
        (dry, code) `shouldBe` (dry, expected)
        unpack (decodeUtf8 err)
          `shouldStartWith` ( if expected == 1
                                then "this change was not written: the graph is damaged"
                                else "warning: the graph is damaged where this command read it"
                            )
        unpack (decodeUtf8 err)
          `shouldContain` ( "- the edge @000000000006 -\"k\"-> @000000000007 is"
                              <> " among the outgoing edges in 000000000006.json"
                              <> " but not among the incoming edges in"
                              <> " 000000000007.json"
                          )
        -- the real run has written its first step by then
        afterwards <- directoryAsItIs directory
        (dry, afterwards == before) `shouldBe` (dry, dry)

spec_unusableNodeFiles :: Spec
spec_unusableNodeFiles = do
  -- what is under the name of a node file and is no file is a node file that
  -- can't be used, as one that can't be parsed, for every command
  let graph = "0 -a-> 1\n0 -b-> 2\n2 -c-> 3\n"
      n2 = smallNID 2
      forms :: [(String, FilePath -> NID -> IO (), String)]
      forms =
        [ ( "a directory",
            \directory nid -> do
              removeFile (metadataFile directory nid)
              createDirectory (metadataFile directory nid),
            "it is not a file but a directory"
          ),
          ( "a symbolic link to a file that isn't there",
            \directory nid -> do
              removeFile (metadataFile directory nid)
              createFileLink
                (directory </> "elsewhere" </> "target.json")
                (metadataFile directory nid),
            "as a symbolic link to a file that isn't there can't"
          )
        ]
      ge directory command = do
        (code, out, err) <- runGe directory ["-e", command] ""
        pure (code, unpack (decodeUtf8 out), unpack (decodeUtf8 err))
      warnsOf why err = do
        err `shouldStartWith` "warning: the graph is damaged where this command read it"
        err `shouldContain` why
      refusedFor why (code, _, err) = do
        code `shouldBe` (1 :: Int)
        err `shouldStartWith` "this change was not written: the graph is damaged"
        err `shouldContain` why
        -- it is there, and no command says that it isn't
        err `shouldNotContain` "there is no 000000000002.json"
  for_ forms \(name, make, why) -> describe ("a node file that is " <> name) do
    let damaged test = withTempGraph Nothing \directory -> do
          writeBaseGraph directory graph
          make directory n2
          before <- directoryAsItIs directory
          test directory
          directoryAsItIs directory `shouldReturn` before
    it "is read as a node without edges, with a warning" $ damaged \directory -> do
      (code, out, err) <- ge directory "ls"
      code `shouldBe` 0
      out `shouldContain` "@000000000002"
      warnsOf why err
      -- cd goes there, and at runs its command there
      (code', out', err') <- ge directory "cd b ; nid ; ls"
      code' `shouldBe` 0
      out' `shouldContain` "@000000000002"
      warnsOf why err'
      (code'', out'', err'') <- ge directory "at b nid"
      (code'', out'') `shouldBe` (0, "@000000000002\n")
      err'' `shouldNotContain` "at did nothing"
    it "is not written, over or through" $ damaged \directory -> do
      -- the node is there, so this has nothing to make: it only reads
      (code, _, err) <- ge directory "mk @000000000002"
      code `shouldBe` 0
      warnsOf why err
      ge directory "mk x/@000000000002" >>= refusedFor why
      ge directory "at @000000000002 mk y" >>= refusedFor why
      ge directory "rmnf b" >>= refusedFor why
      ge directory "rm b" >>= refusedFor why
      doesPathExist (directory </> "elsewhere") `shouldReturn` False
  for_ forms \(name, make, why) ->
    it ("opens a graph whose origin is " <> name <> ", with a warning") $
      withTempGraph Nothing \directory -> do
        writeBaseGraph directory graph
        make directory nilNID
        (code, _, err) <- ge directory "nid"
        code `shouldBe` 0
        warnsOf why err
        -- but changes nothing there
        (code', _, err') <- ge directory "mk x"
        code' `shouldBe` 1
        err' `shouldContain` why
        err' `shouldNotContain` "there is no 000000000000.json"
  it "still uses a symbolic link to a node file as that node file" $
    withTempGraph Nothing \directory -> do
      writeBaseGraph directory graph
      renameFile (metadataFile directory n2) (directory </> "elsewhere.json")
      createFileLink (directory </> "elsewhere.json") (metadataFile directory n2)
      (code, _, err) <- ge directory "at b mk x ; ls b/x"
      (code, err) `shouldBe` (0, "")

spec_removeDryRun :: Spec
spec_removeDryRun = do
  let graph = "0 -a-> 1\n0 -b-> 2\n2 -c-> 1\n2 -d-> 2\n"
      -- what a command prints, and that it wrote nothing
      dryRun command = withTempGraph Nothing \directory -> do
        writeBaseGraph directory graph
        before <- directoryAsItIs directory
        result <- runGe directory ["-e", command] ""
        directoryAsItIs directory `shouldReturn` before
        pure result
      printed (code, out, err) = (code, lines (decodeUtf8 out), err)
  it "lists the edges that rm would delete, and deletes nothing" $
    (printed <$> dryRun "rm --dry-run (b/c + a)")
      `shouldReturn` ( 0,
                       [ "would delete edge @000000000000 -\"a\"-> @000000000001",
                         "would delete edge @000000000002 -\"c\"-> @000000000001"
                       ],
                       ""
                     )
  it "lists the nodes that rmnf would delete with their edges, each once" $
    -- the loop at 2 is one edge, recorded on both of its sides
    (printed <$> dryRun "rmnf --dry-run b")
      `shouldReturn` ( 0,
                       [ "would delete node @000000000002",
                         "would delete edge @000000000000 -\"b\"-> @000000000002",
                         "would delete edge @000000000002 -\"c\"-> @000000000001",
                         "would delete edge @000000000002 -\"d\"-> @000000000002"
                       ],
                       ""
                     )
  it "says rm --dry-run matched nothing as rm does" $ do
    (_, out, err) <- dryRun "rm --dry-run zz"
    out `shouldBe` ""
    unpack (decodeUtf8 err)
      `shouldContain` "the path of rm (\"zz\") matched nothing"
  it "refuses rmnf --dry-run of a system node as rmnf does" $ do
    (code, out, err) <- dryRun "rmnf --dry-run (a | @)"
    (code, out) `shouldBe` (1, "")
    unpack (decodeUtf8 err) `shouldContain` "rmnf cannot delete a system node"

spec_keptFilesOfDeletedNode :: Spec
spec_keptFilesOfDeletedNode =
  it "lists the kept files that a dry run would delete with a node, and deletes them" $
    withTempGraph Nothing \directory -> do
      writeBaseGraph directory "0 -a-> 1\n0 -b-> 2\n2 -c-> 1\n"
      let kept = map ((directory </>) . ("000000000002.json.unparsable" <>)) ["", "-2"]
      for_ kept (`B.writeFile` "{not json")
      before <- directoryAsItIs directory
      (code, out, _) <- runGe directory ["--dry-run", "-e", "rmnf b"] ""
      code `shouldBe` 0
      for_ kept \file ->
        unpack (decodeUtf8 out) `shouldContain` ("would delete at path: " <> show file)
      directoryAsItIs directory `shouldReturn` before
      (code', _, err') <- runGe directory ["-e", "rmnf b"] ""
      (code', err') `shouldBe` (0, "")
      (filter ("000000000002" `isPrefixOf`) <$> listDirectory directory)
        `shouldReturn` []
      (checked, _, _) <- runGe directory ["-e", "fsck"] ""
      checked `shouldBe` 0

spec_writeFailures :: Spec
spec_writeFailures = do
  let readOnly :: FilePath -> IO a -> IO a
      readOnly path action = do
        was <- getPermissions path
        bracket_
          (setPermissions path (setOwnerWritable False was))
          (setPermissions path was)
          action
      ge directory command = do
        (code, out, err) <- runGe directory ["-e", command] ""
        pure (code, unpack (decodeUtf8 out), unpack (decodeUtf8 err))
  it "refuses a change that can't write a node file, and writes nothing" $
    withTempGraph Nothing \directory -> do
      writeBaseGraph directory "0 -a-> 1\n"
      let file = metadataFile directory (smallNID 1)
      readOnly file do
        before <- directoryAsItIs directory
        (code, _, err) <- ge directory "mk a/b"
        (code, lines err)
          `shouldBe` ( 1,
                       [ "this change was not written: files of it can't be"
                           <> " written (unwritable-graph-file)",
                         "- 000000000001.json can't be written: there is no"
                           <> " permission to write it ("
                           <> file
                           <> ": access: permission denied (Permission denied))"
                       ]
                     )
        directoryAsItIs directory `shouldReturn` before
      (checked, _, _) <- ge directory "fsck"
      checked `shouldBe` 0
  it "refuses a change that can't create a node file, and writes nothing" $
    withTempGraph Nothing \directory -> do
      writeBaseGraph directory "0 -a-> 1\n"
      readOnly directory do
        before <- directoryAsItIs directory
        (code, _, err) <- ge directory "mk a/b"
        code `shouldBe` 1
        case lines err of
          [heading, finding] -> do
            heading
              `shouldBe` "this change was not written: files of it can't be"
              <> " written (unwritable-graph-file)"
            finding `shouldStartWith` "- the graph's directory can't be written, so "
            -- the new node, and the nodes of the date that mk tags it with
            finding `shouldContain` ".json, "
            finding `shouldContain` ".json can't be created: "
            finding
              `shouldEndWith` ( ": there is no permission to write it ("
                                  <> directory
                                  <> ": access: permission denied (Permission denied))"
                              )
          _ -> expectationFailure ("said " <> err)
        directoryAsItIs directory `shouldReturn` before
  it "says that a node was deleted although its data could not be removed" $
    withTempGraph Nothing \directory -> do
      writeBaseGraph directory "0 -a-> 1\n0 -b-> 2\n"
      let data1 = legacyNodeDataFile directory (smallNID 1)
      createDirectory data1
      B.writeFile (data1 </> "inside") "kept"
      (code, _, err) <- ge directory "rmnf a"
      code `shouldBe` 1
      case lines err of
        [heading, finding] -> do
          heading
            `shouldBe` "the data of a node could not be changed, though the rest"
            <> " of the change was written (data-not-written)"
          -- in words, which depend on the system (macOS refuses to unlink a
          -- directory with EPERM), then what the system said
          finding
            `shouldStartWith` "- the data of @000000000001 could not be removed: "
          finding `shouldContain` (" (" <> data1 <> ": ")
        _ -> expectationFailure ("said " <> err)
      (_, out, _) <- ge directory "ls"
      out `shouldNotContain` "000000000001"
      (checked, _, _) <- ge directory "fsck"
      checked `shouldBe` 0

spec_noGraphDirectory :: Spec
spec_noGraphDirectory = do
  let says graph =
        "there is no graph at "
          <> graph
          <> ": there is no such directory (no-graph-directory); give the"
          <> " directory of a graph, or add --new to create a new graph there\n"
  it "says readably that there is no graph where the directory is not" $
    withSystemTempDirectory "no-graph" \directory -> do
      let graph = directory </> "does-not-exist"
      (code, out, err) <- runGe graph ["-e", "nid"] ""
      (code, out, unpack (decodeUtf8 err)) `shouldBe` (1, "", says graph)
      doesPathExist graph `shouldReturn` False
  it "says that a file is not a directory" $
    withSystemTempDirectory "no-graph" \directory -> do
      let graph = directory </> "a-file"
      B.writeFile graph "not a graph"
      (code, _, err) <- runGe graph ["-e", "nid"] ""
      code `shouldBe` 1
      unpack (decodeUtf8 err)
        `shouldBe` ( "there is no graph at "
                       <> graph
                       <> ": it is not a directory (no-graph-directory); give"
                       <> " the directory of a graph, or add --new to create a"
                       <> " new graph there\n"
                   )
  it "says it in the REPL too, before any prompt" $
    withSystemTempDirectory "no-graph" \directory -> do
      let graph = directory </> "does-not-exist"
      (code, out, err) <- runGe graph [] "nid\n"
      (code, out, unpack (decodeUtf8 err)) `shouldBe` (1, "", says graph)

spec_importUnreadable :: Spec
spec_importUnreadable = do
  let ge directory command = do
        (code, out, err) <- runGe directory ["-e", command] ""
        pure (code, unpack (decodeUtf8 out), unpack (decodeUtf8 err))
      -- the paths of the files and directories of the tree, made
      -- unreadable while the action runs
      unreadable :: [FilePath] -> IO a -> IO a
      unreadable paths action = do
        was <- traverse getPermissions paths
        let none =
              setOwnerReadable False . setOwnerExecutable False
        bracket_
          (for_ (zip paths was) \(path, p) -> setPermissions path (none p))
          (for_ (zip paths was) (uncurry setPermissions))
          action
  it "fails, saying readably why, when the directory can't be read" $
    withTempGraph Nothing \graph ->
      withSystemTempDirectory "import" \scratch -> do
        writeBaseGraph graph "0 -a-> 1\n"
        -- what :i says has the whole path, as the system gives it
        missing <- (</> "not-there") <$> canonicalizePath scratch
        before <- directoryAsItIs graph
        result <- ge graph (":i " <> missing)
        result
          `shouldBe` ( 1,
                       "",
                       "nothing was imported: "
                         <> missing
                         <> " could not be read (unreadable-directory): it is"
                         <> " not there ("
                         <> missing
                         <> ": getDirectoryContents:openDirStream: does not"
                         <> " exist (No such file or directory))\n"
                     )
        directoryAsItIs graph `shouldReturn` before
  it "imports what it can read, and says readably what it skipped" $
    withTempGraph Nothing \graph ->
      withSystemTempDirectory "import" \scratch -> do
        writeBaseGraph graph "0 -a-> 1\n"
        tree <- (</> "tree") <$> canonicalizePath scratch
        for_ ["sub", "deep" </> "inner"] (createDirectoryIfMissing True . (tree </>))
        for_ ["ok.txt", "bad.txt", "sub" </> "in.txt", "deep" </> "y"] \file ->
          B.writeFile (tree </> file) "text"
        (code, _, err) <-
          unreadable (map (tree </>) ["bad.txt", "sub", "deep" </> "inner"]) $
            ge graph (":i " <> tree)
        code `shouldBe` 0
        case lines err of
          heading : skipped -> do
            heading
              `shouldBe` "warning: parts of "
              <> tree
              <> " could not be read and were not imported (unreadable-files)"
            sort skipped
              `shouldBe` [ "- bad.txt: there is no permission to read it ("
                             <> (tree </> "bad.txt")
                             <> ": withBinaryFile: permission denied"
                             <> " (Permission denied))",
                           "- deep/inner: there is no permission to read it ("
                             <> (tree </> "deep" </> "inner")
                             <> ": getDirectoryContents:openDirStream:"
                             <> " permission denied (Permission denied))",
                           "- sub: there is no permission to read it ("
                             <> (tree </> "sub")
                             <> ": getDirectoryContents:openDirStream:"
                             <> " permission denied (Permission denied))"
                         ]
          [] -> expectationFailure "said nothing"
        (_, listed, _) <- ge graph "ls tree/* | tree/deep/*"
        map (headEx . words) (lines (uncoloured listed))
          `shouldMatchList` ["tree/deep", "tree/ok.txt", "tree/deep/y"]
  it "reads a ~ at the start of the path as the home directory" $
    withTempGraph Nothing \graph ->
      withSystemTempDirectory "home" \home -> do
        writeBaseGraph graph "0 -a-> 1\n"
        createDirectoryIfMissing True (home </> "tree")
        B.writeFile (home </> "tree" </> "ok.txt") "text"
        let inHome command = do
              (code, out, err) <-
                runGeWith [("HOME", home)] graph ["-e", command] ""
              pure (code, uncoloured (unpack (decodeUtf8 out)), err)
        (code, _, err) <- inHome ":i ~/tree"
        (code, err) `shouldBe` (0, "")
        (_, listed, _) <- inHome "ls tree/*"
        map (headEx . words) (lines listed) `shouldBe` ["tree/ok.txt"]
  where
    uncoloured = \case
      '\ESC' : '[' : rest -> uncoloured (drop 1 (dropWhile (/= 'm') rest))
      c : rest -> c : uncoloured rest
      [] -> []

spec_readGeProcess :: Spec
spec_readGeProcess =
  it "ends the run, and what it started, at a timeout around it" do
    -- in place of ge, a program that starts one that holds its output and
    -- waits for 20 seconds: the run ended only when that one did
    started <- Clock.getMonotonicTime
    ran <-
      timeout 1000000 . readGeProcess $
        proc "sh" ["-c", "sleep 20 & wait"] & setStdin nullStream
    took <- subtract started <$> Clock.getMonotonicTime
    ran `shouldBe` Nothing
    took `shouldSatisfy` (< 10)

spec_editor :: Spec
spec_editor = do
  -- each run is given a minute: an editor that waits for input would
  -- otherwise hold the tests forever
  let editing editor = editingWith [("EDITOR", editor)]
      editingWith variables command = withTempGraph Nothing \directory -> do
        writeBaseGraph directory "0 -a-> 2\n"
        ran <-
          timeout 60000000 $
            runGeWith variables directory ["-e", command] ""
        dataFile <-
          (Just <$> B.readFile (directory </> "000000000002.data"))
            `catch` \(_ :: IOError) -> pure Nothing
        pure (ran, dataFile)
  it "runs an EDITOR with arguments and quotes the way a shell does" do
    (ran, dataFile) <- editing "sh -c 'echo hi > $0'" "at @000000000002 vi"
    ran `shouldBe` Just (0, "", "")
    dataFile `shouldBe` Just "hi\n"
  it "passes the file to the editor as one argument, unread by the shell" do
    (ran, dataFile) <- editing "sh -c 'printf %s \"$#\" > \"$1\"' x" "at @000000000002 vi"
    ran `shouldBe` Just (0, "", "")
    dataFile `shouldBe` Just "1"
  it "says readably that the editor failed, with its exit status" do
    (ran, _) <- editing "false" "at @000000000002 vi"
    fmap (\(code, _, err) -> (code, decodeUtf8 err)) ran
      `shouldBe` Just
        ( 1,
          "the editor \"false\" (the variable EDITOR) exited with an error"
            <> " (editor-failed: ExitFailure 1); what it saved to the node's"
            <> " data before that stays\n"
        )
  it "runs VISUAL rather than EDITOR when both are set" do
    (ran, dataFile) <-
      editingWith
        [("VISUAL", "sh -c 'echo visual > $0'"), ("EDITOR", "false")]
        "at @000000000002 vi"
    ran `shouldBe` Just (0, "", "")
    dataFile `shouldBe` Just "visual\n"
  it "says when VISUAL and EDITOR are set but empty, and vim runs" do
    ran <- withSystemTempDirectory "ge-vim" \bin -> do
      -- a vim that fails, so that ge says which editor it ran and why
      let vim = bin </> "vim"
      writeFile vim "#!/bin/sh\nexit 1\n"
      getPermissions vim >>= setPermissions vim . setOwnerExecutable True
      path <- fromMaybe "" . lookup "PATH" <$> getEnvironment
      fst
        <$> editingWith
          [("VISUAL", " "), ("EDITOR", ""), ("PATH", bin <> ":" <> path)]
          "at @000000000002 vi"
    fmap (\(code, _, err) -> (code, decodeUtf8 err)) ran
      `shouldBe` Just
        ( 1,
          "the editor \"vim\" (VISUAL and EDITOR are unset or empty) exited"
            <> " with an error (editor-failed: ExitFailure 1); what it saved"
            <> " to the node's data before that stays\n"
        )
  it "says readably that there is no such editor" do
    (ran, dataFile) <- editing "no-such-editor-for-ge" "at @000000000002 vi"
    fmap (\(code, _, err) -> (code, "could not be started" `isInfixOf` decodeUtf8 err)) ran
      `shouldBe` Just (1, True)
    dataFile `shouldBe` Nothing

test_adviceIsTrue :: IO TestTree
test_adviceIsTrue =
  testGroup "fix does what the messages about damage say"
    . map mkAdviceTest
    <$> globDir1 (compile "*.golden") "test/golden/ge/damaged"

mkGoldenTest :: FilePath -> TestTree
mkGoldenTest path =
  let testName = takeBaseName path
   in goldenVsStringDiff testName (\ref new -> ["diff", "-u", ref, new]) path do
        (B.readFile path <&> parseGoldenTest) >>= \case
          Right golden -> runGraphEditor golden <&> renderGoldenTest
          Left err ->
            error $ path <> ": this golden test is malformed:\n" <> err

inputFiles :: IO [FilePath]
inputFiles = globDir1 (compile "**/*.golden") "test/golden/ge"

test_integration :: IO [TestTree]
test_integration = map mkGoldenTest <$> inputFiles

-- | The golden tests of 'test_integration' once more, on a SQLite graph
-- imported from the graph that they start from: the output and the graph
-- that they leave are the same. Not those on damaged graphs, whose node
-- files a SQLite graph can't have.
test_integrationSQLite :: IO TestTree
test_integrationSQLite =
  testGroup "sqlite-integration"
    . map mkSQLiteGoldenTest
    . filter (not . ("/damaged/" `isInfixOf`))
    <$> inputFiles

mkSQLiteGoldenTest :: FilePath -> TestTree
mkSQLiteGoldenTest path = testCase (takeBaseName path) do
  golden <-
    either (assertFailure . ((path <> ": ") <>)) pure . parseGoldenTest
      =<< B.readFile path
  ran <- runGraphEditorIn InSQLite golden
  let rendered = toStrict . renderGoldenTest
  unless (rendered ran == rendered golden) do
    withSystemTempDirectory "sqlite-golden" \dir -> do
      let expected = dir </> "expected"
          actual = dir </> "actual"
      B.writeFile expected (rendered golden)
      B.writeFile actual (rendered ran)
      (_, diff, _) <- readProcess (proc "diff" ["-u", expected, actual])
      assertFailure ("on a SQLite graph:\n" <> unpack (decodeUtf8 (toStrict diff) :: Text))

test_parseGoldenTest :: TestTree
test_parseGoldenTest =
  testGroup
    "parseGoldenTest"
    [ testCase "parses every section" $
        parseGoldenTest
          ( wellFormed
              <> "==========graph-dump==========\ndump\n"
              <> "==========data==========\nd\n"
          )
          @?= Right
            GoldenTest
              { baseGraph = Just "0 -a-> 1\n",
                template = Nothing,
                oneShot = False,
                input = "rn a b\n",
                stdOut = "out\n",
                stdErr = "",
                exitCode = 0,
                graphDump = "dump\n",
                dataDump = Just "d\n"
              },
      testCase "reads an example template" $
        (.template)
          <$> parseGoldenTest
            ( "==========input@example:small==========\nls\n"
                <> "==========stdout==========\n"
                <> "==========stderr==========\n"
                <> "==========graph-dump==========\n"
            )
            @?= Right (Just "small"),
      testCase "keeps a graph dump without a final newline" $
        (.graphDump)
          <$> parseGoldenTest (wellFormed <> "==========graph-dump==========\ndump")
            @?= Right "dump",
      testCase "round-trips a rendered golden test" do
        let golden =
              GoldenTest
                { baseGraph = Nothing,
                  template = Just "small",
                  oneShot = False,
                  input = "ls\n",
                  stdOut = "g> ok\n",
                  stdErr = "oops\n",
                  exitCode = 1,
                  graphDump = "@1{}\n",
                  dataDump = Just "1.data: \"x\"\n"
                }
        parseGoldenTest (toStrict (renderGoldenTest golden)) @?= Right golden,
      testCase "round-trips output that ends in the middle of a line" do
        let golden =
              GoldenTest
                { baseGraph = Nothing,
                  template = Nothing,
                  oneShot = False,
                  input = "ls\n",
                  stdOut = "g> ",
                  stdErr = "ge: failed",
                  exitCode = 1,
                  graphDump = "",
                  dataDump = Nothing
                }
        parseGoldenTest (toStrict (renderGoldenTest golden)) @?= Right golden,
      testCase "reads the exit code" $
        (.exitCode)
          <$> parseGoldenTest
            ( wellFormed
                <> "==========exit-code==========\n-11\n"
                <> "==========graph-dump==========\ndump\n"
            )
            @?= Right (-11),
      testCase "leaves out an exit code of 0" $
        renderGoldenTest
          GoldenTest
            { baseGraph = Nothing,
              template = Nothing,
              oneShot = False,
              input = "ls\n",
              stdOut = "",
              stdErr = "",
              exitCode = 0,
              graphDump = "",
              dataDump = Nothing
            }
          @?= "==========input==========\nls\n"
          <> "==========stdout==========\n"
          <> "==========stderr==========\n"
          <> "==========graph-dump==========\n",
      testCase "round-trips a one-shot test" do
        let golden =
              GoldenTest
                { baseGraph = Just "0 -a-> 1\n",
                  template = Just "small",
                  oneShot = True,
                  input = "rm b\n",
                  stdOut = "",
                  stdErr = "oops\n",
                  exitCode = 1,
                  graphDump = "",
                  dataDump = Nothing
                }
        "==========expression@example:small==========\nrm b\n"
          `isInfixOf` toStrict (renderGoldenTest golden)
          @? "the command is not in an expression section"
        parseGoldenTest (toStrict (renderGoldenTest golden)) @?= Right golden,
      rejects "an exit code that is not a number" $
        wellFormed
          <> "==========exit-code==========\none\n"
          <> "==========graph-dump==========\ndump\n",
      rejects "a missing stdout header" $
        "==========input==========\nrn a b\n"
          <> "==========stderr==========\n"
          <> "==========graph-dump==========\n",
      rejects "a misspelled stderr header" $
        "==========input==========\nrn a b\n"
          <> "==========stdout==========\n"
          <> "==========stder==========\n"
          <> "==========graph-dump==========\n",
      rejects "a misspelled data header" $
        wellFormed
          <> "==========graph-dump==========\ndump\n"
          <> "==========dat==========\nd\n",
      rejects "input without any later section" $
        "==========input==========\nrn a b\n",
      rejects "blank input" $
        "==========input==========\n \n"
          <> "==========stdout==========\n"
          <> "==========stderr==========\n"
          <> "==========graph-dump==========\n"
    ]
  where
    wellFormed =
      "==========graph==========\n0 -a-> 1\n"
        <> "==========input==========\nrn a b\n"
        <> "==========stdout==========\nout\n"
        <> "==========stderr==========\n"
    rejects name golden =
      testCase ("rejects " <> name) $
        isLeft (parseGoldenTest golden) @? "parseGoldenTest didn't fail"

-- | What only a SQLite graph does (docs/storage-sync.md), run through @ge@
spec_sqliteGraph :: Spec
spec_sqliteGraph = do
  let inScratch :: (FilePath -> IO a) -> IO a
      inScratch = withSystemTempDirectory "ge-sqlite"
      ge dir arguments = runGe dir arguments ""
      geNew arguments =
        withSystemTempDirectory "ge-data" \dataHome -> do
          environment <- geEnvironment dataHome <$> getEnvironment
          (code, out, err) <-
            readGeProcess $
              proc "ge" arguments
                & setStdin (byteStringInput "")
                & setEnv environment
          pure
            ( case code of ExitSuccess -> 0; ExitFailure c -> c,
              toStrict out,
              toStrict err
            )
  it "creates a SQLite graph with --new --sqlite, and opens it as one" $
    inScratch \scratch -> do
      let dir = scratch </> "new"
      (code, _, err) <- geNew ["--new", "--sqlite", dir, "-e", "mk a/b"]
      (code, err) `shouldBe` (0, "")
      doesPathExist (dir </> "graph.sqlite3") `shouldReturn` True
      -- no node files: the graph is in the database
      filter (".json" `isSuffixOf`) <$> listDirectory dir `shouldReturn` []
      (_, out, _) <- ge dir ["-e", "ls a/b"]
      decodeUtf8 out `shouldSatisfy` (("b" :: Text) `isInfixOf`)
      (_, missing, _) <- ge dir ["-e", "ls a/c"]
      missing `shouldBe` "no targets\n"
  it "refuses --new --sqlite where something is" $ inScratch \scratch -> do
    writeFile (scratch </> "file") ("x" :: ByteString)
    (code, _, err) <- geNew ["--new", "--sqlite", scratch, "-e", "nid"]
    code `shouldBe` 1
    decodeUtf8 err `shouldSatisfy` (("(target-exists)" :: Text) `isInfixOf`)
  it "imports a graph of node files with --import-node-files" $
    inScratch \scratch -> do
      let dir = scratch </> "imported"
      (code, out, err) <-
        geNew ["--import-node-files", "../examples/simple.g", dir, "-e", "ls"]
      (code, err) `shouldBe` (0, "")
      (_, expected, _) <- runGe "../examples/simple.g" ["--dry-run", "-e", "ls"] ""
      lines (decodeUtf8 out :: Text)
        `shouldBe` ( "imported 12 nodes, 11 edges and the data of 1 node from"
                       <> " ../examples/simple.g into the SQLite graph "
                       <> pack dir
                   )
        : lines (decodeUtf8 expected)
  it "says that fsck and fix have nothing to do" $ inScratch \scratch -> do
    let dir = scratch </> "g"
    _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
    ge dir ["-e", "fsck; fix"]
      `shouldReturn` ( 0,
                       "no damage to check for: the graph is stored in SQLite,"
                         <> " where the damage between node files that fsck"
                         <> " looks for can't occur\n"
                         <> "nothing to repair: the graph is stored in SQLite,"
                         <> " where the damage between node files that fix"
                         <> " looks for can't occur\n",
                       ""
                     )
  it "says what a dry run would change, and changes nothing" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
      _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
      (code, out, _) <- ge dir ["--dry-run", "-e", "mk a"]
      code `shouldBe` 0
      decodeUtf8 out
        `shouldSatisfy` ( ("would add the edge @000000000000 -\"a\"-> @" :: Text)
                            `isInfixOf`
                        )
      ge dir ["-e", "ls"] `shouldReturn` (0, "no targets\n", "")
  let -- whether another program can begin to write the graph's database
      -- within a second
      canWrite dir = withSQLiteGraph False dir \g -> do
        executeScript g.connection "PRAGMA busy_timeout = 1000"
        ( executeScript g.connection "BEGIN IMMEDIATE"
            >> executeScript g.connection "ROLLBACK"
            >> pure True
          )
          `catchAny` \_ -> pure False
      geProcess dataHome dir arguments = do
        environment <- geEnvironment dataHome <$> getEnvironment
        pure $ proc "ge" (dir : arguments) & setEnv environment & setStdin nullStream
  it "prints what a command prints after its transaction, holding up no writer" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
      -- what rm --dry-run lists, about 200 KB, fills a pipe that isn't read
      createSQLiteGraph dir
      withSQLiteGraph False dir \g -> withTransaction g Writing id \tx ->
        for_ [1 .. 2000 :: Int] \i ->
          Store.insertEdge tx (Edge nilNID (tshow i <> replicate 100 'l') nilNID)
      _ <- ge dir ["-e", "nid"]
      config <- geProcess scratch dir ["-e", "rm --dry-run *"]
      withProcessWait (config & setStdout createPipe & setStderr nullStream) \p -> do
        -- it has begun to print, and waits for the pipe to be read
        _ <- B.hGetSome (getStdout p) 1
        canWrite dir `shouldReturn` True
        listed <- BL.hGetContents (getStdout p)
        BL.length listed `shouldSatisfy` (> 100000)
        waitExitCode p `shouldReturn` ExitSuccess
  it "lists a path with a URL after its transaction, holding up no writer" $
    inScratch \scratch -> servingHttp "fetched" \port -> do
      let dir = scratch </> "g"
      -- what ls lists, about 300 KB, fills a pipe that isn't read
      createSQLiteGraph dir
      withSQLiteGraph False dir \g -> withTransaction g Writing id \tx ->
        for_ [1 .. 2000 :: Int] \i ->
          Store.insertEdge tx (Edge nilNID (tshow i <> replicate 100 'l') (smallNID i))
      _ <- ge dir ["-e", "nid"]
      let url = "http://127.0.0.1:" <> show port <> "/data"
      config <- geProcess scratch dir ["-e", "ls " <> url <> " + *"]
      withProcessWait (config & setStdout createPipe & setStderr nullStream) \p -> do
        -- it has begun to print, and waits for the pipe to be read
        _ <- B.hGetSome (getStdout p) 1
        canWrite dir `shouldReturn` True
        listed <- BL.hGetContents (getStdout p)
        BL.length listed `shouldSatisfy` (> 200000)
        waitExitCode p `shouldReturn` ExitSuccess
      -- and imported the URL
      (map snd <$> dumpSQLiteData dir) `shouldReturn` ["fetched"]
  it "asks about a dualized graph before a URL's transaction, holding up no writer" $
    inScratch \scratch -> servingHttp "fetched" \port -> do
      let dir = scratch </> "g"
          url = "http://127.0.0.1:" <> show port <> "/data"
      _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
      config <- geProcess scratch dir ["-e", "d; mk x/" <> url]
      withProcessWait
        (config & setStdin createPipe & setStdout createPipe & setStderr nullStream)
        \p -> do
          let untilAsked seen
                | "proceed (y/n): " `B.isInfixOf` seen = pure ()
                | otherwise =
                    B.hGetSome (getStdout p) 4096 >>= \case
                      "" -> expectationFailure ("not asked: " <> show seen)
                      more -> untilAsked (seen <> more)
          untilAsked ""
          canWrite dir `shouldReturn` True
          B.hPut (getStdin p) "y\n" >> hClose (getStdin p)
          waitExitCode p `shouldReturn` ExitSuccess
      (map snd <$> dumpSQLiteData dir) `shouldReturn` ["fetched"]
  it "stores no blob in a dry run, of an import or a URL" $
    inScratch \scratch -> servingHttp "fetched" \port -> do
      let dir = scratch </> "g"
          files = scratch </> "files"
      _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
      createDirectory files
      writeFile (files </> "f") ("file" :: ByteString)
      let url = "http://127.0.0.1:" <> show port <> "/data"
      for_ [":import " <> files, "mk x/" <> url, "ls " <> url] \command -> do
        (code, out, _) <- ge dir ["--dry-run", "-e", command]
        (command, code, decodeUtf8 out)
          `shouldSatisfy` \(_, c, o) -> c == 0 && ("would set the data" :: Text) `isInfixOf` o
      listDirectory (dir </> "blobs") `shouldReturn` []
  it "fetches a URL before the transaction that imports it" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
      _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
      requested <- newEmptyMVar
      respond <- newEmptyMVar
      bracket
        (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol)
        Socket.close
        \server -> do
          Socket.bind server (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
          Socket.listen server 1
          port <- Socket.socketPort server
          let serving = do
                (connection, _) <- Socket.accept server
                flip finally (Socket.close connection) do
                  _ <- Socket.recv connection 4096
                  putMVar requested ()
                  takeMVar respond
                  Socket.sendAll connection $
                    "HTTP/1.1 200 OK\r\nContent-Length: 7\r\n"
                      <> "Connection: close\r\n\r\nfetched"
          withAsync serving \_ -> do
            config <-
              geProcess scratch dir ["-e", "mk x/http://127.0.0.1:" <> show port <> "/data"]
            withProcessWait (config & setStdout nullStream & setStderr nullStream) \p -> do
              -- the server has the request and holds back the answer
              timeout 20000000 (readMVar requested) `shouldReturn` Just ()
              canWrite dir `shouldReturn` True
              putMVar respond ()
              waitExitCode p `shouldReturn` ExitSuccess
      (map snd <$> dumpSQLiteData dir) `shouldReturn` ["fetched"]
  let -- the sync service begins to rebuild the graph from the remote
      maintaining :: Connection -> IO ()
      maintaining connection =
        execute
          connection
          "UPDATE meta SET value = 'rebuilding' WHERE key = 'maintenance'"
          []
      inMaintenance :: ByteString -> Bool
      inMaintenance =
        (("(graph-in-maintenance: rebuilding)" :: Text) `isInfixOf`) . decodeUtf8
      hexes :: [ByteString] -> [FilePath]
      hexes = sort . map (unpack . hashHex . blobHash)
  it "imports files, each content as one blob, and imports them again" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          files = scratch </> "files"
      _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
      createDirectoryIfMissing True (files </> "sub")
      for_ [("a.txt", "one"), ("sub" </> "b.txt", "two"), ("sub" </> "dup.txt", "one")] \(file, content) ->
        writeFile (files </> file) (content :: ByteString)
      ge dir ["-e", ":import " <> files] `shouldReturn` (0, "", "")
      blobFiles dir `shouldReturn` hexes ["one", "two"]
      sort . map snd <$> dumpSQLiteData dir `shouldReturn` ["one", "two"]
      graph <- builderToLazy <$> dumpSQLiteGraph dir
      -- again: the same graph, and no other blob
      ge dir ["-e", ":import " <> files] `shouldReturn` (0, "", "")
      builderToLazy <$> dumpSQLiteGraph dir `shouldReturn` graph
      blobFiles dir `shouldReturn` hexes ["one", "two"]
      (_, listed, _) <- ge dir ["-e", "ls files/sub/*"]
      decodeUtf8 listed
        `shouldSatisfy` \l -> all (`isInfixOf` l) ["b.txt" :: Text, "dup.txt"]
  it "refuses :import while the graph can't be written, before it reads a file" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          files = scratch </> "files"
      _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
      createDirectory files
      writeFile (files </> "f") ("file" :: ByteString)
      -- which it would warn of if it read the directory
      writeFile (files </> "secret") ("secret" :: ByteString)
      setFileMode (files </> "secret") 0o000
      withSQLiteGraph False dir (maintaining . (.connection))
      (code, _, err) <- ge dir ["-e", ":import " <> files]
      (code, inMaintenance err) `shouldBe` (1, True)
      decodeUtf8 err `shouldNotSatisfy` (("(unreadable-files)" :: Text) `isInfixOf`)
      blobFiles dir `shouldReturn` []
  it "leaves the blobs that an :import refused in its transaction stored" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          files = scratch </> "files"
      _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
      createDirectory files
      writeFile (files </> "new") ("new" :: ByteString)
      config <- geProcess scratch dir ["-e", ":import " <> files]
      withSQLiteGraph False dir \g -> do
        executeScript g.connection "BEGIN IMMEDIATE"
        withProcessWait (config & setStdout nullStream & setStderr byteStringOutput) \p -> do
          -- it has stored the blobs and waits for the database, which the
          -- sync service then begins to rebuild
          stored <- eventually (doesFileExist (blobPath dir (blobHash "new")))
          maintaining g.connection
          executeScript g.connection "COMMIT"
          stored `shouldBe` True
          waitExitCode p `shouldReturn` ExitFailure 1
          atomically (getStderr p) >>= (`shouldSatisfy` inMaintenance) . toStrict
      -- another program may have found the blob stored, and refer to it
      -- without looking again; unreferenced, it only takes space
      blobFiles dir `shouldReturn` hexes ["new"]
      dumpSQLiteData dir `shouldReturn` []
  it "stores what at imports from a URL before the transaction that imports it" $
    inScratch \scratch -> servingHttp "fetched" \port -> do
      let dir = scratch </> "g"
          url = "http://127.0.0.1:" <> show port <> "/data"
      _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
      config <- geProcess scratch dir ["-e", "at " <> url <> " nid"]
      withSQLiteGraph False dir \g -> do
        executeScript g.connection "BEGIN IMMEDIATE"
        withProcessWait (config & setStdout nullStream & setStderr nullStream) \p -> do
          -- while another program writes the graph
          stored <- eventually (doesFileExist (blobPath dir (blobHash "fetched")))
          executeScript g.connection "ROLLBACK"
          stored `shouldBe` True
          waitExitCode p `shouldReturn` ExitSuccess
      (map snd <$> dumpSQLiteData dir) `shouldReturn` ["fetched"]
  it "refuses ls and cd of a path with a URL while the graph is maintained, before it fetches" $
    inScratch \scratch -> do
      requests <- newIORef (0 :: Int)
      let answering _ = atomicModifyIORef' requests (\n -> (n + 1, ())) $> "fetched"
      servingHttpWith answering \port -> do
        let dir = scratch </> "g"
            url = "http://127.0.0.1:" <> show port <> "/data"
        _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
        withSQLiteGraph False dir (maintaining . (.connection))
        for_ ["ls " <> url, "cd " <> url] \command -> do
          (code, _, err) <- ge dir ["-e", command]
          (command, code, inMaintenance err) `shouldBe` (command, 1, True)
        readIORef requests `shouldReturn` 0
        dumpSQLiteData dir `shouldReturn` []
        blobFiles dir `shouldReturn` []
  it "warns of a path once when the transaction of a command with URLs runs again" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
      createSQLiteGraph dir
      withSQLiteGraph False dir \g -> withTransaction g Writing id \tx ->
        for_
          [(0, "x", 1), (0, "x", 2), (1, "c", 9), (2, "d", 9), (0, "b", 3), (3, "c", 9), (3, "d", 9)]
          \(a, l, b) -> Store.insertEdge tx (Edge (smallNID a) l (smallNID b))
      _ <- ge dir ["-e", "nid"]
      -- when the second URL is fetched, the blob of the first, stored
      -- already, is gone: the transaction runs again, to store it
      removed <- newIORef False
      let first = blobPath dir (blobHash "first")
          answering request
            | "GET /second " `B.isPrefixOf` request = do
                there <- doesFileExist first
                when there (removeFile first)
                writeIORef removed there
                pure "second"
            | otherwise = pure "first"
      servingHttpWith answering \port -> do
        let url name = "http://127.0.0.1:" <> show port <> "/" <> name
        (code, _, err) <-
          ge dir ["-e", "ls (x/@ & b)/(c & d) ++ " <> url "first" <> " ++ " <> url "second"]
        code `shouldBe` 0
        length (T.breakOnAll "(JoinDoesNothing)" (decodeUtf8 err)) `shouldBe` 1
      readIORef removed `shouldReturn` True
      sort . map snd <$> dumpSQLiteData dir `shouldReturn` ["first", "second"]
  it "reads a graph that the sync service maintains, saying it may be incomplete" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
      -- with none of the system nodes, which opening it doesn't add then
      createSQLiteGraph dir
      withSQLiteGraph False dir \g ->
        execute g.connection "UPDATE meta SET value = 'rebuilding' WHERE key = 'maintenance'" []
      let incomplete =
            "warning: the sync service is rebuilding the graph from the remote,"
              <> " so what is read of it may be incomplete, and changes are"
              <> " refused until it is done (graph-in-maintenance: rebuilding)\n"
      ge dir ["-e", "ls"] `shouldReturn` (0, "no targets\n", incomplete)
      -- once in a run
      ge dir ["-e", "ls; ls"] `shouldReturn` (0, "no targets\nno targets\n", incomplete)
      ge dir ["--dry-run", "-e", "ls"] `shouldReturn` (0, "no targets\n", incomplete)
      (code, _, err) <- ge dir ["-e", "mk a"]
      code `shouldBe` 1
      decodeUtf8 err
        `shouldSatisfy` ( ( "the graph is being rebuilt from the remote; try again shortly"
                              <> " (graph-in-maintenance: rebuilding)" ::
                              Text
                          )
                            `isInfixOf`
                        )
      decodeUtf8 err `shouldNotSatisfy` (("only fsck and fix" :: Text) `isInfixOf`)
      withSQLiteGraph False dir \g ->
        query g.connection "SELECT count(*) FROM node" [] `shouldReturn` [[SQLInteger 0]]
  it "reads while another program writes, and says to try again a write that waited" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
      _ <- geNew ["--new", "--sqlite", dir, "-e", "mk a"]
      withSQLiteGraph False dir \g -> do
        executeScript g.connection "BEGIN IMMEDIATE"
        flip finally (executeScript g.connection "ROLLBACK") do
          (code, out, _) <- ge dir ["-e", "ls"]
          (code, decodeUtf8 out) `shouldSatisfy` \(c, o) -> c == 0 && ("a" :: Text) `isInfixOf` o
          (code', _, err) <- ge dir ["-e", "mk b"]
          code' `shouldBe` 1
          decodeUtf8 err
            `shouldSatisfy` ( ( "the graph's database was in use by another program for"
                                  <> " more than 5 seconds; try again" ::
                                  Text
                              )
                                `isInfixOf`
                            )
          decodeUtf8 err `shouldNotSatisfy` (("only fsck and fix" :: Text) `isInfixOf`)
  it "edits a node's data with vi, through a copy" $ inScratch \scratch -> do
    let dir = scratch </> "g"
    _ <- geNew ["--new", "--sqlite", dir, "-e", "mk a"]
    let editing editor =
          runGeWith [("EDITOR", editor)] dir ["-e", "at a vi"] ""
        dataOfA = do
          (_, out, _) <- ge dir ["-e", ":d"]
          [(_, d)] <-
            filter ((/= nilNID) . fst) <$> dumpSQLiteData dir
          pure (out, d)
    editing "sh -c 'echo hi > $0'" `shouldReturn` (0, "", "")
    snd <$> dataOfA `shouldReturn` "hi\n"
    -- what it saved before it failed stays
    (code, _, _) <- editing "sh -c 'echo again > $0; exit 1'"
    code `shouldBe` 1
    snd <$> dataOfA `shouldReturn` "again\n"
  it "keeps what the editor saved when vi can't set it, and says where" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          dataHome = scratch </> "data"
      _ <- geNew ["--new", "--sqlite", dir, "-e", "mk a"]
      _ <- runGe dir ["-e", "at a vi"] ""
      -- the sync service begins to rebuild the graph while the editor runs
      let editor = scratch </> "editor"
      writeFile editor . encodeUtf8 . unlines $
        [ "#!/bin/sh" :: Text,
          "echo edited > \"$1\"",
          "sqlite3 '" <> pack (dir </> "graph.sqlite3") <> "' \\",
          "  \"UPDATE meta SET value = 'rebuilding' WHERE key = 'maintenance'\""
        ]
      setFileMode editor 0o755
      (code, out, err) <-
        runGeWith
          [("EDITOR", editor), ("XDG_DATA_HOME", dataHome)]
          dir
          ["-e", "at a vi"]
          ""
      (code, out) `shouldBe` (1, "")
      kept <- listDirectory (dataHome </> "ge" </> "unsaved")
      [file] <- pure kept
      readFile (dataHome </> "ge" </> "unsaved" </> file)
        `shouldReturn` ("edited\n" :: ByteString)
      decodeUtf8 err
        `shouldSatisfy` ( ( "(graph-in-maintenance: rebuilding)\nNote: what the"
                              <> " editor saved was not made the data of @" ::
                              Text
                          )
                            `isInfixOf`
                        )
      decodeUtf8 err
        `shouldSatisfy` ( ( "; it is kept in "
                              <> pack (dataHome </> "ge" </> "unsaved" </> file)
                              <> " (vi-edit-kept)"
                          )
                            `isInfixOf`
                        )
      -- and doesn't start the editor while the graph can't be written
      (code', _, err') <-
        runGeWith [("EDITOR", "sh -c 'echo ran > " <> (scratch </> "ran") <> "'")] dir ["-e", "at a vi"] ""
      code' `shouldBe` 1
      decodeUtf8 err'
        `shouldSatisfy` (("(graph-in-maintenance: rebuilding)" :: Text) `isInfixOf`)
      doesPathExist (scratch </> "ran") `shouldReturn` False

-- | The names of the blob files of the SQLite graph in this directory, in
-- order
blobFiles :: FilePath -> IO [FilePath]
blobFiles dir = do
  let blobs = blobsDirectory dir
  parts <- listDirectory blobs
  fmap (sort . concat) . for parts $ \part ->
    doesDirectoryExist (blobs </> part) >>= \case
      True -> listDirectory (blobs </> part)
      -- a temporary file
      False -> pure []

-- | Whether the condition comes to hold within 4 seconds (less than a
-- writer of a SQLite graph waits for another one), looking every 10
-- milliseconds
eventually :: IO Bool -> IO Bool
eventually condition = go (400 :: Int)
  where
    go tries =
      condition >>= \case
        True -> pure True
        False
          | tries <= 0 -> pure False
          | otherwise -> threadDelay 10000 >> go (tries - 1)

-- | Run an action with a web server on 127.0.0.1 that answers every
-- request with the body, given its port
servingHttp :: ByteString -> (Socket.PortNumber -> IO a) -> IO a
servingHttp body = servingHttpWith (const (pure body))

-- | 'servingHttp' with a body for each request, given what was received of
-- it
servingHttpWith ::
  (ByteString -> IO ByteString) -> (Socket.PortNumber -> IO a) -> IO a
servingHttpWith answer action =
  bracket
    (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol)
    Socket.close
    \server -> do
      Socket.bind server (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
      Socket.listen server 5
      port <- Socket.socketPort server
      let serving = forever do
            (connection, _) <- Socket.accept server
            flip finally (Socket.close connection) do
              body <- Socket.recv connection 4096 >>= answer
              Socket.sendAll connection $
                "HTTP/1.1 200 OK\r\nContent-Length: "
                  <> encodeUtf8 (tshow (length body))
                  <> "\r\nConnection: close\r\n\r\n"
                  <> body
      withAsync serving \_ -> action port

-- | What only a synced SQLite graph does (docs/storage-sync.md), run
-- through @ge@
spec_syncedGraph :: Spec
spec_syncedGraph = do
  let inScratch :: (FilePath -> IO a) -> IO a
      inScratch = withSystemTempDirectory "ge-synced"
      ge dir arguments = runGe dir arguments ""
      -- the seqs of the operations that the graph keeps for the sync
      -- service
      operations dir =
        withSQLiteGraph False dir \g ->
          query g.connection "SELECT seq FROM op ORDER BY seq" []
      seqs = map (pure . SQLInteger)
      contains :: Text -> ByteString -> Bool
      contains part = (part `isInfixOf`) . decodeUtf8
      -- a synced graph made with ge, with a node a
      synced scratch = do
        let dir = scratch </> "g"
        (code, out, err) <- ge dir ["--new", "--sqlite", "--enable-sync", "-e", "mk a"]
        code `shouldBe` 0
        out `shouldSatisfy` contains ("the graph at " <> pack dir <> " is synced now")
        pure (dir, err)
  it "switches a graph to synced, and keeps an operation for each change" $
    inScratch \scratch -> do
      (dir, err) <- synced scratch
      err
        `shouldBe` ( "warning: the sync service isn't running, so changes to"
                       <> " this graph aren't uploaded (sync-service-not-running);"
                       <> " none is waiting to be uploaded yet\n"
                   )
      -- one adds the system nodes, and one is mk's
      operations dir `shouldReturn` seqs [1, 2]
      (code, _, err') <- ge dir ["-e", "mk b"]
      (code, err') `shouldSatisfy` \(c, e) -> c == 0 && contains "2 changes are waiting to be uploaded" e
      operations dir `shouldReturn` seqs [1, 2, 3]
      _ <- ge dir ["-e", "ls; mk a"]
      operations dir `shouldReturn` seqs [1, 2, 3]
  it "switches a graph of the import to synced, with all of it in one operation" $
    inScratch \scratch -> do
      let dir = scratch </> "imported"
      (code, out, _) <-
        ge dir ["--import-node-files", "../examples/simple.g", "--enable-sync", "-e", "nid"]
      code `shouldBe` 0
      out
        `shouldSatisfy` contains
          ( "the graph at "
              <> pack dir
              <> " is synced now: the sync service uploads its changes,"
              -- every node but the origin, which every graph has
              <> " starting with 11 nodes, 11 edges and the data of 1 node"
              <> " once it syncs the graph"
          )
      operations dir `shouldReturn` seqs [1]
  it "refuses to switch a graph that is synced, of node files, or in a dry run" $
    inScratch \scratch -> do
      (dir, _) <- synced scratch
      (code, _, err) <- ge dir ["--enable-sync", "-e", "nid"]
      (code, err) `shouldSatisfy` \(c, e) -> c == 1 && contains "(already-synced)" e
      (code', _, err') <- ge (scratch </> "files") ["--new", "--enable-sync", "-e", "nid"]
      (code', err') `shouldSatisfy` \(c, e) -> c == 1 && contains "(not-a-sqlite-graph)" e
      ge dir ["--dry-run", "--enable-sync", "-e", "nid"]
        `shouldReturn` (1, "", "--dry-run doesn't go with --enable-sync, which writes\n")
  it "doesn't warn while the sync service runs" $ inScratch \scratch -> do
    (dir, _) <- synced scratch
    holdingEngineLock dir (ge dir ["-e", "mk b"])
      `shouldReturn` (0, "created 1 new node and 1 new edge\n", "")
  let -- a synced graph made with ge, which then ran the command line (in
      -- the same run, since each run of ge in a test makes the same node
      -- ids), with these variables of the environment
      syncedWith scratch variables commands = do
        let dir = scratch </> "g"
        (code, _, err) <-
          runGeWith
            variables
            dir
            ["--new", "--sqlite", "--enable-sync", "-e", commands]
            ""
        (code, err) `shouldSatisfy` ((== 0) . fst)
        pure dir
      -- the actions of the last operation, and how many there are
      lastOperation dir = withSQLiteGraph False dir \g -> do
        ops <- query g.connection "SELECT bytes FROM op ORDER BY seq" []
        actions <- case lastMay ops of
          Just [SQLBlob bytes]
            | Version1 op <- decodeOperation bytes ->
                pure [a | KnownAction a _ <- op.actions]
          other -> fail ("no last operation: " <> show other)
        pure (length ops, actions)
      operationCount dir = fst <$> lastOperation dir
      edgesIn dir = withSQLiteGraph False dir \g ->
        query g.connection "SELECT DISTINCT s, l, o FROM edge" []
          <&> mapMaybe \case
            [SQLText s, SQLText l, SQLText o] ->
              Just (Edge (unsafeNID s) l (unsafeNID o))
            _ -> Nothing
      -- the node that the edge with the label from the node leads to
      childOf dir parent label =
        edgesIn dir <&> \edges ->
          headEx [e.sink | e <- edges, e.source == parent, e.transition == label]
      incident n = filter \e -> e.source == n || e.sink == n
      set :: (Ord a) => [a] -> Set a
      set = setFromList
      warned :: Int -> ByteString
      warned waiting =
        "warning: the sync service isn't running, so changes to this graph"
          <> " aren't uploaded (sync-service-not-running); "
          <> encodeUtf8 (tshow waiting)
          <> " changes are waiting to be uploaded\n"
  it "writes only what mg changes: the survivor's edges and data stay" $
    inScratch \scratch -> do
      dir <-
        syncedWith
          scratch
          [("EDITOR", "sh -c 'echo kept > $0'")]
          "mk a; mk b; mk a/x; mk b/y; mk a/s; cp a/s b; at a vi"
      a <- childOf dir nilNID "a"
      b <- childOf dir nilNID "b"
      before <- edgesIn dir
      (code, _, err) <- ge dir ["-e", "mg a b"]
      (code, err) `shouldSatisfy` ((== 0) . fst)
      (_, actions) <- lastOperation dir
      let renamed n = if n == b then a else n
          moved e = Edge (renamed e.source) e.transition (renamed e.sink)
          gained =
            set (map moved (incident b before))
              `difference` set (incident a before)
      set [e | AddEdge e <- actions] `shouldBe` gained
      set [e | RemoveEdge e _ <- actions]
        `shouldBe` set (incident b before)
      [n | RemoveNode n _ <- actions] `shouldBe` [b]
      -- and nothing else: no data set, no node added
      length actions `shouldBe` length gained + length (incident b before) + 1
  it "merges nodes whose data isn't on this device, moving it by its hash" $
    inScratch \scratch -> do
      dir <- syncedWith scratch [] "mk a; mk b; text c remote data"
      c <- childOf dir nilNID "c"
      let digest = blobHash "remote data"
      -- c's blob is elsewhere, as when another device wrote it, and no
      -- sync service runs to download it
      renameFile (blobPath dir digest) (scratch </> "elsewhere")
      for_ ["mg a b", "mg a c"] \command -> do
        (code, _, err) <- ge dir ["-e", command]
        (code, err) `shouldSatisfy` ((== 0) . fst)
      (_, actions) <- lastOperation dir
      a <- childOf dir nilNID "a"
      -- a takes c's data, which goes with c
      [(n, d) | SetData n d <- actions]
        `shouldBe` [ (a, Just (digest, fromIntegral (length ("remote data" :: ByteString)))),
                     (c, Nothing)
                   ]
      [n | RemoveNode n _ <- actions] `shouldBe` [c]
  it "imports a URL in the operation of the command that has it" $
    inScratch \scratch -> servingHttp "fetched" \port -> do
      dir <- syncedWith scratch [] "mk a; mk b/c"
      let url = "http://127.0.0.1:" <> show port <> "/data"
      before <- operationCount dir
      (code, _, err) <- ge dir ["-e", "mk a/" <> url]
      (code, err) `shouldSatisfy` ((== 0) . fst)
      (count, actions) <- lastOperation dir
      count `shouldBe` before + 1
      -- the import: the node with the data, which the URL leads to from
      -- the system node of imported URLs
      [imported] <- pure [n | SetData n (Just _) <- actions]
      [e.sink | AddEdge e <- actions, e.transition == pack url]
        `shouldBe` [imported]
      -- a command that fails undoes the import with the rest of it
      (code', _, err') <- ge dir ["-e", "mv b/" <> url <> " nowhere"]
      (code', err') `shouldSatisfy` ((== 1) . fst)
      operationCount dir `shouldReturn` count
      -- and a dry run sees what it would import
      (code'', out, _) <- ge dir ["--dry-run", "-e", "mk b/" <> url]
      code'' `shouldBe` 0
      out `shouldSatisfy` contains "would add the edge"
      operationCount dir `shouldReturn` count
  it "writes nothing to look at a URL that was imported" $
    inScratch \scratch -> servingHttp "fetched" \port -> do
      dir <- syncedWith scratch [] "mk a"
      let url = "http://127.0.0.1:" <> show port <> "/data"
      (code, _, err) <- ge dir ["-e", "mk a/" <> url]
      (code, err) `shouldSatisfy` ((== 0) . fst)
      before <- operationCount dir
      -- and so neither does a rerun of the command that imported it
      for_ ["ls " <> url, "cd " <> url, "mk a/" <> url] \command -> do
        (code', _, err') <- ge dir ["-e", command]
        (command, code', err') `shouldSatisfy` \(_, c, _) -> c == 0
        operationCount dir `shouldReturn` before
  it "runs tag, mg and a command with a URL in two paths, each as one operation" $
    inScratch \scratch -> servingHttp "fetched" \port -> do
      dir <- syncedWith scratch [] "mk a; mk b"
      let url = "http://127.0.0.1:" <> show port <> "/data"
      for_ ["tag t " <> url, "tag u/" <> url <> " " <> url, "mg " <> url <> " b"] \command -> do
        before <- operationCount dir
        (code, _, err) <- ge dir ["-e", command]
        (command, code, err) `shouldSatisfy` \(_, c, _) -> c == 0
        operationCount dir `shouldReturn` before + 1
      -- imported once, and merged with b
      edges <- edgesIn dir
      [imported] <-
        pure [e.sink | e <- edges, e.source == importUrlsNID, e.transition == pack url]
      [e.sink | e <- edges, e.source == nilNID, e.transition == "b"]
        `shouldBe` [imported]
  it "writes only what dedup changes: nothing for a label with one target" $
    inScratch \scratch -> do
      dir <- syncedWith scratch [] "mk d; mk f; cl f d; mk e"
      before <- operationCount dir
      ge dir ["-e", "dedup e"] `shouldReturn` (0, "", warned before)
      operationCount dir `shouldReturn` before
      targets <-
        edgesIn dir <&> \edges ->
          set [e.sink | e <- edges, e.source == nilNID, e.transition == "d"]
      (code, _, _) <- ge dir ["-e", "dedup d"]
      code `shouldBe` 0
      (_, actions) <- lastOperation dir
      length actions `shouldBe` 4
      set [e | RemoveEdge e _ <- actions]
        `shouldBe` mapSet (Edge nilNID "d") (targets :: Set NID)
      set [(e.source, e.transition) | AddEdge e <- actions]
        `shouldBe` set [(nilNID, "d1"), (nilNID, "d2")]
      set [e.sink | AddEdge e <- actions] `shouldBe` targets
  it "writes only what rn and mv change" $ inScratch \scratch -> do
    dir <- syncedWith scratch [] "mk r; mk t; cl t u; mk m/n; mk o"
    t <- childOf dir nilNID "t"
    m <- childOf dir nilNID "m"
    n <- childOf dir m "n"
    o <- childOf dir nilNID "o"
    before <- operationCount dir
    -- a rename or a move to where the edge is changes nothing
    ge dir ["-e", "rn r r; mv m/n m"] `shouldReturn` (0, "", warned before)
    operationCount dir `shouldReturn` before
    -- a rename to an edge that is there only removes the original
    _ <- ge dir ["-e", "rn t u"]
    (_, renamed) <- lastOperation dir
    [e | RemoveEdge e _ <- renamed] `shouldBe` [Edge nilNID "t" t]
    length renamed `shouldBe` 1
    _ <- ge dir ["-e", "mv m/n o"]
    (_, moved) <- lastOperation dir
    [e | RemoveEdge e _ <- moved] `shouldBe` [Edge m "n" n]
    [e | AddEdge e <- moved] `shouldBe` [Edge o "n" n]
    length moved `shouldBe` 2
  it "reads data that isn't on this device through the sync service" $
    inScratch \scratch -> do
      (dir, _) <- synced scratch
      let seen = scratch </> "seen"
          viWith editor = runGeWith [("EDITOR", editor)] dir ["-e", "at a vi"] ""
          digest = blobHash "hi\n"
      _ <- viWith "sh -c 'echo hi > $0'"
      renameFile (blobPath dir digest) (scratch </> "elsewhere")
      -- at once while no sync service runs
      (code, _, err) <- viWith "true"
      (code, err)
        `shouldSatisfy` \(c, e) -> c == 1 && contains "can't download the data of @" e
      err `shouldSatisfy` contains "the sync service isn't running (sync-service-not-running "
      servingBlobs dir (singletonMap digest (Right "hi\n")) $
        viWith ("sh -c 'cat $0 > " <> seen <> "'") `shouldReturn` (0, "", "")
      readFile seen `shouldReturn` ("hi\n" :: ByteString)

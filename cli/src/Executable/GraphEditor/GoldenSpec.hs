module Executable.GraphEditor.GoldenSpec where

import Control.Exception qualified as E
import DAL.DTO (nodeToDTO)
import DAL.DirectoryFormat (legacyNodeDataFile, metadataFile)
import DAL.DumpGraph
import DAL.Serialization (initializeGraph, serializeNodeEx)
import Data.Aeson qualified as Aeson
import Data.Attoparsec.ByteString
import Data.Attoparsec.ByteString.Char8 qualified as Char8
import Data.Attoparsec.Combinator (lookAhead)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as BL
import Data.Text qualified as T
import Data.Unique (hashUnique, newUnique)
import GHC.Clock qualified as Clock
import Graph.SystemNodes.Init (systemEdges)
import Models.Connect
import Models.Edge
import Models.Graph
import Models.NID
import Models.Node (Node, Node' (..), emptyNode)
import MyPrelude hiding (group, second, set, swap)
import System.Directory
  ( Permissions,
    canonicalizePath,
    createDirectory,
    createDirectoryIfMissing,
    createFileLink,
    doesPathExist,
    getPermissions,
    getTemporaryDirectory,
    listDirectory,
    pathIsSymbolicLink,
    removeFile,
    removePathForcibly,
    renameFile,
    setOwnerExecutable,
    setOwnerReadable,
    setOwnerWritable,
    setPermissions,
  )
import System.Environment (getEnvironment)
import System.FileCoordination
import System.FilePath
import System.FilePath.Glob
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Files (fileSize, getFileStatus, setFileSize)
import System.Posix.Signals
  ( sigHUP,
    sigINT,
    sigKILL,
    sigTERM,
    signalProcess,
    signalProcessGroup,
  )
import System.Posix.Temp (mkdtemp)
import System.Process (CmdSpec (..))
import System.Process.Typed
import System.Process.Typed.Internal (ProcessConfig (..))
import Test.Hspec (around_)
import Test.Tasty.Golden
import UnliftIO.Concurrent (threadDelay)
import Utils.Testing hiding (edge)
import Utils.Testing.TempGraph

data GoldenTest = GoldenTest
  { -- | An inline base graph, written as lines @0 -a-> 1@ (edges between
    -- @smallNID@s, node 0 being the origin) and @1 data "text"@ (node
    -- data, as a Haskell string literal); see 'writeBaseGraph' for the
    -- lines that damage the node files
    baseGraph :: Maybe ByteString,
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

pInputHeader :: Parser Bool
pInputHeader =
  (string "input" $> False) <|> (string "expression" $> True) <?> "input header"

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
  oneShot <- pSectionHeader pInputHeader <?> "input header"
  GoldenTest baseGraph oneShot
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
      sectionHeader (if oneShot then "expression" else "input"),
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

-- | Runs `ge` with the input and produces a new `GoldenTest` containing the
-- actual output produced by running it, with what the graph of node files
-- then holds, or why that can't be said (as of a damaged one).
--
-- @ge@ reads and rewrites the history file of the REPL in the user's data
-- directory on every run, so the run gets a data directory of its own.
runGraphEditor :: GoldenTest -> IO (GoldenTest, Either SomeException Contents)
runGraphEditor test = runGraphEditorOn pure test \graph ran -> do
  graphDump <- toStrict . builderToLazy <$> dumpGraph graph
  dataDump <- for test.baseGraph \_ -> do
    files <-
      sort . filter ((== ".data") . takeExtension) <$> listDirectory graph
    concat <$> for files \file -> do
      bytes <- B.readFile (graph </> file)
      pure . encodeUtf8 $ pack file <> ": " <> tshow bytes <> "\n"
  contents <- tryAny (nodeFilesContents graph)
  pure (ran {graphDump, dataDump}, contents)

-- | 'runGraphEditor' for the golden test in this file, made once for the tests
-- that look at it, by the one that asks first: the test of the golden file
-- itself, and the one that compares a SQLite graph with it
-- ('Executable.GraphEditor.SQLiteGraphSpec.test_goldensOnSQLite'). The runs
-- stay in memory, which is about as much as the golden files hold.
nodeFilesRun :: FilePath -> GoldenTest -> IO (GoldenTest, Either SomeException Contents)
nodeFilesRun path = madeOnce nodeFilesRuns path . runGraphEditor

nodeFilesRuns :: Once FilePath (GoldenTest, Either SomeException Contents)
nodeFilesRuns = unsafePerformIO (newMVar mempty)
{-# NOINLINE nodeFilesRuns #-}

-- | What 'madeOnce' has made, or failed to make, for each key
type Once key a = MVar (Map key (MVar (Maybe (Either SomeException a))))

-- | What this makes for the key, made by whoever asks first, while the others
-- wait for it. A failure is everybody's. One that was stopped from outside is
-- made again.
madeOnce :: (Ord key) => Once key a -> key -> IO a -> IO a
madeOnce all' key make = do
  one <- modifyMVar all' \made -> case lookup key made of
    Just one -> pure (made, one)
    Nothing -> newMVar Nothing <&> \one -> (insertMap key one made, one)
  either E.throwIO pure =<< modifyMVar one \case
    Just made -> pure (Just made, made)
    Nothing -> tryAny make <&> \made -> (Just made, made)

-- | Run @ge@ on the test's graph of node files, or on what the first argument
-- makes of it, and look at the graph with what it printed.
runGraphEditorOn ::
  (FilePath -> IO FilePath) -> GoldenTest -> (FilePath -> GoldenTest -> IO a) -> IO a
runGraphEditorOn prepare test@GoldenTest {..} look =
  againIfKilled . withEmptyTempGraph $ \nodeFiles ->
    withSystemTempDirectory "ge-data" $ \dataHome -> do
      for_ baseGraph (writeBaseGraph nodeFiles)
      tmpGraph <- prepare nodeFiles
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
      look tmpGraph $
        test
          { stdOut = toStrict stdOut',
            stdErr = toStrict stdErr',
            exitCode = case exitCode' of
              ExitSuccess -> 0
              ExitFailure code -> code
          }

-- | A run of @ge@ ended by SIGKILL, which no test sends to one that it waits for
data GeKilled = GeKilled
  deriving stock (Show)
  deriving anyclass (Exception)

-- | Run a test again, from its start, if @ge@ was killed in it, and say so. macOS
-- does that to about one in 1,000 processes that read the node files of a graph: its
-- @filecoordinationd@ does it when @ge@ gets the process id that a system extension
-- had earlier. A test in which this happens three times in a row fails. Any other
-- signal is a fault of @ge@ and fails the test at once.
againIfKilled :: IO a -> IO a
againIfKilled test = go (2 :: Int)
  where
    go 0 = test
    go n =
      test `E.catch` \GeKilled -> do
        sayErr "macOS killed ge (SIGKILL), so its test runs again"
        go (n - 1)

-- | 'againIfKilled' for each test
againIfGeIsKilled :: Spec -> Spec
againIfGeIsKilled = around_ againIfKilled

-- | 'waitExitCode' for a run of @ge@ in a test that is 'againIfKilled'
waitForGe :: Process stdin stdout stderr -> IO ExitCode
waitForGe running = waitExitCode running >>= notKilled

notKilled :: ExitCode -> IO ExitCode
notKilled code
  | code == ExitFailure (negate (fromIntegral sigKILL)) = E.throwIO GeKilled
  | otherwise = pure code

-- | The environment that a test runs @ge@ in, given the one of the tests: a
-- data and home directory of its own (the home directory has the sync
-- service's configuration), and an editor that does nothing and succeeds
-- instead of whatever the user has (@vi@ would start it; @VISUAL@, which
-- comes first, is left out).
geEnvironment :: FilePath -> [(String, String)] -> [(String, String)]
geEnvironment dataHome environment =
  [("XDG_DATA_HOME", dataHome), ("HOME", dataHome), ("EDITOR", "true")]
    <> filter ((`notElem` set) . fst) environment
  where
    set = ["XDG_DATA_HOME", "HOME", "EDITOR", "VISUAL"]

-- | 'readProcess' for a run of @ge@: its exit code, stdout and stderr. @ge@
-- runs in a process group of its own, and when this is stopped from outside
-- (by a 'timeout' around it) the whole group is killed first: @ge@ and
-- whatever it started.
--
-- Perl makes the group and then becomes @ge@. With 'setCreateGroup' the process
-- library forks (https://github.com/haskell/process/issues/391), one test at a
-- time, and a fork copies the page tables of the test program, which has several
-- GB after some tests. On GitHub's Linux a test with a single fork took 0.5
-- seconds.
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
      config {pcCmdSpec = inOwnGroup config.pcCmdSpec}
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
  let (code, _, _) = ran
  _ <- notKilled code
  pure ran
  where
    inOwnGroup = \case
      RawCommand program arguments ->
        RawCommand "perl" ("-e" : "setpgrp; exec { $ARGV[0] } @ARGV; die" : program : arguments)
      ShellCommand line -> inOwnGroup (RawCommand "sh" ["-c", line])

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
--
-- Many goldens start from the same graph, so @fix@ and @fsck@ run once for
-- each graph ('repairedGraph'), and each golden runs its commands on a copy of
-- what they left.
mkAdviceTest :: Map ByteString [String] -> IO Repairs -> FilePath -> TestTree
mkAdviceTest sharing repairs path = testCase (takeBaseName path) do
  golden <- either (assertFailure . ((path <> ": ") <>)) pure . parseGoldenTest =<< B.readFile path
  for_ golden.baseGraph \graph -> do
    (root, made) <- repairs
    repaired <- madeOnce made graph (repairedGraph root (findWithDefault [] graph sharing) graph)
    for_ repaired \fixed -> againIfKilled $ withSystemTempDirectory "test.g" \scratch -> do
      let directory = scratch </> "g"
      runProcess_ (proc "cp" ["-Rp", fixed, directory])
      (_, _, err) <-
        if golden.oneShot
          then runGe directory ["-e", unpack (T.strip (decodeUtf8 golden.input))] ""
          else runGe directory [] golden.input
      for_ ["damaged-graph", "unparsable-node-file", "cannot-open-graph", "inconsistent-node-records"] \code ->
        not ((code :: ByteString) `isInfixOf` err)
          @? ("the commands still meet damage after fix: " <> show err)

-- | A directory for the graphs that 'repairedGraph' leaves, with them
type Repairs = (FilePath, Once ByteString (Maybe FilePath))

-- | The graph of node files that the lines of a golden's graph describe, after
-- @fix@ and then @fsck@: where it is, below the directory, or nothing if @fix@
-- said what it did not repair. A failure names the goldens with this graph.
repairedGraph :: FilePath -> [String] -> ByteString -> IO (Maybe FilePath)
repairedGraph root goldens graph = againIfKilled do
  directory <- (root </>) . show . hashUnique <$> newUnique
  createDirectory directory
  initializeGraph directory
  writeBaseGraph directory graph
  let ofGoldens = " (the graph of " <> intercalate ", " goldens <> ")"
  (fixed, fixOut, fixErr) <- runGe directory ["-e", "fix"] ""
  if fixed /= 0
    then do
      ("not repaired:" `isInfixOf` fixOut)
        @? ("fix failed without saying what it didn't repair: " <> show fixErr <> ofGoldens)
      ("damage-not-repaired" `isInfixOf` fixErr)
        @? ("fix failed for another reason: " <> show fixErr <> ofGoldens)
      pure Nothing
    else do
      (checked, fsckOut, fsckErr) <- runGe directory ["-e", "fsck"] ""
      (checked == 0)
        @? ("fsck still finds damage after fix: " <> show (fsckOut, fsckErr) <> ofGoldens)
      pure (Just directory)

-- | In a regex of a path, @^@ and @$@ are the start and the very end of a
-- label, whatever the label holds.
spec_regexAnchors :: Spec
spec_regexAnchors = againIfGeIsKilled do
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
          withEmptyTempGraph \directory -> do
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
spec_dryRun = againIfGeIsKilled do
  it "says what a change would delete, then what it would write, by file name" $
    withEmptyTempGraph \directory -> do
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
    withEmptyTempGraph \directory -> do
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
    withEmptyTempGraph \directory -> do
      writeBaseGraph directory "0 -a-> 1\n"
      before <- directoryAsItIs directory
      (code, out, _) <- runGe directory ["--dry-run", "-e", "mk a/b"] ""
      code `shouldBe` 0
      unpack (decodeUtf8 out)
        `shouldContain` "would create 1 new node and 1 new edge"
      unpack (decodeUtf8 out) `shouldNotContain` "created 1 new node"
      -- and the next command doesn't see it either
      (_, line, _) <- runGe directory ["--dry-run", "-e", "mk a/b ; ls a/b"] ""
      unpack (decodeUtf8 line) `shouldContain` "no targets"
      directoryAsItIs directory `shouldReturn` before
      -- and what it says when it does create them
      (_, out', _) <- runGe directory ["-e", "mk a/b"] ""
      unpack (decodeUtf8 out') `shouldContain` "created 1 new node and 1 new edge"
      -- then the path resolves
      (_, out'', _) <- runGe directory ["-e", "mk a/b"] ""
      unpack (decodeUtf8 out'') `shouldContain` "created 0 new nodes and 0 new edges"
  it "lists the repairs of fix, then says which nodes it would write, and writes nothing" $
    withEmptyTempGraph \directory -> do
      let (a, b, c) = ("@Aaaaaaaaaaaa", "@Baaaaaaaaaaa", "@Caaaaaaaaaaa")
      writeBaseGraph directory . encodeUtf8 . unlines $
        [ a <> " -a-> " <> b,
          a <> " -b-> " <> c <> " !in",
          "missing " <> b
        ]
      before <- directoryAsItIs directory
      (_, out, _) <- runGe directory ["--dry-run", "-e", "fix"] ""
      let (listed, writes) = span (not . isPrefixOf "Would write node: ") (lines (decodeUtf8 out))
          repairs = filter ("- " `isPrefixOf`) listed
      for_ ["rebuild Baaaaaaaaaaa.json", "add the edge " <> a <> " -\"b\"-> " <> c] \repair ->
        repairs `shouldSatisfy` any (repair `isInfixOf`)
      sort (map (T.take 13 . snd . T.breakOn "@") writes) `shouldBe` [a, b]
      directoryAsItIs directory `shouldReturn` before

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
spec_oneDecision = againIfGeIsKilled do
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
          withEmptyTempGraph \directory -> do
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
    for_ [False, True] \dry -> withEmptyTempGraph \directory -> do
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
      for_ [False, True] \dry -> withEmptyTempGraph \directory -> do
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
spec_unusableNodeFiles = againIfGeIsKilled do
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
    let damaged test = withEmptyTempGraph \directory -> do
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
      withEmptyTempGraph \directory -> do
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
    withEmptyTempGraph \directory -> do
      writeBaseGraph directory graph
      renameFile (metadataFile directory n2) (directory </> "elsewhere.json")
      createFileLink (directory </> "elsewhere.json") (metadataFile directory n2)
      (code, _, err) <- ge directory "at b mk x ; ls b/x"
      (code, err) `shouldBe` (0, "")

spec_longLists :: Spec
spec_longLists = againIfGeIsKilled $
  it "cuts the missing nodes of resolve short if there are more than 20" $
    withEmptyTempGraph \directory -> do
      writeBaseGraph directory "0 -a-> 1\n"
      let missing n = do
            let path = intercalate " | " [show (smallNID i) <> "/a" | i <- [101 .. 100 + n]]
            (_, out, _) <- runGe directory ["-e", "resolve " <> path] ""
            let said = lastEx (lines (decodeUtf8 out))
            said `shouldSatisfy` ("nonexistent nodes: " `isPrefixOf`)
            pure (T.count "@" said, "and 1 more" `isSuffixOf` said)
      missing 20 `shouldReturn` (20, False)
      missing 21 `shouldReturn` (20, True)

-- | The size that @mk@ estimates of a path with a @%all(…)@
-- (docs/commands.md, 2.9)
spec_sizeOfAll :: Spec
spec_sizeOfAll = againIfGeIsKilled do
  -- p leads to a node with this many edges, and o back to the origin
  let withMatches n action = withEmptyTempGraph \directory -> do
        writeBaseGraph directory . encodeUtf8 . unlines $
          "0 -o-> 0" : "0 -p-> 1" : ["1 -x" <> tshow i <> "-> " <> tshow (i + 1) | i <- [1 .. n :: Int]]
        action \command -> do
          (_, _, err) <- runGe directory ["-e", command] ""
          pure
            ( "(ExpansionTooLarge)" `B.isInfixOf` err,
              "%all(\"zz\") at line 1" `B.isInfixOf` err
            )
      fits = (False, False)
      tooLarge = (True, False)
      foundNothing = (False, True)
  it "counts a %all(…) as one step before it is looked up" $
    withMatches 1 \mk -> do
      let fork n = "(" <> intercalate " & " ["c" <> show i | i <- [1 .. n :: Int]] <> ")"
      mk ("mk %all(zz)/" <> fork 128) `shouldReturn` foundNothing
      mk ("mk %all(zz)/" <> fork 129) `shouldReturn` tooLarge
  it "counts each match of a %all(…) with the steps before it" do
    for_ [(128, "p", fits), (129, "p", tooLarge), (85, "o/p", fits), (86, "o/p", tooLarge)] \(n, before, expected) ->
      withMatches n \mk ->
        ((n, before),) <$> mk ("mk " <> before <> "/%all(*)") `shouldReturn` ((n, before), expected)
  it "counts a %all(…) after another as one step until that is expanded" $
    for_ [(85, foundNothing), (86, tooLarge)] \(n, expected) ->
      withMatches n \mk ->
        (n,) <$> mk "mk p/%all(*)/%all(zz)" `shouldReturn` (n, expected)

spec_removeDryRun :: Spec
spec_removeDryRun = againIfGeIsKilled do
  let graph = "0 -a-> 1\n0 -b-> 2\n2 -c-> 1\n2 -d-> 2\n"
      -- what a command prints, and that it wrote nothing
      dryRun command = withEmptyTempGraph \directory -> do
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
  it "lists an edge once that several walks end in" $
    -- over a or b, and d forwards and backwards
    for_ [("(a | b/c)/~*", ["0 -\"a\"-> 1", "2 -\"c\"-> 1"]), ("b/(d | d/~d)", ["2 -\"d\"-> 2"])] \(p, edges) -> do
      (code, out, _) <- printed <$> dryRun ("rm --dry-run " <> p)
      let short = T.replace "@00000000000" "" . T.replace "would delete edge " ""
      (code, map short out) `shouldBe` (0, edges)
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
spec_keptFilesOfDeletedNode = againIfGeIsKilled $
  it "lists the kept files that a dry run would delete with a node, and deletes them" $
    withEmptyTempGraph \directory -> do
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
spec_writeFailures = againIfGeIsKilled do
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
    withEmptyTempGraph \directory -> do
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
                           <> ": errno 13)"
                       ]
                     )
        directoryAsItIs directory `shouldReturn` before
      (checked, _, _) <- ge directory "fsck"
      checked `shouldBe` 0
  it "refuses a change that can't create a node file, and writes nothing" $
    withEmptyTempGraph \directory -> do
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
                                  <> ": errno 13)"
                              )
          _ -> expectationFailure ("said " <> err)
        directoryAsItIs directory `shouldReturn` before
  it "says that a node was deleted although its data could not be removed" $
    withEmptyTempGraph \directory -> do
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

spec_unreadableData :: Spec
spec_unreadableData = againIfGeIsKilled do
  let one = smallNID 1
      two = smallNID 2
      -- a graph with data at 1 and 2, or only at 2
      withData ones test = withEmptyTempGraph \directory -> do
        writeBaseGraph directory $
          "0 -a-> 1\n0 -b-> 2\n0 -c-> 3\n"
            <> (if ones then "1 data \"one\"\n" else "")
            <> "2 data \"two\"\n"
        -- the system nodes are there from now on
        _ <- ge directory "nid"
        test directory
      ge = geEditing "false"
      geEditing editor directory command = do
        (code, out, err) <- runGeWith [("EDITOR", editor)] directory ["-e", command] ""
        pure (code, unpack (decodeUtf8 out), unpack (decodeUtf8 err))
      -- the file has no permissions of these while the action runs
      without :: (Permissions -> Permissions) -> FilePath -> IO a -> IO a
      without change path action = do
        was <- getPermissions path
        bracket_ (setPermissions path (change was)) (setPermissions path was) action
      unreadable = without (setOwnerReadable False . setOwnerWritable False)
      readOnly = without (setOwnerWritable False)
      cannotRead path why =
        path <> " is there but cannot be read (unreadable-node-data): " <> why
      noPermission = "there is no permission for it (errno 13)"
      -- an editor that saves by putting a new file in the place of the old
      replacing = "sh -c 'echo new > \"$0.new\"; mv -f \"$0.new\" \"$0\"'"
  describe "changes nothing if data that it needs can't be read" do
    for_
      [ (True, one, "at @000000000001 swd @000000000002"),
        (True, two, "at @000000000001 swd @000000000002"),
        (False, two, "at @000000000001 swd @000000000002"),
        (False, two, "at @000000000002 swd @000000000001"),
        (True, one, "at @000000000001 sd @000000000002"),
        (True, two, "at @000000000001 sd @000000000002"),
        (True, one, "mg a b"),
        (True, two, "mg a b"),
        (False, two, "mg a b"),
        (True, two, "mg --keep a b"),
        (True, one, "mg --keep a b"),
        (True, two, "at @000000000002 vi")
      ]
      \(ones, nid, command) ->
        it (command <> ", " <> show nid <> (if ones then "" else ", no data at 1")) $
          withData ones \directory -> do
            let file = legacyNodeDataFile directory nid
            before <- directoryAsItIs directory
            (code, out, err) <- unreadable file (geEditing replacing directory command)
            directoryAsItIs directory `shouldReturn` before
            (code, out, lines err) `shouldBe` (1, "", [cannotRead file noPermission])
  it "takes a link that leads nowhere for data that can't be read" $
    withData True \directory -> do
      let file = legacyNodeDataFile directory two
      removeFile file
      createFileLink (directory </> "nowhere") file
      (code, _, err) <- ge directory "at @000000000001 swd @000000000002"
      (code, lines err) `shouldBe` (1, [cannotRead file "it leads to a file that isn't there"])
      B.readFile (legacyNodeDataFile directory one) `shouldReturn` "one"
      pathIsSymbolicLink file `shouldReturn` True
  it "swaps no data if one of the two files can't be written" $
    for_ [one, two] \nid -> withData True \directory -> do
      let file = legacyNodeDataFile directory nid
      before <- directoryAsItIs directory
      (code, _, err) <- readOnly file (ge directory "at @000000000001 swd @000000000002")
      directoryAsItIs directory `shouldReturn` before
      code `shouldBe` 1
      err `shouldContain` "(data-not-written)"
      err
        `shouldContain` ("\n- so that no data is lost, the change left these files as they were: 000000000001.data, 000000000002.data\n")
  describe "loses no data if a write fails halfway" do
    -- ge can write no more than a few KB to a file, as on a full disk
    let big = replicate 20000 65
        limited directory command = withSystemTempDirectory "ge-data" \dataHome -> do
          environment <- geEnvironment dataHome <$> getEnvironment
          (code, _, err) <-
            readGeProcess $
              proc "sh" ["-c", "trap '' XFSZ; ulimit -f 8; exec ge \"$0\" -e \"$1\"", directory, command]
                & setStdin nullStream
                & setEnv environment
          pure (code, unpack (decodeUtf8 (toStrict err)))
    it "of a swap" $
      for_ [one, two] \nid -> withData True \directory -> do
        B.writeFile (legacyNodeDataFile directory nid) big
        before <- directoryAsItIs directory
        (code, err) <- limited directory "at @000000000001 swd @000000000002"
        directoryAsItIs directory `shouldReturn` before
        code `shouldBe` ExitFailure 1
        err `shouldContain` "the change left these files as they were: 000000000001.data, 000000000002.data\n"
    it "of a merge" $
      withData True \directory -> do
        let file = legacyNodeDataFile directory one
        B.writeFile file big
        (code, err) <- limited directory "mg c a"
        code `shouldBe` ExitFailure 1
        err `shouldContain` "the change left these files as they were: 000000000001.data\n"
        B.readFile file `shouldReturn` big
        -- and no part of it for data of the node that could not get it
        doesPathExist (legacyNodeDataFile directory (smallNID 3)) `shouldReturn` False
  -- (needs file coordination)
  onMacOS . describe "loses no data while file coordination holds a file back" $ do
    let -- Run the line while this process holds the file; once the line has
        -- changed the graph so, do this, and let go of the file: how it ends
        whileHeld directory file line changed act = do
          held <- newEmptyMVar
          release <- newEmptyMVar
          withAsync
            ( coordinateReading file False defaultReadingOptions \_ ->
                putMVar held () >> takeMVar release
            )
            \holder -> withSystemTempDirectory "ge-data" \dataHome -> do
              takeMVar held
              environment <- geEnvironment dataHome <$> getEnvironment
              withProcessTerm
                ( proc "ge" [directory, "-e", line]
                    & setStdin nullStream
                    & setStdout nullStream
                    & setStderr nullStream
                    & setEnv environment
                )
                \running -> do
                  let waitUntil :: Int -> IO ()
                      waitUntil n =
                        unlessM changed do
                          -- (if the system killed it, the test runs again)
                          getExitCode running >>= traverse_ \code -> do
                            _ <- notKilled code
                            expectationFailure ("ge ended before: " <> show code)
                          when (n == 0) $ expectationFailure "the line changed nothing"
                          threadDelay 10000 >> waitUntil (n - 1)
                  waitUntil 3000 `E.onException` putMVar release ()
                  () <- act running
                  putMVar release ()
                  wait holder
                  waitForGe running
        signalled signals running = for_ signals \signal -> do
          getPid running >>= traverse_ (signalProcess signal)
          -- longer than ge takes to end when it waits for nothing
          threadDelay 800000
        by signal = ExitFailure (negate (fromIntegral signal))
        holds file content = doesPathExist file >>= bool (pure False) ((== content) <$> B.readFile file)
        swap = "at @000000000001 swd @000000000002"
        -- the first is written first, since it grows
        withSwap test = withData True \directory -> do
          let first' = legacyNodeDataFile directory one
              second = legacyNodeDataFile directory two
          B.writeFile first' "1"
          B.writeFile second "the longer one"
          test directory first' second
    for_ [[sigINT], [sigINT, sigINT], [sigTERM], [sigTERM, sigTERM]] \signals ->
      it ("of a swap, at the signals " <> show signals) $
        withSwap \directory first' second -> do
          whileHeld directory second swap (holds first' "the longer one") (signalled signals)
            `shouldReturn` by (headEx signals)
          traverse B.readFile [first', second] `shouldReturn` ["the longer one", "1"]
    for_ [[sigINT, sigINT], [sigTERM], [sigHUP]] \signals ->
      it ("of a merge, at the signals " <> show signals) $
        withData True \directory -> do
          let merged = legacyNodeDataFile directory one
              survivor = legacyNodeDataFile directory (smallNID 3)
              nodeIsGone = not <$> doesPathExist (metadataFile directory one)
          whileHeld directory survivor "mg c a" nodeIsGone (signalled signals)
            `shouldReturn` by (headEx signals)
          B.readFile survivor `shouldReturn` "one"
          doesPathExist merged `shouldReturn` False
    -- it has read both files by then and waits to write the first (a signal that
    -- arrives earlier ends it as well)
    for_ [[sigINT, sigINT], [sigTERM], [sigHUP]] \signals ->
      it ("and ends while nothing is changed yet, at the signals " <> show signals) $
        withSwap \directory first' _ -> do
          before <- directoryAsItIs directory
          whileHeld directory first' swap (threadDelay 2000000 $> True) (signalled signals)
            `shouldReturn` by (headEx signals)
          directoryAsItIs directory `shouldReturn` before
    it "of another program that changes it meanwhile" $
      withSwap \directory first' second -> do
        whileHeld directory second swap (holds first' "the longer one") (\_ -> B.writeFile second "edited")
          `shouldReturn` ExitFailure 1
        traverse B.readFile [first', second] `shouldReturn` ["1", "edited"]
  it "imports nothing if data that the import would replace can't be read" $
    withData False \directory -> withSystemTempDirectory "import" \scratch -> do
      B.writeFile (scratch </> "x") "content"
      (0, _, _) <- ge directory (":i " <> scratch)
      [imported] <-
        filter (`notElem` ["000000000002.data"]) . filter (".data" `isSuffixOf`)
          <$> listDirectory directory
      B.writeFile (scratch </> "y") "more"
      before <- directoryAsItIs directory
      let file = directory </> imported
      (code, _, err) <- unreadable file (ge directory (":i " <> scratch))
      directoryAsItIs directory `shouldReturn` before
      (code, lines err) `shouldBe` (1, [cannotRead file noPermission])
  it "shows the data that it can read, and warns of the rest" $
    withData True \directory -> do
      let file = legacyNodeDataFile directory one
      unreadable file (ge directory "at (a | b) cat")
        `shouldReturn` (0, "two", "warning: " <> cannotRead file noPermission <> "\n")
  it "keeps the origin's data when --new makes the origin's lost file again" $
    withData True \directory -> do
      let file = legacyNodeDataFile directory nilNID
      B.writeFile file "origin"
      removeFile (metadataFile directory nilNID)
      _ <- runGe directory ["--new", "-e", "nid"] ""
      doesPathExist (metadataFile directory nilNID) `shouldReturn` True
      B.readFile file `shouldReturn` "origin"

spec_noGraphDirectory :: Spec
spec_noGraphDirectory = againIfGeIsKilled do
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
spec_importUnreadable = againIfGeIsKilled do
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
    withEmptyTempGraph \graph ->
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
                         <> ": errno 2)\n"
                     )
        directoryAsItIs graph `shouldReturn` before
  it "imports what it can read, and says readably what it skipped" $
    withEmptyTempGraph \graph ->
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
                             <> ": errno 13)",
                           "- deep/inner: there is no permission to read it ("
                             <> (tree </> "deep" </> "inner")
                             <> ": errno 13)",
                           "- sub: there is no permission to read it ("
                             <> (tree </> "sub")
                             <> ": errno 13)"
                         ]
          [] -> expectationFailure "said nothing"
        (_, listed, _) <- ge graph "ls tree/* | tree/deep/*"
        map (headEx . words) (lines (uncoloured listed))
          `shouldMatchList` ["tree/deep", "tree/ok.txt", "tree/deep/y"]
  it "sends no control characters of file names to the terminal" $
    withEmptyTempGraph \graph ->
      withSystemTempDirectory "import" \scratch -> do
        writeBaseGraph graph "0 -a-> 1\n"
        tree <- (</> "tr\ESCee") <$> canonicalizePath scratch
        createDirectory tree
        B.writeFile (tree </> "b\ESC[31ma\nd\t.txt") "text"
        (_, _, err) <- unreadable [tree </> "b\ESC[31ma\nd\t.txt"] $ ge graph (":i " <> tree)
        length (lines err) `shouldBe` 2
        err `shouldContain` "\n- b\65533[31ma\65533d .txt: there is no permission"
        filter (`elem` ("\ESC\t" :: String)) err `shouldBe` ""
  it "reads a ~ at the start of the path as the home directory" $
    withEmptyTempGraph \graph ->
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

spec_importLarge :: Spec
spec_importLarge = againIfGeIsKilled do
  for_ [("node files", []), ("SQLite", ["--sqlite"])] \(kind :: String, creating) ->
    it ("imports files that are larger than its memory, on a graph of " <> kind) $
      withSystemTempDirectory "import" \scratch' -> do
        scratch <- canonicalizePath scratch'
        let graph = scratch </> "g"
            files = scratch </> "files"
            size = 64 * 1024 * 1024
            names = ["a", "b", "c"]
            -- the heap may have fewer bytes than one of the files
            ge arguments = runGeWith [("GHCRTS", "-M48m")] graph arguments ""
            importing arguments = ge (arguments <> ["-e", ":i " <> files])
        (0, _, _) <- runGe graph (["--new", "-e", "nid"] <> creating) ""
        createDirectory files
        for_ names \name -> do
          B.writeFile (files </> name) (encodeUtf8 (pack name))
          -- (sparse, so it takes no space)
          setFileSize (files </> name) (fromIntegral (size :: Int))
        let storedData = do
              paths <- globDir1 (compile "**/*") graph
              sizes <- for paths (fmap fileSize . getFileStatus)
              large <- traverse B.readFile [p | (p, s) <- zip paths sizes, s == fromIntegral size]
              pure (sort (map (B.takeWhile (/= 0)) large))
        (dryCode, _, _) <- importing ["--dry-run"]
        dryCode `shouldBe` 0
        storedData `shouldReturn` []
        -- the second time, all of it is there
        for_ [(), ()] \() -> do
          (code, _, err) <- importing []
          (code, err) `shouldBe` (0, "")
          storedData `shouldReturn` ["a", "b", "c"]
        -- these compare the types of the data, which reads it
        when (kind == "SQLite") do
          let file name = show nilNID <> "/files/" <> name
          (code, _, err) <- ge ["-e", "at files/a {swd " <> file "b" <> "; sd " <> file "c" <> "; split}"]
          (code, err) `shouldBe` (0, "")

spec_readGeProcess :: Spec
spec_readGeProcess = do
  it "runs a test again if ge was killed in it, but not for good" do
    runs <- newIORef (0 :: Int)
    let killedUntil n = againIfKilled do
          run <- atomicModifyIORef' runs \r -> (r + 1, r + 1)
          (code, _, _) <-
            readGeProcess $
              proc "sh" ["-c", if run < n then "kill -9 $$" else "exit 3"] & setStdin nullStream
          pure (run, code)
    killedUntil 3 `shouldReturn` (3, ExitFailure 3)
    writeIORef runs 0
    killedUntil 4 `shouldThrow` \GeKilled -> True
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
spec_editor = againIfGeIsKilled do
  -- each run is given a minute: an editor that waits for input would
  -- otherwise hold the tests forever
  let editing editor = editingWith [("EDITOR", editor)]
      editingWith variables command = withEmptyTempGraph \directory -> do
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
  it "keeps what the editor saved of a node that was deleted meanwhile, and leaves no data without a node" $
    withSystemTempDirectory "ge-unsaved" \home -> withEmptyTempGraph \directory -> do
      writeBaseGraph directory "0 -a-> 2\n"
      let editor = "sh -c 'ge " <> directory <> " -e \"rmnf @000000000002\" && echo hi > $0'"
      (code, _, err) <- runGeWith [("EDITOR", editor), ("XDG_DATA_HOME", home)] directory ["-e", "at @000000000002 vi"] ""
      code `shouldBe` 1
      doesPathExist (directory </> "000000000002.data") `shouldReturn` False
      [folder] <- listDirectory (home </> "ge" </> "unsaved")
      let kept = home </> "ge" </> "unsaved" </> folder </> "000000000002.data"
      B.readFile kept `shouldReturn` "hi\n"
      decodeUtf8 err `shouldSatisfy` ((pack kept <> " (vi-edit-kept)") `isInfixOf`)
  it "says readably that there is no such editor" do
    (ran, dataFile) <- editing "no-such-editor-for-ge" "at @000000000002 vi"
    fmap (\(code, _, err) -> (code, "could not be started" `isInfixOf` decodeUtf8 err)) ran
      `shouldBe` Just (1, True)
    dataFile `shouldBe` Nothing

test_adviceIsTrue :: IO TestTree
test_adviceIsTrue = do
  paths <- globDir1 (compile "*.golden") "test/golden/ge/damaged"
  graphs <- for paths \path -> (takeBaseName path,) . parseGoldenTest <$> B.readFile path
  let sharing =
        foldr
          (\(name, graph) -> insertWith (<>) graph [name])
          mempty
          [(name, graph) | (name, Right GoldenTest {baseGraph = Just graph}) <- graphs]
      begin = do
        root <- getTemporaryDirectory >>= mkdtemp . (</> "ge-repaired")
        (root,) <$> newMVar mempty
  pure . withResource begin (removePathForcibly . fst) $ \repairs ->
    testGroup "fix does what the messages about damage say" $
      map (mkAdviceTest sharing repairs) paths

mkGoldenTest :: FilePath -> TestTree
mkGoldenTest path =
  let testName = takeBaseName path
   in goldenVsStringDiff testName (\ref new -> ["diff", "-u", ref, new]) path do
        (B.readFile path <&> parseGoldenTest) >>= \case
          Right golden -> nodeFilesRun path golden <&> renderGoldenTest . fst
          Left err ->
            error $ path <> ": this golden test is malformed:\n" <> err

inputFiles :: IO [FilePath]
inputFiles = globDir1 (compile "**/*.golden") "test/golden/ge"

test_integration :: IO [TestTree]
test_integration = map mkGoldenTest <$> inputFiles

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
                oneShot = False,
                input = "rn a b\n",
                stdOut = "out\n",
                stdErr = "",
                exitCode = 0,
                graphDump = "dump\n",
                dataDump = Just "d\n"
              },
      testCase "keeps a graph dump without a final newline" $
        (.graphDump)
          <$> parseGoldenTest (wellFormed <> "==========graph-dump==========\ndump")
            @?= Right "dump",
      testCase "round-trips a rendered golden test" do
        let golden =
              GoldenTest
                { baseGraph = Nothing,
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
                  oneShot = True,
                  input = "rm b\n",
                  stdOut = "",
                  stdErr = "oops\n",
                  exitCode = 1,
                  graphDump = "",
                  dataDump = Nothing
                }
        "==========expression==========\nrm b\n"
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

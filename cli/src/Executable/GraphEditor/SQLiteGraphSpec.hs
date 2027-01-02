-- | What only SQLite graphs do, run through @ge@, and the golden tests on them
module Executable.GraphEditor.SQLiteGraphSpec where

import Control.Concurrent (threadDelay)
import Control.Lens.Regex.Text qualified as Regex
import DAL.DumpGraph
import DAL.Log.Blobs
import DAL.Log.Database
import DAL.Log.Labels
import DAL.Log.Operation
import DAL.Log.ReplaySpec (applyStored, logGivesTables, operationBy, storeReceived)
import DAL.Log.Store qualified as Store
import DAL.Log.Wants (asEngine)
import DAL.SQLite.ChangeNotification (listeningForChanges, postChange)
import DAL.SQLite.Database
  ( Connection,
    Hlc (..),
    SQLData (..),
    Tag (..),
    execute,
    executeScript,
    query,
    refuseMissingDatabase,
  )
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as BL
import Data.List qualified as List
import Data.Text qualified as T
import Data.Time.Clock (getCurrentTime, nominalDay)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Effect.IOWrapper.GetTime (interpretTimeAsIO)
import Effectful.Readline (runReadlineNonInteractive)
import Executable.GraphEditor (notOpened, openingOnce)
import Executable.GraphEditor.Completion (withSQLiteGraph)
import Executable.GraphEditor.GoldenSpec
import Graph.AppInterpreters
  ( Env (..),
    filesystemBehaviorSQLite,
    printingErrorsAndWarnings,
    runAppEffects,
  )
import Graph.Command (interpretCommand)
import Graph.SystemNodes (fileExtensionsNID, fileHashesNID, importUrlsNID, memberLabelNID, mimeTypesNID, tagsNID)
import Graph.SystemNodes.Shared
  ( descriptionLabelNID,
    hierarchyLabels,
    labelsNID,
    mergedIntoNID,
    nameLabelNID,
    plainLabelsNID,
    systemNodeNamed,
  )
import Models.Command.Parse (parseCommand)
import Models.Edge
import Models.FileData
import Models.Label
import Models.NID
import MyPrelude hiding (at, first, from, has, index, indexed, is, keys, left, link, second, set, to)
import Network.Socket qualified as Socket
import Network.Socket.ByteString qualified as Socket
import System.Directory
import System.Directory.CreationDate (creationDate)
import System.Directory.ExtendedAttributes (extendedAttributes)
import System.Environment (getEnvironment)
import System.FilePath (takeBaseName, takeDirectory)
import System.Flock
import System.Posix.Files (createLink, createNamedPipe, createSymbolicLink, fileMode, getFileStatus, modificationTimeHiRes, setFileMode, setFileSize)
import System.Posix.IO
  ( FdOption (CloseOnExec, NonBlockingRead),
    OpenFileFlags (..),
    OpenMode (ReadWrite),
    closeFd,
    defaultFileFlags,
    dup,
    fdToHandle,
    fdWrite,
    openFd,
    setFdOption,
  )
import System.Posix.IO qualified as Posix (createPipe)
import System.Posix.Signals qualified as Signals
import System.Posix.Terminal (openPseudoTerminal)
import System.Posix.Types (CPid, Fd)
import System.Process.Typed
import System.Random (getStdRandom, mkStdGen, uniform)
import Utils.Testing hiding (edge, node)

-- | @ge@ on this graph with these arguments, in an environment with these
-- variables: its exit code, stdout and stderr
geWith ::
  [(String, String)] -> FilePath -> [String] -> IO (Int, ByteString, ByteString)
geWith variables dir arguments = runningGe variables (proc "ge" (dir : arguments))

-- | 'geWith', given how to start @ge@
runningGe ::
  [(String, String)] -> ProcessConfig () () () -> IO (Int, ByteString, ByteString)
runningGe variables process =
  withSystemTempDirectory "ge-data" \dataHome -> do
    environment <- geEnvironment dataHome <$> getEnvironment
    (code, out, err) <-
      readGeProcess $
        process
          & setStdin (byteStringInput "")
          & setEnv (variables <> filter ((`notElem` map fst variables) . fst) environment)
    pure
      ( case code of ExitSuccess -> 0; ExitFailure c -> c,
        toStrict out,
        toStrict err
      )

-- | Data that is too long to be anywhere but in a blob
big :: ByteString -> ByteString
big text = text <> replicate 1100 46

withoutColors :: Text -> Text
withoutColors = [Regex.regex|\x1b\[[0-9;]*m|] . Regex.match .~ ""

fetched :: ByteString
fetched = big "fetched"

-- | Do this in one transaction on the graph in this directory, as another program
changing, reading :: FilePath -> (Transaction -> IO a) -> IO a
changing dir action = withLogGraph "ge test" (pure ()) dir \g -> withTransaction g Writing id action
reading dir action = withLogGraph "ge test" (pure ()) dir \g -> withTransaction g Reading id action

-- | Add an edge, creating the plain label for the text if there is none
link :: Transaction -> NID -> Text -> NID -> IO ()
link tx source label sink = do
  (l, _) <- plainLabelFor tx (getStdRandom uniform) label
  Store.insertEdge tx (Edge source l sink)

-- | The data of the nodes that aren't labels or system nodes
dataIn :: FilePath -> IO [(NID, ByteString)]
dataIn dir = mapToList . (.nodeData) <$> sqliteContents dir

-- | What a command did, with the texts of labels
data Did
  = Added (Edge Text)
  | Removed (Edge Text)
  | AddedNode NID
  | RemovedNode NID
  | DataSet NID (Maybe (ByteString, Int64))
  deriving stock (Eq, Show)

-- | What only a SQLite graph does (docs/storage-sync.md), run through @ge@
spec_sqliteGraph :: Spec
spec_sqliteGraph = againIfGeIsKilled do
  let inScratch :: (FilePath -> IO a) -> IO a
      inScratch = withSystemTempDirectory "ge-sqlite"
      ge = geWith []
      geNew = geNewWith []
      geNewWith variables arguments =
        withSystemTempDirectory "ge-data" \dataHome -> do
          environment <- geEnvironment dataHome <$> getEnvironment
          (code, out, err) <-
            readGeProcess $
              proc "ge" arguments
                & setStdin (byteStringInput "")
                & setEnv (variables <> filter ((`notElem` map fst variables) . fst) environment)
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
  it "opens a graph that is there with --new --sqlite, and changes nothing" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          rows = withLogGraph "ge test" (pure ()) dir \g ->
            for ["meta", "change", "edge", "node", "data"] \table ->
              query g.database ("SELECT * FROM " <> table) []
      _ <- geNew ["--new", "--sqlite", dir, "-e", "mk a/b"]
      before <- rows
      (code, out, err) <- geNew ["--new", "--sqlite", dir, "-e", "ls a/b"]
      (code, err) `shouldBe` (0, "")
      out `shouldSatisfy` ("b" `B.isInfixOf`)
      (== before) <$> rows `shouldReturn` True
  -- if two were the same, a merge or a sync would take different things for one
  it "gives every new graph, its device and its nodes ids of their own" $
    inScratch \scratch -> do
      [(ids, nodes), (ids', nodes'), (_, system)] <-
        for [("a", "mk a/b/c/d"), ("b", "mk a/b/c/d"), ("c", "nid")] \(name, command) -> do
          let dir = scratch </> name
          (code, _, err) <- geNew ["--new", "--sqlite", dir, "-e", command]
          (code, err) `shouldBe` (0, "")
          withLogGraph "ge test" (pure ()) dir \g ->
            (,)
              <$> query g.database "SELECT value FROM meta WHERE key IN ('graph_id', 'device_id')" []
              <*> query g.database "SELECT n FROM node ORDER BY n" []
      length (List.nub (ids <> ids')) `shouldBe` 4
      (nodes `List.intersect` nodes') `shouldBe` system
      let digits = concat [unpack n | [SQLText n] <- nodes List.\\ system] :: String
      length (List.nub digits) `shouldSatisfy` (> 20)
  it "adds the system nodes to a graph that lacks them, and says so once" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
      createLogGraph dir
      reading dir (lacksSystemNodes . connection) `shouldReturn` True
      ge dir ["-e", "nid"]
        `shouldReturn` (0, encodeUtf8 (tshow nilNID) <> "\n", "warning: added system nodes that the graph lacked\n")
      reading dir (lacksSystemNodes . connection) `shouldReturn` False
      ge dir ["-e", "nid"] `shouldReturn` (0, encodeUtf8 (tshow nilNID) <> "\n", "")
  it "writes its version and the time zone into every change" $
    inScratch \scratch -> do
      -- what the system says of these zones now, some with daylight saving
      -- time: in January that is Sydney, and in July New York and St. John's
      let zones =
            [ "Asia/Tokyo",
              "America/New_York",
              "America/St_Johns",
              "Asia/Kolkata",
              "Australia/Sydney",
              "Pacific/Kiritimati",
              "UTC"
            ]
          -- zones with seconds, by the rule that TZ can hold instead of a name;
          -- behind UTC, either minute is right
          withSeconds = [("<+0530>-05:30:45", [330]), ("<-0044>00:44:30", [-45, -44])]
          offsetNow zone = do
            environment <- getEnvironment
            out <-
              readProcessStdout_ $
                proc "date" ["+%z"] & setEnv (("TZ", zone) : filter ((/= "TZ") . fst) environment)
            case unpack (decodeUtf8 @Text (toStrict out)) of
              [sign, h, h', m, m', '\n']
                | Just hours <- readMay [h, h'],
                  Just part <- readMay [m, m'] ->
                    pure ((if sign == '-' then negate else id) (60 * hours + part) :: Int)
              other -> fail other
          written dir = reading dir \tx -> do
            numbers <- query (connection tx) "SELECT n FROM change ORDER BY n" []
            for [n | [SQLInteger n] <- numbers] \n ->
              storedOperation (connection tx) n >>= \case
                Just bytes | Valid _ header <- checkOperation bytes -> pure header
                other -> fail (show other)
      offsetNow "Asia/Tokyo" `shouldReturn` 540
      offsetNow "Pacific/Kiritimati" `shouldReturn` 840
      named <- for zones \zone -> (zone,) . pure <$> offsetNow zone
      for_ (zip [1 :: Int ..] (named <> withSeconds)) \(i, (zone, expected)) -> do
        let dir = scratch </> show i
        -- one change adds the system nodes, and one the edge
        (code, _, err) <- geWith [("TZ", zone)] dir ["--new", "--sqlite", "-e", "mk a/b"]
        (code, err) `shouldBe` (0, "")
        headers <- written dir
        length headers `shouldBe` 2
        for_ headers \header -> do
          header.zone `shouldSatisfy` (`elem` expected)
          unpack header.program `shouldSatisfy` \case
            "ge" -> True
            'g' : 'e' : ' ' : version ->
              length digits == 8 && all (`elem` ("0123456789abcdef" :: String)) digits && rest `elem` ["", "+"]
              where
                (digits, rest) = splitAt 8 version
            _ -> False
  it "refuses a graph of a prototype, and leaves it alone" $
    for_ [1 .. 3 :: Int] \version -> inScratch \scratch -> do
      let dir = scratch </> "g"
      createLogGraph dir
      withLogGraph "ge test" (pure ()) dir \g ->
        executeScript g.database ("PRAGMA user_version = " <> tshow version)
      before <- readFile (dir </> "graph.sqlite3") :: IO ByteString
      (code, _, err) <- ge dir ["-e", "mk a"]
      code `shouldBe` 1
      decodeUtf8 err `shouldSatisfy` (("(prototype-database)" :: Text) `isInfixOf`)
      readFile (dir </> "graph.sqlite3") `shouldReturn` before
  describe "ge sync" do
    let geSync variables command = inScratch \scratch -> do
          let environment = ("HOME", scratch) : variables scratch
          (code, out, err) <- geWith environment "sync" command
          pure (scratch, code, decodeUtf8 out :: Text, decodeUtf8 err :: Text)
        script = "#!/bin/sh\necho \"$0|$GREETING|$PWD|$#|$2\"\ncat\necho oops >&2\nexit 7\n"
        program path = do
          createDirectoryIfMissing True (takeDirectory path)
          writeFile path (script :: ByteString)
          setFileMode path 0o755
        linkIn scratch = scratch </> "Library/Application Support/graph-syncd/program"
        turnOn = "open the Nodal app and turn the sync service on in a graph's sync settings\n"
        -- in a directory that has the program, and a link to it if asked for
        -- (no .app: macOS checks one that is new, and that check has hung,
        -- with every process that touched the script)
        inPlace test = inScratch \scratch -> do
          path <- (</> "service/graph-syncd") <$> canonicalizePath scratch
          program path
          createDirectoryIfMissing True (takeDirectory (linkIn scratch))
          () <- test scratch path
          pure ()
        ran path (code, out, err) = do
          (code, err) `shouldBe` (7, "oops\n")
          here <- getCurrentDirectory
          (decodeUtf8 out :: Text) `shouldBe` pack (path <> "|hello|" <> here <> "|3|a b\n")
        arguments = ["status", "a b", ""]
        greeting = ("GREETING", "hello")
    it "runs the program that GRAPH_SYNCD names, or else the link's" $
      inPlace \scratch path -> do
        geWith [greeting, ("HOME", "/none"), ("GRAPH_SYNCD", path)] "sync" arguments >>= ran path
        createFileLink path (linkIn scratch)
        geWith [greeting, ("HOME", scratch)] "sync" arguments >>= ran path
    it "gives the program the name ge sync" $
      -- a script doesn't see it
      geWith [("GRAPH_SYNCD", "/bin/sh")] "sync" ["-c", "echo $0"]
        `shouldReturn` (0, "ge sync\n", "")
    it "says where it looked" do
      (_, code, out, err) <- geSync (const []) ["help"]
      (code, out) `shouldBe` (1, "")
      err
        `shouldBe` "ge sync: the sync service, graph-syncd, isn't installed on this Mac\
                   \ (sync-service-not-found): "
        <> turnOn
      (scratch, code', _, err') <- geSync (\s -> [("GRAPH_SYNCD", s </> "gone")]) ["help"]
      code' `shouldBe` 1
      err'
        `shouldBe` "ge sync: there is no graph-syncd at "
        <> pack (scratch </> "gone")
        <> ", which GRAPH_SYNCD names (sync-service-not-found)\n"
      inPlace \home path -> do
        createFileLink (path <> "-gone") (linkIn home)
        (code'', _, err'') <- geWith [("HOME", home)] "sync" []
        code'' `shouldBe` 1
        decodeUtf8 err''
          `shouldBe` "ge sync: the sync service, graph-syncd, isn't at "
          <> pack (path <> "-gone")
          <> ", where "
          <> pack (linkIn home)
          <> " leads (sync-service-not-found): "
          <> turnOn
      inPlace \_ path -> do
        setFileMode path 0o644
        (code'', _, err'') <- geWith [("GRAPH_SYNCD", path)] "sync" []
        code'' `shouldBe` 1
        decodeUtf8 err'' `shouldSatisfy` (("(sync-service-not-started)" :: Text) `isInfixOf`)
  it "imports node files with --import-node-files, and goes on with the graph" $
    inScratch \scratch -> do
      let (source, dir) = (scratch </> "source.g", scratch </> "g")
      _ <- geNew ["--new", source, "-e", "mk a/b; tag #t b"]
      (code, out, err) <- geNew ["--import-node-files", source, dir, "-e", "ls a/b"]
      code `shouldBe` 0
      decodeUtf8 out `shouldSatisfy` (("b" :: Text) `isInfixOf`)
      decodeUtf8 err `shouldSatisfy` (("imported " :: Text) `isInfixOf`)
      listDirectory scratch >>= (`shouldMatchList` ["source.g", "g", "g.import.txt"])
      for_ [("target-exists", []), ("incompatible-options", ["--dry-run"])] \(refusal, more) -> do
        (failed, _, reason) <- geNew (["--import-node-files", source, dir, "-e", "nid"] <> more)
        failed `shouldBe` 1
        decodeUtf8 reason `shouldSatisfy` (("(" <> refusal <> ")" :: Text) `isInfixOf`)
      -- goes with an import only
      (alone, _, reason) <- geNew [dir, "--cut-future-times", "-e", "nid"]
      (alone, "(incompatible-options)" `B.isInfixOf` reason) `shouldBe` (1, True)
      (cut, _, _) <- geNew ["--import-node-files", source, scratch </> "cut", "--cut-future-times", "-e", "nid"]
      cut `shouldBe` 0
  it "asks at a terminal what it can't import as it is, also while its messages go through tee" $ inScratch \scratch -> do
    let (source, dir, copy) = (scratch </> "s.g", scratch </> "g", scratch </> "copy")
        state = do
          names <- sort <$> listDirectory source
          for names \name -> do
            status <- getFileStatus (source </> name)
            (name,fileMode status,modificationTimeHiRes status,) <$> readFile (source </> name)
    _ <- geNew ["--new", source, "-e", "mk a"]
    writeFile (source </> "000000000000.data") ("text" :: ByteString)
    before <- state
    let importing' script =
          importAtTerminal scratch script . map \act ours pid ->
            either (`Signals.signalProcess` pid) (void . fdWrite ours) act
        withTee = "\"$@\" 2>&1 | tee \"$0\""
        gone (code, said) = do
          code `shouldNotBe` ExitSuccess
          said `shouldSatisfy` ("nothing was imported, and nothing was changed" `B.isInfixOf`)
          listDirectory scratch >>= (`shouldBe` ["s.g"]) . filter (/= "copy")
          state `shouldReturn` before
    -- (that is Ctrl-D)
    for_ [[Right "\EOT"], [Right "\n", Right "\EOT"], [Right "q\n"]] (importing' withTee >=> gone)
    for_ [[Left Signals.sigINT], [Right "\n", Left Signals.sigINT]] (importing' "exec \"$@\" 2>&1" >=> gone)
    -- where nobody sees a question
    for_ ["\"$@\" </dev/null 2>&1", "\"$@\" 2>\"$0\" || { cat \"$0\"; false; }"] \script -> do
      (code, said) <- importing' script []
      (code, "(system-node-data)" `B.isInfixOf` said, "Enter" `B.isInfixOf` said) `shouldBe` (ExitFailure 1, True, False)
    (code, said) <- importing' withTee [Right "\n", Right "\n"]
    code `shouldBe` ExitSuccess
    readFile copy `shouldReturn` said
    said `shouldSatisfy` ("all new nodes are under migrated-nodes, @" `B.isInfixOf`)
    state `shouldReturn` before
    ge dir ["-e", "at migrated-nodes/* cat"] `shouldReturn` (0, "text", "")
  it "asks again if what a question was about differs after a new look" $ inScratch \scratch -> do
    let source = scratch </> "s.g"
        dataOf n = source </> n <> ".data"
        write text = \ours _ -> void (fdWrite ours text)
        enter = write "\n"
        asked said = T.count "(system-node-data)" (decodeUtf8 said)
    _ <- geNew ["--new", source, "-e", "mk a"]
    writeFile (dataOf "000000000000") ("text" :: ByteString)
    -- another case comes up while it waits for the last answer
    let change ours pid = writeFile (dataOf "pbYxBO6fzBQV") ("more" :: ByteString) *> enter ours pid
    (code, said) <- importAtTerminal scratch "\"$@\" 2>&1" [enter, change, enter, enter, enter]
    (code, asked said) `shouldBe` (ExitSuccess, 2)
    said `shouldSatisfy` ("(source-changed)" `B.isInfixOf`)
  it "names the nodes that a repair rebuilt, and files that it doesn't know" $ inScratch \scratch -> do
    let source = scratch </> "s.g"
        long = replicate 200 'x'
        write text = \ours _ -> void (fdWrite ours text)
    _ <- geNew ["--new", source, "-e", "mk a/b/c; mk " <> long <> "/@S00KkOYoVpFu"]
    (_, found, _) <- geNew [source, "-e", "at a/b nid"]
    let lost = takeWhile (/= '\n') (filter (/= '@') (unpack (decodeUtf8 found :: Text)))
    removeFile (source </> lost <> ".json")
    writeFile (source </> "notes.txt") ("" :: ByteString)
    (code, said) <- importAtTerminal scratch "\"$@\" 2>&1" [write "r\n", write "a\n", write "\n", write "\n"]
    code `shouldBe` ExitSuccess
    decodeUtf8 said `shouldSatisfy` \text ->
      all (`isInfixOf` text) ["- repair the damage: ", "1 node rebuilt", "@" <> pack lost, pack long, "1 file that ge doesn't know", "notes.txt" :: Text]
  it "lists every repair of a damaged graph, and the nodes that nothing leads to after it" $ inScratch \scratch -> do
    let source = scratch </> "s.g"
        write text = \ours _ -> void (fdWrite ours text)
    _ <- geNew ["--new", source, "-e", "mk a"]
    writeFile (source </> "zzzzzzzzzzzz.json.unparsable") ("{" :: ByteString)
    writeFile (source </> "yyyyyyyyyyyy.json") ("{" :: ByteString)
    writeFile (source </> "yyyyyyyyyyyy.data") ("text" :: ByteString)
    (code, said) <- importAtTerminal scratch "\"$@\" 2>&1" [write "a\n", write "r\n", write "\n"]
    code `shouldBe` ExitSuccess
    decodeUtf8 said `shouldSatisfy` \text ->
      all (`isInfixOf` text) ["  leave out what is left of the deleted node @zzzzzzzzzzzz", "please look at:", "  @yyyyyyyyyyyy: nothing leads to it" :: Text]
  it "says what looks different after an import, and what a killed one left" $ inScratch \scratch -> do
    -- with a source whose path file(1) would take for an option
    let (source, dir) = (scratch </> "-s.g", scratch </> "g")
        left = [".g.importing1", ".other.sqlite.importing23"]
        -- of a user, or of something else
        others = [".g.importing", "g.importing1", ".g.backing-up1", ".g.importing2x"]
        -- which an import doesn't make
        noDirectories = [".notes.importing2024", ".x.importing7"]
    _ <- geNew ["--new", source, "-e", "mk #book/first/x; mk #book/description"]
    for_ (left <> others) (createDirectory . (scratch </>))
    writeFile (scratch </> ".notes.importing2024") ("" :: ByteString)
    createDirectoryLink "g.importing1" (scratch </> ".x.importing7")
    environment <- getEnvironment
    (code, out, err) <-
      withSystemTempDirectory "ge-data" \dataHome ->
        readGeProcess $
          proc "ge" ["--import-node-files=-s.g", "g", "-e", "at (#book/first & #book/.) nid"]
            & setStdin (byteStringInput "")
            & setWorkingDir scratch
            & setEnv (geEnvironment dataHome environment)
    (code, null out) `shouldBe` (ExitSuccess, False)
    doesPathExist (dir </> "graph.sqlite3") `shouldReturn` True
    decodeUtf8 (toStrict err) `shouldSatisfy` \said ->
      all (`isInfixOf` said) [", 11 edges and", "nothing needs you", "(edges-not-members)", "(unfinished-import)", "details: " :: Text]
    [name | line <- lines (decodeUtf8 (toStrict err)), " is left from an import " `isInfixOf` line, name <- left <> others <> noDirectories, ("/" <> pack name <> " is left") `isInfixOf` line]
      `shouldBe` left
    written <- readFile (dir <> ".import.txt")
    decodeUtf8 written `shouldSatisfy` \text ->
      all (`isInfixOf` text) ["- 1 member edge added where a tag", "-\"description\"-> " :: Text]
    listDirectory scratch >>= (`shouldMatchList` (["-s.g", "g", "g.import.txt"] <> left <> others <> noDirectories))
  -- (ge warns only where these folders are protected)
  onMacOS . it "warns of a new SQLite graph where macOS may sync it or keep the service out" $ inScratch \scratch -> do
    let source = scratch </> "s.g"
        graph = scratch </> "g.sqlite"
        saidFor arguments = do
          (code, _, err) <- geNewWith [("HOME", scratch)] arguments
          (arguments, code) `shouldBe` (arguments, 0)
          pure (decodeUtf8 err :: Text)
        says text said = ((text :: Text) `isInfixOf` said) :: Bool
    _ <- geNew ["--new", source, "-e", "mk a"]
    _ <- geNew ["--new", "--sqlite", graph, "-e", "mk a"]
    for_ [("Documents", True, True), ("Desktop", True, True), ("Downloads", True, False), ("Graphs", False, False)] \(folder, warns, synced) -> do
      let at name = scratch </> folder </> name
      createDirectory (scratch </> folder)
      for_ [["--new", "--sqlite", at "a", "-e", "nid"], ["--import-node-files", source, at "b", "-e", "nid"], ["backup", graph, at "c"]] \arguments -> do
        said <- saidFor arguments
        (arguments, says "(protected-folder)" said, says "iCloud" said) `shouldBe` (arguments, warns, synced)
  it "makes no SQLite graph in iCloud Drive, by any name" $ inScratch \scratch -> do
    let source = scratch </> "s.g"
        graph = scratch </> "g.sqlite"
        drive = scratch </> "Library/Mobile Documents/com~apple~CloudDocs"
        linked = scratch </> "drive"
        refuses arguments = do
          (code, _, err) <- geNewWith [("HOME", scratch)] arguments
          (arguments, code) `shouldBe` (arguments, 1)
          decodeUtf8 err `shouldSatisfy` (("(target-in-icloud)" :: Text) `isInfixOf`)
    _ <- geNew ["--new", source, "-e", "mk a"]
    _ <- geNew ["--new", "--sqlite", graph, "-e", "mk a"]
    createDirectoryIfMissing True (drive </> "empty")
    createDirectoryLink drive linked
    createDirectoryLink (drive </> "empty") (scratch </> "empty")
    for_ [drive </> "g", linked </> "g"] \dir -> do
      refuses ["--import-node-files", source, dir, "-e", "nid"]
      refuses ["backup", graph, dir]
      refuses ["--new", "--sqlite", dir, "-e", "nid"]
    for_ [linked </> "missing" </> "g", scratch </> "empty"] \dir ->
      refuses ["--new", "--sqlite", dir, "-e", "nid"]
    listDirectory drive `shouldReturn` ["empty"]
    listDirectory (drive </> "empty") `shouldReturn` []
  it "warns that a graph in a synced folder may not have arrived whole" $ inScratch \scratch -> do
    let drive = scratch </> "Library/Mobile Documents/com~apple~CloudDocs"
        warns source target = do
          (code, _, err) <- geNewWith [("HOME", scratch)] ["--import-node-files", source, scratch </> target, "-e", "nid"]
          code `shouldBe` 0
          pure (("(source-synced)" :: Text) `isInfixOf` decodeUtf8 err)
        other = scratch </> "Library/CloudStorage/Other"
    for_ [drive, other] (createDirectoryIfMissing True)
    createDirectoryLink drive (scratch </> "drive")
    for_ [drive </> "s.g", other </> "s.g", scratch </> "s.g"] \source -> geNew ["--new", source, "-e", "mk a"]
    warns (scratch </> "drive" </> "s.g") "a" `shouldReturn` True
    warns (other </> "s.g") "b" `shouldReturn` True
    warns (scratch </> "s.g") "c" `shouldReturn` False
  -- (elsewhere ge can't tell, see 'isOnLocalDisk')
  onMacOS . it "makes no SQLite graph on a network drive" $ inScratch \scratch -> do
    let source = scratch </> "s.g"
        graph = scratch </> "g.sqlite"
        -- no network drive, but macOS says the same of it (see 'isOnLocalDisk')
        share = "/System/Volumes/Data/home"
        linked = scratch </> "share"
    _ <- geNew ["--new", source, "-e", "mk a"]
    _ <- geNew ["--new", "--sqlite", graph, "-e", "mk a"]
    createDirectoryLink share linked
    for_ [share </> "g", linked </> "g"] \dir ->
      for_ [["--import-node-files", source, dir, "-e", "nid"], ["backup", graph, dir], ["--new", "--sqlite", dir, "-e", "nid"]] \arguments -> do
        (code, _, err) <- geNew arguments
        (arguments, code) `shouldBe` (arguments, 1)
        decodeUtf8 err `shouldSatisfy` (("(target-on-network-drive)" :: Text) `isInfixOf`)
  it "cleans up after an import that is ended by signals, however many" $ inScratch \scratch -> do
    let (source, bin, reached) = (scratch </> "s.g", scratch </> "bin", scratch </> "reached")
    _ <- geNew ["--new", source, "-e", "mk a; mk b"]
    (_, ids, _) <- geNew [source, "-e", "at (a | b) nid"]
    let nodes = [unpack (drop 1 w) | w <- words (decodeUtf8 ids), "@" `isPrefixOf` w]
    length nodes `shouldBe` 2
    for_ nodes \n -> writeFile (source </> (n <> ".data")) (replicate 1000000 46)
    -- a file(1) that says that it was started, and takes a while
    createDirectory bin
    writeFile (bin </> "file") ("#!/bin/sh\ntouch " <> encodeUtf8 (pack (show reached)) <> "\nexec sleep 1\n")
    setFileMode (bin </> "file") 0o755
    path <- fromMaybe "" . List.lookup "PATH" <$> getEnvironment
    before <- listDirectory source
    for_ [Signals.sigINT, Signals.sigTERM, Signals.sigHUP] \signal ->
      withSystemTempDirectory "ge-data" \dataHome -> do
        environment <- geEnvironment dataHome . filter ((/= "PATH") . fst) <$> getEnvironment
        let config =
              proc "ge" ["--import-node-files", source, scratch </> "g", "-e", "nid"]
                & setStdin nullStream
                & setStdout nullStream
                & setStderr nullStream
                & setEnv (("PATH", bin <> ":" <> path) : environment)
        withProcessTerm config \p -> do
          Just pid <- getPid p
          let waitFor condition =
                condition >>= \is -> unless is do
                  traverse_ notKilled =<< getExitCode p
                  threadDelay 1000
                  waitFor condition
              -- so that they arrive during all of the end
              signalling =
                getExitCode p >>= \case
                  Just code -> pure code
                  Nothing -> do
                    void . tryAny $ Signals.signalProcess signal pid
                    threadDelay 1000
                    signalling
          timeout 60000000 (waitFor (doesPathExist reached)) `shouldReturn` Just ()
          timeout 60000000 signalling `shouldReturn` Just (ExitFailure (negate (fromIntegral signal)))
        removeFile reached
        listDirectory scratch >>= (`shouldMatchList` ["s.g", "bin"])
    listDirectory source >>= (`shouldMatchList` before)
  -- (ge reads extended attributes only there)
  onMacOS . it "names the data files with attributes that a user set" $ inScratch \scratch -> do
    let source = scratch </> "s.g"
        dataFile n = source </> (unpack (drop 1 n) <> ".data")
        set n name = runProcess_ (proc "/usr/bin/xattr" ["-w", name, "x", dataFile n])
    _ <- geNew ["--new", source, "-e", "mk a; mk b; mk c"]
    ids <- for ["a", "b", "c"] \name -> do
      (_, out, _) <- geNew [source, "-e", "at " <> name <> " nid"]
      [n] <- pure ([w | w <- words (decodeUtf8 out), "@" `isPrefixOf` w] :: [Text])
      writeFile (dataFile n) "text" $> n
    [a, b, c] <- pure ids
    for_ [a, b] (`set` "com.apple.metadata:_kMDItemUserTags")
    set b "mine"
    set c "com.apple.metadata:kMDItemWhereFroms"
    before <- traverse (extendedAttributes . dataFile) ids
    (code, _, err) <- geNew ["--import-node-files", source, scratch </> "g", "-e", "nid"]
    code `shouldBe` 0
    traverse (extendedAttributes . dataFile) ids `shouldReturn` before
    let said = lines (decodeUtf8 err)
    take 3 (dropWhile (not . ("(attributes-not-imported)" `isInfixOf`)) said)
      `shouldMatchList` [ "- 2 data files with Finder tags or other attributes, which only the old files keep (attributes-not-imported)",
                          "  " <> a <> ": Finder tags",
                          "  " <> b <> ": Finder tags, mine"
                        ]
  it "leaves out files that it doesn't know, and says what conflict copies are" $ inScratch \scratch -> do
    let source = scratch </> "s.g"
        at name = source </> name
        importing target = geNew ["--import-node-files", source, scratch </> target, "-e", "nid"]
        filesBelow dir =
          listDirectory dir
            >>= fmap concat . traverse \name -> do
              isDirectory <- doesDirectoryExist (dir </> name)
              if isDirectory
                then ((dir </> name, "") :) <$> filesBelow (dir </> name)
                else (\bytes -> [(dir </> name, bytes)]) <$> readFile (dir </> name)
    _ <- geNew ["--new", source, "-e", "mk a; mk b; mk c"]
    [a, b, c] <- for ["a", "b", "c"] \name -> do
      (_, out, _) <- geNew [source, "-e", "at " <> name <> " nid"]
      pure (headEx [unpack n | w <- words (decodeUtf8 out), Just n <- [stripPrefix "@" w]])
    writeFile (at (a <> ".data")) "same"
    writeFile (at (b <> ".data")) "more"
    (0, _, _) <- importing "without"
    copyFile (at (a <> ".json")) (at (a <> " 2.json"))
    for_
      [ (a <> " 2.data", "same"),
        (b <> " 2.data", "less"),
        (b <> " 12.data", "longer"),
        (c <> " 2.data", "only"),
        ("zzzzzzzzzzzz 2.json", "{}")
      ]
      \(name, bytes) -> writeFile (at name) bytes
    createDirectoryIfMissing True (at ".git/refs/heads")
    createDirectory (at "folder")
    let skipped =
          [".DS_Store", ".gitignore", ".git/HEAD", ".git/refs/heads/main", "README.md"]
            <> ["folder/" <> a <> ".data", a <> ".png", a <> ".data.tmp", "notes 2.data"]
    for_ skipped \name -> writeFile (at name) "skipped"
    before <- filesBelow source
    (code, _, err) <- importing "with"
    code `shouldBe` 0
    filesBelow source `shouldReturn` before
    contents <- sqliteContents (scratch </> "without")
    sqliteContents (scratch </> "with") `shouldReturn` contents
    written <- readFile (scratch </> "with.import.txt")
    let about name what = tshow name <> " " <> what
    let said = lines (decodeUtf8 err)
        below title count = take count . drop 1 . dropWhile (/= title)
        sameCopies = "- 2 files that iCloud copied in a conflict, with the same content as the original, so you can delete them"
    -- of these, the number is enough
    (sameCopies `elem` said, filter ("has the same content" `isInfixOf`) said) `shouldBe` (True, [])
    below sameCopies 2 (lines (decodeUtf8 written))
      `shouldMatchList` map
        ("  " <>)
        [ about (a <> " 2.data") ("has the same content as " <> pack a <> ".data"),
          about (a <> " 2.json") ("has the same content as " <> pack a <> ".json")
        ]
    below "- 4 files that iCloud copied in a conflict, not imported" 4 (drop 1 (dropWhile (/= "please look at:") said))
      `shouldMatchList` map
        ("  " <>)
        [ about (b <> " 2.data") ("differs from " <> pack b <> ".data"),
          about (b <> " 12.data") ("differs from " <> pack b <> ".data"),
          about (c <> " 2.data") ("is the only one, since there is no " <> pack c <> ".data"),
          about ("zzzzzzzzzzzz 2.json" :: String) "is the only one, since there is no zzzzzzzzzzzz.json"
        ]
  it "names what a failed import can't remove" $ inScratch \scratch -> do
    let (source, bin, parent) = (scratch </> "s.g", scratch </> "bin", scratch </> "parent")
    _ <- geNew ["--new", source, "-e", "mk a"]
    (_, ids, _) <- geNew [source, "-e", "at a nid"]
    let nodes = [unpack (drop 1 w) | w <- words (decodeUtf8 ids), "@" `isPrefixOf` w]
    for_ nodes \n -> writeFile (source </> (n <> ".data")) "text"
    traverse_ createDirectory [bin, parent]
    -- a file(1) that makes the parent of the new graph read-only
    writeFile (bin </> "file") ("#!/bin/sh\nchmod 555 " <> encodeUtf8 (pack (show parent)) <> "\necho text/plain\n")
    setFileMode (bin </> "file") 0o755
    path <- fromMaybe "" . List.lookup "PATH" <$> getEnvironment
    (code, _, err) <-
      geNewWith [("PATH", bin <> ":" <> path)] ["--import-node-files", source, parent </> "g", "-e", "nid"]
    setFileMode parent 0o755
    [left] <- listDirectory parent
    code `shouldBe` 1
    decodeUtf8 err `shouldSatisfy` \said ->
      all (`isInfixOf` said) [pack (parent </> left) <> " couldn't be removed", "(unfinished-import)", "(import-failed)"]
  it "says that an import is complete if a signal ends it then" $ inScratch \scratch -> do
    let (source, dir) = (scratch </> "s.g", scratch </> "g")
    _ <- geNew ["--new", source, "-e", "mk a"]
    for_ [Signals.sigINT, Signals.sigTERM, Signals.sigHUP] \signal ->
      withSystemTempDirectory "ge-data" \dataHome -> do
        environment <- geEnvironment dataHome <$> getEnvironment
        let config =
              proc "ge" ["--import-node-files", source, dir, "-e", "nid"]
                & setStdin nullStream
                & setStdout nullStream
                & setStderr byteStringOutput
                & setEnv environment
        err <- withProcessTerm config \p -> do
          Just pid <- getPid p
          let waitForDir =
                doesPathExist dir >>= \is -> unless is do
                  traverse_ notKilled =<< getExitCode p
                  waitForDir
          timeout 60000000 waitForDir `shouldReturn` Just ()
          void . tryAny $ Signals.signalProcess signal pid
          _ <- waitExitCode p
          atomically (getStderr p)
        decodeUtf8 (toStrict err) `shouldSatisfy` \said ->
          "imported " `isInfixOf` said && not ("EndedBySignal" `isInfixOf` said)
        removePathForcibly dir
  -- (ge reads extended attributes only there)
  onMacOS . it "puts what is too long for the summary of an import into a file" $ inScratch \scratch -> do
    let (source, dir) = (scratch </> "s.g", scratch </> "g")
    let succeeding arguments =
          geNew arguments >>= \(code, out, err) ->
            if code == 0
              then pure out
              else fail (show arguments <> " ended with " <> show code <> ": " <> unpack (decodeUtf8 (out <> err)))
    _ <- succeeding ["--new", source, "-e", intercalate "; " ["mk a" <> show i | i <- [1 .. 20 :: Int]]]
    ids <- succeeding [source, "-e", "at * nid"]
    let datas = [source </> unpack (drop 1 w) <> ".data" | w <- words (decodeUtf8 ids), "@" `isPrefixOf` w]
    length datas `shouldBe` 20
    for_ datas (`writeFile` "text")
    runProcess_ (proc "/usr/bin/xattr" (["-w", "mine", "x"] <> datas))
    let strays = ["zzzzzzzzzz" <> show i <> ".data" | i <- [10 .. 40 :: Int]]
    for_ strays \name -> writeFile (source </> name) "text"
    (code, _, err) <- geNew ["--import-node-files", source, dir, "-e", "nid"]
    code `shouldBe` 0
    let said = lines (decodeUtf8 err)
        attributes = filter (": mine" `isSuffixOf`)
        titles = ["imported ", "please look at:", "- 31 data files of no node", "what changed:", "- 20 data files with Finder tags"]
    -- what the user should look at comes first, with some of the cases
    [title | l <- said, title <- titles, title `isPrefixOf` l] `shouldBe` titles
    [l | l <- said, "  " `isPrefixOf` l] `shouldBe` map (("  " <>) . pack) (take 10 strays) <> ["  and 21 more"]
    written <- lines . decodeUtf8 <$> readFile (dir <> ".import.txt")
    (length (attributes written), filter (`notElem` written) (map (("  " <>) . pack) strays)) `shouldBe` (20, [])
  it "writes each line of what it says at once" $ inScratch \scratch ->
    -- each write to such a socket is read by itself
    bracket (Socket.socketPair Socket.AF_UNIX Socket.Datagram Socket.defaultProtocol) (Socket.close . fst) \(ours, its) -> do
      environment <- geEnvironment scratch <$> getEnvironment
      standardError <- Socket.socketToHandle its WriteMode
      let config =
            proc "ge" [scratch </> "g", "-e", "nid"]
              & setStdin nullStream
              & setStdout nullStream
              & setStderr (useHandleClose standardError)
              & setEnv environment
      -- read while ge runs, which waits where the socket is full, and until it has
      -- ended by itself: to stop it at that moment can fail
      written <- withProcessTerm config \p -> do
        first' <- timeout 60000000 (Socket.recv ours 65536)
        _ <- withAsync (forever (Socket.recv ours 65536)) \_ -> waitExitCode p
        pure first'
      written `shouldSatisfy` maybe False \line ->
        "there is no graph at " `isPrefixOf` line && "\n" `isSuffixOf` line
  it "goes on with an interrupted creation, which is no graph" $ inScratch \scratch -> do
    let dir = scratch </> "g"
        create = geNew ["--new", "--sqlite", dir, "-e", "mk a"]
    createDirectory dir
    writeFile (dir </> "graph.sqlite3") ("" :: ByteString)
    (code, _, err) <- ge dir ["-e", "nid"]
    code `shouldBe` 1
    decodeUtf8 err `shouldSatisfy` (("(no-graph-directory)" :: Text) `isInfixOf`)
    -- not if there is anything else
    writeFile (dir </> "file") ("x" :: ByteString)
    (refused, _, reason) <- create
    refused `shouldBe` 1
    decodeUtf8 reason `shouldSatisfy` \r -> all (`isInfixOf` r) ["(target-exists)" :: Text, ": file"]
    removeFile (dir </> "file")
    -- Finder adds a file of this name, and no directory
    createDirectory (dir </> ".DS_Store")
    (notFinders, _, _) <- create
    notFinders `shouldBe` 1
    removeDirectory (dir </> ".DS_Store")
    writeFile (dir </> ".DS_Store") ("x" :: ByteString)
    (created, _, _) <- create
    created `shouldBe` 0
    (found, out, _) <- ge dir ["-e", "ls a"]
    (found, "a" `B.isInfixOf` out) `shouldBe` (0, True)
  -- GraphKit has the same cases (LogStoreTests.swift)
  it "refuses a graph whose database is gone, and no other directory" $ inScratch \scratch -> do
    let blobName = mconcat (List.replicate 32 "ab") :: FilePath
        blob = "blobs/ab" </> blobName
        make dir files = do
          createDirectory dir
          for_ files \name ->
            if "/" `isSuffixOf` name
              then createDirectoryIfMissing True (dir </> name)
              else do
                createDirectoryIfMissing True (takeDirectory (dir </> name))
                writeFile (dir </> name) ("x" :: ByteString)
        contents dir =
          sort <$> listDirectory dir
            >>= fmap concat . traverse \name -> do
              let path = dir </> name
              isDirectory <- doesDirectoryExist path
              if isDirectory then ((path, "") :) <$> contents path else (\bytes -> [(path, bytes)]) <$> readFile path
        missing =
          [ [blob],
            [blob, ".DS_Store", "notes.json"],
            ["graph.sqlite3-wal", "blobs/"],
            ["graph.sqlite3-shm"],
            ["graph.sqlite3-journal"],
            ["sync.lock"],
            ["long-write.lock"],
            ["waiting-edit.lock"]
          ]
        others =
          [ [],
            [".DS_Store", "notes.json", "x.data"],
            ["blobs/"],
            ["blobs"],
            ["blobs/photo.jpg", "blobs/ab/x", "blobs/cd" </> blobName, "blobs" </> blobName],
            ["blobs/ab" </> mconcat (List.replicate 32 "AB")],
            [blob, "sync.lock", "000000000000.json"],
            [blob, "0daCJjMrQel8.data"],
            [blob, "sync.lock", "graph.sqlite3"]
          ]
    for_ (zip [0 :: Int ..] missing) \(i, files) -> do
      let dir = scratch </> ("missing" <> show i)
      make dir files
      refuseMissingDatabase dir `shouldThrow` \(e :: SomeException) -> "(database-missing)" `isInfixOf` show e
    for_ (zip [0 :: Int ..] others) \(i, files) -> do
      let dir = scratch </> ("other" <> show i)
      make dir files
      refuseMissingDatabase dir
    let dir = scratch </> "missing0"
        new = scratch </> "new"
    before <- contents dir
    for_
      [ [dir, "-e", "ls"],
        [dir, "-e", "fsck"],
        [dir, "-e", "fix"],
        [dir, "--dry-run", "-e", "nid"],
        ["--new", dir, "-e", "nid"],
        ["--new", "--sqlite", dir, "-e", "nid"],
        ["--import-node-files", dir, new],
        ["backup", dir, new]
      ]
      \arguments -> do
        (code, out, err) <- geNew arguments
        (arguments, code, out) `shouldBe` (arguments, 1, "")
        decodeUtf8 err `shouldSatisfy` (("(database-missing)" :: Text) `isInfixOf`)
    contents dir `shouldReturn` before
    doesPathExist new `shouldReturn` False
    -- a new graph of node files beside files of the user
    (code, _, _) <- geNew ["--new", scratch </> "other4", "-e", "nid"]
    code `shouldBe` 0
  it "refuses --new --sqlite where something is" $ inScratch \scratch -> do
    writeFile (scratch </> "file") ("x" :: ByteString)
    (code, _, err) <- geNew ["--new", "--sqlite", scratch, "-e", "nid"]
    code `shouldBe` 1
    decodeUtf8 err `shouldSatisfy` (("(target-exists)" :: Text) `isInfixOf`)
  it "refuses a dry run that would create a SQLite graph" $ inScratch \scratch -> do
    let dir = scratch </> "g"
    (code, _, err) <- geNew ["--new", "--sqlite", "--dry-run", dir, "-e", "mk a"]
    code `shouldBe` 1
    decodeUtf8 err `shouldSatisfy` (("(incompatible-options)" :: Text) `isInfixOf`)
    doesPathExist dir `shouldReturn` False
  it "checks a graph with fsck, and says that fix is for node files" $ inScratch \scratch -> do
    let dir = scratch </> "g"
    _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
    ge dir ["-e", "fsck; fix"]
      `shouldReturn` ( 0,
                       "no damage found in 1 change and 0 files\n"
                         <> "fix repairs nothing here: the graph is stored in SQLite,"
                         <> " and fix is for damage between node files. fsck checks"
                         <> " the graph, and says what helps if it is damaged\n",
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
  it "lists the edges that a node labels among those that rmnf would delete" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
      createLogGraph dir
      changing dir \tx -> do
        ensureSystemNodes tx
        Store.insertEdge tx (Edge (smallNID 1) (smallNID 2) (smallNID 3))
      ge dir ["-e", "rmnf --dry-run @000000000002"]
        `shouldReturn` ( 0,
                         "would delete node @000000000002\n\
                         \would delete edge @000000000001 -\"*@000000000002\"-> @000000000003\n",
                         ""
                       )
  let -- whether another program can begin to write the graph's database
      -- within a second
      canWrite dir = withLogGraph "ge test" (pure ()) dir \g -> do
        executeScript g.database "PRAGMA busy_timeout = 1000"
        ( executeScript g.database "BEGIN IMMEDIATE"
            >> executeScript g.database "ROLLBACK"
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
      createLogGraph dir
      changing dir \tx ->
        for_ [1 .. 2000 :: Int] \i ->
          link tx nilNID (tshow i <> replicate 100 'l') nilNID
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
    inScratch \scratch -> servingHttp fetched \port -> do
      let dir = scratch </> "g"
      -- what ls lists, about 300 KB, fills a pipe that isn't read
      createLogGraph dir
      changing dir \tx ->
        for_ [1 .. 2000 :: Int] \i ->
          link tx nilNID (tshow i <> replicate 100 'l') (smallNID i)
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
      (map snd <$> dataIn dir) `shouldReturn` [fetched]
  it "asks about a dualized graph before a URL's transaction, holding up no writer" $
    inScratch \scratch -> servingHttp fetched \port -> do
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
      (map snd <$> dataIn dir) `shouldReturn` [fetched]
  it "stores no blob in a dry run, of an import or a URL" $
    inScratch \scratch -> servingHttp fetched \port -> do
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
  it "stores the fragment of a URL, and its text in NFC, but fetches it as typed" $
    inScratch \scratch -> do
      asked <- newIORef []
      let answering request = do
            modifyIORef' asked (<> take 1 (drop 1 (words (decodeUtf8 (B.takeWhile (/= 13) request)))))
            pure "fetched"
          dir = scratch </> "g"
      _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
      servingHttpWith answering \port ->
        for_ ["a#b/c", "e\x301"] \rest -> do
          (code, _, err) <- ge dir ["-e", "mk x/http://127.0.0.1:" <> show port <> "/" <> rest]
          (rest, code, err) `shouldBe` (rest, 0, "")
      -- a server gets no fragment
      readIORef asked `shouldReturn` ["/a", "/e%CC%81"]
      contents <- sqliteContents dir
      let labels = [e.transition | e <- toList contents.edges]
      filter (`notElem` labels) ["a#b/c", "\xe9"] `shouldBe` []
  it "fetches a URL and labels its edge exactly as it was typed, in both stores" $
    inScratch \scratch -> do
      asked <- newIORef []
      let answering request = do
            modifyIORef' asked (<> take 1 (drop 1 (words (decodeUtf8 (B.takeWhile (/= 13) request)))))
            pure (encodeUtf8 (tshow (B.length request)))
      servingHttpWith answering \port ->
        for_ [["--new"], ["--new", "--sqlite"]] \options -> do
          writeIORef asked []
          let dir = scratch </> ("g" <> show (length options))
              server host = "http://" <> host <> ":" <> tshow port
              paths = ["/a//b", "/a+b", "/a%2Fb", "/a?q=x%20y", "/a?", "/%c3%a9", "/a/?b=c&b=&d"]
              urls = map (server "127.0.0.1" <>) paths <> [server "LocalHost" <> "/A"]
          _ <- geNew (options <> [dir, "-e", "nid"])
          for_ urls \url -> do
            (code, _, err) <- ge dir ["-e", "mk x/" <> unpack url]
            (url, code, err) `shouldBe` (url, 0, "")
          readIORef asked `shouldReturn` (paths <> ["/A"])
          -- a SQLite graph has them by their domains
          let isSQLite = "--sqlite" `elem` options
          if isSQLite
            then do
              contents <- sqliteContents dir
              let labels = [e.transition | e <- toList contents.edges]
              filter (`notElem` labels) (map (drop 1) paths <> ["A"]) `shouldBe` []
            else do
              (_, out, _) <- ge dir ["-e", "ls " <> show importUrlsNID <> "/*"]
              for_ urls \url ->
                decodeUtf8 out `shouldSatisfy` (tshow url `isInfixOf`)
  it "fetches a URL once for a command line, also after its node was deleted" $
    inScratch \scratch -> do
      asked <- newIORef (0 :: Int)
      let answering _ = atomicModifyIORef' asked (\n -> (n + 1, "fetched"))
      servingHttpWith answering \port ->
        for_ [["--new"], ["--new", "--sqlite"]] \options ->
          for_ ["mk x/URL ; rmnf URL ; mk y/URL", "at URL nid ; rmnf URL ; mk y/URL"] \line ->
            withTempDirectory scratch "graph" \parent -> do
              writeIORef asked 0
              let dir = parent </> "g"
              _ <- geNew (options <> [dir, "-e", "nid"])
              let url = "http://127.0.0.1:" <> tshow port <> "/a"
              (code, _, err) <- ge dir ["-e", unpack (T.replace "URL" url line)]
              (options, line, code, err) `shouldBe` (options, line, 0, "")
              readIORef asked >>= \times -> (options, line, times) `shouldBe` (options, line, 1)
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
                (client, _) <- Socket.accept server
                flip finally (Socket.close client) do
                  _ <- Socket.recv client 4096
                  putMVar requested ()
                  takeMVar respond
                  Socket.sendAll client $
                    "HTTP/1.1 200 OK\r\nContent-Length: "
                      <> encodeUtf8 (tshow (length fetched))
                      <> "\r\n"
                      <> "Connection: close\r\n\r\n"
                      <> fetched
          withAsync serving \_ -> do
            config <-
              geProcess scratch dir ["-e", "mk x/http://127.0.0.1:" <> show port <> "/data"]
            withProcessWait (config & setStdout nullStream & setStderr nullStream) \p -> do
              -- the server has the request and holds back the answer
              timeout 20000000 (readMVar requested) `shouldReturn` Just ()
              canWrite dir `shouldReturn` True
              putMVar respond ()
              waitExitCode p `shouldReturn` ExitSuccess
      (map snd <$> dataIn dir) `shouldReturn` [fetched]
  let -- the sync service begins to rebuild the graph
      maintaining :: Connection -> IO ()
      maintaining conn =
        execute
          conn
          "INSERT INTO meta VALUES ('maintenance', 'rebuilding')"
          []
      inMaintenance :: ByteString -> Bool
      inMaintenance =
        (("(graph-in-maintenance: rebuilding)" :: Text) `isInfixOf`) . decodeUtf8
      hexes :: [ByteString] -> [FilePath]
      hexes = sort . map (unpack . hashHex . contentHash)
  it "imports files, each content as one blob, and imports them again" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          files = scratch </> "files"
      _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
      createDirectoryIfMissing True (files </> "sub")
      for_ [("a.txt", big "one"), ("sub" </> "b.txt", big "two"), ("sub" </> "dup.txt", big "one")] \(file, content) ->
        writeFile (files </> file) (content :: ByteString)
      ge dir ["-e", ":import " <> files] `shouldReturn` (0, "", "")
      blobFiles dir `shouldReturn` hexes [big "one", big "two"]
      sort . map snd <$> dataIn dir `shouldReturn` [big "one", big "two"]
      graph <- sqliteContents dir
      -- again: the same graph, and no other blob
      ge dir ["-e", ":import " <> files] `shouldReturn` (0, "", "")
      sqliteContents dir `shouldReturn` graph
      blobFiles dir `shouldReturn` hexes [big "one", big "two"]
      (_, listed, _) <- ge dir ["-e", "ls files/sub/*"]
      decodeUtf8 listed
        `shouldSatisfy` \l -> all (`isInfixOf` l) ["b.txt" :: Text, "dup.txt"]
  it "gives what :import creates the dates of the files, and finds it by any twin" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          files = scratch </> "files"
      _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
      createDirectoryIfMissing True (files </> "sub")
      writeFile (files </> "sub" </> "a.txt") ("one" :: ByteString)
      -- (macOS moves the creation date back too)
      setModificationTime (files </> "sub" </> "a.txt") (posixSecondsToUTCTime 1.5)
      for_ [1.2345, -1.2345] $ setModificationTime (files </> "sub") . posixSecondsToUTCTime
      folderCreated <- creationDate (files </> "sub")
      created <- creationDate (files </> "sub" </> "a.txt")
      ge dir ["-e", ":import " <> files] `shouldReturn` (0, "", "")
      changing dir \tx -> do
        let conn = connection tx
        [n] <- toList <$> Store.nodesWithContent conn (contentHash "one")
        times <- Store.nodeTimes conn n
        let milliseconds t = floor (utcTimeToPOSIXSeconds t * 1000) :: Int64
        for_ created \t ->
          (milliseconds t, times >>= (.created)) `shouldBe` (1500, Just (Hlc 1500 0))
        -- (without a creation date of the file, both are when it was imported)
        (times >>= (.modified))
          `shouldSatisfy` maybe (==) (const (<)) created (times >>= (.created))
        -- the date at which the file was modified is only in the log
        [[SQLInteger latest]] <- query conn "SELECT max(n) FROM change" []
        actions <- maybe [] operationActions <$> storedOperation conn latest
        [modified | AddNode n' _ modified <- actions, n' == n] `shouldBe` [Just 1500]
        -- the folders have one too, rounded down, also before 1970
        length [() | AddNode _ _ (Just _) <- actions] `shouldBe` 3
        [folder] <- pure [n' | AddNode n' _ (Just (-1235)) <- actions]
        for_ folderCreated \_ ->
          (>>= (.created)) <$> Store.nodeTimes conn folder `shouldReturn` Just (Hlc 1234 0)
        -- twins that come first, as another device makes them
        for_ (zip [1 ..] ["sub", "a.txt"]) \(i, text) -> do
          Store.insertEdge tx (Edge plainLabelsNID (smallNID i) (smallNID i))
          Store.setBytes tx (smallNID i) text
      graph <- reading dir (Store.allNodes . connection)
      ge dir ["-e", ":import " <> files] `shouldReturn` (0, "", "")
      reading dir (Store.allNodes . connection)
        `shouldReturn` graph
  it "lists when nodes were last changed, and with --created when they were created" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          listed options = do
            (code, out, err) <- geWith [("TZ", "UTC")] dir ["-e", "ls " <> options]
            pure (code, map (snd . T.breakOnEnd " @") . lines $ withoutColors (decodeUtf8 out), err)
      _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
      changing dir \tx -> do
        Store.addNode tx (smallNID 1) (Just (Hlc 984564000000 0))
        for_ [("a", 1), ("b", 2)] \(label, i) -> link tx nilNID label (smallNID i)
      let modified = ["000000000001 now", "000000000002 now"]
          old = "000000000001 2001-03-14 10:00"
      for_ ["", "--modified"] \options -> listed options `shouldReturn` (0, modified, "")
      listed "--created" `shouldReturn` (0, [old, "000000000002 now"], "")
      listed "--created --modified"
        `shouldReturn` (0, [old <> "  now", "000000000002 now" <> replicate 15 ' ' <> "now"], "")
  it "lists each time by the offset from UTC of that time" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          -- in UTC, and in New York, before and after both changes of the clocks
          times =
            [ ("2025-03-09 06:59", "2025-03-09 01:59"),
              ("2025-03-09 07:00", "2025-03-09 03:00"),
              ("2025-07-02 04:30", "2025-07-02 00:30"),
              ("2025-11-02 05:59", "2025-11-02 01:59"),
              ("2025-11-02 06:00", "2025-11-02 01:00")
            ]
          parsed = parseTimeOrError True defaultTimeLocale "%Y-%m-%d %H:%M" :: String -> UTCTime
      _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
      changing dir \tx -> for_ (zip [1 ..] times) \(i, (time, _)) -> do
        let wall = floor (utcTimeToPOSIXSeconds (parsed time) * 1000)
        Store.addNode tx (smallNID i) (Just (Hlc wall 0))
        link tx nilNID (tshow i) (smallNID i)
      (code, out, err) <- geWith [("TZ", "America/New_York")] dir ["-e", "ls --created"]
      (code, map (T.takeEnd 16) . lines $ withoutColors (decodeUtf8 out), err)
        `shouldBe` (0, map snd times, "")
  it "imports what it can read of a directory and names the rest, and fails without the directory" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          files = scratch </> "files"
          (secret, locked) = (files </> "secret", files </> "locked")
          contains part = ((part :: Text) `isInfixOf`) . decodeUtf8
      _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
      createDirectoryIfMissing True locked
      for_ [(files </> "a", "one"), (secret, "two"), (locked </> "b", "three")] \(file, content) ->
        writeFile file (content :: ByteString)
      flip finally (setFileMode locked 0o755) do
        for_ [secret, locked] (`setFileMode` 0o000)
        (code, _, err) <- ge dir ["-e", ":import " <> files]
        code `shouldBe` 0
        for_ ["(unreadable-files)", "- secret: ", "- locked: "] \part -> err `shouldSatisfy` contains part
      map snd <$> dataIn dir `shouldReturn` ["one"]
      graph <- sqliteContents dir
      (code, _, err) <- ge dir ["-e", ":import " <> scratch </> "nowhere"]
      (code, contains "(unreadable-directory)" err) `shouldBe` (1, True)
      sqliteContents dir `shouldReturn` graph
  it "names the links that lead nowhere or back, and what is no file, and imports the rest" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          files = scratch </> "files"
          other = scratch </> "other"
          sub = files </> "sub"
      _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
      for_ [sub, other] (createDirectoryIfMissing True)
      for_ [(sub </> "a", "one"), (other </> "b", "two")] \(file, content) ->
        writeFile file (content :: ByteString)
      for_ [("nowhere", "broken"), ("..", "loop"), ("/dev/null", "device"), (other, "linked"), ("a", "same")] \(target, name) ->
        createSymbolicLink target (sub </> name)
      createNamedPipe (sub </> "pipe") 0o644
      (code, _, err) <- ge dir ["-e", ":import " <> files]
      code `shouldBe` 0
      sort (drop 1 (lines (decodeUtf8 err)))
        `shouldBe` [ "- sub/broken: it is a link to what isn't there (broken-link)",
                     "- sub/device: it is neither a file nor a directory (not-a-file)",
                     "- sub/loop: it leads back to a directory that it is in (directory-cycle)",
                     "- sub/pipe: it is neither a file nor a directory (not-a-file)" :: Text
                   ]
      decodeUtf8 err `shouldSatisfy` (("(unreadable-files)" :: Text) `isInfixOf`)
      sort . map snd <$> dataIn dir `shouldReturn` ["one", "two"]
      (_, listed, _) <- ge dir ["-e", "ls files/sub/*"]
      let hasLabel name = ((name :: Text) `isInfixOf`) (decodeUtf8 listed)
      -- (shown when it fails)
      (listed, map hasLabel ["loop", "linked"]) `shouldBe` (listed, [False, True])
  it "keeps the creation time of a node that an :import uses again" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          files = scratch </> "files"
          (sub, a, b) = (files </> "sub", sub </> "a.txt", sub </> "b.txt")
          importing seconds paths = do
            for_ paths \path -> setModificationTime path (posixSecondsToUTCTime seconds)
            ge dir ["-e", ":import " <> files] `shouldReturn` (0, "", "")
          created = reading dir \tx -> do
            let conn = connection tx
            [one] <- toList <$> Store.nodesWithContent conn (contentHash "one")
            nodes <- toList <$> Store.allNodes conn
            (one,) <$> for nodes \n -> (n,) . (>>= (.created)) <$> Store.nodeTimes conn n
      _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
      createDirectoryIfMissing True sub
      writeFile a ("one" :: ByteString)
      importing 2.5 [a, sub, files]
      (one, before) <- created
      -- found by its edge and by its content, for files that are older
      writeFile b ("one" :: ByteString)
      importing 1.5 [a, b, sub, files]
      (one', after) <- created
      one' `shouldBe` one
      [t | t@(n, _) <- after, n `elem` map fst before] `shouldBe` before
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
      withLogGraph "ge test" (pure ()) dir (maintaining . (.database))
      (code, _, err) <- ge dir ["-e", ":import " <> files]
      (code, inMaintenance err) `shouldBe` (1, True)
      decodeUtf8 err `shouldNotSatisfy` (("(unreadable-files)" :: Text) `isInfixOf`)
      blobFiles dir `shouldReturn` []
  it "refuses :import of files above 4 GiB, and names them all, before it reads or stores one" $
    inScratch \scratch' -> do
      scratch <- canonicalizePath scratch'
      let dir = scratch </> "g"
          files = scratch </> "files"
          larges = [files </> "below" </> "large", files </> "large"]
      _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
      createDirectoryIfMissing True (files </> "below")
      writeFile (files </> "f") (big "file")
      -- which it would warn of if it read the directory
      writeFile (files </> "secret") ("secret" :: ByteString)
      setFileMode (files </> "secret") 0o000
      for_ larges \large -> do
        writeFile large ("" :: ByteString)
        -- (sparse, so it takes no space)
        setFileSize large (fromIntegral maximumBlobSize + 1)
      for_ [(files, larges), (files </> "large", [files </> "large"])] \(imported, named) -> do
        (code, out, err) <- ge dir ["-e", ":import " <> imported]
        (imported, code, out) `shouldBe` (imported, 1, "")
        heading : listed <- pure (lines (decodeUtf8 err) :: [Text])
        heading `shouldSatisfy` ("nothing was imported (blob-too-large):" `isSuffixOf`)
        listed `shouldBe` ["- " <> pack large | large <- named]
      blobFiles dir `shouldReturn` []
      dataIn dir `shouldReturn` []
  it "refuses :import of the open graph's own database, by whatever path, before it opens a file" $
    inScratch \scratch' -> do
      scratch <- canonicalizePath scratch'
      let dir = scratch </> "g"
          files = map (("graph.sqlite3" :: FilePath) <>) ["", "-shm", "-wal"]
          within directory = map (directory </>) files
          named name = scratch </> name
      _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
      withLogGraph "ge test" (pure ()) dir \_ -> do
        for_ ["hard", "symbolic"] (createDirectory . named)
        for_ files \file -> do
          createLink (dir </> file) (named "hard" </> file)
          createSymbolicLink (dir </> file) (named "symbolic" </> file)
        createSymbolicLink dir (named "directory")
        createDirectoryIfMissing True (named "around" </> "below")
        createSymbolicLink dir (named "around" </> "below" </> "g")
        let imports =
              [ (dir, within dir),
                (dir </> ".." </> "g", within dir),
                (named "directory", within dir),
                (named "hard", within (named "hard")),
                (named "symbolic", within (named "symbolic")),
                (named "around", within (named "around" </> "below" </> "g"))
              ]
                <> [(file, [file]) | file <- within dir <> within (named "hard")]
                <> [(named "symbolic" </> file, [dir </> file]) | file <- files]
        for_ imports \(imported, refused) -> do
          (code, out, err) <- ge dir ["-e", ":import " <> imported]
          (imported, code, out) `shouldBe` (imported, 1, "")
          heading : listed <- pure (lines (decodeUtf8 err) :: [Text])
          heading `shouldSatisfy` ("so nothing was imported (open-database):" `isSuffixOf`)
          listed `shouldBe` ["- " <> pack file | file <- refused]
      dataIn dir `shouldReturn` []
      -- another graph's is a file like any other
      let other = scratch </> "other"
      _ <- geNew ["--new", "--sqlite", other, "-e", "nid"]
      (code, _, err) <- ge other ["-e", ":import " <> dir]
      (code, err) `shouldBe` (0, "")
  it "keeps the edits of another program after an :import of its own directory" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
      _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
      environment <- geEnvironment scratch <$> getEnvironment
      let config =
            proc "ge" [dir]
              & setEnv environment
              & setStdin createPipe
              & setStdout createPipe
              & setStderr nullStream
      withProcessWait config \p -> do
        let typed line = B.hPut (getStdin p) (line <> "\n") >> hFlush (getStdin p)
            until' text seen
              | text `B.isInfixOf` seen = pure ()
              | otherwise =
                  B.hGetSome (getStdout p) 4096 >>= \case
                    "" -> expectationFailure ("ended before it said " <> show text <> ": " <> show seen)
                    more -> until' text (seen <> more)
        typed (":import " <> encodeUtf8 (pack dir))
        typed "mk first"
        until' "created 1 new node" ""
        -- if ge had no locks now, this would remove the WAL that it goes on using
        (0, _, "") <- ge dir ["-e", "ls"]
        typed "mk second"
        until' "created 1 new node" ""
        (0, _, "") <- ge dir ["-e", "mk third"]
        hClose (getStdin p)
        waitExitCode p `shouldReturn` ExitSuccess
      (code, out, err) <- ge dir ["-e", "ls"]
      (code, err) `shouldBe` (0, "")
      for_ ["first", "second", "third"] \edge ->
        (decodeUtf8 out :: Text) `shouldSatisfy` (edge `isInfixOf`)
  it "leaves the blobs that an :import refused in its transaction stored" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          files = scratch </> "files"
      _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
      createDirectory files
      writeFile (files </> "new") (big "new")
      config <- geProcess scratch dir ["-e", ":import " <> files]
      withLogGraph "ge test" (pure ()) dir \g -> do
        executeScript g.database "BEGIN IMMEDIATE"
        withProcessWait (config & setStdout nullStream & setStderr byteStringOutput) \p -> do
          -- it has stored the blobs and waits for the database, which the
          -- sync service then begins to rebuild
          stored <- eventually (doesFileExist (blobPath dir (contentHash (big "new"))))
          maintaining g.database
          executeScript g.database "COMMIT"
          stored `shouldBe` True
          waitExitCode p `shouldReturn` ExitFailure 1
          atomically (getStderr p) >>= (`shouldSatisfy` inMaintenance) . toStrict
      -- another program may have found the blob stored, and refer to it
      -- without looking again; unreferenced, it only takes space
      blobFiles dir `shouldReturn` hexes [big "new"]
      dataIn dir `shouldReturn` []
  it "stores what at imports from a URL before the transaction that imports it" $
    inScratch \scratch -> servingHttp fetched \port -> do
      let dir = scratch </> "g"
          url = "http://127.0.0.1:" <> show port <> "/data"
      _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
      config <- geProcess scratch dir ["-e", "at " <> url <> " nid"]
      withLogGraph "ge test" (pure ()) dir \g -> do
        executeScript g.database "BEGIN IMMEDIATE"
        withProcessWait (config & setStdout nullStream & setStderr nullStream) \p -> do
          -- while another program writes the graph
          stored <- eventually (doesFileExist (blobPath dir (contentHash fetched)))
          executeScript g.database "ROLLBACK"
          stored `shouldBe` True
          waitExitCode p `shouldReturn` ExitSuccess
      (map snd <$> dataIn dir) `shouldReturn` [fetched]
  it "refuses ls and cd of a path with a URL while the graph is maintained, before it fetches" $
    inScratch \scratch -> do
      requests <- newIORef (0 :: Int)
      let answering _ = atomicModifyIORef' requests (\n -> (n + 1, ())) $> fetched
      servingHttpWith answering \port -> do
        let dir = scratch </> "g"
            url = "http://127.0.0.1:" <> show port <> "/data"
        _ <- geNew ["--new", "--sqlite", dir, "-e", "nid"]
        withLogGraph "ge test" (pure ()) dir (maintaining . (.database))
        for_ ["ls " <> url, "cd " <> url] \command -> do
          (code, _, err) <- ge dir ["-e", command]
          (command, code, inMaintenance err) `shouldBe` (command, 1, True)
        readIORef requests `shouldReturn` 0
        dataIn dir `shouldReturn` []
        blobFiles dir `shouldReturn` []
  it "warns of a path once when the transaction of a command with URLs runs again" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
      createLogGraph dir
      changing dir \tx ->
        for_
          [(0, "x", 1), (0, "x", 2), (1, "c", 9), (2, "d", 9), (0, "b", 3), (3, "c", 9), (3, "d", 9)]
          \(a, l, b) -> link tx (smallNID a) l (smallNID b)
      _ <- ge dir ["-e", "nid"]
      -- when the second URL is fetched, the blob of the first, stored
      -- already, is gone: the transaction runs again, to store it
      removed <- newIORef False
      let first = blobPath dir (contentHash (big "first"))
          answering request
            | "GET /second " `B.isPrefixOf` request = do
                there <- doesFileExist first
                when there (removeFile first)
                writeIORef removed there
                pure (big "second")
            | otherwise = pure (big "first")
      servingHttpWith answering \port -> do
        let url name = "http://127.0.0.1:" <> show port <> "/" <> name
        (code, out, err) <-
          ge dir ["-e", "ls (x/@ & b)/(c & d) ++ " <> url "first" <> " ++ " <> url "second"]
        code `shouldBe` 0
        -- what it lists, too
        let listed = lines (decodeUtf8 out :: Text)
        listed `shouldNotBe` []
        listed `shouldBe` ordNub listed
        length (T.breakOnAll "(JoinDoesNothing)" (decodeUtf8 err)) `shouldBe` 1
      readIORef removed `shouldReturn` True
      sort . map snd <$> dataIn dir `shouldReturn` [big "first", big "second"]
  it "reads a graph that the sync service maintains, saying it may be incomplete" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
      -- with none of the system nodes, which opening it doesn't add then
      createLogGraph dir
      withLogGraph "ge test" (pure ()) dir \g ->
        execute g.database "INSERT INTO meta VALUES ('maintenance', 'rebuilding')" []
      let incomplete =
            "warning: the sync service is rebuilding the graph,"
              <> " so what is read of it may be incomplete, and changes are"
              <> " refused until it is done (graph-in-maintenance: rebuilding)\n"
      ge dir ["-e", "ls"] `shouldReturn` (0, "no targets\n", incomplete)
      -- once in a run
      ge dir ["-e", "ls; ls"] `shouldReturn` (0, "no targets\nno targets\n", incomplete)
      ge dir ["--dry-run", "-e", "ls"] `shouldReturn` (0, "no targets\n", incomplete)
      (code, _, err) <- ge dir ["-e", "mk a"]
      code `shouldBe` 1
      decodeUtf8 err
        `shouldSatisfy` ( ( "the graph is being rebuilt; try again shortly"
                              <> " (graph-in-maintenance: rebuilding)" ::
                              Text
                          )
                            `isInfixOf`
                        )
      decodeUtf8 err `shouldNotSatisfy` (("only fsck and fix" :: Text) `isInfixOf`)
      withLogGraph "ge test" (pure ()) dir \g ->
        query g.database "SELECT count(*) FROM node" [] `shouldReturn` [[SQLInteger 0]]
  it "says how much of the history a new device has read, also when it refuses a change" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          sql statement = withLogGraph "ge test" (pure ()) dir \g -> executeScript g.database statement
          says read' = do
            let incomplete =
                  "warning: this device is still reading the graph's history"
                    <> read'
                    <> ", so what is read of it may be incomplete, and changes are refused until it"
                    <> " is done (graph-in-maintenance: joining)\n"
            ge dir ["-e", "ls"] `shouldReturn` (0, "no targets\n", incomplete)
            (code, _, err) <- ge dir ["-e", "mk a"]
            (code, err)
              `shouldBe` ( 1,
                           incomplete
                             <> "this device is still reading the graph's history"
                             <> read'
                             <> ", and can change it when that is done (graph-in-maintenance: joining)\n"
                         )
      createLogGraph dir
      sql "INSERT INTO meta VALUES ('maintenance', 'joining')"
      -- before the first listing
      says ""
      sql "INSERT INTO sync_state VALUES ('joining_total', 0)"
      says ""
      sql "UPDATE sync_state SET value = 3"
      says " (0% read)"
      sql "INSERT INTO segment (device, first, last, tag) VALUES (x'00', 1, 1, x'00')"
      says " (33% read)"
  it "warns of changes that damage took out of the log, also of a local graph" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          sql statement = withLogGraph "ge test" (pure ()) dir \g -> executeScript g.database statement
          warning helps =
            "warning: damage took changes out of the log. `ge sync rebuild "
              <> encodeUtf8 (pack dir)
              <> "` "
              <> helps
              <> " (log-incomplete)\n"
          opening = (\(_, _, err) -> err) <$> ge dir ["-e", "ls"]
      createLogGraph dir
      ge dir ["-e", "mk a; mk b"] >>= \(code, _, _) -> code `shouldBe` 0
      opening `shouldReturn` ""
      sql "DELETE FROM change WHERE n = (SELECT max(n) FROM change)"
      opening
        `shouldReturn` warning "goes on without them if nothing of them shows in the graph, or says what helps"
      -- as a rebuild notes it
      sql "INSERT INTO meta VALUES ('given_up', 1)"
      opening `shouldReturn` ""
      sql "DELETE FROM meta WHERE key = 'given_up'; UPDATE meta SET value = 'synced' WHERE key = 'mode'"
      opening
        >>= ( `shouldSatisfy`
                (warning "gets back what the bucket has of them, or says what helps" `isSuffixOf`)
            )
  it "refuses a graph that the app removes from this device, also to read it" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          removing =
            "the graph is being removed from this device. The app that does this finishes it, or takes it"
              <> " back, when it starts next (graph-in-maintenance: removing)\n"
      _ <- geNew ["--new", "--sqlite", dir, "-e", "mk a"]
      withLogGraph "ge test" (pure ()) dir \g ->
        execute g.database "INSERT INTO meta VALUES ('maintenance', 'removing')" []
      for_ [["-e", "ls"], ["-e", "mk b"], ["--dry-run", "-e", "mk b"]] \arguments ->
        ge dir arguments `shouldReturn` (1, "", removing)
  it "reads while another program writes, and says to try again a write that waited" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
      _ <- geNew ["--new", "--sqlite", dir, "-e", "mk a"]
      withLogGraph "ge test" (pure ()) dir \g -> do
        executeScript g.database "BEGIN IMMEDIATE"
        flip finally (executeScript g.database "ROLLBACK") do
          (code, out, _) <- ge dir ["-e", "ls"]
          (code, decodeUtf8 out) `shouldSatisfy` \(c, o) -> c == 0 && ("a" :: Text) `isInfixOf` o
          -- (it tries as often as it does in 30 seconds: 'DAL.Log.StoreSpec'
          -- has the number and the time between two)
          (code', _, err) <- ge dir ["--test-only-wait-between-tries", "100", "-e", "mk b"]
          code' `shouldBe` 1
          decodeUtf8 err
            `shouldSatisfy` ( ( "waiting for other changes to the graph to finish being written\n"
                                  <> "the graph's database was in use by another program for"
                                  <> " too long; try again" ::
                                  Text
                              )
                                `isInfixOf`
                            )
          decodeUtf8 err `shouldNotSatisfy` (("only fsck and fix" :: Text) `isInfixOf`)
  it "edits a node's data with vi, through a copy" $ inScratch \scratch -> do
    let dir = scratch </> "g"
    _ <- geNew ["--new", "--sqlite", dir, "-e", "mk a"]
    let editing editor =
          geWith [("EDITOR", editor)] dir ["-e", "at a vi"]
        dataOfA = do
          (_, out, _) <- ge dir ["-e", ":d"]
          [(_, d)] <-
            dataIn dir
          pure (out, d)
    editing "sh -c 'echo hi > $0'" `shouldReturn` (0, "", "")
    snd <$> dataOfA `shouldReturn` "hi\n"
    -- what it saved before it failed stays
    (code, _, _) <- editing "sh -c 'echo again > $0; exit 1'"
    code `shouldBe` 1
    snd <$> dataOfA `shouldReturn` "again\n"
  it "leaves the data when vi's editor removes its file, and says how to delete it" $ inScratch \scratch -> do
    let dir = scratch </> "g"
    _ <- geNew ["--new", "--sqlite", dir, "-e", "text a hello"]
    [(n, "hello")] <- dataIn dir
    let deletion = "at " <> show n <> " sd ^deleted"
    -- (an editor can move its file away and end before it has written the new one)
    for_ [("rm $0", "", 0), ("mv $0 $0~", "", 1), ("mv $0 $0~; exit 3", "(editor-failed: ExitFailure 3)\n", 1)] \(script, failure, remaining) ->
      withTempDirectory scratch "data" \dataHome -> do
        (code, _, err) <- geWith [("EDITOR", "sh -c '" <> script <> "'"), ("XDG_DATA_HOME", dataHome)] dir ["-e", "at a vi"]
        code `shouldBe` 1
        folder <- entryOf (dataHome </> "ge" </> "unsaved")
        decodeUtf8 err
          `shouldSatisfy` ( ( failure
                                <> "Note: the editor's file is missing, so the data of "
                                <> tshow n
                                <> " stays as it was; if the editor left anything, it is in "
                                <> pack folder
                                <> " (vi-files-left); to delete the data, write `"
                                <> pack deletion
                                <> "`\n"
                            )
                              `isSuffixOf`
                          )
        -- also without the mark with which it would go after a day
        length <$> listDirectory folder `shouldReturn` remaining
        map snd <$> dataIn dir `shouldReturn` ["hello"]
    (deleted, _, _) <- ge dir ["-e", deletion]
    deleted `shouldBe` 0
    dataIn dir `shouldReturn` []
  it "says that vi changed nothing, and where its file is" $ inScratch \scratch -> do
    let dir = scratch </> "g"
        dataHome = scratch </> "data"
        vi path editor = geWith [("EDITOR", editor), ("XDG_DATA_HOME", dataHome)] dir ["-e", "at " <> path <> " vi"]
        later = ". If the editor is still open: what it saves to "
    _ <- geNew ["--new", "--sqlite", dir, "-e", "mk b; text a hello"]
    [(n, _)] <- dataIn dir
    for_ [("true", 0, ""), ("touch", 0, ""), ("false", 1, "the editor \"false\" (the variable EDITOR) exited with an error (editor-failed: ExitFailure 1)\n")] \(editor, status, failure) -> do
      (code, out, err) <- vi "a" editor
      (code, out) `shouldBe` (status, "")
      file <- editKeptIn dataHome
      decodeUtf8 err
        `shouldBe` ("Note: the data of " <> tshow n <> " is unchanged" <> later <> pack file <> " from now on isn't put into the graph\n" <> failure)
      removePathForcibly (takeDirectory file)
    (0, "", noData) <- vi "b" "true"
    decodeUtf8 noData `shouldSatisfy` ((" still has no data" <> later) `isInfixOf`)
    -- an editor that didn't start isn't open
    (1, "", notStarted) <- vi "a" "/missing/editor"
    decodeUtf8 notStarted `shouldSatisfy` (not . (later `isInfixOf`))
  it "stores what an editor saved also if it sets the time of its file back" $ inScratch \scratch -> do
    let dir = scratch </> "g"
    _ <- geNew ["--new", "--sqlite", dir, "-e", "text a hello"]
    (code, _, _) <- geWith [("EDITOR", "sh -c 'cp -p $0 $0.old; printf jello > $0; touch -r $0.old $0'")] dir ["-e", "at a vi"]
    code `shouldBe` 0
    map snd <$> dataIn dir `shouldReturn` ["jello"]
  it "keeps the folder of vi's file for a day, and longer if what is in it isn't in a graph" $ inScratch \scratch -> do
    let dir = scratch </> "g"
        unsaved = scratch </> "data" </> "ge" </> "unsaved"
        vi options script = do
          before <- listDirectory unsaved `catch` \(_ :: IOException) -> pure []
          _ <- geWith [("EDITOR", "sh -c '" <> script <> "'"), ("XDG_DATA_HOME", scratch </> "data")] dir (options <> ["-e", "at a vi"])
          filter (`notElem` before) <$> listDirectory unsaved
        -- as if all of it had happened two days ago
        age folder = do
          time <- addUTCTime (-2 * nominalDay) <$> getCurrentTime
          names <- listDirectory (unsaved </> folder)
          for_ names \name -> setModificationTime (unsaved </> folder </> name) time
    _ <- geNew ["--new", "--sqlite", dir, "-e", "text a hello"]
    stored <- vi [] "echo edited > $0"
    unchanged <- vi [] "true"
    failed <- vi [] "echo more > $0; exit 1"
    beside <- vi [] "echo unsaved > $0.save; exit 1"
    dry <- vi ["--dry-run"] "echo lost > $0"
    missing <- vi [] "mv $0 $0~"
    -- the graph is away when vi stores the edit
    notStored <- vi [] ("echo kept > $0; mv " <> dir <> " " <> dir <> "-away")
    renameDirectory (dir <> "-away") dir
    map length [stored, unchanged, failed, beside, dry, missing, notStored] `shouldBe` replicate 7 1
    (`mod` 0o1000) . fileMode <$> getFileStatus (unsaved </> concat stored) `shouldReturn` 0o700
    -- within the day
    today <- vi [] "true"
    traverse_ age (concat [stored, unchanged, failed, beside, dry, missing, notStored])
    -- (which writes nothing)
    dryAgain <- vi ["--dry-run"] "true"
    length <$> listDirectory unsaved `shouldReturn` 9
    new <- vi [] "true"
    sort <$> listDirectory unsaved `shouldReturn` sort (concat [beside, dry, missing, notStored, today, dryAgain, new])
    [name] <- listDirectory (unsaved </> concat notStored)
    readFile (unsaved </> concat notStored </> name) `shouldReturn` ("kept\n" :: ByteString)
  it "says that vi's editor failed also if its file can't be read" $ inScratch \scratch -> do
    let dir = scratch </> "g"
        editor = "sh -c 'echo edited > $0; chmod 0 $0; exit 3'"
    _ <- geNew ["--new", "--sqlite", dir, "-e", "text a hello"]
    (code, _, err) <- geWith [("EDITOR", editor), ("VISUAL", ""), ("XDG_DATA_HOME", scratch </> "data")] dir ["-e", "at a vi"]
    code `shouldBe` 1
    for_ ["(editor-failed: ExitFailure 3)", "there is no permission for it (errno 13)", "(vi-edit-kept)"] \part ->
      decodeUtf8 err `shouldSatisfy` (part `isInfixOf`)
    map snd <$> dataIn dir `shouldReturn` ["hello"]
  it "leaves the file of the data that vi edits as it was" $ inScratch \scratch -> do
    let dir = scratch </> "g"
        file = blobPath dir (contentHash (big "one"))
        vi script = geWith [("EDITOR", "sh -c '" <> script <> "'"), ("VISUAL", "")] dir ["-e", "at a vi"]
        fileNow = (,) <$> (readFile file :: IO ByteString) <*> (fileMode <$> getFileStatus file)
    writeFile (scratch </> "one") (big "one")
    _ <- geNew ["--new", "--sqlite", dir, "-e", "mk a"]
    vi ("cat " <> (scratch </> "one") <> " > $0") `shouldReturn` (0, "", "")
    before <- fileNow
    fst before `shouldBe` big "one"
    vi "printf two >> $0; chmod 600 $0" `shouldReturn` (0, "", "")
    fileNow `shouldReturn` before
    map snd <$> dataIn dir `shouldReturn` [big "one" <> "two"]
    readBlob dir (contentHash (big "one" <> "two")) `shouldReturn` Just (big "one" <> "two")
  it "shows and edits data that is larger than its memory" $ inScratch \scratch -> do
    let dir = scratch </> "g"
        image = scratch </> "files" </> "image"
        size = 64 * 1024 * 1024 :: Int64
        output = scratch </> "out"
        shown = scratch </> "shown"
        within variables command =
          runningGe
            -- the heap may have fewer bytes than the file
            (("GHCRTS", "-M48m") : variables)
            (proc "sh" ["-c", "exec ge \"$0\" -e \"$1\" > \"$2\"", dir, command, output])
            `shouldReturn` (0, "", "")
        contentIn path =
          hashFile path >>= \case
            Right (Right found) -> pure (found.size, found.digest)
            other -> fail (show other)
        dataIs path node = do
          within [] ("at " <> node <> " cat")
          given <- contentIn path
          contentIn output `shouldReturn` given
    for_ ["files", "bin"] (createDirectory . (scratch </>))
    writeFile image ("\137PNG\r\n\SUB\n\0\0\0\rIHDR\0\0\0\1\0\0\0\1\8\2\0\0\0" :: ByteString)
    -- (sparse, so it takes no space)
    setFileSize image (fromIntegral size)
    writeFile (scratch </> "bin" </> "kitten") . encodeUtf8 . unlines $
      ["#!/bin/sh" :: Text, "exec cat > '" <> pack shown <> "'"]
    setFileMode (scratch </> "bin" </> "kitten") 0o755
    (0, _, "") <- geNew ["--new", "--sqlite", dir, "-e", "mk a; :i " <> scratch </> "files"]
    dataIs image "files/image"
    Just programs <- fmap takeDirectory <$> findExecutable "ge"
    within [("PATH", (scratch </> "bin") <> ":" <> programs <> ":/usr/bin:/bin")] "at files/image si"
    given <- contentIn image
    contentIn shown `shouldReturn` given
    -- without kitten, in base64
    within [("PATH", programs <> ":/usr/bin:/bin")] "at files/image si"
    fst <$> contentIn output >>= (`shouldSatisfy` (> size * 4 `div` 3))
    within [("EDITOR", "cp '" <> image <> "'")] "at a vi"
    dataIs image "a"
    within [("EDITOR", "sh -c 'printf x >> $0'")] "at files/image vi"
    B.appendFile image "x"
    dataIs image "files/image"
  -- The stand-in for kitten says when each of them is interrupted, so no run depends on
  -- which is faster
  it "stops si at a Ctrl-C also if that ended kitten, and says how kitten failed otherwise" $ inScratch \scratch -> do
    let dir = scratch </> "g"
        kitten = scratch </> "bin" </> "kitten"
        kittenThat script = writeFile kitten (encodeUtf8 (unlines ("#!/bin/sh" : script))) >> setFileMode kitten 0o755
        alone = ["kill -INT $$"] :: [Text]
        -- ge has asked how kitten ended when there is no such process any more
        beforeGe =
          [ "kitten=$$; ge=$PPID",
            "(while kill -0 $kitten; do sleep 0.01; done; kill -INT $ge) > /dev/null 2>&1 &",
            "kill -INT $$"
          ]
    for_ ["files", "bin"] (createDirectory . (scratch </>))
    writeFile (scratch </> "files" </> "image") ("\137PNG\r\n\SUB\n\0\0\0\rIHDR\0\0\0\1\0\0\0\1\8\2\0\0\0" :: ByteString)
    (0, _, "") <- geNew ["--new", "--sqlite", dir, "-e", ":i " <> scratch </> "files"]
    Just programs <- fmap takeDirectory <$> findExecutable "ge"
    let path = [("PATH", (scratch </> "bin") <> ":" <> programs <> ":/usr/bin:/bin")]
        si = geWith path dir ["-e", "at files/image si"]
    for_ [alone, beforeGe] \script -> do
      kittenThat script
      si `shouldReturn` (negate (fromIntegral Signals.sigINT), "", "")
    -- the REPL goes on with the next line
    kittenThat alone
    (code, out, err) <- runningGe path (proc "sh" ["-c", "printf 'at files/image si\nnid\n' | ge \"$0\"", dir])
    (code, err) `shouldBe` (0, "")
    decodeUtf8 out `shouldSatisfy` ((tshow nilNID <> "\n") `isInfixOf`)
    kittenThat ["echo no terminal >&2; exit 3"]
    si `shouldReturn` (1, "", "no terminal\na program that ge started failed (program-failed, exit status 3)\n")
  it "shows nothing of damaged data, and gives it to no other program" $ inScratch \scratch -> do
    let dir = scratch </> "g"
        ran = scratch </> "ran"
        variables = [("EDITOR", "touch '" <> ran <> "'"), ("VISUAL", "")]
    writeFile (scratch </> "one") (big "one")
    _ <- geNew ["--new", "--sqlite", dir, "-e", "mk a"]
    _ <- geWith [("EDITOR", "cp '" <> (scratch </> "one") <> "'")] dir ["-e", "at a vi"]
    -- only its end is wrong
    B.appendFile (blobPath dir (contentHash (big "one"))) "x"
    for_ ["cat", "si", "vi"] \command -> do
      (code, out, err) <- geWith variables dir ["-e", "at a " <> command]
      (command, code, out) `shouldBe` (command, 1, "")
      decodeUtf8 err `shouldSatisfy` (("(blob-damaged " :: Text) `isInfixOf`)
    doesPathExist ran `shouldReturn` False
  for_
    [ ("a node", "a", big "one"),
      -- (which is composed)
      ("a label", show plainLabelsNID <> "/a", mconcat (replicate 1000 "e\204\129"))
    ]
    \(what, path, saved) ->
      it ("stores nothing in a graph that takes the place of the one in which vi edits " <> what) . inScratch $ \scratch -> do
        let dir = scratch </> "g"
            dataHome = scratch </> "data"
            editor = scratch </> "editor"
        writeFile (scratch </> "one") saved
        writeFile editor . encodeUtf8 . unlines $
          [ "#!/bin/sh" :: Text,
            "cd '" <> pack scratch <> "' && mv g away && mv other g && cp one \"$1\""
          ]
        setFileMode editor 0o755
        _ <- geNew ["--new", "--sqlite", dir, "-e", "mk a"]
        _ <- geNew ["--new", "--sqlite", scratch </> "other", "-e", "nid"]
        (code, _, err) <- geWith [("EDITOR", editor), ("XDG_DATA_HOME", dataHome)] dir ["-e", "at " <> path <> " vi"]
        code `shouldBe` 1
        for_ ["(graph-moved)", "(vi-edit-kept)"] \part ->
          decodeUtf8 err `shouldSatisfy` ((part :: Text) `isInfixOf`)
        listDirectory (blobsDirectory dir) `shouldReturn` []
        file <- editKeptIn dataHome
        readFile file `shouldReturn` saved
  it "says that the graph moved also if vi would look at the old data to store the edit" $ inScratch \scratch ->
    for_ [("typed", []), ("noeol", ["-e", "tag " <> show mimeTypesNID <> "/text/noeol a"])] \(name, tagging) -> do
      let dir = scratch </> name
          dataHome = scratch </> name <> "-data"
          editor = scratch </> name <> "-editor"
      writeFile (scratch </> "one") (big "one")
      writeFile editor . encodeUtf8 . unlines $
        ["#!/bin/sh" :: Text, "mv '" <> pack dir <> "' '" <> pack dir <> "-away' && echo edited > \"$1\""]
      setFileMode editor 0o755
      _ <- geNew ["--new", "--sqlite", dir, "-e", "mk a"]
      _ <- geWith [("EDITOR", "cp '" <> (scratch </> "one") <> "'")] dir (["-e", "at a vi"] <> tagging)
      (code, _, err) <- geWith [("EDITOR", editor), ("XDG_DATA_HOME", dataHome)] dir ["-e", "at a vi"]
      code `shouldBe` 1
      for_ ["(graph-moved)", "(vi-edit-kept)"] \part ->
        decodeUtf8 err `shouldSatisfy` ((part :: Text) `isInfixOf`)
      file <- editKeptIn dataHome
      readFile file `shouldReturn` ("edited\n" :: ByteString)
  it "stores one save, and keeps what happens to the file while vi looks whether that is text" $ inScratch \scratch -> do
    let dir = scratch </> "g"
        at name = "'" <> pack (scratch </> name) <> "'"
        script name commands = do
          writeFile (scratch </> name) . encodeUtf8 . unlines $ ("#!/bin/sh" :: Text) : commands
          setFileMode (scratch </> name) 0o755
        waitFor name = untilThere (scratch </> name) "sleep 0.01"
    createDirectory (scratch </> "bin")
    script
      ("bin" </> "file")
      [ "if [ -e " <> at "ended" <> " ]; then touch " <> at "looking" <> "; " <> waitFor "changed" <> "; fi",
        "exec /usr/bin/file \"$@\""
      ]
    path <- fromMaybe "" . List.lookup "PATH" <$> getEnvironment
    _ <- geNew ["--new", "--sqlite", dir, "-e", "mk a; tag " <> show mimeTypesNID <> "/text/noeol a"]
    let changes = ["mv \"$1\" \"$1~\"", "cp " <> at "longer" <> " \"$1\"", ": > \"$1\""]
    for_ ((,) <$> [("small", id), ("large", big)] <*> changes) \((size, padded), change) -> do
      let saved = padded (encodeUtf8 (size <> " " <> tshow (length change)))
      writeFile (scratch </> "one") (saved <> "\n")
      writeFile (scratch </> "longer") (saved <> " and\nmore text\n")
      for_ ["ended", "looking", "changed"] $ removePathForcibly . (scratch </>)
      script
        "editor"
        [ "cp " <> at "one" <> " \"$1\"; touch " <> at "ended",
          "( " <> waitFor "looking" <> "; " <> change <> "; touch " <> at "changed" <> " ) > /dev/null 2>&1 &"
        ]
      (code, _, err) <-
        geWith [("EDITOR", scratch </> "editor"), ("PATH", scratch </> "bin" <> ":" <> path), ("XDG_DATA_HOME", scratch </> "data")] dir ["-e", "at a vi"]
      map snd <$> dataIn dir `shouldReturn` [saved]
      (code, err) `shouldBe` (0, "")
      -- and keeps what the editor did then
      left <- editKeptIn (scratch </> "data")
      expected <- case change of
        ": > \"$1\"" -> pure ""
        _ -> readFile (scratch </> if "cp" `isPrefixOf` change then "longer" else "one")
      readFile left `shouldReturn` expected
      removePathForcibly (takeDirectory left)
  it "stores what vi's editor saved, but for the newline after a label's text" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          -- (what an editor saves of a file that ended without a newline)
          vi path bytes =
            geWith [("EDITOR", "sh -c 'printf \"" <> bytes <> "\" > $0'")] dir ["-e", "at " <> path <> " vi"]
              `shouldReturn` (0, "", "")
          contents = sort . map snd <$> dataIn dir
      _ <- geNew ["--new", "--sqlite", dir, "-e", "mk a; mk c"]
      vi "a" "\\377\\000\\012"
      contents `shouldReturn` ["\255\0\n"]
      vi "c" "one\\012two\\012"
      contents `shouldReturn` ["one\ntwo\n", "\255\0\n"]
      -- a plain label, whose text would be another one
      vi (show plainLabelsNID <> "/a") "b\\012"
      (code, out, _) <- ge dir ["-e", "ls b"]
      (code, "b" `B.isInfixOf` out) `shouldBe` (0, True)
      -- one that is a file
      writeFile (scratch </> "long") (big "b" <> "\n")
      geWith [("EDITOR", "cp '" <> (scratch </> "long") <> "'")] dir ["-e", "at " <> show plainLabelsNID <> "/b vi"]
        `shouldReturn` (0, "", "")
      blobFiles dir `shouldReturn` [unpack (hashHex (contentHash (big "b")))]
      -- the node that holds the name of a semantic label
      _ <- ge dir ["-e", "mk s/name/n"]
      vi "s/name" "Author\\012"
      ("Author" `elem`) <$> contents `shouldReturn` True
  it "says that data which vi or text stored is no text for a label" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          vi path bytes =
            geWith [("EDITOR", "sh -c 'printf \"" <> bytes <> "\" > $0'")] dir ["-e", "at " <> path <> " vi"]
          warnsOf :: Text -> (Int, ByteString, ByteString) -> IO ()
          warnsOf why (code, _, err) = do
            code `shouldBe` 0
            for_ ["(label-not-text)", why] \part ->
              decodeUtf8 err `shouldSatisfy` (part `isInfixOf`)
          stores bytes = withLogGraph "ge test" (pure ()) dir \g ->
            query g.database "SELECT count(*) FROM data WHERE inline = ?" [SQLBlob bytes]
              `shouldReturn` [[SQLInteger 1]]
          label name = show plainLabelsNID <> "/" <> name
      _ <- geNew ["--new", "--sqlite", dir, "-e", "mk b; mk c; mk s"]
      -- (composing it would find it no better)
      vi (label "b") "e\\314\\201\\000y" >>= warnsOf "U+0000"
      stores "e\204\129\0y"
      vi (label "c") "\\377" >>= warnsOf "UTF-8"
      stores "\255"
  it "composes the text that a command gives a label, and no other data" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          vi path script =
            geWith [("EDITOR", "sh -c '" <> script <> "'")] dir ["-e", "at " <> path <> " vi"]
          saving = vi' "cafe\\314\\201\\012"
          vi' bytes path = vi path ("printf \"" <> bytes <> "\" > $0")
          composes (code, _, err) = do
            code `shouldBe` (0 :: Int)
            decodeUtf8 err `shouldSatisfy` (("(label-text-composed)" :: Text) `isInfixOf`)
            decodeUtf8 err `shouldNotSatisfy` (("(label-not-text)" :: Text) `isInfixOf`)
          counts bytes = withLogGraph "ge test" (pure ()) dir \g ->
            query g.database "SELECT count(*) FROM data WHERE inline = ?" [SQLBlob bytes]
          changes = withLogGraph "ge test" (pure ()) dir \g ->
            query g.database "SELECT count(*) FROM change" []
          label name = show plainLabelsNID <> "/" <> name
          decomposed = "cafe\204\129" :: ByteString
          composed = "caf\195\169" :: ByteString
      _ <- geNew ["--new", "--sqlite", dir, "-e", "mk a/x; mk b; mk s/name/n; mk t/name/n; mk d"]
      saving (label "a") >>= composes
      counts composed `shouldReturn` [[SQLInteger 1]]
      (code, _, _) <- ge dir ["-e", "at caf\233/x nid"]
      code `shouldBe` 0
      -- the same text again is no change, whichever way it is written
      before <- changes
      for_ [saving, vi' "caf\\303\\251\\012"] \save -> do
        (code', _, err) <- save (label "caf\233")
        (code', " is unchanged. " `isInfixOf` (decodeUtf8 err :: Text)) `shouldBe` (0, True)
      changes `shouldReturn` before
      -- the names of other labels
      ge dir ["-e", "at s text name cafe\769"] >>= composes
      counts decomposed `shouldReturn` [[SQLInteger 0]]
      -- other data is stored as it is, also where labels aren't nodes
      saving "d" `shouldReturn` (0, "", "")
      counts (decomposed <> "\n") `shouldReturn` [[SQLInteger 1]]
      ge dir ["-e", "text e cafe\769"] `shouldReturn` (0, "", "")
      counts decomposed `shouldReturn` [[SQLInteger 1]]
      geNew ["--new", scratch </> "files", "-e", "text note ne\769e"] `shouldReturn` (0, "", "")
      -- copies of it to labels, twice without a second change
      ge dir ["-e", "at t/name sd @000000000000/e"] >>= composes
      again <- changes
      ge dir ["-e", "at t/name sd @000000000000/e"] >>= composes
      changes `shouldReturn` again
      counts decomposed `shouldReturn` [[SQLInteger 1]]
      ge dir ["-e", "at " <> label "b" <> " swd @000000000000/e"] >>= composes
      counts decomposed `shouldReturn` [[SQLInteger 0]]
      counts "b" `shouldReturn` [[SQLInteger 1]]
  it "keeps decomposed text in data that isn't a label's, whichever command stores it" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          decomposed = "cafe\204\129" :: ByteString
          composed = "caf\195\169" :: ByteString
          runs line = do
            (code, _, err) <- ge dir ["-e", line]
            (line, code, err) `shouldBe` (line, 0, "")
          has path bytes = ge dir ["-e", "at " <> path <> " cat"] `shouldReturn` (0, bytes, "")
          stored = withLogGraph "ge test" (pure ()) dir \g ->
            query g.database "SELECT count(*) FROM data WHERE inline = ?" [SQLBlob decomposed]
      createDirectory (scratch </> "files")
      writeFile (scratch </> "files" </> "f.txt") decomposed
      _ <- geNew ["--new", "--sqlite", dir, "-e", "mk a; mk b; mk c; mk d"]
      runs (":import " <> scratch </> "files")
      stored `shouldReturn` [[SQLInteger 1]]
      runs "text e cafe\769"
      stored `shouldReturn` [[SQLInteger 2]]
      _ <- geWith [("EDITOR", "sh -c 'printf \"cafe\\314\\201\" > $0'")] dir ["-e", "at a vi"]
      has "a" decomposed
      runs "at b sd @000000000000/e"
      has "b" decomposed
      -- both encodings of a text, each as it was given
      runs "text f caf\233"
      has "f" composed
      runs "at b swd @000000000000/f"
      has "b" composed
      has "f" decomposed
      before <- stored
      runs "at f split"
      stored >>= (`shouldNotBe` before)
      runs "mg --keep a c"
      has "c" decomposed
      -- also when the data comes from a label that has such a text
      (_, e, _) <- ge dir ["-e", "at e nid"]
      runs ("mk s/name/" <> unpack (T.strip (decodeUtf8 e)))
      runs "at d sd @000000000000/e"
      has "d" decomposed
  it "composes the text that a label had only when vi saves it" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          vi script = geWith [("EDITOR", script)] dir ["-e", "at s/name vi"]
          changesNothing editor = do
            (code, _, err) <- vi editor
            (code, map ("graph" `isSuffixOf`) (lines (decodeUtf8 err :: Text))) `shouldBe` (0, [True])
          counts bytes = withLogGraph "ge test" (pure ()) dir \g ->
            query g.database "SELECT count(*) FROM data WHERE inline = ?" [SQLBlob bytes]
      -- it had the text before it held a name
      _ <- geNew ["--new", "--sqlite", dir, "-e", "mk s\ntext e cafe\769"]
      (_, e, _) <- ge dir ["-e", "at e nid"]
      _ <- ge dir ["-e", "mk s/name/" <> unpack (T.strip (decodeUtf8 e))]
      changesNothing "true"
      counts "cafe\204\129" `shouldReturn` [[SQLInteger 1]]
      (code, _, err) <- vi "touch"
      code `shouldBe` 0
      decodeUtf8 err `shouldSatisfy` (("(label-text-composed)" :: Text) `isInfixOf`)
      counts "cafe\204\129" `shouldReturn` [[SQLInteger 0]]
      changesNothing "touch"
  it "composes a long text of a label that vi saves, but none over 64 KiB that is copied" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          savingIn path bytes = do
            writeFile (scratch </> "text") bytes
            geWith [("EDITOR", "cp " <> (scratch </> "text"))] dir ["-e", "at " <> path <> " vi"]
          composes (code, _, err) = do
            code `shouldBe` (0 :: Int)
            -- once, though the transaction runs again for a text that is a blob
            map ("(label-text-composed)" `isSuffixOf`) (lines (decodeUtf8 err :: Text)) `shouldBe` [True]
          named bytes = ge dir ["-e", "at s/name cat"] `shouldReturn` (0, bytes, "")
          -- 64 KiB, and a byte more
          longest = mconcat (replicate 21845 "e\204\129") <> "a" :: ByteString
          tooLong = longest <> "a"
          composed = mconcat (replicate 21845 "\195\169") <> "a" :: ByteString
      _ <- geNew ["--new", "--sqlite", dir, "-e", "mk s/name/n; mk e; mk f"]
      savingIn "e" longest `shouldReturn` (0, "", "")
      savingIn "f" tooLong `shouldReturn` (0, "", "")
      ge dir ["-e", "at s/name sd @000000000000/e"] >>= composes
      named composed
      ge dir ["-e", "at s/name sd @000000000000/f"] `shouldReturn` (0, "", "")
      named tooLong
      savingIn "s/name" tooLong >>= composes
      named (composed <> "a")
  it "composes the text of a name that split or mg copies" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          composes (code, _, err) = do
            code `shouldBe` (0 :: Int)
            decodeUtf8 err `shouldSatisfy` (("(label-text-composed)" :: Text) `isInfixOf`)
          counts = for ["cafe\204\129", "caf\195\169"] \bytes -> withLogGraph "ge test" (pure ()) dir \g ->
            query g.database "SELECT count(*) FROM data WHERE inline = ?" [SQLBlob bytes]
      _ <- geNew ["--new", "--sqlite", dir, "-e", "mk s; mk t/name/n\ntext e cafe\769"]
      (_, e, _) <- ge dir ["-e", "at e nid"]
      _ <- ge dir ["-e", "mk s/name/" <> unpack (T.strip (decodeUtf8 e))]
      ge dir ["-e", "at e split"] >>= composes
      -- (the node itself is as it was)
      counts `shouldReturn` [[[SQLInteger 1]], [[SQLInteger 1]]]
      _ <- ge dir ["-e", "text f cafe\769"]
      ge dir ["-e", "mg --keep f t/name"] >>= composes
      counts `shouldReturn` [[[SQLInteger 1]], [[SQLInteger 2]]]
  it "sets the data that vi edited also when the graph is rebuilt meanwhile" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          editor = scratch </> "editor"
      _ <- geNew ["--new", "--sqlite", dir, "-e", "mk a"]
      _ <- geWith [("EDITOR", "sh -c 'echo before > $0'")] dir ["-e", "at a vi"]
      writeFile editor . encodeUtf8 . unlines $
        [ "#!/bin/sh" :: Text,
          "echo edited > \"$1\"",
          "sqlite3 '" <> pack (dir </> "graph.sqlite3") <> "' \\",
          "  \"CREATE TEMP TABLE replayed AS SELECT * FROM data; DELETE FROM data;"
            <> " INSERT INTO data SELECT * FROM replayed ORDER BY change DESC\""
        ]
      setFileMode editor 0o755
      geWith [("EDITOR", editor)] dir ["-e", "at a vi"] `shouldReturn` (0, "", "")
      -- it replaces the version that the editor began with
      map snd <$> dataIn dir `shouldReturn` ["edited\n"]
  -- what the user wrote there couldn't be stored
  it "starts no editor while the graph can't be written" $ inScratch \scratch -> do
    let (dir, started) = (scratch </> "g", scratch </> "started")
    _ <- geNew ["--new", "--sqlite", dir, "-e", "mk a"]
    withLogGraph "ge test" (pure ()) dir (maintaining . (.database))
    (code, _, err) <- geWith [("EDITOR", "touch '" <> started <> "'")] dir ["-e", "at a vi"]
    (code, inMaintenance err) `shouldBe` (1, True)
    doesFileExist started `shouldReturn` False
  it "keeps what the editor saved when vi can't set it, and says where" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          dataHome = scratch </> "data"
      _ <- geNew ["--new", "--sqlite", dir, "-e", "mk a"]
      _ <- ge dir ["-e", "at a vi"]
      -- the sync service begins to rebuild the graph while the editor runs
      let editor = scratch </> "editor"
      writeFile editor . encodeUtf8 . unlines $
        [ "#!/bin/sh" :: Text,
          "echo edited > \"$1\"",
          "sqlite3 '" <> pack (dir </> "graph.sqlite3") <> "' \\",
          "  \"INSERT INTO meta VALUES ('maintenance', 'rebuilding')\""
        ]
      setFileMode editor 0o755
      (code, out, err) <-
        geWith
          [("EDITOR", editor), ("XDG_DATA_HOME", dataHome)]
          dir
          ["-e", "at a vi"]
      (code, out) `shouldBe` (1, "")
      file <- editKeptIn dataHome
      readFile file `shouldReturn` ("edited\n" :: ByteString)
      decodeUtf8 err
        `shouldSatisfy` ( ( "(graph-in-maintenance: rebuilding)\nNote: what the"
                              <> " editor saved was not made the data of @" ::
                              Text
                          )
                            `isInfixOf`
                        )
      decodeUtf8 err
        `shouldSatisfy` ( ( "; it is kept in "
                              <> pack file
                              <> " (vi-edit-kept)"
                          )
                            `isInfixOf`
                        )
      -- and doesn't start the editor while the graph can't be written
      (code', _, err') <-
        geWith [("EDITOR", "sh -c 'echo ran > " <> (scratch </> "ran") <> "'")] dir ["-e", "at a vi"]
      code' `shouldBe` 1
      decodeUtf8 err'
        `shouldSatisfy` (("(graph-in-maintenance: rebuilding)" :: Text) `isInfixOf`)
      doesPathExist (scratch </> "ran") `shouldReturn` False
  let -- an editor that saves "edited" and then runs these lines
      editorThat scratch commands = do
        let editor = scratch </> "editor"
        writeFile editor . encodeUtf8 . unlines $
          ["#!/bin/sh", "echo edited > \"$1\""] <> (commands :: [Text])
        setFileMode editor 0o755
        pure editor
      rebuilding dir =
        "sqlite3 '"
          <> pack (dir </> "graph.sqlite3")
          <> "' \"INSERT INTO meta VALUES ('maintenance', 'rebuilding')\""
      -- a graph with a node a, and ge on it with this editor, whose stderr
      -- goes to a file. If it waits to write, it says so after half a second
      -- instead of 5.
      viProcess = viProcessWith [] []
      viProcessWith options variables scratch editor = do
        let set = ("EDITOR", editor) : variables
        let dir = scratch </> "g"
        _ <- geNew ["--new", "--sqlite", dir, "-e", "mk a"]
        environment <- geEnvironment (scratch </> "data") <$> getEnvironment
        pure $
          proc
            "sh"
            ( [ "-c",
                "err=\"$1\"; shift; exec ge \"$0\" --test-only-wait-between-tries 1000 -e 'at a vi' \"$@\" 2> \"$err\"",
                dir,
                scratch </> "err"
              ]
                <> options
            )
            & setEnv (set <> filter ((`notElem` ("VISUAL" : map fst set)) . fst) environment)
            & setStdin nullStream
            & setStdout nullStream
      saidBy scratch = decodeUtf8 <$> readFile (scratch </> "err") :: IO Text
      signalling signal p = getPid p >>= traverse_ (Signals.signalProcess signal)
      interrupt = signalling Signals.sigINT
      shouldKeepEdit scratch = do
        file <- editKeptIn (scratch </> "data")
        readFile file `shouldReturn` ("edited\n" :: ByteString)
        said <- saidBy scratch
        said `shouldSatisfy` ((pack file <> " (vi-edit-kept)") `isInfixOf`)
  it "keeps the edit if there is no space for vi's copy of it" $ inScratch \scratch -> do
    let dir = scratch </> "g"
        dataHome = scratch </> "data"
    writeFile (scratch </> "one") (B.replicate 3000000 7)
    -- only the editor may write a file this large
    editor <- editorThat scratch ["ulimit -S -f \"$(ulimit -H -f)\"", "cp '" <> pack (scratch </> "one") <> "' \"$1\""]
    _ <- geNew ["--new", "--sqlite", dir, "-e", "text a hello"]
    (code, _, err) <-
      runningGe
        [("EDITOR", editor), ("XDG_DATA_HOME", dataHome)]
        (proc "sh" ["-c", "trap '' XFSZ; ulimit -S -f 2000; exec ge \"$0\" -e 'at a vi'", dir])
    code `shouldBe` 1
    for_ ["ge-copy-possibly-incomplete", "(errno 27)", "(vi-edit-kept)"] \part ->
      decodeUtf8 err `shouldSatisfy` ((part :: Text) `isInfixOf`)
    map snd <$> dataIn dir `shouldReturn` ["hello"]
    file <- editKeptIn dataHome
    readFile file `shouldReturn` B.replicate 3000000 7
  it "names the folder that it can't put the editor's copy into" $ inScratch \scratch -> do
    let dir = scratch </> "g"
        unsaved = scratch </> "data" </> "ge" </> "unsaved"
    _ <- geNew ["--new", "--sqlite", dir, "-e", "mk a"]
    createDirectoryIfMissing True unsaved
    (code, _, err) <-
      bracket_ (setFileMode unsaved 0o500) (setFileMode unsaved 0o700) $
        geWith [("XDG_DATA_HOME", scratch </> "data")] dir ["-e", "at a vi"]
    code `shouldBe` 1
    decodeUtf8 err `shouldSatisfy` (("can't use " <> pack unsaved <> ": there is no permission for it") `isInfixOf`)
  it "says where the edit is also when the editor failed" $ inScratch \scratch -> do
    editor <- editorThat scratch [rebuilding (scratch </> "g"), "exit 1"]
    config <- viProcess scratch editor
    runProcess config `shouldReturn` ExitFailure 1
    shouldKeepEdit scratch
    said <- saidBy scratch
    for_ ["(editor-failed: ExitFailure 1)", "(graph-in-maintenance: rebuilding)"] \part ->
      said `shouldSatisfy` (part `isInfixOf`)
    -- which would not be true
    said `shouldNotSatisfy` ("before that stays" `isInfixOf`)
  it "says where the edit is also when the editor was interrupted" $ inScratch \scratch -> do
    editor <-
      editorThat scratch [rebuilding (scratch </> "g"), "touch '" <> pack scratch <> "/ready'", "exec sleep 60"]
    config <- viProcess scratch editor
    withProcessTerm config \p -> do
      eventuallyWithin 20 (doesFileExist (scratch </> "ready")) `shouldReturn` True
      interrupt p
      timeout 20000000 (waitExitCode p) >>= (`shouldSatisfy` maybe False (/= ExitSuccess))
    shouldKeepEdit scratch
  it "stores what the editor saved when it is interrupted" $ inScratch \scratch -> do
    editor <- editorThat scratch ["touch '" <> pack scratch <> "/ready'", "exec sleep 60"]
    config <- viProcess scratch editor
    withProcessTerm config \p -> do
      eventuallyWithin 20 (doesFileExist (scratch </> "ready")) `shouldReturn` True
      interrupt p
      timeout 20000000 (waitExitCode p) >>= (`shouldSatisfy` maybe False (/= ExitSuccess))
    map snd <$> dataIn (scratch </> "g") `shouldReturn` ["edited\n"]
  for_ [("SIGINT", Signals.sigINT), ("SIGTERM", Signals.sigTERM), ("SIGHUP", Signals.sigHUP)] \(name, signal) ->
    it ("says where the edit is when " <> name <> " ends it while it looks whether that is text") . inScratch $ \scratch -> do
      let slowFile = scratch </> "bin" </> "file"
      createDirectory (scratch </> "bin")
      writeFile slowFile . encodeUtf8 . unlines $
        ["#!/bin/sh" :: Text, "touch '" <> pack scratch <> "/ready'", "exec sleep 60"]
      setFileMode slowFile 0o755
      path <- fromMaybe "" . List.lookup "PATH" <$> getEnvironment
      editor <- editorThat scratch []
      -- a busy machine can need longer to say it than ge has when a terminal closes
      config <- viProcessWith ["--test-only-ending-allowance", "3600000000"] [("PATH", scratch </> "bin" <> ":" <> path)] scratch editor
      _ <- ge (scratch </> "g") ["-e", "tag " <> show mimeTypesNID <> "/text/noeol a"]
      withProcessTerm config \p -> do
        eventuallyWithin 20 (doesFileExist (scratch </> "ready")) `shouldReturn` True
        signalling signal p
        timeout 20000000 (waitExitCode p) >>= (`shouldSatisfy` maybe False (/= ExitSuccess))
      shouldKeepEdit scratch
  it "doesn't say that an edit wasn't stored if the interrupt comes after that" $ inScratch \scratch -> do
    let dir = scratch </> "g"
        path = show plainLabelsNID <> "/a"
        isStored = withLogGraph "ge test" (pure ()) dir \g ->
          (== [[SQLInteger 1]]) <$> query g.database "SELECT count(*) FROM data WHERE inline = ?" [SQLBlob "x\0y"]
    -- ge warns of the label's text once it is stored, which waits for the pipe
    editor <- editorThat scratch ["printf 'x\\000y' > \"$1\""]
    _ <- geNew ["--new", "--sqlite", dir, "-e", "mk a"]
    environment <- geEnvironment (scratch </> "data") <$> getEnvironment
    (fromGe, toTest) <- Posix.createPipe
    -- (what other tests start would hold it open)
    for_ [fromGe, toTest] \fd -> setFdOption fd CloseOnExec True
    setFdOption toTest NonBlockingRead True
    for_ [512, 1] \size -> untilFull (fdWrite toTest (replicate size 'x'))
    setFdOption toTest NonBlockingRead False
    toTest' <- fdToHandle toTest
    let config =
          proc "ge" [dir, "-e", "at " <> path <> " vi"]
            & setEnv (("EDITOR", editor) : filter ((/= "EDITOR") . fst) environment)
            & setStdin nullStream
            & setStderr (useHandleOpen toTest')
    said <- withProcessTerm config \p -> do
      hClose toTest'
      eventuallyWithin 20 isStored `shouldReturn` True
      threadDelay 300000
      interrupt p
      threadDelay 300000
      said <- fdToHandle fromGe >>= B.hGetContents
      timeout 20000000 (waitExitCode p) >>= (`shouldSatisfy` maybe False (/= ExitSuccess))
      pure (dropWhile (== 'x') (decodeUtf8 said) :: Text)
    said `shouldNotSatisfy` ("(vi-edit-kept)" `isInfixOf`)
    said `shouldSatisfy` ("had already changed the graph" `isInfixOf`)
  for_ [("SIGHUP", Signals.sigHUP), ("SIGTERM", Signals.sigTERM), ("SIGKILL", Signals.sigKILL)] \(name, signal) ->
    it ("keeps what the editor saved when " <> name <> " ends vi while another program writes") $ inScratch \scratch -> do
      editor <- editorThat scratch ["touch '" <> pack scratch <> "/ready'", "exec sleep 60"]
      config <- viProcess scratch editor
      withLogGraph "ge test" (pure ()) (scratch </> "g") \g -> withProcessTerm config \p -> do
        eventuallyWithin 20 (doesFileExist (scratch </> "ready")) `shouldReturn` True
        executeScript g.database "BEGIN IMMEDIATE"
        signalling signal p
        ended <- timeout 20000000 (waitExitCode p)
        executeScript g.database "ROLLBACK"
        ended `shouldBe` Just (ExitFailure (negate (fromIntegral signal)))
      dataIn (scratch </> "g") `shouldReturn` []
      file <- editKeptIn (scratch </> "data")
      readFile file `shouldReturn` ("edited\n" :: ByteString)
  for_ [("a large change", True), ("other changes", False)] \(what, isLarge) ->
    it ("lets the user interrupt vi's wait for " <> unpack what <> ", and keeps the edit") . inScratch $ \scratch -> do
      let dir = scratch </> "g"
      editor <-
        editorThat
          scratch
          [ "touch '" <> pack scratch <> "/ready'",
            untilThere (scratch </> "go") "sleep 0.05"
          ]
      config <- viProcess scratch editor
      withLogGraph "ge test" (pure ()) dir \g -> withProcessTerm config \p -> do
        eventuallyWithin 20 (doesFileExist (scratch </> "ready")) `shouldReturn` True
        -- another program writes a large change
        executeScript g.database "BEGIN IMMEDIATE"
        ended <- bracket (openFd (longWriteLockFile dir) ReadWrite defaultFileFlags {creat = Just 0o644, cloexec = True}) closeLocked \fd -> do
          when isLarge $ waitForLock Exclusive fd
          writeFile (scratch </> "go") ("" :: ByteString)
          eventuallyWithin 20 ((("waiting for " <> what) `isInfixOf`) <$> saidBy scratch)
            `shouldReturn` True
          interrupt p
          timeout 10000000 (waitExitCode p)
        executeScript g.database "ROLLBACK"
        ended `shouldSatisfy` maybe False (/= ExitSuccess)
      shouldKeepEdit scratch

-- | Write to a pipe that doesn't wait until it takes no more
untilFull :: IO a -> IO ()
untilFull write = either (\(_ :: IOException) -> ()) (const ()) <$> try (forever write)

-- | A line of a script that does this until the file is there, but for no longer than
-- 30 s: what runs in the background outlives a test that fails, and then the file can
-- be missing for ever. It would also keep the place that it has from @scripts/slot.py@.
untilThere :: FilePath -> Text -> Text
untilThere path action =
  "end=$(($(date +%s) + 30)); while ! [ -e '"
    <> pack path
    <> "' ] && [ $(date +%s) -lt $end ]; do "
    <> action
    <> "; done"

-- | The one file that @vi@ has left of an edit, given the data directory
editKeptIn :: FilePath -> IO FilePath
editKeptIn dataHome = entryOf =<< entryOf (dataHome </> "ge" </> "unsaved")

-- | The one thing in a directory, but for the mark of 'markStored'
entryOf :: FilePath -> IO FilePath
entryOf dir =
  filter (/= "stored-in-graph") <$> listDirectory dir >>= \case
    [name] -> pure (dir </> name)
    names -> fail (dir <> " holds " <> show names)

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
eventually = eventuallyWithin 4

-- | 'eventually' with another number of seconds
eventuallyWithin :: Int -> IO Bool -> IO Bool
eventuallyWithin seconds condition = go (seconds * 100)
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
            (client, _) <- Socket.accept server
            flip finally (Socket.close client) do
              body <- Socket.recv client 4096 >>= answer
              Socket.sendAll client $
                "HTTP/1.1 200 OK\r\nContent-Length: "
                  <> encodeUtf8 (tshow (length body))
                  <> "\r\nConnection: close\r\n\r\n"
                  <> body
      withAsync serving \_ -> action port

-- | What commands change in a SQLite graph, which each does in one operation:
-- as the actions of that operation, run through @ge@
spec_changesOfCommands :: Spec
spec_changesOfCommands = do
  let inScratch :: (FilePath -> IO a) -> IO a
      inScratch = withSystemTempDirectory "ge-changes"
      ge = geWith []
      contains :: Text -> ByteString -> Bool
      contains part = (part `isInfixOf`) . decodeUtf8
      -- a SQLite graph in which ge ran the command line, with these variables of
      -- the environment
      graphWith scratch variables commands = do
        let dir = scratch </> "g"
        createLogGraph dir
        (code, _, err) <- geWith variables dir ["-e", commands]
        (code, err) `shouldSatisfy` ((== 0) . fst)
        pure dir
      -- how many operations the graph has had
      operationCount dir =
        withLogGraph "ge test" (pure ()) dir (operationCount' . (.database))
      operationCount' conn =
        query conn "SELECT count(*) FROM change" []
      -- run ge, which must succeed, giving the actions that it took, but for
      -- those that create plain labels
      actionsOf dir command = do
        [[SQLInteger before]] <- operationCount dir
        (code, _, err) <- ge dir ["-e", command]
        (command, code, err) `shouldSatisfy` \(_, c, _) -> c == 0
        reading dir \tx -> do
          let conn = connection tx
          [[SQLInteger after]] <- operationCount' conn
          taken <-
            concat <$> for [before + 1 .. after] \n ->
              maybe [] operationActions <$> storedOperation conn n
          let named = traverse \l -> labelAsTyped . Label l <$> labelInfo tx l
          fmap concat . for taken $ \case
            AddEdge e
              | e.source == plainLabelsNID -> pure []
              | otherwise -> (\e' -> [Added e']) <$> named e
            RemoveEdge e _ -> (\e' -> [Removed e']) <$> named e
            AddNode n _ _ -> unlessLabel conn n [AddedNode n]
            RemoveNode n _ -> pure [RemovedNode n]
            SetData n Deleted _ -> pure [DataSet n Nothing]
            SetData n (Content digest size _) _ ->
              unlessLabel conn n [DataSet n (Just (digest, size))]
      unlessLabel conn n did =
        isPlainLabel conn n <&> \isLabel -> if isLabel then [] else did
      edgesIn dir = toList . (.edges) <$> sqliteContents dir
      -- the node that the edge with the label from the node leads to
      childOf dir parent label =
        edgesIn dir <&> \edges ->
          headEx [e.sink | e <- edges, e.source == parent, e.transition == label]
      incident n = filter \e -> e.source == n || e.sink == n
      oneMore = map (map \case SQLInteger n -> SQLInteger (n + 1); other -> other)
      set :: (Ord a) => [a] -> Set a
      set = setFromList
  it "writes only what mg changes: the survivor's other edges stay" $
    inScratch \scratch -> do
      dir <- graphWith scratch [] "mk a; mk b; mk a/x; mk b/y; mk a/s; cp a/s b"
      [survivor, merged] <- sort <$> traverse (childOf dir nilNID) ["a", "b"]
      before <- edgesIn dir
      actions <- actionsOf dir "mg a b"
      let moved n = if n == merged then survivor else n
          gone = set (incident merged before)
      set [e | Added e <- actions]
        `shouldBe` insertSet
          (Edge merged "merged-into" survivor)
          (mapSet (\e -> Edge (moved e.source) e.transition (moved e.sink)) gone)
      set [e | Removed e <- actions] `shouldBe` gone
      [n | RemovedNode n <- actions] `shouldBe` [merged]
      -- with the time of the older node, and nothing else: no data is set
      [n | AddedNode n <- actions] `shouldBe` [survivor]
      length actions `shouldBe` 2 * length gone + 3
  it "merges nodes whose data isn't on this device, moving it by its hash" $
    inScratch \scratch -> do
      let dir = scratch </> "g"
          remote = Content (contentHash "remote") 2000 Nothing
          (a, b) = (smallNID 1, smallNID 2)
      createLogGraph dir
      changing dir \tx -> do
        ensureSystemNodes tx
        for_ [a, b] \n -> link tx nilNID (tshow n) n
        Store.setData tx b remote
      actions <- actionsOf dir ("mg " <> show a <> " " <> show b)
      [(n, d) | DataSet n d <- actions]
        `shouldBe` [(a, Just (contentHash "remote", 2000)), (b, Nothing)]
  it "imports a URL in the operation of the command that has it" $
    inScratch \scratch -> servingHttp "fetched" \port -> do
      dir <- graphWith scratch [] "mk a; mk b/c"
      let url = "http://127.0.0.1:" <> show port <> "/data"
      before <- operationCount dir
      actions <- actionsOf dir ("mk a/" <> url)
      count <- operationCount dir
      count `shouldBe` oneMore before
      -- the import: the node with the data, which the URL leads to from
      -- the system node of imported URLs
      (imported, _) : _ <- pure [(n, d) | DataSet n (Just d@(_, 7)) <- actions]
      [(d.source, d.transition, e.sink) | Added e <- actions, e.transition == "data", Added d <- actions, d.sink == e.source]
        `shouldBe` [(systemNodeNamed "https", "127.0.0.1:" <> tshow port, imported)]
      -- a command that fails undoes the import with the rest of it
      (code', _, err') <- ge dir ["-e", "mv b/" <> url <> " nowhere"]
      (code', err') `shouldSatisfy` ((== 1) . fst)
      operationCount dir `shouldReturn` count
      -- and a dry run sees what it would import
      (code'', out, _) <- ge dir ["--dry-run", "-e", "mk b/" <> url]
      code'' `shouldBe` 0
      out `shouldSatisfy` contains "would add the edge"
      operationCount dir `shouldReturn` count
  it "imports a URL of at in the operation of each target, and nothing for one that fails" $
    inScratch \scratch -> servingHttp "fetched" \port ->
      -- the target without x fails, first or last
      for_ [(1, [2]), (2, [])] \(withX :: Int, expected) -> do
        let dir = scratch </> show withX
            url = "http://127.0.0.1:" <> show port <> "/data"
        createLogGraph dir
        changing dir \tx -> do
          ensureSystemNodes tx
          for_ [(0, "p", 1), (0, "p", 2), (withX, "x", 3)] \(s, l, o) ->
            link tx (smallNID s) l (smallNID o)
        before <- operationCount dir
        (code, _, _) <- ge dir ["-e", "at p tag " <> url <> " x"]
        code `shouldBe` 1
        operationCount dir `shouldReturn` (if null expected then before else oneMore before)
        imports <- reading dir \tx -> do
          let conn = connection tx
          [[SQLInteger changes]] <- operationCount' conn
          for [1 .. changes] \n -> do
            actions <- maybe [] operationActions <$> storedOperation conn n
            pure [n | AddEdge e <- actions, e.source == systemNodeNamed "https"]
        concat imports `shouldBe` expected
  it "keeps the import of a URL on node files when its command fails" $
    againIfKilled . inScratch $ \scratch -> servingHttp "fetched" \port -> do
      let dir = scratch </> "g"
          url = "http://127.0.0.1:" <> show port <> "/data"
      _ <- ge dir ["--new", "-e", "mk b/c"]
      (code, _, _) <- ge dir ["-e", "mv b/" <> url <> " nowhere"]
      code `shouldBe` 1
      contents <- nodeFilesContents dir
      [ d
        | e <- toList contents.edges,
          e.source == importUrlsNID,
          e.transition == pack url,
          Just d <- [lookup e.sink contents.nodeData]
        ]
        `shouldBe` ["fetched"]
  it "reads all twins of a URL's domain, writes under the first, and merges them with mg" $
    inScratch \scratch -> servingHttp "fetched" \port -> do
      dir <- graphWith scratch [] "mk a"
      let domain = "127.0.0.1:" <> tshow port
          (first', second, old) = (smallNID 20, smallNID 21, smallNID 30)
          run line = do
            (code, _, err) <- ge dir ["-e", line]
            (line, code, err) `shouldSatisfy` \(_, c, _) -> c == 0
          importing path = run ("mk a/http://" <> unpack domain <> path)
          under = do
            edges <- edgesIn dir
            pure (sort [(e.source, e.transition) | e <- edges, e.source `elem` [first', second]])
      changing dir \tx -> do
        for_ [second, first'] $ link tx (systemNodeNamed "https") domain
        link tx second "old" old
        Store.setData tx old (inlineContent "fetched")
      importing "/old"
      under `shouldReturn` [(second, "old")]
      edgesIn dir >>= \edges -> [e.sink | e <- edges, e.transition == "old"] `shouldBe` [old]
      importing "/new"
      under `shouldReturn` [(first', "new"), (second, "old")]
      run ("mg " <> show first' <> " " <> show second)
      under `shouldReturn` [(first', "new"), (first', "old"), (second, "merged-into")]
  it "flags no change of a command as an import of node files, such as one of mg or :import" $
    inScratch \scratch -> servingHttp "fetched" \port -> do
      let files = scratch </> "files"
      createDirectory files
      writeFile (files </> "f") ("file" :: ByteString)
      dir <- graphWith scratch [] "mk a; mk b; text c hello"
      for_ [":import " <> files, "mk a/http://127.0.0.1:" <> show port <> "/data", "mg a b", "at c split"] \line -> do
        [[SQLInteger before]] <- operationCount dir
        (code, _, err) <- ge dir ["-e", line]
        (line, code, err) `shouldSatisfy` \(_, c, _) -> c == 0
        reading dir \tx -> do
          flags <- for [1 .. before + 1] \n ->
            storedOperation (connection tx) n <&> fmap checkOperation >>= \case
              Just (Valid _ header) -> pure header.isImport
              other -> fail (show other)
          (line, flags) `shouldBe` (line, False <$ flags)
  it "keeps what a URL led to when its content has changed" $
    inScratch \scratch -> do
      served <- newIORef "first"
      servingHttpWith (\_ -> readIORef served) \port -> do
        dir <- graphWith scratch [] "mk a; mk b; mk c"
        let url = "http://127.0.0.1:" <> show port <> "/data"
            importing parent = do
              (code, _, err) <- ge dir ["-e", "mk " <> parent <> "/" <> url]
              (parent, code, err) `shouldSatisfy` \(_, c, _) -> c == 0
            ledTo = do
              edges <- edgesIn dir
              contents <- dataIn dir
              pure $ sort [d | e <- edges, e.transition == "data", (n, d) <- contents, n == e.sink]
        importing "a"
        ledTo `shouldReturn` ["first"]
        writeIORef served "second"
        importing "b"
        ledTo `shouldReturn` ["first", "second"]
        -- the same content again adds nothing for the URL
        importing "c"
        ledTo `shouldReturn` ["first", "second"]
  it "imports a directory in one operation" $ inScratch \scratch -> do
    dir <- graphWith scratch [] "mk a"
    let files = scratch </> "files"
    createDirectoryIfMissing True (files </> "sub")
    for_ [("a", big "one"), ("b", "two"), ("sub" </> "c", big "three")] \(file, content) ->
      writeFile (files </> file) (content :: ByteString)
    before <- operationCount dir
    ge dir ["-e", ":import " <> files] `shouldReturn` (0, "", "")
    operationCount dir `shouldReturn` oneMore before
    sort . map snd <$> dataIn dir `shouldReturn` [big "one", big "three", "two"]
  it "makes a change of each command of a line and each target of at, up to one that fails" $
    inScratch \scratch -> do
      dir <- graphWith scratch [] "mk a"
      changing dir \tx ->
        for_ [(0, "p", 1), (0, "p", 2), (0, "p", 3), (1, "x", 4), (2, "x", 4)] \(s, l, o) ->
          link tx (smallNID s) l (smallNID o)
      let changesOf command = do
            [[SQLInteger before]] <- operationCount dir
            (code, _, _) <- ge dir ["-e", command]
            [[SQLInteger after]] <- operationCount dir
            pure (code, after - before)
          from n = sort . map (.transition) . filter ((== n) . (.source)) <$> edgesIn dir
      changesOf "mk b; mk c" `shouldReturn` (0, 2)
      changesOf "at p mk y" `shouldReturn` (0, 3)
      changesOf "mk d; rn nothing e; mk f" `shouldReturn` (1, 1)
      from nilNID `shouldReturn` ["a", "b", "c", "d", "p", "p", "p"]
      -- the third target has no x
      changesOf "at p rn x z" `shouldReturn` (1, 2)
      traverse from [smallNID 1, smallNID 2, smallNID 3]
        `shouldReturn` [["y", "z"], ["y", "z"], ["y"]]
  it "writes no change that names a blob before the directory of blobs is flushed" $
    inScratch \scratch -> do
      dir <- graphWith scratch [] "mk a"
      let blobs = blobsDirectory dir
          command = "text b " <> replicate 1100 'x'
      before <- operationCount dir
      -- files can be made in a directory that can't be read, but it can't be
      -- opened to flush it
      flip finally (setFileMode blobs 0o755) do
        setFileMode blobs 0o300
        -- the second time, the file and its directory are there
        for_ [1, 2 :: Int] \time -> do
          (code, _, err) <- ge dir ["-e", command]
          (time, code, err) `shouldSatisfy` \(_, c, _) -> c == 1
          operationCount dir `shouldReturn` before
      blobFiles dir `shouldReturn` [unpack (hashHex (contentHash (replicate 1100 120)))]
      (code, _, err) <- ge dir ["-e", command]
      (code, err) `shouldSatisfy` ((== 0) . fst)
      operationCount dir `shouldReturn` oneMore before
  it "writes no change that names a blob before the directory of its name is flushed" $
    inScratch \scratch -> do
      dir <- graphWith scratch [] "mk a"
      let content = replicate 1100 'x'
          file = blobPath dir (contentHash (encodeUtf8 (pack content)))
          folder = takeDirectory file
      before <- operationCount dir
      -- as another program leaves it that was killed before it flushed anything
      createDirectory folder
      flip finally (setFileMode folder 0o755) do
        setFileMode folder 0o300
        -- the second time, the file is there
        for_ [1, 2 :: Int] \time -> do
          (code, _, err) <- ge dir ["-e", "text b " <> content]
          (time, code, err) `shouldSatisfy` \(_, c, _) -> c == 1
          operationCount dir `shouldReturn` before
          doesFileExist file `shouldReturn` True
      (code, _, err) <- ge dir ["-e", "text b " <> content]
      (code, err) `shouldSatisfy` ((== 0) . fst)
      operationCount dir `shouldReturn` oneMore before
  it "fetches no URL while the graph can't be written" $
    inScratch \scratch -> do
      requests <- newIORef (0 :: Int)
      servingHttpWith (\_ -> modifyIORef' requests (+ 1) $> "fetched") \port -> do
        dir <- graphWith scratch [] "mk a"
        let url = "http://127.0.0.1:" <> show port <> "/data"
            commands = ["mk a/" <> url, "ls " <> url, "at a {sd " <> url <> "}", "mg a " <> url]
        withLogGraph "ge test" (pure ()) dir \g ->
          executeScript g.database "INSERT INTO meta VALUES ('maintenance', 'rebuilding')"
        for_ commands \command -> do
          (code, _, err) <- ge dir ["-e", command]
          (command, code, decodeUtf8 err :: Text)
            `shouldSatisfy` \(_, c, e) -> c == 1 && "graph-in-maintenance" `isInfixOf` e
        readIORef requests `shouldReturn` 0
  it "stores a URL by its domain, and refuses one with a user name" $
    inScratch \scratch -> servingHttp "fetched" \port -> do
      dir <- graphWith scratch [] "mk a"
      let url host rest = "http://" <> host <> ":" <> show port <> rest
      for_ [url "LocalHost" "", url "localhost" "/", url "localhost" "?q=1", url "localhost" "/?q=1"] \u -> do
        (code, _, err) <- ge dir ["-e", "ls " <> u]
        (u, code, err) `shouldBe` (u, 0, "")
      edges <- edgesIn dir
      [domain] <- pure [e.sink | e <- edges, e.source == systemNodeNamed "https"]
      -- one node, since the content is the same
      sort [e.transition | e <- edges, e.source == domain] `shouldBe` ["", "?q=1"]
      before <- operationCount dir
      (code, _, err) <- ge dir ["-e", "mk a/" <> url "me:pass@localhost" "/x"]
      (code, decodeUtf8 err) `shouldSatisfy` \(c, e) -> c == 1 && ("(url-with-user-name)" :: Text) `isInfixOf` e
      operationCount dir `shouldReturn` before
  it "writes nothing to look at a URL that was imported" $
    inScratch \scratch -> servingHttp "fetched" \port -> do
      dir <- graphWith scratch [] "mk a"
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
      dir <- graphWith scratch [] "mk a; mk b"
      let url = "http://127.0.0.1:" <> show port <> "/data"
      for_ ["tag t " <> url, "tag u/" <> url <> " " <> url, "mg " <> url <> " b"] \command -> do
        before <- operationCount dir
        (code, _, err) <- ge dir ["-e", command]
        (command, code, err) `shouldSatisfy` \(_, c, _) -> c == 0
        operationCount dir `shouldReturn` oneMore before
      -- imported once, and merged with b
      edges <- edgesIn dir
      [imported] <-
        pure [e.sink | e <- edges, e.transition == "data"]
      [e.sink | e <- edges, e.source == nilNID, e.transition == "b"]
        `shouldBe` [imported]
  it "imports the URL of sd and swd in their one operation" $
    inScratch \scratch -> servingHttp "fetched" \port -> do
      dir <- graphWith scratch [] "mk a; mk b"
      let url = "http://127.0.0.1:" <> show port <> "/data"
      before <- operationCount dir
      -- the origin's data can't be set, and then nothing is imported
      for_ ["sd ", "swd "] \command -> do
        (code, _, err) <- ge dir ["-e", command <> url]
        (command, code, decodeUtf8 err)
          `shouldSatisfy` \(_, c, e) -> c == 1 && ("(system-node-data)" :: Text) `isInfixOf` e
        operationCount dir `shouldReturn` before
      for_ (zip ["at a {sd " <> url <> "}", "at b {swd " <> url <> "}"] (drop 1 (iterate oneMore before))) \(command, count) -> do
        (code, _, err) <- ge dir ["-e", command]
        (command, code, err) `shouldSatisfy` \(_, c, _) -> c == 0
        operationCount dir `shouldReturn` count
      -- a and b, since the imported node gave b its data
      map snd <$> dataIn dir `shouldReturn` ["fetched", "fetched"]
  it "reads what its paths reach in the transaction that writes" $ inScratch \scratch -> do
    dir <- graphWith scratch [] "mk b; mk c"
    [b, c] <- traverse (childOf dir nilNID) ["b", "c"]
    environment <- geEnvironment scratch <$> getEnvironment
    let config =
          proc "ge" [dir, "-e", "mk " <> show b <> "/x"]
            & setEnv environment
            & setStdin nullStream
            & setStdout nullStream
            & setStderr nullStream
    withLogGraph "ge test" (pure ()) dir \g -> do
      -- another program merges b into c while mk waits for it to end
      p <- withTransaction g Writing id \tx -> do
        p <- startProcess config
        eventuallyWithin 20 (doesFileExist (waitingEditLockFile dir)) `shouldReturn` True
        Store.insertEdge tx (Edge b mergedIntoNID c)
        pure p
      waitExitCode p `shouldReturn` ExitSuccess
    edges <- edgesIn dir
    [e.source | e <- edges, e.transition == "x"] `shouldBe` [c]
  it "writes only what dedup changes: nothing for a label with one target" $
    inScratch \scratch -> do
      dir <- graphWith scratch [] "mk d; mk f; cl f d; mk e"
      before <- operationCount dir
      ge dir ["-e", "dedup e"] `shouldReturn` (0, "", "")
      operationCount dir `shouldReturn` before
      targets <-
        edgesIn dir <&> \edges ->
          set [e.sink | e <- edges, e.source == nilNID, e.transition == "d"]
      actions <- actionsOf dir "dedup d"
      length actions `shouldBe` 4
      set [e | Removed e <- actions]
        `shouldBe` mapSet (Edge nilNID "d") (targets :: Set NID)
      set [(e.source, e.transition) | Added e <- actions]
        `shouldBe` set [(nilNID, "d1"), (nilNID, "d2")]
      set [e.sink | Added e <- actions] `shouldBe` targets
  it "writes neither edges nor data that stay" $ inScratch \scratch -> do
    let dir = scratch </> "g"
        (a, b, c) = (smallNID 1, smallNID 2, smallNID 3)
        version = "^" <> unpack (take 6 (hashHex (contentHash "same")))
    createLogGraph dir
    changing dir \tx -> do
      ensureSystemNodes tx
      for_ [("a", a), ("b", b), ("c", c)] \(l, n) -> link tx nilNID l n
      link tx b "n" (smallNID 4)
      for_ [a, b] \n -> Store.setData tx n (inlineContent "same")
    before <- operationCount dir
    for_ ["at a {sd " <> show b <> "}", "at a {sd @}", "at a {swd " <> show b <> "}", "at a {sd " <> version <> "}", "at c {sd ^deleted}", "rn a a", "cl a a", "mv a @", "cp a @"] \command -> do
      (code, _, err) <- ge dir ["-e", command]
      count <- operationCount dir
      (command, code, err, count) `shouldBe` (command, 0, "", before)
    -- the data of the node that survives stays, and is not set again
    merged <- actionsOf dir "mg a c"
    merged
      `shouldMatchList` [ Removed (Edge nilNID "c" c),
                          Added (Edge nilNID "c" a),
                          Added (Edge c "merged-into" a),
                          RemovedNode c,
                          AddedNode a
                        ]
    -- of a rename to several nodes, the edge that is there already stays
    renamed <- actionsOf dir "rn --all-parents b/n */n"
    renamed `shouldBe` [Added (Edge a "n" (smallNID 4))]
  it "writes only what rn and mv change" $ inScratch \scratch -> do
    dir <- graphWith scratch [] "mk r; mk t; cl t u; mk m/n; mk o"
    t <- childOf dir nilNID "t"
    m <- childOf dir nilNID "m"
    n <- childOf dir m "n"
    o <- childOf dir nilNID "o"
    before <- operationCount dir
    -- a rename or a move to where the edge is changes nothing
    ge dir ["-e", "rn r r; mv m/n m"] `shouldReturn` (0, "", "")
    operationCount dir `shouldReturn` before
    -- a rename to an edge that is there adds that again, so that it outlives
    -- a concurrent removal
    renamed <- actionsOf dir "rn t u"
    renamed `shouldBe` [Removed (Edge nilNID "t" t), Added (Edge nilNID "u" t)]
    moved <- actionsOf dir "mv m/n o"
    [e | Removed e <- moved] `shouldBe` [Edge m "n" n]
    [e | Added e <- moved] `shouldBe` [Edge o "n" n]
    length moved `shouldBe` 2
    -- an edge that is there is added again also if it is one that is moved
    _ <- ge dir ["-e", "cp o/n m"]
    actions <- actionsOf dir "mv (m | o)/n o"
    actions `shouldBe` [Removed (Edge m "n" n), Added (Edge o "n" n)]

  it "adds the edges of cl, cp and dd also where they are, so that they outlive a concurrent removal" $
    inScratch \scratch -> do
      dir <- graphWith scratch [] "mk t; cl t u; mk m; cp t m; mk d; mk e; mk f; cl e d; cl f d; dd d; cl d1 d; cl d2 d"
      t <- childOf dir nilNID "t"
      m <- childOf dir nilNID "m"
      actionsOf dir "cl t u" `shouldReturn` [Added (Edge nilNID "u" t)]
      actionsOf dir "cp t m" `shouldReturn` [Added (Edge m "t" t)]
      before <- edgesIn dir
      let numbered = filter (\e -> e.transition `elem` ["d1", "d2", "d3"]) before
      length numbered `shouldBe` 3
      actions <- actionsOf dir "dd d"
      set [e | Added e <- actions] `shouldBe` set [e | e <- numbered, e.transition /= "d3"]

-- | What can be wrong with the file of a label's text
data Fault = Fault
  { name :: Text,
    -- | what makes it so, given the file
    breakFile :: FilePath -> IO (),
    -- | what the note about it says, given the graph
    reason :: FilePath -> Text,
    -- | what the error of a command that needs the text has
    code :: Text
  }

faults :: [Fault]
faults =
  [ Fault
      "missing"
      removeFile
      (\dir -> dataOf <> " is missing: there is no file " <> file dir <> " (blob-missing)")
      "(blob-missing)",
    Fault
      "damaged"
      (`writeFile` "wrong")
      ( \dir ->
          dataOf
            <> " is damaged on this device: "
            <> file dir
            <> " doesn't hold what its name says (blob-damaged "
            <> hashHex (contentHash longBytes)
            <> ")"
      )
      "(blob-damaged ",
    Fault
      "no permission"
      (`setFileMode` 0)
      (unreadable "there is no permission for it (errno 13)")
      "(blob-not-readable)",
    Fault
      "a directory"
      (\path -> removeFile path >> createDirectory path)
      (unreadable "the system could not do it: is a directory (inappropriate type)")
      "(blob-not-readable)"
  ]
  where
    file dir = pack (blobPath dir (contentHash longBytes))
    dataOf = "the data of " <> tshow longLabel
    unreadable why dir = dataOf <> ": can't read " <> file dir <> " (blob-not-readable): " <> why

breaking :: Fault -> FilePath -> IO ()
breaking fault dir = fault.breakFile (blobPath dir (contentHash longBytes))

-- | The label in 'withLongLabel' whose text is a blob, and the text
longLabel :: NID
longLabel = smallNID 60

longBytes :: ByteString
longBytes = replicate 1100 120

-- | A graph in which the origin has the edges "hub" to @10 and "other" to @11,
-- and @10 has 'longLabel' to @1 and "xy" to @2
withLongLabel :: (FilePath -> IO a) -> IO a
withLongLabel action = withSystemTempDirectory "ge-long-label" \scratch -> do
  let dir = scratch </> "g"
  createLogGraph dir
  withLogGraph "ge test" (pure ()) dir \g -> do
    storeBlobsFor g [longBytes]
    withTransaction g Writing id \tx -> do
      ensureSystemNodes tx
      Store.insertEdge tx (Edge plainLabelsNID longLabel longLabel)
      Store.setBytes tx longLabel longBytes
      link tx nilNID "hub" (smallNID 10)
      link tx nilNID "other" (smallNID 11)
      Store.insertEdge tx (Edge (smallNID 10) longLabel (smallNID 1))
      link tx (smallNID 10) "xy" (smallNID 2)
  action dir

-- | Do as the sync service does once a blob is wanted: store this one
bringing :: FilePath -> ByteString -> IO ()
bringing dir content = withLogGraph "ge test" (pure ()) dir go
  where
    go g =
      query g.database "SELECT hash FROM blob_want" [] >>= \case
        [] -> threadDelay 20000 >> go g
        _ -> do
          _ <- storeBlob dir (fromStrict content)
          execute g.database "DELETE FROM blob_want" []
          postChange

-- | How commands treat labels, which are nodes in a SQLite graph
-- (docs/storage-sync/labels-and-system-nodes.md)
spec_labelsInCommands :: Spec
spec_labelsInCommands = do
  let ge dir line = geWith [] dir ["-e", line]
      -- what a listing writes for each line, without colors
      listed dir line = do
        (_, out, _) <- ge dir line
        pure . map (T.takeWhile (/= ' ')) . lines . withoutColors $ decodeUtf8 out
      -- a graph in which the origin has an edge labelled by the plain label
      -- "author" to @1, and one by a node with that name to @2
      withAuthors action = withSystemTempDirectory "ge-labels" \scratch -> do
        let dir = scratch </> "g"
        createLogGraph dir
        plain <- changing dir \tx -> do
          ensureSystemNodes tx
          link tx semantic "unused" nilNID
          (name, _) <- plainLabelFor tx (getStdRandom uniform) "a name"
          Store.insertEdge tx (Edge semantic nameLabelNID name)
          Store.insertEdge tx (Edge nilNID semantic (smallNID 2))
          link tx nilNID "author" (smallNID 1)
          fst <$> plainLabelFor tx (getStdRandom uniform) "author"
        () <- action dir plain
        logGivesTables dir
      semantic = smallNID 50
      index dir = ge dir ("mk %system-nodes/labels/author/" <> show semantic)
      -- the edges that aren't of labels, with new nodes and labels as such
      edgesIn :: FilePath -> IO (Set (NID, Text, Maybe NID))
      edgesIn dir = reading dir \tx -> do
        edges <- filter ((/= plainLabelsNID) . (.source)) . toList <$> Store.allEdges (connection tx)
        setFromList <$> for edges \e -> do
          text <-
            if e.transition == longLabel
              then pure "long"
              else labelAsTyped . Label e.transition <$> labelInfo tx e.transition
          pure (e.source, text, justIfTrue (e.sink `elem` map smallNID [0 .. 99]) e.sink)
  it "creates nothing for a text that several indexed labels have" $ withAuthors \dir plain -> do
    changing dir \tx -> for_ [semantic, smallNID 51] \l -> Store.insertEdge tx (Edge labelsNID plain l)
    before <- sqliteContents dir
    (code, out, err) <- ge dir "mk new/author"
    (code, out) `shouldBe` (1, "")
    for_ ["(AmbiguousLabel)", tshow semantic, tshow (smallNID 51)] \part ->
      (decodeUtf8 err :: Text) `shouldSatisfy` isInfixOf part
    (== before) <$> sqliteContents dir `shouldReturn` True
  it "says how many plain labels a command created" $ withAuthors \dir _ -> do
    ge dir "mk x/y & x/author"
      `shouldReturn` (0, "created 3 new nodes and 3 new edges\ncreated 2 plain labels\n", "")
    ge dir "mk author/x"
      `shouldReturn` (0, "created 1 new node and 1 new edge\n", "")
  it "writes a label that a text doesn't find with its id, and takes it back" $
    withAuthors \dir _ -> do
      let typed = "\"a name\"" <> tshow semantic
      ge dir ("ls " <> unpack typed) >>= \(code, out, _) -> do
        code `shouldBe` 0
        out `shouldSatisfy` (encodeUtf8 (tshow (smallNID 2)) `isInfixOf`)
      (_, out, _) <- ge dir "ls *"
      withoutColors (decodeUtf8 out) `shouldSatisfy` (typed `isInfixOf`)
      listed dir "ls 'a name'" `shouldReturn` []
  it "finds both the plain label and what the index has under a text" $
    withAuthors \dir plain -> do
      listed dir "ls author" `shouldReturn` ["author"]
      (code, _, err) <- index dir
      (code, err) `shouldBe` (0, "")
      sort
        <$> listed dir "ls author"
          `shouldReturn` sort ["\"a", "author" <> tshow plain]
      -- a new edge gets the label that the index has
      _ <- ge dir "mk new/author"
      edges <- reading dir (Store.allEdges . connection)
      length [() | e <- toList edges, e.transition == semantic] `shouldBe` 2
  it "gives a new entry of the index a plain key, however its path gets to labels" $
    withAuthors \dir plain -> do
      let labels = show labelsNID
          (one, two) = (smallNID 7, smallNID 8)
          entry = Edge labelsNID plain one
          -- what a line adds, which is then removed again
          adds line expected = do
            before <- changing dir (Store.allEdges . connection)
            (code, _, err) <- ge dir line
            (line, code, err) `shouldBe` (line, 0, "")
            after <- changing dir (Store.allEdges . connection)
            let added = filter (`notElem` before) (toList after)
            (line, added) `shouldBe` (line, expected)
            changing dir \tx -> traverse_ (Store.removeEdge tx) added
      changing dir \tx -> do
        Store.insertEdge tx (Edge labelsNID plain semantic)
        link tx nilNID "x" one
        link tx nilNID "index" labelsNID
        link tx nilNID "b" two
        for_ [labelsNID, two] (link tx nilNID "both")
      for_
        [ "mk %system-nodes/labels/author/" <> show one,
          "mk index/author/" <> show one,
          "mk both/" <> labels <> "/author/" <> show one,
          "mk " <> labels <> "/author/" <> show one,
          "at index mk author/" <> show one,
          "mk " <> show one <> "/~author/" <> labels,
          "mk (index & " <> show one <> "/~author)/@",
          "at x mk (~author & " <> show nilNID <> "/index)/@",
          "cl x index/author",
          "at index {cl " <> show nilNID <> "/x author}"
        ]
        (`adds` [entry])
      for_ ["mk b/author/" <> show one, "mk (b & " <> show one <> "/~author)/@", "at b mk author/" <> show one, "cl x b/author"] $
        (`adds` [Edge two semantic one])
      ge dir "at index text author new" >>= \(code, _, err) -> (code, err) `shouldBe` (0, "")
      changing dir (\tx -> length . (.indexed) <$> labelsWithText (connection tx) "author") `shouldReturn` 2
  it "says of a path to labels and to another node which label the edge would have" $
    withAuthors \dir plain -> do
      changing dir \tx -> do
        Store.insertEdge tx (Edge labelsNID plain semantic)
        for_ [labelsNID, smallNID 2] (link tx nilNID "both")
      (code, _, err) <- ge dir ("mk both/author/" <> show (smallNID 1))
      code `shouldBe` 1
      for_
        [ (smallNID 2, "a name"),
          (labelsNID, "author")
        ]
        \(from, label) ->
          decodeUtf8 err
            `shouldSatisfy` isInfixOf
              ("creates: " <> tshow from <> " -\"" <> label <> "\"-> " <> tshow (smallNID 1) <> "\n")
  it "refuses a text with the id of a label that doesn't have it" $
    withAuthors \dir plain -> do
      (code, _, err) <- ge dir ("ls editor" <> show plain)
      code `shouldBe` 1
      decodeUtf8 err `shouldSatisfy` (("(label-has-other-text)" :: Text) `isInfixOf`)
  it "takes the edges of every twin of a label away, and of one that has an id" $
    withSystemTempDirectory "ge-labels" \scratch -> do
      let dir = scratch </> "g"
          (p1, p2) = (smallNID 60, smallNID 61)
          edges = reading dir \tx -> Store.edgesOf (connection tx) Store.AsSource nilNID
          restore = changing dir \tx -> do
            traverse_ (Store.removeEdge tx) =<< Store.edgesOf (connection tx) Store.AsSource nilNID
            for_ [p1, p2] \p -> Store.insertEdge tx (Edge nilNID p (smallNID 1))
          run line = do
            (code, _, err) <- ge dir line
            (line, code, err) `shouldBe` (line, 0, "")
      createLogGraph dir
      changing dir \tx -> do
        ensureSystemNodes tx
        for_ [p1, p2] \p -> do
          Store.insertEdge tx (Edge plainLabelsNID p p)
          Store.setBytes tx p "a"
      let leavesAfter line expected = do
            restore
            run line
            left <- edges
            (line, map (.transition) left) `shouldBe` (line, expected)
      "rm a" `leavesAfter` []
      ("rm a" <> show p2) `leavesAfter` [p1]
      -- a rename to a text that the label has already changes nothing
      "rn a a" `leavesAfter` [p1, p2]
      ("rn a" <> show p2 <> " a") `leavesAfter` [p1, p2]
      ("rn a a" <> show p1) `leavesAfter` [p1]
      restore
      run "rn a b"
      map (.sink) <$> edges `shouldReturn` [smallNID 1]
      listed dir "ls *" `shouldReturn` ["b"]
  it "leaves the text of a label when its edges get another one" $ withAuthors \dir _ -> do
    let texts = reading dir \tx -> do
          labels <- filterM (isPlainLabel (connection tx)) . toList =<< Store.allNodes (connection tx)
          for labels \n -> (n,) <$> labelInfo tx n
    changing dir \tx ->
      for_ [3, 4] \n -> link tx (smallNID 1) "author" (smallNID n)
    for_ ["rn author writer", "cl writer editor", "mv writer/author editor", "at editor {dd author}"] \line -> do
      before <- texts
      (code, _, err) <- ge dir line
      (line, code, err) `shouldBe` (line, 0, "")
      after <- texts
      (line, [t | t@(n, _) <- after, n `elem` map fst before]) `shouldBe` (line, before)
  it "leaves the twins of a label whose text vi changes" $ withAuthors \dir _ -> do
    let (p1, p2) = (smallNID 60, smallNID 61)
    changing dir \tx ->
      for_ [(p1, 3), (p2, 4)] \(p, n) -> do
        Store.insertEdge tx (Edge plainLabelsNID p p)
        Store.setBytes tx p "old"
        Store.insertEdge tx (Edge nilNID p (smallNID n))
    geWith [("EDITOR", "sh -c 'printf new > $0'"), ("VISUAL", "")] dir ["-e", "at " <> show p1 <> " vi"]
      `shouldReturn` (0, "", "")
    listed dir "ls new" `shouldReturn` ["new"]
    listed dir "ls old" `shouldReturn` ["old"]
    -- which are no twins any more
    ge dir "rm old" `shouldReturn` (0, "deleted 1 edge\n", "")
    listed dir "ls new" `shouldReturn` ["new"]
    listed dir "ls old" `shouldReturn` ["no"]
  it "counts the twins of a key as one, and takes an entry from all of them" $
    withAuthors \dir plain -> do
      let twin = smallNID 60
          run line = ge dir line >>= \(code, _, err) -> (line, code, err) `shouldBe` (line, 0, "")
          labelOf parent = do
            run ("mk " <> parent <> "/author")
            changing dir \tx -> do
              edges <- toList <$> Store.allEdges (connection tx)
              node <- Store.edgesOf (connection tx) Store.AsSource nilNID
              texts <- for node \e -> (,e.sink) . shownText . Label e.transition <$> labelInfo tx e.transition
              pure [e.transition | (Just t, n) <- texts, t == pack parent, e <- edges, e.source == n]
          entries = changing dir \tx -> filter ((== semantic) . (.sink)) <$> Store.edgesOf (connection tx) Store.AsSource labelsNID
      -- the entry has the key that comes second
      changing dir \tx -> do
        Store.insertEdge tx (Edge plainLabelsNID twin twin)
        Store.setBytes tx twin "author"
        Store.insertEdge tx (Edge labelsNID plain semantic)
      labelOf "x" `shouldReturn` [semantic]
      changing dir \tx -> Store.insertEdge tx (Edge labelsNID twin semantic)
      labelOf "y" `shouldReturn` [semantic]
      changing dir (`labelInfo` semantic) >>= \case
        OtherLabel {keys} -> keys `shouldBe` setFromList [LabelText "author"]
        other -> fail (show other)
      run ("rm %system-nodes/labels/author/" <> show semantic)
      entries `shouldReturn` []
      labelOf "z" `shouldReturn` [twin]
  it "has no labels or plain-labels in node files" $
    againIfKilled . withSystemTempDirectory "ge-files" $ \scratch -> do
      let dir = scratch </> "g"
          state' = (,) <$> nodeFilesContents dir <*> (sort <$> listDirectory dir)
      _ <- geWith [] dir ["--new", "-e", "mk a/b"]
      before <- state'
      for_ [labelsNID, plainLabelsNID] \n ->
        for_ ["mk " <> show n <> "/author", "tag " <> show n <> "/author a", "cp a " <> show n, "mv a/b " <> show n] \line -> do
          (code, _, _) <- ge dir line
          (line, code) `shouldBe` (line, 1)
          after <- state'
          (line, after) `shouldBe` (line, before)
      -- there it is a name like any other
      ge dir "mk %system-nodes/labels/a" >>= \(code, _, _) -> code `shouldBe` 0
      (contents, _) <- state'
      [labels] <- pure [e.sink | e <- toList contents.edges, e.transition == "labels"]
      labels `shouldNotBe` labelsNID
      length [() | e <- toList contents.edges, e.source == labels, e.transition == "a"] `shouldBe` 1
  it "writes no types in node files" $
    againIfKilled . withSystemTempDirectory "ge-files" $ \scratch -> servingHttp "fetched" \port -> do
      let dir = scratch </> "g"
          files = scratch </> "files"
      _ <- geWith [] dir ["--new", "-e", "mk a; mk b"]
      createDirectory files
      writeFile (files </> "a.txt") ("one" :: ByteString)
      for_ ["text c hello", "at a desc hello", "at b vi", ":import " <> files, "mk d/http://127.0.0.1:" <> show port <> "/e.txt"] \line -> do
        (code, _, err) <- geWith [("EDITOR", "sh -c 'echo new > $0'"), ("VISUAL", "")] dir ["-e", line]
        (line, code, err) `shouldBe` (line, 0, "")
      contents <- nodeFilesContents dir
      sort (toList contents.nodeData) `shouldBe` ["fetched", "hello", "hello", "new\n", "one"]
      [e | e <- toList contents.edges, e.source `elem` [mimeTypesNID, fileExtensionsNID]] `shouldBe` []
  it "labels an edge with the first of several twins, not the hierarchy's own" $
    withAuthors \dir _ -> do
      changing dir \tx -> do
        Store.insertEdge tx (Edge plainLabelsNID (smallNID 60) (smallNID 60))
        Store.setBytes tx (smallNID 60) "tags"
      let own = lookup "tags" hierarchyLabels
      (code, _, err) <- ge dir "mk new/tags"
      (code, err) `shouldBe` (0, "")
      edges <- reading dir (Store.allEdges . connection)
      -- (the other one is the edge of the hierarchy itself)
      length [() | e <- toList edges, Just e.transition == own, e.source /= plainLabelsNID]
        `shouldBe` 1
      length [() | e <- toList edges, e.transition == smallNID 60, e.source /= plainLabelsNID]
        `shouldBe` 1
  it "describes nodes whatever the user calls the label for that" $
    withAuthors \dir _ -> do
      ge dir "at author desc earlier" >>= \(code, _, err) -> (code, err) `shouldBe` (0, "")
      changing dir \tx ->
        for_ (lookup "description" hierarchyLabels) \own -> Store.setBytes tx own "note"
      -- one that was written before stays one
      ge dir "at author/note cat" `shouldReturn` (0, "earlier", "")
      ge dir "at author desc hello" >>= \(code, _, err) -> (code, err) `shouldBe` (0, "")
      (_, out, _) <- ge dir "ls author/note"
      decodeUtf8 out `shouldSatisfy` (("note" :: Text) `isInfixOf`)
      (_, none, _) <- ge dir "ls author/description"
      none `shouldBe` "no targets\n"
  it "tags with the first of several nodes that are one tag" $
    withAuthors \dir _ -> do
      changing dir \tx ->
        for_ [71, 70] \n -> link tx tagsNID "t" (smallNID n)
      ge dir ("tag #t " <> show (smallNID 1)) `shouldReturn` (0, "", "")
      edges <- reading dir \tx ->
        Store.edgesOf (connection tx) Store.AsSink (smallNID 1)
      [e.source | e <- edges, e.transition == memberLabelNID] `shouldBe` [smallNID 70]
      listed dir ("ls #t/" <> show memberLabelNID) >>= \ls -> length ls `shouldBe` 1
  it "says how many labels have a text that isn't on this device" $
    withAuthors \dir _ -> do
      let long = replicate 1100 'x'
      (code, _, err) <- ge dir ("mk " <> long)
      (code, err) `shouldBe` (0, "")
      ge dir "ls" >>= \(_, _, quiet) -> quiet `shouldBe` ""
      removeFile (blobPath dir (contentHash (encodeUtf8 (pack long :: Text))))
      (_, out, note) <- ge dir "ls"
      decodeUtf8 out `shouldSatisfy` (("*@" :: Text) `isInfixOf`)
      decodeUtf8 note
        `shouldSatisfy` (("the text of 1 label can't be read (label-text-not-readable):\n" :: Text) `isInfixOf`)
      -- a synced graph's texts are fetched
      withLogGraph "ge test" (pure ()) dir \g ->
        execute g.database "UPDATE meta SET value = 'synced' WHERE key = 'mode'" []
      (_, _, note') <- ge dir "ls"
      decodeUtf8 note'
        `shouldSatisfy` (("(label-text-missing); no sync service is running\n" :: Text) `isInfixOf`)
      asEngine dir do
        (_, _, note'') <- ge dir "ls"
        decodeUtf8 note''
          `shouldSatisfy` (("(label-text-missing); it is being fetched\n" :: Text) `isInfixOf`)
      -- also when nothing can be written
      withLogGraph "ge test" (pure ()) dir \g ->
        execute g.database "INSERT INTO meta VALUES ('maintenance', 'rebuilding')" []
      (code', _, note''') <- ge dir "ls"
      code' `shouldBe` 0
      decodeUtf8 note'''
        `shouldSatisfy` (("(label-text-missing)\n" :: Text) `isInfixOf`)
  it "finds and uses a label whose long text isn't on this device" $
    withAuthors \dir _ -> do
      let long = replicate 1100 'x'
          digest = contentHash (encodeUtf8 (pack long :: Text))
      (code, _, err) <- ge dir ("mk " <> long <> "; mk y")
      (code, err) `shouldBe` (0, "")
      let labels = reading dir (fmap toList . (`Store.nodesWithContent` digest) . connection)
      [label] <- labels
      removeFile (blobPath dir digest)
      listed dir ("ls " <> long) `shouldReturn` ["*" <> tshow label]
      (code', _, err') <- ge dir ("mk y/" <> long)
      (code', err') `shouldSatisfy` ((== 0) . fst)
      listed dir ("ls y/" <> long) `shouldReturn` ["y/*" <> tshow label]
      labels `shouldReturn` [label]
  it "goes on without a label text that it can't read, and says why" $
    for_ faults \fault -> withLongLabel \dir -> do
      breaking fault dir
      let says part text = (fault.name, decodeUtf8 text) `shouldSatisfy` ((part :: Text) `isInfixOf`) . snd
          why = " can't be read (label-text-not-readable):\n  " <> fault.reason dir <> "\n"
          failing line = do
            (code, out, err) <- ge dir line
            (fault.name, line, code, out) `shouldBe` (fault.name, line, 1, "")
            says fault.code err
      (code, _, note) <- ge dir "ls hub/*"
      (fault.name, code) `shouldBe` (fault.name, 0)
      says ("the text of 1 label" <> why) note
      decodeUtf8 note `shouldNotSatisfy` (("not on this device" :: Text) `isInfixOf`)
      listed dir "ls hub/*" `shouldReturn` ["hub/xy", "hub/*" <> tshow longLabel]
      (code', _, note') <- ge dir "ls hub/regex:'^x'"
      code' `shouldBe` 0
      says ("a regex skipped 1 label whose text" <> why) note'
      listed dir "ls hub/regex:'^x'" `shouldReturn` ["hub/xy"]
      -- only what asks for the text fails
      failing "ls hub/%override({label-texts = wait}, regex:'^x')"
      failing "ls %override({label-texts = wait}, hub/*)"
      failing ("at " <> show longLabel <> " cat")
  it "has the sync service bring a missing or damaged label text, not one it can't read" $
    for_ faults \fault -> withLongLabel \dir -> do
      breaking fault dir
      withLogGraph "ge test" (pure ()) dir \g ->
        execute g.database "UPDATE meta SET value = 'synced' WHERE key = 'mode'" []
      let isThere = fault.code == "(blob-not-readable)"
      (code, _, note) <- ge dir "ls hub/*"
      let has text = text `isInfixOf` (decodeUtf8 note :: Text)
      (fault.name, code) `shouldBe` (fault.name, 0)
      (fault.name, has "(label-text-missing); no sync service", has fault.code)
        `shouldBe` (fault.name, not isThere, isThere)
      (code', _, err) <- ge dir "ls hub/%override({label-texts = wait}, regex:'^x')"
      code' `shouldBe` 1
      decodeUtf8 err `shouldSatisfy` ((if isThere then fault.code else "(sync-service-not-running)") `isInfixOf`)
      wants <- withLogGraph "ge test" (pure ()) dir \g -> query g.database "SELECT hash FROM blob_want" []
      (fault.name, wants) `shouldBe` (fault.name, [[SQLBlob (contentHash longBytes)] | not isThere])
  it "has the sync service bring only the label texts that it can" $ withLongLabel \dir -> do
    let other = big "xyz"
    withLogGraph "ge test" (pure ()) dir \g -> do
      storeBlobsFor g [other]
      withTransaction g Writing id \tx -> link tx (smallNID 10) (decodeUtf8 other) (smallNID 3)
      execute g.database "UPDATE meta SET value = 'synced' WHERE key = 'mode'" []
    traverse_ (`breaking` dir) (find ((== "no permission") . (.name)) faults)
    removeFile (blobPath dir (contentHash other))
    (code, _, note) <- ge dir "ls hub/*"
    code `shouldBe` 0
    for_ ["the text of 1 label is not on this device", "the text of 1 label can't be read"] \part ->
      decodeUtf8 note `shouldSatisfy` ((part :: Text) `isInfixOf`)
    withLogGraph "ge test" (pure ()) dir \g ->
      query g.database "SELECT hash FROM blob_want" [] `shouldReturn` [[SQLBlob (contentHash other)]]
  it "fails if too many files are open to read a label text" $ withLongLabel \dir -> do
    -- with fewer files ge doesn't come to the text, and with more it reads it
    results <- for [4 .. 32 :: Int] \files ->
      runningGe [] $
        proc "sh" ["-c", "ulimit -n " <> show files <> " && exec ge \"$@\"", "sh", dir, "-e", "ls hub/*"]
    [err | (0, _, err) <- results, "label-text" `isInfixOf` err] `shouldBe` []
    [err | (1, _, err) <- results, "(blob-not-readable)" `isInfixOf` err] `shouldNotBe` []
  it "skips a label whose text is too long in a regex, and says so only there" $ withLongLabel \dir -> do
    let tooLong = smallNID 61
        text = replicate 70000 120 :: ByteString
        note = "a regex skipped 1 label whose text can't be read (label-text-not-readable):\n  the text of *" <> tshow tooLong <> " is too long: over 64 KiB (label-text-too-long)\n"
    withLogGraph "ge test" (pure ()) dir \g -> do
      storeBlobsFor g [text]
      withTransaction g Writing id \tx -> do
        Store.insertEdge tx (Edge plainLabelsNID tooLong tooLong)
        Store.setBytes tx tooLong text
        Store.insertEdge tx (Edge (smallNID 10) tooLong (smallNID 3))
    for_ ["ls hub/*", "ls %override({label-texts = wait}, hub/*)"] \line -> do
      (code, out, err) <- ge dir line
      (line, code, decodeUtf8 err) `shouldBe` (line, 0, "" :: Text)
      decodeUtf8 out `shouldSatisfy` (("*" <> tshow tooLong) `isInfixOf`)
    -- waiting for it can't help, so that doesn't get past the refusal
    before <- edgesIn dir
    for_ ["rn hub/regex:'^y' new", "rn hub/%override({label-texts = wait}, regex:'^y') new"] \line -> do
      (code, _, err) <- ge dir line
      (line, code) `shouldBe` (line, 1)
      for_ ["(label-skipped)", "(label-text-too-long)", "*" <> tshow tooLong] \part ->
        decodeUtf8 err `shouldSatisfy` (part `isInfixOf`)
      decodeUtf8 err `shouldNotSatisfy` (("label-texts = wait" :: Text) `isInfixOf`)
      edgesIn dir `shouldReturn` before
    for_ ["ls hub/regex:'^x'", "ls hub/%override({label-texts = wait}, regex:'^x')", "rm hub/regex:'^x'"] \line -> do
      (code, _, err) <- ge dir line
      (line, code, decodeUtf8 err) `shouldBe` (line, 0, note)
    listed dir "ls hub/*" `shouldReturn` ["hub/*" <> tshow tooLong]
    (renamed, _, _) <- ge dir ("rn hub/*" <> show tooLong <> " new")
    renamed `shouldBe` 0
    listed dir "ls new" `shouldReturn` ["new"]
  it "finds a label by its text and id also without the file of the text" $
    for_ faults \fault -> withLongLabel \dir -> do
      breaking fault dir
      let long = unpack (decodeUtf8 longBytes :: Text)
      listed dir ("ls hub/" <> long <> show longLabel) `shouldReturn` ["hub/*" <> tshow longLabel]
      for_ ["y" <> long, "xy"] \other -> do
        (code, _, err) <- ge dir ("ls hub/" <> other <> show longLabel)
        code `shouldBe` 1
        decodeUtf8 err `shouldSatisfy` (("(label-has-other-text)" :: Text) `isInfixOf`)
  it "finds a label by its id and a text that is too long to be read" $
    withAuthors \dir _ -> do
      let long = replicate 65537 'a'
      withLogGraph "ge test" (pure ()) dir \g -> do
        storeBlobsFor g [encodeUtf8 (pack long)]
        withTransaction g Writing id \tx -> do
          Store.insertEdge tx (Edge plainLabelsNID longLabel longLabel)
          Store.setBytes tx longLabel (encodeUtf8 (pack long))
          Store.insertEdge tx (Edge nilNID longLabel (smallNID 3))
      listed dir ("ls " <> long <> show longLabel) `shouldReturn` ["*" <> tshow longLabel]
  it "changes and deletes edges only by what it knows of a label without its text" do
    let (hub, other, a, b) = (smallNID 10, smallNID 11, smallNID 1, smallNID 2)
        long = (hub, "long", Just a)
        short = (hub, "xy", Just b)
        -- what each command removes and adds; one that changes nothing fails,
        -- but for rm and mv
        cases =
          [ ("rm hub/regex:'^x'", 0, [short], []),
            ("rm hub/regex:'^xx'", 0, [], []),
            ("mv hub/regex:'^x' other", 0, [short], [(other, "xy", Just b)]),
            ("mv hub/regex:'^xx' other", 0, [], []),
            ("rn hub/regex:'^xx' new", 1, [], []),
            ("cl hub/regex:'^xx' new", 1, [], []),
            ("mk hub/regex:'^xx'/child", 1, [], []),
            ("rm hub/*", 0, [long, short], []),
            ("mv hub/* other", 0, [long, short], [(other, "long", Just a), (other, "xy", Just b)]),
            ("rn hub/*/" <> show a <> " new", 0, [long], [(nilNID, "new", Just a)]),
            ("cl hub/*/" <> show a <> " new", 0, [], [(nilNID, "new", Just a)]),
            ("mk hub/*/" <> show a <> "/child", 0, [], [(a, "child", Nothing)])
          ]
    for_ cases \(line, exits, removed, added) -> withLongLabel \dir -> do
      traverse_ (`breaking` dir) (find ((== "no permission") . (.name)) faults)
      before <- edgesIn dir
      (code, _, _) <- ge dir line
      after <- edgesIn dir
      (line, code, before `difference` after, after `difference` before)
        `shouldBe` (line, exits, setFromList removed, setFromList added)
  it "refuses to change the one place that a path leads to if a regex skipped a label" $
    for_ (filter ((`elem` ["missing", "no permission"]) . (.name)) faults) \fault -> do
      let one = "hub/regex:'^x'"
          -- in a synced graph, whose missing texts could be wanted
          breakingSynced dir = do
            breaking fault dir
            withLogGraph "ge test" (pure ()) dir \g ->
              execute g.database "UPDATE meta SET value = 'synced' WHERE key = 'mode'" []
      withLongLabel \dir -> do
        breakingSynced dir
        before <- edgesIn dir
        for_
          [ "rn " <> one <> " new",
            "cl " <> one <> " new",
            "rn --all-parents " <> one <> " new",
            "rn other " <> one <> "/new",
            "rn other %targets(" <> one <> ")/new",
            "rn %targets(hub/regex:'^x')/child new",
            "mk " <> one <> "/child",
            "mk %targets(" <> one <> ")/child",
            "tag " <> one <> " other",
            "tag new " <> one,
            "tag new %targets(" <> one <> ")",
            "tag new %all(" <> one <> ")",
            "mv other " <> one,
            "mv other %targets(" <> one <> ")",
            "mv other %all(" <> one <> ")",
            "cp other " <> one,
            "sd " <> one,
            "swd " <> one,
            "mg --keep " <> one <> " other"
          ]
          \line -> do
            (code, out, err) <- ge dir line
            (fault.name, line, code, out) `shouldBe` (fault.name, line, 1, "")
            let says part = (line, decodeUtf8 err) `shouldSatisfy` ((part :: Text) `isInfixOf`) . snd
            traverse_ says ["(label-skipped)", "*" <> tshow longLabel, "%override({label-texts = skip}, …)"]
            -- waiting is advised only where it can help
            let advised = "%override({label-texts = wait}, …)" `isInfixOf` decodeUtf8 @Text err
            (fault.name, line, advised) `shouldBe` (fault.name, line, fault.name == "missing")
            -- and the id of a node only where it can stand for the path
            let takesEdge = any (`isPrefixOf` line) [c <> one | c <- ["rn ", "cl ", "rn --all-parents "]]
            says $ "the id of the label (*@N)" <> (if takesEdge then "" else " or of the node (@N)") <> " instead of the regex"
            unless advised $ says (fault.reason dir)
            (line,) <$> edgesIn dir `shouldReturn` (line, before)
        withLogGraph "ge test" (pure ()) dir \g ->
          query g.database "SELECT hash FROM blob_want" [] `shouldReturn` ([] :: [[SQLData]])
      -- what takes every match goes on with those it finds, and the id is a
      -- way out, as is saying that the label is to be skipped
      for_
        [ "rm " <> one,
          "rmnf " <> one,
          "mv " <> one <> " other",
          "cp " <> one <> " other",
          "rn --all-parents other " <> one <> "/new",
          "mk hub/%all(regex:'^x')/child",
          "mg other " <> one,
          "at " <> one <> " mk child",
          "cd " <> one <> " ; mk child",
          "rn --all-parents other %targets(" <> one <> ")/new",
          "rn hub/*" <> show longLabel <> " new",
          "rn hub/%override({label-texts = skip}, regex:'^x') new",
          "mv other %override({label-texts = skip}, %targets(" <> one <> "))"
        ]
        \line -> withLongLabel \dir -> do
          breakingSynced dir
          before <- edgesIn dir
          (code, _, _) <- ge dir line
          (fault.name, line, code) `shouldBe` (fault.name, line, 0)
          (line,) <$> edgesIn dir >>= (`shouldNotBe` (line, before))
  it "waits for the texts of the one place that a path leads to if it says so" $
    withLongLabel \dir -> do
      let waiting = "%override({label-texts = wait}, regex:'^x*$')"
          lines' = ["rn hub/" <> waiting <> " new", "mv other %targets(hub/" <> waiting <> ")"]
          failsWith part line = do
            before <- edgesIn dir
            (code, _, err) <- ge dir line
            (line, code) `shouldBe` (line, 1)
            decodeUtf8 err `shouldSatisfy` ((part :: Text) `isInfixOf`)
            decodeUtf8 err `shouldNotSatisfy` (("label-skipped" :: Text) `isInfixOf`)
            edgesIn dir `shouldReturn` before
      removeFile (blobPath dir (contentHash longBytes))
      traverse_ (failsWith "(blob-missing)") lines'
      withLogGraph "ge test" (pure ()) dir \g ->
        execute g.database "UPDATE meta SET value = 'synced' WHERE key = 'mode'" []
      traverse_ (failsWith "sync-service-not-running") lines'
      withLogGraph "ge test" (pure ()) dir \g ->
        execute g.database "DELETE FROM blob_want" []
      before <- edgesIn dir
      asEngine dir . withAsync (bringing dir longBytes) $ \running -> do
        (code, _, err) <- ge dir (headEx lines')
        (code, err) `shouldBe` (0, "")
        wait running
      edgesIn dir >>= (`shouldNotBe` before)
  it "finds a label whose text hasn't arrived by its id, and by no text" $
    withAuthors \dir _ -> do
      let unknown = smallNID 60
      changing dir \tx -> do
        Store.insertEdge tx (Edge plainLabelsNID unknown unknown)
        Store.insertEdge tx (Edge nilNID unknown (smallNID 3))
      for_ ["ls word", "ls ''", "ls \"\""] \line ->
        (line,) <$> listed dir line `shouldReturn` (line, ["no"])
      listed dir "ls *" >>= (`shouldContain` ["*" <> tshow unknown])
      listed dir ("ls *" <> show unknown) `shouldReturn` ["*" <> tshow unknown]
      let setMode mode =
            withLogGraph "ge test" (pure ()) dir \g ->
              execute g.database "UPDATE meta SET value = ? WHERE key = 'mode'" [SQLText mode]
          line `says` note = do
            (code, _, err) <- ge dir line
            (line, code, decodeUtf8 err) `shouldBe` (line, 0, note :: Text)
      -- a new edge gets a label of its own, without a note where no operation
      -- can still arrive
      "mk here" `says` ""
      setMode "synced"
      asEngine dir do
        "mk word"
          `says` "1 label on the edges of @000000000000 has no known text (label-text-unknown).\
                 \ If its text turns out to be \"word\", mk has made a second edge with that text\n"
        listed dir "ls word" `shouldReturn` ["word"]
        -- what is there is no second one, and other nodes and the other direction
        -- have no such labels
        for_ ["mk word", "mk author/word", "d ; mk back"] (`says` "")
        -- of edges to a node, those count that a step goes back along
        for_ ["mk @000000000003/~back", "at @000000000003 {d ; mk dual}"] \line ->
          (line,) . isInfixOf "(label-text-unknown)" . (^. _3)
            <$> ge dir line `shouldReturn` (line, True)
        changing dir \tx ->
          Store.insertEdge tx (Edge nilNID (smallNID 61) (smallNID 3))
        "mk more"
          `says` "2 labels on the edges of @000000000000 have no known texts (label-text-unknown).\
                 \ If one of them turns out to be \"more\", mk has made a second edge with that text\n"
        (_, _, dry) <- geWith [] dir ["--dry-run", "-e", "mk dry"]
        decodeUtf8 dry `shouldSatisfy` (" to be \"dry\", mk would make a second edge with that text\n" `T.isSuffixOf`)
      -- nor in a graph that was synced before
      setMode "local"
      "mk again" `says` ""
  it "skips labels without their texts in a regex, or waits for the texts" $
    withAuthors \dir _ -> do
      let long = replicate 1100 'x' :: String
          digest = contentHash (encodeUtf8 (pack long :: Text))
          skipping = "ls regex:'x'"
          waiting = "ls %override({label-texts = wait}, regex:'^x*$')"
          has (part :: Text) bytes = decodeUtf8 bytes `shouldSatisfy` (part `isInfixOf`)
      _ <- ge dir ("mk " <> long <> " ; mk xy")
      Just content <- readBlob dir digest
      removeFile (blobPath dir digest)
      -- the label that has its text is found, and the other one is skipped
      (code, out, note) <- ge dir skipping
      (code, length (lines (decodeUtf8 out))) `shouldBe` (0, 1)
      has "a regex skipped 1 label whose text can't be read (label-text-not-readable)" note
      -- nothing can bring the text of a local graph's label
      (code', out', err') <- ge dir waiting
      (code', out') `shouldBe` (1, "")
      has "(blob-missing)" err'
      withLogGraph "ge test" (pure ()) dir \g ->
        execute g.database "UPDATE meta SET value = 'synced' WHERE key = 'mode'" []
      (code'', _, err'') <- ge dir waiting
      code'' `shouldBe` 1
      has "sync-service-not-running" err''
      -- also for the argument of a %targets(…), which the override is around
      (inTargets, _, why) <- ge dir "ls %override({label-texts = wait}, %targets(regex:'^x*$'))"
      inTargets `shouldBe` 1
      has "sync-service-not-running" why
      -- a part that waits doesn't change what the others do, and the
      -- innermost setting counts
      (_, _, note') <- ge dir ("ls %override({label-texts = wait}, %override({label-texts = skip}, regex:'x'))")
      has "a regex skipped 1 label whose text is not on this device (label-text-missing)" note'
      (_, _, note'') <- ge dir ("ls regex:'x' | %override({label-texts = wait}, xy)")
      has "a regex skipped 1 label" note''
      -- the listing waits for the texts that it shows
      (code''', _, _) <- ge dir "ls %override({label-texts = wait}, *)"
      code''' `shouldBe` 1
      -- the engine brings it
      withLogGraph "ge test" (pure ()) dir \g ->
        execute g.database "DELETE FROM blob_want" []
      asEngine dir . withAsync (bringing dir content) $ \running -> do
        (found, listing, quiet) <- ge dir waiting
        (found, quiet) `shouldBe` (0, "")
        has (pack long) listing
        wait running
  it "says why the sync service doesn't sync a graph, by its configuration" $
    withAuthors \dir _ -> withSystemTempDirectory "ge-home" \home -> do
      graph <- withLogGraph "ge test" (pure ()) dir \g -> do
        execute g.database "UPDATE meta SET value = 'synced' WHERE key = 'mode'" []
        execute g.database "UPDATE change SET not_sent = n = 1" []
        execute
          g.database
          "INSERT INTO sync_state VALUES ('remote', '{\"endpoint\":\"https://e\",\"bucket\":\"b\",\"prefix\":\"p\"}')"
          []
        query g.database "SELECT lower(hex(value)) FROM meta WHERE key = 'graph_id'" [] <&> \case
          [[SQLText found]] -> found
          _ -> error "no graph id"
      let service = home </> "Library/Application Support/graph-syncd"
          (linked, other) = (home </> "a link", home </> "other")
          opening at = do
            (code, _, err) <- geWith [("HOME", home), ("TZ", "UTC")] at ["-e", "nid"]
            code `shouldBe` 0
            pure (decodeUtf8 err :: Text)
          configure :: Text -> IO ()
          configure text = writeFile (service </> "config.json") (encodeUtf8 text)
          entryWith fields at more =
            "{\"graphs\": [{\"directory\": \"/none\"}, {\"directory\": \"/a\\u0000\"}, 1, {\"directory\": \"" <> pack at <> "\"" <> fields <> more <> "}]}"
          named = ", \"graph\": \"" <> graph <> "\""
          entry = entryWith $ named <> ", \"endpoint\": \"https://e\", \"bucket\": \"b\", \"region\": \"auto\", \"prefix\": \"p\""
          paused = ", \"pausedSince\": \"2027-01-15T08:00:00Z\""
          ordinary = ("(sync-service-not-running)" `isInfixOf`)
      for_ [linked, other] (createDirectoryLink dir)
      createDirectoryIfMissing True service
      opening dir >>= (`shouldSatisfy` ordinary)
      configure "{"
      opening dir >>= (`shouldSatisfy` ordinary)
      configure (entry dir "")
      opening dir >>= (`shouldSatisfy` ordinary)
      configure "{\"graphs\": []}"
      opening linked
        `shouldReturn` ( "warning: this graph is synced, but syncing isn't set up for it on this\
                         \ device; 1 unsynced change. `ge sync add '"
                           <> pack linked
                           <> "'` configures it (not-configured)\n"
                       )
      -- an entry that can't be read, beside others
      configure (entryWith (named <> ", \"endpoint\": \"https://e\"") dir paused)
      opening dir
        `shouldReturn` ( "warning: the sync configuration has an entry for this graph that can't be read,\
                         \ since it has no bucket; 1 unsynced change. `ge sync add "
                           <> pack dir
                           <> "` replaces it (unreadable-entry)\n"
                       )
      -- beside one of the same graph
      configure (T.replace "]}" (", {\"directory\": \"" <> pack dir <> "\"}]}") (entry dir ""))
      opening dir
        `shouldReturn` ( "warning: the sync configuration has an entry for this graph that can't be read,\
                         \ since it has no graph; 1 unsynced change. `ge sync add "
                           <> pack dir
                           <> "` replaces it (unreadable-entry)\n"
                       )
      -- through symbolic links on either side
      for_ [(dir, linked), (other, dir), (other, linked)] \(at, opened) -> do
        configure (entry at paused)
        opening opened
          >>= ( `shouldSatisfy`
                  ( "warning: syncing this graph is paused since 2027-01-15 08:00; 1 unsynced change. "
                      `isPrefixOf`
                  )
              )
      before <- readFile (service </> "config.json") :: IO ByteString
      opening dir >>= (`shouldSatisfy` (" starts it again (graph-paused)\n" `isSuffixOf`))
      readFile (service </> "config.json") `shouldReturn` before
      -- a recovery that waits, runs, or was interrupted
      let marked = ", \"recoveries\": [{\"id\": \"x\", \"kind\": \"rebuild\", \"since\": \"2027-01-15T08:00:00Z\"}]"
          command name = "`ge sync " <> name <> " " <> pack dir <> "`"
      configure (entry dir marked)
      opening dir
        `shouldReturn` ( "warning: syncing this graph waits for the end of a rebuild that began on\
                         \ 2027-01-15 08:00; 1 unsynced change. If the rebuild was interrupted, "
                           <> command "resume"
                           <> " starts syncing again (recovery-unfinished)\n"
                       )
      -- also one of a newer program
      configure (T.replace "\"rebuild\"" "\"polish\"" (entry dir marked))
      opening dir
        >>= ( `shouldSatisfy`
                ("warning: syncing this graph waits for the end of a polish that began on" `isPrefixOf`)
            )
      -- a move that waits, and then the same entry without its request
      let place prefix = "\"graph\": \"" <> graph <> "\", \"endpoint\": \"https://e\", \"bucket\": \"b\", \"prefix\": \"" <> prefix <> "\""
          moved = entryWith (", " <> place "q" <> ", \"region\": \"auto\"")
          origin =
            ", \"origin\": {\"kind\": \"move\", \"device\": \"" <> graph <> "\", \"from\": {" <> place "p" <> "}, \"to\": {" <> place "q" <> "}}"
          move = "warning: a move of this graph from https://e bucket b prefix p to https://e bucket b prefix q isn't finished yet. "
          byService = "The sync service finishes it, and its log has the reason if that takes long"
      configure (moved dir origin)
      opening dir `shouldReturn` (move <> byService <> "; 1 unsynced change (move-pending)\n")
      configure (moved dir (origin <> marked))
      opening dir
        >>= ( `shouldSatisfy`
                ( (move <> command "resume" <> " starts syncing again, which finishes it; 1 unsynced change (move-pending)\nwarning: syncing this graph waits for the end of a rebuild")
                    `isPrefixOf`
                )
            )
      configure (moved dir "")
      let differs = "warning: this graph syncs with https://e bucket b prefix p, but its configuration names https://e bucket b prefix q. "
          waiting n = "Nothing is sent or received; " <> n <> ". If the graph was moved there, " <> command "repair" <> " moves this copy too."
      opening dir >>= (`shouldSatisfy` ((differs <> waiting "1 unsynced change") `isPrefixOf`))
      opening dir >>= (`shouldSatisfy` ("corrects the configuration (remote-changed)\n" `isSuffixOf`))
      -- a local graph is at another place than every entry
      withLogGraph "ge test" (pure ()) dir \g -> do
        execute g.database "UPDATE meta SET value = 'local' WHERE key = 'mode'" []
        execute g.database "DELETE FROM sync_state WHERE key = 'remote'" []
      opening dir >>= (`shouldSatisfy` (("warning: this graph isn't synced, but its configuration names " :: Text) `isPrefixOf`))
      configure (moved dir origin)
      opening dir `shouldReturn` (move <> byService <> " (move-pending)\n")
      configure "{\"graphs\": []}"
      opening dir `shouldReturn` ""
      withLogGraph "ge test" (pure ()) dir \g ->
        execute g.database "UPDATE meta SET value = 'synced' WHERE key = 'mode'" []
      configure (moved dir origin)
      -- an engine that runs makes the entry not matter
      asEngine dir $ opening dir `shouldReturn` ""
  it "warns of what the sync service recorded, on a synced graph" $
    withAuthors \dir _ -> do
      let set key value = withLogGraph "ge test" (pure ()) dir \g ->
            execute g.database "INSERT OR REPLACE INTO sync_state VALUES (?, ?)" [SQLText key, value]
          opening = ge dir "nid" <&> \(code, _, err) -> (code, lines (decodeUtf8 err :: Text))
          command name = "`ge sync " <> name <> " " <> pack dir <> "`"
          notRunning waiting =
            "warning: sync isn't running"
              <> waiting
              <> ". Turn on “Sync service” in the sync settings of Nodal, or off and on again if it is on. "
              <> command "status"
              <> " says more (sync-service-not-running)"
          oneWaits = "; 1 unsynced change"
      set "last_error" (SQLText "no network (offline)")
      opening `shouldReturn` (0, [])
      withLogGraph "ge test" (pure ()) dir \g -> do
        execute g.database "UPDATE meta SET value = 'synced' WHERE key = 'mode'" []
        execute g.database "DELETE FROM sync_state" []
        execute g.database "UPDATE change SET not_sent = n = 1" []
      opening `shouldReturn` (0, [notRunning oneWaits])
      withLogGraph "ge test" (pure ()) dir \g -> execute g.database "UPDATE change SET not_sent = 0" []
      opening `shouldReturn` (0, [notRunning ""])
      -- it counts by the index, so if that lacks a change, it says nothing of any
      withLogGraph "ge test" (pure ()) dir \g ->
        executeScript
          g.database
          "CREATE TEMP TABLE kept AS SELECT * FROM sqlite_schema WHERE name = 'change_not_sent';\
          \PRAGMA writable_schema = ON; DELETE FROM sqlite_schema WHERE name = 'change_not_sent';\
          \PRAGMA writable_schema = RESET; UPDATE change SET not_sent = n = 1;\
          \PRAGMA writable_schema = ON; INSERT INTO sqlite_schema SELECT * FROM kept;\
          \PRAGMA writable_schema = RESET"
      opening `shouldReturn` (0, [notRunning ""])
      withLogGraph "ge test" (pure ()) dir \g -> executeScript g.database "DROP INDEX change_not_sent"
      opening `shouldReturn` (0, [notRunning oneWaits])
      withLogGraph "ge test" (pure ()) dir \g ->
        executeScript
          g.database
          "UPDATE change SET not_sent = 0; CREATE INDEX change_not_sent ON change (n) WHERE not_sent = 1"
      withLogGraph "ge test" (pure ()) dir \g ->
        execute
          g.database
          "INSERT INTO device (device, count, read_to, retired_ms, retired_by) \
          \SELECT value, 0, 0, 5, value FROM meta WHERE key = 'device_id'"
          []
      let retired =
            "warning: this device is retired from the graph, so changes made here\
            \ reach no other device; "
              <> command "rejoin"
              <> " makes it a new device (device-retired)"
      opening `shouldReturn` (0, [retired])
      asEngine dir do
        set "clock_offset_ms" (SQLInteger 30000)
        opening `shouldReturn` (0, [retired])
        set "clock_offset_ms" (SQLInteger 45900)
        set "last_error" (SQLText "no network (offline)\nno space left (full)")
        set "notices" (SQLText "file missing: x (a)\ninvalid change: y (b)")
        opening
          `shouldReturn` ( 0,
                           [ retired,
                             "warning: this device's clock is 45 s ahead of the object storage's, so\
                             \ edits made here will show a wrong time (clock-offset)",
                             "warning: syncing the graph failed: no network (offline); no space left (full) (sync-error)",
                             "warning: file missing: x (a). "
                               <> command "dismiss"
                               <> " dismisses the notices (sync-notice)",
                             "warning: invalid change: y (b); 0 changes are invalid (invalid-changes). "
                               <> command "dismiss"
                               <> " dismisses the notices (sync-notice)"
                           ]
                         )
        set "failing_since_ms" (SQLInteger 4102444800000)
        opening >>= \(_, warnings) ->
          take 1 (drop 2 warnings)
            `shouldBe` [ "warning: syncing the graph failed: no network (offline); no space left (full) (sync-error)"
                       ]
        set "failing_since_ms" (SQLInteger 200000000)
        opening >>= \(_, warnings) ->
          take 1 (drop 2 warnings)
            `shouldSatisfy` any ("warning: syncing the graph has failed for more than a day, since 1970-01-0" `isPrefixOf`)
        set "clock_offset_ms" (SQLInteger (-31000))
        opening >>= \(_, warnings) ->
          take 1 (drop 1 warnings)
            `shouldBe` [ "warning: this device's clock is 31 s behind the object storage's, so\
                         \ edits made here will show a wrong time (clock-offset)"
                       ]
  it "keeps the request for a file that a dry run lacks" $
    withAuthors \dir _ -> do
      let content = big "x"
      withLogGraph "ge test" (pure ()) dir \g -> do
        stored <- storeBlob dir (fromStrict content)
        withTransaction g Writing id \tx -> Store.setData tx (smallNID 1) stored
        execute g.database "UPDATE meta SET value = 'synced' WHERE key = 'mode'" []
      removeFile (blobPath dir (contentHash content))
      (code, _, err) <- geWith [] dir ["--dry-run", "-e", "at " <> show (smallNID 1) <> " cat"]
      (code, "(sync-service-not-running)" `B.isInfixOf` err) `shouldBe` (1, True)
      withLogGraph "ge test" (pure ()) dir \g ->
        query g.database "SELECT hash FROM blob_want" []
          `shouldReturn` [[SQLBlob (contentHash content)]]
  -- (needs change notifications)
  onMacOS . it "waits for data that the sync service downloads" $
    withAuthors \dir _ -> do
      let content = replicate 3000 120 :: ByteString
      withLogGraph "ge test" (pure ()) dir \g -> do
        stored <- storeBlob dir (fromStrict content)
        withTransaction g Writing id \tx -> Store.setData tx (smallNID 1) stored
        execute g.database "UPDATE meta SET value = 'synced' WHERE key = 'mode'" []
      removeFile (blobPath dir (contentHash content))
      let printing = ge dir ("at " <> show (smallNID 1) <> " cat")
      (code, out, err) <- printing
      (code, out) `shouldBe` (1, "")
      decodeUtf8 err `shouldSatisfy` (("(sync-service-not-running)" :: Text) `isInfixOf`)
      asEngine dir . withLogGraph "ge test" (pure ()) dir $ \g -> do
        execute g.database "DELETE FROM blob_want" []
        listeningForChanges \nextChange -> do
          let serving =
                query g.database "SELECT hash FROM blob_want" [] >>= \case
                  [] -> nextChange >> serving
                  _ -> do
                    void $ storeBlob dir (fromStrict content)
                    execute g.database "DELETE FROM blob_want" []
                    postChange
          withAsync serving \_ -> printing `shouldReturn` (0, content, "")
  it "says how to settle a conflict between names of a label" $
    withAuthors \dir _ -> do
      (code, _, _) <- index dir
      code `shouldBe` 0
      ge dir "ls" >>= \(_, _, quiet) -> quiet `shouldBe` ""
      let name = smallNID 51
      withLogGraph "ge test" (pure ()) dir \g -> do
        withTransaction g Writing id \tx ->
          for_ [nameLabelNID] \l -> Store.insertEdge tx (Edge semantic l name)
        for_ ["author", "writer"] \text ->
          withTransaction g Writing id \tx ->
            Store.setDataReplacing tx name [] (inlineContent text)
      -- typing the listed label back means it, whichever name is kept
      (_, out, note) <- ge dir "ls"
      let label = "\"a name\"" <> tshow semantic
      decodeUtf8 out `shouldSatisfy` (label `isInfixOf`)
      let noted = lines (decodeUtf8 note :: Text)
      take 1 noted
        `shouldBe` ["the name of the label " <> label <> " is in conflict between 2 versions (label-name-conflict):"]
      length noted `shouldBe` 4
      Just advice <- pure (lastMay noted >>= T.stripPrefix "keep one with `" >>= T.stripSuffix "`")
      ge dir (unpack advice) >>= \(done, _, _) -> done `shouldBe` 0
      ge dir "ls" >>= \(_, _, quiet) -> quiet `shouldBe` ""
  it "writes membership as ." $ withAuthors \dir _ -> do
    _ <- ge dir "mk folder/."
    listed dir "ls folder/*" `shouldReturn` ["folder/."]

-- | Merged nodes in a SQLite graph
-- (docs/storage-sync/commands-that-rearrange-facts.md, "`mg`" and "Stubs")
spec_mergingInCommands :: Spec
spec_mergingInCommands = do
  let n = smallNID
      -- with ids like @1 written out
      ge dir line = geWith [] dir ["-e", unpack (inFull (pack line))]
      inFull :: Text -> Text
      inFull = [Regex.regex|@\d(?![0-9A-Za-z])|] . Regex.match %~ \t -> "@00000000000" <> T.drop 1 t
      -- 0 -a-> 1, 0 -b-> 2 -x-> 3
      inGraph action = withSystemTempDirectory "ge-merging" \scratch -> do
        let dir = scratch </> "g"
        createLogGraph dir
        changing dir \tx -> do
          ensureSystemNodes tx
          for_ [(0, "a", 1), (0, "b", 2), (2, "x", 3)] \(s, l, o) -> link tx (n s) l (n o)
        () <- action dir
        logGivesTables dir
      merged = tshow (n 2) <> " was merged into " <> tshow (n 1)
      printed (code, out, err) = (code, decodeUtf8 out :: Text, decodeUtf8 err :: Text)
      includes text (code, out, err) = code == (0 :: Int) && text `isInfixOf` (out <> err :: Text)
  it "leaves a stub, whose id then means the survivor" $ inGraph \dir -> do
    printed <$> ge dir "mg b a; nid" `shouldReturn` (0, tshow (n 1) <> "\n", "")
    printed
      <$> ge dir "cd @2; nid"
        `shouldReturn` (0, tshow (n 1) <> "\n", merged <> "\n")
    printed <$> ge dir "ls @2/x" >>= (`shouldSatisfy` includes (tshow (n 3)))
    -- a walk reaches the stub itself
    printed
      <$> ge dir "cd @1/~*@4EaGEVNlNrqz; nid"
        `shouldReturn` (0, tshow (n 2) <> "\n", "")
    printed
      <$> ge dir "mg @2 @1"
        `shouldReturn` (0, "", "")
    printed
      <$> ge dir "rmnf @2"
        `shouldReturn` (0, "removed stub " <> tshow (n 2) <> " (merged into " <> tshow (n 1) <> "); " <> tshow (n 1) <> " is unchanged\ndeleted 1 node and 1 edge\n", "")
    printed <$> ge dir "nid; ls b" >>= (`shouldSatisfy` includes (tshow (n 1)))
  let -- the REPL, with what this script for bash prints as its input. The graph
      -- is $0, and what the REPL printed is in $1.
      repl dir script =
        printed <$> runningGe [] (proc "bash" ["-c", "{ " <> script <> "; } | ge \"$0\" | tee \"$1\"", dir, dir <> ".out"])
      moved = merged <> ", which is the current node now; "
  it "goes back to the survivor of a node that was merged away, and runs nothing after that in the line" $ inGraph \dir -> do
    (code, out, err) <- printed <$> ge dir "cd b; mg @1 @2; back 1; rmnf @"
    (code, out) `shouldBe` (1, "")
    err `shouldSatisfy` ((moved <> "back ends its line there (merged-away)\n") `isPrefixOf`)
    printed <$> ge dir "ls a/x" >>= (`shouldSatisfy` includes (tshow (n 3)))
    (_, back, _) <-
      repl dir ("echo 'cd " <> show (n 1) <> "/~*@4EaGEVNlNrqz'; echo 'cd " <> show (n 3) <> "'; echo 'back 1'; echo nid")
    back `shouldSatisfy` (tshow (n 1) `isInfixOf`)
  it "leaves a node at the prompt for its survivor when another ge merges it away, and doesn't run the line typed for it" $ inGraph \dir -> do
    (code, out, err) <-
      repl dir $
        "echo 'cd b'; echo nid; "
          <> "for i in {1..1000}; do grep -qs "
          <> show (n 2)
          <> " \"$1\" && break; sleep 0.02; done; "
          <> "ge \"$0\" -e 'mg a b' >&2; echo 'rm *'; echo nid; echo 'mk c'"
    code `shouldBe` 0
    out `shouldSatisfy` (tshow (n 1) `isInfixOf`)
    err `shouldBe` moved <> "this line was not run\n"
    for_ ["ls @1/x", "ls @1/c"] \line ->
      printed <$> ge dir line >>= (`shouldSatisfy` \(done, listed, said) -> (done, said) == (0, "") && listed /= "")
  it "stays at the prompt at a stub that the user walked to" $ inGraph \dir -> do
    _ <- ge dir "mg a b"
    (code, out, err) <- repl dir ("echo 'cd " <> show (n 1) <> "/~*@4EaGEVNlNrqz'; echo nid; echo nid")
    (code, err) `shouldBe` (0, "")
    T.count (tshow (n 2)) out `shouldBe` 2
  it "marks a stub that has something new, until the merge is finished" $ inGraph \dir -> do
    _ <- ge dir "mg a b"
    changing dir \tx -> link tx (n 2) "new" (n 4)
    let marker = "(merged, has new changes)"
        backlinks = "ls @1/~*"
    printed <$> ge dir backlinks >>= (`shouldSatisfy` includes marker)
    printed <$> ge dir "cd @1/~*@4EaGEVNlNrqz"
      >>= (`shouldSatisfy` includes "mg @000000000002 @000000000001 finishes the merge")
    printed <$> ge dir "mg @000000000002 @000000000001" `shouldReturn` (0, "", "")
    printed <$> ge dir backlinks >>= (`shouldNotSatisfy` includes marker)
    printed <$> ge dir "ls @1/new" >>= (`shouldSatisfy` includes (tshow (n 4)))
  it "asks which node a stub at a fork or in a circle means, and finishes its merge by its id" $
    for_
      [ ([(4, 1), (4, 3)], 1, tshow (n 4) <> " no longer leads to " <> tshow (n 3) <> "\n"),
        ([(4, 3), (3, 4)], 3, "")
      ]
      \(redirects, into, said) -> inGraph \dir -> do
        let edges = changing dir (Store.allEdges . connection)
        changing dir \tx ->
          for_ redirects \(s, o) -> Store.insertEdge tx (Edge (n s) mergedIntoNID (n o))
        before <- edges
        for_ ["cd @4", "mk @4/new", "mg @4 b"] \line -> do
          (code, _, err) <- printed <$> ge dir line
          (line, code, err) `shouldSatisfy` \(_, c, e) ->
            c == 1 && all (`isInfixOf` e) [tshow (n into), tshow (n 3), "(merged-into-several)"]
        edges `shouldReturn` before
        printed <$> ge dir ("mg @4 @" <> show into) `shouldReturn` (0, said, "")
        for_ [(4, [n into]), (into, [])] \(node, survivors) ->
          changing dir (\tx -> redirectsOf (connection tx) (n node)) `shouldReturn` survivors
  it "deletes a stub by its id, with what is new on it, and nothing else" $ inGraph \dir -> do
    let stateOf node = reading dir \tx -> do
          let conn = connection tx
          edges <- Store.allEdges conn
          (edges,,) <$> Store.nodeExists conn node <*> Store.nodeData conn (n 1)
    changing dir \tx -> Store.setData tx (n 1) (inlineContent "kept")
    _ <- ge dir "mg a b"
    (merged', _, _) <- stateOf (n 2)
    changing dir \tx -> do
      Store.insertEdge tx (Edge (n 2) (n 2) (n 3))
      Store.setData tx (n 2) (inlineContent "new")
    (code, _, err) <- printed <$> ge dir "rmnf @2"
    (code, err) `shouldBe` (0, "")
    stateOf (n 2)
      `shouldReturn` ( deleteSet (Edge (n 2) mergedIntoNID (n 1)) merged',
                       False,
                       Store.HasData (inlineContent "kept")
                     )
  it "says how to reach a stub whose data is in conflict" $ inGraph \dir -> do
    _ <- ge dir "mg a b"
    for_ ["one", "two"] \content ->
      changing dir \tx -> Store.setDataReplacing tx (n 2) [] (inlineContent content)
    (code, _, err) <- printed <$> ge dir "mg @2 @1"
    code `shouldBe` 1
    err `shouldSatisfy` isInfixOf "(data-conflict)"
    err `shouldSatisfy` isInfixOf (merged <> "; go to it with `cd @000000000001/~*@4EaGEVNlNrqz`")
    ge dir "cd @1/~*@4EaGEVNlNrqz; sd ^deleted" >>= \(done, _, _) -> done `shouldBe` 0
    printed <$> ge dir "mg @2 @1" `shouldReturn` (0, "", "")
  it "refuses a node that was merged into one that isn't part of the merge" $ inGraph \dir -> do
    _ <- ge dir "mg a b"
    (code, _, err) <- printed <$> ge dir "mg @1/~*@4EaGEVNlNrqz @3"
    code `shouldBe` 1
    err `shouldSatisfy` isInfixOf "(already-merged)"
    -- but the id of the stub means the survivor
    printed <$> ge dir "mg @2 @3; nid" `shouldReturn` (0, tshow (n 1) <> "\n", merged <> "\n")
  it "refuses a merged label for a new edge, and removes the edges that it has" $ inGraph \dir -> do
    changing dir \tx -> for_ [5, 6] \l -> Store.insertEdge tx (Edge (n 3) (n l) (n 4))
    _ <- ge dir "mg @5 @6"
    (code, _, err) <- printed <$> ge dir "mk @3/*@6/x"
    (code, err) `shouldSatisfy` \(c, e) -> c == 1 && "(label-is-merged)" `isInfixOf` e
    changing dir \tx -> Store.insertEdge tx (Edge (n 3) (n 6) (n 4))
    printed <$> ge dir "rm @3/*@6" `shouldReturn` (0, "deleted 1 edge\n", "")
    printed <$> ge dir "ls @3/*@6" `shouldReturn` (0, "no targets\n", "")
  it "refuses to move, copy or split what a merged label is on, and renames it" $ inGraph \dir -> do
    let labelled = changing dir \tx -> Store.edgesOf (connection tx) Store.AsLabel (n 6)
        edges = changing dir (Store.allEdges . connection)
    changing dir \tx -> for_ [5, 6] \l -> Store.insertEdge tx (Edge (n 3) (n l) (n 4))
    _ <- ge dir "mg @5 @6"
    changing dir \tx -> Store.insertEdge tx (Edge (n 3) (n 6) (n 4))
    before <- edges
    for_ ["mv @3/*@6 a", "cp @3/*@6 a", "at @3 split"] \line -> do
      (code, _, err) <- printed <$> ge dir line
      (line, code, err) `shouldSatisfy` \(_, c, e) -> c == 1 && all (`isInfixOf` e) ["(label-is-merged)", tshow (n 5)]
      edges `shouldReturn` before
    (code, _, _) <- ge dir "rn @3/*@6 @3/x"
    code `shouldBe` 0
    labelled `shouldReturn` []
  it "says how many nodes and edges rm and rmnf deleted, each once" $ inGraph \dir -> do
    changing dir \tx -> do
      for_ [(1, "y", 2), (2, "y", 2)] \(s, l, o) -> link tx (n s) l (n o)
      Store.insertEdge tx (Edge (n 3) (n 2) (n 4))
    (_, listed, _) <- printed <$> ge dir "rmnf --dry-run (a | b)"
    map (\what -> length (filter (("would delete " <> what) `isPrefixOf`) (lines listed))) ["node", "edge"]
      `shouldBe` [2, 6]
    printed <$> geWith [] dir ["--dry-run", "-e", "rmnf (a | b)"]
      >>= (`shouldSatisfy` includes "would delete 2 nodes and 6 edges\n")
    printed <$> geWith [] dir ["--dry-run", "-e", "rm (a | b/x)"]
      >>= (`shouldSatisfy` includes "would delete 2 edges\n")
    printed <$> ge dir "rm b/(x | x)" `shouldReturn` (0, "deleted 1 edge\n", "")
    printed <$> ge dir "rmnf (a | b)" `shouldReturn` (0, "deleted 2 nodes and 5 edges\n", "")
    printed <$> ge dir "rmnf (a | b)" `shouldReturn` (0, "", "")
  it "says which entries of the index went with a label" $ inGraph \dir -> do
    key <- changing dir \tx -> do
      (key, _) <- plainLabelFor tx (getStdRandom uniform) "author"
      Store.insertEdge tx (Edge labelsNID key (n 3)) $> key
    printed
      <$> ge dir ("rmnf " <> show key)
        `shouldReturn` (0, "un-indexed " <> tshow (n 3) <> " from author\ndeleted 1 node and 2 edges\n", "")
  it "moves no entry of the index to the twin of a deleted label" $ inGraph \dir -> do
    let (key, twin) = (n 20, n 21)
        found = reading dir \tx -> labelsWithText (connection tx) "author"
    changing dir \tx -> do
      for_ [key, twin] \l -> do
        Store.insertEdge tx (Edge plainLabelsNID l l)
        Store.setBytes tx l "author"
      Store.insertEdge tx (Edge labelsNID key (n 3))
    found `shouldReturn` LabelsFound [key, twin] [n 3]
    (code, _, _) <- ge dir ("rmnf " <> show key)
    code `shouldBe` 0
    found `shouldReturn` LabelsFound [twin] []
  it "takes an edge that is typed merged-into for no redirect" $ inGraph \dir -> do
    (code, _, _) <- ge dir "mk b/merged-into/@1"
    code `shouldBe` 0
    printed <$> ge dir "cd @2; nid" `shouldReturn` (0, tshow (n 2) <> "\n", "")
  it "asks before it merges a node with very many edges, unless told not to" $ inGraph \dir -> do
    changing dir \tx -> for_ [1 .. 10001] \i -> Store.insertEdge tx (Edge (n 2) (n 9) (n (100 + i)))
    (code, out, err) <- printed <$> ge dir "mg a b"
    (code, err) `shouldBe` (1, "cancelled!\n")
    out `shouldSatisfy` isInfixOf "copies 10,003 edges (about 1 MB to sync)"
    -- before a question that no answer to would help
    withLogGraph "ge test" (pure ()) dir \g ->
      executeScript g.database "INSERT INTO meta VALUES ('maintenance', 'rebuilding')"
    (_, unasked, refusal) <- printed <$> ge dir "mg a b"
    (unasked, "graph-in-maintenance" `isInfixOf` refusal) `shouldBe` ("", True)
    withLogGraph "ge test" (pure ()) dir \g ->
      executeScript g.database "DELETE FROM meta WHERE key = 'maintenance'"
    -- and not in a transaction, which would hold up other programs
    servingHttp "fetched" \port -> do
      (_, unasked', refusal') <-
        printed <$> ge dir ("mg a b http://127.0.0.1:" <> show port <> "/data")
      (unasked', "(large-merge)" `isInfixOf` refusal') `shouldBe` ("", True)
    printed <$> ge dir "mg --yes a b" `shouldReturn` (0, "", "")

-- | Data that is in conflict, in a SQLite graph
-- (docs/storage-sync/data-conflicts-in-use.md)
spec_versionsInCommands :: Spec
spec_versionsInCommands = do
  let n1 = smallNID 1
      ge = geWith []
      editor script = [("EDITOR", "sh -c '" <> script <> "'"), ("VISUAL", "")]
      -- 0 -a-> 1 -x-> 2, with these versions of the data of 1
      withVersions versions action = withSystemTempDirectory "ge-versions" \scratch -> do
        let dir = scratch </> "g"
        createLogGraph dir
        changing dir \tx -> do
          ensureSystemNodes tx
          link tx nilNID "a" n1
          link tx n1 "x" (smallNID 2)
        for_ versions \content -> changing dir \tx -> Store.setDataReplacing tx n1 [] content
        () <- action dir
        logGivesTables dir
      one = inlineContent "one"
      two = inlineContent "two"
      three = inlineContent "three"
      -- of the hashes of one and two
      (v1, v2) = ("^7692c3", "^3fc4cc")
      versionsIn dir = reading dir \tx -> map (.content) <$> Store.dataVersions (connection tx) n1
      refusedWithCode code (exit, out, err) =
        exit == (1 :: Int) && null (out :: ByteString) && ("(" <> code <> ")") `isInfixOf` (decodeUtf8 err :: Text)
      printed (code, out, err) = (code :: Int, decodeUtf8 out :: Text, decodeUtf8 err :: Text)
      withoutTimes = [Regex.regex|, \w+ \d+ [\d:]+\)|] . Regex.match .~ ")"
  it "prints data unchanged" $ withVersions [inlineContent "a\nb"] \dir -> do
    ge dir ["-e", "at a cat"] `shouldReturn` (0, "a\nb", "")
    ge dir ["-e", "at a {cat ^deleted}"] >>= (`shouldSatisfy` refusedWithCode "no-such-version")
    ge dir ["-e", "cat"] `shouldReturn` (0, "", "")
  it "refuses to choose between versions, and lists them" $ withVersions [one, two] \dir -> do
    for_ ["cat", "vi", "sd @", "swd x", "mg @ x"] \command -> do
      result <- geWith (editor "echo edited > $0") dir ["-e", "at a {" <> command <> "}"]
      (command, result) `shouldSatisfy` \(_, r) -> refusedWithCode "data-conflict" r || "(data-conflict)" `isInfixOf` (decodeUtf8 (r ^. _3) :: Text)
    (_, _, err) <- printed <$> ge dir ["-e", "at a cat"]
    for_ [v1, v2, "3 bytes", "this device", "\"one\""] \part ->
      err `shouldSatisfy` isInfixOf part
    length <$> versionsIn dir `shouldReturn` 2
    -- what needs no data goes on, and says so
    (_, out, _) <- printed <$> ge dir ["-e", "ls"]
    out `shouldSatisfy` isInfixOf "(data in conflict)"
    (_, _, note) <- printed <$> ge dir ["-e", "cd a"]
    note `shouldBe` "the data of " <> tshow n1 <> " is in conflict between 2 versions; vi lists them\n"
  -- which is often at another node than the command that failed
  it "suggests commands that do what they say at any prompt" $ do
    let suggestedBy dir line = do
          (code, _, err) <- printed <$> ge dir ["-e", line]
          (line, code) `shouldBe` (line, 1)
          pure [unpack command | (i, command) <- zip [0 :: Int ..] (T.splitOn "`" err), odd i]
        elsewhere = Store.setDataReplacing `flip` smallNID 2
        others dir = reading dir \tx ->
          for [nilNID, smallNID 2] (Store.dataVersions (connection tx))
        settles versions line number' = for_ [0 .. number' - 1] \i -> withVersions versions \dir -> do
          changing dir \tx -> elsewhere tx [] (inlineContent "other")
          before <- others dir
          suggested <- suggestedBy dir line
          (line, length suggested) `shouldBe` (line, number')
          command <- maybe (fail "no command") pure (headMay (drop i suggested))
          (code, _, err) <- printed <$> geWith (editor "echo edited > $0") dir ["-e", command]
          (command, code, err) `shouldBe` (command, 0, "")
          length <$> versionsIn dir `shouldReturn` 1
          others dir `shouldReturn` before
    settles [one, two] "at a cat" 3
    settles [one, two] "sd a" 3
    settles [one, Deleted] "at a split" 2
    settles [one, two] "at a {split ^deleted}" 0
    settles [one, Deleted] "at a {split ^deleted}" 1
    settles [one] ("at a {sd " <> show nilNID <> "}") 1
    withVersions [one] \dir -> do
      changing dir \tx -> elsewhere tx [] (inlineContent "other")
      suggested <- suggestedBy dir "at a {mg @ x}"
      for_ suggested \command -> ge dir ["-e", command] >>= (`shouldSatisfy` \(code, _, _) -> code == 0)
      (length suggested, []) `shouldBe` (1, [] :: [Text])
  it "shows when each version was written by the offset of that time" $
    withSystemTempDirectory "ge-versions" \scratch -> do
      let dir = scratch </> "g"
      createLogGraph dir
      -- 2025-07-01 and 2026-01-01, both at 12:00 UTC
      for_ [(one, 1751371200000), (two, 1767268800000)] \(content, wall) -> do
        changing dir \tx -> Store.setDataReplacing tx n1 [] content
        withLogGraph "ge test" (pure ()) dir \g ->
          execute g.database "UPDATE change SET hlc_wall = ? WHERE hlc_wall > ?" $
            map SQLInteger [wall, 1767268800000]
      (_, _, err) <- printed <$> geWith [("TZ", "America/New_York")] dir ["-e", "at " <> show n1 <> " cat"]
      for_ ["Jul 1 2025 08:00", "Jan 1 "] \part -> err `shouldSatisfy` isInfixOf part
      err `shouldSatisfy` isInfixOf "07:00"
      -- a version that is kept is written anew
      (code, _, _) <- ge dir ["-e", "at " <> show n1 <> " {sd " <> unpack v1 <> "}"]
      code `shouldBe` 0
      changing dir \tx -> Store.setDataReplacing tx n1 [] two
      (_, _, later) <- printed <$> geWith [("TZ", "America/New_York")] dir ["-e", "at " <> show n1 <> " cat"]
      later `shouldSatisfy` \t -> v1 `isInfixOf` t && not ("Jul 1 2025" `isInfixOf` t)
  it "shows and keeps a version" $ withVersions [one, two] \dir -> do
    ge dir ["-e", "at a {cat " <> unpack v1 <> "}"] `shouldReturn` (0, "one", "")
    (code, out, err) <- printed <$> ge dir ["-e", "at a {sd " <> unpack v1 <> "}"]
    (code, withoutTimes out, err) `shouldBe` (0, "replaced " <> v2 <> " (this device)\n", "")
    versionsIn dir `shouldReturn` [one]
  it "replaces every current version of the nodes whose data it changes, and no other" do
    let (n2, n3, n4) = (smallNID 2, smallNID 3, smallNID 4)
        same = inlineContent "same"
        other = inlineContent "other"
        -- a version that saw no other, as concurrent ones do
        alone tx node content = Store.act tx (SetData node content [])
        currentTags dir = reading dir \tx ->
          for [n1, n2, n3, n4] \node -> do
            versions <- Store.dataVersions (connection tx) node
            tags <- for (map (.tag) versions) \(Tag change i) ->
              query (connection tx) "SELECT id FROM change WHERE n = ?" [SQLInteger change] >>= \case
                [[SQLBlob name]] -> pure (TagOf name i)
                row -> fail (show row)
            pure (node, sort tags)
    for_
      [ ("rmnf a", [(n1, Deleted)]),
        ("rmnf b", [(n3, Deleted)]),
        ("mg a/x c", [(n2, other), (n4, Deleted)]),
        ("mg --keep a c", [(n1, same), (n4, Deleted)]),
        ("mg a --keep c", [(n1, other), (n4, Deleted)]),
        ("at b {sd " <> show n4 <> "}", [(n3, other)]),
        ("at a {swd x}", [(n1, Deleted), (n2, same)]),
        ("at b {sd " <> unpack v1 <> "}", [(n3, one)]),
        ("at b {sd ^deleted}", [(n3, Deleted)])
      ]
      \(command, expected) -> withVersions [inlineContent "old"] \dir -> do
        changing dir \tx -> do
          link tx nilNID "b" n3
          link tx nilNID "c" n4
          Store.setData tx n1 same
        changing dir \tx ->
          for_ [(n1, same), (n2, Deleted), (n2, Deleted), (n3, one), (n3, two), (n4, other), (n4, other)] $
            uncurry (alone tx)
        seen <- currentTags dir
        map (length . snd) seen `shouldBe` [2, 2, 2, 2]
        (code, _, err) <- ge dir ["-e", command]
        (command, code, err) `shouldSatisfy` \(_, done, _) -> done == 0
        [[SQLInteger final]] <- withLogGraph "ge test" (pure ()) dir \g ->
          query g.database "SELECT max(n) FROM change" []
        bytes <- reading dir \tx -> storedOperation (connection tx) final >>= traverse (evaluate . force . BL.toStrict)
        let actions = maybe [] (operationActions . BL.fromStrict) bytes
        (command, sortOn (view _1) [(node, content, sort replaced) | SetData node content replaced <- actions])
          `shouldBe` (command, [(node, content, tags) | (node, content) <- expected, (node', tags) <- seen, node == node'])
  it "removes the data in conflict" $ withVersions [one, two] \dir -> do
    (code, out, _) <- printed <$> ge dir ["-e", "at a {sd ^deleted}"]
    (code, length (lines out)) `shouldBe` (0, 2)
    versionsIn dir `shouldReturn` [Deleted]
  it "settles the conflict when the editor saves a version, also unchanged" $ withVersions [one, two] \dir -> do
    let vi script = do
          (code, out, err) <- printed <$> geWith (editor script) dir ["-e", "at a {vi " <> unpack v1 <> "}"]
          pure (code, take 1 (words out), err)
    (0, ["saving"], unsaved) <- vi "true"
    unsaved `shouldSatisfy` isInfixOf " is unchanged. "
    length <$> versionsIn dir `shouldReturn` 2
    vi "printf one > $0" `shouldReturn` (0, ["saving"], "")
    versionsIn dir `shouldReturn` [one]
    -- there is nothing to choose any more
    vi "printf two > $0" `shouldReturn` (0, [], "")
  it "starts empty with vi ^deleted, and settles the conflict when that is saved" $ withVersions [one, Deleted] \dir -> do
    ge dir ["-e", "at a {cat ^deleted}"] >>= (`shouldSatisfy` refusedWithCode "deleted-version")
    let vi script = geWith (editor script) dir ["-e", "at a {vi ^deleted}"]
    (left, _, _) <- vi "true"
    left `shouldBe` 0
    versionsIn dir `shouldReturn` [one, Deleted]
    (code, _, err) <- printed <$> vi "test ! -s $0 && printf mine > $0"
    (code, err) `shouldBe` (0, "")
    versionsIn dir `shouldReturn` [inlineContent "mine"]
  it "writes nothing when the editor saves the data that the node has" $ withVersions [one] \dir -> do
    let changes = withLogGraph "ge test" (pure ()) dir \g -> query g.database "SELECT count(*) FROM change" []
    before <- changes
    (code, _, _) <- geWith (editor "printf one > $0") dir ["-e", "at a vi"]
    code `shouldBe` 0
    changes `shouldReturn` before
  it "refuses to swap or merge data that is in conflict, whichever of the nodes has it" $ withVersions [one, two] \dir -> do
    let n2 = smallNID 2
        everyVersion = reading dir \tx -> for [n1, n2] \n -> map (.content) <$> Store.dataVersions (connection tx) n
    changing dir \tx -> Store.setData tx n2 (inlineContent "three")
    before <- everyVersion
    for_ ["at a {swd x}", "at a/x {swd " <> show n1 <> "}", "mg a a/x", "mg --keep a a/x", "mg a --keep a/x"] \line -> do
      result <- ge dir ["-e", line]
      (line, result) `shouldSatisfy` (refusedWithCode "data-conflict" . snd)
      everyVersion `shouldReturn` before
  it "lists a content by its earliest version that counts, and the time of an import" $ withVersions [] \dir -> do
    let receive op = withLogGraph "ge test" (pure ()) dir \g -> do
          (name, number') <- storeReceived g.database op
          applyStored g.database number'
          pure name
        -- minutes after 2025-07-01 12:00 UTC
        written device minute content replaced =
          operationBy (replicate 16 device) (Hlc (1751371200000 + minute * 60000) 0) [SetData n1 (inlineContent content) replaced]
    old <- receive (written 1 0 "one" [])
    for_
      [ written 2 1 "two" [],
        written 3 2 "three" [] & #isImport .~ True,
        -- as for a version that is kept, which another device restates
        written 4 3 "one" [TagOf old 0]
      ]
      receive
    (_, _, err) <- printed <$> geWith [("TZ", "UTC")] dir ["-e", "at a cat"]
    map (drop 3 . words) (take 3 (drop 1 (lines err)))
      `shouldBe` [ ["020202", "Jul", "1", "2025", "12:01", "\"two\""],
                   ["030303", "Jul", "1", "2025", "12:02", "\"three\""],
                   ["040404", "Jul", "1", "2025", "12:03", "\"one\""]
                 ]
  it "asks for no file to list versions, only to show one" $ do
    let bytes = big "text"
        digest = contentHash bytes
        v = "^" <> take 6 (hashHex digest)
    withVersions [Content digest (fromIntegral (length bytes)) Nothing, two] \dir -> do
      withLogGraph "ge test" (pure ()) dir \g ->
        execute g.database "UPDATE meta SET value = 'synced' WHERE key = 'mode'" []
      let wanted = withLogGraph "ge test" (pure ()) dir \g -> query g.database "SELECT hash FROM blob_want" []
      for_ ["at a cat", "at a vi", "ls"] \line -> do
        (_, out, err) <- printed <$> ge dir ["-e", line]
        (line, out <> err) `shouldSatisfy` \(_, said) -> any (`isInfixOf` said) [v, "(data in conflict)"]
        (line,) <$> wanted `shouldReturn` (line, [])
      -- the line of the one that isn't here quotes nothing
      (_, _, listed) <- printed <$> ge dir ["-e", "at a cat"]
      ["\"" `isSuffixOf` l | l <- lines listed, ("  " <> v) `isPrefixOf` l] `shouldBe` [False]
      (code, _, _) <- ge dir ["-e", "at a {cat " <> unpack v <> "}"]
      code `shouldBe` 1
      wanted `shouldReturn` [[SQLBlob digest]]
  it "marks data in conflict after the tags of its node" $ withVersions [one, two] \dir -> do
    (code, _, _) <- ge dir ["-e", "tag #t a"]
    code `shouldBe` 0
    (_, out, _) <- printed <$> ge dir ["-e", "ls a"]
    map (T.stripEnd . withoutColors) (lines out)
      `shouldSatisfy` \case
        [l] | (_, rest) <- T.breakOn " #t " l -> " (data in conflict)" `isSuffixOf` rest
        _ -> False
  it "keeps the versions if vi's editor removes the file" $ withVersions [one, two] \dir -> do
    (code, _, err) <- printed <$> geWith (editor "rm $0") dir ["-e", "at a {vi " <> unpack v1 <> "}"]
    code `shouldBe` 1
    err `shouldSatisfy` isInfixOf " stays as it was"
    length <$> versionsIn dir `shouldReturn` 2
  it "says before the editor starts which versions saving will replace" $ withVersions [one, two, Deleted] \dir -> do
    changing dir \tx -> Store.setData tx (smallNID 2) (inlineContent "three")
    seen <- withLogGraph "ge test" (pure ()) dir \graph ->
      withTransaction graph Reading id \tx -> do
        ids <- query (connection tx) "SELECT n, id FROM change" []
        versions <- Store.dataVersions (connection tx) n1
        pure [TagOf change i | Tag n i <- map (.tag) versions, [SQLInteger n', SQLBlob change] <- ids, n == n']
    -- another ge writes in the place of another device while the editor runs
    let script = "echo editor; ge " <> dir <> " -e \"at a {sd x}\" >/dev/null; printf mine > $0"
    (code, out, err) <- printed <$> geWith (editor script) dir ["-e", "at a {vi " <> unpack v1 <> "}"]
    code `shouldBe` 0
    let (listed, rest) = List.break (== "editor") (lines out)
    take 1 listed `shouldBe` ["saving replaces these versions of the data of " <> tshow n1 <> ":"]
    map (take 1 . words) (drop 1 listed) `shouldBe` [[v1], [v2], ["^deleted"]]
    rest `shouldBe` ["editor"]
    -- the one that arrived was not listed, and stays
    err `shouldSatisfy` isInfixOf "it is now in conflict between 2 versions"
    versionsIn dir `shouldReturn` [inlineContent "three", inlineContent "mine"]
    -- the set-data names those that were listed, and no other
    [[SQLBlob bytes]] <- withLogGraph "ge test" (pure ()) dir \graph ->
      query graph.database "SELECT bytes FROM change ORDER BY n DESC LIMIT 1" []
    let actions = maybe [] (toList . (.actions)) (snd (decodeOperation (BL.fromStrict bytes)))
    [sort replaced | SetData _ _ replaced <- actions] `shouldBe` [sort seen]
  it "keeps what is written while the editor runs" $ withVersions [one] \dir -> do
    changing dir \tx -> Store.setData tx (smallNID 2) two
    -- another ge, in the place of another device
    let script = "ge " <> dir <> " -e \"at a {sd x}\"; printf mine > $0"
    (code, _, err) <- printed <$> geWith (editor script) dir ["-e", "at a vi"]
    (code, err)
      `shouldBe` ( 0,
                   "the data of "
                     <> tshow n1
                     <> " changed on this device while you edited it; it is now"
                     <> " in conflict between 2 versions\n"
                 )
    versionsIn dir `shouldReturn` [two, inlineContent "mine"]
  for_ [("with", [one]), ("without", [])] \(has', versions) -> do
    it ("says how to find a node " <> has' <> " data that is deleted while the editor runs") $ withVersions versions \dir -> do
      let script = "ge " <> dir <> " -e \"rmnf a\"; printf mine > $0"
      (code, _, err) <- printed <$> geWith (editor script) dir ["-e", "at a vi"]
      code `shouldBe` 0
      Just rest <- pure . lastMay $ T.splitOn "but nothing leads to it; `" err
      let (command, end) = T.breakOn "`" rest
      end `shouldBe` "` links it to the origin\n"
      ge dir ["-e", unpack command] >>= \(linked, _, _) -> linked `shouldBe` 0
      versionsIn dir >>= (`shouldSatisfy` (inlineContent "mine" `elem`))
      (_, listed, _) <- printed <$> ge dir ["-e", "ls edited"]
      listed `shouldSatisfy` (tshow n1 `isInfixOf`)
    it ("says how to finish the merge of a node " <> has' <> " data that is merged away while the editor runs") $ withVersions [] \dir -> do
      let n2 = smallNID 2
          script = "ge " <> dir <> " -e \"mg a a/x\"; printf mine > $0"
      for_ versions \content -> changing dir \tx -> Store.setData tx n2 content
      (code, _, err) <- printed <$> geWith (editor script) dir ["-e", "at a/x vi"]
      code `shouldBe` 0
      err
        `shouldSatisfy` isInfixOf
          ( "while you edited it, "
              <> tshow n2
              <> " was merged into "
              <> tshow n1
              <> " and has new changes; mg "
          )
      saved <- reading dir \tx -> map (.content) <$> Store.dataVersions (connection tx) n2
      saved `shouldSatisfy` (inlineContent "mine" `elem`)
  it "doesn't take a node for deleted when the graph is dualized" $ withVersions [] \dir -> do
    geWith (editor "printf mine > $0") dir ["-e", "d; at ~a/~x vi"] `shouldReturn` (0, "", "")
    map snd <$> dataIn dir `shouldReturn` ["mine"]
  it "says so also when that has a content that was there" $ withVersions [one, two] \dir -> do
    -- (another ge settles the conflict with a new version of the same content)
    let script = "ge " <> dir <> " -e \"at a {sd " <> unpack v1 <> "}\"; printf mine > $0"
    (code, _, err) <- printed <$> geWith (editor script) dir ["-e", "at a {vi " <> unpack v1 <> "}"]
    (code, err) `shouldSatisfy` \(c, e) -> c == 0 && "it is now in conflict between 2 versions" `isInfixOf` e
    versionsIn dir `shouldReturn` [one, inlineContent "mine"]
  it "keeps and gives away no content that is damaged, and says which one is" $ withVersions [one, two] \dir -> do
    withLogGraph "ge test" (pure ()) dir \g ->
      execute g.database "UPDATE data SET inline = ? WHERE inline = ?" $
        map SQLBlob ["eno", "one"]
    before <- versionsIn dir
    for_ ["at a split", "at a {sd " <> unpack v1 <> "}"] \line -> do
      (code, _, err) <- printed <$> ge dir ["-e", line]
      (code, err) `shouldSatisfy` \(c, e) -> c == 1 && "(inline-data-damaged " `isInfixOf` e
    versionsIn dir `shouldReturn` before
    (_, _, err) <- printed <$> ge dir ["-e", "at a cat"]
    for_ ["can't be read", "keep one with `at " <> tshow n1 <> " sd " <> v2 <> "`"] \part ->
      err `shouldSatisfy` isInfixOf part
    (code, _, _) <- ge dir ["-e", "at a {sd " <> unpack v2 <> "}"]
    code `shouldBe` 0
    versionsIn dir `shouldReturn` [two]
  it "writes the size that a version has, whatever the length of its damaged file" $ do
    let bytes = big "text"
        digest = contentHash bytes
        size = fromIntegral (length bytes)
        blob = Content digest size Nothing
        v = "^" <> unpack (take 6 (hashHex digest))
    for_
      [ ([blob, two], "at a {sd " <> v <> "}"),
        ([blob, two], "at a split"),
        ([blob], "at a/x {sd " <> show n1 <> "}"),
        ([blob], "at a/x {swd " <> show n1 <> "}"),
        ([blob], "mg --yes --keep a a/x")
      ]
      \(versions, line) -> withVersions versions \dir -> do
        createDirectoryIfMissing True (takeDirectory (blobPath dir digest))
        writeFile (blobPath dir digest) (B.replicate 70000 120)
        (code, _, _) <- ge dir ["-e", line]
        sizes <- withLogGraph "ge test" (pure ()) dir \g ->
          query g.database "SELECT DISTINCT size FROM data WHERE hash = ?" [SQLBlob digest]
        (line, code, sizes) `shouldBe` (line, 0, [[SQLInteger size]])
  it "merges nothing into a node whose data is damaged" $ withVersions [one] \dir -> do
    let bytesAre old new = withLogGraph "ge test" (pure ()) dir \g ->
          execute g.database "UPDATE data SET inline = ? WHERE inline = ?" $
            map SQLBlob [new, old]
    bytesAre "one" "eno"
    before <- versionsIn dir
    (code, _, err) <- printed <$> ge dir ["-e", "mg --yes --keep a a/x"]
    (code, err) `shouldSatisfy` \(c, e) -> c == 1 && "(inline-data-damaged " `isInfixOf` e
    versionsIn dir `shouldReturn` before
    bytesAre "eno" "one"
  it "gives each content its own node with split" $ withVersions [one, two] \dir -> do
    (code, out, err) <- printed <$> ge dir ["-e", "at a split"]
    (code, err) `shouldBe` (0, "")
    withoutTimes out
      `shouldSatisfy` \t ->
        (tshow n1 <> " keeps " <> v1 <> " (this device)\n") `isInfixOf` t
          && (" has " <> v2 <> " (this device)\n") `isSuffixOf` t
    versionsIn dir `shouldReturn` [one]
    (_, listed, _) <- printed <$> ge dir ["-e", "ls a/x"]
    length (lines listed) `shouldBe` 2
    sort . map snd . filter ((/= "a") . snd) <$> dataIn dir
      >>= (`shouldContain` ["one", "two"])
  it "keeps the version that split names, or the oldest, and gives each other content a whole copy" $
    for_ [(v2, two, [one, three]), ("", one, [two, three])] \(version, kept, others) ->
      withVersions [one, two, three] \dir -> do
        (loop, entered) <- changing dir \tx -> do
          (loop, _) <- plainLabelFor tx (getStdRandom uniform) "loop"
          (entered, _) <- plainLabelFor tx (getStdRandom uniform) "a"
          for_ [Edge n1 loop n1, Edge (smallNID 3) mergedIntoNID n1] (Store.insertEdge tx)
          pure (loop, entered)
        ge dir ["-e", "at a {split " <> unpack version <> "}"]
          >>= (`shouldSatisfy` \(code, _, _) -> code == 0)
        (edges, contents) <- reading dir \tx -> do
          edges <- toList <$> Store.allEdges (connection tx)
          let copies = [e.sink | e <- edges, e.source == nilNID, e.transition == entered, e.sink /= n1]
          contents <- for copies \copy ->
            (copy,) . map (.content) <$> Store.dataVersions (connection tx) copy
          pure (edges, contents)
        versionsIn dir `shouldReturn` [kept]
        map snd contents `shouldMatchList` map pure others
        [(e.source, e.sink) | e <- edges, e.transition == loop, e.source /= plainLabelsNID]
          `shouldMatchList` [(n, n) | n <- n1 : map fst contents]
        -- an id leads to one node still
        [e.sink | e <- edges, e.transition == mergedIntoNID] `shouldBe` [n1]
  it "copies data whose file isn't on this device, and short data inline" $
    for_ ["at a split", "at b {sd " <> show n1 <> "}", "at b {swd " <> show n1 <> "}", "at a {swd " <> show (smallNID 3) <> "}"] \command -> do
      let file = Content (contentHash "remote") 2000 Nothing
          b = smallNID 3
      for_ [one, file] \content -> withVersions [content] \dir -> do
        changing dir \tx -> link tx nilNID "b" b
        (code, _, err) <- printed <$> ge dir ["-e", command]
        (command, code, err) `shouldBe` (command, 0, "")
        -- as they are stored, inline or not
        stored <- reading dir \tx ->
          query (connection tx) "SELECT inline FROM data WHERE hash = ?" . pure . SQLBlob $
            case content of Content digest _ _ -> digest; Deleted -> ""
        (command, stored)
          `shouldBe` ( command,
                       (if "swd" `isInfixOf` command then take 1 else id) . replicate 2 $
                         [if content == one then SQLBlob "one" else SQLNull]
                     )
  it "leaves the edges that a node labels to it when it is split" $
    for_ [[one], [one, two]] \versions -> withVersions versions \dir -> do
      let labelled = Edge (smallNID 3) n1 (smallNID 4)
      changing dir (`Store.insertEdge` labelled)
      (code, _, _) <- ge dir ["-e", "at a split"]
      code `shouldBe` 0
      changing dir (\tx -> Store.edgesOf (connection tx) Store.AsSource labelled.source)
        `shouldReturn` [labelled]
  it "splits no deletion off, nor a plain label" $ withVersions [one, Deleted] \dir -> do
    ge dir ["-e", "at a split"] >>= (`shouldSatisfy` refusedWithCode "nothing-to-split")
    ge dir ["-e", "at a {split ^deleted}"] >>= (`shouldSatisfy` refusedWithCode "deleted-version")
    ge dir ["-e", "at a {sd " <> unpack v1 <> "; split}; ls a/x"]
      >>= (`shouldSatisfy` \(code, out, _) -> code == 0 && " is a copy of " `isInfixOf` (decodeUtf8 out :: Text))
    (label, _) <- changing dir \tx -> plainLabelFor tx (getStdRandom uniform) "a"
    ge dir ["-e", "at " <> show label <> " split"] >>= (`shouldSatisfy` refusedWithCode "split-plain-label")
    changing dir \tx -> Store.setDataReplacing tx label [] two
    ge dir ["-e", "at " <> show label <> " split"] >>= (`shouldSatisfy` refusedWithCode "split-plain-label")
  it "copies a node without a conflict, and takes only the name of its value" $ withVersions [one] \dir -> do
    for_ [v2, "^deleted"] \version ->
      ge dir ["-e", "at a {split " <> unpack version <> "}"] >>= (`shouldSatisfy` refusedWithCode "no-such-version")
    length . filter (== "one") . map snd <$> dataIn dir `shouldReturn` 1
    (code, out, err) <- printed <$> ge dir ["-e", "at a {split " <> unpack v1 <> "}"]
    (code, " is a copy of " `isInfixOf` out, err) `shouldBe` (0, True, "")
    length . filter (== "one") . map snd <$> dataIn dir `shouldReturn` 2
    -- what is taken from one of them stays on the other
    let intoX = changing dir \tx -> filter ((/= n1) . (.source)) <$> Store.edgesOf (connection tx) Store.AsSink (smallNID 2)
    copied <- intoX
    length copied `shouldBe` 1
    (removed, _, _) <- ge dir ["-e", "at " <> show n1 <> " {rm x}"]
    removed `shouldBe` 0
    intoX `shouldReturn` copied
  it "says in a dry run how many versions it would replace" $ withVersions [one, two] \dir -> do
    changing dir \tx -> Store.setData tx (smallNID 2) (inlineContent "three")
    (code, out, _) <- printed <$> ge dir ["--dry-run", "-e", "at a {sd x}"]
    code `shouldBe` 0
    out `shouldSatisfy` isInfixOf ("would set the data of " <> tshow n1 <> " (5 bytes), replacing 2 versions\n")
    versionsIn dir `shouldReturn` [one, two]
  it "matches only the member label by a step ., and keeps the white space of a tag" $ withVersions [] \dir -> do
    let ls path = (\(code, out, _) -> (code, out)) . printed <$> ge dir ["-e", "ls " <> path]
        run command = ge dir ["-e", command] >>= (`shouldSatisfy` \(code, _, _) -> code == 0)
        finds path = ls path >>= (`shouldSatisfy` \(code, out) -> code == 0 && tshow n1 `isInfixOf` out)
        findsNothing path = snd <$> ls path `shouldReturn` "no targets\n"
        tag = show tagsNID <> "/\"  spaced t \""
    -- typed white space stays
    run "tag #\"  spaced t \" a"
    finds (tag <> "/.")
    findsNothing (show tagsNID <> "/\"spaced t\"/.")
    findsNothing (tag <> "/\".\"")
    -- a typed "." is an ordinary label
    run ("mk o/\".\"/" <> show n1)
    finds "o/\".\""
    findsNothing "o/."
    -- by an entry that a user adds, the text finds the member label too
    run ("mk " <> show labelsNID <> "/\".\"/" <> show memberLabelNID)
    finds (tag <> "/\".\"")
  it "makes a new label in the change that renames an edge" $ withVersions [] \dir -> do
    let counts = withLogGraph "ge test" (pure ()) dir \g ->
          (,) <$> query g.database "SELECT count(*) FROM change" [] <*> query g.database "SELECT count(DISTINCT n) FROM node" []
    before <- counts
    (code, _, _) <- ge dir ["-e", "rn a unheard"]
    code `shouldBe` 0
    after <- counts
    (before, after) `shouldSatisfy` \case
      (([[SQLInteger c]], [[SQLInteger n]]), ([[SQLInteger c']], [[SQLInteger n']])) -> (c', n') == (c + 1, n + 1)
      _ -> False
  it "gives a copy no entry of the index, also in a dualized graph" $ withVersions [one] \dir -> do
    ge dir ["-e", "mk " <> show labelsNID <> "/key/" <> show n1]
      >>= (`shouldSatisfy` \(code, _, _) -> code == 0)
    ge dir ["-e", "cd a; d; split; d; split"]
      >>= (`shouldSatisfy` \(code, _, _) -> code == 0)
    (copies, entries) <- reading dir \tx ->
      (,)
        <$> (filter ((/= mergedIntoNID) . (.transition)) <$> Store.edgesOf (connection tx) Store.AsSink (smallNID 2))
        <*> labelsWithText (connection tx) "key"
    length copies `shouldBe` 3
    entries.indexed `shouldBe` [n1]
  it "says that node files have no versions" $ againIfKilled . withSystemTempDirectory "ge-files" $ \scratch -> do
    let dir = scratch </> "g"
    _ <- ge dir ["--new", "-e", "text a b"]
    ge dir ["-e", "at a cat"] `shouldReturn` (0, "b", "")
    for_ ["cat ^3", "vi ^3", "sd ^3", "split"] \command ->
      ge dir ["-e", "at a {" <> command <> "}"] >>= (`shouldSatisfy` refusedWithCode "no-versions-on-node-files")

spec_listedTags :: Spec
spec_listedTags =
  it "lists a node with every name of the tags that it is a member of" $
    withSystemTempDirectory "ge-tags" \scratch -> do
      let dir = scratch </> "g"
          tag name n = \tx -> link tx (systemNodeNamed "tags") name (smallNID n)
          member' n m = \tx -> Store.insertEdge tx (Edge (smallNID n) memberLabelNID (smallNID m))
          edits =
            [ \tx -> link tx nilNID "a" (smallNID 5),
              \tx -> link tx nilNID "b" (smallNID 6),
              tag "t" 2,
              tag "u" 2,
              member' 2 5,
              tag "w" 4,
              member' 4 5,
              member' 4 6,
              tag "x" 7,
              member' 7 6,
              -- lists what has a hash, and is no tag
              \tx -> link tx (systemNodeNamed "tags") "y" fileHashesNID,
              \tx -> Store.insertEdge tx (Edge fileHashesNID memberLabelNID (smallNID 6)),
              -- says something about the tag, and is no membership
              tag "v" 3,
              \tx -> link tx (smallNID 3) "note" (smallNID 5)
            ]
      createLogGraph dir
      changing dir \tx -> do
        ensureSystemNodes tx
        traverse_ ($ tx) edits
      (code, out, err) <- geWith [] dir ["-e", "ls"]
      (code, err) `shouldBe` (0, "")
      [ [name | name <- ["#t", "#u", "#v", "#w", "#x", "#y"], name `isInfixOf` l]
        | l <- lines (decodeUtf8 out :: Text),
          any (`isInfixOf` l) [tshow (smallNID 5), tshow (smallNID 6)]
        ]
        `shouldBe` [["#t", "#u", "#w"], ["#w", "#x"]]

-- | A node can have a hundred thousand links
spec_goingToAHub :: Spec
spec_goingToAHub =
  it "goes to a node and shows its data without reading its links" do
    let hub = smallNID 1
        allocated line size = withSQLiteGraph (hubWith size) \env -> do
          command <- either fail pure (parseCommand line)
          let run =
                runAppEffects
                  runReadlineNonInteractive
                  printingErrorsAndWarnings
                  interpretTimeAsIO
                  (filesystemBehaviorSQLite False)
                  env
                  (newIORef notOpened >>= \opened -> interpretCommand (openingOnce opened) command)
          -- (what only the first run does)
          run
          bytes <- allocatedBy run
          (view #now <$> readIORef env.history) `shouldReturn` hub
          pure (fromIntegral bytes :: Double)
        hubWith size tx = do
          Store.setData tx hub (inlineContent "")
          for_ [1 .. size] \n -> Store.insertEdge tx (Edge hub (smallNID 2) (smallNID (10 + n)))
    for_ ["cd " <> tshow hub, "cd " <> tshow hub <> "; cat"] \line -> do
      few <- allocated line 10
      many' <- allocated line 1000
      (line, many' / few) `shouldSatisfy` ((< 1.5) . snd)

-- | A path that parts and meets twice, with n * n matches: of each, only the walk
-- of the first route may stay in memory. With a solution kept for each, this
-- needs more than 170 MB, else less than 60.
spec_memoryOfMatches :: Spec
spec_memoryOfMatches =
  it "keeps of the matches of a path only the walks of its first route" $
    withSystemTempDirectory "ge-matches" \scratch -> do
      let dir = scratch </> "g"
          around n =
            [(nilNID, "a", n), (n, "u", n), (n, "v", n), (n, "b", nilNID)]
      createLogGraph dir
      changing dir \tx -> do
        ensureSystemNodes tx
        sequence_ [link tx source label sink | i <- [1 .. 300], (source, label, sink) <- around (smallNID i)]
      geWith [("GHCRTS", "-M100m")] dir ["-e", "cd a/@/(u & v)/@/b/a/@/(u & v)/@/b; nid"]
        `shouldReturn` (0, encodeUtf8 (tshow nilNID) <> "\n", "")

-- | Facts that other devices write
-- (docs/storage-sync/data-model.md, "The graph and its log")
spec_factsOfOtherDevices :: Spec
spec_factsOfOtherDevices = do
  let inGraph action = withSystemTempDirectory "ge-others" \scratch -> do
        let dir = scratch </> "g"
        createLogGraph dir
        changing dir \tx -> do
          ensureSystemNodes tx
          link tx nilNID "a" (smallNID 1)
        () <- action dir
        logGivesTables dir
      -- a change of another device, applied as the sync engine does
      receive dir actions = withLogGraph "ge test" (pure ()) dir \g -> do
        (_, n) <- storeReceived g.database (operationBy (replicate 16 8) (Hlc 5 0) actions)
        applyStored g.database n
      ls dir line = do
        (code, out, err) <- geWith [] dir ["-e", line]
        (line, code, err) `shouldSatisfy` \(_, c, _) -> c == 0
        -- (not "no targets")
        pure (filter ("@" `isInfixOf`) (lines (decodeUtf8 out :: Text)))
      -- gives the second graph the changes of the first that it lacks
      sync from to = withLogGraph "ge test" (pure ()) from \f -> withLogGraph "ge test" (pure ()) to \t -> do
        rows <-
          query
            f.database
            "SELECT c.id, p.id, c.device, c.hlc_wall, c.hlc_counter, c.length, c.bytes\
            \ FROM change c LEFT JOIN change p ON p.n = c.previous ORDER BY c.n"
            []
        for_ rows \row -> do
          known <- query t.database "SELECT n FROM change WHERE id = ?" (take 1 row)
          when (null known) do
            execute
              t.database
              "INSERT INTO change (id, previous, state, not_sent, device, hlc_wall, hlc_counter, length, bytes)\
              \ VALUES (?, (SELECT n FROM change WHERE id = ?), 1, 0, ?, ?, ?, ?, ?)"
              row
            [[SQLInteger n]] <- query t.database "SELECT max(n) FROM change" []
            applyStored t.database n
  it "numbers the targets of dd in node id order, the same on two devices" $
    inGraph \one -> inGraph \two -> do
      let numbered dir = do
            edges <- toList . (.edges) <$> sqliteContents dir
            pure (sort [(e.transition, e.sink) | e <- edges, e.source == nilNID, "d" `isPrefixOf` e.transition])
          exchange = sync one two >> sync two one
      for_ [(one, [3, 1, 2]), (two, [2, 3, 1])] \(dir, targets) ->
        for_ targets \k -> changing dir \tx -> link tx nilNID "d" (smallNID k)
      exchange
      for_ [one, two] (`ls` "dd d")
      exchange
      for_ [one, two] \dir ->
        numbered dir `shouldReturn` [("d" <> tshow k, smallNID k) | k <- [1, 2, 3]]
  it "loses no edge that one device moves while another one edits the same nodes" $
    for_
      [ ("rn a/x a/y", "rm a/y", [(1, "y", 5)], [(1, "x", 5)]),
        ("mv a/x b", "rm b/x", [(2, "x", 5)], [(1, "x", 5)]),
        ("mg a b", "rm a/x", [(1, "x", 5)], [(2, "x", 5)]),
        ("mg a b", "rmnf a", [(0, "b", 1), (1, "x", 5), (2, "merged-into", 1)], [(0, "a", 1), (1, "y", 5)]),
        -- what is new stays on the stub
        ("mg a b", "cl b/x b/new", [(1, "x", 5), (2, "new", 5)], [(1, "new", 5)])
      ]
      \(line, other, there, gone) -> inGraph \one' -> inGraph \two -> do
        let exchange = sync one' two >> sync two one'
            edgesOn dir = (.edges) <$> sqliteContents dir
            edgesOf' = map \(s, l, o) -> Edge (smallNID s) l (smallNID o)
        changing one' \tx ->
          for_ [(0, "b", 2), (1, "x", 5), (1, "y", 5), (2, "x", 5)] \(s, l, o) ->
            link tx (smallNID s) l (smallNID o)
        exchange
        _ <- ls one' line
        _ <- ls two other
        exchange
        edges <- edgesOn one'
        edgesOn two `shouldReturn` edges
        (line, other, filter (`notMember` edges) (edgesOf' there), filter (`member` edges) (edgesOf' gone))
          `shouldBe` (line, other, [], [])
  it "marks a stub when the creation of its label arrives after the merge" $ inGraph \dir -> do
    let (label, stub) = (smallNID 40, smallNID 41)
        backlinks = ls dir ("ls " <> show label <> "/~*" <> show mergedIntoNID)
        isMarked = map ("(merged, has new changes)" `isInfixOf`)
    receive dir [AddEdge (Edge (smallNID 1) l (smallNID 2)) | l <- [label, stub]]
    _ <- ls dir ("mg " <> show label <> " " <> show stub)
    isMarked <$> backlinks `shouldReturn` [False]
    receive dir [AddEdge (Edge plainLabelsNID stub stub), SetData stub (inlineContent "word") []]
    isMarked <$> backlinks `shouldReturn` [True]
    changing dir \tx -> do
      isPlainLabel (connection tx) stub `shouldReturn` True
      Store.nodeData (connection tx) stub `shouldReturn` Store.HasData (inlineContent "word")
  it "finds no label by a key that another device deleted" $ inGraph \dir -> do
    let semantic = smallNID 50
    key <- changing dir \tx -> do
      Store.insertEdge tx (Edge (smallNID 1) semantic (smallNID 2))
      fst <$> plainLabelFor tx (getStdRandom uniform) "author"
    _ <- ls dir ("rmnf " <> show key)
    receive dir [AddEdge (Edge labelsNID key semantic)]
    ls dir "ls a/author" `shouldReturn` []
    map withoutColors <$> ls dir "ls a/*" >>= (`shouldSatisfy` all (("a/*" <> tshow semantic) `isPrefixOf`))
    _ <- ls dir "mk a/author"
    length <$> changing dir (\tx -> Store.edgesOf (connection tx) Store.AsLabel semantic) `shouldReturn` 1
  it "reads the system label of a newer program like any other that isn't plain" $ inGraph \dir -> do
    let (cites, later) = (smallNID 50, smallNID 51)
        (citesText, laterText) = (smallNID 60, smallNID 61)
        systemEdgesNID = systemNodeNamed "system-edges"
        shown line = map (T.takeWhile (/= ' ') . withoutColors) <$> ls dir line
    receive dir $
      concat
        [ [AddEdge (Edge plainLabelsNID p p), SetData p (inlineContent text) [], AddEdge (Edge systemEdgesNID p l)]
        | (p, text, l) <- [(citesText, "cites", cites), (laterText, "later", later)]
        ]
        <> [AddEdge (Edge labelsNID citesText cites)]
        <> [AddEdge (Edge (smallNID 1) l (smallNID n)) | (l, n) <- [(cites, 2), (later, 3)]]
    shown "ls a/*" >>= (`shouldMatchList` ["a/cites", "a/*" <> tshow later])
    shown "ls a/cites" `shouldReturn` ["a/cites"]
    shown "ls a/later" `shouldReturn` []
    _ <- ls dir "mk a/new/cites"
    length <$> changing dir (\tx -> Store.edgesOf (connection tx) Store.AsLabel cites) `shouldReturn` 2
  it "lists an edge that two devices added once" $ inGraph \dir -> do
    [edge] <- reading dir \tx ->
      Store.edgesOf (connection tx) Store.AsSink (smallNID 1)
    receive dir [AddEdge edge]
    reading dir \tx -> do
      query (connection tx) "SELECT count(*) FROM edge WHERE o = ?" [SQLText (nidRepresentation (smallNID 1))]
        `shouldReturn` [[SQLInteger 2]]
      for_ [(Store.AsSource, edge.source), (Store.AsSink, edge.sink)] \(place, n) ->
        filter (== edge) <$> Store.edgesOf (connection tx) place n `shouldReturn` [edge]
    length <$> ls dir "ls" `shouldReturn` 1
    length <$> ls dir "ls a/~a" `shouldReturn` 1
  it "reads and edits a graph in which system nodes have an unexpected shape" $ inGraph \dir -> do
    let (tag, unknown) = (smallNID 4, smallNID 60)
    receive
      dir
      [ -- a tag whose name is a label without a text, and one without a name
        AddEdge (Edge tagsNID unknown tag),
        AddEdge (Edge tagsNID memberLabelNID (smallNID 5)),
        AddEdge (Edge tag memberLabelNID (smallNID 1)),
        -- an entry of the index for no label, and data that ge itself refuses
        AddEdge (Edge labelsNID unknown (smallNID 6)),
        SetData tagsNID (inlineContent "data") []
      ]
    length <$> ls dir "ls" `shouldReturn` 1
    ls dir ("ls " <> show tagsNID <> "/*") >>= \tags -> length tags `shouldBe` 2
    for_ ["mk a/b", "tag #t a", "mk " <> show tag <> "/c", "gc"] (ls dir)
    length <$> ls dir "ls a/b" `shouldReturn` 1
    length <$> ls dir "ls #t/." `shouldReturn` 1

-- | @gc@ (docs/storage-sync/data-conflicts-in-use.md, "Garbage
-- collection")
spec_unreachedNodes :: Spec
spec_unreachedNodes = do
  let n = smallNID
      system = systemNodeNamed
      ge = geWith []
      printed (code, out, err) = (code :: Int, decodeUtf8 out :: Text, decodeUtf8 err :: Text)
      -- the headings, and the ids under them
      listed (code, out, err) = (code, [headingOrId l | l <- lines (decodeUtf8 out)], decodeUtf8 err :: Text) :: (Int, [Text], Text)
      -- (ids are in color)
      headingOrId l = if "  " `isPrefixOf` l then take 13 (T.dropWhile (/= '@') l) else l
      inGraph action = withSystemTempDirectory "ge-gc" \scratch -> do
        let dir = scratch </> "g"
        createLogGraph dir
        changing dir \tx -> do
          ensureSystemNodes tx
          -- reached from the origin
          link tx (n 0) "a" (n 1)
          -- two nodes that lead to each other
          link tx (n 2) "x" (n 3)
          link tx (n 3) "y" (n 2)
          -- tagged, and typed
          link tx (system "tags") "t" (n 4)
          Store.insertEdge tx (Edge (n 4) memberLabelNID (n 5))
          link tx (system "mime-types") "image" (n 6)
          link tx (n 6) "png" (n 7)
          Store.insertEdge tx (Edge (n 7) memberLabelNID (n 8))
          for_ [2 .. 8] (Store.ensureNode tx . n)
          (label, _) <- plainLabelFor tx (getStdRandom uniform) "a"
          Store.insertEdge tx (Edge (n 9) label (n 1))
          -- the name of a label is no garbage
          Store.insertEdge tx (Edge label nameLabelNID (n 10))
          Store.setData tx (n 10) (inlineContent "a name")
        -- deleted on another device, which did not see its edge
        changing dir (`Store.removeNodeTags` n 9)
        action dir
      cutOff =
        [ "2 nodes that nothing leads to:",
          tshow (n 2),
          tshow (n 3),
          "1 node that nothing leads to, deleted or merged but still in use:",
          tshow (n 9)
        ]
      indexed = ["1 node that only types, import URLs and the like lead to:", tshow (n 8)]
      tagged = ["1 node that only tags, or tags and the like, lead to:", tshow (n 5)]
  it "lists the nodes that nothing or only system nodes lead to" $ inGraph \dir ->
    listed <$> ge dir ["-e", "gc"] `shouldReturn` (0, cutOff <> indexed, "")
  it "lists those that tags lead to when asked" $ inGraph \dir ->
    listed <$> ge dir ["-e", "gc --tagged"] `shouldReturn` (0, cutOff <> indexed <> tagged, "")
  it "doesn't count what tags lead to as reached, also if the origin leads to tags" $ inGraph \dir -> do
    changing dir \tx ->
      link tx (n 0) "my tags" (system "tags")
    listed <$> ge dir ["-e", "gc --tagged"] `shouldReturn` (0, cutOff <> indexed <> tagged, "")
  it "leaves out what a long path reaches, and every node of the trees and of labels" $ inGraph \dir -> do
    changing dir \tx -> do
      link tx (n 1) "b" (n 11)
      link tx (n 11) "c" (n 12)
      (label, _) <- plainLabelFor tx (getStdRandom uniform) "a"
      Store.insertEdge tx (Edge label descriptionLabelNID (n 13))
      Store.setData tx (n 13) (inlineContent "what it means")
      link tx (system "file-extensions") "jpg" (n 14)
      Store.insertEdge tx (Edge (n 14) memberLabelNID (n 15))
      link tx (system "https") "example.com" (n 16)
      link tx (n 16) "page" (n 17)
      for_ [11 .. 17] (Store.ensureNode tx . n)
      -- deleted on another device, which saw neither type nor tag
      for_ [5, 8] (Store.removeNodeTags tx . n)
    let changes = withLogGraph "ge test" (pure ()) dir \g -> query g.database "SELECT count(*) FROM change" []
    before <- changes
    listed
      <$> ge dir ["-e", "gc --tagged"]
        `shouldReturn` ( 0,
                         cutOff
                           <> [ "2 nodes that only types, import URLs and the like lead to:",
                                tshow (n 15),
                                tshow (n 17),
                                "1 node that only types, import URLs and the like lead to, deleted or merged but still in use:",
                                tshow (n 8),
                                "1 node that only tags, or tags and the like, lead to, deleted or merged but still in use:",
                                tshow (n 5)
                              ],
                         ""
                       )
    -- it only lists them
    changes `shouldReturn` before
  it "leaves out stubs" $ inGraph \dir -> do
    -- mg leaves a deletion on the stub
    changing dir \tx -> Store.setData tx (n 3) (inlineContent "data")
    (code, _, _) <- printed <$> ge dir ["-e", "mg @000000000002 @000000000003; rmnf @000000000009"]
    code `shouldBe` 0
    listed
      <$> ge dir ["-e", "gc"]
        `shouldReturn` (0, ["1 node that nothing leads to:", tshow (n 2)] <> indexed, "")
    printed <$> ge dir ["-e", "rmnf @000000000002; rmnf @000000000008; gc"] `shouldReturn` (0, "deleted 1 node and 3 edges\ndeleted 1 node and 1 edge\nno nodes to list\n", "")
  it "lists a stub that another device used" $ inGraph \dir -> do
    (code, _, _) <- printed <$> ge dir ["-e", "mg @000000000002 @000000000003"]
    code `shouldBe` 0
    changing dir \tx -> do
      Store.insertEdge tx (Edge (n 3) memberLabelNID (n 1))
      Store.removeNodeTags tx (n 3)
    listed
      <$> ge dir ["-e", "gc"]
        `shouldReturn` ( 0,
                         [ "1 node that nothing leads to:",
                           tshow (n 2),
                           "2 nodes that nothing leads to, deleted or merged but still in use:",
                           tshow (n 3),
                           tshow (n 9)
                         ]
                           <> indexed,
                         ""
                       )
  it "refuses a graph of node files" $ againIfKilled . withSystemTempDirectory "ge-files" $ \scratch -> do
    (code, _, err) <- printed <$> ge (scratch </> "g") ["--new", "-e", "gc"]
    code `shouldBe` 1
    err `shouldSatisfy` isInfixOf "(gc-on-node-files)"

-- | The golden tests, run on a graph of node files and on a SQLite graph with
-- the same contents: what @ge@ prints and what the graph then holds are the
-- same, but for what 'comparable' leaves out. Not those on damaged graphs, whose
-- node files a SQLite graph can't have, and not those of @mg@, which merges in
-- its own way there ('spec_mergingInCommands'), or in 'differingGoldens'.
test_goldensOnSQLite :: IO TestTree
test_goldensOnSQLite =
  testGroup "goldens on SQLite"
    . map mkSQLiteGoldenTest
    . filter ((`notMember` differingGoldens) . pack . takeBaseName)
    . filter (\file -> not (any (`isInfixOf` file) ["/damaged/", "/mg/"]))
    <$> inputFiles

-- | The golden tests that differ on purpose, each with why
differingGoldens :: Map Text Text
differingGoldens =
  mapFromList
    [ ("mg", "the first node by id survives, and the other is a stub"),
      ("mg-complex", "the first node by id survives, and the others are stubs"),
      ("mg-targets", "the first node by id survives, and the others are stubs"),
      ("import-twice", "an import reuses only the node that the same edge leads to"),
      ("rmnf-new-node", "an edge of node files leads to a new node from its date, and counts"),
      ("set-data-version", "node files have no versions of data")
    ]

mkSQLiteGoldenTest :: FilePath -> TestTree
mkSQLiteGoldenTest path = testCase (takeBaseName path) do
  golden <-
    either (assertFailure . ((path <> ": ") <>)) pure . parseGoldenTest
      =<< B.readFile path
  expected <- do
    (ran, contents) <- nodeFilesRun path golden
    comparable ran <$> either throwIO pure contents
  withSystemTempDirectory "sqlite-golden" \scratch -> do
    let graph = scratch </> "graph"
        toSQLite nodeFiles = sqliteGraphFromNodeFiles nodeFiles graph $> graph
        -- membership is typed "" for node files
        typed = golden {input = encodeUtf8 (T.replace "\"\"" "." (decodeUtf8 golden.input))}
    actual <- runGraphEditorOn toSQLite typed \dir ran ->
      comparable ran <$> sqliteContents dir
    unless (actual == expected) do
      writeFileUtf8 (scratch </> "expected") expected
      writeFileUtf8 (scratch </> "actual") actual
      (_, diff, _) <-
        readProcess (proc "diff" ["-U1", scratch </> "expected", scratch </> "actual"])
      assertFailure (path <> " on a SQLite graph:\n" <> unpack (decodeUtf8 (toStrict diff) :: Text))

-- | What a run printed and the graph that it left, as text in which these
-- differences between the stores don't show:
--
-- * New nodes are named by the order in which their ids were drawn, since the
--   tree of dates and plain labels take ids too. (Lines are sorted, as nodes
--   are listed by their ids.)
-- * Membership is written \"\" in node files, and . otherwise.
-- * Times, which SQLite graphs also have for nodes that were only changed.
-- * How many plain labels were created, and the ids written with labels in the
--   routes of @%all(…)@.
comparable :: GoldenTest -> Contents -> Text
comparable ran contents =
  unlines
    [ "exit code " <> tshow ran.exitCode,
      sorted (withoutTimes (withoutLabels (decodeUtf8 ran.stdOut))),
      "stderr",
      sorted (withoutLabels (decodeUtf8 ran.stdErr)),
      "graph",
      sorted . unlines $
        map tshow (toList contents.nodes)
          <> map tshow (toList contents.edges)
          <> map tshow (mapToList contents.nodeData)
    ]
    & T.replace "\"\"" "."
    & T.replace "\".\"" "."
    & renamed
  where
    sorted = unlines . sort . map renamed . lines
    everything =
      decodeUtf8 (ran.stdOut <> ran.stdErr)
        <> unwords (map tshow (toList contents.nodes))
    new = [n | n <- drawnIds, n `isInfixOf` everything]
    names = [(n, "new" <> tshow i) | (i, n) <- zip [1 :: Int ..] new]
    renamed text = foldl' (\t (n, name) -> T.replace n name t) text names
    withoutLabels :: Text -> Text
    withoutLabels =
      ([Regex.regex|(?<=[\w"])(?<!\x1b\[0;34m)@[0-9A-Za-z_-]{12}|] . Regex.match .~ "")
        . ([Regex.regex|(would create|created) \d+ plain labels?\n|] . Regex.match .~ "")
    -- the last column of a listing
    withoutTimes = unlines . map (fst . T.breakOn "\ESC[0;33m") . lines

-- | The first ids that a run of @ge@ in a golden test draws
drawnIds :: [Text]
drawnIds =
  map nidRepresentation . take 400 . List.unfoldr (Just . uniform) $ mkStdGen 0

-- | Import `s.g` in the directory to `g` at a terminal, with a script for bash
-- that runs the command in its arguments (its name is the path of a copy).
-- Each action is done once the import waits for an answer, with the terminal
-- and the process. What it said is returned.
importAtTerminal :: FilePath -> String -> [Fd -> CPid -> IO ()] -> IO (ExitCode, ByteString)
importAtTerminal scratch script actions = withSystemTempDirectory "ge-data" \dataHome -> do
  environment <- getEnvironment
  bracket openPseudoTerminal (\(ours, its) -> closeFd ours *> closeFd its) \(ours, its) -> do
    input <- fdToHandle =<< dup its
    let config =
          proc "bash" ["-c", "set -o pipefail; " <> script, scratch </> "copy", "ge", "--import-node-files", scratch </> "s.g", scratch </> "g", "-e", "nid"]
            & setStdin (useHandleClose input)
            & setStdout createPipe
            & setEnv (geEnvironment dataHome environment)
    withProcessTerm config \p -> do
      Just pid <- getPid p
      let untilPrompt said
            | "\n> " `B.isSuffixOf` said = pure said
            | otherwise =
                B.hGetSome (getStdout p) 4096 >>= \part ->
                  if null part then pure said else untilPrompt (said <> part)
      said <- timeout 60000000 (for actions \act -> untilPrompt "" <* act ours pid)
      rest <- B.hGetContents (getStdout p)
      code <- waitExitCode p
      _ <- notKilled (if code == ExitFailure 137 then ExitFailure (-9) else code)
      pure (code, concat (concat said) <> rest)

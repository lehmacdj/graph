-- | Completion stuff for the interface
module Executable.GraphEditor.Completion where

import Control.Arrow
import Control.Concurrent (forkIO, forkIOWithUnmask, killThread, threadDelay)
import Control.Exception qualified as E
import Control.Lens
import DAL.Interpreters.SQLiteGraphEditing (readingSQLiteGraph)
import DAL.Log.Blobs (blobPath, storeBlob)
import DAL.Log.Database
  ( Access (..),
    Transaction,
    connection,
    createLogGraph,
    withLogGraph,
    withTransaction,
  )
import DAL.Log.Labels (ensureSystemNodes, plainLabelFor, toNFC)
import DAL.Log.Operation (Content (..), contentHash)
import DAL.Log.Store qualified as Store
import DAL.RawGraph (GraphStore (..))
import DAL.Serialization (nodesWithPrefix, serializeNodeEx)
import Data.Char (isDigit)
import Data.Text qualified as T
import Effect.IOWrapper.FileSystem (expandHome)
import Effect.IOWrapper.GetTime
import Effectful.Provider.List
import Effectful.Readline (runReadlineNonInteractive)
import Error.UserError
import Error.Warn
import Graph.AppInterpreters
import Graph.GraphEditing
import Graph.Labels (getRedirects)
import Graph.NodeLocated
import Graph.PathPattern.Execution (completionReads, completionTransitions)
import Graph.Stubs (meantBy, resolvingStubsWith, survivorOf)
import Graph.SystemNodes.Shared (mergedIntoNID, plainLabelsNID)
import Models.Completion (Candidate (..), CompletionLookups (..), Completions (..))
import Models.Completion qualified as Core
import Models.Connect
import Models.Edge
import Models.NID
import Models.Node
import Models.Path (TypedLabel)
import MyPrelude
import System.Console.Haskeline
import System.Directory
  ( createDirectory,
    doesDirectoryExist,
    getHomeDirectory,
    listDirectory,
    withCurrentDirectory,
  )
import System.Posix.Files (setFileMode)
import System.Random (getStdRandom, mkStdGen, uniform)
import Utils.Parsing.Marks (openQuote)
import Utils.Testing
import Utils.Testing.TempGraph

-- | What ends the REPL, as the whole line: no commands of the language
quitCommands :: [Text]
quitCommands = [":q", ":quit"]

-- | Print the warnings of reading the graph, and offer nothing for its
-- errors.
noCandidatesOnError :: ErrorHandlingBehavior [a]
noCandidatesOnError =
  printWarnings
    >>> (`handleError` const (pure []))

-- | Completion as haskeline does it, given the completions of the core
-- ("Models.Completion"), with the 'quitCommands' that the line begins:
-- haskeline gives the text before the cursor reversed, and takes it back
-- without the word that is replaced.
completeWith ::
  CompletionLookups IO -> (String, String) -> IO (String, [Completion])
completeWith lookups (i, pack -> afterwards) =
  Core.complete lookups before afterwards <&> \c ->
    -- a line that begins a quit command and nothing else is replaced whole
    let replaced = if null c.candidates && not (null quits) then length before else c.replaced
     in ( drop replaced i,
          sharingWholeEscapes replaced (map completion (c.candidates <> quits))
        )
  where
    before = pack (reverse i)
    quits =
      [ Core.candidate q True
      | null afterwards,
        q <- quitCommands,
        before `isPrefixOf` q
      ]
    completion x = Completion (unpack x.text) (unpack x.listed) x.finished

-- | The completions, of which what haskeline puts in the line when there are
-- several, the common part of their replacements, does not end inside an
-- escape of a quoted label (@"\\@ of @"\\t"@ and @"\\n"@). Where
-- it would, the first replacement is cut to the whole characters before the
-- escape, but not to fewer than are typed. That makes it the common part. The list
-- still shows the label. Only haskeline's menu completion, which a user has
-- to choose in @~/.haskeline@, would put the cut one in the line.
sharingWholeEscapes :: Int -> [Completion] -> [Completion]
sharingWholeEscapes typed = \case
  c : cs@(_ : _)
    | cut > 0,
      -- a label, not the path of a file with a backslash in its name
      isJust (openQuote (pack shared)) ->
        c {replacement = take (max typed (length shared - cut)) shared} : cs
    where
      shared = foldl' commonPart (replacement c) (map replacement cs)
      commonPart a b = map fst (takeWhile (uncurry (==)) (zip a b))
      cut = splitEscape shared
      -- how much of the end of the text is an escape that goes on in one of
      -- the replacements
      splitEscape = \case
        "\\" -> 1
        '\\' : rest@(d : _)
          | isDigit d -> case span isDigit rest of
              (code, "") | any codeGoesOn (c : cs) -> 1 + length code
              (_, rest') -> splitEscape rest'
        '\\' : _ : rest -> splitEscape rest
        _ : rest -> splitEscape rest
        "" -> 0
      codeGoesOn = any isDigit . take 1 . drop (length shared) . replacement
  cs -> cs

spec_completeWith :: Spec
spec_completeWith = do
  -- the line as haskeline leaves it after taking each candidate: what it
  -- keeps of the line, then the candidate, then a space if it is finished
  -- and the only one
  let completedTo lookups line = do
        (rest, cs) <- completeWith lookups (reverse line, "")
        pure
          [ reverse rest <> replacement c <> [' ' | isFinished c, [_] <- [cs]]
          | c <- cs
          ]
      oneNode =
        Core.withoutGraph
          { nodesWithPrefix = \prefix ->
              pure
                [n | let n = smallNID 1, prefix `isPrefixOf` nidRepresentation n]
          }
  it "completes an id with one @" $
    completedTo oneNode "ls @0" `shouldReturn` ["ls @000000000001"]
  it "adds no space after the / that a term needs" $
    completedTo Core.withoutGraph "ls (a & b)" `shouldReturn` ["ls (a & b)/"]
  it "quotes a label that has to be, in a quote typed or not" do
    let quoting =
          Core.withoutGraph
            { labelsAt = \_ _ -> pure ["hello world", "help"]
            }
    completedTo quoting "ls \"hello w" `shouldReturn` ["ls \"hello world\""]
    completedTo quoting "ls hello"
      `shouldReturn` ["ls \"hello world\""]
    completedTo quoting "ls hel"
      `shouldReturn` ["ls \"hello world\"", "ls \"help\""]
  it "completes the path of :import without a space after it" do
    let files =
          Core.withoutGraph {filePathsWithPrefix = \_ -> pure ["dir/a b"]}
    completedTo files ":i dir/a" `shouldReturn` [":i dir/a b"]
  it "lists a file path as its last component" do
    let files =
          Core.withoutGraph
            { filePathsWithPrefix = \_ -> pure ["dir/a b", "dir/sub/"]
            }
    (_, cs) <- completeWith files (reverse ":i dir/", "")
    map display cs `shouldBe` ["a b", "sub/"]
  it "puts no part of an escape in the line for several candidates" do
    -- what haskeline puts in place of what is typed: the common part of
    -- the replacements
    let shared labels line = do
          let lookups = Core.withoutGraph {labelsAt = \_ _ -> pure labels}
          (rest, cs) <- completeWith lookups (reverse line, "")
          length cs `shouldBe` length labels
          let common = foldr1Ex (\a b -> map fst (takeWhile (uncurry (==)) (zip a b)))
          pure (reverse rest <> common (impureNonNull (map replacement cs)))
    shared ["\t", "\n"] "ls " `shouldReturn` "ls \""
    shared ["\t", "\n"] "ls \"" `shouldReturn` "ls \""
    shared ["a\\\t", "a\\\n"] "ls a" `shouldReturn` "ls \"a\\\\"
    -- the codes 1, 14 and 15
    shared ["a\1", "a\14"] "ls a" `shouldReturn` "ls \"a"
    shared ["a\14", "a\15"] "ls a" `shouldReturn` "ls \"a"
    -- whole escapes stay
    shared ["\tb", "\tc"] "ls " `shouldReturn` "ls \"\\t"
    shared ["\1b", "\1c"] "ls " `shouldReturn` "ls \"\\1"
  it "lists the whole candidates whose common part it cuts" do
    let lookups = Core.withoutGraph {labelsAt = \_ _ -> pure ["\t", "\n"]}
    (_, cs) <- completeWith lookups (reverse "ls ", "")
    map display cs `shouldBe` ["\"\\t\"", "\"\\n\""]
  it "leaves a file path with backslashes whole" do
    let lookups =
          Core.withoutGraph {filePathsWithPrefix = \_ -> pure ["a\\b", "a\\c"]}
    (_, cs) <- completeWith lookups (reverse ":i a", "")
    map replacement cs `shouldBe` ["a\\b", "a\\c"]
  it "completes the names of commands, the REPL's own too" do
    completedTo Core.withoutGraph "nid; fs" `shouldReturn` ["nid; fsck "]
    completedTo Core.withoutGraph ":q" `shouldReturn` [":q", ":quit"]
    completedTo Core.withoutGraph ":qu" `shouldReturn` [":quit "]

-- | What completion reads from the graph that the REPL has open, with a
-- choice of what becomes of the errors and warnings of reading labels.
--
-- Damage that completing reads past is not among the warnings: only a
-- command line warns of it ('warningOfDamageReadPast'), which is what the
-- user runs next. A warning here would be written into the line that the
-- user is editing.
graphLookups :: ErrorHandlingBehavior [TypedLabel] -> Env -> CompletionLookups IO
graphLookups handling env =
  CompletionLookups
    { nodesWithPrefix = \prefix ->
        ( case env.store of
            NodeFiles -> do
              base <- readIORef $ env ^. #filePath
              nodesWithPrefix base prefix
            SQLiteStore g ->
              readingSQLiteGraph g ((`Store.nodesWithPrefix` prefix) . connection)
        )
          `catch` \(_ :: SomeException) -> pure [],
      labelsAt = \here beginning ->
        runAppEffects
          runReadlineNonInteractive
          handling
          interpretTimeAsIO
          filesystemBehaviorDryRun
          env
          do
            nid <- currentLocation
            -- an @ that does nothing is not warned about here. Nothing
            -- here bounds how long a large prefix takes to compile
            -- (docs/path-cost-limits.md): 'completionFunction' gives up
            -- on one that isn't done in time ('completingWithin').
            provideListWith_ @GraphEditing Reading do
              -- an id means what it means in a command, which also says so
              -- when the node was merged into another
              let survivor n =
                    survivorOf getRedirects n >>= either throwError pure . meantBy n
              meant <- traverse (resolvingStubsWith absurd survivor) here
              completionTransitions completionReads nid meant beginning,
      labelTextAsStored = case env.store of
        NodeFiles -> id
        SQLiteStore _ -> toNFC,
      filePathsWithPrefix = filePathsWithPrefix getHomeDirectory
    }

-- | The files and directories whose path begins with this one, given the
-- home directory: in the directory that it names, those whose name begins
-- with its last component, each written after the directory as it is
-- typed, and a directory's with a @/@ after it. The path is read as
-- @:import@ reads it: relative to the working directory, and with a @~@
-- for the home directory ('expandHome'), so a @~@ alone is completed to
-- @~/@ too. Hidden files, whose name begins with a @.@, are offered once a
-- @.@ is typed, and so are @./@ and @../@. Where the directory or the
-- home directory can't be read there are none.
filePathsWithPrefix :: IO FilePath -> Text -> IO [Text]
filePathsWithPrefix home typed = handle (\(_ :: IOException) -> pure []) do
  let (directory, name) = T.breakOnEnd "/" typed
      shown entry =
        name `isPrefixOf` entry
          && ("." `isPrefixOf` name || not ("." `isPrefixOf` entry))
      -- which listDirectory leaves out
      dots = [d | d <- [".", ".."], not (null name), name `isPrefixOf` d]
  listed <-
    if null directory then pure "." else expandHome home (unpack directory)
  entries <- filter shown . map pack <$> listDirectory listed
  -- at once: on a slow file system each takes as long as a round trip
  marked <- pooledMapConcurrentlyN 16 (marking listed) entries
  -- the working directory may hold a directory called ~ too
  pure . sort . ordNub . map (directory <>) $
    ["~/" | typed == "~"] <> map (<> "/") dots <> marked
  where
    marking listed entry = do
      isDirectory <- doesDirectoryExist (listed </> unpack entry)
      pure (entry <> bool "" "/" isDirectory)

spec_filePathsWithPrefix :: Spec
spec_filePathsWithPrefix = do
  -- what is offered after a directory with a.txt, ab, ~x, .hidden and
  -- sub/b c, which is also the home directory
  let offeredIn test = withSystemTempDirectory "completion" \dir -> do
        createDirectory (dir </> "sub")
        for_ ["a.txt", "ab", "~x", ".hidden", "sub/b c"] \f ->
          writeFile (dir </> f) ""
        let inDir = pack dir
            offered typed =
              map (drop (length inDir))
                <$> filePathsWithPrefix (pure dir) (inDir <> typed)
        test (filePathsWithPrefix (pure dir)) offered
  it "offers the files and directories that begin with the path" $
    offeredIn \_ offered -> do
      offered "/" `shouldReturn` ["/a.txt", "/ab", "/sub/", "/~x"]
      offered "/a" `shouldReturn` ["/a.txt", "/ab"]
      offered "/sub/" `shouldReturn` ["/sub/b c"]
      offered "/sub/b " `shouldReturn` ["/sub/b c"]
      offered "/missing/" `shouldReturn` []
  it "offers hidden files, . and .. once a . is typed" $
    offeredIn \_ offered -> do
      offered "/." `shouldReturn` ["/../", "/./", "/.hidden"]
      offered "/.." `shouldReturn` ["/../"]
      offered "/sub/.." `shouldReturn` ["/sub/../"]
  it "reads a ~ as the home directory, keeping it as typed" $
    offeredIn \inHome _ -> do
      inHome "~/" `shouldReturn` ["~/a.txt", "~/ab", "~/sub/", "~/~x"]
      inHome "~/sub/" `shouldReturn` ["~/sub/b c"]
  it "offers files whose name begins with ~ as well as ~/" $
    offeredIn \inHome offered -> do
      offered "/~" `shouldReturn` ["/~x"]
      -- a ~ alone is in the working directory, where there may be more
      inHome "~" >>= (`shouldContain` ["~/"])
  it "offers ~/ once where a directory is called ~ too" $
    withSystemTempDirectory "completion" \dir -> do
      createDirectory (dir </> "~")
      withCurrentDirectory dir $
        filePathsWithPrefix (pure dir) "~" `shouldReturn` ["~/"]
  it "offers nothing when the home directory can't be found" do
    let noHome = throwIO (userError "no home directory")
    filePathsWithPrefix noHome "~/" `shouldReturn` []

spec_graphLookups :: Spec
spec_graphLookups = do
  it "offers nothing for a path with a directive" $
    withEmptyTempGraph \dir -> do
      -- the origin -a-> 1 and -b-> 2, each consistent
      let n1 = smallNID 1
          n2 = smallNID 2
          write :: Node Text () -> IO ()
          write n = serializeNodeEx (n $> Nothing) dir
      write $
        emptyNode nilNID
          & #outgoing .~ setFromList [Connect "a" n1, Connect "b" n2]
      write $ emptyNode n1 & #incoming .~ singletonSet (Connect "a" nilNID)
      write $ emptyNode n2 & #incoming .~ singletonSet (Connect "b" nilNID)
      env <- initEnv dir NodeFiles (mkStdGen 0) defaultSettings
      let offered line =
            map replacement . snd
              <$> completeWith
                (graphLookups noCandidatesOnError env)
                (reverse line, "")
      -- what is offered without a directive, for comparison
      offered "ls " `shouldReturn` ["a", "b"]
      for_ ["ls %last/a", "ls %history(0)/a", "ls a/%last/a", "ls %last/"] \line ->
        offered line `shouldReturn` []
  it "completes past damage without a warning or an error" $
    withEmptyTempGraph \dir -> do
      -- the origin -b-> 1 -d-> 2, where the node 1 doesn't record b
      let n1 = smallNID 1
          n2 = smallNID 2
          write :: Node Text () -> IO ()
          write n = serializeNodeEx (n $> Nothing) dir
      write $ emptyNode nilNID & #outgoing .~ singletonSet (Connect "b" n1)
      write $ emptyNode n1 & #outgoing .~ singletonSet (Connect "d" n2)
      write $ emptyNode n2 & #incoming .~ singletonSet (Connect "d" n1)
      env <- initEnv dir NodeFiles (mkStdGen 0) defaultSettings
      said <- newIORef []
      let note :: (IOE :> r) => UserError -> Eff r ()
          note e = liftIO (modifyIORef said (show e :))
          recording :: ErrorHandlingBehavior [TypedLabel]
          recording =
            interpret (\_ (Warn e) -> note e)
              >>> (`handleError` \e -> note e $> [])
      -- the input is given reversed, as haskeline gives it
      (_, completions) <-
        completeWith (graphLookups recording env) (reverse "ls b/", "")
      map replacement completions `shouldBe` ["d"]
      readIORef said `shouldReturn` []
  it "offers no node for a file that is not named after one" $
    withEmptyTempGraph \dir -> do
      writeFile (dir </> "n.json") "{}"
      env <- initEnv dir NodeFiles (mkStdGen 0) defaultSettings
      offeredBy env "ls @" `shouldReturn` [show nilNID]
      offeredBy env "ls @n" `shouldReturn` []
  it "offers no node when the graph's directory can't be listed" $
    withSystemTempDirectory "completion" \dir -> do
      env <- initEnv (dir </> "gone") NodeFiles (mkStdGen 0) defaultSettings
      -- the / that can follow the @
      offeredBy env "ls @" `shouldReturn` ["/"]
  it "finds a composed label of a SQLite graph by decomposed characters" $
    withSQLiteGraph
      ( \tx -> do
          addEdge tx nilNID "\233t\233" (smallNID 1)
          addEdge tx nilNID "e" (smallNID 2)
      )
      \env -> do
        let taken line = do
              (rest, cs) <-
                completeWith (graphLookups noCandidatesOnError env) (reverse line, "")
              pure [reverse rest <> replacement c | c <- cs]
        taken "ls \233" `shouldReturn` ["ls \233t\233"]
        -- all that is typed of the label is replaced
        taken "ls \"e\769" `shouldReturn` ["ls \"\233t\233\""]
        taken "ls \"e\769te\769" `shouldReturn` ["ls \"\233t\233\""]
        -- an e without its accent is another letter
        taken "ls \"e" `shouldReturn` ["ls \"e\""]
        taken "ls \"e\769te" `shouldReturn` []
        -- without quotes a path can't have the accent on its own
        taken "ls e\769" `shouldReturn` []
  it "offers the other labels at a node with one whose text can't be read" do
    let long = replicate 1100 120 :: ByteString
        label = smallNID 60
    withSQLiteGraph
      ( \tx -> do
          Store.insertEdge tx (Edge plainLabelsNID label label)
          Store.setData tx label (Content (contentHash long) 1100 Nothing)
          Store.insertEdge tx (Edge nilNID label (smallNID 1))
          addEdge tx nilNID "xy" (smallNID 2)
      )
      \env -> do
        dir <- readIORef $ env ^. #filePath
        _ <- storeBlob dir (fromStrict long)
        length <$> offeredBy env "ls " `shouldReturn` 2
        setFileMode (blobPath dir (contentHash long)) 0
        offeredBy env "ls " `shouldReturn` ["xy", "*" <> show label]
  it "compares the labels of node files as they are typed" $
    withEmptyTempGraph \dir -> do
      let n1 = smallNID 1
          write :: Node Text () -> IO ()
          write n = serializeNodeEx (n $> Nothing) dir
      write $ emptyNode nilNID & #outgoing .~ singletonSet (Connect "e\769" n1)
      write $ emptyNode n1 & #incoming .~ singletonSet (Connect "e\769" nilNID)
      env <- initEnv dir NodeFiles (mkStdGen 0) defaultSettings
      length <$> offeredBy env "ls \"e\769" `shouldReturn` 1
      offeredBy env "ls \"\233" `shouldReturn` []
  it "completes after the id of a merged node as after its survivor" $
    withSQLiteGraph
      ( \tx -> do
          addEdge tx (smallNID 1) "new" (smallNID 5)
          addEdge tx (smallNID 2) "old" (smallNID 5)
          addEdge tx (smallNID 5) "next" (smallNID 6)
          Store.insertEdge tx (Edge (smallNID 2) mergedIntoNID (smallNID 1))
          Store.insertEdge tx (Edge (smallNID 3) mergedIntoNID (smallNID 2))
          -- merged into two nodes: a command asks for one of them
          Store.insertEdge tx (Edge (smallNID 4) mergedIntoNID (smallNID 1))
          Store.insertEdge tx (Edge (smallNID 4) mergedIntoNID (smallNID 5))
      )
      \env -> do
        said <- newIORef []
        let note :: (IOE :> r) => UserError -> Eff r ()
            note e = liftIO (modifyIORef said (show e :))
            noting :: ErrorHandlingBehavior [TypedLabel]
            noting =
              interpret (\_ (Warn e) -> note e)
                >>> (`handleError` const (pure []))
            offered i rest =
              map replacement . snd
                <$> completeWith
                  (graphLookups noting env)
                  (reverse ("ls " <> show (smallNID i) <> rest), "")
        offered 1 "/" `shouldReturn` ["new"]
        offered 2 "/" `shouldReturn` ["new"]
        offered 3 "/" `shouldReturn` ["new"]
        offered 2 "/new/" `shouldReturn` ["next"]
        offered 4 "/" `shouldReturn` []
        -- which a command says, but not the line being edited
        readIORef said `shouldReturn` []
  where
    offeredBy env line =
      map replacement . snd
        <$> completeWith (graphLookups noCandidatesOnError env) (reverse line, "")

-- | A SQLite graph with what the action writes, open as the REPL has it
withSQLiteGraph :: (Transaction -> IO ()) -> (Env -> IO a) -> IO a
withSQLiteGraph fill test =
  withSystemTempDirectory "completion" \scratch -> do
    let dir = scratch </> "g"
    createLogGraph dir
    withLogGraph "ge test" (pure ()) dir \g -> do
      withTransaction g Writing id \tx -> ensureSystemNodes tx *> fill tx
      test =<< initEnv dir (SQLiteStore g) (mkStdGen 0) defaultSettings

-- | Add an edge with the plain label for the text
addEdge :: Transaction -> NID -> Text -> NID -> IO ()
addEdge tx source text sink = do
  (label, _) <- plainLabelFor tx (getStdRandom uniform) text
  Store.insertEdge tx (Edge source label sink)

-- | How long TAB may hold the prompt, in microseconds: about half a second.
completionAllowance :: Int
completionAllowance = 500000

-- | A completion function that offers nothing when its candidates are not
-- ready within the given time (in microseconds), instead of holding the
-- prompt until they are.
--
-- Nothing limits what a path compiles to (docs/path-cost-limits.md), so
-- compiling the prefix that is completed can take hours or never end. And
-- reading a node file waits for as long as the system keeps it from being
-- read: while another program writes it, while it is downloaded. While a
-- completion function runs the prompt reads nothing. Completion is advice,
-- so it is given up instead; this bounds no command.
--
-- The work is done in a thread of its own, and the caller only waits: for
-- the result, for the end of the time or for an interrupt (Ctrl-C while
-- completing), whichever is first. Waiting can always be ended. The work
-- can't: no exception reaches a thread that is in a call to the system,
-- as a coordinated read is, until the call returns. So when the caller
-- stops waiting the work is told to stop and is not waited for
-- ('abandoning'). Work that computes stops at once, as a command does at
-- Ctrl-C. Work that is in such a call stops when the call returns, which
-- is also when the call gives up what it held, and does nothing more. What
-- it would have answered is dropped, and so is what it throws. It cannot
-- change what the next command or the next completion finds either:
-- completion reads the graph and writes nothing.
--
-- The candidates are evaluated in full by the work, so that none of it is
-- left to whoever looks at them.
--
-- The thread of the haskeline session, which calls this, has asynchronous
-- exceptions masked (the REPL starts the session while it acquires it, and
-- a thread starts as masked as the one that forks it). Waiting is ended by
-- an exception even so; the work is unmasked explicitly, or it could not
-- be stopped while it computes.
completingWithin ::
  Int ->
  ((String, String) -> IO (String, [Completion])) ->
  (String, String) ->
  IO (String, [Completion])
completingWithin microseconds complete input@(i, _) = E.mask \restore -> do
  done <- newEmptyMVar
  work <- forkIOWithUnmask \unmask ->
    E.try @SomeException
      (unmask (complete input >>= evaluate . evaluatedCompletions))
      >>= putMVar done
  -- 'readMVar': a wait that takes nothing loses nothing when its time ends
  -- as the result arrives
  outcome <-
    restore (timeout microseconds (readMVar done))
      `E.onException` abandoning work
  case outcome of
    Just (Right result) -> pure result
    -- what the work itself threw, as when it was the caller's own
    Just (Left e) -> throwIO e
    Nothing -> abandoning work $> (i, [])
  where
    -- 'killThread' returns when the thread has got the exception, which a
    -- thread that is in a call to the system only does when the call
    -- returns: so that is waited for by a thread made for it
    abandoning work = void (forkIO (killThread work))

-- | What a completion function returned, with nothing left to evaluate.
evaluatedCompletions :: (String, [Completion]) -> (String, [Completion])
evaluatedCompletions result@(rest, completions) =
  rnf rest `seq` rnf (map fields completions) `seq` result
  where
    fields c = (replacement c, display c, isFinished c)

completionFunction :: Env -> (String, String) -> IO (String, [Completion])
completionFunction env =
  completingWithin completionAllowance $
    completeWith (graphLookups noCandidatesOnError env)

spec_completionFunction :: Spec
spec_completionFunction = do
  -- the origin -b-> 1 -d-> 2; the input is given reversed, as haskeline
  -- gives it
  let withGraph test = withEmptyTempGraph \dir -> do
        let n1 = smallNID 1
            n2 = smallNID 2
            write :: Node Text () -> IO ()
            write n = serializeNodeEx (n $> Nothing) dir
            reached :: Node Text ()
            reached = emptyNode n1 & #incoming .~ singletonSet (Connect "b" nilNID)
        write $ emptyNode nilNID & #outgoing .~ singletonSet (Connect "b" n1)
        write $ reached & #outgoing .~ singletonSet (Connect "d" n2)
        write $ emptyNode n2 & #incoming .~ singletonSet (Connect "d" n1)
        test =<< initEnv dir NodeFiles (mkStdGen 0) defaultSettings
      -- one union that 3 ^ 7 routes go through: 2 ^ 2187 ways to choose
      -- its sides, which no machine lists
      endless =
        "(x | y)" <> concat (replicate 7 "/(a & b & c)" :: [String])
      replacements = fmap \(rest, completions) ->
        (rest, map replacement completions)
      -- A candidate that is returned at once and takes far longer to
      -- evaluate than a completion is given, in constant space, and that
      -- is done at some point. What a failing test abandons must not fill
      -- the memory (a list without end that is held did) or run for good.
      slowCandidate :: (String, String) -> IO (String, [Completion])
      slowCandidate _ =
        pure ("", [simpleCompletion (show (foldl' (+) 0 [1 .. 20000000000 :: Int]))])
      -- The haskeline session calls the completion function in a thread
      -- that has asynchronous exceptions masked (the REPL starts the
      -- session while it acquires it), so that is how it is called here.
      -- The allowance is for a busy machine, where half a second can come
      -- to several; it measures nothing.
      asTheSessionCalls :: IO a -> IO (Maybe a)
      asTheSessionCalls call = do
        calling <- async (mask_ call)
        timeout 60000000 (wait calling)
  it "completes a prefix that compiles at once" $ withGraph \env -> do
    result <- asTheSessionCalls (completionFunction env (reverse "ls b/", ""))
    replacements result `shouldBe` Just (reverse "ls b/", ["d"])
  it "offers nothing after a prefix that does not finish compiling" $
    withGraph \env -> do
      let input = (reverse ("ls " <> endless <> "/"), "")
          -- The compiling ends by itself here after ten seconds, and the
          -- completion is not called masked: if a mistake left the work
          -- running or unstoppable, it would fill the memory for as long as
          -- the tests run (23 GB in a minute, once). That the work is
          -- stopped when it is called masked is for the cases below, whose
          -- work is harmless.
          stopping i =
            timeout
              10000000
              ( completeWith (graphLookups noCandidatesOnError env) i
                  >>= evaluate . evaluatedCompletions
              )
              >>= maybe (throwIO (userError "the work was not stopped")) pure
          complete = completingWithin completionAllowance stopping
      -- without the bound it is still at it after a second
      unbounded <- timeout 1000000 (stopping input)
      replacements unbounded `shouldBe` Nothing
      result <- timeout 60000000 (complete input)
      replacements result `shouldBe` Just (fst input, [])
      -- and the next completion is as it would have been
      next <- asTheSessionCalls (completionFunction env (reverse "ls b/", ""))
      replacements next `shouldBe` Just (reverse "ls b/", ["d"])
  it "gives up on candidates that are not evaluated in time" do
    result <-
      asTheSessionCalls $
        completingWithin 100000 slowCandidate ("sl", "")
    replacements result `shouldBe` Just ("sl", [])
  it "runs the work unmasked, so that it can be stopped" do
    let masking _ = do
          state <- E.getMaskingState
          pure (show state, [])
    result <-
      asTheSessionCalls (completingWithin 60000000 masking ("sl", ""))
    fmap fst result `shouldBe` Just (show E.Unmasked)
  -- Work that no exception reaches where it is, as a read that waits in a
  -- call to the system for another writer or for a download: it is there
  -- until the gate opens, would then go on for good, and says when it has
  -- ended.
  let withBlockedWork ::
        (((String, String) -> IO (String, [Completion])) -> MVar () -> IO ()) ->
        IO ()
      withBlockedWork test = do
        gate <- newEmptyMVar
        reached <- newEmptyMVar
        ended <- newEmptyMVar
        let blocked _ =
              ( do
                  putMVar reached ()
                  uninterruptibleMask_ (readMVar gate)
                  forever (threadDelay 1000)
              )
                `finally` putMVar ended ()
        -- while the gate is closed
        test blocked reached `finally` putMVar gate ()
        -- once the work is let go, it ends instead of going on
        timeout 60000000 (readMVar ended) `shouldReturn` Just ()
      -- thrown by a thread of its own: the throw only returns once the
      -- exception has arrived
      interrupting calling = void (forkIO (E.throwTo (asyncThreadId calling) Interrupt))
      interrupted = either (isJust . E.fromException @Interrupt) (const False)
  it "does not wait for work that cannot be stopped where it is" $
    withBlockedWork \blocked _ -> do
      result <-
        asTheSessionCalls (completingWithin 100000 blocked ("sl", ""))
      replacements result `shouldBe` Just ("sl", [])
  it "passes an interrupt on without waiting for such work" $
    withBlockedWork \blocked reached -> do
      -- with an hour to complete in: only the interrupt ends the wait
      calling <-
        async (mask_ (completingWithin 3600000000 blocked ("sl", "")))
      timeout 60000000 (readMVar reached) `shouldReturn` Just ()
      interrupting calling
      outcome <- timeout 60000000 (waitCatch calling)
      fmap interrupted outcome `shouldBe` Just True

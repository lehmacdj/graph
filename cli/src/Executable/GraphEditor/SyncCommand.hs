{-# LANGUAGE MultiWayIf #-}

-- | @ge sync <command> [arguments]@: setting up syncing on a Mac
-- (docs/storage-sync.md, "Sync configuration"). @ge@ replaces itself with
-- the sync service's executable, @graph-syncd@, whose parser defines the
-- commands; it runs with @ge sync@ as its name (@argv[0]@), so that its
-- usage and errors name @ge sync@, and with @ge@'s working directory,
-- environment, standard streams and exit status.
module Executable.GraphEditor.SyncCommand
  ( runSyncCommand,
    findSyncService,
    programLink,
    spec_syncCommand,
  )
where

import Foreign (Ptr, nullPtr, withArray0)
import Foreign.C.Error (errnoToIOError, getErrno)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..))
import GHC.IO.Exception (IOException (..))
import MyPrelude
import System.Directory
  ( canonicalizePath,
    createDirectoryIfMissing,
    createDirectoryLink,
    createFileLink,
    doesFileExist,
    findExecutable,
    getHomeDirectory,
    pathIsSymbolicLink,
  )
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (takeDirectory)
import System.Posix.Files (ownerModes, setFileMode)
import System.Posix.Internals (withFilePath)
import System.Process.Typed
  ( byteStringInput,
    proc,
    readProcess,
    setEnv,
    setStdin,
    setWorkingDir,
  )
import Utils.Testing

-- | Run @graph-syncd@ with these arguments in place of @ge@, or say why it
-- can't be run and exit with status 1.
runSyncCommand :: [String] -> IO a
runSyncCommand arguments =
  findSyncService >>= \case
    Left problem -> failWith problem
    Right program -> do
      errno <-
        withFilePath program \path ->
          withMany withFilePath ("ge sync" : arguments) \argv ->
            withArray0 nullPtr argv \argvPtr ->
              c_execv path argvPtr >> getErrno
      let IOError {ioe_description} =
            errnoToIOError "execv" errno Nothing (Just program)
      failWith $
        "can't run the sync service at "
          <> program
          <> ": "
          <> ioe_description
          <> " (sync-service-not-runnable)"
  where
    failWith problem = do
      eputStr ("ge sync: " <> problem)
      exitWith (ExitFailure 1)

-- | The executable of the sync service: the one that @GRAPH_SYNCD@ names,
-- if it is set (tests, and a build run directly); otherwise the one that
-- 'programLink' leads to, which the Nodal app points at its own copy when
-- it turns the sync service on. The link is resolved, so that the program
-- runs from inside its bundle. 'Left' says readably why there is none.
findSyncService :: IO (Either String FilePath)
findSyncService =
  lookupEnv "GRAPH_SYNCD" >>= \case
    Just program
      | not (null program) ->
          doesFileExist program <&> \case
            True -> Right program
            False ->
              Left $
                "there is no graph-syncd at "
                  <> program
                  <> ", which GRAPH_SYNCD names (sync-service-not-found)"
    _ -> do
      linkPath <- programLink
      linked <- doesFileExist linkPath
      isLink <- pathIsSymbolicLink linkPath `catch` \(_ :: IOException) -> pure False
      if
        | linked -> Right <$> canonicalizePath linkPath
        | isLink -> do
            target <- canonicalizePath linkPath
            pure . Left $
              "the sync service, graph-syncd, isn't at "
                <> target
                <> ", where "
                <> linkPath
                <> " leads (sync-service-not-found): "
                <> turnItOn
        | otherwise ->
            pure . Left $
              "the sync service, graph-syncd, isn't installed on this Mac"
                <> " (sync-service-not-found): "
                <> turnItOn
  where
    turnItOn =
      "open the Nodal app and turn the sync service on in a graph's sync"
        <> " settings"

-- | The symbolic link to the executable that the sync service runs, next
-- to its configuration: @~/Library/Application Support/graph-syncd/program@
programLink :: IO FilePath
programLink =
  getHomeDirectory <&> \home ->
    home </> "Library" </> "Application Support" </> "graph-syncd" </> "program"

withMany :: (a -> (b -> IO c) -> IO c) -> [a] -> ([b] -> IO c) -> IO c
withMany _ [] f = f []
withMany with (x : xs) f = with x \y -> withMany with xs (f . (y :))

foreign import ccall unsafe "execv"
  c_execv :: CString -> Ptr CString -> IO CInt

spec_syncCommand :: Spec
spec_syncCommand = do
  let inScratch = withSystemTempDirectory "ge-sync"
      -- ge run in the directory, with a home of its own and these
      -- variables of the environment (GRAPH_SYNCD only if they set it):
      -- its exit status, output and error
      geIn scratch directory variables arguments input = do
        let home = scratch </> "home"
        createDirectoryIfMissing True home
        environment <-
          filter ((`notElem` ["GRAPH_SYNCD", "HOME", "XDG_DATA_HOME"]) . fst)
            <$> getEnvironment
        (code, out, err) <-
          readProcess $
            proc "ge" arguments
              & setWorkingDir directory
              & setStdin (byteStringInput input)
              & setEnv
                ( variables
                    <> [("HOME", home), ("XDG_DATA_HOME", scratch </> "xdg")]
                    <> environment
                )
        pure
          ( case code of
              ExitSuccess -> 0
              ExitFailure n -> n,
            decodeUtf8 (toStrict out) :: Text,
            decodeUtf8 (toStrict err) :: Text
          )
      ge scratch = geIn scratch scratch
      -- a stand-in for graph-syncd: prints its arguments, its working
      -- directory, its input and the name that it was run by, and exits
      -- with status 3
      writeStub path = do
        writeFileUtf8 path . unlines $
          [ "#!/bin/sh",
            "printf '%s\\n' \"$0\" \"$@\"",
            "pwd -P",
            "cat",
            "echo said >&2",
            "exit 3"
          ]
        setFileMode path ownerModes
      linkIn scratch =
        scratch
          </> "home"
          </> "Library"
          </> "Application Support"
          </> "graph-syncd"
          </> "program"
      notFound :: Text
      notFound =
        "ge sync: the sync service, graph-syncd, isn't installed on this Mac"
          <> " (sync-service-not-found): open the Nodal app and turn the sync"
          <> " service on in a graph's sync settings\n"
  it "runs GRAPH_SYNCD in its place, with its arguments, directory, input and status" $
    inScratch \scratch -> do
      let stub = scratch </> "graph-syncd"
          directory = scratch </> "elsewhere"
      writeStub stub
      createDirectoryIfMissing True directory
      directory' <- canonicalizePath directory
      geIn scratch directory [("GRAPH_SYNCD", stub)] ["sync", "status", "--x", "a b"] "input\n"
        `shouldReturn` ( 3,
                         unlines [pack stub, "status", "--x", "a b", pack directory', "input"],
                         "said\n"
                       )
  it "runs graph-syncd under the name ge sync" $ inScratch \scratch -> do
    -- ge itself as graph-syncd: its usage names it as it was run
    Just itself <- findExecutable "ge"
    (code, out, _) <- ge scratch [("GRAPH_SYNCD", itself)] ["sync", "--help"] ""
    (code, any ("Usage: ge sync " `isPrefixOf`) (lines out))
      `shouldBe` (0, True)
  it "runs what the program link leads to, from where it is" $
    inScratch \scratch -> do
      let bundle = scratch </> "graph-syncd.app" </> "Contents" </> "MacOS"
      createDirectoryIfMissing True bundle
      writeStub (bundle </> "graph-syncd")
      createDirectoryLink (scratch </> "graph-syncd.app") (scratch </> "current.app")
      createDirectoryIfMissing True (takeDirectory (linkIn scratch))
      createFileLink
        (scratch </> "current.app" </> "Contents" </> "MacOS" </> "graph-syncd")
        (linkIn scratch)
      program <- canonicalizePath (bundle </> "graph-syncd")
      (code, out, _) <- ge scratch [] ["sync", "help"] ""
      (code, take 2 (lines out)) `shouldBe` (3, [pack program, "help"])
  it "says readably that there is no graph-syncd" $ inScratch \scratch -> do
    ge scratch [] ["sync", "status"] "" `shouldReturn` (1, "", notFound)
    ge scratch [("GRAPH_SYNCD", "")] ["sync", "status"] ""
      `shouldReturn` (1, "", notFound)
    let missing = scratch </> "missing"
    ge scratch [("GRAPH_SYNCD", missing)] ["sync", "status"] ""
      `shouldReturn` ( 1,
                       "",
                       "ge sync: there is no graph-syncd at "
                         <> pack missing
                         <> ", which GRAPH_SYNCD names (sync-service-not-found)\n"
                     )
  it "names where a program link that leads nowhere leads" $
    inScratch \scratch -> do
      createDirectoryIfMissing True (takeDirectory (linkIn scratch))
      createFileLink (scratch </> "gone" </> "graph-syncd") (linkIn scratch)
      target <- canonicalizePath (scratch </> "gone" </> "graph-syncd")
      ge scratch [] ["sync", "status"] ""
        `shouldReturn` ( 1,
                         "",
                         "ge sync: the sync service, graph-syncd, isn't at "
                           <> pack target
                           <> ", where "
                           <> pack (linkIn scratch)
                           <> " leads (sync-service-not-found): open the Nodal"
                           <> " app and turn the sync service on in a graph's"
                           <> " sync settings\n"
                       )
  it "opens a graph called sync written ./sync, and only so" $
    inScratch \scratch -> do
      (code, _, _) <- ge scratch [] ["--new", "--sqlite", "./sync", "-e", "mk a"] ""
      code `shouldBe` 0
      (code', out, _) <- ge scratch [] ["./sync", "-e", "ls"] ""
      (code', out) `shouldSatisfy` \(c, o) -> c == 0 && "a" `isInfixOf` o
      ge scratch [] ["-e", "ls", "sync"] ""
        `shouldReturn` ( 1,
                         "",
                         "a graph directory called sync is written ./sync, since"
                           <> " ge sync <command> sets up syncing"
                           <> " (graph-named-sync)\n"
                       )
  it "says in its help how to set up syncing" $ inScratch \scratch -> do
    (code, out, _) <- ge scratch [] ["--help"] ""
    (code, out)
      `shouldSatisfy` \(c, o) ->
        c == 0
          && ( "ge sync <command> sets up syncing on this Mac; ge sync help"
                 <> " lists the commands."
             )
            `isInfixOf` unwords (words o)

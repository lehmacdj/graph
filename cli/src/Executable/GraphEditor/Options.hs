module Executable.GraphEditor.Options
  ( Options (..),
    withOptions,
    backupArguments,
  )
where

import Models.Command
import Models.Command.Parse
import MyPrelude
import Options.Applicative
import System.Environment (withArgs, withProgName)

data Options = Options
  { graphLocation :: FilePath,
    executeExpression :: Maybe Command,
    createNew :: Bool,
    -- | with 'createNew', create a SQLite graph (docs/sqlite-graphs.md)
    sqlite :: Bool,
    -- | the graph of node files to make this SQLite graph from
    importNodeFiles :: Maybe FilePath,
    -- | with 'importNodeFiles', import also times later than now
    cutFutureTimes :: Bool,
    testOnlyNidGenerationSeed :: Maybe Int,
    testOnlyMonotonicIncreasingDeterministicTime :: Bool,
    -- | for how long each part of the end at SIGTERM or SIGHUP may take, in
    -- microseconds, instead of 'endingAllowance'
    testOnlyEndingAllowance :: Maybe Int,
    -- | for how long a write to a SQLite graph that waits for another program
    -- waits between two tries to begin, in microseconds, instead of 10 ms. It
    -- tries as often.
    testOnlyWaitBetweenTries :: Maybe Int,
    -- | whether SIGCHLD is ignored, so that the system reaps the processes
    -- that ge starts: the stop of one ('stopProcess') then fails, and a wait
    -- for the exit status of one that ends by itself never returns (only for
    -- a test whose editor is stopped at an interrupt)
    testOnlyChildrenReapedBySystem :: Bool,
    -- | whether a thread collects garbage all the time
    testOnlyCollectingGarbage :: Bool,
    dryRun :: Bool
  }
  deriving (Show, Generic)

optionsP :: Parser Options
optionsP =
  Options
    <$> strArgument
      ( metavar "<graph directory>"
          <> help "a .g directory with the graph to act on"
      )
    <*> optional
      ( option
          (eitherReader (parseCommand . pack))
          ( long "expression"
              <> short 'e'
              <> help "execute a single command"
              <> metavar "<command>"
          )
      )
    <*> switch (long "new" <> help "create a new graph if one isn't found")
    <*> switch
      ( long "sqlite"
          <> help "with --new, create a SQLite graph instead of one of node files"
      )
    <*> optional
      ( strOption
          ( long "import-node-files"
              <> help "create this graph as a SQLite graph with what the graph of node files at <source> holds, which stays as it is; nothing may be at <graph directory>"
              <> metavar "<source>"
          )
      )
    <*> switch
      ( long "cut-future-times"
          <> help "with --import-node-files, import also nodes with times later than now, which then show the moment of the import"
      )
    <*> optional
      ( option
          auto
          ( long "test-only-nid-generation-seed"
              <> help "fixed seed for random number generator; not for use outside of testing because it breaks uniqueness of generated node ids"
              <> metavar "<test-only-nid-generation-seed>"
              <> internal
          )
      )
    <*> switch
      ( long "test-only-monotonic-increasing-deterministic-time"
          <> help "use a deterministic time that increases monotonically"
          <> internal
      )
    <*> optional
      ( option
          auto
          ( long "test-only-ending-allowance"
              <> help "for how long each part of the end at SIGTERM or SIGHUP may take, in microseconds"
              <> metavar "<microseconds>"
              <> internal
          )
      )
    <*> optional
      ( option
          auto
          ( long "test-only-wait-between-tries"
              <> help "for how long a write to a SQLite graph that waits for another program waits between two tries to begin, in microseconds"
              <> metavar "<microseconds>"
              <> internal
          )
      )
    <*> switch
      ( long "test-only-children-reaped-by-the-system"
          <> help "ignore SIGCHLD, so that the system reaps the processes that ge starts: stopping one fails, and waiting for one that ends by itself never returns"
          <> internal
      )
    <*> switch
      ( long "test-only-collecting-garbage"
          <> help "collect garbage all the time"
          <> internal
      )
    <*> switch
      ( long "dry-run"
          <> help "print the changes to the graph instead of writing them"
      )

optionsPI :: ParserInfo Options
optionsPI =
  info
    (optionsP <**> helper)
    ( fullDesc
        <> progDesc "Manipulate information graphs."
        <> header "ge - graph editor"
        <> footer "ge sync <command> sets up syncing on this Mac; ge sync help lists the commands. ge backup <graph> <new directory> copies a SQLite graph that may be in use."
    )

withOptions :: (Options -> IO a) -> IO a
withOptions ge = execParser optionsPI >>= ge

-- | The graph and the new directory that @ge backup@ is given
backupArguments :: [String] -> IO (FilePath, FilePath)
backupArguments arguments =
  withProgName "ge backup" . withArgs arguments . execParser $
    info
      (((,) <$> graph <*> target) <**> helper)
      (fullDesc <> progDesc "Copy a SQLite graph, also while other programs use it.")
  where
    graph = strArgument (metavar "<graph>" <> help "the directory of a SQLite graph")
    target =
      strArgument
        ( metavar "<new directory>"
            <> help "where to copy it, with all its files; nothing may be there yet"
        )

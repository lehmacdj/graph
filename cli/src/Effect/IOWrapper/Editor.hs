{-# LANGUAGE TemplateHaskell #-}

module Effect.IOWrapper.Editor where

import Control.Exception qualified as E
import Control.Monad (mfilter)
import Data.Char (isSpace)
import Error.UserError
import MyPrelude hiding (set)
import System.Environment (lookupEnv)
import System.IO (hGetLine)
import System.Posix.IO qualified as Posix
import System.Process (terminateProcess)
import System.Process.Typed
import Utils.Testing.External

data Editor :: Effect where
  -- | Run the editor on the files until it ends; how it failed, if it did
  InvokeEditor :: [FilePath] -> Editor m (Maybe EditorFailure)

-- | An editor that failed
data EditorFailure = EditorFailure
  { message :: Text,
    -- | whether it ran, and so can have saved something before it failed
    hasRun :: Bool
  }

makeEffect ''Editor

-- | What @vi@ says of an editor that failed, when what it had saved is the
-- node's data
failedAfterSaving :: EditorFailure -> UserError
failedAfterSaving failure =
  OtherError $
    failure.message
      <> if failure.hasRun
        then "; what it saved to the node's data before that stays"
        else ""

-- | Makes the assumption that the graph is implemented using the filesystem
-- structure with nid.json/nid.data for each node
--
-- The editor is @VISUAL@, or @EDITOR@ (@vim@ when neither is set, or both
-- are empty), as for the line's Ctrl-G, run as a shell runs it
-- ('editorProcess').
interpretEditorAsIOVim ::
  (IOE :> effs) =>
  -- | interprets effect
  Eff (Editor : effs) ~> Eff effs
interpretEditorAsIOVim = interpret \_ -> \case
  InvokeEditor paths -> do
    visual <- liftIO (lookupEnv "VISUAL")
    editor <- liftIO (lookupEnv "EDITOR")
    let set = mfilter (not . all isSpace)
        (command, source) = case (set visual, set editor) of
          (Just e, _) -> (e, "the variable VISUAL")
          (Nothing, Just e) -> (e, "the variable EDITOR")
          (Nothing, Nothing) -> ("vim", unsetOrEmpty)
        unsetOrEmpty = case (visual, editor) of
          (Nothing, Nothing) -> "neither VISUAL nor EDITOR is set"
          _ -> "VISUAL and EDITOR are unset or empty"
    liftIO (E.try (runToEnd stopProcess (editorProcess command paths)))
      <&> either (Just . editorFailed command source) (const Nothing)

-- | The editor command (a value of @VISUAL@ or @EDITOR@) run on the files
-- the way a shell runs @$EDITOR file…@ in @git@ and others: by @sh@, with
-- the files as its arguments, so that the value can hold arguments, quotes
-- and redirections (@code --wait@, @sh -c 'echo hi > $0'@), and the names
-- of the files are not read by the shell.
--
-- Run as a single program it was looked for by the whole value, which with
-- a space was never found, and then vim ran instead: a @ge -e@ whose input
-- is no terminal then waited forever.
editorProcess :: String -> [FilePath] -> ProcessConfig () () ()
editorProcess command paths =
  proc "/bin/sh" (["-c", command <> " \"$@\"", command] <> paths)

-- | What @vi@ says when the editor fails: the editor command, where it
-- came from, and how it ended, the raw status as well.
editorFailed :: String -> Text -> ExitCodeException -> EditorFailure
editorFailed command source e =
  EditorFailure
    { message =
        "the editor "
          <> tshow command
          <> " ("
          <> source
          <> ") "
          <> what
          <> " (editor-failed: "
          <> tshow (eceExitCode e)
          <> ")",
      hasRun = eceExitCode e /= ExitFailure 127
    }
  where
    -- of the shell, or of what it ran
    signal = case eceExitCode e of
      ExitFailure code
        | code > 128 -> Just (code - 128)
        | code < 0 -> Just (negate code)
      _ -> Nothing
    what = case (eceExitCode e, signal) of
      (ExitFailure 127, _) -> "could not be started: the shell found no such command"
      (_, Just number) -> "was ended by signal " <> tshow number
      _ -> "exited with an error"

-- | Run a process until it ends, like 'runProcess_': an exit status other
-- than success is an 'ExitCodeException'. When whoever runs this is stopped
-- from outside (an interrupt, the end of the program at a signal), the
-- process is stopped with the given action ('stopProcess': it is ended and
-- waited for), and what stopped this comes out of it as itself, also when
-- stopping the process fails.
--
-- With 'runProcess_' a failure of the stop came out instead. And the stop
-- of typed-process fails when the interrupt arrives as the process ends:
-- its own thread that waits for the process has reaped it, but is stopped
-- before it has recorded that, and the stop then waits for the process
-- again, which fails with "waitForProcess: does not exist (No child
-- processes)". An interrupted @vi@ then failed with that message, instead
-- of being interrupted (in a program that threw an exception at a thread in
-- 'runProcess_' of @true@ 0 to 3 ms after it started, 3 and 20 times in
-- 3,000).
--
-- The process is ended before that action, since 'stopProcess' first stops
-- its thread that waits for the process, and this can last until the process
-- ends by itself: an interrupted @vi@ then went on until the user left the
-- editor (8 times in 10,000 at 0 to 6 ms after the start of a process).
runToEnd ::
  (Process stdin stdout stderr -> IO ()) ->
  ProcessConfig stdin stdout stderr ->
  IO ()
runToEnd stop config = E.mask \restore -> do
  running <- startProcess config
  restore (checkExitCode running)
    `E.onException` do
      ignoringFailure (terminateProcess (unsafeProcessHandle running))
      ignoringFailure (stop running)
  stop running
  where
    ignoringFailure action = action `E.catch` \(_ :: IOException) -> pure ()

spec_runToEnd :: Spec
spec_runToEnd = do
  it "succeeds when the process does" $
    runToEnd stopProcess (proc "true" [])
  it "fails when the process does" $
    runToEnd stopProcess (proc "false" [])
      `shouldThrow` \(_ :: ExitCodeException) -> True
  it "is stopped by an interrupt as by itself, also when stopping the process fails" do
    -- The process says that it runs and then waits, for longer than the test.
    -- The stop only waits for its end, as that of typed-process can, and then
    -- fails, as that one does when the interrupt arrives as the process ends.
    (readFd, writeFd) <- Posix.createPipe
    fromProcess <- Posix.fdToHandle readFd
    toThis <- Posix.fdToHandle writeFd
    let stopFailing running = do
          _ <- waitExitCode running
          throwIO (userError "waitForProcess: no child processes")
        config =
          proc "sh" ["-c", "echo running; exec sleep 600"]
            & setStdin nullStream
            & setStdout (useHandleClose toThis)
    runner <- async (runToEnd stopFailing config)
    said <- timeout limit (hGetLine fromProcess) `finally` hClose fromProcess
    said `shouldBe` Just "running"
    E.throwTo (asyncThreadId runner) E.UserInterrupt
    outcome <- timeout limit (waitCatch runner)
    fmap (either (Left . E.fromException @E.AsyncException) Right) outcome
      `shouldBe` Just (Left (Just E.UserInterrupt))
  where
    -- 5 minutes, which only end a test that hangs
    limit = 300000000

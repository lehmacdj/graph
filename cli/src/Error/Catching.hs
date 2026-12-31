-- | Catching the exceptions of IO actions as user errors. This is apart from
-- "Error.UserError" because it knows the exceptions of the native
-- libraries (HTTP, file coordination, SQLite) and leaves alone the interrupts of the
-- REPL ("Error.Interrupt", which imports haskeline): so that the type of user
-- errors, and what is built on it, imports none of them.
module Error.Catching
  ( embedCatchingErrors,
    mapExceptionToUserError,
    exceptionAsUserError,
    spec_embedCatchingErrors,
    spec_exceptionAsUserError,
  )
where

import Control.Concurrent (myThreadId, threadDelay)
import Control.Exception qualified as E
import DAL.SQLite.Database (databaseFailure)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Database.SQLite3 (SQLError (..))
import Database.SQLite3 qualified as Direct
import Error.FileCoordination (NSErrorException (..))
import Error.Interrupt
import Error.UserError
import Foreign.C.Error (eACCES, errnoToIOError)
import MyPrelude
import Network.HTTP.Conduit (HttpException)
import System.Console.Haskeline qualified as Haskeline
import System.Exit (ExitCode (..))
import System.Process.Typed (ExitCodeException (..), proc, readProcess_)
import Utils.Testing.External

-- | capture errors and convert them to an error
--
-- Only what the action itself threw. An interrupt, the end of a 'timeout'
-- or the killing of the thread that arrives while the action runs passes
-- through as it is ('fromExceptionVia'): a command that is stopped while it
-- reads a file is stopped like any other, and is not reported as a command
-- that failed.
embedCatchingErrors ::
  (Members [Error UserError, IOE] r) => IO a -> Eff r a
embedCatchingErrors = fromExceptionVia mapExceptionToUserError

-- | The user error that an exception stands for
mapExceptionToUserError :: SomeException -> UserError
mapExceptionToUserError = \case
  (E.fromException @IOError -> Just e) -> IOFail e
  e@(E.fromException @HttpException -> Just _) -> WebError e
  (E.fromException @NSErrorException -> Just e) -> FileCoordinationError e
  (E.fromException @SQLError -> Just e) -> databaseFailure e
  (E.fromException @ExitCodeException -> Just e) -> processFailure e
  e -> OtherException e

-- | What the failure of a program that was started is to the user: how it
-- ended, and what it said of it
processFailure :: ExitCodeException -> UserError
processFailure e =
  OtherError $
    "a program that ge started failed (program-failed, exit status "
      <> status
      <> ")"
      <> (if null said then "" else ": " <> said)
  where
    status = case eceExitCode e of
      ExitFailure code -> tshow code
      ExitSuccess -> "0"
    said = T.strip (decodeUtf8With lenientDecode (toStrict (eceStderr e)))

-- | Like 'mapExceptionToUserError', for an exception that may be a user
-- error thrown as one (as an unlifted action throws it), which stays as it is
exceptionAsUserError :: SomeException -> UserError
exceptionAsUserError = \case
  (E.fromException @UserError -> Just e) -> e
  e -> mapExceptionToUserError e

spec_exceptionAsUserError :: Spec
spec_exceptionAsUserError = do
  let words' :: (Exception e) => e -> String
      words' = show . exceptionAsUserError . toException
      sqlite code details = SQLError code details "exec \"COMMIT\""
  it "says what the codes of SQLite mean, without the statement" do
    words' (sqlite Direct.ErrorFull "database or disk is full")
      `shouldBe` "the disk with the graph's database is full, so this wasn't saved; free some\
                 \ space and try again (disk-full, sqlite-error 13: database or disk is full)"
    words' (sqlite Direct.ErrorBusy "database is locked")
      `shouldBe` "the graph's database was in use by another program for too long;\
                 \ try again (sqlite-error 5: database is locked)"
    -- (GraphKit says the same)
    for_ [(Direct.ErrorCorrupt, "the graph's database is damaged", "11"), (Direct.ErrorTooBig, "the graph's database is damaged", "18"), (Direct.ErrorNotADatabase, "the graph's graph.sqlite3 is not a database", "26")] \(code, what, number) ->
      words' (sqlite code "x")
        `shouldBe` ( what
                       <> "; keep it. ge <dir> -e fsck says what helps, such as ge sync rebuild <dir>,\
                          \ which keeps what was edited since the last backup (sqlite-error "
                       <> number
                       <> ": x)"
                   )
    -- one without words of its own
    words' (sqlite Direct.ErrorError "no such table: edge")
      `shouldBe` "the graph's database failed (sqlite-error 1: no such table: edge)"
    for_ [Direct.ErrorReadOnly, Direct.ErrorPermission, Direct.ErrorCan'tOpen, Direct.ErrorIO, Direct.ErrorCorrupt, Direct.ErrorNotADatabase] \code ->
      words' (sqlite code "x") `shouldNotContain` "COMMIT"
  it "says what the codes of the system mean" $
    words' (errnoToIOError "openFile" eACCES Nothing (Just "/g/a"))
      `shouldBe` "can't use /g/a: there is no permission for it (errno 13)"
  it "says how a program ended and what it said" do
    Left e <- try (readProcess_ (proc "/bin/sh" ["-c", "echo no such device >&2; exit 3"]))
    words' (e :: ExitCodeException)
      `shouldBe` "a program that ge started failed (program-failed, exit status 3): no such device"

spec_embedCatchingErrors :: Spec
spec_embedCatchingErrors = do
  let embedded :: IO () -> IO (Either UserError ())
      embedded = runEff . runErrorNoCallStack @UserError . embedCatchingErrors
      -- as Ctrl-C, a signal or a time-out arrive: thrown at the thread
      -- while it runs the action
      arriving :: (Exception e) => e -> IO ()
      arriving e = myThreadId >>= (`E.throwTo` e)
  it "makes a user error of an exception of the action" do
    Left (IOFail e) <- embedded (throwIO (userError "disk on fire"))
    e `shouldBe` userError "disk on fire"
  it "makes a user error of an error call" do
    Left (OtherException e) <- embedded (error "broken invariant")
    displayException e `shouldContain` "broken invariant"
  it "passes on the Ctrl-C of the REPL" $
    embedded (arriving Haskeline.Interrupt)
      `shouldThrow` \Haskeline.Interrupt -> True
  it "passes on an interrupt signal" $
    embedded (arriving E.UserInterrupt) `shouldThrow` (== E.UserInterrupt)
  it "passes on the killing of the thread" $
    embedded (arriving E.ThreadKilled) `shouldThrow` (== E.ThreadKilled)
  it "is ended by a time-out" do
    -- the action would take a minute
    result <- timeout 10000 (embedded (threadDelay 60000000))
    isNothing result `shouldBe` True

-- | @ge sync@, which the sync service's program carries out
-- (docs/storage-sync-next/commands-and-configuration.md)
module Executable.GraphEditor.Sync (runSync) where

import DAL.Log.ServiceConfiguration (serviceFile)
import Error.SystemFailure (systemFailure)
import Foreign (Ptr, withArray0, withMany)
import Foreign.C (CInt (..), CString, eNOENT, eNOTDIR, errnoToIOError, getErrno, withCString)
import Foreign.Ptr (nullPtr)
import MyPrelude hiding (link)
import System.Directory
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (takeDirectory)

-- | Replace this process with the program, given these arguments. It calls
-- itself @ge sync@, by its @argv[0]@.
runSync :: [String] -> IO a
runSync arguments = do
  link <- serviceFile "program"
  lookupEnv "GRAPH_SYNCD" >>= \case
    Just path ->
      run path $
        "there is no graph-syncd at "
          <> path
          <> ", which GRAPH_SYNCD names (sync-service-not-found)"
    Nothing -> do
      isLink <- pathIsSymbolicLink link `catch` \(_ :: IOException) -> pure False
      unless isLink $
        failWith
          ( "the sync service, graph-syncd, isn't installed on this Mac"
              <> " (sync-service-not-found): "
              <> turnOn
          )
      target <- (takeDirectory link </>) <$> getSymbolicLinkTarget link
      -- the program finds its bundle by its path
      program <- canonicalizePath target
      run program $
        "the sync service, graph-syncd, isn't at "
          <> target
          <> ", where "
          <> link
          <> " leads (sync-service-not-found): "
          <> turnOn
  where
    turnOn = "open the Nodal app and turn the sync service on in a graph's sync settings"
    run path notFound = do
      -- as 'executeFile' does, which gives the path as argv[0]
      stopTimer
      errno <-
        withCString path \file ->
          withMany withCString ("ge sync" : arguments) \strings ->
            withArray0 nullPtr strings \argv -> c_execv file argv *> getErrno
      failWith
        if errno `elem` [eNOENT, eNOTDIR]
          then notFound
          else
            "can't run graph-syncd (sync-service-not-started): "
              <> unpack (systemFailure (errnoToIOError "execv" errno Nothing (Just path)))
    failWith why = do
      eputStr ("ge sync: " <> why)
      exitWith (ExitFailure 1)

foreign import ccall unsafe "execv" c_execv :: CString -> Ptr CString -> IO CInt

-- | A timer that the runtime started could end the new program
foreign import ccall unsafe "stopTimer" stopTimer :: IO ()

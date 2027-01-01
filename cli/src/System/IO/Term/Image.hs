-- | Display images in the terminal, with support for multiple
--   protocols. Uses kitty's kitten icat when available, falling
--   back to the iTerm2 inline image protocol.
module System.IO.Term.Image (printImage) where

import Control.Concurrent (threadDelay)
import Effect.IOWrapper.Editor (runToEnd)
import MyPrelude hiding (putStrLn)
import System.Directory (findExecutable)
import System.IO.Term.Image.ITerm qualified as ITerm
import System.Posix.Process (getProcessID)
import System.Posix.Signals (sigINT, signalProcess)
import System.Process.Typed

printImage :: LByteString -> IO ()
printImage d = do
  kittenAvailable <- isJust <$> findExecutable "kitten"
  if kittenAvailable
    then printImageKitten d
    else ITerm.printImage d

-- | The image is shrunk to fit the window in both directions: kitty does not
-- move the cursor past an image taller than the window, so what follows it
-- (the next image, the prompt) was drawn over it.
printImageKitten :: LByteString -> IO ()
printImageKitten d =
  -- not 'runProcess_': a Ctrl-C of the terminal ends kitten too, at the moment at
  -- which the stop of that can fail
  try (runToEnd stopProcess kitten) >>= \case
    Left e -> do
      when (eceExitCode e `elem` [ExitFailure (-2), ExitFailure 130]) interrupted
      throwIO e
    Right () -> pure ()
  where
    kitten =
      proc "kitten" ["icat", "--stdin=yes", "--fit=both"]
        & setStdin (byteStringInput d)
    -- A SIGINT that ended kitten is the user's Ctrl-C, and so stops this too. From
    -- the terminal it comes here as well, but maybe only now; if kitten read the key
    -- itself, it doesn't. Then it is sent here, but not a second time without need:
    -- that would end the program without what an interrupted line has to say.
    interrupted = do
      threadDelay 200000
      signalProcess sigINT =<< getProcessID
      threadDelay 10000000

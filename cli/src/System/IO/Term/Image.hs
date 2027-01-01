-- | Display images in the terminal, with support for multiple
--   protocols. Uses kitty's kitten icat when available, falling
--   back to the iTerm2 inline image protocol.
module System.IO.Term.Image (printImage) where

import Effect.IOWrapper.Editor (runToEnd)
import MyPrelude hiding (putStrLn)
import System.Directory (findExecutable)
import System.IO.Term.Image.ITerm qualified as ITerm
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
  runToEnd stopProcess
    $ setStdin (byteStringInput d)
    $ proc "kitten" ["icat", "--stdin=yes", "--fit=both"]

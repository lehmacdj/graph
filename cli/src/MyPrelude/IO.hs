module MyPrelude.IO where

import ClassyPrelude
import Data.Char (isPrint)
import System.IO

eputStr :: String -> IO ()
eputStr = hPutStrLn stderr

-- | The character, or a substitute for one that would change more on a terminal
-- than its own place: for text that isn't the program's, as names of files
printableChar :: Char -> Char
printableChar = \case
  '\t' -> ' '
  c | isPrint c -> c
  _ -> '\65533'

eprint :: (Show a) => a -> IO ()
eprint = eputStr . show

ioErrorToMaybe :: IO a -> IO (Maybe a)
ioErrorToMaybe = (`ClassyPrelude.catch` ioHandler) . (Just <$>)
  where
    ioHandler :: IOError -> IO (Maybe a)
    ioHandler = pure . const Nothing

ignoreIOError :: IO a -> IO ()
ignoreIOError a = ioErrorToMaybe a $> ()

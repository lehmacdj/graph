-- | Reading a file that another program may still be saving
module Utils.SettledFile (Settling (..), readingSettled, spec_readingSettled) where

import Control.Concurrent (threadDelay)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import GHC.Clock (getMonotonicTime)
import MyPrelude hiding (getMonotonicTime)
import System.Directory (renameFile)
import System.Posix.Files (deviceID, fileID, fileSize, getFileStatus, modificationTimeHiRes)
import Utils.Testing

-- | What was read of a file that another program may still be writing
data Settling a
  = Settled a
  | -- | the file isn't there
    Absent
  | -- | it went on changing
    Unsettled
  deriving stock (Eq, Show)

-- | Give the action the time of a file's last change, and take what it reads of the
-- file only if nobody seems to be writing it: two looks with a pause between them,
-- and one after the reading, find the same file, of the same size and time. An editor
-- can save after the command that ge waited for has ended, and it can do that by
-- moving the old file away and writing a new one, so a file can also be missing for a
-- moment. This gives up after 3 seconds. A writer that rests for longer than the pause
-- isn't noticed.
readingSettled :: IO () -> FilePath -> (UTCTime -> IO a) -> IO (Settling a)
readingSettled pause file reading = do
  start <- getMonotonicTime
  let settling before = do
        pause
        now <- look
        found <- if now == before then readingIf now else pure Unsettled
        elapsed <- subtract start <$> getMonotonicTime
        case found of
          Unsettled | elapsed < 3 -> settling now
          _ -> pure found
  look >>= settling
  where
    look = ifThere $ do
      status <- getFileStatus file
      pure (deviceID status, fileID status, fileSize status, modificationTimeHiRes status)
    readingIf = \case
      Nothing -> pure Absent
      state@(Just (_, _, _, modified)) -> do
        found <- ifThere (reading (posixSecondsToUTCTime modified))
        after <- look
        pure $ if after == state then maybe Unsettled Settled found else Unsettled
    ifThere action = either (const Nothing) Just <$> tryJust (guard . isDoesNotExistError) action

spec_readingSettled :: Spec
spec_readingSettled = do
  it "waits until a save by renaming is complete" $ withFile' \file -> do
    writeFile file ("old" :: ByteString)
    -- what the editor does in each pause
    settled file [renameFile file (file <> "~"), pure ()] `shouldReturn` Absent
    writeFile file ("old" :: ByteString)
    settled file [renameFile file (file <> "~"), writeFile file "ne", appendTo file "w"]
      `shouldReturn` Settled "new"
  it "waits for a file that is missing at first" $ withFile' \file ->
    settled file [writeFile file "new"] `shouldReturn` Settled "new"
  it "reads again what changes while it is read" $ withFile' \file -> do
    writeFile file "one"
    changes <- newIORef [appendTo file " more"]
    readingSettled (pure ()) file (\_ -> readFile file <* next changes) `shouldReturn` Settled "one more"
  it "gives up on a file that never stops changing" $ withFile' \file -> do
    writeFile file ""
    readingSettled (threadDelay 10000 >> appendTo file "x") file (\_ -> readFile file) `shouldReturn` Unsettled
  where
    withFile' action = withSystemTempDirectory "settled" \dir -> action (dir </> "file")
    appendTo file bytes = readFile file >>= writeFile file . (<> (bytes :: ByteString))
    -- do the first of the steps that are left
    next steps = join (atomicModifyIORef' steps \s -> (drop 1 s, sequence_ (take 1 s)))
    settled file steps = do
      remaining <- newIORef steps
      readingSettled (next remaining) file (\_ -> readFile file)

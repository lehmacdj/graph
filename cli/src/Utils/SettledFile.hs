-- | Reading a file that another program may still be saving
module Utils.SettledFile
  ( Settling (..),
    FileState (..),
    stateOfFile,
    readingSettled,
    spec_readingSettled,
  )
where

import Control.Concurrent (threadDelay)
import Data.Time.Clock.POSIX (POSIXTime, getPOSIXTime, posixSecondsToUTCTime)
import GHC.Clock (getMonotonicTime)
import MyPrelude hiding (getMonotonicTime)
import System.Directory (renameFile, setModificationTime)
import System.Posix.Files (deviceID, fileID, fileSize, getFileStatus, modificationTimeHiRes, statusChangeTimeHiRes)
import System.Posix.Types (DeviceID, FileID, FileOffset)
import Utils.Testing

-- | What was read of a file that another program may still be writing
data Settling a
  = Settled a
  | -- | the file isn't there
    Absent
  | -- | it went on changing
    Unsettled
  deriving stock (Eq, Show)

-- | What tells whether a program has written to a file, or put another in its place
data FileState = FileState
  { device :: DeviceID,
    inode :: FileID,
    size :: FileOffset,
    modified :: POSIXTime,
    -- | when the system last saw the file change (ctime), which no program can set
    changed :: POSIXTime
  }
  deriving stock (Eq, Show)

-- | The state of the file, if it is there
stateOfFile :: FilePath -> IO (Maybe FileState)
stateOfFile file = ifThere do
  status <- getFileStatus file
  pure
    FileState
      { device = deviceID status,
        inode = fileID status,
        size = fileSize status,
        modified = modificationTimeHiRes status,
        changed = statusChangeTimeHiRes status
      }

ifThere :: IO a -> IO (Maybe a)
ifThere action = either (const Nothing) Just <$> tryJust (guard . isDoesNotExistError) action

-- | Give the action the state of a file, and take what it reads of the file only if
-- nobody seems to be writing it: two looks 100 ms apart, and one after the reading, find
-- the file in the same state. An editor can save after the command that ge waited for
-- has ended, and it can do that by moving the old file away and writing a new one, so a
-- file can also be missing for a moment. This gives up after 3 seconds. A writer that
-- rests for longer than 100 ms isn't noticed.
--
-- The time at which the file last changed stands for the first look if it is that long
-- ago. So an edit that was saved a while before the editor ended isn't held up: what is
-- left to do when a terminal closes has to fit into a quarter of a second.
readingSettled :: FilePath -> (FileState -> IO a) -> IO (Settling a)
readingSettled = readingSettledBy getPOSIXTime (threadDelay 100000)

-- | 'readingSettled', given the clock and the pause
readingSettledBy :: IO POSIXTime -> IO () -> FilePath -> (FileState -> IO a) -> IO (Settling a)
readingSettledBy clock pause file reading = do
  start <- getMonotonicTime
  let settling = do
        before <- look
        now <- clock
        let isQuiet = maybe False (\state -> now - state.changed > 0.1) before
        settled <- if isQuiet then pure before else pause >> look
        found <- if settled == before then readingIf settled else pure Unsettled
        elapsed <- subtract start <$> getMonotonicTime
        case found of
          Unsettled | elapsed < 3 -> settling
          _ -> pure found
  settling
  where
    look = stateOfFile file
    readingIf = \case
      Nothing -> pure Absent
      Just state -> do
        found <- ifThere (reading state)
        after <- look
        pure $ if after == Just state then maybe Unsettled Settled found else Unsettled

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
    readingSettledBy earlier (pure ()) file (\_ -> readFile file <* next changes) `shouldReturn` Settled "one more"
  it "gives up on a file that never stops changing" $ withFile' \file -> do
    writeFile file ""
    readingSettledBy earlier (threadDelay 10000 >> appendTo file "x") file (\_ -> readFile file) `shouldReturn` Unsettled
  it "doesn't pause for a file that hasn't changed for a while, but looks again after reading it" $ withFile' \file -> do
    let later = (+ 1) <$> getPOSIXTime
        pausing = fail "paused"
    -- a program can say that a file is old which was written just now
    now <- getPOSIXTime
    writeFile file "saved"
    setModificationTime file (posixSecondsToUTCTime 0)
    readingSettledBy (pure now) pausing file (\_ -> readFile file) `shouldThrow` anyIOException
    readingSettledBy later pausing file (\_ -> readFile file) `shouldReturn` Settled "saved"
    changes <- newIORef [appendTo file " more"]
    readingSettledBy later pausing file (\_ -> readFile file <* next changes) `shouldReturn` Settled "saved more"
    readingSettledBy later pausing (file <> "~") (\_ -> readFile file) `shouldThrow` anyIOException
  where
    -- all changes are newer than this
    earlier = pure 0
    withFile' action = withSystemTempDirectory "settled" \dir -> action (dir </> "file")
    appendTo file bytes = readFile file >>= writeFile file . (<> (bytes :: ByteString))
    -- do the first of the steps that are left
    next steps = join (atomicModifyIORef' steps \s -> (drop 1 s, sequence_ (take 1 s)))
    settled file steps = do
      remaining <- newIORef steps
      readingSettledBy earlier (next remaining) file (\_ -> readFile file)

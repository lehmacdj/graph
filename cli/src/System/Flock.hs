-- | Advisory locks on whole files (@flock@), which belong to the open file
-- and which the kernel lets go when the last descriptor of it is closed, also
-- when the program crashes.
module System.Flock
  ( Lock (..),
    tryLock,
    waitForLock,
    unlock,
    closeLocked,

    -- * Tests
    spec_waitForLock,
  )
where

import Control.Concurrent (threadDelay)
import Data.Bits ((.|.))
import Foreign.C.Error
  ( Errno (..),
    eWOULDBLOCK,
    errnoToIOError,
    getErrno,
    throwErrno,
    throwErrnoIfNull,
  )
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (Ptr)
import Foreign.StablePtr (StablePtr)
import GHC.Conc (PrimMVar, newStablePtrPrimMVar)
import MyPrelude
import System.Directory (listDirectory)
import System.Posix.IO
  ( OpenFileFlags (..),
    OpenMode (ReadWrite),
    closeFd,
    defaultFileFlags,
    dup,
    openFd,
  )
import System.Posix.Types (Fd (..))
import Utils.Testing.External

data Lock = Shared | Exclusive
  deriving stock (Eq, Show, Generic)

operation :: Lock -> CInt
operation = \case
  Shared -> lockShared
  Exclusive -> lockExclusive

-- | Take the lock unless that would have to wait; whether it was taken
tryLock :: Lock -> Fd -> IO Bool
tryLock lock fd = do
  result <- c_flock fd (operation lock .|. lockNonBlocking)
  if result == 0
    then pure True
    else do
      errno <- getErrno
      if errno == eWOULDBLOCK then pure False else throwErrno "flock"

-- | Take the lock, waiting for it in the kernel. An exception that is thrown
-- to the thread ends the wait at once, and the descriptor then has no lock.
-- (Closing it wouldn't always do that: a process that is just being started
-- has a copy of it for a moment.) As after any other action, an exception can
-- also come just when this has the lock.
--
-- The program must not end while a thread waits here: if the lock became free
-- in that moment, the runtime would be told of it when it is gone.
--
-- The wait is not a foreign call of this thread: GHC ends an @interruptible@
-- one with a single signal, which is lost if it comes just before @flock@ is
-- in the kernel, and the throw then waits until the lock is free. This thread
-- waits for an 'MVar' instead, and @Flock.c@ for the lock. (An 'MVar' can be
-- filled from there only in the threaded runtime.)
waitForLock :: Lock -> Fd -> IO ()
waitForLock lock fd = do
  failure <- mask_ do
    ended <- newEmptyMVar
    waiting <-
      throwErrnoIfNull "flock" $
        c_begin fd (operation lock) =<< newStablePtrPrimMVar ended
    () <- takeMVar ended `onException` (c_stop waiting >> unlock fd)
    c_finish waiting
  unless (failure == 0) . throwIO $
    errnoToIOError "flock" (Errno failure) Nothing Nothing

unlock :: Fd -> IO ()
unlock fd = void (c_flock fd lockUnlock)

-- | Close the file and let go of its lock. Closing alone doesn't always do that:
-- a process that is just being started has a copy of the descriptor for a
-- moment.
closeLocked :: Fd -> IO ()
closeLocked fd = unlock fd `finally` closeFd fd

foreign import capi unsafe "sys/file.h flock" c_flock :: Fd -> CInt -> IO CInt

-- | A wait of @Flock.c@
data Waiting

foreign import ccall unsafe "graph_lock_wait_begin"
  c_begin :: Fd -> CInt -> StablePtr PrimMVar -> IO (Ptr Waiting)

-- (these two wait until the thread of the wait has ended, which it is about to)
foreign import ccall safe "graph_lock_wait_finish"
  c_finish :: Ptr Waiting -> IO CInt

foreign import ccall safe "graph_lock_wait_stop"
  c_stop :: Ptr Waiting -> IO ()

foreign import capi "sys/file.h value LOCK_SH" lockShared :: CInt

foreign import capi "sys/file.h value LOCK_EX" lockExclusive :: CInt

foreign import capi "sys/file.h value LOCK_NB" lockNonBlocking :: CInt

foreign import capi "sys/file.h value LOCK_UN" lockUnlock :: CInt

spec_waitForLock :: Spec
spec_waitForLock = do
  let withFile' test = withSystemTempDirectory "flock" \dir -> test (dir </> "lock")
      open path = openFd path ReadWrite defaultFileFlags {creat = Just 0o600, cloexec = True}
      opened path = bracket (open path) closeFd
      soon :: IO a -> IO (Maybe a)
      soon = timeout 5000000
      -- (a wait that goes on is let go, so that the test ends)
      holder `shouldEnd` waiter = do
        ended <- soon (cancel waiter)
        when (isNothing ended) (unlock holder)
        ended `shouldBe` Just ()
  for_ [(Exclusive, Shared), (Shared, Exclusive), (Exclusive, Exclusive)] \(held, wanted) ->
    it ("waits for a lock until it is free: " <> show wanted <> " while it is held " <> show held) $
      withFile' \path -> opened path \holder -> opened path \fd -> do
        tryLock held holder `shouldReturn` True
        withAsync (waitForLock wanted fd) \waiter -> do
          threadDelay 50000
          poll waiter >>= (`shouldSatisfy` isNothing)
          unlock holder
          soon (wait waiter) `shouldReturn` Just ()
        tryLock Exclusive holder `shouldReturn` False
  it "has no lock once it is closed, though there is a copy of the descriptor" $
    withFile' \path -> opened path \other -> do
      fd <- open path
      tryLock Exclusive fd `shouldReturn` True
      bracket (dup fd) closeFd \_ -> do
        closeLocked fd
        tryLock Exclusive other `shouldReturn` True
  it "says what flock failed with" $
    waitForLock Shared (-1) `shouldThrow` \(e :: IOException) -> "flock" `isInfixOf` show e
  -- An interruptible call of flock never ended here: it was interrupted, and
  -- then begun again.
  it "is ended by an exception while exceptions are masked" $
    withFile' \path -> opened path \holder -> opened path \fd -> do
      tryLock Exclusive holder `shouldReturn` True
      withAsync (mask_ (waitForLock Shared fd)) \waiter -> do
        threadDelay 50000
        holder `shouldEnd` waiter
  -- An interruptible call missed about 1 of 100,000 of these kills, so this
  -- would not have found that. It is for the ways in which the wait and its
  -- end can meet here.
  it "is ended at once by an exception, whenever that comes" $
    withFile' \path -> opened path \holder -> do
      tryLock Exclusive holder `shouldReturn` True
      descriptors <- length <$> listDirectory "/dev/fd"
      for_ [1 .. 5000 :: Int] \i -> do
        started <- newEmptyMVar
        let waiting = opened path \fd -> putMVar started () >> waitForLock Shared fd
        withAsync waiting \waiter -> do
          takeMVar started
          evaluate (rnf [1 .. i `mod` 2000])
          holder `shouldEnd` waiter
      -- (other tests have some open meanwhile)
      now <- length <$> listDirectory "/dev/fd"
      now `shouldSatisfy` (< descriptors + 1000)
  it "has the lock if it returns, and not if it is ended just as it gets it" $
    forConcurrently_ [1 .. 10 :: Int] \_ ->
      withFile' \path -> opened path \holder -> opened path \fd ->
        for_ [1 .. 1000 :: Int] \i -> do
          tryLock Exclusive holder `shouldReturn` True
          started <- newEmptyMVar
          -- (masked, so that no exception comes once it has returned)
          withAsync (mask_ (putMVar started () >> waitForLock Shared fd)) \waiter -> do
            takeMVar started
            threadDelay (i `mod` 50)
            withAsync (unlock holder) \unlocking -> do
              holder `shouldEnd` waiter
              wait unlocking
            hasLock <- isRight <$> waitCatch waiter
            tryLock Exclusive holder `shouldReturn` not hasLock
          unlock fd

{-# LANGUAGE InterruptibleFFI #-}

-- | Advisory locks on whole files (@flock@), which belong to the open file
-- and which the kernel lets go when the last descriptor of it is closed, also
-- when the program crashes.
module System.Flock
  ( Lock (..),
    tryLock,
    waitForLock,
    unlock,
  )
where

import Data.Bits ((.|.))
import Foreign.C.Error (eWOULDBLOCK, getErrno, throwErrno, throwErrnoIfMinus1Retry_)
import Foreign.C.Types (CInt (..))
import MyPrelude
import System.Posix.Types (Fd (..))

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
-- to the thread ends the wait.
waitForLock :: Lock -> Fd -> IO ()
waitForLock lock fd =
  throwErrnoIfMinus1Retry_ "flock" (c_flockWaiting fd (operation lock))

unlock :: Fd -> IO ()
unlock fd = void (c_flock fd lockUnlock)

foreign import capi unsafe "sys/file.h flock" c_flock :: Fd -> CInt -> IO CInt

-- a thread that is killed while it waits gets out of it (EINTR)
foreign import capi interruptible "sys/file.h flock"
  c_flockWaiting :: Fd -> CInt -> IO CInt

foreign import capi "sys/file.h value LOCK_SH" lockShared :: CInt

foreign import capi "sys/file.h value LOCK_EX" lockExclusive :: CInt

foreign import capi "sys/file.h value LOCK_NB" lockNonBlocking :: CInt

foreign import capi "sys/file.h value LOCK_UN" lockUnlock :: CInt
